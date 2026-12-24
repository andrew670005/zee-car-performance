# =====================================================================
# 02_external.R — 外部数据标准化、基准池与百分位标尺
# ---------------------------------------------------------------------
# 数据源 1（主基准池）：
#   data/external/car-performance-data.csv
#   geoffmyers/car-performance-comparison（GPL-3.0），66,210 行 × 37 列
# 数据源 2（辅助校验，不进入基准池）：
#   data/external/SportsCars.arff
#   OpenML 43855 / https://portal.mardi4nfdi.de/wiki/SportsCars（CC0），475 行 × 13 列
#
# 对外契约（被 03_scoring.R / 04_robustness.R 依赖）：
#   load_external_cars(refresh = FALSE) -> tibble
#   build_benchmark_pool(pool = c("all", "perf", "era")) -> tibble
#   metric_percentile(values, metric, pool = "perf", ties = "average") -> numeric
#   percentile_reference(pool = "perf") -> tibble
# 额外导出（辅助/审计，不改变上述契约）：
#   load_sportscars_aux(), external_data_audit(), export_benchmark_summary(),
#   run_external_smoke_tests(), EXT_SCREEN_BOUNDS
#
# 百分位口径与 03_scoring.R 的 .empirical_percentile() 完全一致：
#   p_raw = 100 * (#{pool < v} + 0.5 * #{pool == v}) / n_pool
#   direction == "lower" 时 p = 100 - p_raw（统一为"越大越好"）
#   等价于平均秩公式 100 * (rank_avg - 0.5) / n（ties = "average"）。
#   池内极值：严格低于池最小值 -> 0，严格高于池最大值 -> 100。
#
# 数据质量策略（详见 docs/external_data.md）：
#   (1) 解析层：数值列严格转换；torque 必须匹配 "<数值> lb-ft" 或 "<数值> Nm"；
#       任一必用字段解析失败 -> 整行丢弃并记录（本数据集实际 0 行）。
#   (2) 量级层：按指标把超出工程合理区间的值置 NA（不丢整行），逐项计数；
#       区间见 EXT_SCREEN_BOUNDS，理由与受影响样例写入 docs。
#   (3) 制动：外部为 100-0 mph / 英尺，与自有 100-0 km/h / 米口径不可比，
#       bkmr 一律 NA，不进入任何外部百分位（metric_percentile 会明确报错）。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---------------------------------------------------------------------
# 定位项目根并加载共享契约（CFG）
# ---------------------------------------------------------------------
.ext_locate_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && file.exists(file.path(env, "R", "00_config.R"))) {
    return(normalizePath(env, winslash = "/"))
  }
  cand <- character()
  ca <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", ca[grepl("^--file=", ca)])
  if (length(fa)) {
    cand <- c(cand, dirname(dirname(normalizePath(fa[1], winslash = "/", mustWork = FALSE))))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && length(f) == 1L && nzchar(f)) {
      cand <- c(cand, dirname(dirname(normalizePath(f, winslash = "/", mustWork = FALSE))))
    }
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:10) {
    cand <- c(cand, p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  for (cc in unique(cand)) {
    if (file.exists(file.path(cc, "R", "00_config.R"))) return(cc)
  }
  stop("02_external.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.ext_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

# ---------------------------------------------------------------------
# 常量与模块状态
# ---------------------------------------------------------------------
EXT_CARS_REQUIRED <- c(
  "car_id", "manufacturer", "model", "year", "body_style", "drivetrain", "propulsion",
  "hp", "torque", "maxsp", "spup", "weight", "disp_cc", "bkmr",
  "pool_all", "pool_perf", "pool_era"
)

EXT_RAW_REQUIRED <- c(
  "car_id", "manufacturer", "model", "year", "body_style", "drivetrain", "propulsion",
  "power_hp", "torque", "top_speed_kmh", "0_100_kmh_sec", "curb_weight_lb",
  "engine_displacement"
)

EXT_POOL_LABELS <- c(
  all  = "全部外部车辆",
  perf = "性能车池（主池）",
  era  = "同期池（2010+）"
)

EXT_POOL_RULES <- c(
  all  = "全部解析成功的外部车辆记录；逐指标使用非空值",
  perf = "year >= 2000 且 hp >= 250 且 body_style ∈ {Coupe, Convertible, Hatchback, Sedan, Wagon}",
  era  = "year >= 2010"
)

# 量级合理性区间（闭区间）。依据：量产车工程合理范围 + 本数据明显录入错误，
# 只剔除单位/量级明显错误的记录，保留合法的高性能极值（如 Lotus Evija、Rimac Nevera）。
EXT_SCREEN_BOUNDS <- tibble::tribble(
  ~var,      ~lower, ~upper, ~unit,  ~reason,
  "year",    1886,   2027,   "year",  "1886 年首辆汽车至 2027 提前款；排除 1100/1300/1500/3000 等错误年份",
  "hp",      20,     3000,   "hp",    "量产车约 20–2000 hp；排除 0.7–19 hp 与 4100 hp 等异常/录入错误",
  "torque",  20,     3000,   "Nm",    "保留至 Rimac Nevera 2360 Nm；排除 0 lb-ft 与 3168–391430 lb-ft 的录入错误",
  "maxsp",   50,     600,    "km/h",  "量产车约 50–500 km/h；排除 1997 km/h 等录入错误与 <50 km/h 的异常值",
  "spup",    1,      60,     "s",     "量产车 0-100 km/h 约 1.7–60 s；排除 102 s、806 s 等异常",
  "weight",  400,    3500,   "kg",    "Ariel Atom ≈612 kg 至重型 SUV ≈3.3 t；排除 42 lb、34890 lb、390000 lb 等错误",
  "disp_cc", 300,    10000,  "cc",    "0.3–10 L；排除 0.1–0.2 L 与 12.7–40.8 L 的录入错误"
)

.ext_state <- new.env(parent = emptyenv())
.ext_state$data <- NULL
.ext_state$mtime <- NULL
.ext_state$audit <- NULL
.ext_state$pools <- list()
.ext_state$pool_values <- list()

.ext_reset_pool_cache <- function() {
  .ext_state$pools <- list()
  .ext_state$pool_values <- list()
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# 基础解析工具
# ---------------------------------------------------------------------
.ext_trim_chr <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x
}

.ext_parse_numeric <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "N/A", "na", "n/a")] <- NA_character_
  v <- suppressWarnings(as.numeric(x))
  bad <- !is.na(x) & (is.na(v) | !is.finite(v))
  v[bad] <- NA_real_
  list(value = v, bad = bad)
}

# torque 原始为带单位字符串："462 lb-ft"、"300 lb-ft"（本数据集全部为 lb-ft）。
# 同时容忍 "<数值> Nm"（不换算）；其它格式一律记为解析失败。
.ext_parse_torque <- function(x, lbft_to_nm = CFG$units$lbft_to_nm) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "N/A", "na", "n/a")] <- NA_character_
  has <- !is.na(x)
  pat_lb <- "^([0-9]+(?:\\.[0-9]+)?)\\s*lb[- ]?ft$"
  pat_nm <- "^([0-9]+(?:\\.[0-9]+)?)\\s*(?:nm|n\u00b7m|n m)$"
  is_lb <- has & grepl(pat_lb, x, ignore.case = TRUE, perl = TRUE)
  is_nm <- has & grepl(pat_nm, x, ignore.case = TRUE, perl = TRUE)
  v <- rep(NA_real_, length(x))
  v[is_lb] <- suppressWarnings(as.numeric(
    sub(pat_lb, "\\1", x[is_lb], ignore.case = TRUE, perl = TRUE))) * lbft_to_nm
  v[is_nm] <- suppressWarnings(as.numeric(
    sub(pat_nm, "\\1", x[is_nm], ignore.case = TRUE, perl = TRUE)))
  bad <- has & !(is_lb | is_nm)
  bad <- bad | (has & !is.na(v) & !is.finite(v))
  bad[is.na(bad)] <- FALSE
  v[bad] <- NA_real_
  unit <- ifelse(is_lb, "lb-ft", ifelse(is_nm, "Nm", NA_character_))
  list(value = v, bad = bad, unit = unit)
}

.ext_external_col_types <- function() {
  readr::cols(
    car_id       = readr::col_character(),
    manufacturer = readr::col_character(),
    model        = readr::col_character(),
    year         = readr::col_double(),
    body_style   = readr::col_character(),
    drivetrain   = readr::col_character(),
    propulsion   = readr::col_character(),
    hp           = readr::col_double(),
    torque       = readr::col_double(),
    maxsp        = readr::col_double(),
    spup         = readr::col_double(),
    weight       = readr::col_double(),
    disp_cc      = readr::col_double(),
    bkmr         = readr::col_double(),
    pool_all     = readr::col_logical(),
    pool_perf    = readr::col_logical(),
    pool_era     = readr::col_logical()
  )
}

.ext_read_raw <- function(path) {
  if (!file.exists(path)) stop("找不到外部原始数据：", path, call. = FALSE)
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), trim_ws = TRUE, progress = FALSE, show_col_types = FALSE
  )
  miss <- setdiff(EXT_RAW_REQUIRED, names(raw))
  if (length(miss)) {
    stop("外部原始数据缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  }
  raw
}

# ---------------------------------------------------------------------
# 核心标准化：raw tibble -> list(data, audit)
#   raw 以全字符读入（na = character()），因此字面量 "NA" 不会被 readr 吞掉，
#   由本函数显式区分：数值字段的 "NA" 视为缺失；engine_aspiration 的 "NA"
#   实为 "自然吸气" 分类，不在标准化输出中，故不会误删。
# ---------------------------------------------------------------------
.standardize_external <- function(raw) {
  n_in <- nrow(raw)
  miss <- setdiff(EXT_RAW_REQUIRED, names(raw))
  if (length(miss)) {
    stop("外部原始数据缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  }

  p_year <- .ext_parse_numeric(raw$year)
  p_hp   <- .ext_parse_numeric(raw$power_hp)
  p_kw   <- if ("power_kw" %in% names(raw)) .ext_parse_numeric(raw$power_kw) else NULL
  p_tq   <- .ext_parse_torque(raw$torque)
  p_ts   <- .ext_parse_numeric(raw$top_speed_kmh)
  p_s100 <- .ext_parse_numeric(raw[["0_100_kmh_sec"]])
  p_wt   <- .ext_parse_numeric(raw$curb_weight_lb)
  p_disp <- .ext_parse_numeric(raw$engine_displacement)

  parsers <- list(
    year = p_year, power_hp = p_hp, torque = p_tq,
    top_speed_kmh = p_ts, `0_100_kmh_sec` = p_s100,
    curb_weight_lb = p_wt, engine_displacement = p_disp
  )

  # ---- 解析失败记录（行号 = 原始数据第 1 行起，不含表头）----
  fail_list <- list()
  for (f in names(parsers)) {
    bad <- parsers[[f]]$bad
    if (!any(bad)) next
    fail_list[[f]] <- tibble::tibble(
      row       = which(bad),
      car_id    = as.character(raw$car_id[bad]),
      field     = f,
      raw_value = as.character(raw[[f]][bad]),
      reason    = if (identical(f, "torque")) {
        "torque 不符合 '<数值> lb-ft' / '<数值> Nm' 格式"
      } else {
        "数值字段无法解析为有限数值"
      }
    )
  }
  parse_failures <- if (length(fail_list)) {
    dplyr::bind_rows(fail_list)
  } else {
    tibble::tibble(row = integer(), car_id = character(), field = character(),
                   raw_value = character(), reason = character())
  }
  bad_row <- rep(FALSE, n_in)
  if (nrow(parse_failures) > 0L) bad_row[unique(parse_failures$row)] <- TRUE

  # ---- hp 口径统一（lead 决策，2026-12-24）----
  # 事实依据：
  #   * 自有数据 hp 为公制马力 PS —— Ferrari SF90 = 1000 CV = 735.5 kW，
  #     若按机械马力解释则为 745.7 kW，与官方数据不符；
  #   * 外部 power_hp 口径混杂：hp/kw 比值中位数 1.3411，
  #     83.4% 落在机械马力（kW×1.34102）、10.4% 落在公制马力（kW×1.35962）；
  #   * power_kw 与 power_hp 非空行数完全相同（40,878 / 40,878），
  #     因此统一用 power_kw × 1.35962 得到 PS，可彻底消除口径混杂。
  # 影响：相对直接取 power_hp，38 辆车的 hp 百分位平均下降约 1 pp（最大约 2 pp），
  #       排名结论不变；详见 docs/external_data.md §hp 口径。
  hp_ps <- if (!is.null(p_kw)) {
    ifelse(!is.na(p_kw$value), p_kw$value * CFG$units$kw_to_hp, p_hp$value)
  } else {
    p_hp$value
  }

  dat <- tibble::tibble(
    car_id       = as.character(raw$car_id),
    manufacturer = .ext_trim_chr(raw$manufacturer),
    model        = .ext_trim_chr(raw$model),
    year         = p_year$value,
    body_style   = .ext_trim_chr(raw$body_style),
    drivetrain   = .ext_trim_chr(raw$drivetrain),
    propulsion   = .ext_trim_chr(raw$propulsion),
    hp           = hp_ps,
    torque       = p_tq$value,
    maxsp        = p_ts$value,
    spup         = p_s100$value,
    weight       = p_wt$value * CFG$units$lb_to_kg,
    disp_cc      = p_disp$value * 1000,
    bkmr         = NA_real_
  )

  # 解析失败的行整行丢弃（已记录到 audit$parse_failures）
  dat <- dat[!bad_row, , drop = FALSE]
  n_retained <- nrow(dat)

  # ---- 量级/口径合理性筛选：按指标置 NA（不丢整行）----
  masks <- list()
  screen_counts <- vector("list", nrow(EXT_SCREEN_BOUNDS))
  for (i in seq_len(nrow(EXT_SCREEN_BOUNDS))) {
    v  <- EXT_SCREEN_BOUNDS$var[i]
    lo <- EXT_SCREEN_BOUNDS$lower[i]
    hi <- EXT_SCREEN_BOUNDS$upper[i]
    x  <- dat[[v]]
    bad <- !is.na(x) & (x < lo | x > hi)
    masks[[v]] <- bad
    screen_counts[[i]] <- c(n_violations = sum(bad),
                            n_low = sum(bad & x < lo),
                            n_high = sum(bad & x > hi))
    x[bad] <- NA
    dat[[v]] <- x
  }

  # ---- 基准池标记（口径完全来自 CFG$benchmark）----
  dat$pool_all  <- rep(TRUE, n_retained)
  dat$pool_perf <- !is.na(dat$year) & dat$year >= CFG$benchmark$perf$year_min &
                   !is.na(dat$hp) & dat$hp >= CFG$benchmark$perf$hp_min &
                   dat$body_style %in% CFG$benchmark$perf$body_styles
  dat$pool_era  <- !is.na(dat$year) & dat$year >= CFG$benchmark$era$year_min

  if (anyNA(dat$pool_all) || anyNA(dat$pool_perf) || anyNA(dat$pool_era)) {
    stop("内部错误：pool_* 标记出现 NA。", call. = FALSE)
  }

  # ---- 筛选审计：全局 + 各池内的被筛数量 ----
  screening <- dplyr::bind_rows(lapply(seq_len(nrow(EXT_SCREEN_BOUNDS)), function(i) {
    v <- EXT_SCREEN_BOUNDS$var[i]
    m <- masks[[v]]
    tibble::tibble(
      var                = v,
      lower              = EXT_SCREEN_BOUNDS$lower[i],
      upper              = EXT_SCREEN_BOUNDS$upper[i],
      unit               = EXT_SCREEN_BOUNDS$unit[i],
      n_violations       = as.integer(screen_counts[[i]]["n_violations"]),
      n_low              = as.integer(screen_counts[[i]]["n_low"]),
      n_high             = as.integer(screen_counts[[i]]["n_high"]),
      n_violations_perf  = as.integer(sum(m & dat$pool_perf)),
      n_violations_era   = as.integer(sum(m & dat$pool_era))
    )
  }))

  any_mask <- if (length(masks)) Reduce(`|`, masks) else rep(FALSE, n_retained)

  audit <- list(
    n_input_rows               = as.integer(n_in),
    n_parse_failed_rows        = as.integer(sum(bad_row)),
    n_parse_failed_fields      = as.integer(nrow(parse_failures)),
    parse_failures             = parse_failures,
    n_retained_rows            = as.integer(n_retained),
    n_screened_cells           = as.integer(sum(screening$n_violations)),
    n_rows_with_screened_values = as.integer(sum(any_mask)),
    screening                  = screening
  )

  list(data = dat, audit = audit)
}

.ext_validate_external <- function(df, where = "external_cars") {
  miss <- setdiff(EXT_CARS_REQUIRED, names(df))
  if (length(miss)) {
    stop(where, " 缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  }
  if (nrow(df) == 0L) stop(where, " 为空表。", call. = FALSE)
  for (f in c("pool_all", "pool_perf", "pool_era")) {
    if (!is.logical(df[[f]]) || anyNA(df[[f]])) {
      stop(where, "：", f, " 必须是非缺失 logical。", call. = FALSE)
    }
  }
  if (!all(is.na(df$bkmr))) {
    stop(where, "：bkmr 必须全为 NA（制动不跨库比较）。", call. = FALSE)
  }
  if (anyDuplicated(df$car_id)) stop(where, "：car_id 存在重复。", call. = FALSE)
  for (f in c("year", "hp", "torque", "maxsp", "spup", "weight", "disp_cc")) {
    if (!is.numeric(df[[f]])) stop(where, "：", f, " 必须为数值列。", call. = FALSE)
  }
  # 缓存也必须满足量级区间（防止读到脏缓存）
  for (i in seq_len(nrow(EXT_SCREEN_BOUNDS))) {
    v  <- EXT_SCREEN_BOUNDS$var[i]
    lo <- EXT_SCREEN_BOUNDS$lower[i]
    hi <- EXT_SCREEN_BOUNDS$upper[i]
    x  <- df[[v]]
    if (any(!is.na(x) & (x < lo | x > hi))) {
      stop(where, "：", v, " 存在超出量级区间的值（缓存可能已过期，请 refresh = TRUE）。",
           call. = FALSE)
    }
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# 1) load_external_cars(): 读取并标准化 66k 外部车表（带缓存）
# ---------------------------------------------------------------------
load_external_cars <- function(refresh = FALSE) {
  refresh <- isTRUE(refresh)
  cache    <- file.path(CFG$paths$derived, "external_cars.csv")
  raw_path <- file.path(CFG$paths$external, "car-performance-data.csv")

  # (a) 会话内缓存（要求磁盘缓存未被外部改动）
  if (!refresh && !is.null(.ext_state$data) && file.exists(cache) &&
      !is.null(.ext_state$mtime) &&
      identical(.ext_state$mtime, as.numeric(file.mtime(cache)))) {
    return(.ext_state$data)
  }

  # (b) 读磁盘缓存
  if (!refresh && file.exists(cache)) {
    out <- readr::read_csv(
      cache, col_types = .ext_external_col_types(), na = c("", "NA"),
      progress = FALSE, show_col_types = FALSE
    )
    attr(out, "spec") <- NULL
    out <- dplyr::select(out, dplyr::all_of(EXT_CARS_REQUIRED))
    .ext_validate_external(out, "缓存 external_cars.csv")
    .ext_state$data  <- out
    .ext_state$mtime <- as.numeric(file.mtime(cache))
    .ext_reset_pool_cache()
    .log("外部库已从缓存读取：", cache, "（", nrow(out), " 行 × ", ncol(out), " 列）")
    return(out)
  }

  # (c) 重新解析原始 CSV 并写缓存
  if (!file.exists(raw_path)) {
    stop("找不到外部原始数据：", raw_path, "（且缓存不可用）。", call. = FALSE)
  }
  raw <- .ext_read_raw(raw_path)
  res <- .standardize_external(raw)
  out <- res$data[, EXT_CARS_REQUIRED, drop = FALSE]
  .ext_validate_external(out, "外部解析结果")

  readr::write_csv(out, cache, na = "")
  .ext_state$data  <- out
  .ext_state$mtime <- as.numeric(file.mtime(cache))
  .ext_state$audit <- res$audit
  .ext_reset_pool_cache()

  .log("外部库已解析并缓存：", cache, "（", nrow(out), " 行 × ", ncol(out), " 列；",
       "输入 ", res$audit$n_input_rows, " 行，解析失败 ", res$audit$n_parse_failed_rows,
       " 行，量级筛除 ", res$audit$n_screened_cells, " 个单元格）")
  out
}

# ---------------------------------------------------------------------
# 2) build_benchmark_pool(): 直接复用 pool_* 标记
#    注意：默认参数按 match.arg 取首项，即 build_benchmark_pool() == "all"；
#          主池请显式 build_benchmark_pool("perf")（CFG$benchmark$primary）。
# ---------------------------------------------------------------------
build_benchmark_pool <- function(pool = c("all", "perf", "era")) {
  pool <- match.arg(pool, CFG$benchmark$pools)
  if (!is.null(.ext_state$pools[[pool]])) return(.ext_state$pools[[pool]])

  df <- load_external_cars(refresh = FALSE)
  flag <- paste0("pool_", pool)
  if (!flag %in% names(df)) stop("外部表缺少池标记：", flag, call. = FALSE)
  out <- df[which(df[[flag]]), , drop = FALSE]
  .ext_state$pools[[pool]] <- out
  out
}

.ext_pool_values <- function(pool, metric) {
  key <- paste(pool, metric, sep = "::")
  v <- .ext_state$pool_values[[key]]
  if (!is.null(v)) return(v)
  df <- build_benchmark_pool(pool)
  if (!metric %in% names(df)) stop("外部表缺少指标列：", metric, call. = FALSE)
  x <- df[[metric]]
  x <- x[!is.na(x)]
  .ext_state$pool_values[[key]] <- x
  x
}

# ---------------------------------------------------------------------
# 3) metric_percentile(): 外部百分位标尺（0–100，越大越好）
#    p_raw = 100*(#pool<v + 0.5*#pool==v)/n
#    direction == "lower" -> 100 - p_raw
#    ties: "average"（默认，等同 rank 平均秩）/ "min" / "max"
#    - NA 输入 -> NA；numeric(0) -> numeric(0)
#    - 未知指标 / 未知池 -> 清晰报错
#    - 池内无可用观测（如 bkmr）-> 清晰报错
# ---------------------------------------------------------------------
metric_percentile <- function(values, metric, pool = "perf", ties = "average") {
  if (!is.character(metric) || length(metric) != 1L || is.na(metric)) {
    stop("metric 必须是单个指标名字符串。", call. = FALSE)
  }
  if (!metric %in% CFG$all_metrics) {
    stop("未注册的指标：", metric, "；可用指标：",
         paste(CFG$all_metrics, collapse = ", "), call. = FALSE)
  }
  if (!is.character(pool) || length(pool) < 1L || anyNA(pool) ||
      !all(pool %in% CFG$benchmark$pools)) {
    stop("未知的基准池：", paste(pool, collapse = ", "), "；可用池：",
         paste(CFG$benchmark$pools, collapse = ", "), call. = FALSE)
  }
  pool <- pool[1]
  ties <- match.arg(ties, c("average", "min", "max"))
  if (!is.numeric(values)) stop("values 必须是数值向量。", call. = FALSE)
  if (length(values) == 0L) return(numeric(0))

  ref <- .ext_pool_values(pool, metric)
  n <- length(ref)
  if (n == 0L) {
    stop(sprintf(
      "基准池 '%s' 中指标 '%s' 无可用观测，无法计算百分位（bkmr 等口径不可比指标不参与外部百分位标尺）。",
      pool, metric), call. = FALSE)
  }
  dir <- CFG$metrics$direction[match(metric, CFG$metrics$var)]
  pvs <- sort(ref)

  pct_one <- function(v) {
    if (is.na(v) || !is.finite(v)) return(NA_real_)
    less <- findInterval(v, pvs, left.open = TRUE)  # #{pool < v}
    eq   <- sum(pvs == v)                           # #{pool == v}
    p <- switch(ties,
      average = 100 * (less + 0.5 * eq) / n,
      min     = 100 * less / n,
      max     = 100 * (less + eq) / n
    )
    if (identical(dir, "lower")) p <- 100 - p
    p
  }

  out <- vapply(values, pct_one, numeric(1), USE.NAMES = FALSE)
  if (!is.null(names(values))) names(out) <- names(values)
  out
}

# ---------------------------------------------------------------------
# 4) percentile_reference(): 池统计（每行一个指标，含全部注册指标）
#    列：metric, n, p10, p50, p90, p99, max, min（quantile type = 7）
#    bkmr 无外部观测 -> n = 0，统计量为 NA（保留在表中以便报告样本量）。
# ---------------------------------------------------------------------
percentile_reference <- function(pool = "perf") {
  if (!is.character(pool) || length(pool) != 1L || is.na(pool) ||
      !pool %in% CFG$benchmark$pools) {
    stop("未知的基准池：", paste(pool, collapse = ", "), "；可用池：",
         paste(CFG$benchmark$pools, collapse = ", "), call. = FALSE)
  }
  df <- build_benchmark_pool(pool)

  rows <- lapply(CFG$all_metrics, function(m) {
    x <- df[[m]]
    x <- x[!is.na(x)]
    n <- length(x)
    if (n == 0L) {
      return(tibble::tibble(
        metric = m, n = 0L,
        p10 = NA_real_, p50 = NA_real_, p90 = NA_real_, p99 = NA_real_,
        max = NA_real_, min = NA_real_
      ))
    }
    qs <- as.numeric(stats::quantile(x, probs = c(0.10, 0.50, 0.90, 0.99),
                                     names = FALSE, type = 7))
    tibble::tibble(
      metric = m, n = as.integer(n),
      p10 = qs[1], p50 = qs[2], p90 = qs[3], p99 = qs[4],
      max = max(x), min = min(x)
    )
  })
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------
# 审计信息（解析失败明细、量级筛除计数）
#   若本会话尚未解析过原始文件，则重读原始文件计算（不写缓存）。
# ---------------------------------------------------------------------
external_data_audit <- function() {
  if (!is.null(.ext_state$audit)) return(.ext_state$audit)
  raw_path <- file.path(CFG$paths$external, "car-performance-data.csv")
  raw <- .ext_read_raw(raw_path)
  res <- .standardize_external(raw)
  .ext_state$audit <- res$audit
  res$audit
}

# ---------------------------------------------------------------------
# 导出基准池汇总：benchmark_pools_summary.csv
#   18 行 = 3 池 × 6 指标；包含池样本量、各指标可用样本量、筛除数、
#   分位数参考以及全局解析审计列。
# ---------------------------------------------------------------------
export_benchmark_summary <- function(path = file.path(CFG$paths$derived, "benchmark_pools_summary.csv")) {
  load_external_cars(refresh = FALSE)
  audit <- external_data_audit()

  rows <- list()
  for (pool in CFG$benchmark$pools) {
    df <- build_benchmark_pool(pool)
    n_pool <- nrow(df)
    ref <- percentile_reference(pool)

    for (i in seq_len(nrow(ref))) {
      m <- ref$metric[i]
      lookup <- CFG$metrics[match(m, CFG$metrics$var), ]
      scr_all <- audit$screening$n_violations[match(m, audit$screening$var)]
      scr_pool <- if (pool == "all") scr_all else
        audit$screening[[paste0("n_violations_", pool)]][match(m, audit$screening$var)]
      if (length(scr_pool) == 0L || is.na(scr_pool)) scr_pool <- 0L

      rows[[length(rows) + 1L]] <- tibble::tibble(
        pool               = pool,
        pool_label         = unname(EXT_POOL_LABELS[pool]),
        pool_rule          = unname(EXT_POOL_RULES[pool]),
        n_pool             = as.integer(n_pool),
        metric             = m,
        metric_label       = lookup$label,
        unit               = lookup$unit,
        direction          = lookup$direction,
        core               = lookup$core,
        n_available        = as.integer(ref$n[i]),
        n_missing          = as.integer(n_pool - ref$n[i]),
        n_screened_out     = as.integer(scr_pool),
        p10                = ref$p10[i],
        p50                = ref$p50[i],
        p90                = ref$p90[i],
        p99                = ref$p99[i],
        min                = ref$min[i],
        max                = ref$max[i],
        n_input_rows       = as.integer(audit$n_input_rows),
        n_parse_failed_rows = as.integer(audit$n_parse_failed_rows),
        n_retained_rows    = as.integer(audit$n_retained_rows)
      )
    }
  }

  out <- dplyr::bind_rows(rows)
  # 汇总表面向报告：分位数保留 4 位小数；percentile_reference() 仍返回全精度
  out <- dplyr::mutate(out, dplyr::across(
    dplyr::all_of(c("p10", "p50", "p90", "p99", "min", "max")),
    ~ round(.x, 4)))
  readr::write_csv(out, path, na = "")
  .log("已导出基准池汇总：", path, "（", nrow(out), " 行 × ", ncol(out), " 列）")
  invisible(path)
}

# ---------------------------------------------------------------------
# 辅助数据源：SportsCars.arff（OpenML 43855，CC0）
#   仅用于外部一致性校验/描述，不进入 pool_* 基准池：
#   无 year、无 body_style，无法按 CFG 池定义筛选；且样本偏老、偏普通，
#   我们 38 辆车会大量超出其上界（见 docs/external_data.md）。
# ---------------------------------------------------------------------
load_sportscars_aux <- function(path = file.path(CFG$paths$external, "SportsCars.arff")) {
  if (!file.exists(path)) stop("找不到 SportsCars.arff：", path, call. = FALSE)
  ln <- readLines(path, warn = FALSE, encoding = "UTF-8")
  attr_idx <- grep("^\\s*@attribute\\s+", ln, ignore.case = TRUE)
  data_idx <- grep("^\\s*@data\\s*$", ln, ignore.case = TRUE)
  if (!length(attr_idx) || !length(data_idx)) {
    stop("ARFF 结构异常：缺少 @attribute 或 @data。", call. = FALSE)
  }
  nm <- sub("^@attribute\\s+", "", trimws(ln[attr_idx]), ignore.case = TRUE)
  nm <- sub("\\s+.*$", "", nm)
  nm <- gsub("^['\"]|['\"]$", "", nm)

  dat <- ln[(data_idx[1] + 1L):length(ln)]
  dat <- dat[nzchar(trimws(dat))]

  con <- textConnection(paste(dat, collapse = "\n"))
  on.exit(close(con), add = TRUE)
  df <- utils::read.csv(
    con, header = FALSE, quote = "'", stringsAsFactors = FALSE,
    na.strings = "?", strip.white = TRUE, col.names = nm,
    check.names = FALSE, comment.char = ""
  )
  if (ncol(df) != length(nm)) {
    stop("ARFF 列数与 @attribute 数不一致。", call. = FALSE)
  }

  for (f in setdiff(nm, c("brand", "type", "model"))) {
    df[[f]] <- suppressWarnings(as.numeric(df[[f]]))
  }

  tibble::tibble(
    brand           = as.character(df$brand),
    type            = as.character(df$type),
    model           = as.character(df$model),
    disp_cc         = df$cubic_capacity,
    hp              = df$max_power * CFG$units$kw_to_hp,
    torque          = df$max_torque,
    maxsp           = df$top_speed,
    spup            = df$seconds_to_100,
    weight          = df$weight,
    seats           = df$seats,
    max_engine_speed = df$max_engine_speed,
    sports_car      = df$sports_car,
    tau             = df$tau
  )
}

# ---------------------------------------------------------------------
# 冒烟测试：数据行数、缓存往返、池规则、百分位单调性/边界/方向、
#           ties/NA/报错、合成坏行解析、SportsCars 辅助读取
# ---------------------------------------------------------------------
run_external_smoke_tests <- function(refresh = TRUE, verbose = TRUE) {
  checks <- list()
  add <- function(name, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check = name, pass = isTRUE(ok), detail = as.character(detail))
  }

  # ---- 0) 数据与行数 ----
  ext <- load_external_cars(refresh = isTRUE(refresh))
  audit <- external_data_audit()
  add("load_external_cars() 行数 = 66,210", nrow(ext) == 66210L, paste0("nrow=", nrow(ext)))
  add("列名与顺序完全符合契约（17 列）", identical(names(ext), EXT_CARS_REQUIRED),
      paste(names(ext), collapse = ","))
  add("解析失败行数 = 0；输入 = 保留 = 66,210",
      audit$n_input_rows == 66210L && audit$n_parse_failed_rows == 0L &&
        audit$n_retained_rows == 66210L,
      sprintf("input=%d, failed=%d, retained=%d", audit$n_input_rows,
              audit$n_parse_failed_rows, audit$n_retained_rows))
  add("池样本量 all/perf/era = 66,210 / 3,537 / 26,392",
      sum(ext$pool_all) == 66210L && sum(ext$pool_perf) == 3537L &&
        sum(ext$pool_era) == 26392L,
      sprintf("all=%d, perf=%d, era=%d", sum(ext$pool_all), sum(ext$pool_perf), sum(ext$pool_era)))
  add("pool_* 为无 NA 的 logical；pool_all 全 TRUE",
      all(vapply(ext[c("pool_all", "pool_perf", "pool_era")], is.logical, logical(1))) &&
        !anyNA(ext$pool_all) && !anyNA(ext$pool_perf) && !anyNA(ext$pool_era) &&
        all(ext$pool_all),
      "")
  add("bkmr 全为 NA", all(is.na(ext$bkmr)), sprintf("non-NA=%d", sum(!is.na(ext$bkmr))))
  add("car_id 唯一", anyDuplicated(ext$car_id) == 0L, "")
  add("year 已筛至 [1886, 2027]",
      all(is.na(ext$year) | (ext$year >= 1886 & ext$year <= 2027)),
      sprintf("range=%s", paste(range(ext$year, na.rm = TRUE), collapse = "–")))
  add("实测行数 = 保留行数 = 池 all 行数", nrow(ext) == audit$n_retained_rows &&
        nrow(ext) == sum(ext$pool_all), "")

  # ---- 缓存往返 ----
  .ext_state$data <- NULL
  ext2 <- load_external_cars(refresh = FALSE)
  cmp <- all.equal(as.data.frame(ext), as.data.frame(ext2),
                   check.attributes = FALSE, tolerance = 1e-10)
  add("缓存往返一致（refresh = TRUE 与磁盘缓存读取）", isTRUE(cmp),
      paste(cmp, collapse = "; "))
  add("缓存读取后 pool_* 与 bkmr 类型仍正确",
      is.logical(ext2$pool_perf) && all(is.na(ext2$bkmr)) &&
        nrow(ext2) == nrow(ext), "")

  # ---- 基准池 ----
  all_df <- build_benchmark_pool("all")
  perf   <- build_benchmark_pool("perf")
  era    <- build_benchmark_pool("era")
  add("build_benchmark_pool 行数 = 池标记和",
      nrow(all_df) == sum(ext$pool_all) && nrow(perf) == sum(ext$pool_perf) &&
        nrow(era) == sum(ext$pool_era),
      sprintf("all=%d, perf=%d, era=%d", nrow(all_df), nrow(perf), nrow(era)))
  add("build_benchmark_pool() 默认 ≡ all（match.arg 取首项）",
      nrow(build_benchmark_pool()) == nrow(all_df), "")
  add("perf 池规则：year>=2000 & hp>=250 & 5 类车身",
      all(perf$year >= 2000 & perf$hp >= 250 &
            perf$body_style %in% CFG$benchmark$perf$body_styles),
      sprintf("n=%d, year=%d–%d", nrow(perf), min(perf$year), max(perf$year)))
  add("era 池规则：year>=2010", all(era$year >= 2010),
      sprintf("n=%d, year=%d–%d", nrow(era), min(era$year), max(era$year)))
  add("perf 池无 bkmr 非空值", all(is.na(perf$bkmr)), "")

  # ---- 参考统计 ----
  ref <- percentile_reference("perf")
  add("percentile_reference() 列名/顺序符合契约",
      identical(names(ref), c("metric", "n", "p10", "p50", "p90", "p99", "max", "min")),
      paste(names(ref), collapse = ","))
  add("percentile_reference() 含 6 个注册指标且顺序一致",
      identical(ref$metric, CFG$all_metrics), paste(ref$metric, collapse = ","))
  # 期望样本量说明：hp 已统一为公制马力 PS（kW×1.35962，见 .standardize_external）。
  # 由于 perf 池的入选条件含 hp >= 250，改用 PS 后更多机械马力 247–249 的车进入池，
  # 故各指标可用样本量比"直接取 power_hp"时略增（原为 3452/3393/2711/3187/3329）。
  # 若日后调整量级筛选边界或池定义，此处需同步更新。
  exp_n <- c(hp = 3537L, torque = 3478L, maxsp = 2783L, spup = 3265L,
             weight = 3410L, bkmr = 0L)
  add("perf 各指标可用样本量 n = 3537/3478/2783/3265/3410/0",
      identical(stats::setNames(ref$n, ref$metric)[names(exp_n)], exp_n),
      paste(sprintf("%s=%d", ref$metric, ref$n), collapse = ", "))
  ref5 <- ref[ref$metric != "bkmr", ]
  mono_ref <- all(ref5$min <= ref5$p10 & ref5$p10 <= ref5$p50 &
                    ref5$p50 <= ref5$p90 & ref5$p90 <= ref5$p99 & ref5$p99 <= ref5$max)
  add("参考分位数单调：min ≤ p10 ≤ p50 ≤ p90 ≤ p99 ≤ max", mono_ref, "")
  add("bkmr 参考行 n=0 且统计量全 NA",
      ref$n[ref$metric == "bkmr"] == 0L &&
        all(is.na(unlist(ref[ref$metric == "bkmr", setdiff(names(ref), c("metric", "n"))]))),
      "")

  # ---- 百分位：单调性、边界、方向 ----
  bnd_rows <- list()
  for (m in CFG$core_metrics) {
    pv  <- .ext_pool_values("perf", m)
    dir <- CFG$metrics$direction[match(m, CFG$metrics$var)]
    lo <- min(pv); hi <- max(pv); rng <- hi - lo
    probes <- c(lo - rng, lo,
                as.numeric(stats::quantile(pv, c(0.25, 0.50, 0.75), names = FALSE)),
                hi, hi + rng)
    p <- metric_percentile(probes, m, "perf")
    inc_ok <- all(diff(p) >= -1e-9)
    dec_ok <- all(diff(p) <= 1e-9)
    mono_ok <- if (dir == "higher") inc_ok else dec_ok

    if (dir == "higher") {
      edge_ok <- p[1] < 0.5 && p[length(p)] > 99.5
      inpool_ok <- p[2] < 10 && p[length(p) - 1] > 99
      edge_txt <- sprintf("below=%.3f, at_min=%.2f, at_max=%.2f, above=%.3f",
                          p[1], p[2], p[length(p) - 1], p[length(p)])
    } else {
      edge_ok <- p[1] > 99.5 && p[length(p)] < 0.5
      inpool_ok <- p[2] > 99 && p[length(p) - 1] < 1
      edge_txt <- sprintf("below=%.3f, at_min(best)=%.2f, at_max(worst)=%.2f, above=%.3f",
                          p[1], p[2], p[length(p) - 1], p[length(p)])
    }
    add(sprintf("%s 单调性（%s）", m,
                if (dir == "higher") "越大越好，百分位递增" else "越小越好，方向已反转，百分位递减"),
        mono_ok, sprintf("probes=%s", paste(round(p, 3), collapse = ", ")))
    add(sprintf("%s 边界：池外低值→0/高值→100（lower 反向）", m), edge_ok, edge_txt)
    add(sprintf("%s 池内极值位于期望端（near 0 / near 100）", m), inpool_ok, edge_txt)

    bnd_rows[[length(bnd_rows) + 1L]] <- tibble::tibble(
      metric = m, direction = dir, n = length(pv),
      pool_min = lo, pool_max = hi,
      pct_at_min = round(p[2], 2), pct_at_max = round(p[length(p) - 1], 2),
      pct_below = round(p[1], 3), pct_above = round(p[length(p)], 3)
    )
  }
  bnd_tbl <- dplyr::bind_rows(bnd_rows)

  # ---- ties / NA / 空输入 ----
  p_na <- metric_percentile(c(300, NA, 500), "hp", "perf")
  add("NA 输入保留位置并返回 NA",
      length(p_na) == 3L && is.na(p_na[2]) && !is.na(p_na[1]) && !is.na(p_na[3]), "")
  add("numeric(0) 输入 -> numeric(0)",
      identical(metric_percentile(numeric(0), "hp"), numeric(0)), "")
  p_avg <- metric_percentile(400, "hp", "perf")
  p_min <- metric_percentile(400, "hp", "perf", ties = "min")
  p_max <- metric_percentile(400, "hp", "perf", ties = "max")
  add("ties 参数：min ≤ average ≤ max", p_min <= p_avg && p_avg <= p_max,
      sprintf("min=%.3f, avg=%.3f, max=%.3f", p_min, p_avg, p_max))
  add("相同输入 -> 相同输出（确定性）",
      identical(metric_percentile(c(400, 400), "hp"),
                rep(metric_percentile(400, "hp"), 2)), "")

  # ---- 方向反转显式验证 ----
  for (m in c("spup", "weight")) {
    pv <- .ext_pool_values("perf", m)
    p <- metric_percentile(c(min(pv), max(pv)), m, "perf")
    add(sprintf("%s 方向反转正确（越小越好：池最小值得高分位）", m),
        p[1] > p[2], sprintf("pct(min)=%.3f > pct(max)=%.3f", p[1], p[2]))
  }

  # ---- 报错路径 ----
  err_bkmr <- tryCatch({ metric_percentile(35, "bkmr"); NA_character_ },
                       error = function(e) conditionMessage(e))
  add("bkmr 请求外部百分位 -> 清晰报错",
      !is.na(err_bkmr) && grepl("无可用观测", err_bkmr), err_bkmr)
  err_metric <- tryCatch({ metric_percentile(400, "not_a_metric"); NA_character_ },
                         error = function(e) conditionMessage(e))
  add("未知指标 -> 清晰报错", !is.na(err_metric) && grepl("未注册", err_metric), err_metric)
  err_pool <- tryCatch({ metric_percentile(400, "hp", pool = "bogus"); NA_character_ },
                       error = function(e) conditionMessage(e))
  add("未知池 -> 清晰报错", !is.na(err_pool) && grepl("未知的基准池", err_pool), err_pool)

  # ---- 合成坏行：解析失败必须记录并整行丢弃 ----
  syn <- tibble::tibble(
    car_id = c("ok_lbft", "bad_torque", "bad_hp", "ok_nm", "na_torque"),
    manufacturer = "Test", model = paste0("m", 1:5),
    year = "2020", body_style = "Coupe", drivetrain = "RWD", propulsion = "Petrol",
    power_hp = c("500", "500", "not-a-number", "500", "500"),
    torque = c("400 lb-ft", "not-a-torque", "400 lb-ft", "300 Nm", "NA"),
    top_speed_kmh = "300", `0_100_kmh_sec` = "3.5",
    curb_weight_lb = "3500", engine_displacement = "4.0"
  )
  syn_res <- .standardize_external(syn)
  sa <- syn_res$audit
  sd <- syn_res$data
  add("合成坏行：输入 5 行、解析失败 2 行、保留 3 行",
      sa$n_input_rows == 5L && sa$n_parse_failed_rows == 2L && nrow(sd) == 3L,
      sprintf("input=%d, failed=%d, retained=%d", sa$n_input_rows,
              sa$n_parse_failed_rows, nrow(sd)))
  add("合成坏行：失败字段/行号记录正确（torque 行2、power_hp 行3）",
      setequal(sa$parse_failures$field, c("torque", "power_hp")) &&
        setequal(sa$parse_failures$row, c(2L, 3L)),
      paste(sprintf("row%d:%s", sa$parse_failures$row, sa$parse_failures$field), collapse = ", "))
  add("合成坏行：坏行不进入结果（无 NA 垃圾行）",
      identical(sd$car_id, c("ok_lbft", "ok_nm", "na_torque")), "")
  add("合成：lb-ft 正确换算为 Nm、Nm 原样保留、'NA' 视为缺失",
      abs(sd$torque[1] - 400 * CFG$units$lbft_to_nm) < 1e-9 &&
        abs(sd$torque[2] - 300) < 1e-9 && is.na(sd$torque[3]),
      sprintf("torque = %s", paste(round(sd$torque, 3), collapse = ", ")))
  add("合成：坏行/缺失行不影响池标记逻辑（3 行均入 perf）",
      all(sd$pool_perf) && all(sd$pool_all), "")

  # ---- 辅助数据源 ----
  sc <- load_sportscars_aux()
  add("SportsCars：475 行 × 13 列", nrow(sc) == 475L && ncol(sc) == 13L,
      sprintf("%d × %d", nrow(sc), ncol(sc)))
  add("SportsCars：仅 spup 缺 24 个，其余字段无缺失",
      sum(is.na(sc$spup)) == 24L &&
        all(colSums(is.na(sc))[setdiff(names(sc), "spup")] == 0L),
      paste(sprintf("%s=%d", names(sc), colSums(is.na(sc))), collapse = ", "))
  add("SportsCars：max_power(kW) 已换算 hp（335 kW → 455.4 hp）",
      abs(max(sc$hp) - 335 * CFG$units$kw_to_hp) < 1e-6,
      sprintf("max hp=%.2f", max(sc$hp)))

  # ---- 我们 38 辆车在 perf 池的百分位（供报告；不强制文件存在）----
  our_path <- file.path(CFG$paths$derived, "our_cars.csv")
  our_summary <- NULL
  our_pct <- NULL
  if (file.exists(our_path)) {
    our <- readr::read_csv(our_path, show_col_types = FALSE, progress = FALSE)
    if (all(CFG$core_metrics %in% names(our)) && nrow(our) == 38L) {
      our_pct <- tibble::as_tibble(sapply(CFG$core_metrics, function(m) {
        metric_percentile(our[[m]], m, "perf")
      }))
      our_summary <- tibble::tibble(
        metric   = CFG$core_metrics,
        n_our    = nrow(our),
        pct_min  = apply(our_pct, 2, min),
        pct_p25  = apply(our_pct, 2, stats::quantile, 0.25),
        pct_med  = apply(our_pct, 2, stats::median),
        pct_p75  = apply(our_pct, 2, stats::quantile, 0.75),
        pct_max  = apply(our_pct, 2, max)
      )
      add("我们 38 辆车在 perf 池的百分位全部落在 (0, 100)",
          all(is.finite(as.matrix(our_pct))) && all(our_pct > 0) && all(our_pct < 100),
          "")
    }
  }

  out <- dplyr::bind_rows(checks)
  n_fail <- sum(!out$pass)

  if (isTRUE(verbose)) {
    cat("\n==================== 外部数据模块冒烟测试 ====================\n")
    for (i in seq_len(nrow(out))) {
      cat(sprintf("[%s] %s%s\n", ifelse(out$pass[i], "PASS", "FAIL"), out$check[i],
                  if (nzchar(out$detail[i])) paste0("  — ", out$detail[i]) else ""))
    }
    cat(sprintf("---- 共 %d 项：通过 %d，失败 %d ----\n", nrow(out),
                sum(out$pass), n_fail))

    cat("\n---- 百分位边界探针（perf 池，probes = 池最小-极差、最小、Q1、中位、Q3、最大、最大+极差）----\n")
    print(as.data.frame(bnd_tbl))

    if (!is.null(our_summary)) {
      cat("\n---- 我们 38 辆车在 perf 池的百分位范围（0–100，越大越好）----\n")
      print(as.data.frame(our_summary))
      beyond <- vapply(CFG$core_metrics, function(m) {
        pv <- .ext_pool_values("perf", m)
        dir <- CFG$metrics$direction[match(m, CFG$metrics$var)]
        v <- our[[m]]
        if (dir == "higher") sum(v > max(pv)) else sum(v < min(pv))
      }, integer(1))
      cat("超出池内 min/max 支撑的观测数：",
          paste(sprintf("%s=%d", names(beyond), beyond), collapse = "，"), "\n")
    }
  }

  if (n_fail > 0L) {
    stop("外部数据模块冒烟测试失败：", n_fail, " 项未通过。", call. = FALSE)
  }

  invisible(list(checks = out, boundary = bnd_tbl,
                 our_summary = our_summary, our_percentiles = our_pct))
}

# ---------------------------------------------------------------------
# 直接运行本脚本：解析 -> 审计 -> perf 参考 -> 导出汇总 -> 冒烟测试
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .log("02_external.R：外部数据标准化 / 基准池 / 百分位标尺")
  ext <- load_external_cars(refresh = TRUE)
  audit <- external_data_audit()

  cat("\n---- 量级筛选审计（按指标；n_violations_perf / era 为对应池内被筛数）----\n")
  print(as.data.frame(audit$screening))

  cat("\n---- perf 池百分位参考 ----\n")
  print(as.data.frame(percentile_reference("perf")))

  export_benchmark_summary()
  smoke <- run_external_smoke_tests(refresh = FALSE)
}
