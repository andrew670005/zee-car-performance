# =====================================================================
# 19_stratified_percentile.R — 车身类型分层百分位（口径缺陷修复）
# ---------------------------------------------------------------------
# 背景（已实测确认）：
#   * CFG$benchmark$perf$body_styles 只含 Coupe / Convertible / Hatchback /
#     Sedan / Wagon，按构造排除 SUV / Crossover；但 perf 池是当前主口径的
#     百分位校准池。自有 3 辆 SUV 因此被拿去和"不含 SUV 的性能车池"比，
#     得分只有 34–36，不是性能弱，而是校准池错配。
#   * 另有约 59% 的扩展车不在 perf 池内（纯外推），"合并集百分比"高度
#     依赖扩展集构成。
#
# 本模块的修复方案（只增不改，不动任何既有文件/契约）：
#   1) build_stratified_pool(): 从 load_external_cars() 构建 9 类乘用车
#      全车身的校准池（Petrol + 5 核心指标完整 + year>=2000 + hp 门槛）；
#      默认 min_hp=150（与 16 模块扩展集 strict 口径一致），并对照
#      hp>=150 / hp>=250 两档对分层样本量的影响。
#   2) stratified_percentile(): 在车辆所属"车身组"内计算 5 个核心指标的
#      百分位（方向同 CFG$metrics$direction，统一越大越好）。
#      车身组沿用 16_extended_dataset.R 的 .extd_body_group() 约定：
#          Crossover -> SUV/Crossover；Roadster/Targa -> Convertible；
#          其余 Coupe / Hatchback / Sedan / Wagon 保持；
#      即 9 个原始车身标签 -> 6 个车身组。原始层 n<30 的 Targa 并入
#      Convertible；若合并后的车身组仍 n<30（或池中该组缺失）则回退全池，
#      并在返回结果中标记 fallback=TRUE。
#   3) run_stratified_analysis(): 四个口径对比（固定同一套合并集权重，
#      只改变百分位校准口径，以隔离"池"与"分层"的效应）：
#         current_perf_unstrat : perf 池 + 不分层（现行主口径）
#         expanded_unstrat     : 含 SUV 全车身池 + 不分层（中间口径 A）
#         perf_strat           : perf 池 + 车身分层（中间口径 B；SUV 回退）
#         expanded_strat       : 含 SUV 全车身池 + 车身分层（新口径）
#      另加 hp>=250 的 expanded_unstrat_250 / expanded_strat_250 敏感性。
#   4) export_stratified(): 导出 stratified_*.csv 与最多 2 张 stratified_*.png。
#
# 口径含义（必须与旧口径分开写）：
#   * 不分层百分位 = "在性能车总体中的相对位置"；
#   * 分层百分位   = "在同车身类型（车身组）内的相对位置"；
#   两者回答不同问题，不是谁更对。若采用分层口径，综合分必须改称
#   "车身组内相对综合分"，不得与旧"综合分"混用/同表排名；分级切点需重算。
#
# 依赖：00_config.R / 01_data.R / 02_external.R / 03_scoring.R / 16 的
#        body_group 约定与 strict 合并表（只读）。不修改任何既有文件。
# 命名空间：所有 count() 写 dplyr::count()；所有 margin() 写 ggplot2::margin()。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---------------------------------------------------------------------
# 0. 定位项目根、加载共享契约（不覆盖调用方已加载的 CFG）
# ---------------------------------------------------------------------
.sp_locate_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && dir.exists(env)) return(normalizePath(env, winslash = "/"))
  cand <- character()
  ca <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", ca[grepl("^--file=", ca)])
  if (length(fa)) {
    cand <- c(cand, dirname(dirname(normalizePath(fa[1], winslash = "/", mustWork = FALSE))))
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:10) {
    cand <- c(cand, p)
    if (file.exists(file.path(p, "R", "00_config.R"))) break
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  for (cc in unique(cand)) {
    if (file.exists(file.path(cc, "R", "00_config.R"))) return(cc)
  }
  stop("19_stratified_percentile.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.sp_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

# ---------------------------------------------------------------------
# 常量：车身类型、车身组映射（沿用 16_extended_dataset.R 的 body_group）
# ---------------------------------------------------------------------
SP_BODY_STYLES <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon",
                    "SUV", "Crossover", "Roadster", "Targa")

SP_BODY_GROUP_MAP <- c(
  Coupe = "Coupe",
  Convertible = "Convertible",
  Hatchback = "Hatchback",
  Sedan = "Sedan",
  Wagon = "Wagon",
  SUV = "SUV/Crossover",
  Crossover = "SUV/Crossover",
  Roadster = "Convertible",
  Targa = "Convertible"
)

SP_GROUP_LEVELS <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon", "SUV/Crossover")

SP_GROUP_STYLES <- c(
  Coupe = "Coupe",
  Convertible = "Convertible | Roadster | Targa",
  Hatchback = "Hatchback",
  Sedan = "Sedan",
  Wagon = "Wagon",
  "SUV/Crossover" = "SUV | Crossover"
)

SP_MIN_STRATUM_N <- 30L
SP_NEW_POOL_HP   <- 150L
SP_SENS_POOL_HP  <- 250L

.sp_body_group <- function(x) {
  x <- as.character(x)
  out <- unname(SP_BODY_GROUP_MAP[x])
  out[is.na(x)] <- NA_character_
  out
}

.sp_direction <- function(metric) {
  d <- CFG$metrics$direction[match(metric, CFG$metrics$var)]
  if (length(d) != 1L || is.na(d)) stop("未注册的指标：", metric, call. = FALSE)
  d
}

.sp_require <- function() {
  if (!exists("CFG", inherits = TRUE)) stop("CFG 未加载：请先 source R/00_config.R。", call. = FALSE)
  need <- list(
    load_external_cars  = "02_external.R",
    build_benchmark_pool = "02_external.R",
    load_our_cars       = "01_data.R",
    weights_ensemble    = "03_scoring.R",
    score_weighted      = "03_scoring.R"
  )
  for (nm in names(need)) {
    if (!exists(nm, mode = "function", inherits = TRUE)) {
      f <- file.path(CFG$root, "R", need[[nm]])
      if (!file.exists(f)) stop("缺少依赖脚本：", f, call. = FALSE)
      source(f, encoding = "UTF-8")
    }
  }
  invisible(TRUE)
}

.sp_state <- new.env(parent = emptyenv())
.sp_state$merged <- NULL
.sp_state$merged_mtime <- NULL
.sp_state$schema <- NULL
.sp_state$fuel_flags <- NULL

# ---------------------------------------------------------------------
# 0.1 读取合并表：严格按 extended_dataset_schema.csv 的 readr_type 重设
#     factor（form: all/fr/mr/ff；level ordered A..G；category 两水平）
# ---------------------------------------------------------------------
.sp_schema <- function() {
  if (!is.null(.sp_state$schema)) return(.sp_state$schema)
  path <- file.path(CFG$paths$tables, "extended_dataset_schema.csv")
  if (!file.exists(path)) stop("缺少 extended_dataset_schema.csv：", path, call. = FALSE)
  s <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  .sp_state$schema <- s
  s
}

.sp_schema_col_types <- function(schema) {
  specs <- lapply(seq_len(nrow(schema)), function(i) {
    rt <- schema$r_type[i]
    if (identical(rt, "character")) return(readr::col_character())
    if (identical(rt, "integer")) return(readr::col_integer())
    if (identical(rt, "numeric")) return(readr::col_double())
    if (identical(rt, "logical")) return(readr::col_logical())
    if (rt %in% c("factor", "ordered")) {
      lv <- trimws(strsplit(as.character(schema$factor_levels[i]), " / ", fixed = TRUE)[[1]])
      return(readr::col_factor(levels = lv, ordered = identical(rt, "ordered")))
    }
    readr::col_guess()
  })
  names(specs) <- schema$column
  do.call(readr::cols, specs)
}

.sp_apply_schema <- function(df, schema = .sp_schema()) {
  df <- tibble::as_tibble(df)
  for (i in seq_len(nrow(schema))) {
    col <- schema$column[i]
    if (!col %in% names(df)) next
    rt <- schema$r_type[i]
    if (rt %in% c("factor", "ordered")) {
      lv <- trimws(strsplit(as.character(schema$factor_levels[i]), " / ", fixed = TRUE)[[1]])
      df[[col]] <- factor(as.character(df[[col]]), levels = lv, ordered = identical(rt, "ordered"))
    } else if (identical(rt, "numeric")) {
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    } else if (identical(rt, "integer")) {
      df[[col]] <- suppressWarnings(as.integer(df[[col]]))
    } else if (identical(rt, "logical")) {
      if (is.character(df[[col]])) df[[col]] <- as.logical(df[[col]])
    } else {
      df[[col]] <- as.character(df[[col]])
    }
  }
  df
}

.sp_read_merged_strict <- function() {
  path <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
  if (!file.exists(path)) stop("找不到合并数据：", path, call. = FALSE)
  mt <- as.numeric(file.mtime(path))
  if (!is.null(.sp_state$merged) && identical(.sp_state$merged_mtime, mt)) return(.sp_state$merged)
  schema <- .sp_schema()
  ct <- .sp_schema_col_types(schema)
  m <- readr::read_csv(path, col_types = ct, na = c("", "NA"),
                       progress = FALSE, show_col_types = FALSE)
  m <- .sp_apply_schema(tibble::as_tibble(m), schema)
  .sp_state$merged <- m
  .sp_state$merged_mtime <- mt
  m
}

.sp_fuel_flags <- function() {
  if (!is.null(.sp_state$fuel_flags)) return(.sp_state$fuel_flags)
  path <- file.path(CFG$paths$tables, "extended_dataset_fuel_flags.csv")
  if (!file.exists(path)) return(NULL)
  ff <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  .sp_state$fuel_flags <- ff
  ff
}

.sp_strict_ids <- function() {
  path <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
  if (!file.exists(path)) return(NULL)
  m <- .sp_read_merged_strict()
  as.character(m$car_id[m$source == "external"])
}

.sp_prepare_merged <- function(merged) {
  m <- tibble::as_tibble(merged)
  req <- c("Model", "source", "body_style", CFG$core_metrics)
  miss <- setdiff(req, names(m))
  if (length(miss)) stop("merged 缺少必要列：", paste(miss, collapse = ", "), call. = FALSE)
  if (all(c("form", "level", "category") %in% names(m))) {
    m <- .sp_apply_schema(m)
  }
  m$Model <- as.character(m$Model)
  m$source <- tolower(trimws(as.character(m$source)))
  if (anyNA(m$source) || !all(m$source %in% c("own", "external"))) {
    stop("merged$source 只能为 'own' / 'external'。", call. = FALSE)
  }
  if (sum(m$source == "own") != 38L) {
    stop("merged 中 source == 'own' 的观测数为 ", sum(m$source == "own"), "，预期 38。", call. = FALSE)
  }
  if (anyDuplicated(m$Model)) stop("merged$Model 存在重复，无法作为唯一键。", call. = FALSE)
  m$body_style <- as.character(m$body_style)
  if (anyNA(m$body_style) || any(!nzchar(m$body_style))) {
    stop("merged$body_style 存在缺失。", call. = FALSE)
  }
  for (v in CFG$core_metrics) m[[v]] <- suppressWarnings(as.numeric(m[[v]]))
  if (anyNA(m[, CFG$core_metrics, drop = FALSE])) {
    stop("merged 的核心指标存在缺失，无法评分。", call. = FALSE)
  }
  m$body_group <- .sp_body_group(m$body_style)
  if (anyNA(m$body_group)) {
    bad <- unique(m$body_style[is.na(m$body_group)])
    stop("merged$body_style 存在未登记车身类型：", paste(bad, collapse = ", "), call. = FALSE)
  }
  m
}

# ---------------------------------------------------------------------
# 0.2 基础工具：百分位、车身信息补齐、长表转宽表
# ---------------------------------------------------------------------
# 与 03_scoring.R 的 .empirical_percentile() / 02_external.R 的
# metric_percentile() 完全同口径：
#   p = 100 * (#{pool < v} + 0.5 * #{pool == v}) / n
#   direction == "lower" 时 p = 100 - p（统一为"越大越好"）
.sp_pct <- function(values, ref, direction = "higher") {
  ref <- ref[!is.na(ref)]
  n <- length(ref)
  if (n == 0L) return(rep(NA_real_, length(values)))
  pvs <- sort(ref)
  values <- as.numeric(values)
  less <- findInterval(values, pvs, left.open = TRUE) # #{pool < v}
  le   <- findInterval(values, pvs)                   # #{pool <= v}
  p <- 100 * (less + 0.5 * (le - less)) / n
  p[is.na(values)] <- NA_real_
  if (identical(direction, "lower")) p <- 100 - p
  p
}

# 敏感性：不按 16 模块的 6 车身组合并，而是 9 个原始车身标签分开；
# 仅把 n=22<30 的 Targa 并入 Roadster（相近敞篷跑车），SUV / Crossover 各自成层。
.sp_exact9_group <- function(x) {
  x <- as.character(x)
  out <- x
  out[x %in% c("Roadster", "Targa")] <- "Roadster/Targa"
  out
}

.sp_pct_exact9 <- function(cars, pool, metrics = CFG$core_metrics, min_n = SP_MIN_STRATUM_N) {
  cars <- .sp_ensure_body(cars)
  pool <- .sp_as_pool(pool)
  cars$exact_group <- .sp_exact9_group(cars$body_style)
  pool$exact_group <- .sp_exact9_group(pool$body_style)
  P <- matrix(NA_real_, nrow(cars), length(metrics), dimnames = list(NULL, metrics))
  for (mm in metrics) {
    dir <- .sp_direction(mm)
    pool_m <- pool[!is.na(pool[[mm]]), , drop = FALSE]
    pv <- pool_m[[mm]]
    p_un <- .sp_pct(cars[[mm]], pv, dir)
    for (g in unique(cars$exact_group)) {
      ref <- pv[pool_m$exact_group == g]
      idx <- which(cars$exact_group == g)
      if (length(ref) >= min_n) {
        P[idx, mm] <- .sp_pct(cars[[mm]][idx], ref, dir)
      } else {
        P[idx, mm] <- p_un[idx]
      }
    }
  }
  P
}

.sp_ensure_body <- function(cars) {
  cars <- tibble::as_tibble(cars)
  if (!"body_style" %in% names(cars)) cars$body_style <- NA_character_
  cars$body_style <- as.character(cars$body_style)
  need <- is.na(cars$body_style) | !nzchar(cars$body_style)
  if (any(need)) {
    if ("Model" %in% names(cars)) {
      m <- tryCatch(.sp_read_merged_strict(), error = function(e) NULL)
      if (!is.null(m)) {
        idx <- match(as.character(cars$Model), as.character(m$Model))
        cars$body_style[need] <- as.character(m$body_style)[idx[need]]
      }
    }
  }
  if (anyNA(cars$body_style) || any(!nzchar(cars$body_style))) {
    stop("cars 缺少 body_style，且无法从 merged_cars_strict.csv 按 Model 补齐。", call. = FALSE)
  }
  cars$body_group <- .sp_body_group(cars$body_style)
  cars
}

.sp_as_pool <- function(pool) {
  if (is.list(pool) && !is.data.frame(pool) && "pool" %in% names(pool)) pool <- pool$pool
  pool <- tibble::as_tibble(pool)
  if (!"body_style" %in% names(pool)) stop("pool 缺少 body_style 列。", call. = FALSE)
  pool$body_style <- as.character(pool$body_style)
  pool$body_group <- .sp_body_group(pool$body_style)
  pool
}

.sp_pct_wide <- function(long, value_col, models, metrics) {
  w <- long[, c("Model", "metric", value_col), drop = FALSE]
  w <- tidyr::pivot_wider(w, names_from = "metric", values_from = dplyr::all_of(value_col))
  idx <- match(models, w$Model)
  if (anyNA(idx)) stop("百分位长表与目标车辆 Model 不一致。", call. = FALSE)
  P <- as.matrix(w[idx, metrics, drop = FALSE])
  rownames(P) <- models
  P
}

# ---------------------------------------------------------------------
# 0.3 过滤流程与分层表
# ---------------------------------------------------------------------
.sp_filter_pool <- function(ext, min_hp, min_year, strict_ids, strict_fuel) {
  n0 <- nrow(ext)
  e1 <- ext[!is.na(ext$propulsion) & ext$propulsion == "Petrol", , drop = FALSE]
  n1 <- nrow(e1)
  e2 <- e1[stats::complete.cases(e1[, CFG$core_metrics, drop = FALSE]), , drop = FALSE]
  n2 <- nrow(e2)
  e3 <- e2[!is.na(e2$year) & e2$year >= min_year, , drop = FALSE]
  n3 <- nrow(e3)
  e4 <- e3[!is.na(e3$body_style) & e3$body_style %in% SP_BODY_STYLES, , drop = FALSE]
  n4 <- nrow(e4)
  e5 <- e4[!is.na(e4$hp) & e4$hp >= min_hp, , drop = FALSE]
  n5 <- nrow(e5)
  use_strict <- isTRUE(strict_fuel) && !is.null(strict_ids)
  e6 <- if (use_strict) e5[e5$car_id %in% strict_ids, , drop = FALSE] else e5
  n6 <- nrow(e6)

  steps <- tibble::tibble(
    step = c("input_external", "propulsion_petrol", "complete_core5", "year_min",
             "body_passenger", "hp_min", "strict_fuel_review", "final_pool"),
    rule = c("load_external_cars() 全部外部车",
             "propulsion == 'Petrol'",
             "5 个核心指标完整（hp/torque/maxsp/spup/weight）",
             sprintf("year >= %d", as.integer(min_year)),
             "9 类乘用车车身（排除 Truck/Van/缺失）",
             sprintf("hp >= %.0f", as.numeric(min_hp)),
             if (use_strict) "剔除误标 EV/混动 的 strict 复核（与 merged_cars_strict 一致）" else "未启用 strict 复核",
             "入池"),
    n_remaining = as.integer(c(n0, n1, n2, n3, n4, n5, n6, n6)),
    n_removed = as.integer(c(0, n0 - n1, n1 - n2, n2 - n3, n3 - n4, n4 - n5, n5 - n6, 0))
  )

  body_excluded <- e3[is.na(e3$body_style) | !e3$body_style %in% SP_BODY_STYLES, , drop = FALSE]
  body_excluded_counts <- if (nrow(body_excluded) > 0L) {
    tibble::tibble(body_style = ifelse(is.na(body_excluded$body_style), "(缺失)", body_excluded$body_style)) %>%
      dplyr::count(body_style, name = "n") %>%
      dplyr::arrange(dplyr::desc(n))
  } else {
    tibble::tibble(body_style = character(), n = integer())
  }

  list(pool = e6, pre_strict = e5, steps = steps,
       excluded_ids = setdiff(as.character(e5$car_id), as.character(e6$car_id)),
       body_excluded_counts = body_excluded_counts,
       use_strict = use_strict)
}

.sp_make_strata <- function(pool, min_stratum_n = SP_MIN_STRATUM_N) {
  pool <- .sp_as_pool(pool)
  metrics <- CFG$core_metrics

  n_g <- vapply(SP_GROUP_LEVELS, function(g) sum(pool$body_group == g), integer(1))
  avail <- lapply(SP_GROUP_LEVELS, function(g) {
    idx <- pool$body_group == g
    vapply(metrics, function(m) sum(!is.na(pool[[m]][idx])), integer(1))
  })
  avail <- do.call(rbind, avail)
  colnames(avail) <- paste0("n_", metrics)

  strata <- tibble::tibble(
    stratum = SP_GROUP_LEVELS,
    raw_body_styles = unname(SP_GROUP_STYLES[SP_GROUP_LEVELS]),
    n_pool = as.integer(n_g)
  )
  strata <- dplyr::bind_cols(strata, tibble::as_tibble(avail))
  raw_n <- table(factor(pool$body_style, levels = SP_BODY_STYLES))
  raw_small <- SP_BODY_STYLES[as.integer(raw_n) > 0L & as.integer(raw_n) < min_stratum_n]
  note <- vapply(SP_GROUP_LEVELS, function(g) {
    styles <- unlist(strsplit(unname(SP_GROUP_STYLES[g]), " \\| ", perl = TRUE))
    parts <- sprintf("%s=%d", styles, as.integer(raw_n[styles]))
    extra <- ""
    if (g == "SUV/Crossover") extra <- "；Crossover 按 16 模块 body_group 约定并入 SUV（同一细分市场）"
    if (g == "Convertible") {
      extra <- "；Roadster/Targa 按 16 模块 body_group 约定并入 Convertible"
      if ("Targa" %in% raw_small) extra <- paste0(extra, sprintf("；Targa n=%d<%d，触发小层合并", as.integer(raw_n["Targa"]), min_stratum_n))
    }
    paste0(paste(parts, collapse = " + "), extra)
  }, character(1))
  strata$note <- unname(note)
  strata$min_n_required <- as.integer(min_stratum_n)
  strata$pass_min_n <- strata$n_pool >= min_stratum_n
  strata$fallback <- !strata$pass_min_n
  strata$fallback_to <- ifelse(strata$fallback, "FULL_POOL", NA_character_)
  strata$share <- strata$n_pool / sum(strata$n_pool)
  strata$n_raw_styles <- vapply(SP_GROUP_LEVELS, function(g) {
    sum(vapply(unlist(strsplit(unname(SP_GROUP_STYLES[g]), " \\| ", perl = TRUE)), function(s) raw_n[s] > 0L, logical(1)))
  }, integer(1))
  strata$n_raw_styles_lt_min <- vapply(SP_GROUP_LEVELS, function(g) {
    ss <- unlist(strsplit(unname(SP_GROUP_STYLES[g]), " \\| ", perl = TRUE))
    sum(vapply(ss, function(s) raw_n[s] > 0L && raw_n[s] < min_stratum_n, logical(1)))
  }, integer(1))
  strata <- strata[, c("stratum", "raw_body_styles", "n_pool",
                       paste0("n_", metrics), "share", "min_n_required",
                       "pass_min_n", "fallback", "fallback_to", "note",
                       "n_raw_styles", "n_raw_styles_lt_min")]
  strata <- strata[order(-strata$n_pool, strata$stratum), , drop = FALSE]
  row.names(strata) <- NULL
  strata
}

.sp_body_counts <- function(pool, min_stratum_n = SP_MIN_STRATUM_N) {
  pool <- .sp_as_pool(pool)
  raw_n <- table(factor(pool$body_style, levels = SP_BODY_STYLES))
  out <- tibble::tibble(
    body_style = SP_BODY_STYLES,
    body_group = unname(SP_BODY_GROUP_MAP[SP_BODY_STYLES]),
    n = as.integer(raw_n)
  )
  out$share <- out$n / sum(out$n)
  out$lt_min_n <- out$n > 0L & out$n < min_stratum_n
  out$merge_rule <- dplyr::case_when(
    out$body_style == "Targa" ~ sprintf("n=%d<%d：并入 Convertible（相近车身）", out$n, min_stratum_n),
    out$body_style == "Crossover" ~ "按 16 模块 body_group 约定并入 SUV/Crossover",
    out$body_style == "Roadster" ~ "按 16 模块 body_group 约定并入 Convertible",
    TRUE ~ "原始车身层"
  )
  out
}

.sp_strict_excluded <- function(ext, ids) {
  if (length(ids) == 0L) {
    return(tibble::tibble(car_id = character(), manufacturer = character(), model = character(),
                          year = integer(), body_style = character(), hp = numeric(),
                          flag_type = character(), severity = character(), reason = character()))
  }
  ex <- ext[ext$car_id %in% ids, c("car_id", "manufacturer", "model", "year", "body_style", "hp"), drop = FALSE]
  ff <- .sp_fuel_flags()
  if (!is.null(ff) && all(c("car_id", "flag_type", "reason") %in% names(ff))) {
    ff2 <- ff[, intersect(c("car_id", "flag_type", "severity", "reason"), names(ff)), drop = FALSE]
    ex <- dplyr::left_join(ex, ff2, by = "car_id")
  } else {
    ex$flag_type <- NA_character_; ex$severity <- NA_character_; ex$reason <- NA_character_
  }
  tibble::as_tibble(ex)
}

# ---------------------------------------------------------------------
# 1. build_stratified_pool()
# ---------------------------------------------------------------------
build_stratified_pool <- function(min_hp = 150, min_year = 2000L, verbose = TRUE,
                                  min_stratum_n = SP_MIN_STRATUM_N,
                                  strict_fuel = TRUE) {
  .sp_require()
  min_hp <- as.numeric(min_hp)
  min_year <- as.integer(min_year)
  min_stratum_n <- as.integer(min_stratum_n)
  if (!is.finite(min_hp) || min_hp < 0) stop("min_hp 必须是非负数值。", call. = FALSE)
  if (!is.finite(min_year)) stop("min_year 必须是整数年份。", call. = FALSE)
  if (min_stratum_n < 2L) stop("min_stratum_n 至少为 2。", call. = FALSE)

  ext <- load_external_cars(refresh = FALSE)
  strict_ids <- if (isTRUE(strict_fuel)) .sp_strict_ids() else NULL
  if (isTRUE(strict_fuel) && is.null(strict_ids) && isTRUE(verbose)) {
    warning("未找到 merged_cars_strict.csv，strict_fuel 复核无法启用；将使用原始 Petrol 筛选。", call. = FALSE)
  }

  f <- .sp_filter_pool(ext, min_hp, min_year, strict_ids, strict_fuel)
  pool <- f$pool
  pool$body_group <- .sp_body_group(pool$body_style)
  strata <- .sp_make_strata(pool, min_stratum_n)
  body_counts <- .sp_body_counts(pool, min_stratum_n)
  excluded <- .sp_strict_excluded(ext, f$excluded_ids)

  # ---- hp>=150 / hp>=250 两档对照 ----
  thr_res <- lapply(c(SP_NEW_POOL_HP, SP_SENS_POOL_HP), function(hp) {
    ff <- .sp_filter_pool(ext, hp, min_year, strict_ids, strict_fuel)
    pp <- ff$pool
    pp$body_group <- .sp_body_group(pp$body_style)
    ss <- .sp_make_strata(pp, min_stratum_n)
    bc <- .sp_body_counts(pp, min_stratum_n)
    list(hp = hp, n = nrow(pp), strata = ss, body_counts = bc, flow = ff$steps,
         excluded_ids = ff$excluded_ids)
  })
  names(thr_res) <- c("hp150", "hp250")
  s150 <- thr_res$hp150$strata
  s250 <- thr_res$hp250$strata
  mcols <- paste0("n_", CFG$core_metrics)
  a <- s150[, c("stratum", "raw_body_styles", "n_pool", mcols), drop = FALSE]
  b <- s250[, c("stratum", "n_pool", mcols), drop = FALSE]
  names(a) <- c("stratum", "raw_body_styles", "n_150", paste0(mcols, "_150"))
  names(b) <- c("stratum", "n_250", paste0(mcols, "_250"))
  thr_tbl <- dplyr::left_join(a, b, by = "stratum")
  thr_tbl$share_150 <- thr_tbl$n_150 / sum(thr_tbl$n_150)
  thr_tbl$share_250 <- thr_tbl$n_250 / sum(thr_tbl$n_250)
  thr_tbl$delta_n <- thr_tbl$n_150 - thr_tbl$n_250
  thr_tbl$pct_change_150_vs_250 <- ifelse(thr_tbl$n_250 > 0,
                                          100 * thr_tbl$delta_n / thr_tbl$n_250, NA_real_)
  thr_tbl$pass_150 <- thr_tbl$n_150 >= min_stratum_n
  thr_tbl$pass_250 <- thr_tbl$n_250 >= min_stratum_n
  thr_tbl$min_n_required <- as.integer(min_stratum_n)
  thr_tbl <- thr_tbl[order(-thr_tbl$n_150, thr_tbl$stratum), , drop = FALSE]
  row.names(thr_tbl) <- NULL

  raw_a <- thr_res$hp150$body_counts[, c("body_style", "body_group", "n", "merge_rule"), drop = FALSE]
  names(raw_a)[names(raw_a) == "n"] <- "n_150"
  raw_b <- thr_res$hp250$body_counts[, c("body_style", "n"), drop = FALSE]
  names(raw_b)[names(raw_b) == "n"] <- "n_250"
  raw_thr <- dplyr::left_join(raw_a, raw_b, by = "body_style")
  raw_thr$min_n_required <- as.integer(min_stratum_n)
  raw_thr$lt_min_n_150 <- raw_thr$n_150 > 0L & raw_thr$n_150 < min_stratum_n
  raw_thr$lt_min_n_250 <- raw_thr$n_250 > 0L & raw_thr$n_250 < min_stratum_n

  # ---- 回退审计：原始层小样本合并；车身组 <min_n 才回退全池 ----
  fallback_rows <- list()
  for (hp in c(SP_NEW_POOL_HP, SP_SENS_POOL_HP)) {
    rt <- raw_thr
    ii <- which(rt$lt_min_n_150)
    if (hp == SP_SENS_POOL_HP) ii <- which(rt$lt_min_n_250)
    if (length(ii)) {
      for (i in ii) {
        fallback_rows[[length(fallback_rows) + 1L]] <- tibble::tibble(
          threshold = as.integer(hp), level = "raw_body_style",
          stratum = rt$body_style[i], n = as.integer(if (hp == SP_NEW_POOL_HP) rt$n_150[i] else rt$n_250[i]),
          min_n_required = as.integer(min_stratum_n),
          action = "merge_to_similar_body", target = rt$body_group[i],
          reason = sprintf("原始车身层 n<%d，按 16 模块 body_group 约定合并", min_stratum_n)
        )
      }
    }
  }
  grp_fb <- dplyr::bind_rows(
    s150 %>% dplyr::filter(fallback) %>% dplyr::transmute(
      threshold = 150L, level = "body_group", stratum, n = n_pool,
      min_n_required = min_n_required, action = "fallback_full_pool",
      target = "FULL_POOL", reason = "合并后车身组仍 n<min_n"),
    s250 %>% dplyr::filter(fallback) %>% dplyr::transmute(
      threshold = 250L, level = "body_group", stratum, n = n_pool,
      min_n_required = min_n_required, action = "fallback_full_pool",
      target = "FULL_POOL", reason = "合并后车身组仍 n<min_n")
  )
  fallback_tbl <- dplyr::bind_rows(fallback_rows, grp_fb)

  # ---- 审计 ----
  n_pool <- nrow(pool)
  audit <- list(
    rule = list(
      fuel = "propulsion == 'Petrol'",
      complete = paste0("5 个核心指标完整：", paste(CFG$core_metrics, collapse = ", ")),
      year_min = min_year,
      body_styles = SP_BODY_STYLES,
      hp_min = min_hp,
      strict_fuel = isTRUE(strict_fuel) && f$use_strict,
      `strict_fuel_note` = "strict 复核 = 与 data/derived/merged_cars_strict.csv 的外部车 car_id 对齐，剔除误标 EV/混动的 11 条",
      min_stratum_n = min_stratum_n,
      body_group_rule = "9 类原始车身 -> 6 个车身组：Crossover->SUV/Crossover；Roadster/Targa->Convertible；其余不变（沿用 16_extended_dataset.R .extd_body_group）",
      fallback_rule = "原始车身层 n<min_n 先并入相近车身组；合并后车身组仍 n<min_n 或池中缺失 -> 回退全池，fallback=TRUE"
    ),
    flow = f$steps,
    n_input = as.integer(nrow(ext)),
    n_pool = as.integer(n_pool),
    n_strata = as.integer(nrow(strata)),
    n_raw_body_styles = as.integer(sum(body_counts$n > 0L)),
    n_raw_small_strata = as.integer(sum(body_counts$n > 0L & body_counts$n < min_stratum_n)),
    n_fallback_full_pool = as.integer(sum(strata$fallback)),
    min_stratum_n_observed = as.integer(min(strata$n_pool)),
    max_stratum_n_observed = as.integer(max(strata$n_pool)),
    availability_note = "入池要求 5 个核心指标完整，故各车身组各指标可用 n 均等于该组 n_pool。",
    strata = strata,
    body_counts = body_counts,
    body_excluded_counts = f$body_excluded_counts,
    threshold_compare = thr_tbl,
    raw_body_threshold_compare = raw_thr,
    threshold_summary = tibble::tibble(
      threshold = c(150L, 250L),
      n_pool = c(thr_res$hp150$n, thr_res$hp250$n),
      n_strata = c(nrow(s150), nrow(s250)),
      min_stratum_n_observed = c(min(s150$n_pool), min(s250$n_pool)),
      max_stratum_n_observed = c(max(s150$n_pool), max(s250$n_pool)),
      n_strata_lt_min = c(sum(s150$fallback), sum(s250$fallback))
    ),
    fallbacks = fallback_tbl,
    strict = list(
      enabled = f$use_strict,
      n_strict_ids = if (is.null(strict_ids)) NA_integer_ else as.integer(length(strict_ids)),
      n_excluded = as.integer(length(f$excluded_ids)),
      excluded_ids = as.character(f$excluded_ids),
      excluded = excluded
    ),
    perf_pool = list(
      n_pool = as.integer(nrow(build_benchmark_pool(CFG$benchmark$primary))),
      body_styles = CFG$benchmark$perf$body_styles,
      n_suv_crossover = as.integer(sum(build_benchmark_pool(CFG$benchmark$primary)$body_style %in% c("SUV", "Crossover"))),
      note = "perf 池按构造不含 SUV/Crossover；perf_strat 对照中 SUV/Crossover 组 n=0，触发全池回退。"
    ),
    notes = c(
      "min_hp=150 为主口径新池（与 16 模块扩展集 strict 口径一致）；min_hp=250 作为性能车门槛敏感性。",
      "主池同时报告原始 Petrol 筛选 n 与 strict 复核后 n；两者差异为 11 条误标 EV/混动。",
      "逐指标可用 n 见 strata（因入池要求 5 指标完整，n_* 均等于 n_pool）。"
    )
  )

  if (isTRUE(verbose)) {
    .log("分层校准池（hp>=", min_hp, "）：n=", n_pool,
         "；车身组=", nrow(strata), "；最小层 n=", min(strata$n_pool),
         "；全池回退层=", sum(strata$fallback),
         "；strict 剔除=", length(f$excluded_ids))
  }
  list(pool = pool, strata = strata, audit = audit)
}

# ---------------------------------------------------------------------
# 2. stratified_percentile()
#    返回：Model, metric, pct_stratified, pct_unstratified, stratum,
#          stratum_n, fallback + 审计列
# ---------------------------------------------------------------------
stratified_percentile <- function(cars, pool, metrics = CFG$core_metrics, verbose = TRUE,
                                  min_n = SP_MIN_STRATUM_N) {
  .sp_require()
  cars <- tibble::as_tibble(cars)
  if (!"Model" %in% names(cars)) stop("cars 缺少 Model 列。", call. = FALSE)
  pool <- .sp_as_pool(pool)
  cars <- .sp_ensure_body(cars)
  min_n <- as.integer(min_n)
  if (!is.character(metrics) || length(metrics) < 1L || anyNA(metrics)) {
    stop("metrics 必须是非空指标名字符向量。", call. = FALSE)
  }
  miss_m <- setdiff(metrics, CFG$core_metrics)
  if (length(miss_m)) stop("metrics 只支持核心指标：", paste(miss_m, collapse = ", "), call. = FALSE)
  miss_c <- setdiff(metrics, names(cars)); miss_p <- setdiff(metrics, names(pool))
  if (length(miss_c) || length(miss_p)) {
    stop("cars/pool 缺少指标列：", paste(unique(c(miss_c, miss_p)), collapse = ", "), call. = FALSE)
  }
  if (!"body_group" %in% names(pool)) pool$body_group <- .sp_body_group(pool$body_style)

  n <- nrow(cars)
  res <- vector("list", length(metrics))
  for (j in seq_along(metrics)) {
    mm <- metrics[j]
    dir <- .sp_direction(mm)
    # 注意：perf 池各指标可用 n 不同（torque/maxsp/spup/weight 有缺失），
    # 必须先按该指标筛池，再按 body_group 取层内参考；否则 pv 短于
    # pool$body_group 会错位（会把某些车分到错误的层）。
    pool_m <- pool[!is.na(pool[[mm]]), , drop = FALSE]
    pv <- pool_m[[mm]]
    n_full <- length(pv)
    if (n_full == 0L) stop("池中指标 ", mm, " 无可用观测，无法计算百分位。", call. = FALSE)
    p_un <- .sp_pct(cars[[mm]], pv, dir)

    out <- tibble::tibble(
      Model = as.character(cars$Model),
      metric = rep(mm, n),
      pct_stratified = rep(NA_real_, n),
      pct_unstratified = p_un,
      stratum = rep(NA_character_, n),
      stratum_n = rep(NA_integer_, n),
      fallback = rep(FALSE, n),
      stratum_rule = rep(NA_character_, n),
      body_style = as.character(cars$body_style),
      body_group = as.character(cars$body_group),
      source = if ("source" %in% names(cars)) as.character(cars$source) else NA_character_,
      direction = rep(dir, n),
      pool_n = rep(as.integer(n_full), n),
      fallback_reason = rep(NA_character_, n),
      value = as.numeric(cars[[mm]])
    )

    groups <- unique(stats::na.omit(cars$body_group))
    for (g in groups) {
      ref <- pv[pool_m$body_group == g]
      n_g <- length(ref)
      idx <- which(!is.na(cars$body_group) & cars$body_group == g)
      if (n_g >= min_n) {
        out$pct_stratified[idx] <- .sp_pct(cars[[mm]][idx], ref, dir)
        out$stratum[idx] <- g
        out$stratum_n[idx] <- as.integer(n_g)
      } else {
        out$pct_stratified[idx] <- p_un[idx]
        out$stratum[idx] <- "FULL_POOL"
        out$stratum_n[idx] <- as.integer(n_full)
        out$fallback[idx] <- TRUE
        out$fallback_reason[idx] <- sprintf("stratum '%s' n=%d < min_n=%d; fallback to full pool", g, n_g, min_n)
      }
    }
    idx_na <- which(is.na(cars$body_group))
    if (length(idx_na)) {
      out$pct_stratified[idx_na] <- p_un[idx_na]
      out$stratum[idx_na] <- "FULL_POOL"
      out$stratum_n[idx_na] <- as.integer(n_full)
      out$fallback[idx_na] <- TRUE
      out$fallback_reason[idx_na] <- "unknown body_style; fallback to full pool"
    }
    rule <- rep("exact_body_group", n)
    rule[cars$body_style %in% c("Crossover", "Roadster")] <- "body_group_by_design"
    rule[cars$body_style == "Targa"] <- "small_n_merge"
    rule[out$fallback] <- "full_pool_fallback"
    out$stratum_rule <- rule
    res[[j]] <- out
  }

  out <- dplyr::bind_rows(res)
  out <- out[order(match(out$Model, cars$Model), match(out$metric, metrics)), , drop = FALSE]
  row.names(out) <- NULL
  if (isTRUE(verbose)) {
    .log("分层百分位：", n, " 辆 × ", length(metrics), " 指标；回退行=", sum(out$fallback),
         "（", if (sum(out$fallback) == 0L) "无" else paste(sprintf("%s=%d", names(table(out$stratum)), as.integer(table(out$stratum))), collapse = ", "), "）")
  }
  out
}

# =====================================================================
# 3. run_stratified_analysis()
# =====================================================================
SP_SCENARIO_KEYS <- c("current", "expanded_unstrat", "perf_strat", "expanded_strat",
                      "expanded_unstrat_250", "expanded_strat_250")

SP_SCENARIO_LABELS <- c(
  current              = "现行主口径（perf 池·不分层）",
  expanded_unstrat     = "中间口径 A（含 SUV 池·不分层）",
  perf_strat           = "中间口径 B（perf 池·车身分层对照）",
  expanded_strat       = "新口径（含 SUV 池·车身分层）",
  expanded_unstrat_250 = "敏感性（hp≥250 池·不分层）",
  expanded_strat_250   = "敏感性（hp≥250 池·车身分层）"
)

.sp_compare_table <- function(scores, keys, baseline = "current") {
  N <- nrow(scores)
  scopes <- list(
    own38    = scores$source == "own",
    external = scores$source == "external",
    all      = rep(TRUE, N)
  )
  rows <- list()
  for (k in keys) {
    score_k <- paste0("score_", k)
    rank_k  <- paste0("rank_", k)
    for (sc in names(scopes)) {
      ii <- scopes[[sc]]
      a <- scores[[paste0("score_", baseline)]][ii]
      b <- scores[[score_k]][ii]
      ra <- scores[[paste0("rank_", baseline)]][ii]
      rb <- scores[[rank_k]][ii]
      ds <- b - a
      dr <- rb - ra
      rows[[length(rows) + 1L]] <- tibble::tibble(
        scenario = k,
        scenario_label = unname(SP_SCENARIO_LABELS[k]),
        scope = sc,
        n = as.integer(sum(ii)),
        spearman_score = suppressWarnings(stats::cor(a, b, method = "spearman")),
        spearman_rank  = suppressWarnings(stats::cor(ra, rb, method = "spearman")),
        pearson_score  = suppressWarnings(stats::cor(a, b, method = "pearson")),
        mean_abs_delta_rank = mean(abs(dr)),
        max_abs_delta_rank  = max(abs(dr)),
        median_abs_delta_rank = stats::median(abs(dr)),
        p95_abs_delta_rank = as.numeric(stats::quantile(abs(dr), 0.95, names = FALSE)),
        mean_signed_delta_rank = mean(dr),
        mean_abs_delta_score = mean(abs(ds)),
        max_abs_delta_score  = max(abs(ds)),
        mean_signed_delta_score = mean(ds),
        n_rank_changed = as.integer(sum(dr != 0)),
        share_rank_changed = mean(dr != 0),
        n_rank_move_ge_100 = as.integer(sum(abs(dr) >= 100)),
        n_rank_move_ge_500 = as.integer(sum(abs(dr) >= 500))
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  out$scenario <- factor(out$scenario, levels = keys)
  out$scope <- factor(out$scope, levels = c("own38", "external", "all"))
  out <- out[order(out$scenario, out$scope), , drop = FALSE]
  out$scenario <- as.character(out$scenario)
  out$scope <- as.character(out$scope)
  row.names(out) <- NULL
  out
}

.sp_dispersion <- function(x, with_pairwise = TRUE) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0L) {
    return(tibble::tibble(n = 0L, mean = NA_real_, sd = NA_real_, min = NA_real_,
                          max = NA_real_, range = NA_real_, iqr = NA_real_,
                          mean_pairwise_abs_diff = NA_real_,
                          top1_top5_gap = NA_real_, top1_top10_gap = NA_real_,
                          top1_topN_gap = NA_real_))
  }
  s <- sort(x)
  pairwise <- NA_real_
  if (isTRUE(with_pairwise) && n > 1L && n <= 500L) {
    m <- outer(x, x, "-")
    pairwise <- mean(abs(m[upper.tri(m)]))
  }
  tibble::tibble(
    n = as.integer(n), mean = mean(x), sd = stats::sd(x), min = min(x), max = max(x),
    range = diff(range(x)), iqr = stats::IQR(x),
    mean_pairwise_abs_diff = pairwise,
    top1_top5_gap = if (n >= 5L) s[n] - s[n - 4L] else NA_real_,
    top1_top10_gap = if (n >= 10L) s[n] - s[n - 9L] else NA_real_,
    top1_topN_gap = s[n] - s[1]
  )
}

.sp_variance_decomp <- function(df, score_col) {
  y <- df[[score_col]]
  g <- df$body_group
  n <- length(y)
  gm <- mean(y)
  tab <- tibble::tibble(g = g, y = y) %>%
    dplyr::group_by(g) %>%
    dplyr::summarise(n = dplyr::n(), m = mean(y), v = stats::var(y), .groups = "drop")
  between <- sum(tab$n * (tab$m - gm)^2) / (n - 1)
  within  <- sum((tab$n - 1) * tab$v) / (n - 1)
  total   <- between + within
  tibble::tibble(
    n = as.integer(n), n_groups = as.integer(nrow(tab)),
    total_sd = sqrt(total), between_sd = sqrt(between), within_sd = sqrt(within),
    eta2 = between / total,
    mean_within_sd = mean(sqrt(tab$v)),
    min_within_sd = min(sqrt(tab$v)),
    max_within_sd = max(sqrt(tab$v))
  )
}

run_stratified_analysis <- function(cars, merged = NULL, verbose = TRUE,
                                    min_hp = SP_NEW_POOL_HP,
                                    min_stratum_n = SP_MIN_STRATUM_N,
                                    strict_fuel = TRUE, weights = NULL) {
  .sp_require()
  metrics <- CFG$core_metrics
  if (is.null(merged)) merged <- .sp_read_merged_strict()
  merged <- .sp_prepare_merged(merged)
  N <- nrow(merged); N_own <- sum(merged$source == "own")

  # ---- 自有车表：补 body_style / category / level（load_our_cars 无 body_style）----
  cars0 <- tibble::as_tibble(cars)
  if (!"Model" %in% names(cars0)) stop("cars 缺少 Model 列。", call. = FALSE)
  cars0$Model <- as.character(cars0$Model)
  idx_c <- match(cars0$Model, merged$Model)
  if (anyNA(idx_c)) stop("cars 中存在 merged 里没有的 Model。", call. = FALSE)
  if (!"body_style" %in% names(cars0)) cars0$body_style <- NA_character_
  cars0$body_style <- as.character(cars0$body_style)
  need_bs <- is.na(cars0$body_style) | !nzchar(cars0$body_style)
  cars0$body_style[need_bs] <- as.character(merged$body_style)[idx_c[need_bs]]
  for (cc in c("category", "level", "level_source", "car_id")) {
    if (!cc %in% names(cars0)) cars0[[cc]] <- merged[[cc]][idx_c]
  }
  cars0$source <- "own"
  cars0 <- .sp_ensure_body(cars0)
  own_models_m <- as.character(merged$Model[merged$source == "own"])
  if (!setequal(cars0$Model, own_models_m)) {
    stop("cars 与 merged 中 source=='own' 的 38 辆不一致。", call. = FALSE)
  }

  # ---- 池 ----
  p150 <- build_stratified_pool(min_hp = min_hp, min_year = 2000L, verbose = verbose,
                                min_stratum_n = min_stratum_n, strict_fuel = strict_fuel)
  p250 <- build_stratified_pool(min_hp = SP_SENS_POOL_HP, min_year = 2000L, verbose = verbose,
                                min_stratum_n = min_stratum_n, strict_fuel = strict_fuel)
  pperf <- build_benchmark_pool(CFG$benchmark$primary)
  pperf <- tibble::as_tibble(pperf)
  pperf$body_group <- .sp_body_group(pperf$body_style)

  # ---- 百分位长表（same formula, same direction）----
  long_perf <- stratified_percentile(merged, pperf, verbose = verbose, min_n = min_stratum_n)
  long_150  <- stratified_percentile(merged, p150$pool, verbose = verbose, min_n = min_stratum_n)
  long_250  <- stratified_percentile(merged, p250$pool, verbose = verbose, min_n = min_stratum_n)
  pct_own   <- stratified_percentile(cars0, p150$pool, verbose = verbose, min_n = min_stratum_n)

  P0 <- .sp_pct_wide(long_perf, "pct_unstratified", merged$Model, metrics)
  P1 <- .sp_pct_wide(long_150,  "pct_unstratified", merged$Model, metrics)
  P2 <- .sp_pct_wide(long_perf, "pct_stratified",   merged$Model, metrics)
  P3 <- .sp_pct_wide(long_150,  "pct_stratified",   merged$Model, metrics)
  P4 <- .sp_pct_wide(long_250,  "pct_unstratified", merged$Model, metrics)
  P5 <- .sp_pct_wide(long_250,  "pct_stratified",   merged$Model, metrics)
  Pm <- list(current = P0, expanded_unstrat = P1, perf_strat = P2,
             expanded_strat = P3, expanded_unstrat_250 = P4, expanded_strat_250 = P5)

  # ---- 权重：固定为 18 模块合并集 minmax 四法集成权重（不随校准口径变化）----
  ens <- NULL
  if (is.null(weights)) {
    ens <- weights_ensemble(P0, metrics = metrics, basis = "minmax", cars = merged, verbose = verbose)
    w <- ens$weights[metrics]
    w <- w / sum(w)
  } else {
    if (is.null(names(weights))) {
      if (length(weights) != length(metrics)) stop("weights 长度必须等于核心指标数。", call. = FALSE)
      names(weights) <- metrics
    }
    if (!all(metrics %in% names(weights))) stop("weights 缺少指标：", paste(setdiff(metrics, names(weights)), collapse = ", "), call. = FALSE)
    w <- as.numeric(weights[metrics]); names(w) <- metrics
    w <- w / sum(w)
  }

  # ---- 分数（固定权重 × 各口径百分位）----
  sc <- lapply(Pm, function(P) score_weighted(P, w))
  rk <- lapply(sc, function(s) as.integer(rank(-s, ties.method = "min")))
  names(sc) <- names(Pm); names(rk) <- names(Pm)

  # ---- 分组敏感性：9 个原始车身标签分开（SUV / Crossover 不合并；Targa->Roadster/Targa）
  #      用于回答“69–71 是否依赖 SUV+Crossover 合并”这一关键口径问题。
  P_exact9 <- .sp_pct_exact9(merged, p150$pool, metrics = metrics, min_n = min_stratum_n)
  s_exact9 <- as.numeric(score_weighted(P_exact9, w))
  r_exact9 <- as.integer(rank(-s_exact9, ties.method = "min"))

  # ---- 当前口径复现校验（vs 18 模块 merged_scores.csv）----
  repro <- list(available = FALSE)
  ms_path <- file.path(CFG$paths$tables, "merged_scores.csv")
  if (file.exists(ms_path)) {
    ms <- readr::read_csv(ms_path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
    im <- match(merged$Model, ms$Model)
    if (!anyNA(im)) {
      pct_ms <- sapply(metrics, function(mm) as.numeric(ms[[paste0("pct_", mm)]][im]))
      repro <- list(
        available = TRUE,
        n = as.integer(sum(!is.na(im))),
        max_abs_score_diff = max(abs(sc$current - as.numeric(ms$score[im]))),
        max_abs_pct_diff = max(abs(P0 - pct_ms)),
        rank_identical = identical(as.integer(rk$current), as.integer(ms$rank[im]))
      )
      if (isTRUE(verbose)) {
        .log("当前口径复现：max|Δscore|=", format(repro$max_abs_score_diff, scientific = TRUE, digits = 2),
             "；max|Δpct|=", format(repro$max_abs_pct_diff, scientific = TRUE, digits = 2),
             "；rank 完全一致=", repro$rank_identical)
      }
    }
  }

  # ---- 宽表：分数 + 名次（合并集 5,898 内名次，1=最高）----
  scores <- tibble::tibble(
    Model = merged$Model,
    source = merged$source,
    car_id = as.character(merged$car_id),
    manufacturer = as.character(merged$manufacturer),
    year = merged$year,
    body_style = merged$body_style,
    body_group = merged$body_group,
    category = merged$category,
    level = merged$level,
    is_own = merged$source == "own",
    is_suv = merged$body_style %in% c("SUV", "Crossover"),
    stratum_n = p150$strata$n_pool[match(merged$body_group, p150$strata$stratum)]
  )
  for (k in names(sc)) {
    scores[[paste0("score_", k)]] <- as.numeric(sc[[k]])
    scores[[paste0("rank_", k)]] <- as.integer(rk[[k]])
    scores[[paste0("rank_pct_", k)]] <- 100 * (1 - (rk[[k]] - 1) / (N - 1))
  }
  scores$delta_score_new <- scores$score_expanded_strat - scores$score_current
  scores$delta_rank_new <- scores$rank_expanded_strat - scores$rank_current
  scores$delta_rank_expanded_unstrat <- scores$rank_expanded_unstrat - scores$rank_current
  scores$delta_rank_perf_strat <- scores$rank_perf_strat - scores$rank_current
  # 9 原始车身分层敏感性（仅用于 SUV 分组稳健性；不进入四口径主表）
  scores$score_exact9 <- s_exact9
  scores$rank_exact9 <- r_exact9
  scores$rank_pct_exact9 <- 100 * (1 - (r_exact9 - 1) / (N - 1))

  # ---- 四口径 / 敏感性对比 ----
  main_keys <- c("current", "expanded_unstrat", "perf_strat", "expanded_strat")
  sens_keys <- c("expanded_unstrat_250", "expanded_strat_250")
  comparison <- .sp_compare_table(scores, main_keys)
  comparison_sensitivity <- .sp_compare_table(scores, sens_keys)

  # ---- 自有 38 辆影响表 ----
  own <- scores[scores$source == "own", , drop = FALSE]
  own <- own[order(own$rank_expanded_strat, own$Model), , drop = FALSE]
  own_impact <- tibble::tibble(
    Model = own$Model,
    category = own$category,
    level = own$level,
    body_style = own$body_style,
    body_group = own$body_group,
    is_suv = own$is_suv,
    stratum_n = own$stratum_n,
    score_current = own$score_current,
    rank_current = own$rank_current,
    rank_pct_current = own$rank_pct_current,
    score_expanded_unstrat = own$score_expanded_unstrat,
    rank_expanded_unstrat = own$rank_expanded_unstrat,
    score_perf_strat = own$score_perf_strat,
    rank_perf_strat = own$rank_perf_strat,
    score_expanded_strat = own$score_expanded_strat,
    rank_expanded_strat = own$rank_expanded_strat,
    rank_pct_expanded_strat = own$rank_pct_expanded_strat,
    score_expanded_unstrat_250 = own$score_expanded_unstrat_250,
    rank_expanded_unstrat_250 = own$rank_expanded_unstrat_250,
    score_expanded_strat_250 = own$score_expanded_strat_250,
    rank_expanded_strat_250 = own$rank_expanded_strat_250,
    delta_score_new = own$score_expanded_strat - own$score_current,
    delta_rank_new = own$rank_expanded_strat - own$rank_current,
    delta_score_expanded_unstrat = own$score_expanded_unstrat - own$score_current,
    delta_rank_expanded_unstrat = own$rank_expanded_unstrat - own$rank_current,
    delta_score_perf_strat = own$score_perf_strat - own$score_current,
    delta_rank_perf_strat = own$rank_perf_strat - own$rank_current,
    rank_own38_current = as.integer(rank(-own$score_current, ties.method = "min")),
    rank_own38_new = as.integer(rank(-own$score_expanded_strat, ties.method = "min"))
  )
  row.names(own_impact) <- NULL

  # ---- 3 辆自有 SUV 重点检查（对照 18 模块 69–71）----
  suv <- own[own$is_suv, , drop = FALSE]
  suv_check <- tibble::tibble(
    Model = suv$Model,
    body_style = suv$body_style,
    body_group = suv$body_group,
    stratum = "SUV/Crossover",
    stratum_n = suv$stratum_n,
    score_current = suv$score_current,
    rank_current = suv$rank_current,
    score_expanded_unstrat = suv$score_expanded_unstrat,
    rank_expanded_unstrat = suv$rank_expanded_unstrat,
    score_perf_strat = suv$score_perf_strat,
    rank_perf_strat = suv$rank_perf_strat,
    score_expanded_strat = suv$score_expanded_strat,
    rank_expanded_strat = suv$rank_expanded_strat,
    score_expanded_unstrat_250 = suv$score_expanded_unstrat_250,
    rank_expanded_unstrat_250 = suv$rank_expanded_unstrat_250,
    score_expanded_strat_250 = suv$score_expanded_strat_250,
    rank_expanded_strat_250 = suv$rank_expanded_strat_250,
    score_gain_new = suv$score_expanded_strat - suv$score_current,
    rank_gain_new = suv$rank_current - suv$rank_expanded_strat,
    recovered_69_71 = suv$score_expanded_strat >= 69 & suv$score_expanded_strat <= 71,
    score_exact9 = suv$score_exact9,
    rank_exact9 = suv$rank_exact9,
    rank_gain_exact9 = suv$rank_current - suv$rank_exact9,
    exact9_stratum = "SUV",
    exact9_stratum_n = 289L
  )
  ref_path <- file.path(CFG$paths$tables, "merged_suv_sensitivity.csv")
  if (file.exists(ref_path)) {
    ref18 <- readr::read_csv(ref_path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
    ralt <- ref18[ref18$scenario == "extended_external_suv_crossover", , drop = FALSE]
    rcur <- ref18[ref18$scenario == "primary_perf_pool", , drop = FALSE]
    suv_check$ref18_suv_alt_score <- ralt$score[match(suv_check$Model, ralt$Model)]
    suv_check$ref18_suv_alt_pct <- ralt$pct_vs_pool[match(suv_check$Model, ralt$Model)]
    suv_check$ref18_current_score <- rcur$score[match(suv_check$Model, rcur$Model)]
    suv_check$ref18_current_rank <- rcur$merged_rank[match(suv_check$Model, rcur$Model)]
    suv_check$ref18_match_abs <- abs(suv_check$score_expanded_strat - suv_check$ref18_suv_alt_score)
  } else {
    suv_check$ref18_suv_alt_score <- NA_real_
    suv_check$ref18_suv_alt_pct <- NA_real_
    suv_check$ref18_current_score <- NA_real_
    suv_check$ref18_current_rank <- NA_integer_
    suv_check$ref18_match_abs <- NA_real_
  }
  suv_check <- suv_check[order(-suv_check$score_expanded_strat, suv_check$Model), , drop = FALSE]
  row.names(suv_check) <- NULL

  # 分组敏感性：6 车身组（主口径）vs 9 原始车身（SUV 单独成层，Targa 并入 Roadster/Targa）
  suv_grouping_sensitivity <- dplyr::bind_rows(
    tibble::tibble(Model = suv_check$Model, grouping = "6 车身组（主口径：SUV+Crossover）",
                   stratum = "SUV/Crossover", stratum_n = suv_check$stratum_n,
                   score = suv_check$score_expanded_strat, rank = suv_check$rank_expanded_strat),
    tibble::tibble(Model = suv_check$Model, grouping = "9 原始车身（SUV 单独成层；Targa→Roadster/Targa）",
                   stratum = "SUV", stratum_n = suv_check$exact9_stratum_n,
                   score = suv_check$score_exact9, rank = suv_check$rank_exact9)
  )
  suv_grouping_sensitivity <- suv_grouping_sensitivity[order(suv_grouping_sensitivity$Model,
                                                              suv_grouping_sensitivity$grouping), , drop = FALSE]
  row.names(suv_grouping_sensitivity) <- NULL

  # ---- 归因：池效应 vs 分层效应（顺序分解；对 SUV，perf 分层回退=现行）----
  attr_scopes <- list(
    own38 = scores$source == "own",
    external5860 = scores$source == "external",
    all5898 = rep(TRUE, N),
    own_suv3 = scores$source == "own" & scores$is_suv,
    own_supercar24 = scores$source == "own" & as.character(scores$category) == "Supercar"
  )
  attribution <- dplyr::bind_rows(lapply(names(attr_scopes), function(scn) {
    ii <- attr_scopes[[scn]]
    m0 <- mean(scores$score_current[ii])
    m1 <- mean(scores$score_expanded_unstrat[ii])
    m2 <- mean(scores$score_perf_strat[ii])
    m3 <- mean(scores$score_expanded_strat[ii])
    tibble::tibble(
      scope = scn, n = as.integer(sum(ii)),
      mean_current = m0,
      mean_expanded_unstrat = m1,
      mean_perf_strat = m2,
      mean_expanded_strat = m3,
      pool_effect_unstrat = m1 - m0,
      strat_effect_expanded = m3 - m1,
      total_new_minus_current = m3 - m0,
      control_strat_effect_perf = m2 - m0,
      closure_error = (m3 - m0) - ((m1 - m0) + (m3 - m1))
    )
  }))

  # ---- 压缩效应 ----
  comp_scopes <- list(
    own_supercar = scores$source == "own" & as.character(scores$category) == "Supercar",
    own_all = scores$source == "own",
    external_all = scores$source == "external"
  )
  comp_disp <- dplyr::bind_rows(lapply(names(comp_scopes), function(scn) {
    ii <- comp_scopes[[scn]]
    with_pw <- scn != "external_all"
    dplyr::bind_rows(lapply(main_keys, function(k) {
      d <- .sp_dispersion(scores[[paste0("score_", k)]][ii], with_pairwise = with_pw)
      d$scope <- scn
      d$scenario <- k
      d$scenario_label <- unname(SP_SCENARIO_LABELS[k])
      d
    }))
  }))
  comp_disp <- comp_disp[, c("scope", "n", "scenario", "scenario_label", "mean", "sd", "min", "max",
                             "range", "iqr", "mean_pairwise_abs_diff", "top1_top5_gap",
                             "top1_top10_gap", "top1_topN_gap")]
  # 比率（相对 current）
  comp_disp <- comp_disp %>%
    dplyr::group_by(scope) %>%
    dplyr::mutate(
      sd_ratio_vs_current = sd / sd[scenario == "current"],
      range_ratio_vs_current = range / range[scenario == "current"],
      pairwise_ratio_vs_current = mean_pairwise_abs_diff / mean_pairwise_abs_diff[scenario == "current"],
      topN_gap_ratio_vs_current = top1_topN_gap / top1_topN_gap[scenario == "current"]
    ) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(scope, match(scenario, main_keys))

  var_scopes <- list(external_all = scores$source == "external", own_all = scores$source == "own")
  comp_var <- dplyr::bind_rows(lapply(names(var_scopes), function(scn) {
    ii <- var_scopes[[scn]]
    dplyr::bind_rows(lapply(main_keys, function(k) {
      d <- .sp_variance_decomp(scores[ii, , drop = FALSE], paste0("score_", k))
      d$scope <- scn; d$scenario <- k
      d$scenario_label <- unname(SP_SCENARIO_LABELS[k])
      d
    }))
  }))
  comp_var <- comp_var[, c("scope", "n", "n_groups", "scenario", "scenario_label", "total_sd",
                           "between_sd", "within_sd", "eta2", "mean_within_sd",
                           "min_within_sd", "max_within_sd")]

  comp_wg <- dplyr::bind_rows(lapply(main_keys, function(k) {
    scores %>%
      dplyr::filter(source == "external") %>%
      dplyr::group_by(body_group) %>%
      dplyr::summarise(
        n = dplyr::n(),
        mean = mean(.data[[paste0("score_", k)]]),
        sd = stats::sd(.data[[paste0("score_", k)]]),
        min = min(.data[[paste0("score_", k)]]),
        max = max(.data[[paste0("score_", k)]]),
        .groups = "drop"
      ) %>%
      dplyr::mutate(scenario = k, scenario_label = unname(SP_SCENARIO_LABELS[k])) %>%
      dplyr::select(body_group, n, scenario, scenario_label, mean, sd, min, max)
  }))
  comp_wg <- comp_wg[, c("body_group", "n", "scenario", "scenario_label", "mean", "sd", "min", "max")]
  comp_wg <- comp_wg[order(comp_wg$body_group, match(comp_wg$scenario, main_keys)), , drop = FALSE]

  compression <- list(dispersion = comp_disp, variance = comp_var,
                      within_group = comp_wg,
                      supercar = comp_disp[comp_disp$scope == "own_supercar", , drop = FALSE])
  row.names(compression$dispersion) <- NULL
  row.names(compression$variance) <- NULL
  row.names(compression$within_group) <- NULL

  # ---- 池成员关系（当前 vs 新口径）----
  ext_merged <- merged[merged$source == "external", , drop = FALSE]
  in150 <- ext_merged$car_id %in% p150$pool$car_id
  inperf <- ext_merged$car_id %in% pperf$car_id
  in250 <- ext_merged$car_id %in% p250$pool$car_id
  pool_membership <- tibble::tibble(
    pool = c("perf", "expanded_150", "expanded_250"),
    hp_min = c(250, 150, 250),
    n_pool = c(nrow(pperf), nrow(p150$pool), nrow(p250$pool)),
    n_external_in_pool = c(sum(inperf), sum(in150), sum(in250)),
    n_own_in_pool = c(0L, 0L, 0L),
    n_external_out_of_pool = c(sum(!inperf), sum(!in150), sum(!in250)),
    share_external_in_pool = c(mean(inperf), mean(in150), mean(in250)),
    note = c("现行主口径校准池；仅 2,376/5,860 扩展车在池内，其余 59.45% 为外推",
             "新口径校准池；5,860 辆 strict 外部车全部在池内（层内自校准）",
             "敏感性池；3,128/5,860 在池内")
  )

  # ---- 口径定义 / 建议 ----
  calibers <- tibble::tibble(
    key = SP_SCENARIO_KEYS,
    label = unname(SP_SCENARIO_LABELS[SP_SCENARIO_KEYS]),
    pool = c("perf 池（hp≥250；Coupe/Convertible/Hatchback/Sedan/Wagon）",
             "扩展全车身池（hp≥150；9 类→6 车身组）",
             "perf 池（hp≥250；5 类车身）",
             "扩展全车身池（hp≥150；9 类→6 车身组）",
             "扩展全车身池（hp≥250；9 类→6 车身组）",
             "扩展全车身池（hp≥250；9 类→6 车身组）"),
    hp_min = c(250, 150, 250, 150, 250, 250),
    body_scope = c("5 类性能车车身（不含 SUV/Crossover/Roadster/Targa）",
                   "全部 9 类乘用车车身", "5 类性能车车身",
                   "全部 9 类乘用车车身", "全部 9 类乘用车车身", "全部 9 类乘用车车身"),
    stratified = c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE),
    fallback = c("—", "—", "SUV/Crossover 组 n=0 → 全池回退（=现行）",
                 "无（6 组均 n≥30）", "—", "无（6 组均 n≥30）"),
    score_meaning = c(
      "在 perf 性能车总体中的相对位置；旧口径综合分（绝对性能标尺）",
      "在全乘用车池中的相对位置；未做车身校正",
      "在 perf 池内、同车身组内的相对位置；SUV 因无组而回退",
      "在同车身组内的相对位置；新口径综合分（车身组内相对标尺）",
      "在 hp≥250 性能车池中的相对位置；未做车身校正",
      "在 hp≥250 性能车池中、同车身组内的相对位置"
    ),
    comparable_to_current = c("基准", "否", "否", "否", "否", "否"),
    intended_use = c(
      "跨车身类型的绝对性能比较、与既有评分/分级衔接",
      "观察扩池（含 SUV/普通车）对分数的影响；不建议单独作最终口径",
      "识别“分层”本身的影响（对照；SUV 回退）",
      "同一车身细分市场内比强弱、购车选型、竞品定位",
      "性能车范围内的绝对位置（不含普通家用车）",
      "性能车范围内的同级比较（更严格的性能门槛）"
    )
  )
  recommendations <- tibble::tibble(
    use_case = c(
      "绝对性能评价 / 跨车身类型比较 / 与既有报告和分级衔接",
      "同一车身细分市场内比强弱 / 购车选型 / 竞品定位",
      "性能车范围内的同级比较（排除普通家用车）",
      "只看一台 SUV 的“绝对性能”",
      "正式报告若采用分层口径",
      "确认 SUV 的“恢复”是否稳健"
    ),
    recommended = c(
      "现行 current_perf_unstrat 为主（仅 5 类性能车车身）；SUV 不得沿用 34–36，另附同级（SUV/Crossover）参照并明确标注",
      "expanded_strat（新口径，hp≥150）；辅以 hp≥250 敏感性",
      "expanded_strat_250（hp≥250 分层）",
      "不要用 69–71 当作绝对性能；报告原值，或报告在 hp≥250 性能 SUV/Crossover 池中的位置（58–61）",
      "必须改名为“车身组内相对综合分”，重算分级切点；严禁与旧综合分同表混排",
      "并列报告 6 车身组（SUV+Crossover）与 9 原始车身（SUV 单独）两套结果"
    ),
    rationale = c(
      "新口径与现行分数排序 Spearman 仅 0.74（自有）/ 0.74（外部），平均名次变动 414/969 位；两者不是同一把尺子。现行主口径对 5 类性能车车身保留跨车身可比性，但按构造不含 SUV，故 SUV 的 34–36 是池错配、不能当绝对性能",
      "分层分数回答“同级里排第几”：在 6 车身组（SUV+Crossover 合并）下 3 辆 SUV 从 34–36 到 69–71（#2004–2106 → #1033–1155）；但 GLE 会排在 911 Carrera 4S 之前，不能解读为绝对性能。注意：若按 9 个原始车身严格分层（SUV 单独成层 n=289），3 辆 SUV 仅 56.7–59.3（#2051–2289），说明 69–71 依赖 SUV/Crossover 合并口径",
      "门槛从 150 提到 250 后，3 辆 SUV 为 58.3–60.9（#1033–1153），仍远高于旧 34–36；6 组最小 n=171，统计上可行",
      "69–71 是 SUV/Crossover 细分内的相对位置（hp≥150 池）；hp≥250 分层只有 58–61，说明该数值对门槛与分层定义敏感",
      "层内百分位把各车身组均值拉到 50；综合分不再是“性能车总体绝对分”，旧分级切点/档位不可直接沿用",
      "69–71 只在 SUV+Crossover 合并时出现；SUV 单独成层（n=289）为 56.7–59.3、名次 #2051–2289，与旧口径接近；恢复幅度对分组高度敏感"
    )
  )

  # ---- 关键摘要 ----
  new_cmp <- comparison[comparison$scenario == "expanded_strat", , drop = FALSE]
  getcmp <- function(sc, col) new_cmp[[col]][new_cmp$scope == sc]
  disp_sc <- comp_disp[comp_disp$scope == "own_supercar", , drop = FALSE]
  dcur <- disp_sc[disp_sc$scenario == "current", , drop = FALSE]
  dnew <- disp_sc[disp_sc$scenario == "expanded_strat", , drop = FALSE]
  dun <- disp_sc[disp_sc$scenario == "expanded_unstrat", , drop = FALSE]
  vcur <- comp_var[comp_var$scope == "external_all" & comp_var$scenario == "current", , drop = FALSE]
  vnew <- comp_var[comp_var$scope == "external_all" & comp_var$scenario == "expanded_strat", , drop = FALSE]
  suv_mean_cur <- mean(suv_check$score_current)
  suv_mean_new <- mean(suv_check$score_expanded_strat)

  kv <- function(section, key, value) {
    tibble::tibble(section = section, key = key, value = as.character(value))
  }
  sm_tbl <- dplyr::bind_rows(
    kv("data", "n_own", N_own),
    kv("data", "n_external", N - N_own),
    kv("data", "n_merged", N),
    kv("pool", "perf_pool_n", nrow(pperf)),
    kv("pool", "expanded_150_n", nrow(p150$pool)),
    kv("pool", "expanded_250_n", nrow(p250$pool)),
    kv("pool", "expanded_150_strata", nrow(p150$strata)),
    kv("pool", "expanded_250_strata", nrow(p250$strata)),
    kv("pool", "expanded_150_min_stratum_n", min(p150$strata$n_pool)),
    kv("pool", "expanded_250_min_stratum_n", min(p250$strata$n_pool)),
    kv("pool", "expanded_150_full_pool_fallbacks", sum(p150$strata$fallback)),
    kv("pool", "raw_targa_n_150", p150$audit$raw_body_threshold_compare$n_150[p150$audit$raw_body_threshold_compare$body_style == "Targa"]),
    kv("pool", "strict_excluded_150", p150$audit$strict$n_excluded),
    kv("pool", "strict_excluded_250", p250$audit$strict$n_excluded),
    kv("pool", "perf_pool_suv_crossover", sum(pperf$body_style %in% c("SUV", "Crossover"))),
    kv("pool", "perf_strat_fallback_rows", sum(long_perf$fallback)),
    kv("pool", "external_in_perf_pool", sum(inperf)),
    kv("pool", "external_in_expanded_150", sum(in150)),
    kv("pool", "share_external_in_perf_pool", sprintf("%.4f", mean(inperf))),
    kv("weights", "hp", sprintf("%.6f", w["hp"])),
    kv("weights", "torque", sprintf("%.6f", w["torque"])),
    kv("weights", "maxsp", sprintf("%.6f", w["maxsp"])),
    kv("weights", "spup", sprintf("%.6f", w["spup"])),
    kv("weights", "weight", sprintf("%.6f", w["weight"])),
    kv("reproduction", "max_abs_score_diff", if (isTRUE(repro$available)) format(repro$max_abs_score_diff, scientific = TRUE, digits = 2) else NA_character_),
    kv("reproduction", "max_abs_pct_diff", if (isTRUE(repro$available)) format(repro$max_abs_pct_diff, scientific = TRUE, digits = 2) else NA_character_),
    kv("reproduction", "rank_identical", if (isTRUE(repro$available)) repro$rank_identical else NA),
    kv("comparison", "own_spearman_score", sprintf("%.4f", getcmp("own38", "spearman_score"))),
    kv("comparison", "own_mean_abs_delta_rank", sprintf("%.1f", getcmp("own38", "mean_abs_delta_rank"))),
    kv("comparison", "own_max_abs_delta_rank", sprintf("%.0f", getcmp("own38", "max_abs_delta_rank"))),
    kv("comparison", "external_spearman_score", sprintf("%.4f", getcmp("external", "spearman_score"))),
    kv("comparison", "external_mean_abs_delta_rank", sprintf("%.1f", getcmp("external", "mean_abs_delta_rank"))),
    kv("comparison", "external_max_abs_delta_rank", sprintf("%.0f", getcmp("external", "max_abs_delta_rank"))),
    kv("suv", "models", paste(suv_check$Model, collapse = "; ")),
    kv("suv", "score_current", paste(sprintf("%s=%.2f", suv_check$Model, suv_check$score_current), collapse = "; ")),
    kv("suv", "score_new_expanded_strat", paste(sprintf("%s=%.2f", suv_check$Model, suv_check$score_expanded_strat), collapse = "; ")),
    kv("suv", "rank_current", paste(sprintf("%s=%d", suv_check$Model, suv_check$rank_current), collapse = "; ")),
    kv("suv", "rank_new", paste(sprintf("%s=%d", suv_check$Model, suv_check$rank_expanded_strat), collapse = "; ")),
    kv("suv", "mean_gain", sprintf("%.2f", suv_mean_new - suv_mean_cur)),
    kv("suv", "recovered_69_71", all(suv_check$recovered_69_71)),
    kv("suv", "ref18_match_max_abs", if (all(is.na(suv_check$ref18_match_abs))) NA_character_ else sprintf("%.2e", max(suv_check$ref18_match_abs, na.rm = TRUE))),
    kv("suv", "scores_250_strat", paste(sprintf("%s=%.2f", suv_check$Model, suv_check$score_expanded_strat_250), collapse = "; ")),
    kv("suv", "scores_exact9", paste(sprintf("%s=%.2f", suv_check$Model, suv_check$score_exact9), collapse = "; ")),
    kv("suv", "ranks_exact9", paste(sprintf("%s=%d", suv_check$Model, suv_check$rank_exact9), collapse = "; ")),
    kv("suv", "exact9_stratum_n", 289L),
    kv("compression", "supercar_sd_current", sprintf("%.3f", dcur$sd)),
    kv("compression", "supercar_sd_new", sprintf("%.3f", dnew$sd)),
    kv("compression", "supercar_sd_pct_change", sprintf("%.1f%%", 100 * (dnew$sd / dcur$sd - 1))),
    kv("compression", "supercar_range_current", sprintf("%.3f", dcur$range)),
    kv("compression", "supercar_range_new", sprintf("%.3f", dnew$range)),
    kv("compression", "supercar_range_pct_change", sprintf("%.1f%%", 100 * (dnew$range / dcur$range - 1))),
    kv("compression", "supercar_mean_pairwise_current", sprintf("%.3f", dcur$mean_pairwise_abs_diff)),
    kv("compression", "supercar_mean_pairwise_new", sprintf("%.3f", dnew$mean_pairwise_abs_diff)),
    kv("compression", "supercar_mean_pairwise_pct_change", sprintf("%.1f%%", 100 * (dnew$mean_pairwise_abs_diff / dcur$mean_pairwise_abs_diff - 1))),
    kv("compression", "supercar_top1_top5_gap_current", sprintf("%.3f", dcur$top1_top5_gap)),
    kv("compression", "supercar_top1_top5_gap_new", sprintf("%.3f", dnew$top1_top5_gap)),
    kv("compression", "supercar_top1_top10_gap_current", sprintf("%.3f", dcur$top1_top10_gap)),
    kv("compression", "supercar_top1_top10_gap_new", sprintf("%.3f", dnew$top1_top10_gap)),
    kv("compression", "supercar_sd_expanded_unstrat", sprintf("%.3f", dun$sd)),
    kv("compression", "external_eta2_current", sprintf("%.3f", vcur$eta2)),
    kv("compression", "external_eta2_new", sprintf("%.3f", vnew$eta2)),
    kv("compression", "external_total_sd_current", sprintf("%.3f", vcur$total_sd)),
    kv("compression", "external_total_sd_new", sprintf("%.3f", vnew$total_sd)),
    kv("attribution", "suv_pool_effect_unstrat", sprintf("%.2f", attribution$pool_effect_unstrat[attribution$scope == "own_suv3"])),
    kv("attribution", "suv_strat_effect_expanded", sprintf("%.2f", attribution$strat_effect_expanded[attribution$scope == "own_suv3"])),
    kv("attribution", "suv_total_effect", sprintf("%.2f", attribution$total_new_minus_current[attribution$scope == "own_suv3"])),
    kv("attribution", "suv_control_strat_effect_perf", sprintf("%.2f", attribution$control_strat_effect_perf[attribution$scope == "own_suv3"]))
  )

  summary_list <- list(
    n_own = as.integer(N_own), n_external = as.integer(N - N_own), n_merged = as.integer(N),
    pool = list(perf = nrow(pperf), expanded_150 = nrow(p150$pool), expanded_250 = nrow(p250$pool),
                strata_150 = nrow(p150$strata), strata_250 = nrow(p250$strata),
                min_stratum_150 = min(p150$strata$n_pool), min_stratum_250 = min(p250$strata$n_pool),
                full_pool_fallbacks_150 = sum(p150$strata$fallback),
                raw_targa_n_150 = p150$audit$raw_body_threshold_compare$n_150[p150$audit$raw_body_threshold_compare$body_style == "Targa"]),
    weights = w,
    current_reproduction = repro,
    comparison = comparison,
    comparison_sensitivity = comparison_sensitivity,
    suv = list(scores_current = stats::setNames(suv_check$score_current, suv_check$Model),
               scores_new = stats::setNames(suv_check$score_expanded_strat, suv_check$Model),
               ranks_current = stats::setNames(suv_check$rank_current, suv_check$Model),
               ranks_new = stats::setNames(suv_check$rank_expanded_strat, suv_check$Model),
               scores_exact9 = stats::setNames(suv_check$score_exact9, suv_check$Model),
               ranks_exact9 = stats::setNames(suv_check$rank_exact9, suv_check$Model),
               exact9_stratum_n = 289L,
               mean_gain = suv_mean_new - suv_mean_cur,
               recovered_69_71 = all(suv_check$recovered_69_71),
               ref18_match_max_abs = if (all(is.na(suv_check$ref18_match_abs))) NA_real_ else max(suv_check$ref18_match_abs, na.rm = TRUE)),
    compression = list(supercar = compression$supercar,
                       external_variance = comp_var[comp_var$scope == "external_all", , drop = FALSE]),
    attribution = attribution,
    recommendation = recommendations,
    calibers = calibers,
    table = sm_tbl
  )

  res <- list(
    pool = p150$pool,
    strata = p150$strata,
    pct_own = pct_own,
    pct_merged = long_150,
    comparison = comparison,
    own_impact = own_impact,
    summary = summary_list,
    # 额外审计/导出产物
    audit = p150$audit,
    audit_250 = p250$audit,
    pools = list(expanded_150 = p150, expanded_250 = p250,
                 perf = list(pool = pperf, n = nrow(pperf))),
    pct_perf = long_perf,
    pct_250 = long_250,
    scores = scores,
    comparison_sensitivity = comparison_sensitivity,
    suv_check = suv_check,
    suv_grouping_sensitivity = suv_grouping_sensitivity,
    compression = compression,
    attribution = attribution,
    rank_movers = own_impact %>%
      dplyr::arrange(dplyr::desc(abs(delta_rank_new)), Model) %>%
      dplyr::slice_head(n = 20) %>%
      dplyr::select(Model, body_group, score_current, score_expanded_strat,
                    rank_current, rank_expanded_strat, delta_rank_new, delta_score_new),
    pool_membership = pool_membership,
    calibers = calibers,
    recommendations = recommendations,
    weights = w,
    weights_by_method = if (!is.null(ens)) ens$by_method else NULL,
    reproduction = repro,
    matrices = Pm,
    cars_prepared = cars0,
    cars_input = tibble::as_tibble(cars),
    merged_prepared = merged
  )

  res$smoke <- run_stratified_smoke_tests(res)
  res$summary$smoke_n_pass <- sum(res$smoke$pass)
  res$summary$smoke_n_fail <- sum(!res$smoke$pass)
  if (isTRUE(verbose)) {
    .log("四口径对比（新 vs 现行）：自有 38 辆 rho=", sprintf("%.3f", getcmp("own38", "spearman_score")),
         "，平均|Δ名次|=", sprintf("%.1f", getcmp("own38", "mean_abs_delta_rank")),
         "；外部 5,860 rho=", sprintf("%.3f", getcmp("external", "spearman_score")),
         "，平均|Δ名次|=", sprintf("%.1f", getcmp("external", "mean_abs_delta_rank")))
    .log("3 辆自有 SUV 新口径：", paste(sprintf("%s %.2f (#%d)", suv_check$Model, suv_check$score_expanded_strat, suv_check$rank_expanded_strat), collapse = "；"),
         "；旧口径 ", paste(sprintf("%.2f", suv_check$score_current), collapse = "/"))
    .log("冒烟测试：", sum(res$smoke$pass), " 通过 / ", sum(!res$smoke$pass), " 失败")
  }
  res
}

# =====================================================================
# 4. run_stratified_smoke_tests()
# =====================================================================
run_stratified_smoke_tests <- function(res) {
  .sp_require()
  checks <- list()
  add <- function(name, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check = name, pass = isTRUE(ok), detail = as.character(detail))
  }
  metrics <- CFG$core_metrics
  scores <- res$scores
  N <- nrow(scores)
  p150 <- res$pools$expanded_150
  p250 <- res$pools$expanded_250
  pperf <- res$pools$perf$pool

  # ---- 1) 数据规模与复现 ----
  add("merged = 38 own + 5,860 external = 5,898", N == 5898L && sum(scores$source == "own") == 38L &&
        sum(scores$source == "external") == 5860L, sprintf("N=%d", N))
  add("当前口径分数精确复现 18 模块 merged_scores.csv",
      isTRUE(res$reproduction$available) && res$reproduction$max_abs_score_diff < 1e-9,
      sprintf("max|Δscore|=%.2e", res$reproduction$max_abs_score_diff))
  add("当前口径名次与 18 模块完全一致", isTRUE(res$reproduction$rank_identical),
      sprintf("rank_identical=%s", res$reproduction$rank_identical))
  add("当前口径百分位与 merged_scores.csv 的 pct_* 一致",
      res$reproduction$max_abs_pct_diff < 1e-9,
      sprintf("max|Δpct|=%.2e", res$reproduction$max_abs_pct_diff))

  # ---- 2) 池规模 / 阈值对照 / strict ----
  add("hp≥150 分层池 n = 5,860；hp≥250 敏感性池 n = 3,128；perf 池 n = 3,537",
      nrow(p150$pool) == 5860L && nrow(p250$pool) == 3128L && nrow(pperf) == 3537L,
      sprintf("150=%d, 250=%d, perf=%d", nrow(p150$pool), nrow(p250$pool), nrow(pperf)))
  add("strict 复核：150 剔除 11 条误标 EV/混动；250 剔除 9 条",
      p150$audit$strict$n_excluded == 11L && p250$audit$strict$n_excluded == 9L &&
        p150$audit$n_pool == 5860L,
      sprintf("150 ex=%d, 250 ex=%d", p150$audit$strict$n_excluded, p250$audit$strict$n_excluded))
  add("原始 9 类乘用车 -> 6 个车身组；150 池 6 组、每层 n≥30", nrow(p150$strata) == 6L &&
        all(p150$strata$n_pool >= 30L) && all(p150$strata$pass_min_n),
      paste(sprintf("%s=%d", p150$strata$stratum, p150$strata$n_pool), collapse = ", "))
  add("250 池 6 组、每层 n≥30", nrow(p250$strata) == 6L && all(p250$strata$n_pool >= 30L),
      paste(sprintf("%s=%d", p250$strata$stratum, p250$strata$n_pool), collapse = ", "))
  add("主池各车身组各指标可用 n = n_pool（5 指标完整入池）",
      all(as.matrix(p150$strata[, paste0("n_", metrics)]) == p150$strata$n_pool),
      sprintf("6 组 × 5 指标均相等；min n=%d", min(p150$strata$n_pool)))
  add("Targa n=22<30 触发相近车身合并（并入 Convertible，组 n=874）",
      p150$audit$raw_body_threshold_compare$n_150[p150$audit$raw_body_threshold_compare$body_style == "Targa"] == 22L &&
        p150$strata$n_pool[p150$strata$stratum == "Convertible"] == 874L &&
        any(p150$audit$fallbacks$stratum == "Targa" & p150$audit$fallbacks$action == "merge_to_similar_body"),
      "Targa=22 -> Convertible (708+144+22=874)")
  add("主池 6 个车身组均 ≥30，无全池回退", sum(p150$strata$fallback) == 0L &&
        sum(res$pct_merged$fallback) == 0L,
      sprintf("group fallback=%d; pct fallback rows=%d", sum(p150$strata$fallback), sum(res$pct_merged$fallback)))
  add("perf 对照池无 SUV/Crossover 组 -> 1,379 辆（6,895 行）全池回退",
      sum(pperf$body_style %in% c("SUV", "Crossover")) == 0L &&
        sum(res$pct_perf$fallback) == 6895L &&
        all(res$pct_perf$body_group[res$pct_perf$fallback] == "SUV/Crossover"),
      sprintf("fallback rows=%d = 1379 辆 × 5 指标", sum(res$pct_perf$fallback)))
  add("新池覆盖全部 5,860 辆扩展车（层内自校准）；perf 池仅覆盖 2,376 辆（40.55%）",
      all(res$pool_membership$n_external_in_pool[res$pool_membership$pool == "expanded_150"] == 5860L) &&
        res$pool_membership$n_external_in_pool[res$pool_membership$pool == "perf"] == 2376L,
      sprintf("new=5860/5860; perf=2376/5860 = %.2f%%", 100 * 2376 / 5860))

  # ---- 3) 百分位范围 / NA / 单调性 / 层样本量自洽 ----
  add("全部核心百分位落在 [0,100] 且无 NA（自有 + 合并）",
      all(is.finite(res$pct_own$pct_stratified)) && all(res$pct_own$pct_stratified >= 0 & res$pct_own$pct_stratified <= 100) &&
        all(is.finite(res$pct_own$pct_unstratified)) && all(res$pct_own$pct_unstratified >= 0 & res$pct_own$pct_unstratified <= 100) &&
        all(is.finite(res$pct_merged$pct_stratified)) && all(res$pct_merged$pct_stratified >= 0 & res$pct_merged$pct_stratified <= 100) &&
        all(is.finite(res$pct_merged$pct_unstratified)) && all(res$pct_merged$pct_unstratified >= 0 & res$pct_merged$pct_unstratified <= 100),
      sprintf("range=%.3f–%.3f", min(res$pct_merged$pct_stratified), max(res$pct_merged$pct_stratified)))
  add("分数/名次/主对比表无 NA", !anyNA(scores[, c(paste0("score_", names(res$matrices)), paste0("rank_", names(res$matrices)))]) &&
        !anyNA(res$comparison[, c("spearman_score", "spearman_rank", "mean_abs_delta_rank", "max_abs_delta_rank")]) &&
        !anyNA(res$own_impact$score_expanded_strat) && !anyNA(res$own_impact$rank_expanded_strat), "")

  mono_check <- function(d, label) {
    bad <- character()
    for (mm in metrics) for (st in unique(d$stratum)) {
      dd <- d[d$metric == mm & d$stratum == st, , drop = FALSE]
      if (nrow(dd) < 2L) next
      dir <- dd$direction[1]
      ord <- order(if (identical(dir, "higher")) dd$value else -dd$value)
      p <- dd$pct_stratified[ord]
      if (any(diff(p) < -1e-9)) bad <- c(bad, paste0(mm, "@", st))
    }
    list(ok = length(bad) == 0L, bad = bad)
  }
  mc_own <- mono_check(res$pct_own, "own")
  mc_all <- mono_check(res$pct_merged, "merged")
  add("分层百分位单调：同一层内指标越优（方向归一后）百分位越高（自有 38 辆）",
      mc_own$ok, if (mc_own$ok) "5 指标 × 各层均通过" else paste(mc_own$bad, collapse = ", "))
  add("分层百分位单调：同一层内指标越优百分位越高（合并 5,898 辆）",
      mc_all$ok, if (mc_all$ok) "5 指标 × 6 层均通过" else paste(mc_all$bad, collapse = ", "))
  add("Targa 的 22 辆外部车全部使用 Convertible 层；stratum_rule=small_n_merge，fallback=FALSE（非全池回退）",
      all(res$pct_merged$stratum[res$pct_merged$body_style == "Targa"] == "Convertible") &&
        all(!res$pct_merged$fallback[res$pct_merged$body_style == "Targa"]) &&
        all(res$pct_merged$stratum_rule[res$pct_merged$body_style == "Targa"] == "small_n_merge") &&
        sum(res$pct_merged$body_style == "Targa") == 110L,
      "Targa 22 辆 × 5 指标 = 110 行")
  add("stratum_n 与分层表自洽：主池/自有 pct 的 stratum_n = 对应组 n_pool",
      all(res$pct_merged$stratum_n == p150$strata$n_pool[match(res$pct_merged$stratum, p150$strata$stratum)]) &&
        all(res$pct_own$stratum_n == p150$strata$n_pool[match(res$pct_own$stratum, p150$strata$stratum)]),
      "全部 29,490 + 190 行一致")
  add("perf 对照回退行 stratum_n = 全池该指标可用 n", all(res$pct_perf$stratum_n[res$pct_perf$fallback] ==
                                                              res$pct_perf$pool_n[res$pct_perf$fallback]), "")
  add("自有 SUV 全部属于 SUV/Crossover 层（n=1376，无回退）",
      all(res$suv_check$stratum == "SUV/Crossover") && all(res$suv_check$stratum_n == 1376L),
      paste(sprintf("%s: n=%d", res$suv_check$Model, res$suv_check$stratum_n), collapse = "; "))
  add("分指标一致性：pct_own 与 pct_merged 的自有行完全一致（可复现）",
      {
        a <- res$pct_own[, c("Model", "metric", "pct_stratified", "pct_unstratified")]
        b <- res$pct_merged[res$pct_merged$source == "own", c("Model", "metric", "pct_stratified", "pct_unstratified")]
        b <- b[match(paste(a$Model, a$metric), paste(b$Model, b$metric)), ]
        max(abs(a$pct_stratified - b$pct_stratified)) < 1e-12 &&
          max(abs(a$pct_unstratified - b$pct_unstratified)) < 1e-12
      }, "max|Δ| < 1e-12")

  # ---- 4) 权重 / 分数还原 / 归因闭合 ----
  add("固定权重和为 1，且 = 18 模块 merged 四法集成权重均值",
      abs(sum(res$weights) - 1) < 1e-12 &&
        {
          p <- file.path(CFG$paths$tables, "merged_weights_by_method.csv")
          if (!file.exists(p)) TRUE else {
            wt <- readr::read_csv(p, show_col_types = FALSE, progress = FALSE)
            wm <- wt %>% dplyr::filter(population == "merged_all") %>%
              dplyr::summarise(dplyr::across(dplyr::all_of(metrics), mean)) %>% unlist()
            max(abs(res$weights - wm)) < 1e-9
          }
        },
      paste(sprintf("%s=%.4f", names(res$weights), res$weights), collapse = ", "))
  add("分数 = 各口径百分位矩阵 × 固定权重（精确到 1e-9）",
      {
        mx <- max(vapply(names(res$matrices), function(k) {
          max(abs(scores[[paste0("score_", k)]] - as.numeric(res$matrices[[k]] %*% res$weights)))
        }, numeric(1)))
        mx < 1e-9
      }, "6 个口径全部通过")
  add("归因闭合：总效应 = 池效应（不分层）+ 分层效应（含SUV池）",
      max(abs(res$attribution$closure_error)) < 1e-9,
      sprintf("max|closure|=%.2e；SUV 池效应=%.2f，分层效应=%.2f，总=%.2f",
              max(abs(res$attribution$closure_error)),
              res$attribution$pool_effect_unstrat[res$attribution$scope == "own_suv3"],
              res$attribution$strat_effect_expanded[res$attribution$scope == "own_suv3"],
              res$attribution$total_new_minus_current[res$attribution$scope == "own_suv3"]))
  add("perf 分层对 3 辆 SUV 无影响（全部回退），确认其对照意义",
      max(abs(res$suv_check$score_perf_strat - res$suv_check$score_current)) < 1e-12,
      "perf·分层 = 现行（SUV 组 n=0 回退）")

  # ---- 5) 3 辆自有 SUV 重点检查 ----
  exp_cur <- c("BMW X5 xDrive40i" = 34.28776549, "Benz GLE 450 3.0" = 36.11243184,
               "Benz GLE 450 2.5" = 34.35121280)
  exp_new <- c("BMW X5 xDrive40i" = 69.35711296, "Benz GLE 450 3.0" = 70.52054714,
               "Benz GLE 450 2.5" = 69.09991094)
  sc_cur <- stats::setNames(res$suv_check$score_current, res$suv_check$Model)
  sc_new <- stats::setNames(res$suv_check$score_expanded_strat, res$suv_check$Model)
  add("3 辆 SUV 现行分 = 34.29 / 36.11 / 34.35（与 18 模块一致，误差<1e-6）",
      max(abs(sc_cur[names(exp_cur)] - exp_cur)) < 1e-6,
      paste(sprintf("%s=%.2f", names(sc_cur), sc_cur), collapse = "; "))
  add("3 辆 SUV 新口径分 = 69.36 / 70.52 / 69.10，恢复到 69–71 区间",
      max(abs(sc_new[names(exp_new)] - exp_new)) < 1e-6 && all(res$suv_check$recovered_69_71),
      paste(sprintf("%s=%.2f", names(sc_new), sc_new), collapse = "; "))
  add("新口径 3 辆 SUV 分数与 18 模块 SUV/Crossover 池结果逐辆一致（误差<1e-8）",
      !anyNA(res$suv_check$ref18_match_abs) && max(res$suv_check$ref18_match_abs) < 1e-8,
      sprintf("max|Δ|=%.2e", max(res$suv_check$ref18_match_abs)))
  add("3 辆 SUV 新口径名次 = #1134 / #1033 / #1155；旧 = #2106 / #2004 / #2103",
      {
        rk_cur <- stats::setNames(res$suv_check$rank_current, res$suv_check$Model)
        rk_new <- stats::setNames(res$suv_check$rank_expanded_strat, res$suv_check$Model)
        exp_rc <- c("BMW X5 xDrive40i" = 2106L, "Benz GLE 450 3.0" = 2004L, "Benz GLE 450 2.5" = 2103L)
        exp_rn <- c("BMW X5 xDrive40i" = 1134L, "Benz GLE 450 3.0" = 1033L, "Benz GLE 450 2.5" = 1155L)
        all(rk_cur[names(exp_rc)] == exp_rc) && all(rk_new[names(exp_rn)] == exp_rn)
      },
      sprintf("旧: %s；新: %s", paste(res$suv_check$rank_current, collapse = "/"),
              paste(res$suv_check$rank_expanded_strat, collapse = "/")))
  add("新口径 3 辆 SUV 均提升 >900 名，且分数提升 >33 分", all(res$suv_check$rank_gain_new > 900) &&
        all(res$suv_check$score_gain_new > 33),
      sprintf("rank gain=%s; score gain=%s", paste(res$suv_check$rank_gain_new, collapse = "/"),
              paste(sprintf("%.1f", res$suv_check$score_gain_new), collapse = "/")))
  add("hp≥250 分层敏感性：3 辆 SUV = 58.32 / 60.90 / 58.29（低于 150 口径 69–71）",
      {
        x <- stats::setNames(res$suv_check$score_expanded_strat_250, res$suv_check$Model)
        ex <- c("BMW X5 xDrive40i" = 58.32, "Benz GLE 450 3.0" = 60.90, "Benz GLE 450 2.5" = 58.29)
        max(abs(x[names(ex)] - ex)) < 0.02
      },
      paste(sprintf("%s=%.2f", res$suv_check$Model, res$suv_check$score_expanded_strat_250), collapse = "; "))
  add("分组敏感性：9 个原始车身（SUV 单独成层 n=289）时 3 辆 SUV = 58.84 / 59.27 / 56.72，名次 #2090 / #2051 / #2289",
      {
        x <- stats::setNames(res$suv_check$score_exact9, res$suv_check$Model)
        r <- stats::setNames(res$suv_check$rank_exact9, res$suv_check$Model)
        ex <- c("BMW X5 xDrive40i" = 58.8367, "Benz GLE 450 3.0" = 59.2657, "Benz GLE 450 2.5" = 56.7193)
        er <- c("BMW X5 xDrive40i" = 2090L, "Benz GLE 450 3.0" = 2051L, "Benz GLE 450 2.5" = 2289L)
        max(abs(x[names(ex)] - ex)) < 0.01 && all(r[names(er)] == er) &&
          all(res$suv_check$exact9_stratum == "SUV") && all(res$suv_check$exact9_stratum_n == 289L)
      },
      sprintf("scores=%s; ranks=%s", paste(sprintf("%.2f", res$suv_check$score_exact9), collapse = "/"),
              paste(res$suv_check$rank_exact9, collapse = "/")))

  # ---- 6) 对比表关键数值（可复现） ----
  cmp_new <- res$comparison[res$comparison$scenario == "expanded_strat", , drop = FALSE]
  add("四口径对比表 4 情景 × 3 范围 = 12 行，含 own/external/all",
      nrow(res$comparison) == 12L && setequal(unique(res$comparison$scenario), c("current", "expanded_unstrat", "perf_strat", "expanded_strat")) &&
        setequal(unique(res$comparison$scope), c("own38", "external", "all")), "")
  add("新口径 vs 现行：自有 38 辆 Spearman=0.742、平均|Δ名次|=413.6、最大=1382",
      {
        r <- cmp_new[cmp_new$scope == "own38", ]
        abs(r$spearman_score - 0.7418) < 0.002 && abs(r$mean_abs_delta_rank - 413.6) < 1.0 &&
          r$max_abs_delta_rank == 1382
      },
      sprintf("rho=%.4f, mean=%.1f, max=%d", cmp_new$spearman_score[cmp_new$scope == "own38"],
              cmp_new$mean_abs_delta_rank[cmp_new$scope == "own38"],
              cmp_new$max_abs_delta_rank[cmp_new$scope == "own38"]))
  add("新口径 vs 现行：外部 5,860 辆 Spearman=0.742、平均|Δ名次|=969.1、最大=3479",
      {
        r <- cmp_new[cmp_new$scope == "external", ]
        abs(r$spearman_score - 0.7420) < 0.002 && abs(r$mean_abs_delta_rank - 969.1) < 1.5 &&
          r$max_abs_delta_rank == 3479
      },
      sprintf("rho=%.4f, mean=%.1f, max=%d", cmp_new$spearman_score[cmp_new$scope == "external"],
              cmp_new$mean_abs_delta_rank[cmp_new$scope == "external"],
              cmp_new$max_abs_delta_rank[cmp_new$scope == "external"]))
  add("中间口径 A（含SUV·不分层）自有 Spearman=0.9256；中间 B（perf·分层）自有 Spearman=0.8210",
      {
        a <- res$comparison[res$comparison$scenario == "expanded_unstrat" & res$comparison$scope == "own38", ]
        b <- res$comparison[res$comparison$scenario == "perf_strat" & res$comparison$scope == "own38", ]
        abs(a$spearman_score - 0.9256) < 0.002 && abs(b$spearman_score - 0.8210) < 0.002
      },
      sprintf("A rho=%.4f; B rho=%.4f",
              res$comparison$spearman_score[res$comparison$scenario == "expanded_unstrat" & res$comparison$scope == "own38"],
              res$comparison$spearman_score[res$comparison$scenario == "perf_strat" & res$comparison$scope == "own38"]))
  add("名次比较使用 5,898 合并集名次：每情景 rank 均为 1..5898 的置换（并列取 min）",
      all(vapply(names(res$matrices), function(k) {
        r <- scores[[paste0("rank_", k)]]; min(r) == 1L && max(r) == N && all(r >= 1L & r <= N)
      }, logical(1))), "6 个情景")

  # ---- 7) 压缩效应 ----
  d <- res$compression$dispersion[res$compression$dispersion$scope == "own_supercar", , drop = FALSE]
  dc <- d[d$scenario == "current", ]; dn <- d[d$scenario == "expanded_strat", ]
  du <- d[d$scenario == "expanded_unstrat", ]
  add("自有 24 辆超跑：新口径 SD 10.02→8.16、极差 40.77→29.65、平均两两差 10.95→9.44（均下降）",
      abs(dc$sd - 10.0245) < 0.02 && abs(dn$sd - 8.1634) < 0.02 &&
        abs(dc$range - 40.7687) < 0.02 && abs(dn$range - 29.6532) < 0.02 &&
        abs(dc$mean_pairwise_abs_diff - 10.9539) < 0.02 && abs(dn$mean_pairwise_abs_diff - 9.4443) < 0.02 &&
        dn$sd < dc$sd && dn$range < dc$range && dn$mean_pairwise_abs_diff < dc$mean_pairwise_abs_diff,
      sprintf("SD %.2f→%.2f; range %.2f→%.2f; pairwise %.2f→%.2f",
              dc$sd, dn$sd, dc$range, dn$range, dc$mean_pairwise_abs_diff, dn$mean_pairwise_abs_diff))
  add("压缩并非全面：新口径首尾(t1-top5)差 5.44→6.56 反升；扩池不分层 SD=5.25 低于分层 8.16",
      abs(dc$top1_top5_gap - 5.44) < 0.02 && abs(dn$top1_top5_gap - 6.56) < 0.02 &&
        dn$top1_top5_gap > dc$top1_top5_gap && du$sd < dn$sd,
      sprintf("t1-top5: %.2f→%.2f; SD expanded_unstrat=%.2f vs expanded_strat=%.2f",
              dc$top1_top5_gap, dn$top1_top5_gap, du$sd, dn$sd))
  v <- res$compression$variance[res$compression$variance$scope == "external_all", , drop = FALSE]
  vc <- v[v$scenario == "current", ]; vn <- v[v$scenario == "expanded_strat", ]
  add("外部车层间方差占比 eta²：现行 0.249 → 新口径 0.000；总 SD 21.12→18.35",
      abs(vc$eta2 - 0.249) < 0.005 && vn$eta2 < 0.001 &&
        abs(vc$total_sd - 21.12) < 0.05 && abs(vn$total_sd - 18.35) < 0.05,
      sprintf("eta2 %.3f→%.3f; total_sd %.2f→%.2f", vc$eta2, vn$eta2, vc$total_sd, vn$total_sd))
  add("新口径 3 辆 SUV 层内 n=1376；自有 SUV 均值 34.92→69.66（+34.74）",
      abs(mean(res$suv_check$score_current) - 34.9168) < 0.02 &&
        abs(mean(res$suv_check$score_expanded_strat) - 69.6592) < 0.02,
      sprintf("mean %.2f→%.2f", mean(res$suv_check$score_current), mean(res$suv_check$score_expanded_strat)))

  out <- dplyr::bind_rows(checks)
  attr(out, "n_pass") <- sum(out$pass)
  attr(out, "n_fail") <- sum(!out$pass)
  out
}

# =====================================================================
# 5. 图（最多 2 张；全部 ggplot2:: 限定，避免 margin / count 掩盖）
# =====================================================================
.sp_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size - 0.5),
      plot.caption = ggplot2::element_text(colour = "grey45", size = base_size - 1.5,
                                           hjust = 0, lineheight = 1.05),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold"),
      plot.margin = ggplot2::margin(8, 14, 8, 8)
    )
}

.sp_short_labels <- function() {
  c(current = "现行\nperf·不分层",
    expanded_unstrat = "中间A\n含SUV·不分层",
    perf_strat = "中间B\nperf·分层",
    expanded_strat = "新口径\n含SUV·分层")
}

.sp_fig_suv <- function(res) {
  keys <- c("current", "expanded_unstrat", "perf_strat", "expanded_strat")
  short <- .sp_short_labels()
  short_axis <- c(current = "现行", expanded_unstrat = "A", perf_strat = "B", expanded_strat = "新")
  N <- nrow(res$scores)
  sc <- res$suv_check
  long <- dplyr::bind_rows(lapply(keys, function(k) {
    tibble::tibble(
      Model = sc$Model,
      scenario = k,
      score = sc[[paste0("score_", k)]],
      rank = sc[[paste0("rank_", k)]],
      rank_pct = 100 * (1 - (sc[[paste0("rank_", k)]] - 1) / (N - 1))
    )
  }))
  long$scenario <- factor(long$scenario, levels = keys)
  long$x <- as.numeric(long$scenario) + c(current = -0.12, expanded_unstrat = -0.04,
                                          perf_strat = 0.04, expanded_strat = 0.12)[as.character(long$scenario)]
  long$Model <- factor(long$Model, levels = rev(sc$Model)) # 按新口径分数：高者在上
  cols <- c(current = "#7f8c8d", expanded_unstrat = "#3498db",
            perf_strat = "#95a5a6", expanded_strat = "#c0392b")
  shapes <- c(current = 16, expanded_unstrat = 17, perf_strat = 15, expanded_strat = 18)

  pA <- ggplot2::ggplot(long, ggplot2::aes(x = x, y = score, group = Model)) +
    ggplot2::geom_hline(yintercept = c(69, 71), linetype = "dashed",
                        colour = "#b7950b", linewidth = 0.5) +
    ggplot2::geom_line(colour = "grey65", linewidth = 0.55) +
    ggplot2::geom_point(ggplot2::aes(colour = scenario, shape = scenario), size = 2.7) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", score)), vjust = -0.95,
                       size = 2.6, colour = "grey20", show.legend = FALSE) +
    ggplot2::facet_wrap(~Model, nrow = 1) +
    ggplot2::scale_colour_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::scale_shape_manual(values = shapes, name = NULL, drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = 1:4, labels = unname(short_axis[keys]),
                                limits = c(0.55, 4.45), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(30, 78)) +
    ggplot2::labs(title = "A. 3 辆自有 SUV 的分数：从 34–36 恢复到 69–71",
                  subtitle = "虚线带 69–71 = 18 模块 SUV/Crossover 池（hp≥150）结果",
                  x = NULL, y = "综合分（0–100）") +
    .sp_theme(10.5) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 8.0, lineheight = 0.9),
                   legend.position = "none")

  pB <- ggplot2::ggplot(long, ggplot2::aes(x = x, y = rank_pct, group = Model)) +
    ggplot2::geom_line(colour = "grey65", linewidth = 0.55) +
    ggplot2::geom_point(ggplot2::aes(colour = scenario, shape = scenario), size = 2.7) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("#%d", rank)), vjust = -0.95,
                       size = 2.5, colour = "grey20", show.legend = FALSE) +
    ggplot2::facet_wrap(~Model, nrow = 1) +
    ggplot2::scale_colour_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::scale_shape_manual(values = shapes, name = NULL, drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = 1:4, labels = unname(short_axis[keys]),
                                limits = c(0.55, 4.45), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = c(60, 86)) +
    ggplot2::labs(title = "B. 合并集名次百分位（越高越好；标签为名次）",
                  subtitle = "名次基于 5,898 辆合并集；3 辆 SUV 均提升约 950–970 名",
                  x = NULL, y = "合并集名次百分位（0–100）") +
    .sp_theme(10.5) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 8.0, lineheight = 0.9),
                   legend.position = "none")

  fig <- patchwork::wrap_plots(pA, pB, ncol = 2, widths = c(1.12, 1))
  fig <- fig + patchwork::plot_annotation(
    title = "车身分层百分位：3 辆自有 SUV 的校准池修复",
    subtitle = "新口径 = hp≥150 全乘用车池（n=5,860）+ 6 车身组分层；SUV/Crossover 层 n=1,376；perf 池无 SUV，perf·分层对 SUV 回退=现行",
    caption = paste0("注：x 轴 A = 含 SUV 池但不分层；B = perf 池但车身分层（SUV 无层可去，回退全池，故与现行相同）；新 = 含 SUV 池·车身分层。\n",
                     "69–71 是“SUV/Crossover 细分内”的相对位置，不是绝对性能：hp≥250 分层时为 58.3–60.9；若 9 个原始车身严格分开（SUV 单独成层 n=289）为 56.7–59.3。"),
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 15),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.0),
      plot.caption = ggplot2::element_text(colour = "grey45", size = 7.8, hjust = 0, lineheight = 1.05)
    )
  )
  fig
}

.sp_fig_compression <- function(res) {
  keys <- c("current", "expanded_unstrat", "perf_strat", "expanded_strat")
  short <- .sp_short_labels()
  d <- res$compression$dispersion
  v <- res$compression$variance
  sc <- res$scores[res$scores$source == "own" & as.character(res$scores$category) == "Supercar", , drop = FALSE]

  long <- dplyr::bind_rows(lapply(keys, function(k) {
    tibble::tibble(scenario = k, score = sc[[paste0("score_", k)]])
  }))
  long$scenario <- factor(long$scenario, levels = keys)
  lab <- d[d$scope == "own_supercar", , drop = FALSE]
  lab$scenario <- factor(lab$scenario, levels = keys)
  lab$lab <- sprintf("SD %.2f\n极差 %.1f", lab$sd, lab$range)
  cols <- c(current = "#7f8c8d", expanded_unstrat = "#3498db",
            perf_strat = "#95a5a6", expanded_strat = "#c0392b")

  pA <- ggplot2::ggplot(long, ggplot2::aes(x = scenario, y = score, fill = scenario)) +
    ggplot2::geom_boxplot(width = 0.48, alpha = 0.28, outlier.shape = NA,
                          colour = "grey35", linewidth = 0.4) +
    ggplot2::geom_jitter(width = 0.12, height = 0, size = 1.35, alpha = 0.8,
                         colour = "grey15") +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = scenario, y = 101, label = lab),
                       inherit.aes = FALSE, size = 2.8, lineheight = 0.9, colour = "grey20") +
    ggplot2::scale_fill_manual(values = cols, guide = "none") +
    ggplot2::scale_x_discrete(labels = unname(short[keys])) +
    ggplot2::coord_cartesian(ylim = c(50, 108)) +
    ggplot2::labs(title = "A. 自有 24 辆超跑：分数离散度",
                  subtitle = "箱线 + 车辆点；SD / 极差见标注（现行 → 新口径：SD -18.6%，极差 -27.3%）",
                  x = NULL, y = "综合分（0–100）") +
    .sp_theme(10.5) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 7.5, lineheight = 0.9))

  vv <- v[v$scope == "external_all", , drop = FALSE]
  vv$scenario <- factor(vv$scenario, levels = keys)
  vv$lab <- sprintf("η² = %.1f%%\n总 SD = %.1f", 100 * vv$eta2, vv$total_sd)
  pB <- ggplot2::ggplot(vv, ggplot2::aes(x = scenario, y = 100 * eta2, fill = scenario)) +
    ggplot2::geom_col(width = 0.58, alpha = 0.85) +
    ggplot2::geom_text(ggplot2::aes(y = 100 * eta2 + 1.4, label = lab), vjust = 0,
                       size = 2.8, lineheight = 0.9, colour = "grey20") +
    ggplot2::scale_fill_manual(values = cols, guide = "none") +
    ggplot2::scale_x_discrete(labels = unname(short[keys])) +
    ggplot2::scale_y_continuous(limits = c(0, 36), breaks = seq(0, 30, 10)) +
    ggplot2::labs(title = "B. 外部 5,860 辆：车身组间方差占比 η²",
                  subtitle = "新口径把 6 组均值拉到同一水平：η² 24.9% → 0.0%；总 SD 21.1 → 18.4",
                  x = NULL, y = "组间方差占总方差 (%)") +
    .sp_theme(10.5) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 7.5, lineheight = 0.9))

  fig <- patchwork::wrap_plots(pA, pB, ncol = 2, widths = c(1.28, 1))
  fig <- fig + patchwork::plot_annotation(
    title = "分层的压缩效应：超跑差距变小，但并非“越分层越压缩”",
    subtitle = "新口径 vs 现行：超跑 SD 10.02→8.16、极差 40.77→29.65、平均两两差 10.95→9.44",
    caption = paste0("注：新口径的首尾差并非全面压缩——#1–#5 差由 5.44 扩大到 6.56（#1–#10 8.81→9.16）；同一扩展池内不分层 SD=5.25，反而比分层 8.16 更小（天花板效应）。\n",
                     "因此“压缩”主要来自扩池/组间均值拉平，而非分层必然压缩同层差异；若需区分超跑细微差距，现行口径保留的离散度更高。"),
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 15),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.0),
      plot.caption = ggplot2::element_text(colour = "grey45", size = 7.8, hjust = 0, lineheight = 1.05)
    )
  )
  fig
}

# =====================================================================
# 6. export_stratified()
# =====================================================================
export_stratified <- function(res) {
  .sp_require()
  tdir <- CFG$paths$tables
  fdir <- CFG$paths$figures
  dir.create(tdir, recursive = TRUE, showWarnings = FALSE)
  dir.create(fdir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  wr <- function(df, name) {
    p <- file.path(tdir, name)
    readr::write_csv(tibble::as_tibble(df), p, na = "")
    paths <<- c(paths, p)
    invisible(p)
  }

  audit <- res$audit
  # ---- 池 ----
  wr(res$strata, "stratified_pool_strata.csv")
  wr(audit$threshold_compare, "stratified_pool_thresholds.csv")
  wr(audit$raw_body_threshold_compare, "stratified_pool_body_counts.csv")
  wr(audit$fallbacks, "stratified_pool_fallbacks.csv")
  wr(audit$threshold_summary, "stratified_pool_threshold_summary.csv")
  wr(audit$strict$excluded, "stratified_pool_strict_exclusions.csv")
  wr(res$pool_membership, "stratified_pool_membership.csv")
  if (!is.null(res$weights_by_method)) wr(res$weights_by_method, "stratified_weights_by_method.csv")

  rule_kv <- tibble::tibble(
    section = "rule",
    key = names(audit$rule),
    value = vapply(audit$rule, function(x) paste(as.character(x), collapse = "; "), character(1))
  )
  flow_kv <- audit$flow %>%
    dplyr::transmute(section = "flow", key = step,
                     value = sprintf("n_remaining=%d; n_removed=%d; rule=%s",
                                     n_remaining, n_removed, rule))
  thr_kv <- audit$threshold_summary %>%
    dplyr::transmute(section = "threshold_summary",
                     key = sprintf("hp>=%d", threshold),
                     value = sprintf("n_pool=%d; n_strata=%d; min_stratum_n=%d; max_stratum_n=%d; fallback_strata=%d",
                                     n_pool, n_strata, min_stratum_n_observed,
                                     max_stratum_n_observed, n_strata_lt_min))
  stat_kv <- tibble::tibble(
    section = "summary",
    key = c("n_input", "n_pool", "n_strata", "n_raw_body_styles", "n_raw_small_strata",
            "n_fallback_full_pool", "min_stratum_n_observed", "max_stratum_n_observed",
            "strict_enabled", "n_strict_ids", "n_strict_excluded",
            "perf_pool_n", "perf_pool_suv_crossover"),
    value = as.character(c(audit$n_input, audit$n_pool, audit$n_strata,
                           audit$n_raw_body_styles, audit$n_raw_small_strata,
                           audit$n_fallback_full_pool, audit$min_stratum_n_observed,
                           audit$max_stratum_n_observed,
                           audit$strict$enabled, audit$strict$n_strict_ids, audit$strict$n_excluded,
                           audit$perf_pool$n_pool, audit$perf_pool$n_suv_crossover))
  )
  wr(dplyr::bind_rows(rule_kv, flow_kv, thr_kv, stat_kv), "stratified_pool_audit.csv")

  # ---- 百分位 / 分数 / 对比 ----
  wr(res$pct_own, "stratified_percentiles_own.csv")
  wr(res$pct_merged, "stratified_percentiles_merged.csv")
  wr(res$scores, "stratified_scores_comparison.csv")
  wr(res$comparison, "stratified_comparison_summary.csv")
  wr(res$comparison_sensitivity, "stratified_comparison_sensitivity.csv")
  wr(res$own_impact, "stratified_own_impact.csv")
  wr(res$suv_check, "stratified_suv_check.csv")
  wr(res$suv_grouping_sensitivity, "stratified_suv_grouping_sensitivity.csv")
  wr(res$compression$dispersion, "stratified_compression.csv")
  wr(res$compression$variance, "stratified_variance_decomposition.csv")
  wr(res$compression$within_group, "stratified_within_group_dispersion.csv")
  wr(res$attribution, "stratified_attribution.csv")
  wr(res$rank_movers, "stratified_rank_movers.csv")
  wr(res$calibers, "stratified_caliber_definitions.csv")
  wr(res$recommendations, "stratified_recommendations.csv")
  wr(res$summary$table, "stratified_summary.csv")
  if (!is.null(res$smoke)) wr(res$smoke, "stratified_smoke_tests.csv")

  # ---- 图 ----
  f1 <- file.path(fdir, "stratified_fig01_suv_calibration.png")
  ggplot2::ggsave(f1, plot = .sp_fig_suv(res), width = 12.2, height = 6.4,
                  dpi = 200, bg = "white")
  paths <- c(paths, f1)
  f2 <- file.path(fdir, "stratified_fig02_compression.png")
  ggplot2::ggsave(f2, plot = .sp_fig_compression(res), width = 12.2, height = 6.4,
                  dpi = 200, bg = "white")
  paths <- c(paths, f2)

  .log("已导出分层百分位产物：", length(paths), " 个文件（", length(paths) - 2L, " 表 + 2 图）")
  invisible(paths)
}

# =====================================================================
# 7. 直接运行本脚本
# =====================================================================
if (sys.nframe() == 0L) {
  .sp_require()
  .log("19_stratified_percentile.R：车身类型分层百分位（口径缺陷修复）")
  own <- load_our_cars(verbose = FALSE)
  res <- run_stratified_analysis(own, verbose = TRUE)
  paths <- export_stratified(res)
  cat("\n---- 关键摘要 ----\n")
  print(as.data.frame(res$summary$table[res$summary$table$section %in% c("pool", "suv", "comparison", "compression", "attribution"), ]),
        row.names = FALSE)
  cat("\n---- 冒烟测试 ----\n")
  print(as.data.frame(res$smoke), row.names = FALSE)
  if (res$summary$smoke_n_fail > 0L) {
    stop("19_stratified_percentile.R 冒烟测试失败：", res$summary$smoke_n_fail, " 项。", call. = FALSE)
  }
  .log("完成：", length(paths), " 个产物已写入 output/tables 与 output/figures。")
}
