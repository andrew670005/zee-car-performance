# =====================================================================
# 18_merged_scoring.R — 合并数据集评分、自有车定位与稳健性
# ---------------------------------------------------------------------
# 用户已确认"合并为一个大数据库"：38 辆自有车不再特殊。
# 本模块回答合并带来的四个问题：
#   (1) 扩展集来自外部基准池，百分位校准存在"自指"（自身也在池中）；
#       本模块对同一批车分别用"包含自身"与"剔除自身"计算百分位并量化差异。
#   (2) 分级切点由 1D kmeans 在合并集上重估，旧 38 辆档位会改变；
#   (3) 合并后自有 38 辆的分数/排名与旧口径的差异来源拆解：
#       百分位效应 / 权重效应 / 切点效应 / 排名分母效应；
#   (4) 合并集上的稳健性、方法一致性与同级组/同品牌定位。
#
# 约定（共享契约，只读）：
#   * 不修改 00_config.R / 01_data.R / 02_external.R / 03_scoring.R / 04_robustness.R
#   * 所有 margin() 写 ggplot2::margin()，所有 count() 写 dplyr::count()
#   * 百分位校准池始终是 CFG$benchmark$primary ("perf")，与扩展集范围无关
#   * 合并表来源：优先 data/derived/merged_cars_strict.csv（最终集成口径，
#     剔除 11 条误标 Petrol 的电动/混动车，5860 external + 38 own = 5898）；
#     其次 data/derived/merged_cars.csv（5898+11=5909）；
#     若均不存在，本模块按同一筛选口径从全表临时构造兜底表（并明确记录）。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---- 定位项目根并确保 CFG 已加载（不覆盖调用方已加载的配置）----
if (!exists("CFG", inherits = TRUE)) {
  .ms_root <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    if (file.exists(file.path(.ms_root, "R", "00_config.R"))) break
    parent <- dirname(.ms_root)
    if (identical(parent, .ms_root)) break
    .ms_root <- parent
  }
  if (!file.exists(file.path(.ms_root, "R", "00_config.R"))) {
    stop("无法定位项目根（R/00_config.R）。请在项目目录内运行，或先 source('R/00_config.R')。")
  }
  source(file.path(.ms_root, "R", "00_config.R"))
  rm(.ms_root)
}
suppressPackageStartupMessages(library(tidyverse))

.ms_project_root <- CFG$root
.ms_own_suv_models <- function() c("BMW X5 xDrive40i", "Benz GLE 450 3.0", "Benz GLE 450 2.5")

.ms_msg <- function(verbose, ...) if (isTRUE(verbose)) .log(...)

# ---------------------------------------------------------------------
# 0. 依赖与数据准备
# ---------------------------------------------------------------------
.ms_require <- function() {
  need <- c(
    load_our_cars          = "01_data.R",
    load_external_cars     = "02_external.R",
    build_benchmark_pool   = "02_external.R",
    compute_scores         = "03_scoring.R",
    method_agreement       = "03_scoring.R",
    assign_grade           = "03_scoring.R",
    run_robustness         = "04_robustness.R"
  )
  for (nm in names(need)) {
    if (!exists(nm, mode = "function", inherits = TRUE)) {
      f <- file.path(CFG$root, "R", need[[nm]])
      if (!file.exists(f)) stop("缺少依赖脚本：", f)
      source(f)
    }
  }
  invisible(TRUE)
}

# 自有 38 辆品牌兜底映射（当合并表未回填 manufacturer 时使用）。
# 注意：实际 merged_cars.csv 已回填 manufacturer；本映射只在缺失时兜底。
.ms_own_brand_map <- function() {
  c(
    "Audi RS3" = "Audi", "Audi RS4" = "Audi", "Audi RS6" = "Audi", "Audi R8" = "Audi",
    "BMW M5" = "BMW", "BMW M760Li" = "BMW", "BMW M4" = "BMW", "BMW X5 xDrive40i" = "BMW",
    "A45 AMG" = "Mercedes-Benz", "C63 AMG" = "Mercedes-Benz",
    "AMG GT BS" = "Mercedes-Benz", "AMG C63 S" = "Mercedes-Benz",
    "Benz GLE 450 3.0" = "Mercedes-Benz", "Benz GLE 450 2.5" = "Mercedes-Benz",
    "Civic Type R" = "Honda", "Honda NSX" = "Honda",
    "911 Turbo S" = "Porsche", "911 Carrera 4S" = "Porsche", "718 Boxter S" = "Porsche",
    "Mclaren 570S" = "McLaren", "KTM X-BOW GT" = "Ktm", "Lotus Evora GT410" = "Lotus",
    "Jaguar F-Type SVR" = "Jaguar",
    "Huraran EVO" = "Lamborghini", "Lamborgini Revuelto" = "Lamborghini",
    "Aventador SVJ" = "Lamborghini", "Lamborgini Gallardo" = "Lamborghini",
    "Ferrari F430" = "Ferrari", "Ferrari 458" = "Ferrari", "Ferrari 599" = "Ferrari",
    "Ferrari 612" = "Ferrari", "Ferrari 812" = "Ferrari", "Ferrari 488 GTB" = "Ferrari",
    "Ferrari Roma" = "Ferrari", "Ferrari 296 GTB" = "Ferrari", "Ferrari SF90" = "Ferrari",
    "Ferrari LaFerrari" = "Ferrari", "MINI Clubman JCW" = "Mini"
  )
}

.ms_direction <- function(metric) {
  CFG$metrics$direction[match(metric, CFG$metrics$var)]
}

# 合并表的最小兼容整理：
#   * 校验 source == "own" 恰为 38 行；
#   * 补齐 compute_scores 需要的 category / level / level_source / bkmr；
#   * 规范化 Model 唯一键（只在重复时对外部行追加 car_id）；
#   * 记录 in_pool 名单（用于自指偏差），不修改任何既有文件。
.ms_prepare_merged <- function(merged, verbose = TRUE) {
  .ms_require()
  if (!is.data.frame(merged)) stop("merged 必须是 data.frame / tibble。")
  m <- tibble::as_tibble(merged)

  req <- c("Model", CFG$core_metrics)
  miss <- setdiff(req, names(m))
  if (length(miss) > 0) stop("merged 缺少必要列：", paste(miss, collapse = ", "))

  m$Model <- stringr::str_squish(as.character(m$Model))
  if (anyNA(m$Model) || any(!nzchar(m$Model))) stop("merged 存在空 Model。")

  # ---- source ----
  own_raw <- tryCatch(load_our_cars(verbose = FALSE), error = function(e) NULL)
  if (!"source" %in% names(m)) {
    if (is.null(own_raw)) stop("merged 缺少 source 列，且无法读取自有数据推断。")
    m$source <- ifelse(m$Model %in% as.character(own_raw$Model), "own", "external")
    .ms_msg(verbose, "!! merged 缺少 source 列：已按 load_our_cars() 的 Model 推断。")
  }
  m$source <- tolower(trimws(as.character(m$source)))
  if (any(!m$source %in% c("own", "external"))) {
    stop("source 只能为 'own' 或 'external'；发现：",
         paste(unique(m$source[!m$source %in% c("own", "external")]), collapse = ", "))
  }
  n_own <- sum(m$source == "own")
  if (n_own != 38L) stop("merged 中 source == 'own' 的观测数为 ", n_own, "，预期 38。")

  # ---- 可选列补齐 ----
  n <- nrow(m)
  if (!"bkmr" %in% names(m)) m$bkmr <- NA_real_
  m$bkmr <- suppressWarnings(as.numeric(m$bkmr))
  for (cc in c("category", "level", "level_source")) {
    if (!cc %in% names(m)) m[[cc]] <- NA_character_
    m[[cc]] <- as.character(m[[cc]])
  }
  if (!"car_id" %in% names(m)) {
    m$car_id <- ifelse(m$source == "own", sprintf("own_%02d", seq_len(n)), sprintf("ext_%05d", seq_len(n)))
  }
  m$car_id <- as.character(m$car_id)
  if (!"manufacturer" %in% names(m)) m$manufacturer <- NA_character_
  m$manufacturer <- as.character(m$manufacturer)
  if (!"year" %in% names(m)) m$year <- NA_real_
  if (!"model" %in% names(m)) m$model <- m$Model
  if (!"body_style" %in% names(m)) m$body_style <- NA_character_
  m$body_style <- as.character(m$body_style)
  if (!"pool_perf" %in% names(m)) m$pool_perf <- NA
  m$pool_perf <- suppressWarnings(as.logical(m$pool_perf))

  for (v in CFG$core_metrics) m[[v]] <- suppressWarnings(as.numeric(m[[v]]))
  if (anyNA(m[, CFG$core_metrics, drop = FALSE])) {
    bad <- unique(unlist(lapply(CFG$core_metrics, function(v) m$Model[is.na(m[[v]])])))
    stop("合并表核心指标存在缺失（无法评分）：", paste(head(bad, 10), collapse = ", "),
         if (length(bad) > 10) " ..." else "")
  }

  # ---- 自有 38 辆的元信息兜底（合并表已回填时不会触发）----
  own_idx <- m$source == "own"
  if (!is.null(own_raw)) {
    i <- match(m$Model[own_idx], as.character(own_raw$Model))
    # category / level / level_source 仅当合并表对应值为空时回填
    for (cc in c("category", "level", "level_source")) {
      need <- own_idx & (is.na(m[[cc]]) | !nzchar(m[[cc]]))
      if (any(need)) {
        j <- match(m$Model[need], as.character(own_raw$Model))
        m[[cc]][need] <- as.character(own_raw[[cc]])[j]
      }
    }
  }
  own_bad_meta <- own_idx & (is.na(m$category) | is.na(m$level))
  if (any(own_bad_meta)) {
    stop("自有 38 辆的 category / level 存在缺失：",
         paste(m$Model[own_bad_meta], collapse = ", "))
  }
  need_brand <- own_idx & (is.na(m$manufacturer) | !nzchar(m$manufacturer))
  if (any(need_brand)) m$manufacturer[need_brand] <- unname(.ms_own_brand_map()[m$Model[need_brand]])
  need_bs <- own_idx & (is.na(m$body_style) | !nzchar(m$body_style))
  if (any(need_bs)) m$body_style[need_bs] <- ifelse(m$Model[need_bs] %in% .ms_own_suv_models(), "SUV", NA_character_)

  # 按 extended_dataset_schema 重设 factor 与水平（仅影响输出类型，不改变数值）
  if ("form" %in% names(m)) m$form <- factor(as.character(m$form), levels = c("all", "fr", "mr", "ff"))
  m$category <- factor(m$category, levels = c("Performance_Car", "Supercar"))
  m$level <- factor(m$level, levels = c("A", "B", "C", "D", "S", "G"), ordered = TRUE)

  # ---- 外部车是否属于评分基准池（只用 car_id 精确判断；无 car_id 时用 pool 标记）----
  if (is.null(m$pool_perf) || all(is.na(m$pool_perf[!own_idx]))) {
    pf <- build_benchmark_pool("perf")
    m$pool_perf <- m$source == "external" & m$car_id %in% as.character(pf$car_id)
  }
  m$pool_perf[own_idx] <- NA

  # ---- Model 唯一键 ----
  if (anyDuplicated(m$Model)) {
    dup <- duplicated(m$Model) | duplicated(m$Model, fromLast = TRUE)
    ext_dup <- dup & m$source == "external"
    if (any(ext_dup)) m$Model[ext_dup] <- paste0(m$Model[ext_dup], " [", m$car_id[ext_dup], "]")
    if (anyDuplicated(m$Model)) m$Model <- make.unique(m$Model, sep = " #")
    if (anyDuplicated(m$Model[m$source == "own"])) stop("自有 38 辆 Model 重复，无法与旧口径对齐。")
    .ms_msg(verbose, "!! 合并表存在重复 Model：已对外部重复行追加 car_id 消歧（",
            sum(ext_dup), " 行）。")
  }

  m
}

# 临时兜底合并表（仅当 data/derived/merged_cars.csv 不存在时使用）。
# 口径与 extended-dataset 对齐：全表 / Petrol / year>=2000 / 乘用车 9 类车身 /
# hp>=150 / 5 核心指标完整；不套用 pool_perf（所以含 SUV/Crossover）。
.ms_build_fallback_merged <- function(verbose = TRUE) {
  .ms_require()
  own <- load_our_cars(verbose = FALSE)
  ext <- load_external_cars(refresh = FALSE)
  pass <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon",
            "SUV", "Crossover", "Roadster", "Targa")
  e <- ext %>%
    dplyr::filter(propulsion == "Petrol", year >= 2000, hp >= 150,
                  body_style %in% pass)
  e <- e[stats::complete.cases(e[, CFG$core_metrics, drop = FALSE]), , drop = FALSE]

  own_df <- tibble::tibble(
    Model = as.character(own$Model),
    source = "own",
    car_id = sprintf("own_%02d", seq_len(nrow(own))),
    manufacturer = unname(.ms_own_brand_map()[as.character(own$Model)]),
    model = as.character(own$Model),
    year = NA_real_,
    body_style = ifelse(as.character(own$Model) %in% .ms_own_suv_models(), "SUV", NA_character_),
    hp = own$hp, torque = own$torque, maxsp = own$maxsp, spup = own$spup,
    weight = own$weight, bkmr = own$bkmr,
    category = as.character(own$category),
    level = as.character(own$level),
    level_source = as.character(own$level_source),
    pool_perf = NA, is_latest_year = TRUE
  )

  ext_df <- tibble::tibble(
    Model = paste(e$manufacturer, e$model, e$year),
    source = "external",
    car_id = as.character(e$car_id),
    manufacturer = as.character(e$manufacturer),
    model = as.character(e$model),
    year = e$year,
    body_style = as.character(e$body_style),
    hp = e$hp, torque = e$torque, maxsp = e$maxsp, spup = e$spup,
    weight = e$weight, bkmr = e$bkmr,
    category = NA_character_, level = NA_character_,
    level_source = "external_no_label",
    pool_perf = as.logical(e$pool_perf),
    is_latest_year = NA
  )
  out <- dplyr::bind_rows(own_df, ext_df)
  .ms_msg(verbose, "!! 临时兜底合并表：自有 38 + 外部 ", nrow(ext_df),
          " = ", nrow(out), " 行（全表 Petrol/year>=2000/9 类车身/hp>=150/5 指标完整）。")
  out
}

# 读取合并数据：优先 strict（最终口径），其次非 strict；均不存在则临时兜底。
load_merged_cars <- function(path = NULL, verbose = TRUE) {
  .ms_require()
  src <- "caller_path"
  if (is.null(path)) {
    p_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
    p_all <- file.path(CFG$paths$derived, "merged_cars.csv")
    path <- if (file.exists(p_strict)) p_strict else p_all
    if (file.exists(path)) {
      src <- if (identical(path, p_strict)) "data/derived/merged_cars_strict.csv" else "data/derived/merged_cars.csv"
      .ms_msg(verbose, "读取合并数据集：", path)
      m <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
    } else {
      src <- "fallback_temp(own + 全表筛选)"
      .ms_msg(verbose, "!! 未找到 merged_cars_strict.csv / merged_cars.csv；使用临时兜底合并表。")
      m <- .ms_build_fallback_merged(verbose = verbose)
    }
  } else {
    if (!file.exists(path)) stop("合并数据文件不存在：", path)
    src <- path
    m <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  }
  attr(m, "merged_source") <- src
  m
}

# ---------------------------------------------------------------------
# 1. 自指偏差：同一辆车"包含自身" vs "剔除自身"的百分位
# ---------------------------------------------------------------------
# 仅对同时满足以下条件的车有差异：source=="external" 且其 car_id 在基准池中。
# 不含在池中的扩展车（以及自有 38 辆）"包含/剔除"完全相同（delta=0）。
# 对池内车：p_with = 100*(#pool<v + 0.5*#pool==v)/n，
#           p_without = 100*(#pool<v + 0.5*(#pool==v - 1))/(n-1)，lower 方向再取 100-p。
# 理论界：|delta| <= 50 / min_m(n_m)（n_m 为各指标池内非缺失数）。
.ms_self_inclusion <- function(merged, score_tbl, pool, weights, pool_df = NULL,
                               verbose = TRUE) {
  .ms_require()
  metrics <- CFG$core_metrics
  if (is.null(pool_df)) pool_df <- build_benchmark_pool(pool)
  idx <- match(merged$Model, score_tbl$Model)
  if (anyNA(idx)) stop("自指分析：merged 与 score_tbl 的 Model 不一致。")
  P_with <- as.matrix(score_tbl[idx, paste0("pct_", metrics), drop = FALSE])

  # 池成员身份：优先 car_id 精确匹配；否则用 pool_<pool> 标记；再否则按 5 指标键匹配
  pool_ids <- if ("car_id" %in% names(pool_df)) as.character(pool_df$car_id) else character(0)
  in_pool <- rep(FALSE, nrow(merged))
  if (length(pool_ids) > 0 && "car_id" %in% names(merged)) {
    in_pool <- merged$source == "external" & as.character(merged$car_id) %in% pool_ids
  } else {
    flag <- paste0("pool_", pool)
    if (flag %in% names(merged)) {
      in_pool <- merged$source == "external" & !is.na(merged[[flag]]) & as.logical(merged[[flag]])
    } else {
      # 最后兜底：按 5 指标四舍五入键匹配（会略保守，可能少计）
      key <- function(d) do.call(paste, c(lapply(metrics, function(v) sprintf("%.4f", d[[v]])), sep = "|"))
      in_pool <- merged$source == "external" & key(merged) %in% key(pool_df)
      .ms_msg(verbose, "!! 自指分析：缺少 car_id/pool 标记，改用 5 指标键匹配池成员。")
    }
  }

  delta <- matrix(0, nrow = nrow(merged), ncol = length(metrics),
                  dimnames = list(NULL, metrics))
  n_pool <- integer(length(metrics)); names(n_pool) <- metrics
  for (m in metrics) {
    pv <- pool_df[[m]]; pv <- pv[!is.na(pv)]
    n <- length(pv); n_pool[m] <- n
    if (n < 2L) stop("基准池指标样本不足：", m)
    pvs <- sort(pv)
    v <- merged[[m]]
    less <- findInterval(v, pvs, left.open = TRUE)
    eq <- vapply(v, function(x) sum(pv == x), numeric(1))
    raw_excl <- 100 * (less + 0.5 * (eq - 1)) / (n - 1)
    if (identical(.ms_direction(m), "lower")) raw_excl <- 100 - raw_excl
    ok <- in_pool & !is.na(v) & eq >= 1
    d <- raw_excl - P_with[, paste0("pct_", m)]
    delta[ok, m] <- d[ok]
  }

  w <- weights[metrics]
  score_with <- score_tbl$score[idx]
  score_without <- as.numeric(P_with %*% w + delta %*% w)
  rank_with <- score_tbl$rank[idx]
  rank_without <- as.integer(rank(-score_without, ties.method = "min"))

  out <- tibble::tibble(
    Model = merged$Model,
    source = merged$source,
    is_own = merged$source == "own",
    in_pool = in_pool,
    score_incl = score_with,
    score_excl = score_without,
    delta_score = score_without - score_with,
    rank_incl = rank_with,
    rank_excl = rank_without,
    delta_rank = rank_without - rank_with,
    mean_abs_delta_pct = rowMeans(abs(delta)),
    max_abs_delta_pct = apply(abs(delta), 1, max)
  )
  for (m in metrics) {
    out[[paste0("pct_incl_", m)]] <- P_with[, paste0("pct_", m)]
    out[[paste0("pct_excl_", m)]] <- P_with[, paste0("pct_", m)] + delta[, m]
    out[[paste0("delta_pct_", m)]] <- delta[, m]
  }
  out <- out %>% dplyr::arrange(rank_incl, Model)

  # ---- 汇总（分范围、分指标）----
  scope_idx <- list(
    in_pool_external = which(in_pool),
    out_of_pool_external = which(!in_pool & merged$source == "external"),
    own = which(merged$source == "own"),
    all_merged = seq_len(nrow(merged))
  )
  srow <- function(scope, metric, x_abs, x_signed) {
    tibble::tibble(
      scope = scope, metric = metric, n = length(x_abs),
      mean_abs = mean(x_abs), median_abs = stats::median(x_abs),
      p95_abs = as.numeric(stats::quantile(x_abs, 0.95, na.rm = TRUE)),
      p99_abs = as.numeric(stats::quantile(x_abs, 0.99, na.rm = TRUE)),
      max_abs = max(x_abs), mean_signed = mean(x_signed),
      n_nonzero = sum(x_abs > 0)
    )
  }
  srows <- list()
  for (sc in names(scope_idx)) {
    ii <- scope_idx[[sc]]
    if (length(ii) == 0) next
    srows[[length(srows) + 1L]] <- srow(sc, "pct_all", as.vector(abs(delta[ii, ])), as.vector(delta[ii, ]))
    for (m in metrics) {
      srows[[length(srows) + 1L]] <- srow(sc, paste0("pct_", m), abs(delta[ii, m]), delta[ii, m])
    }
    srows[[length(srows) + 1L]] <- srow(sc, "score", abs(out$delta_score[ii]), out$delta_score[ii])
    srows[[length(srows) + 1L]] <- srow(sc, "rank", abs(out$delta_rank[ii]), out$delta_rank[ii])
  }
  si_summary <- dplyr::bind_rows(srows)

  bound <- 50 / min(n_pool)
  own_changed <- out$Model[out$is_own & out$delta_rank != 0]
  key <- list(
    n_total = nrow(out), n_in_pool = sum(in_pool),
    n_out_of_pool_external = sum(!in_pool & merged$source == "external"),
    n_own = sum(merged$source == "own"),
    share_in_pool = mean(in_pool),
    n_pool_by_metric = n_pool,
    bound_pp = bound,
    max_abs_delta_pct = max(abs(delta)),
    mean_abs_delta_pct_in_pool = mean(abs(delta[in_pool, ])),
    median_abs_delta_pct_in_pool = stats::median(abs(delta[in_pool, ])),
    p95_abs_delta_pct_in_pool = as.numeric(stats::quantile(abs(delta[in_pool, ]), 0.95)),
    mean_abs_delta_pct_all = mean(abs(delta)),
    mean_signed_delta_pct_in_pool = mean(delta[in_pool, ]),
    min_delta_pct_in_pool = min(delta[in_pool, ]),
    max_delta_pct_in_pool = max(delta[in_pool, ]),
    max_abs_delta_score = max(abs(out$delta_score)),
    mean_abs_delta_score_in_pool = mean(abs(out$delta_score[in_pool])),
    mean_abs_delta_score_all = mean(abs(out$delta_score)),
    max_abs_delta_rank = max(abs(out$delta_rank)),
    mean_abs_delta_rank = mean(abs(out$delta_rank)),
    n_rank_changed = sum(out$delta_rank != 0),
    n_own_rank_changed = length(own_changed),
    own_rank_changed_models = paste(own_changed, collapse = "; "),
    own_max_abs_delta_rank = if (length(own_changed)) max(abs(out$delta_rank[out$is_own])) else 0L,
    n_out_of_pool_nonzero = sum(abs(delta[!in_pool, ]) > 0) +
      sum(abs(out$delta_score[!in_pool]) > 0) + sum(abs(out$delta_rank[!in_pool]) > 0)
  )
  list(tbl = out, summary = si_summary, key = key)
}

# ---------------------------------------------------------------------
# 2. 旧 38 辆口径 vs 合并集口径：对照 + 差异来源分解
# ---------------------------------------------------------------------
.ms_old_new <- function(old_cars, old_st, st_raw, merged, pool, verbose = TRUE) {
  metrics <- CFG$core_metrics
  N <- nrow(st_raw); N_own <- nrow(old_st)
  idx_new <- match(old_st$Model, st_raw$Model)
  if (anyNA(idx_new)) {
    stop("旧口径 38 辆与合并集 Model 不一致：",
         paste(old_st$Model[is.na(idx_new)], collapse = ", "))
  }
  new_own <- st_raw[idx_new, , drop = FALSE]

  w_old <- attr(old_st, "weights")$weights[metrics]
  w_new <- attr(st_raw, "weights")$weights[metrics]
  P_old <- as.matrix(old_st[, paste0("pct_", metrics), drop = FALSE])
  P_new <- as.matrix(new_own[, paste0("pct_", metrics), drop = FALSE])
  dP <- P_new - P_old

  # 精确分解：Δscore = Σ w_old·ΔP  +  Σ Δw·P_old  +  Σ Δw·ΔP
  pct_eff <- sweep(dP, 2, as.numeric(w_old), "*")
  wt_eff  <- sweep(P_old, 2, as.numeric(w_new - w_old), "*")
  int_eff <- sweep(dP, 2, as.numeric(w_new - w_old), "*")
  contrib <- pct_eff + wt_eff + int_eff
  colnames(contrib) <- paste0("contrib_", metrics)

  old_rank <- as.integer(old_st$rank)
  new_rank <- as.integer(new_own$rank)
  new_rank_own <- as.integer(rank(-new_own$score, ties.method = "min"))
  old_rank_pct <- 100 * (1 - (old_rank - 1) / (N_own - 1))
  new_rank_pct <- 100 * (1 - (new_rank - 1) / (N - 1))
  new_rank_own_pct <- 100 * (1 - (new_rank_own - 1) / (N_own - 1))

  old_gc <- attr(old_st, "grade_cuts")
  new_gc <- attr(st_raw, "grade_cuts")
  old_cuts <- old_gc$cuts; new_cuts <- new_gc$cuts
  new_grade_at_old_cuts <- as.character(assign_grade(new_own$score, old_cuts))
  old_grade_at_new_cuts <- as.character(assign_grade(old_st$score, new_cuts))

  out <- tibble::tibble(
    Model = old_st$Model,
    category = old_st$category,
    level = old_st$level,
    level_source = old_st$level_source,
    old_score = old_st$score, old_rank = old_rank, old_rank_pct = old_rank_pct,
    old_grade = as.character(old_st$grade),
    new_score = new_own$score, new_rank = new_rank, new_rank_pct = new_rank_pct,
    new_grade = as.character(new_own$grade),
    new_rank_own = new_rank_own, new_rank_own_pct = new_rank_own_pct,
    delta_score = new_own$score - old_st$score,
    delta_rank = new_rank - old_rank,
    delta_rank_like4like = new_rank_own - old_rank,
    delta_rank_denominator = new_rank - new_rank_own,
    delta_rank_pct = new_rank_pct - old_rank_pct,
    delta_rank_pct_like4like = new_rank_own_pct - old_rank_pct,
    abs_delta_rank = abs(new_rank - old_rank),
    abs_delta_rank_like4like = abs(new_rank_own - old_rank),
    new_grade_at_old_cuts = new_grade_at_old_cuts,
    old_grade_at_new_cuts = old_grade_at_new_cuts,
    grade_changed = as.character(old_st$grade) != as.character(new_own$grade),
    grade_changed_score_only = as.character(old_st$grade) != new_grade_at_old_cuts,
    grade_changed_cut_only = as.character(old_st$grade) != old_grade_at_new_cuts,
    delta_score_pct_effect = rowSums(pct_eff),
    delta_score_weight_effect = rowSums(wt_eff),
    delta_score_interaction = rowSums(int_eff)
  ) %>% dplyr::bind_cols(tibble::as_tibble(contrib))
  out <- out %>% dplyr::arrange(new_rank, Model)

  # ---- 权重变化表 ----
  delta_w_vec <- as.numeric(w_new[metrics] - w_old[metrics])
  weight_change <- tibble::tibble(
    metric = metrics,
    w_old = as.numeric(w_old[metrics]), w_new = as.numeric(w_new[metrics]),
    delta_w = delta_w_vec,
    mean_pct_own = colMeans(P_old),
    mean_contrib = colMeans(wt_eff),
    mean_pct_effect = colMeans(pct_eff),
    mean_interaction = colMeans(int_eff)
  ) %>%
    dplyr::mutate(
      mean_delta_score = mean(out$delta_score),
      share_of_abs_contrib = abs(mean_contrib) / sum(abs(mean_contrib))
    )
  weights_by_method <- dplyr::bind_rows(
    attr(old_st, "weights")$by_method %>% dplyr::mutate(population = "old_38", .before = 1),
    attr(st_raw, "weights")$by_method %>% dplyr::mutate(population = "merged_all", .before = 1)
  )

  # ---- 分级切点/档位 ----
  cnt <- function(g) as.integer(table(factor(g, levels = CFG$grade$labels)))
  oc <- cnt(old_st$grade); mc <- cnt(st_raw$grade)
  grade_cuts <- tibble::tibble(
    population = c("old_38", "merged_all"),
    n = c(N_own, N),
    method = c(old_gc$method, new_gc$method),
    cut1 = c(old_cuts[2], new_cuts[2]),
    cut2 = c(old_cuts[3], new_cuts[3]),
    cut1_quantile = c(old_gc$cut_quantile[2], new_gc$cut_quantile[2]),
    cut2_quantile = c(old_gc$cut_quantile[3], new_gc$cut_quantile[3]),
    sil_kmeans = c(old_gc$sil_kmeans, new_gc$sil_kmeans),
    sil_quantile = c(old_gc$sil_quantile, new_gc$sil_quantile),
    n_general = c(oc[1], mc[1]), n_advanced = c(oc[2], mc[2]), n_superior = c(oc[3], mc[3]),
    share_general = c(oc[1], mc[1]) / n,
    share_advanced = c(oc[2], mc[2]) / n,
    share_superior = c(oc[3], mc[3]) / n
  )

  grade_shares <- dplyr::bind_rows(
    old_st %>% dplyr::count(grade, name = "n") %>%
      dplyr::mutate(population = "old_38", share = n / sum(n)),
    st_raw %>% dplyr::count(grade, name = "n") %>%
      dplyr::mutate(population = "merged_all", share = n / sum(n)),
    new_own %>% dplyr::count(grade, name = "n") %>%
      dplyr::mutate(population = "own_new_grade", share = n / sum(n)),
    tibble::tibble(grade = assign_grade(new_own$score, old_cuts)) %>%
      dplyr::count(grade, name = "n") %>%
      dplyr::mutate(population = "own_new_score_old_cuts", share = n / sum(n)),
    tibble::tibble(grade = assign_grade(old_st$score, new_cuts)) %>%
      dplyr::count(grade, name = "n") %>%
      dplyr::mutate(population = "own_old_score_new_cuts", share = n / sum(n))
  ) %>%
    dplyr::mutate(grade = as.character(grade)) %>%
    dplyr::select(population, grade, n, share) %>%
    dplyr::arrange(population, grade)

  grade_transition <- dplyr::bind_rows(
    out %>% dplyr::transmute(comparison = "old_vs_new", old_grade, new_grade),
    out %>% dplyr::transmute(comparison = "score_only_old_cuts", old_grade,
                             new_grade = new_grade_at_old_cuts),
    out %>% dplyr::transmute(comparison = "cut_only_old_scores", old_grade,
                             new_grade = old_grade_at_new_cuts)
  ) %>%
    dplyr::count(comparison, old_grade, new_grade, name = "n") %>%
    dplyr::group_by(comparison) %>%
    dplyr::mutate(share = n / sum(n)) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(comparison, old_grade, new_grade)

  # ---- 数值汇总 ----
  sp_score <- suppressWarnings(stats::cor(old_st$score, new_own$score, method = "spearman"))
  kt_score <- suppressWarnings(stats::cor(old_st$score, new_own$score, method = "kendall"))
  pe_score <- suppressWarnings(stats::cor(old_st$score, new_own$score, method = "pearson"))
  sp_rank_own <- suppressWarnings(stats::cor(old_rank, new_rank_own, method = "spearman"))
  kt_rank_own <- suppressWarnings(stats::cor(old_rank, new_rank_own, method = "kendall"))
  max_pct_diff <- max(abs(P_new - P_old))
  max_score_closure <- max(abs(out$delta_score - (out$delta_score_pct_effect +
                                                    out$delta_score_weight_effect +
                                                    out$delta_score_interaction)))
  max_rank_closure <- max(abs(out$delta_rank - (out$delta_rank_like4like +
                                                  out$delta_rank_denominator)))
  sm <- list(
    n = N_own, n_merged = N,
    spearman_score = sp_score, kendall_score = kt_score, pearson_score = pe_score,
    spearman_rank_own = sp_rank_own, kendall_rank_own = kt_rank_own,
    mean_abs_delta_score = mean(abs(out$delta_score)),
    max_abs_delta_score = max(abs(out$delta_score)),
    mean_delta_score = mean(out$delta_score),
    mean_abs_delta_rank_raw = mean(abs(out$delta_rank)),
    max_abs_delta_rank_raw = max(abs(out$delta_rank)),
    mean_abs_delta_rank_like4like = mean(abs(out$delta_rank_like4like)),
    max_abs_delta_rank_like4like = max(abs(out$delta_rank_like4like)),
    mean_abs_delta_rank_pct = mean(abs(out$delta_rank_pct)),
    max_abs_delta_rank_pct = max(abs(out$delta_rank_pct)),
    mean_delta_rank_raw = mean(out$delta_rank),
    mean_delta_rank_like4like = mean(out$delta_rank_like4like),
    mean_delta_rank_denominator = mean(out$delta_rank_denominator),
    max_abs_pct_diff = max_pct_diff,
    max_abs_score_closure_error = max_score_closure,
    max_abs_rank_closure_error = max_rank_closure,
    n_grade_changed = sum(out$grade_changed),
    share_grade_changed = mean(out$grade_changed),
    n_grade_changed_score_only = sum(out$grade_changed_score_only),
    n_grade_changed_cut_only = sum(out$grade_changed_cut_only),
    weights_old = w_old, weights_new = w_new,
    cut_old = old_cuts, cut_new = new_cuts,
    old_grade_counts = stats::setNames(oc, CFG$grade$labels),
    new_grade_counts_merged = stats::setNames(mc, CFG$grade$labels),
    own_new_grade_counts = stats::setNames(cnt(new_own$grade), CFG$grade$labels)
  )
  list(tbl = out, summary = sm, weight_change = weight_change,
       weights_by_method = weights_by_method,
       grade_cuts = grade_cuts, grade_shares = grade_shares,
       grade_transition = grade_transition,
       weights_old = w_old, weights_new = w_new,
       old_cuts = old_cuts, new_cuts = new_cuts,
       P_old = P_old, P_new = P_new)
}

# ---------------------------------------------------------------------
# 3. 方法一致性
# ---------------------------------------------------------------------
.ms_agreement <- function(ag_new, ag_old, old_pct_basis_min = NA_real_) {
  ms <- c("s_equal", "s_entropy", "s_critic", "s_topsis", "s_pca", "s_ahp")
  stat_one <- function(ag, scope, method_set) {
    S <- ag$spearman[method_set, method_set, drop = FALSE]
    v <- S[upper.tri(S)]
    tibble::tibble(
      scope = scope, n_methods = length(method_set), n_pairs = length(v),
      min_spearman = min(v), q25_spearman = as.numeric(stats::quantile(v, 0.25)),
      median_spearman = stats::median(v), mean_spearman = mean(v),
      max_spearman = max(v)
    )
  }
  stats <- dplyr::bind_rows(
    stat_one(ag_old, "old_38", ms),
    stat_one(ag_new, "merged_all", ms)
  ) %>% dplyr::mutate(n_basis = c(38L, NA_integer_))
  # 旧口径在 percentile 权重基准下的最低 Spearman（解释 lead 提到的 0.524）
  stats$old_percentile_basis_min <- c(old_pct_basis_min, NA_real_)

  # 无序方法对：旧 vs 新
  all_methods <- c(ms, "score")
  pairs <- list()
  for (i in seq_along(all_methods)) for (j in seq_along(all_methods)) {
    if (i < j) pairs[[length(pairs) + 1L]] <- c(all_methods[i], all_methods[j])
  }
  cmp <- dplyr::bind_rows(lapply(pairs, function(pp) {
    tibble::tibble(
      method_a = pp[1], method_b = pp[2],
      spearman_old = unname(ag_old$spearman[pp[1], pp[2]]),
      kendall_old = unname(ag_old$kendall[pp[1], pp[2]]),
      spearman_new = unname(ag_new$spearman[pp[1], pp[2]]),
      kendall_new = unname(ag_new$kendall[pp[1], pp[2]])
    )
  })) %>%
    dplyr::mutate(delta_spearman = spearman_new - spearman_old,
                  delta_kendall = kendall_new - kendall_old)

  score_corr <- tibble::tibble(
    method = ms,
    spearman_old = unname(ag_old$spearman[ms, "score"]),
    spearman_new = unname(ag_new$spearman[ms, "score"]),
    kendall_old = unname(ag_old$kendall[ms, "score"]),
    kendall_new = unname(ag_new$kendall[ms, "score"])
  ) %>% dplyr::mutate(delta_spearman = spearman_new - spearman_old)

  list(merged = ag_new, old = ag_old, stats = stats,
       compare_pairs = cmp, score_corr = score_corr,
       old_percentile_basis_min = old_pct_basis_min)
}

# ---------------------------------------------------------------------
# 4. 合并集稳健性（先 200 次试跑估时，再决定正式 iters）
# ---------------------------------------------------------------------
.ms_robust_one <- function(rb, scope, ids = NULL, scale_n = NULL) {
  boot <- rb$boot %>% dplyr::filter(variant == "combined")
  gs <- rb$grade_stability
  stb <- rb$score_tbl
  loo <- rb$loo
  if (!is.null(ids)) {
    boot <- boot %>% dplyr::filter(Model %in% ids)
    gs <- gs %>% dplyr::filter(Model %in% ids)
    stb <- stb %>% dplyr::filter(Model %in% ids)
    if (!is.null(loo)) loo <- loo %>% dplyr::filter(Model %in% ids)
  }
  n <- nrow(stb)
  if (is.null(scale_n)) scale_n <- n
  rw <- stb$ci_high - stb$ci_low
  sw <- stb$score_ci_high - stb$score_ci_low
  loo_s <- NULL
  if (!is.null(loo) && nrow(loo) > 0) {
    loo_s <- loo %>% dplyr::group_by(dropped) %>%
      dplyr::summarise(mean_abs = mean(abs(rank_delta)),
                       max_abs = max(abs(rank_delta)), .groups = "drop") %>%
      dplyr::arrange(dplyr::desc(mean_abs))
  }
  tibble::tibble(
    scope = scope, n = n, rank_scale_n = scale_n,
    iters = rb$iters, conf = rb$conf,
    rank_ci_coverage = mean(stb$ci_low <= stb$rank & stb$rank <= stb$ci_high),
    score_ci_coverage = mean(stb$score_ci_low <= stb$score & stb$score <= stb$score_ci_high),
    median_rank_ci_width = stats::median(rw),
    median_rank_ci_width_pct = 100 * stats::median(rw) / (scale_n - 1),
    mean_score_ci_width = mean(sw),
    median_stability_pm2 = stats::median(boot$stability_pm2),
    mean_stability_pm2 = mean(boot$stability_pm2),
    mean_grade_stability = mean(gs$grade_stability),
    median_grade_stability = stats::median(gs$grade_stability),
    n_grade_flips = sum(gs$grade_flips),
    share_grade_flips = mean(gs$grade_flips),
    mean_abs_loo_rank_delta = if (is.null(loo)) NA_real_ else mean(abs(loo$rank_delta)),
    max_abs_loo_rank_delta = if (is.null(loo)) NA_real_ else max(abs(loo$rank_delta)),
    worst_loo_metric = if (is.null(loo_s)) NA_character_ else loo_s$dropped[1],
    worst_loo_mean_abs = if (is.null(loo_s)) NA_real_ else loo_s$mean_abs[1]
  )
}

.ms_robustness <- function(merged, st_raw, old_cars, old_st, iters = NULL,
                           pilot_iters = 200L, budget_sec = 240,
                           conf = CFG$robust$conf_level, seed = CFG$seed,
                           verbose = TRUE) {
  .ms_require()
  N <- nrow(merged); own_ids <- merged$Model[merged$source == "own"]

  # ---- 小规模试跑 ----
  gc(reset = TRUE)
  t_p <- proc.time()[3]
  pilot_rb <- run_robustness(merged, st_raw, iters = as.integer(pilot_iters),
                             conf = conf, seed = seed, verbose = FALSE)
  pilot_sec <- proc.time()[3] - t_p
  .ms_msg(verbose, "稳健性试跑 iters=", pilot_iters, " 用时 ", sprintf("%.1f", pilot_sec),
          " 秒；按预算 ", budget_sec, " 秒选择正式 iters。")

  # ---- 正式 iters 选择 ----
  max_iters <- as.integer(CFG$robust$boot_iters)
  if (!is.null(iters)) {
    chosen <- as.integer(iters)
    why <- "调用方指定"
  } else {
    cands <- sort(unique(c(as.integer(pilot_iters), 300L, 500L, 750L, 1000L, 1500L, 2000L)),
                  decreasing = TRUE)
    cands <- cands[cands >= as.integer(pilot_iters) & cands <= max_iters]
    est <- pilot_sec * cands / pilot_iters
    ok <- cands[est <= budget_sec]
    chosen <- if (length(ok) > 0) max(ok) else as.integer(pilot_iters)
    why <- sprintf("试跑 %.1fs/200 次 → 预计 %.0fs；在 %ds 预算内选择 %d 次（CFG 默认 %d）",
                   pilot_sec, pilot_sec * chosen / pilot_iters, budget_sec,
                   chosen, max_iters)
  }
  .ms_msg(verbose, "正式稳健性 iters = ", chosen, "（", why, "）")

  if (chosen == pilot_iters) {
    rb <- pilot_rb; formal_sec <- 0
  } else {
    gc(reset = TRUE)
    t_f <- proc.time()[3]
    rb <- run_robustness(merged, st_raw, iters = chosen, conf = conf,
                         seed = seed, verbose = FALSE)
    formal_sec <- proc.time()[3] - t_f
  }
  robust_peak <- sum(gc()[, 6])

  # ---- 旧 38 辆的稳健性（同一 iters，作对照）----
  t_o <- proc.time()[3]
  old_rb <- run_robustness(old_cars, old_st, iters = chosen, conf = conf,
                           seed = seed, verbose = FALSE)
  old_robust_sec <- proc.time()[3] - t_o

  rs <- dplyr::bind_rows(
    .ms_robust_one(rb, "merged_all", ids = NULL, scale_n = N),
    .ms_robust_one(rb, "merged_own38", ids = own_ids, scale_n = N),
    .ms_robust_one(old_rb, "old_38", ids = NULL, scale_n = nrow(old_cars))
  )

  note <- if (chosen >= max_iters) {
    sprintf("正式 iters = %d（= CFG 默认），合并集全量可行；试跑 %d 次 %.1fs，正式 %.1fs。",
            chosen, pilot_iters, pilot_sec, formal_sec)
  } else {
    sprintf("受时间预算限制：试跑 %d 次 %.1fs，预计 %d 次超预算；正式只报告 iters = %d（CFG 默认 %d）。",
            pilot_iters, pilot_sec, max_iters, chosen, max_iters)
  }

  list(
    available = TRUE, iters = chosen, pilot_iters = as.integer(pilot_iters),
    pilot_sec = pilot_sec, formal_sec = formal_sec,
    old_robust_sec = old_robust_sec, conf = conf, seed = seed,
    budget_sec = budget_sec, chosen_reason = why,
    boot = rb$boot, loo = rb$loo, grade_stability = rb$grade_stability,
    score_tbl = rb$score_tbl, peak_mb = robust_peak,
    old_boot = old_rb$boot, old_loo = old_rb$loo,
    old_grade_stability = old_rb$grade_stability,
    summary = rs, note = note
  )
}

# ---------------------------------------------------------------------
# 5. 品牌定位 / 同级组 / 分布 / SUV 敏感性
# ---------------------------------------------------------------------
.ms_add_brand <- function(own, score_tbl, merged, min_n = 10L) {
  # 自有车品牌：优先合并表 manufacturer；缺失时兜底映射
  mfr <- as.character(merged$manufacturer[match(own$Model, merged$Model)])
  fb <- unname(.ms_own_brand_map()[own$Model])
  miss <- is.na(mfr) | !nzchar(mfr)
  mfr[miss] <- fb[miss]
  own$brand <- mfr

  ext <- score_tbl[score_tbl$source == "external", , drop = FALSE]
  ext_brand <- as.character(ext$manufacturer)
  own$brand_n <- NA_integer_; own$brand_rank <- NA_integer_
  own$brand_pct <- NA_real_; own$brand_n_enough <- FALSE
  for (i in seq_len(nrow(own))) {
    if (is.na(mfr[i]) || !nzchar(mfr[i])) next
    g <- ext$score[!is.na(ext_brand) & ext_brand == mfr[i]]
    n <- length(g); own$brand_n[i] <- n
    if (n >= min_n) {
      s <- own$score[i]
      own$brand_rank[i] <- 1L + sum(g > s)          # 并列取最小秩
      own$brand_pct[i] <- 100 * (sum(g < s) + 0.5 * sum(g == s)) / n
      own$brand_n_enough[i] <- TRUE
    }
  }
  own$brand_min_n <- as.integer(min_n)
  own
}

.ms_pick <- function(df, cands, default = NA) {
  for (nm in cands) if (nm %in% names(df)) return(df[[nm]])
  rep(default, nrow(df))
}

# 读取 peer-groups 模块产出（文件缺失时降级为 NA + available=FALSE）。
.ms_read_peer_groups <- function(own_models, verbose = TRUE) {
  tdir <- CFG$paths$tables
  p_rel <- file.path(tdir, "peer_group_relative.csv")
  p_pos <- file.path(tdir, "peer_group_own_positions.csv")
  p_asg <- file.path(tdir, "peer_group_assignments.csv")
  p_bmk <- file.path(tdir, "peer_group_benchmarks.csv")
  if (!file.exists(p_rel) && !file.exists(p_pos)) {
    return(list(
      available = FALSE, data = NULL,
      note = "未找到 peer_group_relative.csv / peer_group_own_positions.csv；同级组排名降级为 NA，整体排名分析仍然有效。"
    ))
  }
  rd <- function(p) readr::read_csv(p, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  rel <- if (file.exists(p_rel)) rd(p_rel) else NULL
  pos <- if (file.exists(p_pos)) rd(p_pos) else NULL
  asg <- if (file.exists(p_asg)) rd(p_asg) else NULL
  bmk <- if (file.exists(p_bmk)) rd(p_bmk) else NULL

  base <- if (!is.null(pos) && "Model" %in% names(pos)) pos else rel
  if (is.null(base) || !"Model" %in% names(base)) {
    return(list(available = FALSE, data = NULL,
                note = "peer_group 文件缺少 Model 列，无法关联；已降级。"))
  }
  base <- base[as.character(base$Model) %in% own_models, , drop = FALSE]

  out <- tibble::tibble(
    Model = as.character(base$Model),
    peer_group = as.character(.ms_pick(base, c("peer_group", "group"), NA_character_)),
    peer_group_label = as.character(.ms_pick(base, c("group_label", "peer_group_label"), NA_character_)),
    peer_group_n = as.numeric(.ms_pick(base, c("peer_group_n", "group_n", "n_group"), NA_real_)),
    peer_rank = as.numeric(.ms_pick(base, c("rel_rank", "peer_rank", "rank"), NA_real_)),
    peer_pct = as.numeric(.ms_pick(base, c("rel_pct", "peer_pct", "pct"), NA_real_)),
    peer_rel_index = as.numeric(.ms_pick(base, c("rel_index", "rel_index_arith"), NA_real_)),
    peer_benchmark = as.character(.ms_pick(base, c("benchmark_model", "benchmark"), NA_character_))
  )

  # 补 group_label / benchmark（若所用文件未带）
  if (!is.null(asg) && "Model" %in% names(asg)) {
    i <- match(out$Model, as.character(asg$Model))
    if (any(is.na(out$peer_group))) {
      out$peer_group[is.na(out$peer_group)] <- as.character(asg$peer_group)[i][is.na(out$peer_group)]
    }
    if (any(is.na(out$peer_group_label)) && "group_label" %in% names(asg)) {
      out$peer_group_label[is.na(out$peer_group_label)] <-
        as.character(asg$group_label)[i][is.na(out$peer_group_label)]
    }
  }
  if (!is.null(bmk) && "peer_group" %in% names(bmk) && "benchmark_model" %in% names(bmk)) {
    i <- match(out$peer_group, as.character(bmk$peer_group))
    need <- is.na(out$peer_benchmark)
    out$peer_benchmark[need] <- as.character(bmk$benchmark_model)[i][need]
  }
  # 补齐缺失的自有车行
  miss <- setdiff(own_models, out$Model)
  if (length(miss) > 0) {
    out <- dplyr::bind_rows(out, tibble::tibble(
      Model = miss, peer_group = NA_character_, peer_group_label = NA_character_,
      peer_group_n = NA_real_, peer_rank = NA_real_, peer_pct = NA_real_,
      peer_rel_index = NA_real_, peer_benchmark = NA_character_))
  }
  out <- out[match(own_models, out$Model), , drop = FALSE]
  list(available = TRUE, data = out,
       note = sprintf("已读取同级组结果：%d/%d 辆自有车有组内排名（组内按 rel_index 排名）。",
                      sum(!is.na(out$peer_rank)), length(own_models)))
}

.ms_add_peer <- function(own, verbose = TRUE) {
  peer <- .ms_read_peer_groups(own$Model, verbose = verbose)
  if (isTRUE(peer$available)) {
    own <- own %>% dplyr::left_join(peer$data, by = "Model")
  }
  if (!all(c("peer_group", "peer_group_label", "peer_group_n", "peer_rank",
             "peer_pct", "peer_rel_index", "peer_benchmark") %in% names(own))) {
    own$peer_group <- NA_character_; own$peer_group_label <- NA_character_
    own$peer_group_n <- NA_real_; own$peer_rank <- NA_real_; own$peer_pct <- NA_real_
    own$peer_rel_index <- NA_real_; own$peer_benchmark <- NA_character_
  }
  own$peer_group_available <- isTRUE(peer$available)
  own$peer_rank_available <- !is.na(own$peer_rank)
  attr(own, "peer_note") <- peer$note
  own
}

# 自有 38 辆 vs 扩展集 / perf 池内外部车 / 旧 38 的分数分布比较
.ms_distribution <- function(st_raw, old_st, merged, verbose = TRUE) {
  src <- merged$source[match(st_raw$Model, merged$Model)]
  own_sc <- st_raw$score[src == "own"]
  ext_sc <- st_raw$score[src == "external"]
  own_m <- st_raw$Model[src == "own"]
  ext_m <- st_raw$Model[src == "external"]
  pool_flag <- merged$source == "external" & !is.na(merged$pool_perf) & as.logical(merged$pool_perf)
  pool_m <- merged$Model[pool_flag]
  ext_pool_sc <- st_raw$score[st_raw$Model %in% pool_m]
  ext_nonpool_sc <- st_raw$score[st_raw$Model %in% setdiff(ext_m, pool_m)]
  old_sc <- old_st$score
  suv_ext_sc <- if ("body_style" %in% names(merged)) {
    sm <- merged$Model[merged$source == "external" & merged$body_style %in% c("SUV", "Crossover")]
    st_raw$score[st_raw$Model %in% sm]
  } else numeric(0)

  groups <- list(
    old_38 = old_sc, own_new_38 = own_sc, external_all = ext_sc,
    external_pool_perf = ext_pool_sc, external_not_pool = ext_nonpool_sc,
    external_suv_crossover = suv_ext_sc
  )
  dist <- dplyr::bind_rows(lapply(names(groups), function(g) {
    x <- groups[[g]]
    if (length(x) == 0) return(NULL)
    tibble::tibble(
      group = g, n = length(x), mean = mean(x), sd = stats::sd(x),
      min = min(x), q10 = as.numeric(stats::quantile(x, 0.10)),
      q25 = as.numeric(stats::quantile(x, 0.25)), median = stats::median(x),
      q75 = as.numeric(stats::quantile(x, 0.75)),
      q90 = as.numeric(stats::quantile(x, 0.90)), max = max(x)
    )
  }))

  auc <- (sum(outer(own_sc, ext_sc, ">")) + 0.5 * sum(outer(own_sc, ext_sc, "=="))) /
    (length(own_sc) * length(ext_sc))
  wt <- suppressWarnings(stats::wilcox.test(own_sc, ext_sc))
  kt <- suppressWarnings(stats::ks.test(own_sc, ext_sc))
  auc_pool <- (sum(outer(own_sc, ext_pool_sc, ">")) +
                 0.5 * sum(outer(own_sc, ext_pool_sc, "=="))) /
    (length(own_sc) * length(ext_pool_sc))
  auc_vec <- c(auc, auc_pool)
  cliffs_vec <- 2 * auc_vec - 1

  tests <- tibble::tibble(
    comparison = c("own_new_38_vs_external_all", "own_new_38_vs_external_pool_perf"),
    n_own = length(own_sc),
    n_ref = c(length(ext_sc), length(ext_pool_sc)),
    mean_diff = c(mean(own_sc) - mean(ext_sc), mean(own_sc) - mean(ext_pool_sc)),
    median_diff = c(stats::median(own_sc) - stats::median(ext_sc),
                    stats::median(own_sc) - stats::median(ext_pool_sc)),
    auc = auc_vec,
    cliffs_delta = cliffs_vec,
    wilcoxon_W = c(unname(wt$statistic), NA_real_),
    wilcoxon_p = c(wt$p.value, NA_real_),
    ks_D = c(unname(kt$statistic), NA_real_),
    ks_p = c(kt$p.value, NA_real_)
  )

  key <- list(
    n_own = length(own_sc), n_external = length(ext_sc), n_external_pool = length(ext_pool_sc),
    n_external_nonpool = length(ext_nonpool_sc), n_external_suv_crossover = length(suv_ext_sc),
    own_mean = mean(own_sc), own_median = stats::median(own_sc), own_sd = stats::sd(own_sc),
    own_min = min(own_sc), own_max = max(own_sc),
    ext_mean = mean(ext_sc), ext_median = stats::median(ext_sc), ext_sd = stats::sd(ext_sc),
    ext_pool_mean = mean(ext_pool_sc), ext_pool_median = stats::median(ext_pool_sc),
    old38_mean = mean(old_sc), old38_median = stats::median(old_sc), old38_sd = stats::sd(old_sc),
    mean_diff_own_vs_ext = mean(own_sc) - mean(ext_sc),
    median_diff_own_vs_ext = stats::median(own_sc) - stats::median(ext_sc),
    mean_diff_own_vs_pool = mean(own_sc) - mean(ext_pool_sc),
    median_diff_own_vs_pool = stats::median(own_sc) - stats::median(ext_pool_sc),
    auc_own_vs_ext = auc, cliffs_delta_own_vs_ext = 2 * auc - 1,
    auc_own_vs_pool = auc_pool, cliffs_delta_own_vs_pool = 2 * auc_pool - 1,
    wilcox_p = wt$p.value, ks_p = kt$p.value
  )
  list(table = dist, tests = tests, key = key, groups = groups)
}

.ms_own_topk <- function(own, N) {
  ks <- c(10L, 25L, 50L, 100L)
  pcts <- c(1, 5, 10)
  mk <- function(type, cutoff) {
    n_own <- sum(own$rank <= cutoff)
    tibble::tibble(
      type = type, cutoff = as.integer(cutoff), cutoff_pct_of_field = 100 * cutoff / N,
      n_own = n_own, pct_of_own = 100 * n_own / nrow(own),
      expected_if_random = nrow(own) * cutoff / N,
      enrichment = if (n_own > 0) (n_own / nrow(own)) / (cutoff / N) else 0,
      own_share_of_slots = n_own / cutoff
    )
  }
  dplyr::bind_rows(
    lapply(ks, function(k) mk("top_n", k)),
    lapply(pcts, function(p) mk("top_pct", floor(N * p / 100)))
  )
}

# SUV 校准池敏感性：主口径 perf 池 0 辆 SUV；若改用 SUV/Crossover 等同级池，
# 3 辆自有 SUV 的得分会如何变化？固定合并集权重，重新按替代池算百分位。
.ms_suv_sensitivity <- function(merged, st_raw, own, weights, pool, verbose = TRUE) {
  suv_models <- own$Model[own$is_suv]
  if (length(suv_models) == 0) return(NULL)
  metrics <- CFG$core_metrics
  w <- weights[metrics]
  pf <- build_benchmark_pool(pool)
  n_pool_suv <- if ("body_style" %in% names(pf)) sum(pf$body_style %in% c("SUV", "Crossover")) else NA_integer_
  ext <- merged[merged$source == "external", , drop = FALSE]
  own_suv <- merged[match(suv_models, merged$Model), , drop = FALSE]
  ext_pool_flag <- merged$source == "external" & !is.na(merged$pool_perf) & as.logical(merged$pool_perf)
  ext_pool <- merged[ext_pool_flag, , drop = FALSE]

  scenarios <- list(
    primary_perf_pool = ext_pool,
    extended_external_all = ext,
    extended_external_suv_crossover = ext[ext$body_style %in% c("SUV", "Crossover"), , drop = FALSE],
    extended_external_non_suv = ext[!ext$body_style %in% c("SUV", "Crossover"), , drop = FALSE]
  )

  rows <- list()
  # 主口径行：分数用 main（perf 池 3537 辆校准），对照池用 merged 中 2385 辆 pool_perf 车
  own_suv_main <- own[match(suv_models, own$Model), , drop = FALSE]
  pool_scores_main <- st_raw$score[st_raw$Model %in% ext_pool$Model]
  for (i in seq_len(nrow(own_suv_main))) {
    s <- own_suv_main$score[i]
    rows[[length(rows) + 1L]] <- tibble::tibble(
      scenario = "primary_perf_pool", basis = "main_score(calibrated_vs_full_perf_pool_n3537)",
      n_pool = nrow(ext_pool), n_pool_suv = n_pool_suv,
      Model = own_suv_main$Model[i], score = s,
      pct_vs_pool = 100 * (sum(pool_scores_main < s) + 0.5 * sum(pool_scores_main == s)) / length(pool_scores_main),
      rank_in_pool_plus_self = 1L + sum(pool_scores_main > s),
      merged_rank = own_suv_main$rank[i], merged_rank_pct = own_suv_main$rank_pct[i]
    )
  }
  for (sc in setdiff(names(scenarios), "primary_perf_pool")) {
    P <- scenarios[[sc]]
    if (nrow(P) == 0) next
    pct_pool <- matrix(NA_real_, nrow = nrow(P), ncol = length(metrics),
                       dimnames = list(NULL, metrics))
    pct_own <- matrix(NA_real_, nrow = nrow(own_suv), ncol = length(metrics),
                      dimnames = list(NULL, metrics))
    for (m in metrics) {
      pct_pool[, m] <- .empirical_percentile(P[[m]], P[[m]], .ms_direction(m))
      pct_own[, m]  <- .empirical_percentile(own_suv[[m]], P[[m]], .ms_direction(m))
    }
    pool_scores <- as.numeric(pct_pool %*% w)
    own_scores <- as.numeric(pct_own %*% w)
    for (i in seq_len(nrow(own_suv))) {
      s <- own_scores[i]
      rows[[length(rows) + 1L]] <- tibble::tibble(
        scenario = sc, basis = "alt_pool_recomputed",
        n_pool = nrow(P), n_pool_suv = sum(P$body_style %in% c("SUV", "Crossover")),
        Model = suv_models[i], score = s,
        pct_vs_pool = 100 * (sum(pool_scores < s) + 0.5 * sum(pool_scores == s)) / length(pool_scores),
        rank_in_pool_plus_self = 1L + sum(pool_scores > s),
        merged_rank = own_suv_main$rank[i], merged_rank_pct = own_suv_main$rank_pct[i]
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  key <- list(
    n_own_suv = length(suv_models),
    suv_models = paste(suv_models, collapse = "; "),
    n_pool_suv = n_pool_suv,
    own_suv_main_score_min = min(own_suv_main$score), own_suv_main_score_max = max(own_suv_main$score),
    own_suv_main_rank_min = min(own_suv_main$rank), own_suv_main_rank_max = max(own_suv_main$rank),
    alt_suv_score_min = min(out$score[out$scenario == "extended_external_suv_crossover"]),
    alt_suv_score_max = max(out$score[out$scenario == "extended_external_suv_crossover"]),
    alt_all_score_min = min(out$score[out$scenario == "extended_external_all"]),
    alt_all_score_max = max(out$score[out$scenario == "extended_external_all"]),
    pool_body_styles = paste(names(table(pf$body_style)), as.integer(table(pf$body_style)),
                             sep = "=", collapse = ", ")
  )
  list(table = out, key = key)
}

# ---------------------------------------------------------------------
# 6. 图（最多 3 张；全部 ggplot2:: 限定，避免 margin / count 掩盖）
# ---------------------------------------------------------------------
.ms_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size - 0.5),
      plot.caption = ggplot2::element_text(colour = "grey45", size = base_size - 1.5,
                                           hjust = 0, lineheight = 1.05),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold")
    )
}

.ms_fig_distribution <- function(res) {
  st <- res$score_tbl
  own <- res$own
  cuts <- attr(st, "grade_cuts")$cuts
  if (is.null(cuts)) cuts <- c(-Inf, res$summary$grade_cuts$cut1[2], res$summary$grade_cuts$cut2[2], Inf)
  N <- nrow(st)
  gs <- res$grade_shares %>% dplyr::filter(population == "merged_all") %>%
    dplyr::mutate(grade = factor(grade, levels = CFG$grade$labels)) %>%
    dplyr::arrange(grade)
  lab <- paste(sprintf("%s %.1f%%", as.character(gs$grade), 100 * gs$share), collapse = " | ")
  ext_all <- st$score[st$source == "external"]
  pool_models <- st$Model[st$source == "external" & st$in_pool %in% TRUE]
  ext_pool <- st$score[st$Model %in% pool_models]
  own_sc <- own$score
  old_sc <- own$old_score

  pA <- ggplot2::ggplot(st, ggplot2::aes(x = score, fill = grade)) +
    ggplot2::geom_histogram(binwidth = 1.5, boundary = 0, colour = "white", linewidth = 0.08) +
    ggplot2::geom_vline(xintercept = cuts[2:3], linetype = "dashed", colour = "grey20", linewidth = 0.45) +
    ggplot2::annotate("text", x = cuts[2], y = Inf, label = sprintf("%.1f", cuts[2]),
                      vjust = 1.25, hjust = -0.08, size = 3, colour = "grey20") +
    ggplot2::annotate("text", x = cuts[3], y = Inf, label = sprintf("%.1f", cuts[3]),
                      vjust = 1.25, hjust = -0.08, size = 3, colour = "grey20") +
    ggplot2::geom_rug(data = own, ggplot2::aes(x = score), inherit.aes = FALSE,
                      sides = "b", colour = "#c0392b", alpha = 0.75,
                      length = grid::unit(0.035, "npc")) +
    ggplot2::scale_fill_manual(values = CFG$grade$colors, drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(0, 102), breaks = seq(0, 100, 10), expand = c(0.01, 0)) +
    ggplot2::labs(
      title = sprintf("A. 合并集综合分分布（N = %s）", format(N, big.mark = ",")),
      subtitle = paste0("柱=合并集全部车辆；红色短须=自有 38 辆；虚线=新切点；", lab),
      x = "综合得分（0–100）", y = "车辆数", fill = "新分级"
    ) +
    .ms_theme(11) + ggplot2::theme(legend.position = "none")

  ecdf_df <- dplyr::bind_rows(
    tibble::tibble(score = ext_all, group = sprintf("扩展集外部车 (n=%s; 中位 %.1f)",
                                                    format(length(ext_all), big.mark = ","), stats::median(ext_all))),
    tibble::tibble(score = ext_pool, group = sprintf("perf 池内外部车 (n=%s; 中位 %.1f)",
                                                     format(length(ext_pool), big.mark = ","), stats::median(ext_pool))),
    tibble::tibble(score = own_sc, group = sprintf("自有 38·新口径 (中位 %.1f)", stats::median(own_sc))),
    tibble::tibble(score = old_sc, group = sprintf("自有 38·旧口径 (中位 %.1f)", stats::median(old_sc)))
  )
  pB <- ggplot2::ggplot(ecdf_df, ggplot2::aes(x = score, colour = group)) +
    ggplot2::stat_ecdf(linewidth = 0.9, pad = FALSE) +
    ggplot2::scale_colour_manual(values = c("#b8c4ce", "#6a8ca8", "#c0392b", "#e67e22")) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2, byrow = TRUE)) +
    ggplot2::scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
    ggplot2::labs(
      title = "B. 累积分布：自有 38 辆 vs 扩展集",
      subtitle = "旧口径=旧权重（38 辆 minmax 基准）；扩展集含大量低性能车，自有车整体显著偏高",
      x = "综合得分（0–100）", y = "累积比例", colour = NULL
    ) +
    .ms_theme(11) + ggplot2::theme(legend.text = ggplot2::element_text(size = 8.2))

  p <- patchwork::wrap_plots(pA, pB, ncol = 2, widths = c(1.12, 1))
  p + patchwork::plot_annotation(
    title = "合并数据集评分：分数分布与自有 38 辆的位置",
    subtitle = sprintf("基准池 = perf（hp n=%s）；扩展集 = 全表 Petrol·year≥2000·乘用车 9 类车身·hp≥150·5 指标完整；合并 N=%s",
                       format(res$summary$pool_n[["hp"]], big.mark = ","), format(N, big.mark = ",")),
    caption = paste0("注：3 辆自有 SUV 的百分位由不含 SUV 的 perf 池校准（池内 SUV/Crossover = 0），",
                     "其低分部分是车身类型错配；见 merged_suv_sensitivity.csv。"),
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 15),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.2),
      plot.caption = ggplot2::element_text(colour = "grey45", size = 8.2, hjust = 0)
    )
  )
}

.ms_fig_rank_position <- function(res) {
  own <- res$own
  N <- res$summary$n_merged
  xmin <- max(0, floor(min(own$rank_pct, na.rm = TRUE) / 10) * 10 - 5)
  own <- own %>% dplyr::mutate(
    Model = forcats::fct_reorder(Model, -rank),
    suv = factor(is_suv, levels = c(FALSE, TRUE), labels = c("其他", "SUV"))
  )
  p <- ggplot2::ggplot(own, ggplot2::aes(x = rank_pct, y = Model)) +
    ggplot2::geom_vline(xintercept = c(90, 95, 99), linetype = "dotted",
                        colour = "grey55", linewidth = 0.45) +
    ggplot2::annotate("text", x = c(90, 95, 99), y = Inf,
                      label = c("top 10%", "top 5%", "top 1%"),
                      vjust = 1.2, hjust = 1.1, size = 2.8, colour = "grey40") +
    ggplot2::geom_point(ggplot2::aes(colour = grade, shape = suv), size = 2.9) +
    ggplot2::geom_text(ggplot2::aes(label = rank), hjust = -0.28, size = 2.55,
                       colour = "grey30") +
    ggplot2::scale_colour_manual(values = CFG$grade$colors, drop = FALSE) +
    ggplot2::scale_shape_manual(values = c("其他" = 16, "SUV" = 17), drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(xmin, 103.5),
                                breaks = seq(ceiling(xmin / 10) * 10, 100, 10),
                                expand = ggplot2::expansion(mult = c(0.005, 0.005))) +
    ggplot2::labs(
      title = "自有 38 辆在合并数据集中的排名位置",
      subtitle = sprintf("横轴 = 合并集名次百分位（100 = 第 1 名）；点旁数字 = 合并集名次（N = %s）；颜色 = 新分级；▲ = SUV",
                         format(N, big.mark = ",")),
      x = "合并集名次百分位（越高越好）", y = NULL, colour = "新分级", shape = "车身类型",
      caption = "注：名次为 ties.method='min' 的竞赛秩；原始综合分见 merged_scores.csv。3 辆 SUV 的百分位校准池不含 SUV，排名位置须结合该口径限制解读。"
    ) +
    .ms_theme(11) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 7.6, colour = "grey15"),
      panel.grid.major.y = ggplot2::element_line(colour = "grey94", linewidth = 0.3),
      legend.position = "bottom"
    ) +
    ggplot2::guides(colour = ggplot2::guide_legend(order = 1),
                    shape = ggplot2::guide_legend(order = 2))
  p
}

.ms_fig_old_new <- function(res) {
  own <- res$own
  sm <- res$summary$old_new
  # 面板 A：旧 38 辆名次 vs 新权重的自有 38 内部名次
  movers <- own %>% dplyr::filter(abs(delta_rank_like4like) >= 2)
  pA <- ggplot2::ggplot(own, ggplot2::aes(x = old_rank, y = new_rank_own)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") +
    ggplot2::geom_point(ggplot2::aes(colour = grade), size = 2.6) +
    ggrepel::geom_text_repel(data = movers, ggplot2::aes(label = Model),
                             size = 2.55, min.segment.length = 0, max.overlaps = 30,
                             seed = 1, colour = "grey20") +
    ggplot2::scale_colour_manual(values = CFG$grade$colors, drop = FALSE) +
    ggplot2::scale_x_continuous(breaks = c(1, seq(5, 35, 5), 38)) +
    ggplot2::scale_y_reverse(breaks = c(1, seq(5, 35, 5), 38)) +
    ggplot2::labs(
      title = "A. 自有 38 辆内部名次（权重效应）",
      subtitle = sprintf("旧 38 权重 → 合并集权重；Spearman=%.3f，平均|Δ名次|=%.2f，最大=%d（仅 38 辆内部，与分母无关）",
                         sm$spearman_rank_own, sm$mean_abs_delta_rank_like4like,
                         as.integer(sm$max_abs_delta_rank_like4like)),
      x = "旧口径名次（仅 38 辆，1 = 最好）",
      y = "新口径名次（仅自有 38 辆内部，1 = 最好）", colour = "新分级"
    ) +
    .ms_theme(10.5) + ggplot2::theme(legend.position = "none")

  # 面板 B：旧 38 名次百分位 vs 合并集名次百分位
  lab_models <- c("Ferrari 296 GTB", "Ferrari 488 GTB", "Aventador SVJ",
                  "KTM X-BOW GT", "Civic Type R", "MINI Clubman JCW",
                  "BMW X5 xDrive40i", "Benz GLE 450 3.0", "Benz GLE 450 2.5",
                  "911 Carrera 4S")
  labB <- own %>% dplyr::filter(Model %in% lab_models)
  pB <- ggplot2::ggplot(own, ggplot2::aes(x = old_rank_pct, y = rank_pct)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey55") +
    ggplot2::geom_segment(ggplot2::aes(xend = old_rank_pct, yend = rank_pct),
                          colour = "grey75", linewidth = 0.35) +
    ggplot2::geom_point(ggplot2::aes(colour = grade), size = 2.6) +
    ggrepel::geom_text_repel(data = labB, ggplot2::aes(label = Model),
                             size = 2.55, min.segment.length = 0, max.overlaps = 40,
                             seed = 2, colour = "grey20") +
    ggplot2::scale_colour_manual(values = CFG$grade$colors, drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(0, 101), breaks = seq(0, 100, 20)) +
    ggplot2::scale_y_continuous(limits = c(0, 101), breaks = seq(0, 100, 20)) +
    ggplot2::labs(
      title = "B. 名次百分位：旧 38 辆 vs 合并集（分母/竞争效应）",
      subtitle = sprintf("对角线 = 分位不变；合并后分母 38→%s 且扩展集含大量低性能车，自有车分位普遍上移；最大|Δ名次|=%s",
                         format(res$summary$n_merged, big.mark = ","),
                         format(as.integer(sm$max_abs_delta_rank_raw), big.mark = ",")),
      x = "旧 38 辆名次百分位（1 = 最好）",
      y = "合并集名次百分位（1 = 最好）", colour = "新分级"
    ) +
    .ms_theme(10.5) + ggplot2::theme(legend.position = "right",
                                     legend.key.size = grid::unit(0.35, "cm"))

  p <- patchwork::wrap_plots(pA, pB, ncol = 2, widths = c(1, 1.08))
  p + patchwork::plot_annotation(
    title = "新旧口径排名对照：同一批 38 辆",
    subtitle = sprintf("新口径：合并集评分（N=%s）；旧口径：仅 38 辆评分。分数与名次的差异来源=百分位(不变)/权重(变)/切点(变)/排名分母(38→%s)",
                       format(res$summary$n_merged, big.mark = ","), format(res$summary$n_merged, big.mark = ",")),
    caption = paste0("读法：A 图看权重变化造成的自有车内部次序变化（点在对角线上下）；",
                     "B 图看点相对对角线整体上移=分母/竞争效应。百分位在两种口径下完全相同（逐车最大绝对差=",
                     format(sm$max_abs_pct_diff, scientific = TRUE, digits = 2), "）。"),
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 15),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.2),
      plot.caption = ggplot2::element_text(colour = "grey45", size = 8.2, hjust = 0)
    )
  )
}

.ms_make_figures <- function(res) {
  list(
    distribution = .ms_fig_distribution(res),
    rank_position = .ms_fig_rank_position(res),
    old_new = .ms_fig_old_new(res)
  )
}

# ---------------------------------------------------------------------
# 7. 冒烟测试
# ---------------------------------------------------------------------
run_merged_smoke_tests <- function(res) {
  st <- res$score_tbl; own <- res$own; on <- res$old_new
  N <- nrow(st)
  out <- list()
  add <- function(label, ok, detail = "") {
    out[[length(out) + 1L]] <<- tibble::tibble(test = label, passed = isTRUE(ok), detail = detail)
  }

  add("合并集评分无 NA 分数", all(!is.na(st$score)),
      sprintf("NA=%d / n=%d；score 范围 [%.2f, %.2f]", sum(is.na(st$score)), N, min(st$score), max(st$score)))
  add("合并集评分无 NA 百分位",
      all(!is.na(as.matrix(st[, paste0("pct_", CFG$core_metrics)]))),
      sprintf("NA 单元格=%d", sum(is.na(as.matrix(st[, paste0("pct_", CFG$core_metrics)])))))
  add("合并集分数与加权百分位闭合",
      max(abs(st$score - as.numeric(as.matrix(st[, paste0("pct_", CFG$core_metrics)]) %*%
                                       attr(st, "weights")$weights[CFG$core_metrics]))) < 1e-8,
      "max |score - Σw·pct| < 1e-8")
  add("排名连续（rank_seq 覆盖 1..N）",
      identical(sort(st$rank_seq), seq_len(N)) && min(st$rank) == 1L && max(st$rank) == N,
      sprintf("N=%d；rank 唯一值=%d（并列用 ties.method='min'，存在跳号）；rank_seq 为确定性 1..N 连续序号",
              N, length(unique(st$rank))))
  add("rank 与 score 一致（ties.method='min'）",
      identical(as.integer(st$rank), as.integer(rank(-st$score, ties.method = "min"))),
      "identical(rank, rank(-score, ties.method='min'))")
  add("自有 38 辆可由 source == 'own' 精确筛出",
      sum(st$source == "own") == 38L && nrow(own) == 38L &&
        setequal(own$Model, st$Model[st$source == "own"]) &&
        setequal(own$Model, res$old_new$Model) &&
        all(own$source == "own"),
      sprintf("score_tbl 中 own=%d；own 表=%d 行；Model 与旧口径完全一致",
              sum(st$source == "own"), nrow(own)))
  add("合并集 Model 唯一",
      !anyDuplicated(st$Model) && !anyDuplicated(res$old_new$Model),
      sprintf("n=%d，重复=%d", N, sum(duplicated(st$Model))))
  add("合并集分级三档均非空",
      all(table(st$grade) > 0),
      paste(names(table(st$grade)), as.integer(table(st$grade)), sep = "=", collapse = ", "))
  # 自指偏差有界：|Δpct| <= 50/min(n_pool_m)，score 同界
  bound <- 50 / min(res$pool_n)
  si <- res$self_inclusion
  add("自指偏差有界（|Δpct| ≤ 50/min(n_pool)）",
      max(si$max_abs_delta_pct) <= bound + 1e-8 &&
        max(abs(si$delta_score)) <= bound + 1e-8,
      sprintf("max|Δpct|=%.6fpp，max|Δscore|=%.6f，理论界=%.6fpp；池内=%d，池外/自有=0 差异",
              max(si$max_abs_delta_pct), max(abs(si$delta_score)), bound, sum(si$in_pool)))
  add("自指偏差仅影响池内车辆",
      all(abs(si$delta_pct_hp[!si$in_pool]) == 0) && all(abs(si$delta_score[!si$in_pool]) == 0) ||
        all(si$max_abs_delta_pct[!si$in_pool] == 0),
      sprintf("池外车辆 max|Δpct|=%g；own 中受影响=%d",
              max(si$max_abs_delta_pct[!si$in_pool]), sum(si$is_own & si$max_abs_delta_pct > 0)))
  add("新旧对照表 38 行齐全且关键字段无 NA",
      nrow(on) == 38L && !anyNA(on[, c("old_score", "old_rank", "new_score", "new_rank",
                                       "old_grade", "new_grade")]) &&
        !anyDuplicated(on$Model) && setequal(on$Model, own$Model),
      sprintf("行数=%d；NA 关键字段=%d；Model 不重复=%s",
              nrow(on), sum(is.na(on[, c("old_score", "old_rank", "new_score", "new_rank",
                                         "old_grade", "new_grade")])), !anyDuplicated(on$Model)))
  add("新旧对照分数/名次分解闭合",
      max(abs(on$delta_score - (on$delta_score_pct_effect + on$delta_score_weight_effect +
                                  on$delta_score_interaction))) < 1e-8 &&
        max(abs(on$delta_rank - (on$delta_rank_like4like + on$delta_rank_denominator))) < 1e-8,
      sprintf("score 闭合误差=%.2e；rank 闭合误差=%.2e；max|Δpct|=%.2e",
              max(abs(on$delta_score - (on$delta_score_pct_effect + on$delta_score_weight_effect +
                                          on$delta_score_interaction))),
              max(abs(on$delta_rank - (on$delta_rank_like4like + on$delta_rank_denominator))),
              max(abs(on$delta_score_pct_effect))))
  add("合并集权重和为 1 且均为正",
      abs(sum(attr(st, "weights")$weights) - 1) < 1e-8 && all(attr(st, "weights")$weights > 0),
      paste(sprintf("%s=%.4f", names(attr(st, "weights")$weights),
                    attr(st, "weights")$weights), collapse = ", "))
  # 旧口径与当前 output/tables/scores.csv 对照（若存在）
  old_csv <- file.path(CFG$paths$tables, "scores.csv")
  if (file.exists(old_csv)) {
    sc <- readr::read_csv(old_csv, show_col_types = FALSE, progress = FALSE)
    i <- match(sc$Model, on$Model)
    ok_old <- sum(!is.na(i)) == 38L && max(abs(sc$score - on$old_score[i]), na.rm = TRUE) < 1e-8
    add("旧 38 辆口径与当前 scores.csv 一致", ok_old,
        sprintf("max|Δscore|=%.2e（对照 %d 辆）", max(abs(sc$score - on$old_score[i]), na.rm = TRUE), sum(!is.na(i))))
  } else {
    add("旧 38 辆口径与当前 scores.csv 一致", TRUE, "scores.csv 不存在，跳过")
  }
  # 方法一致性矩阵
  ag <- res$agreement$merged$spearman
  ms <- c("s_equal", "s_entropy", "s_critic", "s_topsis", "s_pca", "s_ahp", "score")
  add("方法一致性 Spearman 矩阵完整（7×7，无 NA）",
      all(ms %in% rownames(ag)) && all(ms %in% colnames(ag)) && !anyNA(ag[ms, ms]) &&
        max(abs(ag[ms, ms] - t(ag[ms, ms]))) < 1e-12,
      sprintf("7×7 对称；最小非对角=%.3f", min(ag[ms, ms][upper.tri(diag(7))])))
  # 稳健性
  if (!is.null(res$robustness)) {
    rb <- res$robustness
    add("合并集稳健性 CI 覆盖点估计（rank & score）",
        all(st$ci_low <= st$rank & st$rank <= st$ci_high) &&
          all(st$score_ci_low <= st$score & st$score <= st$score_ci_high) &&
          nrow(rb$grade_stability) == N,
        sprintf("iters=%d；rank CI 覆盖=%.1f%%，score CI 覆盖=%.1f%%；grade_stability 行数=%d",
                rb$iters, 100 * mean(st$ci_low <= st$rank & st$rank <= st$ci_high),
                100 * mean(st$score_ci_low <= st$score & st$score <= st$score_ci_high),
                nrow(rb$grade_stability)))
    add("稳健性只跑可行规模的 iters（试跑→正式）",
        isTRUE(rb$iters >= rb$pilot_iters) && is.finite(rb$pilot_sec),
        sprintf("pilot=%d 次 %.1fs；正式=%d 次 %.1fs；note=%s",
                rb$pilot_iters, rb$pilot_sec, rb$iters, rb$formal_sec, rb$note))
  } else {
    add("合并集稳健性 CI 覆盖点估计（rank & score）", TRUE, "robust=FALSE，未运行稳健性")
  }
  # 同级组降级
  peer_ok <- (isTRUE(own$peer_group_available[1]) && sum(own$peer_rank_available) == 38L) ||
    (!isTRUE(own$peer_group_available[1]) && all(is.na(own$peer_rank)))
  add("同级组：可用时 38 辆齐全；缺失时干净降级",
      peer_ok,
      if (isTRUE(own$peer_group_available[1]))
        sprintf("peer_group 可用，%d/38 有组内排名", sum(own$peer_rank_available))
      else "peer_group 文件缺失，peer_rank 全 NA；整体排名分析不受影响")
  # SUV 口径限制已量化
  suv_ok <- !is.null(res$suv_sensitivity) &&
    all(c("primary_perf_pool", "extended_external_suv_crossover") %in% res$suv_sensitivity$table$scenario) &&
    isTRUE(all.equal(as.numeric(res$suv_sensitivity$key$n_pool_suv), 0))
  add("SUV 校准池限制已量化（perf 池 SUV=0；有替代池敏感性）", suv_ok,
      if (suv_ok) sprintf("自有 SUV=%d；perf 池 SUV/Crossover=%d；SUV 池敏感性 %d 行",
                          res$suv_sensitivity$key$n_own_suv, res$suv_sensitivity$key$n_pool_suv,
                          nrow(res$suv_sensitivity$table)) else "SUV 敏感性缺失")
  dplyr::bind_rows(out)
}

# ---------------------------------------------------------------------
# 8. 主函数
# ---------------------------------------------------------------------
run_merged_scoring <- function(merged, pool = CFG$benchmark$primary, verbose = TRUE,
                               robust = TRUE, pilot_iters = 200L,
                               robust_iters = NULL, robust_budget_sec = 240,
                               conf = CFG$robust$conf_level, seed = CFG$seed,
                               brand_min_n = 10L) {
  .ms_require()
  t_start <- proc.time()[3]
  source_info <- attr(merged, "merged_source")
  if (is.null(source_info)) source_info <- "caller_supplied"
  merged <- .ms_prepare_merged(merged, verbose = verbose)
  N <- nrow(merged); N_own <- sum(merged$source == "own")
  metrics <- CFG$core_metrics
  .ms_msg(verbose, "合并集：N = ", N, "（own ", N_own, " + external ", N - N_own,
          "）；来源 = ", source_info, "；评分基准池 = ", pool, "；权重基准 = minmax")

  # ---- 旧 38 辆基线（canonical load_our_cars；若与合并表自有行不一致则用合并表自有行）----
  t0 <- proc.time()[3]
  own_raw <- tryCatch(load_our_cars(verbose = FALSE), error = function(e) NULL)
  m_own <- merged[merged$source == "own", , drop = FALSE]
  old_cars <- m_own
  if (!is.null(own_raw) && setequal(as.character(own_raw$Model), m_own$Model)) {
    oi <- match(m_own$Model, as.character(own_raw$Model))
    same_metrics <- all(abs(as.matrix(own_raw[oi, metrics, drop = FALSE]) -
                              as.matrix(m_own[, metrics, drop = FALSE])) < 1e-9)
    if (same_metrics) {
      old_cars <- own_raw
    } else {
      .ms_msg(verbose, "!! merged 自有 38 辆核心指标与 load_our_cars() 不一致；旧口径改用 merged 自有行。")
    }
  } else {
    .ms_msg(verbose, "!! 无法用 load_our_cars() 对齐旧口径 Model；旧口径改用 merged 自有行。")
  }
  old_st <- compute_scores(old_cars, pool = pool, weight_basis = "minmax", verbose = FALSE)
  # 额外：旧口径 percentile 权重基准下的方法一致性（lead 提到的 0.524 来源）
  old_pct_st <- compute_scores(old_cars, pool = pool, weight_basis = "percentile", verbose = FALSE)
  old_pct_ag <- method_agreement(old_pct_st)
  ms6 <- c("s_equal", "s_entropy", "s_critic", "s_topsis", "s_pca", "s_ahp")
  old_pct_min <- min(old_pct_ag$spearman[ms6, ms6][upper.tri(diag(6))])
  old_baseline_sec <- proc.time()[3] - t0

  # ---- 合并集评分（含耗时/内存）----
  gc(reset = TRUE)
  t_sc <- proc.time()[3]
  st_raw <- compute_scores(merged, pool = pool, weight_basis = "minmax", verbose = verbose)
  score_sec <- proc.time()[3] - t_sc
  g_sc <- gc(); score_peak_mb <- sum(g_sc[, 6])
  if (anyNA(st_raw$score)) stop("合并集评分出现 NA 分数：请检查核心指标完整性。")
  pool_info <- attr(st_raw, "pool_info")
  pool_n <- pool_info$pool_n
  pool_n <- pool_n[metrics]
  .ms_msg(verbose, "合并集评分完成：", sprintf("%.2f", score_sec), " 秒；R gc 峰值 ",
          sprintf("%.0f", score_peak_mb), " MB；分级切点 = ",
          paste(sprintf("%.2f", attr(st_raw, "grade_cuts")$cuts[2:3]), collapse = " / "))

  # ---- 自指偏差 ----
  t_si <- proc.time()[3]
  si <- .ms_self_inclusion(merged, st_raw, pool, attr(st_raw, "weights")$weights,
                           verbose = verbose)
  self_sec <- proc.time()[3] - t_si
  .ms_msg(verbose, "自指偏差：池内 ", sum(si$tbl$in_pool), "/", N,
          "；max|Δpct| = ", sprintf("%.4f", si$key$max_abs_delta_pct), "pp（界 ",
          sprintf("%.4f", si$key$bound_pp), "pp）；max|Δscore| = ",
          sprintf("%.4f", si$key$max_abs_delta_score))

  # ---- 新旧对照 ----
  t_on <- proc.time()[3]
  on <- .ms_old_new(old_cars, old_st, st_raw, merged, pool, verbose = verbose)
  old_new_sec <- proc.time()[3] - t_on
  .ms_msg(verbose, "新旧对照：Δscore 仅来自权重（max|Δpct|=",
          format(on$summary$max_abs_pct_diff, scientific = TRUE, digits = 2),
          "）；Δ名次 raw 均值 ", sprintf("%.0f", on$summary$mean_delta_rank_raw),
          "，其中分母部分 ", sprintf("%.0f", on$summary$mean_delta_rank_denominator),
          "、自有内部 ", sprintf("%.2f", on$summary$mean_delta_rank_like4like),
          "；档位变化 ", on$summary$n_grade_changed, "/38（旧切点下仅分数变化致 ",
          on$summary$n_grade_changed_score_only, " 辆，旧分数下仅切点变化致 ",
          on$summary$n_grade_changed_cut_only, " 辆）")

  # ---- 方法一致性 ----
  t_ag <- proc.time()[3]
  ag_new <- method_agreement(st_raw)
  ag_old <- method_agreement(old_st)
  agreement <- .ms_agreement(ag_new, ag_old, old_pct_basis_min = old_pct_min)
  agreement_sec <- proc.time()[3] - t_ag

  # ---- 稳健性 ----
  rob <- NULL
  if (isTRUE(robust)) {
    rob <- .ms_robustness(merged, st_raw, old_cars, old_st,
                          iters = robust_iters, pilot_iters = pilot_iters,
                          budget_sec = robust_budget_sec, conf = conf, seed = seed,
                          verbose = verbose)
  } else {
    .ms_msg(verbose, "稳健性：robust=FALSE，跳过。")
  }
  robust_peak_mb <- if (is.null(rob)) NA_real_ else rob$peak_mb

  # ---- 组装 score_tbl（有稳健性则并入 CI / 稳定性）----
  base_tbl <- if (!is.null(rob)) {
    # run_robustness 返回的 score_tbl 已带 CI；补充 combined 名次稳定性与 grade 稳定性
    tmp <- rob$boot %>% dplyr::filter(variant == "combined") %>%
      dplyr::select(Model, stability_pm2, rank_median, score_mean, score_sd)
    gs <- rob$grade_stability %>% dplyr::select(Model, grade_modal, grade_stability, grade_flips)
    rb_st <- rob$score_tbl
    rb_st %>% dplyr::left_join(tmp, by = "Model") %>% dplyr::left_join(gs, by = "Model")
  } else {
    st_raw
  }
  if (!all(c("ci_low", "ci_high", "score_ci_low", "score_ci_high") %in% names(base_tbl))) {
    for (cc in c("ci_low", "ci_high", "score_ci_low", "score_ci_high")) base_tbl[[cc]] <- NA_real_
  }
  for (cc in c("stability_pm2", "rank_median", "score_mean", "score_sd",
               "grade_modal", "grade_stability", "grade_flips")) {
    if (!cc %in% names(base_tbl)) base_tbl[[cc]] <- NA
  }
  meta_cols <- merged %>%
    dplyr::select(Model, source, car_id, manufacturer, year, body_style, pool_perf)
  in_pool_rows <- merged$source == "external" &
    !is.na(merged$pool_perf) & as.logical(merged$pool_perf)
  meta_cols$in_pool <- in_pool_rows[match(meta_cols$Model, merged$Model)]
  score_tbl <- base_tbl %>% dplyr::left_join(meta_cols, by = "Model")
  score_tbl <- score_tbl %>%
    dplyr::arrange(rank, Model) %>%
    dplyr::mutate(
      is_own = source == "own",
      rank_pct = 100 * (1 - (rank - 1) / (N - 1)),
      rank_seq = as.integer(rank(-score, ties.method = "first"))
    )
  for (a in c("weights", "weight_basis", "grade_cuts", "pca", "pool_info",
              "percentile_matrix", "percentile_matrix_order")) {
    attr(score_tbl, a) <- attr(st_raw, a)
  }

  # ---- 自有 38 辆定位表 ----
  t_own <- proc.time()[3]
  own <- on$tbl %>%
    dplyr::rename(score = new_score, rank = new_rank, rank_pct = new_rank_pct,
                  grade = new_grade) %>%
    dplyr::left_join(
      score_tbl %>% dplyr::select(Model, source, car_id, manufacturer, year, body_style,
                                  in_pool, hp, torque, maxsp, spup, weight, bkmr,
                                  tidyselect::any_of(c("pct_hp", "pct_torque", "pct_maxsp",
                                                       "pct_spup", "pct_weight", "pct_bkmr"))),
      by = "Model"
    ) %>%
    dplyr::left_join(
      score_tbl %>% dplyr::select(Model, tidyselect::any_of(c(
        "ci_low", "ci_high", "score_ci_low", "score_ci_high", "stability_pm2",
        "rank_median", "score_mean", "score_sd", "grade_modal", "grade_stability",
        "grade_flips"))),
      by = "Model"
    )
  own$top_pct <- 100 * own$rank / N
  own$score_pct_external <- .empirical_percentile(own$score, score_tbl$score[score_tbl$source == "external"], "higher")
  pool_models <- score_tbl$Model[score_tbl$source == "external" & score_tbl$in_pool %in% TRUE]
  own$score_pct_ext_pool <- .empirical_percentile(own$score, score_tbl$score[score_tbl$Model %in% pool_models], "higher")
  own$score_pct_own <- .empirical_percentile(own$score, own$score, "higher")
  ext_sc <- score_tbl$score[score_tbl$source == "external"]
  own$score_z_ext <- (own$score - mean(ext_sc)) / stats::sd(ext_sc)
  own$is_suv <- own$body_style %in% c("SUV", "Crossover") | own$Model %in% .ms_own_suv_models()
  own <- .ms_add_brand(own, score_tbl, merged, min_n = brand_min_n)
  own <- .ms_add_peer(own, verbose = verbose)
  peer_note <- attr(own, "peer_note"); attr(own, "peer_note") <- NULL
  own <- own %>% dplyr::arrange(rank, Model)
  own_sec <- proc.time()[3] - t_own

  # ---- 分布比较 / top-k / SUV 敏感性 ----
  dist <- .ms_distribution(st_raw, old_st, merged, verbose = verbose)
  topk <- .ms_own_topk(own, N)
  suv_sens <- .ms_suv_sensitivity(merged, st_raw, own, attr(st_raw, "weights")$weights,
                                  pool, verbose = verbose)
  if (!is.null(suv_sens)) {
    own <- own %>% dplyr::left_join(
      suv_sens$table %>% dplyr::filter(scenario == "extended_external_suv_crossover") %>%
        dplyr::transmute(Model, suv_alt_score_suvpool = score,
                         suv_alt_pct_suvpool = pct_vs_pool),
      by = "Model")
  } else {
    own$suv_alt_score_suvpool <- NA_real_; own$suv_alt_pct_suvpool <- NA_real_
  }

  # ---- 关键汇总 ----
  w_old <- on$weights_old; w_new <- on$weights_new
  gs_new <- on$grade_cuts[on$grade_cuts$population == "merged_all", ]
  gs_old <- on$grade_cuts[on$grade_cuts$population == "old_38", ]
  own_g_new <- table(factor(own$grade, levels = CFG$grade$labels))
  agreement_stats <- agreement$stats
  merged_ag <- agreement_stats[agreement_stats$scope == "merged_all", ]
  old_ag <- agreement_stats[agreement_stats$scope == "old_38", ]
  on_sm <- on$summary; si_k <- si$key; dk <- dist$key
  rv <- function(scope, col) {
    if (is.null(rob)) return(NA_real_)
    x <- rob$summary[[col]][rob$summary$scope == scope]
    if (length(x) == 0) NA_real_ else x
  }

  sm_tbl <- dplyr::bind_rows(
    tibble::tibble(section = "data", key = "n_merged", value = as.character(N)),
    tibble::tibble(section = "data", key = "n_own", value = as.character(N_own)),
    tibble::tibble(section = "data", key = "n_external", value = as.character(N - N_own)),
    tibble::tibble(section = "data", key = "n_pool_members", value = as.character(si_k$n_in_pool)),
    tibble::tibble(section = "data", key = "share_pool_members", value = sprintf("%.4f", si_k$share_in_pool)),
    tibble::tibble(section = "data", key = "n_own_suv", value = as.character(sum(own$is_suv))),
    tibble::tibble(section = "data", key = "pool", value = as.character(pool)),
    tibble::tibble(section = "data", key = "weight_basis", value = "minmax"),
    tibble::tibble(section = "data", key = "merged_source", value = as.character(source_info)),
    tibble::tibble(section = "data", key = "seed", value = as.character(seed)),
    tibble::tibble(section = "timing", key = "score_sec", value = sprintf("%.2f", score_sec)),
    tibble::tibble(section = "timing", key = "old_baseline_sec", value = sprintf("%.2f", old_baseline_sec)),
    tibble::tibble(section = "timing", key = "self_inclusion_sec", value = sprintf("%.2f", self_sec)),
    tibble::tibble(section = "timing", key = "old_new_sec", value = sprintf("%.2f", old_new_sec)),
    tibble::tibble(section = "timing", key = "agreement_sec", value = sprintf("%.2f", agreement_sec)),
    tibble::tibble(section = "timing", key = "own_table_sec", value = sprintf("%.2f", own_sec)),
    tibble::tibble(section = "timing", key = "robust_pilot_sec", value = if (is.null(rob)) NA_character_ else sprintf("%.2f", rob$pilot_sec)),
    tibble::tibble(section = "timing", key = "robust_formal_sec", value = if (is.null(rob)) NA_character_ else sprintf("%.2f", rob$formal_sec)),
    tibble::tibble(section = "timing", key = "robust_old_sec", value = if (is.null(rob)) NA_character_ else sprintf("%.2f", rob$old_robust_sec)),
    tibble::tibble(section = "memory", key = "score_peak_mb", value = sprintf("%.0f", score_peak_mb)),
    tibble::tibble(section = "memory", key = "robust_peak_mb", value = if (is.null(rob)) NA_character_ else sprintf("%.0f", robust_peak_mb)),
    tibble::tibble(section = "memory", key = "final_used_mb", value = sprintf("%.0f", sum(gc()[, 2]))),
    tibble::tibble(section = "weights", key = "old", value = paste(sprintf("%s=%.4f", metrics, as.numeric(w_old[metrics])), collapse = ", ")),
    tibble::tibble(section = "weights", key = "new", value = paste(sprintf("%s=%.4f", metrics, as.numeric(w_new[metrics])), collapse = ", ")),
    tibble::tibble(section = "grade", key = "old_cuts", value = sprintf("%.3f / %.3f", gs_old$cut1, gs_old$cut2)),
    tibble::tibble(section = "grade", key = "new_cuts", value = sprintf("%.3f / %.3f", gs_new$cut1, gs_new$cut2)),
    tibble::tibble(section = "grade", key = "old_shares", value = sprintf("General=%.1f%%, Advanced=%.1f%%, Superior=%.1f%%", 100 * gs_old$share_general, 100 * gs_old$share_advanced, 100 * gs_old$share_superior)),
    tibble::tibble(section = "grade", key = "merged_shares", value = sprintf("General=%.1f%%, Advanced=%.1f%%, Superior=%.1f%%", 100 * gs_new$share_general, 100 * gs_new$share_advanced, 100 * gs_new$share_superior)),
    tibble::tibble(section = "grade", key = "own_new_shares", value = sprintf("General=%d, Advanced=%d, Superior=%d", own_g_new[1], own_g_new[2], own_g_new[3])),
    tibble::tibble(section = "grade", key = "own_old_shares", value = sprintf("General=%d, Advanced=%d, Superior=%d", on_sm$old_grade_counts[1], on_sm$old_grade_counts[2], on_sm$old_grade_counts[3])),
    tibble::tibble(section = "self_inclusion", key = "n_in_pool", value = as.character(si_k$n_in_pool)),
    tibble::tibble(section = "self_inclusion", key = "n_out_of_pool_external", value = as.character(si_k$n_out_of_pool_external)),
    tibble::tibble(section = "self_inclusion", key = "bound_pp", value = sprintf("%.6f", si_k$bound_pp)),
    tibble::tibble(section = "self_inclusion", key = "max_abs_delta_pct", value = sprintf("%.6f", si_k$max_abs_delta_pct)),
    tibble::tibble(section = "self_inclusion", key = "mean_abs_delta_pct_in_pool", value = sprintf("%.6f", si_k$mean_abs_delta_pct_in_pool)),
    tibble::tibble(section = "self_inclusion", key = "p95_abs_delta_pct_in_pool", value = sprintf("%.6f", si_k$p95_abs_delta_pct_in_pool)),
    tibble::tibble(section = "self_inclusion", key = "mean_abs_delta_pct_all", value = sprintf("%.6f", si_k$mean_abs_delta_pct_all)),
    tibble::tibble(section = "self_inclusion", key = "max_abs_delta_score", value = sprintf("%.6f", si_k$max_abs_delta_score)),
    tibble::tibble(section = "self_inclusion", key = "max_abs_delta_rank", value = as.character(si_k$max_abs_delta_rank)),
    tibble::tibble(section = "self_inclusion", key = "n_rank_changed", value = as.character(si_k$n_rank_changed)),
    tibble::tibble(section = "self_inclusion", key = "n_own_rank_changed", value = as.character(si_k$n_own_rank_changed)),
    tibble::tibble(section = "old_new", key = "spearman_score", value = sprintf("%.4f", on_sm$spearman_score)),
    tibble::tibble(section = "old_new", key = "kendall_score", value = sprintf("%.4f", on_sm$kendall_score)),
    tibble::tibble(section = "old_new", key = "mean_abs_delta_score", value = sprintf("%.4f", on_sm$mean_abs_delta_score)),
    tibble::tibble(section = "old_new", key = "max_abs_delta_score", value = sprintf("%.4f", on_sm$max_abs_delta_score)),
    tibble::tibble(section = "old_new", key = "mean_abs_delta_rank_raw", value = sprintf("%.1f", on_sm$mean_abs_delta_rank_raw)),
    tibble::tibble(section = "old_new", key = "max_abs_delta_rank_raw", value = sprintf("%.0f", on_sm$max_abs_delta_rank_raw)),
    tibble::tibble(section = "old_new", key = "mean_abs_delta_rank_like4like", value = sprintf("%.3f", on_sm$mean_abs_delta_rank_like4like)),
    tibble::tibble(section = "old_new", key = "max_abs_delta_rank_like4like", value = sprintf("%.0f", on_sm$max_abs_delta_rank_like4like)),
    tibble::tibble(section = "old_new", key = "mean_abs_delta_rank_pct", value = sprintf("%.3f", on_sm$mean_abs_delta_rank_pct)),
    tibble::tibble(section = "old_new", key = "mean_delta_rank_denominator", value = sprintf("%.1f", on_sm$mean_delta_rank_denominator)),
    tibble::tibble(section = "old_new", key = "max_abs_pct_diff", value = format(on_sm$max_abs_pct_diff, scientific = TRUE, digits = 2)),
    tibble::tibble(section = "old_new", key = "n_grade_changed", value = sprintf("%d", on_sm$n_grade_changed)),
    tibble::tibble(section = "old_new", key = "n_grade_changed_score_only", value = sprintf("%d", on_sm$n_grade_changed_score_only)),
    tibble::tibble(section = "old_new", key = "n_grade_changed_cut_only", value = sprintf("%d", on_sm$n_grade_changed_cut_only)),
    tibble::tibble(section = "distribution", key = "own_mean", value = sprintf("%.2f", dk$own_mean)),
    tibble::tibble(section = "distribution", key = "own_median", value = sprintf("%.2f", dk$own_median)),
    tibble::tibble(section = "distribution", key = "ext_mean", value = sprintf("%.2f", dk$ext_mean)),
    tibble::tibble(section = "distribution", key = "ext_median", value = sprintf("%.2f", dk$ext_median)),
    tibble::tibble(section = "distribution", key = "old38_mean", value = sprintf("%.2f", dk$old38_mean)),
    tibble::tibble(section = "distribution", key = "old38_median", value = sprintf("%.2f", dk$old38_median)),
    tibble::tibble(section = "distribution", key = "mean_diff_own_vs_ext", value = sprintf("%.2f", dk$mean_diff_own_vs_ext)),
    tibble::tibble(section = "distribution", key = "median_diff_own_vs_ext", value = sprintf("%.2f", dk$median_diff_own_vs_ext)),
    tibble::tibble(section = "distribution", key = "auc_own_vs_ext", value = sprintf("%.4f", dk$auc_own_vs_ext)),
    tibble::tibble(section = "distribution", key = "cliffs_delta_own_vs_ext", value = sprintf("%.4f", dk$cliffs_delta_own_vs_ext)),
    tibble::tibble(section = "distribution", key = "mean_diff_own_vs_pool", value = sprintf("%.2f", dk$mean_diff_own_vs_pool)),
    tibble::tibble(section = "distribution", key = "median_diff_own_vs_pool", value = sprintf("%.2f", dk$median_diff_own_vs_pool)),
    tibble::tibble(section = "distribution", key = "wilcox_p_own_vs_ext", value = format(dk$wilcox_p, scientific = TRUE, digits = 3)),
    tibble::tibble(section = "distribution", key = "ks_p_own_vs_ext", value = format(dk$ks_p, scientific = TRUE, digits = 3)),
    tibble::tibble(section = "agreement", key = "old_min_spearman", value = sprintf("%.4f", old_ag$min_spearman)),
    tibble::tibble(section = "agreement", key = "old_mean_spearman", value = sprintf("%.4f", old_ag$mean_spearman)),
    tibble::tibble(section = "agreement", key = "old_min_spearman_percentile_basis", value = sprintf("%.4f", old_pct_min)),
    tibble::tibble(section = "agreement", key = "merged_min_spearman", value = sprintf("%.4f", merged_ag$min_spearman)),
    tibble::tibble(section = "agreement", key = "merged_mean_spearman", value = sprintf("%.4f", merged_ag$mean_spearman)),
    tibble::tibble(section = "agreement", key = "merged_median_spearman", value = sprintf("%.4f", merged_ag$median_spearman)),
    tibble::tibble(section = "robustness", key = "iters", value = if (is.null(rob)) NA_character_ else as.character(rob$iters)),
    tibble::tibble(section = "robustness", key = "pilot_iters", value = if (is.null(rob)) NA_character_ else as.character(rob$pilot_iters)),
    tibble::tibble(section = "robustness", key = "note", value = if (is.null(rob)) "robust=FALSE" else rob$note),
    tibble::tibble(section = "robustness", key = "merged_mean_grade_stability", value = sprintf("%.4f", rv("merged_all", "mean_grade_stability"))),
    tibble::tibble(section = "robustness", key = "merged_share_grade_flips", value = sprintf("%.4f", rv("merged_all", "share_grade_flips"))),
    tibble::tibble(section = "robustness", key = "merged_median_rank_ci_width", value = sprintf("%.1f", rv("merged_all", "median_rank_ci_width"))),
    tibble::tibble(section = "robustness", key = "merged_median_rank_ci_width_pct", value = sprintf("%.2f", rv("merged_all", "median_rank_ci_width_pct"))),
    tibble::tibble(section = "robustness", key = "merged_worst_loo_metric", value = as.character(rv("merged_all", "worst_loo_metric"))),
    tibble::tibble(section = "robustness", key = "own_mean_grade_stability", value = sprintf("%.4f", rv("merged_own38", "mean_grade_stability"))),
    tibble::tibble(section = "robustness", key = "own_share_grade_flips", value = sprintf("%.4f", rv("merged_own38", "share_grade_flips"))),
    tibble::tibble(section = "robustness", key = "own_n_grade_flips", value = sprintf("%.0f", rv("merged_own38", "n_grade_flips"))),
    tibble::tibble(section = "robustness", key = "own_median_rank_ci_width", value = sprintf("%.1f", rv("merged_own38", "median_rank_ci_width"))),
    tibble::tibble(section = "robustness", key = "own_median_rank_ci_width_pct", value = sprintf("%.2f", rv("merged_own38", "median_rank_ci_width_pct"))),
    tibble::tibble(section = "robustness", key = "own_mean_abs_loo_rank_delta", value = sprintf("%.1f", rv("merged_own38", "mean_abs_loo_rank_delta"))),
    tibble::tibble(section = "robustness", key = "old_mean_grade_stability", value = sprintf("%.4f", rv("old_38", "mean_grade_stability"))),
    tibble::tibble(section = "robustness", key = "old_share_grade_flips", value = sprintf("%.4f", rv("old_38", "share_grade_flips"))),
    tibble::tibble(section = "robustness", key = "old_n_grade_flips", value = sprintf("%.0f", rv("old_38", "n_grade_flips"))),
    tibble::tibble(section = "robustness", key = "old_median_rank_ci_width", value = sprintf("%.1f", rv("old_38", "median_rank_ci_width"))),
    tibble::tibble(section = "robustness", key = "old_median_rank_ci_width_pct", value = sprintf("%.2f", rv("old_38", "median_rank_ci_width_pct"))),
    tibble::tibble(section = "robustness", key = "old_mean_abs_loo_rank_delta", value = sprintf("%.1f", rv("old_38", "mean_abs_loo_rank_delta"))),
    tibble::tibble(section = "suv", key = "n_pool_suv", value = if (is.null(suv_sens)) NA_character_ else as.character(suv_sens$key$n_pool_suv)),
    tibble::tibble(section = "suv", key = "own_suv_main_scores", value = if (is.null(suv_sens)) NA_character_ else paste(sprintf("%s=%.2f", suv_sens$table$Model[suv_sens$table$scenario == "primary_perf_pool"], suv_sens$table$score[suv_sens$table$scenario == "primary_perf_pool"]), collapse = "; ")),
    tibble::tibble(section = "suv", key = "own_suv_suvpool_scores", value = if (is.null(suv_sens)) NA_character_ else paste(sprintf("%s=%.2f", suv_sens$table$Model[suv_sens$table$scenario == "extended_external_suv_crossover"], suv_sens$table$score[suv_sens$table$scenario == "extended_external_suv_crossover"]), collapse = "; ")),
    tibble::tibble(section = "suv", key = "n_ext_suv_crossover", value = as.character(dk$n_external_suv_crossover)),
    tibble::tibble(section = "peer", key = "available", value = as.character(isTRUE(own$peer_group_available[1]))),
    tibble::tibble(section = "peer", key = "note", value = as.character(peer_note))
  )

  timing <- list(
    total_sec = proc.time()[3] - t_start,
    score_sec = score_sec, old_baseline_sec = old_baseline_sec,
    self_inclusion_sec = self_sec, old_new_sec = old_new_sec,
    agreement_sec = agreement_sec, own_table_sec = own_sec,
    robustness_pilot_sec = if (is.null(rob)) NA_real_ else rob$pilot_sec,
    robustness_formal_sec = if (is.null(rob)) NA_real_ else rob$formal_sec,
    robustness_old_sec = if (is.null(rob)) NA_real_ else rob$old_robust_sec,
    robustness_iters = if (is.null(rob)) NA_integer_ else rob$iters,
    robustness_pilot_iters = if (is.null(rob)) NA_integer_ else rob$pilot_iters,
    mem_score_peak_mb = score_peak_mb,
    mem_robust_peak_mb = if (is.null(rob)) NA_real_ else robust_peak_mb,
    mem_final_used_mb = sum(gc()[, 2])
  )

  summary_list <- list(
    n_merged = N, n_own = N_own, n_external = N - N_own,
    pool = pool, weight_basis = "minmax", seed = seed,
    pool_n = pool_n,
    weights_old = w_old, weights_new = w_new,
    weight_change = on$weight_change,
    weights_by_method = on$weights_by_method,
    grade_cuts = on$grade_cuts, grade_shares = on$grade_shares,
    grade_transition = on$grade_transition,
    self_inclusion = si_k,
    old_new = on_sm,
    distribution = dk, distribution_tests = dist$tests,
    distribution_table = dist$table,
    agreement = agreement_stats,
    old_percentile_basis_min = old_pct_min,
    robustness = if (is.null(rob)) NULL else rob$summary,
    suv = if (is.null(suv_sens)) NULL else suv_sens$key,
    peer = list(available = isTRUE(own$peer_group_available[1]), note = peer_note,
                n_with_peer = sum(own$peer_rank_available)),
    timing = timing,
    table = sm_tbl
  )

  res <- list(
    score_tbl = score_tbl,
    own = own,
    self_inclusion = si$tbl,
    old_new = on$tbl,
    agreement = agreement,
    robustness = rob,
    timing = timing,
    summary = summary_list,
    # 额外明细（导出用；保留核心 list 契约）
    self_inclusion_summary = si$summary,
    self_inclusion_key = si_k,
    distribution = dist$table,
    distribution_tests = dist$tests,
    own_topk = topk,
    grade_cuts = on$grade_cuts,
    grade_shares = on$grade_shares,
    grade_transition = on$grade_transition,
    weight_change = on$weight_change,
    weights_by_method = on$weights_by_method,
    suv_sensitivity = suv_sens,
    pool_n = pool_n,
    meta = list(merged_source = source_info, pool = pool,
                weight_basis = "minmax", seed = seed,
                brand_min_n = brand_min_n, peer_note = peer_note)
  )
  res$smoke <- run_merged_smoke_tests(res)
  class(res) <- c("zee_merged_scoring", class(res))
  res
}

# ---------------------------------------------------------------------
# 9. 导出（tables + 3 figures）
# ---------------------------------------------------------------------
export_merged_scoring <- function(res, tables_dir = CFG$paths$tables,
                                  figures_dir = CFG$paths$figures) {
  if (is.null(res$smoke)) res$smoke <- run_merged_smoke_tests(res)
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character(0)
  wr <- function(x, name) {
    p <- file.path(tables_dir, name)
    readr::write_csv(x, p, na = "")
    paths <<- c(paths, p); invisible(p)
  }

  wr(res$score_tbl, "merged_scores.csv")
  wr(res$own, "merged_own_positioning.csv")
  wr(res$old_new, "merged_old_new.csv")
  wr(res$self_inclusion, "merged_self_inclusion.csv")
  wr(res$self_inclusion_summary, "merged_self_inclusion_summary.csv")
  wr(res$distribution, "merged_distribution_compare.csv")
  wr(res$distribution_tests, "merged_distribution_tests.csv")
  wr(res$own_topk, "merged_own_topk.csv")
  wr(res$weight_change, "merged_weight_change.csv")
  wr(res$weights_by_method, "merged_weights_by_method.csv")
  wr(res$grade_cuts, "merged_grade_cuts.csv")
  wr(res$grade_shares, "merged_grade_shares.csv")
  wr(res$grade_transition, "merged_grade_transition_own.csv")
  wr(res$summary$table, "merged_summary.csv")
  wr(res$agreement$stats, "merged_method_agreement_summary.csv")
  wr(res$agreement$compare_pairs, "merged_method_agreement_compare.csv")
  wr(res$agreement$score_corr, "merged_method_score_corr.csv")
  wr(tibble::as_tibble(res$agreement$merged$spearman, rownames = "method"),
     "merged_method_spearman_matrix.csv")
  wr(tibble::as_tibble(res$agreement$old$spearman, rownames = "method"),
     "merged_method_spearman_matrix_old38.csv")
  if (!is.null(res$robustness)) {
    wr(res$robustness$boot, "merged_robustness_bootstrap.csv")
    wr(res$robustness$loo, "merged_robustness_loo.csv")
    wr(res$robustness$grade_stability, "merged_robustness_grade_stability.csv")
    wr(res$robustness$summary, "merged_robustness_summary.csv")
    if (!is.null(res$robustness$old_boot)) wr(res$robustness$old_boot, "merged_robustness_bootstrap_old38.csv")
    if (!is.null(res$robustness$old_loo)) wr(res$robustness$old_loo, "merged_robustness_loo_old38.csv")
    if (!is.null(res$robustness$old_grade_stability)) wr(res$robustness$old_grade_stability, "merged_robustness_grade_stability_old38.csv")
  }
  if (!is.null(res$suv_sensitivity)) {
    wr(res$suv_sensitivity$table, "merged_suv_sensitivity.csv")
  }
  wr(res$smoke, "merged_smoke_tests.csv")

  figs <- tryCatch(.ms_make_figures(res), error = function(e) {
    warning("图形生成失败：", conditionMessage(e)); NULL
  })
  if (!is.null(figs)) {
    f1 <- file.path(figures_dir, "merged_fig01_score_distribution.png")
    f2 <- file.path(figures_dir, "merged_fig02_own_rank_position.png")
    f3 <- file.path(figures_dir, "merged_fig03_old_new_rank.png")
    ggplot2::ggsave(f1, figs$distribution, width = 14, height = 7.2, dpi = 180, bg = "white")
    ggplot2::ggsave(f2, figs$rank_position, width = 12.5, height = 10.5, dpi = 180, bg = "white")
    ggplot2::ggsave(f3, figs$old_new, width = 14, height = 7.2, dpi = 180, bg = "white")
    paths <- c(paths, f1, f2, f3)
  }
  .log("已导出合并评分产物：", length(paths), " 个文件（表格 + 图）")
  invisible(paths)
}

# ---------------------------------------------------------------------
# 10. 独立运行入口
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  merged <- load_merged_cars(verbose = TRUE)
  res <- run_merged_scoring(merged, pool = CFG$benchmark$primary, verbose = TRUE)
  paths <- export_merged_scoring(res)
  cat("\n===== 合并集评分摘要 =====\n")
  print(res$summary$table %>% dplyr::filter(section %in% c("data", "grade", "old_new",
                                                           "self_inclusion", "agreement",
                                                           "distribution", "robustness")),
        n = 80)
  cat("\n===== 冒烟测试 =====\n")
  print(res$smoke, n = 40)
  cat("\n通过 ", sum(res$smoke$passed), " / ", nrow(res$smoke), "\n", sep = "")
  if (any(!res$smoke$passed)) warning("存在未通过的冒烟测试，请检查 merged_smoke_tests.csv。")
  .log("完成。输出：", paste(paths, collapse = "；"))
}
