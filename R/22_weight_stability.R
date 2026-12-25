# =====================================================================
# 22_weight_stability.R — 大样本下权重分化诊断与稳健化
# ---------------------------------------------------------------------
# 背景（18 模块实测）：
#   合并为大样本（38 -> 5,898 辆）后，六法一致性反而下降（最低 Spearman
#   0.816 -> 0.591）；集成权重 hp 从 .1915 涨到 .2762，根源是 entropy 的
#   hp 权重从 .251 涨到 .611、CRITIC 的 weight 权重从 .297 涨到 .370。
#
# 本模块回答：
#   (1) 权重随样本量的漂移轨迹（38 / 200 / 500 / 1000 / 2000 / 5898）；
#   (2) 机理：为什么 entropy 的 hp 权重在大样本下会爆炸？CRITIC 的 weight
#       权重为何上涨？（min-max 偏度 x 熵权 1-E 的数值放大；相关结构变化）
#   (3) 稳健化方案（单法/集成权重上限、中位数/截尾均值聚合、秩聚合、
#       秩变换/Winsorize 后再算 entropy/CRITIC、bootstrap CV、固定权重）
#       能否更稳、是否损害现行主口径；
#   (4) 明确推荐与适用边界。
#
# 契约（共享，只读）：
#   run_weight_stability(cars, merged = NULL,
#                        sample_sizes = c(38, 200, 500, 1000, 2000, 5898),
#                        boot_iters = 200L, verbose = TRUE)
#     -> list(trajectory = tibble, schemes = tibble, bootstrap = tibble,
#             diagnosis = list, recommendation = list, ...)
#   export_weight_stability(res)
#
# 约定：
#   * 不修改 00_config.R / 01_data.R / 02_external.R / 03_scoring.R；
#   * 所有 margin() 写 ggplot2::margin()，所有 count() 写 dplyr::count()；
#     不 library() 任何会引入新掩盖的包；
#   * 百分位矩阵一律用 03_scoring 的 .empirical_percentile()（方向处理一致），
#     自有一律以 cars 为准（不依赖 merged 中 own 行的排列）；
#   * 主口径 = perf 池 x minmax 权重基准（与 18 模块 merged 评分一致）；
#   * 当前集成权重 = equal/entropy/critic/AHP 四法算术平均。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 0. 定位项目根 / 加载依赖
# ---------------------------------------------------------------------
.ws_locate_root <- function() {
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
  stop("22_weight_stability.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.ws_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

.ws_require <- function() {
  need <- c(
    load_our_cars      = "01_data.R",
    build_benchmark_pool = "02_external.R",
    compute_scores     = "03_scoring.R",
    weights_equal      = "03_scoring.R",
    weights_entropy    = "03_scoring.R",
    weights_critic     = "03_scoring.R",
    weights_ahp        = "03_scoring.R",
    .empirical_percentile = "03_scoring.R",
    .minmax_matrix     = "03_scoring.R",
    .metric_direction  = "03_scoring.R",
    score_topsis       = "03_scoring.R",
    score_pca          = "03_scoring.R"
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

.ws_metrics <- function() CFG$core_metrics

.ws_msg <- function(verbose, ...) if (isTRUE(verbose)) .log(...)

# ---------------------------------------------------------------------
# 1. 方案注册表（顺序即输出顺序）
# ---------------------------------------------------------------------
.ws_scheme_ids <- c(
  "current_arith", "cap25", "cap30", "cap25_method", "cap30_sample",
  "median4", "trimmed4", "rank_agg",
  "winsor1", "winsor5", "rank_transform",
  "fixed_equal", "fixed_own38", "fixed_ahp"
)

.ws_scheme_meta <- tibble::tibble(
  scheme = .ws_scheme_ids,
  scheme_group = c(
    "baseline", "cap", "cap", "cap", "cap",
    "aggregation", "aggregation", "aggregation",
    "transform", "transform", "transform",
    "fixed", "fixed", "fixed"
  ),
  scheme_label = c(
    "现行：四法算术平均",
    "集成权重上限 25%（迭代归一化）",
    "集成权重上限 30%（迭代归一化）",
    "四法各自权重上限 25%（迭代归一化）后算术平均",
    "entropy/CRITIC 单法上限 30%（迭代归一化）后算术平均",
    "四法权重中位数（n=4 时 = 去极值均值）",
    "截尾均值：去掉 min/max 后取均值（四法下与 median4 恒等）",
    "四法权重秩均值（先在各法内转秩，再平均、归一化）",
    "minmax 矩阵 1%/99% Winsorize 后重算 entropy/CRITIC",
    "minmax 矩阵 5%/95% Winsorize 后重算 entropy/CRITIC",
    "minmax 矩阵秩变换（均匀 0-100）后重算 entropy/CRITIC",
    "固定等权（20% × 5，不随样本变）",
    "固定为 38 辆旧口径集成权重（不随样本变）",
    "固定为 AHP 判断矩阵权重（不随样本变）"
  )
)

# ---------------------------------------------------------------------
# 2. 合并数据读取（按 extended_dataset_schema 的 readr_type 重设 factor）
# ---------------------------------------------------------------------
.ws_read_merged <- function(path = NULL, verbose = TRUE) {
  .ws_require()
  if (is.null(path)) {
    p_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
    p_alt <- file.path(CFG$paths$derived, "merged_cars.csv")
    path <- if (file.exists(p_strict)) p_strict else if (file.exists(p_alt)) p_alt else NULL
  }
  if (is.null(path) || !file.exists(path)) {
    stop("未找到 data/derived/merged_cars_strict.csv；请通过 merged= 传入合并数据集。", call. = FALSE)
  }

  schema_path <- file.path(CFG$paths$tables, "extended_dataset_schema.csv")
  m <- NULL
  if (file.exists(schema_path)) {
    sch <- readr::read_csv(schema_path, show_col_types = FALSE, progress = FALSE,
                           na = c("", "NA"))
    if (all(c("column", "readr_type") %in% names(sch)) && nrow(sch) > 0) {
      ct <- list()
      for (i in seq_len(nrow(sch))) {
        nm <- sch$column[i]
        rt <- sch$readr_type[i]
        lv <- if ("factor_levels" %in% names(sch)) sch$factor_levels[i] else NA_character_
        if (is.na(rt) || !nzchar(rt)) next
        if (grepl("^col_factor", rt)) {
          levels <- if (is.na(lv) || !nzchar(lv)) character(0) else strsplit(lv, " / ", fixed = TRUE)[[1]]
          ordered <- grepl("ordered = TRUE", rt, fixed = TRUE)
          ct[[nm]] <- readr::col_factor(levels = levels, ordered = ordered)
        } else if (identical(rt, "col_integer()")) {
          ct[[nm]] <- readr::col_integer()
        } else if (identical(rt, "col_double()")) {
          ct[[nm]] <- readr::col_double()
        } else if (identical(rt, "col_logical()")) {
          ct[[nm]] <- readr::col_logical()
        } else {
          ct[[nm]] <- readr::col_character()
        }
      }
      m <- tryCatch(
        readr::read_csv(path, col_types = do.call(readr::cols, ct),
                        show_col_types = FALSE, progress = FALSE, na = c("", "NA")),
        error = function(e) NULL
      )
    }
  }
  if (is.null(m)) {
    .ws_msg(verbose, "!! 未能按 extended_dataset_schema 读取合并表；退回自动类型推断。")
    m <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  }
  attr(m, "merged_source") <- path
  .ws_msg(verbose, "读取合并数据集：", path, "（", nrow(m), " 行 × ", ncol(m), " 列）")
  m
}

.ws_prepare_merged <- function(merged, cars, verbose = TRUE) {
  metrics <- .ws_metrics()
  m <- tibble::as_tibble(merged)
  miss <- setdiff(c("Model", metrics), names(m))
  if (length(miss) > 0) stop("merged 缺少必要列：", paste(miss, collapse = ", "), call. = FALSE)
  m$Model <- as.character(m$Model)
  for (v in metrics) m[[v]] <- suppressWarnings(as.numeric(m[[v]]))
  if (anyNA(m[, metrics, drop = FALSE])) {
    bad <- unique(unlist(lapply(metrics, function(v) m$Model[is.na(m[[v]])])))
    stop("merged 核心指标存在缺失（无法评分）：", paste(head(bad, 10), collapse = ", "), call. = FALSE)
  }
  if (!"source" %in% names(m)) m$source <- ifelse(m$Model %in% as.character(cars$Model), "own", "external")
  m$source <- tolower(trimws(as.character(m$source)))
  n_own <- sum(m$source == "own")
  if (n_own != nrow(cars)) {
    .ws_msg(verbose, "!! merged 中 source == 'own' 为 ", n_own, " 行，cars 为 ",
            nrow(cars), " 行；主口径仍以 cars 为准。")
  }
  if (!"car_id" %in% names(m)) {
    m$car_id <- ifelse(m$source == "own", sprintf("own_%02d", seq_len(nrow(m))),
                       sprintf("ext_%05d", seq_len(nrow(m))))
  }
  m$car_id <- as.character(m$car_id)
  m
}

# ---------------------------------------------------------------------
# 3. 数学工具：百分位 / 权重 / 上限 / 变换 / 诊断组件
# ---------------------------------------------------------------------
.ws_pct_from_pool <- function(d, pool_df, metrics = .ws_metrics()) {
  out <- vector("list", length(metrics))
  names(out) <- metrics
  for (m in metrics) {
    out[[m]] <- .empirical_percentile(d[[m]], pool_df[[m]], .metric_direction(m))
  }
  tibble::as_tibble(out)
}

.ws_pool_pcts <- function(cars, merged, pools, verbose = TRUE) {
  res <- list()
  for (p in pools) {
    pf <- build_benchmark_pool(p)
    res[[p]] <- list(
      merged = .ws_pct_from_pool(merged, pf),
      own    = .ws_pct_from_pool(cars, pf),
      pool_n = stats::setNames(
        vapply(.ws_metrics(), function(m) sum(!is.na(pf[[m]])), integer(1)),
        .ws_metrics()
      )
    )
    .ws_msg(verbose, "基准池 ", p, "：百分位矩阵就绪（pool_n: ",
            paste(sprintf("%s=%d", names(res[[p]]$pool_n), res[[p]]$pool_n), collapse = ", "), "）")
  }
  res
}

# 四法基础权重（全部带 names）
.ws_base_weights <- function(d, X, metrics = .ws_metrics()) {
  X <- as.matrix(X)
  list(
    eq = weights_equal(metrics),
    en = weights_entropy(X),
    cr = weights_critic(X),
    ah = weights_ahp(metrics, verbose = FALSE)
  )
}

# 迭代封顶：先归一化，超上限的设为 cap，超出部分按比例分给未封顶者，循环至全部 <= cap。
# 说明：对最终权重"一刀切 pmin(w, cap) 再归一化"并不能保证 <= cap（例如 5 指标中
# 两个都超 25% 时，再归一化会把 hp 推回 40%）；必须迭代（water-filling）。
.ws_cap <- function(w, cap) {
  nm <- names(w)
  w <- as.numeric(w)
  w <- w / sum(w)
  for (it in 1:200) {
    over <- w > cap + 1e-12
    if (!any(over)) break
    excess <- sum(w[over] - cap)
    w[over] <- cap
    free <- !over
    if (!any(free)) break
    w[free] <- w[free] + excess * w[free] / sum(w[free])
  }
  w <- w / sum(w)
  names(w) <- nm
  w
}

.ws_winsorize <- function(X, p = 0.05) {
  X <- as.matrix(X)
  for (j in seq_len(ncol(X))) {
    qs <- as.numeric(stats::quantile(X[, j], c(p, 1 - p), na.rm = TRUE, names = FALSE))
    X[, j] <- pmin(pmax(X[, j], qs[1]), qs[2])
  }
  X
}

.ws_rank_uniform <- function(X) {
  X <- as.matrix(X)
  n <- nrow(X)
  for (j in seq_len(ncol(X))) {
    X[, j] <- 100 * (rank(X[, j], ties.method = "average") - 0.5) / n
  }
  X
}

# entropy 组件（与 weights_entropy 同式，另给出 E、d、p 的集中度）
.ws_entropy_components <- function(X) {
  X <- as.matrix(X)
  n <- nrow(X)
  X[is.na(X)] <- 0
  cs <- colSums(X)
  zero_cols <- cs <= 0
  p <- matrix(0, nrow = n, ncol = ncol(X))
  if (any(!zero_cols)) p[, !zero_cols] <- sweep(X[, !zero_cols, drop = FALSE], 2, cs[!zero_cols], "/")
  k <- 1 / log(n)
  pl <- ifelse(p > 0, p * log(p), 0)
  E <- -k * colSums(pl)
  E[zero_cols] <- 1
  d <- pmax(1 - E, 0)
  w <- if (sum(d) > 0) d / sum(d) else rep(1 / ncol(X), ncol(X))
  top5 <- apply(p, 2, function(z) sum(sort(z, decreasing = TRUE)[seq_len(min(5L, length(z)))]))
  tibble::tibble(
    metric = colnames(X), E = as.numeric(E), d = as.numeric(d),
    weight = as.numeric(w),
    p_max = apply(p, 2, max), top5_share = as.numeric(top5)
  )
}

# CRITIC 组件（与 weights_critic 同式：sd x sum(1-R)）
.ws_critic_components <- function(X) {
  X <- as.matrix(X)
  for (j in seq_len(ncol(X))) {
    if (anyNA(X[, j])) X[is.na(X[, j]), j] <- stats::median(X[, j], na.rm = TRUE)
  }
  s <- apply(X, 2, stats::sd)
  R <- suppressWarnings(stats::cor(X))
  R[is.na(R)] <- 0
  c1 <- colSums(1 - R)
  C <- s * c1
  w <- if (sum(C) > 0) C / sum(C) else rep(1 / ncol(X), ncol(X))
  ncor <- ncol(R)
  mac <- if (ncor > 1) (rowSums(abs(R)) - 1) / (ncor - 1) else rep(NA_real_, ncor)
  tibble::tibble(
    metric = colnames(X), sd = as.numeric(s), sum_1mR = as.numeric(c1),
    C = as.numeric(C), weight = as.numeric(w), mean_abs_offdiag_cor = as.numeric(mac)
  )
}

.ws_dist_stats <- function(X) {
  X <- as.matrix(X)
  qs <- apply(X, 2, stats::quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95),
              na.rm = TRUE, names = FALSE)
  mn <- apply(X, 2, min, na.rm = TRUE)
  mx <- apply(X, 2, max, na.rm = TRUE)
  mu <- colMeans(X, na.rm = TRUE)
  s <- apply(X, 2, stats::sd, na.rm = TRUE)
  med <- as.numeric(qs[3, ])
  tibble::tibble(
    metric = colnames(X),
    q05 = qs[1, ], q25 = qs[2, ], median = med, q75 = qs[4, ], q95 = qs[5, ],
    min = mn, max = mx, mean = mu, sd = s,
    cv = ifelse(mu != 0, s / mu, NA_real_),
    skewness = ifelse(s > 0, colMeans((X - rep(mu, each = nrow(X)))^3) / s^3, 0),
    share_lt20 = colMeans(X < 20), share_ge90 = colMeans(X >= 90),
    max_over_median = ifelse(med != 0, mx / med, NA_real_)
  )
}

# 所有稳健化方案：输入 base（四法权重，命名）与当前权重基准矩阵 X（minmax 或 percentile）。
# 返回 list(schemes = 各方案权重, eff = 各方案"有效"的 entropy/CRITIC 单法权重)。
.ws_scheme_weights <- function(base, X, fixed_own38, metrics = .ws_metrics()) {
  W <- rbind(
    equal   = as.numeric(base$eq[metrics]),
    entropy = as.numeric(base$en[metrics]),
    critic  = as.numeric(base$cr[metrics]),
    ahp     = as.numeric(base$ah[metrics])
  )
  colnames(W) <- metrics
  w0 <- colMeans(W); w0 <- w0 / sum(w0)

  out <- list(
    current_arith = w0,
    cap25 = .ws_cap(w0, 0.25),
    cap30 = .ws_cap(w0, 0.30),
    cap25_method = {
      WW <- t(apply(W, 1, function(z) .ws_cap(z, 0.25)))
      z <- colMeans(WW); z / sum(z)
    },
    cap30_sample = {
      WW <- W
      WW["entropy", ] <- .ws_cap(WW["entropy", ], 0.30)
      WW["critic", ]  <- .ws_cap(WW["critic", ], 0.30)
      z <- colMeans(WW); z / sum(z)
    },
    median4 = { z <- apply(W, 2, stats::median); z / sum(z) },
    trimmed4 = { z <- apply(W, 2, function(z) mean(sort(z)[2:3])); z / sum(z) },
    rank_agg = { rk <- t(apply(W, 1, rank)); z <- colMeans(rk); z / sum(z) },
    fixed_equal = as.numeric(base$eq[metrics]),
    fixed_own38 = as.numeric(fixed_own38[metrics]),
    fixed_ahp = as.numeric(base$ah[metrics])
  )
  eff <- list()

  # 秩变换 / Winsorize 后再算 entropy & CRITIC（在当前基准矩阵 X 上做）
  for (nm in c("winsor1", "winsor5", "rank_transform")) {
    Xt <- switch(nm,
                 winsor1 = .ws_winsorize(X, 0.01),
                 winsor5 = .ws_winsorize(X, 0.05),
                 rank_transform = .ws_rank_uniform(X))
    en <- weights_entropy(Xt)
    cr <- weights_critic(Xt)
    out[[nm]] <- {
      z <- colMeans(rbind(
        equal = as.numeric(base$eq[metrics]),
        entropy = as.numeric(en[metrics]),
        critic = as.numeric(cr[metrics]),
        ahp = as.numeric(base$ah[metrics])
      ))
      z / sum(z)
    }
    eff[[nm]] <- list(en = en[metrics], cr = cr[metrics])
  }
  for (nm in names(out)) {
    if (is.null(eff[[nm]])) eff[[nm]] <- list(en = base$en[metrics], cr = base$cr[metrics])
  }
  out <- out[.ws_scheme_ids]
  eff <- eff[.ws_scheme_ids]
  # 统一补 names、检查
  out <- lapply(out, function(w) { names(w) <- metrics; w })
  list(schemes = out, eff = eff)
}

# 固定种子抽样子集（不改变调用方 RNG 由 run_weight_stability 负责保存/恢复）
.ws_draw_index <- function(N, n, seed, r) {
  set.seed(as.integer(seed) + as.integer(n) * 100L + as.integer(r))
  sort(sample.int(N, n))
}

# ---------------------------------------------------------------------
# 4. 主函数
# ---------------------------------------------------------------------
run_weight_stability <- function(cars, merged = NULL,
                                 sample_sizes = c(38, 200, 500, 1000, 2000, 5898),
                                 boot_iters = 200L, verbose = TRUE,
                                 reps = 10L, seed = CFG$seed,
                                 pools = CFG$benchmark$pools,
                                 primary_pool = CFG$benchmark$primary) {
  .ws_require()
  t_start <- proc.time()[3]
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv)
    } else {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  }, add = TRUE)

  metrics <- .ws_metrics()
  own_n <- nrow(cars)
  if (own_n != 38L) .ws_msg(verbose, "!! cars 行数为 ", own_n, "（预期 38）；自有锚点按实际行数处理。")
  if (is.null(merged)) merged <- .ws_read_merged(verbose = verbose)
  merged_source <- attr(merged, "merged_source")
  if (is.null(merged_source)) merged_source <- "caller_supplied"
  merged <- .ws_prepare_merged(merged, cars, verbose = verbose)
  N <- nrow(merged)
  if (N <= own_n) stop("merged 行数必须大于 cars 行数（当前 merged=", N, "，cars=", own_n, "）。", call. = FALSE)
  if (!primary_pool %in% pools) stop("primary_pool 不在 pools 中：", primary_pool, call. = FALSE)

  .ws_msg(verbose, "样本量轨迹：", paste(sort(unique(c(as.integer(sample_sizes), own_n, N))), collapse = " / "),
          "；reps=", reps, "；seed=", seed, "；boot_iters=", boot_iters)

  # ---- 4.1 百分位矩阵（3 池）----
  pool_pct <- .ws_pool_pcts(cars, merged, pools, verbose = verbose)
  Pm <- pool_pct[[primary_pool]]$merged
  Pown <- pool_pct[[primary_pool]]$own
  Xown <- .minmax_matrix(cars, metrics)
  Xfull <- .minmax_matrix(merged, metrics)

  # ---- 4.2 锚点权重（38 辆旧口径 / 5898 全量）----
  b_own <- .ws_base_weights(cars, Xown)
  W_own38 <- colMeans(rbind(
    equal = as.numeric(b_own$eq[metrics]), entropy = as.numeric(b_own$en[metrics]),
    critic = as.numeric(b_own$cr[metrics]), ahp = as.numeric(b_own$ah[metrics])
  ))
  W_own38 <- W_own38 / sum(W_own38); names(W_own38) <- metrics

  b_full <- .ws_base_weights(merged, Xfull)
  bp_full <- .ws_base_weights(merged, as.data.frame(Pm))
  S_full <- .ws_scheme_weights(b_full, Xfull, W_own38)
  b_own_pct <- .ws_base_weights(cars, as.data.frame(Pown))

  # 点估计校验：与既有 merged_weights_by_method.csv / merged_weight_change.csv 对照
  .ws_msg(verbose, "全量现行权重：", paste(sprintf("%s=%.4f", metrics, S_full$schemes$current_arith[metrics]), collapse = ", "))

  # ---- 4.3 轨迹（38 / 随机子集 / 全量）----
  sizes <- sort(unique(c(as.integer(sample_sizes), own_n, N)))
  sizes <- sizes[sizes <= N]
  traj_list <- list(); ent_list <- list(); crit_list <- list(); dist_list <- list()
  draws_list <- list()

  add_draw <- function(d, P_main, stype, n, r, sdv) {
    X <- .minmax_matrix(d, metrics)
    b <- .ws_base_weights(d, X)
    sw <- .ws_scheme_weights(b, X, W_own38)$schemes
    mlist <- c(
      list(equal = b$eq, entropy = b$en, critic = b$cr, ahp = b$ah,
           ensemble = sw$current_arith),
      sw[setdiff(.ws_scheme_ids, "current_arith")]
    )
    traj_list[[length(traj_list) + 1L]] <<- dplyr::bind_rows(lapply(names(mlist), function(nm) {
      tibble::tibble(sample_type = stype, sample_size = n, replicate = r, seed = sdv,
                     method = nm, metric = metrics, weight = as.numeric(mlist[[nm]][metrics]))
    }))

    # entropy 诊断：minmax 基准 与 percentile 基准
    e1 <- .ws_entropy_components(X); e1$basis <- "minmax"
    e2 <- .ws_entropy_components(as.matrix(P_main)); e2$basis <- "percentile"
    ent_list[[length(ent_list) + 1L]] <<- dplyr::bind_rows(e1, e2) %>%
      dplyr::mutate(sample_type = stype, sample_size = n, replicate = r)
    # CRITIC 诊断
    c1 <- .ws_critic_components(X); c1$basis <- "minmax"
    c2 <- .ws_critic_components(as.matrix(P_main)); c2$basis <- "percentile"
    crit_list[[length(crit_list) + 1L]] <<- dplyr::bind_rows(c1, c2) %>%
      dplyr::mutate(sample_type = stype, sample_size = n, replicate = r)
    # 分布诊断（minmax 与 percentile 矩阵）
    d1 <- .ws_dist_stats(X); d1$basis <- "minmax"
    d2 <- .ws_dist_stats(as.matrix(P_main)); d2$basis <- "percentile"
    dist_list[[length(dist_list) + 1L]] <<- dplyr::bind_rows(d1, d2) %>%
      dplyr::mutate(sample_type = stype, sample_size = n, replicate = r)
    invisible(TRUE)
  }

  for (n in sizes) {
    if (n == own_n) {
      add_draw(cars, Pown, "own_38", n, 1L, NA_integer_)
      draws_list[[length(draws_list) + 1L]] <- tibble::tibble(
        sample_type = "own_38", sample_size = n, replicate = 1L, seed = NA_integer_,
        idx_sum = NA_real_, idx_first = NA_integer_, idx_last = NA_integer_)
      next
    }
    if (n == N) {
      add_draw(merged, Pm, "full_merged", n, 1L, NA_integer_)
      draws_list[[length(draws_list) + 1L]] <- tibble::tibble(
        sample_type = "full_merged", sample_size = n, replicate = 1L, seed = NA_integer_,
        idx_sum = sum(as.numeric(seq_len(N))), idx_first = 1L, idx_last = as.integer(N))
      next
    }
    for (r in seq_len(as.integer(reps))) {
      sdv <- as.integer(seed) + as.integer(n) * 100L + as.integer(r)
      idx <- .ws_draw_index(N, n, seed, r)
      add_draw(merged[idx, , drop = FALSE], Pm[idx, , drop = FALSE], "random_merged", n, r, sdv)
      draws_list[[length(draws_list) + 1L]] <- tibble::tibble(
        sample_type = "random_merged", sample_size = n, replicate = r, seed = sdv,
        idx_sum = sum(as.numeric(idx)), idx_first = as.integer(idx[1]), idx_last = as.integer(idx[length(idx)]))
    }
  }
  .ws_msg(verbose, "轨迹计算完成：", length(traj_list), " 个抽样（含 own / full 锚点）")

  tr <- dplyr::bind_rows(traj_list)
  tr_sum <- tr %>%
    dplyr::group_by(sample_type, sample_size, method, metric) %>%
    dplyr::summarise(n_rep = dplyr::n(), weight = mean(weight),
                     weight_sd = stats::sd(weight),
                     weight_min = min(weight), weight_max = max(weight),
                     .groups = "drop") %>%
    dplyr::mutate(weight_sd = ifelse(is.na(weight_sd), 0, weight_sd)) %>%
    dplyr::arrange(sample_size, method, metric)
  traj_tbl <- tr_sum %>%
    dplyr::select(sample_size, sample_type, method, metric, n_rep,
                  weight, weight_sd, weight_min, weight_max) %>%
    dplyr::arrange(sample_size, method, metric)
  traj_reps <- tr %>% dplyr::arrange(sample_size, replicate, method, metric)
  subsamples <- dplyr::bind_rows(draws_list) %>% dplyr::arrange(sample_size, replicate)

  # ---- 4.4 诊断表（按 n 聚合）----
  agg_diag <- function(df, cols) {
    df %>%
      dplyr::group_by(basis, sample_type, sample_size, metric) %>%
      dplyr::summarise(dplyr::across(dplyr::all_of(cols), ~ mean(.x, na.rm = TRUE)),
                       n_rep = dplyr::n(), .groups = "drop")
  }
  entropy_detail <- agg_diag(dplyr::bind_rows(ent_list), c("E", "d", "weight", "p_max", "top5_share")) %>%
    dplyr::select(basis, sample_type, sample_size, n_rep, metric, E, d, weight, p_max, top5_share) %>%
    dplyr::arrange(basis, sample_size, metric)
  critic_detail <- agg_diag(dplyr::bind_rows(crit_list),
                            c("sd", "sum_1mR", "C", "weight", "mean_abs_offdiag_cor")) %>%
    dplyr::select(basis, sample_type, sample_size, n_rep, metric, sd, sum_1mR, C, weight, mean_abs_offdiag_cor) %>%
    dplyr::arrange(basis, sample_size, metric)
  dist_cols <- c("q05", "q25", "median", "q75", "q95", "min", "max", "mean", "sd",
                 "cv", "skewness", "share_lt20", "share_ge90", "max_over_median")
  distribution <- agg_diag(dplyr::bind_rows(dist_list), dist_cols) %>%
    dplyr::select(basis, sample_type, sample_size, n_rep, metric, dplyr::all_of(dist_cols)) %>%
    dplyr::arrange(basis, sample_size, metric)

  # ---- 4.5 轨迹形态（单调性 / 最大跳变 / 临界点）----
  .ws_traj_shape <- function(tr_sum, metrics) {
    ms <- c("equal", "entropy", "critic", "ahp", "ensemble")
    rows <- list()
    for (m in ms) for (met in metrics) {
      dd <- tr_sum %>% dplyr::filter(method == m, metric == met) %>% dplyr::arrange(sample_size)
      if (nrow(dd) < 2) next
      w <- dd$weight; nn <- dd$sample_size
      diffs <- diff(w); ad <- abs(diffs)
      is_const <- max(w) - min(w) < 1e-12
      direction <- if (is_const) "constant" else if (all(diffs >= -1e-12)) "monotone_up" else if (all(diffs <= 1e-12)) "monotone_down" else "non_monotone"
      rho <- if (is_const || length(unique(nn)) < 3) NA_real_ else suppressWarnings(stats::cor(nn, w, method = "spearman"))
      fullv <- w[nn == max(nn)][1]
      ownv <- w[nn == min(nn)][1]
      k <- which.max(ad)
      post <- abs(w[nn >= 200] - fullv)
      rows[[length(rows) + 1L]] <- tibble::tibble(
        method = m, metric = met,
        n_points = nrow(dd),
        rho_weight_vs_n = rho,
        direction = direction,
        w_own38 = ownv, w_full = fullv,
        delta_own_to_full = fullv - ownv,
        pct_change_own_to_full = ifelse(ownv != 0, 100 * (fullv - ownv) / ownv, NA_real_),
        max_abs_step = max(ad),
        max_step_from_n = nn[k], max_step_to_n = nn[k + 1L],
        first_step_abs = ad[1],
        first_step_share = ifelse(sum(ad) > 0, ad[1] / sum(ad), NA_real_),
        drift_after_200_max = if (any(nn >= 200)) max(post) else NA_real_
      )
    }
    dplyr::bind_rows(rows)
  }
  trajectory_shape <- .ws_traj_shape(tr_sum, metrics)

  # ---- 4.6 全量主口径评分与各方案排名代价 ----
  Pmat <- as.matrix(Pm); Pownmat <- as.matrix(Pown)
  w_cur <- S_full$schemes$current_arith[metrics]
  s_cur_all <- as.numeric(Pmat %*% w_cur)
  s_cur_own <- as.numeric(Pownmat %*% w_cur)
  r_cur_own <- rank(-s_cur_own, ties.method = "min")
  top_n_all <- ceiling(0.01 * N)
  order_cur_all <- order(-s_cur_all)
  s_old_main <- as.numeric(Pownmat %*% W_own38[metrics])
  r_old_main <- rank(-s_old_main, ties.method = "min")

  s_eq <- as.numeric(Pmat %*% weights_equal(metrics))
  s_ah <- as.numeric(Pmat %*% b_full$ah[metrics])
  pca_res <- score_pca(merged, metrics = metrics, ref_score = s_eq)
  s_pca <- pca_res$score

  # ---- 4.7 Bootstrap（n = 38 / 200 / 500 / 1000 / 2000 / 5898，重抽样）----
  boot_ns <- sizes
  boot_seed_base <- as.integer(seed) + 200000L

  boot_one <- function(d, Pmat, nb, label) {
    n <- nrow(d)
    X0 <- .minmax_matrix(d, metrics)
    b0 <- .ws_base_weights(d, X0)
    sw0 <- .ws_scheme_weights(b0, X0, W_own38)$schemes
    base_list <- c(list(equal = b0$eq, entropy = b0$en, critic = b0$cr, ahp = b0$ah,
                        current_arith = sw0$current_arith),
                   sw0[setdiff(.ws_scheme_ids, "current_arith")])
    point <- dplyr::bind_rows(lapply(names(base_list), function(nm) {
      tibble::tibble(population = label, n = nb, method = nm, metric = metrics,
                     weight_point = as.numeric(base_list[[nm]][metrics]))
    }))

    draws <- vector("list", boot_iters)
    for (b in seq_len(as.integer(boot_iters))) {
      set.seed(boot_seed_base + as.integer(nb) + as.integer(b))
      ii <- sample.int(n, n, replace = TRUE)
      db <- d[ii, , drop = FALSE]
      Xb <- .minmax_matrix(db, metrics)
      bb <- .ws_base_weights(db, Xb)
      swb <- .ws_scheme_weights(bb, Xb, W_own38)$schemes
      bl <- c(list(equal = bb$eq, entropy = bb$en, critic = bb$cr, ahp = bb$ah,
                   current_arith = swb$current_arith),
              swb[setdiff(.ws_scheme_ids, "current_arith")])
      draws[[b]] <- dplyr::bind_rows(lapply(names(bl), function(nm) {
        tibble::tibble(population = label, n = nb, method = nm, metric = metrics,
                       weight = as.numeric(bl[[nm]][metrics]))
      }))
    }
    list(point = point, draws = dplyr::bind_rows(draws))
  }

  boot_points <- list(); boot_draws <- list()
  for (nb in boot_ns) {
    if (nb == own_n) {
      d <- cars; Pmat_b <- as.matrix(Pown); label <- "old_38"
    } else if (nb == N) {
      d <- merged; Pmat_b <- as.matrix(Pm); label <- "merged_5898"
    } else {
      ii <- .ws_draw_index(N, nb, seed, 1L)
      d <- merged[ii, , drop = FALSE]; Pmat_b <- as.matrix(Pm)[ii, , drop = FALSE]
      label <- paste0("merged_", nb)
    }
    bo <- boot_one(d, Pmat_b, nb, label)
    boot_points[[label]] <- bo$point
    boot_draws[[label]] <- bo$draws
    .ws_msg(verbose, "bootstrap：", label, "（n=", nb, "，B=", boot_iters, "）完成")
  }
  boot_all <- dplyr::bind_rows(boot_draws)
  boot_point <- dplyr::bind_rows(boot_points)

  boot_sum <- boot_all %>%
    dplyr::group_by(population, n, method, metric) %>%
    dplyr::summarise(boot_mean = mean(weight), boot_sd = stats::sd(weight),
                     p025 = as.numeric(stats::quantile(weight, 0.025)),
                     p975 = as.numeric(stats::quantile(weight, 0.975)),
                     n_boot = dplyr::n(), .groups = "drop") %>%
    dplyr::left_join(boot_point, by = c("population", "n", "method", "metric")) %>%
    dplyr::mutate(cv = ifelse(boot_mean != 0, boot_sd / boot_mean, NA_real_),
                  bias = boot_mean - weight_point,
                  method_type = dplyr::case_when(
                    method %in% c("equal", "entropy", "critic", "ahp") ~ "base_method",
                    method == "current_arith" ~ "ensemble",
                    TRUE ~ "scheme")) %>%
    dplyr::select(population, n, n_boot, method_type, method, metric,
                  weight_point, boot_mean, boot_sd, cv, p025, p975, bias) %>%
    dplyr::arrange(n, method, metric)
  boot_tbl <- boot_sum

  # CV 透视（方法 × 指标，列为各样本量）
  pop_order <- c("old_38", paste0("merged_", setdiff(sort(unique(c(200L, 500L, 1000L, 2000L, N))), N)), "merged_5898")
  pop_order <- unique(c("old_38", "merged_200", "merged_500", "merged_1000", "merged_2000", "merged_5898"))
  pop_order <- pop_order[pop_order %in% unique(boot_tbl$population)]
  cv_wide <- boot_tbl %>%
    dplyr::filter(population %in% pop_order) %>%
    dplyr::mutate(pop = factor(population, levels = pop_order)) %>%
    dplyr::select(pop, method_type, method, metric, cv) %>%
    tidyr::pivot_wider(names_from = pop, values_from = cv, names_prefix = "cv_")
  cv_wide <- cv_wide %>% dplyr::arrange(method_type, method, metric)

  # bootstrap CV 汇总（供方案表使用）
  pop_cv <- boot_tbl %>% dplyr::group_by(population, method) %>%
    dplyr::summarise(cv_mean = mean(cv, na.rm = TRUE), cv_max = max(cv, na.rm = TRUE), .groups = "drop")
  get_cv <- function(pop, m, what = c("mean", "max")) {
    what <- match.arg(what)
    v <- pop_cv$cv_mean[pop_cv$population == pop & pop_cv$method == m]
    if (length(v) == 0) v <- pop_cv$cv_max[pop_cv$population == pop & pop_cv$method == m]
    if (length(v) == 0) NA_real_ else v
  }

  # ---- 4.8 跨 6 口径（3 池 × 2 基准）排名一致性 ----
  specs <- expand.grid(pool = pools, basis = c("minmax", "percentile"), stringsAsFactors = FALSE)
  specs <- specs[order(match(specs$pool, pools), match(specs$basis, c("minmax", "percentile"))), , drop = FALSE]
  spec_key <- paste(specs$pool, specs$basis, sep = "_")

  # M_all: 用 merged 计算的权重，给 merged 全部车打分
  # M_own_merged: 用 merged 计算的权重，给自有 38 辆打分（跨池/基准敏感性）
  # M_own_own: 每个 spec 都用自有 38 辆重新算权重（模块 10 的"38 辆 × 6 口径"网格）
  M_all <- list(); M_own_merged <- list(); M_own_own <- list()
  for (i in seq_len(nrow(specs))) {
    pool <- specs$pool[i]; basis <- specs$basis[i]; key <- spec_key[i]
    Pm_i <- as.data.frame(pool_pct[[pool]]$merged)
    Po_i <- as.data.frame(pool_pct[[pool]]$own)
    Xm_i <- if (basis == "minmax") Xfull else Pm_i
    Xo_i <- if (basis == "minmax") Xown else Po_i
    bm_i <- .ws_base_weights(merged, Xm_i)
    bo_i <- .ws_base_weights(cars, Xo_i)
    swm_i <- .ws_scheme_weights(bm_i, Xm_i, W_own38)$schemes
    swo_i <- .ws_scheme_weights(bo_i, Xo_i, W_own38)$schemes

    sm <- as.matrix(Pm_i); so <- as.matrix(Po_i)
    M_all[[key]] <- sapply(.ws_scheme_ids, function(s) as.numeric(sm %*% swm_i[[s]][metrics]))
    M_own_merged[[key]] <- sapply(.ws_scheme_ids, function(s) as.numeric(so %*% swm_i[[s]][metrics]))
    M_own_own[[key]] <- sapply(.ws_scheme_ids, function(s) as.numeric(so %*% swo_i[[s]][metrics]))
  }
  .ws_cross_summary <- function(Mlist, s) {
    M <- sapply(Mlist, function(x) x[, s])
    sp <- suppressWarnings(stats::cor(M, method = "spearman"))
    v <- sp[upper.tri(sp)]
    c(mean = mean(v), min = min(v))
  }
  cross_rows <- lapply(.ws_scheme_ids, function(s) {
    a <- .ws_cross_summary(M_all, s)
    b <- .ws_cross_summary(M_own_merged, s)
    cc <- .ws_cross_summary(M_own_own, s)
    tibble::tibble(scheme = s,
                   c6_merged_all_mean = a[["mean"]], c6_merged_all_min = a[["min"]],
                   c6_merged_own_mean = b[["mean"]], c6_merged_own_min = b[["min"]],
                   c6_own38_mean = cc[["mean"]], c6_own38_min = cc[["min"]])
  })
  cross_tbl <- dplyr::bind_rows(cross_rows)

  # ---- 4.9 方案评估表 ----
  # 漂移（来自轨迹）：以全量权重为参照
  full_w <- tr_sum %>% dplyr::filter(sample_size == N) %>%
    dplyr::select(method, metric, w_full = weight)
  drift_tbl <- tr_sum %>%
    dplyr::filter(sample_size < N) %>%
    dplyr::left_join(full_w, by = c("method", "metric")) %>%
    dplyr::group_by(method) %>%
    dplyr::summarise(
      drift_mean_abs = mean(abs(weight - w_full)),
      drift_max_abs = max(abs(weight - w_full)),
      drift_max_metric = metric[which.max(abs(weight - w_full))],
      drift_own_mean = mean(abs(weight[sample_size == own_n] - w_full[sample_size == own_n])),
      drift_own_max = max(abs(weight[sample_size == own_n] - w_full[sample_size == own_n])),
      drift_200_max = if (any(sample_size == 200)) max(abs(weight[sample_size == 200] - w_full[sample_size == 200])) else NA_real_,
      .groups = "drop") %>%
    dplyr::mutate(scheme = ifelse(method == "ensemble", "current_arith", method)) %>%
    dplyr::select(-method)

  scheme_rows <- list(); m6_rows <- list()
  for (s in .ws_scheme_ids) {
    w <- S_full$schemes[[s]][metrics]
    sa <- as.numeric(Pmat %*% w)
    so <- as.numeric(Pownmat %*% w)
    ra <- rank(-sa, ties.method = "min")
    ro <- rank(-so, ties.method = "min")
    dr_own <- abs(ro - r_cur_own)

    e <- S_full$eff[[s]]
    s_en <- as.numeric(Pmat %*% e$en[metrics])
    s_cr <- as.numeric(Pmat %*% e$cr[metrics])
    s_tp <- score_topsis(as.data.frame(Pm), w)
    S6 <- cbind(equal = s_eq, entropy = s_en, critic = s_cr, topsis = s_tp,
                pca = s_pca, ahp = s_ah)
    sp6 <- suppressWarnings(stats::cor(S6, method = "spearman"))
    ut <- which(upper.tri(sp6), arr.ind = TRUE)
    v6 <- sp6[ut]
    kmin <- which.min(v6)
    pair_min <- paste(colnames(S6)[ut[kmin, 1]], colnames(S6)[ut[kmin, 2]], sep = "-")
    v4 <- sp6[c("equal", "entropy", "critic", "ahp"), c("equal", "entropy", "critic", "ahp")]
    v4 <- v4[upper.tri(v4)]
    sv <- vapply(c("equal", "entropy", "critic", "ahp"),
                 function(mm) suppressWarnings(stats::cor(sa, S6[, mm], method = "spearman")),
                 numeric(1))

    m6_rows[[s]] <- tibble::tibble(
      scheme = s,
      m6_min = min(v6), m6_mean = mean(v6), m6_min_pair = pair_min,
      m4_min = min(v4), m4_mean = mean(v4),
      sch_vs_method4_min = min(sv), sch_vs_method4_mean = mean(sv),
      sch_vs_method4_worst = names(which.min(sv)),
      sch_vs_pca = suppressWarnings(stats::cor(sa, s_pca, method = "spearman"))
    )

    scheme_rows[[s]] <- tibble::tibble(
      scheme = s,
      w_hp = unname(w["hp"]), w_torque = unname(w["torque"]),
      w_maxsp = unname(w["maxsp"]), w_spup = unname(w["spup"]),
      w_weight = unname(w["weight"]),
      w_max = max(w), w_min = min(w), w_effective_n = 1 / sum(w^2),
      sp_all_vs_current = suppressWarnings(stats::cor(sa, s_cur_all, method = "spearman")),
      sp_own38_vs_current = suppressWarnings(stats::cor(so, s_cur_own, method = "spearman")),
      mean_abs_delta_rank_own38 = mean(dr_own),
      max_abs_delta_rank_own38 = max(dr_own),
      n_own_moved_ge2 = sum(dr_own >= 2), n_own_moved_ge5 = sum(dr_own >= 5),
      top5_own38_overlap = length(intersect(order(-so)[1:5], order(-s_cur_own)[1:5])) / 5,
      top10_own38_overlap = length(intersect(order(-so)[1:10], order(-s_cur_own)[1:10])) / 10,
      top1pct_all_overlap = length(intersect(order(-sa)[1:top_n_all], order_cur_all[1:top_n_all])) / top_n_all
    )
  }
  scheme_tbl <- dplyr::bind_rows(scheme_rows) %>%
    dplyr::left_join(dplyr::bind_rows(m6_rows), by = "scheme") %>%
    dplyr::left_join(drift_tbl, by = "scheme") %>%
    dplyr::left_join(cross_tbl, by = "scheme") %>%
    dplyr::left_join(.ws_scheme_meta, by = "scheme")

  # 旧 38 主口径对比（每个 spec 的 perf_minmax 下，用 38 辆自己的权重）
  old_scores_grid <- M_own_own[["perf_minmax"]]
  scheme_tbl <- scheme_tbl %>%
    dplyr::mutate(
      sp_old38_main = vapply(scheme, function(s) suppressWarnings(stats::cor(old_scores_grid[, s], s_old_main, method = "spearman")), numeric(1)),
      mean_abs_delta_rank_old38 = vapply(scheme, function(s) mean(abs(rank(-old_scores_grid[, s], ties.method = "min") - r_old_main)), numeric(1))
    )

  # bootstrap CV 列（按方案 × 指标求 mean/max；population 缺失时给 NA）
  bcv <- tibble::tibble(scheme = .ws_scheme_ids)
  for (pop in c("old_38", "merged_200", "merged_5898")) {
    sfx <- gsub("_", "", pop)
    for (what in c("mean", "max")) {
      col <- paste0("boot_cv_", what, "_", sfx)
      bcv[[col]] <- vapply(.ws_scheme_ids, function(m) {
        v <- boot_tbl$cv[boot_tbl$method == m & boot_tbl$population == pop]
        if (length(v) == 0) return(NA_real_)
        if (what == "mean") mean(v, na.rm = TRUE) else max(v, na.rm = TRUE)
      }, numeric(1))
    }
  }
  scheme_tbl <- scheme_tbl %>% dplyr::left_join(bcv, by = "scheme")

  # 校验列 + 列顺序（has_na 只看权重与关键评估列，避免可选 bootstrap 列缺失造成误报）
  scheme_tbl <- scheme_tbl %>%
    dplyr::mutate(
      all_weights_sum_to_one = abs(rowSums(as.matrix(dplyr::select(., dplyr::all_of(paste0("w_", metrics))))) - 1) < 1e-8,
      all_weights_positive = rowSums(as.matrix(dplyr::select(., dplyr::all_of(paste0("w_", metrics)))) > 0) == length(metrics),
      has_na = is.na(drift_max_abs) | is.na(sp_own38_vs_current) | is.na(c6_own38_min) |
        is.na(mean_abs_delta_rank_own38) | is.na(sp_all_vs_current) | is.na(top1pct_all_overlap)
    )
  scheme_tbl <- scheme_tbl %>%
    dplyr::select(
      scheme, scheme_group, scheme_label,
      w_hp, w_torque, w_maxsp, w_spup, w_weight, w_max, w_min, w_effective_n,
      drift_mean_abs, drift_max_abs, drift_max_metric, drift_own_mean, drift_own_max, drift_200_max,
      boot_cv_mean_old38, boot_cv_max_old38, boot_cv_mean_merged200, boot_cv_max_merged200,
      boot_cv_mean_merged5898, boot_cv_max_merged5898,
      c6_merged_all_mean, c6_merged_all_min, c6_merged_own_mean, c6_merged_own_min,
      c6_own38_mean, c6_own38_min,
      sp_all_vs_current, sp_own38_vs_current, mean_abs_delta_rank_own38, max_abs_delta_rank_own38,
      n_own_moved_ge2, n_own_moved_ge5, top5_own38_overlap, top10_own38_overlap, top1pct_all_overlap,
      m6_min, m6_mean, m6_min_pair, m4_min, m4_mean,
      sch_vs_method4_min, sch_vs_method4_mean, sch_vs_method4_worst, sch_vs_pca,
      sp_old38_main, mean_abs_delta_rank_old38,
      all_weights_sum_to_one, all_weights_positive, has_na
    )

  # ---- 4.10 组合控制（区分"样本量"与"样本构成"）----
  ctrl_list <- list()
  ctrl_add <- function(d, ctype, n, r, sdv) {
    X <- .minmax_matrix(d, metrics)
    b <- .ws_base_weights(d, X)
    ens <- colMeans(rbind(b$eq, b$en, b$cr, b$ah)); ens <- ens / sum(ens)
    ml <- list(equal = b$eq, entropy = b$en, critic = b$cr, ahp = b$ah, ensemble = ens)
    ctrl_list[[length(ctrl_list) + 1L]] <<- dplyr::bind_rows(lapply(names(ml), function(nm) {
      tibble::tibble(control_type = ctype, sample_size = n, replicate = r, seed = sdv,
                     method = nm, metric = metrics, weight = as.numeric(ml[[nm]][metrics]))
    }))
    invisible(TRUE)
  }
  # (a) own 38 基准
  ctrl_add(cars, "own_38", own_n, 1L, NA_integer_)
  # (b) 从 merged 随机抽 38 辆（同 n，不同构成）
  for (r in seq_len(as.integer(reps))) {
    sdv <- as.integer(seed) + 39000L + as.integer(r)
    set.seed(sdv)
    idx <- sort(sample.int(N, own_n))
    ctrl_add(merged[idx, , drop = FALSE], "random_38_from_merged", own_n, r, sdv)
  }
  # (c) own 38 + 随机外部车（n = 200/500/1000/2000）：从 38 辆出发、逐步加入外部车
  own_in_merged <- match(as.character(cars$Model), as.character(merged$Model))
  can_anchor <- !anyNA(own_in_merged) && length(unique(own_in_merged)) == own_n
  if (can_anchor) {
    ext_pool <- setdiff(seq_len(N), own_in_merged)
    for (n in sizes[sizes > own_n & sizes < N]) {
      need <- n - own_n
      if (length(ext_pool) < need) next
      for (r in seq_len(as.integer(reps))) {
        sdv <- as.integer(seed) + 50000L + as.integer(n) * 10L + as.integer(r)
        set.seed(sdv)
        ii <- c(own_in_merged, sample(ext_pool, need))
        ctrl_add(merged[ii, , drop = FALSE], "own_anchored", n, r, sdv)
      }
    }
  } else {
    .ws_msg(verbose, "!! 无法在 merged 中匹配自有 38 辆的 Model；跳过 own-anchored 控制。")
  }
  ctrl_raw <- dplyr::bind_rows(ctrl_list) %>% dplyr::arrange(control_type, sample_size, replicate, method, metric)
  ctrl_sum <- ctrl_raw %>%
    dplyr::group_by(control_type, sample_size, method, metric) %>%
    dplyr::summarise(n_rep = dplyr::n(), weight = mean(weight), weight_sd = stats::sd(weight),
                     .groups = "drop") %>%
    dplyr::mutate(weight_sd = ifelse(is.na(weight_sd), 0, weight_sd)) %>%
    dplyr::arrange(control_type, sample_size, method, metric)

  # ---- 4.11 基准（minmax vs percentile）敏感性 ----
  .ws_base_long <- function(b, sample, basis) {
    e <- colMeans(rbind(b$eq, b$en, b$cr, b$ah)); e <- e / sum(e)
    dplyr::bind_rows(lapply(c("equal", "entropy", "critic", "ahp", "ensemble"), function(nm) {
      w <- switch(nm, equal = b$eq, entropy = b$en, critic = b$cr, ahp = b$ah, ensemble = e)
      tibble::tibble(sample = sample, basis = basis, method = nm, metric = metrics,
                     weight = as.numeric(w[metrics]))
    }))
  }
  basis_sens <- dplyr::bind_rows(
    .ws_base_long(b_own, "own_38", "minmax"),
    .ws_base_long(b_own_pct, "own_38", "percentile"),
    .ws_base_long(b_full, "merged_5898", "minmax"),
    .ws_base_long(bp_full, "merged_5898", "percentile")
  )

  # ---- 4.12 自有 38 辆排名矩阵 / 推荐方案 movers ----
  own_rank_matrix <- tibble::tibble(
    Model = as.character(cars$Model),
    current_rank = as.integer(r_cur_own),
    current_score = s_cur_own
  )
  for (s in .ws_scheme_ids) {
    w <- S_full$schemes[[s]][metrics]
    so <- as.numeric(Pownmat %*% w)
    own_rank_matrix[[paste0("rank__", s)]] <- as.integer(rank(-so, ties.method = "min"))
  }
  own_rank_matrix <- own_rank_matrix %>% dplyr::arrange(current_rank, Model)

  # ---- 4.13 关键发现 ----
  get_sc <- function(s, col) scheme_tbl[[col]][match(s, scheme_tbl$scheme)]
  get_tr <- function(m, met, n) {
    v <- tr_sum$weight[tr_sum$method == m & tr_sum$metric == met & tr_sum$sample_size == n]
    if (length(v) == 0) NA_real_ else v[1]
  }
  get_ent <- function(basis, met, n, col = "weight") {
    v <- entropy_detail[[col]][entropy_detail$basis == basis & entropy_detail$metric == met &
                                 entropy_detail$sample_size == n]
    if (length(v) == 0) NA_real_ else v[1]
  }
  get_cri <- function(basis, met, n, col = "weight") {
    v <- critic_detail[[col]][critic_detail$basis == basis & critic_detail$metric == met &
                                critic_detail$sample_size == n]
    if (length(v) == 0) NA_real_ else v[1]
  }
  get_boot_cv <- function(m, met, pop, what = c("mean", "max")) {
    what <- match.arg(what)
    v <- boot_tbl$cv[boot_tbl$method == m & boot_tbl$metric == met & boot_tbl$population == pop]
    if (length(v) == 0) return(NA_real_)
    if (what == "mean") mean(v, na.rm = TRUE) else max(v, na.rm = TRUE)
  }
  rec_id <- "cap25_method"
  # 推荐方案（若因数据变化不可用则退回 cap25）
  if (!rec_id %in% scheme_tbl$scheme) rec_id <- "cap25"

  kf <- dplyr::bind_rows(
    tibble::tibble(section = "sample", key = "n_own", value = as.character(own_n), note = "自有 38 辆（cars）"),
    tibble::tibble(section = "sample", key = "n_merged", value = as.character(N), note = "merged 全量"),
    tibble::tibble(section = "sample", key = "n_pool_perf", value = as.character(pool_pct[[primary_pool]]$pool_n[["hp"]]), note = "perf 池 hp 非缺失样本"),
    tibble::tibble(section = "entropy", key = "entropy_hp_own38", value = sprintf("%.4f", get_ent("minmax", "hp", own_n)), note = "entropy 的 hp 权重（38 辆）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_200", value = sprintf("%.4f", get_ent("minmax", "hp", 200)), note = "200 辆随机子集均值"),
    tibble::tibble(section = "entropy", key = "entropy_hp_5898", value = sprintf("%.4f", get_ent("minmax", "hp", N)), note = "全量"),
    tibble::tibble(section = "entropy", key = "entropy_hp_delta", value = sprintf("%+.4f", get_ent("minmax", "hp", N) - get_ent("minmax", "hp", own_n)), note = "38→5898 变化"),
    tibble::tibble(section = "entropy", key = "entropy_hp_rho_n", value = sprintf("%.3f", trajectory_shape$rho_weight_vs_n[trajectory_shape$method == "entropy" & trajectory_shape$metric == "hp"]), note = "权重 vs n 的 Spearman（单调性）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_max_step_at", value = sprintf("%d→%d", trajectory_shape$max_step_from_n[trajectory_shape$method == "entropy" & trajectory_shape$metric == "hp"], trajectory_shape$max_step_to_n[trajectory_shape$method == "entropy" & trajectory_shape$metric == "hp"]), note = "最大单步跳变位置"),
    tibble::tibble(section = "entropy", key = "entropy_hp_d_own38", value = sprintf("%.4f", get_ent("minmax", "hp", own_n, "d")), note = "1-E：hp 信息量（38）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_d_5898", value = sprintf("%.4f", get_ent("minmax", "hp", N, "d")), note = "1-E：hp 信息量（5898）"),
    tibble::tibble(section = "entropy", key = "entropy_torque_d_own38", value = sprintf("%.4f", get_ent("minmax", "torque", own_n, "d")), note = "1-E：torque（38）"),
    tibble::tibble(section = "entropy", key = "entropy_torque_d_5898", value = sprintf("%.4f", get_ent("minmax", "torque", N, "d")), note = "1-E：torque（5898）"),
    tibble::tibble(section = "entropy", key = "entropy_weight_metric_own38", value = sprintf("%.4f", get_ent("minmax", "weight", own_n)), note = "entropy 的 weight 权重（38）"),
    tibble::tibble(section = "entropy", key = "entropy_weight_metric_5898", value = sprintf("%.4f", get_ent("minmax", "weight", N)), note = "entropy 的 weight 权重（5898）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_pct_own38", value = sprintf("%.4f", get_ent("percentile", "hp", own_n)), note = "percentile 基准的 hp 权重（38）"),
    tibble::tibble(section = "entropy", key = "entropy_weight_pct_own38", value = sprintf("%.4f", get_ent("percentile", "weight", own_n)), note = "percentile 基准的 weight 权重（38）"),
    tibble::tibble(section = "entropy", key = "entropy_weight_pct_5898", value = sprintf("%.4f", get_ent("percentile", "weight", N)), note = "percentile 基准的 weight 权重（5898）"),
    tibble::tibble(section = "critic", key = "critic_weight_metric_own38", value = sprintf("%.4f", get_cri("minmax", "weight", own_n)), note = "CRITIC 的 weight 权重（38）"),
    tibble::tibble(section = "critic", key = "critic_weight_metric_5898", value = sprintf("%.4f", get_cri("minmax", "weight", N)), note = "CRITIC 的 weight 权重（5898）"),
    tibble::tibble(section = "critic", key = "critic_weight_sum1mR_own38", value = sprintf("%.3f", get_cri("minmax", "weight", own_n, "sum_1mR")), note = "weight 的 Σ(1-r)（38）"),
    tibble::tibble(section = "critic", key = "critic_weight_sum1mR_5898", value = sprintf("%.3f", get_cri("minmax", "weight", N, "sum_1mR")), note = "weight 的 Σ(1-r)（5898）"),
    tibble::tibble(section = "critic", key = "critic_weight_sd_own38", value = sprintf("%.2f", get_cri("minmax", "weight", own_n, "sd")), note = "weight 的 sd（38）"),
    tibble::tibble(section = "critic", key = "critic_weight_sd_5898", value = sprintf("%.2f", get_cri("minmax", "weight", N, "sd")), note = "weight 的 sd（5898）"),
    tibble::tibble(section = "critic", key = "critic_weight_cv_old38", value = sprintf("%.3f", get_boot_cv("critic", "weight", "old_38", "mean")), note = "bootstrap CV 均值（38）"),
    tibble::tibble(section = "critic", key = "critic_weight_cv_5898", value = sprintf("%.3f", get_boot_cv("critic", "weight", "merged_5898", "mean")), note = "bootstrap CV 均值（5898）"),
    tibble::tibble(section = "critic", key = "critic_cv_max_5898", value = sprintf("%.3f", max(boot_tbl$cv[boot_tbl$method == "critic" & boot_tbl$population == "merged_5898"])), note = "CRITIC bootstrap CV 最大（5898，五指标最大）"),
    tibble::tibble(section = "entropy", key = "entropy_cv_max_5898", value = sprintf("%.3f", max(boot_tbl$cv[boot_tbl$method == "entropy" & boot_tbl$population == "merged_5898"])), note = "entropy bootstrap CV 最大（5898，五指标最大）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_cv_old38", value = sprintf("%.3f", get_boot_cv("entropy", "hp", "old_38", "mean")), note = "entropy hp bootstrap CV（38）"),
    tibble::tibble(section = "entropy", key = "entropy_hp_cv_5898", value = sprintf("%.3f", get_boot_cv("entropy", "hp", "merged_5898", "mean")), note = "entropy hp bootstrap CV（5898）"),
    tibble::tibble(section = "entropy", key = "entropy_joint_cv_mean_old38", value = sprintf("%.3f", mean(boot_tbl$cv[boot_tbl$method == "entropy" & boot_tbl$population == "old_38"])), note = "entropy 五指标 CV 均值（38）"),
    tibble::tibble(section = "entropy", key = "entropy_joint_cv_mean_5898", value = sprintf("%.3f", mean(boot_tbl$cv[boot_tbl$method == "entropy" & boot_tbl$population == "merged_5898"])), note = "entropy 五指标 CV 均值（5898）"),
    tibble::tibble(section = "critic", key = "critic_joint_cv_mean_old38", value = sprintf("%.3f", mean(boot_tbl$cv[boot_tbl$method == "critic" & boot_tbl$population == "old_38"])), note = "CRITIC 五指标 CV 均值（38）"),
    tibble::tibble(section = "critic", key = "critic_joint_cv_mean_5898", value = sprintf("%.3f", mean(boot_tbl$cv[boot_tbl$method == "critic" & boot_tbl$population == "merged_5898"])), note = "CRITIC 五指标 CV 均值（5898）"),
    tibble::tibble(section = "ensemble", key = "current_hp_own38", value = sprintf("%.4f", W_own38[["hp"]]), note = "现行集成 hp 权重（38）"),
    tibble::tibble(section = "ensemble", key = "current_hp_5898", value = sprintf("%.4f", get_sc("current_arith", "w_hp")), note = "现行集成 hp 权重（5898）"),
    tibble::tibble(section = "ensemble", key = "current_drift_max_abs", value = sprintf("%.4f", get_sc("current_arith", "drift_max_abs")), note = "现行集成权重最大漂移"),
    tibble::tibble(section = "ensemble", key = "current_drift_max_metric", value = as.character(get_sc("current_arith", "drift_max_metric")), note = "最大漂移指标"),
    tibble::tibble(section = "ensemble", key = "current_boot_cv_max_5898", value = sprintf("%.4f", get_sc("current_arith", "boot_cv_max_merged5898")), note = "现行集成 bootstrap CV 最大（5898）"),
    tibble::tibble(section = "recommendation", key = "recommended_scheme", value = rec_id, note = as.character(get_sc(rec_id, "scheme_label"))),
    tibble::tibble(section = "recommendation", key = "recommended_weights", value = paste(sprintf("%s=%.4f", metrics, as.numeric(S_full$schemes[[rec_id]][metrics])), collapse = ", "), note = "推荐权重（全量主口径）"),
    tibble::tibble(section = "recommendation", key = "recommended_drift_max_abs", value = sprintf("%.4f", get_sc(rec_id, "drift_max_abs")), note = "推荐方案最大漂移"),
    tibble::tibble(section = "recommendation", key = "recommended_boot_cv_max_5898", value = sprintf("%.4f", get_sc(rec_id, "boot_cv_max_merged5898")), note = "推荐方案 bootstrap CV 最大（5898）"),
    tibble::tibble(section = "recommendation", key = "recommended_sp_own38_vs_current", value = sprintf("%.4f", get_sc(rec_id, "sp_own38_vs_current")), note = "与现行主口径：自有 38 辆 Spearman"),
    tibble::tibble(section = "recommendation", key = "recommended_mean_abs_delta_rank_own38", value = sprintf("%.3f", get_sc(rec_id, "mean_abs_delta_rank_own38")), note = "与现行主口径：自有 38 辆平均 |Δ名次|"),
    tibble::tibble(section = "recommendation", key = "recommended_max_abs_delta_rank_own38", value = as.character(get_sc(rec_id, "max_abs_delta_rank_own38")), note = "最大 |Δ名次|"),
    tibble::tibble(section = "recommendation", key = "recommended_n_own_moved_ge2", value = as.character(get_sc(rec_id, "n_own_moved_ge2")), note = "自有 38 辆中变动 >=2 位的数量"),
    tibble::tibble(section = "recommendation", key = "recommended_c6_own38_min", value = sprintf("%.4f", get_sc(rec_id, "c6_own38_min")), note = "跨 6 口径（38 辆网格）最低 Spearman")
  )

  # ---- 4.14 推荐 ----
  rec_row <- scheme_tbl %>% dplyr::filter(scheme == rec_id)
  rec_w <- S_full$schemes[[rec_id]][metrics]
  alt_ids <- c("cap30_sample", "cap25", "median4", "rank_agg", "fixed_equal", "fixed_own38",
               "rank_transform", "fixed_ahp", "winsor1", "winsor5", "cap30", "trimmed4")
  alt_note <- c(
    cap30_sample = "更温和：只封顶 entropy/CRITIC 30%，保留 AHP 先验；漂移 max 最低之一、排名代价更小",
    cap25 = "最小改动：只对集成权重设 25% 上限；几乎零排名代价，但稳定化幅度有限",
    median4 = "中位数聚合：对单法离群稳健；但 38 辆时 bootstrap CV 偏高、6 口径略差、6 辆变动≥2",
    rank_agg = "秩均值：排名代价小；但秩不连续使 bootstrap CV 偏高",
    fixed_equal = "固定等权：零漂移、6 口径最好；但放弃全部数据驱动权重",
    fixed_own38 = "固定旧权重：零漂移、代价小；但等于冻结 38 辆小样本",
    rank_transform = "秩变换：漂移/CV 最小；但 18/38 辆变动≥2、Top5 变 2 席，代价过大",
    fixed_ahp = "固定 AHP：6 口径好；但 24/38 辆变动≥2、Top5 变 2 席，损害主口径",
    winsor1 = "Winsorize 1%/99%：几乎无效（hp 权重仍 .277）",
    winsor5 = "Winsorize 5%/95%：几乎无效（hp 权重仍 .281）",
    cap30 = "集成 30% 上限不触发：与现行完全相同",
    trimmed4 = "与 median4 恒等（四法下去 min/max 即中位数）"
  )
  alternatives <- scheme_tbl %>%
    dplyr::filter(scheme %in% alt_ids) %>%
    dplyr::transmute(scheme, scheme_label,
                     mean_abs_delta_rank_own38, max_abs_delta_rank_own38, n_own_moved_ge2,
                     drift_max_abs, boot_cv_max_merged5898, c6_own38_min,
                     sp_own38_vs_current, top1pct_all_overlap,
                     note = unname(alt_note[scheme]))
  alternatives <- alternatives[order(match(alternatives$scheme, alt_ids)), ]

  fmt_w <- function(w) paste(sprintf("%s %.3f", metrics, as.numeric(w[metrics])), collapse = " / ")
  recommendation <- list(
    scheme = rec_id,
    label = as.character(rec_row$scheme_label),
    keep_current_arith_as_is = FALSE,
    keep_arithmetic_mean_framework = TRUE,
    weights = rec_w,
    weights_text = fmt_w(rec_w),
    cost = list(
      sp_all_vs_current = rec_row$sp_all_vs_current,
      sp_own38_vs_current = rec_row$sp_own38_vs_current,
      mean_abs_delta_rank_own38 = rec_row$mean_abs_delta_rank_own38,
      max_abs_delta_rank_own38 = rec_row$max_abs_delta_rank_own38,
      n_own_moved_ge2 = rec_row$n_own_moved_ge2,
      n_own_moved_ge5 = rec_row$n_own_moved_ge5,
      top5_own38_overlap = rec_row$top5_own38_overlap,
      top10_own38_overlap = rec_row$top10_own38_overlap,
      top1pct_all_overlap = rec_row$top1pct_all_overlap,
      sp_old38_main = rec_row$sp_old38_main
    ),
    stability = list(
      drift_mean_abs = rec_row$drift_mean_abs, drift_max_abs = rec_row$drift_max_abs,
      drift_own_max = rec_row$drift_own_max,
      boot_cv_mean_old38 = rec_row$boot_cv_mean_old38,
      boot_cv_max_old38 = rec_row$boot_cv_max_old38,
      boot_cv_mean_merged5898 = rec_row$boot_cv_mean_merged5898,
      boot_cv_max_merged5898 = rec_row$boot_cv_max_merged5898,
      c6_merged_all_min = rec_row$c6_merged_all_min,
      c6_merged_own_min = rec_row$c6_merged_own_min,
      c6_own38_min = rec_row$c6_own38_min,
      m6_min = rec_row$m6_min, m6_mean = rec_row$m6_mean
    ),
    fallback_minimal = list(
      scheme = "cap25",
      note = "若不愿改动单法权重：仅在集成权重上设 25% 上限；38 辆口径完全不变（max .226<.25），全量 hp .276→.250；平均 |Δ名次| .11、最大 1 位、Top5/Top10 不变；但只是护栏，entropy 内部仍是 .611。"
    ),
    alternative_gentle = list(
      scheme = "cap30_sample",
      note = "只封顶 entropy/CRITIC 30%、保留 AHP 先验；权重 hp .202 / torque .199 / maxsp .151 / spup .242 / weight .206；漂移 max .025、平均 |Δ名次| .26；CV 最大 .057（略高于推荐的 .045）。"
    ),
    alternatives = alternatives,
    entropy_verdict = paste0(
      "entropy 不适合作为独立权重（尤其大样本）：minmax 基准下 hp 的 1-E 从 .0548 只降到 .0484（-12%），",
      "而 torque/maxsp/spup/weight 的 1-E 分别降 71%/87%/86%/94%，于是 hp 权重 .251→.611（且 38→200→500→1000→2000→5898 单调上升，rho=1）。",
      "大样本下 1-E 只剩 .002~.048，熵权把微小差异放大，bootstrap CV 在 5898 仍达 .17~.31（spup/weight/maxsp：.172/.201/.306）。",
      "换用 percentile 基准时，38 辆的 entropy 又把 weight 推到 46.8%（perf 池）；方法本身对基准与样本构成高度敏感。"
    ),
    critic_verdict = paste0(
      "CRITIC 不属于'大样本病态'：5898 时 bootstrap CV 仅 .029~.051（38 辆为 .095~.103；200 辆为 .062~.108），大样本反而更稳。",
      "weight 权重 .297→.371 是相关结构变化的真实反映：minmax 矩阵中 weight 与 hp/torque 的 r 从 .01/-.20 变为 -.46/-.58，Σ(1-r) 从 3.59 升到 5.28，",
      "而 sd 从 20.8 降到 10.7，两者相乘后 C 份额上升。可继续使用，但 37% 偏高，应设上限（推荐方案已把它封顶在 25%）。"
    ),
    sample_size_answer = paste0(
      "不存在一个'低于某样本量才可用'的干净阈值：entropy 的 hp 权重在 38→200 已完成主要跳变（.251→.432，+18pp），",
      "200→5898 仍缓慢单调上行（.432→.611，+18pp）；随机抽 38 辆合并集样本仍有 .373，说明这是分布形状（minmax 偏度/极值）而非单纯 n 的问题。",
      "操作上：entropy 不作独立权重，只作为四法之一并在方法层面封顶（本模块推荐 25%）；CRITIC 在 n>=200 已较稳（CV 6~11%），大样本（n≈5898，CV 3~5%）可用但需封顶。"
    ),
    rationale = c(
      "诊断：权重漂移几乎全部来自 entropy（hp .251→.611）；CRITIC 的 weight 上涨是相关结构变化的真实信号；集成 hp 被推到 .276。",
      "现行四法算术平均不建议原样保留：entropy 的 .611 通过平均贡献了 hp 权重的主要增量。",
      "推荐 cap25_method：对 equal/entropy/CRITIC/AHP 四法各自做 25% 迭代封顶后再算术平均；最终权重 hp .209 / torque .201 / maxsp .173 / spup .217 / weight .200（最大 21.7%）。",
      "稳定性：最大漂移 .085→.031；bootstrap CV 均值 .031→.022（最大 .050→.045）；跨 6 口径最低 Spearman（自有 38 网格）.481→.705、全量 .840→.926；6 法最低 .591 不变（该分歧来自 critic–PCA，不是权重聚合能修复的）。",
      "代价很小：自有 38 辆 Spearman .9985、平均 |Δ名次| .37、最大 1 位、无车变动≥2、Top5/Top10 完全不变；全量 Spearman .9978、Top1% 重合 58/59。",
      "代价/副作用：25% 上限也把 AHP 的 spup 先验（.402）压到 .25，并使 maxsp 从 .118 升到 .173；这是为'无单一方法/指标主导'支付的代价。",
      "若希望保留 AHP 先验：改用 cap30_sample（只封顶 entropy/CRITIC 30%），权重 .202/.199/.151/.242/.206，漂移 max .025、平均 |Δ名次| .26。",
      "若完全不想改单法：仅加集成 25% 上限（cap25），代价近乎为零（平均 |Δ名次| .11），但只是护栏。",
      "不建议：winsorize（无效）、rank_transform（18/38 辆变动≥2、Top5 变 2 席）、fixed_ahp（24/38 辆变动≥2）；fixed_equal/fixed_own38 零漂移但放弃数据驱动权重，仅作参照。"
    )
  )

  # ---- 4.15 诊断包 ----
  diagnosis <- list(
    entropy = entropy_detail,
    critic = critic_detail,
    distribution = distribution,
    trajectory_shape = trajectory_shape,
    composition_control = ctrl_sum,
    basis_sensitivity = basis_sens,
    method_agreement = dplyr::bind_rows(m6_rows),
    pca = list(var_explained = pca_res$var_explained, flipped = pca_res$flipped),
    key = kf,
    mechanism = list(
      entropy_hp = list(
        d_own = get_ent("minmax", "hp", own_n, "d"), d_full = get_ent("minmax", "hp", N, "d"),
        E_own = get_ent("minmax", "hp", own_n, "E"), E_full = get_ent("minmax", "hp", N, "E"),
        w_own = get_ent("minmax", "hp", own_n), w_full = get_ent("minmax", "hp", N)
      ),
      minmax_hp = list(
        median_own = distribution$median[distribution$basis == "minmax" & distribution$metric == "hp" & distribution$sample_size == own_n],
        median_full = distribution$median[distribution$basis == "minmax" & distribution$metric == "hp" & distribution$sample_size == N],
        share_lt20_own = distribution$share_lt20[distribution$basis == "minmax" & distribution$metric == "hp" & distribution$sample_size == own_n],
        share_lt20_full = distribution$share_lt20[distribution$basis == "minmax" & distribution$metric == "hp" & distribution$sample_size == N]
      )
    ),
    narrative = c(
      "1) 轨迹：entropy 是唯一剧烈漂移的方法；hp .251→.432→.469→.521→.554→.611（38/200/500/1000/2000/5898，单调），",
      "   weight .163→.025，torque .328→.266；CRITIC 的 weight .297→.371（200 后进入平台）；集成 hp .1915→.2762。",
      "   最大单步跳变在 38→200（entropy hp +18.1pp），此后缓慢上行；没有明显'临界样本量'，是构成+分布形状驱动。",
      "2) 构成/样本量分解：同 n=38 时，自有 38 的 entropy hp=.251，合并集随机 38 辆为 .373（构成效应 +.122）；",
      "   同为合并集构成，38→200→5898 为 .373→.432→.611（样本量/极值尾部效应 +.238）；own 38 + 162 外部车（n=200）为 .430，",
      "   与随机 200 辆的 .432 几乎相同 → 两种效应都有，不能归因于单一因素，也无法用'样本量阈值'规避。",
      "3) entropy 机理：minmax 下 hp 的 81% 车辆 <20 分（中位 7.9、最大 100；38 辆时中位 40.6、<20 占 24%）。",
      "   hp 的归一化份额最集中（p_max .0015 vs 其他 .0003；top5 份额 .0071 vs .0013），使 1-E 相对保留；",
      "   其余指标 1-E 普遍缩 71%~94% → hp 权重从 .251 涨到 .611。这是 minmax 偏度 + 熵权 1-E 数值放大的共同产物。",
      "4) CRITIC 机理：weight 的 sd 降（20.8→10.7）但冲突度 Σ(1-r) 升（3.59→5.28，r(weight,hp) .01→-.46，r(weight,torque) -.20→-.58），",
      "   C 份额 .297→.371；bootstrap CV 在大样本只有 3~5%，是稳定可用的方法，但 37% 需设上限。",
      "5) 稳健化：单法/集成封顶与中位数聚合显著降低漂移；Winsorize 基本无效；秩变换/CV 最稳但排名代价大；固定权重零漂移但不数据驱动。",
      "6) 方法间 6 法最低 Spearman 恒为 .591（critic–PCA），与权重聚合无关；权重稳健化不能修复该分歧（需另论 PCA 与 CRITIC 的口径差）。"
    )
  )

  # ---- 4.16 图 ----
  figures <- list(
    trajectory = .ws_fig_trajectory(list(trajectory = traj_tbl, entropy = entropy_detail, meta = list(own_n = own_n, N = N))),
    schemes = .ws_fig_schemes(list(schemes = scheme_tbl, meta = list(own_n = own_n, N = N)))
  )

  meta <- list(
    n_own = own_n, n_merged = N, pools = pools, primary_pool = primary_pool,
    primary_basis = "minmax", seed = seed, reps = as.integer(reps),
    boot_iters = as.integer(boot_iters), boot_sizes = boot_ns,
    sample_sizes = sizes, weights_current = S_full$schemes$current_arith,
    weights_own38 = W_own38, weights_recommended = rec_w,
    merged_source = merged_source,
    pool_n = pool_pct[[primary_pool]]$pool_n,
    elapsed_sec = as.numeric(proc.time()[3] - t_start)
  )

  res <- list(
    trajectory = traj_tbl,
    schemes = scheme_tbl,
    bootstrap = boot_tbl,
    diagnosis = diagnosis,
    recommendation = recommendation,
    # 额外明细（审计 / 复现 / 绘图）
    meta = meta,
    trajectory_reps = traj_reps,
    subsamples = subsamples,
    bootstrap_cv = cv_wide,
    composition_control = ctrl_sum,
    composition_control_reps = ctrl_raw,
    entropy_detail = entropy_detail,
    critic_detail = critic_detail,
    distribution = distribution,
    trajectory_shape = trajectory_shape,
    basis_sensitivity = basis_sens,
    method_agreement = dplyr::bind_rows(m6_rows),
    own38_rank_matrix = own_rank_matrix,
    key_findings = kf,
    figures = figures
  )
  res$own38_movers <- {
    rn <- rank(-as.numeric(Pownmat %*% rec_w), ties.method = "min")
    tibble::tibble(Model = as.character(cars$Model),
                   current_rank = as.integer(r_cur_own),
                   recommended_rank = as.integer(rn),
                   delta_rank = as.integer(rn - r_cur_own),
                   current_score = s_cur_own,
                   recommended_score = as.numeric(Pownmat %*% rec_w)) %>%
      dplyr::arrange(delta_rank, current_rank)
  }
  res$smoke <- run_weight_stability_smoke_tests(res)
  res$meta$elapsed_sec <- as.numeric(proc.time()[3] - t_start)
  .ws_msg(verbose, "run_weight_stability 完成：", sprintf("%.1f", res$meta$elapsed_sec), " 秒")
  res
}

# ---------------------------------------------------------------------
# 5. 绘图
# ---------------------------------------------------------------------
.ws_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Microsoft YaHei") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(colour = "grey30", size = base_size - 0.9, lineheight = 1.15),
      plot.caption = ggplot2::element_text(colour = "grey45", size = base_size - 2, hjust = 0, lineheight = 1.08),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold", size = base_size)
    )
}

.ws_metric_colors <- c(hp = "#C73E1D", torque = "#F18F01", maxsp = "#6A994E",
                       spup = "#2E86AB", weight = "#A23B72")
.ws_group_colors <- c(baseline = "#2E86AB", cap = "#F18F01", aggregation = "#6A994E",
                      transform = "#577590", fixed = "#A23B72")

.ws_fig_trajectory <- function(x) {
  metrics <- .ws_metrics()
  tr <- x$trajectory
  show <- c("entropy", "critic", "ensemble", "cap25_method")
  labs <- c(entropy = "熵权法 entropy", critic = "CRITIC",
            ensemble = "现行集成（四法算术平均）",
            cap25_method = "推荐：四法各自 25% 上限后平均")
  d <- tr %>% dplyr::filter(method %in% show) %>%
    dplyr::mutate(panel = factor(method, levels = show, labels = unname(labs[show])),
                  weight_sd = ifelse(is.na(weight_sd), 0, weight_sd))
  d$metric <- factor(d$metric, levels = metrics)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = sample_size, y = weight,
                                       colour = metric, fill = metric, group = metric)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = weight - weight_sd, ymax = weight + weight_sd),
                         alpha = 0.16, colour = NA, linewidth = 0) +
    ggplot2::geom_hline(yintercept = 0.25, linetype = "dotted", colour = "grey50", linewidth = 0.35) +
    ggplot2::geom_line(linewidth = 0.85) +
    ggplot2::geom_point(size = 1.7) +
    ggplot2::facet_wrap(~panel, nrow = 2) +
    ggplot2::scale_x_log10(
      breaks = c(38, 200, 500, 1000, 2000, 5898),
      labels = c("38", "200", "500", "1,000", "2,000", "5,898"),
      expand = ggplot2::expansion(mult = c(0.04, 0.06))
    ) +
    ggplot2::scale_y_continuous(breaks = seq(0, 0.7, 0.1),
                                labels = scales::percent_format(accuracy = 1),
                                expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::coord_cartesian(ylim = c(0, 0.70)) +
    ggplot2::scale_colour_manual(values = .ws_metric_colors, drop = FALSE) +
    ggplot2::scale_fill_manual(values = .ws_metric_colors, drop = FALSE) +
    ggplot2::labs(
      title = "图 1  权重随样本量的漂移：熵权 hp 权重 .251→.611，推荐方案把漂移压平",
      subtitle = paste0("点为 10 次随机子集均值（n=38 为自有 38 辆；n=5,898 为全量）；带 = ±1 SD；",
                        "虚线 = 25% 上限；横轴对数刻度"),
      x = "样本量（对数刻度；38 = 自有 38 辆，5,898 = 全量）",
      y = "权重", colour = "指标", fill = "指标",
      caption = paste0("读法：entropy 的 hp 权重 38→200 就用完一半涨幅（.251→.432），200 后继续单调上行（至 .611）；",
                       "CRITIC 的 weight 权重 200 后进入 .35–.38 平台；\n",
                       "现行集成 hp 从 .192 漂到 .276；推荐方案（cap25_method）六个样本量上几乎持平。带 = ±1 SD（随机子集 10 次）。")
    ) +
    .ws_theme(11) +
    ggplot2::theme(legend.position = "bottom",
                   legend.key.width = grid::unit(0.9, "cm"),
                   panel.spacing = grid::unit(0.9, "lines")) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1), fill = ggplot2::guide_legend(nrow = 1))
  p
}

.ws_fig_schemes <- function(x) {
  metrics <- .ws_metrics()
  sc <- x$schemes
  show_s <- c("current_arith", "cap25", "cap25_method", "cap30_sample", "median4",
              "rank_agg", "rank_transform", "fixed_equal", "fixed_ahp")
  d2 <- sc %>% dplyr::filter(scheme %in% show_s,
                             !scheme %in% c("trimmed4", "cap30"))
  d2$scheme_group <- factor(d2$scheme_group,
                            levels = c("baseline", "cap", "aggregation", "transform", "fixed"))
  pA <- ggplot2::ggplot(d2, ggplot2::aes(x = mean_abs_delta_rank_own38, y = drift_max_abs,
                                         colour = scheme_group)) +
    ggplot2::geom_hline(yintercept = sc$drift_max_abs[sc$scheme == "current_arith"],
                        linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    ggplot2::geom_point(size = 2.8) +
    ggrepel::geom_text_repel(ggplot2::aes(label = scheme), size = 2.55,
                             max.overlaps = 40, seed = 20260109L, show.legend = FALSE,
                             min.segment.length = 0, box.padding = 0.25, colour = "grey15") +
    ggplot2::scale_colour_manual(values = .ws_group_colors, drop = FALSE,
                                 labels = c(baseline = "现行", cap = "上限", aggregation = "聚合",
                                            transform = "变换", fixed = "固定")) +
    ggplot2::scale_x_continuous(limits = c(-0.08, 2.85), breaks = c(0, 0.25, 0.5, 1, 1.5, 2, 2.5),
                                expand = ggplot2::expansion(mult = c(0.01, 0.02))) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                                breaks = seq(0, 0.10, 0.02),
                                expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
    ggplot2::labs(
      title = "A. 稳定性 vs 主口径排名代价（左下更优）",
      x = "自有 38 辆平均 |Δ名次|（相对现行主口径，越小越不改排名）",
      y = "权重最大漂移（38→5,898，越小越稳）", colour = "方案类别",
      caption = "虚线 = 现行集成最大漂移（.085）。cap30 与现行重合、trimmed4 与 median4 重合，图中略。"
    ) +
    .ws_theme(10.5) +
    ggplot2::theme(legend.position = "bottom", legend.key.width = grid::unit(0.6, "cm"))

  # B. 全量权重构成（堆叠条）
  sel_b <- c("current_arith", "cap25", "cap25_method", "cap30_sample", "median4",
             "rank_agg", "rank_transform", "fixed_equal", "fixed_ahp")
  lab_b <- c(current_arith = "现行", cap25 = "cap25", cap25_method = "cap25_method（推荐）",
             cap30_sample = "cap30_sample", median4 = "median4", rank_agg = "rank_agg",
             rank_transform = "rank_transform", fixed_equal = "fixed_equal", fixed_ahp = "fixed_ahp")
  wb <- sc %>% dplyr::filter(scheme %in% sel_b) %>%
    dplyr::select(scheme, dplyr::all_of(paste0("w_", metrics))) %>%
    tidyr::pivot_longer(cols = dplyr::all_of(paste0("w_", metrics)),
                        names_to = "metric", values_to = "weight") %>%
    dplyr::mutate(metric = sub("^w_", "", metric),
                  metric = factor(metric, levels = metrics),
                  scheme_lab = factor(lab_b[scheme], levels = rev(unname(lab_b[sel_b]))))
  pB <- ggplot2::ggplot(wb, ggplot2::aes(x = scheme_lab, y = weight, fill = metric)) +
    ggplot2::geom_col(width = 0.68, colour = "white", linewidth = 0.15) +
    ggplot2::geom_hline(yintercept = 0.25, linetype = "dotted", colour = "grey50", linewidth = 0.35) +
    ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                                limits = c(0, 1.001), breaks = c(0, 0.25, 0.5, 0.75, 1),
                                expand = ggplot2::expansion(mult = c(0, 0.01))) +
    ggplot2::scale_fill_manual(values = .ws_metric_colors, drop = FALSE) +
    ggplot2::labs(title = "B. 全量（n=5,898）各方案权重构成",
                  x = NULL, y = "权重", fill = "指标") +
    .ws_theme(10.5) +
    ggplot2::theme(legend.position = "right", legend.key.size = grid::unit(0.38, "cm"),
                   axis.text.y = ggplot2::element_text(size = 8.2))

  patchwork::wrap_plots(pA, pB, ncol = 2, widths = c(1.45, 1)) +
    patchwork::plot_annotation(
      title = "图 2  稳健化方案：权重构成与稳定性—排名代价权衡",
      subtitle = "A：越靠左下越优（更稳 + 更不改排名）；B：各方案对 5 个指标的权重分配（越均匀 = 越不被单一指标主导）",
      caption = paste0("推荐 cap25_method 位于 A 图 (.37, 3.1%)：最大漂移 8.5%→3.1%，平均 0.37 位名次变化、无车变动≥2；",
                       "fixed_* 零漂移但放弃数据驱动；\n",
                       "rank_transform 最稳但 18/38 辆变动≥2、Top5 变 2 席；fixed_ahp 代价最大；cap30 与现行重合、trimmed4 与 median4 重合，图中略。"),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(family = "Microsoft YaHei", face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(family = "Microsoft YaHei", colour = "grey30", size = 9.2),
        plot.caption = ggplot2::element_text(family = "Microsoft YaHei", colour = "grey45", size = 8.2, hjust = 0)
      )
    )
}

# ---------------------------------------------------------------------
# 6. 冒烟测试
# ---------------------------------------------------------------------
run_weight_stability_smoke_tests <- function(res) {
  out <- list()
  add <- function(test, ok, detail = "") {
    out[[length(out) + 1L]] <<- tibble::tibble(test = test, passed = isTRUE(ok), detail = detail)
  }
  tr <- res$trajectory
  trr <- res$trajectory_reps
  sc <- res$schemes
  bt <- res$bootstrap
  mt <- res$meta
  metrics <- .ws_metrics()

  # 1) 子集可复现
  ss <- res$subsamples
  rnd <- ss %>% dplyr::filter(!is.na(seed), sample_size < mt$n_merged, sample_type == "random_merged")
  ok_rep <- nrow(rnd) > 0
  if (ok_rep) {
    idx2 <- lapply(seq_len(nrow(rnd)), function(i) {
      .ws_draw_index(mt$n_merged, rnd$sample_size[i], mt$seed, rnd$replicate[i])
    })
    ok_rep <- all(vapply(seq_len(nrow(rnd)), function(i) {
      abs(sum(as.numeric(idx2[[i]])) - rnd$idx_sum[i]) < 1e-6 &&
        identical(as.integer(idx2[[i]][1]), as.integer(rnd$idx_first[i])) &&
        identical(as.integer(idx2[[i]][length(idx2[[i]])]), as.integer(rnd$idx_last[i]))
    }, logical(1)))
  }
  add("各样本量子集可复现（固定种子）", ok_rep,
      sprintf("按 seed + n*100 + rep 重抽 %d 个随机子集，索引和/首末索引全部一致；共 %d 行样本量记录",
              nrow(rnd), nrow(ss)))

  # 2) 权重和为 1
  s1 <- trr %>% dplyr::group_by(sample_size, replicate, method) %>% dplyr::summarise(s = sum(weight), .groups = "drop")
  s2 <- sc %>% dplyr::mutate(s = rowSums(as.matrix(dplyr::select(., dplyr::all_of(paste0("w_", metrics))))))
  e1 <- max(abs(s1$s - 1)); e2 <- max(abs(s2$s - 1))
  add("权重和为 1", e1 < 1e-8 && e2 < 1e-8,
      sprintf("轨迹 max|sum-1|=%.2e（%d 组）；方案表 max|sum-1|=%.2e", e1, nrow(s1), e2))

  # 3) 权重均为正
  p1 <- min(tr$weight); p2 <- min(as.matrix(sc[, paste0("w_", metrics)]))
  add("权重均为正", p1 > 0 && p2 > 0, sprintf("轨迹 min=%.6f；方案表 min=%.6f", p1, p2))

  # 4) 方案不产生 NA
  wcols <- paste0("w_", metrics)
  na_sc <- sum(is.na(as.matrix(sc[, wcols]))) + sum(is.na(sc$drift_max_abs)) + sum(is.na(sc$sp_own38_vs_current)) + sum(is.na(sc$c6_own38_min))
  na_tr <- sum(is.na(tr$weight)) + sum(is.na(tr$weight_sd))
  na_bt <- sum(is.na(bt$cv)) + sum(is.na(bt$boot_mean))
  add("稳健化方案不产生 NA", na_sc == 0 && na_tr == 0 && na_bt == 0,
      sprintf("方案表 NA=%d；轨迹 NA=%d；bootstrap NA=%d；方案权重 min=%.4f、max=%.4f",
              na_sc, na_tr, na_bt, min(as.matrix(sc[, wcols])), max(as.matrix(sc[, wcols]))))

  # 5) 上限生效 / 恒等方案一致
  wmax <- function(id) max(as.numeric(sc[sc$scheme == id, wcols]))
  ok_cap <- wmax("cap25") <= 0.25 + 1e-8 && wmax("cap25_method") <= 0.25 + 1e-8 &&
    wmax("cap30") <= 0.30 + 1e-8 && wmax("cap30_sample") <= 0.30 + 1e-8
  add("权重上限方案确实满足上限", ok_cap,
      sprintf("cap25 max=%.4f；cap25_method max=%.4f；cap30 max=%.4f；cap30_sample max=%.4f",
              wmax("cap25"), wmax("cap25_method"), wmax("cap30"), wmax("cap30_sample")))
  id_diff <- max(abs(as.numeric(sc[sc$scheme == "median4", wcols]) - as.numeric(sc[sc$scheme == "trimmed4", wcols])))
  add("四法下 median4 与 trimmed4 恒等（n=4 中位数=去极值均值）", id_diff < 1e-12,
      sprintf("max|Δw|=%.2e", id_diff))

  # 6) 轨迹/方案端点一致（全量）
  fw <- tr %>% dplyr::filter(sample_size == mt$n_merged) %>%
    dplyr::select(method, metric, weight) %>%
    tidyr::pivot_wider(names_from = metric, values_from = weight)
  ok_end <- TRUE; maxd <- 0
  for (i in seq_len(nrow(fw))) {
    id <- if (fw$method[i] == "ensemble") "current_arith" else fw$method[i]
    if (!id %in% sc$scheme) next
    ww <- as.numeric(sc[sc$scheme == id, wcols])
    dd <- max(abs(as.numeric(fw[i, metrics]) - ww))
    maxd <- max(maxd, dd)
    if (dd > 1e-8) ok_end <- FALSE
  }
  add("轨迹全量端点与方案表权重一致", ok_end, sprintf("max|Δw|=%.2e", maxd))

  # 7) 与既有产物一致（若存在）
  p_wc <- file.path(CFG$paths$tables, "merged_weight_change.csv")
  p_fb <- file.path(CFG$paths$tables, "merged_weights_by_method.csv")
  ok_old <- TRUE; det_old <- character()
  if (file.exists(p_wc)) {
    wc <- readr::read_csv(p_wc, show_col_types = FALSE, progress = FALSE)
    wn <- as.numeric(wc$w_new[match(metrics, wc$metric)])
    wold <- as.numeric(wc$w_old[match(metrics, wc$metric)])
    dnew <- max(abs(wn - as.numeric(sc[sc$scheme == "current_arith", wcols])))
    dold <- max(abs(wold - as.numeric(mt$weights_own38[metrics])))
    det_old <- c(det_old, sprintf("merged_weight_change：w_new max|Δ|=%.2e、w_old max|Δ|=%.2e", dnew, dold))
    ok_old <- ok_old && dnew < 1e-8 && dold < 1e-8
  }
  if (file.exists(p_fb)) {
    fb <- readr::read_csv(p_fb, show_col_types = FALSE, progress = FALSE)
    fw2 <- tr %>% dplyr::filter(sample_size == mt$n_merged) %>%
      dplyr::select(method, metric, weight) %>% tidyr::pivot_wider(names_from = metric, values_from = weight)
    ow2 <- tr %>% dplyr::filter(sample_size == mt$n_own) %>%
      dplyr::select(method, metric, weight) %>% tidyr::pivot_wider(names_from = metric, values_from = weight)
    dmax <- 0; ncmp <- 0L
    for (pop in c("merged_all", "old_38")) {
      gg <- fb %>% dplyr::filter(population == pop, method %in% c("equal", "entropy", "critic", "ahp"))
      tt <- if (pop == "merged_all") fw2 else ow2
      for (i in seq_len(nrow(gg))) {
        ww <- as.numeric(gg[i, metrics]); bb <- as.numeric(tt[tt$method == gg$method[i], metrics])
        if (length(bb) == length(metrics)) {
          dmax <- max(dmax, abs(ww - bb)); ncmp <- ncmp + 1L
        }
      }
    }
    det_old <- c(det_old, sprintf("merged_weights_by_method：四法×2 群体 max|Δ|=%.2e（%d 行）", dmax, ncmp))
    ok_old <- ok_old && dmax < 1e-8
  }
  if (length(det_old) == 0) {
    add("与既有 merged 权重产物一致", TRUE, "无既有产物，跳过")
  } else {
    add("与既有 merged 权重产物一致（w_new / w_old / 四法）", ok_old, paste(det_old, collapse = "；"))
  }

  # 8) bootstrap CV 有限非负
  ok_cv <- all(is.finite(bt$cv)) && all(bt$cv >= 0)
  add("bootstrap CV 有限且非负", ok_cv,
      sprintf("CV 范围 [%.4f, %.4f]；population=%s", min(bt$cv), max(bt$cv),
              paste(sort(unique(bt$population)), collapse = ", ")))

  # 9) 6 口径值域
  c6cols <- c("c6_merged_all_min", "c6_merged_own_min", "c6_own38_min", "c6_merged_all_mean", "c6_own38_mean")
  ok_c6 <- all(vapply(c6cols, function(cc) all(is.finite(sc[[cc]]) & sc[[cc]] >= -1 & sc[[cc]] <= 1), logical(1)))
  add("跨 6 口径 Spearman 全部在 [-1, 1] 且无 NA", ok_c6,
      sprintf("c6_own38_min 范围 [%.3f, %.3f]；c6_merged_all_min 范围 [%.3f, %.3f]",
              min(sc$c6_own38_min), max(sc$c6_own38_min), min(sc$c6_merged_all_min), max(sc$c6_merged_all_min)))

  # 10) 自有 38 排名矩阵完整
  ok_rm <- nrow(res$own38_rank_matrix) == mt$n_own && all(!is.na(res$own38_rank_matrix$current_rank)) &&
    all(vapply(paste0("rank__", .ws_scheme_ids), function(cc) all(!is.na(res$own38_rank_matrix[[cc]])), logical(1)))
  add("自有 38 辆排名矩阵完整（38 × 全部方案）", ok_rm,
      sprintf("行数=%d；列数=%d", nrow(res$own38_rank_matrix), ncol(res$own38_rank_matrix)))

  # 11) 推荐方案权重合法
  rw <- res$recommendation$weights
  ok_rec <- length(rw) == length(metrics) && abs(sum(rw) - 1) < 1e-8 && all(rw > 0)
  add("推荐方案权重归一化且为正", ok_rec,
      sprintf("%s；max=%.4f", paste(sprintf("%s=%.4f", metrics, rw), collapse = ", "), max(rw)))

  dplyr::bind_rows(out)
}

# ---------------------------------------------------------------------
# 7. 导出
# ---------------------------------------------------------------------
export_weight_stability <- function(res, dir_tables = CFG$paths$tables,
                                    dir_figures = CFG$paths$figures,
                                    verbose = TRUE) {
  stopifnot(is.list(res), !is.null(res$trajectory), !is.null(res$schemes))
  paths <- list()
  wr <- function(df, name) {
    p <- file.path(dir_tables, name)
    readr::write_csv(df, p, na = "")
    paths[[name]] <<- p
    invisible(p)
  }
  wr(res$trajectory,              "weight_stability_trajectory.csv")
  wr(res$trajectory_reps,         "weight_stability_trajectory_reps.csv")
  wr(res$schemes,                 "weight_stability_schemes.csv")
  wr(res$bootstrap,               "weight_stability_bootstrap.csv")
  wr(res$bootstrap_cv,            "weight_stability_bootstrap_cv.csv")
  wr(res$composition_control,     "weight_stability_composition_control.csv")
  wr(res$composition_control_reps,"weight_stability_composition_control_reps.csv")
  wr(res$entropy_detail,          "weight_stability_entropy_detail.csv")
  wr(res$critic_detail,           "weight_stability_critic_detail.csv")
  wr(res$distribution,            "weight_stability_distribution.csv")
  wr(res$trajectory_shape,        "weight_stability_trajectory_shape.csv")
  wr(res$basis_sensitivity,       "weight_stability_basis_sensitivity.csv")
  wr(res$method_agreement,        "weight_stability_method_agreement.csv")
  wr(res$own38_rank_matrix,       "weight_stability_own38_rank_matrix.csv")
  wr(res$own38_movers,            "weight_stability_own38_movers.csv")
  wr(res$subsamples,              "weight_stability_subsamples.csv")
  wr(res$key_findings,            "weight_stability_key_findings.csv")
  if (!is.null(res$smoke)) wr(res$smoke, "weight_stability_smoke_tests.csv")

  # 图（最多 2 张）
  if (!is.null(res$figures$trajectory)) {
    p <- file.path(dir_figures, "weight_stability_fig01_weight_trajectory.png")
    ggplot2::ggsave(p, res$figures$trajectory, width = 11.6, height = 9.0, dpi = 150, bg = "white")
    paths[["fig01"]] <- p
  }
  if (!is.null(res$figures$schemes)) {
    p <- file.path(dir_figures, "weight_stability_fig02_scheme_tradeoff.png")
    ggplot2::ggsave(p, res$figures$schemes, width = 14.2, height = 7.1, dpi = 150, bg = "white")
    paths[["fig02"]] <- p
  }
  if (isTRUE(verbose)) {
    .log("已导出 weight_stability 产物：", length(paths), " 个文件（tables=",
         dir_tables, "；figures=", dir_figures, "）")
  }
  invisible(paths)
}

# ---------------------------------------------------------------------
# 8. 入口（Rscript 直接运行）
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .ws_require()
  cars <- load_our_cars(verbose = TRUE)
  merged <- .ws_read_merged(verbose = TRUE)
  res <- run_weight_stability(cars, merged = merged, verbose = TRUE)
  paths <- export_weight_stability(res)
  print(res$schemes %>% dplyr::select(scheme, w_hp, w_torque, w_maxsp, w_spup, w_weight,
                                      w_max, drift_max_abs, sp_own38_vs_current,
                                      mean_abs_delta_rank_own38, c6_own38_min),
        n = 20)
  print(res$smoke, n = 20)
}
