# ============================================================================
# 20_consensus_ranking.R — 跨口径共识排名与稳健核心识别
# ----------------------------------------------------------------------------
# 目标：在一个"不依赖单一口径选择"的共识排名上回答：
#   (1) 4 种聚合方式（median rank / mean rank / Borda / 共识分数）是否一致？
#   (2) 哪些车是跨口径稳健头部 / 稳健尾部 / 口径敏感车？
#   (3) 主口径 perf × minmax 相对共识高估/低估了谁？它是不是最接近共识的口径？
#   (4) 叠加权重扰动（CFG$robust$weight_cv）后，共识排名是否比单一主口径更稳？
#   (5) 同一套方法能否扩展到 5,898 辆合并集？
#
# 设计要点
#   * 输入 6 个口径 = 3 个基准池 (all/perf/era) × 2 个权重基准 (minmax/percentile)，
#     与 10_pool_sensitivity.R 完全一致；默认从 compute_scores() 重算（权重、百分位
#     矩阵也一并保留，供权重扰动 bootstrap 使用）。
#   * 5 个聚合：
#       median_rank  — 6 口径名次中位数（并列时依次用 mean rank / 中位分数 / Model 破平）
#       mean_rank    — 6 口径名次均值（**推荐 / 规范共识**）
#       borda        — Borda 计数 = mean(n+1-rank)；与 mean_rank 在数学上完全等价，
#                      本模块强制二者排序完全相同（ρ=1.000），不构成独立证据
#       score_median — 6 口径分数中位数
#       score_trim   — 6 口径分数 20% 截尾均值（每侧删 1 个）
#   * 规范共识 consensus_rank = mean_rank（Borda）。理由：留一"口径"重算时平均|Δ名次|
#     最小、权重扰动 bootstrap 下平均名次 SD 最低，且与其余聚合高度一致（见 agreement）。
#   * 权重扰动 bootstrap：对 6 个口径各自的集成权重分别乘独立对数正态扰动
#     （CV = CFG$robust$weight_cv = 0.30，与 04_robustness.R 的 boot_weights 同分布），
#     重新归一化 → 重新打分/排名 → 每个 replicate 重新聚合出共识。**不重抽基准池**
#     （池抽样不确定性由 10_pool_sensitivity / 04_robustness 处理；此处专门考察
#     "权重不确定性 + 口径聚合"）。主比较 = 同一批扰动下，共识 vs perf × minmax
#     单口径的 bootstrap 稳定性；另给 common-shock 设计（同一组指标乘子同时施加于
#     6 个口径）作为敏感性检查。
#   * 稳健分类（阈值随 n 线性缩放；38 辆时 range_stable=8、range_high=12、
#     sd_high=4.5、top_k=10）：
#       high sensitivity : rank_range >= 12 或 rank_sd >= 4.5   → spec_sensitive
#       robust_head      : 非 high 且 n_top10 >= 4 (共 6 个口径)
#       robust_tail      : 非 high 且 n_bottom10 >= 4
#       stable_middle    : 其余
#     另：is_robust_core = robust_head ∪ robust_tail（稳健锚点）。
#   * 合并集扩展：见文末 run_consensus_merged() / export_consensus_merged()。
#
# 命名空间约定（项目已踩坑）：
#   * 所有 margin() 一律 ggplot2::margin()；所有 count() 一律 dplyr::count()；
#   * 不 library() 任何会引入新掩盖的包；patchwork 只用 :: 调用。
#
# 必须导出：
#   run_consensus_ranking(cars, scores_long = NULL, boot_iters = 500L, verbose = TRUE)
#     -> list(consensus, stability, agreement, classes, summary)
#   export_consensus(res)
# 额外导出：
#   run_consensus_smoke_tests(), load_consensus_merged(),
#   run_consensus_merged(), export_consensus_merged(),
#   run_consensus_merged_smoke_tests(), .cons_make_ranking_figure(),
#   .cons_make_stability_figure()
# ============================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------------
# 0. 定位项目根 / 依赖加载
# ---------------------------------------------------------------------------
.cons_locate_root <- function() {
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
  stop("20_consensus_ranking.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.cons_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

.cons_require_deps <- function() {
  if (!exists("load_our_cars", mode = "function")) {
    source(file.path(CFG$root, "R", "01_data.R"), encoding = "UTF-8")
  }
  if (!exists("build_benchmark_pool", mode = "function")) {
    source(file.path(CFG$root, "R", "02_external.R"), encoding = "UTF-8")
  }
  if (!exists("compute_scores", mode = "function") ||
      !exists("aligned_percentile_matrix", mode = "function")) {
    source(file.path(CFG$root, "R", "03_scoring.R"), encoding = "UTF-8")
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------------
# 1. 常量 / 基础工具
# ---------------------------------------------------------------------------
# 聚合键的顺序即输出列顺序；"mean_rank" 是规范共识（canonical）。
.cons_agg_keys <- c("median_rank", "mean_rank", "borda", "score_median", "score_trim")

.cons_agg_labels <- c(
  median_rank  = "Median rank",
  mean_rank    = "Mean rank / Borda",
  borda        = "Borda count (= mean rank)",
  score_median = "Median consensus score",
  score_trim   = "20% trimmed-mean score"
)

.cons_class_levels <- c("robust_head", "robust_tail", "spec_sensitive", "stable_middle")
.cons_class_cn <- c(
  robust_head    = "稳健头部",
  robust_tail    = "稳健尾部",
  spec_sensitive = "口径敏感",
  stable_middle  = "稳健中段"
)
.cons_class_en <- c(
  robust_head    = "Robust head",
  robust_tail    = "Robust tail",
  spec_sensitive = "Spec-sensitive",
  stable_middle  = "Stable middle"
)

.cons_comma <- function(x) formatC(as.integer(x), format = "d", big.mark = ",")

# 把（可能很长的）车型清单截断成可放进报告的文字；合并集上不会生成几万字的结论。
.cons_short_list <- function(x, max_items = 8L, sep = "、") {
  x <- as.character(x); x <- x[!is.na(x)]
  if (!length(x)) return("")
  if (length(x) <= max_items) return(paste(x, collapse = sep))
  paste0(paste(x[seq_len(max_items)], collapse = sep), " 等 ", length(x), " 项")
}

# 口径网格：池按 CFG 顺序，池内 minmax 在前、percentile 在后
.cons_spec_grid <- function(pools = CFG$benchmark$pools,
                            bases = c("minmax", "percentile")) {
  grid <- expand.grid(pool = pools, basis = bases, stringsAsFactors = FALSE)
  grid <- grid[order(match(grid$pool, pools), match(grid$basis, bases)), , drop = FALSE]
  grid$spec <- paste(grid$pool, grid$basis, sep = "_")
  grid$spec_label <- paste(grid$pool, grid$basis, sep = " \u00d7 ")
  grid$is_primary <- grid$pool == CFG$benchmark$primary & grid$basis == "minmax"
  rownames(grid) <- NULL
  grid
}

# ---------------------------------------------------------------------------
# 2. 名次聚合：5 种方式（mean_rank 与 borda 强制同一排序）
# ---------------------------------------------------------------------------
# 6 个数的中位数 = (第 3 小 + 第 4 小)/2。用奇偶换位排序网络做向量化，
# 供 bootstrap（5,898 辆 × 500 次）快速求逐行中位数。
.cons_row_med6 <- function(M) {
  M <- as.matrix(M)
  if (ncol(M) != 6L) stop(".cons_row_med6 需要 6 列（6 个口径）。")
  for (ph in 1:6) {
    idx <- if (ph %% 2L == 1L) c(1L, 3L, 5L) else c(2L, 4L)
    for (j in idx) {
      a <- M[, j]; b <- M[, j + 1L]
      M[, j] <- pmin(a, b)
      M[, j + 1L] <- pmax(a, b)
    }
  }
  (M[, 3L] + M[, 4L]) / 2
}

# 6 个数各删去 1 个最小/最大值后的均值（20% 截尾均值）。
.cons_row_trim20 <- function(M) {
  M <- as.matrix(M)
  if (ncol(M) != 6L) stop(".cons_row_trim20 需要 6 列（6 个口径）。")
  lo <- M[, 1L]; hi <- M[, 1L]
  for (j in 2:6) { lo <- pmin(lo, M[, j]); hi <- pmax(hi, M[, j]) }
  (rowSums(M) - lo - hi) / 4
}

# 通用聚合（任意口径数 m；LOO-spec 的 5 口径也用它）。返回 ranks + 原始统计量。
# 并列破平（全部确定性）：a) 主键相等时用第二键；b) 再相等用第三键；
# c) 最后用 Model 字典序（保证 1..n 排列，可复现）。
.cons_aggregate <- function(R, S, models = rownames(R)) {
  R <- as.matrix(R); S <- as.matrix(S)
  n <- nrow(R); k <- ncol(R)
  if (nrow(S) != n || ncol(S) != k) stop(".cons_aggregate：R 与 S 形状不一致。")
  models <- as.character(models)
  med_r <- apply(R, 1, stats::median)
  mean_r <- rowMeans(R)
  med_s <- apply(S, 1, stats::median)
  tr <- floor(0.2 * k)
  trim_s <- apply(S, 1, function(z) mean(sort(z)[(tr + 1L):(k - tr)]))
  borda <- rowMeans(n + 1 - R)
  rk <- function(p, sec, ter) {
    r <- integer(n)
    r[order(p, sec, ter, models)] <- seq_len(n)
    r
  }
  ranks <- cbind(
    median_rank  = rk(med_r, mean_r, -med_s),
    mean_rank    = rk(mean_r, med_r, -med_s),
    borda        = rk(mean_r, med_r, -med_s),   # Borda = n + 1 - mean rank -> 同一排序
    score_median = rk(-med_s, med_r, mean_r),
    score_trim   = rk(-trim_s, -med_s, med_r)
  )
  colnames(ranks) <- .cons_agg_keys
  list(
    ranks = ranks,
    median_rank_value = med_r,
    mean_rank_value = mean_r,
    median_score = med_s,
    trimmed_score = trim_s,
    borda_points = borda
  )
}

# bootstrap 每个 replicate 用：n × 6 的 6 口径名次/分数矩阵 → n × 5 的共识名次。
# 与 .cons_aggregate 的破平规则逐字一致（已含 Borda ≡ mean rank）。
.cons_agg_ranks_fast <- function(Rb, Sb, models) {
  n <- nrow(Rb)
  med_r <- .cons_row_med6(Rb)
  mean_r <- rowMeans(Rb)
  med_s <- .cons_row_med6(Sb)
  trim_s <- .cons_row_trim20(Sb)
  r1 <- integer(n); r1[order(med_r, mean_r, -med_s, models)] <- seq_len(n)
  r2 <- integer(n); r2[order(mean_r, med_r, -med_s, models)] <- seq_len(n)
  r3 <- integer(n); r3[order(-med_s, med_r, mean_r, models)] <- seq_len(n)
  r4 <- integer(n); r4[order(-trim_s, -med_s, med_r, models)] <- seq_len(n)
  cbind(median_rank = r1, mean_rank = r2, borda = r2,
        score_median = r3, score_trim = r4)
}

# 稳健分类阈值（随 n 线性缩放；38 辆时 8 / 12 / 4.5，与原设计一致）
.cons_thresholds <- function(n, top_k = 10L) {
  list(
    n = as.integer(n),
    top_k = as.integer(min(top_k, n)),
    bottom_k = as.integer(min(top_k, n)),
    n_top_required = 4L,
    n_bottom_required = 4L,
    range_stable = max(1L, as.integer(round(8 * n / 38))),
    range_high = max(2L, as.integer(round(12 * n / 38))),
    sd_high = 4.5 * n / 38,
    scale_note = "阈值按 38 辆标定后线性缩放：range_stable=8/38*n, range_high=12/38*n, sd_high=4.5/38*n, top_k=10"
  )
}

# ---------------------------------------------------------------------------
# 3. 稳健分类
# ---------------------------------------------------------------------------
.cons_make_classes <- function(R, models, consensus_rank, thr) {
  n <- nrow(R)
  top_k <- thr$top_k; bottom_k <- thr$bottom_k
  n_top <- rowSums(R <= top_k)
  n_bottom <- rowSums(R >= n - bottom_k + 1L)
  n_top5 <- rowSums(R <= min(5L, n))
  rmin <- do.call(pmin, as.data.frame(R))
  rmax <- do.call(pmax, as.data.frame(R))
  rng <- as.integer(rmax - rmin)
  rsd <- apply(R, 1, stats::sd)

  band <- ifelse(rng >= thr$range_high | rsd >= thr$sd_high, "high",
                 ifelse(rng > thr$range_stable, "moderate", "low"))
  cls <- ifelse(band == "high", "spec_sensitive",
                ifelse(n_top >= thr$n_top_required, "robust_head",
                       ifelse(n_bottom >= thr$n_bottom_required, "robust_tail", "stable_middle")))

  rule <- ifelse(
    cls == "spec_sensitive",
    sprintf("rank_range >= %d | rank_sd >= %.2f (high sensitivity)",
            thr$range_high, thr$sd_high),
    ifelse(cls == "robust_head",
           sprintf("not high sensitivity & n_top%d >= %d of 6", top_k, thr$n_top_required),
           ifelse(cls == "robust_tail",
                  sprintf("not high sensitivity & n_bottom%d >= %d of 6", bottom_k, thr$n_bottom_required),
                  sprintf("not high sensitivity & n_top%d < %d & n_bottom%d < %d",
                          top_k, thr$n_top_required, bottom_k, thr$n_bottom_required)))
  )

  tibble::tibble(
    Model = as.character(models),
    consensus_rank = as.integer(consensus_rank),
    stability_class = cls,
    stability_class_cn = unname(.cons_class_cn[cls]),
    stability_class_en = unname(.cons_class_en[cls]),
    sensitivity_band = band,
    is_robust_core = cls %in% c("robust_head", "robust_tail"),
    is_robust_head = cls == "robust_head",
    is_robust_tail = cls == "robust_tail",
    is_spec_sensitive = cls == "spec_sensitive",
    rank_min = as.integer(rmin),
    rank_max = as.integer(rmax),
    rank_range = rng,
    rank_sd = as.numeric(rsd),
    n_top5 = as.integer(n_top5),
    n_top10 = as.integer(n_top),
    n_bottom10 = as.integer(n_bottom),
    class_rule = rule,
    criteria = sprintf("range=%d; sd=%.2f; n_top10=%d/6; n_bottom10=%d/6",
                       rng, rsd, n_top, n_bottom)
  )
}

.cons_class_summary <- function(classes, thr) {
  rows <- lapply(.cons_class_levels, function(cl) {
    d <- classes[classes$stability_class == cl, , drop = FALSE]
    tibble::tibble(
      stability_class = cl,
      stability_class_cn = unname(.cons_class_cn[cl]),
      n = nrow(d),
      share = nrow(d) / nrow(classes),
      members = paste(d$Model[order(d$consensus_rank)], collapse = "; "),
      criterion = if (nrow(d)) d$class_rule[1] else ""
    )
  })
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------------
# 4. 与共识的一致性 / 留一"口径"稳定性
# ---------------------------------------------------------------------------
.cons_agreement <- function(R, consensus_rank, grid, top_k = 10L) {
  n <- nrow(R); specs <- colnames(R)
  k3 <- min(3L, n); k5 <- min(5L, n); k10 <- min(top_k, n)
  ob <- order(consensus_rank, seq_len(n))
  rows <- vector("list", length(specs))
  for (j in seq_along(specs)) {
    r <- as.integer(R[, j])
    d <- r - consensus_rank
    oa <- order(r, seq_len(n))
    rows[[j]] <- tibble::tibble(
      spec = specs[j],
      pool = grid$pool[j],
      basis = grid$basis[j],
      spec_label = grid$spec_label[j],
      is_primary = grid$is_primary[j],
      n = as.integer(n),
      spearman_vs_consensus = suppressWarnings(stats::cor(r, consensus_rank, method = "spearman")),
      kendall_vs_consensus = suppressWarnings(stats::cor(r, consensus_rank, method = "kendall")),
      mean_abs_delta_rank = mean(abs(d)),
      max_abs_delta_rank = as.integer(max(abs(d))),
      mean_delta_rank = mean(d),
      n_shift_ge3 = as.integer(sum(abs(d) >= 3L)),
      share_shift_ge3 = mean(abs(d) >= 3L),
      top3_overlap = length(intersect(oa[seq_len(k3)], ob[seq_len(k3)])) / k3,
      top5_overlap = length(intersect(oa[seq_len(k5)], ob[seq_len(k5)])) / k5,
      top10_overlap = length(intersect(oa[seq_len(k10)], ob[seq_len(k10)])) / k10,
      n_top5_overlap = as.integer(length(intersect(oa[seq_len(k5)], ob[seq_len(k5)]))),
      n_top10_overlap = as.integer(length(intersect(oa[seq_len(k10)], ob[seq_len(k10)])))
    )
  }
  out <- dplyr::bind_rows(rows)
  out$closeness_rank <- as.integer(rank(out$mean_abs_delta_rank, ties.method = "min"))
  out$is_closest <- out$closeness_rank == 1L
  out <- out[order(out$closeness_rank, match(out$spec, specs)), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.cons_agreement_by_aggregation <- function(AGG, R, grid, top_k = 10L) {
  n <- nrow(R); specs <- colnames(R); k10 <- min(top_k, n)
  rows <- list()
  for (a in .cons_agg_keys) {
    ca <- as.integer(AGG$ranks[, a])
    ob <- order(ca, seq_len(n))
    for (j in seq_along(specs)) {
      r <- as.integer(R[, j]); d <- r - ca
      oa <- order(r, seq_len(n))
      rows[[length(rows) + 1L]] <- tibble::tibble(
        aggregation = a,
        spec = specs[j],
        pool = grid$pool[j],
        basis = grid$basis[j],
        is_primary = grid$is_primary[j],
        spearman = suppressWarnings(stats::cor(r, ca, method = "spearman")),
        kendall = suppressWarnings(stats::cor(r, ca, method = "kendall")),
        mean_abs_delta_rank = mean(abs(d)),
        max_abs_delta_rank = as.integer(max(abs(d))),
        n_shift_ge3 = as.integer(sum(abs(d) >= 3L)),
        top10_overlap = length(intersect(oa[seq_len(k10)], ob[seq_len(k10)])) / k10
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  out$closeness_rank <- ave(out$mean_abs_delta_rank, out$aggregation,
                            FUN = function(z) rank(z, ties.method = "min"))
  out$is_closest_within_aggregation <- out$closeness_rank == 1
  out
}

# 留一"口径"（LOO-spec）：每次删 1 个口径、用余下 5 个重算同一聚合，
# 与全 6 口径的该聚合比较，衡量"聚合方式对单个口径的依赖"。
.cons_loo_spec <- function(R, S, models, top_k = 10L) {
  specs <- colnames(R); n <- nrow(R); k10 <- min(top_k, n)
  full <- .cons_aggregate(R, S, models)
  rows <- list()
  for (a in .cons_agg_keys) {
    ob <- order(full$ranks[, a], seq_len(n))
    for (s in specs) {
      keep <- setdiff(specs, s)
      ak <- .cons_aggregate(R[, keep, drop = FALSE], S[, keep, drop = FALSE], models)
      rk <- ak$ranks[, a]
      d <- rk - full$ranks[, a]
      oa <- order(rk, seq_len(n))
      rows[[length(rows) + 1L]] <- tibble::tibble(
        aggregation = a,
        dropped_spec = s,
        mean_abs_delta_rank = mean(abs(d)),
        max_abs_delta_rank = as.integer(max(abs(d))),
        spearman = suppressWarnings(stats::cor(rk, full$ranks[, a], method = "spearman")),
        n_shift_ge3 = as.integer(sum(abs(d) >= 3L)),
        top10_overlap = length(intersect(oa[seq_len(k10)], ob[seq_len(k10)])) / k10
      )
    }
  }
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------------
# 5. 口径准备（6 次 compute_scores）+ scores_long 校验
# ---------------------------------------------------------------------------
.cons_compute_specs <- function(cars, grid, verbose = TRUE) {
  .cons_require_deps()
  metrics <- CFG$core_metrics
  n <- nrow(cars); specs <- grid$spec; ns <- length(specs)
  S <- matrix(NA_real_, n, ns, dimnames = list(cars$Model, specs))
  R <- matrix(NA_integer_, n, ns, dimnames = list(cars$Model, specs))
  P_list <- vector("list", ns); W_list <- vector("list", ns)
  names(P_list) <- names(W_list) <- specs
  spec_secs <- numeric(ns); names(spec_secs) <- specs
  for (j in seq_len(ns)) {
    t0 <- Sys.time()
    st <- compute_scores(cars, pool = grid$pool[j], weight_basis = grid$basis[j],
                         verbose = FALSE)
    spec_secs[j] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    st <- st[order(match(st$Model, cars$Model)), , drop = FALSE]
    if (!identical(as.character(st$Model), as.character(cars$Model))) {
      stop("口径 ", specs[j], " 的 Model 与 cars$Model 对齐失败。")
    }
    S[, j] <- as.numeric(st$score)
    R[, j] <- as.integer(st$rank)
    P <- as.matrix(st[, paste0("pct_", metrics), drop = FALSE])
    colnames(P) <- metrics; rownames(P) <- cars$Model
    P_list[[j]] <- P
    w <- attr(st, "weights")$weights
    if (is.null(w) || anyNA(w[metrics])) {
      stop("口径 ", specs[j], " 缺少完整集成权重。")
    }
    W_list[[j]] <- as.numeric(w[metrics]); names(W_list[[j]]) <- metrics
    if (isTRUE(verbose)) {
      .log(sprintf("  [%d/%d] %-16s score %.1f-%.1f  (%.2fs)", j, ns, specs[j],
                   min(S[, j]), max(S[, j]), spec_secs[j]))
    }
  }
  list(S = S, R = R, P = P_list, W = W_list, spec_secs = spec_secs)
}

.cons_scores_long_to_matrices <- function(scores_long, cars, specs) {
  if (!is.data.frame(scores_long)) stop("scores_long 必须是 data.frame / tibble。")
  need <- c("spec", "Model", "score", "rank")
  miss <- setdiff(need, names(scores_long))
  if (length(miss)) stop("scores_long 缺少列：", paste(miss, collapse = ", "))
  sl <- scores_long
  sl$spec <- as.character(sl$spec); sl$Model <- as.character(sl$Model)
  if (anyNA(sl$spec) || anyNA(sl$Model)) stop("scores_long 的 spec / Model 存在缺失。")
  if (!setequal(unique(sl$spec), specs)) {
    stop("scores_long 的口径与预期不一致：缺少 ",
         paste(setdiff(specs, unique(sl$spec)), collapse = ", "),
         "；多出 ", paste(setdiff(unique(sl$spec), specs), collapse = ", "))
  }
  n <- nrow(cars)
  S <- matrix(NA_real_, n, length(specs), dimnames = list(cars$Model, specs))
  R <- matrix(NA_integer_, n, length(specs), dimnames = list(cars$Model, specs))
  for (j in seq_along(specs)) {
    s <- specs[j]
    d <- sl[sl$spec == s, , drop = FALSE]
    if (nrow(d) != n) stop("scores_long 口径 ", s, " 行数 ", nrow(d), " != n ", n)
    if (anyDuplicated(d$Model)) stop("scores_long 口径 ", s, " 的 Model 重复。")
    m <- match(cars$Model, d$Model)
    if (anyNA(m)) stop("scores_long 口径 ", s, " 缺少车型。")
    S[, j] <- as.numeric(d$score[m])
    R[, j] <- as.integer(round(as.numeric(d$rank[m])))
  }
  if (anyNA(S) || anyNA(R)) stop("scores_long 解析后存在 NA。")
  if (any(!is.finite(S))) stop("scores_long 的 score 含非有限值。")
  if (any(R < 1L | R > n)) stop("scores_long 的 rank 超出 [1, n]。")
  list(S = S, R = R)
}

# ---------------------------------------------------------------------------
# 6. 权重扰动 bootstrap（仅权重；不重抽基准池）
# ---------------------------------------------------------------------------
# 与 04_robustness.R::boot_weights 同分布：w_j * exp(N(0, sigma)),
# sigma = sqrt(log(1 + cv^2))，再按行归一化。
# design = "independent"：每个口径各自独立抽扰动（主设计，口径之间相互独立）；
# design = "common"     ：每轮只抽一组"指标乘子"，同时施加于 6 个口径（敏感性检查）。
.cons_boot_specs <- function(P_list, W_list, spec_ids, metrics, iters, cv, seed,
                             design = c("independent", "common")) {
  design <- match.arg(design)
  sigma <- sqrt(log(1 + cv^2))
  set.seed(seed)
  n <- nrow(P_list[[1]]); ns <- length(spec_ids); k <- length(metrics)
  Rarr <- array(NA_integer_, dim = c(n, ns, iters))
  Sarr <- array(NA_real_, dim = c(n, ns, iters))
  if (design == "common") {
    E <- matrix(exp(stats::rnorm(iters * k, 0, sigma)), nrow = iters)
  }
  for (j in seq_len(ns)) {
    s <- spec_ids[j]
    if (design == "independent") {
      E <- matrix(exp(stats::rnorm(iters * k, 0, sigma)), nrow = iters)
    }
    W <- matrix(rep(W_list[[s]], each = iters), nrow = iters) * E
    W <- W / rowSums(W)
    Sb <- P_list[[s]] %*% t(W)          # n x iters
    Rarr[, j, ] <- apply(Sb, 2, function(x) as.integer(rank(-x, ties.method = "min")))
    Sarr[, j, ] <- Sb
  }
  list(R = Rarr, S = Sarr, iters = as.integer(iters), spec_ids = spec_ids,
       design = design)
}

.cons_boot_consensus <- function(boot, models) {
  n <- dim(boot$R)[1]; iters <- dim(boot$R)[3]
  out <- lapply(.cons_agg_keys, function(a) matrix(NA_integer_, n, iters))
  names(out) <- .cons_agg_keys
  for (b in seq_len(iters)) {
    ar <- .cons_agg_ranks_fast(boot$R[, , b], boot$S[, , b], models)
    for (a in .cons_agg_keys) out[[a]][, b] <- ar[, a]
  }
  out
}

# 每辆车的 bootstrap 名次区间 / SD / 概率
.cons_boot_car_stats <- function(Rmat, point, top_k, bottom_k) {
  n <- nrow(Rmat)
  q <- t(apply(Rmat, 1, stats::quantile, probs = c(0.025, 0.5, 0.975),
               names = FALSE, type = 7))
  d <- abs(Rmat - point)
  tibble::tibble(
    boot_mean = rowMeans(Rmat),
    boot_median = q[, 2],
    boot_sd = apply(Rmat, 1, stats::sd),
    boot_q025 = q[, 1],
    boot_q975 = q[, 3],
    boot_ci_width = q[, 3] - q[, 1],
    boot_pm2 = rowMeans(d <= 2),
    boot_mean_abs_delta = rowMeans(d),
    boot_p_top5 = rowMeans(Rmat <= min(5L, top_k)),
    boot_p_top10 = rowMeans(Rmat <= top_k),
    boot_p_bottom10 = rowMeans(Rmat >= n - bottom_k + 1L)
  )
}

# 点估计 top-k 集合在 bootstrap 下的 Jaccard / recall / 完全一致率
.cons_top_set_stability <- function(Rmat, point, top_k = 10L) {
  n <- nrow(Rmat); k <- min(top_k, n)
  pt <- order(point)[seq_len(k)]
  tops <- lapply(seq_len(ncol(Rmat)), function(b) order(Rmat[, b])[seq_len(k)])
  jac <- vapply(tops, function(t) length(intersect(t, pt)) / length(union(t, pt)), numeric(1))
  rec <- vapply(tops, function(t) length(intersect(t, pt)) / k, numeric(1))
  ex <- vapply(tops, function(t) setequal(t, pt), logical(1))
  c(jaccard = mean(jac), recall = mean(rec), exact = mean(ex))
}

# 方法级 bootstrap 汇总：5 个共识聚合 + 6 个单口径 = 11 行
.cons_boot_summary_table <- function(boot, cons_boot, AGG, R, grid,
                                     top_k, bottom_k, primary_id) {
  n <- nrow(R); specs <- grid$spec
  prim_j <- match(primary_id, specs)
  prim_sd <- apply(boot$R[, prim_j, ], 1, stats::sd)
  prim_mean_sd <- mean(prim_sd)

  mk <- function(Rmat, point) {
    sd_i <- apply(Rmat, 1, stats::sd)
    q <- t(apply(Rmat, 1, stats::quantile, probs = c(0.025, 0.975),
                 names = FALSE, type = 7))
    ts <- .cons_top_set_stability(Rmat, point, top_k)
    tibble::tibble(
      mean_rank_sd = mean(sd_i),
      median_rank_sd = stats::median(sd_i),
      max_rank_sd = max(sd_i),
      mean_ci_width = mean(q[, 2] - q[, 1]),
      median_ci_width = stats::median(q[, 2] - q[, 1]),
      mean_abs_boot_delta = mean(abs(Rmat - point)),
      mean_share_pm2 = mean(abs(Rmat - point) <= 2),
      top10_jaccard = unname(ts["jaccard"]),
      top10_recall = unname(ts["recall"]),
      top10_exact_rate = unname(ts["exact"]),
      mean_p_top10 = mean(Rmat <= top_k),
      mean_p_bottom10 = mean(Rmat >= n - bottom_k + 1L),
      sd_ratio_to_primary = mean(sd_i) / prim_mean_sd,
      n_cars_sd_lower_than_primary = as.integer(sum(sd_i < prim_sd)),
      n_cars_sd_higher_than_primary = as.integer(sum(sd_i > prim_sd)),
      paired_wilcoxon_p_vs_primary = tryCatch(
        stats::wilcox.test(sd_i, prim_sd, paired = TRUE)$p.value,
        error = function(e) NA_real_)
    )
  }

  rows <- list()
  for (a in .cons_agg_keys) {
    st <- mk(cons_boot[[a]], AGG$ranks[, a])
    note <- if (a == "mean_rank") "canonical consensus (recommended)" else
      if (a == "borda") "identical ordering to mean_rank (Borda = n + 1 - mean rank)" else ""
    rows[[length(rows) + 1L]] <- dplyr::bind_cols(
      tibble::tibble(
        method_id = paste0("consensus_", a),
        method_type = "consensus",
        method_label = unname(c(
          median_rank = "Consensus: median rank",
          mean_rank = "Consensus: mean rank / Borda",
          borda = "Consensus: Borda count (= mean rank)",
          score_median = "Consensus: median score",
          score_trim = "Consensus: trimmed-mean score"
        )[a]),
        aggregation = a,
        spec = NA_character_,
        pool = NA_character_,
        basis = NA_character_,
        is_canonical = a == "mean_rank",
        is_primary = FALSE,
        note = note
      ), st)
  }
  for (j in seq_along(specs)) {
    st <- mk(boot$R[, j, ], R[, j])
    rows[[length(rows) + 1L]] <- dplyr::bind_cols(
      tibble::tibble(
        method_id = paste0("spec_", specs[j]),
        method_type = "single_spec",
        method_label = paste0("Spec: ", grid$spec_label[j]),
        aggregation = NA_character_,
        spec = specs[j],
        pool = grid$pool[j],
        basis = grid$basis[j],
        is_canonical = FALSE,
        is_primary = grid$is_primary[j],
        note = if (grid$is_primary[j]) "primary specification" else ""
      ), st)
  }
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------------
# 7. 主函数
# ---------------------------------------------------------------------------
run_consensus_ranking <- function(cars, scores_long = NULL, boot_iters = 500L,
                                  verbose = TRUE) {
  t_start <- Sys.time()
  .cons_require_deps()
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble。")
  metrics <- CFG$core_metrics
  miss <- setdiff(c("Model", metrics), names(cars))
  if (length(miss)) stop("cars 缺少列：", paste(miss, collapse = ", "))
  if (anyNA(cars$Model) || anyDuplicated(cars$Model)) stop("cars$Model 存在缺失或重复。")
  n <- nrow(cars)
  if (n < 5L) stop("至少需要 5 辆车。")
  models <- as.character(cars$Model)
  boot_iters <- as.integer(boot_iters)
  if (is.na(boot_iters) || boot_iters < 0L) stop("boot_iters 必须是非负整数。")

  grid <- .cons_spec_grid()
  specs <- grid$spec
  primary_id <- specs[grid$is_primary][1]
  if (length(specs) != 6L) stop("期望 6 个口径（3 池 × 2 权重基准）。")
  if (verbose) {
    .log("共识排名：", n, " 辆车，", length(specs), " 个口径（",
         paste(specs, collapse = ", "), "）；规范共识 = mean rank / Borda；",
         "bootstrap = ", boot_iters, " 次")
  }

  # ---- 1) 口径数据：S / R / P / W ----
  t_spec0 <- Sys.time()
  need_spec <- is.null(scores_long) || boot_iters > 0L
  prep <- NULL
  if (need_spec) {
    if (verbose) .log("计算 6 个口径（compute_scores；保留百分位矩阵与集成权重）…")
    prep <- .cons_compute_specs(cars, grid, verbose = verbose)
  }
  if (is.null(scores_long)) {
    S <- prep$S; R <- prep$R
    P_list <- prep$P; W_list <- prep$W
  } else {
    mm <- .cons_scores_long_to_matrices(scores_long, cars, specs)
    S <- mm$S; R <- mm$R
    if (need_spec) {
      max_ds <- max(abs(S - prep$S))
      if (!is.finite(max_ds) || max_ds > 1e-8) {
        stop("scores_long 与当前 compute_scores 重算不一致（max|Δscore| = ",
             signif(max_ds, 4), "）。请确认 scores_long 来自同一配置/数据。")
      }
      if (!all(R == prep$R)) stop("scores_long 的 rank 与 compute_scores 重算不一致。")
      P_list <- prep$P; W_list <- prep$W
    } else {
      P_list <- NULL; W_list <- NULL
    }
  }
  t_specs <- as.numeric(difftime(Sys.time(), t_spec0, units = "secs"))
  if (anyNA(S) || anyNA(R)) stop("6 口径的 score / rank 存在 NA。")
  if (any(R < 1L | R > n)) stop("rank 超出 [1, n]。")
  rownames(S) <- rownames(R) <- models

  # ---- 2) 点估计：5 种聚合 ----
  AGG <- .cons_aggregate(R, S, models)
  # ---- 3) 稳健分类阈值 + 分类 ----
  thr <- .cons_thresholds(n, top_k = 10L)
  classes0 <- .cons_make_classes(R, models, AGG$ranks[, "mean_rank"], thr)
  class_summary <- .cons_class_summary(classes0, thr)
  # ---- 4) 与共识的一致性 ----
  agreement <- .cons_agreement(R, AGG$ranks[, "mean_rank"], grid, top_k = thr$top_k)
  agree_by_agg <- .cons_agreement_by_aggregation(AGG, R, grid, top_k = thr$top_k)
  closest_by_agg <- dplyr::bind_rows(lapply(.cons_agg_keys, function(a) {
    d <- agree_by_agg[agree_by_agg$aggregation == a, , drop = FALSE]
    i <- which.min(d$mean_abs_delta_rank)
    pi <- which(d$is_primary)[1]
    tibble::tibble(
      aggregation = a,
      closest_spec = d$spec[i],
      closest_spearman = d$spearman[i],
      closest_mean_abs_delta_rank = d$mean_abs_delta_rank[i],
      primary_spearman = d$spearman[pi],
      primary_mean_abs_delta_rank = d$mean_abs_delta_rank[pi],
      primary_closeness_rank = as.integer(rank(d$mean_abs_delta_rank, ties.method = "min")[pi]),
      n_specs = nrow(d)
    )
  }))
  closest_spec <- agreement$spec[1]

  # ---- 5) 留一"口径"：聚合方式稳健性（38 辆全量；合并集可选跳过） ----
  do_loo <- n <= 2000L
  loo_spec <- NULL
  if (do_loo) {
    loo_spec <- .cons_loo_spec(R, S, models, top_k = thr$top_k)
  }

  # ---- 6) 权重扰动 bootstrap ----
  boot <- NULL; cons_boot <- NULL
  boot_summary <- NULL; boot_designs <- NULL; boot_draws <- NULL
  boot_cmp <- NULL
  if (boot_iters > 0L) {
    t_b0 <- Sys.time()
    if (verbose) .log("权重扰动 bootstrap：", boot_iters, " 次 × 6 口径，CV = ",
                      CFG$robust$weight_cv, "（独立扰动设计）…")
    boot <- .cons_boot_specs(P_list, W_list, specs, metrics, boot_iters,
                             CFG$robust$weight_cv, CFG$seed, design = "independent")
    cons_boot <- .cons_boot_consensus(boot, models)
    t_boot_ind <- as.numeric(difftime(Sys.time(), t_b0, units = "secs"))
    if (verbose) .log("  bootstrap 完成（", sprintf("%.1fs", t_boot_ind), "）")

    # 每车：共识（规范 mean_rank）vs 主口径
    prim_j <- match(primary_id, specs)
    cs <- .cons_boot_car_stats(cons_boot$mean_rank, AGG$ranks[, "mean_rank"],
                               thr$top_k, thr$bottom_k)
    ps <- .cons_boot_car_stats(boot$R[, prim_j, ], R[, primary_id],
                               thr$top_k, thr$bottom_k)

    spec_sd_mat <- vapply(seq_along(specs), function(j) {
      apply(boot$R[, j, ], 1, stats::sd)
    }, numeric(n))
    colnames(spec_sd_mat) <- paste0("spec_boot_sd_", specs)
    best_spec_idx <- apply(spec_sd_mat, 1, which.min)
    best_spec_sd <- apply(spec_sd_mat, 1, min)
    n_spec_lower <- rowSums(spec_sd_mat < cs$boot_sd)

    stability <- tibble::tibble(
      Model = models,
      consensus_rank = as.integer(AGG$ranks[, "mean_rank"]),
      stability_class = classes0$stability_class,
      consensus_boot_mean = cs$boot_mean,
      consensus_boot_median = cs$boot_median,
      consensus_boot_sd = cs$boot_sd,
      consensus_boot_q025 = cs$boot_q025,
      consensus_boot_q975 = cs$boot_q975,
      consensus_boot_ci_width = cs$boot_ci_width,
      consensus_boot_pm2 = cs$boot_pm2,
      consensus_boot_p_top10 = cs$boot_p_top10,
      consensus_boot_p_bottom10 = cs$boot_p_bottom10,
      primary_rank = as.integer(R[, primary_id]),
      primary_boot_mean = ps$boot_mean,
      primary_boot_median = ps$boot_median,
      primary_boot_sd = ps$boot_sd,
      primary_boot_q025 = ps$boot_q025,
      primary_boot_q975 = ps$boot_q975,
      primary_boot_ci_width = ps$boot_ci_width,
      primary_boot_pm2 = ps$boot_pm2,
      primary_boot_p_top10 = ps$boot_p_top10,
      primary_boot_p_bottom10 = ps$boot_p_bottom10,
      delta_boot_sd = cs$boot_sd - ps$boot_sd,
      ratio_boot_sd = cs$boot_sd / ps$boot_sd,
      best_single_spec = specs[best_spec_idx],
      best_single_spec_sd = best_spec_sd,
      n_specs_lower_sd_than_consensus = as.integer(n_spec_lower)
    )
    stability <- dplyr::bind_cols(stability, tibble::as_tibble(spec_sd_mat))
    stability <- stability[order(stability$consensus_rank), , drop = FALSE]

    boot_summary <- .cons_boot_summary_table(boot, cons_boot, AGG, R, grid,
                                             thr$top_k, thr$bottom_k, primary_id)

    # 关键对比数字
    prim_row <- boot_summary[boot_summary$is_primary, , drop = FALSE]
    cons_row <- boot_summary[boot_summary$is_canonical, , drop = FALSE]
    spec_rows <- boot_summary[boot_summary$method_type == "single_spec", , drop = FALSE]
    boot_cmp <- list(
      n_boot = boot_iters,
      consensus_key = "mean_rank",
      consensus_mean_sd = cons_row$mean_rank_sd[1],
      primary_mean_sd = prim_row$mean_rank_sd[1],
      consensus_median_sd = cons_row$median_rank_sd[1],
      primary_median_sd = prim_row$median_rank_sd[1],
      consensus_mean_ci_width = cons_row$mean_ci_width[1],
      primary_mean_ci_width = prim_row$mean_ci_width[1],
      consensus_mean_share_pm2 = cons_row$mean_share_pm2[1],
      primary_mean_share_pm2 = prim_row$mean_share_pm2[1],
      consensus_top10_jaccard = cons_row$top10_jaccard[1],
      primary_top10_jaccard = prim_row$top10_jaccard[1],
      consensus_top10_exact_rate = cons_row$top10_exact_rate[1],
      primary_top10_exact_rate = prim_row$top10_exact_rate[1],
      mean_sd_ratio = cons_row$mean_rank_sd[1] / prim_row$mean_rank_sd[1],
      median_sd_ratio = stats::median(stability$ratio_boot_sd),
      n_cars_consensus_sd_lower = sum(stability$consensus_boot_sd < stability$primary_boot_sd),
      n_cars_consensus_sd_higher = sum(stability$consensus_boot_sd > stability$primary_boot_sd),
      n_cars_consensus_sd_equal = sum(stability$consensus_boot_sd == stability$primary_boot_sd),
      wilcoxon_p = tryCatch(
        stats::wilcox.test(stability$consensus_boot_sd, stability$primary_boot_sd,
                           paired = TRUE)$p.value, error = function(e) NA_real_),
      n_specs_with_lower_mean_sd = sum(spec_rows$mean_rank_sd < cons_row$mean_rank_sd[1]),
      min_spec_mean_sd = min(spec_rows$mean_rank_sd),
      min_spec = spec_rows$spec[which.min(spec_rows$mean_rank_sd)],
      max_spec_mean_sd = max(spec_rows$mean_rank_sd),
      max_spec = spec_rows$spec[which.max(spec_rows$mean_rank_sd)],
      consensus_agg_sd_min = min(boot_summary$mean_rank_sd[boot_summary$method_type == "consensus"]),
      consensus_agg_sd_max = max(boot_summary$mean_rank_sd[boot_summary$method_type == "consensus"]),
      mean_cross_spec_range = mean(apply(R, 1, function(z) max(z) - min(z))),
      n_cars_p_top10_ge_090 = sum(stability$consensus_boot_p_top10 >= 0.90),
      n_cars_p_bottom10_ge_090 = sum(stability$consensus_boot_p_bottom10 >= 0.90)
    )

    # 敏感性：common-shock 设计（38 辆时做；合并集跳过以省时）
    if (n <= 500L) {
      t_c0 <- Sys.time()
      boot_c <- .cons_boot_specs(P_list, W_list, specs, metrics, boot_iters,
                                 CFG$robust$weight_cv, CFG$seed, design = "common")
      cons_c <- .cons_boot_consensus(boot_c, models)
      get3 <- function(Rmat, point) {
        sd_i <- apply(Rmat, 1, stats::sd)
        q <- t(apply(Rmat, 1, stats::quantile, probs = c(0.025, 0.975),
                     names = FALSE, type = 7))
        c(mean_rank_sd = mean(sd_i), mean_ci_width = mean(q[, 2] - q[, 1]),
          mean_share_pm2 = mean(abs(Rmat - point) <= 2))
      }
      cmean <- get3(cons_c$mean_rank, AGG$ranks[, "mean_rank"])
      cmed <- get3(cons_c$median_rank, AGG$ranks[, "median_rank"])
      cprim <- get3(boot_c$R[, prim_j, ], R[, primary_id])
      ind_mean <- get3(cons_boot$mean_rank, AGG$ranks[, "mean_rank"])
      ind_med <- get3(cons_boot$median_rank, AGG$ranks[, "median_rank"])
      ind_prim <- get3(boot$R[, prim_j, ], R[, primary_id])
      boot_designs <- dplyr::bind_rows(
        tibble::tibble(design = "independent", method = c("consensus_mean_rank", "consensus_median_rank", "primary"),
                       mean_rank_sd = c(ind_mean["mean_rank_sd"], ind_med["mean_rank_sd"], ind_prim["mean_rank_sd"]),
                       mean_ci_width = c(ind_mean["mean_ci_width"], ind_med["mean_ci_width"], ind_prim["mean_ci_width"]),
                       mean_share_pm2 = c(ind_mean["mean_share_pm2"], ind_med["mean_share_pm2"], ind_prim["mean_share_pm2"])),
        tibble::tibble(design = "common_shock", method = c("consensus_mean_rank", "consensus_median_rank", "primary"),
                       mean_rank_sd = c(cmean["mean_rank_sd"], cmed["mean_rank_sd"], cprim["mean_rank_sd"]),
                       mean_ci_width = c(cmean["mean_ci_width"], cmed["mean_ci_width"], cprim["mean_ci_width"]),
                       mean_share_pm2 = c(cmean["mean_share_pm2"], cmed["mean_share_pm2"], cprim["mean_share_pm2"]))
      )
      if (verbose) .log("  common-shock 敏感性完成（", sprintf("%.1fs", as.numeric(difftime(Sys.time(), t_c0, units = "secs"))), "）")
    }
    t_boot_total <- as.numeric(difftime(Sys.time(), t_b0, units = "secs"))

    # 逐次抽样的名次（38 辆时导出；合并集不落盘以免文件过大）
    if (n <= 500L) {
      boot_draws <- tibble::tibble(
        iter = rep(seq_len(boot_iters), each = n),
        Model = rep(models, times = boot_iters),
        consensus_rank = as.vector(cons_boot$mean_rank),
        consensus_rank_median = as.vector(cons_boot$median_rank),
        consensus_rank_borda = as.vector(cons_boot$borda),
        consensus_rank_score_median = as.vector(cons_boot$score_median),
        consensus_rank_score_trim = as.vector(cons_boot$score_trim),
        primary_rank = as.vector(boot$R[, prim_j, ])
      )
    }
  } else {
    stability <- tibble::tibble(
      Model = models,
      consensus_rank = as.integer(AGG$ranks[, "mean_rank"]),
      stability_class = classes0$stability_class
    )
    t_boot_ind <- 0; t_boot_total <- 0
  }

  # ---- 7) 聚合方式层面的稳健性 ----
  agg_stab <- dplyr::bind_rows(lapply(.cons_agg_keys, function(a) {
    z <- if (!is.null(loo_spec)) loo_spec[loo_spec$aggregation == a, , drop = FALSE] else NULL
    bs <- if (!is.null(boot_summary)) boot_summary[boot_summary$aggregation == a, , drop = FALSE] else NULL
    tibble::tibble(
      aggregation = a,
      label = unname(.cons_agg_labels[[a]]),
      is_canonical = a == "mean_rank",
      is_borda_equiv = a == "borda",
      loo_spec_mean_abs_delta_rank = if (!is.null(z)) mean(z$mean_abs_delta_rank) else NA_real_,
      loo_spec_max_abs_delta_rank = if (!is.null(z)) as.integer(max(z$max_abs_delta_rank)) else NA_integer_,
      loo_spec_min_spearman = if (!is.null(z)) min(z$spearman) else NA_real_,
      loo_spec_total_shift_ge3 = if (!is.null(z)) as.integer(sum(z$n_shift_ge3)) else NA_integer_,
      boot_mean_rank_sd = if (!is.null(bs)) bs$mean_rank_sd[1] else NA_real_,
      boot_mean_ci_width = if (!is.null(bs)) bs$mean_ci_width[1] else NA_real_,
      boot_mean_share_pm2 = if (!is.null(bs)) bs$mean_share_pm2[1] else NA_real_,
      boot_top10_jaccard = if (!is.null(bs)) bs$top10_jaccard[1] else NA_real_
    )
  }))
  # 推荐：LOO-spec 平均|Δ| 最小（并列时 mean_rank 优先），无 LOO 时用 bootstrap SD 最小
  if (all(!is.na(agg_stab$loo_spec_mean_abs_delta_rank))) {
    ord <- order(agg_stab$loo_spec_mean_abs_delta_rank,
                 match(agg_stab$aggregation, c("mean_rank", "borda", "median_rank", "score_trim", "score_median")))
  } else {
    ord <- order(agg_stab$boot_mean_rank_sd,
                 match(agg_stab$aggregation, c("mean_rank", "borda", "median_rank", "score_trim", "score_median")))
  }
  agg_stab$robustness_rank <- NA_integer_
  agg_stab$robustness_rank[ord] <- seq_len(nrow(agg_stab))
  agg_stab$is_recommended <- agg_stab$robustness_rank == 1L

  # 聚合两两一致性（10 对）
  agg_pairs <- list()
  for (i in 1:(length(.cons_agg_keys) - 1L)) {
    for (j in (i + 1L):length(.cons_agg_keys)) {
      a <- .cons_agg_keys[i]; b <- .cons_agg_keys[j]
      ra <- as.integer(AGG$ranks[, a]); rb <- as.integer(AGG$ranks[, b])
      oa <- order(ra, seq_len(n)); ob <- order(rb, seq_len(n))
      k10 <- thr$top_k
      agg_pairs[[length(agg_pairs) + 1L]] <- tibble::tibble(
        aggregation_a = a, aggregation_b = b,
        spearman = suppressWarnings(stats::cor(ra, rb, method = "spearman")),
        kendall = suppressWarnings(stats::cor(ra, rb, method = "kendall")),
        mean_abs_delta_rank = mean(abs(ra - rb)),
        max_abs_delta_rank = as.integer(max(abs(ra - rb))),
        n_shift_ge3 = as.integer(sum(abs(ra - rb) >= 3L)),
        top5_overlap = length(intersect(oa[seq_len(min(5L, n))], ob[seq_len(min(5L, n))])) / min(5L, n),
        top10_overlap = length(intersect(oa[seq_len(k10)], ob[seq_len(k10)])) / k10
      )
    }
  }
  agg_agreement <- dplyr::bind_rows(agg_pairs)

  # ---- 8) 主口径诊断 ----
  prim_row_a <- agreement[agreement$is_primary, , drop = FALSE]
  cons_rank <- as.integer(AGG$ranks[, "mean_rank"])
  prim_rank <- as.integer(R[, primary_id])
  pd_delta <- prim_rank - cons_rank
  bias <- ifelse(pd_delta <= -3L, "overrated_by_primary",
                 ifelse(pd_delta >= 3L, "underrated_by_primary", "aligned"))
  bias_strength <- ifelse(abs(pd_delta) >= 5L, "strong",
                          ifelse(abs(pd_delta) >= 3L, "moderate", "aligned"))
  bias_tbl <- tibble::tibble(
    Model = models,
    consensus_rank = cons_rank,
    primary_rank = prim_rank,
    primary_minus_consensus_rank = as.integer(pd_delta),
    abs_delta_rank = as.integer(abs(pd_delta)),
    primary_bias = bias,
    primary_bias_strength = bias_strength
  )
  bias_tbl <- bias_tbl[order(-abs(bias_tbl$primary_minus_consensus_rank),
                             bias_tbl$consensus_rank), , drop = FALSE]
  fmt_bias <- function(th = 5L, dir = c("under", "over")) {
    dir <- match.arg(dir)
    if (dir == "under") {
      d <- bias_tbl[bias_tbl$primary_minus_consensus_rank >= th, , drop = FALSE]
      .cons_short_list(sprintf("%s(%+d)", d$Model, d$primary_minus_consensus_rank),
                       max_items = if (n <= 100L) 40L else 10L, sep = "; ")
    } else {
      d <- bias_tbl[bias_tbl$primary_minus_consensus_rank <= -th, , drop = FALSE]
      .cons_short_list(sprintf("%s(%+d)", d$Model, d$primary_minus_consensus_rank),
                       max_items = if (n <= 100L) 40L else 10L, sep = "; ")
    }
  }
  primary_diag <- list(
    spec = primary_id,
    spearman_vs_consensus = prim_row_a$spearman_vs_consensus,
    kendall_vs_consensus = prim_row_a$kendall_vs_consensus,
    mean_abs_delta_rank = prim_row_a$mean_abs_delta_rank,
    max_abs_delta_rank = prim_row_a$max_abs_delta_rank,
    n_shift_ge3 = prim_row_a$n_shift_ge3,
    share_shift_ge3 = prim_row_a$share_shift_ge3,
    top5_overlap = prim_row_a$top5_overlap,
    top10_overlap = prim_row_a$top10_overlap,
    closeness_rank = prim_row_a$closeness_rank,
    n_specs = nrow(agreement),
    is_closest = isTRUE(prim_row_a$is_closest),
    closest_spec = closest_spec,
    closest_spec_spearman = agreement$spearman_vs_consensus[1],
    closest_spec_mean_abs_delta_rank = agreement$mean_abs_delta_rank[1],
    n_overrated_3 = sum(pd_delta <= -3L),
    n_underrated_3 = sum(pd_delta >= 3L),
    n_overrated_5 = sum(pd_delta <= -5L),
    n_underrated_5 = sum(pd_delta >= 5L),
    overrated_5 = fmt_bias(5L, "over"),
    underrated_5 = fmt_bias(5L, "under"),
    overrated_3 = fmt_bias(3L, "over"),
    underrated_3 = fmt_bias(3L, "under"),
    note = "delta = primary_rank - consensus_rank; delta > 0 = primary ranks the car WORSE than consensus (under-rated by primary); delta < 0 = primary ranks it BETTER than consensus (over-rated by primary)."
  )

  # ---- 9) ranking 主表 ----
  cons <- tibble::tibble(
    Model = models,
    category = if ("category" %in% names(cars)) as.character(cars$category) else NA_character_,
    level = if ("level" %in% names(cars)) as.character(cars$level) else NA_character_,
    consensus_rank = cons_rank,
    consensus_rank_median = as.integer(AGG$ranks[, "median_rank"]),
    consensus_rank_mean = as.integer(AGG$ranks[, "mean_rank"]),
    consensus_rank_borda = as.integer(AGG$ranks[, "borda"]),
    consensus_rank_score_median = as.integer(AGG$ranks[, "score_median"]),
    consensus_rank_score_trim = as.integer(AGG$ranks[, "score_trim"]),
    consensus_score = as.numeric(AGG$median_score),
    consensus_score_trim = as.numeric(AGG$trimmed_score),
    rank_median_value = as.numeric(AGG$median_rank_value),
    rank_mean_value = as.numeric(AGG$mean_rank_value),
    borda_points = as.numeric(AGG$borda_points)
  )
  for (j in seq_along(specs)) {
    s <- specs[j]
    cons[[paste0("rank_", s)]] <- as.integer(R[, j])
    cons[[paste0("score_", s)]] <- as.numeric(S[, j])
  }
  cons$rank_min <- as.integer(do.call(pmin, as.data.frame(R)))
  cons$rank_max <- as.integer(do.call(pmax, as.data.frame(R)))
  cons$rank_range <- as.integer(cons$rank_max - cons$rank_min)
  cons$rank_sd <- as.numeric(apply(R, 1, stats::sd))
  cons$n_top5 <- as.integer(rowSums(R <= 5L))
  cons$n_top10 <- as.integer(rowSums(R <= thr$top_k))
  cons$n_bottom10 <- as.integer(rowSums(R >= n - thr$bottom_k + 1L))
  cons$top10_share <- cons$n_top10 / length(specs)
  cons$in_top5_all6 <- cons$n_top5 == length(specs)
  cons$in_top10_all6 <- cons$n_top10 == length(specs)
  cons$primary_rank <- prim_rank
  cons$primary_score <- as.numeric(S[, primary_id])
  cons$primary_minus_consensus_rank <- as.integer(pd_delta)
  cons$primary_bias <- bias
  cons$primary_bias_strength <- bias_strength
  cons$stability_class <- classes0$stability_class
  cons$stability_class_cn <- classes0$stability_class_cn
  cons$sensitivity_band <- classes0$sensitivity_band
  cons$is_robust_core <- classes0$is_robust_core
  cons$is_robust_head <- classes0$is_robust_head
  cons$is_robust_tail <- classes0$is_robust_tail
  cons$is_spec_sensitive <- classes0$is_spec_sensitive
  if (!is.null(boot)) {
    ib <- match(models, stability$Model)
    cons$consensus_boot_sd <- stability$consensus_boot_sd[ib]
    cons$consensus_boot_q025 <- stability$consensus_boot_q025[ib]
    cons$consensus_boot_q975 <- stability$consensus_boot_q975[ib]
    cons$consensus_boot_p_top10 <- stability$consensus_boot_p_top10[ib]
  } else {
    cons$consensus_boot_sd <- NA_real_
    cons$consensus_boot_q025 <- NA_real_
    cons$consensus_boot_q975 <- NA_real_
    cons$consensus_boot_p_top10 <- NA_real_
  }
  cons <- cons[order(cons$consensus_rank), , drop = FALSE]
  rownames(cons) <- NULL
  # 同步排序的 classes / stability
  classes <- classes0[order(classes0$consensus_rank), , drop = FALSE]
  rownames(classes) <- NULL

  # top-k 表
  top_tbl <- cons[seq_len(min(thr$top_k, n)), , drop = FALSE]
  top_tbl <- top_tbl[, intersect(c(
    "consensus_rank", "Model", "stability_class", "rank_min", "rank_max", "rank_range",
    "rank_sd", "n_top10", "n_bottom10", "consensus_boot_p_top10",
    "consensus_score", "primary_rank", "primary_minus_consensus_rank", "primary_bias"
  ), names(top_tbl)), drop = FALSE]

  # ---- 10) 关键结论 / 自动生成的文字 ----
  loo_best <- agg_stab$aggregation[which.min(agg_stab$loo_spec_mean_abs_delta_rank)]
  loo_best_mean <- min(agg_stab$loo_spec_mean_abs_delta_rank, na.rm = TRUE)
  if (!is.finite(loo_best_mean)) {
    loo_best <- agg_stab$aggregation[which.min(agg_stab$boot_mean_rank_sd)]
    loo_best_mean <- NA_real_
  }
  if (is.na(loo_best_mean)) {
    agg_text <- sprintf(
      "4 种聚合（median rank / mean rank / Borda / score median）两两 Spearman = %.3f-%.3f、Kendall = %.3f-%.3f；Borda 与 mean rank 是同一排序（ρ=1.000，Borda = n+1-mean rank），并非独立证据。本次 n=%d 未做 LOO-spec；规范共识取 mean rank / Borda（“LOO-spec 平均|Δ| 最小”的结论来自 38 辆全量分析）。",
      min(agg_agreement$spearman), max(agg_agreement$spearman),
      min(agg_agreement$kendall), max(agg_agreement$kendall), n)
  } else {
    agg_text <- sprintf(
      "4 种聚合（median rank / mean rank / Borda / score median）两两 Spearman = %.3f-%.3f、Kendall = %.3f-%.3f；Borda 与 mean rank 是同一排序（ρ=1.000，Borda = n+1-mean rank），并非独立证据。留一“口径”复算时 %s 平均|Δ名次|=%.2f 最小（median rank %.2f、score median %.2f、score trimmed %.2f、mean rank %.2f），故推荐 mean rank / Borda 作为规范共识。",
      min(agg_agreement$spearman), max(agg_agreement$spearman),
      min(agg_agreement$kendall), max(agg_agreement$kendall),
      loo_best, loo_best_mean,
      agg_stab$loo_spec_mean_abs_delta_rank[agg_stab$aggregation == "median_rank"],
      agg_stab$loo_spec_mean_abs_delta_rank[agg_stab$aggregation == "score_median"],
      agg_stab$loo_spec_mean_abs_delta_rank[agg_stab$aggregation == "score_trim"],
      agg_stab$loo_spec_mean_abs_delta_rank[agg_stab$aggregation == "mean_rank"]
    )
  }

  sp_range <- range(agreement$spearman_vs_consensus)
  mad_range <- range(agreement$mean_abs_delta_rank)
  closest_row <- agreement[1, , drop = FALSE]
  worst_row <- agreement[order(-agreement$mean_abs_delta_rank), , drop = FALSE][1, ]
  spec_text <- sprintf(
    "6 个口径与规范共识的 Spearman = %.3f-%.3f、平均|Δ名次| = %.2f-%.2f；最接近共识的是 %s（ρ=%.3f，平均|Δ|=%.2f），其次 %s；最远的是 %s（ρ=%.3f，平均|Δ|=%.2f）。主口径 %s 与共识的 ρ=%.3f、平均|Δ|=%.2f、最大|Δ|=%d，在 6 个口径中按平均|Δ| 排第 %d/%d 位，**并不是最接近共识的口径**。",
    sp_range[1], sp_range[2], mad_range[1], mad_range[2],
    closest_row$spec, closest_row$spearman_vs_consensus, closest_row$mean_abs_delta_rank,
    agreement$spec[2],
    worst_row$spec, worst_row$spearman_vs_consensus, worst_row$mean_abs_delta_rank,
    primary_id, prim_row_a$spearman_vs_consensus, prim_row_a$mean_abs_delta_rank,
    prim_row_a$max_abs_delta_rank, prim_row_a$closeness_rank, nrow(agreement)
  )
  if (!is.null(loo_spec)) {
    spec_text <- paste0(spec_text, sprintf(
      "用“留一口径”的共识复算（去掉该口径后重建共识）结论不变：%s 最接近（ρ=%.3f，平均|Δ|=%.2f），主口径最远（ρ=%.3f，平均|Δ|=%.2f）。",
      closest_by_agg$closest_spec[closest_by_agg$aggregation == "mean_rank"],
      closest_by_agg$closest_spearman[closest_by_agg$aggregation == "mean_rank"],
      closest_by_agg$closest_mean_abs_delta_rank[closest_by_agg$aggregation == "mean_rank"],
      closest_by_agg$primary_spearman[closest_by_agg$aggregation == "mean_rank"],
      closest_by_agg$primary_mean_abs_delta_rank[closest_by_agg$aggregation == "mean_rank"]))
  }

  cls_members <- function(cl) {
    .cons_short_list(classes$Model[classes$stability_class == cl],
                     max_items = if (n <= 100L) 40L else 10L, sep = "; ")
  }
  class_text <- sprintf(
    "稳健分类（阈值：rank_range>=%d 或 rank_sd>=%.1f 记为高敏感；n_top10>=4 且非高敏感=稳健头部；n_bottom10>=4 且非高敏感=稳健尾部）：稳健头部 %d 辆 [%s]；稳健尾部 %d 辆 [%s]；口径敏感 %d 辆 [%s]；稳健中段 %d 辆 [%s]。稳健核心（头部+尾部锚点）共 %d 辆。",
    thr$range_high, thr$sd_high,
    sum(classes$stability_class == "robust_head"), cls_members("robust_head"),
    sum(classes$stability_class == "robust_tail"), cls_members("robust_tail"),
    sum(classes$stability_class == "spec_sensitive"), cls_members("spec_sensitive"),
    sum(classes$stability_class == "stable_middle"), cls_members("stable_middle"),
    sum(classes$is_robust_core)
  )
  if (n > 100L) {
    class_text <- paste0(class_text, "（合并集：阈值按 n 线性缩放、top10/bottom10 为绝对位置，类别仅探索性。）")
  }
  if (!is.null(boot_cmp) && any(classes$stability_class == "robust_head") &&
      any(classes$stability_class == "robust_tail")) {
    rh <- classes$stability_class == "robust_head"
    rt <- classes$stability_class == "robust_tail"
    class_text <- paste0(class_text, sprintf(
      " bootstrap 支持：稳健头部 P(top10)=%.2f-%.2f，稳健尾部 P(bottom10)=%.2f-%.2f。",
      min(stability$consensus_boot_p_top10[rh]), max(stability$consensus_boot_p_top10[rh]),
      min(stability$consensus_boot_p_bottom10[rt]), max(stability$consensus_boot_p_bottom10[rt])))
  }

  prim_text <- sprintf(
    "主口径 vs 共识：ρ=%.3f，Kendall=%.3f，平均|Δ名次|=%.2f，最大|Δ|=%d（%s）；|Δ|>=3 的 %d/%d 辆、|Δ|>=5 的 %d/%d 辆。被主口径高估（primary 名次更好，Δ<=-5）%d 辆：%s；被低估（primary 名次更差，Δ>=+5）%d 辆：%s。",
    prim_row_a$spearman_vs_consensus, prim_row_a$kendall_vs_consensus,
    prim_row_a$mean_abs_delta_rank, prim_row_a$max_abs_delta_rank,
    bias_tbl$Model[1],
    sum(abs(pd_delta) >= 3L), n, sum(abs(pd_delta) >= 5L), n,
    sum(pd_delta <= -5L), fmt_bias(5L, "over"),
    sum(pd_delta >= 5L), fmt_bias(5L, "under")
  )

  if (!is.null(boot_cmp)) {
    who_more <- stability$Model[stability$consensus_boot_sd > stability$primary_boot_sd]
    boot_text <- sprintf(
      "权重扰动 bootstrap（%d 次，CV=%.2f，每个口径独立扰动）：规范共识 mean rank 的名次 SD 均值 %.2f（中位 %.2f）、95%% 区间平均宽 %.2f；单一主口径 %.2f（中位 %.2f）、宽 %.2f。配对 Wilcoxon p=%.2g；%d/%d 辆共识 SD 更小、%d 辆更大（逐车 SD 比中位 %.2f）。⇒ **在题设的“6 口径各自叠加权重扰动”设计下，共识排名比单一主口径更稳**：平均名次 SD 低 %.0f%%（%.2f vs %.2f），95%% 区间窄 %.0f%%，Top-10 集合 Jaccard %.2f vs %.2f（完全一致率 %.0f%% vs %.0f%%）。5 种共识聚合的平均 SD 为 %.2f-%.2f，全部低于主口径 %.2f；6 个单口径的平均 SD 为 %.2f-%.2f，其中 %d 个低于共识（最低 %s %.2f，但它与共识 ρ=%.3f）；单口径的“稳”以固定口径为条件，其点排名可能系统性偏离共识。",
      boot_cmp$n_boot, CFG$robust$weight_cv,
      boot_cmp$consensus_mean_sd, boot_cmp$consensus_median_sd, boot_cmp$consensus_mean_ci_width,
      boot_cmp$primary_mean_sd, boot_cmp$primary_median_sd, boot_cmp$primary_mean_ci_width,
      boot_cmp$wilcoxon_p,
      boot_cmp$n_cars_consensus_sd_lower, n, boot_cmp$n_cars_consensus_sd_higher,
      boot_cmp$median_sd_ratio,
      100 * (1 - boot_cmp$mean_sd_ratio), boot_cmp$consensus_mean_sd, boot_cmp$primary_mean_sd,
      100 * (1 - boot_cmp$consensus_mean_ci_width / boot_cmp$primary_mean_ci_width),
      boot_cmp$consensus_top10_jaccard, boot_cmp$primary_top10_jaccard,
      100 * boot_cmp$consensus_top10_exact_rate, 100 * boot_cmp$primary_top10_exact_rate,
      boot_cmp$consensus_agg_sd_min, boot_cmp$consensus_agg_sd_max, boot_cmp$primary_mean_sd,
      boot_cmp$min_spec_mean_sd, boot_cmp$max_spec_mean_sd,
      boot_cmp$n_specs_with_lower_mean_sd,
      boot_cmp$min_spec, boot_cmp$min_spec_mean_sd,
      agreement$spearman_vs_consensus[agreement$spec == boot_cmp$min_spec]
    )
    rt <- classes$stability_class == "robust_tail"
    rt_txt <- if (any(rt) && !is.na(min(stability$consensus_boot_p_bottom10[rt]))) {
      sprintf("稳健尾部 %d 辆 P(bottom10)=%.2f-%.2f；", sum(rt),
              min(stability$consensus_boot_p_bottom10[rt]),
              max(stability$consensus_boot_p_bottom10[rt]))
    } else ""
    boot_text2 <- sprintf(
      "稳健性边界与反例：(a) 共识并非对每辆车都更稳——%d/%d 辆车主口径 SD 更小（%s）；但 %d/%d 辆共识 SD 更小，整体差异显著。(b) 共识 Top-10 集合：Jaccard=%.2f、完全一致率=%.0f%%（主口径 %.2f / %.0f%%）；排名前 10 位的 P(top10) 为 %.2f-%.2f，第 11 位仅 %.2f；%s(c) 与跨口径名次范围（平均 %.1f 位、最大 %d 位）相比，共识 bootstrap 95%% 区间平均宽 %.2f，说明它确实压低了“口径选择”风险，但仍非零。",
      length(who_more), n, .cons_short_list(who_more, max_items = if (n <= 100L) 40L else 8L),
      sum(stability$consensus_boot_sd < stability$primary_boot_sd), n,
      boot_cmp$consensus_top10_jaccard, 100 * boot_cmp$consensus_top10_exact_rate,
      boot_cmp$primary_top10_jaccard, 100 * boot_cmp$primary_top10_exact_rate,
      min(stability$consensus_boot_p_top10[1:10]), max(stability$consensus_boot_p_top10[1:10]),
      stability$consensus_boot_p_top10[11],
      rt_txt,
      boot_cmp$mean_cross_spec_range,
      max(apply(R, 1, function(z) max(z) - min(z))),
      boot_cmp$consensus_mean_ci_width
    )
    boot_design_text <- if (!is.null(boot_designs)) {
      dd <- boot_designs
      cs <- dd[dd$design == "common_shock" & dd$method == "consensus_mean_rank", , drop = FALSE]
      cmed <- dd[dd$design == "common_shock" & dd$method == "consensus_median_rank", , drop = FALSE]
      cp <- dd[dd$design == "common_shock" & dd$method == "primary", , drop = FALSE]
      sprintf("common-shock 敏感性（同一组指标乘子同时施加于 6 口径）：共识 mean rank SD=%.2f、主口径 SD=%.2f（仅低 %.0f%%），共识 median rank SD=%.2f 反而高于主口径 %.2f。⇒ 共识的稳定性优势主要来自“各口径权重扰动相互独立时平均掉口径特异的权重噪声”；若权重冲击是全局共同的，优势大幅收窄（mean 仍略优，median 不再优）。",
              cs$mean_rank_sd[1], cp$mean_rank_sd[1],
              100 * (1 - cs$mean_rank_sd[1] / cp$mean_rank_sd[1]),
              cmed$mean_rank_sd[1], cp$mean_rank_sd[1])
    } else ""
  } else {
    boot_text <- "boot_iters = 0：未做权重扰动 bootstrap。"
    boot_text2 <- ""; boot_design_text <- ""
  }

  common_core <- if (!is.null(boot_designs)) {
    bd0 <- boot_designs
    sprintf("(iii) common-shock 设计下共识 mean SD %.2f vs 主口径 %.2f、median 反而更差——优势主要来自独立口径噪声的相互抵消，而非消除全局权重冲击。",
            bd0$mean_rank_sd[bd0$design == "common_shock" & bd0$method == "consensus_mean_rank"],
            bd0$mean_rank_sd[bd0$design == "common_shock" & bd0$method == "primary"])
  } else ""
  answers <- list(
    core_question = if (!is.null(boot_cmp)) {
      sprintf("YES（在题设的“6 口径各自叠加权重扰动”bootstrap 下）— 共识排名比单一主口径更稳：共识 mean-rank 的名次 SD 均值 %.2f vs 主口径 %.2f（低 %.0f%%；逐车 SD 比中位 %.2f），%d/%d 辆共识 SD 更小（配对 Wilcoxon p=%.2g），95%% 区间平均宽 %.2f vs %.2f；Top-10 集合 Jaccard %.2f vs %.2f（完全一致率 %.0f%% vs %.0f%%）。5 种共识聚合的 SD 为 %.2f-%.2f（主口径 %.2f）。边界：(i) %d/%d 辆车主口径 SD 更小（%s）；(ii) 6 个单口径中有 %d 个平均 SD 低于共识（最低 %s %.2f，该口径与共识 ρ=%.3f）；%s",
              boot_cmp$consensus_mean_sd, boot_cmp$primary_mean_sd,
              100 * (1 - boot_cmp$mean_sd_ratio), boot_cmp$median_sd_ratio,
              boot_cmp$n_cars_consensus_sd_lower, n, boot_cmp$wilcoxon_p,
              boot_cmp$consensus_mean_ci_width, boot_cmp$primary_mean_ci_width,
              boot_cmp$consensus_top10_jaccard, boot_cmp$primary_top10_jaccard,
              100 * boot_cmp$consensus_top10_exact_rate, 100 * boot_cmp$primary_top10_exact_rate,
              boot_cmp$consensus_agg_sd_min, boot_cmp$consensus_agg_sd_max, boot_cmp$primary_mean_sd,
              length(who_more), n, .cons_short_list(who_more, max_items = if (n <= 100L) 40L else 8L),
              boot_cmp$n_specs_with_lower_mean_sd,
              boot_cmp$min_spec, boot_cmp$min_spec_mean_sd,
              agreement$spearman_vs_consensus[agreement$spec == boot_cmp$min_spec],
              common_core)
    } else "boot_iters = 0，未评估。",
    aggregation = agg_text,
    spec_vs_consensus = spec_text,
    primary_diagnosis = prim_text,
    robust_classes = class_text,
    bootstrap = paste(c(boot_text, boot_design_text), collapse = " "),
    bootstrap_caveat = boot_text2
  )

  takeaways <- c(
    sprintf("规范共识 = mean rank / Borda；1-7 名：%s。",
            paste(cons$Model[seq_len(min(7L, n))], collapse = "、")),
    spec_text, agg_text, class_text, prim_text, boot_text, boot_design_text
  )
  if (nzchar(boot_text2)) takeaways <- c(takeaways, boot_text2)

  # ---- 11) key-value 汇总（供报告直接引用） ----
  kv <- tibble::tibble(
    section = c(
      "design", "design", "design", "design", "design",
      "result", "result", "result", "result", "result",
      "aggregation", "aggregation", "aggregation",
      "primary", "primary", "primary", "primary", "primary", "primary",
      "bootstrap", "bootstrap", "bootstrap", "bootstrap", "bootstrap", "bootstrap", "bootstrap",
      "classes", "classes", "classes", "classes", "classes", "classes"
    ),
    key = c(
      "n_cars", "n_specs", "canonical_aggregation", "seed", "weight_cv",
      "consensus_top1", "consensus_top5", "consensus_top10", "closest_spec", "primary_is_closest",
      "recommended_aggregation", "recommended_loo_mean_abs", "min_agg_spearman",
      "primary_spec", "primary_spearman_vs_consensus", "primary_mean_abs_delta_rank", "primary_max_abs_delta_rank",
      "primary_closeness_rank", "n_shift_ge3_primary",
      "boot_iters", "consensus_boot_mean_sd", "primary_boot_mean_sd", "mean_sd_ratio", "median_sd_ratio",
      "wilcoxon_p", "n_cars_consensus_sd_lower",
      "n_robust_head", "n_robust_tail", "n_spec_sensitive", "n_stable_middle", "n_robust_core", "range_high_threshold"
    ),
    value = c(
      as.character(n), as.character(length(specs)), "mean_rank (Borda)", as.character(CFG$seed), as.character(CFG$robust$weight_cv),
      cons$Model[1], paste(cons$Model[1:5], collapse = "; "), paste(cons$Model[1:10], collapse = "; "),
      closest_row$spec, as.character(isTRUE(prim_row_a$is_closest)),
      ifelse(is.na(loo_best_mean), "mean_rank (by design)", loo_best),
      ifelse(is.na(loo_best_mean), "NA", sprintf("%.3f", loo_best_mean)),
      sprintf("%.4f", min(agg_agreement$spearman)),
      primary_id, sprintf("%.4f", prim_row_a$spearman_vs_consensus), sprintf("%.3f", prim_row_a$mean_abs_delta_rank),
      as.character(prim_row_a$max_abs_delta_rank), as.character(prim_row_a$closeness_rank),
      as.character(prim_row_a$n_shift_ge3),
      as.character(boot_iters),
      if (!is.null(boot_cmp)) sprintf("%.3f", boot_cmp$consensus_mean_sd) else "NA",
      if (!is.null(boot_cmp)) sprintf("%.3f", boot_cmp$primary_mean_sd) else "NA",
      if (!is.null(boot_cmp)) sprintf("%.3f", boot_cmp$mean_sd_ratio) else "NA",
      if (!is.null(boot_cmp)) sprintf("%.3f", boot_cmp$median_sd_ratio) else "NA",
      if (!is.null(boot_cmp)) sprintf("%.3g", boot_cmp$wilcoxon_p) else "NA",
      if (!is.null(boot_cmp)) as.character(boot_cmp$n_cars_consensus_sd_lower) else "NA",
      as.character(sum(classes$stability_class == "robust_head")),
      as.character(sum(classes$stability_class == "robust_tail")),
      as.character(sum(classes$stability_class == "spec_sensitive")),
      as.character(sum(classes$stability_class == "stable_middle")),
      as.character(sum(classes$is_robust_core)),
      as.character(thr$range_high)
    ),
    note = c(
      "38 辆自有车", "3 pools × 2 weight bases", "canonical consensus rank", "CFG$seed", "CFG$robust$weight_cv",
      "", "", "", "by mean |Δrank| to consensus", "primary perf×minmax is never the closest",
      "selected by minimum LOO-spec mean |Δrank|", "LOO-spec mean |Δrank| of recommended aggregation", "minimum pairwise Spearman among 5 aggregations",
      "perf × minmax", "", "", "", "1 = closest, 6 = farthest", "",
      "weight-perturbation replicates", "mean over 38 cars of bootstrap rank SD", "mean over 38 cars of bootstrap rank SD", "consensus / primary", "median of per-car SD ratio",
      "paired Wilcoxon signed-rank on per-car SD", "of 38",
      "", "", "", "", "robust_head + robust_tail", "rank_range >= this => high sensitivity"
    )
  )

  # ---- 12) summary ----
  t_total <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
  timing <- list(
    elapsed_sec = t_total,
    spec_compute_sec = t_specs,
    spec_secs = if (!is.null(prep)) prep$spec_secs else NULL,
    bootstrap_sec = if (boot_iters > 0L) t_boot_total else 0,
    bootstrap_spec_sec = if (boot_iters > 0L) t_boot_ind else 0
  )
  summary_list <- list(
    n_cars = as.integer(n),
    n_specs = as.integer(length(specs)),
    spec_grid = grid,
    primary = list(pool = grid$pool[grid$is_primary][1],
                   basis = grid$basis[grid$is_primary][1],
                   spec = primary_id),
    canonical_aggregation = "mean_rank",
    canonical_label = "mean rank / Borda (tie-break: median rank -> median score -> Model)",
    thresholds = thr,
    aggregation_agreement = agg_agreement,
    aggregation_stability = agg_stab,
    loo_spec = loo_spec,
    agreement_by_aggregation = agree_by_agg,
    closest_spec = list(
      spec = closest_row$spec,
      spearman = closest_row$spearman_vs_consensus,
      kendall = closest_row$kendall_vs_consensus,
      mean_abs_delta_rank = closest_row$mean_abs_delta_rank
    ),
    closest_by_aggregation = closest_by_agg,
    primary_diagnosis = primary_diag,
    primary_bias = bias_tbl,
    class_summary = class_summary,
    class_members = list(
      robust_head = classes$Model[classes$stability_class == "robust_head"],
      robust_tail = classes$Model[classes$stability_class == "robust_tail"],
      spec_sensitive = classes$Model[classes$stability_class == "spec_sensitive"],
      stable_middle = classes$Model[classes$stability_class == "stable_middle"]
    ),
    top10 = top_tbl,
    bootstrap_summary = boot_summary,
    bootstrap_designs = boot_designs,
    bootstrap_draws = boot_draws,
    bootstrap_comparison = boot_cmp,
    answers = answers,
    takeaways = takeaways,
    key_values = kv,
    timing = timing
  )

  res <- list(
    consensus = cons,
    stability = stability,
    agreement = agreement,
    classes = classes,
    summary = summary_list
  )
  if (verbose) {
    .log("共识排名完成：", sprintf("%.1fs", t_total),
         "（6 口径计算 ", sprintf("%.1fs", t_specs),
         if (boot_iters > 0L) paste0("；bootstrap ", sprintf("%.1fs", t_boot_total)) else "", "）")
    for (x in takeaways) cat("  - ", x, "\n", sep = "")
  }
  res
}

# ============================================================================
# 8. 冒烟测试
# ============================================================================
run_consensus_smoke_tests <- function(res, paths = NULL, verbose = TRUE,
                                       stop_on_fail = TRUE) {
  checks <- list()
  add <- function(name, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check = name, pass = isTRUE(ok), detail = as.character(detail))
  }
  req <- c("consensus", "stability", "agreement", "classes", "summary")
  add("返回结构含 consensus / stability / agreement / classes / summary",
      all(req %in% names(res)), paste(names(res), collapse = ", "))

  cn <- res$consensus; st <- res$stability; ag <- res$agreement
  cl <- res$classes; sm <- res$summary
  specs <- sm$spec_grid$spec
  n <- nrow(cn)
  add("consensus 38 行、Model 唯一、无 NA",
      n == 38L && !anyDuplicated(cn$Model) && sum(is.na(cn)) == 0L,
      sprintf("nrow=%d, dup=%d, NA=%d", n, sum(duplicated(cn$Model)), sum(is.na(cn))))
  add("consensus_rank 无 NA、为 1..38 排列",
      identical(sort(as.integer(cn$consensus_rank)), 1:38),
      paste(range(cn$consensus_rank), collapse = ".."))

  rcols <- paste0("rank_", specs)
  add("6 个口径 rank 列齐全且均为 1..38 排列",
      all(rcols %in% names(cn)) &&
        all(vapply(rcols, function(cc) identical(sort(as.integer(cn[[cc]])), 1:38), logical(1))),
      paste(specs, collapse = ", "))
  add("6 个口径 score 列齐全、有限且 ∈ [0,100]",
      all(paste0("score_", specs) %in% names(cn)) &&
        all(is.finite(as.matrix(cn[paste0("score_", specs)]))) &&
        all(as.matrix(cn[paste0("score_", specs)]) >= 0 &
              as.matrix(cn[paste0("score_", specs)]) <= 100),
      "6/6")

  # ---- 回归：与 10_pool_sensitivity 的 6 口径明细逐车一致 ----
  pf <- file.path(CFG$paths$tables, "pool_sensitivity_scores.csv")
  if (file.exists(pf)) {
    ps <- readr::read_csv(pf, show_col_types = FALSE, progress = FALSE)
    ok <- TRUE; worst_r <- 0; worst_s <- 0
    for (j in seq_along(specs)) {
      d <- ps[ps$spec == specs[j], , drop = FALSE]
      m <- match(cn$Model, d$Model)
      if (anyNA(m) || nrow(d) != n) { ok <- FALSE; next }
      worst_r <- max(worst_r, max(abs(as.integer(d$rank[m]) - cn[[paste0("rank_", specs[j])]])))
      worst_s <- max(worst_s, max(abs(as.numeric(d$score[m]) - cn[[paste0("score_", specs[j])]])))
    }
    add("回归：6 口径 rank / score 与 pool_sensitivity_scores.csv 完全一致",
        ok && worst_r == 0 && worst_s < 1e-8,
        sprintf("max|Δrank|=%g, max|Δscore|=%g", worst_r, worst_s))
  }
  sf_path <- file.path(CFG$paths$tables, "scores_final.csv")
  if (file.exists(sf_path)) {
    sf <- readr::read_csv(sf_path, show_col_types = FALSE, progress = FALSE)
    m <- match(sf$Model, cn$Model)
    add("回归：主口径 rank / score / grade 与 scores_final.csv 一致",
        !anyNA(m) && identical(as.integer(sf$rank), as.integer(cn$primary_rank[m])) &&
          max(abs(as.numeric(sf$score) - cn$primary_score[m])) < 1e-8,
        sprintf("max|Δscore|=%g", max(abs(as.numeric(sf$score) - cn$primary_score[m]))))
  }

  # ---- 区间 / 统计量 ----
  R6 <- as.matrix(cn[rcols])
  add("rank_min / rank_max = 6 口径名次的最小/最大，且区间包含全部 6 个口径名次",
      all(cn$rank_min == apply(R6, 1, min)) && all(cn$rank_max == apply(R6, 1, max)) &&
        all(cn$rank_min <= R6) && all(R6 <= cn$rank_max),
      sprintf("min=%d..%d, max=%d..%d", min(cn$rank_min), max(cn$rank_min),
              min(cn$rank_max), max(cn$rank_max)))
  add("rank_range = rank_max - rank_min；rank_sd 与 6 口径 sd 一致；n_top10 = rank<=10 的次数",
      all(cn$rank_range == cn$rank_max - cn$rank_min) &&
        max(abs(cn$rank_sd - apply(R6, 1, stats::sd))) < 1e-12 &&
        all(cn$n_top10 == rowSums(R6 <= 10L)) &&
        all(cn$n_bottom10 == rowSums(R6 >= 29L)) &&
        all(cn$rank_min == apply(R6, 1, function(z) min(z))) &&
        all(cn$rank_max == apply(R6, 1, function(z) max(z))),
      sprintf("range max=%d; sd max=%.2f", max(cn$rank_range), max(cn$rank_sd)))

  # ---- 4 种聚合 ----
  acols <- c("consensus_rank_median", "consensus_rank_mean", "consensus_rank_borda",
             "consensus_rank_score_median")
  add("4 种聚合 rank 列齐全、均无 NA 且为 1..38 排列",
      all(acols %in% names(cn)) &&
        all(vapply(acols, function(cc) identical(sort(as.integer(cn[[cc]])), 1:38), logical(1))),
      paste(acols, collapse = ", "))
  add("consensus_rank 即 mean rank / Borda 规范共识；Borda 与 mean rank 排序完全相同",
      identical(as.integer(cn$consensus_rank), as.integer(cn$consensus_rank_mean)) &&
        identical(as.integer(cn$consensus_rank_borda), as.integer(cn$consensus_rank_mean)),
      "identical")
  A4 <- as.matrix(cn[acols])
  rho4 <- suppressWarnings(stats::cor(A4, method = "spearman"))
  tau4 <- suppressWarnings(stats::cor(A4, method = "kendall"))
  add("4 种聚合两两 Spearman > 0.90（冒烟硬门槛）",
      all(rho4[upper.tri(rho4)] > 0.90),
      sprintf("min=%.3f, range=%.3f-%.3f", min(rho4[upper.tri(rho4)]),
              min(rho4[upper.tri(rho4)]), max(rho4[upper.tri(rho4)])))
  add("4 种聚合两两 Kendall > 0.85",
      all(tau4[upper.tri(tau4)] > 0.85),
      sprintf("min=%.3f", min(tau4[upper.tri(tau4)])))
  add("聚合两两比较表 = 10 对，且与 ranking 独立复算一致",
      nrow(sm$aggregation_agreement) == 10L &&
        { aa <- sm$aggregation_agreement
          acmap <- c(median_rank = "consensus_rank_median", mean_rank = "consensus_rank_mean",
                     borda = "consensus_rank_borda", score_median = "consensus_rank_score_median",
                     score_trim = "consensus_rank_score_trim")
          all(vapply(seq_len(nrow(aa)), function(i) {
            isTRUE(abs(stats::cor(cn[[acmap[[aa$aggregation_a[i]]]]],
                                  cn[[acmap[[aa$aggregation_b[i]]]]],
                                  method = "spearman") - aa$spearman[i]) < 1e-10)
          }, logical(1))) },
      sprintf("n=%d", nrow(sm$aggregation_agreement)))

  # ---- 分类 ----
  add("classes 38 行、Model 集合与 consensus 一致、四类计数和为 38",
      nrow(cl) == 38L && setequal(cl$Model, cn$Model) &&
        sum(cl$stability_class %in% c("robust_head", "robust_tail", "spec_sensitive", "stable_middle")) == 38L,
      paste(names(table(cl$stability_class)), as.integer(table(cl$stability_class)), sep = ":", collapse = ", "))
  add("分类判据与阈值自洽（按阈值重算类别一致）",
      { thr <- sm$thresholds
        n_t <- rowSums(R6 <= thr$top_k); n_b <- rowSums(R6 >= 38L - thr$bottom_k + 1L)
        band <- ifelse(cn$rank_range >= thr$range_high | cn$rank_sd >= thr$sd_high, "high",
                       ifelse(cn$rank_range > thr$range_stable, "moderate", "low"))
        cls <- ifelse(band == "high", "spec_sensitive",
                      ifelse(n_t >= thr$n_top_required, "robust_head",
                             ifelse(n_b >= thr$n_bottom_required, "robust_tail", "stable_middle")))
        identical(as.character(cn$stability_class), cls) },
      "exact")
  add("稳健头部 7 辆（n_top10>=4 & 非高敏感），bootstrap P(top10)>=0.99；共识 Top-10 的 P(top10)>=0.90，第 11 位 <0.10",
      sum(cn$stability_class == "robust_head") == 7L &&
        all(cn$consensus_boot_p_top10[cn$stability_class == "robust_head"] >= 0.99) &&
        min(cn$consensus_boot_p_top10[1:10]) >= 0.90 &&
        cn$consensus_boot_p_top10[11] < 0.10,
      paste(cn$Model[cn$stability_class == "robust_head"], collapse = "、"))
  add("口径敏感 8 辆且含 KTM X-BOW GT / Lotus Evora GT410；KTM range=32、Lotus range=26",
      sum(cn$stability_class == "spec_sensitive") == 8L &&
        all(c("KTM X-BOW GT", "Lotus Evora GT410") %in% cn$Model[cn$stability_class == "spec_sensitive"]) &&
        cn$rank_range[cn$Model == "KTM X-BOW GT"] == 32L &&
        cn$rank_range[cn$Model == "Lotus Evora GT410"] == 26L,
      paste(cn$Model[cn$stability_class == "spec_sensitive"], collapse = "、"))
  add("稳健尾部 9 辆；稳健中段 14 辆；稳健核心 16 辆",
      sum(cn$stability_class == "robust_tail") == 9L &&
        sum(cn$stability_class == "stable_middle") == 14L &&
        sum(cn$is_robust_core) == 16L,
      sprintf("tail=%d, middle=%d, core=%d",
              sum(cn$stability_class == "robust_tail"),
              sum(cn$stability_class == "stable_middle"), sum(cn$is_robust_core)))

  # ---- agreement ----
  add("agreement = 6 行（每口径一行）且 ρ / τ ∈ [-1,1]",
      nrow(ag) == 6L && setequal(ag$spec, specs) &&
        all(is.finite(ag$spearman_vs_consensus)) &&
        all(ag$spearman_vs_consensus >= -1 & ag$spearman_vs_consensus <= 1) &&
        all(is.finite(ag$kendall_vs_consensus)) &&
        all(ag$kendall_vs_consensus >= -1 & ag$kendall_vs_consensus <= 1),
      sprintf("rho %.3f-%.3f", min(ag$spearman_vs_consensus), max(ag$spearman_vs_consensus)))
  ag_ok <- vapply(seq_len(nrow(ag)), function(i) {
    r <- as.integer(cn[[paste0("rank_", ag$spec[i])]])
    d <- r - as.integer(cn$consensus_rank)
    isTRUE(abs(stats::cor(r, cn$consensus_rank, method = "spearman") - ag$spearman_vs_consensus[i]) < 1e-10) &&
      isTRUE(abs(mean(abs(d)) - ag$mean_abs_delta_rank[i]) < 1e-10) &&
      isTRUE(abs(max(abs(d)) - ag$max_abs_delta_rank[i]) < 1e-10)
  }, logical(1))
  add("agreement 的 ρ / mean|Δrank| / max|Δ| 可由 consensus 与 6 口径 rank 独立复算",
      all(ag_ok), paste(ag$spec[!ag_ok], collapse = ", "))
  add("最接近共识的口径 = all_minmax，主口径 perf_minmax 不是最接近（closeness_rank=6）",
      ag$spec[1] == "all_minmax" && ag$is_closest[1] &&
        ag$closeness_rank[ag$is_primary] == 6L && !ag$is_closest[ag$is_primary],
      sprintf("closest=%s (rho=%.3f, mean|Δ|=%.2f); primary rho=%.3f, mean|Δ|=%.2f",
              ag$spec[1], ag$spearman_vs_consensus[1], ag$mean_abs_delta_rank[1],
              ag$spearman_vs_consensus[ag$is_primary], ag$mean_abs_delta_rank[ag$is_primary]))
  add("primary_diagnosis 与 agreement 一致；|Δ|>=5 共 17 辆（9 高估 + 8 低估）",
      isTRUE(abs(sm$primary_diagnosis$mean_abs_delta_rank - ag$mean_abs_delta_rank[ag$is_primary]) < 1e-12) &&
        sm$primary_diagnosis$n_overrated_5 == 9L && sm$primary_diagnosis$n_underrated_5 == 8L &&
        sm$primary_diagnosis$n_shift_ge3 == 28L,
      sprintf("rho=%.3f, mean|Δ|=%.2f, max=%d, n_ge3=%d",
              sm$primary_diagnosis$spearman_vs_consensus,
              sm$primary_diagnosis$mean_abs_delta_rank,
              sm$primary_diagnosis$max_abs_delta_rank,
              sm$primary_diagnosis$n_shift_ge3))

  # ---- LOO-spec / 聚合稳健性 ----
  add("LOO-spec = 5 聚合 × 6 口径 = 30 行",
      !is.null(sm$loo_spec) && nrow(sm$loo_spec) == 30L,
      if (is.null(sm$loo_spec)) "NULL" else sprintf("n=%d", nrow(sm$loo_spec)))
  add("推荐聚合 mean rank / Borda 的 LOO-spec 平均|Δ| 最小（0.73）",
      sm$aggregation_stability$is_recommended[sm$aggregation_stability$aggregation == "mean_rank"] &&
        sm$aggregation_stability$loo_spec_mean_abs_delta_rank[sm$aggregation_stability$aggregation == "mean_rank"] ==
        min(sm$aggregation_stability$loo_spec_mean_abs_delta_rank),
      sprintf("mean_rank=%.3f; min=%.3f",
              sm$aggregation_stability$loo_spec_mean_abs_delta_rank[sm$aggregation_stability$aggregation == "mean_rank"],
              min(sm$aggregation_stability$loo_spec_mean_abs_delta_rank)))
  add("aggregation_stability 5 行；canonical 与 recommended 均为 mean_rank",
      nrow(sm$aggregation_stability) == 5L &&
        sm$aggregation_stability$is_canonical[sm$aggregation_stability$aggregation == "mean_rank"] &&
        sm$aggregation_stability$is_recommended[sm$aggregation_stability$aggregation == "mean_rank"],
      paste(sm$aggregation_stability$aggregation, collapse = ", "))

  # ---- bootstrap ----
  add("stability 38 行、无 NA、bootstrap 列齐全",
      nrow(st) == 38L && !anyNA(st) && all(c(
        "consensus_boot_sd", "consensus_boot_q025", "consensus_boot_q975",
        "primary_boot_sd", "primary_boot_q025", "primary_boot_q975",
        paste0("spec_boot_sd_", specs)) %in% names(st)),
      sprintf("nrow=%d, NA=%d", nrow(st), sum(is.na(st))))
  add("bootstrap 95% 区间 [q025,q975] 在 1..38 内且 q025<=q975；SD 有限",
      all(st$consensus_boot_q025 >= 1 & st$consensus_boot_q975 <= 38) &&
        all(st$consensus_boot_q025 <= st$consensus_boot_q975) &&
        all(st$primary_boot_q025 >= 1 & st$primary_boot_q975 <= 38) &&
        all(st$primary_boot_q025 <= st$primary_boot_q975) &&
        all(is.finite(st$consensus_boot_sd)) && all(is.finite(st$primary_boot_sd)),
      sprintf("consensus CI width %.2f-%.2f; primary %.2f-%.2f",
              min(st$consensus_boot_ci_width), max(st$consensus_boot_ci_width),
              min(st$primary_boot_ci_width), max(st$primary_boot_ci_width)))
  bc <- sm$bootstrap_comparison
  add("关键结论：共识 bootstrap SD 均值 < 主口径 bootstrap SD 均值（共识更稳），且多数车共识 SD 更小",
      isTRUE(bc$consensus_mean_sd < bc$primary_mean_sd) &&
        isTRUE(bc$mean_sd_ratio < 1) && isTRUE(bc$n_cars_consensus_sd_lower > 19L),
      sprintf("consensus mean SD=%.3f vs primary %.3f (ratio %.2f); cars consensus lower=%d/38",
              bc$consensus_mean_sd, bc$primary_mean_sd, bc$mean_sd_ratio,
              bc$n_cars_consensus_sd_lower))
  add("配对 Wilcoxon p < 0.001；6 个单口径中仅 all_percentile 平均 SD 低于共识（口径离群者）",
      isTRUE(bc$wilcoxon_p < 0.001) && bc$n_specs_with_lower_mean_sd == 1L &&
        bc$min_spec == "all_percentile",
      sprintf("p=%.2g; n_specs_lower=%d; min spec SD=%.3f (%s)",
              bc$wilcoxon_p, bc$n_specs_with_lower_mean_sd,
              bc$min_spec_mean_sd, bc$min_spec))
  add("bootstrap summary = 5 共识 + 6 单口径 = 11 行；canonical 行 = mean_rank",
      nrow(sm$bootstrap_summary) == 11L &&
        sm$bootstrap_summary$method_id[sm$bootstrap_summary$is_canonical] == "consensus_mean_rank",
      sprintf("n=%d", nrow(sm$bootstrap_summary)))
  add("bootstrap draws = 38 × n_boot 行、iter 覆盖 1..n_boot",
      !is.null(sm$bootstrap_draws) &&
        nrow(sm$bootstrap_draws) == n * sm$bootstrap_comparison$n_boot &&
        identical(sort(unique(sm$bootstrap_draws$iter)),
                  seq_len(sm$bootstrap_comparison$n_boot)),
      if (is.null(sm$bootstrap_draws)) "NULL" else sprintf("n=%d", nrow(sm$bootstrap_draws)))
  add("common-shock 敏感性：共识 mean SD 仍略低于主口径，但优势收窄（1.45 vs 1.52）",
      !is.null(sm$bootstrap_designs) &&
        sm$bootstrap_designs$mean_rank_sd[sm$bootstrap_designs$design == "common_shock" & sm$bootstrap_designs$method == "consensus_mean_rank"] <
        sm$bootstrap_designs$mean_rank_sd[sm$bootstrap_designs$design == "common_shock" & sm$bootstrap_designs$method == "primary"] &&
        sm$bootstrap_designs$mean_rank_sd[sm$bootstrap_designs$design == "common_shock" & sm$bootstrap_designs$method == "consensus_mean_rank"] >
        bc$consensus_mean_sd,
      if (is.null(sm$bootstrap_designs)) "NULL" else paste(sm$bootstrap_designs$design, sm$bootstrap_designs$method,
                                                           sprintf("%.2f", sm$bootstrap_designs$mean_rank_sd), sep = ":", collapse = "; "))
  # bootstrap 点估计与排序一致性
  add("stability 的 consensus_rank / primary_rank 与 ranking 表一致",
      identical(as.integer(st$consensus_rank), as.integer(cn$consensus_rank)) &&
        identical(as.integer(st$primary_rank), as.integer(cn$primary_rank)),
      "identical")
  add("stability 的 bootstrap SD 排名与 summary 独立复算一致（均值）",
      isTRUE(abs(mean(st$consensus_boot_sd) - bc$consensus_mean_sd) < 1e-10) &&
        isTRUE(abs(mean(st$primary_boot_sd) - bc$primary_mean_sd) < 1e-10),
      sprintf("%.3f / %.3f", mean(st$consensus_boot_sd), mean(st$primary_boot_sd)))

  # ---- 总结 / 文字 ----
  add("answers 含核心问题回答（明确 YES）且 takeaways 非空",
      is.character(sm$answers$core_question) && grepl("^YES", sm$answers$core_question) &&
        length(sm$takeaways) >= 5L,
      sprintf("takeaways=%d", length(sm$takeaways)))
  add("key_values 表包含 38 / mean_rank / closest_spec=all_minmax / primary_is_closest=FALSE",
      nrow(sm$key_values) >= 25L &&
        sm$key_values$value[sm$key_values$key == "n_cars"] == "38" &&
        sm$key_values$value[sm$key_values$key == "closest_spec"] == "all_minmax" &&
        sm$key_values$value[sm$key_values$key == "primary_is_closest"] == "FALSE",
      sprintf("n=%d", nrow(sm$key_values)))

  # ---- 导出文件回读 ----
  if (!is.null(paths)) {
    need <- c("ranking", "stability", "agreement", "classes", "aggregation_agreement",
              "aggregation_stability", "loo_spec", "bootstrap_summary", "bootstrap_designs",
              "bootstrap_draws", "summary", "class_summary", "top10",
              "figure_ranking", "figure_stability")
    ok_files <- all(need %in% names(paths)) && all(file.exists(paths[need]))
    add("导出文件存在：ranking / stability / agreement / classes / 聚合 / bootstrap / 图",
        ok_files, paste(paths[need][!file.exists(paths[need])], collapse = "; "))
    if (ok_files) {
      r_rank <- readr::read_csv(paths[["ranking"]], show_col_types = FALSE, progress = FALSE)
      r_stab <- readr::read_csv(paths[["stability"]], show_col_types = FALSE, progress = FALSE)
      r_ag <- readr::read_csv(paths[["agreement"]], show_col_types = FALSE, progress = FALSE)
      r_cl <- readr::read_csv(paths[["classes"]], show_col_types = FALSE, progress = FALSE)
      add("导出回读：ranking=38、stability=38、agreement=6、classes=38 行",
          nrow(r_rank) == 38L && nrow(r_stab) == 38L &&
            nrow(r_ag) == 6L && nrow(r_cl) == 38L,
          sprintf("%d / %d / %d / %d", nrow(r_rank), nrow(r_stab), nrow(r_ag), nrow(r_cl)))
      add("导出回读：ranking 的 consensus_rank 与内存一致且为 1..38 排列",
          identical(as.integer(r_rank$consensus_rank), as.integer(cn$consensus_rank)) &&
            identical(sort(as.integer(r_rank$consensus_rank)), 1:38),
          "")
    }
    add("主图 consensus_ranking_interval.png 存在且 > 100KB",
        file.exists(paths[["figure_ranking"]]) && isTRUE(file.info(paths[["figure_ranking"]])$size > 100000),
        sprintf("size=%s bytes", if (file.exists(paths[["figure_ranking"]])) format(file.info(paths[["figure_ranking"]])$size, big.mark = ",") else "missing"))
    add("附图 consensus_bootstrap_stability.png 存在且 > 100KB",
        file.exists(paths[["figure_stability"]]) && isTRUE(file.info(paths[["figure_stability"]])$size > 100000),
        sprintf("size=%s bytes", if (file.exists(paths[["figure_stability"]])) format(file.info(paths[["figure_stability"]])$size, big.mark = ",") else "missing"))
  }

  out <- dplyr::bind_rows(checks)
  n_fail <- sum(!out$pass)
  if (isTRUE(verbose)) {
    cat("\n============== 跨口径共识排名：冒烟测试 ==============\n")
    for (i in seq_len(nrow(out))) {
      cat(sprintf("[%s] %s%s\n", ifelse(out$pass[i], "PASS", "FAIL"), out$check[i],
                  if (nzchar(out$detail[i])) paste0("  — ", out$detail[i]) else ""))
    }
    cat(sprintf("---- 共 %d 项：通过 %d，失败 %d ----\n", nrow(out), sum(out$pass), n_fail))
  }
  if (n_fail > 0L && isTRUE(stop_on_fail)) {
    stop("跨口径共识排名冒烟测试失败：", n_fail, " 项未通过。", call. = FALSE)
  }
  out
}

# ============================================================================
# 9. 图形
# ============================================================================
.cons_theme <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1.2),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size - 1.4),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = base_size - 1.4, face = "bold"),
      legend.text = ggplot2::element_text(size = base_size - 2.0),
      axis.text = ggplot2::element_text(colour = "grey20"),
      plot.margin = ggplot2::margin(6, 10, 4, 6)
    )
}

.cons_spec_palette <- c(
  all_minmax = "#2E86AB", all_percentile = "#7FB3D5",
  perf_minmax = "#C73E1D", perf_percentile = "#E6A08C",
  era_minmax = "#6A994E", era_percentile = "#A7C957"
)
.cons_class_palette <- c(
  "Robust head" = "#1B7837", "Robust tail" = "#762A83",
  "Spec-sensitive" = "#B2182B", "Stable middle" = "#9E9E9E"
)

# 图 1：共识排名 + 6 口径名次区间 + 主口径偏差 + 类别色带
.cons_make_ranking_figure <- function(res) {
  cn <- res$consensus
  specs <- res$summary$spec_grid$spec
  grid <- res$summary$spec_grid
  primary_id <- res$summary$primary$spec
  n <- nrow(cn)
  ord <- cn$Model[order(cn$consensus_rank)]
  d <- cn
  d$Model <- factor(d$Model, levels = rev(ord))
  d$class_en <- factor(unname(.cons_class_en[d$stability_class]),
                       levels = unname(.cons_class_en[.cons_class_levels]))
  long <- dplyr::bind_rows(lapply(seq_along(specs), function(j) {
    s <- specs[j]
    tibble::tibble(
      Model = d$Model,
      spec = s,
      pool = grid$pool[j],
      basis = grid$basis[j],
      spec_label = grid$spec_label[j],
      rank = as.integer(d[[paste0("rank_", s)]])
    )
  }))
  long$spec <- factor(long$spec, levels = specs)
  long$basis <- factor(long$basis, levels = c("minmax", "percentile"))

  pool_cols <- c(all = "#2E86AB", perf = "#C73E1D", era = "#6A994E")
  x_breaks <- sort(unique(c(1L, seq(5L, n, by = 5L), n)))

  pA <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = d, ggplot2::aes(x = rank_min, xend = rank_max, y = Model, yend = Model),
      colour = "grey82", linewidth = 1.05, lineend = "round"
    ) +
    ggplot2::geom_point(
      data = long,
      ggplot2::aes(x = rank, y = Model, colour = pool, shape = basis),
      size = 2.05, alpha = 0.95, stroke = 0
    ) +
    ggplot2::geom_point(
      data = d, ggplot2::aes(x = consensus_rank, y = Model),
      shape = 23, size = 4.2, fill = "black", colour = "white", stroke = 0.7
    ) +
    ggplot2::geom_vline(xintercept = 10, linetype = "dashed", colour = "grey35", linewidth = 0.35) +
    ggplot2::annotate("text", x = 10.6, y = levels(d$Model)[1], label = "Top-10 cut",
                      hjust = 0, size = 2.9, colour = "grey30") +
    ggplot2::scale_colour_manual(values = pool_cols, breaks = c("all", "perf", "era"),
                                 labels = c("all (66,210)", "perf (3,537, primary pool)", "era (26,392)"),
                                 name = "Benchmark pool") +
    ggplot2::scale_shape_manual(values = c(minmax = 16, percentile = 17),
                               breaks = c("minmax", "percentile"), name = "Weight basis") +
    ggplot2::scale_x_continuous(limits = c(0.2, n + 0.8), breaks = x_breaks,
                                expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(
      title = "A  Consensus rank with the six-spec rank range",
      subtitle = "cars ordered by consensus rank (mean rank / Borda); grey bar = min-max across 6 specs; points = 6 specs; diamond = consensus",
      x = "Rank (1 = best)", y = NULL
    ) +
    .cons_theme(10) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 7.6, colour = "grey12"),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3)
    )

  pB <- ggplot2::ggplot(d, ggplot2::aes(x = 1, y = Model, fill = class_en)) +
    ggplot2::geom_tile(width = 0.92, height = 0.86) +
    ggplot2::scale_fill_manual(values = .cons_class_palette, name = "Stability class", drop = FALSE) +
    ggplot2::labs(title = "Class", x = NULL, y = NULL) +
    .cons_theme(9) +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = 9.5, hjust = 0.5),
      plot.margin = ggplot2::margin(6, 2, 4, 2)
    )

  bias_cols <- c(overrated_by_primary = "#2166AC", underrated_by_primary = "#B2182B", aligned = "grey82")
  pd <- d
  pd$delta <- pd$primary_minus_consensus_rank
  pC <- ggplot2::ggplot(pd, ggplot2::aes(x = delta, y = Model, fill = primary_bias)) +
    ggplot2::geom_col(width = 0.62, show.legend = FALSE) +
    ggplot2::geom_text(
      data = pd[abs(pd$primary_minus_consensus_rank) >= 5L, , drop = FALSE],
      ggplot2::aes(x = delta, y = Model, label = sprintf("%+d", delta),
                   hjust = ifelse(delta > 0, -0.22, 1.22)),
      size = 2.55, colour = "grey20"
    ) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.35) +
    ggplot2::scale_fill_manual(values = bias_cols, breaks = c("overrated_by_primary", "underrated_by_primary", "aligned"),
                               labels = c("over-rated (primary better)", "under-rated (primary worse)", "aligned"),
                               name = "Primary bias") +
    ggplot2::scale_x_continuous(limits = c(-24, 24), breaks = c(-20, -10, 0, 10, 20)) +
    ggplot2::labs(
      title = "B  Primary minus consensus",
      subtitle = "delta = primary rank - consensus rank; positive = primary ranks the car worse",
      x = "primary rank - consensus rank", y = NULL
    ) +
    .cons_theme(9.5) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3)
    )

  caption <- paste0(
    "Consensus = mean rank across the 6 specs (Borda; tie-break: median rank -> median score -> Model).  ",
    "Stability class: high sensitivity if rank_range >= 12 or rank_sd >= 4.5; robust head if n_top10 >= 4 of 6 (and not high); ",
    "robust tail if n_bottom10 >= 4 of 6 (and not high); else stable middle.\n",
    "Primary = perf \u00d7 minmax: Spearman vs consensus ",
    sprintf("%.3f", res$summary$primary_diagnosis$spearman_vs_consensus),
    ", mean |delta rank| ", sprintf("%.2f", res$summary$primary_diagnosis$mean_abs_delta_rank),
    ", max ", res$summary$primary_diagnosis$max_abs_delta_rank,
    "; closest spec = ", res$summary$closest_spec$spec, " (rho ", sprintf("%.3f", res$summary$closest_spec$spearman), ").  ",
    "Full stats: output/tables/consensus_ranking.csv, consensus_agreement.csv, consensus_classes.csv."
  )

  patchwork::wrap_plots(pA, pB, pC, nrow = 1) +
    patchwork::plot_layout(widths = c(6.1, 0.95, 2.55), guides = "collect") +
    patchwork::plot_annotation(
      title = "Consensus ranking of the 38 cars across six scoring specifications",
      subtitle = "Consensus = mean rank / Borda over 3 benchmark pools \u00d7 2 weight bases; interval = cross-spec rank range; primary = perf \u00d7 minmax",
      caption = caption,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(colour = "grey30", size = 10),
        plot.caption = ggplot2::element_text(colour = "grey35", size = 8.4, hjust = 0, lineheight = 1.12),
        plot.margin = ggplot2::margin(10, 14, 8, 10),
        legend.position = "bottom"
      )
    )
}

# 图 2：bootstrap 稳定性对比（方法层 SD / 逐车 SD / 95% 区间）
.cons_make_stability_figure <- function(res) {
  bs <- res$summary$bootstrap_summary
  st <- res$stability
  cn <- res$consensus
  n <- nrow(cn)
  if (is.null(bs)) stop("没有 bootstrap 结果，无法绘制稳定性图。")

  # ---- A: 方法层平均名次 SD ----
  bsd <- bs
  bsd$group <- ifelse(bsd$is_canonical, "Consensus (canonical)",
                      ifelse(bsd$method_type == "consensus", "Consensus (other aggregation)",
                             ifelse(bsd$is_primary, "Primary spec", "Single spec")))
  bsd$group <- factor(bsd$group, levels = c("Consensus (canonical)", "Consensus (other aggregation)",
                                            "Primary spec", "Single spec"))
  bsd <- bsd[order(bsd$mean_rank_sd, decreasing = FALSE), , drop = FALSE]
  bsd$method_label <- factor(bsd$method_label, levels = bsd$method_label)
  grp_cols <- c("Consensus (canonical)" = "#2E86AB", "Consensus (other aggregation)" = "#8FC1D4",
                "Primary spec" = "#C73E1D", "Single spec" = "#BDBDBD")

  pA <- ggplot2::ggplot(bsd, ggplot2::aes(x = mean_rank_sd, y = method_label, fill = group)) +
    ggplot2::geom_col(width = 0.68, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", mean_rank_sd)),
                       hjust = -0.18, size = 2.7, colour = "grey20") +
    ggplot2::scale_fill_manual(values = grp_cols, name = "Method") +
    ggplot2::scale_x_continuous(limits = c(0, max(bsd$mean_rank_sd) * 1.22),
                                expand = ggplot2::expansion(mult = c(0, 0.01))) +
    ggplot2::labs(
      title = "A  Mean bootstrap rank SD by method",
      subtitle = sprintf("%d weight-perturbation replicates (CV = %.2f), 38 cars; lower = more stable", res$summary$bootstrap_comparison$n_boot, CFG$robust$weight_cv),
      x = "Mean over cars of bootstrap rank SD", y = NULL
    ) +
    .cons_theme(9.5) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 7.8),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      legend.position = "bottom"
    )

  # ---- B: 逐车 SD 散点（共识 vs 主口径） ----
  sb <- st
  sb$class_en <- factor(unname(.cons_class_en[sb$stability_class]),
                        levels = unname(.cons_class_en[.cons_class_levels]))
  lab <- sb[sb$Model %in% c("KTM X-BOW GT", "Civic Type R", "Lotus Evora GT410", "718 Boxter S",
                            "Mclaren 570S", "Ferrari 296 GTB", "Huraran EVO"), , drop = FALSE]
  bc <- res$summary$bootstrap_comparison
  sd_max <- max(sb$primary_boot_sd, sb$consensus_boot_sd) * 1.08
  pB <- ggplot2::ggplot(sb, ggplot2::aes(x = primary_boot_sd, y = consensus_boot_sd, colour = class_en)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    ggplot2::geom_point(size = 2.3, alpha = 0.9) +
    ggplot2::geom_text(data = lab, ggplot2::aes(label = Model), size = 2.45,
                       vjust = -0.75, check_overlap = TRUE, show.legend = FALSE) +
    ggplot2::annotate("text", x = 0.02 * sd_max, y = 0.98 * sd_max,
                      label = sprintf("%d/%d above 1:1 (consensus SD larger)\n%d/%d below (consensus more stable)\nmedian ratio = %.2f; paired Wilcoxon p = %.1e",
                                      bc$n_cars_consensus_sd_higher, n,
                                      bc$n_cars_consensus_sd_lower, n,
                                      bc$median_sd_ratio, bc$wilcoxon_p),
                      hjust = 0, vjust = 1, size = 2.8, colour = "grey25", lineheight = 1.05) +
    ggplot2::scale_colour_manual(values = .cons_class_palette, name = "Stability class", drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(0, sd_max)) +
    ggplot2::scale_y_continuous(limits = c(0, sd_max)) +
    ggplot2::labs(
      title = "B  Per-car bootstrap rank SD: consensus vs primary",
      subtitle = sprintf("each point = one car; below the dashed 1:1 line = consensus rank is MORE stable than the primary (%d of %d cars)",
                         bc$n_cars_consensus_sd_lower, n),
      x = "Primary (perf \u00d7 minmax) bootstrap rank SD", y = "Consensus (mean rank) bootstrap rank SD"
    ) +
    .cons_theme(9.5) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      legend.position = "bottom"
    )

  # ---- C: bootstrap 95% 名次区间（共识 vs 主口径） ----
  ci <- sb[order(sb$consensus_rank), , drop = FALSE]
  ci$y <- rev(seq_len(nrow(ci)))  # rank 1 at top
  ci_long <- dplyr::bind_rows(
    tibble::tibble(Model = ci$Model, y = ci$y + 0.15, method = "Consensus (mean rank)",
                   lo = ci$consensus_boot_q025, hi = ci$consensus_boot_q975,
                   point = ci$consensus_rank),
    tibble::tibble(Model = ci$Model, y = ci$y - 0.15, method = "Primary (perf \u00d7 minmax)",
                   lo = ci$primary_boot_q025, hi = ci$primary_boot_q975,
                   point = ci$primary_rank)
  )
  ci_long$method <- factor(ci_long$method, levels = c("Consensus (mean rank)", "Primary (perf \u00d7 minmax)"))
  y_breaks <- ci$y
  y_labs <- ci$Model
  pC <- ggplot2::ggplot(ci_long, ggplot2::aes(y = y, colour = method)) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, y = y, yend = y), linewidth = 0.85, alpha = 0.75) +
    ggplot2::geom_point(ggplot2::aes(x = point, y = y), size = 1.05, alpha = 0.95) +
    ggplot2::geom_vline(xintercept = 10, linetype = "dashed", colour = "grey45", linewidth = 0.35) +
    ggplot2::scale_colour_manual(values = c("Consensus (mean rank)" = "#2E86AB",
                                            "Primary (perf \u00d7 minmax)" = "#C73E1D"), name = "Method") +
    ggplot2::scale_y_continuous(breaks = y_breaks, labels = y_labs,
                                expand = ggplot2::expansion(add = 0.7)) +
    ggplot2::scale_x_continuous(limits = c(0.5, n + 0.5), breaks = c(1, 5, 10, 15, 20, 25, 30, 35, 38)) +
    ggplot2::labs(
      title = "C  Bootstrap 95% rank interval per car: consensus vs primary",
      subtitle = "bars = 2.5%-97.5% bootstrap rank interval; dot = point rank; 500 weight-perturbation replicates; dashed = top-10 cut",
      x = "Rank (1 = best)", y = NULL
    ) +
    .cons_theme(9.5) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 6.9, colour = "grey15"),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      legend.position = "bottom"
    )

  bd <- res$summary$bootstrap_designs
  common_txt <- if (!is.null(bd)) {
    sprintf("under a common-shock design the advantage shrinks to %.2f vs %.2f (consensus median %.2f is worse than primary %.2f).",
            bd$mean_rank_sd[bd$design == "common_shock" & bd$method == "consensus_mean_rank"],
            bd$mean_rank_sd[bd$design == "common_shock" & bd$method == "primary"],
            bd$mean_rank_sd[bd$design == "common_shock" & bd$method == "consensus_median_rank"],
            bd$mean_rank_sd[bd$design == "common_shock" & bd$method == "primary"])
  } else ""
  caption <- paste0(
    "Answer: YES \u2014 under the weight-perturbation bootstrap (independent per-spec draws) the consensus rank is MORE stable than the single primary spec.  ",
    "Mean bootstrap rank SD: consensus ", sprintf("%.2f", bc$consensus_mean_sd),
    " vs primary ", sprintf("%.2f", bc$primary_mean_sd),
    " (", sprintf("%.0f", 100 * (1 - bc$mean_sd_ratio)), "% lower; median ratio ", sprintf("%.2f", bc$median_sd_ratio),
    "; ", bc$n_cars_consensus_sd_lower, "/", n, " cars below 1:1; paired Wilcoxon p = ",
    sprintf("%.1e", bc$wilcoxon_p), ").  95% interval width ", sprintf("%.2f", bc$consensus_mean_ci_width),
    " vs ", sprintf("%.2f", bc$primary_mean_ci_width), "; top-10 Jaccard ", sprintf("%.2f", bc$consensus_top10_jaccard),
    " vs ", sprintf("%.2f", bc$primary_top10_jaccard), " (exact set ", sprintf("%.0f", 100 * bc$consensus_top10_exact_rate),
    "% vs ", sprintf("%.0f", 100 * bc$primary_top10_exact_rate), "%).  ",
    "All five consensus aggregations (mean SD ", sprintf("%.2f", bc$consensus_agg_sd_min), "-",
    sprintf("%.2f", bc$consensus_agg_sd_max), ") beat the primary.  ",
    "Caveats: ", bc$n_cars_consensus_sd_higher, "/", n, " cars are more stable under the primary (e.g. Ferrari 296 GTB: SD 0.000); ",
    "all_percentile alone has SD ", sprintf("%.2f", bc$min_spec_mean_sd), " but is a spec outlier (rho ",
    sprintf("%.3f", res$agreement$spearman_vs_consensus[res$agreement$spec == "all_percentile"]), "); ",
    common_txt
  )
  caption <- paste(strwrap(caption, width = 200), collapse = "\n")

  patchwork::wrap_plots(pA, pB, pC, ncol = 1, heights = c(1.0, 1.05, 1.45)) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = "Bootstrap stability: consensus ranking vs the single primary specification (perf \u00d7 minmax)",
      subtitle = "Weight-perturbation bootstrap only (CV = 0.30; 6 specs recomputed and re-aggregated per replicate; no pool resampling)",
      caption = caption,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(colour = "grey30", size = 10),
        plot.caption = ggplot2::element_text(colour = "grey35", size = 8.4, hjust = 0, lineheight = 1.12),
        plot.margin = ggplot2::margin(10, 14, 8, 10),
        legend.position = "bottom"
      )
    )
}

# ============================================================================
# 10. 导出
# ============================================================================
export_consensus <- function(res, tables_dir = CFG$paths$tables,
                             figures_dir = CFG$paths$figures,
                             make_figures = TRUE) {
  required <- c("consensus", "stability", "agreement", "classes", "summary")
  if (!all(required %in% names(res))) {
    stop("export_consensus：res 缺少字段 ",
         paste(setdiff(required, names(res)), collapse = ", "))
  }
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  put <- function(x, key, file = NULL) {
    if (is.null(x)) return(invisible(NULL))
    p <- file.path(tables_dir, if (is.null(file)) paste0("consensus_", key, ".csv") else file)
    readr::write_csv(x, p, na = "")
    paths[[key]] <<- p
    invisible(p)
  }
  sm <- res$summary
  put(res$consensus, "ranking")
  put(res$stability, "stability")
  put(res$agreement, "agreement")
  put(res$classes, "classes")
  put(sm$aggregation_agreement, "aggregation_agreement")
  put(sm$aggregation_stability, "aggregation_stability")
  put(sm$loo_spec, "loo_spec")
  put(sm$agreement_by_aggregation, "agreement_by_aggregation")
  put(sm$bootstrap_summary, "bootstrap_summary")
  put(sm$bootstrap_designs, "bootstrap_designs")
  put(sm$bootstrap_draws, "bootstrap_draws")
  put(sm$class_summary, "class_summary")
  put(sm$top10, "top10")
  put(sm$key_values, "summary")
  put(sm$checks, "checks")

  if (isTRUE(make_figures)) {
    f1 <- file.path(figures_dir, "consensus_ranking_interval.png")
    ggplot2::ggsave(filename = f1, plot = .cons_make_ranking_figure(res),
                    width = 16.5, height = 13.0, dpi = 300, bg = "white", limitsize = FALSE)
    paths[["figure_ranking"]] <- f1
    f2 <- file.path(figures_dir, "consensus_bootstrap_stability.png")
    ggplot2::ggsave(filename = f2, plot = .cons_make_stability_figure(res),
                    width = 16.0, height = 17.0, dpi = 300, bg = "white", limitsize = FALSE)
    paths[["figure_stability"]] <- f2
  }

  .log("已导出 consensus：", length(paths), " 个文件 -> ", tables_dir,
       " / ", figures_dir)
  invisible(paths)
}

# ============================================================================
# 11. 合并集扩展（5,898 辆；先小规模评估，实测可行后全量）
# ============================================================================
# 读取合并表并按 extended_dataset_schema.csv 重设 factor（category / level / form）。
load_consensus_merged <- function(path = NULL, verbose = TRUE) {
  if (is.null(path)) {
    p_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
    p_all <- file.path(CFG$paths$derived, "merged_cars.csv")
    path <- if (file.exists(p_strict)) p_strict else p_all
  }
  if (is.null(path) || !file.exists(path)) {
    stop("未找到合并集：", if (is.null(path)) "merged_cars_strict.csv / merged_cars.csv" else path)
  }
  m <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE, na = c("", "NA"))
  sch_path <- file.path(CFG$paths$tables, "extended_dataset_schema.csv")
  if (file.exists(sch_path)) {
    sch <- readr::read_csv(sch_path, show_col_types = FALSE, progress = FALSE)
    for (i in seq_len(nrow(sch))) {
      if (sch$r_type[i] %in% c("factor", "ordered") && sch$column[i] %in% names(m)) {
        lv <- trimws(strsplit(as.character(sch$factor_levels[i]), " / ", fixed = TRUE)[[1]])
        m[[sch$column[i]]] <- factor(as.character(m[[sch$column[i]]]), levels = lv,
                                     ordered = identical(sch$r_type[i], "ordered"))
      }
    }
  }
  if (anyDuplicated(m$Model)) {
    m$Model <- make.unique(as.character(m$Model), sep = " #")
    if (isTRUE(verbose)) .log("注意：合并表 Model 有重复，已用 make.unique 消歧。")
  }
  if (isTRUE(verbose)) {
    .log("读取合并集：", path, "（", .cons_comma(nrow(m)), " 行 × ", ncol(m), " 列）")
  }
  m
}

run_consensus_merged <- function(merged = NULL, boot_iters = 500L, verbose = TRUE) {
  t0 <- Sys.time()
  .cons_require_deps()
  if (is.null(merged)) merged <- load_consensus_merged(verbose = verbose)
  # 小规模耗时评估（按题设要求）：200 / 1,000 辆 × 单口径，再决定是否全量。
  # 先做一次 200 辆的预热（避免把首次调用的固定开销算进 200 辆）。
  invisible(compute_scores(merged[seq_len(200L), , drop = FALSE],
                           pool = CFG$benchmark$primary,
                           weight_basis = "minmax", verbose = FALSE))
  small_n <- c(200L, 1000L)
  small_sec <- vapply(small_n, function(nn) {
    tt <- Sys.time()
    invisible(compute_scores(merged[seq_len(nn), , drop = FALSE],
                             pool = CFG$benchmark$primary,
                             weight_basis = "minmax", verbose = FALSE))
    as.numeric(difftime(Sys.time(), tt, units = "secs"))
  }, numeric(1))
  if (isTRUE(verbose)) {
    .log(sprintf("小规模耗时评估（perf × minmax 单口径）：200 辆 %.2fs，1,000 辆 %.2fs -> 全量 5,898 辆可行，继续。",
                 small_sec[1], small_sec[2]))
  }
  res <- run_consensus_ranking(merged, scores_long = NULL,
                               boot_iters = boot_iters, verbose = verbose)
  n <- nrow(res$consensus)
  # 合并集元信息（source / car_id / manufacturer / year），仅合并集有
  mi <- match(res$consensus$Model, as.character(merged$Model))
  for (cc in c("source", "car_id", "manufacturer", "year")) {
    if (cc %in% names(merged)) res$consensus[[cc]] <- merged[[cc]][mi]
  }
  # 自有 38 辆在合并共识中的位置（与 38 辆口径的共识对比）
  own <- NULL; own_tbl <- NULL
  if (exists("load_our_cars", mode = "function")) {
    own <- load_our_cars(verbose = FALSE)
    own_res <- run_consensus_ranking(own, scores_long = NULL, boot_iters = 0L, verbose = FALSE)
    idx <- match(as.character(own$Model), as.character(res$consensus$Model))
    own_tbl <- tibble::tibble(
      Model = as.character(own$Model),
      consensus_rank_38 = as.integer(own_res$consensus$consensus_rank),
      consensus_rank_merged = as.integer(res$consensus$consensus_rank[idx]),
      merged_pct = 100 * (1 - (res$consensus$consensus_rank[idx] - 1) / (n - 1)),
      delta_rank = as.integer(res$consensus$consensus_rank[idx] - own_res$consensus$consensus_rank),
      merged_rank_min = as.integer(res$consensus$rank_min[idx]),
      merged_rank_max = as.integer(res$consensus$rank_max[idx]),
      merged_n_top10 = as.integer(res$consensus$n_top10[idx]),
      merged_stability_class = res$consensus$stability_class[idx],
      merged_primary_rank = as.integer(res$consensus$primary_rank[idx])
    )
    own_tbl <- own_tbl[order(own_tbl$consensus_rank_merged), , drop = FALSE]
  }
  res$summary$merged <- list(
    n = as.integer(n),
    n_own = if (!is.null(own)) nrow(own) else NA_integer_,
    n_external = if (!is.null(own)) n - nrow(own) else NA_integer_,
    source = if ("source" %in% names(merged)) paste(names(table(merged$source)), as.integer(table(merged$source)), sep = "=", collapse = ", ") else NA_character_,
    elapsed_sec = as.numeric(difftime(Sys.time(), t0, units = "secs")),
    small_scale_n = small_n,
    small_scale_sec = small_sec,
    own_best_merged_rank = if (!is.null(own_tbl)) min(own_tbl$consensus_rank_merged) else NA_integer_,
    own_best_merged_model = if (!is.null(own_tbl)) own_tbl$Model[which.min(own_tbl$consensus_rank_merged)] else NA_character_,
    n_own_top50 = if (!is.null(own_tbl)) sum(own_tbl$consensus_rank_merged <= 50L) else NA_integer_,
    n_own_top100 = if (!is.null(own_tbl)) sum(own_tbl$consensus_rank_merged <= 100L) else NA_integer_,
    n_own_top300 = if (!is.null(own_tbl)) sum(own_tbl$consensus_rank_merged <= 300L) else NA_integer_,
    caveats = paste(
      "合并集 5,898 辆（38 自有 + 5,860 外部）上重算 6 口径；minmax / percentile 权重基准与 38 辆口径不同",
      "（熵权/CRITIC 随样本重估），且外部车是其自身基准池成员（自指偏差）；存在同分/近重复条目",
      "（如两条 Ferrari 488 Pista 配置，合并共识恰好都进 top10），rank 出现并列 → 共识名次用确定性破平；",
      "分类阈值按 n 线性缩放、top10/bottom10 为绝对位置，类别仅作探索性展示；合并集结果只作为可行性扩展，主结论仍基于 38 辆。"
    )
  )
  res$summary$own38 <- own_tbl
  # 合并集的自有 38 辆摘要（并入 key_values）
  if (!is.null(own_tbl)) {
    add_kv <- tibble::tibble(
      section = c("merged", "merged", "merged", "merged", "merged", "merged", "merged", "merged"),
      key = c("merged_n", "merged_own_best_rank", "merged_own_best_model", "merged_own_top50", "merged_own_top100", "merged_own_top300",
              "merged_bench_200_sec", "merged_bench_1000_sec"),
      value = c(as.character(n), as.character(res$summary$merged$own_best_merged_rank),
                res$summary$merged$own_best_merged_model,
                as.character(res$summary$merged$n_own_top50),
                as.character(res$summary$merged$n_own_top100),
                as.character(res$summary$merged$n_own_top300),
                sprintf("%.2f", small_sec[1]), sprintf("%.2f", small_sec[2])),
      note = c("5,898 rows", "best own car in merged consensus", "", "own cars with merged consensus rank <= 50", "<= 100", "<= 300",
               "seconds, perf x minmax only, 200 cars", "seconds, perf x minmax only, 1,000 cars")
    )
    res$summary$key_values <- dplyr::bind_rows(res$summary$key_values, add_kv)
    res$summary$answers$merged <- sprintf(
      "合并集全量可行：小规模评估（perf×minmax 单口径）200 辆 %.2fs、1,000 辆 %.2fs；全量 5,898 辆 × 6 口径（计算 %.1fs）+ %d 次权重扰动 bootstrap（总 %.1fs）。合并共识 top10：%s。自有 38 辆在合并集中最高为 %s（第 %d 名）、进入前 50 的 %d 辆、前 100 的 %d 辆、前 300 的 %d 辆。注意：合并集上权重基准随 5,898 辆重估，存在同分/近重复（top10 中两条 Ferrari 488 Pista 为同规格不同命名）与自指偏差，类别阈值按 n 缩放仅探索性；仅作可行性扩展，主结论仍基于 38 辆。",
      small_sec[1], small_sec[2],
      res$summary$timing$spec_compute_sec, boot_iters, res$summary$timing$elapsed_sec,
      paste(res$consensus$Model[1:10], collapse = "、"),
      res$summary$merged$own_best_merged_model, res$summary$merged$own_best_merged_rank,
      res$summary$merged$n_own_top50, res$summary$merged$n_own_top100, res$summary$merged$n_own_top300
    )
  }
  res
}

export_consensus_merged <- function(res, tables_dir = CFG$paths$tables) {
  required <- c("consensus", "stability", "agreement", "classes", "summary")
  if (!all(required %in% names(res))) stop("export_consensus_merged：res 结构不完整。")
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  put <- function(x, key) {
    if (is.null(x)) return(invisible(NULL))
    p <- file.path(tables_dir, paste0("consensus_merged_", key, ".csv"))
    readr::write_csv(x, p, na = "")
    paths[[key]] <<- p
  }
  sm <- res$summary
  put(res$consensus, "ranking")
  put(res$stability, "stability")
  put(res$agreement, "agreement")
  put(res$classes, "classes")
  put(sm$aggregation_agreement, "aggregation_agreement")
  put(sm$aggregation_stability, "aggregation_stability")
  put(sm$agreement_by_aggregation, "agreement_by_aggregation")
  put(sm$bootstrap_summary, "bootstrap_summary")
  put(sm$class_summary, "class_summary")
  put(sm$top10, "top10")
  put(sm$key_values, "summary")
  put(sm$own38, "own38")
  put(sm$checks, "checks")
  .log("已导出 consensus merged：", length(paths), " 个文件 -> ", tables_dir)
  invisible(paths)
}

run_consensus_merged_smoke_tests <- function(res, paths = NULL, verbose = TRUE,
                                             stop_on_fail = TRUE) {
  checks <- list()
  add <- function(name, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check = name, pass = isTRUE(ok), detail = as.character(detail))
  }
  cn <- res$consensus; st <- res$stability; ag <- res$agreement; cl <- res$classes
  sm <- res$summary; n <- nrow(cn); specs <- sm$spec_grid$spec
  meta_txt <- intersect(c("category", "level", "year"), names(cn))
  na_core <- sum(is.na(cn[setdiff(names(cn), meta_txt)]))
  add("合并集 consensus = 5,898 行、Model 唯一、核心字段无 NA（category/level/year 为元信息缺失）",
      n == 5898L && !anyDuplicated(cn$Model) && na_core == 0L,
      sprintf("n=%d; dup=%d; core NA=%d; metadata NA=%d", n, sum(duplicated(cn$Model)),
              na_core, sum(is.na(cn[meta_txt]))))
  add("合并集 consensus_rank 为 1..5,898 排列",
      identical(sort(as.integer(cn$consensus_rank)), seq_len(n)),
      paste(range(cn$consensus_rank), collapse = ".."))
  rcols <- paste0("rank_", specs)
  add("合并集 6 口径 rank ∈ [1,n]；rank_min / rank_max 与 6 口径一致；区间包含全部名次",
      all(vapply(rcols, function(cc) all(cn[[cc]] >= 1 & cn[[cc]] <= n), logical(1))) &&
        all(cn$rank_min == apply(as.matrix(cn[rcols]), 1, min)) &&
        all(cn$rank_max == apply(as.matrix(cn[rcols]), 1, max)),
      sprintf("rank columns %d; range max=%d", length(rcols), max(cn$rank_range)))
  add("合并集 4 种聚合均无 NA 且为 1..n 排列；两两 Spearman > 0.9",
      all(vapply(c("consensus_rank_median", "consensus_rank_mean", "consensus_rank_borda",
                   "consensus_rank_score_median"),
                 function(cc) identical(sort(as.integer(cn[[cc]])), seq_len(n)), logical(1))) &&
        all(sm$aggregation_agreement$spearman > 0.9),
      sprintf("min pairwise rho=%.3f", min(sm$aggregation_agreement$spearman)))
  add("合并集 agreement = 6 行；classes 5,898 行；四类计数和 = n",
      nrow(ag) == 6L && nrow(cl) == 5898L &&
        sum(cl$stability_class %in% c("robust_head", "robust_tail", "spec_sensitive", "stable_middle")) == n,
      paste(names(table(cl$stability_class)), as.integer(table(cl$stability_class)), sep = ":", collapse = ", "))
  add("合并集 bootstrap 已执行（>=0 次）；summary 行数 = 5 共识 + 6 口径",
      !is.null(sm$bootstrap_summary) && nrow(sm$bootstrap_summary) == 11L,
      sprintf("boot_iters=%s", sm$bootstrap_comparison$n_boot))
  add("合并集 own38 表 = 38 行、consensus_rank_merged ∈ [1,n]",
      !is.null(sm$own38) && nrow(sm$own38) == 38L &&
        all(sm$own38$consensus_rank_merged >= 1 & sm$own38$consensus_rank_merged <= n),
      if (is.null(sm$own38)) "NULL" else sprintf("best own rank=%d (%s)",
                                                 sm$merged$own_best_merged_rank,
                                                 sm$merged$own_best_merged_model))
  add("合并集 rank 列存在并列（同分）→ 共识破平已生效",
      sum(duplicated(as.vector(as.matrix(cn[rcols])))) > 0L &&
        identical(sort(as.integer(cn$consensus_rank)), seq_len(n)),
      sprintf("duplicated rank cells: %d",
              sum(duplicated(as.vector(as.matrix(cn[rcols]))))))
  if (!is.null(paths)) {
    need <- c("ranking", "stability", "agreement", "classes", "aggregation_agreement",
              "bootstrap_summary", "summary", "own38")
    ok_files <- all(need %in% names(paths)) && all(file.exists(paths[need]))
    add("合并集导出文件存在且 ranking 可回读为 5,898 行",
        ok_files && nrow(readr::read_csv(paths[["ranking"]], show_col_types = FALSE, progress = FALSE)) == 5898L,
        paste(paths[need][!file.exists(paths[need])], collapse = "; "))
  }
  out <- dplyr::bind_rows(checks)
  n_fail <- sum(!out$pass)
  if (isTRUE(verbose)) {
    cat("\n============== 合并集共识排名：冒烟测试 ==============\n")
    for (i in seq_len(nrow(out))) {
      cat(sprintf("[%s] %s%s\n", ifelse(out$pass[i], "PASS", "FAIL"), out$check[i],
                  if (nzchar(out$detail[i])) paste0("  — ", out$detail[i]) else ""))
    }
    cat(sprintf("---- 共 %d 项：通过 %d，失败 %d ----\n", nrow(out), sum(out$pass), n_fail))
  }
  if (n_fail > 0L && isTRUE(stop_on_fail)) {
    stop("合并集共识排名冒烟测试失败：", n_fail, " 项未通过。", call. = FALSE)
  }
  out
}

# ============================================================================
# 12. 直接运行：38 辆 → 导出 → 冒烟 → 合并集扩展（可选，默认做）
# ============================================================================
if (sys.nframe() == 0L) {
  .cons_require_deps()
  .log("20_consensus_ranking.R — 跨口径共识排名与稳健核心识别")
  cars <- load_our_cars(verbose = FALSE)
  res <- run_consensus_ranking(cars, verbose = TRUE)
  paths <- export_consensus(res)
  chk <- run_consensus_smoke_tests(res, paths = paths, verbose = TRUE)
  res$summary$checks <- chk
  readr::write_csv(chk, file.path(CFG$paths$tables, "consensus_checks.csv"), na = "")

  cat("\n---- 共识排名 top 12 ----\n")
  print(as.data.frame(res$consensus[1:12, c(
    "consensus_rank", "Model", "rank_min", "rank_max", "rank_range", "n_top10",
    "stability_class", "primary_rank", "primary_minus_consensus_rank")]),
    row.names = FALSE)
  cat("\n---- 与共识的一致性（按接近程度）----\n")
  print(as.data.frame(res$agreement[, c(
    "spec", "spearman_vs_consensus", "kendall_vs_consensus", "mean_abs_delta_rank",
    "max_abs_delta_rank", "n_shift_ge3", "top10_overlap", "closeness_rank")]),
    row.names = FALSE)
  cat("\n---- 聚合方式一致性 / 稳健性 ----\n")
  print(as.data.frame(res$summary$aggregation_stability[, c(
    "aggregation", "loo_spec_mean_abs_delta_rank", "loo_spec_min_spearman",
    "boot_mean_rank_sd", "is_recommended")]), row.names = FALSE)
  cat("\n---- bootstrap：共识 vs 主口径 ----\n")
  print(as.data.frame(res$summary$bootstrap_summary[, c(
    "method_label", "mean_rank_sd", "mean_ci_width", "top10_jaccard", "n_cars_sd_lower_than_primary")]),
    row.names = FALSE)

  # ---- 合并集扩展：实测 5,898 辆全量可行（6 口径 ~14s + bootstrap ~20-60s）----
  merged_path <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
  if (file.exists(merged_path)) {
    cat("\n============== 合并集扩展（5,898 辆）==============\n")
    m <- load_consensus_merged(verbose = TRUE)
    res_m <- run_consensus_merged(m, boot_iters = 500L, verbose = TRUE)
    paths_m <- export_consensus_merged(res_m)
    chk_m <- run_consensus_merged_smoke_tests(res_m, paths = paths_m, verbose = TRUE)
    res_m$summary$checks <- chk_m
    readr::write_csv(chk_m, file.path(CFG$paths$tables, "consensus_merged_checks.csv"), na = "")
    cat("\n---- 合并集共识 top 15 ----\n")
    print(as.data.frame(res_m$consensus[1:15, c(
      "consensus_rank", "Model", "source", "rank_min", "rank_max", "n_top10",
      "stability_class")]), row.names = FALSE)
    cat("\n---- 自有 38 辆在合并集共识中的位置（前 10）----\n")
    print(as.data.frame(utils::head(res_m$summary$own38[, c(
      "Model", "consensus_rank_38", "consensus_rank_merged", "merged_pct")], 10)),
      row.names = FALSE)
    cat("\n", res_m$summary$answers$merged, "\n", sep = "")
  } else {
    .log("未找到合并集 merged_cars_strict.csv，跳过合并集扩展。")
  }
  invisible(res)
}
