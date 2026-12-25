# =====================================================================
# 10_pool_sensitivity.R — 基准池 × 权重基准敏感性分析
# ---------------------------------------------------------------------
# 核心问题："这个排名是稳健的，还是取决于基准池 / 权重基准的人为选择？"
#
# 设计：
#   * 穷举 3 个外部基准池（all / perf / era）× 2 种权重基准
#     （minmax / percentile）= 6 种评分口径，全部调用既有 compute_scores()；
#   * 主口径 = perf + minmax（CFG$benchmark$primary + 当前主权重基准）；
#   * 每种口径与主口径比较：Spearman ρ、Kendall τ、平均/最大 |Δ名次|、
#     名次变动 ≥3 位的车型清单、Top5/Top10 重叠率、分级一致率与 Cohen's kappa；
#     并输出全部 15 个口径对的两两比较（其中 5 对即"与主口径"）；
#   * 留一车型（LOO-car）：每次剔除 1 辆后重算主口径（38 次），
#     区分"纯剔除效应"（权重/归一化不变，只少一个竞争者）与
#     "重估效应"（min-max 范围与熵权/CRITIC 权重随样本改变）；
#     并给出被剔除车型的自身名次回填（drop-self 模型回填）与
#     Jackknife 偏差校正近似；
#   * 基准池样本量 vs 百分位分辨率：报告 100/n 的理论步长，
#     以及我们的 38 辆车在各池中的实际分布（范围 / IQR / ≥95 占比），
#     说明"更大的池步长更细"不等于"对我们的车区分度更高"。
#
# 命名空间约定（项目已踩坑）：
#   * 所有 margin() 一律 ggplot2::margin()；
#   * 所有 count() 一律 dplyr::count()（本文件不使用该函数）；
#   * 不 library() 任何会引入新掩盖的包；patchwork 只用 :: 调用。
#
# 契约（必须导出）：
#   run_pool_sensitivity(cars, pools = CFG$benchmark$pools,
#                        bases = c("minmax", "percentile"), verbose = TRUE)
#     -> list(scores, agreement, loo_car, primary, summary)
#   export_pool_sensitivity(res)
#
# 额外导出（供审计 / 冒烟测试）：
#   run_pool_sensitivity_smoke_tests(), .ps_make_ranking_figure(),
#   .ps_make_resolution_figure(), .ps_cohen_kappa()
#
# 注意：compute_scores() 输出按 rank 升序，而 attr(score_tbl,
#   "percentile_matrix") 保持 cars 行序；本模块一律使用
#   aligned_percentile_matrix()（或 pct_* 列），并在需要时按
#   match(Model, cars$Model) 显式对齐，绝不混用两者行序。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 定位项目根 / 加载依赖（可独立 Rscript 运行，也可被报告或流水线 source）
# ---------------------------------------------------------------------
.ps_locate_root <- function() {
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
  stop("10_pool_sensitivity.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.ps_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

.require_pool_deps <- function() {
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

# ---------------------------------------------------------------------
# 基础工具
# ---------------------------------------------------------------------
.ps_spec_id <- function(pool, basis) paste(pool, basis, sep = "_")

.ps_pool_labels <- c(
  all  = "全部外部车辆",
  perf = "性能车池（主池）",
  era  = "同期池（2010+）"
)

.ps_pool_rules <- c(
  all  = "全部解析成功的外部车辆；逐指标使用非空值",
  perf = "year >= 2000 且 hp >= 250 且 body_style in {Coupe, Convertible, Hatchback, Sedan, Wagon}",
  era  = "year >= 2010"
)

.ps_comma <- function(x) formatC(as.integer(x), format = "d", big.mark = ",")

# 主键（spec）顺序：池按 CFG$benchmark$pools，池内 minmax 在前、percentile 在后
.ps_spec_grid <- function(pools, bases) {
  grid <- expand.grid(pool = pools, basis = bases, stringsAsFactors = FALSE)
  grid <- grid[order(match(grid$pool, pools), match(grid$basis, bases)), , drop = FALSE]
  grid$spec <- paste(grid$pool, grid$basis, sep = "_")
  grid$spec_label <- paste(grid$pool, grid$basis, sep = " \u00d7 ")
  grid$is_primary <- grid$pool == CFG$benchmark$primary & grid$basis == "minmax"
  rownames(grid) <- NULL
  grid
}

# Cohen's kappa（无序名义变量；3 档分级）
.ps_cohen_kappa <- function(a, b, labels = CFG$grade$labels) {
  a <- factor(as.character(a), levels = labels)
  b <- factor(as.character(b), levels = labels)
  ok <- !is.na(a) & !is.na(b)
  n <- sum(ok)
  if (n == 0L) {
    return(list(agreement = NA_real_, kappa = NA_real_,
                n = 0L, n_agree = 0L, n_disagree = 0L))
  }
  tab <- table(a[ok], b[ok])
  po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  kappa <- if (abs(1 - pe) < 1e-12) NA_real_ else (po - pe) / (1 - pe)
  list(
    agreement  = po,
    kappa      = kappa,
    n          = as.integer(n),
    n_agree    = as.integer(sum(diag(tab))),
    n_disagree = as.integer(n - sum(diag(tab)))
  )
}

# 口径 a vs b 的一致性度量
#   delta = rank_b - rank_a（负值 = 在 b 口径下名次更好）
#   Top5 / Top10 以"按 score 降序（并列按 rank、Model）的前 k 辆"定义
.ps_pair_agreement <- function(spec_a, spec_b, comparison, grid, S, R, G, cars) {
  n <- nrow(S)
  sa <- S[, spec_a]; sb <- S[, spec_b]
  ra <- R[, spec_a]; rb <- R[, spec_b]
  ga <- G[, spec_a]; gb <- G[, spec_b]
  d <- as.integer(rb - ra)

  k3  <- min(3L, n)
  k5  <- min(5L, n)
  k10 <- min(10L, n)
  oa <- order(-sa, ra, cars$Model)
  ob <- order(-sb, rb, cars$Model)
  top3_a  <- oa[seq_len(k3)];  top3_b  <- ob[seq_len(k3)]
  top5_a  <- oa[seq_len(k5)];  top5_b  <- ob[seq_len(k5)]
  top10_a <- oa[seq_len(k10)]; top10_b <- ob[seq_len(k10)]

  kap <- .ps_cohen_kappa(ga, gb)
  idx3 <- which(abs(d) >= 3L)
  idx3 <- idx3[order(-abs(d[idx3]), cars$Model[idx3])]
  fmt_shift <- function(idx) {
    if (!length(idx)) return("")
    paste(sprintf("%s(%d->%d)", cars$Model[idx], ra[idx], rb[idx]), collapse = "; ")
  }
  max_abs <- max(abs(d))
  imax <- which(abs(d) == max_abs)
  imax <- imax[order(-abs(d[imax]), cars$Model[imax])]
  max_models <- if (max_abs == 0L) "" else fmt_shift(imax)

  tibble::tibble(
    comparison            = comparison,
    spec_a                = spec_a,
    spec_b                = spec_b,
    pool_a                = grid$pool[match(spec_a, grid$spec)],
    basis_a               = grid$basis[match(spec_a, grid$spec)],
    pool_b                = grid$pool[match(spec_b, grid$spec)],
    basis_b               = grid$basis[match(spec_b, grid$spec)],
    n                     = as.integer(n),
    spearman              = suppressWarnings(stats::cor(sa, sb, method = "spearman")),
    kendall               = suppressWarnings(stats::cor(sa, sb, method = "kendall")),
    mean_abs_delta_rank   = mean(abs(d)),
    max_abs_delta_rank    = as.integer(max_abs),
    mean_delta_rank       = mean(d),
    n_shift_ge3           = length(idx3),
    share_shift_ge3       = mean(abs(d) >= 3L),
    top3_overlap          = length(intersect(top3_a, top3_b)) / k3,
    top5_overlap          = length(intersect(top5_a, top5_b)) / k5,
    top10_overlap         = length(intersect(top10_a, top10_b)) / k10,
    n_top3_overlap        = length(intersect(top3_a, top3_b)),
    n_top5_overlap        = length(intersect(top5_a, top5_b)),
    n_top10_overlap       = length(intersect(top10_a, top10_b)),
    grade_agreement       = kap$agreement,
    cohen_kappa           = kap$kappa,
    n_grade_agree         = kap$n_agree,
    n_grade_disagree      = kap$n_disagree,
    shift_ge3_models      = fmt_shift(idx3),
    max_shift_models      = max_models
  )
}

# ---------------------------------------------------------------------
# 留一车型（LOO-car）主口径重算
# ---------------------------------------------------------------------
# 记 n = 38。对每个被剔车型 j：
#   s_i^{(-j)} = 用"其余 37 辆"重估的权重 + 同一外部池百分位 计算的分数；
#   r_i^{(-j)} = 其余 37 辆中的名次；
# 百分位矩阵 P 不变（外部池固定），但 min-max 归一化范围随 cars[-j]
#   改变，从而熵权 / CRITIC 权重也会变化（AHP / 等权不变）。
#
# 为把这一"重估效应"从"纯剔除效应"中分离，额外计算固定权重反事实：
#   fixed_r_i^{(-j)} = 用全样本权重 w_full、P 不变，只在其余 37 辆中排名。
#   * pure removal = fixed_r^{(-j)} - full_rank：只少一个竞争者（平均 ~0.5）；
#   * reweight     = loo_r^{(-j)} - fixed_r^{(-j)}：min-max 范围 + 权重重估；
#   * others_*     = loo_r^{(-j)} - full_rank：两者合计（"剔除自身后其余车"）。
#
# 自身名次的两种估计：
#   rank_self_reinsert：把 drop-self 模型（w^{(-j)}）回填到被剔车型 j
#     自身，与其余 37 辆的 LOO 分数一起重排（模型一致的回填）；
#   rank_jackknife：对 score 做标准 Jackknife 偏差校正
#     s_jack_i = n*s_full_i - (n-1)*mean_k(s_i^{(-k)}), k = 1..n
#     （k = i 时用 drop-self 分数回填），再对 s_jack 排名；为近似值。
#   另外也提供 loo_* 自身在"别人被剔除"的 37 次重算中的名次分布。
.ps_run_loo <- function(cars, primary_tbl, primary_pool = CFG$benchmark$primary,
                        primary_basis = "minmax", verbose = TRUE) {
  .require_pool_deps()
  metrics <- CFG$core_metrics
  n <- nrow(cars)
  if (n < 5L) stop("LOO-car 需要至少 5 辆车。")
  if (!all(metrics %in% names(cars))) stop("cars 缺少核心指标列。")

  base <- primary_tbl[order(match(primary_tbl$Model, cars$Model)), , drop = FALSE]
  if (!identical(as.character(base$Model), as.character(cars$Model))) {
    stop("primary_tbl$Model 与 cars$Model 不匹配，无法对齐 LOO。")
  }
  P <- as.matrix(aligned_percentile_matrix(base)[, paste0("pct_", metrics)])
  colnames(P) <- metrics
  rownames(P) <- base$Model
  w_full <- attr(primary_tbl, "weights")$weights
  w_full <- w_full[metrics]
  if (anyNA(w_full)) stop("主口径权重缺少指标：", paste(metrics[is.na(w_full)], collapse = ", "))

  full_rank  <- as.integer(base$rank)
  full_score <- as.numeric(base$score)
  full_grade <- as.character(base$grade)

  loo_rank   <- matrix(NA_integer_, n, n, dimnames = list(cars$Model, cars$Model))
  loo_score  <- matrix(NA_real_, n, n, dimnames = list(cars$Model, cars$Model))
  fixed_rank <- matrix(NA_integer_, n, n, dimnames = list(cars$Model, cars$Model))
  fixed_score <- matrix(NA_real_, n, n, dimnames = list(cars$Model, cars$Model))
  w_loo <- matrix(NA_real_, n, length(metrics), dimnames = list(cars$Model, metrics))

  for (j in seq_len(n)) {
    idx <- setdiff(seq_len(n), j)
    stj <- compute_scores(cars[-j, , drop = FALSE], pool = primary_pool,
                          weight_basis = primary_basis, verbose = FALSE)
    pos <- match(cars$Model[idx], stj$Model)
    if (anyNA(pos)) stop("LOO 第 ", j, " 次重算：Model 对齐失败。")
    loo_rank[idx, j]  <- as.integer(stj$rank[pos])
    loo_score[idx, j] <- as.numeric(stj$score[pos])
    wj <- attr(stj, "weights")$weights
    w_loo[j, metrics] <- as.numeric(wj[metrics])
    # 固定权重反事实：P 与 w_full 都不变，仅从竞争者中拿掉 j
    sf <- as.numeric(P[idx, , drop = FALSE] %*% w_full)
    fixed_score[idx, j] <- sf
    fixed_rank[idx, j]  <- as.integer(rank(-sf, ties.method = "min"))
  }

  # ---- 被剔车型自身：drop-self 模型回填 / Jackknife 近似 ----
  self_score    <- numeric(n)
  self_reinsert <- integer(n)
  for (j in seq_len(n)) {
    idx <- setdiff(seq_len(n), j)
    self_score[j] <- sum(P[j, metrics] * w_loo[j, metrics])
    self_reinsert[j] <- 1L + sum(loo_score[idx, j] > self_score[j])
  }
  # 标准 Jackknife 偏差校正的分数：每个 j 的 n 个留一 replicate 包含
  # k = j（剔除自身，用 self_score 回填）与 k != j（剔除别人）。
  s_rep <- loo_score
  for (j in seq_len(n)) s_rep[j, j] <- self_score[j]
  score_jackknife <- n * full_score - (n - 1) * rowMeans(s_rep)
  rank_jackknife  <- as.integer(rank(-score_jackknife, ties.method = "min"))

  # ---- 自身在"别人被剔除"的 37 次重算中的名次稳定性 ----
  delta_own <- sweep(loo_rank, 1, full_rank, "-")
  loo_rank_mean <- rowMeans(loo_rank, na.rm = TRUE)
  loo_rank_med  <- apply(loo_rank, 1, stats::median, na.rm = TRUE)
  loo_rank_min  <- apply(loo_rank, 1, min, na.rm = TRUE)
  loo_rank_max  <- apply(loo_rank, 1, max, na.rm = TRUE)
  loo_rank_sd   <- apply(loo_rank, 1, stats::sd, na.rm = TRUE)
  loo_mean_abs  <- rowMeans(abs(delta_own), na.rm = TRUE)
  loo_max_abs   <- apply(abs(delta_own), 1, max, na.rm = TRUE)
  loo_n_ge3     <- as.integer(rowSums(abs(delta_own) >= 3L, na.rm = TRUE))
  # 缩放到 38 车尺度（1..37 -> 1..38），便于与 full_rank 比较
  loo_scaled <- 1 + (loo_rank - 1) * (n - 1) / (n - 2)
  delta_scaled <- sweep(loo_scaled, 1, full_rank, "-")
  loo_scaled_mean_abs <- rowMeans(abs(delta_scaled), na.rm = TRUE)
  loo_scaled_max_abs  <- apply(abs(delta_scaled), 1, max, na.rm = TRUE)

  # ---- 剔除 j 对其余 37 辆名次的影响 + 重估效应分解 ----
  others_mean_abs <- numeric(n)
  others_max_abs  <- numeric(n)
  others_n_ge3    <- integer(n)
  others_spear    <- numeric(n)
  others_kend     <- numeric(n)
  others_top5     <- numeric(n)
  others_top10    <- numeric(n)
  for (j in seq_len(n)) {
    idx <- setdiff(seq_len(n), j)
    d <- loo_rank[idx, j] - full_rank[idx]
    others_mean_abs[j] <- mean(abs(d))
    others_max_abs[j]  <- max(abs(d))
    others_n_ge3[j]    <- as.integer(sum(abs(d) >= 3L))
    others_spear[j] <- suppressWarnings(stats::cor(loo_rank[idx, j], full_rank[idx],
                                                   method = "spearman"))
    others_kend[j]  <- suppressWarnings(stats::cor(loo_rank[idx, j], full_rank[idx],
                                                   method = "kendall"))
    k5 <- min(5L, length(idx)); k10 <- min(10L, length(idx))
    full_top5  <- idx[order(full_rank[idx])[seq_len(k5)]]
    loo_top5   <- idx[order(loo_rank[idx, j])[seq_len(k5)]]
    full_top10 <- idx[order(full_rank[idx])[seq_len(k10)]]
    loo_top10  <- idx[order(loo_rank[idx, j])[seq_len(k10)]]
    others_top5[j]  <- length(intersect(full_top5, loo_top5)) / k5
    others_top10[j] <- length(intersect(full_top10, loo_top10)) / k10
  }

  # 注意方向：行 i = 被排名的车，列 j = 被剔除的车。
  # 下面这些量要归到"剔除 j"的效果上，因此按列（j）汇总。
  reweight <- loo_rank - fixed_rank             # both n x n, NA on diagonal
  reweight_mean_abs <- colMeans(abs(reweight), na.rm = TRUE)
  reweight_max_abs  <- apply(abs(reweight), 2, max, na.rm = TRUE)
  reweight_n_ge3    <- as.integer(colSums(abs(reweight) >= 3L, na.rm = TRUE))
  pure_delta <- sweep(fixed_rank, 1, full_rank, "-")
  pure_removal_mean_abs <- colMeans(abs(pure_delta), na.rm = TRUE)
  pure_removal_max_abs  <- apply(abs(pure_delta), 2, max, na.rm = TRUE)

  # 重估效应最大的 heldout × Model 组合（用于报告）
  reweight_max_idx <- which(abs(reweight) == max(abs(reweight), na.rm = TRUE),
                            arr.ind = TRUE)[1, ]
  reweight_max_pair <- list(
    held_out = cars$Model[reweight_max_idx[2]],
    Model = cars$Model[reweight_max_idx[1]],
    full_rank = full_rank[reweight_max_idx[1]],
    fixed_weight_rank = fixed_rank[reweight_max_idx[1], reweight_max_idx[2]],
    loo_rank = loo_rank[reweight_max_idx[1], reweight_max_idx[2]],
    reweight_delta = reweight[reweight_max_idx[1], reweight_max_idx[2]]
  )

  w_dev <- sweep(w_loo, 2, w_full, "-")
  weight_l1  <- rowSums(abs(w_dev))
  weight_max <- apply(abs(w_dev), 1, max)

  influence_rank <- integer(n)
  influence_rank[order(-others_mean_abs, -others_max_abs, full_rank)] <- seq_len(n)
  reweight_influence_rank <- integer(n)
  reweight_influence_rank[order(-reweight_mean_abs, -reweight_max_abs, full_rank)] <- seq_len(n)

  cat_col <- if ("category" %in% names(cars)) as.character(cars$category) else rep(NA_character_, n)
  lvl_col <- if ("level" %in% names(cars)) as.character(cars$level) else rep(NA_character_, n)

  loo_car <- tibble::tibble(
    Model = cars$Model,
    category = cat_col,
    level = lvl_col,
    full_rank = full_rank,
    full_score = full_score,
    full_grade = full_grade,
    loo_rank_mean = as.numeric(loo_rank_mean),
    loo_rank_median = as.numeric(loo_rank_med),
    loo_rank_min = as.integer(loo_rank_min),
    loo_rank_max = as.integer(loo_rank_max),
    loo_rank_sd = as.numeric(loo_rank_sd),
    loo_mean_abs_delta = as.numeric(loo_mean_abs),
    loo_max_abs_delta = as.integer(loo_max_abs),
    loo_n_shift_ge3 = loo_n_ge3,
    loo_share_shift_ge3 = loo_n_ge3 / (n - 1),
    loo_scaled_mean_abs_delta = as.numeric(loo_scaled_mean_abs),
    loo_scaled_max_abs_delta = as.numeric(loo_scaled_max_abs),
    rank_self_reinsert = as.integer(self_reinsert),
    delta_self_reinsert = as.integer(self_reinsert - full_rank),
    score_self_reinsert = as.numeric(self_score),
    rank_jackknife = rank_jackknife,
    delta_rank_jackknife = as.integer(rank_jackknife - full_rank),
    score_jackknife = as.numeric(score_jackknife),
    others_mean_abs_delta = others_mean_abs,
    others_max_abs_delta = as.integer(others_max_abs),
    others_n_shift_ge3 = others_n_ge3,
    others_spearman = others_spear,
    others_kendall = others_kend,
    others_top5_overlap = others_top5,
    others_top10_overlap = others_top10,
    reweight_mean_abs_delta = reweight_mean_abs,
    reweight_max_abs_delta = as.integer(reweight_max_abs),
    reweight_n_shift_ge3 = reweight_n_ge3,
    pure_removal_mean_abs_delta = pure_removal_mean_abs,
    pure_removal_max_abs_delta = as.integer(pure_removal_max_abs),
    weight_l1_delta = weight_l1,
    weight_max_abs_delta = weight_max,
    influence_rank = influence_rank,
    reweight_influence_rank = reweight_influence_rank
  )
  loo_car <- loo_car[order(loo_car$full_rank), , drop = FALSE]

  # 明细长表：每个 held_out × 其余 37 辆（1,406 行）
  runs <- dplyr::bind_rows(lapply(seq_len(n), function(j) {
    idx <- setdiff(seq_len(n), j)
    # 注意：tibble() 内后出现的列会遮蔽同名环境变量，故先把矩阵切片取出
    lr <- loo_rank[idx, j]; ls <- loo_score[idx, j]
    fr <- fixed_rank[idx, j]; fs <- fixed_score[idx, j]
    fr_full <- full_rank[idx]; fs_full <- full_score[idx]
    tibble::tibble(
      held_out = cars$Model[j],
      Model = cars$Model[idx],
      full_rank = fr_full,
      full_score = fs_full,
      loo_rank = lr,
      loo_score = ls,
      fixed_weight_rank = fr,
      fixed_weight_score = fs,
      delta_vs_full = lr - fr_full,
      delta_vs_fixed = lr - fr
    )
  }))
  runs <- runs[order(match(runs$held_out, cars$Model),
                     match(runs$Model, cars$Model)), , drop = FALSE]

  # 汇总数字（供报告 / 结论引用）
  fmt_models <- function(sel, vals) {
    if (!length(sel)) return("")
    # sel 是 loo_car（按 full_rank 排序）的行号，必须用 loo_car$Model 而非 cars$Model
    paste(sprintf("%s(%+d)", loo_car$Model[sel], as.integer(vals[sel])), collapse = "; ")
  }
  self_changed <- which(loo_car$delta_self_reinsert != 0L)
  jack_changed <- which(loo_car$delta_rank_jackknife != 0L)
  most_infl <- which(loo_car$influence_rank == 1L)
  most_infl_rw <- which(loo_car$reweight_influence_rank == 1L)
  max_other_models <- which(loo_car$others_max_abs_delta == max(loo_car$others_max_abs_delta))

  loo_summary <- list(
    n_removals = n,
    own_mean_abs_delta = list(
      median = stats::median(loo_car$loo_mean_abs_delta),
      mean = mean(loo_car$loo_mean_abs_delta),
      max = max(loo_car$loo_mean_abs_delta),
      max_model = loo_car$Model[which.max(loo_car$loo_mean_abs_delta)]
    ),
    own_max_abs_delta = list(
      max = max(loo_car$loo_max_abs_delta),
      max_models = loo_car$Model[loo_car$loo_max_abs_delta == max(loo_car$loo_max_abs_delta)]
    ),
    own_n_shift_ge3_pairs = sum(loo_car$loo_n_shift_ge3),
    others_mean_abs_delta = list(
      median = stats::median(loo_car$others_mean_abs_delta),
      mean = mean(loo_car$others_mean_abs_delta),
      max = max(loo_car$others_mean_abs_delta),
      max_model = loo_car$Model[which.max(loo_car$others_mean_abs_delta)]
    ),
    others_max_abs_delta = list(
      max = max(loo_car$others_max_abs_delta),
      max_models = loo_car$Model[max_other_models],
      leaders = loo_car$Model[order(loo_car$influence_rank)][seq_len(5L)]
    ),
    n_holdouts_any_other_shift_ge3 = sum(loo_car$others_n_shift_ge3 > 0L),
    n_holdout_other_pairs_shift_ge3 = sum(loo_car$others_n_shift_ge3),
    others_spearman = list(
      min = min(loo_car$others_spearman),
      median = stats::median(loo_car$others_spearman)
    ),
    pure_removal_mean_abs_delta = mean(loo_car$pure_removal_mean_abs_delta),
    reweight_mean_abs_delta = mean(loo_car$reweight_mean_abs_delta),
    reweight_max_abs_delta = max(loo_car$reweight_max_abs_delta),
    reweight_n_shift_ge3 = sum(loo_car$reweight_n_shift_ge3),
    reweight_n_holdouts_any_shift_ge3 = sum(loo_car$reweight_n_shift_ge3 > 0L),
    reweight_max_pair = reweight_max_pair,
    reweight_top_heldouts = loo_car$Model[order(loo_car$reweight_influence_rank)][seq_len(5L)],
    weight_l1_max = max(loo_car$weight_l1_delta),
    weight_l1_max_model = loo_car$Model[which.max(loo_car$weight_l1_delta)],
    weight_max_abs_change = max(loo_car$weight_max_abs_delta),
    self_reinsert = list(
      max_abs_delta = max(abs(loo_car$delta_self_reinsert)),
      n_changed = length(self_changed),
      changed_models = fmt_models(self_changed, loo_car$delta_self_reinsert),
      spearman_vs_full = suppressWarnings(stats::cor(loo_car$rank_self_reinsert,
                                                     loo_car$full_rank, method = "spearman"))
    ),
    jackknife = list(
      max_abs_delta = max(abs(loo_car$delta_rank_jackknife)),
      n_changed = length(jack_changed),
      changed_models = fmt_models(jack_changed, loo_car$delta_rank_jackknife),
      spearman_vs_full = suppressWarnings(stats::cor(loo_car$rank_jackknife,
                                                     loo_car$full_rank, method = "spearman")),
      max_abs_score_bias = max(abs(loo_car$score_jackknife - loo_car$full_score))
    ),
    most_influential = loo_car$Model[most_infl],
    most_influential_reweight = loo_car$Model[most_infl_rw]
  )

  if (isTRUE(verbose)) {
    .log("LOO-car：", n, " 次重算；自身平均|Δ名次| 中位 ",
         sprintf("%.2f", loo_summary$own_mean_abs_delta$median),
         "，最大 ", sprintf("%.2f", loo_summary$own_mean_abs_delta$max),
         "；剔除自身后其余车平均|Δ| 中位 ",
         sprintf("%.2f", loo_summary$others_mean_abs_delta$median),
         "，最大 ", sprintf("%.2f", loo_summary$others_mean_abs_delta$max))
    .log("LOO-car：重估效应（权重+min-max）平均|Δ| = ",
         sprintf("%.3f", loo_summary$reweight_mean_abs_delta),
         "，最大 ", loo_summary$reweight_max_abs_delta,
         "；自身回填 max|Δ| = ", loo_summary$self_reinsert$max_abs_delta,
         "；Jackknife 近似 max|Δ| = ", loo_summary$jackknife$max_abs_delta)
  }

  list(loo_car = loo_car, loo_runs = runs, loo_summary = loo_summary)
}

# ---------------------------------------------------------------------
# 基准池样本量 → 百分位分辨率 / 实际区分度
# ---------------------------------------------------------------------
.ps_build_resolution <- function(cars, grid, raw_tbls, pools) {
  metrics <- CFG$core_metrics
  mtab <- CFG$metrics[match(metrics, CFG$metrics$var), , drop = FALSE]
  res_rows <- list()
  pct_rows <- list()

  for (p in pools) {
    sid <- grid$spec[grid$pool == p][1]
    st  <- raw_tbls[[sid]]
    base <- st[order(match(st$Model, cars$Model)), , drop = FALSE]
    P <- as.matrix(aligned_percentile_matrix(base)[, paste0("pct_", metrics)])
    colnames(P) <- metrics
    rownames(P) <- base$Model
    pool_df <- build_benchmark_pool(p)
    pool_n  <- nrow(pool_df)
    for (m in metrics) {
      v <- as.numeric(P[, m])
      ref <- pool_df[[m]]
      ref <- ref[!is.na(ref)]
      n_avail <- length(ref)
      dir <- CFG$metrics$direction[match(m, CFG$metrics$var)]
      beyond <- if (identical(dir, "higher")) sum(cars[[m]] > max(ref)) else sum(cars[[m]] < min(ref))
      u <- sort(unique(v))
      res_rows[[length(res_rows) + 1L]] <- tibble::tibble(
        pool = p,
        pool_label = unname(.ps_pool_labels[p]),
        pool_rule = unname(.ps_pool_rules[p]),
        pool_n_total = as.integer(pool_n),
        metric = m,
        metric_label = mtab$label[match(m, mtab$var)],
        unit = mtab$unit[match(m, mtab$var)],
        direction = dir,
        n_available = as.integer(n_avail),
        step_pp = 100 / n_avail,
        our_min = min(v),
        our_q25 = unname(stats::quantile(v, 0.25)),
        our_median = stats::median(v),
        our_q75 = unname(stats::quantile(v, 0.75)),
        our_max = max(v),
        our_range = max(v) - min(v),
        our_iqr = unname(stats::IQR(v)),
        our_n_unique = length(u),
        our_min_gap = if (length(u) > 1L) min(diff(u)) else NA_real_,
        share_ge95 = mean(v >= 95),
        share_ge99 = mean(v >= 99),
        n_beyond_pool_best = as.integer(beyond)
      )
      pct_rows[[length(pct_rows) + 1L]] <- tibble::tibble(
        pool = p, Model = base$Model, metric = m, pct = v
      )
    }
  }
  resolution <- dplyr::bind_rows(res_rows)
  pct_long <- dplyr::bind_rows(pct_rows)

  resolution_summary <- resolution %>%
    dplyr::group_by(pool) %>%
    dplyr::summarise(
      pool_label = dplyr::first(pool_label),
      pool_n_total = dplyr::first(pool_n_total),
      mean_n_available = mean(n_available),
      mean_step_pp = mean(step_pp),
      mean_our_range = mean(our_range),
      mean_our_iqr = mean(our_iqr),
      mean_our_n_unique = mean(our_n_unique),
      mean_share_ge95 = mean(share_ge95),
      mean_share_ge99 = mean(share_ge99),
      .groups = "drop"
    ) %>%
    dplyr::arrange(match(pool, pools))

  list(resolution = resolution, resolution_summary = resolution_summary,
       pct_long = pct_long)
}

# ---------------------------------------------------------------------
# 主函数
# ---------------------------------------------------------------------
run_pool_sensitivity <- function(cars,
                                 pools = CFG$benchmark$pools,
                                 bases = c("minmax", "percentile"),
                                 verbose = TRUE) {
  .require_pool_deps()
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble。")
  metrics <- CFG$core_metrics
  miss <- setdiff(c("Model", metrics), names(cars))
  if (length(miss)) stop("cars 缺少列：", paste(miss, collapse = ", "))
  if (anyNA(cars$Model) || anyDuplicated(cars$Model)) stop("cars$Model 存在缺失或重复。")
  n <- nrow(cars)
  if (n < 5L) stop("至少需要 5 辆车。")

  pools <- as.character(pools)
  bases <- as.character(bases)
  if (!length(pools) || !length(bases)) stop("pools / bases 不能为空。")
  bad_p <- setdiff(pools, CFG$benchmark$pools)
  if (length(bad_p)) stop("未知基准池：", paste(bad_p, collapse = ", "),
                          "；可用：", paste(CFG$benchmark$pools, collapse = ", "))
  bad_b <- setdiff(bases, c("minmax", "percentile"))
  if (length(bad_b)) stop("未知权重基准：", paste(bad_b, collapse = ", "),
                          "；可用：minmax / percentile")
  if (anyDuplicated(pools) || anyDuplicated(bases)) stop("pools / bases 不应重复。")

  primary <- list(pool = CFG$benchmark$primary, basis = "minmax")
  if (!(primary$pool %in% pools) || !(primary$basis %in% bases)) {
    stop("主口径（", primary$pool, " + ", primary$basis,
         "）必须包含在 pools 与 bases 中；它是比较基准。")
  }
  primary_id <- .ps_spec_id(primary$pool, primary$basis)
  grid <- .ps_spec_grid(pools, bases)
  spec_ids <- grid$spec
  n_specs <- length(spec_ids)
  pool_sizes <- stats::setNames(
    vapply(pools, function(p) as.integer(nrow(build_benchmark_pool(p))), integer(1)), pools)
  if (verbose) {
    .log("基准池 × 权重基准敏感性：", n_specs, " 种口径（",
         paste(spec_ids, collapse = ", "), "）；主口径 = ", primary_id)
  }

  # ---- 1) 穷举 6 种口径 ----
  raw_tbls <- vector("list", n_specs)
  names(raw_tbls) <- spec_ids
  for (i in seq_len(n_specs)) {
    t0 <- Sys.time()
    raw_tbls[[i]] <- compute_scores(cars, pool = grid$pool[i],
                                    weight_basis = grid$basis[i], verbose = FALSE)
    if (verbose) {
      .log(sprintf("  [%d/%d] %-16s score %.2f–%.2f (%.2fs)", i, n_specs,
                   spec_ids[i], min(raw_tbls[[i]]$score), max(raw_tbls[[i]]$score),
                   as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
  }

  # ---- 2) 按 cars 行序对齐（显式 match；不依赖 score_tbl 的 rank 行序）----
  tbls <- lapply(raw_tbls, function(st) {
    st[order(match(st$Model, cars$Model)), , drop = FALSE]
  })
  for (sid in spec_ids) {
    if (!identical(as.character(tbls[[sid]]$Model), as.character(cars$Model))) {
      stop("口径 ", sid, " 的 Model 与 cars$Model 对齐失败。")
    }
  }
  S <- vapply(tbls, function(x) as.numeric(x$score), numeric(n))
  R <- vapply(tbls, function(x) as.integer(x$rank), integer(n))
  G <- vapply(tbls, function(x) as.character(x$grade), character(n))
  rownames(S) <- rownames(R) <- rownames(G) <- cars$Model
  colnames(S) <- colnames(R) <- colnames(G) <- spec_ids

  cat_col <- if ("category" %in% names(cars)) as.character(cars$category) else rep(NA_character_, n)
  lvl_col <- if ("level" %in% names(cars)) as.character(cars$level) else rep(NA_character_, n)

  # ---- 3) 口径两两一致性 + 与主口径 ----
  prim_i <- match(primary_id, spec_ids)
  others <- setdiff(seq_len(n_specs), prim_i)
  ag_rows <- list()
  for (j in others) {
    ag_rows[[length(ag_rows) + 1L]] <- .ps_pair_agreement(
      primary_id, spec_ids[j], "vs_primary", grid, S, R, G, cars)
  }
  if (length(others) >= 2L) {
    for (pp in utils::combn(others, 2, simplify = FALSE)) {
      ag_rows[[length(ag_rows) + 1L]] <- .ps_pair_agreement(
        spec_ids[pp[1]], spec_ids[pp[2]], "pairwise", grid, S, R, G, cars)
    }
  }
  agreement <- dplyr::bind_rows(ag_rows)

  # ---- 4) 长表 scores：6 口径 × 38 辆 ----
  base_rank  <- stats::setNames(as.integer(R[, primary_id]), cars$Model)
  base_score <- stats::setNames(as.numeric(S[, primary_id]), cars$Model)
  scores_long <- dplyr::bind_rows(lapply(seq_len(n_specs), function(i) {
    sid <- spec_ids[i]
    tibble::tibble(
      spec = sid,
      pool = grid$pool[i],
      basis = grid$basis[i],
      spec_label = grid$spec_label[i],
      is_primary = grid$is_primary[i],
      Model = cars$Model,
      category = cat_col,
      level = lvl_col,
      score = as.numeric(S[, sid]),
      rank = as.integer(R[, sid]),
      grade = G[, sid],
      rank_primary = as.integer(base_rank),
      score_primary = as.numeric(base_score),
      delta_rank = as.integer(R[, sid] - base_rank),
      abs_delta_rank = as.integer(abs(R[, sid] - base_rank)),
      shift_ge3 = abs(R[, sid] - base_rank) >= 3L,
      in_top5 = R[, sid] <= 5L,
      in_top10 = R[, sid] <= 10L
    )
  }))
  scores_long <- scores_long[order(match(scores_long$spec, spec_ids),
                                   scores_long$rank), , drop = FALSE]

  # ---- 5) 权重（long：spec × method × metric）----
  weights_long <- dplyr::bind_rows(lapply(seq_len(n_specs), function(i) {
    sid <- spec_ids[i]
    ens <- attr(raw_tbls[[sid]], "weights")
    bm <- ens$by_method
    rows <- list()
    for (r in seq_len(nrow(bm))) {
      rows[[length(rows) + 1L]] <- tibble::tibble(
        spec = sid, pool = grid$pool[i], basis = grid$basis[i],
        spec_label = grid$spec_label[i], is_primary = grid$is_primary[i],
        method = as.character(bm$method[r]), metric = metrics,
        weight = as.numeric(unlist(bm[r, metrics], use.names = FALSE)),
        ahp_CR = as.numeric(ens$ahp_CR)
      )
    }
    rows[[length(rows) + 1L]] <- tibble::tibble(
      spec = sid, pool = grid$pool[i], basis = grid$basis[i],
      spec_label = grid$spec_label[i], is_primary = grid$is_primary[i],
      method = "ensemble", metric = metrics,
      weight = as.numeric(ens$weights[metrics]),
      ahp_CR = as.numeric(ens$ahp_CR)
    )
    dplyr::bind_rows(rows)
  }))

  # ---- 5b) 加权百分位离散度（诊断：权重 × 实际区分度）----
  # 说明：share_sd_weighted = w_m * sd(pct_m) / sum_k w_k * sd(pct_k)，
  # 是"各指标加权百分位的标准差占比"，忽略指标间协方差，仅作诊断。
  # 它解释为什么 all 池里 weight 权重仅 22.6%，实际却主导分数：
  # all 池中四个动力指标被压到 80-100 的饱和区、sd(pct) 仅 4-6，
  # 而 weight 的 sd(pct) 达 21.1（perf 池分别为 19-23 与 30.6）。
  dispersion <- dplyr::bind_rows(lapply(seq_len(n_specs), function(i) {
    sid <- spec_ids[i]
    Pm <- as.matrix(aligned_percentile_matrix(tbls[[sid]])[, paste0("pct_", metrics)])
    colnames(Pm) <- metrics
    w <- attr(raw_tbls[[sid]], "weights")$weights[metrics]
    sdp <- apply(Pm, 2, stats::sd)
    sdw <- sdp * w
    tibble::tibble(
      spec = sid, pool = grid$pool[i], basis = grid$basis[i],
      spec_label = grid$spec_label[i], is_primary = grid$is_primary[i],
      metric = metrics, weight = as.numeric(w),
      sd_pct = as.numeric(sdp), sd_weighted = as.numeric(sdw),
      share_sd_weighted = as.numeric(sdw / sum(sdw))
    )
  }))

  # ---- 6) 每口径汇总（含与主口径的一致性）----
  summary_tbl <- dplyr::bind_rows(lapply(seq_len(n_specs), function(i) {
    sid <- spec_ids[i]
    ens <- attr(raw_tbls[[sid]], "weights")
    w <- ens$weights[metrics]
    gc <- attr(raw_tbls[[sid]], "grade_cuts")
    pn <- attr(raw_tbls[[sid]], "pool_info")$pool_n
    sv <- S[, sid]
    gg <- G[, sid]
    tibble::tibble(
      spec = sid, pool = grid$pool[i], basis = grid$basis[i],
      spec_label = grid$spec_label[i], is_primary = grid$is_primary[i],
      n_cars = as.integer(n),
      pool_n_total = as.integer(pool_sizes[[grid$pool[i]]]),
      n_hp = as.integer(pn["hp"]), n_torque = as.integer(pn["torque"]),
      n_maxsp = as.integer(pn["maxsp"]), n_spup = as.integer(pn["spup"]),
      n_weight = as.integer(pn["weight"]),
      score_min = min(sv),
      score_q25 = unname(stats::quantile(sv, 0.25)),
      score_median = stats::median(sv),
      score_q75 = unname(stats::quantile(sv, 0.75)),
      score_max = max(sv),
      score_mean = mean(sv),
      score_sd = stats::sd(sv),
      grade_General = sum(gg == "General"),
      grade_Advanced = sum(gg == "Advanced"),
      grade_Superior = sum(gg == "Superior"),
      grade_cut_low = gc$cuts[2],
      grade_cut_high = gc$cuts[3],
      grade_method = gc$method,
      w_hp = w["hp"], w_torque = w["torque"], w_maxsp = w["maxsp"],
      w_spup = w["spup"], w_weight = w["weight"],
      w_max = max(w),
      w_effective_n = 1 / sum(w^2),
      ahp_CR = as.numeric(ens$ahp_CR)
    )
  }))

  vs <- agreement[agreement$comparison == "vs_primary", , drop = FALSE]
  vs <- tibble::tibble(
    spec = vs$spec_b,
    spearman_vs_primary = vs$spearman,
    kendall_vs_primary = vs$kendall,
    mean_abs_delta_rank_vs_primary = vs$mean_abs_delta_rank,
    max_abs_delta_rank_vs_primary = vs$max_abs_delta_rank,
    n_shift_ge3_vs_primary = vs$n_shift_ge3,
    top3_overlap_vs_primary = vs$top3_overlap,
    top5_overlap_vs_primary = vs$top5_overlap,
    top10_overlap_vs_primary = vs$top10_overlap,
    grade_agreement_vs_primary = vs$grade_agreement,
    cohen_kappa_vs_primary = vs$cohen_kappa
  )
  summary_tbl <- dplyr::left_join(summary_tbl, vs, by = "spec")
  summary_tbl$spearman_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$kendall_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$mean_abs_delta_rank_vs_primary[summary_tbl$is_primary] <- 0
  summary_tbl$max_abs_delta_rank_vs_primary[summary_tbl$is_primary] <- 0L
  summary_tbl$n_shift_ge3_vs_primary[summary_tbl$is_primary] <- 0L
  summary_tbl$top3_overlap_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$top5_overlap_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$top10_overlap_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$grade_agreement_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl$cohen_kappa_vs_primary[summary_tbl$is_primary] <- 1
  summary_tbl <- summary_tbl[order(match(summary_tbl$spec, spec_ids)), , drop = FALSE]

  # ---- 7) 每辆车跨口径敏感性 ----
  rng_row <- function(cols, fun) {
    if (length(cols) == 0L) return(rep(NA_integer_, n))
    as.integer(apply(R[, cols, drop = FALSE], 1, fun))
  }
  mm_specs  <- spec_ids[grid$basis == "minmax"]
  pct_specs <- spec_ids[grid$basis == "percentile"]
  best_spec  <- spec_ids[apply(R, 1, which.min)]
  worst_spec <- spec_ids[apply(R, 1, which.max)]
  delta_prim <- sweep(R, 1, R[, primary_id], "-")

  rank_stability <- tibble::tibble(
    Model = cars$Model,
    category = cat_col,
    level = lvl_col,
    primary_rank = as.integer(R[, primary_id]),
    primary_score = as.numeric(S[, primary_id]),
    primary_grade = G[, primary_id],
    rank_min = as.integer(apply(R, 1, min)),
    rank_max = as.integer(apply(R, 1, max)),
    rank_range = as.integer(apply(R, 1, max) - apply(R, 1, min)),
    rank_mean = as.numeric(rowMeans(R)),
    rank_sd = as.numeric(apply(R, 1, stats::sd)),
    best_spec = best_spec,
    worst_spec = worst_spec,
    best_pool = grid$pool[match(best_spec, spec_ids)],
    worst_pool = grid$pool[match(worst_spec, spec_ids)],
    mean_abs_delta_primary = as.numeric(rowMeans(abs(delta_prim))),
    max_abs_delta_primary = as.integer(apply(abs(delta_prim), 1, max)),
    n_specs_shift_ge3 = as.integer(rowSums(abs(delta_prim) >= 3L)),
    pool_range_minmax = rng_row(mm_specs, function(z) max(z) - min(z)),
    pool_range_percentile = rng_row(pct_specs, function(z) max(z) - min(z))
  )
  for (p in pools) {
    s_mm <- paste0(p, "_minmax"); s_pc <- paste0(p, "_percentile")
    if (all(c(s_mm, s_pc) %in% spec_ids)) {
      rank_stability[[paste0("basis_range_", p)]] <-
        as.integer(abs(R[, s_pc] - R[, s_mm]))
    }
  }
  sensitivity_order <- order(-rank_stability$rank_range, -rank_stability$rank_sd,
                             rank_stability$primary_rank, rank_stability$Model)
  rank_stability$sensitivity_rank <- integer(n)
  rank_stability$sensitivity_rank[sensitivity_order] <- seq_len(n)
  rank_stability <- rank_stability[order(rank_stability$primary_rank), , drop = FALSE]

  top_sensitive <- rank_stability[order(rank_stability$sensitivity_rank), , drop = FALSE]
  top_sensitive <- utils::head(top_sensitive, 5L)[, c(
    "sensitivity_rank", "Model", "primary_rank", "primary_score", "rank_min", "rank_max",
    "rank_range", "rank_sd", "best_spec", "worst_spec",
    "mean_abs_delta_primary", "max_abs_delta_primary", "n_specs_shift_ge3"
  ), drop = FALSE]

  top_pool_sensitive <- rank_stability[order(-rank_stability$pool_range_minmax,
                                             -rank_stability$rank_range,
                                             -rank_stability$rank_sd), , drop = FALSE]
  top_pool_sensitive <- utils::head(top_pool_sensitive, 5L)[, c(
    "Model", "primary_rank", "pool_range_minmax", "rank_range", "rank_sd",
    "pool_range_percentile", "best_spec", "worst_spec"
  ), drop = FALSE]

  if ("basis_range_perf" %in% names(rank_stability)) {
    top_basis_sensitive <- rank_stability[order(-rank_stability$basis_range_perf,
                                                -rank_stability$rank_range,
                                                -rank_stability$rank_sd), , drop = FALSE]
    top_basis_sensitive <- utils::head(top_basis_sensitive, 5L)[, c(
      "Model", "primary_rank", "basis_range_perf", "rank_range", "rank_sd",
      "basis_range_all", "basis_range_era", "best_spec", "worst_spec"
    ), drop = FALSE]
  } else {
    top_basis_sensitive <- NULL
  }

  # ---- 8) 基准池样本量 / 分辨率 ----
  resolution <- .ps_build_resolution(cars, grid, raw_tbls, pools)

  # ---- 9) LOO-car（主口径）----
  loo <- .ps_run_loo(cars, raw_tbls[[primary_id]], primary_pool = primary$pool,
                     primary_basis = primary$basis, verbose = verbose)

  # ---- 10) 口径效应分解（池 vs 权重基准）----
  # 用全部 15 个口径对（5 vs_primary + 10 pairwise），否则会漏掉
  # 主口径与其它池之间的同权重基准比较。
  pair_all <- agreement
  same_pool <- pair_all$pool_a == pair_all$pool_b & pair_all$basis_a != pair_all$basis_b
  same_basis <- pair_all$basis_a == pair_all$basis_b & pair_all$pool_a != pair_all$pool_b
  effect_decomp <- list(
    basis_change_within_pool = list(
      n_pairs = sum(same_pool),
      mean_spearman = mean(pair_all$spearman[same_pool]),
      mean_abs_delta_rank = mean(pair_all$mean_abs_delta_rank[same_pool]),
      mean_top10_overlap = mean(pair_all$top10_overlap[same_pool]),
      mean_kappa = mean(pair_all$cohen_kappa[same_pool])
    ),
    pool_change_within_basis = list(
      n_pairs = sum(same_basis),
      mean_spearman = mean(pair_all$spearman[same_basis]),
      mean_abs_delta_rank = mean(pair_all$mean_abs_delta_rank[same_basis]),
      mean_top10_overlap = mean(pair_all$top10_overlap[same_basis]),
      mean_kappa = mean(pair_all$cohen_kappa[same_basis])
    ),
    minmax_pool_change = list(
      n_pairs = sum(same_basis & pair_all$basis_a == "minmax"),
      mean_spearman = mean(pair_all$spearman[same_basis & pair_all$basis_a == "minmax"]),
      mean_abs_delta_rank = mean(pair_all$mean_abs_delta_rank[same_basis & pair_all$basis_a == "minmax"])
    ),
    percentile_pool_change = list(
      n_pairs = sum(same_basis & pair_all$basis_a == "percentile"),
      mean_spearman = mean(pair_all$spearman[same_basis & pair_all$basis_a == "percentile"]),
      mean_abs_delta_rank = mean(pair_all$mean_abs_delta_rank[same_basis & pair_all$basis_a == "percentile"])
    )
  )

  # ---- 11) 汇总（供报告引用）----
  top5 <- scores_long[scores_long$rank <= 5L, c(
    "spec", "pool", "basis", "spec_label", "is_primary", "rank", "Model",
    "score", "grade", "rank_primary", "delta_rank"
  ), drop = FALSE]
  top5 <- top5[order(match(top5$spec, spec_ids), top5$rank), , drop = FALSE]

  takeaway <- .ps_takeaways(agreement, summary_tbl, rank_stability, loo$loo_summary,
                            pool_sizes, resolution$resolution_summary, dispersion,
                            primary_id)

  summary_list <- list(
    n_cars = as.integer(n),
    n_specs = as.integer(n_specs),
    n_pairs = as.integer(nrow(agreement)),
    n_loo = as.integer(n),
    primary = primary,
    pools = pools,
    bases = bases,
    spec_grid = grid,
    pool_sizes = pool_sizes,
    resolution = resolution$resolution,
    resolution_summary = resolution$resolution_summary,
    pct_long = resolution$pct_long,
    weights = weights_long,
    dispersion = dispersion,
    score_table = summary_tbl,
    rank_sensitivity = rank_stability,
    top_sensitive = top_sensitive,
    top_pool_sensitive = top_pool_sensitive,
    top_basis_sensitive = top_basis_sensitive,
    top5 = top5,
    loo = loo$loo_summary,
    loo_runs = loo$loo_runs,
    effect_decomposition = effect_decomp,
    takeaways = takeaway
  )

  list(
    scores = scores_long,
    agreement = agreement,
    loo_car = loo$loo_car,
    primary = primary,
    summary = summary_list
  )
}

# ---------------------------------------------------------------------
# 结论摘要（从结果自动生成，避免手写数字与结果漂移）
# ---------------------------------------------------------------------
.ps_takeaways <- function(agreement, summary_tbl, rank_stability, loo_summary,
                          pool_sizes, resolution_summary, dispersion, primary_id) {
  vs <- agreement[agreement$comparison == "vs_primary", , drop = FALSE]
  low_rho <- vs[which.min(vs$spearman), , drop = FALSE]
  high_rho <- vs[which.max(vs$spearman), , drop = FALSE]
  pct_w <- summary_tbl[summary_tbl$basis == "percentile", , drop = FALSE]
  mm_w <- summary_tbl[summary_tbl$basis == "minmax", , drop = FALSE]
  w_pct_min <- min(pct_w$w_weight); w_pct_max <- max(pct_w$w_weight)
  w_mm <- unique(mm_w$w_weight)
  top_rng <- rank_stability[order(rank_stability$sensitivity_rank), , drop = FALSE]
  top5 <- utils::head(top_rng$Model, 5L)
  same_pool <- agreement$pool_a == agreement$pool_b & agreement$basis_a != agreement$basis_b
  same_basis <- agreement$basis_a == agreement$basis_b & agreement$pool_a != agreement$pool_b
  wsh <- stats::setNames(
    dispersion$share_sd_weighted[dispersion$metric == "weight"],
    dispersion$spec[dispersion$metric == "weight"])
  all_sd_power <- dispersion$sd_pct[dispersion$spec == "all_minmax" & dispersion$metric != "weight"]
  all_minmax_w <- summary_tbl$w_weight[summary_tbl$spec == "all_minmax"]

  c(
    sprintf("口径间 Spearman ρ（对主口径 %s）= %.3f–%.3f；平均|Δ名次| = %.2f–%.2f；Top3/Top5/Top10 重叠 = %.0f%%–%.0f%% / %.0f%%–%.0f%% / %.0f%%–%.0f%%；Cohen's kappa = %.3f–%.3f。",
            primary_id, min(vs$spearman), max(vs$spearman),
            min(vs$mean_abs_delta_rank), max(vs$mean_abs_delta_rank),
            100 * min(vs$top3_overlap), 100 * max(vs$top3_overlap),
            100 * min(vs$top5_overlap), 100 * max(vs$top5_overlap),
            100 * min(vs$top10_overlap), 100 * max(vs$top10_overlap),
            min(vs$cohen_kappa), max(vs$cohen_kappa)),
    sprintf("与主口径最接近的是 %s（ρ=%.3f）；偏离最大的是 %s（ρ=%.3f，Top10 重叠 %.0f%%，kappa=%.3f）。",
            high_rho$spec_b, high_rho$spearman, low_rho$spec_b, low_rho$spearman,
            100 * low_rho$top10_overlap, low_rho$cohen_kappa),
    sprintf("池效应 vs 权重基准效应（两两口径平均）：更换基准池（固定权重基准）平均 ρ=%.3f、平均|Δ名次|=%.2f；更换权重基准（固定池）平均 ρ=%.3f、平均|Δ名次|=%.2f。",
            mean(agreement$spearman[same_basis]), mean(agreement$mean_abs_delta_rank[same_basis]),
            mean(agreement$spearman[same_pool]), mean(agreement$mean_abs_delta_rank[same_pool])),
    sprintf("权重基准的影响主要在 percentile 侧：minmax 基底下三池的 weight 权重恒为 %.1f%%；percentile 基底下 weight 权重为 %.1f%%–%.1f%%（all 最高），且三池的 w_max 分别为 %s。",
            100 * w_mm[1], 100 * w_pct_min, 100 * w_pct_max,
            paste(sprintf("%s=%.1f%%", summary_tbl$pool[summary_tbl$basis == "percentile"],
                          100 * summary_tbl$w_max[summary_tbl$basis == "percentile"]),
                  collapse = "、")),
    sprintf("跨口径名次波动最大的 5 辆：%s（rank range 分别为 %s 位）。",
            paste(top5, collapse = "、"),
            paste(top_rng$rank_range[seq_len(5L)], collapse = "/")),
    sprintf("LOO-car：剔除任一车后其余 37 辆的平均|Δ名次| 中位 %.2f（最大 %.2f）；纯剔除效应均值 %.2f，重估（min-max+权重）效应均值 %.3f、最大 %d（剔除 %s 时 %s：%d→%d，其中纯剔除 -1、重估 %+d）；自身名次回填 max|Δ|=%d，Jackknife 近似 max|Δ|=%d。",
            loo_summary$others_mean_abs_delta$median,
            loo_summary$others_mean_abs_delta$max,
            loo_summary$pure_removal_mean_abs_delta,
            loo_summary$reweight_mean_abs_delta,
            loo_summary$reweight_max_abs_delta,
            loo_summary$reweight_max_pair$held_out,
            loo_summary$reweight_max_pair$Model,
            as.integer(loo_summary$reweight_max_pair$full_rank),
            as.integer(loo_summary$reweight_max_pair$loo_rank),
            as.integer(loo_summary$reweight_max_pair$reweight_delta),
            loo_summary$self_reinsert$max_abs_delta,
            loo_summary$jackknife$max_abs_delta),
    sprintf("池样本量 all/perf/era = %s/%s/%s；理论步长 100/n = %.4f/%.4f/%.4f pp（均值），但我们的车在 all 池的 pct 均值 IQR 仅 %.1f pp（perf %.1f、era %.1f），说明 all 池步长虽细，4 个动力指标却挤在 80–100 的饱和区，实际区分度反而更差。",
            .ps_comma(pool_sizes[["all"]]), .ps_comma(pool_sizes[["perf"]]), .ps_comma(pool_sizes[["era"]]),
            resolution_summary$mean_step_pp[resolution_summary$pool == "all"],
            resolution_summary$mean_step_pp[resolution_summary$pool == "perf"],
            resolution_summary$mean_step_pp[resolution_summary$pool == "era"],
            resolution_summary$mean_our_iqr[resolution_summary$pool == "all"],
            resolution_summary$mean_our_iqr[resolution_summary$pool == "perf"],
            resolution_summary$mean_our_iqr[resolution_summary$pool == "era"]),
    sprintf("机制：all_minmax 中 weight 仅占权重 %.1f%%，却贡献 %.0f%% 的加权百分位离散度（perf_minmax %.0f%%、era_minmax %.0f%%）；all 池把 hp/torque/maxsp/spup 压在 %.1f–%.1f pp 的 sd 窄带，使 weight 成为实际主导。",
            100 * all_minmax_w, 100 * wsh[["all_minmax"]],
            100 * wsh[["perf_minmax"]], 100 * wsh[["era_minmax"]],
            min(all_sd_power), max(all_sd_power))
  )
}

# =====================================================================
# 冒烟测试 / 回归校验
# =====================================================================
# 验证：
#   1) 6 种口径都算出结果（38 辆 × 6 = 228 行）；
#   2) 每口径 rank 无 NA、为 1..38 排列、与 score 一致；
#   3) ρ / τ ∈ [-1,1]，Top 重叠 / 分级一致率 ∈ [0,1]，kappa ∈ [-1,1]；
#   4) 主口径 score 与 output/tables/scores_final.csv 完全一致（关键回归）；
#   5) LOO-car 表 38 行、自身回填 / Jackknife 名次在 [1,38]；
#   6) 池样本量、百分位步长、权重和为 1；
#   7) 若给出 paths：导出文件存在且可回读。
run_pool_sensitivity_smoke_tests <- function(
    res,
    scores_final_path = file.path(CFG$paths$tables, "scores_final.csv"),
    paths = NULL,
    verbose = TRUE,
    stop_on_fail = TRUE) {
  checks <- list()
  add <- function(name, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check = name, pass = isTRUE(ok), detail = as.character(detail))
  }

  req <- c("scores", "agreement", "loo_car", "primary", "summary")
  add("返回结构含 scores/agreement/loo_car/primary/summary",
      all(req %in% names(res)), paste(names(res), collapse = ", "))

  sc <- res$scores
  ag <- res$agreement
  lc <- res$loo_car
  sm <- res$summary
  spec_ids <- unique(sc$spec)
  expected_specs <- c("all_minmax", "all_percentile", "perf_minmax",
                      "perf_percentile", "era_minmax", "era_percentile")

  add("scores 长表 = 6 口径 × 38 辆 = 228 行",
      nrow(sc) == 228L, sprintf("nrow=%d", nrow(sc)))
  add("6 种口径齐全（3 池 × 2 权重基准）",
      setequal(spec_ids, expected_specs) && length(spec_ids) == 6L,
      paste(spec_ids, collapse = ", "))
  add("primary = perf + minmax",
      identical(res$primary$pool, "perf") && identical(res$primary$basis, "minmax"),
      paste(res$primary$pool, res$primary$basis, sep = " + "))
  add("主口径行 is_primary 恰 38 行且 spec = perf_minmax",
      sum(sc$is_primary) == 38L && all(sc$spec[sc$is_primary] == "perf_minmax"),
      sprintf("n=%d", sum(sc$is_primary)))

  by_spec_ok <- vapply(spec_ids, function(sid) {
    d <- sc[sc$spec == sid, , drop = FALSE]
    nrow(d) == 38L &&
      nrow(dplyr::distinct(d, Model)) == 38L &&
      all(!is.na(d$score)) && all(is.finite(d$score)) &&
      all(d$score >= 0 & d$score <= 100) &&
      all(!is.na(d$rank)) &&
      identical(sort(as.integer(d$rank)), 1:38) &&
      identical(as.integer(d$rank), as.integer(rank(-d$score, ties.method = "min")))
  }, logical(1))
  add("每口径 38 辆、score 有限∈[0,100]、rank 无 NA 且为 1..38 排列并与 score 一致",
      all(by_spec_ok),
      if (all(by_spec_ok)) "6/6 通过" else paste("失败：", paste(spec_ids[!by_spec_ok], collapse = ", ")))

  add("grade 无 NA 且均为三级标签之一",
      all(!is.na(sc$grade)) && all(sc$grade %in% CFG$grade$labels),
      paste(sort(unique(sc$grade)), collapse = ", "))

  # ---- agreement 基本合法性 ----
  add("agreement = 5 条 vs_primary + 10 条 pairwise = 15 行",
      nrow(ag) == 15L &&
        sum(ag$comparison == "vs_primary") == 5L &&
        sum(ag$comparison == "pairwise") == 10L,
      sprintf("n=%d (vs_primary=%d, pairwise=%d)", nrow(ag),
              sum(ag$comparison == "vs_primary"), sum(ag$comparison == "pairwise")))
  add("全部 ρ ∈ [-1,1] 且 τ ∈ [-1,1]",
      all(is.finite(ag$spearman)) && all(ag$spearman >= -1 & ag$spearman <= 1) &&
        all(is.finite(ag$kendall)) && all(ag$kendall >= -1 & ag$kendall <= 1),
      sprintf("rho %.3f..%.3f; tau %.3f..%.3f",
              min(ag$spearman), max(ag$spearman), min(ag$kendall), max(ag$kendall)))
  add("Top3/Top5/Top10 重叠率与分级一致率 ∈ [0,1]，kappa ∈ [-1,1]",
      all(ag$top3_overlap >= 0 & ag$top3_overlap <= 1) &&
        all(ag$top5_overlap >= 0 & ag$top5_overlap <= 1) &&
        all(ag$top10_overlap >= 0 & ag$top10_overlap <= 1) &&
        all(ag$grade_agreement >= 0 & ag$grade_agreement <= 1) &&
        all(is.finite(ag$cohen_kappa)) &&
        all(ag$cohen_kappa >= -1 & ag$cohen_kappa <= 1),
      sprintf("kappa %.3f..%.3f", min(ag$cohen_kappa), max(ag$cohen_kappa)))

  # 独立复算 5 条 vs_primary 的 ρ 与平均 |Δ名次|（不依赖 agreement 内部中间量）
  vs <- ag[ag$comparison == "vs_primary", , drop = FALSE]
  rho_ok <- vapply(seq_len(nrow(vs)), function(i) {
    a <- sc[sc$spec == vs$spec_a[i], c("Model", "score", "rank")]
    b <- sc[sc$spec == vs$spec_b[i], c("Model", "score", "rank")]
    names(a) <- c("Model", "score_a", "rank_a")
    names(b) <- c("Model", "score_b", "rank_b")
    mm <- merge(a, b, by = "Model")
    isTRUE(abs(stats::cor(mm$score_a, mm$score_b, method = "spearman") - vs$spearman[i]) < 1e-10) &&
      isTRUE(abs(mean(abs(mm$rank_a - mm$rank_b)) - vs$mean_abs_delta_rank[i]) < 1e-10)
  }, logical(1))
  add("5 条 vs_primary 的 Spearman 与 mean|Δrank| 可由 scores 独立复算",
      all(rho_ok), paste(vs$spec_b[!rho_ok], collapse = ", "))

  # ---- 关键回归：主口径 score 与 scores_final.csv 完全一致 ----
  if (!file.exists(scores_final_path)) {
    add("回归检查：output/tables/scores_final.csv 存在", FALSE, scores_final_path)
  } else {
    sf <- readr::read_csv(scores_final_path, show_col_types = FALSE, progress = FALSE)
    p <- sc[sc$is_primary, , drop = FALSE]
    p <- p[order(p$rank), , drop = FALSE]
    add("回归检查：scores_final 与主口径均为 38 行且 Model 集合一致",
        nrow(sf) == 38L && nrow(p) == 38L && setequal(sf$Model, p$Model),
        sprintf("sf=%d, primary=%d", nrow(sf), nrow(p)))
    m <- match(sf$Model, p$Model)
    if (anyNA(m)) {
      add("回归检查：Model 一一匹配", FALSE, "存在未匹配 Model")
    } else {
      max_diff <- max(abs(as.numeric(sf$score) - p$score[m]))
      add("回归检查：主口径 score 与 scores_final 完全一致（max|Δ| < 1e-9）",
          is.finite(max_diff) && max_diff < 1e-9,
          sprintf("max|Δ| = %.3g（CSV 往返的浮点误差）", max_diff))
      add("回归检查：主口径 rank 与 scores_final 完全一致",
          identical(as.integer(sf$rank), as.integer(p$rank[m])),
          sprintf("不一致数 = %d", sum(as.integer(sf$rank) != as.integer(p$rank[m]))))
      add("回归检查：主口径 grade 与 scores_final 完全一致",
          identical(as.character(sf$grade), as.character(p$grade[m])),
          sprintf("不一致数 = %d", sum(as.character(sf$grade) != as.character(p$grade[m]))))
      add("回归检查：主口径按 rank 排序后的 Model 行序与 scores_final 一致",
          identical(as.character(sf$Model), as.character(p$Model)), "")
    }
  }

  # ---- LOO-car ----
  add("loo_car 38 行、Model 唯一、全部字段无 NA",
      nrow(lc) == 38L && nrow(dplyr::distinct(lc, Model)) == 38L &&
        sum(is.na(lc)) == 0L,
      sprintf("nrow=%d, NA=%d", nrow(lc), sum(is.na(lc))))
  m_loo <- match(lc$Model, sc$Model[sc$is_primary])
  add("loo_car$full_rank 与主口径 rank 完全一致",
      !anyNA(m_loo) &&
        identical(as.integer(lc$full_rank), as.integer(sc$rank[sc$is_primary][m_loo])),
      sprintf("不一致数 = %d", sum(lc$full_rank != sc$rank[sc$is_primary][m_loo])))
  add("LOO 自身回填 / Jackknife 名次均在 [1,38]",
      all(lc$rank_self_reinsert >= 1 & lc$rank_self_reinsert <= 38) &&
        all(lc$rank_jackknife >= 1 & lc$rank_jackknife <= 38),
      sprintf("self reinsert: %d..%d; jackknife: %d..%d",
              min(lc$rank_self_reinsert), max(lc$rank_self_reinsert),
              min(lc$rank_jackknife), max(lc$rank_jackknife)))
  add("LOO 自身回填 max|Δ名次| ≤ 1",
      max(abs(lc$delta_self_reinsert)) <= 1L,
      sprintf("max|Δ| = %d", max(abs(lc$delta_self_reinsert))))
  add("LOO 明细长表 = 38 × 37 = 1,406 行",
      nrow(sm$loo_runs) == 38L * 37L, sprintf("nrow=%d", nrow(sm$loo_runs)))
  add("LOO 重估效应（权重+min-max）最大 |Δ名次| ≤ 4",
      all(lc$reweight_max_abs_delta <= 4L),
      sprintf("max = %d", max(lc$reweight_max_abs_delta)))

  # ---- 权重 / 池 / 分辨率 ----
  ws <- sm$weights[sm$weights$method == "ensemble", , drop = FALSE]
  wsum <- tapply(ws$weight, ws$spec, sum)
  add("6 口径集成权重和均为 1（±1e-9）",
      length(wsum) == 6L && all(abs(wsum - 1) < 1e-9),
      paste(sprintf("%s=%.12f", names(wsum), wsum), collapse = "; "))
  add("所有方法权重非负、AHP CR < 0.10",
      all(sm$weights$weight >= 0) && all(sm$weights$ahp_CR < 0.10),
      sprintf("max AHP CR = %.4f", max(sm$weights$ahp_CR)))

  disp <- sm$dispersion
  disp_sum <- tapply(disp$share_sd_weighted, disp$spec, sum)
  disp_w <- disp[disp$metric == "weight", , drop = FALSE]
  add("加权离散度诊断 = 6 口径 × 5 指标 = 30 行，各口径 share 和为 1",
      nrow(disp) == 30L && length(disp_sum) == 6L && all(abs(disp_sum - 1) < 1e-9),
      sprintf("share 和 %.6f..%.6f", min(disp_sum), max(disp_sum)))
  add("诊断：all_minmax 的 weight 实际离散度贡献 > perf_minmax（22.6% 权重却主导）",
      disp_w$share_sd_weighted[disp_w$spec == "all_minmax"] >
        disp_w$share_sd_weighted[disp_w$spec == "perf_minmax"],
      sprintf("all_minmax=%.1f%%, era_minmax=%.1f%%, perf_minmax=%.1f%%",
              100 * disp_w$share_sd_weighted[disp_w$spec == "all_minmax"],
              100 * disp_w$share_sd_weighted[disp_w$spec == "era_minmax"],
              100 * disp_w$share_sd_weighted[disp_w$spec == "perf_minmax"]))

  exp_pool <- c(all = 66210L, perf = 3537L, era = 26392L)
  add("池样本量 all/perf/era = 66,210 / 3,537 / 26,392",
      identical(as.integer(sm$pool_sizes[names(exp_pool)]), unname(exp_pool)),
      paste(sprintf("%s=%s", names(sm$pool_sizes), .ps_comma(sm$pool_sizes)), collapse = ", "))
  resl <- sm$resolution
  add("resolution = 3 池 × 5 指标 = 15 行，step_pp = 100 / n_available",
      nrow(resl) == 15L && all(abs(resl$step_pp - 100 / resl$n_available) < 1e-12) &&
        all(resl$step_pp > 0),
      sprintf("step %.4f..%.4f pp", min(resl$step_pp), max(resl$step_pp)))
  perf_n <- resl$n_available[resl$pool == "perf"]
  add("perf 池各指标可用 n = 3537/3478/2783/3265/3410",
      identical(as.integer(perf_n), c(3537L, 3478L, 2783L, 3265L, 3410L)),
      paste(perf_n, collapse = "/"))
  add("分辨率汇总：all 的 IQR < perf 的 IQR（大池步长更细但饱和更严重）",
      sm$resolution_summary$mean_our_iqr[sm$resolution_summary$pool == "all"] <
        sm$resolution_summary$mean_our_iqr[sm$resolution_summary$pool == "perf"],
      sprintf("all=%.1f pp, era=%.1f pp, perf=%.1f pp",
              sm$resolution_summary$mean_our_iqr[sm$resolution_summary$pool == "all"],
              sm$resolution_summary$mean_our_iqr[sm$resolution_summary$pool == "era"],
              sm$resolution_summary$mean_our_iqr[sm$resolution_summary$pool == "perf"]))

  add("top_sensitive = 5 行且 rank_range 递减；rank_sensitivity 38 行",
      nrow(sm$top_sensitive) == 5L &&
        all(diff(sm$top_sensitive$rank_range) <= 0) &&
        nrow(sm$rank_sensitivity) == 38L,
      paste(sm$top_sensitive$Model, collapse = "、"))

  # ---- 导出文件回读 ----
  if (!is.null(paths)) {
    need <- c("scores", "agreement", "loo_car")
    ok_files <- all(need %in% names(paths)) && all(file.exists(paths[need]))
    add("导出文件存在：scores / agreement / loo_car", ok_files,
        paste(paths[need], collapse = "; "))
    if (ok_files) {
      r_s <- readr::read_csv(paths[["scores"]], show_col_types = FALSE, progress = FALSE)
      r_a <- readr::read_csv(paths[["agreement"]], show_col_types = FALSE, progress = FALSE)
      r_l <- readr::read_csv(paths[["loo_car"]], show_col_types = FALSE, progress = FALSE)
      add("导出回读：scores = 228 行、agreement = 15 行、loo_car = 38 行",
          nrow(r_s) == 228L && nrow(r_a) == 15L && nrow(r_l) == 38L,
          sprintf("%d / %d / %d", nrow(r_s), nrow(r_a), nrow(r_l)))
      add("导出回读：scores 中主口径 38 行 score 与内存一致（max|Δ| < 1e-9）",
          { rp <- r_s[r_s$is_primary, , drop = FALSE]
            mp <- match(rp$Model, sc$Model[sc$is_primary])
            max(abs(rp$score - sc$score[sc$is_primary][mp])) < 1e-9 },
          "")
    }
    if ("figure_ranking" %in% names(paths)) {
      f <- paths[["figure_ranking"]]
      add("主图 pool_sensitivity.png 存在且非空（>50KB）",
          file.exists(f) && isTRUE(file.info(f)$size > 50000),
          sprintf("size = %s bytes", if (file.exists(f)) format(file.info(f)$size, big.mark = ",") else "missing"))
    }
    if ("figure_resolution" %in% names(paths)) {
      f <- paths[["figure_resolution"]]
      add("附图 pool_sensitivity_resolution.png 存在且非空（>30KB）",
          file.exists(f) && isTRUE(file.info(f)$size > 30000),
          sprintf("size = %s bytes", if (file.exists(f)) format(file.info(f)$size, big.mark = ",") else "missing"))
    }
  }

  out <- dplyr::bind_rows(checks)
  n_fail <- sum(!out$pass)

  if (isTRUE(verbose)) {
    cat("\n============== 基准池 × 权重基准敏感性：冒烟测试 ==============\n")
    for (i in seq_len(nrow(out))) {
      cat(sprintf("[%s] %s%s\n", ifelse(out$pass[i], "PASS", "FAIL"), out$check[i],
                  if (nzchar(out$detail[i])) paste0("  — ", out$detail[i]) else ""))
    }
    cat(sprintf("---- 共 %d 项：通过 %d，失败 %d ----\n", nrow(out), sum(out$pass), n_fail))
  }
  if (n_fail > 0L && isTRUE(stop_on_fail)) {
    stop("基准池 × 权重基准敏感性冒烟测试失败：", n_fail, " 项未通过。", call. = FALSE)
  }
  out
}

# =====================================================================
# 图形
# =====================================================================
.ps_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1.5),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size - 1.2),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = base_size - 1.0, face = "bold"),
      legend.text = ggplot2::element_text(size = base_size - 1.5),
      axis.text = ggplot2::element_text(colour = "grey20"),
      plot.margin = ggplot2::margin(6, 10, 4, 6)
    )
}

# 主图：A 哑铃/名次范围 + B 范围条 + C 平行坐标
.ps_make_ranking_figure <- function(res) {
  sc <- res$scores
  rs <- res$summary$rank_sensitivity
  grid <- res$summary$spec_grid
  top5 <- res$summary$top_sensitive
  spec_levels <- grid$spec
  primary_id <- grid$spec[grid$is_primary][1]
  pools <- unique(grid$pool)
  bases <- unique(grid$basis)
  n <- nrow(rs)
  ord_models <- rs$Model[order(rs$primary_rank)]
  top5_models <- as.character(top5$Model)

  d <- sc
  d$spec <- factor(d$spec, levels = spec_levels)
  d$pool <- factor(d$pool, levels = pools)
  d$basis <- factor(d$basis, levels = bases)
  d$Model <- factor(d$Model, levels = rev(ord_models))
  d$highlight <- as.character(d$Model) %in% top5_models

  seg <- d %>%
    dplyr::group_by(Model) %>%
    dplyr::summarise(lo = min(rank), hi = max(rank), .groups = "drop")

  pool_cols <- c(all = "#2E86AB", perf = "#C73E1D", era = "#6A994E")[pools]
  basis_shapes <- c(minmax = 16, percentile = 17)[bases]
  x_breaks <- sort(unique(c(1L, seq(5L, n, by = 5L), n)))

  pA <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = seg,
      ggplot2::aes(x = lo, xend = hi, y = Model, yend = Model),
      colour = "grey80", linewidth = 0.85, lineend = "round"
    ) +
    ggplot2::geom_point(
      data = d,
      ggplot2::aes(x = rank, y = Model, colour = pool, shape = basis),
      size = 2.2, alpha = 0.92
    ) +
    ggplot2::geom_point(
      data = d[d$is_primary, , drop = FALSE],
      ggplot2::aes(x = rank, y = Model),
      shape = 21, size = 4.1, stroke = 1.0, colour = "black", fill = NA
    ) +
    ggplot2::scale_colour_manual(values = pool_cols, breaks = pools, name = "Pool") +
    ggplot2::scale_shape_manual(values = basis_shapes, breaks = bases, name = "Weight basis") +
    ggplot2::scale_x_continuous(
      limits = c(0.3, n + 0.7), breaks = x_breaks,
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(
      title = "A  Rank range across the six specifications",
      subtitle = "one row per car, sorted by primary rank; each point is one spec",
      x = "Rank (1 = best)", y = NULL
    ) +
    .ps_theme(10.5) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 8.2, colour = "grey15"))

  rr <- rs
  rr$Model <- factor(rr$Model, levels = rev(ord_models))
  rr$highlight <- as.character(rr$Model) %in% top5_models
  pB <- ggplot2::ggplot(rr, ggplot2::aes(x = rank_range, y = Model)) +
    ggplot2::geom_col(ggplot2::aes(fill = highlight), width = 0.62, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = rank_range), hjust = -0.2,
                       size = 2.75, colour = "grey25") +
    ggplot2::scale_fill_manual(values = c("FALSE" = "grey82", "TRUE" = "#B2182B")) +
    ggplot2::scale_x_continuous(
      limits = c(0, max(rr$rank_range) * 1.32),
      expand = ggplot2::expansion(mult = c(0, 0.01))
    ) +
    ggplot2::labs(
      title = "B  Rank range", subtitle = "red = top-5 (range; sd tie-break)",
      x = "max - min rank", y = NULL
    ) +
    .ps_theme(10) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "grey91", linewidth = 0.3),
      plot.title = ggplot2::element_text(face = "bold", size = 11),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = 8.2)
    )

  spec_axis <- stats::setNames(
    ifelse(grid$is_primary,
           paste0(grid$pool, "\n", grid$basis, " *"),
           paste0(grid$pool, "\n", grid$basis)),
    grid$spec
  )
  high_cols <- c("#B2182B", "#2166AC", "#1B7837", "#E08214", "#762A83")
  names(high_cols) <- top5_models
  dh <- d[d$highlight, , drop = FALSE]
  dn <- d[!d$highlight, , drop = FALSE]
  pC <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = dn, ggplot2::aes(x = spec, y = rank, group = Model),
      colour = "grey76", alpha = 0.45, linewidth = 0.32
    ) +
    ggplot2::geom_line(
      data = dh, ggplot2::aes(x = spec, y = rank, group = Model, colour = Model),
      linewidth = 0.85, alpha = 0.95
    ) +
    ggplot2::geom_point(
      data = dh, ggplot2::aes(x = spec, y = rank, colour = Model), size = 1.55
    ) +
    ggplot2::geom_vline(
      xintercept = match(primary_id, spec_levels),
      linetype = "dashed", colour = "grey25", linewidth = 0.35
    ) +
    ggplot2::scale_colour_manual(values = high_cols, breaks = top5_models, name = NULL) +
    ggplot2::scale_x_discrete(labels = spec_axis, drop = FALSE) +
    ggplot2::scale_y_reverse(
      breaks = x_breaks, limits = c(n + 0.8, 0.2),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(
      title = "C  Parallel coordinates: rank by spec",
      subtitle = "grey = all cars; coloured = the 5 most sensitive; dashed = primary",
      x = NULL, y = "Rank (1 = best)"
    ) +
    .ps_theme(10.5) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = 7.8, lineheight = 0.9),
      panel.grid.major.x = ggplot2::element_line(colour = "grey91", linewidth = 0.3),
      panel.grid.major.y = ggplot2::element_line(colour = "grey91", linewidth = 0.3),
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 8.0),
      legend.key.height = ggplot2::unit(0.32, "cm")
    ) +
    ggplot2::guides(colour = ggplot2::guide_legend(
      nrow = 2, byrow = TRUE,
      override.aes = list(linewidth = 0.8, size = 1.8)
    ))

  vs <- res$agreement[res$agreement$comparison == "vs_primary", , drop = FALSE]
  subtitle <- sprintf(
    "6 scoring specs = 3 external pools \u00d7 2 weight bases; primary = %s \u00d7 %s (black ring / dashed line).",
    res$primary$pool, res$primary$basis
  )
  caption <- paste0(
    "Pool n: all = ", .ps_comma(res$summary$pool_sizes[["all"]]),
    ", perf = ", .ps_comma(res$summary$pool_sizes[["perf"]]),
    ", era = ", .ps_comma(res$summary$pool_sizes[["era"]]), ".  ",
    "Spearman rho vs primary: ", sprintf("%.3f", min(vs$spearman)), "-", sprintf("%.3f", max(vs$spearman)),
    "; mean |delta rank|: ", sprintf("%.2f", min(vs$mean_abs_delta_rank)), "-", sprintf("%.2f", max(vs$mean_abs_delta_rank)),
    "; Top-10 overlap: ", sprintf("%.0f", 100 * min(vs$top10_overlap)), "%-", sprintf("%.0f", 100 * max(vs$top10_overlap)), "%; ",
    "Cohen's kappa: ", sprintf("%.3f", min(vs$cohen_kappa)), "-", sprintf("%.3f", max(vs$cohen_kappa)), ".\n",
    "Full statistics: output/tables/pool_sensitivity_agreement.csv; per-car detail: pool_sensitivity_scores.csv."
  )

  patchwork::wrap_plots(pA, pB, pC, nrow = 1) +
    patchwork::plot_layout(widths = c(6.3, 1.35, 5.35), guides = "collect") +
    patchwork::plot_annotation(
      title = "Benchmark pool \u00d7 weight-basis sensitivity of the 38-car ranking",
      subtitle = subtitle,
      caption = caption,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(colour = "grey30", size = 10),
        plot.caption = ggplot2::element_text(colour = "grey35", size = 8.5, hjust = 0, lineheight = 1.1),
        plot.margin = ggplot2::margin(10, 14, 8, 10),
        legend.position = "bottom"
      )
    )
}

# 附图：三种池下我们 38 辆车的百分位分布（步长 vs 实际区分度）
.ps_make_resolution_figure <- function(res) {
  pct <- res$summary$pct_long
  rsum <- res$summary$resolution_summary
  resl <- res$summary$resolution
  pools <- unique(resl$pool)
  pool_n <- stats::setNames(resl$pool_n_total[match(pools, resl$pool)], pools)
  facet_lab <- stats::setNames(
    sprintf("%s  (pool n = %s)", pools,
            vapply(pools, function(p) .ps_comma(pool_n[[p]]), character(1))),
    pools
  )
  pct$pool <- factor(pct$pool, levels = pools)
  pct$pool_f <- factor(pct$pool, levels = pools, labels = unname(facet_lab[pools]))
  pct$metric <- factor(pct$metric, levels = rev(CFG$core_metrics))
  pool_fill <- c(all = "#2E86AB", perf = "#C73E1D", era = "#6A994E")[pools]
  metric_lab <- c(
    hp = "hp (PS)", torque = "torque (Nm)", maxsp = "top speed (km/h)",
    spup = "0-100 km/h (s, reversed)", weight = "weight (kg, reversed)"
  )
  g <- function(pool, col) rsum[[col]][match(pool, rsum$pool)]
  cap <- paste0(
    "Discrete percentile step = 100 / n_available (mean over 5 metrics): all ", sprintf("%.4f", g("all", "mean_step_pp")),
    " pp, perf ", sprintf("%.4f", g("perf", "mean_step_pp")), " pp, era ", sprintf("%.4f", g("era", "mean_step_pp")), " pp.  ",
    "Mean share of our car \u00d7 metric percentiles >= 95: all ", sprintf("%.0f", 100 * g("all", "mean_share_ge95")),
    "%, perf ", sprintf("%.0f", 100 * g("perf", "mean_share_ge95")), "%, era ", sprintf("%.0f", 100 * g("era", "mean_share_ge95")), "%.  ",
    "Mean IQR of our 38 cars' percentiles: all ", sprintf("%.1f", g("all", "mean_our_iqr")),
    " pp, perf ", sprintf("%.1f", g("perf", "mean_our_iqr")), " pp, era ", sprintf("%.1f", g("era", "mean_our_iqr")), " pp.\n",
    "Larger n gives a finer step, but the all/era pools compress our cars against the 100 ceiling; the perf pool gives the widest effective spread. Metric-specific n: pool_sensitivity_resolution.csv."
  )
  cap <- paste(strwrap(cap, width = 150), collapse = "\n")

  ggplot2::ggplot(pct, ggplot2::aes(x = pct, y = metric)) +
    ggplot2::geom_vline(xintercept = 95, linetype = "dashed", colour = "grey45", linewidth = 0.35) +
    ggplot2::geom_boxplot(
      ggplot2::aes(fill = pool), width = 0.55, alpha = 0.18,
      outlier.shape = NA, colour = "grey35", linewidth = 0.35, show.legend = FALSE
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(colour = pool), height = 0.13, width = 0,
      size = 1.05, alpha = 0.72, show.legend = FALSE
    ) +
    ggplot2::facet_wrap(~pool_f, nrow = 1) +
    ggplot2::scale_fill_manual(values = pool_fill) +
    ggplot2::scale_colour_manual(values = pool_fill) +
    ggplot2::scale_x_continuous(
      limits = c(0, 100), breaks = seq(0, 100, by = 20),
      expand = ggplot2::expansion(mult = c(0.01, 0.01))
    ) +
    ggplot2::scale_y_discrete(labels = metric_lab) +
    ggplot2::labs(
      title = "Percentile resolution and effective discrimination across the three benchmark pools",
      subtitle = "Each point = one of our 38 cars' external percentile for a metric (higher = better); box = IQR; dashed = 95th percentile.",
      x = "External percentile (0-100; higher = better)", y = NULL,
      caption = cap
    ) +
    .ps_theme(11) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      panel.grid.major.x = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", size = 10),
      plot.caption = ggplot2::element_text(colour = "grey35", size = 8.6, hjust = 0, lineheight = 1.1)
    )
}

# =====================================================================
# 导出
# =====================================================================
export_pool_sensitivity <- function(res,
                                    tables_dir = CFG$paths$tables,
                                    figures_dir = CFG$paths$figures,
                                    make_figures = TRUE) {
  required <- c("scores", "agreement", "loo_car", "primary", "summary")
  if (!all(required %in% names(res))) {
    stop("export_pool_sensitivity：res 缺少字段 ", paste(setdiff(required, names(res)), collapse = ", "))
  }
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  put <- function(x, key) {
    p <- file.path(tables_dir, paste0("pool_sensitivity_", key, ".csv"))
    readr::write_csv(x, p, na = "")
    paths[[key]] <<- p
    invisible(p)
  }

  put(res$scores, "scores")
  put(res$agreement, "agreement")
  put(res$loo_car, "loo_car")
  put(res$summary$score_table, "summary")
  put(res$summary$weights, "weights")
  put(res$summary$dispersion, "dispersion")
  put(res$summary$resolution, "resolution")
  put(res$summary$rank_sensitivity, "rank_stability")
  put(res$summary$top5, "top5")
  put(res$summary$loo_runs, "loo_runs")
  if (!is.null(res$summary$checks)) put(res$summary$checks, "checks")

  if (isTRUE(make_figures)) {
    f1 <- file.path(figures_dir, "pool_sensitivity.png")
    ggplot2::ggsave(filename = f1, plot = .ps_make_ranking_figure(res),
                    width = 15.5, height = 11.2, dpi = 300, bg = "white", limitsize = FALSE)
    paths[["figure_ranking"]] <- f1

    f2 <- file.path(figures_dir, "pool_sensitivity_resolution.png")
    ggplot2::ggsave(filename = f2, plot = .ps_make_resolution_figure(res),
                    width = 15, height = 6.6, dpi = 300, bg = "white", limitsize = FALSE)
    paths[["figure_resolution"]] <- f2
  }

  .log("已导出 pool sensitivity：", length(paths), " 个文件 -> ", tables_dir,
       " / ", figures_dir)
  invisible(paths)
}

# =====================================================================
# 直接运行：计算 → 导出 → 冒烟测试（含与 scores_final.csv 回归）
# =====================================================================
if (sys.nframe() == 0L) {
  .require_pool_deps()
  .log("10_pool_sensitivity.R — 基准池 × 权重基准敏感性分析")
  cars <- load_our_cars(verbose = FALSE)
  res <- run_pool_sensitivity(cars, verbose = TRUE)
  paths <- export_pool_sensitivity(res)
  chk <- run_pool_sensitivity_smoke_tests(res, paths = paths, verbose = TRUE)
  res$summary$checks <- chk
  chk_path <- file.path(CFG$paths$tables, "pool_sensitivity_checks.csv")
  readr::write_csv(chk, chk_path, na = "")
  .log("冒烟测试通过 ", sum(chk$pass), "/", nrow(chk), "；明细：", chk_path)

  cat("\n---- 与主口径（perf + minmax）的一致性 ----\n")
  print(as.data.frame(res$agreement[res$agreement$comparison == "vs_primary",
    c("spec_b", "spearman", "kendall", "mean_abs_delta_rank", "max_abs_delta_rank",
      "n_shift_ge3", "top5_overlap", "top10_overlap", "grade_agreement", "cohen_kappa")]),
    row.names = FALSE)
  cat("\n---- 跨口径名次波动最大的前 5 辆 ----\n")
  print(as.data.frame(res$summary$top_sensitive), row.names = FALSE)
  cat("\n---- 结论摘要 ----\n")
  for (x in res$summary$takeaways) cat("- ", x, "\n", sep = "")
  invisible(res)
}
