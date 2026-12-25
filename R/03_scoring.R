# =====================================================================
# 03_scoring.R — 多方法评分与分级（系统核心）
# ---------------------------------------------------------------------
# 评分口径（用户已确认）：
#   * 全部 38 辆纳入；
#   * 外部百分位校准：每个核心指标先换算成"在外部性能车池中的百分位"，
#     使 0-100 分具备绝对意义，而非样本内相对分；
#   * 制动（bkmr）口径跨库不可比，只做内部百分位，仅进入 s_full；
#   * 最终分 = 稳健集成权重 × 外部百分位；分级 3 档。
#
# 权重来源（四法集成，规避单一权重方法的主观性）：
#   等权 / 熵权法 / CRITIC / AHP —— 四者归一化后取平均作为最终权重。
#   CRITIC 显式惩罚指标冗余（hp/torque/maxsp 高度相关），
#   因此集成权重天然会压低重复计分。
#
# 对照方法（不进入最终分，仅作交叉验证）：
#   PCA PC1（**符号由数据驱动确定**，修复旧报告"假设方向"缺陷）
#   TOPSIS 贴近度
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 依赖 02_external.R
# ---------------------------------------------------------------------
.require_external <- function() {
  if (!exists("load_external_cars", mode = "function") ||
      !exists("build_benchmark_pool", mode = "function")) {
    f <- file.path(CFG$root, "R", "02_external.R")
    if (!file.exists(f)) stop("缺少 R/02_external.R：外部数据模块尚未就绪。")
    source(f)
  }
  invisible(TRUE)
}

.metric_direction <- function(metric) {
  d <- CFG$metrics$direction[match(metric, CFG$metrics$var)]
  if (length(d) != 1 || is.na(d)) stop("未注册的指标：", metric)
  d
}

# ---------------------------------------------------------------------
# 百分位定义（与 02_external$metric_percentile 同口径，此处为自包含实现）
#   pct = 100 * ( #{pool < v} + 0.5 * #{pool == v} ) / n_pool
#   direction == "lower" 时返回 100 - pct（保证"越大越好"）
# ---------------------------------------------------------------------
.empirical_percentile <- function(values, pool_values, direction = "higher") {
  pv <- pool_values[!is.na(pool_values)]
  n  <- length(pv)
  if (n == 0) stop("基准池为空，无法计算百分位")
  pvs <- sort(pv)
  vapply(values, function(v) {
    if (is.na(v)) return(NA_real_)
    less <- findInterval(v, pvs, left.open = TRUE)   # #{pv < v}
    eq   <- sum(pv == v)
    p    <- 100 * (less + 0.5 * eq) / n
    if (direction == "lower") p <- 100 - p
    p
  }, numeric(1), USE.NAMES = FALSE)
}

# ---------------------------------------------------------------------
# 1. 百分位矩阵
# ---------------------------------------------------------------------
build_percentile_matrix <- function(cars, pool = CFG$benchmark$primary,
                                    metrics = CFG$core_metrics) {
  .require_external()
  pool_df <- build_benchmark_pool(pool)
  pct <- list()
  pool_n <- integer(length(metrics))
  names(pool_n) <- metrics
  for (m in metrics) {
    if (!m %in% names(pool_df)) stop("基准池缺少指标列：", m)
    pct[[m]] <- .empirical_percentile(cars[[m]], pool_df[[m]], .metric_direction(m))
    pool_n[m] <- sum(!is.na(pool_df[[m]]))
  }
  list(
    pct    = as_tibble(pct),
    pool   = pool,
    pool_n = pool_n,
    pool_df = pool_df
  )
}

# 内部百分位（用于 bkmr 等仅内部可比的指标）
internal_percentile <- function(values, direction = "higher") {
  .empirical_percentile(values, values, direction)
}

# ---------------------------------------------------------------------
# 2. 权重方法
# ---------------------------------------------------------------------
weights_equal <- function(metrics) {
  w <- rep(1 / length(metrics), length(metrics))
  names(w) <- metrics
  w
}

weights_entropy <- function(P) {
  X <- as.matrix(P)
  X[is.na(X)] <- 0
  cs <- colSums(X)
  zero_cols <- cs <= 0
  if (all(zero_cols)) return(weights_equal(colnames(X)))
  p <- matrix(0, nrow = nrow(X), ncol = ncol(X))
  if (any(!zero_cols)) {
    p[, !zero_cols] <- sweep(X[, !zero_cols, drop = FALSE], 2, cs[!zero_cols], "/")
  }
  k  <- 1 / log(nrow(X))
  pl <- ifelse(p > 0, p * log(p), 0)
  E  <- -k * colSums(pl)
  E[zero_cols] <- 1          # 全零列无信息量：熵记为 1 ⟹ 权重 0
  d  <- pmax(1 - E, 0)
  if (sum(d) <= 0) return(weights_equal(colnames(X)))
  w <- d / sum(d)
  names(w) <- colnames(X)
  w
}

weights_critic <- function(P) {
  X <- as.matrix(P)
  for (j in seq_len(ncol(X))) {
    if (anyNA(X[, j])) X[is.na(X[, j]), j] <- median(X[, j], na.rm = TRUE)
  }
  s <- apply(X, 2, sd)
  R <- suppressWarnings(cor(X))
  R[is.na(R)] <- 0
  C <- s * colSums(1 - R)
  if (sum(C) <= 0) return(weights_equal(colnames(X)))
  w <- C / sum(C)
  names(w) <- colnames(X)
  w
}

# AHP 默认判断矩阵（Saaty 1-9 标度）
#   排序依据（写在报告里的理由）：
#     spup   0-100 加速：动力、重量、传动效率的综合体现，最直接反映综合性能
#     weight 整备质量：轻量化同时改善加速与操控
#     hp     最大功率：动力储备
#     maxsp  最高车速：受空气动力学限制，参考价值相对较低
#     torque 最大扭矩：与 hp 高度相关，存在重复计分
AHP_DEFAULT <- matrix(
  c(1,   2,   3,   4,   3,
    1/2, 1,   2,   3,   2,
    1/3, 1/2, 1,   2,   2,
    1/4, 1/3, 1/2, 1,   1,
    1/3, 1/2, 1/2, 1,   1),
  nrow = 5, byrow = TRUE,
  dimnames = list(c("spup", "weight", "hp", "maxsp", "torque"),
                  c("spup", "weight", "hp", "maxsp", "torque"))
)

RI_TABLE <- c(1, 0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49)

weights_ahp <- function(metrics = CFG$core_metrics, A = NULL, verbose = TRUE) {
  if (is.null(A)) {
    if (!all(metrics %in% rownames(AHP_DEFAULT))) {
      stop("AHP 默认矩阵不覆盖指标：", paste(setdiff(metrics, rownames(AHP_DEFAULT)), collapse = ", "),
           "；请通过 A 参数传入自定义判断矩阵")
    }
    A <- AHP_DEFAULT[metrics, metrics]
  }
  n <- nrow(A)
  # 主特征向量法
  eig <- eigen(A)
  w   <- Re(eig$vectors[, 1])
  w   <- abs(w) / sum(abs(w))
  lam <- Re(eig$values[1])
  CI  <- (lam - n) / (n - 1)
  RI  <- RI_TABLE[n]
  CR  <- if (RI > 0) CI / RI else NA_real_
  names(w) <- colnames(A)
  if (verbose && !is.na(CR) && CR > 0.10) {
    warning(sprintf("AHP 一致性比率 CR = %.3f > 0.10，判断矩阵不一致，请检查。", CR))
  }
  attr(w, "CR") <- CR
  attr(w, "lambda_max") <- lam
  w
}

# ---------------------------------------------------------------------
# 权重计算基准（用户决策 2026-12-24）
# ---------------------------------------------------------------------
# "minmax"     ：在 min-max 归一化的原始值上算熵权/CRITIC —— 教科书用法，权重最均衡
#                （实测 weight 22.6%，各指标 15–22%）
# "percentile" ：在外部百分位矩阵上算 —— 会把整备质量推到 33.7%，
#                留一指标显示去掉 weight 平均名次变动 6.8 位（最大 20 位），单指标主导
# 实测两种基准的排名 Spearman = 0.941，Top3 完全一致。
.weight_basis <- function() {
  if (!is.null(CFG$scoring$weight_basis)) CFG$scoring$weight_basis else "minmax"
}

.minmax_matrix <- function(cars, metrics) {
  X <- as.matrix(cars[, metrics])
  for (m in metrics) if (.metric_direction(m) == "lower") X[, m] <- -X[, m]
  for (j in seq_along(metrics)) {
    z  <- X[, j]
    lo <- min(z, na.rm = TRUE); hi <- max(z, na.rm = TRUE)
    X[, j] <- if (hi > lo) 100 * (z - lo) / (hi - lo) else rep(50, length(z))
  }
  colnames(X) <- metrics
  as.data.frame(X)
}

# 四法集成权重
weights_ensemble <- function(P, metrics = colnames(P),
                             basis = .weight_basis(), cars = NULL,
                             verbose = TRUE) {
  w_eq <- weights_equal(metrics)

  if (identical(basis, "minmax")) {
    if (is.null(cars)) stop("basis = 'minmax' 需要传入 cars 以计算 min-max 归一化原始值")
    W_basis <- .minmax_matrix(cars, metrics)
  } else if (identical(basis, "percentile")) {
    W_basis <- as.data.frame(P[, metrics])
  } else {
    stop("未知的权重基准：", basis, "；可用：minmax / percentile")
  }

  w_en <- weights_entropy(W_basis)
  w_cr <- weights_critic(W_basis)
  w_ah <- weights_ahp(metrics, verbose = verbose)
  W <- rbind(equal = w_eq[metrics], entropy = w_en[metrics],
             critic = w_cr[metrics], ahp = as.numeric(w_ah[metrics]))
  colnames(W) <- metrics
  w_final <- colMeans(W)
  w_final <- w_final / sum(w_final)
  list(
    weights = w_final,
    by_method = as_tibble(W, rownames = "method"),
    ahp_CR = attr(w_ah, "CR"),
    basis = basis
  )
}

# ---------------------------------------------------------------------
# 3. 各方法得分
# ---------------------------------------------------------------------
score_weighted <- function(P, w) {
  X <- as.matrix(P[, names(w)])
  as.numeric(X %*% w)
}

score_topsis <- function(P, w) {
  X <- as.matrix(P[, names(w)])
  for (j in seq_len(ncol(X))) {
    if (anyNA(X[, j])) X[is.na(X[, j]), j] <- median(X[, j], na.rm = TRUE)
  }
  nrm <- sqrt(colSums(X^2))
  if (any(nrm == 0)) stop("TOPSIS：存在全零列")
  Xn <- sweep(X, 2, nrm, "/")
  Xw <- sweep(Xn, 2, w, "*")
  best  <- apply(Xw, 2, max)
  worst <- apply(Xw, 2, min)
  d_best  <- sqrt(rowSums(sweep(Xw, 2, best,  "-")^2))
  d_worst <- sqrt(rowSums(sweep(Xw, 2, worst, "-")^2))
  100 * d_worst / (d_best + d_worst)
}

score_pca <- function(cars, metrics = CFG$core_metrics, ref_score = NULL) {
  X <- as.matrix(cars[, metrics])
  for (m in metrics) if (.metric_direction(m) == "lower") X[, m] <- -X[, m]
  X <- scale(X)
  pca <- prcomp(X, center = FALSE, scale. = FALSE)
  pc1 <- pca$x[, 1]
  var_exp <- summary(pca)$importance[2, ]
  # 数据驱动定向：与参考综合分正相关即为正向（修复旧报告"假设方向"的缺陷）
  flipped <- FALSE
  if (!is.null(ref_score)) {
    cc <- suppressWarnings(cor(pc1, ref_score, use = "complete.obs"))
    if (!is.na(cc) && cc < 0) { pc1 <- -pc1; flipped <- TRUE }
  }
  rng <- range(pc1)
  s <- if (diff(rng) > 0) 100 * (pc1 - rng[1]) / diff(rng) else rep(50, length(pc1))
  list(
    score        = as.numeric(s),
    var_explained = var_exp,
    loadings     = pca$rotation[, 1],
    flipped      = flipped,
    pca          = pca
  )
}

# ---------------------------------------------------------------------
# 4. 分级切点
# ---------------------------------------------------------------------
determine_grade_cutpoints <- function(score, k = CFG$grade$k, seed = CFG$seed) {
  stopifnot(!anyNA(score))
  set.seed(seed)
  km <- kmeans(score, centers = k, nstart = 50)
  centers <- sort(km$centers[, 1])
  cut_km <- c(-Inf, (centers[-k] + centers[-1]) / 2, Inf)

  q <- seq(0, 1, length.out = k + 1)
  cut_q <- c(-Inf, as.numeric(quantile(score, probs = q[-c(1, k + 1)])), Inf)

  sil <- function(cuts) {
    g <- cut(score, breaks = cuts, labels = FALSE, include.lowest = TRUE)
    if (length(unique(g)) < 2) return(NA_real_)
    mean(cluster::silhouette(g, dist(score))[, "sil_width"])
  }
  sil_km <- sil(cut_km); sil_q <- sil(cut_q)

  use_km <- !is.na(sil_km) && (is.na(sil_q) || sil_km >= sil_q)
  list(
    cuts        = if (use_km) cut_km else cut_q,
    method      = if (use_km) "kmeans_1d" else "quantile",
    cut_kmeans  = cut_km,
    cut_quantile = cut_q,
    sil_kmeans  = sil_km,
    sil_quantile = sil_q
  )
}

assign_grade <- function(score, cuts, labels = CFG$grade$labels) {
  factor(cut(score, breaks = cuts, labels = labels, include.lowest = TRUE),
         levels = labels)
}

# ---------------------------------------------------------------------
# 5. 主函数：计算全部得分
# ---------------------------------------------------------------------
compute_scores <- function(cars, pool = CFG$benchmark$primary,
                           weight_basis = .weight_basis(),
                           verbose = TRUE) {
  .require_external()
  if (verbose) .log("开始评分：基准池 = ", pool, "；权重基准 = ", weight_basis)

  pm <- build_percentile_matrix(cars, pool = pool, metrics = CFG$core_metrics)
  P  <- pm$pct
  metrics <- CFG$core_metrics

  # --- 权重 ---
  ens <- weights_ensemble(P, metrics = metrics, basis = weight_basis,
                          cars = cars, verbose = verbose)
  w   <- ens$weights
  if (verbose) {
    .log("集成权重：", paste(sprintf("%s=%.3f", names(w), w), collapse = "，"))
    .log("AHP 一致性比率 CR = ", sprintf("%.3f", ens$ahp_CR))
  }

  # --- 各方法得分（熵权/CRITIC 与集成权重使用同一基准矩阵）---
  W_basis <- if (identical(weight_basis, "minmax")) {
    .minmax_matrix(cars, metrics)
  } else {
    as.data.frame(P[, metrics])
  }
  s_equal   <- score_weighted(P, weights_equal(metrics))
  s_entropy <- score_weighted(P, weights_entropy(W_basis)[metrics])
  s_critic  <- score_weighted(P, weights_critic(W_basis)[metrics])
  s_ahp     <- score_weighted(P, weights_ahp(metrics, verbose = FALSE)[metrics])
  s_topsis  <- score_topsis(P, w)
  pca_res   <- score_pca(cars, metrics = metrics, ref_score = s_equal)
  s_pca     <- pca_res$score

  # --- 最终分（集成权重 × 外部百分位）---
  score_final <- score_weighted(P, w)

  # --- 含制动的完整分 ---
  pct_bkmr <- internal_percentile(cars$bkmr, .metric_direction("bkmr"))
  w_full <- c(w, bkmr = mean(w))
  w_full <- w_full / sum(w_full)
  P_full <- P %>% mutate(bkmr = pct_bkmr)
  s_full <- score_weighted(P_full, w_full)          # bkmr 缺失则 NA

  # --- 分级 ---
  gc <- determine_grade_cutpoints(score_final)
  grade <- assign_grade(score_final, gc$cuts)
  if (verbose) {
    .log("分级方法 = ", gc$method,
         "；轮廓系数 kmeans=", sprintf("%.3f", gc$sil_kmeans),
         "，分位数=", sprintf("%.3f", gc$sil_quantile))
    .log("PCA PC1 解释方差 = ", sprintf("%.1f%%", 100 * pca_res$var_explained[1]),
         "；方向翻转 = ", pca_res$flipped)
  }

  out <- tibble(
    Model        = cars$Model,
    category     = cars$category,
    level        = cars$level,
    level_source = cars$level_source,
    hp           = cars$hp,
    torque       = cars$torque,
    maxsp        = cars$maxsp,
    spup         = cars$spup,
    weight       = cars$weight,
    bkmr         = cars$bkmr
  ) %>%
    bind_cols(
      P %>% rename_with(~ paste0("pct_", .x)),
      tibble(
        pct_bkmr = pct_bkmr,
        s_equal  = s_equal,
        s_entropy = s_entropy,
        s_critic = s_critic,
        s_topsis = s_topsis,
        s_pca    = s_pca,
        s_ahp    = s_ahp,
        s_full   = s_full,
        score    = score_final
      )
    ) %>%
    mutate(
      rank      = as.integer(rank(-score, ties.method = "min")),
      # 稳健性区间由 04_robustness.R 填充；此处留占位以固定 schema
      ci_low        = NA_real_,   # 名次置信区间（1-38 尺度）
      ci_high       = NA_real_,
      score_ci_low  = NA_real_,   # 综合分置信区间（0-100 尺度）
      score_ci_high = NA_real_,
      grade     = grade,
      cluster   = NA_integer_,
      p_sportscar = NA_real_,
      lap_nurburgring_pred = NA_real_,
      lap_topgear_pred     = NA_real_,
      lap_lightning_pred   = NA_real_
    ) %>%
    arrange(rank)

  attr(out, "weights")      <- ens
  attr(out, "weight_basis") <- weight_basis
  attr(out, "grade_cuts")   <- gc
  attr(out, "pca")          <- pca_res
  attr(out, "pool_info")    <- list(pool = pool, pool_n = pm$pool_n)
  # 注意：out 已按 rank 升序排列，而 P 保持**原始 cars 行序**。
  # 这里显式记录 P 的行序，避免下游误把 attr 与 out 的行混用（实测错位误差达 39.65）。
  # 04_robustness.R 依赖"P 为 cars 行序"这一约定，故 attr 本身不改动；
  # 需要按 score_tbl 行序对齐时请用 aligned_percentile_matrix()。
  attr(out, "percentile_matrix")       <- P
  attr(out, "percentile_matrix_order") <- cars$Model
  out
}

# ---------------------------------------------------------------------
# 6. 方法一致性（交叉验证）
# ---------------------------------------------------------------------
method_agreement <- function(score_tbl) {
  cols <- c("s_equal", "s_entropy", "s_critic", "s_topsis", "s_pca", "s_ahp", "score")
  X <- score_tbl %>% select(all_of(cols))
  list(
    spearman = suppressWarnings(cor(X, method = "spearman", use = "pairwise.complete.obs")),
    kendall  = suppressWarnings(cor(X, method = "kendall",  use = "pairwise.complete.obs")),
    rank_agreement = map_dfr(cols, function(a) {
      map_dfr(cols, function(b) {
        tibble(method_a = a, method_b = b,
               spearman = suppressWarnings(cor(X[[a]], X[[b]], method = "spearman", use = "complete.obs")),
               kendall  = suppressWarnings(cor(X[[a]], X[[b]], method = "kendall",  use = "complete.obs")))
      })
    })
  )
}

# ---------------------------------------------------------------------
# 8. 百分位矩阵对齐辅助（**下游务必使用**）
# ---------------------------------------------------------------------
# 背景（重要，2026-12-25 实测确认）：
#   compute_scores() 的输出按 rank 升序排列，而
#   attr(score_tbl, "percentile_matrix") 保持**原始 cars 行序**。
#   直接把 attr 与 score_tbl 的行混用会严重错位：
#   实测 score 最大误差 39.65，排名完全不一致。
#   04_robustness.R 依赖"attr 为 cars 行序"这一约定，故 attr 本身保持不变，
#   由本函数提供按 score_tbl 行序对齐的矩阵。
aligned_percentile_matrix <- function(score_tbl) {
  cols <- paste0("pct_", CFG$core_metrics)
  if (all(cols %in% names(score_tbl))) {
    # 最稳妥：直接用 score_tbl 自带的 pct_* 列（已按 Model 对齐）
    return(score_tbl[, cols])
  }
  P   <- attr(score_tbl, "percentile_matrix")
  ord <- attr(score_tbl, "percentile_matrix_order")
  if (is.null(P))   stop("score_tbl 既无 pct_* 列，也无 percentile_matrix 属性")
  if (is.null(ord)) stop("缺少 percentile_matrix_order 属性，无法安全对齐")
  idx <- match(score_tbl$Model, ord)
  if (anyNA(idx)) stop("百分位矩阵与评分表车型不匹配")
  out <- P[idx, , drop = FALSE]
  names(out) <- paste0("pct_", names(out))
  out
}

# ---------------------------------------------------------------------
# 9. 导出
# ---------------------------------------------------------------------
export_scores <- function(score_tbl, path = file.path(CFG$paths$tables, "scores.csv")) {
  readr::write_csv(score_tbl, path, na = "")
  .log("已导出评分表：", path, "（", nrow(score_tbl), " 行 × ", ncol(score_tbl), " 列）")
  invisible(path)
}

if (sys.nframe() == 0L) {
  cars <- load_our_cars()
  st <- compute_scores(cars)
  print(st %>% select(Model, level, score, rank, grade) %>% head(15), n = 15)
  export_scores(st)
}
