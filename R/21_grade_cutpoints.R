# =====================================================================
# 21_grade_cutpoints.R — 分级切点方案对比与推荐
# ---------------------------------------------------------------------
# 问题：
#   03_scoring.R 的 determine_grade_cutpoints() 在一维 kmeans 与等分位之间
#   按轮廓系数二选一。kmeans 轮廓更高，但合并集上给出 61.1% / 20.6% / 18.2%
#   的失衡分层；等分位给出约 33/33/33，却因轮廓较低未被采用。
#
# 本模块回答"应该用哪种切点"，而不是只比轮廓：
#   1. 对比 7 套方案（4 个家族，fixed_absolute 含 4 套阈值）：
#        kmeans_1d / equal_quantile / jenks / fixed_abs_50_67 /
#        fixed_abs_50_75 / fixed_abs_pool_tertile / fixed_abs_legacy38
#   2. 在 38 辆与合并集 5,898 辆两个总体上分别评估：
#        均衡性（占比、最大最小差、归一化熵、组份额 Gini）
#        分离度（轮廓系数、eta^2）
#        稳定性（bootstrap 切点 sd / 相对波动 / 各车档位保持概率）
#        可解释性（切点语义、cut2 在 perf 基准池得分中的百分位）
#        跨总体一致性（同一辆自有车在两口径下的 Cohen kappa；并拆出
#          "纯切点效应" 与 "纯分数效应"）
#        对结论的影响（自有 38 辆档位分布、相对 kmeans 的升/降档名单）
#   3. 明确给出按目标的推荐；区分 "切点问题" 与 "总体构成问题"。
#
# 只读约定（不修改任何既有脚本/数据）：
#   * 00_config.R / 01_data.R / 03_scoring.R / 04_robustness.R / 18_merged_scoring.R
#   * 本模块只写 R/21_grade_cutpoints.R、output/tables/grade_cut_*.csv、
#     output/figures/grade_cut_*.png（2 张）
#
# 命名空间陷阱：
#   * randomForest::margin 掩盖 ggplot2::margin；mclust::count 掩盖 dplyr::count
#   * 本文件不 library() 任何新包；所有 margin() 写 ggplot2::margin()，
#     所有 count() 写 dplyr::count()（本文件内部用 summarise(n = dplyr::n()) 规避）
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---- 定位项目根并确保 CFG 已加载（不覆盖调用方已加载的配置）----
if (!exists("CFG", inherits = TRUE)) {
  .gc_root <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    if (file.exists(file.path(.gc_root, "R", "00_config.R"))) break
    parent <- dirname(.gc_root)
    if (identical(parent, .gc_root)) break
    .gc_root <- parent
  }
  if (!file.exists(file.path(.gc_root, "R", "00_config.R"))) {
    stop("无法定位项目根（R/00_config.R）。请在项目目录内运行，或先 source('R/00_config.R')。")
  }
  source(file.path(.gc_root, "R", "00_config.R"))
  rm(.gc_root)
}
suppressPackageStartupMessages(library(tidyverse))

.gc_msg <- function(verbose, ...) if (isTRUE(verbose)) .log(...)

# ---------------------------------------------------------------------
# 0. 依赖
# ---------------------------------------------------------------------
.gc_require <- function() {
  need <- c(
    load_our_cars          = "01_data.R",
    load_external_cars     = "02_external.R",
    build_benchmark_pool   = "02_external.R",
    compute_scores         = "03_scoring.R",
    determine_grade_cutpoints = "03_scoring.R",
    assign_grade           = "03_scoring.R",
    load_merged_cars       = "18_merged_scoring.R",
    .ms_prepare_merged     = "18_merged_scoring.R"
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

# ---------------------------------------------------------------------
# 1. 方案注册表
# ---------------------------------------------------------------------
.gc_scheme_meta <- function() {
  tibble::tribble(
    ~scheme, ~family, ~scheme_label, ~is_fixed, ~boot_source,
    ~interpretability, ~interpretability_score, ~interpretability_note,
    "kmeans_1d", "data_driven", "1D kmeans（现行）",
    FALSE, "analysed_population", "low", 1L,
    "切点由本总体 kmeans 中心中点决定；随样本/总体漂移，无外部绝对语义。",
    "equal_quantile", "data_driven", "等分位（1/3, 2/3）",
    FALSE, "analysed_population", "medium", 2L,
    "切点=本总体 1/3、2/3 分位；Superior=本总体前 1/3（相对位次，不是绝对性能）。",
    "jenks", "data_driven", "Jenks 自然断点（一维最优分段）",
    FALSE, "analysed_population", "low", 1L,
    "最小化组内 SSE 的一维全局最优三段；仍随总体重估。",
    "fixed_abs_50_67", "fixed_absolute", "固定绝对阈值 50 / 66.7",
    TRUE, "none_fixed", "high", 3L,
    "50=外部 perf 池平均百分位；66.7=平均处于外部池前 1/3；先验固定，不随样本变化。",
    "fixed_abs_50_75", "fixed_absolute", "固定绝对阈值 50 / 75",
    TRUE, "none_fixed", "high", 3L,
    "50=外部池平均；75=平均处于外部池前 1/4；先验固定，Superior 更严格。",
    "fixed_abs_pool_tertile", "fixed_absolute", "固定绝对阈值：perf 池得分三分位",
    TRUE, "perf_pool_reference", "high", 3L,
    "以 perf 基准池内成员得分（合并集内 n=2,376）的 1/3、2/3 分位为固定锚点；Superior=perf 池内得分前 1/3。",
    "fixed_abs_legacy38", "fixed_absolute", "固定绝对阈值：旧 38 辆 kmeans 切点",
    TRUE, "none_fixed", "medium", 2L,
    "冻结旧 38 辆口径的 kmeans 切点（54.41/78.10），保持历史标签不变；可迁移、但非外部绝对标准。"
  )
}

.gc_scheme_colors <- function() {
  c(
    kmeans_1d             = "#c0392b",
    equal_quantile        = "#2471a3",
    jenks                 = "#7d3c98",
    fixed_abs_50_67       = "#16a085",
    fixed_abs_50_75       = "#1e8449",
    fixed_abs_pool_tertile = "#b9770e",
    fixed_abs_legacy38    = "#566573"
  )
}

.gc_short <- function(x) {
  c(
    kmeans_1d = "kmeans",
    equal_quantile = "equal_q",
    jenks = "jenks",
    fixed_abs_50_67 = "fixed_50_67",
    fixed_abs_50_75 = "fixed_50_75",
    fixed_abs_pool_tertile = "fixed_pool",
    fixed_abs_legacy38 = "fixed_legacy"
  )[x]
}

# ---------------------------------------------------------------------
# 2. 切点估计器
# ---------------------------------------------------------------------
.gc_check_cuts <- function(cuts, scheme = "") {
  if (length(cuts) != 2L || anyNA(cuts) || any(!is.finite(cuts))) {
    stop("切点非法（", scheme, "）：", paste(cuts, collapse = ", "))
  }
  if (!(cuts[1] < cuts[2])) {
    stop("切点无序（", scheme, "）：", paste(cuts, collapse = ", "))
  }
  as.numeric(cuts)
}

# 现行 kmeans_1d（与 03_scoring.R 的 determine_grade_cutpoints 同算法/同种子）：
#   set.seed(seed); kmeans(score, centers = 3, nstart = 50);
#   中心排序后取相邻中心中点。
.gc_kmeans_cuts <- function(x, k = 3L, seed = CFG$seed) {
  x <- as.numeric(x)
  if (anyNA(x)) stop("kmeans_1d：score 含 NA")
  if (length(x) < k) stop("kmeans_1d：样本量不足")
  set.seed(seed)
  km <- stats::kmeans(x, centers = k, nstart = 50)
  cen <- sort(km$centers[, 1])
  .gc_check_cuts((cen[-k] + cen[-1]) / 2, "kmeans_1d")
}

.gc_quantile_cuts <- function(x, probs = c(1 / 3, 2 / 3)) {
  x <- as.numeric(x)
  if (anyNA(x)) stop("equal_quantile：score 含 NA")
  .gc_check_cuts(as.numeric(stats::quantile(x, probs = probs, names = FALSE, type = 7)),
                 "equal_quantile")
}

# 一维 Jenks 自然断点 = 精确一维 k-means（最小化 3 段组内 SSE）。
# 采用前缀和 + Monge 分治优化 DP，O(k n log n) 次代价评估；n=5898 约 0.04s。
#   D[k][j] = min_{i=k..j} D[k-1][i-1] + SSE(x[i..j])
#   最优切点 = 相邻组边界的均值中点。
.gc_jenks_cuts <- function(x, k = 3L) {
  x <- sort(as.numeric(x))
  n <- length(x)
  if (anyNA(x)) stop("Jenks：score 含 NA")
  if (k != 3L) stop("本实现仅支持 k = 3")
  if (n < k) stop("Jenks：样本量不足")

  s1 <- c(0, cumsum(x))
  s2 <- c(0, cumsum(x^2))
  D <- vector("list", k)
  opt <- vector("list", k)
  D[[1]] <- vapply(seq_len(n), function(j) {
    (s2[j + 1L] - s2[1L]) - (s1[j + 1L] - s1[1L])^2 / j
  }, numeric(1))
  opt[[1]] <- rep(1L, n)

  for (kk in 2:k) {
    Dk <- rep(Inf, n)
    ok <- rep(1L, n)
    solve_dc <- function(l, r, optL, optR) {
      if (l > r) return(invisible(NULL))
      mid <- (l + r) %/% 2L
      lo <- max(kk, optL)
      hi <- min(mid, optR)
      if (lo > hi) { lo <- kk; hi <- mid }
      iis <- lo:hi
      mm <- mid - iis + 1L
      vals <- D[[kk - 1L]][iis - 1L] +
        (s2[mid + 1L] - s2[iis]) - (s1[mid + 1L] - s1[iis])^2 / mm
      b <- which.min(vals)
      best <- iis[b]
      Dk[mid] <<- vals[b]
      ok[mid] <<- best
      solve_dc(l, mid - 1L, optL, best)
      solve_dc(mid + 1L, r, best, optR)
      invisible(NULL)
    }
    solve_dc(kk, n, kk, n)
    D[[kk]] <- Dk
    opt[[kk]] <- ok
  }

  i3 <- opt[[3L]][n]
  i2 <- opt[[2L]][i3 - 1L]
  if (is.na(i2) || i2 < 2L || i3 <= i2) stop("Jenks：回推切点失败")
  cuts <- c((x[i2 - 1L] + x[i2]) / 2, (x[i3 - 1L] + x[i3]) / 2)
  .gc_check_cuts(cuts, "jenks")
}

# ---------------------------------------------------------------------
# 3. 评估指标
# ---------------------------------------------------------------------
.gc_grade_index <- function(score, cuts) {
  as.integer(cut(score, breaks = c(-Inf, cuts[1], cuts[2], Inf),
                 labels = FALSE, include.lowest = TRUE, right = TRUE))
}

.gc_balance <- function(g, k = 3L) {
  g <- as.integer(g)
  n <- length(g)
  cnt <- as.integer(table(factor(g, levels = seq_len(k))))
  p <- cnt / n
  H <- -sum(ifelse(p > 0, p * log(p), 0))
  ent <- if (k > 1L) H / log(k) else 1
  gini <- sum(abs(outer(p, p, "-"))) / (2 * k)
  tibble::tibble(
    n_general = cnt[1], n_advanced = cnt[2], n_superior = cnt[3],
    share_general = p[1], share_advanced = p[2], share_superior = p[3],
    max_share = max(p), min_share = min(p), share_gap = max(p) - min(p),
    max_abs_share_dev = max(abs(p - 1 / k)),
    entropy_norm = ent,
    gini_share = gini,
    gini_share_norm = gini / ((k - 1) / k)
  )
}

.gc_sse <- function(score, cuts) {
  g <- .gc_grade_index(score, cuts)
  sum(vapply(seq_len(3L), function(j) {
    z <- score[g == j]
    if (!length(z)) return(NA_real_)
    sum((z - mean(z))^2)
  }, numeric(1)))
}

.gc_eta2 <- function(score, g) {
  g <- as.integer(g)
  mu <- mean(score)
  sst <- sum((score - mu)^2)
  if (sst <= 0) return(NA_real_)
  ssb <- sum(vapply(seq_len(3L), function(j) {
    z <- score[g == j]
    if (!length(z)) 0 else length(z) * (mean(z) - mu)^2
  }, numeric(1)))
  ssb / sst
}

.gc_silhouette <- function(score, g, dist_obj = NULL) {
  if (is.null(dist_obj)) dist_obj <- stats::dist(score)
  if (length(unique(g)) < 2L) return(NA_real_)
  mean(cluster::silhouette(as.integer(g), dist_obj)[, "sil_width"])
}

.gc_ref_pct <- function(x, ref) {
  ref <- ref[!is.na(ref)]
  if (!length(ref)) return(rep(NA_real_, length(x)))
  vapply(x, function(v) 100 * (sum(ref < v) + 0.5 * sum(ref == v)) / length(ref),
         numeric(1), USE.NAMES = FALSE)
}

.gc_kappa <- function(a, b, weighted = FALSE, k = 3L) {
  a <- factor(as.integer(a), levels = seq_len(k))
  b <- factor(as.integer(b), levels = seq_len(k))
  tab <- table(a, b)
  n <- sum(tab)
  if (n == 0) return(NA_real_)
  if (weighted) {
    W <- outer(seq_len(k), seq_len(k), function(i, j) (i - j)^2) / ((k - 1)^2)
    po <- sum(W * tab) / n
    pe <- sum(W * outer(rowSums(tab), colSums(tab))) / n^2
  } else {
    po <- sum(diag(tab)) / n
    pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  }
  if (abs(1 - pe) < 1e-12) return(if (abs(1 - po) < 1e-12) 1 else NA_real_)
  (po - pe) / (1 - pe)
}

.gc_boot_retention <- function(score, boot_cuts, point_g, B) {
  n <- length(score)
  cnt <- integer(n)
  for (b in seq_len(B)) {
    gb <- .gc_grade_index(score, boot_cuts[b, ])
    cnt <- cnt + as.integer(gb == point_g)
  }
  cnt / B
}

# ---------------------------------------------------------------------
# 4. 数据入口（兼容 38 辆原始数据 / 已评分表；兼容 merged 原始数据 / 已评分表）
# ---------------------------------------------------------------------
.gc_resolve_merged <- function(merged, verbose = TRUE) {
  .gc_require()
  if (is.null(merged)) {
    .gc_msg(verbose, "merged=NULL：读取 data/derived/merged_cars_strict.csv 并重新评分 …")
    mm <- .ms_prepare_merged(load_merged_cars(verbose = verbose), verbose = verbose)
    st <- compute_scores(mm, pool = CFG$benchmark$primary,
                         weight_basis = "minmax", verbose = FALSE)
    idx <- match(st$Model, mm$Model)
    return(list(scores = tibble::tibble(
      Model = as.character(st$Model),
      score = as.numeric(st$score),
      source = as.character(mm$source[idx]),
      in_pool = mm$source[idx] == "external" & mm$pool_perf[idx] %in% TRUE
    )))
  }
  m <- tibble::as_tibble(merged)
  if (all(c("Model", "score") %in% names(m))) {
    .gc_msg(verbose, "merged 含 score 列：直接使用（", nrow(m), " 行），不重新评分。")
    if (!"source" %in% names(m) || !"in_pool" %in% names(m)) {
      mm <- .ms_prepare_merged(load_merged_cars(verbose = FALSE), verbose = FALSE)
      j <- match(as.character(m$Model), mm$Model)
      if (anyNA(j)) {
        stop("merged 含 score 但部分 Model 无法与合并数据对齐：",
             paste(head(m$Model[is.na(j)], 5), collapse = ", "))
      }
      if (!"source" %in% names(m)) m$source <- mm$source[j]
      if (!"in_pool" %in% names(m)) {
        if ("pool_perf" %in% names(m)) {
          m$in_pool <- as.character(m$source) == "external" & m$pool_perf %in% TRUE
        } else {
          m$in_pool <- mm$source[j] == "external" & mm$pool_perf[j] %in% TRUE
        }
      }
    }
    return(list(scores = tibble::tibble(
      Model = as.character(m$Model),
      score = as.numeric(m$score),
      source = as.character(m$source),
      in_pool = as.logical(m$in_pool) %in% TRUE
    )))
  }
  .gc_msg(verbose, "merged 无 score 列：按 18 模块口径 prepare + compute_scores(minmax) …")
  mm <- .ms_prepare_merged(m, verbose = verbose)
  st <- compute_scores(mm, pool = CFG$benchmark$primary,
                       weight_basis = "minmax", verbose = FALSE)
  idx <- match(st$Model, mm$Model)
  list(scores = tibble::tibble(
    Model = as.character(st$Model),
    score = as.numeric(st$score),
    source = as.character(mm$source[idx]),
    in_pool = mm$source[idx] == "external" & mm$pool_perf[idx] %in% TRUE
  ))
}

.gc_resolve_38 <- function(cars, verbose = TRUE) {
  .gc_require()
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame（38 辆原始数据或含 score 的评分表）")
  cars_df <- tibble::as_tibble(cars)
  if (all(c("Model", "score") %in% names(cars_df))) {
    .gc_msg(verbose, "38 辆口径：直接使用调用方提供的 score 列（", nrow(cars_df), " 行）。")
    s <- tibble::tibble(Model = as.character(cars_df$Model),
                        score = as.numeric(cars_df$score))
  } else {
    .gc_msg(verbose, "38 辆口径：compute_scores(cars, weight_basis='minmax') …")
    st <- compute_scores(cars_df, pool = CFG$benchmark$primary,
                         weight_basis = "minmax", verbose = FALSE)
    s <- tibble::tibble(Model = as.character(st$Model),
                        score = as.numeric(st$score))
  }
  if (anyNA(s$score)) stop("38 辆口径 score 含 NA")
  if (anyDuplicated(s$Model)) stop("38 辆口径 Model 重复")
  s
}

# ---------------------------------------------------------------------
# 5. 主函数
# ---------------------------------------------------------------------
run_grade_cutpoints <- function(cars, merged = NULL, boot_iters = 500L,
                                verbose = TRUE) {
  .gc_require()
  t_start <- proc.time()[3]
  boot_iters <- as.integer(boot_iters)
  if (is.na(boot_iters) || boot_iters < 2L) stop("boot_iters 必须为 >= 2 的整数")
  k <- as.integer(CFG$grade$k)
  if (k != 3L) stop("本模块按三档（k=3）实现；当前 CFG$grade$k = ", k)
  labels <- CFG$grade$labels
  scheme_meta <- .gc_scheme_meta()
  scheme_names <- scheme_meta$scheme
  .gc_msg(verbose, "分级切点对比：", length(scheme_names), " 种方案（",
          paste(scheme_names, collapse = ", "), "）；bootstrap B = ", boot_iters)

  # ---- 5.1 数据 ----
  s38 <- .gc_resolve_38(cars, verbose = verbose)
  n38 <- nrow(s38)
  s_m <- .gc_resolve_merged(merged, verbose = verbose)$scores
  if (anyNA(s_m$score)) stop("合并集 score 含 NA")
  if (anyDuplicated(s_m$Model)) stop("合并集 Model 重复")
  nm <- nrow(s_m)
  own_idx_m <- match(s38$Model, s_m$Model)
  if (anyNA(own_idx_m)) {
    stop("合并集中找不到部分自有车型：",
         paste(s38$Model[is.na(own_idx_m)], collapse = ", "))
  }
  own_m <- s_m[own_idx_m, , drop = FALSE]
  pool_scores <- s_m$score[s_m$in_pool %in% TRUE]
  if (length(pool_scores) < 30L) stop("perf 池成员过少（n=", length(pool_scores), "）")
  .gc_msg(verbose, "38 辆 n = ", n38, "；合并集 n = ", nm,
          "；合并集自有 = ", sum(s_m$source == "own"),
          "；perf 池内 = ", length(pool_scores),
          "；合并集外部 = ", sum(s_m$source == "external"))

  # ---- 5.2 点估计切点 ----
  # 现行 kmeans_1d 直接从 determine_grade_cutpoints() 取 cut_kmeans，保证与 03 一致。
  gc38_03 <- determine_grade_cutpoints(s38$score)
  gcm_03  <- determine_grade_cutpoints(s_m$score)
  km_old <- .gc_check_cuts(gc38_03$cut_kmeans[2:3], "kmeans_1d(old_38)")
  km_m   <- .gc_check_cuts(gcm_03$cut_kmeans[2:3], "kmeans_1d(merged_all)")
  if (!identical(gc38_03$method, "kmeans_1d") || !identical(gcm_03$method, "kmeans_1d")) {
    warning("03_scoring 的 determine_grade_cutpoints() 在当前数据上并非选择 kmeans_1d：",
            "old_38=", gc38_03$method, "，merged_all=", gcm_03$method)
  }
  # 确认快速版 kmeans 与 determine 的 cut_kmeans 完全一致（bootstrap 使用快速版）
  if (max(abs(.gc_kmeans_cuts(s38$score) - km_old)) > 1e-10 ||
      max(abs(.gc_kmeans_cuts(s_m$score) - km_m)) > 1e-10) {
    stop("内部 kmeans 复现与 determine_grade_cutpoints() 不一致。")
  }

  # 固定绝对阈值
  pool_q <- .gc_quantile_cuts(pool_scores)
  fixed_cuts <- list(
    fixed_abs_50_67       = c(50, 200 / 3),
    fixed_abs_50_75       = c(50, 75),
    fixed_abs_pool_tertile = pool_q,
    fixed_abs_legacy38    = km_old
  )

  point_cuts <- list(
    old_38 = c(
      list(kmeans_1d = km_old,
           equal_quantile = .gc_quantile_cuts(s38$score),
           jenks = .gc_jenks_cuts(s38$score)),
      fixed_cuts
    ),
    merged_all = c(
      list(kmeans_1d = km_m,
           equal_quantile = .gc_quantile_cuts(s_m$score),
           jenks = .gc_jenks_cuts(s_m$score)),
      fixed_cuts
    )
  )
  point_cuts <- lapply(point_cuts, function(z) z[scheme_names])

  pop_scores <- list(old_38 = s38$score, merged_all = s_m$score)
  pop_models <- list(old_38 = s38$Model, merged_all = s_m$Model)
  pop_n <- c(old_38 = n38, merged_all = nm)

  # 点估计档位（1/2/3）
  point_grades <- list()
  for (pop in c("old_38", "merged_all")) {
    point_grades[[pop]] <- lapply(scheme_names, function(scm) {
      .gc_grade_index(pop_scores[[pop]], point_cuts[[pop]][[scm]])
    })
    names(point_grades[[pop]]) <- scheme_names
  }
  kmeans_grades <- lapply(point_grades, function(z) z$kmeans_1d)
  dists <- list(old_38 = stats::dist(s38$score),
                merged_all = stats::dist(s_m$score))

  # ---- 5.3 bootstrap ----
  set.seed(CFG$seed + 101L)
  idx38 <- matrix(sample.int(n38, n38 * boot_iters, replace = TRUE),
                  nrow = n38, ncol = boot_iters)
  set.seed(CFG$seed + 202L)
  idxm <- matrix(sample.int(nm, nm * boot_iters, replace = TRUE),
                 nrow = nm, ncol = boot_iters)
  set.seed(CFG$seed + 303L)
  npool <- length(pool_scores)
  idxpool <- matrix(sample.int(npool, npool * boot_iters, replace = TRUE),
                    nrow = npool, ncol = boot_iters)
  # perf 池三分位锚点的抽样不确定性（fixed_abs_pool_tertile 专用）
  pool_boot <- t(vapply(seq_len(boot_iters), function(b) {
    .gc_quantile_cuts(pool_scores[idxpool[, b]])
  }, numeric(2)))
  colnames(pool_boot) <- c("cut1", "cut2")

  boot_estimate <- function(score, idx, scheme, B) {
    out <- matrix(NA_real_, nrow = B, ncol = 2)
    for (b in seq_len(B)) {
      xb <- score[idx[, b]]
      out[b, ] <- switch(
        scheme,
        kmeans_1d = .gc_kmeans_cuts(xb),
        equal_quantile = .gc_quantile_cuts(xb),
        jenks = .gc_jenks_cuts(xb),
        stop("未知 scheme：", scheme)
      )
    }
    out
  }

  boot_cuts <- list(old_38 = list(), merged_all = list())
  for (pop in c("old_38", "merged_all")) {
    sc <- pop_scores[[pop]]
    idx <- if (pop == "old_38") idx38 else idxm
    for (scm in c("kmeans_1d", "equal_quantile", "jenks")) {
      boot_cuts[[pop]][[scm]] <- boot_estimate(sc, idx, scm, boot_iters)
    }
    boot_cuts[[pop]]$fixed_abs_pool_tertile <- pool_boot
    for (scm in c("fixed_abs_50_67", "fixed_abs_50_75", "fixed_abs_legacy38")) {
      pc <- point_cuts[[pop]][[scm]]
      boot_cuts[[pop]][[scm]] <- matrix(rep(pc, each = boot_iters),
                                        nrow = boot_iters, ncol = 2)
    }
    boot_cuts[[pop]] <- boot_cuts[[pop]][scheme_names]
  }
  .gc_msg(verbose, "bootstrap 抽样完成（B = ", boot_iters, "），正在汇总切点波动与档位保持概率 …")

  retention <- list(old_38 = list(), merged_all = list())
  stab_rows <- list()
  boot_rows <- list()
  for (pop in c("old_38", "merged_all")) {
    sc <- pop_scores[[pop]]
    n <- length(sc)
    for (scm in scheme_names) {
      pc <- point_cuts[[pop]][[scm]]
      bc <- boot_cuts[[pop]][[scm]]
      g0 <- point_grades[[pop]][[scm]]
      const_boot <- max(abs(bc[, 1] - bc[1, 1])) < 1e-12 &&
        max(abs(bc[, 2] - bc[1, 2])) < 1e-12
      ret <- if (const_boot) rep(1, n) else .gc_boot_retention(sc, bc, g0, boot_iters)
      retention[[pop]][[scm]] <- ret
      c1 <- bc[, 1]; c2 <- bc[, 2]
      c1_sd <- stats::sd(c1); c2_sd <- stats::sd(c2)
      qq <- function(v, p) as.numeric(stats::quantile(v, probs = p, names = FALSE, type = 7))
      n_ok <- sum(is.finite(c1) & is.finite(c2))
      stab_rows[[length(stab_rows) + 1L]] <- tibble::tibble(
        population = pop, n = n, scheme = scm,
        family = scheme_meta$family[match(scm, scheme_meta$scheme)],
        boot_iters = boot_iters,
        boot_source = scheme_meta$boot_source[match(scm, scheme_meta$scheme)],
        cut1_point = pc[1], cut2_point = pc[2],
        cut1_boot_mean = mean(c1), cut2_boot_mean = mean(c2),
        cut1_boot_sd = c1_sd, cut2_boot_sd = c2_sd,
        cut1_rel_sd_pct = 100 * c1_sd / abs(pc[1]),
        cut2_rel_sd_pct = 100 * c2_sd / abs(pc[2]),
        cut1_ci_low = qq(c1, 0.025), cut1_ci_high = qq(c1, 0.975),
        cut2_ci_low = qq(c2, 0.025), cut2_ci_high = qq(c2, 0.975),
        cut1_boot_min = min(c1), cut1_boot_max = max(c1),
        cut2_boot_min = min(c2), cut2_boot_max = max(c2),
        n_boot_ok = n_ok, n_boot_na = boot_iters - n_ok,
        cut_sd_max = max(c1_sd, c2_sd),
        cut_rel_sd_max_pct = max(100 * c1_sd / abs(pc[1]), 100 * c2_sd / abs(pc[2])),
        grade_retention_mean = mean(ret),
        grade_retention_median = stats::median(ret),
        grade_retention_min = min(ret),
        share_retention_ge90 = mean(ret >= 0.9),
        n_cars_retention_lt80 = sum(ret < 0.8),
        n_cars_retention_lt50 = sum(ret < 0.5)
      )
      boot_rows[[length(boot_rows) + 1L]] <- tibble::tibble(
        population = pop, scheme = scm, iter = seq_len(boot_iters),
        cut1 = c1, cut2 = c2
      )
    }
  }
  stability <- dplyr::bind_rows(stab_rows) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))
  bootstrap_raw <- dplyr::bind_rows(boot_rows) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme, iter) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))

  # ---- 5.4 跨总体一致性（每方案；自有 38 辆）----
  cross <- list()
  for (scm in scheme_names) {
    c38 <- point_cuts$old_38[[scm]]
    cm  <- point_cuts$merged_all[[scm]]
    g38 <- point_grades$old_38[[scm]]              # 旧分数 + 旧切点
    gm  <- point_grades$merged_all[[scm]][own_idx_m]  # 新分数 + 新切点
    g_cut <- .gc_grade_index(own_m$score, c38)     # 新分数 + 旧切点（纯切点效应参照）
    cross[[scm]] <- tibble::tibble(
      scheme = scm,
      kappa_cross_pop = .gc_kappa(g38, gm),
      kappa_cross_pop_quadratic = .gc_kappa(g38, gm, weighted = TRUE),
      kappa_cross_pop_cut_only = .gc_kappa(g_cut, gm),
      pct_agree_cross_pop = mean(g38 == gm),
      n_own_crosspop_changed = sum(g38 != gm),
      n_own_score_only_changed = sum(g38 != g_cut),
      n_own_cut_only_changed = sum(g_cut != gm),
      models_crosspop_changed = paste(sort(s38$Model[g38 != gm]), collapse = "; "),
      models_score_only_changed = paste(sort(s38$Model[g38 != g_cut]), collapse = "; "),
      models_cut_only_changed = paste(sort(s38$Model[g_cut != gm]), collapse = "; ")
    )
  }

  # ---- 5.5 comparison ----
  cget_raw <- function(pop, scm, col) {
    v <- cross[[scm]][[col]]
    if (length(v) == 0) NA else v
  }
  stab_get <- function(pop, scm, col) {
    stability[[col]][stability$population == pop & stability$scheme == scm]
  }

  comp_rows <- list()
  for (pop in c("old_38", "merged_all")) {
    sc <- pop_scores[[pop]]
    n <- length(sc)
    own_pos <- if (pop == "old_38") seq_len(n38) else own_idx_m
    base_g <- kmeans_grades[[pop]]
    for (scm in scheme_names) {
      g <- point_grades[[pop]][[scm]]
      pc <- point_cuts[[pop]][[scm]]
      bal <- .gc_balance(g)
      bal_own <- .gc_balance(g[own_pos])
      eta <- .gc_eta2(sc, g)
      sil <- .gc_silhouette(sc, g, dists[[pop]])
      g_own <- g[own_pos]
      base_own <- base_g[own_pos]
      own_up <- s38$Model[g_own > base_own]
      own_down <- s38$Model[g_own < base_own]
      ppct <- .gc_ref_pct(pc, pool_scores)
      meta <- scheme_meta[match(scm, scheme_meta$scheme), ]
      comp_rows[[length(comp_rows) + 1L]] <- tibble::tibble(
        population = pop, n = n, scheme = scm,
        scheme_label = meta$scheme_label,
        family = meta$family,
        is_fixed_absolute = meta$is_fixed,
        boot_source = meta$boot_source,
        cut1 = pc[1], cut2 = pc[2],
        cut1_perf_pool_pct = ppct[1], cut2_perf_pool_pct = ppct[2],
        n_general = bal$n_general, n_advanced = bal$n_advanced, n_superior = bal$n_superior,
        share_general = bal$share_general, share_advanced = bal$share_advanced,
        share_superior = bal$share_superior,
        max_share = bal$max_share, min_share = bal$min_share,
        share_gap = bal$share_gap, max_abs_share_dev = bal$max_abs_share_dev,
        entropy_norm = bal$entropy_norm,
        gini_share = bal$gini_share, gini_share_norm = bal$gini_share_norm,
        silhouette = sil, eta2 = eta,
        cut1_sd = stab_get(pop, scm, "cut1_boot_sd"),
        cut2_sd = stab_get(pop, scm, "cut2_boot_sd"),
        cut1_rel_sd_pct = stab_get(pop, scm, "cut1_rel_sd_pct"),
        cut2_rel_sd_pct = stab_get(pop, scm, "cut2_rel_sd_pct"),
        grade_retention_mean = stab_get(pop, scm, "grade_retention_mean"),
        grade_retention_min = stab_get(pop, scm, "grade_retention_min"),
        kappa_vs_kmeans = .gc_kappa(g, base_g),
        share_reclassified_vs_kmeans = mean(g != base_g),
        own_n_general = bal_own$n_general,
        own_n_advanced = bal_own$n_advanced,
        own_n_superior = bal_own$n_superior,
        own_share_superior = bal_own$share_superior,
        own_kappa_vs_kmeans = .gc_kappa(g_own, base_own),
        own_n_up_vs_kmeans = length(own_up),
        own_n_down_vs_kmeans = length(own_down),
        own_models_up_vs_kmeans = paste(sort(own_up), collapse = "; "),
        own_models_down_vs_kmeans = paste(sort(own_down), collapse = "; "),
        kappa_cross_pop = cget_raw(pop, scm, "kappa_cross_pop"),
        kappa_cross_pop_quadratic = cget_raw(pop, scm, "kappa_cross_pop_quadratic"),
        kappa_cross_pop_cut_only = cget_raw(pop, scm, "kappa_cross_pop_cut_only"),
        pct_agree_cross_pop = cget_raw(pop, scm, "pct_agree_cross_pop"),
        n_own_crosspop_changed = cget_raw(pop, scm, "n_own_crosspop_changed"),
        n_own_score_only_changed = cget_raw(pop, scm, "n_own_score_only_changed"),
        n_own_cut_only_changed = cget_raw(pop, scm, "n_own_cut_only_changed"),
        models_crosspop_changed = cget_raw(pop, scm, "models_crosspop_changed"),
        models_score_only_changed = cget_raw(pop, scm, "models_score_only_changed"),
        models_cut_only_changed = cget_raw(pop, scm, "models_cut_only_changed"),
        interpretability = meta$interpretability,
        interpretability_score = meta$interpretability_score,
        interpretability_note = meta$interpretability_note
      )
    }
  }
  comparison <- dplyr::bind_rows(comp_rows) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))
  cget <- function(pop, scm, col) {
    comparison[[col]][comparison$population == pop & comparison$scheme == scm]
  }

  # ---- 5.6 自有 38 辆影响明细（长/宽）----
  own_rows <- list()
  for (pop in c("old_38", "merged_all")) {
    sc_own <- if (pop == "old_38") s38$score else own_m$score
    base <- kmeans_grades[[pop]]
    if (pop == "merged_all") base <- base[own_idx_m]
    ret <- retention[[pop]]
    for (scm in scheme_names) {
      g <- point_grades[[pop]][[scm]]
      if (pop == "merged_all") g <- g[own_idx_m]
      own_rows[[length(own_rows) + 1L]] <- tibble::tibble(
        Model = s38$Model,
        population = pop,
        scheme = scm,
        score = sc_own,
        rank_within_own = as.integer(rank(-sc_own, ties.method = "min")),
        grade = labels[g],
        grade_index = g,
        baseline_scheme = "kmeans_1d",
        baseline_grade = labels[base],
        baseline_grade_index = base,
        delta_grade_index = g - base,
        change_vs_kmeans = ifelse(g > base, "up", ifelse(g < base, "down", "same")),
        grade_retention = if (pop == "old_38") ret[[scm]] else ret[[scm]][own_idx_m]
      )
    }
  }
  own_impact <- dplyr::bind_rows(own_rows) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme, dplyr::desc(score), Model) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))

  own_wide <- tibble::tibble(
    Model = s38$Model,
    score_old_38 = s38$score,
    score_merged_own = own_m$score
  )
  for (scm in scheme_names) {
    g38 <- point_grades$old_38[[scm]]
    gm <- point_grades$merged_all[[scm]][own_idx_m]
    own_wide[[paste0("grade_old_38__", scm)]] <- labels[g38]
    own_wide[[paste0("grade_merged__", scm)]] <- labels[gm]
    own_wide[[paste0("crosspop_changed__", scm)]] <- g38 != gm
  }
  own_wide <- own_wide %>% dplyr::arrange(Model)

  own_movers <- own_impact %>%
    dplyr::group_by(population, scheme) %>%
    dplyr::summarise(
      n_same = sum(change_vs_kmeans == "same"),
      n_up = sum(change_vs_kmeans == "up"),
      n_down = sum(change_vs_kmeans == "down"),
      models_up = paste(sort(Model[change_vs_kmeans == "up"]), collapse = "; "),
      models_down = paste(sort(Model[change_vs_kmeans == "down"]), collapse = "; "),
      .groups = "drop"
    ) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))

  # ---- 5.7 各车档位保持概率（长表，全部车辆）----
  ret_rows <- list()
  for (pop in c("old_38", "merged_all")) {
    for (scm in scheme_names) {
      g0 <- point_grades[[pop]][[scm]]
      ret_rows[[length(ret_rows) + 1L]] <- tibble::tibble(
        population = pop, scheme = scm,
        Model = pop_models[[pop]], score = pop_scores[[pop]],
        grade = labels[g0], grade_index = g0,
        retention = retention[[pop]][[scm]]
      )
    }
  }
  retention_tbl <- dplyr::bind_rows(ret_rows) %>%
    dplyr::mutate(population = factor(population, levels = c("old_38", "merged_all")),
                  scheme = factor(scheme, levels = scheme_names)) %>%
    dplyr::arrange(population, scheme, dplyr::desc(score), Model) %>%
    dplyr::mutate(population = as.character(population), scheme = as.character(scheme))

  # ---- 5.8 固定绝对阈值候选审计（含题设示例 33.3/66.7）----
  cand_defs <- list(
    fixed_abs_33_67 = list(cuts = c(100 / 3, 200 / 3),
                           basis = "先验三分位 33.3/66.7（题设示例）；38 辆上 General 空档，故未入主对比",
                           in_main = FALSE),
    fixed_abs_50_67 = list(cuts = c(50, 200 / 3),
                           basis = "分数 50=外部池平均；66.7=平均处于外部池前 1/3",
                           in_main = TRUE),
    fixed_abs_50_75 = list(cuts = c(50, 75),
                           basis = "分数 50=外部池平均；75=平均处于外部池前 1/4",
                           in_main = TRUE),
    fixed_abs_pool_tertile = list(cuts = pool_q,
                                  basis = sprintf("perf 池内成员得分 1/3、2/3 分位（n=%d）", npool),
                                  in_main = TRUE),
    fixed_abs_legacy38 = list(cuts = km_old,
                              basis = "旧 38 辆 kmeans 切点（冻结，54.41/78.10）",
                              in_main = TRUE)
  )
  cand_rows <- list()
  for (nm_c in names(cand_defs)) {
    cc <- cand_defs[[nm_c]]$cuts
    g38c <- .gc_grade_index(s38$score, cc)
    gmc <- .gc_grade_index(s_m$score, cc)
    b38c <- .gc_balance(g38c); bmc <- .gc_balance(gmc)
    cand_rows[[length(cand_rows) + 1L]] <- tibble::tibble(
      candidate = nm_c, in_main_comparison = cand_defs[[nm_c]]$in_main,
      cut1 = cc[1], cut2 = cc[2], basis = cand_defs[[nm_c]]$basis,
      cut2_perf_pool_pct = .gc_ref_pct(cc, pool_scores)[2],
      old_38_n_general = b38c$n_general, old_38_n_advanced = b38c$n_advanced,
      old_38_n_superior = b38c$n_superior,
      old_38_share_general = b38c$share_general,
      old_38_share_advanced = b38c$share_advanced,
      old_38_share_superior = b38c$share_superior,
      merged_n_general = bmc$n_general, merged_n_advanced = bmc$n_advanced,
      merged_n_superior = bmc$n_superior,
      merged_share_general = bmc$share_general,
      merged_share_advanced = bmc$share_advanced,
      merged_share_superior = bmc$share_superior,
      nonempty_old_38 = all(c(b38c$n_general, b38c$n_advanced, b38c$n_superior) > 0),
      nonempty_merged = all(c(bmc$n_general, bmc$n_advanced, bmc$n_superior) > 0)
    )
  }
  fixed_candidates <- dplyr::bind_rows(cand_rows)

  # ---- 5.9 关键数值（供推荐/摘要/汇报复用）----
  eq_old <- point_cuts$old_38$equal_quantile
  eq_m   <- point_cuts$merged_all$equal_quantile
  jk_old <- point_cuts$old_38$jenks
  jk_m   <- point_cuts$merged_all$jenks
  own_median <- stats::median(s38$score)
  own_merged_median <- stats::median(own_m$score)
  merged_median <- stats::median(s_m$score)
  ext_scores <- s_m$score[s_m$source == "external"]
  ext_median <- stats::median(ext_scores)
  perf_median <- stats::median(pool_scores)
  sse <- list(
    old_38 = c(kmeans = .gc_sse(s38$score, km_old), jenks = .gc_sse(s38$score, jk_old)),
    merged_all = c(kmeans = .gc_sse(s_m$score, km_m), jenks = .gc_sse(s_m$score, jk_m))
  )
  kmeans_vs_jenks <- list(
    merged_cuts_kmeans = km_m, merged_cuts_jenks = jk_m,
    old_38_cuts_kmeans = km_old, old_38_cuts_jenks = jk_old,
    merged_max_abs_cut_diff = max(abs(km_m - jk_m)),
    old_38_max_abs_cut_diff = max(abs(km_old - jk_old)),
    merged_sse_kmeans = unname(sse$merged_all["kmeans"]),
    merged_sse_jenks = unname(sse$merged_all["jenks"]),
    merged_sse_improvement_pct = 100 * (sse$merged_all["kmeans"] - sse$merged_all["jenks"]) /
      sse$merged_all["kmeans"],
    old_38_sse_kmeans = unname(sse$old_38["kmeans"]),
    old_38_sse_jenks = unname(sse$old_38["jenks"]),
    old_38_sse_improvement_pct = 100 * (sse$old_38["kmeans"] - sse$old_38["jenks"]) /
      sse$old_38["kmeans"],
    merged_grade_reclassified_vs_kmeans = cget("merged_all", "jenks", "share_reclassified_vs_kmeans"),
    old_38_grade_reclassified_vs_kmeans = cget("old_38", "jenks", "share_reclassified_vs_kmeans")
  )

  eq_sup <- s_m$score >= eq_m[2]
  eq_sup_n <- sum(eq_sup)
  eq_sup_median <- stats::median(s_m$score[eq_sup])
  eq_audit <- list(
    cut1 = eq_m[1], cut2 = eq_m[2],
    cut2_perf_pool_pct = cget("merged_all", "equal_quantile", "cut2_perf_pool_pct"),
    perf_pool_median = perf_median,
    cut2_over_perf_pool_median = eq_m[2] / perf_median,
    n_superior = eq_sup_n,
    share_superior = mean(eq_sup),
    superior_median_score = eq_sup_median,
    superior_median_perf_pool_pct = .gc_ref_pct(eq_sup_median, pool_scores),
    superior_below_perf_median_share = mean(s_m$score[eq_sup] < perf_median),
    superior_below_50_share = mean(s_m$score[eq_sup] < 50),
    superior_below_perf_pool_q2_share = mean(s_m$score[eq_sup] < pool_q[2]),
    superior_below_legacy_cut1_share = mean(s_m$score[eq_sup] < km_old[1]),
    cut2_old38_equal = eq_old[2],
    cut2_ratio_merged_over_old38 = eq_m[2] / eq_old[2],
    own_old38_grades = c(General = cget("old_38", "equal_quantile", "own_n_general"),
                         Advanced = cget("old_38", "equal_quantile", "own_n_advanced"),
                         Superior = cget("old_38", "equal_quantile", "own_n_superior")),
    own_merged_grades = c(General = cget("merged_all", "equal_quantile", "own_n_general"),
                          Advanced = cget("merged_all", "equal_quantile", "own_n_advanced"),
                          Superior = cget("merged_all", "equal_quantile", "own_n_superior")),
    own_merged_share_superior = cget("merged_all", "equal_quantile", "own_share_superior")
  )

  attribution <- list(
    conclusion = sprintf(paste0(
      "合并集 61.1%% General 主要不是 kmeans 切点的算法错误，而是总体构成（合并集含大量普通车，",
      "得分中位数 %.1f，远低于自有 38 辆旧口径 %.1f / 合并口径 %.1f）+ 一维三段方差最小化分割共同造成；",
      "等分位用 1/3 强制配额把不均衡隐藏起来，并未让 'Superior' 更有绝对意义。"),
      merged_median, own_median, own_merged_median),
    primary_driver = "population_composition",
    own_median = own_median, merged_median = merged_median,
    own_old38_median = own_median, own_merged_median = own_merged_median,
    external_median = ext_median, perf_pool_median = perf_median,
    share_merged_below_33_3 = mean(s_m$score < 100 / 3),
    share_merged_below_50 = mean(s_m$score < 50),
    share_merged_below_legacy_cut1 = mean(s_m$score < km_old[1]),
    share_external_below_legacy_cut1 = mean(ext_scores < km_old[1]),
    share_own_below_50 = mean(s38$score < 50),
    share_own_below_66_7 = mean(s38$score < 200 / 3),
    share_own_below_75 = mean(s38$score < 75),
    kmeans_merged_shares = c(General = cget("merged_all", "kmeans_1d", "share_general"),
                             Advanced = cget("merged_all", "kmeans_1d", "share_advanced"),
                             Superior = cget("merged_all", "kmeans_1d", "share_superior")),
    fixed_50_67_general_share = cget("merged_all", "fixed_abs_50_67", "share_general"),
    fixed_50_75_general_share = cget("merged_all", "fixed_abs_50_75", "share_general"),
    pool_tertile_general_share = cget("merged_all", "fixed_abs_pool_tertile", "share_general"),
    legacy38_general_share = cget("merged_all", "fixed_abs_legacy38", "share_general"),
    equal_quantile_general_share = cget("merged_all", "equal_quantile", "share_general")
  )

  key_findings <- tibble::tibble(
    finding = c(
      "kmeans 的 61.1% General 不是算法伪影：Jenks 全局最优给出同一档位划分",
      "等分位把 Superior 门槛降到 perf 池第 30.7 百分位",
      "38 辆自有车在合并集 kmeans 下 0/6/32；18 辆升档，全部来自切点变化",
      "固定绝对阈值把跨总体档位漂移降到最低",
      "均衡性与分离度存在明确取舍；轮廓系数不衡量均衡性/可迁移性"
    ),
    evidence = c(
      sprintf("merged kmeans = %.3f/%.3f，jenks = %.3f/%.3f（最大差 %.3f，仅落在无样本空隙）；SSE 差 %.2e（相对 %.2e%%），档位重分类 %.0f 辆，占比同为 %.1f%%/%.1f%%/%.1f%%。",
              km_m[1], km_m[2], jk_m[1], jk_m[2], kmeans_vs_jenks$merged_max_abs_cut_diff,
              kmeans_vs_jenks$merged_sse_kmeans - kmeans_vs_jenks$merged_sse_jenks,
              100 * kmeans_vs_jenks$merged_sse_improvement_pct,
              100 * kmeans_vs_jenks$merged_grade_reclassified_vs_kmeans,
              100 * cget("merged_all", "kmeans_1d", "share_general"),
              100 * cget("merged_all", "kmeans_1d", "share_advanced"),
              100 * cget("merged_all", "kmeans_1d", "share_superior")),
      sprintf("等分位 cut2 = %.2f，仅为 perf 池得分中位数 %.2f 的 %.1f%%；在 perf 池中位于第 %.1f 百分位。%d 辆 'Superior' 中 %.1f%% 低于 perf 池中位，%.1f%% 低于旧 38 辆的 General/Advanced 分界 %.2f。",
              eq_m[2], perf_median, 100 * eq_m[2] / perf_median, eq_audit$cut2_perf_pool_pct,
              eq_sup_n, 100 * eq_audit$superior_below_perf_median_share,
              100 * eq_audit$superior_below_legacy_cut1_share, km_old[1]),
      sprintf("旧 38 辆 kmeans 档位 %d/%d/%d -> 合并集 kmeans %d/%d/%d；跨总体变化 %d/38，其中纯切点效应 %d、纯分数效应 %d（kappa = %.3f）。",
              cget("old_38", "kmeans_1d", "n_general"), cget("old_38", "kmeans_1d", "n_advanced"),
              cget("old_38", "kmeans_1d", "n_superior"),
              cget("merged_all", "kmeans_1d", "own_n_general"),
              cget("merged_all", "kmeans_1d", "own_n_advanced"),
              cget("merged_all", "kmeans_1d", "own_n_superior"),
              cget("merged_all", "kmeans_1d", "n_own_crosspop_changed"),
              cget("merged_all", "kmeans_1d", "n_own_cut_only_changed"),
              cget("merged_all", "kmeans_1d", "n_own_score_only_changed"),
              cget("merged_all", "kmeans_1d", "kappa_cross_pop")),
      sprintf("固定 50/75：旧 38 辆 %d/%d/%d，合并集自有 %d/%d/%d；原生跨总体 kappa = %.3f，跨总体变化 %d/38 全部为分数（权重）效应、纯切点效应 %d。固定 pool-tertile/legacy38 的 kappa = %.3f / %.3f。",
              cget("old_38", "fixed_abs_50_75", "n_general"), cget("old_38", "fixed_abs_50_75", "n_advanced"),
              cget("old_38", "fixed_abs_50_75", "n_superior"),
              cget("merged_all", "fixed_abs_50_75", "own_n_general"),
              cget("merged_all", "fixed_abs_50_75", "own_n_advanced"),
              cget("merged_all", "fixed_abs_50_75", "own_n_superior"),
              cget("merged_all", "fixed_abs_50_75", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_50_75", "n_own_crosspop_changed"),
              cget("merged_all", "fixed_abs_50_75", "n_own_cut_only_changed"),
              cget("merged_all", "fixed_abs_pool_tertile", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_legacy38", "kappa_cross_pop")),
      sprintf("merged：kmeans 轮廓 %.3f、归一化熵 %.3f；等分位轮廓 %.3f、熵 %.3f；固定 50/75 轮廓 %.3f、熵 %.3f。轮廓最高者并不最均衡，固定阈值稳定但切点不随数据调整。",
              cget("merged_all", "kmeans_1d", "silhouette"), cget("merged_all", "kmeans_1d", "entropy_norm"),
              cget("merged_all", "equal_quantile", "silhouette"), cget("merged_all", "equal_quantile", "entropy_norm"),
              cget("merged_all", "fixed_abs_50_75", "silhouette"), cget("merged_all", "fixed_abs_50_75", "entropy_norm"))
    )
  )

  # ---- 5.10 推荐 ----
  by_goal <- tibble::tibble(
    goal = c("within_population_relative_tiering", "absolute_performance_label",
             "cross_population_comparability"),
    goal_cn = c("组内相对分层（班级排名）", "绝对性能标签（算不算顶级）", "跨总体可比"),
    recommended_scheme = c("equal_quantile", "fixed_abs_50_75", "fixed_abs_50_75"),
    recommended_label = c("等分位（1/3, 2/3）", "固定绝对阈值 50 / 75", "固定绝对阈值 50 / 75"),
    alternative_scheme = c("fixed_abs_50_75", "fixed_abs_pool_tertile", "fixed_abs_pool_tertile"),
    alternative_label = c("固定绝对阈值 50 / 75（若档位还需绝对含义）",
                          "perf 池得分三分位（以实测池为锚，Superior=池内前 1/3）",
                          "perf 池得分三分位（本次数据 kappa=1.0；legacy38 亦可）"),
    rationale = c(
      "等分位按定义给出 1/3 各档：档位=样本内位次，不声称绝对性能；切点就是 1/3、2/3 分位，透明、可在任意总体内复现、且不依赖 kmeans 的随机起点。",
      "分数已按外部 perf 池百分位校准：score=50 即平均处于外部池中位，score=75 即平均处于外部池前 1/4。用固定阈值可让 'Superior' 保持绝对含义，不随样本中普通车的比例变化。",
      "跨总体比较必须使用同一组切点。固定绝对阈值在两个总体上完全相同；kmeans/等分位在每个总体上重估，切点本身就会移动，档位不可直接比较。"
    ),
    evidence = c(
      sprintf("合并集等分位 = %.2f/%.2f，占比 %.1f%%/%.1f%%/%.1f%%；38 辆等分位 = %.2f/%.2f，占比 %d/%d/%d。代价：Superior 只是本总体前 1/3，不是绝对标准（详见 equal_quantile_audit）。",
              eq_m[1], eq_m[2],
              100 * cget("merged_all", "equal_quantile", "share_general"),
              100 * cget("merged_all", "equal_quantile", "share_advanced"),
              100 * cget("merged_all", "equal_quantile", "share_superior"),
              eq_old[1], eq_old[2],
              cget("old_38", "equal_quantile", "n_general"),
              cget("old_38", "equal_quantile", "n_advanced"),
              cget("old_38", "equal_quantile", "n_superior")),
      sprintf("固定 50/75：合并集 %.1f%%/%.1f%%/%.1f%%，自有 38 辆 %d/%d/%d；cut2=75 位于 perf 池第 %.1f 百分位。对比合并集 kmeans 的 %.1f%% General 与等分位 'Superior' 门槛 36.74，该阈值保持严格含义。",
              100 * cget("merged_all", "fixed_abs_50_75", "share_general"),
              100 * cget("merged_all", "fixed_abs_50_75", "share_advanced"),
              100 * cget("merged_all", "fixed_abs_50_75", "share_superior"),
              cget("merged_all", "fixed_abs_50_75", "own_n_general"),
              cget("merged_all", "fixed_abs_50_75", "own_n_advanced"),
              cget("merged_all", "fixed_abs_50_75", "own_n_superior"),
              cget("merged_all", "fixed_abs_50_75", "cut2_perf_pool_pct"),
              100 * cget("merged_all", "kmeans_1d", "share_general")),
      sprintf("原生跨总体 kappa：kmeans %.3f，等分位 %.3f；固定 50/75 %.3f，固定 pool-tertile %.3f，legacy38 %.3f。固定 50/75 的 %d/38 变化全部来自分数（权重）变化，纯切点效应 %d。",
              cget("merged_all", "kmeans_1d", "kappa_cross_pop"),
              cget("merged_all", "equal_quantile", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_50_75", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_pool_tertile", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_legacy38", "kappa_cross_pop"),
              cget("merged_all", "fixed_abs_50_75", "n_own_crosspop_changed"),
              cget("merged_all", "fixed_abs_50_75", "n_own_cut_only_changed"))
    )
  )

  recommendation <- list(
    by_goal = by_goal,
    primary_relative = "equal_quantile",
    primary_absolute = "fixed_abs_50_75",
    primary_cross_population = "fixed_abs_50_75",
    kmeans_verdict = list(
      short = paste0(
        "现行 kmeans_1d 在『绝对性能标签』与『跨总体可比』两个目标下是错的：切点随总体重估，",
        "同一辆车仅因换总体就换档（自有 38 辆 18 辆升档，100% 由切点造成）。",
        "在『组内相对分层』下，它也不是合适工具：只最大化分离度，合并集给出 61.1%/20.6%/18.2% 的失衡分层；",
        "轮廓系数高只说明簇分得开，不说明分档均衡、可解释或可迁移。"
      ),
      wrong_for = c("absolute_performance_label", "cross_population_comparability"),
      suboptimal_for = "within_population_relative_tiering",
      where_valid = "仅适合作为『本总体的自然聚类/分离度』描述性诊断，不应充当等级标签；也不应把 silhouette 当作切点方案的裁判。",
      evidence = c(
        sprintf("kmeans 合并集切点 %.2f/%.2f；旧 38 辆口径 %.2f/%.2f；自有 38 辆档位 %d/%d/%d -> %d/%d/%d，跨总体变化 %d 辆（纯切点 %d、纯分数 %d），kappa=%.3f。",
                km_m[1], km_m[2], km_old[1], km_old[2],
                cget("old_38", "kmeans_1d", "n_general"), cget("old_38", "kmeans_1d", "n_advanced"),
                cget("old_38", "kmeans_1d", "n_superior"),
                cget("merged_all", "kmeans_1d", "own_n_general"),
                cget("merged_all", "kmeans_1d", "own_n_advanced"),
                cget("merged_all", "kmeans_1d", "own_n_superior"),
                cget("merged_all", "kmeans_1d", "n_own_crosspop_changed"),
                cget("merged_all", "kmeans_1d", "n_own_cut_only_changed"),
                cget("merged_all", "kmeans_1d", "n_own_score_only_changed"),
                cget("merged_all", "kmeans_1d", "kappa_cross_pop")),
        sprintf("合并集 kmeans 轮廓 %.3f（高于等分位 %.3f），但 General 占 %.1f%%、归一化熵仅 %.3f；等分位轮廓 %.3f、熵 %.3f。",
                cget("merged_all", "kmeans_1d", "silhouette"),
                cget("merged_all", "equal_quantile", "silhouette"),
                100 * cget("merged_all", "kmeans_1d", "share_general"),
                cget("merged_all", "kmeans_1d", "entropy_norm"),
                cget("merged_all", "equal_quantile", "silhouette"),
                cget("merged_all", "equal_quantile", "entropy_norm"))
      )
    ),
    general_share_attribution = attribution,
    equal_quantile_audit = eq_audit,
    should_change_03_scoring = TRUE,
    suggested_change = list(
      verdict = paste0(
        "建议修改 03_scoring.R 的默认切点方案，但不是把 kmeans 简单换成等分位：",
        "应删除『轮廓系数在 kmeans 与等分位之间二选一』的自动逻辑，改为按目标显式指定方法。"
      ),
      proposal = paste0(
        "绝对标签 / 跨总体 → fixed_absolute（建议 50/75；或冻结旧 38 的 54.41/78.10 作兼容口径）；",
        "组内相对分层 → equal_quantile；kmeans_1d 仅保留为自然聚类诊断，不再作默认等级标签。"
      ),
      config_changes = c(
        "CFG$grade$method <- 'fixed_absolute'   # 绝对标签/跨总体默认；组内排名场景显式传 'equal_quantile'",
        "CFG$grade$fixed_cuts <- c(50, 75)      # 若需兼容旧 38 标签则用 legacy_cuts",
        "CFG$grade$relative_method <- 'equal_quantile'",
        "CFG$grade$legacy_cuts <- c(54.40828066609297, 78.10238469341928)  # 旧 38 辆 kmeans 冻结值"
      ),
      function_changes = c(
        "determine_grade_cutpoints(score, k=3L, seed=CFG$seed, method=c('fixed_absolute','equal_quantile','kmeans_1d'), fixed_cuts=NULL)：按 method 显式分派；fixed_absolute 直接返回 c(-Inf, fixed_cuts[1:2], Inf)；equal_quantile 返回 1/3、2/3 分位；kmeans_1d 仅在显式请求时使用。silhouette 两项仍写入诊断，但不再参与自动选择。",
        "compute_scores(..., grade_method = CFG$grade$method)：透传 method；把 method/fixed_cuts 写入 attr(score_tbl,'grade_cuts') 与汇总表，避免下游误以为仍是 kmeans。",
        "若报告需要两套标签：新增 grade_relative（equal_quantile）与 grade_absolute（fixed 50/75）两列，明确区分『本总体前 1/3』与『绝对性能标签』，不要混用一个 grade。",
        "18_merged_scoring.R：合并集跨总体主分级一律用固定绝对阈值；不再把在合并集上重估的 kmeans 作为主分级。旧 38 的 5/14/19 若要保留，冻结为 legacy38 对照。"
      ),
      migration_note = sprintf(
        paste0("直接改默认会影响下游：旧 38 辆由 kmeans 的 %d/%d/%d 变为 equal_quantile 的 %d/%d/%d，",
               "或 fixed 50/75 的 %d/%d/%d（旧分口径）；合并集由 %.1f%%/%.1f%%/%.1f%% 变为 fixed 50/75 的 %.1f%%/%.1f%%/%.1f%%。",
               "建议保留 legacy38 对照，并在报告/图表中标注所用 method，不要静默覆盖。"),
        cget("old_38", "kmeans_1d", "n_general"), cget("old_38", "kmeans_1d", "n_advanced"),
        cget("old_38", "kmeans_1d", "n_superior"),
        cget("old_38", "equal_quantile", "n_general"), cget("old_38", "equal_quantile", "n_advanced"),
        cget("old_38", "equal_quantile", "n_superior"),
        cget("old_38", "fixed_abs_50_75", "n_general"), cget("old_38", "fixed_abs_50_75", "n_advanced"),
        cget("old_38", "fixed_abs_50_75", "n_superior"),
        100 * cget("merged_all", "kmeans_1d", "share_general"),
        100 * cget("merged_all", "kmeans_1d", "share_advanced"),
        100 * cget("merged_all", "kmeans_1d", "share_superior"),
        100 * cget("merged_all", "fixed_abs_50_75", "share_general"),
        100 * cget("merged_all", "fixed_abs_50_75", "share_advanced"),
        100 * cget("merged_all", "fixed_abs_50_75", "share_superior")
      )
    ),
    not_recommended = list(
      kmeans_1d = "绝对标签、跨总体可比（错误）；组内相对分层（失衡，不推荐）",
      jenks = "可作方差最小化的自然分段描述；不解决均衡与跨总体可比，且与 kmeans 在合并集上几乎同解",
      equal_quantile = "绝对标签（会把普通车抬成 Superior）、跨总体可比（切点随总体移动）",
      fixed_absolute_note = "固定阈值不是万能：若未来总体构成变化极大，仍需定期复核阈值语义；其代价是『不随数据自适应』，收益是『标签可迁移、可解释』。"
    )
  )

  # ---- 5.11 摘要表 ----
  sm_rows <- list()
  add_sm <- function(section, key, value) {
    sm_rows[[length(sm_rows) + 1L]] <<- tibble::tibble(
      section = section, key = key, value = as.character(value)
    )
  }
  add_sm("data", "n_old_38", n38)
  add_sm("data", "n_merged", nm)
  add_sm("data", "n_external", sum(s_m$source == "external"))
  add_sm("data", "n_own_in_merged", sum(s_m$source == "own"))
  add_sm("data", "n_perf_pool_members", npool)
  add_sm("data", "boot_iters", boot_iters)
  add_sm("data", "seed", CFG$seed)
  add_sm("scores", "old_38_median", sprintf("%.2f", own_median))
  add_sm("scores", "own_merged_median", sprintf("%.2f", own_merged_median))
  add_sm("scores", "merged_median", sprintf("%.2f", merged_median))
  add_sm("scores", "external_median", sprintf("%.2f", ext_median))
  add_sm("scores", "perf_pool_median", sprintf("%.2f", perf_median))
  add_sm("scores", "perf_pool_q1_3", sprintf("%.3f", pool_q[1]))
  add_sm("scores", "perf_pool_q2_3", sprintf("%.3f", pool_q[2]))
  add_sm("scores", "merged_share_below_33_3", sprintf("%.4f", mean(s_m$score < 100 / 3)))
  add_sm("scores", "merged_share_below_legacy_cut1", sprintf("%.4f", mean(s_m$score < km_old[1])))
  add_sm("scores", "external_share_below_legacy_cut1", sprintf("%.4f", mean(ext_scores < km_old[1])))
  add_sm("kmeans", "old_38_cuts", sprintf("%.4f / %.4f", km_old[1], km_old[2]))
  add_sm("kmeans", "merged_cuts", sprintf("%.4f / %.4f", km_m[1], km_m[2]))
  add_sm("kmeans", "old_38_shares", sprintf("%.4f / %.4f / %.4f",
                                           cget("old_38", "kmeans_1d", "share_general"),
                                           cget("old_38", "kmeans_1d", "share_advanced"),
                                           cget("old_38", "kmeans_1d", "share_superior")))
  add_sm("kmeans", "merged_shares", sprintf("%.4f / %.4f / %.4f",
                                           cget("merged_all", "kmeans_1d", "share_general"),
                                           cget("merged_all", "kmeans_1d", "share_advanced"),
                                           cget("merged_all", "kmeans_1d", "share_superior")))
  add_sm("kmeans", "own_old_38_grades", sprintf("%d / %d / %d",
                                               cget("old_38", "kmeans_1d", "n_general"),
                                               cget("old_38", "kmeans_1d", "n_advanced"),
                                               cget("old_38", "kmeans_1d", "n_superior")))
  add_sm("kmeans", "own_merged_grades", sprintf("%d / %d / %d",
                                               cget("merged_all", "kmeans_1d", "own_n_general"),
                                               cget("merged_all", "kmeans_1d", "own_n_advanced"),
                                               cget("merged_all", "kmeans_1d", "own_n_superior")))
  add_sm("kmeans", "own_crosspop_changed", cget("merged_all", "kmeans_1d", "n_own_crosspop_changed"))
  add_sm("kmeans", "own_cut_only_changed", cget("merged_all", "kmeans_1d", "n_own_cut_only_changed"))
  add_sm("kmeans", "own_score_only_changed", cget("merged_all", "kmeans_1d", "n_own_score_only_changed"))
  add_sm("kmeans", "kappa_cross_pop", sprintf("%.4f", cget("merged_all", "kmeans_1d", "kappa_cross_pop")))
  add_sm("kmeans", "silhouette_merged", sprintf("%.4f", cget("merged_all", "kmeans_1d", "silhouette")))
  add_sm("kmeans", "entropy_norm_merged", sprintf("%.4f", cget("merged_all", "kmeans_1d", "entropy_norm")))
  add_sm("jenks", "old_38_cuts", sprintf("%.4f / %.4f", jk_old[1], jk_old[2]))
  add_sm("jenks", "merged_cuts", sprintf("%.4f / %.4f", jk_m[1], jk_m[2]))
  add_sm("jenks", "merged_max_abs_cut_diff_vs_kmeans", sprintf("%.4f", kmeans_vs_jenks$merged_max_abs_cut_diff))
  add_sm("jenks", "merged_sse_improvement_pct_vs_kmeans", sprintf("%.4f", kmeans_vs_jenks$merged_sse_improvement_pct))
  add_sm("jenks", "merged_grade_reclassified_vs_kmeans", sprintf("%.4f", kmeans_vs_jenks$merged_grade_reclassified_vs_kmeans))
  add_sm("equal_quantile", "old_38_cuts", sprintf("%.4f / %.4f", eq_old[1], eq_old[2]))
  add_sm("equal_quantile", "merged_cuts", sprintf("%.4f / %.4f", eq_m[1], eq_m[2]))
  add_sm("equal_quantile", "merged_shares", sprintf("%.4f / %.4f / %.4f",
                                                   cget("merged_all", "equal_quantile", "share_general"),
                                                   cget("merged_all", "equal_quantile", "share_advanced"),
                                                   cget("merged_all", "equal_quantile", "share_superior")))
  add_sm("equal_quantile", "cut2_perf_pool_pct", sprintf("%.2f", eq_audit$cut2_perf_pool_pct))
  add_sm("equal_quantile", "cut2_over_perf_pool_median", sprintf("%.3f", eq_audit$cut2_over_perf_pool_median))
  add_sm("equal_quantile", "n_superior_merged", eq_audit$n_superior)
  add_sm("equal_quantile", "superior_below_perf_median_share", sprintf("%.4f", eq_audit$superior_below_perf_median_share))
  add_sm("equal_quantile", "superior_below_legacy_cut1_share", sprintf("%.4f", eq_audit$superior_below_legacy_cut1_share))
  add_sm("equal_quantile", "superior_median_score", sprintf("%.2f", eq_audit$superior_median_score))
  add_sm("equal_quantile", "own_old_38_grades", paste(eq_audit$own_old38_grades, collapse = " / "))
  add_sm("equal_quantile", "own_merged_grades", paste(eq_audit$own_merged_grades, collapse = " / "))
  add_sm("fixed", "fixed_abs_50_67_cuts", "50.0000 / 66.6667")
  add_sm("fixed", "fixed_abs_50_67_merged_shares", sprintf("%.4f / %.4f / %.4f",
                                                        cget("merged_all", "fixed_abs_50_67", "share_general"),
                                                        cget("merged_all", "fixed_abs_50_67", "share_advanced"),
                                                        cget("merged_all", "fixed_abs_50_67", "share_superior")))
  add_sm("fixed", "fixed_abs_50_75_merged_shares", sprintf("%.4f / %.4f / %.4f",
                                                        cget("merged_all", "fixed_abs_50_75", "share_general"),
                                                        cget("merged_all", "fixed_abs_50_75", "share_advanced"),
                                                        cget("merged_all", "fixed_abs_50_75", "share_superior")))
  add_sm("fixed", "fixed_abs_50_75_own_old_38_grades", sprintf("%d / %d / %d",
                                                             cget("old_38", "fixed_abs_50_75", "n_general"),
                                                             cget("old_38", "fixed_abs_50_75", "n_advanced"),
                                                             cget("old_38", "fixed_abs_50_75", "n_superior")))
  add_sm("fixed", "fixed_abs_50_75_own_merged_grades", sprintf("%d / %d / %d",
                                                             cget("merged_all", "fixed_abs_50_75", "own_n_general"),
                                                             cget("merged_all", "fixed_abs_50_75", "own_n_advanced"),
                                                             cget("merged_all", "fixed_abs_50_75", "own_n_superior")))
  add_sm("fixed", "fixed_abs_50_75_kappa_cross_pop", sprintf("%.4f", cget("merged_all", "fixed_abs_50_75", "kappa_cross_pop")))
  add_sm("fixed", "fixed_abs_pool_tertile_cuts", sprintf("%.4f / %.4f", pool_q[1], pool_q[2]))
  add_sm("fixed", "fixed_abs_pool_tertile_merged_shares", sprintf("%.4f / %.4f / %.4f",
                                                                 cget("merged_all", "fixed_abs_pool_tertile", "share_general"),
                                                                 cget("merged_all", "fixed_abs_pool_tertile", "share_advanced"),
                                                                 cget("merged_all", "fixed_abs_pool_tertile", "share_superior")))
  add_sm("fixed", "fixed_abs_pool_tertile_kappa_cross_pop", sprintf("%.4f", cget("merged_all", "fixed_abs_pool_tertile", "kappa_cross_pop")))
  add_sm("fixed", "fixed_abs_legacy38_cuts", sprintf("%.4f / %.4f", km_old[1], km_old[2]))
  add_sm("fixed", "fixed_abs_legacy38_merged_shares", sprintf("%.4f / %.4f / %.4f",
                                                            cget("merged_all", "fixed_abs_legacy38", "share_general"),
                                                            cget("merged_all", "fixed_abs_legacy38", "share_advanced"),
                                                            cget("merged_all", "fixed_abs_legacy38", "share_superior")))
  add_sm("fixed", "fixed_abs_legacy38_kappa_cross_pop", sprintf("%.4f", cget("merged_all", "fixed_abs_legacy38", "kappa_cross_pop")))
  add_sm("fixed", "fixed_abs_33_67_candidate_old_38_n_general", fixed_candidates$old_38_n_general[fixed_candidates$candidate == "fixed_abs_33_67"])
  add_sm("fixed", "fixed_abs_33_67_candidate_old_38_shares", sprintf("%.4f / %.4f / %.4f",
                                                                    fixed_candidates$old_38_share_general[fixed_candidates$candidate == "fixed_abs_33_67"],
                                                                    fixed_candidates$old_38_share_advanced[fixed_candidates$candidate == "fixed_abs_33_67"],
                                                                    fixed_candidates$old_38_share_superior[fixed_candidates$candidate == "fixed_abs_33_67"]))
  add_sm("recommendation", "relative", "equal_quantile")
  add_sm("recommendation", "absolute", "fixed_abs_50_75")
  add_sm("recommendation", "cross_population", "fixed_abs_50_75")
  add_sm("recommendation", "kmeans_wrong_for", "absolute_performance_label; cross_population_comparability")
  add_sm("recommendation", "should_change_03_scoring", "TRUE (see recommendation$suggested_change)")

  elapsed <- proc.time()[3] - t_start
  add_sm("timing", "elapsed_sec", sprintf("%.1f", elapsed))
  add_sm("timing", "boot_iters", boot_iters)
  sm_tbl <- dplyr::bind_rows(sm_rows)

  summary_list <- list(
    n_old_38 = n38, n_merged = nm, n_external = sum(s_m$source == "external"),
    n_own_in_merged = sum(s_m$source == "own"), n_perf_pool = npool,
    boot_iters = boot_iters, seed = CFG$seed,
    schemes = scheme_names,
    fixed_thresholds = tibble::tibble(
      scheme = c("fixed_abs_50_67", "fixed_abs_50_75", "fixed_abs_pool_tertile", "fixed_abs_legacy38"),
      cut1 = c(50, 50, pool_q[1], km_old[1]),
      cut2 = c(200 / 3, 75, pool_q[2], km_old[2]),
      basis = c("分数 50=外部池平均；66.7=平均处于外部池前 1/3",
                "分数 50=外部池平均；75=平均处于外部池前 1/4",
                sprintf("perf 池内成员得分 1/3、2/3 分位（n=%d）", npool),
                "旧 38 辆 kmeans 切点冻结（54.41 / 78.10）")
    ),
    perf_pool = list(n = npool, median = perf_median,
                     q1_3 = pool_q[1], q2_3 = pool_q[2],
                     q10 = as.numeric(stats::quantile(pool_scores, 0.10, names = FALSE)),
                     q90 = as.numeric(stats::quantile(pool_scores, 0.90, names = FALSE))),
    score_distribution = tibble::tibble(
      population = c("old_38", "merged_all", "external_only"),
      n = c(n38, nm, length(ext_scores)),
      mean = c(mean(s38$score), mean(s_m$score), mean(ext_scores)),
      sd = c(stats::sd(s38$score), stats::sd(s_m$score), stats::sd(ext_scores)),
      min = c(min(s38$score), min(s_m$score), min(ext_scores)),
      q1_3 = c(.gc_quantile_cuts(s38$score)[1], .gc_quantile_cuts(s_m$score)[1],
               as.numeric(stats::quantile(ext_scores, 1 / 3, names = FALSE))),
      median = c(own_median, merged_median, ext_median),
      q2_3 = c(.gc_quantile_cuts(s38$score)[2], .gc_quantile_cuts(s_m$score)[2],
               as.numeric(stats::quantile(ext_scores, 2 / 3, names = FALSE))),
      max = c(max(s38$score), max(s_m$score), max(ext_scores))
    ),
    method_03 = c(old_38 = gc38_03$method, merged_all = gcm_03$method),
    kmeans_vs_jenks = kmeans_vs_jenks,
    attribution = attribution,
    equal_quantile_audit = eq_audit,
    cross_pop = comparison %>%
      dplyr::filter(population == "merged_all") %>%
      dplyr::select(scheme, kappa_cross_pop, kappa_cross_pop_quadratic,
                    kappa_cross_pop_cut_only, pct_agree_cross_pop,
                    n_own_crosspop_changed, n_own_score_only_changed,
                    n_own_cut_only_changed, models_crosspop_changed),
    own_grade_summary = comparison %>%
      dplyr::select(population, scheme, own_n_general, own_n_advanced,
                    own_n_superior, own_share_superior),
    key_findings = key_findings,
    timing = list(elapsed_sec = elapsed, boot_iters = boot_iters),
    table = sm_tbl
  )

  res <- list(
    comparison = comparison,
    stability = stability,
    own_impact = own_impact,
    recommendation = recommendation,
    summary = summary_list,
    # ---- 额外审计明细（导出用）----
    own_impact_wide = own_wide,
    own_movers = own_movers,
    retention = retention_tbl,
    bootstrap_raw = bootstrap_raw,
    fixed_candidates = fixed_candidates,
    inputs = list(s38 = s38, sm = s_m, own_idx_m = own_idx_m,
                  pool_scores = pool_scores, scheme_meta = scheme_meta),
    meta = list(boot_iters = boot_iters, seed = CFG$seed,
                n_old_38 = n38, n_merged = nm, n_perf_pool = npool)
  )
  res$smoke <- run_grade_cut_smoke_tests(res)
  .gc_msg(verbose, "完成：", elapsed, " 秒；比较表 ", nrow(comparison), " 行，稳定性 ",
          nrow(stability), " 行，自有影响 ", nrow(own_impact), " 行；冒烟测试 ",
          sum(res$smoke$passed), "/", nrow(res$smoke), " 通过。")
  res
}

# ---------------------------------------------------------------------
# 6. 冒烟测试
# ---------------------------------------------------------------------
run_grade_cut_smoke_tests <- function(res) {
  comp <- res$comparison
  stab <- res$stability
  own <- res$own_impact
  sm <- res$summary
  inp <- res$inputs
  out <- list()
  add <- function(label, ok, detail = "") {
    out[[length(out) + 1L]] <<- tibble::tibble(test = label, passed = isTRUE(ok),
                                               detail = as.character(detail))
  }
  scheme_names <- sm$schemes
  B <- sm$boot_iters
  s38 <- inp$s38$score
  sm_score <- inp$sm$score
  own_idx <- inp$own_idx_m
  labels <- CFG$grade$labels

  add("方案覆盖 >=4 种，包含 4 个家族（fixed_absolute >=2 套阈值）",
      length(scheme_names) >= 4L &&
        all(c("kmeans_1d", "equal_quantile", "jenks") %in% scheme_names) &&
        dplyr::n_distinct(comp$scheme[comp$family == "fixed_absolute"]) >= 2L,
      sprintf("schemes=%d；fixed_absolute 方案=%d：%s", length(scheme_names),
              dplyr::n_distinct(comp$scheme[comp$family == "fixed_absolute"]),
              paste(unique(comp$scheme[comp$family == "fixed_absolute"]), collapse = ", ")))
  add("方案 × 总体网格完整（7 × 2 = 14 行）",
      nrow(comp) == length(scheme_names) * 2L &&
        all(table(comp$population, comp$scheme) == 1L),
      sprintf("行数=%d；总体=%s", nrow(comp), paste(unique(comp$population), collapse = ", ")))
  add("所有切点有限且有序（cut1 < cut2）",
      all(is.finite(comp$cut1)) && all(is.finite(comp$cut2)) && all(comp$cut1 < comp$cut2),
      sprintf("cut1 范围 [%.2f, %.2f]；cut2 范围 [%.2f, %.2f]",
              min(comp$cut1), max(comp$cut1), min(comp$cut2), max(comp$cut2)))
  add("每种方案 × 总体三档均非空",
      all(comp$n_general > 0L) && all(comp$n_advanced > 0L) && all(comp$n_superior > 0L),
      sprintf("最小档计数：General=%d，Advanced=%d，Superior=%d",
              min(comp$n_general), min(comp$n_advanced), min(comp$n_superior)))
  add("各档计数和=n，占比和为 1",
      all(comp$n_general + comp$n_advanced + comp$n_superior == comp$n) &&
        max(abs(comp$share_general + comp$share_advanced + comp$share_superior - 1)) < 1e-12 &&
        max(abs(comp$share_general - comp$n_general / comp$n)) < 1e-12 &&
        max(abs(comp$share_superior - comp$n_superior / comp$n)) < 1e-12,
      sprintf("max |Σshare-1| = %.2e；max |share - n/N| = %.2e",
              max(abs(comp$share_general + comp$share_advanced + comp$share_superior - 1)),
              max(abs(comp$share_general - comp$n_general / comp$n))))
  add("均衡/分离指标在合法范围且无 NA",
      all(is.finite(comp$entropy_norm)) && all(comp$entropy_norm >= 0 & comp$entropy_norm <= 1) &&
        all(is.finite(comp$gini_share)) && all(comp$gini_share >= 0 & comp$gini_share <= 1) &&
        all(is.finite(comp$eta2)) && all(comp$eta2 >= 0 & comp$eta2 <= 1) &&
        all(is.finite(comp$silhouette)) && all(comp$silhouette >= -1 & comp$silhouette <= 1),
      sprintf("entropy [%.3f, %.3f]；gini [%.3f, %.3f]；eta2 [%.3f, %.3f]；silhouette [%.3f, %.3f]",
              min(comp$entropy_norm), max(comp$entropy_norm),
              min(comp$gini_share), max(comp$gini_share),
              min(comp$eta2), max(comp$eta2),
              min(comp$silhouette), max(comp$silhouette)))
  add("bootstrap 切点无 NA、无 NaN（稳健性表 + 原始重抽样）",
      all(is.finite(stab$cut1_boot_sd)) && all(is.finite(stab$cut2_boot_sd)) &&
        all(stab$n_boot_na == 0L) && all(stab$n_boot_ok == B) &&
        all(is.finite(res$bootstrap_raw$cut1)) && all(is.finite(res$bootstrap_raw$cut2)) &&
        nrow(res$bootstrap_raw) == nrow(comp) * B,
      sprintf("n_boot_na 总计=%d；bootstrap_raw 行数=%d（应为 %d×%d）",
              sum(stab$n_boot_na), nrow(res$bootstrap_raw), nrow(comp), B))
  add("bootstrap 档位保持概率在 [0,1] 且无 NA",
      all(is.finite(stab$grade_retention_mean)) &&
        all(stab$grade_retention_mean >= 0 & stab$grade_retention_mean <= 1) &&
        all(stab$grade_retention_min >= 0 & stab$grade_retention_min <= 1) &&
        all(is.finite(res$retention$retention)) &&
        all(res$retention$retention >= 0 & res$retention$retention <= 1),
      sprintf("mean retention [%.3f, %.3f]；min retention [%.3f, %.3f]；逐车行数=%d",
              min(stab$grade_retention_mean), max(stab$grade_retention_mean),
              min(stab$grade_retention_min), max(stab$grade_retention_min),
              nrow(res$retention)))
  add("kmeans_1d 点切点与现行 determine_grade_cutpoints() 完全一致",
      max(abs(comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "old_38"] -
                determine_grade_cutpoints(s38)$cut_kmeans[2])) < 1e-10 &&
        max(abs(comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "merged_all"] -
                  determine_grade_cutpoints(sm_score)$cut_kmeans[3])) < 1e-10 &&
        identical(unname(sm$method_03), c("kmeans_1d", "kmeans_1d")),
      sprintf("old_38: %.4f/%.4f；merged: %.4f/%.4f；03 method=%s",
              comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
              comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
              comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "merged_all"],
              comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "merged_all"],
              paste(sm$method_03, collapse = " / ")))
  # 与已落盘的 18 模块切点表交叉核对（若存在）
  gm_path <- file.path(CFG$paths$tables, "merged_grade_cuts.csv")
  if (file.exists(gm_path)) {
    gm <- readr::read_csv(gm_path, show_col_types = FALSE, progress = FALSE)
    r38 <- gm[gm$population == "old_38", ]
    rm <- gm[gm$population == "merged_all", ]
    ok_gm <- nrow(r38) == 1L && nrow(rm) == 1L &&
      max(abs(c(r38$cut1, r38$cut2, rm$cut1, rm$cut2) -
                c(comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
                  comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
                  comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "merged_all"],
                  comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "merged_all"]))) < 1e-9
    add("kmeans_1d 切点与 18 模块 merged_grade_cuts.csv 一致", ok_gm,
        sprintf("csv old=%.4f/%.4f，merged=%.4f/%.4f；max|Δ|=%.2e",
                r38$cut1, r38$cut2, rm$cut1, rm$cut2,
                max(abs(c(r38$cut1, r38$cut2, rm$cut1, rm$cut2) -
                          c(comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
                            comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "old_38"],
                            comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "merged_all"],
                            comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "merged_all"])))))
  } else {
    add("kmeans_1d 切点与 18 模块 merged_grade_cuts.csv 一致", TRUE,
        "merged_grade_cuts.csv 不存在，跳过")
  }
  add("equal_quantile 切点等于 1/3、2/3 分位，且两总体份额≈1/3",
      max(abs(c(comp$cut1[comp$scheme == "equal_quantile" & comp$population == "old_38"],
                comp$cut2[comp$scheme == "equal_quantile" & comp$population == "old_38"]) -
                as.numeric(stats::quantile(s38, c(1 / 3, 2 / 3), names = FALSE, type = 7)))) < 1e-10 &&
        max(abs(c(comp$cut1[comp$scheme == "equal_quantile" & comp$population == "merged_all"],
                  comp$cut2[comp$scheme == "equal_quantile" & comp$population == "merged_all"]) -
                  as.numeric(stats::quantile(sm_score, c(1 / 3, 2 / 3), names = FALSE, type = 7)))) < 1e-10 &&
        max(abs(c(comp$share_general, comp$share_advanced, comp$share_superior)[
          rep(comp$scheme == "equal_quantile", 3)] - 1 / 3)) < 0.02,
      sprintf("old_38=%.3f/%.3f；merged=%.3f/%.3f；最大份额偏离=%.4f",
              comp$cut1[comp$scheme == "equal_quantile" & comp$population == "old_38"],
              comp$cut2[comp$scheme == "equal_quantile" & comp$population == "old_38"],
              comp$cut1[comp$scheme == "equal_quantile" & comp$population == "merged_all"],
              comp$cut2[comp$scheme == "equal_quantile" & comp$population == "merged_all"],
              max(abs(c(comp$share_general, comp$share_advanced, comp$share_superior)[
                rep(comp$scheme == "equal_quantile", 3)] - 1 / 3))))
  sse_check <- function(sc, cut_km, cut_jk) {
    .gc_sse(sc, cut_km) - .gc_sse(sc, cut_jk)
  }
  d_old <- sse_check(s38,
                     comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "old_38"] |> c(comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "old_38"]),
                     comp$cut1[comp$scheme == "jenks" & comp$population == "old_38"] |> c(comp$cut2[comp$scheme == "jenks" & comp$population == "old_38"]))
  d_m <- sse_check(sm_score,
                   comp$cut1[comp$scheme == "kmeans_1d" & comp$population == "merged_all"] |> c(comp$cut2[comp$scheme == "kmeans_1d" & comp$population == "merged_all"]),
                   comp$cut1[comp$scheme == "jenks" & comp$population == "merged_all"] |> c(comp$cut2[comp$scheme == "jenks" & comp$population == "merged_all"]))
  add("Jenks（精确 DP）组内 SSE ≤ kmeans（全局最优性）",
      is.finite(d_old) && is.finite(d_m) && d_old >= -1e-8 && d_m >= -1e-8,
      sprintf("SSE(kmeans)-SSE(jenks)：old_38=%.6g，merged=%.6g（>=0 表示 Jenks 更优或并列）", d_old, d_m))
  add("固定绝对阈值在两总体间完全相同",
      all(vapply(c("fixed_abs_50_67", "fixed_abs_50_75", "fixed_abs_pool_tertile", "fixed_abs_legacy38"),
                 function(scm) {
                   a <- comp[comp$scheme == scm & comp$population == "old_38", ]
                   b <- comp[comp$scheme == scm & comp$population == "merged_all", ]
                   abs(a$cut1 - b$cut1) < 1e-12 && abs(a$cut2 - b$cut2) < 1e-12
                 }, logical(1))),
      paste(vapply(c("fixed_abs_50_67", "fixed_abs_50_75", "fixed_abs_pool_tertile", "fixed_abs_legacy38"),
                   function(scm) {
                     a <- comp[comp$scheme == scm & comp$population == "old_38", ]
                     sprintf("%s=%.3f/%.3f", scm, a$cut1, a$cut2)
                   }, character(1)), collapse = "；"))
  # 38 辆档位可复现：由 own_impact 的 score 与 comparison 的切点重新 assign_grade
  own_ok <- TRUE
  own_detail <- ""
  for (i in seq_len(nrow(own))) {
    row <- own[i, ]
    cr <- comp[comp$population == row$population & comp$scheme == row$scheme, ]
    reg <- as.character(assign_grade(row$score, c(-Inf, cr$cut1, cr$cut2, Inf)))
    if (!identical(reg, row$grade)) { own_ok <- FALSE; own_detail <- paste(row$Model, row$scheme, row$population); break }
  }
  add("自有 38 辆档位可复现（own_impact.score 套 comparison 切点 = own_impact.grade）",
      own_ok && nrow(own) == 38L * length(scheme_names) * 2L &&
        all(table(own$population, own$scheme) == 38L),
      if (own_ok) sprintf("重新 assign_grade 校验 %d 行全部一致（38 × %d 方案 × 2 总体）", nrow(own), length(scheme_names)) else paste("不一致：", own_detail))
  # 与已落盘 canonical 评分表的 kmeans 档位交叉核对
  sc_path <- file.path(CFG$paths$tables, "scores.csv")
  ms_path <- file.path(CFG$paths$tables, "merged_scores.csv")
  ok_can <- TRUE; det_can <- ""
  if (file.exists(sc_path)) {
    sc <- readr::read_csv(sc_path, show_col_types = FALSE, progress = FALSE)
    own_k <- own[own$population == "old_38" & own$scheme == "kmeans_1d", ]
    j <- match(own_k$Model, sc$Model)
    ok1 <- !anyNA(j) && identical(as.character(sc$grade[j]), own_k$grade)
    ok_can <- ok_can && ok1
    det_can <- paste0(det_can, sprintf("scores.csv 一致=%s；", ok1))
  }
  if (file.exists(ms_path)) {
    ms <- readr::read_csv(ms_path, show_col_types = FALSE, progress = FALSE)
    own_k <- own[own$population == "merged_all" & own$scheme == "kmeans_1d", ]
    j <- match(own_k$Model, ms$Model)
    ok2 <- !anyNA(j) && identical(as.character(ms$grade[j]), own_k$grade)
    ok_can <- ok_can && ok2
    det_can <- paste0(det_can, sprintf("merged_scores.csv 一致=%s；", ok2))
  }
  add("kmeans_1d 自有 38 辆档位与已落盘 canonical 评分表一致", ok_can,
      if (nzchar(det_can)) det_can else "scores.csv / merged_scores.csv 不存在，跳过")
  add("own_impact 行数=38×方案×2，关键字段无 NA",
      nrow(own) == 38L * length(scheme_names) * 2L &&
        !anyNA(own[, c("Model", "population", "scheme", "score", "grade", "grade_index",
                       "baseline_grade", "change_vs_kmeans", "grade_retention")]) &&
        all(own$change_vs_kmeans %in% c("up", "down", "same")) &&
        all(own$delta_grade_index == own$grade_index - own$baseline_grade_index),
      sprintf("行数=%d；change 分布：%s", nrow(own),
              paste(names(table(own$change_vs_kmeans)), as.integer(table(own$change_vs_kmeans)), sep = "=", collapse = ", ")))
  add("跨总体 kappa / 变化计数自洽",
      all(is.finite(comp$kappa_cross_pop)) && all(comp$kappa_cross_pop >= -1 & comp$kappa_cross_pop <= 1) &&
        all(abs(comp$pct_agree_cross_pop - (1 - comp$n_own_crosspop_changed / 38)) < 1e-12) &&
        all(comp$n_own_crosspop_changed >= 0 & comp$n_own_crosspop_changed <= 38) &&
        all(comp$n_own_score_only_changed >= 0) && all(comp$n_own_cut_only_changed >= 0),
      sprintf("kappa 范围 [%.3f, %.3f]；kmeans κ=%.3f，固定 50/75 κ=%.3f",
              min(comp$kappa_cross_pop), max(comp$kappa_cross_pop),
              comp$kappa_cross_pop[comp$scheme == "kmeans_1d" & comp$population == "merged_all"],
              comp$kappa_cross_pop[comp$scheme == "fixed_abs_50_75" & comp$population == "merged_all"]))
  add("字面三分位候选 33.3/66.7 在 38 辆上 General 空档已记录（未入主对比）",
      res$fixed_candidates$old_38_n_general[res$fixed_candidates$candidate == "fixed_abs_33_67"] == 0L &&
        !res$fixed_candidates$in_main_comparison[res$fixed_candidates$candidate == "fixed_abs_33_67"],
      sprintf("old_38 档位 %d/%d/%d；in_main=%s；merged 占比 %.1f%%/%.1f%%/%.1f%%",
              res$fixed_candidates$old_38_n_general[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              res$fixed_candidates$old_38_n_advanced[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              res$fixed_candidates$old_38_n_superior[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              res$fixed_candidates$in_main_comparison[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              100 * res$fixed_candidates$merged_share_general[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              100 * res$fixed_candidates$merged_share_advanced[res$fixed_candidates$candidate == "fixed_abs_33_67"],
              100 * res$fixed_candidates$merged_share_superior[res$fixed_candidates$candidate == "fixed_abs_33_67"]))
  dplyr::bind_rows(out)
}

# ---------------------------------------------------------------------
# 7. 图（2 张；全部 ggplot2:: 限定；不引入新包）
# ---------------------------------------------------------------------
.gc_theme <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1.6),
      plot.subtitle = ggplot2::element_text(colour = "grey35", size = base_size - 0.8,
                                            lineheight = 1.05),
      plot.caption = ggplot2::element_text(colour = "grey45", size = base_size - 2,
                                           hjust = 0, lineheight = 1.05),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold", size = base_size)
    )
}

.gc_fig01 <- function(res) {
  comp <- res$comparison
  meta <- .gc_scheme_meta()
  scheme_order <- meta$scheme
  pal <- .gc_scheme_colors()
  grade_cols <- CFG$grade$colors
  pop_levels <- c("Old 38 (n=38)", "Merged (n=5,898)")
  comp <- comp %>%
    dplyr::mutate(
      y = length(scheme_order) + 1L - match(scheme, scheme_order),
      pop_label = factor(ifelse(population == "old_38", pop_levels[1], pop_levels[2]),
                         levels = pop_levels)
    )
  seg <- comp %>%
    dplyr::transmute(
      pop_label, scheme, y, cut1, cut2,
      General = cut1, Advanced = cut2 - cut1, Superior = 100 - cut2
    ) %>%
    tidyr::pivot_longer(cols = c("General", "Advanced", "Superior"),
                        names_to = "grade", values_to = "len") %>%
    dplyr::mutate(
      grade = factor(grade, levels = CFG$grade$labels),
      xmin = dplyr::case_when(grade == "General" ~ 0,
                              grade == "Advanced" ~ cut1,
                              TRUE ~ cut2),
      xmax = xmin + len
    )
  # 得分分布条（底部 mini histogram）
  hist_df <- dplyr::bind_rows(
    tibble::tibble(pop_label = factor(pop_levels[1], levels = pop_levels),
                   score = res$inputs$s38$score),
    tibble::tibble(pop_label = factor(pop_levels[2], levels = pop_levels),
                   score = res$inputs$sm$score)
  ) %>%
    dplyr::mutate(bin = floor(score / 2) * 2) %>%
    dplyr::group_by(pop_label, bin) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(pop_label) %>%
    dplyr::mutate(ymin = 0.26, ymax = 0.26 + 0.42 * n / max(n)) %>%
    dplyr::ungroup()
  text_df <- comp %>%
    dplyr::mutate(lab = sprintf("%.1f / %.1f   ·   %.0f/%.0f/%.0f%%",
                                cut1, cut2,
                                100 * share_general, 100 * share_advanced,
                                100 * share_superior))
  y_breaks <- c(0.47, seq_along(scheme_order))
  y_labels <- c("得分分布", rev(scheme_order))
  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = hist_df,
                       ggplot2::aes(xmin = bin, xmax = bin + 2, ymin = ymin, ymax = ymax),
                       fill = "grey55", colour = "white", linewidth = 0.05, alpha = 0.45) +
    ggplot2::geom_rect(data = seg,
                       ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.33, ymax = y + 0.33,
                                    fill = grade),
                       colour = "white", linewidth = 0.35) +
    ggplot2::geom_text(data = text_df,
                       ggplot2::aes(x = 102, y = y, label = lab),
                       hjust = 0, size = 2.55, colour = "grey20") +
    ggplot2::scale_fill_manual(values = grade_cols, drop = FALSE) +
    ggplot2::scale_x_continuous(limits = c(0, 156), breaks = seq(0, 100, 20),
                                expand = c(0, 0)) +
    ggplot2::scale_y_continuous(breaks = y_breaks, labels = y_labels,
                                limits = c(0.12, length(scheme_order) + 0.72),
                                expand = c(0, 0)) +
    ggplot2::facet_wrap(~ pop_label, ncol = 2) +
    ggplot2::labs(
      title = "分级切点方案对比：切点位置、档位区间与占比（38 辆 vs 合并集 5,898 辆）",
      subtitle = "每行 = 一种方案；色块 = General / Advanced / Superior 三档区间；右侧数字 = 切点 c1 / c2 · 三档占比；底部灰条 = 该总体得分分布（2 分箱）",
      x = "综合得分（0–100）", y = NULL, fill = "档位",
      caption = paste0("读法：kmeans_1d、equal_quantile、jenks 在两个总体上各自重估；fixed_abs_* 在两总体共用固定阈值。",
                       "\nfixed_abs_33_67（题设示例）因 38 辆上 General 空档未纳入主对比（见 grade_cut_fixed_candidates.csv）。",
                       "\n固定 50/75 在两总体均保持较严格 Superior；合并集等分位把 Superior 门槛拉到 36.74，仅相当于 perf 池第 30.7 百分位。")
    ) +
    .gc_theme(10.5) +
    ggplot2::theme(
      panel.spacing = grid::unit(0.8, "lines"),
      legend.key.size = grid::unit(0.38, "cm"),
      axis.text.y = ggplot2::element_text(size = 7.6),
      strip.background = ggplot2::element_rect(fill = "grey94", colour = NA)
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 1))
  p
}

.gc_fig02 <- function(res) {
  comp <- res$comparison
  pal <- .gc_scheme_colors()
  scheme_order <- .gc_scheme_meta()$scheme
  pop_levels <- c("Old 38 (n=38)", "Merged (n=5,898)")
  comp <- comp %>%
    dplyr::mutate(
      pop_label = factor(ifelse(population == "old_38", pop_levels[1], pop_levels[2]),
                         levels = pop_levels),
      scheme_f = factor(scheme, levels = scheme_order),
      scheme_short = unname(.gc_short(scheme))
    )
  lab_merged <- comp %>% dplyr::filter(population == "merged_all")

  pA <- ggplot2::ggplot(comp, ggplot2::aes(x = silhouette, y = entropy_norm,
                                           colour = scheme_f, shape = pop_label)) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dotted", colour = "grey65", linewidth = 0.4) +
    ggplot2::geom_point(size = 2.9, alpha = 0.9) +
    ggrepel::geom_text_repel(
      data = lab_merged,
      ggplot2::aes(label = scheme_short),
      size = 2.45, show.legend = FALSE, max.overlaps = 50,
      min.segment.length = 0, seed = 11, colour = "grey20"
    ) +
    ggplot2::scale_colour_manual(values = pal, labels = unname(.gc_short(names(pal))),
                                 drop = FALSE) +
    ggplot2::scale_shape_manual(values = c(16, 17), drop = FALSE) +
    ggplot2::labs(
      title = "A. 分离度 vs 均衡性：轮廓系数高 ≠ 分档更有用",
      subtitle = "越靠右上越好；kmeans/jenks 轮廓最高但合并集 61% General；等分位最均衡但轮廓最低",
      x = "轮廓系数（silhouette，越高=簇越分离）",
      y = "归一化熵（1 = 三档完全均衡）",
      colour = "方案", shape = "总体"
    ) +
    .gc_theme(10.5) +
    ggplot2::theme(legend.position = "bottom",
                   legend.box = "vertical",
                   legend.key.size = grid::unit(0.34, "cm")) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2, order = 1),
                    shape = ggplot2::guide_legend(nrow = 1, order = 2))

  pB <- ggplot2::ggplot(comp, ggplot2::aes(x = silhouette, y = grade_retention_mean,
                                           colour = scheme_f, shape = pop_label)) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dotted", colour = "grey65", linewidth = 0.4) +
    ggplot2::geom_point(size = 2.9, alpha = 0.9) +
    ggplot2::annotate("text", x = 0.405, y = 1.008, hjust = 0, vjust = 1,
                      label = "fixed_abs_* = 1.0（固定阈值）",
                      size = 2.55, colour = "grey40") +
    ggplot2::scale_colour_manual(values = pal, drop = FALSE) +
    ggplot2::scale_shape_manual(values = c(16, 17), drop = FALSE) +
    ggplot2::labs(
      title = "B. 切点稳定性：bootstrap 下平均档位保持概率",
      subtitle = "固定阈值 = 1（切点不随样本变化，但也不自适应）；kmeans / 等分位 / Jenks 随总体重估而波动",
      x = "轮廓系数（silhouette）",
      y = "平均档位保持概率（bootstrap B=500）"
    ) +
    .gc_theme(10.5) +
    ggplot2::theme(legend.position = "none") +
    ggplot2::coord_cartesian(ylim = c(max(0.55, min(comp$grade_retention_mean) - 0.03), 1.015))

  # C：自有 38 辆在合并集切点下的档位（用合并集口径的 own_n_*）
  cdf <- comp %>%
    dplyr::filter(population == "merged_all") %>%
    dplyr::transmute(scheme_f, scheme_short,
                     General = own_n_general, Advanced = own_n_advanced,
                     Superior = own_n_superior) %>%
    tidyr::pivot_longer(cols = c("General", "Advanced", "Superior"),
                        names_to = "grade", values_to = "n") %>%
    dplyr::mutate(grade = factor(grade, levels = CFG$grade$labels),
                  share = n / 38,
                  scheme_short = factor(scheme_short,
                                        levels = unname(.gc_short(scheme_order))))
  pC <- ggplot2::ggplot(cdf, ggplot2::aes(x = scheme_short, y = share, fill = grade)) +
    ggplot2::geom_col(width = 0.68, colour = "white", linewidth = 0.15) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(n > 0, n, "")),
                       position = ggplot2::position_stack(vjust = 0.5),
                       size = 2.65, colour = "grey15") +
    ggplot2::scale_fill_manual(values = CFG$grade$colors, drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 1.002), breaks = seq(0, 1, 0.25),
                                labels = scales::percent_format(accuracy = 1),
                                expand = c(0, 0)) +
    ggplot2::labs(
      title = "C. 若用合并集切点，自有 38 辆会变成什么档位",
      subtitle = "基准 = 合并集 kmeans（0/6/32）；等分位把 35/38 抬成 Superior；固定 50/75 给出 5/11/22",
      x = NULL, y = "自有 38 辆占比", fill = "档位"
    ) +
    .gc_theme(10.5) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1, size = 8.2),
                   legend.position = "right",
                   legend.key.size = grid::unit(0.34, "cm"))

  # D：跨总体 kappa（38 辆口径 vs 合并集口径）
  ddf <- comp %>%
    dplyr::filter(population == "merged_all") %>%
    dplyr::mutate(scheme_short = factor(scheme_short, levels = rev(scheme_short)))
  pD <- ggplot2::ggplot(ddf, ggplot2::aes(x = scheme_short, y = kappa_cross_pop)) +
    ggplot2::geom_col(ggplot2::aes(fill = scheme_f), width = 0.66, alpha = 0.9) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dotted", colour = "grey55", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", kappa_cross_pop)),
                       hjust = -0.12, size = 2.65, colour = "grey15") +
    ggplot2::scale_fill_manual(values = pal, drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 1.12), breaks = seq(0, 1, 0.25),
                                expand = c(0, 0)) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "D. 跨总体一致性：同一辆自有车在两口径下的 Cohen κ",
      subtitle = "1 = 档位完全一致；固定阈值远高于重估切点。50/75 残余 2 辆变化来自权重→分数变化，非切点",
      x = NULL, y = "Cohen κ（38 辆口径 vs 合并集口径）"
    ) +
    .gc_theme(10.5) +
    ggplot2::theme(legend.position = "none",
                   axis.text.y = ggplot2::element_text(size = 8))

  patchwork::wrap_plots(pA, pB, pC, pD, ncol = 2, heights = c(1, 1)) +
    patchwork::plot_annotation(
      title = "切点方案的多维权衡：均衡性、分离度、稳定性、跨总体一致性与自有车影响",
      subtitle = "数据：38 辆（旧口径 minmax 权重）与合并集 5,898 辆（合并口径 minmax 权重）；bootstrap B=500；kappa 在自有 38 辆上计算",
      caption = paste0("注：fixed_abs_pool_tertile 的切点锚定 perf 池成员得分三分位（n=2,376），其 bootstrap 重抽样 perf 池；",
                       "其余 fixed 方案为固定阈值（sd=0、保持概率=1）。",
                       "\n等分位在合并集上把 Superior 门槛降到 36.74，仅相当于 perf 池第 30.7 百分位——这是『均衡』的代价。",
                       "\n详见 grade_cut_comparison.csv / grade_cut_stability.csv 与 equal_quantile_audit。"),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 14.5),
        plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.2),
        plot.caption = ggplot2::element_text(colour = "grey45", size = 8, hjust = 0, lineheight = 1.05)
      )
    )
}

.gc_make_figures <- function(res) {
  list(fig01 = .gc_fig01(res), fig02 = .gc_fig02(res))
}

# ---------------------------------------------------------------------
# 8. 导出（tables + 2 figures）
# ---------------------------------------------------------------------
export_grade_cutpoints <- function(res, tables_dir = CFG$paths$tables,
                                   figures_dir = CFG$paths$figures) {
  if (is.null(res$smoke)) res$smoke <- run_grade_cut_smoke_tests(res)
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character(0)
  wr <- function(x, name) {
    p <- file.path(tables_dir, name)
    readr::write_csv(x, p, na = "")
    paths <<- c(paths, p)
    invisible(p)
  }
  wr(res$comparison, "grade_cut_comparison.csv")
  wr(res$stability, "grade_cut_stability.csv")
  wr(res$own_impact, "grade_cut_own_impact.csv")
  wr(res$own_impact_wide, "grade_cut_own_impact_wide.csv")
  wr(res$own_movers, "grade_cut_own_movers.csv")
  wr(res$retention, "grade_cut_retention.csv")
  wr(res$bootstrap_raw, "grade_cut_bootstrap_raw.csv")
  wr(res$fixed_candidates, "grade_cut_fixed_candidates.csv")
  wr(res$recommendation$by_goal, "grade_cut_recommendation.csv")
  wr(res$summary$table, "grade_cut_summary.csv")
  wr(res$smoke, "grade_cut_smoke_tests.csv")

  figs <- tryCatch(.gc_make_figures(res), error = function(e) {
    warning("图形生成失败：", conditionMessage(e)); NULL
  })
  if (!is.null(figs)) {
    f1 <- file.path(figures_dir, "grade_cut_fig01_scheme_map.png")
    f2 <- file.path(figures_dir, "grade_cut_fig02_tradeoff.png")
    ggplot2::ggsave(f1, figs$fig01, width = 15.2, height = 7.4, dpi = 180, bg = "white")
    ggplot2::ggsave(f2, figs$fig02, width = 15.2, height = 11.8, dpi = 180, bg = "white")
    paths <- c(paths, f1, f2)
  }
  .log("已导出分级切点对比产物：", length(paths), " 个文件（表格 + 图）")
  invisible(paths)
}

# ---------------------------------------------------------------------
# 9. 独立运行入口
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .gc_require()
  cars <- load_our_cars(verbose = TRUE)
  res <- run_grade_cutpoints(cars, merged = NULL, boot_iters = 500L, verbose = TRUE)
  paths <- export_grade_cutpoints(res)
  cat("\n===== 关键指标（合并集）=====\n")
  print(res$comparison %>%
          dplyr::filter(population == "merged_all") %>%
          dplyr::select(scheme, cut1, cut2, share_general, share_advanced, share_superior,
                        silhouette, eta2, cut2_sd, grade_retention_mean, kappa_cross_pop,
                        own_n_general, own_n_advanced, own_n_superior),
        n = 20)
  cat("\n===== 关键指标（38 辆）=====\n")
  print(res$comparison %>%
          dplyr::filter(population == "old_38") %>%
          dplyr::select(scheme, cut1, cut2, share_general, share_advanced, share_superior,
                        silhouette, eta2, cut2_sd, grade_retention_mean),
        n = 20)
  cat("\n===== 推荐 =====\n")
  print(res$recommendation$by_goal %>%
          dplyr::select(goal_cn, recommended_scheme, alternative_scheme, evidence),
        n = 10, width = 200)
  cat("\n===== 冒烟测试 =====\n")
  print(res$smoke, n = 40)
  cat("\n通过 ", sum(res$smoke$passed), " / ", nrow(res$smoke), "\n", sep = "")
}
