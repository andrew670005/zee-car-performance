# =====================================================================
# 05_clustering.R — 多算法聚类 + k 选择 + 重抽样稳定性检验
# ---------------------------------------------------------------------
# 目的：替代旧报告里「PCA 取 PC1 → KMeans(k=3) 硬编码」的做法。
#   1. k 的选择有据可查：silhouette / gap / CH / DB / WSS 五个指标全部算出；
#      指标互相矛盾时如实记录，并按 CFG$cluster$k_final 兜底。
#   2. 稳定性量化：bootstrap 重抽样后重新聚类，计算与原聚类的 ARI
#      （均值、标准差、分位数）与各原始簇的 Jaccard 恢复率。
#   3. 四种算法（kmeans / Ward.D2 层次 / DBSCAN / GMM）并列比较，
#      DBSCAN 的噪声点（label = 0）单独报告，不隐藏、不强行凑 k。
#   4. 聚类只是无监督分组，不等于用户的 A/B/C/D/S/G 人工评级；
#      与 category / level 的 ARI 仅作描述性参考。
#
# 约定：
#   * 主分析用 CFG$core_metrics（hp, torque, maxsp, spup, weight，无缺失）；
#     bkmr 有 15 个缺失，只有显式传入 metrics = CFG$all_metrics 时才做
#     median 插补并记录（见 prepare_cluster_matrix 的 info$imputation）。
#   * 所有随机操作统一 set.seed(CFG$seed)（或调用参数 seed）。
#   * 依赖：cluster, mclust, fpc, dbscan（若 dbscan 不可用则回退 fpc::dbscan）。
#
# 主要导出（签名见各函数上方注释）：
#   prepare_cluster_matrix(cars, metrics = CFG$core_metrics)
#   select_k(X, k_range = CFG$cluster$k_range, seed = CFG$seed)
#   fit_clusters(X, k = 3L, methods = CFG$cluster$methods, seed = CFG$seed)
#   assess_stability(X, k = 3L, method = "kmeans", iters = CFG$cluster$boot_iters, seed = CFG$seed)
#   compare_methods(fits, X)
#   run_clustering(cars, k = CFG$cluster$k_final, seed = CFG$seed)
#   export_cluster_outputs(res, cars = NULL)   # 写 output/tables/cluster_*.csv 与 4 张图
# =====================================================================

# 依赖库路径（与项目其余脚本一致；R 4.6.1，Windows 用户库）
.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---------------------------------------------------------------------
# 0. 依赖与配置加载
# ---------------------------------------------------------------------
.cl_locate_root <- function() {
  cand <- character()
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env)) cand <- c(cand, env)
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && is.character(f) && nzchar(f[1])) {
      cand <- c(cand, dirname(dirname(normalizePath(f[1], winslash = "/", mustWork = FALSE))))
    }
  }
  cand <- c(cand, getwd())
  for (p in cand) {
    if (nzchar(p) && file.exists(file.path(p, "R", "00_config.R"))) {
      return(normalizePath(p, winslash = "/"))
    }
  }
  stop("无法定位项目根目录（未找到 R/00_config.R）。")
}
if (!exists("CFG", inherits = TRUE)) {
  .cl_root0 <- .cl_locate_root()
  source(file.path(.cl_root0, "R", "00_config.R"), encoding = "UTF-8")
}
if (!exists("load_our_cars", inherits = TRUE) &&
    file.exists(file.path(CFG$root, "R", "01_data.R"))) {
  source(file.path(CFG$root, "R", "01_data.R"), encoding = "UTF-8")
}

.cl_need <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("缺少 R 包 '", pkg, "'；请先安装（见 setup/packages_lock.csv）。")
  }
  invisible(TRUE)
}

# mclust::Mclust() 内部会用非限定名调用 mclustBIC（在 eval 环境中查找），
# 仅 requireNamespace("mclust") 不够，必须把 mclust attach 到搜索路径，否则报
# "could not find function mclustBIC"。因此在这里显式 attach（不改变函数行为）。
if (requireNamespace("mclust", quietly = TRUE)) {
  suppressPackageStartupMessages(library(mclust))
}
if (requireNamespace("cluster", quietly = TRUE)) {
  suppressPackageStartupMessages(library(cluster))
}

# 方法名规范化（接受 hclust 作为 hierarchical 的别名）
.cl_norm_method <- function(method) {
  m <- tolower(trimws(as.character(method)))
  alias <- c(hclust = "hierarchical", ward = "hierarchical", "ward.d2" = "hierarchical",
             "k-means" = "kmeans", mclust = "gmm")
  z <- unname(alias[m])
  ifelse(is.na(z), m, z)
}

.CL_METHODS <- c("kmeans", "hierarchical", "dbscan", "gmm")
.CL_LABEL_COLS <- c(kmeans = "cluster_kmeans", hierarchical = "cluster_hclust",
                    dbscan = "cluster_dbscan", gmm = "cluster_gmm")
.CL_RECOVER_THRESHOLD <- 0.75   # Jaccard >= 0.75 视为该簇被成功恢复（clusterboot 惯例）
.CL_STABLE_ARI <- 0.60          # 重抽样 ARI 均值低于 0.60 明确判为不稳定
.CL_BORDER_ARI <- 0.75          # 0.60-0.75 视为临界/仅探索
.CL_GAP_B <- 200L               # gap statistic 的参考分布抽样次数

# ---------------------------------------------------------------------
# 1. 内部工具
# ---------------------------------------------------------------------
.cl_or <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

# 校验/规范化聚类输入矩阵
.cl_check_matrix <- function(X) {
  if (is.data.frame(X)) X <- as.matrix(X)
  if (!is.matrix(X)) stop("X 必须是数值矩阵（或可转为矩阵的 data.frame）。")
  if (!is.numeric(X)) stop("X 必须为数值型。")
  storage.mode(X) <- "double"
  if (anyNA(X)) stop("X 含缺失值：请先用 prepare_cluster_matrix() 处理（median 插补会记录在 info$imputation）。")
  if (nrow(X) < 4L) stop("样本量过小（n < 4），无法进行聚类评估。")
  if (ncol(X) < 1L) stop("X 至少需要 1 列指标。")
  if (is.null(rownames(X))) rownames(X) <- paste0("obs_", seq_len(nrow(X)))
  if (anyDuplicated(rownames(X))) rownames(X) <- make.unique(rownames(X))
  X
}

# ARI 包装：NA 安全；mclust::adjustedRandIndex（Hubert & Arabie 1985）
.cl_ari <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 2L) return(NA_real_)
  val <- tryCatch(suppressWarnings(mclust::adjustedRandIndex(x[ok], y[ok])),
                  error = function(e) NA_real_)
  if (length(val) != 1L || !is.finite(val)) NA_real_ else as.numeric(val)
}

# 内部指标：silhouette / CH / DB / WSS
#   labels 中 0 视为 DBSCAN 噪声，先从指标计算中剔除；
#   剔除后不足 2 簇或 n <= K 时返回 NA（DBSCAN 只剩 1 簇即属此情形）。
#   Davies-Bouldin（1979）采用质心版：S_i = 簇内点到质心的平均欧氏距离，
#   M_ij = 两质心距离，DB = mean_i max_{j != i} (S_i + S_j) / M_ij。
.cl_internal_metrics <- function(X, labels) {
  X <- as.matrix(X)
  lab <- as.integer(labels)
  noise_n <- sum(lab == 0L, na.rm = TRUE)
  keep <- !is.na(lab) & lab != 0L
  Xs <- X[keep, , drop = FALSE]
  l <- lab[keep]
  u <- sort(unique(l))
  K <- length(u)
  ns <- nrow(Xs)
  out <- list(silhouette = NA_real_, ch = NA_real_, db = NA_real_, wss = NA_real_,
              k = K, noise_n = noise_n, n = ns)
  if (K < 2L || ns <= K) return(out)

  lf <- match(l, u)                       # 1..K 连续标签
  cents <- matrix(0, K, ncol(Xs))
  wss <- 0
  for (g in seq_len(K)) {
    idx <- which(lf == g)
    cg <- colMeans(Xs[idx, , drop = FALSE])
    cents[g, ] <- cg
    wss <- wss + sum((Xs[idx, , drop = FALSE] -
                        matrix(cg, length(idx), ncol(Xs), byrow = TRUE))^2)
  }
  totss <- sum(sweep(Xs, 2, colMeans(Xs), "-")^2)
  ch <- if (wss > 0 && ns > K) ((totss - wss) / (K - 1)) / (wss / (ns - K)) else NA_real_

  sil <- tryCatch({
    s <- cluster::silhouette(lf, stats::dist(Xs))
    mean(s[, "sil_width"])
  }, error = function(e) NA_real_)

  S <- numeric(K)
  for (g in seq_len(K)) {
    idx <- which(lf == g)
    S[g] <- mean(sqrt(rowSums((Xs[idx, , drop = FALSE] -
                                 matrix(cents[g, ], length(idx), ncol(Xs), byrow = TRUE))^2)))
  }
  M <- as.matrix(stats::dist(cents))
  diag(M) <- Inf
  db <- mean(vapply(seq_len(K), function(i) max((S[i] + S[-i]) / M[i, -i]), numeric(1)))
  if (!is.finite(db)) db <- NA_real_

  out$silhouette <- sil
  out$ch <- ch
  out$db <- db
  out$wss <- wss
  out
}

# 外部标签：优先用 prepare_cluster_matrix() 挂在 X 上的 attr("external")，
# 没有则回退读 data/derived/our_cars.csv，并按 rownames(X) 对齐。
.cl_get_external <- function(X) {
  rn <- rownames(X)
  ext <- attr(X, "external", exact = TRUE)
  if (is.null(ext)) {
    f <- file.path(CFG$paths$derived, "our_cars.csv")
    if (!file.exists(f)) return(NULL)
    d <- tryCatch(readr::read_csv(f, show_col_types = FALSE, progress = FALSE),
                  error = function(e) NULL)
    if (is.null(d)) return(NULL)
    ext <- tibble::tibble(Model = as.character(d$Model))
    if ("category" %in% names(d)) ext$category <- as.character(d$category)
    if ("level" %in% names(d)) ext$level <- as.character(d$level)
    if ("level_source" %in% names(d)) ext$level_source <- as.character(d$level_source)
  } else {
    ext <- tibble::as_tibble(ext)
    ext$Model <- as.character(ext$Model)
  }
  idx <- match(rn, ext$Model)
  out <- ext[idx, , drop = FALSE]
  out$Model <- rn
  if (!("category" %in% names(out)) && !("level" %in% names(out))) return(NULL)
  out
}

# DBSCAN 参数自动选择（kNN 距离图的拐点）
#   规则（全部显式）：
#     1) minPts = max(4, ceiling(sqrt(n)))。n = 38 → minPts = 7；
#     2) kNN 的 k = minPts - 1 = 6（不含自身）；
#     3) 将 38 个点的 6-NN 距离升序排列，拐点取「二阶差分最大」处
#        （即斜率突然变陡、从稠密区过渡到稀疏区的位置），
#        eps = 该处对应的 6-NN 距离。
#   不手调 eps；eps 网格扫描仅用于敏感性展示（见 run_clustering 的 eps_scan）。
.cl_dbscan_params <- function(X, minPts = NULL) {
  X <- as.matrix(X)
  n <- nrow(X)
  if (is.null(minPts)) minPts <- max(4L, as.integer(ceiling(sqrt(n))))
  minPts <- as.integer(minPts)
  if (minPts < 2L || minPts > n) stop("minPts 必须在 [2, n] 内。")
  knn_k <- max(1L, minPts - 1L)
  d <- as.matrix(stats::dist(X))
  diag(d) <- Inf
  knn_d <- apply(d, 1, function(r) sort(r)[knn_k])
  names(knn_d) <- rownames(X)
  ord <- order(knn_d)
  dk <- unname(knn_d[ord])
  if (length(dk) < 4L) stop("样本过少，无法用二阶差分确定 kNN 拐点。")
  d2 <- diff(dk, differences = 2L)
  knee_i <- which.max(d2) + 1L            # dk 中的下标（2..n-1）
  eps <- unname(dk[knee_i])
  list(eps = eps, minPts = minPts, knn_k = knn_k, knn_dist = dk,
       knn_order = ord, knee_index = as.integer(knee_i),
       knee_model = rownames(X)[ord[knee_i]],
       rule = sprintf(paste0("minPts = max(4, ceiling(sqrt(n))) = %d; kNN k = minPts - 1 = %d; ",
                             "eps = sorted %d-NN distance at the knee = argmax second difference = %.4f ",
                             "(rank %d/%d)"), minPts, knn_k, knn_k, eps, knee_i, n))
}

# DBSCAN 标签（优先 dbscan 包，缺则 fpc::dbscan；0 = noise）
.cl_dbscan_labels <- function(X, eps, minPts) {
  if (requireNamespace("dbscan", quietly = TRUE)) {
    fit <- dbscan::dbscan(X, eps = eps, minPts = minPts)
    return(as.integer(fit$cluster))
  }
  if (requireNamespace("fpc", quietly = TRUE)) {
    fit <- fpc::dbscan(X, eps = eps, MinPts = minPts, method = "raw",
                       scale = FALSE, showplot = FALSE)
    return(as.integer(fit$cluster))
  }
  stop("DBSCAN 需要 dbscan 或 fpc 包。")
}

# 确定性/随机算法在 bootstrap 重抽样上的单次拟合（供 assess_stability 使用）
.cl_boot_fit <- function(Xb, method, k, params) {
  n <- nrow(Xb)
  if (method == "kmeans") {
    km <- stats::kmeans(Xb, centers = k, nstart = 50L, iter.max = 100L)
    list(labels = as.integer(km$cluster), model_name = NA_character_)
  } else if (method == "hierarchical") {
    hc <- stats::hclust(stats::dist(Xb), method = "ward.D2")
    list(labels = as.integer(stats::cutree(hc, k = k)), model_name = NA_character_)
  } else if (method == "dbscan") {
    list(labels = .cl_dbscan_labels(Xb, eps = params$eps, minPts = params$minPts),
         model_name = NA_character_)
  } else if (method == "gmm") {
    gm <- tryCatch(mclust::Mclust(Xb, G = k, verbose = FALSE), error = function(e) NULL)
    if (is.null(gm)) {
      list(labels = rep(NA_integer_, n), model_name = "FAILED")
    } else {
      list(labels = as.integer(gm$classification), model_name = as.character(gm$modelName))
    }
  } else {
    stop("未知方法：", method)
  }
}

# ---------------------------------------------------------------------
# 2. prepare_cluster_matrix
# ---------------------------------------------------------------------
# 方向统一（direction == "lower" 的指标取负）→ z-score 标准化。
# 缺失值：若所选 metrics 含缺失（例如 bkmr 缺 15/38），先按该指标中位数插补，
#         并把缺失数、插补值、被插补车型写入 info$imputation。
# 返回：list(X = 38×p 数值矩阵（行名 = Model，列名 = 指标）， info = list(...))
prepare_cluster_matrix <- function(cars, metrics = CFG$core_metrics) {
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble。")
  if (!("Model" %in% names(cars))) stop("cars 缺少 Model 列。")
  metrics <- unique(as.character(metrics))
  if (length(metrics) == 0L) stop("metrics 不能为空。")
  bad <- setdiff(metrics, names(cars))
  if (length(bad)) stop("cars 缺少指标列：", paste(bad, collapse = ", "))
  unknown <- setdiff(metrics, CFG$metrics$var)
  if (length(unknown)) stop("CFG$metrics 未登记指标：", paste(unknown, collapse = ", "))
  for (m in metrics) if (!is.numeric(cars[[m]])) stop("指标列 ", m, " 不是数值型。")

  n <- nrow(cars)
  raw <- as.matrix(cars[, metrics, drop = FALSE])
  storage.mode(raw) <- "double"
  rownames(raw) <- as.character(cars$Model)
  if (anyDuplicated(rownames(raw))) stop("Model 存在重复，无法作为行名。")

  # --- 缺失值：median 插补并记录 ---
  imp_list <- vector("list", length(metrics))
  for (j in seq_along(metrics)) {
    m <- metrics[j]
    na_idx <- which(is.na(raw[, m]))
    n_na <- length(na_idx)
    if (n_na == n) stop("指标 ", m, " 全部缺失，无法插补。")
    med <- if (n_na > 0L) stats::median(raw[, m], na.rm = TRUE) else NA_real_
    if (n_na > 0L) raw[na_idx, m] <- med
    imp_list[[j]] <- tibble::tibble(
      metric = m, n_missing = as.integer(n_na), n_imputed = as.integer(n_na),
      impute_value = med,
      imputed_models = if (n_na > 0L) paste(as.character(cars$Model[na_idx]), collapse = "; ") else "",
      method = if (n_na > 0L) "median" else "none"
    )
  }
  imputation <- dplyr::bind_rows(imp_list)

  # --- 方向统一：lower 取负 ---
  dirs <- stats::setNames(CFG$metrics$direction[match(metrics, CFG$metrics$var)], metrics)
  sign <- ifelse(dirs == "lower", -1, 1)
  Xd <- sweep(raw, 2, sign, "*")

  # --- z-score（样本标准差 n-1，与 scale() 一致）---
  center <- colMeans(Xd)
  sds <- apply(Xd, 2, stats::sd)
  if (any(!is.finite(sds)) || any(sds == 0)) {
    stop("以下指标方差为 0，无法标准化：", paste(metrics[!is.finite(sds) | sds == 0], collapse = ", "))
  }
  Z <- sweep(sweep(Xd, 2, center, "-"), 2, sds, "/")
  dimnames(Z) <- list(as.character(cars$Model), metrics)

  # --- 外部标签（仅用于描述性比较，不是真值）---
  ext <- tibble::tibble(Model = as.character(cars$Model))
  if ("category" %in% names(cars)) ext$category <- as.character(cars$category)
  if ("level" %in% names(cars)) ext$level <- as.character(cars$level)
  if ("level_source" %in% names(cars)) ext$level_source <- as.character(cars$level_source)

  attr(Z, "external") <- ext
  attr(Z, "metrics") <- metrics
  attr(Z, "directions") <- dirs

  n_imp <- sum(imputation$n_missing)
  info <- list(
    metrics = metrics, n = n, p = length(metrics),
    directions = dirs, sign = sign,
    imputation = imputation, n_imputed = as.integer(n_imp),
    center = center, scale = sds,
    standardize = "z-score: (sign * value - center) / sample_sd (n-1)",
    external = ext,
    note = if (n_imp > 0L) {
      paste0("Missing values were median-imputed before standardization: ",
             paste(sprintf("%s=%d", imputation$metric[imputation$n_missing > 0],
                           imputation$n_missing[imputation$n_missing > 0]), collapse = ", "),
             ". Imputed rows: ",
             paste(imputation$imputed_models[imputation$n_missing > 0], collapse = " | "))
    } else "No missing values in the selected metrics; no imputation was needed."
  )
  list(X = Z, info = info)
}

# ---------------------------------------------------------------------
# 3. select_k
# ---------------------------------------------------------------------
# 对 k_range 中每个 k 计算（均基于 kmeans，nstart=50, iter.max=100）：
#   silhouette : 平均轮廓宽度（cluster::silhouette，欧氏距离）
#   gap        : Tibshirani et al. (2001) gap statistic；cluster::clusGap，
#                B = 200，参考分布为 scaledPCA 均匀分布，K.max = max(k)+1
#   ch         : Calinski-Harabasz = (B/(k-1)) / (W/(n-k))
#   db         : Davies-Bouldin（质心版，越小越好）
#   wss        : 簇内平方和（kmeans$tot.withinss）
# 推荐 k 的规则（显式、可复核）：
#   silhouette = argmax；gap = 1-SE 规则（最小 k 使 Gap(k) >= Gap(k+1) - SE(k+1)）；
#   ch = argmax；db = argmin；wss = 二阶差分最大处（肘部）。
#   五个指标全部指向同一个 k 才直接采用该 k；否则视为矛盾，
#   按契约用 CFG$cluster$k_final 兜底。少数票/多数票同时记录在 decision 中。
# 返回 tibble(k, silhouette, gap, gap_se, ch, db, wss, recommended)，
#   并挂 attributes：recommended_k / criterion_picks / decision。
select_k <- function(X, k_range = CFG$cluster$k_range, seed = CFG$seed) {
  .cl_need("cluster")
  X <- .cl_check_matrix(X)
  n <- nrow(X)
  k_range <- sort(unique(as.integer(k_range)))
  k_range <- k_range[k_range >= 2L & k_range < n]
  if (length(k_range) == 0L) stop("k_range 中没有合法的 k（需 2 <= k < n）。")

  m <- length(k_range)
  sil <- ch <- db <- wss <- numeric(m)
  for (i in seq_len(m)) {
    k <- k_range[i]
    set.seed(seed)
    km <- stats::kmeans(X, centers = k, nstart = 50L, iter.max = 100L)
    q <- .cl_internal_metrics(X, km$cluster)
    sil[i] <- q$silhouette
    ch[i] <- q$ch
    db[i] <- q$db
    wss[i] <- km$tot.withinss
  }

  # gap statistic：K.max 多算一个，供 1-SE 规则比较 Gap(k+1)
  Kmax <- max(k_range) + 1L
  set.seed(seed)
  gap_fit <- cluster::clusGap(
    X,
    FUNcluster = function(x, kk) stats::kmeans(x, centers = kk, nstart = 25L, iter.max = 100L),
    K.max = Kmax, B = .CL_GAP_B, d.power = 1, spaceH0 = "scaledPCA", verbose = FALSE
  )
  # clusGap 的 Tab 第 k 行对应 k = 1..Kmax（源码：for (k in 1:K.max)）
  gap <- as.numeric(gap_fit$Tab[k_range, "gap"])
  gap_se <- as.numeric(gap_fit$Tab[k_range, "SE.sim"])

  # ---- 各准则的 pick ----
  sil_pick <- as.integer(k_range[which.max(sil)])
  gap_ok <- vapply(k_range, function(kk) {
    isTRUE(gap_fit$Tab[kk, "gap"] >= gap_fit$Tab[kk + 1L, "gap"] - gap_fit$Tab[kk + 1L, "SE.sim"])
  }, logical(1))
  gap_pick <- if (any(gap_ok)) as.integer(k_range[which(gap_ok)[1L]]) else as.integer(k_range[which.max(gap)])
  gap_global_max <- as.integer(k_range[which.max(gap)])
  ch_pick <- as.integer(k_range[which.max(ch)])
  db_pick <- as.integer(k_range[which.min(db)])
  wss_pick <- if (m >= 3L) as.integer(k_range[which.max(diff(wss, differences = 2L)) + 1L]) else NA_integer_
  wss_rel_pick <- if (m >= 2L) as.integer(k_range[which.max(-diff(wss) / utils::head(wss, -1L)) + 1L]) else NA_integer_

  picks <- c(silhouette = sil_pick, gap = gap_pick, ch = ch_pick, db = db_pick)
  if (!is.na(wss_pick)) picks <- c(picks, wss = wss_pick)
  votes <- table(picks)
  majority_k <- if (max(votes) > length(picks) / 2) as.integer(names(votes)[which.max(votes)]) else NA_integer_
  unanimous <- length(unique(picks)) == 1L
  k_final_cfg <- as.integer(CFG$cluster$k_final)
  recommended_k <- if (unanimous) as.integer(picks[[1]]) else
    if (k_final_cfg %in% k_range) k_final_cfg else
      if (!is.na(majority_k)) majority_k else gap_global_max
  fallback_used <- !unanimous

  picks_txt <- paste(sprintf("%s=%d", names(picks), as.integer(picks)), collapse = ", ")
  support_txt <- if (recommended_k %in% picks) {
    sprintf("k=%d is supported by %s", recommended_k,
            paste(names(picks)[picks == recommended_k], collapse = "/"))
  } else {
    sprintf("no criterion supports k=%d", recommended_k)
  }
  rationale <- if (unanimous) {
    sprintf("All %d criteria (%s) agree on k=%d.", length(picks), picks_txt, recommended_k)
  } else {
    sprintf(paste0("Criteria disagree (%s). Per contract, fallback to CFG$cluster$k_final = %d. ",
                   "Data-driven majority = %s; silhouette/gap pick k=%d; %s on this data."),
            picks_txt, recommended_k,
            if (is.na(majority_k)) "none" else as.character(majority_k),
            sil_pick, support_txt)
  }
  decision <- list(
    recommended_k = as.integer(recommended_k), fallback_used = fallback_used,
    unanimous = unanimous, criterion_picks = picks, votes = as.list(votes),
    majority_k = majority_k, gap_global_max_k = gap_global_max,
    wss_relative_drop_k = wss_rel_pick, gap_B = .CL_GAP_B,
    k_range = k_range, k_final = k_final_cfg, rationale = rationale
  )

  vote_n <- vapply(k_range, function(kk) as.integer(sum(picks == kk)), integer(1))
  out <- tibble::tibble(
    k = as.integer(k_range), silhouette = sil, gap = gap, gap_se = gap_se,
    ch = ch, db = db, wss = wss, recommended = k_range == recommended_k,
    vote_n = vote_n
  )
  attr(out, "recommended_k") <- as.integer(recommended_k)
  attr(out, "criterion_picks") <- picks
  attr(out, "decision") <- decision
  attr(out, "gap_B") <- .CL_GAP_B
  out
}

# ---------------------------------------------------------------------
# 4. fit_clusters
# ---------------------------------------------------------------------
# 四种方法，返回 list(method = list(labels, model, k_effective, params, ...))：
#   kmeans       : kmeans(nstart=50, iter.max=100), set.seed(seed)
#   hierarchical : hclust(dist, ward.D2) + cutree(k)
#   dbscan       : 自动 eps（见 .cl_dbscan_params），MinPts = max(4, ceiling(sqrt(n)));
#                  噪声点 label = 0；k_effective = 非噪声簇数（可能 < k，甚至为 0/1）
#   gmm          : mclust::Mclust(X, G=k)（默认按 BIC 选协方差模型），
#                  k_effective = 非空成分数
# 注意：DBSCAN 不使用 k 作为参数；k_effective 如实报告。
fit_clusters <- function(X, k = 3L, methods = CFG$cluster$methods, seed = CFG$seed) {
  X <- .cl_check_matrix(X)
  n <- nrow(X); k <- as.integer(k)
  if (length(k) != 1L || is.na(k) || k < 2L || k >= n) stop("k 必须是 2 <= k < n 的整数。")
  methods <- unique(.cl_norm_method(methods))
  if (length(methods) == 0L) stop("methods 不能为空。")
  bad <- setdiff(methods, .CL_METHODS)
  if (length(bad)) stop("未知聚类方法：", paste(bad, collapse = ", "))
  rn <- rownames(X)
  out <- list()

  for (m in methods) {
    if (m == "kmeans") {
      set.seed(seed)
      km <- stats::kmeans(X, centers = k, nstart = 50L, iter.max = 100L)
      lab <- as.integer(km$cluster); names(lab) <- rn
      out$kmeans <- list(labels = lab, model = km, k_effective = length(unique(lab)),
                         params = list(k = k, nstart = 50L, iter.max = 100L))
    } else if (m == "hierarchical") {
      set.seed(seed)
      hc <- stats::hclust(stats::dist(X), method = "ward.D2")
      lab <- as.integer(stats::cutree(hc, k = k)); names(lab) <- rn
      out$hierarchical <- list(labels = lab, model = hc, k_effective = length(unique(lab)),
                               params = list(k = k, method = "ward.D2", distance = "euclidean"))
    } else if (m == "dbscan") {
      dp <- .cl_dbscan_params(X)
      fit <- if (requireNamespace("dbscan", quietly = TRUE)) {
        dbscan::dbscan(X, eps = dp$eps, minPts = dp$minPts)
      } else {
        fpc::dbscan(X, eps = dp$eps, MinPts = dp$minPts, method = "raw",
                    scale = FALSE, showplot = FALSE)
      }
      lab <- as.integer(fit$cluster); names(lab) <- rn
      k_eff <- length(unique(lab[lab != 0L]))
      out$dbscan <- list(labels = lab, model = fit, k_effective = k_eff,
                         n_noise = as.integer(sum(lab == 0L)),
                         eps = dp$eps, minPts = dp$minPts,
                         params = list(eps = dp$eps, minPts = dp$minPts, knn_k = dp$knn_k,
                                       knee_index = dp$knee_index, knee_model = dp$knee_model,
                                       eps_rule = dp$rule),
                         diagnostics = dp)
    } else if (m == "gmm") {
      set.seed(seed)
      gm <- tryCatch(mclust::Mclust(X, G = k, verbose = FALSE), error = function(e) NULL)
      if (is.null(gm)) stop("mclust::Mclust 拟合失败（G = ", k, "）。")
      lab <- as.integer(gm$classification); names(lab) <- rn
      out$gmm <- list(labels = lab, model = gm, k_effective = length(unique(lab)),
                      model_name = as.character(gm$modelName),
                      bic = unname(gm$bic), loglik = unname(gm$loglik),
                      params = list(k = k, G = k,
                                    modelName = as.character(gm$modelName),
                                    initialization = "mclust default (hierarchical-based)"))
    }
  }
  out
}

# ---------------------------------------------------------------------
# 5. assess_stability
# ---------------------------------------------------------------------
# 重抽样稳定性（自实现；与 fpc::clusterboot 的 boot 方案同思路）：
#   每次有放回抽取 n = 38 辆车（idx），在 X[idx, ] 上重新聚类（参数固定：
#   kmeans nstart=50；Ward.D2；DBSCAN 沿用全样本选出的 eps / minPts；
#   GMM 仍为 Mclust(G=k)），然后：
#     * ARI = adjustedRandIndex(原始标签[idx], 重抽样标签)：38 个抽样位置上的 ARI；
#     * 对每个原始簇 c：A = (原始标签[idx] == c)，B = (重抽样标签 == g)，
#       Jaccard = |A ∩ B| / |A ∪ B|，取所有非噪声 g 的最大值；
#       Jaccard >= 0.75 记为该簇在本轮被成功恢复；
#     * cluster_recovery[c] = 500 轮中簇 c 被成功恢复的比例；
#       mean_jaccard[c] = 500 轮最佳 Jaccard 的均值。
#   与 clusterboot 的差别：clusterboot 默认对 unique(bsamp) 计算；本实现保留
#   重复抽样（38 个位置），与 ARI 的抽样口径一致。run_clustering 里另附
#   clusterboot(B=100) 的交叉核对（kmeans）。
#   注意：DBSCAN 的 noise=0 在 ARI 中视为单独一类；恢复率只针对非噪声簇。
# 返回 list(mean_ari, sd_ari, median_ari, q05/q25/q75/q95_ari, min/max_ari,
#           prop_ari_ge_0.6, per_iter (数值向量), per_iter_tbl (tibble),
#           cluster_recovery (命名向量), mean_jaccard (命名向量),
#           original, interpretation, ...)。
assess_stability <- function(X, k = 3L, method = "kmeans",
                             iters = CFG$cluster$boot_iters, seed = CFG$seed) {
  X <- .cl_check_matrix(X)
  n <- nrow(X); k <- as.integer(k); iters <- as.integer(iters)
  method <- .cl_norm_method(method)
  if (!(method %in% .CL_METHODS)) stop("未知方法：", method)
  if (k < 2L || k >= n) stop("k 必须是 2 <= k < n 的整数。")
  if (is.na(iters) || iters < 2L) stop("iters 至少为 2。")

  set.seed(seed)
  orig_fit <- fit_clusters(X, k = k, methods = method, seed = seed)[[method]]
  orig_labels <- as.integer(orig_fit$labels)
  params <- orig_fit$params
  orig_clusters <- sort(unique(orig_labels[orig_labels != 0L]))
  nc <- length(orig_clusters)

  ari <- rep(NA_real_, iters)
  n_noise <- rep(NA_integer_, iters)
  k_eff <- rep(NA_integer_, iters)
  model_used <- rep(NA_character_, iters)
  jac <- matrix(NA_real_, iters, nc)
  rec <- matrix(NA_real_, iters, nc)

  set.seed(seed)
  for (i in seq_len(iters)) {
    idx <- sample.int(n, n, replace = TRUE)
    Xb <- X[idx, , drop = FALSE]
    bf <- tryCatch(.cl_boot_fit(Xb, method, k, params),
                   error = function(e) list(labels = rep(NA_integer_, n), model_name = "FAILED"))
    lab <- bf$labels
    model_used[i] <- bf$model_name
    if (length(lab) != n || anyNA(lab)) next
    n_noise[i] <- as.integer(sum(lab == 0L))
    k_eff[i] <- as.integer(length(unique(lab[lab != 0L])))
    ari[i] <- .cl_ari(orig_labels[idx], lab)
    if (nc > 0L) {
      o <- orig_labels[idx]
      cand <- setdiff(unique(lab), 0L)
      for (ci in seq_len(nc)) {
        A <- (o == orig_clusters[ci])
        best <- 0
        for (g in cand) {
          B <- (lab == g)
          u <- sum(A | B)
          jv <- if (u > 0) sum(A & B) / u else 0
          if (jv > best) best <- jv
        }
        jac[i, ci] <- best
        rec[i, ci] <- as.numeric(best >= .CL_RECOVER_THRESHOLD)
      }
    }
  }

  ok <- is.finite(ari)
  n_ok <- sum(ok); n_fail <- iters - n_ok
  mean_ari <- if (n_ok > 0L) mean(ari[ok]) else NA_real_
  sd_ari <- if (n_ok > 1L) stats::sd(ari[ok]) else NA_real_
  qs <- if (n_ok > 0L) stats::quantile(ari[ok], c(0.05, 0.25, 0.5, 0.75, 0.95),
                                      names = FALSE, type = 7) else rep(NA_real_, 5)

  col_stat <- function(mat, fun) {
    if (ncol(mat) == 0L) return(numeric(0))
    v <- apply(mat, 2, function(z) if (all(is.na(z))) NA_real_ else fun(z, na.rm = TRUE))
    stats::setNames(as.numeric(v), as.character(orig_clusters))
  }
  cluster_recovery <- col_stat(rec, mean)
  mean_jaccard <- col_stat(jac, mean)

  per_iter_tbl <- tibble::tibble(
    iter = seq_len(iters), ari = ari,
    k_effective = as.integer(k_eff), n_noise = as.integer(n_noise),
    model = model_used
  )
  for (ci in seq_len(nc)) {
    per_iter_tbl[[paste0("jaccard_c", orig_clusters[ci])]] <- jac[, ci]
  }

  model_selection <- if (method == "gmm") table(model_used, useNA = "ifany") else NULL
  if (method == "dbscan" && orig_fit$k_effective < k) {
    interpretation <- sprintf(paste0("not comparable to %d-cluster stability: DBSCAN k_effective = %d; ",
                                     "the partition is one dominant cluster + noise, so ARI measures ",
                                     "stability of that degenerate partition"), k, orig_fit$k_effective)
    caveat <- "DBSCAN noise (label 0) is treated as its own cluster in ARI; recovery is for the non-noise cluster only."
  } else if (is.na(mean_ari)) {
    interpretation <- "stability not estimable (all bootstrap fits failed or ARI undefined)"
    caveat <- ""
  } else if (mean_ari < .CL_STABLE_ARI) {
    interpretation <- sprintf("UNSTABLE: mean bootstrap ARI = %.3f < %.2f (sd = %.3f)", mean_ari, .CL_STABLE_ARI, sd_ari)
    caveat <- "Bootstrap resamples can put two clusters in different local optima; treat labels as exploratory only."
  } else if (mean_ari < .CL_BORDER_ARI) {
    interpretation <- sprintf("BORDERLINE: mean bootstrap ARI = %.3f in [%.2f, %.2f) (sd = %.3f); exploratory only", mean_ari, .CL_STABLE_ARI, .CL_BORDER_ARI, sd_ari)
    caveat <- "Above 0.60 but below 0.75; not stable enough to serve as a grade."
  } else {
    interpretation <- sprintf("STABLE: mean bootstrap ARI = %.3f >= %.2f (sd = %.3f)", mean_ari, .CL_BORDER_ARI, sd_ari)
    caveat <- ""
  }
  if (method == "gmm") {
    caveat <- paste0("mclust re-selects the covariance model by BIC in every resample (models observed: ",
                     paste(sprintf("%s=%d", names(model_selection), as.integer(model_selection)), collapse = ", "),
                     "). Model switching contributes to instability.")
  }
  if (method == "dbscan" && n_ok > 0L) {
    caveat <- paste0(caveat, sprintf(" Bootstrap noise count: mean %.2f, range %d-%d (eps/minPts fixed at full-data values).",
                                     mean(n_noise, na.rm = TRUE), min(n_noise, na.rm = TRUE), max(n_noise, na.rm = TRUE)))
  }

  list(
    method = method, k = as.integer(k), iters = iters, n_fail = as.integer(n_fail),
    mean_ari = mean_ari, sd_ari = sd_ari, median_ari = qs[3],
    q05_ari = qs[1], q25_ari = qs[2], q75_ari = qs[4], q95_ari = qs[5],
    min_ari = if (n_ok > 0L) min(ari[ok]) else NA_real_,
    max_ari = if (n_ok > 0L) max(ari[ok]) else NA_real_,
    prop_ari_ge_0.6 = if (n_ok > 0L) mean(ari[ok] >= .CL_STABLE_ARI) else NA_real_,
    prop_ari_ge_0.8 = if (n_ok > 0L) mean(ari[ok] >= 0.80) else NA_real_,
    per_iter = ari, per_iter_tbl = per_iter_tbl,
    cluster_recovery = cluster_recovery, mean_jaccard = mean_jaccard,
    recovery_threshold = .CL_RECOVER_THRESHOLD,
    original = list(labels = orig_labels, k_effective = orig_fit$k_effective,
                    n_noise = if (!is.null(orig_fit$n_noise)) orig_fit$n_noise else 0L,
                    sizes = table(factor(orig_labels, levels = sort(unique(orig_labels))))),
    model_selection = model_selection,
    interpretation = interpretation, caveat = caveat
  )
}

# ---------------------------------------------------------------------
# 6. compare_methods
# ---------------------------------------------------------------------
# 返回 tibble：type ("method-method" / "method-external:category" /
#   "method-external:level"), method_a, method_b, n, ari, ari_nonnoise,
#   n_nonnoise, note。
#   * ari 对 DBSCAN 的 noise=0 按「单独一类」计入（主口径）；
#   * ari_nonnoise 剔除任一方法标为噪声的点（无噪声方法则等于 ari）；
#   * 同时挂 attr "ari_matrix"（方法 + category + level 的对称矩阵，含噪声）。
#   * category / level 是人工/平台标签，仅作描述性参考，不是聚类真值。
compare_methods <- function(fits, X) {
  X <- .cl_check_matrix(X)
  n <- nrow(X)
  mods <- names(fits)
  if (is.null(mods) || length(mods) == 0L) stop("fits 必须是有名字的 list（每种方法一个元素）。")
  labs <- lapply(fits, function(f) as.integer(f$labels))
  for (m in mods) if (length(labs[[m]]) != n) stop("方法 ", m, " 的标签长度与 X 行数不一致。")

  ext <- .cl_get_external(X)
  ext_vars <- if (!is.null(ext)) intersect(c("category", "level"), names(ext)) else character()
  rows <- list()

  for (i in seq_along(mods)) for (j in seq_along(mods)) {
    if (i >= j) next
    a <- labs[[i]]; b <- labs[[j]]
    keep <- a != 0L & b != 0L
    db_noise <- any(a == 0L) || any(b == 0L)
    rows[[length(rows) + 1L]] <- tibble::tibble(
      type = "method-method", method_a = mods[i], method_b = mods[j],
      n = as.integer(n), ari = .cl_ari(a, b),
      ari_nonnoise = .cl_ari(a[keep], b[keep]), n_nonnoise = as.integer(sum(keep)),
      note = if (db_noise) "DBSCAN noise (label 0) treated as its own cluster in ari; ari_nonnoise excludes noise points" else "no noise labels; ari_nonnoise equals ari"
    )
  }

  for (m in mods) for (v in ext_vars) {
    a <- labs[[m]]; b <- ext[[v]]
    keep <- a != 0L & !is.na(b)
    db_noise <- any(a == 0L)
    rows[[length(rows) + 1L]] <- tibble::tibble(
      type = paste0("method-external:", v), method_a = m, method_b = v,
      n = as.integer(sum(!is.na(b))), ari = .cl_ari(a, b),
      ari_nonnoise = .cl_ari(a[keep], b[keep]), n_nonnoise = as.integer(sum(keep)),
      note = paste0("descriptive only: ", v, " is not a ground-truth performance grade; ",
                    if (db_noise) "DBSCAN noise excluded in ari_nonnoise" else "no noise labels")
    )
  }
  out <- dplyr::bind_rows(rows)

  # ARI 矩阵（方法 + 外部标签；DBSCAN 噪声按单独一类）
  all_lab <- labs
  if (!is.null(ext)) for (v in ext_vars) all_lab[[v]] <- ext[[v]]
  nm <- names(all_lab)
  M <- matrix(1, length(nm), length(nm), dimnames = list(nm, nm))
  if (length(nm) >= 2L) for (i in seq_along(nm)) for (j in seq_along(nm)) {
    if (i < j) { v <- .cl_ari(all_lab[[i]], all_lab[[j]]); M[i, j] <- M[j, i] <- v }
  }
  attr(out, "ari_matrix") <- M
  attr(out, "external_ari") <- out[startsWith(out$type, "method-external:"), , drop = FALSE]
  attr(out, "method_ari_matrix") <- M[mods, mods, drop = FALSE]
  out
}

# ---------------------------------------------------------------------
# 7. run_clustering 的辅助：质量表 / 簇画像 / 缺失表 / eps 扫描 / 交叉核对
# ---------------------------------------------------------------------
.cl_quality_table <- function(fits, X, ext = NULL) {
  dplyr::bind_rows(lapply(names(fits), function(m) {
    lab <- as.integer(fits[[m]]$labels)
    q <- .cl_internal_metrics(X, lab)
    keep <- lab != 0L
    has_cat <- !is.null(ext) && ("category" %in% names(ext))
    has_lvl <- !is.null(ext) && ("level" %in% names(ext))
    tibble::tibble(
      method = m,
      k_effective = as.integer(fits[[m]]$k_effective),
      n_noise = as.integer(sum(lab == 0L)),
      n_nonnoise = as.integer(sum(keep)),
      silhouette = q$silhouette, ch = q$ch, db = q$db, wss = q$wss,
      ari_category = if (has_cat) .cl_ari(lab, ext$category) else NA_real_,
      ari_level = if (has_lvl) .cl_ari(lab, ext$level) else NA_real_,
      ari_category_nonnoise = if (has_cat) .cl_ari(lab[keep], ext$category[keep]) else NA_real_,
      ari_level_nonnoise = if (has_lvl) .cl_ari(lab[keep], ext$level[keep]) else NA_real_
    )
  }))
}

.cl_verdict <- function(method, k, k_eff, mean_ari, n_noise) {
  if (is.na(k_eff) || k_eff < k) {
    return(sprintf(paste0("not usable for k=%d: k_effective=%d (< k), %d noise point(s); ",
                          "DBSCAN returns one dense cluster + noise, so its ARI reflects a ",
                          "degenerate partition, not a %d-cluster solution"),
                   k, k_eff, as.integer(n_noise), k))
  }
  base <- if (is.na(mean_ari)) {
    "stability not estimable"
  } else if (mean_ari < .CL_STABLE_ARI) {
    sprintf("unstable: mean bootstrap ARI %.2f < %.2f", mean_ari, .CL_STABLE_ARI)
  } else if (mean_ari < .CL_BORDER_ARI) {
    sprintf("borderline: mean bootstrap ARI %.2f (0.60-0.75); exploratory only", mean_ari)
  } else {
    sprintf("stable: mean bootstrap ARI %.2f >= %.2f", mean_ari, .CL_BORDER_ARI)
  }
  if (method == "kmeans") {
    base <- paste0(base, "; primary per contract, but exploratory only (not a grade)")
  }
  base
}

.cl_missingness <- function(cars) {
  dirs <- stats::setNames(CFG$metrics$direction, CFG$metrics$var)
  notes <- stats::setNames(CFG$metrics$note, CFG$metrics$var)
  dplyr::bind_rows(lapply(CFG$all_metrics, function(v) {
    x <- cars[[v]]
    na_idx <- which(is.na(x))
    n_na <- length(na_idx)
    tibble::tibble(
      metric = v, direction = unname(dirs[v]),
      n = as.integer(length(x)), n_missing = as.integer(n_na),
      n_present = as.integer(sum(!is.na(x))),
      impute_value = if (n_na > 0L) stats::median(x, na.rm = TRUE) else NA_real_,
      imputed_models = if (n_na > 0L) paste(as.character(cars$Model[na_idx]), collapse = "; ") else "",
      used_in_primary = v %in% CFG$core_metrics,
      note = if (v == "bkmr") {
        "15/38 missing; median-imputed only in the all-metrics sensitivity (cluster_*_allmetrics); primary core-5 excludes bkmr"
      } else if (n_na == 0L) "complete; no imputation" else "median-imputed"
    )
  }))
}

.cl_cluster_sizes <- function(labels) {
  out <- list()
  for (m in names(.CL_LABEL_COLS)) {
    col <- .CL_LABEL_COLS[[m]]
    if (!(col %in% names(labels))) next
    lab <- as.integer(labels[[col]])
    for (g in sort(unique(lab))) {
      out[[length(out) + 1L]] <- tibble::tibble(
        method = m, cluster = as.integer(g), is_noise = (g == 0L),
        n = as.integer(sum(lab == g)), share = mean(lab == g),
        models = paste(as.character(labels$Model[lab == g]), collapse = "; ")
      )
    }
  }
  dplyr::bind_rows(out)
}

.cl_cluster_profiles <- function(cars, labels) {
  out <- list()
  for (m in names(.CL_LABEL_COLS)) {
    col <- .CL_LABEL_COLS[[m]]
    if (!(col %in% names(labels))) next
    lab <- as.integer(labels[[col]])
    for (g in sort(unique(lab))) {
      idx <- which(lab == g)
      sub <- cars[idx, , drop = FALSE]
      lev <- if ("level" %in% names(sub)) table(droplevels(as.factor(sub$level))) else integer(0)
      out[[length(out) + 1L]] <- tibble::tibble(
        method = m, cluster = as.integer(g), is_noise = (g == 0L),
        n = as.integer(length(idx)), share = length(idx) / nrow(cars),
        hp = mean(sub$hp), torque = mean(sub$torque), maxsp = mean(sub$maxsp),
        spup = mean(sub$spup), weight = mean(sub$weight),
        bkmr_mean = if (any(!is.na(sub$bkmr))) mean(sub$bkmr, na.rm = TRUE) else NA_real_,
        bkmr_n = as.integer(sum(!is.na(sub$bkmr))),
        n_performance_car = if ("category" %in% names(sub)) as.integer(sum(as.character(sub$category) == "Performance_Car")) else NA_integer_,
        n_supercar = if ("category" %in% names(sub)) as.integer(sum(as.character(sub$category) == "Supercar")) else NA_integer_,
        levels = if (length(lev)) paste(sprintf("%s:%d", names(lev), as.integer(lev)), collapse = ", ") else ""
      )
    }
  }
  dplyr::bind_rows(out)
}

# eps 敏感性网格：固定 minPts，扫描 eps，观察簇数/噪声数（不参与选 eps）
.cl_dbscan_eps_scan <- function(X, minPts, eps_fixed, from = 0.60, to = 3.20, by = 0.05) {
  grid <- sort(unique(c(round(seq(from, to, by = by), 4), round(eps_fixed, 6))))
  dplyr::bind_rows(lapply(grid, function(e) {
    lab <- .cl_dbscan_labels(X, eps = e, minPts = minPts)
    tibble::tibble(
      eps = e,
      n_clusters = as.integer(length(unique(lab[lab != 0L]))),
      n_noise = as.integer(sum(lab == 0L)),
      sizes = paste(as.integer(table(factor(lab, levels = sort(unique(lab))))), collapse = "/"),
      is_chosen = abs(e - eps_fixed) < 1e-5   # 网格中 eps 已 round 到 6 位
    )
  }))
}

# 交叉核对：fpc::clusterboot 的 bootstrap Jaccard（kmeans, B=100）
#   注意：clusterboot 的 "boot" 默认对 unique(bsamp) 计算，且 bootrecover 是计数；
#   本模块 assess_stability 保留重复抽样（38 个位置）。二者结果应接近。
.cl_clusterboot_crosscheck <- function(X, k = 3L, B = 100L, seed = CFG$seed) {
  .cl_need("fpc"); .cl_need("cluster")
  km_fun <- function(x, k) {
    cl <- stats::kmeans(x, centers = k, nstart = 50L, iter.max = 100L)$cluster
    list(clusterlist = lapply(seq_len(k), function(j) cl == j), nc = k, partition = cl)
  }
  set.seed(seed)
  cb <- fpc::clusterboot(X, B = as.integer(B), bootmethod = "boot",
                         clustermethod = km_fun, k = as.integer(k),
                         count = FALSE, seed = seed)
  rec <- as.numeric(cb$bootrecover)
  prop <- if (length(rec) && max(rec) > 1.0001) rec / B else rec
  tibble::tibble(
    cluster = seq_along(cb$bootmean),
    bootmean_jaccard = as.numeric(cb$bootmean),
    bootrecover_prop = prop,
    bootrecover_n = as.integer(round(prop * B)),
    B = as.integer(B)
  )
}

# ---------------------------------------------------------------------
# 8. run_clustering：一键跑完
# ---------------------------------------------------------------------
# 返回 list：
#   matrix         : 38×5 标准化矩阵（prepare_cluster_matrix 的 X）
#   matrix_info    : prepare 的 info（方向、标准化中心/尺度、缺失插补记录）
#   k_selection    : tibble(k, silhouette, gap, gap_se, ch, db, wss, recommended,
#                           sizes, boot_ari_mean, boot_ari_sd, recovery_mean,
#                           recovery_min, ari_category, ari_level)
#   k_decision     : 各准则 pick、投票、是否兜底、理由
#   k_sensitivity  : kmeans 在 k_range 上的稳定性/外部 ARI 扫描
#   fits           : fit_clusters 的结果（kmeans/hierarchical/dbscan/gmm）
#   stability      : 主方法 kmeans 的 assess_stability 结果
#   stability_by_method : 四种方法各自的 assess_stability 结果
#   stability_crosscheck: fpc::clusterboot(B=100) 对 kmeans 的 Jaccard 交叉核对
#   comparison     : compare_methods 的 tibble（attr 含 ARI 矩阵）
#   ari_matrix     : 方法 + category + level 的 ARI 矩阵
#   method_summary : 每种方法一行：k_effective、噪声、内部指标、bootstrap ARI、
#                    簇恢复率、外部 ARI、相对最优标记、结论
#   labels         : tibble(Model, cluster_kmeans, cluster_hclust, cluster_dbscan, cluster_gmm)
#   assignments    : labels + category/level/level_source
#   sizes/profiles : 各方法各簇大小与原始单位画像
#   external       : category/level（描述性，不是真值）
#   missingness    : 六项指标的缺失/插补记录
#   dbscan         : eps/minPts/kNN 规则、噪声车型、eps 敏感性扫描
#   sensitivity_all_metrics : 含 bkmr 的 6 指标敏感性（median 插补后）
run_clustering <- function(cars, k = CFG$cluster$k_final, seed = CFG$seed) {
  for (p in c("cluster", "mclust", "fpc")) .cl_need(p)
  if (!requireNamespace("dbscan", quietly = TRUE) && !requireNamespace("fpc", quietly = TRUE)) {
    stop("DBSCAN 需要 dbscan 或 fpc 包。")
  }
  k <- as.integer(k)
  if (length(k) != 1L || is.na(k)) stop("k 必须是单个整数。")

  # ---- 主分析：core 5 指标 ----
  prep <- prepare_cluster_matrix(cars)
  X <- prep$X
  ks <- select_k(X, k_range = CFG$cluster$k_range, seed = seed)
  k_decision <- attr(ks, "decision")
  fits <- fit_clusters(X, k = k, methods = CFG$cluster$methods, seed = seed)
  methods <- names(fits)
  ext <- .cl_get_external(X)

  # ---- k 敏感性：kmeans 在每个 k 上的 bootstrap ARI（支持「k=3 是否特殊」的判断） ----
  k_sens <- dplyr::bind_rows(lapply(as.integer(CFG$cluster$k_range), function(kk) {
    kf <- fit_clusters(X, k = kk, methods = "kmeans", seed = seed)$kmeans
    q <- .cl_internal_metrics(X, kf$labels)
    st <- assess_stability(X, k = kk, method = "kmeans",
                           iters = CFG$cluster$boot_iters, seed = seed)
    tibble::tibble(
      k = as.integer(kk),
      sizes = paste(as.integer(table(factor(kf$labels, levels = sort(unique(kf$labels))))), collapse = "/"),
      silhouette = q$silhouette, ch = q$ch, db = q$db, wss = q$wss,
      boot_ari_mean = st$mean_ari, boot_ari_sd = st$sd_ari,
      recovery_mean = if (length(st$cluster_recovery)) mean(st$cluster_recovery) else NA_real_,
      recovery_min = if (length(st$cluster_recovery)) min(st$cluster_recovery) else NA_real_,
      ari_category = if (!is.null(ext) && "category" %in% names(ext)) .cl_ari(kf$labels, ext$category) else NA_real_,
      ari_level = if (!is.null(ext) && "level" %in% names(ext)) .cl_ari(kf$labels, ext$level) else NA_real_
    )
  }))
  ks_join <- k_sens[, c("k", "sizes", "boot_ari_mean", "boot_ari_sd",
                        "recovery_mean", "recovery_min", "ari_category", "ari_level")]
  k_selection <- dplyr::left_join(ks, ks_join, by = "k")
  # 每个 k 被多少准则选中、是否只是配置兜底：避免把 recommended=TRUE 误读为「指标推荐」
  picks <- k_decision$criterion_picks
  k_selection$vote_n <- vapply(k_selection$k, function(kk) as.integer(sum(picks == kk)), integer(1))
  k_selection$note <- vapply(k_selection$k, function(kk) {
    who <- names(picks)[picks == kk]
    base <- if (length(who)) paste0("picked by ", paste(who, collapse = "/")) else "not picked by any criterion"
    if (kk == k_decision$recommended_k) {
      paste0(base, if (k_decision$fallback_used) "; CFG fallback k_final" else "; consensus pick")
    } else base
  }, character(1))
  attr(k_selection, "recommended_k") <- k_decision$recommended_k
  attr(k_selection, "criterion_picks") <- k_decision$criterion_picks
  attr(k_selection, "decision") <- k_decision

  # ---- 稳定性：四种方法各自 500 次 bootstrap ----
  stab <- lapply(methods, function(m) {
    assess_stability(X, k = k, method = m, iters = CFG$cluster$boot_iters, seed = seed)
  })
  names(stab) <- methods

  # ---- 方法比较 / ARI 矩阵 ----
  comparison <- compare_methods(fits, X)
  ari_matrix <- attr(comparison, "ari_matrix")

  # ---- 方法汇总表 ----
  ms <- .cl_quality_table(fits, X, ext)
  ms$sizes <- vapply(methods, function(m) {
    lab <- fits[[m]]$labels
    paste(as.integer(table(factor(lab, levels = sort(unique(lab))))), collapse = "/")
  }, character(1))
  ms$boot_ari_mean <- vapply(methods, function(m) stab[[m]]$mean_ari, numeric(1))
  ms$boot_ari_sd <- vapply(methods, function(m) stab[[m]]$sd_ari, numeric(1))
  ms$boot_ari_median <- vapply(methods, function(m) stab[[m]]$median_ari, numeric(1))
  ms$recovery_mean <- vapply(methods, function(m) {
    if (length(stab[[m]]$cluster_recovery)) mean(stab[[m]]$cluster_recovery) else NA_real_
  }, numeric(1))
  ms$recovery_min <- vapply(methods, function(m) {
    if (length(stab[[m]]$cluster_recovery)) min(stab[[m]]$cluster_recovery) else NA_real_
  }, numeric(1))
  ms$relative_best <- FALSE
  cand <- ms$method[ms$k_effective == k]
  if (length(cand)) {
    best <- cand[which.max(ms$boot_ari_mean[match(cand, ms$method)])]
    ms$relative_best <- ms$method == best
  }
  ms$verdict <- vapply(seq_len(nrow(ms)), function(i) {
    .cl_verdict(ms$method[i], k, ms$k_effective[i], ms$boot_ari_mean[i], ms$n_noise[i])
  }, character(1))
  ms$verdict[ms$relative_best] <- paste0("relative best among the ", k,
                                         "-cluster methods, but ", ms$verdict[ms$relative_best])

  # ---- 标签（契约列名） ----
  getlab <- function(m) {
    if (!is.null(fits[[m]])) as.integer(fits[[m]]$labels) else rep(NA_integer_, nrow(X))
  }
  labels <- tibble::tibble(
    Model = rownames(X),
    cluster_kmeans = getlab("kmeans"),
    cluster_hclust = getlab("hierarchical"),
    cluster_dbscan = getlab("dbscan"),
    cluster_gmm = getlab("gmm")
  )
  keep_cols <- intersect(c("Model", "category", "level", "level_source"), names(cars))
  assignments <- dplyr::left_join(
    tibble::as_tibble(cars[, keep_cols, drop = FALSE]), labels, by = "Model"
  )
  sizes <- .cl_cluster_sizes(labels)
  profiles <- .cl_cluster_profiles(cars, labels)
  missingness <- .cl_missingness(cars)

  # ---- DBSCAN 诊断与 eps 敏感性 ----
  db_fit <- fits$dbscan
  eps_scan <- .cl_dbscan_eps_scan(X, minPts = db_fit$params$minPts, eps_fixed = db_fit$eps)
  dbscan_obj <- list(
    eps = db_fit$eps, minPts = db_fit$params$minPts, knn_k = db_fit$params$knn_k,
    knee_index = db_fit$params$knee_index, knee_model = db_fit$params$knee_model,
    eps_rule = db_fit$params$eps_rule, k_effective = db_fit$k_effective,
    n_noise = db_fit$n_noise,
    noise_models = paste(rownames(X)[db_fit$labels == 0L], collapse = "; "),
    eps_scan = eps_scan, diagnostics = db_fit$diagnostics,
    package = if (requireNamespace("dbscan", quietly = TRUE)) {
      paste0("dbscan ", as.character(utils::packageVersion("dbscan")))
    } else paste0("fpc ", as.character(utils::packageVersion("fpc")))
  )

  # ---- clusterboot 交叉核对（kmeans） ----
  stability_crosscheck <- tryCatch(
    .cl_clusterboot_crosscheck(X, k = k, B = 100L, seed = seed),
    error = function(e) { .log("clusterboot 交叉核对失败：", conditionMessage(e)); NULL }
  )

  # ---- 敏感性：含 bkmr 的全部 6 指标（median 插补） ----
  sens_all <- NULL
  if (length(CFG$all_metrics) > length(CFG$core_metrics) &&
      all(CFG$all_metrics %in% names(cars))) {
    sens_all <- tryCatch({
      prep_a <- prepare_cluster_matrix(cars, metrics = CFG$all_metrics)
      Xa <- prep_a$X
      ks_a <- select_k(Xa, k_range = CFG$cluster$k_range, seed = seed)
      dec_a <- attr(ks_a, "decision")
      fit_a <- fit_clusters(Xa, k = k, methods = CFG$cluster$methods, seed = seed)
      st_a <- assess_stability(Xa, k = k, method = "kmeans",
                               iters = CFG$cluster$boot_iters, seed = seed)
      ext_a <- .cl_get_external(Xa)
      getlab_a <- function(m) {
        if (!is.null(fit_a[[m]])) as.integer(fit_a[[m]]$labels) else rep(NA_integer_, nrow(Xa))
      }
      labs_a <- tibble::tibble(
        Model = rownames(Xa),
        cluster_kmeans = getlab_a("kmeans"), cluster_hclust = getlab_a("hierarchical"),
        cluster_dbscan = getlab_a("dbscan"), cluster_gmm = getlab_a("gmm")
      )
      list(
        metrics = CFG$all_metrics, imputation = prep_a$info$imputation,
        k_selection = ks_a, k_decision = dec_a, fits = fit_a, labels = labs_a,
        stability = st_a,
        kmeans_ari_vs_core = if (!is.null(fit_a$kmeans)) .cl_ari(fit_a$kmeans$labels, getlab("kmeans")) else NA_real_,
        kmeans_sizes = paste(as.integer(table(fit_a$kmeans$labels)), collapse = "/"),
        ari_category = if (!is.null(ext_a) && "category" %in% names(ext_a)) .cl_ari(fit_a$kmeans$labels, ext_a$category) else NA_real_,
        ari_level = if (!is.null(ext_a) && "level" %in% names(ext_a)) .cl_ari(fit_a$kmeans$labels, ext_a$level) else NA_real_
      )
    }, error = function(e) { .log("全指标敏感性分析失败：", conditionMessage(e)); NULL })
  }

  stability <- if ("kmeans" %in% names(stab)) stab[["kmeans"]] else stab[[1]]
  list(
    matrix = X, matrix_info = prep$info,
    k_selection = k_selection, k_decision = k_decision, k_sensitivity = k_sens,
    fits = fits,
    stability = stability, stability_by_method = stab,
    stability_crosscheck = stability_crosscheck,
    comparison = comparison, ari_matrix = ari_matrix,
    method_summary = ms,
    labels = labels, assignments = assignments,
    sizes = sizes, profiles = profiles,
    external = ext, missingness = missingness,
    dbscan = dbscan_obj,
    sensitivity_all_metrics = sens_all,
    k = k, methods = methods, seed = seed
  )
}

# ---------------------------------------------------------------------
# 9. 图形（4 张，全部英文标签，避免 Windows PNG 缺中文字体）
# ---------------------------------------------------------------------
.cl_plot_theme <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.subtitle = ggplot2::element_text(size = base_size - 1.5, colour = "grey35"),
      plot.caption = ggplot2::element_text(size = base_size - 2, colour = "grey35", hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = base_size - 1),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1.5)
    )
}

.cl_plot_k_selection <- function(res) {
  ks <- res$k_selection
  dec <- res$k_decision
  picks <- dec$criterion_picks
  rec_k <- dec$recommended_k
  base <- .cl_plot_theme(10)
  pal <- c(fallback = "#C73E1D", pick = "#2E86AB")

  panel <- function(y, ylab, title, subtitle, pick, err = FALSE) {
    d <- data.frame(k = ks$k, y = ks[[y]],
                    ymin = if (err) ks[[y]] - ks$gap_se else NA_real_,
                    ymax = if (err) ks[[y]] + ks$gap_se else NA_real_)
    p <- ggplot2::ggplot(d, ggplot2::aes(k, y)) +
      ggplot2::geom_vline(xintercept = rec_k, linetype = "dashed",
                          colour = pal[["fallback"]], linewidth = 0.55) +
      ggplot2::geom_vline(xintercept = pick, linetype = "dotted",
                          colour = pal[["pick"]], linewidth = 0.8)
    if (err) {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = ymin, ymax = ymax),
                                      width = 0.14, colour = "grey60", linewidth = 0.4)
    }
    p + ggplot2::geom_line(colour = "grey55", linewidth = 0.55) +
      ggplot2::geom_point(colour = "grey25", size = 2.1) +
      ggplot2::geom_point(data = d[d$k == pick, , drop = FALSE], colour = pal[["pick"]], size = 3.5) +
      ggplot2::scale_x_continuous(breaks = ks$k) +
      ggplot2::labs(title = title, subtitle = subtitle, x = "k", y = ylab) +
      base
  }

  p_sil <- panel("silhouette", "mean silhouette width", "Silhouette (higher is better)",
                 sprintf("argmax at k = %d", picks[["silhouette"]]), picks[["silhouette"]])
  p_gap <- panel("gap", "gap statistic", "Gap statistic (higher is better)",
                 sprintf("1-SE rule picks k = %d; global max k = %d",
                         picks[["gap"]], dec$gap_global_max_k), picks[["gap"]], err = TRUE)
  p_ch <- panel("ch", "Calinski-Harabasz", "Calinski-Harabasz (higher is better)",
                sprintf("argmax at k = %d", picks[["ch"]]), picks[["ch"]])
  p_db <- panel("db", "Davies-Bouldin", "Davies-Bouldin (lower is better)",
                sprintf("argmin at k = %d", picks[["db"]]), picks[["db"]])
  p_wss <- if ("wss" %in% names(picks)) {
    panel("wss", "within-cluster SS", "WSS elbow (lower is better)",
          sprintf("elbow (max 2nd diff) at k = %d", picks[["wss"]]), picks[["wss"]])
  } else {
    ggplot2::ggplot() + ggplot2::theme_void() + ggplot2::labs(title = "WSS elbow: k_range too short")
  }

  votes_txt <- paste(sprintf("%s: %d", names(dec$votes), as.integer(unlist(dec$votes))), collapse = ", ")
  support_txt <- if (rec_k %in% picks) {
    sprintf("supported by: %s", paste(names(picks)[picks == rec_k], collapse = "/"))
  } else sprintf("NO criterion picks k = %d", rec_k)
  p_wss_pick <- if ("wss" %in% names(picks)) picks[["wss"]] else NA_integer_
  txt <- paste0(
    "Criterion picks\n",
    sprintf("  silhouette   k = %d\n", picks[["silhouette"]]),
    sprintf("  gap (1-SE)   k = %d\n", picks[["gap"]]),
    sprintf("  CH           k = %d\n", picks[["ch"]]),
    sprintf("  DB           k = %d\n", picks[["db"]]),
    sprintf("  WSS elbow    k = %s\n", ifelse(is.na(p_wss_pick), "NA", as.character(p_wss_pick))),
    "\nVotes\n  ", votes_txt, "\n",
    sprintf("  majority      k = %s\n", ifelse(is.na(dec$majority_k), "none", as.character(dec$majority_k))),
    sprintf("  gap global max k = %d\n", dec$gap_global_max_k),
    sprintf("  WSS rel. drop  k = %d\n", dec$wss_relative_drop_k),
    sprintf("\nCFG fallback: k = %d\n%s", rec_k, support_txt)
  )
  p_txt <- ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 1, label = txt, hjust = 0, vjust = 1,
                      size = 2.85, lineheight = 1.06, family = "mono") +
    ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(8, 8, 8, 8))

  pw <- (p_sil | p_gap | p_ch) / (p_db | p_wss | p_txt) +
    patchwork::plot_layout(heights = c(1, 1)) +
    patchwork::plot_annotation(
      title = "k selection: five criteria, no consensus",
      subtitle = paste0("k-means on 38 cars x 5 direction-aligned standardized core metrics. ",
                        "Red dashed = CFG fallback k = 3; blue = criterion pick."),
      caption = paste0("Silhouette / CH / DB / WSS: kmeans nstart = 50. ",
                       "Gap: cluster::clusGap, B = 200, scaledPCA reference, K.max = 7; ",
                       "1-SE rule = smallest k with Gap(k) >= Gap(k+1) - SE(k+1)."),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(size = 10.5, colour = "grey30"),
        plot.caption = ggplot2::element_text(size = 8.8, colour = "grey40", hjust = 0)
      )
    )
  pw
}

.cl_plot_stability <- function(res) {
  stab <- res$stability_by_method
  meths <- names(stab)
  cols <- c(kmeans = "#2E86AB", hierarchical = "#A23B72", dbscan = "#6A994E", gmm = "#F18F01")
  base <- .cl_plot_theme(10)

  d <- dplyr::bind_rows(lapply(meths, function(m) {
    x <- stab[[m]]$per_iter_tbl
    x$method <- m
    x
  }))
  d$method <- factor(d$method, levels = meths)
  means <- data.frame(method = factor(meths, levels = meths),
                      mean_ari = vapply(meths, function(m) stab[[m]]$mean_ari, numeric(1)))
  xlabs <- stats::setNames(
    vapply(meths, function(m) {
      if (m == "dbscan") sprintf("dbscan*\n(k_eff = %d)", stab[[m]]$original$k_effective) else m
    }, character(1)), meths)

  pA <- ggplot2::ggplot(d, ggplot2::aes(method, ari, fill = method)) +
    ggplot2::geom_violin(alpha = 0.35, colour = NA, trim = TRUE, scale = "width") +
    ggplot2::geom_boxplot(width = 0.16, outlier.shape = NA, alpha = 0.8,
                          colour = "grey25", linewidth = 0.3) +
    ggplot2::geom_hline(yintercept = .CL_STABLE_ARI, linetype = "dashed",
                        colour = "#C73E1D", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = .CL_BORDER_ARI, linetype = "dotted",
                        colour = "grey45", linewidth = 0.5) +
    ggplot2::geom_point(data = means, ggplot2::aes(method, mean_ari), inherit.aes = FALSE,
                        size = 2.1, colour = "black") +
    ggplot2::geom_text(data = means, ggplot2::aes(method, mean_ari, label = sprintf("%.2f", mean_ari)),
                       inherit.aes = FALSE, vjust = -1.3, size = 2.9) +
    ggplot2::scale_fill_manual(values = cols[meths], guide = "none") +
    ggplot2::scale_x_discrete(labels = xlabs) +
    ggplot2::coord_cartesian(ylim = c(-0.05, 1.08)) +
    ggplot2::labs(title = "A. Bootstrap ARI vs original partition",
                  subtitle = sprintf("k = %d; %d resamples; dashed = 0.60 instability threshold, dotted = 0.75",
                                     res$k, res$stability$iters),
                  x = NULL, y = "Adjusted Rand Index") + base

  recd <- dplyr::bind_rows(lapply(meths, function(m) {
    s <- stab[[m]]
    if (length(s$cluster_recovery) == 0L) return(NULL)
    data.frame(method = m, cluster = names(s$cluster_recovery),
               recovery = as.numeric(s$cluster_recovery),
               mean_jaccard = as.numeric(s$mean_jaccard),
               stringsAsFactors = FALSE)
  }))
  recd$method <- factor(recd$method, levels = meths)
  recd$cluster <- factor(recd$cluster, levels = sort(unique(recd$cluster)))
  pB <- ggplot2::ggplot(recd, ggplot2::aes(method, recovery, fill = cluster)) +
    ggplot2::geom_hline(yintercept = .CL_RECOVER_THRESHOLD, linetype = "dashed",
                        colour = "grey35", linewidth = 0.5) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.82), width = 0.74) +
    ggplot2::geom_point(ggplot2::aes(y = mean_jaccard, group = cluster),
                        position = ggplot2::position_dodge(width = 0.82),
                        shape = 18, size = 2.7, colour = "black") +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", recovery)),
                       position = ggplot2::position_dodge(width = 0.82),
                       vjust = -0.45, size = 2.5) +
    ggplot2::scale_fill_manual(values = c("1" = "#2E86AB", "2" = "#A23B72", "3" = "#F18F01"),
                               name = "original cluster", drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 1.14), breaks = seq(0, 1, 0.2),
                                expand = c(0, 0)) +
    ggplot2::labs(title = "B. Per-cluster recovery (Jaccard >= 0.75)",
                  subtitle = "bar = share of resamples with best Jaccard >= 0.75; diamond = mean Jaccard",
                  x = NULL, y = "recovery share") + base

  dbmean <- mean(stab$dbscan$per_iter_tbl$n_noise, na.rm = TRUE)
  cap <- sprintf(paste0("Bootstrap: %d resamples of n = %d with replacement; same k and algorithm parameters; ",
                        "ARI on the resampled rows; Jaccard vs original cluster memberships.\n",
                        "*DBSCAN: k_effective = %d, mean %.1f noise points per resample; its ARI/recovery describe ",
                        "a degenerate one-cluster partition, not a %d-cluster solution."),
                 res$stability$iters, nrow(res$matrix),
                 res$stability_by_method$dbscan$original$k_effective, dbmean, res$k)
  (pA | pB) + patchwork::plot_layout(widths = c(1.08, 0.92)) +
    patchwork::plot_annotation(
      title = "Resampling stability of the k = 3 partitions",
      subtitle = "Higher ARI / recovery = more reproducible partition; none of the 3-cluster methods reaches 'stable' (mean ARI >= 0.75).",
      caption = cap,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(size = 10.5, colour = "grey30"),
        plot.caption = ggplot2::element_text(size = 8.8, colour = "grey40", hjust = 0)
      )
    )
}

.cl_plot_dbscan <- function(res) {
  db <- res$dbscan
  dg <- db$diagnostics
  scan <- db$eps_scan
  eps <- db$eps
  knee <- db$knee_index
  base <- .cl_plot_theme(10)

  d <- data.frame(rank = seq_along(dg$knn_dist), dist = dg$knn_dist,
                  model = rownames(res$matrix)[dg$knn_order], stringsAsFactors = FALSE)
  p1 <- ggplot2::ggplot(d, ggplot2::aes(rank, dist)) +
    ggplot2::geom_hline(yintercept = eps, linetype = "dashed", colour = "#C73E1D", linewidth = 0.55) +
    ggplot2::geom_vline(xintercept = knee, linetype = "dotted", colour = "#2E86AB", linewidth = 0.8) +
    ggplot2::geom_line(colour = "grey55", linewidth = 0.55) +
    ggplot2::geom_point(colour = "grey25", size = 1.2) +
    ggplot2::geom_point(data = d[knee, , drop = FALSE], colour = "#2E86AB", size = 3.3) +
    ggplot2::annotate("text", x = 11, y = 3.02, hjust = 0.5, size = 2.9, lineheight = 1.05,
                      label = sprintf("eps = %.4f\nknee = rank %d (%s)", eps, knee, dg$knee_model)) +
    ggplot2::labs(title = "A. kNN distance curve (6-NN, sorted ascending)",
                  subtitle = sprintf("n = 38; minPts = max(4, ceiling(sqrt(n))) = %d; kNN k = minPts - 1 = %d; eps = distance at the knee (max 2nd difference)",
                                     db$minPts, db$knn_k),
                  x = "rank of 6-NN distance", y = "6-NN Euclidean distance") + base

  sl <- rbind(
    data.frame(eps = scan$eps, metric = "clusters (excl. noise)", value = scan$n_clusters),
    data.frame(eps = scan$eps, metric = "noise points", value = scan$n_noise)
  )
  sl$metric <- factor(sl$metric, levels = c("clusters (excl. noise)", "noise points"))
  p2 <- ggplot2::ggplot(sl, ggplot2::aes(eps, value, colour = metric)) +
    ggplot2::geom_vline(xintercept = eps, linetype = "dashed", colour = "#C73E1D", linewidth = 0.55) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::geom_point(size = 0.75) +
    ggplot2::facet_wrap(~metric, ncol = 2, scales = "free_y") +
    ggplot2::scale_colour_manual(values = c("clusters (excl. noise)" = "#2E86AB", "noise points" = "#C73E1D"),
                                 guide = "none") +
    ggplot2::labs(title = sprintf("B. DBSCAN sensitivity to eps (minPts = %d; red dashed = selected eps)", db$minPts),
                  x = "eps", y = NULL) + base

  below <- scan[scan$eps < eps - 1e-9, , drop = FALSE]
  below <- below[which.max(below$eps), , drop = FALSE]
  maxcl <- max(scan$n_clusters)
  cap <- sprintf(paste0("Selected eps = %.4f (minPts = %d, kNN k = %d): %d cluster(s), %d noise point(s) [%s]. ",
                        "eps = %.2f gives %d noise point(s); over eps = %.2f-%.2f DBSCAN never yields more than %d cluster(s).\n",
                        "DBSCAN therefore cannot recover a 3-group structure on these 38 cars."),
                 eps, db$minPts, db$knn_k, db$k_effective, db$n_noise, db$noise_models,
                 below$eps, below$n_noise, min(scan$eps), max(scan$eps), maxcl)
  (p1 / p2) + patchwork::plot_layout(heights = c(1.18, 1)) +
    patchwork::plot_annotation(
      title = "DBSCAN: automatic eps from the kNN distance curve",
      subtitle = "eps is the 6-NN distance at the knee (slope change); no hand-tuning, no forcing of k.",
      caption = cap,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(size = 10.5, colour = "grey30"),
        plot.caption = ggplot2::element_text(size = 8.8, colour = "grey40", hjust = 0)
      )
    )
}

.cl_plot_pca <- function(res) {
  X <- res$matrix
  pr <- stats::prcomp(X, center = FALSE, scale. = FALSE)
  ve <- 100 * pr$sdev^2 / sum(pr$sdev^2)
  ext <- res$external
  d0 <- data.frame(Model = rownames(X), PC1 = pr$x[, 1], PC2 = pr$x[, 2],
                   stringsAsFactors = FALSE)
  d0$category <- if (!is.null(ext) && "category" %in% names(ext)) ext$category[match(d0$Model, ext$Model)] else NA_character_
  labs <- res$labels
  m_order <- intersect(names(.CL_LABEL_COLS), names(res$fits))
  long <- dplyr::bind_rows(lapply(m_order, function(m) {
    col <- .CL_LABEL_COLS[[m]]
    data.frame(d0, method = m, cluster = as.character(labs[[col]]), stringsAsFactors = FALSE)
  }))
  long$cluster[long$cluster == "0"] <- "noise"
  long$cluster <- factor(long$cluster, levels = c("1", "2", "3", "noise"))
  sz <- vapply(m_order, function(m) {
    lab <- as.integer(labs[[.CL_LABEL_COLS[[m]]]])
    if (m == "dbscan") sprintf("%d + %d noise", sum(lab != 0L), sum(lab == 0L)) else
      paste(as.integer(table(lab)), collapse = " / ")
  }, character(1))
  flab <- stats::setNames(sprintf("%s   [%s]", m_order, sz), m_order)
  long$method_lab <- factor(flab[long$method], levels = unname(flab))

  p <- ggplot2::ggplot(long, ggplot2::aes(PC1, PC2, colour = cluster, shape = category)) +
    ggplot2::geom_point(size = 2.15, alpha = 0.92) +
    ggrepel::geom_text_repel(ggplot2::aes(label = Model), size = 1.85,
                             max.overlaps = 60, box.padding = 0.12,
                             min.segment.length = 0, segment.size = 0.2,
                             segment.alpha = 0.45, seed = 1, show.legend = FALSE) +
    ggplot2::facet_wrap(~method_lab, ncol = 2) +
    ggplot2::scale_colour_manual(values = c("1" = "#2E86AB", "2" = "#A23B72", "3" = "#F18F01", "noise" = "grey55"),
                                 breaks = c("1", "2", "3", "noise"), drop = FALSE,
                                 name = "cluster (0 = noise)") +
    ggplot2::scale_shape_discrete(name = "category (descriptive)") +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1, order = 1),
                    shape = ggplot2::guide_legend(nrow = 1, order = 2)) +
    ggplot2::labs(
      title = "PCA projection coloured by the four clustering solutions (k = 3 requested)",
      subtitle = sprintf("PC1 %.1f%%, PC2 %.1f%% of variance. Cluster ids are arbitrary and not comparable across panels.", ve[1], ve[2]),
      x = sprintf("PC1 (%.1f%%)", ve[1]), y = sprintf("PC2 (%.1f%%)", ve[2]),
      caption = "PCA is a 2-D visualisation only; clustering used all 5 standardized dimensions. category is a platform label, not a ground-truth grade."
    ) +
    .cl_plot_theme(10) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", size = 9.5),
                   legend.position = "bottom",
                   legend.box = "vertical")
  p
}

# ---------------------------------------------------------------------
# 10. export_cluster_outputs：写 CSV + 图 + 与评分表打通（若 scores.csv 已存在）
# ---------------------------------------------------------------------
.cl_score_outputs <- function(res, tables_dir, cars = NULL) {
  score_path <- file.path(tables_dir, "scores.csv")
  sc <- NULL
  score_source <- NA_character_
  if (file.exists(score_path)) {
    sc <- tryCatch(readr::read_csv(score_path, show_col_types = FALSE, progress = FALSE),
                   error = function(e) NULL)
    if (!is.null(sc)) score_source <- "scores.csv"
  }
  # 若 scores.csv 尚未由 03_scoring.R 导出，则在内存中调用官方 compute_scores()
  # （只读调用，不写 scores.csv；结果仅用于本模块的 cluster_score_* 对照表）。
  if ((is.null(sc) || !all(c("Model", "score", "grade") %in% names(sc))) && !is.null(cars)) {
    f3 <- file.path(CFG$root, "R", "03_scoring.R")
    if (file.exists(f3)) {
      sc_mem <- tryCatch({
        cs <- if (exists("compute_scores", mode = "function", inherits = TRUE)) {
          get("compute_scores", inherits = TRUE)
        } else {
          e3 <- new.env(parent = globalenv())
          sys.source(f3, envir = e3)
          e3$compute_scores
        }
        cs(cars, verbose = FALSE)
      }, error = function(e) { .log("score link: in-memory compute_scores() failed: ", conditionMessage(e)); NULL })
      if (!is.null(sc_mem) && all(c("Model", "score", "grade") %in% names(sc_mem))) {
        sc <- sc_mem
        score_source <- "in-memory 03_scoring.R::compute_scores() (scores.csv absent)"
      }
    }
  }
  if (is.null(sc) || !all(c("Model", "score", "grade") %in% names(sc))) {
    return(list(files = character(0), note = "scores.csv not found and in-memory compute_scores() unavailable; skipped score link"))
  }
  sc <- tibble::as_tibble(sc)
  keep <- intersect(c("Model", "score", "rank", "grade"), names(sc))
  sc <- sc[, keep, drop = FALSE]
  sc$Model <- as.character(sc$Model)
  sc$grade <- as.character(sc$grade)
  files <- character(0)

  # 行级：标签 + 评分 + 等级（可直接回填 scores.csv 的 cluster / p_sportscar 等占位列）
  join <- dplyr::left_join(res$assignments, sc, by = "Model")
  join$score_source <- score_source
  p <- file.path(tables_dir, "cluster_score_join.csv")
  readr::write_csv(join, p, na = ""); files <- c(files, p)

  # 方法级：与 grade 的 ARI、Kruskal-Wallis（各簇 score 是否有差异）
  link <- dplyr::bind_rows(lapply(names(.CL_LABEL_COLS), function(m) {
    col <- .CL_LABEL_COLS[[m]]
    if (!(col %in% names(res$labels))) return(NULL)
    lab <- as.integer(res$labels[[col]])
    keepi <- lab != 0L
    tab <- data.frame(score = sc$score[match(res$labels$Model, sc$Model)],
                      g = factor(lab))
    kw <- tryCatch(stats::kruskal.test(score ~ g, data = tab), error = function(e) NULL)
    H <- if (!is.null(kw)) unname(kw$statistic) else NA_real_
    tibble::tibble(
      method = m, n = length(lab),
      ari_vs_grade = .cl_ari(lab, sc$grade[match(res$labels$Model, sc$Model)]),
      ari_vs_grade_nonnoise = .cl_ari(lab[keepi], sc$grade[match(res$labels$Model, sc$Model)][keepi]),
      kruskal_chi2 = H, kruskal_df = if (!is.null(kw)) unname(kw$parameter) else NA_real_,
      kruskal_p = if (!is.null(kw)) kw$p.value else NA_real_,
      epsilon2 = if (is.finite(H)) H / (length(lab) - 1) else NA_real_,
      score_source = score_source,
      mean_score_by_cluster = paste(sprintf("%s:%.1f",
                                            names(tapply(tab$score, tab$g, mean, na.rm = TRUE)),
                                            as.numeric(tapply(tab$score, tab$g, mean, na.rm = TRUE))),
                                    collapse = "; "),
      grade_by_cluster = paste(sprintf("%s:%.0f%%",
                                       names(tapply(tab$g, tab$g, length)),
                                       100 * as.numeric(prop.table(table(tab$g)))), collapse = "; ")
    )
  }))
  p <- file.path(tables_dir, "cluster_score_link.csv")
  readr::write_csv(link, p, na = ""); files <- c(files, p)

  # 簇画像（评分维度）：method x cluster
  long <- dplyr::bind_rows(lapply(names(.CL_LABEL_COLS), function(m) {
    col <- .CL_LABEL_COLS[[m]]
    if (!(col %in% names(res$labels))) return(NULL)
    tibble::tibble(method = m, cluster = as.integer(res$labels[[col]]),
                   Model = res$labels$Model)
  }))
  long <- dplyr::left_join(long, sc, by = "Model")
  prof <- long |>
    dplyr::group_by(method, cluster) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean_score = mean(score, na.rm = TRUE),
      sd_score = stats::sd(score, na.rm = TRUE),
      min_score = min(score, na.rm = TRUE),
      max_score = max(score, na.rm = TRUE),
      mean_rank = mean(rank, na.rm = TRUE),
      grades = paste(sprintf("%s:%d", names(table(grade)), as.integer(table(grade))), collapse = ", "),
      .groups = "drop"
    ) |>
    as.data.frame()
  p <- file.path(tables_dir, "cluster_score_profile.csv")
  readr::write_csv(prof, p, na = ""); files <- c(files, p)
  list(files = files, note = sprintf("linked scores (%d rows, source: %s) -> %d files", nrow(sc), score_source, length(files)))
}

export_cluster_outputs <- function(res, cars = NULL,
                                   tables_dir = CFG$paths$tables,
                                   figures_dir = CFG$paths$figures,
                                   write_figures = TRUE) {
  .cl_need("readr")
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  if (is.null(cars)) {
    cars <- tryCatch(load_our_cars(verbose = FALSE), error = function(e) NULL)
  }
  files <- character(0)
  wr <- function(df, name) {
    path <- file.path(tables_dir, name)
    readr::write_csv(df, path, na = "")
    .log("已导出 ", name, "（", nrow(df), " 行 × ", ncol(df), " 列）")
    files <<- c(files, path)
    invisible(path)
  }

  # 1) k 选择 + 决策
  wr(res$k_selection, "cluster_k_selection.csv")
  dec <- res$k_decision
  picks <- dec$criterion_picks
  p_wss <- if ("wss" %in% names(picks)) as.integer(picks[["wss"]]) else NA_integer_
  kd <- tibble::tibble(
    criterion = c("silhouette", "gap", "ch", "db", "wss", "final"),
    rule = c(
      "argmax mean silhouette width (kmeans, nstart = 50)",
      sprintf("Tibshirani 1-SE rule: smallest k in k_range with Gap(k) >= Gap(k+1) - SE(k+1); B = %d, scaledPCA reference, kmeans nstart = 25", dec$gap_B),
      "argmax Calinski-Harabasz index",
      "argmin Davies-Bouldin index (centroid-based)",
      "elbow = max second difference of WSS over k",
      "criteria disagree -> fallback CFG$cluster$k_final"
    ),
    picked_k = c(as.integer(picks[["silhouette"]]), as.integer(picks[["gap"]]),
                 as.integer(picks[["ch"]]), as.integer(picks[["db"]]),
                 p_wss, as.integer(dec$recommended_k)),
    direction = c("higher", "higher", "higher", "lower", "lower", "fallback"),
    note = c(
      sprintf("max silhouette = %.3f at k = %d", max(res$k_selection$silhouette), as.integer(picks[["silhouette"]])),
      sprintf("global max gap at k = %d; gap values k = %s: %s; k = 1 excluded from 1-SE search", dec$gap_global_max_k,
              paste(res$k_selection$k, collapse = "/"), paste(sprintf("%.3f", res$k_selection$gap), collapse = "/")),
      sprintf("max CH = %.2f at k = %d", max(res$k_selection$ch), as.integer(picks[["ch"]])),
      sprintf("min DB = %.3f at k = %d", min(res$k_selection$db), as.integer(picks[["db"]])),
      sprintf("elbow k = %s; relative WSS drop max at k = %d (elbow ambiguous 4-5)", ifelse(is.na(p_wss), "NA", p_wss), dec$wss_relative_drop_k),
      sprintf("unanimous = %s; votes: %s; majority = %s; fallback k = %d; %s",
              dec$unanimous,
              paste(sprintf("%s:%d", names(dec$votes), as.integer(unlist(dec$votes))), collapse = ", "),
              ifelse(is.na(dec$majority_k), "none", as.character(dec$majority_k)),
              dec$recommended_k,
              if (dec$recommended_k %in% picks) {
                sprintf("supported by %s", paste(names(picks)[picks == dec$recommended_k], collapse = "/"))
              } else sprintf("NO criterion picks k = %d", dec$recommended_k))
    )
  )
  wr(kd, "cluster_k_decision.csv")

  # 2) 方法汇总（一表看全：内部指标 + 稳定性 + 外部 ARI + 结论）
  ms <- res$method_summary
  ms_cols <- intersect(c("method", "k_effective", "n_noise", "n_nonnoise", "sizes",
                         "silhouette", "ch", "db", "wss",
                         "boot_ari_mean", "boot_ari_sd", "boot_ari_median",
                         "recovery_mean", "recovery_min",
                         "ari_category", "ari_category_nonnoise", "ari_level", "ari_level_nonnoise",
                         "relative_best", "verdict"), names(ms))
  wr(ms[, ms_cols, drop = FALSE], "cluster_method_summary.csv")

  # 3) 标签 / 行级合并 / 大小 / 画像
  wr(res$labels, "cluster_labels.csv")
  wr(res$assignments, "cluster_assignments.csv")
  wr(res$sizes, "cluster_sizes.csv")
  wr(res$profiles, "cluster_profiles.csv")
  wr(res$missingness, "cluster_missingness.csv")

  # 4) 方法间 ARI / 外部 ARI / ARI 矩阵
  cmp <- res$comparison
  mm <- cmp[cmp$type == "method-method", c("method_a", "method_b", "n", "ari", "ari_nonnoise", "n_nonnoise", "note"), drop = FALSE]
  wr(mm, "cluster_method_ari.csv")
  ee <- cmp[startsWith(cmp$type, "method-external:"), , drop = FALSE]
  ee <- tibble::tibble(method = ee$method_a, external = ee$method_b, n = ee$n,
                       ari = ee$ari, ari_nonnoise = ee$ari_nonnoise,
                       n_nonnoise = ee$n_nonnoise, note = ee$note)
  wr(ee, "cluster_external_ari.csv")
  M <- res$ari_matrix
  wr(data.frame(label = rownames(M), M, check.names = FALSE), "cluster_ari_matrix.csv")

  # 5) 稳定性汇总 + 逐次 + clusterboot 交叉核对
  stab_rows <- lapply(names(res$stability_by_method), function(m) {
    s <- res$stability_by_method[[m]]
    row <- tibble::tibble(
      method = m, k = s$k, iters = s$iters, n_fail = s$n_fail,
      mean_ari = s$mean_ari, sd_ari = s$sd_ari, median_ari = s$median_ari,
      q05_ari = s$q05_ari, q25_ari = s$q25_ari, q75_ari = s$q75_ari, q95_ari = s$q95_ari,
      min_ari = s$min_ari, max_ari = s$max_ari,
      prop_ari_ge_0.6 = s$prop_ari_ge_0.6, prop_ari_ge_0.8 = s$prop_ari_ge_0.8,
      recover_threshold = s$recovery_threshold,
      k_effective = s$original$k_effective, n_noise_original = s$original$n_noise,
      mean_noise = mean(s$per_iter_tbl$n_noise, na.rm = TRUE),
      min_noise = min(s$per_iter_tbl$n_noise, na.rm = TRUE),
      max_noise = max(s$per_iter_tbl$n_noise, na.rm = TRUE),
      recovery_c1 = NA_real_, recovery_c2 = NA_real_, recovery_c3 = NA_real_,
      mean_jaccard_c1 = NA_real_, mean_jaccard_c2 = NA_real_, mean_jaccard_c3 = NA_real_,
      mean_recovery = if (length(s$cluster_recovery)) mean(s$cluster_recovery) else NA_real_,
      mean_jaccard_overall = if (length(s$mean_jaccard)) mean(s$mean_jaccard) else NA_real_,
      interpretation = s$interpretation, caveat = s$caveat
    )
    for (cn in names(s$cluster_recovery)) {
      rc <- paste0("recovery_c", cn); jc <- paste0("mean_jaccard_c", cn)
      if (rc %in% names(row)) row[[rc]] <- as.numeric(s$cluster_recovery[[cn]])
      if (jc %in% names(row)) row[[jc]] <- as.numeric(s$mean_jaccard[[cn]])
    }
    row
  })
  wr(dplyr::bind_rows(stab_rows), "cluster_stability.csv")

  pit <- dplyr::bind_rows(lapply(names(res$stability_by_method), function(m) {
    x <- res$stability_by_method[[m]]$per_iter_tbl
    x$method <- m
    jac_cols <- grep("^jaccard_c", names(x), value = TRUE)
    x[, c("method", "iter", "ari", "k_effective", "n_noise", "model", jac_cols), drop = FALSE]
  }))
  wr(pit, "cluster_stability_per_iter.csv")
  if (!is.null(res$stability_crosscheck)) {
    cb <- res$stability_crosscheck
    cb$note <- "fpc::clusterboot(B=100, bootmethod='boot', unique-resample Jaccard); compare with self-implemented recovery_c* and mean_jaccard_c* in cluster_stability.csv"
    wr(cb, "cluster_stability_clusterboot.csv")
  }

  # 6) DBSCAN 规则 + eps 扫描
  db <- res$dbscan
  below <- db$eps_scan[db$eps_scan$eps < db$eps - 1e-9, , drop = FALSE]
  below <- below[which.max(below$eps), , drop = FALSE]
  db_stab <- res$stability_by_method$dbscan
  dbi <- tibble::tibble(
    item = c("package", "n", "minPts_rule", "minPts", "knn_k", "eps_rule", "eps",
             "knee_rank", "knee_model", "k_effective", "n_noise", "noise_models",
             "eps_boundary_sensitivity", "eps_scan", "max_clusters_over_eps_scan",
             "bootstrap_noise_mean", "bootstrap_noise_range", "note"),
    value = c(db$package, as.character(nrow(res$matrix)), "max(4, ceiling(sqrt(n)))",
              as.character(db$minPts), as.character(db$knn_k), db$eps_rule,
              sprintf("%.6f", db$eps), as.character(db$knee_index), db$knee_model,
              as.character(db$k_effective), as.character(db$n_noise), db$noise_models,
              sprintf("eps = %.2f gives %d cluster(s), %d noise point(s)", below$eps, below$n_clusters, below$n_noise),
              sprintf("%.2f to %.2f step 0.05 (+ selected eps)", min(db$eps_scan$eps), max(db$eps_scan$eps)),
              as.character(max(db$eps_scan$n_clusters)),
              sprintf("%.2f", mean(db_stab$per_iter_tbl$n_noise, na.rm = TRUE)),
              sprintf("%d-%d", min(db_stab$per_iter_tbl$n_noise, na.rm = TRUE), max(db_stab$per_iter_tbl$n_noise, na.rm = TRUE)),
              "eps/minPts fixed at full-data values in bootstrap; DBSCAN returns one dense cluster + noise and cannot deliver k=3")
  )
  wr(dbi, "cluster_dbscan_info.csv")
  wr(db$eps_scan, "cluster_dbscan_eps_scan.csv")

  # 7) 敏感性：bkmr 缺失 -> median 插补 -> 全部 6 指标
  sa <- res$sensitivity_all_metrics
  if (!is.null(sa)) {
    wr(sa$k_selection, "cluster_k_selection_allmetrics.csv")
    wr(sa$labels, "cluster_labels_allmetrics.csv")
    km_row <- res$method_summary[res$method_summary$method == "kmeans", , drop = FALSE]
    core <- tibble::tibble(
      metrics_set = "core_5_metrics", n_metrics = 5L, k = res$k,
      sizes = if (nrow(km_row)) km_row$sizes else NA_character_,
      kmeans_boot_ari_mean = res$stability$mean_ari,
      kmeans_boot_ari_sd = res$stability$sd_ari,
      kmeans_recovery_mean = if (length(res$stability$cluster_recovery)) mean(res$stability$cluster_recovery) else NA_real_,
      ari_vs_core_kmeans = 1,
      ari_category = if (nrow(km_row)) km_row$ari_category else NA_real_,
      ari_level = if (nrow(km_row)) km_row$ari_level else NA_real_,
      recommended_k = res$k_decision$recommended_k,
      note = "primary analysis; all 5 core metrics complete (no imputation)"
    )
    allm <- tibble::tibble(
      metrics_set = "all_6_metrics_median_imputed", n_metrics = 6L, k = res$k,
      sizes = sa$kmeans_sizes,
      kmeans_boot_ari_mean = sa$stability$mean_ari,
      kmeans_boot_ari_sd = sa$stability$sd_ari,
      kmeans_recovery_mean = if (length(sa$stability$cluster_recovery)) mean(sa$stability$cluster_recovery) else NA_real_,
      ari_vs_core_kmeans = sa$kmeans_ari_vs_core,
      ari_category = sa$ari_category, ari_level = sa$ari_level,
      recommended_k = sa$k_decision$recommended_k,
      note = "sensitivity only: bkmr (100-0 km/h braking) 15/38 missing -> median 35.2 m imputed before z-scoring"
    )
    wr(dplyr::bind_rows(core, allm), "cluster_sensitivity_allmetrics.csv")
  }

  # 8) 与评分/分级打通（若 scores.csv 已存在；否则跳过并提示）
  score_res <- tryCatch(.cl_score_outputs(res, tables_dir, cars = cars),
                        error = function(e) list(files = character(0), note = paste("score link failed:", conditionMessage(e))))
  files <- c(files, score_res$files)
  .log("score link: ", score_res$note)

  # 9) 图（最多 4 张）
  if (isTRUE(write_figures)) {
    .cl_need("ggplot2"); .cl_need("patchwork"); .cl_need("ggrepel")
    fig <- function(plot, name, w, h, dpi = 200) {
      path <- file.path(figures_dir, name)
      ggplot2::ggsave(path, plot, width = w, height = h, dpi = dpi, bg = "white")
      .log("已导出图 ", name)
      files <<- c(files, path)
      invisible(path)
    }
    fig(.cl_plot_k_selection(res), "cluster_k_selection.png", 13.2, 8.4)
    fig(.cl_plot_stability(res), "cluster_stability.png", 13.6, 7.4)
    fig(.cl_plot_dbscan(res), "cluster_dbscan_knn.png", 11.6, 8.4)
    fig(.cl_plot_pca(res), "cluster_pca.png", 15.0, 12.0, dpi = 180)
  }

  .log("聚类模块导出完成：", length(files), " 个文件")
  invisible(files)
}

# ---------------------------------------------------------------------
# 11. 主入口：Rscript R/05_clustering.R
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .cl_need("cluster"); .cl_need("mclust"); .cl_need("fpc")
  cars <- load_our_cars()
  res <- run_clustering(cars, k = CFG$cluster$k_final, seed = CFG$seed)
  files <- export_cluster_outputs(res, cars = cars)
  cat("\n================ 聚类模块摘要 ================\n")
  cat("k 选择（兜底 k =", res$k_decision$recommended_k, "）：\n")
  print(as.data.frame(res$k_selection), digits = 4)
  cat("\n方法汇总：\n")
  print(as.data.frame(res$method_summary[, c("method", "k_effective", "sizes", "silhouette", "ch", "db",
                                              "boot_ari_mean", "boot_ari_sd", "recovery_mean",
                                              "ari_category", "ari_level", "relative_best")]),
        digits = 3)
  cat("\n结论：\n")
  for (i in seq_len(nrow(res$method_summary))) {
    cat(" - ", res$method_summary$method[i], ": ", res$method_summary$verdict[i], "\n", sep = "")
  }
  cat("\n导出文件：", length(files), " 个\n", sep = "")
  cat(paste0("   ", files, collapse = "\n"), "\n")
}
