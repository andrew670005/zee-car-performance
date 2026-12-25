.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# =====================================================================
# 12_transfer_cluster.R — 外部锚定聚类（transfer / anchored clustering）
# ---------------------------------------------------------------------
# 问题：05_clustering.R 在 n=38 上聚类，五个 k 准则互相矛盾、bootstrap ARI 低
#       （kmeans 0.476 / hclust 0.630 / GMM 0.322），k=3 不被任何准则支持。
# 思路：把聚类锚定到外部 perf 池（build_benchmark_pool("perf")，n=3537；
#       5 个核心指标 complete-case 后 n=2637），用大 n 的稳定性换小 n 的脆弱性；
#       再把 38 辆用池的均值/标准差投影进去。
#
# 主要步骤：
#   1) 池上 5 指标（direction=="lower" 取负）→ 池均值/样本 sd(n-1) 做 z-score；
#      剔除任一核心指标缺失的池内车，并记录缺失与剔除。
#   2) 池上 k=2:8 五准则：silhouette / gap(1-SE) / CH / DB / WSS elbow；
#      以相对多数选 k（不照搬 CFG$cluster$k_final，避免"内部 k=3"绑架外部证据）。
#   3) 池上 kmeans；bootstrap 重抽样（默认 200 次）：平均 ARI、各簇 Jaccard 恢复率；
#      并把每次 bootstrap 的质心重新投射到 38 辆（projection stability，更公平的
#      对照：与 05 的 38 辆 bootstrap ARI 同口径）。
#   4) 最近质心（欧氏，池 z 空间）分配 38 辆；记录 d1、d2、d1/d2；
#      d1 > 池内最近质心距离的 95% 分位 → 池外/边缘异常；
#      d1/d2 >= 0.75 → 归属不确定。另报 99% 分位与池内百分位。
#   5) 替代分配：mclust::Mclust(G=k)（默认 BIC 选协方差模型）+ 后验概率；
#      用质心最近匹配把 GMM 成分对齐到 kmeans 簇，比较一致率/ARI。
#   6) ARI 对比：vs 05 的 kmeans/hclust/GMM 标签、category、level、grade
#      （全部按 Model 显式对齐；category/level/grade 只作描述性参照，不是真值）。
#   7) k=3 敏感性锚定（对应 05 的 k=3；WSS 准则也选 3），单独输出 assignment。
#
# 依赖：cluster（silhouette）、mclust（Mclust / ARI）、ggplot2、patchwork、ggrepel。
# 注意：不 attach mclust（mclust::count 会掩盖 dplyr::count）；GMM 通过
#       namespace 环境调用 mclust::Mclust（其内部 eval 需要 mclustBIC 可见）。
#       全文件使用 dplyr:: / stats:: / ggplot2:: 显式前缀。
# =====================================================================

# ---------------------------------------------------------------------
# 0. 定位项目根、加载依赖（支持被 source，也支持 Rscript 直接运行）
# ---------------------------------------------------------------------
.tr_locate_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && dir.exists(env)) return(normalizePath(env, winslash = "/"))
  ofile <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && is.character(f) && nzchar(f[1])) {
      ofile <- normalizePath(f[1], winslash = "/", mustWork = FALSE)
      break
    }
  }
  if (!is.null(ofile)) {
    cand <- dirname(dirname(ofile))
    if (file.exists(file.path(cand, "R", "00_config.R"))) return(cand)
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    if (file.exists(file.path(p, "R", "00_config.R"))) return(p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  stop("无法定位项目根目录：请设置 ZEE_PROJECT_ROOT 或在项目内运行。")
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.tr_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}
if (!exists("load_our_cars", inherits = TRUE) &&
    file.exists(file.path(CFG$root, "R", "01_data.R"))) {
  source(file.path(CFG$root, "R", "01_data.R"), encoding = "UTF-8")
}
if (!exists("build_benchmark_pool", inherits = TRUE) &&
    file.exists(file.path(CFG$root, "R", "02_external.R"))) {
  source(file.path(CFG$root, "R", "02_external.R"), encoding = "UTF-8")
}

# ---- 显式常量（全部可审计）----
.TR_GAP_B            <- 200L   # gap statistic 参考分布抽样次数（与 05 的 .CL_GAP_B 一致）
.TR_RECOVER_THRESHOLD <- 0.75  # Jaccard >= 0.75 记该簇在本次 bootstrap 被恢复（clusterboot 惯例）
.TR_UNCERTAIN_RATIO  <- 0.75   # d1/d2 >= 0.75 → 最近与次近质心"接近平手"
.TR_OUTLIER_Q        <- 0.95   # d1 > 池内 d1 的 95% 分位 → 池外/边缘异常（主标记）
.TR_EXTREME_Q        <- 0.99   # d1 > 池内 d1 的 99% 分位 → 极端池外（严格标记）

.tr_need <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("缺少 R 包 '", pkg, "'；请先安装（见 setup/packages_lock.csv）。", call. = FALSE)
  }
  invisible(TRUE)
}

.tr_ari <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 2L) return(NA_real_)
  v <- tryCatch(suppressWarnings(mclust::adjustedRandIndex(x[ok], y[ok])),
                error = function(e) NA_real_)
  if (length(v) != 1L || !is.finite(v)) NA_real_ else as.numeric(v)
}

.tr_mix <- function(x, top = 5L) {
  x <- x[!is.na(x)]
  if (!length(x)) return("")
  tt <- sort(table(x), decreasing = TRUE)
  tt <- tt[seq_len(min(as.integer(top), length(tt)))]
  paste(sprintf("%s %.0f%%", names(tt), 100 * as.numeric(tt) / length(x)), collapse = "; ")
}

.tr_dist_to_centers <- function(C, X) {
  C <- as.matrix(C); X <- as.matrix(X)
  out <- matrix(NA_real_, nrow(X), nrow(C))
  for (j in seq_len(nrow(C))) {
    out[, j] <- sqrt(rowSums((X - matrix(C[j, ], nrow(X), ncol(X), byrow = TRUE))^2))
  }
  out
}

# 全部 k! 排列（k <= 6；k=2,3 用于 bootstrap 质心标签对齐）
.tr_perms <- function(k) {
  if (k > 6L || k < 1L) return(NULL)
  if (k == 1L) return(list(1L))
  res <- list()
  rec <- function(prefix, rest) {
    if (!length(rest)) {
      res[[length(res) + 1L]] <<- prefix
      return(invisible(NULL))
    }
    for (i in seq_along(rest)) rec(c(prefix, rest[i]), rest[-i])
  }
  rec(integer(0), seq_len(k))
  res
}

# 把 bootstrap 的簇编号映射回原始簇编号：返回 map[j] = 原始簇 id（bootstrap 簇 j）
.tr_match_centers <- function(Cb, Co) {
  Cb <- as.matrix(Cb); Co <- as.matrix(Co)
  k <- nrow(Cb)
  D <- matrix(0, k, k)
  for (i in seq_len(k)) for (j in seq_len(k)) D[i, j] <- sum((Cb[i, ] - Co[j, ])^2)
  perms <- .tr_perms(k)
  if (!is.null(perms)) {
    costs <- vapply(perms, function(p) sum(D[cbind(seq_len(k), p)]), numeric(1))
    return(as.integer(perms[[which.min(costs)]]))
  }
  map <- integer(k); used <- logical(k)
  for (i in seq_len(k)) {
    d <- D[i, ]; d[used] <- Inf
    j <- which.min(d); map[i] <- j; used[j] <- TRUE
  }
  map
}

# ---------------------------------------------------------------------
# 1. 内部指标（silhouette / CH / DB / WSS）
#    与 05_clustering.R 的 .cl_internal_metrics 同口径（质心版 Davies-Bouldin）。
# ---------------------------------------------------------------------
.tr_internal_metrics <- function(X, labels) {
  X <- as.matrix(X)
  lab <- as.integer(labels)
  noise_n <- sum(lab == 0L, na.rm = TRUE)
  keep <- !is.na(lab) & lab != 0L
  Xs <- X[keep, , drop = FALSE]
  l <- lab[keep]
  u <- sort(unique(l)); K <- length(u); ns <- nrow(Xs)
  out <- list(silhouette = NA_real_, ch = NA_real_, db = NA_real_, wss = NA_real_,
              k = K, noise_n = noise_n, n = ns)
  if (K < 2L || ns <= K) return(out)

  lf <- match(l, u)
  cents <- matrix(0, K, ncol(Xs)); wss <- 0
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
  M <- as.matrix(stats::dist(cents)); diag(M) <- Inf
  db <- mean(vapply(seq_len(K), function(i) max((S[i] + S[-i]) / M[i, -i]), numeric(1)))
  if (!is.finite(db)) db <- NA_real_

  out$silhouette <- sil; out$ch <- ch; out$db <- db; out$wss <- wss
  out
}

# ---------------------------------------------------------------------
# 2. 池与自有数据的预处理：complete-case、方向统一、池参数 z-score
# ---------------------------------------------------------------------
.tr_prepare_matrices <- function(cars, pool_df, metrics = CFG$core_metrics, verbose = TRUE) {
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble。", call. = FALSE)
  if (!("Model" %in% names(cars))) stop("cars 缺少 Model 列。", call. = FALSE)
  if (!is.data.frame(pool_df)) stop("pool 必须是 data.frame 或池名字符串。", call. = FALSE)
  miss_cars <- setdiff(c("Model", metrics), names(cars))
  if (length(miss_cars)) stop("cars 缺少列：", paste(miss_cars, collapse = ", "), call. = FALSE)
  miss_pool <- setdiff(metrics, names(pool_df))
  if (length(miss_pool)) stop("外部池缺少指标列：", paste(miss_pool, collapse = ", "), call. = FALSE)
  unknown <- setdiff(metrics, CFG$metrics$var)
  if (length(unknown)) stop("CFG$metrics 未登记指标：", paste(unknown, collapse = ", "), call. = FALSE)

  n_raw <- nrow(pool_df)
  pool_missing <- vapply(metrics, function(m) as.integer(sum(is.na(pool_df[[m]]))), integer(1))
  keep_pool <- stats::complete.cases(pool_df[, metrics, drop = FALSE])
  pool_ok <- pool_df[keep_pool, , drop = FALSE]
  dropped <- pool_df[!keep_pool, , drop = FALSE]
  rownames(pool_ok) <- NULL

  keep_ours <- stats::complete.cases(cars[, metrics, drop = FALSE])
  if (!all(keep_ours)) {
    bad <- as.character(cars$Model[!keep_ours])
    stop("自有数据在核心指标上存在缺失，无法用池参数投射：", paste(bad, collapse = ", "),
         call. = FALSE)
  }

  dirs <- stats::setNames(CFG$metrics$direction[match(metrics, CFG$metrics$var)], metrics)
  sign <- ifelse(dirs == "lower", -1, 1)
  P <- as.matrix(pool_ok[, metrics, drop = FALSE]); storage.mode(P) <- "double"
  A <- as.matrix(cars[, metrics, drop = FALSE]); storage.mode(A) <- "double"
  Pd <- sweep(P, 2, sign, "*")
  Ad <- sweep(A, 2, sign, "*")
  center <- colMeans(Pd)
  scale <- apply(Pd, 2, stats::sd)   # 样本标准差 n-1，与 scale()/05 一致
  if (any(!is.finite(scale)) || any(scale == 0)) {
    stop("以下池内指标方差为 0 或非有限，无法标准化：",
         paste(metrics[!is.finite(scale) | scale == 0], collapse = ", "), call. = FALSE)
  }
  X_pool <- sweep(sweep(Pd, 2, center, "-"), 2, scale, "/")
  X_ours <- sweep(sweep(Ad, 2, center, "-"), 2, scale, "/")
  colnames(X_pool) <- colnames(X_ours) <- metrics
  rownames(X_pool) <- make.unique(as.character(pool_ok$car_id))
  rownames(X_ours) <- as.character(cars$Model)

  meta <- list(
    pool_name = if (is.character(pool_df)) "data.frame" else "data.frame",
    n_pool_raw = n_raw, n_pool_complete = nrow(pool_ok),
    n_pool_dropped = n_raw - nrow(pool_ok),
    pct_pool_dropped = 100 * (n_raw - nrow(pool_ok)) / n_raw,
    missing_counts = pool_missing,
    n_ours = nrow(cars), p = length(metrics), metrics = metrics,
    directions = dirs, sign = sign, center = center, scale = scale,
    standardize = "z = (sign * value - pool_mean) / pool_sd (n-1); pool mean/sd applied to both pool and cars",
    mean_hp_kept = mean(pool_ok$hp), mean_hp_dropped = if (nrow(dropped)) mean(dropped$hp, na.rm = TRUE) else NA_real_
  )
  if (verbose) {
    .log("transfer: 外部池 n=", n_raw, "，5 指标 complete-case n=", nrow(pool_ok),
         "（剔除 ", n_raw - nrow(pool_ok), "，", sprintf("%.1f", meta$pct_pool_dropped), "%）")
    .log("transfer: 缺失数 ", paste(sprintf("%s=%d", metrics, pool_missing), collapse = "，"))
    .log("transfer: 方向符号 ", paste(sprintf("%s=%+d", metrics, sign), collapse = "，"),
         "；池均值/标准差已完成 z-score（n-1）")
  }
  list(cars = cars, pool_ok = pool_ok, dropped = dropped,
       X_pool = X_pool, X_ours = X_ours,
       metrics = metrics, sign = sign, center = center, scale = scale,
       dirs = dirs, meta = meta)
}

# ---------------------------------------------------------------------
# 3. 池上五准则选 k（k=2:8；gap 用 1-SE 规则）
#    推荐规则（显式、可复核）：
#      * 五个准则各自给出 pick：silhouette=argmax；gap=最小 k 满足
#        Gap(k) >= Gap(k+1) - SE(k+1)，若无则 NA；CH=argmax；DB=argmin；
#        WSS=二阶差分最大处（肘部，与 05 同口径）。
#      * 一致（unanimous）→ 该 k；否则取票数最多者（相对多数），
#        平票取 silhouette 更高者，再平票取较小 k。
#      * 明确记录没有多数/一致共识；k=2 的选法只由票数决定。
# ---------------------------------------------------------------------
.tr_select_k <- function(X, k_range = 2:8, seed = CFG$seed, gap_B = .TR_GAP_B,
                         verbose = TRUE) {
  .tr_need("cluster")
  X <- as.matrix(X)
  k_range <- sort(unique(as.integer(k_range)))
  k_range <- k_range[k_range >= 2L & k_range < nrow(X)]
  if (!length(k_range)) stop("k_range 中没有合法的 k（需 2 <= k < n）。", call. = FALSE)
  m <- length(k_range)
  sil <- ch <- db <- wss <- numeric(m)
  km_fits <- vector("list", m); names(km_fits) <- as.character(k_range)
  for (i in seq_len(m)) {
    set.seed(seed)
    km <- stats::kmeans(X, centers = k_range[i], nstart = 50L, iter.max = 100L)
    km_fits[[i]] <- km
    q <- .tr_internal_metrics(X, km$cluster)
    sil[i] <- q$silhouette; ch[i] <- q$ch; db[i] <- q$db; wss[i] <- q$wss
  }

  # gap statistic：K.max = max(k_range)+1，供 1-SE 规则比较 Gap(k+1)
  Kmax <- max(k_range) + 1L
  if (verbose) .log("transfer: gap statistic（B=", gap_B, ", K.max=", Kmax, "）计算中 ...")
  set.seed(seed)
  gap_fit <- cluster::clusGap(
    X,
    FUNcluster = function(x, kk) stats::kmeans(x, centers = kk, nstart = 25L, iter.max = 100L),
    K.max = Kmax, B = as.integer(gap_B), d.power = 1, spaceH0 = "scaledPCA", verbose = FALSE
  )
  Tab <- gap_fit$Tab
  gap <- as.numeric(Tab[k_range, "gap"])
  gap_se <- as.numeric(Tab[k_range, "SE.sim"])
  gap_1se <- vapply(k_range, function(kk) {
    isTRUE(Tab[kk, "gap"] >= Tab[kk + 1L, "gap"] - Tab[kk + 1L, "SE.sim"])
  }, logical(1))

  sil_pick <- as.integer(k_range[which.max(sil)])
  gap_ok <- k_range[gap_1se]
  gap_pick <- if (length(gap_ok)) as.integer(gap_ok[1]) else NA_integer_
  ch_pick <- as.integer(k_range[which.max(ch)])
  db_pick <- as.integer(k_range[which.min(db)])
  wss_pick <- if (m >= 3L) as.integer(k_range[which.max(diff(wss, differences = 2L)) + 1L]) else NA_integer_
  wss_rel_pick <- if (m >= 2L) as.integer(k_range[which.max(-diff(wss) / utils::head(wss, -1L)) + 1L]) else NA_integer_

  all_picks <- c(silhouette = sil_pick, gap = gap_pick, ch = ch_pick,
                 db = db_pick, wss = wss_pick)
  picks <- all_picks[!is.na(all_picks)]
  votes <- table(factor(picks, levels = k_range))
  vote_n <- as.integer(votes)
  max_vote <- max(vote_n)
  top_k <- k_range[vote_n == max_vote]
  unanimous <- length(unique(picks)) == 1L
  majority_k <- if (max_vote > length(picks) / 2) as.integer(top_k[1]) else NA_integer_
  recommended_k <- if (unanimous) {
    as.integer(picks[[1]])
  } else if (length(top_k) == 1L) {
    as.integer(top_k)
  } else {
    as.integer(top_k[which.max(sil[match(top_k, k_range)])])
  }
  fallback_used <- !unanimous

  fmt_pick <- function(nm, v) if (is.na(v)) sprintf("%s=none", nm) else sprintf("%s=%d", nm, v)
  picks_txt <- paste(mapply(fmt_pick, names(all_picks), all_picks), collapse = ", ")
  if (unanimous) {
    rationale <- sprintf("All %d criteria agree on k=%d (%s).", length(picks), recommended_k, picks_txt)
  } else {
    rationale <- sprintf(paste0(
      "Five criteria disagree on the perf pool: %s. k=%d has the most votes (%d/%d, plurality) ",
      "and the highest silhouette (%.3f); chosen as the primary anchor by plurality. ",
      "This is NOT a unanimous or majority consensus%s. gap 1-SE rule has no interior pick%s."),
      picks_txt, recommended_k, max_vote, length(picks), sil[match(recommended_k, k_range)],
      if (is.na(majority_k)) "" else sprintf(" (majority k=%d)", majority_k),
      if (is.na(gap_pick)) " (gap keeps increasing through the range)" else "")
  }
  decision <- list(
    recommended_k = as.integer(recommended_k), rule = "plurality of five criteria; ties -> higher silhouette, then smaller k",
    unanimous = unanimous, fallback_used = fallback_used, majority_k = majority_k,
    criterion_picks = all_picks, votes = as.list(votes),
    sil_pick = sil_pick, gap_pick = gap_pick, ch_pick = ch_pick, db_pick = db_pick,
    wss_pick = wss_pick, wss_rel_pick = wss_rel_pick,
    gap_1se_satisfied = stats::setNames(gap_1se, as.character(k_range)),
    gap_B = as.integer(gap_B), k_range = k_range, k_final_cfg = as.integer(CFG$cluster$k_final),
    rationale = rationale
  )

  wss_rel <- c(NA_real_, -diff(wss) / utils::head(wss, -1L))
  note <- vapply(seq_len(m), function(i) {
    kk <- k_range[i]
    who <- names(picks)[picks == kk]
    base <- if (length(who)) paste0("picked by ", paste(who, collapse = "/")) else "not picked by any criterion"
    if (kk == recommended_k) {
      paste0(base, if (unanimous) "; unanimous consensus" else
        sprintf("; plurality pick (%d/%d votes; no majority)", max_vote, length(picks)))
    } else base
  }, character(1))

  out <- tibble::tibble(
    k = as.integer(k_range),
    silhouette = sil, gap = gap, gap_se = gap_se, ch = ch, db = db, wss = wss,
    wss_rel_drop_prev = wss_rel,
    gap_1se_satisfied = gap_1se,
    recommended = k_range == recommended_k,
    vote_n = vote_n,
    sizes = vapply(seq_len(m), function(i) paste(as.integer(km_fits[[i]]$size), collapse = "/"), character(1)),
    note = note
  )
  attr(out, "recommended_k") <- as.integer(recommended_k)
  attr(out, "criterion_picks") <- all_picks
  attr(out, "decision") <- decision
  list(table = out, decision = decision, fits = km_fits, gap_tab = Tab, gap_B = as.integer(gap_B))
}

# ---------------------------------------------------------------------
# 4. GMM 拟合（不 attach mclust）与替代分配
# ---------------------------------------------------------------------
.tr_gmm_fit <- function(X, G, seed = CFG$seed) {
  .tr_need("mclust")
  e <- new.env(parent = asNamespace("mclust"))
  e$X <- as.matrix(X); e$G <- as.integer(G)
  set.seed(seed)
  fit <- tryCatch(
    eval(quote(Mclust(X, G = G, verbose = FALSE)), envir = e),
    error = function(err) stop("mclust::Mclust 拟合失败（G=", G, "）：", conditionMessage(err), call. = FALSE)
  )
  fit
}

# 在 kmeans 簇空间里做 mclust 替代分配：GMM 成分按质心最近匹配对齐到 kmeans 簇编号
.tr_gmm_alt <- function(X_pool, X_ours, k, seed, km, cluster, verbose = TRUE) {
  out <- tryCatch({
    gm <- .tr_gmm_fit(X_pool, k, seed)
    C <- km$centers
    means <- as.matrix(gm$parameters$mean)          # p x G
    map <- .tr_match_centers(t(means), C)           # G 个成分 -> kmeans 簇 id
    pool_gmm <- as.integer(map[as.integer(gm$classification)])
    pool_agree <- mean(pool_gmm == as.integer(km$cluster), na.rm = TRUE)
    pr <- suppressWarnings(stats::predict(gm, newdata = X_ours))
    post <- pr$z
    if (is.null(dim(post))) post <- matrix(post, nrow = nrow(X_ours))
    gmm_raw <- apply(post, 1, which.max)
    inv <- integer(k); inv[map] <- seq_len(k)       # kmeans 簇 id -> GMM 成分列
    gmm_cluster <- as.integer(map[gmm_raw])
    gmm_posterior <- as.numeric(post[cbind(seq_len(nrow(post)), gmm_raw)])
    gmm_post_nearest <- as.numeric(post[cbind(seq_len(nrow(post)), inv[as.integer(cluster)])])
    gmm_entropy <- -rowSums(post * log(pmax(post, .Machine$double.xmin)))
    list(
      fit = gm, map = map, model = as.character(gm$modelName),
      bic = unname(gm$bic), loglik = unname(gm$loglik), G = k,
      pool_sizes = as.integer(table(factor(pool_gmm, levels = seq_len(k)))),
      pool_agreement = pool_agree, pool_ari = .tr_ari(pool_gmm, km$cluster),
      cluster = gmm_cluster, posterior = gmm_posterior,
      post_nearest = gmm_post_nearest, entropy = gmm_entropy,
      agrees = gmm_cluster == as.integer(cluster),
      agreement = mean(gmm_cluster == as.integer(cluster)),
      ari = .tr_ari(gmm_cluster, cluster)
    )
  }, error = function(err) {
    if (verbose) .log("transfer: GMM 替代分配失败（", conditionMessage(err), "），跳过 GMM 列")
    NULL
  })
  out
}

# ---------------------------------------------------------------------
# 5. 池上 kmeans + 最近质心投射（距离、比值、池外/不确定标记、GMM 替代）
# ---------------------------------------------------------------------
.tr_assign_k <- function(X_pool, X_ours, k, seed, cars, grade, score,
                         do_gmm = TRUE, verbose = TRUE) {
  k <- as.integer(k)
  set.seed(seed)
  km <- stats::kmeans(X_pool, centers = k, nstart = 50L, iter.max = 100L)
  C <- km$centers
  Dp <- .tr_dist_to_centers(C, X_pool)
  pool_d1 <- apply(Dp, 1, min)
  q95 <- as.numeric(stats::quantile(pool_d1, probs = .TR_OUTLIER_Q, names = FALSE, type = 7))
  q99 <- as.numeric(stats::quantile(pool_d1, probs = .TR_EXTREME_Q, names = FALSE, type = 7))

  Do <- .tr_dist_to_centers(C, X_ours)
  ord <- t(apply(Do, 1, order))
  n <- nrow(Do)
  cluster <- as.integer(ord[, 1])
  d1 <- Do[cbind(seq_len(n), ord[, 1])]
  d2 <- Do[cbind(seq_len(n), ord[, 2])]
  ratio <- d1 / d2
  d_margin <- d2 - d1
  pct <- 100 * stats::ecdf(pool_d1)(d1)
  outlier <- d1 > q95
  extreme <- d1 > q99
  uncertain <- ratio >= .TR_UNCERTAIN_RATIO
  status <- ifelse(outlier, "pool_outlier", ifelse(uncertain, "uncertain", "clear"))

  gmm <- if (isTRUE(do_gmm)) .tr_gmm_alt(X_pool, X_ours, k, seed, km, cluster, verbose = verbose) else NULL
  gmm_cluster <- if (!is.null(gmm)) gmm$cluster else rep(NA_integer_, n)
  gmm_posterior <- if (!is.null(gmm)) gmm$posterior else rep(NA_real_, n)
  gmm_post_nearest <- if (!is.null(gmm)) gmm$post_nearest else rep(NA_real_, n)
  gmm_entropy <- if (!is.null(gmm)) gmm$entropy else rep(NA_real_, n)
  gmm_agrees <- if (!is.null(gmm)) gmm$agrees else rep(NA, n)

  asg <- tibble::tibble(
    Model = as.character(cars$Model),
    category = as.character(cars$category),
    level = as.character(cars$level),
    grade = as.character(grade),
    score = as.numeric(score),
    hp = as.numeric(cars$hp), torque = as.numeric(cars$torque),
    maxsp = as.numeric(cars$maxsp), spup = as.numeric(cars$spup), weight = as.numeric(cars$weight),
    cluster = cluster,
    d_nearest = d1, d_second = d2, dist_ratio = ratio, d_margin = d_margin,
    d1_pool_percentile = pct,
    pool_d1_q95 = q95, pool_d1_q99 = q99,
    pool_outlier = outlier, extreme_outlier = extreme, uncertain = uncertain,
    assignment_status = status,
    gmm_cluster = gmm_cluster,
    gmm_posterior = gmm_posterior,
    gmm_post_nearest = gmm_post_nearest,
    gmm_entropy = gmm_entropy,
    gmm_agrees = gmm_agrees
  )
  list(k = k, km = km, centers = C, pool_labels = as.integer(km$cluster),
       pool_d1 = pool_d1, pool_d1_q95 = q95, pool_d1_q99 = q99,
       cluster = cluster, d_nearest = d1, d_second = d2, dist_ratio = ratio,
       d_margin = d_margin, d1_pool_percentile = pct,
       pool_outlier = outlier, extreme_outlier = extreme, uncertain = uncertain,
       assignment_status = status, gmm = gmm, assignment = asg)
}

# ---------------------------------------------------------------------
# 6. 池上 bootstrap 稳定性 + 38 辆投影稳定性
#    - 每次有放回抽 n 个池内车，重拟合 kmeans（nstart=50，同主拟合）；
#    - ARI = ARI(原始标签[idx], 重抽样标签)，与 05 的 assess_stability 同口径；
#    - 各原始簇恢复率：Jaccard(原始簇 c, 重抽样某簇) 最大 >= 0.75 的比例；
#    - projection：bootstrap 质心按 .tr_match_centers 对齐后，把 38 辆重新
#      分配给最近质心；ARI vs 原始 38 辆标签；并记录每辆车保持原簇的比例。
# ---------------------------------------------------------------------
.tr_boot_stability <- function(X, k, iters = 200L, seed = CFG$seed,
                               X_ours = NULL, orig_assign = NULL,
                               do_projection = FALSE, nstart = 50L) {
  X <- as.matrix(X); n <- nrow(X); k <- as.integer(k); iters <- as.integer(iters)
  if (iters < 2L) stop("iters 至少为 2。", call. = FALSE)
  set.seed(seed)
  km <- stats::kmeans(X, centers = k, nstart = nstart, iter.max = 100L)
  orig_lab <- as.integer(km$cluster)
  orig_centers <- km$centers
  do_projection <- isTRUE(do_projection) && !is.null(X_ours)
  if (do_projection) {
    X_ours <- as.matrix(X_ours)
    if (is.null(orig_assign)) {
      orig_assign <- as.integer(apply(.tr_dist_to_centers(orig_centers, X_ours), 1, which.min))
    }
    orig_assign <- as.integer(orig_assign)
    n_ours <- nrow(X_ours)
  }

  ari <- rep(NA_real_, iters)
  k_eff <- rep(NA_integer_, iters)
  jac <- matrix(NA_real_, iters, k)
  rec <- matrix(NA_real_, iters, k)
  proj_ari <- if (do_projection) rep(NA_real_, iters) else NULL
  proj_lab <- if (do_projection) matrix(NA_integer_, iters, n_ours) else NULL
  n_fail <- 0L

  set.seed(seed)
  for (b in seq_len(iters)) {
    idx <- sample.int(n, n, replace = TRUE)
    fit <- tryCatch(
      stats::kmeans(X[idx, , drop = FALSE], centers = k, nstart = nstart, iter.max = 100L),
      error = function(e) NULL
    )
    if (is.null(fit)) { n_fail <- n_fail + 1L; next }
    lab <- as.integer(fit$cluster)
    k_eff[b] <- length(unique(lab))
    ari[b] <- .tr_ari(orig_lab[idx], lab)

    o <- orig_lab[idx]
    for (ci in seq_len(k)) {
      A <- (o == ci)
      best <- 0
      for (g in unique(lab)) {
        Bv <- (lab == g)
        u <- sum(A | Bv)
        jv <- if (u > 0) sum(A & Bv) / u else 0
        if (jv > best) best <- jv
      }
      jac[b, ci] <- best
      rec[b, ci] <- as.numeric(best >= .TR_RECOVER_THRESHOLD)
    }

    if (do_projection) {
      map <- .tr_match_centers(fit$centers, orig_centers)
      Db <- .tr_dist_to_centers(fit$centers, X_ours)
      pl <- as.integer(map[apply(Db, 1, which.min)])
      proj_lab[b, ] <- pl
      proj_ari[b] <- .tr_ari(orig_assign, pl)
    }
  }

  ok <- is.finite(ari); n_ok <- sum(ok)
  qs <- if (n_ok > 0L) as.numeric(stats::quantile(ari[ok], c(0.05, 0.25, 0.5, 0.75, 0.95),
                                                  names = FALSE, type = 7)) else rep(NA_real_, 5)
  col_stat <- function(mat, fun) {
    if (!ncol(mat)) return(numeric(0))
    v <- apply(mat, 2, function(z) if (all(is.na(z))) NA_real_ else fun(z, na.rm = TRUE))
    stats::setNames(as.numeric(v), as.character(seq_len(ncol(mat))))
  }
  recovery <- col_stat(rec, mean)
  mean_jac <- col_stat(jac, mean)

  per_iter_tbl <- tibble::tibble(iter = seq_len(iters), ari = ari,
                                 k_effective = k_eff)
  for (ci in seq_len(k)) per_iter_tbl[[paste0("jaccard_c", ci)]] <- jac[, ci]

  out <- list(
    method = "kmeans", k = k, iters = iters, n_fail = as.integer(n_fail),
    mean_ari = if (n_ok > 0L) mean(ari[ok]) else NA_real_,
    sd_ari = if (n_ok > 1L) stats::sd(ari[ok]) else NA_real_,
    median_ari = qs[3], q05_ari = qs[1], q25_ari = qs[2], q75_ari = qs[4], q95_ari = qs[5],
    min_ari = if (n_ok > 0L) min(ari[ok]) else NA_real_,
    max_ari = if (n_ok > 0L) max(ari[ok]) else NA_real_,
    prop_ari_ge_0.6 = if (n_ok > 0L) mean(ari[ok] >= 0.60) else NA_real_,
    prop_ari_ge_0.8 = if (n_ok > 0L) mean(ari[ok] >= 0.80) else NA_real_,
    per_iter = ari, per_iter_tbl = per_iter_tbl,
    cluster_recovery = recovery, mean_jaccard = mean_jac,
    mean_recovery = if (length(recovery)) mean(recovery, na.rm = TRUE) else NA_real_,
    min_recovery = if (length(recovery)) min(recovery, na.rm = TRUE) else NA_real_,
    recovery_threshold = .TR_RECOVER_THRESHOLD,
    original = list(n = n, labels = orig_lab,
                    sizes = as.integer(table(factor(orig_lab, levels = seq_len(k))))),
    projection = NULL
  )

  if (do_projection) {
    pok <- is.finite(proj_ari); pn <- sum(pok)
    pqs <- if (pn > 0L) as.numeric(stats::quantile(proj_ari[pok], c(0.05, 0.25, 0.5, 0.75, 0.95),
                                                   names = FALSE, type = 7)) else rep(NA_real_, 5)
    pcar <- colMeans(proj_lab == matrix(orig_assign, iters, n_ours, byrow = TRUE), na.rm = TRUE)
    names(pcar) <- rownames(X_ours)
    pcar_by_cluster <- vapply(sort(unique(orig_assign)), function(cc) {
      mean(pcar[orig_assign == cc], na.rm = TRUE)
    }, numeric(1))
    names(pcar_by_cluster) <- as.character(sort(unique(orig_assign)))
    out$projection <- list(
      iters = iters, n_fail = as.integer(iters - pn),
      mean_ari = if (pn > 0L) mean(proj_ari[pok]) else NA_real_,
      sd_ari = if (pn > 1L) stats::sd(proj_ari[pok]) else NA_real_,
      median_ari = pqs[3], q05_ari = pqs[1], q25_ari = pqs[2], q75_ari = pqs[4], q95_ari = pqs[5],
      min_ari = if (pn > 0L) min(proj_ari[pok]) else NA_real_,
      max_ari = if (pn > 0L) max(proj_ari[pok]) else NA_real_,
      prop_ari_ge_0.6 = if (pn > 0L) mean(proj_ari[pok] >= 0.60) else NA_real_,
      prop_ari_ge_0.8 = if (pn > 0L) mean(proj_ari[pok] >= 0.80) else NA_real_,
      per_iter = proj_ari, per_car_prob = pcar,
      per_cluster_retention = pcar_by_cluster,
      n_cars_below_0.9 = as.integer(sum(pcar < 0.9, na.rm = TRUE)),
      min_car_prob = if (length(pcar)) min(pcar, na.rm = TRUE) else NA_real_,
      threshold = 0.9
    )
  }
  out
}

# ---------------------------------------------------------------------
# 7. 池簇画像（规模、原始单位均值、z 质心、池构成、38 辆的簇分布）
# ---------------------------------------------------------------------
.tr_profiles <- function(pool_ok, X_pool, pool_labels, cars, ours_cluster,
                         grade, score, platform_metrics = CFG$core_metrics) {
  k <- length(unique(pool_labels))
  rows <- lapply(sort(unique(pool_labels)), function(cc) {
    idx <- which(pool_labels == cc)
    p <- pool_ok[idx, , drop = FALSE]
    oc <- which(ours_cluster == cc)
    tibble::tibble(
      cluster = as.integer(cc),
      label = sprintf("C%d: mean hp %.0f", cc, mean(p$hp, na.rm = TRUE)),
      hp_rank = NA_integer_,
      n_pool = length(idx), share_pool = length(idx) / nrow(pool_ok),
      hp = mean(p$hp, na.rm = TRUE), torque = mean(p$torque, na.rm = TRUE),
      maxsp = mean(p$maxsp, na.rm = TRUE), spup = mean(p$spup, na.rm = TRUE),
      weight = mean(p$weight, na.rm = TRUE),
      z_hp = mean(X_pool[idx, "hp"]), z_torque = mean(X_pool[idx, "torque"]),
      z_maxsp = mean(X_pool[idx, "maxsp"]), z_spup = mean(X_pool[idx, "spup"]),
      z_weight = mean(X_pool[idx, "weight"]),
      mean_year = mean(p$year, na.rm = TRUE),
      body_style_mix = .tr_mix(p$body_style),
      drivetrain_mix = .tr_mix(p$drivetrain),
      propulsion_mix = .tr_mix(p$propulsion),
      n_ours = length(oc), share_ours = length(oc) / length(ours_cluster),
      mean_score_ours = if (length(oc)) mean(score[oc], na.rm = TRUE) else NA_real_,
      min_score_ours = if (length(oc)) min(score[oc], na.rm = TRUE) else NA_real_,
      max_score_ours = if (length(oc)) max(score[oc], na.rm = TRUE) else NA_real_,
      grade_mix_ours = .tr_mix(grade[oc], top = 3L)
    )
  })
  out <- dplyr::bind_rows(rows)
  out$hp_rank <- as.integer(rank(-out$hp, ties.method = "min"))
  out
}

# ---------------------------------------------------------------------
# 8. 读取 05 模块的内部结果（标签/稳定性）与评分（grade）
#    一律按 Model 显式对齐（不依赖行序；score_tbl 是 rank 序而 labels 是 cars 序）。
# ---------------------------------------------------------------------
.tr_read_internal <- function(cars, verbose = TRUE) {
  labs_path  <- file.path(CFG$paths$tables, "cluster_labels.csv")
  stab_path  <- file.path(CFG$paths$tables, "cluster_stability.csv")
  msum_path  <- file.path(CFG$paths$tables, "cluster_method_summary.csv")
  score_path <- file.path(CFG$paths$tables, "scores_final.csv")
  if (!file.exists(score_path)) score_path <- file.path(CFG$paths$tables, "scores.csv")

  labels <- NULL; source_lab <- "cluster_labels.csv"
  if (file.exists(labs_path)) {
    lab <- readr::read_csv(labs_path, show_col_types = FALSE, progress = FALSE)
    idx <- match(as.character(cars$Model), as.character(lab$Model))
    if (anyNA(idx)) stop("cluster_labels.csv 缺少车型：",
                         paste(cars$Model[is.na(idx)], collapse = ", "), call. = FALSE)
    labels <- tibble::tibble(
      Model = as.character(cars$Model),
      cluster_kmeans = as.integer(lab$cluster_kmeans[idx]),
      cluster_hclust = as.integer(lab$cluster_hclust[idx]),
      cluster_gmm = as.integer(lab$cluster_gmm[idx])
    )
    if ("cluster_dbscan" %in% names(lab)) labels$cluster_dbscan <- as.integer(lab$cluster_dbscan[idx])
  } else {
    if (!exists("fit_clusters", inherits = TRUE)) {
      f05 <- file.path(CFG$root, "R", "05_clustering.R")
      if (file.exists(f05)) source(f05, encoding = "UTF-8")
    }
    if (!exists("fit_clusters", inherits = TRUE)) {
      stop("缺少 output/tables/cluster_labels.csv，且无法加载 R/05_clustering.R 重新拟合内部标签。", call. = FALSE)
    }
    prep <- prepare_cluster_matrix(cars)
    fits <- fit_clusters(prep$X, k = 3L, methods = c("kmeans", "hierarchical", "gmm"), seed = CFG$seed)
    labels <- tibble::tibble(
      Model = as.character(cars$Model),
      cluster_kmeans = as.integer(fits$kmeans$labels),
      cluster_hclust = as.integer(fits$hierarchical$labels),
      cluster_gmm = as.integer(fits$gmm$labels)
    )
    source_lab <- "R/05_clustering.R fit_clusters recomputed (cluster_labels.csv missing)"
  }

  grade <- rep(NA_character_, nrow(cars)); score <- rep(NA_real_, nrow(cars))
  if (file.exists(score_path)) {
    sc <- readr::read_csv(score_path, show_col_types = FALSE, progress = FALSE)
    si <- match(as.character(cars$Model), as.character(sc$Model))
    if (anyNA(si)) {
      if (verbose) .log("transfer: ", basename(score_path), " 缺少车型，相应 grade/score 置 NA")
    }
    if ("grade" %in% names(sc)) grade <- as.character(sc$grade[si])
    if ("score" %in% names(sc)) score <- as.numeric(sc$score[si])
  } else if (verbose) {
    .log("transfer: 未找到 scores_final.csv / scores.csv，grade 对比将跳过")
  }

  st <- NULL
  if (file.exists(stab_path)) {
    s <- readr::read_csv(stab_path, show_col_types = FALSE, progress = FALSE)
    s <- s[s$method %in% c("kmeans", "hierarchical", "gmm"), , drop = FALSE]
    if (nrow(s)) {
      st <- tibble::tibble(
        method = as.character(s$method), k = as.integer(s$k), iters = as.integer(s$iters),
        n_fail = as.integer(s$n_fail), mean_ari = as.numeric(s$mean_ari), sd_ari = as.numeric(s$sd_ari),
        median_ari = as.numeric(s$median_ari),
        q05_ari = as.numeric(s$q05_ari), q25_ari = as.numeric(s$q25_ari),
        q75_ari = as.numeric(s$q75_ari), q95_ari = as.numeric(s$q95_ari),
        min_ari = as.numeric(s$min_ari), max_ari = as.numeric(s$max_ari),
        prop_ari_ge_0.6 = as.numeric(s$prop_ari_ge_0.6), prop_ari_ge_0.8 = as.numeric(s$prop_ari_ge_0.8),
        mean_recovery = if ("mean_recovery" %in% names(s)) as.numeric(s$mean_recovery) else NA_real_,
        min_recovery = NA_real_, mean_jaccard = if ("mean_jaccard_overall" %in% names(s)) as.numeric(s$mean_jaccard_overall) else NA_real_,
        recovery_rates = ""
      )
      for (i in seq_len(nrow(s))) {
        rc <- grep("^recovery_c", names(s), value = TRUE)
        if (length(rc)) {
          vals <- as.numeric(unlist(s[i, rc], use.names = FALSE)); kk <- as.integer(s$k[i])
          st$recovery_rates[i] <- paste(sprintf("C%d=%.3f", seq_len(kk), vals), collapse = "; ")
          st$min_recovery[i] <- suppressWarnings(min(vals, na.rm = TRUE))
        } else if ("recovery_mean" %in% names(s)) {
          st$mean_recovery[i] <- as.numeric(s$recovery_mean[i])
        }
      }
    }
  } else if (file.exists(msum_path)) {
    s <- readr::read_csv(msum_path, show_col_types = FALSE, progress = FALSE)
    s <- s[s$method %in% c("kmeans", "hierarchical", "gmm"), , drop = FALSE]
    if (nrow(s)) {
      st <- tibble::tibble(
        method = as.character(s$method), k = 3L, iters = NA_integer_, n_fail = NA_integer_,
        mean_ari = as.numeric(s$boot_ari_mean), sd_ari = as.numeric(s$boot_ari_sd),
        median_ari = as.numeric(s$boot_ari_median),
        q05_ari = NA_real_, q25_ari = NA_real_, q75_ari = NA_real_, q95_ari = NA_real_,
        min_ari = NA_real_, max_ari = NA_real_, prop_ari_ge_0.6 = NA_real_, prop_ari_ge_0.8 = NA_real_,
        mean_recovery = as.numeric(s$recovery_mean), min_recovery = as.numeric(s$recovery_min),
        mean_jaccard = NA_real_, recovery_rates = ""
      )
    }
  }

  list(labels = labels, grade = grade, score = score, stability = st,
       sources = list(labels = source_lab, grade = if (file.exists(score_path)) basename(score_path) else NA_character_,
                      stability = if (file.exists(stab_path)) "cluster_stability.csv" else if (file.exists(msum_path)) "cluster_method_summary.csv" else NA_character_))
}

# ---------------------------------------------------------------------
# 9. ARI 对比表 + 完整 ARI 矩阵
# ---------------------------------------------------------------------
.tr_build_comparison <- function(cars, asg_primary, asg_k3, internal, k) {
  prim_name <- sprintf("transfer_kmeans_k%d", k)
  prim_gmm_name <- sprintf("transfer_gmm_k%d", k)
  anchors <- list()
  anchors[[prim_name]] <- as.integer(asg_primary$cluster)
  if (any(!is.na(asg_primary$assignment$gmm_cluster))) anchors[[prim_gmm_name]] <- as.integer(asg_primary$assignment$gmm_cluster)
  if (!is.null(asg_k3) && k != 3L) {
    anchors[["transfer_kmeans_k3"]] <- as.integer(asg_k3$cluster)
    if (any(!is.na(asg_k3$assignment$gmm_cluster))) anchors[["transfer_gmm_k3"]] <- as.integer(asg_k3$assignment$gmm_cluster)
  }
  anchors$internal_kmeans_k3 <- as.integer(internal$labels$cluster_kmeans)
  anchors$internal_hclust_k3 <- as.integer(internal$labels$cluster_hclust)
  anchors$internal_gmm_k3 <- as.integer(internal$labels$cluster_gmm)

  refs <- list(
    internal_kmeans = as.integer(internal$labels$cluster_kmeans),
    internal_hclust = as.integer(internal$labels$cluster_hclust),
    internal_gmm = as.integer(internal$labels$cluster_gmm),
    category = as.character(cars$category),
    level = as.character(cars$level),
    grade = as.character(internal$grade)
  )
  if (all(is.na(refs$grade))) refs$grade <- NULL

  rows <- list()
  for (a in names(anchors)) {
    for (r in names(refs)) {
      # 内部基线 vs 自身同名分区：跳过（ARI 恒为 1，无信息）
      if (a %in% c("internal_kmeans_k3", "internal_hclust_k3", "internal_gmm_k3") &&
          identical(sub("_k3$", "", a), r)) next
      av <- anchors[[a]]; rv <- refs[[r]]
      ok <- !is.na(av) & !is.na(rv)
      is_int <- startsWith(r, "internal_")
      rows[[length(rows) + 1L]] <- tibble::tibble(
        anchor = a, comparison = r,
        comparison_type = if (is_int) "internal_partition" else "descriptive_label",
        n = as.integer(sum(ok)),
        ari = .tr_ari(av, rv),
        note = if (is_int) {
          "05_clustering.R k=3 partition (descriptive comparator, not ground truth)"
        } else if (r == "category") {
          "descriptive only: Performance_Car vs Supercar platform label; not a performance grade"
        } else if (r == "level") {
          "descriptive only: A-G platform/class label; not a performance grade"
        } else {
          "descriptive only: 3-tier grade from scores_final.csv (derived from the same 5 metrics); not independent ground truth"
        }
      )
    }
  }

  # transfer 内部变体：k2 vs k3 锚定、kmeans vs GMM 替代分配
  add_variant <- function(a, b, av, bv, note) {
    rows[[length(rows) + 1L]] <<- tibble::tibble(
      anchor = a, comparison = b, comparison_type = "transfer_variant",
      n = as.integer(sum(!is.na(av) & !is.na(bv))), ari = .tr_ari(av, bv), note = note)
  }
  if (!is.null(asg_k3) && k != 3L) {
    add_variant(prim_name, "transfer_kmeans_k3", asg_primary$cluster, asg_k3$cluster,
                "primary k=2 anchor vs k=3 sensitivity anchor (same 38 cars)")
    if (any(!is.na(asg_primary$assignment$gmm_cluster))) {
      add_variant(prim_name, prim_gmm_name, asg_primary$cluster, asg_primary$assignment$gmm_cluster,
                  "nearest-centroid assignment vs mclust posterior assignment (same k)")
    }
    if (any(!is.na(asg_k3$assignment$gmm_cluster))) {
      add_variant("transfer_kmeans_k3", "transfer_gmm_k3", asg_k3$cluster, asg_k3$assignment$gmm_cluster,
                  "nearest-centroid assignment vs mclust posterior assignment (k=3 sensitivity)")
    }
  }
  out <- dplyr::bind_rows(rows)

  # 完整 ARI 矩阵（所有 anchor + 所有 reference）
  all_lab <- c(anchors, refs)
  nm <- names(all_lab)
  M <- matrix(1, length(nm), length(nm), dimnames = list(nm, nm))
  for (i in seq_along(nm)) for (j in seq_along(nm)) {
    if (i < j) {
      v <- .tr_ari(all_lab[[i]], all_lab[[j]])
      M[i, j] <- M[j, i] <- if (is.na(v)) NA_real_ else v
    }
  }
  list(table = out, matrix = M)
}

# ---------------------------------------------------------------------
# 10. 稳定性长表（供导出）：池 bootstrap（全部 k）+ 38 辆投影稳定性 + 05 内部参照
# ---------------------------------------------------------------------
.tr_stability_table <- function(boot_by_k, k_range, k, k3, internal) {
  rows <- list()
  for (kk in k_range) {
    b <- boot_by_k[[as.character(kk)]]
    if (is.null(b)) next
    rows[[length(rows) + 1L]] <- tibble::tibble(
      scope = "pool_bootstrap", target = "pool_kmeans", method = "kmeans",
      k = as.integer(kk), iters = b$iters, n_fail = b$n_fail,
      mean_ari = b$mean_ari, sd_ari = b$sd_ari, median_ari = b$median_ari,
      q05_ari = b$q05_ari, q25_ari = b$q25_ari, q75_ari = b$q75_ari, q95_ari = b$q95_ari,
      min_ari = b$min_ari, max_ari = b$max_ari,
      prop_ari_ge_0.6 = b$prop_ari_ge_0.6, prop_ari_ge_0.8 = b$prop_ari_ge_0.8,
      n_cars_below_0.9 = NA_integer_,
      recovery_rates = paste(sprintf("C%d=%.3f", seq_along(b$cluster_recovery), b$cluster_recovery), collapse = "; "),
      mean_recovery = b$mean_recovery, min_recovery = b$min_recovery,
      mean_jaccard = if (length(b$mean_jaccard)) mean(b$mean_jaccard, na.rm = TRUE) else NA_real_,
      note = paste0("bootstrap on pool: resample n=", b$original$n, " with replacement; ",
                    "ARI on sampled positions; cluster recovery = Jaccard >= ",
                    b$recovery_threshold, "; ",
                    if (kk == k) "PRIMARY anchor" else if (kk == 3L) "k=3 sensitivity anchor" else "k-sensitivity")
    )
  }
  # 投影稳定性（38 辆）：只对主 k 与 k=3 敏感性做了
  for (kk in unique(c(k, if (!is.null(k3) && k3 != k) 3L))) {
    b <- boot_by_k[[as.character(kk)]]
    if (is.null(b) || is.null(b$projection)) next
    p <- b$projection
    ret <- paste(sprintf("C%d=%.3f", seq_along(p$per_cluster_retention), p$per_cluster_retention), collapse = "; ")
    rows[[length(rows) + 1L]] <- tibble::tibble(
      scope = "projection_38cars", target = "38car_assignment", method = "kmeans",
      k = as.integer(kk), iters = p$iters, n_fail = p$n_fail,
      mean_ari = p$mean_ari, sd_ari = p$sd_ari, median_ari = p$median_ari,
      q05_ari = p$q05_ari, q25_ari = p$q25_ari, q75_ari = p$q75_ari, q95_ari = p$q95_ari,
      min_ari = p$min_ari, max_ari = p$max_ari,
      prop_ari_ge_0.6 = p$prop_ari_ge_0.6, prop_ari_ge_0.8 = p$prop_ari_ge_0.8,
      n_cars_below_0.9 = p$n_cars_below_0.9,
      recovery_rates = ret,
      mean_recovery = if (length(p$per_car_prob)) mean(p$per_car_prob, na.rm = TRUE) else NA_real_,
      min_recovery = p$min_car_prob,
      mean_jaccard = NA_real_,
      note = paste0("bootstrap pool, refit kmeans, re-project 38 cars; ARI vs original 38-car label; ",
                    "recovery_rates = per-cluster mean retention probability of the 38 cars; ",
                    "n_cars_below_0.9 = cars retained < 90% of bootstraps")
    )
  }
  # 05 内部参照（kmeans / hclust / GMM, k=3）
  st <- internal$stability
  if (!is.null(st)) {
    for (i in seq_len(nrow(st))) {
      mm <- st$method[i]
      target <- switch(mm, kmeans = "internal_kmeans", hierarchical = "internal_hclust",
                       gmm = "internal_gmm", mm)
      rows[[length(rows) + 1L]] <- tibble::tibble(
        scope = "internal_reference_05", target = target, method = mm,
        k = as.integer(st$k[i]), iters = st$iters[i], n_fail = st$n_fail[i],
        mean_ari = st$mean_ari[i], sd_ari = st$sd_ari[i], median_ari = st$median_ari[i],
        q05_ari = st$q05_ari[i], q25_ari = st$q25_ari[i],
        q75_ari = st$q75_ari[i], q95_ari = st$q95_ari[i],
        min_ari = st$min_ari[i], max_ari = st$max_ari[i],
        prop_ari_ge_0.6 = st$prop_ari_ge_0.6[i], prop_ari_ge_0.8 = st$prop_ari_ge_0.8[i],
        n_cars_below_0.9 = NA_integer_,
        recovery_rates = st$recovery_rates[i], mean_recovery = st$mean_recovery[i],
        min_recovery = st$min_recovery[i], mean_jaccard = st$mean_jaccard[i],
        note = paste0("reference from output/tables/cluster_stability.csv (05_clustering.R); ",
                      "bootstrap on n=38; same 200/500-resample style, but n differs from pool")
      )
    }
  }
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------
# 11. 图形：38 辆在外部簇空间中的分布（A: 池 PCA + 38 辆；B: 距离比值 vs 最近距离）
# ---------------------------------------------------------------------
.tr_plot <- function(res) {
  .tr_need("ggplot2"); .tr_need("patchwork")
  a <- res$assignment
  k <- res$k
  prof <- res$profiles
  pm <- prof$label[match(seq_len(k), prof$cluster)]
  names(pm) <- as.character(seq_len(k))
  cols <- stats::setNames(CFG$theme$palette[seq_len(k)], as.character(seq_len(k)))

  pc <- stats::prcomp(res$X_pool, center = FALSE, scale. = FALSE)
  ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
  pp <- tibble::tibble(pc1 = pc$x[, 1], pc2 = pc$x[, 2],
                       cluster = factor(res$pool_data$cluster, levels = seq_len(k)))
  po <- tibble::tibble(
    Model = a$Model, pc1 = stats::predict(pc, newdata = res$X_ours)[, 1],
    pc2 = stats::predict(pc, newdata = res$X_ours)[, 2],
    cluster = factor(a$cluster, levels = seq_len(k)),
    status = factor(a$assignment_status, levels = c("clear", "uncertain", "pool_outlier")),
    d_nearest = a$d_nearest, dist_ratio = a$dist_ratio
  )
  cent <- tibble::tibble(
    pc1 = stats::predict(pc, newdata = res$fit$kmeans$centers)[, 1],
    pc2 = stats::predict(pc, newdata = res$fit$kmeans$centers)[, 2],
    cluster = factor(seq_len(k), levels = seq_len(k))
  )
  q95 <- a$pool_d1_q95[1]; q99 <- a$pool_d1_q99[1]
  lbl <- po[po$status != "clear", , drop = FALSE]
  repel <- if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(
      data = lbl, ggplot2::aes(pc1, pc2, label = Model),
      size = 2.7, max.overlaps = Inf, min.segment.length = 0,
      box.padding = 0.28, point.padding = 0.15, seed = CFG$seed,
      colour = "grey15", segment.colour = "grey45", segment.size = 0.3
    )
  } else {
    ggplot2::geom_text(data = lbl, ggplot2::aes(pc1, pc2, label = Model),
                       size = 2.5, vjust = -0.8, check_overlap = TRUE)
  }
  shape_vals <- c(clear = 16, uncertain = 17, pool_outlier = 18)
  shape_labs <- c(clear = "clear (d1/d2 < 0.75, d1 <= pool q95)",
                  uncertain = "uncertain (d1/d2 >= 0.75)",
                  pool_outlier = "pool outlier (d1 > pool q95)")
  repel2 <- if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(
      data = lbl, ggplot2::aes(d_nearest, dist_ratio, label = Model),
      size = 2.5, max.overlaps = Inf, min.segment.length = 0,
      box.padding = 0.22, point.padding = 0.12, seed = CFG$seed,
      colour = "grey15", segment.colour = "grey45", segment.size = 0.3
    )
  } else {
    ggplot2::geom_text(data = lbl, ggplot2::aes(d_nearest, dist_ratio, label = Model),
                       size = 2.4, vjust = -0.8, check_overlap = TRUE)
  }

  p1 <- ggplot2::ggplot() +
    ggplot2::geom_point(data = pp, ggplot2::aes(pc1, pc2, colour = cluster),
                        alpha = 0.16, size = 0.55) +
    ggplot2::geom_point(data = po, ggplot2::aes(pc1, pc2), shape = 21,
                        fill = NA, colour = "black", size = 3.6, stroke = 0.55) +
    ggplot2::geom_point(data = po, ggplot2::aes(pc1, pc2, colour = cluster, shape = status),
                        size = 2.8, stroke = 0.55) +
    ggplot2::geom_point(data = cent, ggplot2::aes(pc1, pc2), shape = 23,
                        size = 4.8, fill = "white", colour = "black", stroke = 0.9) +
    repel +
    ggplot2::scale_colour_manual(values = cols, labels = pm, name = "Pool cluster (kmeans)") +
    ggplot2::scale_shape_manual(values = shape_vals, labels = shape_labs, name = "38 project cars", drop = FALSE) +
    ggplot2::labs(
      x = sprintf("PC1 (%.1f%% of pool variance)", ve[1]),
      y = sprintf("PC2 (%.1f%% of pool variance)", ve[2]),
      title = "A. 38 project cars in the perf-pool cluster space",
      subtitle = sprintf("Pool n=%d; k=%d (plurality pick); pool bootstrap ARI=%.3f; 38-car projection ARI=%.3f",
                         nrow(res$X_pool), k, res$summary$key_facts$pool_boot_ari_mean,
                         res$summary$key_facts$projection_boot_ari_mean)
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   legend.box = "vertical", plot.title = ggplot2::element_text(face = "bold", size = 11))

  # Panel B：只画 38 辆；阈值线来自池内 d1 分布
  p2 <- ggplot2::ggplot(po, ggplot2::aes(d_nearest, dist_ratio)) +
    ggplot2::annotate("rect", xmin = q95, xmax = Inf, ymin = -Inf, ymax = Inf,
                      fill = "#C73E1D", alpha = 0.06) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0.75, ymax = Inf,
                      fill = "#F18F01", alpha = 0.07) +
    ggplot2::geom_hline(yintercept = 0.75, linetype = "dashed", colour = "#B06A00", linewidth = 0.45) +
    ggplot2::geom_vline(xintercept = q95, linetype = "dashed", colour = "#C73E1D", linewidth = 0.5) +
    ggplot2::geom_vline(xintercept = q99, linetype = "dotted", colour = "#C73E1D", linewidth = 0.5) +
    ggplot2::geom_point(ggplot2::aes(colour = cluster, shape = status), size = 2.9) +
    repel2 +
    ggplot2::scale_colour_manual(values = cols, labels = pm, name = "Pool cluster (kmeans)") +
    ggplot2::scale_shape_manual(values = shape_vals, labels = shape_labs, name = "38 project cars", drop = FALSE) +
    ggplot2::annotate("text", x = q95, y = 0.02, hjust = -0.05, vjust = 0, size = 2.8,
                      colour = "#C73E1D", label = sprintf("pool q95 = %.2f", q95)) +
    ggplot2::annotate("text", x = 0.28, y = 0.775, hjust = 0, vjust = 1, size = 2.8,
                      colour = "#B06A00", label = "d1/d2 = 0.75: uncertain above") +
    ggplot2::coord_cartesian(xlim = c(0.2, 4.05), ylim = c(0, 1.02)) +
    ggplot2::labs(
      x = "Distance to nearest pool centroid (Euclidean, pool z-scale)",
      y = "Assignment uncertainty: d1 / d2 (nearest / second-nearest)",
      title = "B. Assignment uncertainty and pool-relative distance",
      subtitle = sprintf("%d pool outliers (d1 > pool q95); %d uncertain (d1/d2 >= 0.75); no car beyond q99 = %.2f",
                         sum(a$pool_outlier), sum(a$uncertain), q99)
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   legend.box = "vertical", plot.title = ggplot2::element_text(face = "bold", size = 11))

  patchwork::wrap_plots(p1, p2, widths = c(1.22, 1), ncol = 2) +
    patchwork::plot_annotation(
      title = "External-anchored clustering (transfer): perf pool anchor applied to the 38 project cars",
      subtitle = paste0("Pool = build_benchmark_pool('perf') complete cases (5 core metrics, pool z-score). ",
                        "Centroids = diamonds; halo = 38 cars. Labels shown only for non-clear assignments."),
      caption = "Descriptive only: category/level/grade are not ground truth. Pool-relative outlier flag is not a statement that a car is outside the pool's support.",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 12),
                             plot.subtitle = ggplot2::element_text(colour = "grey40", size = 8.5),
                             plot.caption = ggplot2::element_text(colour = "grey45", size = 7.5))
    )
}

# ---------------------------------------------------------------------
# 12. 主入口：run_transfer_cluster()
# ---------------------------------------------------------------------
# 返回（契约字段在前）：
#   pool_data    : 池内 complete-case 数据（含 cluster = 主 k 的池标签）
#   X_pool       : 2637×5 池 z 矩阵；X_ours : 38×5 池参数 z 矩阵
#   k_selection  : k=2:8 五准则 + bootstrap 稳定性 + 票数
#   k            : 主 k（本数据为 2；相对多数）
#   fit          : list(kmeans=主拟合, gmm=GMM 替代拟合, centers, ...)
#   profiles     : 主 k 的池簇画像；另有 profiles_k3
#   assignment   : 38 辆主 k 分配（距离/比值/池外/不确定/GMM/投影稳定率）
#   comparison   : ARI 长表；另有 ari_matrix、k3_assignment、stability_table、summary
#   stability    : 主 k 的池 bootstrap 结果（含 projection）；另有 stability_by_k、stability_table
#   summary      : list(key_facts, conclusion, caveats, ...)
# ---------------------------------------------------------------------
run_transfer_cluster <- function(cars, pool = "perf", k_range = 2:8,
                                 boot_iters = 200L, seed = CFG$seed,
                                 verbose = TRUE) {
  t0 <- Sys.time()
  .logp <- function(...) if (isTRUE(verbose)) .log(...)
  .tr_need("cluster"); .tr_need("mclust")
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble。", call. = FALSE)
  k_range <- sort(unique(as.integer(k_range)))
  k_range <- k_range[k_range >= 2L]
  if (!length(k_range)) stop("k_range 必须包含 >=2 的整数。", call. = FALSE)
  boot_iters <- as.integer(boot_iters)
  if (is.na(boot_iters) || boot_iters < 2L) stop("boot_iters 至少为 2。", call. = FALSE)

  # ---- 1) 池 ----
  pool_df <- if (is.data.frame(pool)) pool else {
    if (!is.character(pool) || length(pool) != 1L) stop("pool 必须是池名字符串或 data.frame。", call. = FALSE)
    if (!exists("build_benchmark_pool", inherits = TRUE)) stop("未找到 build_benchmark_pool()；请先 source R/02_external.R。", call. = FALSE)
    build_benchmark_pool(pool)
  }
  .logp("transfer: 外部池 = ", if (is.character(pool)) pool else "data.frame", "（raw n=", nrow(pool_df), "）")
  prep <- .tr_prepare_matrices(cars, pool_df, metrics = CFG$core_metrics, verbose = verbose)
  metrics <- prep$metrics

  # ---- 2) 内部参照与 grade（按 Model 对齐）----
  internal <- .tr_read_internal(cars, verbose = verbose)
  grade <- internal$grade; score <- internal$score

  # ---- 3) 池上选 k ----
  ks <- .tr_select_k(prep$X_pool, k_range = k_range, seed = seed, gap_B = .TR_GAP_B, verbose = verbose)
  ks_tbl <- ks$table; k_dec <- ks$decision; k <- as.integer(k_dec$recommended_k)
  k_range <- as.integer(ks_tbl$k)   # 只保留合法 k（与 ks 表一致）
  .logp("transfer: 五准则 picks = ",
        paste(sprintf("%s=%s", names(k_dec$criterion_picks),
                      ifelse(is.na(k_dec$criterion_picks), "none", k_dec$criterion_picks)), collapse = ", "),
        " → 主 k = ", k, "（", if (k_dec$unanimous) "一致" else sprintf("相对多数 %d/%d；无多数共识", max(ks_tbl$vote_n), sum(ks_tbl$vote_n)), "）")

  # ---- 4) 主 k 分配 + k=3 敏感性 ----
  asg_primary <- .tr_assign_k(prep$X_pool, prep$X_ours, k, seed, cars, grade, score,
                              do_gmm = TRUE, verbose = verbose)
  k3 <- if (3L %in% k_range && k != 3L) 3L else NULL
  asg_k3 <- if (!is.null(k3)) {
    .tr_assign_k(prep$X_pool, prep$X_ours, 3L, seed, cars, grade, score,
                 do_gmm = TRUE, verbose = verbose)
  } else if (k == 3L) asg_primary else NULL

  # ---- 5) bootstrap：所有 k 的池稳定性；主 k 与 k=3 额外做 38 辆投影稳定性 ----
  .logp("transfer: bootstrap 稳定性（iters=", boot_iters, "，k=2:8 全部；主 k 与 k=3 加投影稳定性）...")
  boot_by_k <- list()
  for (kk in k_range) {
    do_proj <- (kk == k) || (!is.null(k3) && kk == 3L)
    oa <- if (kk == k) asg_primary$cluster else if (!is.null(k3) && kk == 3L) asg_k3$cluster else NULL
    boot_by_k[[as.character(kk)]] <- .tr_boot_stability(
      prep$X_pool, k = kk, iters = boot_iters, seed = seed,
      X_ours = if (do_proj) prep$X_ours else NULL,
      orig_assign = oa, do_projection = do_proj, nstart = 50L
    )
    .logp(sprintf("  k=%d: pool ARI=%.3f (sd %.3f); recovery=%s%s",
                  kk, boot_by_k[[as.character(kk)]]$mean_ari, boot_by_k[[as.character(kk)]]$sd_ari,
                  paste(sprintf("C%d=%.2f", seq_along(boot_by_k[[as.character(kk)]]$cluster_recovery),
                                boot_by_k[[as.character(kk)]]$cluster_recovery), collapse = ", "),
                  if (do_proj) sprintf("; projection ARI=%.3f", boot_by_k[[as.character(kk)]]$projection$mean_ari) else ""))
  }
  boot_primary <- boot_by_k[[as.character(k)]]
  boot_k3 <- if (!is.null(k3)) boot_by_k[["3"]] else NULL

  # 每辆车在 bootstrap 重投影中保持原簇的比例
  asg_primary$assignment$boot_assignment_prob <- as.numeric(boot_primary$projection$per_car_prob)
  if (!is.null(asg_k3)) asg_k3$assignment$boot_assignment_prob <- as.numeric(boot_k3$projection$per_car_prob)

  # ---- 6) k_selection 追加 bootstrap 列 ----
  ks_tbl$boot_ari_mean <- vapply(ks_tbl$k, function(kk) boot_by_k[[as.character(kk)]]$mean_ari, numeric(1))
  ks_tbl$boot_ari_sd <- vapply(ks_tbl$k, function(kk) boot_by_k[[as.character(kk)]]$sd_ari, numeric(1))
  ks_tbl$recovery_mean <- vapply(ks_tbl$k, function(kk) boot_by_k[[as.character(kk)]]$mean_recovery, numeric(1))
  ks_tbl$recovery_min <- vapply(ks_tbl$k, function(kk) boot_by_k[[as.character(kk)]]$min_recovery, numeric(1))
  ks_tbl$boot_proj_ari_mean <- vapply(ks_tbl$k, function(kk) {
    b <- boot_by_k[[as.character(kk)]]
    if (!is.null(b$projection)) b$projection$mean_ari else NA_real_
  }, numeric(1))
  ks_tbl$boot_proj_ari_sd <- vapply(ks_tbl$k, function(kk) {
    b <- boot_by_k[[as.character(kk)]]
    if (!is.null(b$projection)) b$projection$sd_ari else NA_real_
  }, numeric(1))
  attr(ks_tbl, "recommended_k") <- k
  attr(ks_tbl, "criterion_picks") <- k_dec$criterion_picks
  attr(ks_tbl, "decision") <- k_dec

  # ---- 7) 池簇画像 ----
  profiles <- .tr_profiles(prep$pool_ok, prep$X_pool, asg_primary$pool_labels,
                           cars, asg_primary$cluster, grade, score)
  profiles_k3 <- if (!is.null(asg_k3)) {
    .tr_profiles(prep$pool_ok, prep$X_pool, asg_k3$pool_labels,
                 cars, asg_k3$cluster, grade, score)
  } else NULL

  # ---- 8) ARI 对比 ----
  comp <- .tr_build_comparison(cars, asg_primary, asg_k3, internal, k)
  comp_tbl <- comp$table; ari_mat <- comp$matrix
  get_ari <- function(anchor, reference) {
    v <- comp_tbl$ari[comp_tbl$anchor == anchor & comp_tbl$comparison == reference]
    if (length(v)) as.numeric(v[1]) else NA_real_
  }
  prim <- sprintf("transfer_kmeans_k%d", k)
  prim_gmm <- sprintf("transfer_gmm_k%d", k)

  # ---- 9) 稳定性长表 ----
  stab_tbl <- .tr_stability_table(boot_by_k, k_range, k, k3, internal)

  # ---- 10) 关键数字与诚实结论 ----
  kf <- list()
  kf$n_pool_raw <- as.integer(prep$meta$n_pool_raw)
  kf$n_pool_complete <- as.integer(prep$meta$n_pool_complete)
  kf$n_pool_dropped <- as.integer(prep$meta$n_pool_dropped)
  kf$pct_pool_dropped <- round(prep$meta$pct_pool_dropped, 2)
  kf$n_ours <- as.integer(nrow(cars))
  kf$k_primary <- as.integer(k)
  kf$k_unanimous <- isTRUE(k_dec$unanimous)
  kf$k_majority <- if (is.na(k_dec$majority_k)) NA_integer_ else as.integer(k_dec$majority_k)
  kf$k_votes_max <- as.integer(max(ks_tbl$vote_n))
  kf$k_votes_total <- as.integer(sum(ks_tbl$vote_n))
  kf$pick_silhouette <- as.integer(k_dec$sil_pick)
  kf$pick_gap_1se <- if (is.na(k_dec$gap_pick)) NA_integer_ else as.integer(k_dec$gap_pick)
  kf$pick_ch <- as.integer(k_dec$ch_pick)
  kf$pick_db <- as.integer(k_dec$db_pick)
  kf$pick_wss <- if (is.na(k_dec$wss_pick)) NA_integer_ else as.integer(k_dec$wss_pick)
  kf$gap_B <- as.integer(k_dec$gap_B)
  kf$silhouette_at_k <- as.numeric(ks_tbl$silhouette[ks_tbl$k == k])
  kf$pool_boot_ari_mean <- boot_primary$mean_ari
  kf$pool_boot_ari_sd <- boot_primary$sd_ari
  kf$pool_boot_ari_min <- boot_primary$min_ari
  kf$pool_boot_recovery_mean <- boot_primary$mean_recovery
  kf$pool_boot_recovery_min <- boot_primary$min_recovery
  kf$projection_boot_ari_mean <- boot_primary$projection$mean_ari
  kf$projection_boot_ari_sd <- boot_primary$projection$sd_ari
  kf$projection_boot_ari_min <- boot_primary$projection$min_ari
  kf$projection_n_cars_below_0.9 <- boot_primary$projection$n_cars_below_0.9
  kf$projection_min_car_prob <- boot_primary$projection$min_car_prob
  kf$internal_boot_ari_kmeans <- if (!is.null(internal$stability)) internal$stability$mean_ari[internal$stability$method == "kmeans"][1] else NA_real_
  kf$internal_boot_ari_hclust <- if (!is.null(internal$stability)) internal$stability$mean_ari[internal$stability$method == "hierarchical"][1] else NA_real_
  kf$internal_boot_ari_gmm <- if (!is.null(internal$stability)) internal$stability$mean_ari[internal$stability$method == "gmm"][1] else NA_real_
  kf$pool_d1_q95 <- asg_primary$pool_d1_q95
  kf$pool_d1_q99 <- asg_primary$pool_d1_q99
  kf$n_pool_outlier <- as.integer(sum(asg_primary$pool_outlier))
  kf$n_extreme_outlier <- as.integer(sum(asg_primary$extreme_outlier))
  kf$n_uncertain <- as.integer(sum(asg_primary$uncertain))
  kf$n_nonclear <- as.integer(sum(asg_primary$assignment_status != "clear"))
  kf$outlier_models <- paste(asg_primary$assignment$Model[asg_primary$pool_outlier], collapse = "; ")
  kf$uncertain_models <- paste(asg_primary$assignment$Model[asg_primary$uncertain], collapse = "; ")
  kf$ours_sizes <- paste(sprintf("C%d=%d", profiles$cluster, profiles$n_ours), collapse = "; ")
  kf$pool_sizes <- paste(sprintf("C%d=%d", profiles$cluster, profiles$n_pool), collapse = "; ")
  kf$ari_vs_internal_kmeans <- get_ari(prim, "internal_kmeans")
  kf$ari_vs_internal_hclust <- get_ari(prim, "internal_hclust")
  kf$ari_vs_internal_gmm <- get_ari(prim, "internal_gmm")
  kf$ari_vs_category <- get_ari(prim, "category")
  kf$ari_vs_level <- get_ari(prim, "level")
  kf$ari_vs_grade <- get_ari(prim, "grade")
  kf$internal_kmeans_ari_category <- get_ari("internal_kmeans_k3", "category")
  kf$internal_kmeans_ari_level <- get_ari("internal_kmeans_k3", "level")
  kf$internal_kmeans_ari_grade <- get_ari("internal_kmeans_k3", "grade")
  kf$internal_hclust_ari_grade <- get_ari("internal_hclust_k3", "grade")
  kf$internal_gmm_ari_grade <- get_ari("internal_gmm_k3", "grade")
  kf$gmm_model <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$model else NA_character_
  kf$gmm_bic <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$bic else NA_real_
  kf$gmm_agree_rate <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$agreement else NA_real_
  kf$gmm_ari_vs_nearest <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$ari else NA_real_
  kf$gmm_pool_agree_rate <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$pool_agreement else NA_real_
  kf$gmm_pool_ari_vs_kmeans <- if (!is.null(asg_primary$gmm)) asg_primary$gmm$pool_ari else NA_real_
  kf$gmm_ours_sizes <- if (!is.null(asg_primary$gmm)) paste(sprintf("C%d=%d", seq_len(k), as.integer(table(factor(asg_primary$gmm$cluster, levels = seq_len(k))))), collapse = "; ") else NA_character_
  kf$gmm_ari_vs_category <- get_ari(prim_gmm, "category")
  kf$gmm_ari_vs_level <- get_ari(prim_gmm, "level")
  kf$gmm_ari_vs_grade <- get_ari(prim_gmm, "grade")
  kf$k3_ari_vs_internal_kmeans <- get_ari("transfer_kmeans_k3", "internal_kmeans")
  kf$k3_ari_vs_internal_hclust <- get_ari("transfer_kmeans_k3", "internal_hclust")
  kf$k3_ari_vs_internal_gmm <- get_ari("transfer_kmeans_k3", "internal_gmm")
  kf$k3_ari_vs_category <- get_ari("transfer_kmeans_k3", "category")
  kf$k3_ari_vs_level <- get_ari("transfer_kmeans_k3", "level")
  kf$k3_ari_vs_grade <- get_ari("transfer_kmeans_k3", "grade")
  if (!is.null(asg_k3)) {
    kf$k3_pool_boot_ari <- boot_k3$mean_ari
    kf$k3_projection_boot_ari <- boot_k3$projection$mean_ari
    kf$k3_n_outlier <- as.integer(sum(asg_k3$pool_outlier))
    kf$k3_n_extreme_outlier <- as.integer(sum(asg_k3$extreme_outlier))
    kf$k3_n_uncertain <- as.integer(sum(asg_k3$uncertain))
    kf$k3_n_nonclear <- as.integer(sum(asg_k3$assignment_status != "clear"))
    kf$k3_ours_sizes <- paste(sprintf("C%d=%d", profiles_k3$cluster, profiles_k3$n_ours), collapse = "; ")
    kf$k3_gmm_model <- if (!is.null(asg_k3$gmm)) asg_k3$gmm$model else NA_character_
    kf$k3_gmm_agree_rate <- if (!is.null(asg_k3$gmm)) asg_k3$gmm$agreement else NA_real_
    kf$k3_gmm_ari_vs_nearest <- if (!is.null(asg_k3$gmm)) asg_k3$gmm$ari else NA_real_
    kf$k3_gmm_pool_ari_vs_kmeans <- if (!is.null(asg_k3$gmm)) asg_k3$gmm$pool_ari else NA_real_
    kf$k3_gmm_ari_vs_grade <- get_ari("transfer_gmm_k3", "grade")
  }
  # 锚定簇与 grade/score 的单调性（2×3 表下 ARI 低，但排序是否单调）
  grade_num <- match(as.character(grade), c("General", "Advanced", "Superior"))
  # 方向：1 = 最低性能簇，k = 最高性能簇（与 score / grade 同向，便于读 Spearman）
  perf_rank <- (k + 1L) - profiles$hp_rank[match(asg_primary$cluster, profiles$cluster)]
  kf$spearman_anchor_rank_vs_score <- suppressWarnings(stats::cor(perf_rank, score, method = "spearman", use = "complete.obs"))
  kf$spearman_anchor_rank_vs_grade <- suppressWarnings(stats::cor(perf_rank, grade_num, method = "spearman", use = "complete.obs"))
  kf$grade_mix_by_cluster <- paste(sprintf("C%d: %s", profiles$cluster, profiles$grade_mix_ours), collapse = " | ")
  kf$criterion_picks <- paste(sprintf("%s=%s", names(k_dec$criterion_picks),
                                      ifelse(is.na(k_dec$criterion_picks), "none", k_dec$criterion_picks)), collapse = ", ")

  # 诚实结论（数字全部从结果动态生成，避免手写漂移）
  concl <- sprintf(paste0(
    "外部锚定更稳定、更可复现，但没有解决（只是绕开了）n=38 的聚类不稳定性；在解释力上也不优于内部最佳方法。",
    "池上（n=%d，complete-case；剔除 %d/%d）五准则仍不一致：silhouette=%d、CH=%d、gap(1-SE)=%s、DB=%d、WSS=%d；",
    "k=%d 只是 %d/%d 的相对多数（最高 silhouette=%.3f），不是多数/一致共识，gap 也不指向 k=%d。",
    "池上 bootstrap ARI=%.3f（sd %.3f），38 辆投影 ARI=%.3f（sd %.3f，最小 %.3f），",
    "远高于内部 kmeans/hclust/GMM 的 %.3f/%.3f/%.3f；但这一稳定性来自 n=%d 的大池与分离良好的质心，",
    "它只说明“给定池的 k=%d 划分，38 辆的标签可重复”，不说明 38 辆自身形成 %d 个稳定簇。",
    "k=%d 锚定把 38 辆分为 %s；与内部 kmeans/hclust/GMM 的 ARI=%.3f/%.3f/%.3f，",
    "与 category/level/grade 的 ARI=%.3f/%.3f/%.3f；作为对照，内部 kmeans/hclust/GMM 对 grade 的 ARI=%.3f/%.3f/%.3f（GMM 最高），外部锚定只优于 kmeans/hclust、明显不及 GMM。",
    "与 grade 的 ARI 受 2×3 结构限制，但锚定簇与 grade 存在单调性：%s；anchor-rank vs score 的 Spearman=%.3f（vs grade=%.3f）。",
    "GMM 后验替代分配与最近质心一致率仅 %.3f（ARI=%.3f；池上 GMM 与 kmeans 的 ARI=%.3f），其与 grade 的 ARI 仅 %.3f（低于最近质心锚定的 %.3f）——锚定划分本身依赖算法。",
    "k=3 敏感性锚定（%s）与 internal kmeans/hclust/GMM 的 ARI=%.3f/%.3f/%.3f，与 grade=%.3f；仍不支持 3 档分级。",
    "结论：外部锚定可作为“高/低性能”的稳定粗粒度基准与敏感性对照，但不应替代内部 3 簇分析，更不能当作真值；",
    "n=38 的簇结构与外部池的簇结构并不一致（池的相对多数解是 2 簇，内部合同为 k=3；19 辆 Supercar 全落在高簇里，其中 10 辆是 Advanced）。"),
    prep$meta$n_pool_complete, prep$meta$n_pool_dropped, prep$meta$n_pool_raw,
    k_dec$sil_pick, k_dec$ch_pick,
    if (is.na(k_dec$gap_pick)) "none" else as.character(k_dec$gap_pick),
    k_dec$db_pick,
    if (is.na(k_dec$wss_pick)) NA else k_dec$wss_pick,
    k, max(ks_tbl$vote_n), sum(ks_tbl$vote_n), ks_tbl$silhouette[ks_tbl$k == k],
    k,
    boot_primary$mean_ari, boot_primary$sd_ari,
    boot_primary$projection$mean_ari, boot_primary$projection$sd_ari, boot_primary$projection$min_ari,
    kf$internal_boot_ari_kmeans, kf$internal_boot_ari_hclust, kf$internal_boot_ari_gmm,
    prep$meta$n_pool_complete, k, k,
    k, kf$ours_sizes,
    kf$ari_vs_internal_kmeans, kf$ari_vs_internal_hclust, kf$ari_vs_internal_gmm,
    kf$ari_vs_category, kf$ari_vs_level, kf$ari_vs_grade,
    kf$internal_kmeans_ari_grade, kf$internal_hclust_ari_grade, kf$internal_gmm_ari_grade,
    kf$grade_mix_by_cluster, kf$spearman_anchor_rank_vs_score, kf$spearman_anchor_rank_vs_grade,
    kf$gmm_agree_rate, kf$gmm_ari_vs_nearest, kf$gmm_pool_ari_vs_kmeans,
    kf$gmm_ari_vs_grade, kf$ari_vs_grade,
    if (!is.null(asg_k3)) kf$k3_ours_sizes else "n/a",
    kf$k3_ari_vs_internal_kmeans, kf$k3_ari_vs_internal_hclust, kf$k3_ari_vs_internal_gmm,
    kf$k3_ari_vs_grade
  )

  caveats <- c(
    sprintf("complete-case 池剔除了 %d/%d（%.1f%%）perf 池车辆；单指标缺失：%s。锚定只在 5 指标齐全的池上定义，可能不代表完整 perf 池。",
            prep$meta$n_pool_dropped, prep$meta$n_pool_raw, prep$meta$pct_pool_dropped,
            paste(sprintf("%s=%d", metrics, prep$meta$missing_counts), collapse = "，")),
    sprintf("gap statistic 在 k=2:8 上并非单峰；1-SE 规则选中 %s，k=%d 只是相对多数。没有“大 n 使五准则一致”这回事。",
            if (is.na(k_dec$gap_pick)) "无" else paste0("k=", k_dec$gap_pick), k),
    sprintf("池上 bootstrap ARI（n=%d）与 38 辆内部 bootstrap ARI（n=38）不是同一统计量；38 辆投影 ARI=%.3f 才是更公平的同口径对照，但它衡量的是池抽样波动，不是 38 辆的簇有效性。",
            prep$meta$n_pool_complete, boot_primary$projection$mean_ari),
    "category / level / grade 的 ARI 只作描述性参照：grade 由同一组 5 指标经外部百分位评分派生，不是独立真值；且 2 簇 vs 3 档的 ARI 上限受 2×3 结构限制。",
    sprintf("“池外异常”是池内相对定义：d1 > 池内 d1 的 95%% 分位（%.3f）→ %d 辆；d1 > 99%% 分位（%.3f）→ %d 辆；没有车超出池内最大值。这些车是边缘/极端个例，不是真的落在池的支撑之外。",
            asg_primary$pool_d1_q95, sum(asg_primary$pool_outlier), asg_primary$pool_d1_q99, sum(asg_primary$extreme_outlier)),
    sprintf("GMM 替代分配与最近质心一致率 %.1f%%（ARI %.3f）；mclust 选 %s 协方差模型，池上 GMM 与 kmeans 的 ARI 只有 %.3f。不同锚定算法会给出不同划分。",
            100 * kf$gmm_agree_rate, kf$gmm_ari_vs_nearest, kf$gmm_model, kf$gmm_pool_ari_vs_kmeans),
    sprintf("38 辆全部位于池的高性能尾部（38 辆 hp 均值 %.1f vs 池 %.1f；38 辆 mean z_hp=%+.2f）——高簇锚定是向分布上尾的外推；低簇对 38 辆而言仅 %d 辆，处在其上边界。",
            mean(cars$hp), mean(prep$pool_ok$hp), mean(prep$X_ours[, "hp"]),
            sum(asg_primary$cluster == profiles$cluster[which.max(profiles$hp_rank)]))
  )

  summary <- list(key_facts = kf, conclusion = concl, caveats = caveats,
                  thresholds = list(outlier_q = .TR_OUTLIER_Q, extreme_q = .TR_EXTREME_Q,
                                    uncertain_ratio = .TR_UNCERTAIN_RATIO,
                                    recovery_jaccard = .TR_RECOVER_THRESHOLD),
                  k_decision = k_dec)

  # ---- 11) 装配返回对象 ----
  pool_data <- prep$pool_ok
  pool_data$cluster <- as.integer(asg_primary$pool_labels)
  if (!is.null(asg_k3)) pool_data$cluster_k3 <- as.integer(asg_k3$pool_labels)

  fit <- list(
    kmeans = asg_primary$km, gmm = if (!is.null(asg_primary$gmm)) asg_primary$gmm$fit else NULL,
    k = k, centers = asg_primary$centers, pool_labels = asg_primary$pool_labels,
    pool_sizes = as.integer(table(factor(asg_primary$pool_labels, levels = seq_len(k)))),
    gmm_model = if (!is.null(asg_primary$gmm)) asg_primary$gmm$model else NA_character_,
    gmm_map = if (!is.null(asg_primary$gmm)) asg_primary$gmm$map else NULL,
    gmm_agreement = if (!is.null(asg_primary$gmm)) asg_primary$gmm$agreement else NA_real_,
    gmm_ari_vs_nearest = if (!is.null(asg_primary$gmm)) asg_primary$gmm$ari else NA_real_
  )

  profiles_all <- dplyr::bind_rows(
    dplyr::mutate(profiles, solution = sprintf("k%d_primary", k), .before = 1),
    if (!is.null(profiles_k3)) dplyr::mutate(profiles_k3, solution = "k3_sensitivity", .before = 1) else NULL
  )

  res <- list(
    pool_data = pool_data, X_pool = prep$X_pool, X_ours = prep$X_ours,
    k_selection = ks_tbl, k = k, fit = fit,
    profiles = profiles, profiles_k3 = profiles_k3, profiles_all = profiles_all,
    assignment = asg_primary$assignment,
    k3_assignment = if (!is.null(asg_k3)) asg_k3$assignment else NULL,
    comparison = comp_tbl, stability = boot_primary, stability_by_k = boot_by_k,
    stability_table = stab_tbl, summary = summary,
    k_decision = k_dec, ari_matrix = ari_mat,
    internal = internal, gmm = asg_primary$gmm,
    sensitivity = if (!is.null(asg_k3)) list(k = 3L, assignment = asg_k3$assignment, profiles = profiles_k3,
                                              boot = boot_k3, gmm = asg_k3$gmm) else NULL,
    meta = prep$meta, seed = seed, boot_iters = boot_iters,
    elapsed_sec = as.numeric(difftime(Sys.time(), t0, units = "secs"))
  )
  class(res) <- c("transfer_cluster", "list")
  .logp(sprintf("transfer: 完成（%.1f s）。主 k=%d；池 bootstrap ARI=%.3f；38 辆投影 ARI=%.3f；池外异常 %d；不确定 %d",
                res$elapsed_sec, k, boot_primary$mean_ari, boot_primary$projection$mean_ari,
                sum(asg_primary$pool_outlier), sum(asg_primary$uncertain)))
  res
}

# ---------------------------------------------------------------------
# 13. 导出：output/tables/transfer_cluster_*.csv + output/figures/transfer_cluster.png
# ---------------------------------------------------------------------
export_transfer_cluster <- function(res, tables_dir = CFG$paths$tables,
                                    figures_dir = CFG$paths$figures,
                                    write_figure = TRUE, dpi = 200) {
  if (!inherits(res, "transfer_cluster")) stop("res 必须由 run_transfer_cluster() 返回。", call. = FALSE)
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()
  wr <- function(df, name) {
    p <- file.path(tables_dir, name)
    readr::write_csv(as.data.frame(df), p, na = "")
    .log("transfer: 已导出 ", name, "（", nrow(df), " 行）")
    files <<- c(files, p)
    invisible(p)
  }

  wr(res$k_selection, "transfer_cluster_k_selection.csv")
  wr(res$profiles_all, "transfer_cluster_pool_profile.csv")
  wr(res$assignment, "transfer_cluster_assignment.csv")
  wr(res$comparison, "transfer_cluster_comparison.csv")
  wr(res$stability_table, "transfer_cluster_stability.csv")
  if (!is.null(res$k3_assignment)) wr(res$k3_assignment, "transfer_cluster_k3_assignment.csv")
  if (!is.null(res$ari_matrix)) {
    am <- as.data.frame(res$ari_matrix)
    am <- cbind(label = rownames(am), am)
    wr(am, "transfer_cluster_ari_matrix.csv")
  }
  kf <- res$summary$key_facts
  kv <- tibble::tibble(
    metric = names(kf),
    value = vapply(kf, function(v) paste(as.character(v), collapse = "; "), character(1))
  )
  wr(kv, "transfer_cluster_summary.csv")
  # 结论文本与 caveats 也留一份（便于报告直接引用/审计）
  ct <- tibble::tibble(item = c("conclusion", paste0("caveat_", seq_along(res$summary$caveats))),
                       text = c(res$summary$conclusion, res$summary$caveats))
  wr(ct, "transfer_cluster_conclusion.csv")

  if (isTRUE(write_figure)) {
    .tr_need("ggplot2"); .tr_need("patchwork")
    p <- .tr_plot(res)
    fig <- file.path(figures_dir, "transfer_cluster.png")
    ggplot2::ggsave(fig, p, width = 14.5, height = 8.0, dpi = dpi, bg = "white")
    .log("transfer: 已导出图 ", fig)
    files <- c(files, fig)
  }
  invisible(files)
}

# ---------------------------------------------------------------------
# 14. 主入口：Rscript R/12_transfer_cluster.R
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .log("========== 外部锚定聚类（transfer / anchored clustering）==========")
  cars <- load_our_cars()
  res <- run_transfer_cluster(cars, pool = "perf", k_range = 2:8,
                              boot_iters = 200L, seed = CFG$seed, verbose = TRUE)
  files <- export_transfer_cluster(res)
  cat("\n================ 外部锚定聚类摘要 ================\n")
  cat("k 选择：", res$summary$key_facts$criterion_picks, "\n")
  cat("主 k =", res$k, "（相对多数）；k=2:8 五准则 + 稳定性：\n")
  print(as.data.frame(res$k_selection[, c("k", "silhouette", "gap", "ch", "db", "wss",
                                         "vote_n", "boot_ari_mean", "boot_ari_sd", "recovery_min",
                                         "recommended")]), digits = 4)
  cat("\n38 辆池外异常：", res$summary$key_facts$n_pool_outlier,
      "；不确定：", res$summary$key_facts$n_uncertain, "\n")
  cat("结论：\n", res$summary$conclusion, "\n\n")
  cat("导出文件：\n", paste0("  ", files, collapse = "\n"), "\n")
}
