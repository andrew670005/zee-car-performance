# =====================================================================
# 14_legacy_compare.R — 旧版 PC1 排名复现、诊断与新旧对照
# ---------------------------------------------------------------------
# 目标：
#   1. 精确复现旧报告 `ZEE Studies 2026.Rmd` 第 213–296 行的 PCA/PC1
#      排名（旧报告 Top 10 的 10 个 PC1 值直接写入常量，逐条核对误差）；
#   2. 同时给出「旧 34 行口径（bkmr 完整 20 辆）」与「全部 38 行口径
#      （bkmr 完整 23 辆）」两套复现，说明 3 辆新增且 bkmr 完整的车带来的差异；
#   3. 用数据诊断旧 PC1：解释方差、载荷方向、KMO/Bartlett、隐含权重、
#      与尺寸代理变量的相关，以及 PC1 实际在奖励什么；
#   4. 新旧排名逐辆对照（23 辆 + 20 辆）、Spearman/Kendall、名次变化拆解；
#   5. 复现旧 KMeans(k=3, nstart=25, set.seed(123)) 并核对 6/10/4、
#      between_SS/total_SS=55.4%、ARI≈0.23，再与新方法聚类对照。
#
# 旧报告事实（来自 `ZEE-Studies-2026.html` 的控制台输出，非本模块生成）：
#   * Top 10 PC1 值：见 .LC_TARGET_TOP10；
#   * PCA 用 20 辆（旧 34 行 × bkmr 非缺失），KMO overall=0.61，
#     Bartlett chisq=74.17805, df=15, p=7.966855e-10；
#   * KMeans sizes=6/10/4，withinss=14.09401/22.90792/13.89555，
#     between_SS/total_SS=55.4%，ARI vs category=0.2297297；
#   * 旧 Rmd 直接取 FactoMineR::PCA 的 Dim.1，未做符号检查。
#
# 关键实现约定：
#   * 只用 score_tbl 的 `pct_*` 列（按 Model 对齐），**不碰**
#     attr(score_tbl, "percentile_matrix")，避免其“cars 行序”与
#     score_tbl“rank 行序”错位；
#   * 旧 PCA 的符号约定：以 hp/torque/maxsp/spup_score 四项载荷均值为正
#     （即旧报告“HP 指向右侧”的假设）。若为负则显式翻转并记录；
#     旧报告是否“恰好符号正确”由 sign_flip 与复现误差共同说明；
#   * 旧 PC1 的逐车贡献用“PC1 对样本 z 分数的线性系数 b”精确拆解：
#     PC1_i = sum_j b_j * z_ij；b = lm.fit(scale(x), PC1)$coef，
#     残差 ~1e-15。b 与 var$coord 载荷同时报告，互为校验；
#   * 新 score 的隐含权重由 `score ~ 0 + pct_hp + ... + pct_weight`
#     线性还原（lm.fit），残差 ~1e-14；不读取任何未持久化的属性；
#   * 读写全程 UTF-8 无 BOM（readr::write_csv）。
#
# 返回（严格六个顶层元素）：
#   run_legacy_compare(cars, score_tbl = NULL, verbose = TRUE) -> list(
#     reproduction = tibble,   # 两套口径逐条 vs 旧报告 Top10（含误差）
#     rank_compare = tibble,   # 两套口径新旧排名/名次差（stacked）
#     diagnosis    = tibble,   # 旧 PC1 载荷/方差/KMO/Bartlett/隐含权重长表
#     dropped      = tibble,   # bkmr 缺失、旧法看不到的 15 辆在新方法中的排名
#     kmeans_legacy= list(summary, members, centers),  # 旧 KMeans 复现与对照
#     summary      = list(pca_summary, weights, contributions, movers,
#                         new_ranking, checks, key_values, new_weights,
#                         new_weights_fit, counts, score_source, elapsed_sec)
#   )
#
# 导出：
#   export_legacy_compare(res, tables_dir = CFG$paths$tables,
#                         figures_dir = CFG$paths$figures) -> invisible(paths)
#   写 output/tables/legacy_compare_*.csv 与 output/figures/legacy_compare*.png。
#
# 命名空间：FactoMineR / psych / mclust / ggrepel / patchwork 全部用 `::`；
# 不 library() 任何可能重新引入 margin/count 掩盖的包；ggplot2::margin 显式调用。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---------------------------------------------------------------------
# 0. 旧报告目标值（audit constants）
# ---------------------------------------------------------------------
.LC_CORE5 <- c("hp", "torque", "maxsp", "spup", "weight")
.LC_ORIENTED <- c("hp", "torque", "maxsp", "spup_score", "brake_score", "weight_score")
.LC_RAW_OF <- c(hp = "hp", torque = "torque", maxsp = "maxsp",
                spup_score = "spup", brake_score = "bkmr", weight_score = "weight")
.LC_ORIENT_SIGN <- c(hp = 1, torque = 1, maxsp = 1,
                     spup_score = -1, brake_score = -1, weight_score = -1)
.LC_EXPECTED_SIGN_RAW <- c(hp = "+", torque = "+", maxsp = "+",
                           spup = "-", bkmr = "-", weight = "-")

.LC_TARGET_TOP10 <- tibble::tibble(
  old_report_rank = 1:10,
  Model = c("AMG GT BS", "AMG C63 S", "BMW M760Li", "Audi RS6", "911 Turbo S",
            "BMW M5", "Audi R8", "Jaguar F-Type SVR", "Honda NSX", "Mclaren 570S"),
  old_value = c(2.2409329, 1.9880623, 1.9298451, 1.8445064, 1.5021628,
                1.3627189, 1.3236823, 0.9297435, 0.8031808, 0.7357301)
)

.LC_TARGET_KM <- list(
  sizes     = c(6L, 10L, 4L),
  withinss  = c(14.09401, 22.90792, 13.89555),
  between_pct = 55.4,          # 旧报告打印 55.4 %
  ari_category = 0.2297297,
  cluster = c(
    "Audi RS3" = 1L, "Audi RS4" = 1L, "Audi RS6" = 1L, "Audi R8" = 2L,
    "BMW M5" = 2L, "BMW M760Li" = 1L, "BMW M4" = 2L, "A45 AMG" = 1L,
    "C63 AMG" = 1L, "AMG GT BS" = 2L, "Civic Type R" = 3L, "Honda NSX" = 2L,
    "911 Turbo S" = 2L, "Mclaren 570S" = 2L, "911 Carrera 4S" = 2L,
    "718 Boxter S" = 3L, "KTM X-BOW GT" = 3L, "AMG C63 S" = 2L,
    "Lotus Evora GT410" = 3L, "Jaguar F-Type SVR" = 2L
  ),
  centers = matrix(
    c(-0.1410079,  0.1460193, -0.2812993, -0.2123824, -1.0849268, -0.77007195,
       0.6423695,  0.4319097,  0.6563649,  0.6388130,  0.4175196, -0.06536281,
      -1.3944118, -1.2988033, -1.2189634, -1.2784589,  0.5835912,  1.31851496),
    nrow = 3, byrow = TRUE,
    dimnames = list(NULL, .LC_ORIENTED)
  )
)

.LC_TARGET_KMO <- list(
  overall = 0.61,
  items = c(hp = 0.61, torque = 0.55, maxsp = 0.55,
            spup_score = 0.83, brake_score = 0.45, weight_score = 0.65)
)

.LC_TARGET_BARTLETT <- list(chisq = 74.17805, df = 15, p = 7.966855e-10)

.LC_LEGACY_SEED <- 123L
.LC_LEGACY_NSTART <- 25L
.LC_TOL_REPRO <- 1e-6

.LC_COL <- list(
  up = "#2E86AB", down = "#C73E1D", grey = "#8C96A0",
  accent = "#F18F01", navy = "#264653", teal = "#2A9D8F",
  ink = "#1F2933", light = "#E9EDF1"
)

# ---------------------------------------------------------------------
# 1. 基础工具
# ---------------------------------------------------------------------
.lc_fmt <- function(x, digits = 10) {
  if (length(x) != 1L || is.na(x) || !is.finite(x)) return(NA_character_)
  format(signif(x, digits), scientific = FALSE, trim = TRUE)
}
.lc_fmt_g <- function(x, digits = 10) {
  if (length(x) != 1L || is.na(x) || !is.finite(x)) return(NA_character_)
  sprintf(paste0("%.", digits, "g"), x)
}

.lc_ari <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  if (sum(ok) < 3L || length(unique(a[ok])) < 2L || length(unique(b[ok])) < 2L) return(NA_real_)
  suppressWarnings(mclust::adjustedRandIndex(a[ok], b[ok]))
}

.lc_cor_pair <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  n <- sum(ok)
  out <- list(n = n, pearson = NA_real_, spearman = NA_real_, kendall = NA_real_,
              p_pearson = NA_real_, p_spearman = NA_real_, p_kendall = NA_real_)
  if (n < 3L) return(out)
  xx <- x[ok]; yy <- y[ok]
  out$pearson  <- suppressWarnings(stats::cor(xx, yy, method = "pearson"))
  out$spearman <- suppressWarnings(stats::cor(xx, yy, method = "spearman"))
  out$kendall  <- suppressWarnings(stats::cor(xx, yy, method = "kendall"))
  out$p_pearson  <- tryCatch(stats::cor.test(xx, yy, method = "pearson")$p.value,
                             error = function(e) NA_real_)
  out$p_spearman <- tryCatch(stats::cor.test(xx, yy, method = "spearman", exact = FALSE)$p.value,
                             error = function(e) NA_real_)
  out$p_kendall  <- tryCatch(stats::cor.test(xx, yy, method = "kendall", exact = FALSE)$p.value,
                             error = function(e) NA_real_)
  out
}

# 旧 34 行 = 非新增 4 辆。优先用 level_source=="inferred_new" 识别，
# 对 cars 行序不敏感；若不可用则回退到原始前 34 行。
.lc_old34_index <- function(cars) {
  n <- nrow(cars)
  idx <- NULL
  if ("level_source" %in% names(cars)) {
    ls <- as.character(cars$level_source)
    cand <- which(!is.na(ls) & ls != "inferred_new")
    if (length(cand) == 34L) idx <- cand
  }
  if (is.null(idx)) idx <- seq_len(min(34L, n))

  # 兼容性校验：旧 34 行里应恰有 14 个 bkmr 缺失（第 21–34 行）。
  if (length(idx) == 34L && sum(is.na(cars$bkmr[idx])) != 14L && n >= 34L) {
    cand <- seq_len(34L)
    if (sum(is.na(cars$bkmr[cand])) == 14L) idx <- cand
  }
  idx
}

.lc_pct_within <- function(x) {
  m <- apply(x, 2, function(v) 100 * (rank(v, ties.method = "average") - 0.5) / length(v))
  m <- as.matrix(m)
  rownames(m) <- rownames(x)
  colnames(m) <- colnames(x)
  m
}

.lc_get_score_tbl <- function(cars, score_tbl = NULL, verbose = TRUE) {
  if (is.null(score_tbl)) {
    path <- file.path(CFG$paths$tables, "scores_final.csv")
    if (file.exists(path)) {
      st <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
      src <- path
    } else {
      if (!exists("compute_scores", mode = "function")) {
        source(file.path(CFG$root, "R", "03_scoring.R"))
      }
      st <- compute_scores(cars, verbose = FALSE)
      src <- "compute_scores(cars) [scores_final.csv 不存在]"
    }
  } else {
    st <- score_tbl
    src <- "supplied score_tbl"
  }
  st <- as.data.frame(st)
  if (!"Model" %in% names(st) || !"score" %in% names(st)) {
    stop("score_tbl 必须包含 Model 与 score 列。")
  }
  st$Model <- as.character(st$Model)
  if (anyDuplicated(st$Model)) stop("score_tbl$Model 有重复，无法逐车对齐。")
  pct_cols <- paste0("pct_", .LC_CORE5)
  miss_pct <- setdiff(pct_cols, names(st))
  if (length(miss_pct)) {
    stop("score_tbl 缺少百分位列：", paste(miss_pct, collapse = ", "),
         "。请传 compute_scores() 的输出或 scores_final.csv；不要用 attr 行序对齐。")
  }
  if (!all(cars$Model %in% st$Model)) {
    stop("score_tbl 未覆盖全部 cars$Model：",
         paste(setdiff(cars$Model, st$Model), collapse = ", "))
  }
  # 显式按 cars 行序对齐（随后所有 pct_* 都与此行序一致）。
  st <- st[match(cars$Model, st$Model), , drop = FALSE]
  rownames(st) <- NULL
  if (verbose) .log("评分表来源：", src, "；已按 cars$Model 行序显式对齐（n=", nrow(st), "）")

  # 新 score 的排名：用 score 计算，并与 score_tbl$rank 对账。
  st$rank_calc <- as.integer(rank(-st$score, ties.method = "min"))
  st$rank_provided <- if ("rank" %in% names(st)) as.integer(st$rank) else NA_integer_
  st$new_grade <- if ("grade" %in% names(st)) as.character(st$grade) else NA_character_
  attr(st, "lc_score_source") <- src
  st
}

.lc_new_cluster_labels <- function(st) {
  lab <- NULL
  if ("cluster" %in% names(st) && any(!is.na(st$cluster))) {
    lab <- stats::setNames(as.integer(st$cluster), st$Model)
  }
  if (is.null(lab) && exists("CFG")) {
    f <- file.path(CFG$paths$tables, "cluster_assignments.csv")
    if (file.exists(f)) {
      ca <- readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
      if ("cluster_kmeans" %in% names(ca)) {
        lab <- stats::setNames(as.integer(ca$cluster_kmeans), as.character(ca$Model))
      }
    }
  }
  lab
}

.lc_recover_new_weights <- function(st) {
  metrics <- .LC_CORE5
  cols <- paste0("pct_", metrics)
  out <- list(ok = FALSE, weights = stats::setNames(rep(NA_real_, length(metrics)), metrics),
              max_abs_resid = NA_real_, rms_resid = NA_real_, sum_weights = NA_real_,
              r2 = NA_real_, n_used = 0L, rank = NA_integer_, message = "")
  if (!all(cols %in% names(st))) {
    out$message <- paste("缺少列：", paste(setdiff(cols, names(st)), collapse = ", "))
    return(out)
  }
  X <- as.matrix(st[, cols, drop = FALSE])
  y <- as.numeric(st$score)
  ok <- stats::complete.cases(X) & is.finite(y)
  out$n_used <- sum(ok)
  if (sum(ok) < length(metrics) + 1L) {
    out$message <- "有效样本不足，无法还原新权重。"
    return(out)
  }
  fit <- stats::lm.fit(X[ok, , drop = FALSE], y[ok])
  w <- as.numeric(fit$coefficients)
  if (length(w) != length(metrics) || any(!is.finite(w)) || fit$rank < length(metrics)) {
    out$message <- "设计矩阵秩不足，无法唯一还原新权重。"
    return(out)
  }
  names(w) <- metrics
  resid <- y[ok] - as.vector(X[ok, , drop = FALSE] %*% w)
  out$weights <- w
  out$max_abs_resid <- max(abs(resid))
  out$rms_resid <- sqrt(mean(resid^2))
  out$sum_weights <- sum(w)
  out$r2 <- 1 - sum(resid^2) / sum((y[ok] - mean(y[ok]))^2)
  out$rank <- as.integer(fit$rank)
  out$ok <- is.finite(out$max_abs_resid) && out$max_abs_resid < 1e-6 &&
    abs(out$sum_weights - 1) < 1e-6
  out$message <- if (out$ok) "score 可由 5 个 pct_* 线性还原（权重和=1）" else
    "score 不能由 5 个 pct_* 精确线性还原；将不输出新贡献拆解。"
  out
}

.lc_prepare_x <- function(cars, idx) {
  d <- cars[idx, c("Model", "hp", "torque", "maxsp", "spup", "bkmr", "weight"), drop = FALSE]
  d <- d[stats::complete.cases(d), , drop = FALSE]
  x <- data.frame(
    hp = as.numeric(d$hp), torque = as.numeric(d$torque), maxsp = as.numeric(d$maxsp),
    spup_score = -as.numeric(d$spup), brake_score = -as.numeric(d$bkmr),
    weight_score = -as.numeric(d$weight)
  )
  rownames(x) <- as.character(d$Model)
  list(d = d, x = x)
}

.lc_fit_pca <- function(x) {
  res <- FactoMineR::PCA(x, scale.unit = TRUE, graph = FALSE)
  raw_load <- as.numeric(res$var$coord[, "Dim.1"])
  names(raw_load) <- colnames(x)
  pc2_load <- as.numeric(res$var$coord[, "Dim.2"])
  names(pc2_load) <- colnames(x)
  raw_pc1 <- as.numeric(res$ind$coord[, "Dim.1"])
  names(raw_pc1) <- rownames(x)
  pc2 <- as.numeric(res$ind$coord[, "Dim.2"])
  names(pc2) <- rownames(x)

  power_block <- c("hp", "torque", "maxsp", "spup_score")
  mean_power <- mean(raw_load[power_block])
  sign_flip <- isTRUE(mean_power < 0)
  load <- raw_load
  pc1 <- raw_pc1
  if (sign_flip) {
    load <- -load
    pc1 <- -pc1
  }
  list(
    res = res, pc = pc1, pc2 = pc2, loadings = load, raw_loadings = raw_load,
    pc2_loadings = pc2_load,
    raw_pc1 = raw_pc1, raw_hp_loading = raw_load["hp"],
    mean_power_loading_before = mean_power, sign_flip = sign_flip,
    eig = as.numeric(res$eig[, 1]), var_pct = as.numeric(res$eig[, 2])
  )
}

.lc_kmo <- function(x) {
  k <- psych::KMO(x)
  it <- k$MSAi
  list(overall = as.numeric(k$MSA), items = stats::setNames(as.numeric(it), names(it)))
}

.lc_bartlett <- function(x) {
  b <- psych::cortest.bartlett(stats::cor(x), n = nrow(x))
  list(chisq = as.numeric(b$chisq), df = as.integer(b$df), p = as.numeric(b$p.value))
}

.lc_metric_label_old <- function(m) {
  c(hp = "hp 功率", torque = "torque 扭矩", maxsp = "maxsp 极速",
    spup_score = "spup_score 加速(翻正)", brake_score = "brake_score 制动(翻正)",
    weight_score = "weight_score 质量(翻正)")[m]
}
.lc_metric_label_new <- function(m) {
  c(hp = "hp 功率", torque = "torque 扭矩", maxsp = "maxsp 极速",
    spup = "spup 加速", weight = "weight 质量")[m]
}

# ---------------------------------------------------------------------
# 2. 主函数
# ---------------------------------------------------------------------
run_legacy_compare <- function(cars, score_tbl = NULL, verbose = TRUE) {
  t_start <- Sys.time()
  # 不污染调用方的 RNG 状态（旧 KMeans 必须 set.seed(123)）。
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)

  cars <- as.data.frame(cars)
  req <- c("Model", "hp", "torque", "maxsp", "spup", "weight", "bkmr", "category", "level")
  miss <- setdiff(req, names(cars))
  if (length(miss)) stop("cars 缺少列：", paste(miss, collapse = ", "))
  cars$Model <- as.character(cars$Model)
  if (anyDuplicated(cars$Model)) stop("cars$Model 有重复。")
  n_total <- nrow(cars)

  old34_idx <- .lc_old34_index(cars)
  old20_idx <- old34_idx[!is.na(cars$bkmr[old34_idx])]
  all23_idx <- which(!is.na(cars$bkmr))
  old20_models <- cars$Model[old20_idx]
  all23_models <- cars$Model[all23_idx]
  dropped_models <- cars$Model[is.na(cars$bkmr)]

  if (verbose) {
    .log("旧版对照：cars n=", n_total, "；旧34行口径=", length(old34_idx),
         "；bkmr 完整（旧34口径）=", length(old20_idx),
         "；bkmr 完整（全部38行）=", length(all23_idx),
         "；bkmr 缺失=", length(dropped_models))
  }

  st <- .lc_get_score_tbl(cars, score_tbl, verbose = verbose)
  score_src <- attr(st, "lc_score_source")
  if (is.null(score_src)) score_src <- if (is.null(score_tbl)) "scores_final.csv" else "supplied score_tbl"
  st$new_rank <- st$rank_calc
  if (verbose && any(!is.na(st$rank_provided)) && any(st$rank_provided != st$rank_calc)) {
    warning("score_tbl$rank 与按 score 重新计算的排名不一致；本模块以 score 计算排名为准。")
  }
  new_lab <- .lc_new_cluster_labels(st)
  wfit <- .lc_recover_new_weights(st)
  w_new <- if (isTRUE(wfit$ok)) wfit$weights else stats::setNames(rep(NA_real_, 5L), .LC_CORE5)
  if (!isTRUE(wfit$ok) && verbose) warning("新权重线性还原失败：", wfit$message)
  if (verbose) {
    .log("新权重（由 score ~ pct_* 还原）：",
         paste(sprintf("%s=%.4f", names(w_new), w_new), collapse = "，"),
         "；残差 max=", .lc_fmt_g(wfit$max_abs_resid))
  }

  specs <- list(
    old34_n20 = list(idx = old20_idx, label = "旧报告口径：旧 34 行 ∩ bkmr 完整（20 辆）"),
    all38_n23 = list(idx = all23_idx, label = "全部 38 行 ∩ bkmr 完整（23 辆）")
  )

  repro_list <- list(); rc_list <- list(); contrib_list <- list()
  pca_store <- list(); repro_stats <- list(); diag_list <- list()
  km_summary_list <- list(); km_centers_list <- list(); km_members_list <- list()
  km_lab_store <- list(); km_stats <- list()

  for (sc in names(specs)) {
    idx <- specs[[sc]]$idx
    pr <- .lc_prepare_x(cars, idx)
    x <- pr$x; d <- pr$d
    nm <- rownames(x); n <- nrow(x)
    fit <- .lc_fit_pca(x)
    pc <- fit$pc
    old_rank <- as.integer(rank(-pc, ties.method = "min"))
    st_idx <- match(nm, st$Model)
    if (anyNA(st_idx)) stop("评分表与 legacy 样本不匹配：", sc)
    new_score <- as.numeric(st$score[st_idx])
    new_global <- as.integer(st$new_rank[st_idx])
    new_grade <- as.character(st$new_grade[st_idx])
    new_scope <- as.integer(rank(-new_score, ties.method = "min"))
    rank_diff_global <- as.integer(old_rank - new_global)
    rank_diff_scope <- as.integer(old_rank - new_scope)

    # 全池额外变化 = 不在本池、但新分更高的车；其中 bkmr 缺失者 = 旧法丢弃。
    out_above <- as.integer(new_global - new_scope)
    dropped_ranks <- as.integer(st$new_rank[match(dropped_models, st$Model)])
    n_dropped_above <- as.integer(vapply(new_global, function(r) sum(dropped_ranks < r), integer(1)))
    n_other_above <- as.integer(out_above - n_dropped_above)
    ident_ok <- all(rank_diff_global == (rank_diff_scope - out_above))

    # ---- 逐车贡献（旧 PC1 用样本 z 的线性系数精确拆解）----
    Z <- scale(x)
    b <- as.numeric(stats::lm.fit(Z, pc)$coefficients)
    names(b) <- colnames(x)
    old_c <- sweep(Z, 2, b, "*")
    old_c_sum <- rowSums(old_c)
    old_pct <- .lc_pct_within(x)
    new_pct <- as.matrix(st[st_idx, paste0("pct_", .LC_CORE5), drop = FALSE])
    colnames(new_pct) <- .LC_CORE5
    rownames(new_pct) <- nm
    new_c <- if (isTRUE(wfit$ok)) sweep(new_pct, 2, w_new[.LC_CORE5], "*") else
      matrix(NA_real_, nrow = n, ncol = 5L, dimnames = list(nm, .LC_CORE5))
    new_c_sum <- rowSums(new_c)

    # ---- KMO / Bartlett ----
    kmo <- tryCatch(.lc_kmo(x), error = function(e) list(overall = NA_real_,
      items = stats::setNames(rep(NA_real_, ncol(x)), colnames(x))))
    bt <- tryCatch(.lc_bartlett(x), error = function(e) list(chisq = NA_real_, df = NA_integer_, p = NA_real_))

    # ---- 相关 ----
    cpair <- .lc_cor_pair(pc, new_score)
    cor_s <- function(col) {
      if (!col %in% names(st)) return(NA_real_)
      v <- suppressWarnings(stats::cor(pc, as.numeric(st[[col]][st_idx]), method = "spearman"))
      as.numeric(v)
    }
    cs <- cars[idx, c("disp", "width", "weight", "ratio"), drop = FALSE]
    cor_size <- vapply(names(cs), function(v) {
      suppressWarnings(stats::cor(pc, as.numeric(cs[[v]]), use = "complete.obs"))
    }, numeric(1))
    cor_s_equal <- cor_s("s_equal")

    # ---- 旧报告 Top10 复现 ----
    ti <- match(nm, .LC_TARGET_TOP10$Model)
    has_t <- !is.na(ti)
    repro <- tibble::tibble(
      scope = sc, n_scope = n, Model = nm,
      is_old34 = nm %in% cars$Model[old34_idx],
      is_old_top10 = has_t,
      old_report_rank = NA_integer_, old_report_value = NA_real_,
      reproduced_pc1 = as.numeric(pc), reproduced_rank = old_rank,
      signed_error = NA_real_, abs_error = NA_real_, rank_match = NA,
      sign_flipped = fit$sign_flip,
      old_report_sign_correct = !fit$sign_flip
    )
    repro$old_report_rank[has_t] <- .LC_TARGET_TOP10$old_report_rank[ti[has_t]]
    repro$old_report_value[has_t] <- .LC_TARGET_TOP10$old_value[ti[has_t]]
    repro$abs_error[has_t] <- abs(pc[has_t] - repro$old_report_value[has_t])
    repro$signed_error[has_t] <- pc[has_t] - repro$old_report_value[has_t]
    repro$rank_match[has_t] <- old_rank[has_t] == repro$old_report_rank[has_t]
    repro_list[[sc]] <- repro

    errs <- repro$abs_error[!is.na(repro$abs_error)]
    repro_stats[[sc]] <- list(
      n_target = length(errs),
      max_abs_error = if (length(errs)) max(errs) else NA_real_,
      max_abs_error_model = if (length(errs)) nm[which.max(repro$abs_error)] else NA_character_,
      top10_rank_matches = as.integer(sum(repro$rank_match, na.rm = TRUE)),
      top10_membership_matches = as.integer(sum(has_t & old_rank <= 10L)),
      spearman_reported_order_vs_reproduced = if (sum(has_t) >= 3L) {
        suppressWarnings(stats::cor(.LC_TARGET_TOP10$old_value[ti[has_t]],
                                    pc[has_t], method = "spearman"))
      } else NA_real_,
      sign_flip = fit$sign_flip,
      old_report_sign_correct = !fit$sign_flip
    )

    # ---- 排名对照 ----
    rc_list[[sc]] <- tibble::tibble(
      scope = sc, n_scope = n, Model = nm,
      category = as.character(cars$category[match(nm, cars$Model)]),
      level = as.character(cars$level[match(nm, cars$Model)]),
      bkmr = as.numeric(cars$bkmr[match(nm, cars$Model)]),
      in_old34 = nm %in% cars$Model[old34_idx],
      old_pc1 = as.numeric(pc), old_rank = old_rank,
      new_score = new_score, new_grade = new_grade,
      new_rank_global = new_global, new_rank_scope = new_scope,
      rank_diff_global = rank_diff_global, rank_diff_scope = rank_diff_scope,
      abs_rank_diff_global = abs(rank_diff_global),
      abs_rank_diff_scope = abs(rank_diff_scope),
      n_out_of_scope_above = out_above,
      n_dropped_above = n_dropped_above,
      n_other_above = n_other_above
    )

    # ---- 逐车旧/新百分位与贡献（解释用）----
    cvec <- function(m) as.numeric(m[, 1])
    contrib_list[[sc]] <- tibble::tibble(
      scope = sc, n_scope = n, Model = nm,
      category = as.character(cars$category[match(nm, cars$Model)]),
      level = as.character(cars$level[match(nm, cars$Model)]),
      hp = d$hp, torque = d$torque, maxsp = d$maxsp, spup = d$spup,
      bkmr = d$bkmr, weight = d$weight,
      old_pc1 = as.numeric(pc), old_rank = old_rank,
      new_score = new_score, new_rank_global = new_global, new_rank_scope = new_scope,
      rank_diff_global = rank_diff_global, rank_diff_scope = rank_diff_scope,
      n_out_of_scope_above = out_above, n_dropped_above = n_dropped_above,
      n_other_above = n_other_above,
      old_z_hp = cvec(Z[, "hp", drop = FALSE]),
      old_z_torque = cvec(Z[, "torque", drop = FALSE]),
      old_z_maxsp = cvec(Z[, "maxsp", drop = FALSE]),
      old_z_spup_score = cvec(Z[, "spup_score", drop = FALSE]),
      old_z_brake_score = cvec(Z[, "brake_score", drop = FALSE]),
      old_z_weight_score = cvec(Z[, "weight_score", drop = FALSE]),
      old_pct_hp = cvec(old_pct[, "hp", drop = FALSE]),
      old_pct_torque = cvec(old_pct[, "torque", drop = FALSE]),
      old_pct_maxsp = cvec(old_pct[, "maxsp", drop = FALSE]),
      old_pct_spup_score = cvec(old_pct[, "spup_score", drop = FALSE]),
      old_pct_brake_score = cvec(old_pct[, "brake_score", drop = FALSE]),
      old_pct_weight_score = cvec(old_pct[, "weight_score", drop = FALSE]),
      old_contrib_hp = cvec(old_c[, "hp", drop = FALSE]),
      old_contrib_torque = cvec(old_c[, "torque", drop = FALSE]),
      old_contrib_maxsp = cvec(old_c[, "maxsp", drop = FALSE]),
      old_contrib_spup_score = cvec(old_c[, "spup_score", drop = FALSE]),
      old_contrib_brake_score = cvec(old_c[, "brake_score", drop = FALSE]),
      old_contrib_weight_score = cvec(old_c[, "weight_score", drop = FALSE]),
      old_contrib_sum = as.numeric(old_c_sum),
      old_contrib_check_diff = as.numeric(old_c_sum - pc),
      new_pct_hp = cvec(new_pct[, "hp", drop = FALSE]),
      new_pct_torque = cvec(new_pct[, "torque", drop = FALSE]),
      new_pct_maxsp = cvec(new_pct[, "maxsp", drop = FALSE]),
      new_pct_spup = cvec(new_pct[, "spup", drop = FALSE]),
      new_pct_weight = cvec(new_pct[, "weight", drop = FALSE]),
      new_contrib_hp = cvec(new_c[, "hp", drop = FALSE]),
      new_contrib_torque = cvec(new_c[, "torque", drop = FALSE]),
      new_contrib_maxsp = cvec(new_c[, "maxsp", drop = FALSE]),
      new_contrib_spup = cvec(new_c[, "spup", drop = FALSE]),
      new_contrib_weight = cvec(new_c[, "weight", drop = FALSE]),
      new_contrib_sum = as.numeric(new_c_sum),
      new_score_check_diff = as.numeric(new_c_sum - new_score)
    )

    # ---- 旧 KMeans 复现 ----
    set.seed(.LC_LEGACY_SEED)
    km <- stats::kmeans(scale(x), centers = 3L, nstart = .LC_LEGACY_NSTART)
    lab <- as.integer(km$cluster)
    names(lab) <- nm
    km_lab_store[[sc]] <- lab
    ari_cat <- .lc_ari(lab, as.character(cars$category[match(nm, cars$Model)]))
    new_lab_scope <- if (!is.null(new_lab)) unname(new_lab[nm]) else rep(NA_integer_, n)
    ari_newkm <- .lc_ari(lab, new_lab_scope)
    ari_grade <- .lc_ari(lab, new_grade)
    between_pct <- 100 * km$betweenss / km$totss

    is_old_report_scope <- identical(sc, "old34_n20") && n == 20L &&
      all(names(.LC_TARGET_KM$cluster) %in% nm)
    if (is_old_report_scope) {
      sizes_match <- identical(as.integer(km$size), as.integer(.LC_TARGET_KM$sizes))
      withinss_max_diff <- max(abs(as.numeric(km$withinss) - .LC_TARGET_KM$withinss))
      between_match <- isTRUE(abs(round(between_pct, 1) - .LC_TARGET_KM$between_pct) < 1e-9)
      ari_match <- is.finite(ari_cat) && abs(ari_cat - .LC_TARGET_KM$ari_category) <= 1e-6
      labels_match_n <- sum(lab[names(.LC_TARGET_KM$cluster)] == .LC_TARGET_KM$cluster)
      centers_max_diff <- max(abs(as.matrix(km$centers) - .LC_TARGET_KM$centers))
      all_ok <- sizes_match && withinss_max_diff < 1e-4 && between_match && ari_match &&
        labels_match_n == 20L && centers_max_diff < 1e-5
    } else {
      sizes_match <- NA; withinss_max_diff <- NA_real_; between_match <- NA
      ari_match <- NA; labels_match_n <- NA_integer_; centers_max_diff <- NA_real_; all_ok <- NA
    }
    km_stats[[sc]] <- list(
      sizes = as.integer(km$size), withinss = as.numeric(km$withinss),
      totss = as.numeric(km$totss), betweenss = as.numeric(km$betweenss),
      between_ratio = as.numeric(km$betweenss / km$totss), between_pct = between_pct,
      iter = as.integer(km$iter), ari_cat = ari_cat, ari_newkm = ari_newkm,
      ari_grade = ari_grade, labels = lab,
      sizes_match = sizes_match, withinss_max_diff = withinss_max_diff,
      between_match = between_match, ari_match = ari_match,
      labels_match_n = labels_match_n, centers_max_diff = centers_max_diff, all_ok = all_ok
    )
    km_summary_list[[sc]] <- tibble::tibble(
      method = "legacy_pca6_kmeans3", is_legacy_recipe = TRUE, scope = sc, n = n,
      k = 3L, seed = .LC_LEGACY_SEED, nstart = .LC_LEGACY_NSTART,
      sizes = paste(km$size, collapse = "|"), size_min = min(km$size), size_max = max(km$size),
      withinss = paste(sprintf("%.5f", km$withinss), collapse = "|"),
      totss = as.numeric(km$totss), betweenss = as.numeric(km$betweenss),
      between_ratio = as.numeric(km$betweenss / km$totss), between_pct = between_pct,
      iter = as.integer(km$iter),
      ari_vs_category = ari_cat, ari_vs_new_grade = ari_grade,
      ari_vs_new_kmeans = ari_newkm,
      ari_vs_legacy20 = NA_real_, ari_vs_legacy23 = NA_real_,
      old_report_sizes_match = sizes_match,
      old_report_withinss_match = if (is_old_report_scope) withinss_max_diff < 1e-4 else NA,
      old_report_between_match = between_match,
      old_report_ari_match = ari_match,
      old_report_cluster_labels_match_n = labels_match_n,
      old_report_centers_max_abs_diff = centers_max_diff,
      old_report_all_checks_passed = all_ok
    )
    km_centers_list[[sc]] <- tibble::tibble(
      scope = sc, cluster = seq_len(nrow(km$centers)), size = as.integer(km$size),
      withinss = as.numeric(km$withinss),
      hp = as.numeric(km$centers[, "hp"]), torque = as.numeric(km$centers[, "torque"]),
      maxsp = as.numeric(km$centers[, "maxsp"]),
      spup_score = as.numeric(km$centers[, "spup_score"]),
      brake_score = as.numeric(km$centers[, "brake_score"]),
      weight_score = as.numeric(km$centers[, "weight_score"])
    )
    km_members_list[[sc]] <- tibble::tibble(
      scope = sc, Model = nm,
      category = as.character(cars$category[match(nm, cars$Model)]),
      cluster = lab,
      old_report_cluster = if (is_old_report_scope) unname(.LC_TARGET_KM$cluster[nm]) else NA_integer_,
      pc1 = as.numeric(pc), pc2 = as.numeric(fit$pc2),
      old_rank = old_rank,
      new_rank_global = new_global, new_rank_scope = new_scope,
      new_score = new_score, new_grade = new_grade,
      new_cluster = new_lab_scope
    )

    # ---- 诊断所需中间结果 ----
    pca_store[[sc]] <- list(
      n = n, loadings = fit$loadings, raw_loadings = fit$raw_loadings,
      raw_hp_loading = fit$raw_hp_loading,
      mean_power_loading_before = fit$mean_power_loading_before,
      sign_flip = fit$sign_flip, old_report_sign_correct = !fit$sign_flip,
      eig = fit$eig, var_pct = fit$var_pct,
      b = b, contrib_pct = 100 * (fit$loadings^2) / fit$eig[1],
      pc2_loadings = fit$pc2_loadings,
      pc2_contrib_pct = 100 * (fit$pc2_loadings^2) / fit$eig[2],
      kmo = kmo, bartlett = bt, cor_size = cor_size,
      cor_s_equal = cor_s_equal, cpair = cpair,
      cor_s_pca = cor_s("s_pca"), cor_s_topsis = cor_s("s_topsis"),
      cor_s_ahp = cor_s("s_ahp"), cor_s_critic = cor_s("s_critic"),
      cor_s_entropy = cor_s("s_entropy"),
      out_above = out_above, n_dropped_above = n_dropped_above,
      n_other_above = n_other_above, ident_ok = ident_ok
    )
    if (verbose) {
      .log(sprintf("[%s] n=%d；PC1=%.3f%%；KMO=%.3f；Bartlett χ²=%.3f (df=%d, p=%.3g)；Top10 最大误差=%.3g",
                   sc, n, fit$var_pct[1], kmo$overall, bt$chisq, bt$df, bt$p,
                   repro_stats[[sc]]$max_abs_error))
      .log(sprintf("[%s] 旧 KMeans sizes=%s；between=%.4f%%；ARI(category)=%.4f",
                   sc, paste(km$size, collapse = "/"), between_pct, ari_cat))
    }
  }

  # -------------------------------------------------------------------
  # 3. 新方法 KMeans 对照行（来自 score_tbl$cluster / cluster_assignments）
  # -------------------------------------------------------------------
  new_row <- NULL
  if (!is.null(new_lab) && all(cars$Model %in% names(new_lab)) &&
      all(!is.na(new_lab[cars$Model]))) {
    new_lab_cars <- unname(new_lab[cars$Model])
    new_sizes <- as.integer(table(factor(new_lab_cars, levels = sort(unique(new_lab_cars)))))
    ari_new_cat <- .lc_ari(new_lab_cars, as.character(cars$category))
    ari_new_grade <- .lc_ari(new_lab_cars, st$new_grade)
    ari_new_l20 <- if (all(old20_models %in% names(new_lab)))
      .lc_ari(unname(new_lab[old20_models]), unname(km_lab_store[["old34_n20"]][old20_models])) else NA_real_
    ari_new_l23 <- if (all(all23_models %in% names(new_lab)))
      .lc_ari(unname(new_lab[all23_models]), unname(km_lab_store[["all38_n23"]][all23_models])) else NA_real_
    new_row <- tibble::tibble(
      method = "new_core5_kmeans3", is_legacy_recipe = FALSE, scope = "all38", n = n_total,
      k = 3L, seed = as.integer(CFG$seed), nstart = 50L,
      sizes = paste(new_sizes, collapse = "|"), size_min = min(new_sizes), size_max = max(new_sizes),
      withinss = NA_character_, totss = NA_real_, betweenss = NA_real_,
      between_ratio = NA_real_, between_pct = NA_real_, iter = NA_integer_,
      ari_vs_category = ari_new_cat, ari_vs_new_grade = ari_new_grade,
      ari_vs_new_kmeans = NA_real_,
      ari_vs_legacy20 = ari_new_l20, ari_vs_legacy23 = ari_new_l23,
      old_report_sizes_match = NA, old_report_withinss_match = NA,
      old_report_between_match = NA, old_report_ari_match = NA,
      old_report_cluster_labels_match_n = NA_integer_,
      old_report_centers_max_abs_diff = NA_real_,
      old_report_all_checks_passed = NA
    )
  }
  km_summary <- dplyr::bind_rows(c(km_summary_list, list(new_row)))

  # -------------------------------------------------------------------
  # 4. 旧 PC1 诊断长表
  # -------------------------------------------------------------------
  for (sc in names(specs)) {
    ps <- pca_store[[sc]]
    n <- ps$n
    is_old20 <- identical(sc, "old34_n20")
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "sign_check", metric = "raw_hp_loading",
      value = as.numeric(ps$raw_hp_loading), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = "hp", loading_on_raw = NA_real_,
      expected_sign_raw = "+", direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = NA_real_, matches_old_report = NA,
      note = "翻转前 FactoMineR Dim.1 的 hp 载荷；>0 说明旧报告“HP 指向右侧”的假设成立"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "sign_check", metric = "mean_power_loading_before_flip",
      value = as.numeric(ps$mean_power_loading_before), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = NA_real_, matches_old_report = NA,
      note = "hp/torque/maxsp/spup_score 四项载荷均值；按此 4 项均值为正定向，为负则显式翻轴"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "sign_check", metric = "cor_with_new_s_equal",
      value = as.numeric(ps$cor_s_equal), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = NA_real_, matches_old_report = NA,
      note = "PC1 与新等权分 s_equal 的 Spearman 相关；>0 与“动力为正”定向一致"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "sign_check", metric = "flip_applied",
      value = as.numeric(ps$sign_flip), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = 0, matches_old_report = !ps$sign_flip,
      note = "0=未翻轴（旧报告 Dim.1 符号即动力为正）；1=已显式翻轴"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "sign_check", metric = "old_report_sign_correct",
      value = as.numeric(ps$old_report_sign_correct), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = 1, matches_old_report = ps$old_report_sign_correct,
      note = "仅就 hp 动力方向：旧报告直接取 Dim.1 恰好正确；weight/brake 的方向问题不能靠整轴翻转修复"
    )

    # PC1 载荷 + 隐含权重（方向翻正后的指标）
    ld <- data.frame(
      metric = .LC_ORIENTED, loading = as.numeric(ps$loadings[.LC_ORIENTED]),
      stringsAsFactors = FALSE
    )
    ld$raw_metric <- unname(.LC_RAW_OF[ld$metric])
    ld$loading_on_raw <- ld$loading * unname(.LC_ORIENT_SIGN[ld$metric])
    ld$expected_sign_raw <- unname(.LC_EXPECTED_SIGN_RAW[ld$raw_metric])
    ld$direction_match <- ifelse(ld$expected_sign_raw == "+", ld$loading_on_raw > 0, ld$loading_on_raw < 0)
    b <- ps$b[ld$metric]
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "pc1_loading", metric = ld$metric,
      value = ld$loading, loading = ld$loading,
      loading_sq = ld$loading^2,
      variance_contribution_pct = as.numeric(ps$contrib_pct[ld$metric]),
      implied_std_weight = as.numeric(b),
      implied_weight_signed_pct = 100 * as.numeric(b) / sum(abs(b)),
      implied_weight_abs_pct = 100 * abs(as.numeric(b)) / sum(abs(b)),
      raw_metric = ld$raw_metric, loading_on_raw = ld$loading_on_raw,
      expected_sign_raw = ld$expected_sign_raw, direction_match = ld$direction_match,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = NA_real_, matches_old_report = NA,
      note = ifelse(
        ld$direction_match,
        "与“越大越好”的期望方向一致",
        sprintf("方向相反：对原始 %s 的等效载荷 %+.3f（期望符号 %s）；该指标越大 PC1 反而越高",
                ld$raw_metric, ld$loading_on_raw, ld$expected_sign_raw)
      )
    )

    # PC2 载荷（补充诊断：旧报告只用 PC1；PC2 特征值>1，且主要承载制动/轻量化）
    ld2 <- data.frame(
      metric = .LC_ORIENTED, loading = as.numeric(ps$pc2_loadings[.LC_ORIENTED]),
      stringsAsFactors = FALSE
    )
    ld2$raw_metric <- unname(.LC_RAW_OF[ld2$metric])
    ld2$loading_on_raw <- ld2$loading * unname(.LC_ORIENT_SIGN[ld2$metric])
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "pc2_loading", metric = ld2$metric,
      value = ld2$loading, loading = ld2$loading,
      loading_sq = ld2$loading^2,
      variance_contribution_pct = as.numeric(ps$pc2_contrib_pct[ld2$metric]),
      implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = ld2$raw_metric, loading_on_raw = ld2$loading_on_raw,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = NA_real_, matches_old_report = NA,
      note = sprintf("PC2 载荷（符号任意，仅用于方差结构说明）；PC2 解释 %.2f%%，旧报告只用 PC1、丢弃了该维度",
                     ps$var_pct[2])
    )

    # 方差
    for (k in 1:3) {
      diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
        scope = sc, n = n, section = "pca_variance", metric = paste0("Dim.", k),
        value = as.numeric(ps$var_pct[k]), loading = NA_real_, loading_sq = NA_real_,
        variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
        implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
        raw_metric = NA_character_, loading_on_raw = NA_real_,
        expected_sign_raw = NA_character_, direction_match = NA,
        eigenvalue = as.numeric(ps$eig[k]),
        cumulative_pct = as.numeric(cumsum(ps$var_pct)[k]),
        old_report_value = NA_real_, matches_old_report = NA,
        note = sprintf("eigenvalue=%.6f；累计解释 %.3f%%", ps$eig[k], cumsum(ps$var_pct)[k])
      )
    }

    # KMO
    old_kmo_target <- if (is_old20) .LC_TARGET_KMO$overall else NA_real_
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "kmo", metric = "overall",
      value = as.numeric(ps$kmo$overall), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = old_kmo_target,
      matches_old_report = if (is_old20) isTRUE(abs(round(ps$kmo$overall, 2) - old_kmo_target) < 1e-9) else NA,
      note = "Kaiser-Meyer-Olkin overall MSA；0.60–0.70 仅“一般/勉强”；旧报告显示 0.61"
    )
    for (m in .LC_ORIENTED) {
      target_m <- if (is_old20) unname(.LC_TARGET_KMO$items[m]) else NA_real_
      obs_m <- as.numeric(ps$kmo$items[m])
      diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
        scope = sc, n = n, section = "kmo_item", metric = m,
        value = obs_m, loading = NA_real_, loading_sq = NA_real_,
        variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
        implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
        raw_metric = unname(.LC_RAW_OF[m]), loading_on_raw = NA_real_,
        expected_sign_raw = NA_character_, direction_match = NA,
        eigenvalue = NA_real_, cumulative_pct = NA_real_,
        old_report_value = target_m,
        matches_old_report = if (is_old20) isTRUE(abs(round(obs_m, 2) - target_m) < 1e-9) else NA,
        note = if (is_old20) "旧报告逐项 MSA（两位小数）" else "全部 23 辆口径逐项 MSA"
      )
    }
    # Bartlett
    bt_targets <- if (is_old20) .LC_TARGET_BARTLETT else list(chisq = NA_real_, df = NA_integer_, p = NA_real_)
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "bartlett", metric = "chisq",
      value = as.numeric(ps$bartlett$chisq), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = bt_targets$chisq,
      matches_old_report = if (is_old20) isTRUE(abs(ps$bartlett$chisq - bt_targets$chisq) < 1e-4) else NA,
      note = "Bartlett 球形检验 χ²；显著只拒绝“相关矩阵为单位阵”，不等于单维/纯性能"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "bartlett", metric = "df",
      value = as.numeric(ps$bartlett$df), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = bt_targets$df,
      matches_old_report = if (is_old20) isTRUE(ps$bartlett$df == bt_targets$df) else NA,
      note = "自由度 p(p-1)/2 = 15"
    )
    diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
      scope = sc, n = n, section = "bartlett", metric = "p_value",
      value = as.numeric(ps$bartlett$p), loading = NA_real_, loading_sq = NA_real_,
      variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
      implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
      raw_metric = NA_character_, loading_on_raw = NA_real_,
      expected_sign_raw = NA_character_, direction_match = NA,
      eigenvalue = NA_real_, cumulative_pct = NA_real_,
      old_report_value = bt_targets$p,
      matches_old_report = if (is_old20) isTRUE(abs(ps$bartlett$p - bt_targets$p) <= 1e-15) else NA,
      note = "Bartlett p 值"
    )

    # 尺寸旁证：PC1 与未参与 PCA 的尺寸代理变量的 Pearson 相关
    for (v in names(ps$cor_size)) {
      v_note <- switch(v,
        disp = "发动机排量（未进入 PCA）",
        width = "后轮轮胎宽度（FIELD_NOTES 标为推测口径；未进入 PCA）",
        weight = "整备质量（与 weight_score=-weight 同源，仅作方向旁证）",
        ratio = "推重比 hp/weight（未进入 PCA）",
        v
      )
      diag_list[[length(diag_list) + 1L]] <- tibble::tibble(
        scope = sc, n = n, section = "external_correlation", metric = v,
        value = as.numeric(ps$cor_size[[v]]), loading = NA_real_, loading_sq = NA_real_,
        variance_contribution_pct = NA_real_, implied_std_weight = NA_real_,
        implied_weight_signed_pct = NA_real_, implied_weight_abs_pct = NA_real_,
        raw_metric = v, loading_on_raw = NA_real_,
        expected_sign_raw = NA_character_, direction_match = NA,
        eigenvalue = NA_real_, cumulative_pct = NA_real_,
        old_report_value = NA_real_, matches_old_report = NA,
        note = paste0("PC1 与原始 ", v, " 的 Pearson 相关：", v_note)
      )
    }
  }
  diagnosis <- dplyr::bind_rows(diag_list)

  # -------------------------------------------------------------------
  # 5. 两套口径的宽表汇总（PCA 诊断 + 新旧排名相关）
  # -------------------------------------------------------------------
  pca_summary_list <- list()
  for (sc in names(specs)) {
    ps <- pca_store[[sc]]
    rs <- repro_stats[[sc]]
    n <- ps$n
    cp <- ps$cpair
    pca_summary_list[[sc]] <- tibble::tibble(
      scope = sc, n_scope = n, n_total = n_total, n_old34 = length(old34_idx),
      n_bkmr_missing_total = length(dropped_models),
      n_excluded_total = n_total - n,
      n_excluded_bkmr_missing = length(dropped_models),
      n_excluded_new_bkmr_complete = n_total - n - length(dropped_models),
      pc1_eigenvalue = ps$eig[1], pc1_var_pct = ps$var_pct[1],
      pc2_eigenvalue = ps$eig[2], pc2_var_pct = ps$var_pct[2],
      pc1_pc2_cum_pct = sum(ps$var_pct[1:2]),
      kmo_overall = ps$kmo$overall,
      kmo_min_item = min(ps$kmo$items), kmo_min_item_name = names(which.min(ps$kmo$items)),
      bartlett_chisq = ps$bartlett$chisq, bartlett_df = ps$bartlett$df,
      bartlett_p = ps$bartlett$p,
      sign_flipped = ps$sign_flip,
      mean_power_loading_before_flip = ps$mean_power_loading_before,
      raw_hp_loading_before_flip = as.numeric(ps$raw_hp_loading),
      cor_with_new_s_equal = ps$cor_s_equal,
      old_report_sign_correct = ps$old_report_sign_correct,
      corr_score_pearson = cp$pearson, corr_score_spearman = cp$spearman,
      corr_score_kendall = cp$kendall,
      p_score_pearson = cp$p_pearson, p_score_spearman = cp$p_spearman,
      p_score_kendall = cp$p_kendall,
      corr_s_equal_spearman = ps$cor_s_equal, corr_s_pca_spearman = ps$cor_s_pca,
      corr_s_topsis_spearman = ps$cor_s_topsis, corr_s_ahp_spearman = ps$cor_s_ahp,
      corr_s_critic_spearman = ps$cor_s_critic,
      corr_s_entropy_spearman = ps$cor_s_entropy,
      corr_weight = ps$cor_size[["weight"]], corr_disp = ps$cor_size[["disp"]],
      corr_width = ps$cor_size[["width"]], corr_ratio = ps$cor_size[["ratio"]],
      max_abs_error_vs_old_top10 = rs$max_abs_error,
      max_abs_error_model = rs$max_abs_error_model,
      n_old_targets = rs$n_target,
      top10_rank_matches = rs$top10_rank_matches,
      top10_membership_matches = rs$top10_membership_matches,
      spearman_reported_top10_order_vs_reproduced = rs$spearman_reported_order_vs_reproduced,
      rank_diff_global_identity_ok = ps$ident_ok
    )
  }
  pca_summary <- dplyr::bind_rows(pca_summary_list)

  # -------------------------------------------------------------------
  # 6. 权重对照：旧 PC1 隐含权重 vs 新集成权重
  # -------------------------------------------------------------------
  p20 <- pca_store[["old34_n20"]]; p23 <- pca_store[["all38_n23"]]
  weights <- tibble::tibble(
    metric = .LC_ORIENTED,
    raw_metric = unname(.LC_RAW_OF[.LC_ORIENTED]),
    expected_sign_raw = unname(.LC_EXPECTED_SIGN_RAW[.LC_RAW_OF[.LC_ORIENTED]]),
    old20_loading = as.numeric(p20$loadings[.LC_ORIENTED]),
    old20_loading_on_raw = as.numeric(p20$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]),
    old20_implied_std_weight = as.numeric(p20$b[.LC_ORIENTED]),
    old20_implied_signed_pct = 100 * as.numeric(p20$b[.LC_ORIENTED]) / sum(abs(p20$b)),
    old20_implied_abs_pct = 100 * abs(as.numeric(p20$b[.LC_ORIENTED])) / sum(abs(p20$b)),
    old20_variance_contrib_pct = as.numeric(p20$contrib_pct[.LC_ORIENTED]),
    old20_direction_match = ifelse(
      unname(.LC_EXPECTED_SIGN_RAW[.LC_RAW_OF[.LC_ORIENTED]]) == "+",
      as.numeric(p20$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]) > 0,
      as.numeric(p20$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]) < 0),
    old23_loading = as.numeric(p23$loadings[.LC_ORIENTED]),
    old23_loading_on_raw = as.numeric(p23$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]),
    old23_implied_std_weight = as.numeric(p23$b[.LC_ORIENTED]),
    old23_implied_signed_pct = 100 * as.numeric(p23$b[.LC_ORIENTED]) / sum(abs(p23$b)),
    old23_implied_abs_pct = 100 * abs(as.numeric(p23$b[.LC_ORIENTED])) / sum(abs(p23$b)),
    old23_variance_contrib_pct = as.numeric(p23$contrib_pct[.LC_ORIENTED]),
    old23_direction_match = ifelse(
      unname(.LC_EXPECTED_SIGN_RAW[.LC_RAW_OF[.LC_ORIENTED]]) == "+",
      as.numeric(p23$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]) > 0,
      as.numeric(p23$loadings[.LC_ORIENTED]) * unname(.LC_ORIENT_SIGN[.LC_ORIENTED]) < 0),
    old_equal_weight_pct = 100 / length(.LC_ORIENTED),
    new_weight = NA_real_, new_weight_pct = NA_real_,
    new_equal_weight_pct = 100 / length(.LC_CORE5), new_score_included = FALSE
  )
  map_new <- c(hp = "hp", torque = "torque", maxsp = "maxsp", spup_score = "spup", weight_score = "weight")
  for (m in names(map_new)) {
    i <- match(m, weights$metric)
    nm5 <- unname(map_new[[m]])
    weights$new_weight[i] <- w_new[[nm5]]
    weights$new_weight_pct[i] <- 100 * w_new[[nm5]]
    weights$new_score_included[i] <- TRUE
  }
  weights <- weights[, c("metric", "raw_metric", "expected_sign_raw",
                         "old20_loading", "old20_loading_on_raw", "old20_implied_std_weight",
                         "old20_implied_signed_pct", "old20_implied_abs_pct",
                         "old20_variance_contrib_pct", "old20_direction_match",
                         "old23_loading", "old23_loading_on_raw", "old23_implied_std_weight",
                         "old23_implied_signed_pct", "old23_implied_abs_pct",
                         "old23_variance_contrib_pct", "old23_direction_match",
                         "old_equal_weight_pct", "new_weight", "new_weight_pct",
                         "new_equal_weight_pct", "new_score_included")]

  # -------------------------------------------------------------------
  # 7. 合并表
  # -------------------------------------------------------------------
  reproduction <- dplyr::bind_rows(repro_list)
  rank_compare <- dplyr::bind_rows(rc_list)
  contributions <- dplyr::bind_rows(contrib_list)
  # 导出可读性：旧报告口径在前；对照表按旧名次排序；复现表 Top10 在前。
  scope_order <- c("old34_n20", "all38_n23")
  reproduction <- reproduction[order(match(reproduction$scope, scope_order),
                                     is.na(reproduction$old_report_rank),
                                     reproduction$old_report_rank,
                                     reproduction$reproduced_rank), , drop = FALSE]
  rank_compare <- rank_compare[order(match(rank_compare$scope, scope_order),
                                     rank_compare$old_rank), , drop = FALSE]
  contributions <- contributions[order(match(contributions$scope, scope_order),
                                       contributions$old_rank), , drop = FALSE]

  # 被旧法丢弃的 15 辆（bkmr 缺失）在新方法中的排名
  st_drop <- st[match(dropped_models, st$Model), , drop = FALSE]
  dropped <- tibble::tibble(
    new_rank_global = as.integer(st_drop$new_rank),
    Model = dropped_models,
    category = as.character(cars$category[match(dropped_models, cars$Model)]),
    level = as.character(cars$level[match(dropped_models, cars$Model)]),
    hp = as.numeric(cars$hp[match(dropped_models, cars$Model)]),
    torque = as.numeric(cars$torque[match(dropped_models, cars$Model)]),
    maxsp = as.numeric(cars$maxsp[match(dropped_models, cars$Model)]),
    spup = as.numeric(cars$spup[match(dropped_models, cars$Model)]),
    weight = as.numeric(cars$weight[match(dropped_models, cars$Model)]),
    bkmr = NA_real_,
    new_score = as.numeric(st_drop$score),
    new_grade = as.character(st_drop$new_grade),
    new_top10 = as.integer(st_drop$new_rank) <= 10L,
    new_top20 = as.integer(st_drop$new_rank) <= 20L,
    in_old34 = dropped_models %in% cars$Model[old34_idx],
    legacy_status = "bkmr 缺失 → 旧 PCA 排除",
    rank_among_dropped = NA_integer_
  )
  dropped <- dropped[order(dropped$new_rank_global), , drop = FALSE]
  dropped$rank_among_dropped <- seq_len(nrow(dropped))
  dropped <- dropped[, c("new_rank_global", "rank_among_dropped", "Model", "category", "level",
                         "hp", "torque", "maxsp", "spup", "weight", "bkmr",
                         "new_score", "new_grade", "new_top10", "new_top20",
                         "in_old34", "legacy_status")]

  # 新 score 全池排名（含旧法可见性与各对照方法排名，供核对“33”等）
  alt_rank <- function(col) {
    if (col %in% names(st)) as.integer(rank(-as.numeric(st[[col]]), ties.method = "min")) else rep(NA_integer_, nrow(st))
  }
  old_pc1_20 <- stats::setNames(repro_list[["old34_n20"]]$reproduced_pc1,
                                repro_list[["old34_n20"]]$Model)
  old_rank_20 <- stats::setNames(repro_list[["old34_n20"]]$reproduced_rank, repro_list[["old34_n20"]]$Model)
  old_pc1_23v <- stats::setNames(repro_list[["all38_n23"]]$reproduced_pc1, repro_list[["all38_n23"]]$Model)
  old_rank_23v <- stats::setNames(repro_list[["all38_n23"]]$reproduced_rank, repro_list[["all38_n23"]]$Model)
  new_in20 <- rank_compare[rank_compare$scope == "old34_n20", c("Model", "new_rank_scope")]
  new_in23 <- rank_compare[rank_compare$scope == "all38_n23", c("Model", "new_rank_scope")]
  new_ranking <- tibble::tibble(
    new_rank_global = as.integer(st$new_rank),
    Model = st$Model,
    category = as.character(cars$category[match(st$Model, cars$Model)]),
    level = as.character(cars$level[match(st$Model, cars$Model)]),
    bkmr = as.numeric(cars$bkmr[match(st$Model, cars$Model)]),
    new_score = as.numeric(st$score),
    new_grade = as.character(st$new_grade),
    legacy_eligible20 = st$Model %in% old20_models,
    legacy_eligible23 = st$Model %in% all23_models,
    dropped_by_legacy = !(st$Model %in% all23_models),
    old_pc1_20 = as.numeric(old_pc1_20[st$Model]),
    old_rank_20 = as.integer(old_rank_20[st$Model]),
    old_pc1_23 = as.numeric(old_pc1_23v[st$Model]),
    old_rank_23 = as.integer(old_rank_23v[st$Model]),
    new_rank_within20 = as.integer(new_in20$new_rank_scope[match(st$Model, new_in20$Model)]),
    new_rank_within23 = as.integer(new_in23$new_rank_scope[match(st$Model, new_in23$Model)]),
    new_cluster = if (!is.null(new_lab)) unname(new_lab[st$Model]) else NA_integer_,
    rank_s_equal = alt_rank("s_equal"), rank_s_topsis = alt_rank("s_topsis"),
    rank_s_ahp = alt_rank("s_ahp"), rank_s_pca = alt_rank("s_pca"),
    rank_s_critic = alt_rank("s_critic"), rank_s_entropy = alt_rank("s_entropy")
  )
  new_ranking <- new_ranking[order(new_ranking$new_rank_global), , drop = FALSE]

  # -------------------------------------------------------------------
  # 8. 变化最大的车：选择 + 原因拆解
  # -------------------------------------------------------------------
  select_key <- function(d, kg, ks) {
    g <- order(-abs(d$rank_diff_global), d$new_rank_global, d$old_rank)[seq_len(min(kg, nrow(d)))]
    s <- order(-abs(d$rank_diff_scope), d$new_rank_scope, d$old_rank)[seq_len(min(ks, nrow(d)))]
    list(g = g, s = s, sel = unique(c(g, s)))
  }
  reason_one <- function(row) {
    oc <- as.numeric(row[, paste0("old_contrib_", .LC_ORIENTED)])
    names(oc) <- .LC_ORIENTED
    nc <- as.numeric(row[, paste0("new_contrib_", .LC_CORE5)])
    names(nc) <- .LC_CORE5
    np <- as.numeric(row[, paste0("new_pct_", .LC_CORE5)])
    names(np) <- .LC_CORE5
    op <- which.max(oc); on <- which.min(oc); nt <- which.max(nc); nw <- which.min(np)
    load_col <- if (identical(row$scope, "old34_n20")) "old20_loading" else "old23_loading"
    load_op <- weights[[load_col]][match(.LC_ORIENTED[op], weights$metric)]
    share_pct <- 100 * oc[op] / row$old_pc1
    # PC1 接近 0 时“占比”会超过 100%，会产生误导；仅在 0–100% 时显示。
    share_txt <- if (is.finite(row$old_pc1) && row$old_pc1 > 0 &&
                     is.finite(share_pct) && share_pct <= 100) {
      sprintf("，占 PC1 的 %.0f%%", share_pct)
    } else ""
    neg_txt <- if (oc[on] < -0.05) {
      sprintf("；最大拖累 %s %+.2f", .lc_metric_label_old(.LC_ORIENTED[on]), oc[on])
    } else ""
    load_w <- weights[[load_col]][match("weight_score", weights$metric)]
    wt_txt <- if (!"weight_score" %in% .LC_ORIENTED[c(op, on)]) {
      sprintf("；另 weight_score %+.2f（载荷 %+.2f）", oc["weight_score"], load_w)
    } else ""
    sprintf(
      paste0("旧 PC1 第%d（%+.2f）：%s %+.2f%s%s%s%s。新 score 第%d（同池第%d，%.2f 分）：",
             "%s 贡献 %.2f（百分位 %.1f），最弱 %s 仅 %.1f 百分位；同池名次差 %+d（正=上升），",
             "全池名次差 %+d，其中 %d 辆不在本池的车排在其前（%d 辆 bkmr 缺失被旧法丢弃）。"),
      row$old_rank, row$old_pc1,
      .lc_metric_label_old(.LC_ORIENTED[op]), oc[op],
      if (load_op < 0) sprintf("（载荷 %+.2f：该翻正指标越大反而越加分）", load_op) else sprintf("（载荷 %+.2f）", load_op),
      share_txt, neg_txt, wt_txt,
      row$new_rank_global, row$new_rank_scope, row$new_score,
      .lc_metric_label_new(.LC_CORE5[nt]), nc[nt], np[nt],
      .lc_metric_label_new(.LC_CORE5[nw]), np[nw],
      row$rank_diff_scope, row$rank_diff_global, row$n_out_of_scope_above, row$n_dropped_above
    )
  }
  movers_list <- list()
  for (sc in names(specs)) {
    d <- contributions[contributions$scope == sc, , drop = FALSE]
    kg <- if (identical(sc, "old34_n20")) 8L else 6L
    ks <- if (identical(sc, "old34_n20")) 5L else 6L
    sel <- select_key(d, kg, ks)
    # 额外点出 Mclaren 570S（旧法重量倒扣→新法重量奖励的典型），保证入选。
    if ("Mclaren 570S" %in% d$Model) sel$sel <- unique(c(sel$sel, match("Mclaren 570S", d$Model)))
    md <- d[sel$sel, , drop = FALSE]
    md$mover_selection <- vapply(md$Model, function(mm) {
      parts <- character()
      if (mm %in% d$Model[sel$g]) parts <- c(parts, "global_top")
      if (mm %in% d$Model[sel$s]) parts <- c(parts, "scope_top")
      if (identical(mm, "Mclaren 570S") && !"global_top" %in% parts && !"scope_top" %in% parts) {
        parts <- c(parts, "highlight")
      }
      paste(parts, collapse = "+")
    }, character(1), USE.NAMES = FALSE)
    md$reason_zh <- vapply(seq_len(nrow(md)), function(i) reason_one(md[i, , drop = FALSE]), character(1))
    movers_list[[sc]] <- md
  }
  movers <- dplyr::bind_rows(movers_list)
  movers <- movers[order(movers$scope, -abs(movers$rank_diff_global), movers$new_rank_global), , drop = FALSE]

  # -------------------------------------------------------------------
  # 9. 审计检查表（旧报告复现 / 23 辆敏感性）
  # -------------------------------------------------------------------
  rs20 <- repro_stats[["old34_n20"]]; rs23 <- repro_stats[["all38_n23"]]
  ks <- km_stats[["old34_n20"]]; ks23 <- km_stats[["all38_n23"]]
  p20s <- pca_store[["old34_n20"]]
  chk <- list()
  add_chk <- function(scope, check_id, description, target, observed, diff = NA_real_,
                      tolerance = NA_real_, required = TRUE, passed, note = "") {
    chk[[length(chk) + 1L]] <<- tibble::tibble(
      scope = scope, check_id = check_id, description = description,
      target = as.character(target), observed = as.character(observed),
      diff = as.numeric(diff), tolerance = as.numeric(tolerance),
      required = as.logical(required), passed = as.logical(passed), note = note
    )
  }
  err20 <- rs20$max_abs_error; err23 <- rs23$max_abs_error
  add_chk("old34_n20", "top10_max_abs_error",
          "旧报告 Top10 的 PC1 复现值最大绝对误差（逐条 vs 旧 HTML）", "0",
          .lc_fmt_g(err20), err20, .LC_TOL_REPRO, TRUE, isTRUE(err20 < .LC_TOL_REPRO),
          paste0("最大误差车型：", rs20$max_abs_error_model))
  add_chk("old34_n20", "top10_rank_exact_matches", "旧报告 Top10 名次逐条一致数", "10",
          as.character(rs20$top10_rank_matches), NA, 0, TRUE,
          isTRUE(rs20$top10_rank_matches == 10L), "旧报告顺序 AMG GT BS → … → Mclaren 570S")
  add_chk("old34_n20", "top10_membership_matches", "旧报告 Top10 成员仍在复现 Top10", "10",
          as.character(rs20$top10_membership_matches), NA, 0, TRUE,
          isTRUE(rs20$top10_membership_matches == 10L))
  add_chk("old34_n20", "sign_flipped", "是否需要对 FactoMineR Dim.1 显式翻符号", "FALSE",
          as.character(rs20$sign_flip), NA, NA, TRUE, identical(rs20$sign_flip, FALSE),
          "旧报告直接取 Dim.1；本数据 hp 载荷为正，旧报告恰好符号正确")
  add_chk("old34_n20", "old_report_sign_correct", "旧报告“HP 为正”的假设恰好正确", "TRUE",
          as.character(rs20$old_report_sign_correct), NA, NA, TRUE,
          identical(rs20$old_report_sign_correct, TRUE),
          "仅动力方向正确；weight/brake 方向错误不能靠翻轴修复")
  add_chk("old34_n20", "kmo_overall_rounded", "KMO overall 与旧报告 0.61 一致（两位小数）", "0.61",
          .lc_fmt(p20s$kmo$overall, 8), abs(p20s$kmo$overall - .LC_TARGET_KMO$overall), 0.005,
          TRUE, isTRUE(round(p20s$kmo$overall, 2) == 0.61))
  item_round_match <- sum(vapply(.LC_ORIENTED, function(m) {
    isTRUE(round(p20s$kmo$items[[m]], 2) == .LC_TARGET_KMO$items[[m]])
  }, logical(1)))
  add_chk("old34_n20", "kmo_item_rounded_matches", "6 项 KMO 逐项 MSA 两位小数与旧报告一致数", "6",
          as.character(item_round_match), NA, 0, TRUE, isTRUE(item_round_match == 6L))
  add_chk("old34_n20", "bartlett_chisq", "Bartlett χ² 与旧报告 74.17805 一致", "74.17805",
          .lc_fmt(p20s$bartlett$chisq, 10), abs(p20s$bartlett$chisq - .LC_TARGET_BARTLETT$chisq),
          1e-4, TRUE, isTRUE(abs(p20s$bartlett$chisq - .LC_TARGET_BARTLETT$chisq) < 1e-4))
  add_chk("old34_n20", "bartlett_df", "Bartlett df 与旧报告 15 一致", "15",
          as.character(p20s$bartlett$df), NA, 0, TRUE, isTRUE(p20s$bartlett$df == 15L))
  add_chk("old34_n20", "bartlett_p", "Bartlett p 与旧报告 7.966855e-10 一致", "7.966855e-10",
          .lc_fmt_g(p20s$bartlett$p, 10), abs(p20s$bartlett$p - .LC_TARGET_BARTLETT$p),
          1e-15, TRUE, isTRUE(abs(p20s$bartlett$p - .LC_TARGET_BARTLETT$p) <= 1e-15))
  add_chk("old34_n20", "kmeans_sizes_match", "旧 KMeans 簇大小与旧报告 6/10/4 一致", "6|10|4",
          paste(ks$sizes, collapse = "|"), NA, 0, TRUE, isTRUE(ks$sizes_match))
  add_chk("old34_n20", "kmeans_between_pct", "旧 KMeans between_SS/total_SS 与旧报告 55.4% 一致", "55.4",
          .lc_fmt(ks$between_pct, 7), abs(round(ks$between_pct, 1) - .LC_TARGET_KM$between_pct),
          0.05, TRUE, isTRUE(ks$between_match), "未四舍五入值为 55.353%; 旧报告打印 55.4%")
  add_chk("old34_n20", "kmeans_ari_category", "旧 KMeans 与 category 的 ARI 与旧报告 0.2297297 一致",
          ".2297297", .lc_fmt(ks$ari_cat, 9), abs(ks$ari_cat - .LC_TARGET_KM$ari_category),
          1e-6, TRUE, isTRUE(ks$ari_match), "旧报告仅显示 ≈0.23；复现为精确 0.2297297")
  add_chk("old34_n20", "kmeans_withinss_max_abs_diff", "旧 KMeans withinss 与旧报告三簇值最大绝对差", "0",
          .lc_fmt_g(ks$withinss_max_diff), ks$withinss_max_diff, 1e-4, TRUE,
          isTRUE(ks$withinss_max_diff < 1e-4))
  add_chk("old34_n20", "kmeans_cluster_labels_match_n", "旧 KMeans 20 辆簇标签与旧报告逐车一致数", "20",
          as.character(ks$labels_match_n), NA, 0, TRUE, isTRUE(ks$labels_match_n == 20L))
  add_chk("old34_n20", "kmeans_centers_max_abs_diff", "旧 KMeans 簇中心与旧报告 7 位小数值最大绝对差", "0",
          .lc_fmt_g(ks$centers_max_diff), ks$centers_max_diff, 1e-5, TRUE,
          isTRUE(ks$centers_max_diff < 1e-5))

  # 23 辆口径：不是“复现失败”，而是样本扩大后的敏感性
  add_chk("all38_n23", "top10_max_abs_error_vs_old_values",
          "把新增 3 辆 bkmr 完整车纳入后，旧 Top10 数值的最大漂移（敏感性，非复现失败）", "—",
          .lc_fmt_g(err23), err23, NA, FALSE, FALSE,
          paste0("漂移最大：", rs23$max_abs_error_model, "；旧值只对旧 20 辆口径成立"))
  add_chk("all38_n23", "top10_rank_matches_vs_old", "旧 Top10 在 23 辆重算口径中名次不变数", "10",
          as.character(rs23$top10_rank_matches), NA, NA, FALSE, FALSE,
          "成员仍是这 10 辆，但 8 辆次序改变（Spearman 0.527 vs 旧报告顺序）")
  add_chk("all38_n23", "top10_membership_matches", "旧 Top10 成员仍在 23 辆重算 Top10", "10",
          as.character(rs23$top10_membership_matches), NA, 0, TRUE,
          isTRUE(rs23$top10_membership_matches == 10L))
  add_chk("all38_n23", "sign_flipped", "23 辆重算是否需翻轴", "FALSE",
          as.character(rs23$sign_flip), NA, NA, TRUE, identical(rs23$sign_flip, FALSE))
  add_chk("all38_n23", "spearman_old20_pc1_vs_old23_pc1", "同一批 20 辆在 20/23 两套旧 PCA 中的 PC1 Spearman 相关",
          "—", .lc_fmt(suppressWarnings(stats::cor(repro_list[["old34_n20"]]$reproduced_pc1,
                                                  repro_list[["all38_n23"]]$reproduced_pc1[match(repro_list[["old34_n20"]]$Model,
                                                                                                  repro_list[["all38_n23"]]$Model)],
                                                  method = "spearman")), 7),
          NA, NA, FALSE, FALSE, "加 3 辆重/慢车后旧 PC1 自身也明显重排；旧排名对样本敏感")
  add_chk("all38_n23", "kmeans_sizes", "23 辆口径旧 KMeans 簇大小（敏感性）", "6|10|4",
          paste(ks23$sizes, collapse = "|"), NA, NA, FALSE, FALSE,
          "加 3 辆后由 6/10/4 变为 5/5/13")
  add_chk("all38_n23", "kmeans_ari_category", "23 辆口径旧 KMeans 与 category ARI（敏感性）", "0.2297",
          .lc_fmt(ks23$ari_cat, 7), abs(ks23$ari_cat - .LC_TARGET_KM$ari_category), NA, FALSE, FALSE,
          "ARI 由 0.230 降至 0.069；旧聚类不稳定")
  checks <- dplyr::bind_rows(chk)

  # -------------------------------------------------------------------
  # 10. 关键数字（key-value）与覆盖
  # -------------------------------------------------------------------
  kv <- list()
  add_kv <- function(scope, metric, value, note = "") {
    kv[[length(kv) + 1L]] <<- tibble::tibble(
      scope = scope, metric = metric,
      value = if (length(value) == 0L || is.na(value)) NA_character_ else as.character(value),
      note = note
    )
  }
  add_num <- function(scope, metric, x, note = "") add_kv(scope, metric, .lc_fmt_g(x, 10), note)
  add_kv("all", "n_cars", n_total)
  add_kv("all", "n_old34", length(old34_idx))
  add_kv("all", "n_old20", length(old20_idx))
  add_kv("all", "n_all23", length(all23_idx))
  add_kv("all", "n_bkmr_missing_dropped", length(dropped_models))
  add_kv("all", "n_bkmr_missing_within_old34", sum(is.na(cars$bkmr[old34_idx])))
  add_kv("all", "n_new_cars_not_in_old34", n_total - length(old34_idx))
  add_num("old34_n20", "max_abs_error_vs_old_top10", err20, "逐条 vs 旧 HTML Top10")
  add_kv("old34_n20", "top10_rank_matches", rs20$top10_rank_matches)
  add_kv("old34_n20", "top10_membership_matches", rs20$top10_membership_matches)
  add_kv("old34_n20", "sign_flipped", rs20$sign_flip)
  add_kv("old34_n20", "old_report_sign_correct", rs20$old_report_sign_correct)
  add_num("old34_n20", "pc1_var_pct", p20s$var_pct[1])
  add_num("old34_n20", "pc2_var_pct", p20s$var_pct[2])
  add_num("old34_n20", "pc1_pc2_cum_pct", sum(p20s$var_pct[1:2]))
  add_num("old34_n20", "kmo_overall", p20s$kmo$overall)
  add_num("old34_n20", "bartlett_chisq", p20s$bartlett$chisq)
  add_num("old34_n20", "bartlett_df", p20s$bartlett$df)
  add_num("old34_n20", "bartlett_p", p20s$bartlett$p)
  add_num("old34_n20", "spearman_pc1_vs_new_score", p20s$cpair$spearman)
  add_num("old34_n20", "kendall_pc1_vs_new_score", p20s$cpair$kendall)
  add_num("old34_n20", "pearson_pc1_vs_new_score", p20s$cpair$pearson)
  add_num("old34_n20", "corr_pc1_vs_weight", p20s$cor_size[["weight"]])
  add_num("old34_n20", "corr_pc1_vs_disp", p20s$cor_size[["disp"]])
  add_num("old34_n20", "corr_pc1_vs_width", p20s$cor_size[["width"]])
  add_num("old34_n20", "kmeans_between_pct", ks$between_pct)
  add_kv("old34_n20", "kmeans_sizes", paste(ks$sizes, collapse = "|"))
  add_num("old34_n20", "kmeans_ari_vs_category", ks$ari_cat)
  add_num("old34_n20", "ari_legacy20_vs_new_kmeans", ks$ari_newkm)
  add_num("old34_n20", "ari_legacy20_vs_new_grade", ks$ari_grade)
  add_num("old34_n20", "mean_new_score", mean(rank_compare$new_score[rank_compare$scope == "old34_n20"]))
  add_num("all38_n23", "max_abs_error_vs_old_top10", err23)
  add_kv("all38_n23", "top10_rank_matches", rs23$top10_rank_matches)
  add_kv("all38_n23", "top10_membership_matches", rs23$top10_membership_matches)
  add_kv("all38_n23", "sign_flipped", rs23$sign_flip)
  add_num("all38_n23", "pc1_var_pct", p23$var_pct[1])
  add_num("all38_n23", "kmo_overall", p23$kmo$overall)
  add_num("all38_n23", "bartlett_chisq", p23$bartlett$chisq)
  add_num("all38_n23", "bartlett_p", p23$bartlett$p)
  add_num("all38_n23", "spearman_pc1_vs_new_score", p23$cpair$spearman)
  add_num("all38_n23", "kendall_pc1_vs_new_score", p23$cpair$kendall)
  add_num("all38_n23", "pearson_pc1_vs_new_score", p23$cpair$pearson)
  add_num("all38_n23", "corr_pc1_vs_weight", p23$cor_size[["weight"]])
  add_num("all38_n23", "kmeans_between_pct", ks23$between_pct)
  add_kv("all38_n23", "kmeans_sizes", paste(ks23$sizes, collapse = "|"))
  add_num("all38_n23", "kmeans_ari_vs_category", ks23$ari_cat)
  add_num("all38_n23", "ari_legacy23_vs_new_kmeans", ks23$ari_newkm)
  add_num("all38_n23", "ari_legacy23_vs_new_grade", ks23$ari_grade)
  add_num("cross_scope", "spearman_old20_pc1_vs_old23_pc1",
          suppressWarnings(stats::cor(repro_list[["old34_n20"]]$reproduced_pc1,
                                      repro_list[["all38_n23"]]$reproduced_pc1[match(repro_list[["old34_n20"]]$Model,
                                                                                      repro_list[["all38_n23"]]$Model)],
                                      method = "spearman")))
  add_num("cross_scope", "pearson_old20_pc1_vs_old23_pc1",
          suppressWarnings(stats::cor(repro_list[["old34_n20"]]$reproduced_pc1,
                                      repro_list[["all38_n23"]]$reproduced_pc1[match(repro_list[["old34_n20"]]$Model,
                                                                                      repro_list[["all38_n23"]]$Model)],
                                      method = "pearson")))
  add_num("cross_scope", "ari_legacy20_vs_legacy23",
          .lc_ari(km_lab_store[["old34_n20"]][old20_models], km_lab_store[["all38_n23"]][old20_models]),
          "同一批 20 辆，旧 KMeans 在 20/23 两套数据上的簇标签一致性")

  # 覆盖（旧法看不到的 15 辆）
  old_elig23 <- !is.na(cars$bkmr)
  top10_idx <- which(st$new_rank <= 10L)
  top20_idx <- which(st$new_rank <= 20L)
  m760_i <- match("BMW M760Li", st$Model)
  m760_new <- if (is.na(m760_i)) NA_integer_ else st$new_rank[m760_i]
  n_drop_above_m760 <- if (is.na(m760_new)) NA_integer_ else
    as.integer(sum(is.na(cars$bkmr) & st$new_rank < m760_new))
  best_drop_i <- which(is.na(cars$bkmr) & st$new_rank == min(st$new_rank[is.na(cars$bkmr)]))
  add_kv("coverage", "n_dropped_in_new_top10", sum(!old_elig23[top10_idx]))
  add_kv("coverage", "n_dropped_in_new_top20", sum(!old_elig23[top20_idx]))
  add_kv("coverage", "n_old_eligible_in_new_top10", sum(old_elig23[top10_idx]))
  add_kv("coverage", "n_old_eligible_in_new_top20", sum(old_elig23[top20_idx]))
  add_kv("coverage", "n_old20_in_new_top10", sum(st$Model[top10_idx] %in% old20_models))
  add_kv("coverage", "n_old20_in_new_top20", sum(st$Model[top20_idx] %in% old20_models))
  add_kv("coverage", "n_new_top10_all_supercar",
         sum(as.character(cars$category[match(st$Model[top10_idx], cars$Model)]) == "Supercar"))
  add_kv("coverage", "n_old_top10_performance_car",
         sum(as.character(cars$category[match(.LC_TARGET_TOP10$Model, cars$Model)]) == "Performance_Car"))
  add_kv("coverage", "n_new_top10_performance_car",
         sum(as.character(cars$category[match(st$Model[top10_idx], cars$Model)]) == "Performance_Car"))
  add_kv("coverage", "best_dropped_model", as.character(cars$Model[best_drop_i]))
  add_kv("coverage", "best_dropped_new_rank", as.integer(st$new_rank[best_drop_i]))
  add_kv("coverage", "n_dropped_above_m760li", n_drop_above_m760)
  add_kv("coverage", "new_top1", st$Model[which(st$new_rank == 1L)[1]])
  add_kv("coverage", "old_top1", .LC_TARGET_TOP10$Model[1])
  if (!is.na(m760_i)) {
    add_kv("m760li", "new_rank_global", st$new_rank[m760_i])
    add_kv("m760li", "new_rank_within20",
           rank_compare$new_rank_scope[rank_compare$scope == "old34_n20" & rank_compare$Model == "BMW M760Li"])
    add_kv("m760li", "new_rank_within23",
           rank_compare$new_rank_scope[rank_compare$scope == "all38_n23" & rank_compare$Model == "BMW M760Li"])
    add_kv("m760li", "old_rank_20",
           rank_compare$old_rank[rank_compare$scope == "old34_n20" & rank_compare$Model == "BMW M760Li"])
    add_kv("m760li", "old_rank_23",
           rank_compare$old_rank[rank_compare$scope == "all38_n23" & rank_compare$Model == "BMW M760Li"])
    add_kv("m760li", "new_score", .lc_fmt_g(st$score[m760_i], 8))
    for (col in c("s_equal", "s_topsis", "s_ahp", "s_pca", "s_critic")) {
      if (col %in% names(st)) {
        add_kv("m760li", paste0("rank_", col),
               as.integer(rank(-as.numeric(st[[col]]), ties.method = "min"))[m760_i],
               "对照方法排名；最终 score 才是新方法主口径")
      }
    }
  }
  # 旧/新权重关键数
  for (i in seq_len(nrow(weights))) {
    m <- weights$metric[i]
    add_num("weights_old20", paste0("implied_signed_pct_", m), weights$old20_implied_signed_pct[i])
    add_num("weights_old20", paste0("implied_abs_pct_", m), weights$old20_implied_abs_pct[i])
  }
  for (m in .LC_CORE5) {
    add_num("weights_new", paste0("weight_pct_", m), 100 * w_new[[m]])
  }

  key_values <- dplyr::bind_rows(kv)

  # -------------------------------------------------------------------
  # 11. 汇总返回
  # -------------------------------------------------------------------
  counts <- list(
    n_cars = n_total, n_old34 = length(old34_idx), n_old20 = length(old20_idx),
    n_all23 = length(all23_idx), n_dropped = length(dropped_models),
    n_dropped_old34 = sum(is.na(cars$bkmr[old34_idx])),
    n_new_cars = n_total - length(old34_idx)
  )
  coverage <- list(
    n_dropped = length(dropped_models),
    n_dropped_in_new_top10 = sum(!old_elig23[top10_idx]),
    n_dropped_in_new_top20 = sum(!old_elig23[top20_idx]),
    n_old_eligible_in_new_top10 = sum(old_elig23[top10_idx]),
    n_old_eligible_in_new_top20 = sum(old_elig23[top20_idx]),
    best_dropped_model = as.character(cars$Model[best_drop_i]),
    best_dropped_new_rank = as.integer(st$new_rank[best_drop_i]),
    n_dropped_above_m760li = n_drop_above_m760,
    dropped_new_ranks = sort(as.integer(st$new_rank[is.na(cars$bkmr)]))
  )
  elapsed <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
  if (verbose) .log(sprintf("旧版对照完成：%.2fs；旧 Top10 最大误差 %.3g；旧 KMeans sizes=%s、between=%.2f%%、ARI %.4f",
                            elapsed, err20, paste(ks$sizes, collapse = "/"),
                            ks$between_pct, ks$ari_cat))

  km_members_all <- dplyr::bind_rows(km_members_list)
  km_members_all <- km_members_all[order(match(km_members_all$scope, scope_order),
                                          km_members_all$old_rank), , drop = FALSE]

  list(
    reproduction = tibble::as_tibble(reproduction),
    rank_compare = tibble::as_tibble(rank_compare),
    diagnosis = tibble::as_tibble(diagnosis),
    dropped = tibble::as_tibble(dropped),
    kmeans_legacy = list(
      summary = tibble::as_tibble(km_summary),
      members = tibble::as_tibble(km_members_all),
      centers = tibble::as_tibble(dplyr::bind_rows(km_centers_list)),
      old_report_targets = .LC_TARGET_KM
    ),
    summary = list(
      pca_summary = tibble::as_tibble(pca_summary),
      weights = tibble::as_tibble(weights),
      contributions = tibble::as_tibble(contributions),
      movers = tibble::as_tibble(movers),
      new_ranking = tibble::as_tibble(new_ranking),
      checks = tibble::as_tibble(checks),
      key_values = tibble::as_tibble(key_values),
      new_weights = w_new,
      new_weights_fit = wfit,
      counts = counts,
      coverage = coverage,
      score_source = score_src,
      elapsed_sec = elapsed
    )
  ) -> out
  attr(out, "score_source") <- score_src
  attr(out, "old_report_top10") <- .LC_TARGET_TOP10
  attr(out, "score_alignment") <- "pct_* columns matched by Model; attr(percentile_matrix) NOT used"
  out
}

# ---------------------------------------------------------------------
# 12. 绘图
# ---------------------------------------------------------------------
.lc_theme <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "Microsoft YaHei") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2.5, colour = .LC_COL$ink),
      plot.subtitle = ggplot2::element_text(size = base_size - 0.6, colour = "grey35", lineheight = 1.12),
      plot.caption = ggplot2::element_text(size = base_size - 2, colour = "grey45", hjust = 0),
      plot.title.position = "plot",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey92", linewidth = 0.3),
      panel.grid.major.x = ggplot2::element_line(colour = "grey94", linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = "grey25"),
      axis.title = ggplot2::element_text(colour = "grey25"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold", size = base_size - 1),
      legend.text = ggplot2::element_text(size = base_size - 1.3),
      plot.margin = ggplot2::margin(8, 12, 6, 8)
    )
}

.lc_slope_panel <- function(d, col_old, col_new, hi, title, subtitle, y_max,
                            xlab_old, xlab_new) {
  d <- d[order(d[[col_old]]), , drop = FALSE]
  d$old_y <- -d[[col_old]]
  d$new_y <- -d[[col_new]]
  d$highlight <- factor(ifelse(d$Model %in% hi, "重点", "其他"), levels = c("重点", "其他"))
  d$dir <- factor(ifelse(d[[col_new]] > d[[col_old]], "新法下滑",
                         ifelse(d[[col_new]] < d[[col_old]], "新法上升", "持平")),
                  levels = c("新法上升", "新法下滑", "持平"))
  d_hi <- d[d$highlight == "重点", , drop = FALSE]
  d_oth <- d[d$highlight == "其他", , drop = FALSE]
  breaks <- sort(unique(c(1, seq(5, y_max, by = 5), y_max)))
  ggplot2::ggplot() +
    ggplot2::geom_segment(data = d, ggplot2::aes(x = 1, y = old_y, xend = 2, yend = new_y,
                                                colour = dir, linewidth = highlight, alpha = highlight)) +
    ggplot2::geom_point(data = d, ggplot2::aes(x = 1, y = old_y, colour = dir, alpha = highlight),
                        size = 1.7, show.legend = FALSE) +
    ggplot2::geom_point(data = d, ggplot2::aes(x = 2, y = new_y, colour = dir, alpha = highlight),
                        size = 1.7, show.legend = FALSE) +
    ggplot2::geom_text(data = d_oth, ggplot2::aes(x = 0.92, y = old_y, label = Model),
                       hjust = 1, size = 2.55, colour = "grey45", family = "Microsoft YaHei") +
    ggplot2::geom_text(data = d_oth, ggplot2::aes(x = 2.08, y = new_y, label = Model),
                       hjust = 0, size = 2.55, colour = "grey45", family = "Microsoft YaHei") +
    ggplot2::geom_text(data = d_hi, ggplot2::aes(x = 0.92, y = old_y, label = Model),
                       hjust = 1, size = 2.8, fontface = "bold", colour = .LC_COL$ink,
                       family = "Microsoft YaHei") +
    ggplot2::geom_text(data = d_hi, ggplot2::aes(x = 2.08, y = new_y, label = Model),
                       hjust = 0, size = 2.8, fontface = "bold", colour = .LC_COL$ink,
                       family = "Microsoft YaHei") +
    ggplot2::scale_colour_manual(values = c("新法上升" = .LC_COL$up, "新法下滑" = .LC_COL$down,
                                            "持平" = "grey55"), name = NULL) +
    ggplot2::scale_linewidth_manual(values = c("重点" = 1.05, "其他" = 0.32), guide = "none") +
    ggplot2::scale_alpha_manual(values = c("重点" = 0.98, "其他" = 0.32), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(0.22, 2.78), breaks = c(1, 2),
                               labels = c(xlab_old, xlab_new), expand = ggplot2::expansion(add = 0)) +
    ggplot2::scale_y_continuous(limits = c(-y_max - 0.7, -0.3), breaks = -breaks,
                               labels = breaks, expand = ggplot2::expansion(add = 0)) +
    ggplot2::labs(title = title, subtitle = subtitle, x = NULL, y = "名次（1 = 最高）") +
    .lc_theme(10) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(face = "bold", size = 9.5),
                   plot.margin = ggplot2::margin(6, 14, 6, 14))
}

.lc_plot_rank <- function(res) {
  rc <- res$rank_compare
  d20 <- rc[rc$scope == "old34_n20", , drop = FALSE]
  # 官方 20 辆口径下全池名次变化最大的 8 辆 + Mclaren（唯一上升典型）
  hiA <- unique(c(
    d20$Model[order(-abs(d20$rank_diff_global), d20$new_rank_global, d20$old_rank)][seq_len(min(8L, nrow(d20)))],
    "Mclaren 570S"
  ))
  # 同池 20 辆内变化最大的 5 辆 + 重点典型
  hiB <- unique(c(
    d20$Model[order(-abs(d20$rank_diff_scope), d20$new_rank_scope, d20$old_rank)][seq_len(min(5L, nrow(d20)))],
    "Mclaren 570S", "911 Carrera 4S", "BMW M760Li", "Audi RS6", "AMG C63 S"
  ))
  cp20 <- res$summary$pca_summary[res$summary$pca_summary$scope == "old34_n20", ]
  cp23 <- res$summary$pca_summary[res$summary$pca_summary$scope == "all38_n23", ]

  pA <- .lc_slope_panel(
    d20, "old_rank", "new_rank_global", hiA,
    "A  全池名次：旧 PC1（20 辆）→ 新 score（38 辆全池）",
    sprintf(paste0("右轴新榜多了 15 辆旧法因 bkmr 缺失完全看不到的车（新 Top10 中 8 辆）。\n",
                   "Spearman ρ = %.3f，Kendall τ = %.3f；这里的变化 = 重加权 + 样本扩容。"),
            cp20$corr_score_spearman, cp20$corr_score_kendall),
    y_max = 38, xlab_old = "旧 PC1 名次\n(20 辆)", xlab_new = "新 score 名次\n(38 辆全池)"
  )
  pB <- .lc_slope_panel(
    d20, "old_rank", "new_rank_scope", hiB,
    "B  同池名次：旧 PC1 → 新 score（都只在 20 辆内排）",
    sprintf(paste0("只换评分口径、不换样本。Spearman ρ = %.3f。\n",
                   "M760Li 3→12；RS6 4→11；RS4 13→17；Mclaren 10→1；911 Carrera 4S 14→7。"),
            cp20$corr_score_spearman),
    y_max = 20, xlab_old = "旧 PC1 名次\n(20 辆)", xlab_new = "新 score 名次\n(20 辆内)"
  )
  cap <- sprintf(paste0("数据：output/tables/scores_final.csv；旧报告：ZEE Studies 2026.Rmd L213–296，旧 HTML 控制台。",
                        "\n20 辆口径复现最大绝对误差 %.2e（Top10 名次 10/10 一致）。23 辆重算口径：M760Li 9→25（同池 9→12），",
                        "旧→新 score 的 Spearman ρ=%.3f。详见 legacy_compare_rank.csv / legacy_compare_rank_20.csv。"),
                 cp20$max_abs_error_vs_old_top10, cp23$corr_score_spearman)
  patchwork::wrap_plots(pA, pB, ncol = 2) +
    patchwork::plot_annotation(
      title = "旧 PC1 名次 vs 新 score 名次（旧报告 20 辆口径）",
      subtitle = "红色=新法名次下滑；蓝色=新法名次上升。颜色深浅与粗线突出重点变化车型；右侧标签为其新名次。",
      caption = cap,
      theme = ggplot2::theme(
        text = ggplot2::element_text(family = "Microsoft YaHei"),
        plot.title = ggplot2::element_text(family = "Microsoft YaHei", face = "bold", size = 17, colour = .LC_COL$ink),
        plot.subtitle = ggplot2::element_text(family = "Microsoft YaHei", size = 10, colour = "grey35"),
        plot.caption = ggplot2::element_text(family = "Microsoft YaHei", size = 8.3, colour = "grey45", hjust = 0, lineheight = 1.15),
        plot.margin = ggplot2::margin(10, 12, 8, 12)
      )
    )
}

.lc_plot_diagnosis <- function(res) {
  dg <- res$diagnosis
  ld <- dg[dg$section == "pc1_loading", , drop = FALSE]
  lev_old <- c("weight_score", "brake_score", "spup_score", "maxsp", "torque", "hp")
  lab_old <- c(hp = "hp 功率", torque = "torque 扭矩", maxsp = "maxsp 极速",
               spup_score = "spup_score\n加速(翻正)", brake_score = "brake_score\n制动(翻正)",
               weight_score = "weight_score\n质量(翻正)")
  ld$metric_lab <- factor(lab_old[ld$metric], levels = rev(lab_old[lev_old]))
  ld20 <- ld[ld$scope == "old34_n20", , drop = FALSE]
  ld23 <- ld[ld$scope == "all38_n23", , drop = FALSE]
  ld20$sign <- factor(ifelse(ld20$loading >= 0, "正载荷", "负载荷"), levels = c("正载荷", "负载荷"))
  pA <- ggplot2::ggplot() +
    ggplot2::geom_col(data = ld20, ggplot2::aes(x = metric_lab, y = loading, fill = sign),
                      width = 0.64) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.35) +
    ggplot2::geom_point(data = ld23, ggplot2::aes(x = metric_lab, y = loading, shape = "23 辆重算"),
                        colour = "grey10", size = 3.1) +
    ggplot2::geom_text(data = ld20,
                       ggplot2::aes(x = metric_lab, y = loading,
                                    label = sprintf("%+.2f", loading),
                                    hjust = ifelse(loading >= 0, -0.22, 1.22)),
                       size = 2.7, colour = "grey15", family = "Microsoft YaHei") +
    ggplot2::scale_fill_manual(values = c("正载荷" = .LC_COL$up, "负载荷" = .LC_COL$down), name = NULL) +
    ggplot2::scale_shape_manual(values = c("23 辆重算" = 18), name = NULL) +
    ggplot2::scale_y_continuous(limits = c(-1.08, 1.18), breaks = seq(-1, 1, 0.5),
                               expand = ggplot2::expansion(add = 0)) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "(a) 旧 PC1 载荷：重与长制动被奖励",
      subtitle = paste0("柱=20 辆旧口径；菱形=23 辆重算。载荷=指标与 PC1 的相关。\n",
                        "weight_score=-weight、brake_score=-bkmr 已翻正为“越大越好”；旧 PC1 仍给负权重，",
                        "等效于奖励车重、奖励长制动。"),
      x = NULL, y = "PC1 载荷"
    ) +
    .lc_theme(9.8) +
    ggplot2::theme(legend.box = "horizontal", legend.margin = ggplot2::margin(0, 0, 0, 0))

  wts <- res$summary$weights
  wl <- dplyr::bind_rows(
    tibble::tibble(metric = wts$metric, series = "旧 PC1 隐含权重（20 辆，有符号）",
                   value = wts$old20_implied_signed_pct),
    tibble::tibble(metric = wts$metric, series = "新 score 集成权重",
                   value = wts$new_weight_pct)
  )
  wl$metric_lab <- factor(lab_old[wl$metric], levels = rev(lab_old[lev_old]))
  wl$series <- factor(wl$series, levels = c("旧 PC1 隐含权重（20 辆，有符号）", "新 score 集成权重"))
  wl$value_label <- ifelse(is.na(wl$value), "未纳入",
                           ifelse(wl$value >= 0, sprintf("%+.1f%%", wl$value), sprintf("%.1f%%", wl$value)))
  wl$hjust <- ifelse(is.na(wl$value), 0.5, ifelse(wl$value >= 0, -0.18, 1.18))
  wl_plot <- wl[!is.na(wl$value), , drop = FALSE]
  pB <- ggplot2::ggplot(wl_plot, ggplot2::aes(x = metric_lab, y = value, fill = series)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.66) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey35", linewidth = 0.35) +
    ggplot2::geom_text(data = wl_plot, ggplot2::aes(label = value_label, hjust = hjust),
                       position = ggplot2::position_dodge(width = 0.78),
                       size = 2.55, colour = "grey15", family = "Microsoft YaHei") +
    ggplot2::scale_fill_manual(values = c("旧 PC1 隐含权重（20 辆，有符号）" = .LC_COL$down,
                                          "新 score 集成权重" = .LC_COL$up), name = NULL) +
    ggplot2::scale_y_continuous(limits = c(-27, 33), breaks = seq(-20, 30, 10),
                               expand = ggplot2::expansion(add = 0)) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "(b) 隐含权重：旧法反扣轻量化，新法全部正权",
      subtitle = paste0("旧 = PC1 对样本 z 的标准化系数 b，按 Σ|b| 归一（等权=16.7%）；新 = 集成权重（等权=20%）。\n",
                        "旧法 weight −17.8%（越重越加分）、brake −3.0%（越长越加分）；新法 weight +22.6%（越轻越好），bkmr 未纳入。"),
      x = NULL, y = "权重（%）"
    ) +
    .lc_theme(9.8) +
    ggplot2::theme(legend.box = "horizontal", legend.margin = ggplot2::margin(0, 0, 0, 0))

  # (c) 旧法丢弃的 15 辆在新榜的位置
  dr <- res$dropped
  dr$lab <- factor(dr$Model, levels = rev(dr$Model[order(dr$new_rank_global)]))
  dr$group <- factor(ifelse(dr$new_rank_global <= 10, "新 Top10", "新 Top11–38"),
                     levels = c("新 Top10", "新 Top11–38"))
  pC <- ggplot2::ggplot(dr, ggplot2::aes(x = new_rank_global, y = lab)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = new_rank_global, yend = lab, colour = group),
                          linewidth = 0.55, alpha = 0.75) +
    ggplot2::geom_point(ggplot2::aes(colour = group), size = 2.6) +
    ggplot2::geom_vline(xintercept = 25, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%d (%.1f)", new_rank_global, new_score)),
                       hjust = -0.12, size = 2.55, colour = "grey20", family = "Microsoft YaHei") +
    ggplot2::scale_colour_manual(values = c("新 Top10" = .LC_COL$accent, "新 Top11–38" = .LC_COL$teal),
                                 name = NULL) +
    ggplot2::scale_x_continuous(limits = c(0, 47), breaks = c(1, 10, 20, 25, 30, 38),
                               expand = ggplot2::expansion(add = 0)) +
    ggplot2::labs(
      title = "(c) 旧法丢弃的 15 辆：在新 score 中排第几",
      subtitle = paste0("bkmr 缺失 → 旧 PCA 全部看不到。8/15 进新 Top10，13/15 排在 M760Li（新25）之前；\n",
                        "旧法 Top10 中 8 辆、Top20 中 13 辆实际是新法眼里的“被丢弃车”。虚线 = M760Li 新名次 25。"),
      x = "新 score 名次（38 辆全池）", y = NULL
    ) +
    .lc_theme(9.8) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(size = 7.2))

  # (d) 旧 KMeans 在 PC1–PC2 平面
  kmem <- res$kmeans_legacy$members
  kd <- kmem[kmem$scope == "old34_n20", , drop = FALSE]
  kd$cluster <- factor(kd$cluster, levels = 1:3)
  cent <- stats::aggregate(cbind(pc1, pc2) ~ cluster, data = kd, FUN = mean)
  pD <- ggplot2::ggplot(kd, ggplot2::aes(x = pc1, y = pc2, colour = cluster, shape = category)) +
    ggplot2::geom_point(size = 2.5, alpha = 0.92) +
    ggplot2::geom_point(data = cent, ggplot2::aes(x = pc1, y = pc2), inherit.aes = FALSE,
                        shape = 4, size = 4.2, colour = "grey10", stroke = 1.0) +
    ggrepel::geom_text_repel(
      data = kd, ggplot2::aes(x = pc1, y = pc2, label = Model),
      inherit.aes = FALSE, size = 2.25, colour = "grey20", family = "Microsoft YaHei",
      max.overlaps = Inf, box.padding = 0.18, point.padding = 0.08, min.segment.length = 0,
      segment.colour = "grey75", segment.size = 0.25, seed = 123
    ) +
    ggplot2::scale_colour_manual(values = c("1" = .LC_COL$up, "2" = .LC_COL$accent, "3" = .LC_COL$down),
                                 name = "旧簇") +
    ggplot2::scale_shape_manual(values = c("Performance_Car" = 16, "Supercar" = 17), name = "category") +
    ggplot2::labs(
      title = "(d) 旧 KMeans（k=3, nstart=25, seed=123）",
      subtitle = paste0("簇大小 6/10/4；between_SS/total_SS=55.4%；ARI vs category=0.230。\n",
                        "聚类用 6 维标准化指标；图为 PC1–PC2 投影（PC1 55.1%，PC2 23.8%）。× = 簇中心。"),
      x = "PC1（55.1%）", y = "PC2（23.8%）"
    ) +
    .lc_theme(9.8) +
    ggplot2::theme(legend.box = "horizontal", legend.margin = ggplot2::margin(0, 0, 0, 0))

  patchwork::wrap_plots(pA, pB, pC, pD, ncol = 2, heights = c(1, 1.08)) +
    patchwork::plot_annotation(
      title = "旧 PC1 诊断：它实际在奖励什么？",
      subtitle = "旧 PCA 的“6 项等权”并不成立：hp/torque/maxsp/spup 主导，weight 与 brake 方向相反；KMO 仅 0.61，PC1 只解释 55.1% 方差。",
      caption = paste0("旧 PCA：FactoMineR::PCA(scale.unit=TRUE)，n=20；载荷/隐含权重/方差/KMO/Bartlett 详见 legacy_compare_diagnosis.csv 与 legacy_compare_pca_summary.csv。",
                       "旧 KMeans 的簇标签、簇中心与旧报告逐项核对见 legacy_compare_kmeans*.csv。"),
      theme = ggplot2::theme(
        text = ggplot2::element_text(family = "Microsoft YaHei"),
        plot.title = ggplot2::element_text(family = "Microsoft YaHei", face = "bold", size = 17, colour = .LC_COL$ink),
        plot.subtitle = ggplot2::element_text(family = "Microsoft YaHei", size = 9.8, colour = "grey35", lineheight = 1.15),
        plot.caption = ggplot2::element_text(family = "Microsoft YaHei", size = 8.2, colour = "grey45", hjust = 0, lineheight = 1.15),
        plot.margin = ggplot2::margin(10, 12, 8, 12)
      )
    )
}

# ---------------------------------------------------------------------
# 13. 导出
# ---------------------------------------------------------------------
export_legacy_compare <- function(res,
                                  tables_dir = file.path(CFG$paths$tables),
                                  figures_dir = file.path(CFG$paths$figures)) {
  if (!is.list(res) || !all(c("reproduction", "rank_compare", "diagnosis", "dropped",
                              "kmeans_legacy", "summary") %in% names(res))) {
    stop("res 必须是 run_legacy_compare() 的返回值。")
  }
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  wr <- function(df, name) {
    p <- file.path(tables_dir, name)
    readr::write_csv(df, p, na = "")
    paths <<- c(paths, stats::setNames(p, name))
    invisible(p)
  }

  # --- 任务要求的四张表 ---
  wr(res$reproduction, "legacy_compare_reproduction.csv")
  wr(res$rank_compare[res$rank_compare$scope == "all38_n23", , drop = FALSE],
     "legacy_compare_rank.csv")
  wr(res$diagnosis, "legacy_compare_diagnosis.csv")
  wr(res$dropped, "legacy_compare_dropped.csv")

  # --- 支撑表 ---
  wr(res$rank_compare[res$rank_compare$scope == "old34_n20", , drop = FALSE],
     "legacy_compare_rank_20.csv")
  wr(res$summary$checks, "legacy_compare_checks.csv")
  wr(res$summary$pca_summary, "legacy_compare_pca_summary.csv")
  wr(res$summary$weights, "legacy_compare_weights.csv")
  wr(res$summary$contributions, "legacy_compare_contributions.csv")
  wr(res$summary$movers, "legacy_compare_movers.csv")
  wr(res$summary$new_ranking, "legacy_compare_new_ranking.csv")
  wr(res$summary$key_values, "legacy_compare_summary.csv")
  wr(res$kmeans_legacy$summary, "legacy_compare_kmeans.csv")
  wr(res$kmeans_legacy$members, "legacy_compare_kmeans_members.csv")
  wr(res$kmeans_legacy$centers, "legacy_compare_kmeans_centers.csv")

  # --- 图（最多 2 张）---
  p_rank <- .lc_plot_rank(res)
  f_rank <- file.path(figures_dir, "legacy_compare.png")
  ggplot2::ggsave(f_rank, p_rank, width = 18, height = 12.6, dpi = 150, bg = "white")
  paths <- c(paths, stats::setNames(f_rank, "legacy_compare.png"))

  p_diag <- .lc_plot_diagnosis(res)
  f_diag <- file.path(figures_dir, "legacy_compare_diagnosis.png")
  ggplot2::ggsave(f_diag, p_diag, width = 19, height = 15.5, dpi = 150, bg = "white")
  paths <- c(paths, stats::setNames(f_diag, "legacy_compare_diagnosis.png"))

  .log("legacy_compare 已导出 ", length(paths), " 个文件：",
       paste(basename(paths), collapse = ", "))
  invisible(paths)
}

# ---------------------------------------------------------------------
# 14. standalone 入口
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  if (!exists("CFG")) source(file.path("R", "00_config.R"))
  if (!exists("load_our_cars", mode = "function")) source(file.path("R", "01_data.R"))
  cars <- load_our_cars(verbose = TRUE)
  res <- run_legacy_compare(cars, score_tbl = NULL, verbose = TRUE)
  export_legacy_compare(res)
}
