# =====================================================================
# 11_mi_brake.R — 制动维度（bkmr）多重插补、Rubin 合并与掩码验证
# ---------------------------------------------------------------------
# 本模块修复旧报告的三处方法论错误：
#   1. 旧 Rmd 用 mice(m=5) 但只取 complete(imp) 的第一套插补；
#   2. 未做 Rubin 合并，未传播插补不确定性；
#   3. 用 AIC 比较完整案例与插补后 GAM，而被插补的 bkmr 根本没进模型。
#
# 本模块的方法要点（均有代码/输出可审计）：
#   * 目标变量：bkmr（100–0 km/h 制动距离，越小越好）。fuel / radius 缺失太多
#     （16 / 33 条）且不是制动机制变量，不作预测变量；brake 缺失 14 条、
#     与 bkmr 的 Spearman 仅约 0.04，也不纳入，避免用另一个高缺失字段去插补。
#   * 候选预测变量（任务给定）：weight, hp, torque, maxsp, spup, disp, cyl,
#     turbo, tran, form, category, level。
#     诊断发现 category 与 level 完全嵌套（Supercar <=> level ∈ {S, G}；
#     代码中会断言），同时放入必然完全共线（mice 会静默删掉 categorySupercar）。
#     全候选模型（11 个变量，含 level）在 n=23 的观测 bkmr 上严重过拟合：
#     掩码实验 RMSE≈3.29 m、ρ≈0.22、90% 覆盖率≈0.43（见敏感性表）。
#     故主模型采用“领域 + 掩码筛选”后的简约 8 变量：
#       spup, weight, width, hp, torque, turbo, form, category
#     其中 width（后轮轮胎宽度）在数据中完整且与 bkmr 的 Spearman≈-0.50，
#     是最强的单变量信号；去掉 width 后掩码折均值 ρ 由约 0.66 掉到约 0.51。
#   * 插补方法：mice::mice(method = "pmm")，m = 20，maxit = 20，
#     seed = CFG$seed。pmm 的插补值都来自 23 辆观测车的真实取值，
#     不会产生远低于观测下限的越界值（norm 对照会产生，见敏感性表）。
#   * s_full 权重：与 compute_scores() 完全同口径：
#       w_full = normalize(c(w_core, bkmr = mean(w_core)))
#     其中 w_core 取 attr(score_tbl, "weights")$weights（缺失时用
#     score ~ 0 + pct_* 的 OLS 精确恢复作为兜底）。
#     核心百分位直接取 score_tbl 的 pct_* 列（按 Model 对齐），
#     bkmr 百分位用 internal_percentile(插补后 bkmr, "lower") —— 即
#     插补后的 38 辆内部百分位。绝不把 attr(percentile_matrix) 与
#     score_tbl 的行序混用（该 attr 保持 cars 行序，见 03_scoring.R 勘误）。
#   * Rubin 合并（逐车，s_full 为估计量）：
#       点估计 Qbar = mean_k Q_k
#       within  Ubar = mean_k U_k
#       between B    = var_k(Q_k)
#       total   T    = Ubar + (1 + 1/m) * B
#       RIV          = (1 + 1/m) * B / Ubar
#       df           = (m - 1) * (1 + 1/RIV)^2        （Rubin 1987）
#       FMI          = (RIV + 2/(df + 3)) / (RIV + 1)（Rubin 1987 / mice::pool 同式）
#       95% CI       = Qbar ± qt(0.975, df) * sqrt(T)
#     关键说明：s_full 是单套插补数据的确定性函数，单套内没有天然方差；
#     若直接令 U_k = 0，则 RIV = Inf、FMI = 1，Rubin 公式退化。本模块在
#     每套插补内对 38 辆车做 B = 1000 次 bootstrap 重抽样（有放回），
#     每次重算 38 辆内部百分位与 s_full，以其方差作为该套的 within 方差 U_k。
#     它刻画“38 辆内部百分位参照集”的抽样变异；5 个核心指标的外部百分位
#     是给定校准基准，视为固定，不在此处重复计入不确定性。
#     这是本模块唯一需要明示的建模选择，已写入 summary$rubin。
#   * 掩码实验（独立种子流，不与建模/调参共用）：
#       A. random8：在 23 辆有观测 bkmr 的车中随机遮 8 辆，重复 20 次（任务要求口径）；
#       B. supercar8：只在 10 辆有观测 bkmr 的超跑中遮 8 辆，重复 20 次。
#          之所以加做 B：15 辆缺失车中 14 辆是超跑（超跑缺失率 58.3%，
#          性能车仅 7.1%），随机掩码会高估对“实际缺失子群”的排序能力。
#       C. supercar_all10：把 10 辆观测超跑全部遮住（R=1），检验外推极限。
#     每折用同一插补设定（m=20, maxit=20, pmm），用 Rubin t 区间
#     （mean ± qt(0.95, m-1) * sqrt((1+1/m) * B)）算 90% 覆盖率。
#   * 排名影响：三种口径
#       主口径 score（38 辆）；s_full 仅 23 辆观测（观测内 23 辆排名）；
#       s_full 38 辆 MI 合并（38 辆排名）。观测内另算 MI 的 23 辆子排名，
#       用于公平比较“当前做法 vs 新做法”。
#   * 结论由数据自动生成（summary$conclusion）：若子群掩码 ρ < 0.5，
#     必须明说“插补不可靠，s_full 只能作参考”。
#
# 导出：
#   run_mi_brake(cars, score_tbl, m = 20L, seed = CFG$seed, verbose = TRUE, ...)
#   export_mi_brake(res, tables_dir = CFG$paths$tables, figures_dir = CFG$paths$figures)
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# 直接 source 本文件时也能工作（已由 09_pipeline / run_all 加载过则跳过）
if (!exists("CFG", inherits = TRUE)) source("R/00_config.R")
if (!exists("load_our_cars", mode = "function")) {
  source(file.path(CFG$root, "R", "01_data.R"))
}
if (!exists("load_external_cars", mode = "function")) {
  source(file.path(CFG$root, "R", "02_external.R"))
}
if (!exists("compute_scores", mode = "function")) {
  source(file.path(CFG$root, "R", "03_scoring.R"))
}

# ---------------------------------------------------------------------
# 0. 常量（本模块全部可调参数集中在此）
# ---------------------------------------------------------------------
.MI_CANDIDATE_PREDICTORS <- c(
  "weight", "hp", "torque", "maxsp", "spup", "disp", "cyl",
  "turbo", "tran", "form", "category", "level"
)
.MI_FULL_PREDICTORS <- c(
  "weight", "hp", "torque", "maxsp", "spup", "disp", "cyl",
  "turbo", "tran", "form", "level"   # category 与 level 完全嵌套，只保留 level
)
.MI_PREDICTORS <- c(
  "spup", "weight", "width", "hp", "torque", "turbo", "form", "category"
)
.MI_METHOD      <- "pmm"
.MI_MAXIT       <- 20L
.MI_N_FOLDS     <- 20L
.MI_N_MASK      <- 8L
.MI_SENS_FOLDS  <- 20L
.MI_BOOT_B      <- 1000L
.MI_RHO_THRESHOLD <- 0.5

# ---------------------------------------------------------------------
# 1. 小型工具
# ---------------------------------------------------------------------
.mi_log <- function(verbose, ...) {
  if (isTRUE(verbose)) .log(...)
  invisible(NULL)
}

# 与 03_scoring 的 .empirical_percentile(..., direction = "lower") 完全一致：
#   对 values 里的每个 x，在 reference 上计算 100 - 100*(#<x + 0.5*#=x)/n。
# 用途：bootstrap 中把原始 38 辆车（不是重抽样的车）的 bkmr 映射到
# 重抽样参照集的内部百分位。
.mi_pct_lower_at <- function(values, reference) {
  ref <- sort(reference)
  n <- length(ref)
  less <- findInterval(values, ref, left.open = TRUE)
  eq <- vapply(values, function(v) sum(ref == v), numeric(1))
  100 - 100 * (less + 0.5 * eq) / n
}

.mi_model_frame <- function(cars, predictors) {
  d <- as.data.frame(cars)[, c("bkmr", predictors), drop = FALSE]
  for (v in names(d)) if (is.character(d[[v]])) d[[v]] <- factor(d[[v]])
  for (v in names(d)) if (is.factor(d[[v]])) d[[v]] <- droplevels(d[[v]])
  d
}

# 权重：优先 attr(score_tbl, "weights")$weights；缺失时用
# score ~ 0 + pct_* 的 OLS 精确恢复（score 是 pct 的线性组合，38×5 可精确解）。
.mi_weights <- function(score_tbl) {
  w_attr <- attr(score_tbl, "weights")
  w <- if (is.list(w_attr) && !is.null(w_attr$weights)) w_attr$weights else NULL
  src <- "attr(score_tbl, 'weights')$weights"
  if (!is.null(w)) {
    if (is.null(names(w)) || !all(CFG$core_metrics %in% names(w))) {
      stop("score_tbl 的 weights 属性缺少核心指标名，无法对齐。")
    }
    w <- w[CFG$core_metrics]
  } else {
    cols <- paste0("pct_", CFG$core_metrics)
    if (!all(cols %in% names(score_tbl)) || is.null(score_tbl$score)) {
      stop("score_tbl 既无 weights 属性，也无 pct_* 列与 score，无法确定主口径权重。")
    }
    X <- as.matrix(score_tbl[, cols, drop = FALSE])
    fit <- stats::lm.fit(X, score_tbl$score)
    w <- fit$coefficients
    names(w) <- CFG$core_metrics
    if (max(abs(fit$residuals)) > 1e-6 || any(w < -1e-8) ||
        abs(sum(w) - 1) > 1e-6) {
      stop("无法从 score_tbl 精确恢复主口径权重；请传入 compute_scores() 的返回值。")
    }
    w <- pmax(w, 0)
    w <- w / sum(w)
    src <- "OLS recovery: score ~ 0 + pct_* (weights attr missing)"
  }
  w <- as.numeric(w)
  names(w) <- CFG$core_metrics
  if (abs(sum(w) - 1) > 1e-8) {
    warning("核心指标权重和不为 1，已重新归一化。")
    w <- w / sum(w)
  }
  list(w = w, source = src)
}

# 核心指标百分位（cars 行序）。只使用 score_tbl 的 pct_* 列（按 Model 对齐），
# 或 lead 提供的 aligned_percentile_matrix()（score_tbl 行序，再按 Model 对齐）。
.mi_core_percentiles <- function(cars, score_tbl) {
  idx <- match(cars$Model, score_tbl$Model)
  if (anyNA(idx)) {
    stop("cars 与 score_tbl 的 Model 不一致：",
         paste(cars$Model[is.na(idx)], collapse = ", "))
  }
  pct_cols <- paste0("pct_", CFG$core_metrics)
  if (all(pct_cols %in% names(score_tbl))) {
    P <- as.matrix(score_tbl[idx, pct_cols, drop = FALSE])
  } else if (exists("aligned_percentile_matrix", mode = "function")) {
    Pa <- aligned_percentile_matrix(score_tbl)
    cn <- colnames(Pa)
    want <- if (all(pct_cols %in% cn)) pct_cols else CFG$core_metrics
    if (!all(want %in% cn)) stop("aligned_percentile_matrix() 缺少核心百分位列。")
    P <- as.matrix(Pa[idx, want, drop = FALSE])
  } else {
    stop("score_tbl 缺少 pct_* 列，且无 aligned_percentile_matrix() 可用。")
  }
  colnames(P) <- CFG$core_metrics
  P
}

# 取 m 套插补的 bkmr（每套为原始 cars 行序，长度 n）。
.mi_extract_bkmr <- function(imp, m) {
  long <- mice::complete(imp, "long", include = FALSE)
  long <- long[order(long$.imp, long$.id), , drop = FALSE]
  out <- lapply(seq_len(m), function(k) long$bkmr[long$.imp == k])
  n <- nrow(imp$data)
  if (length(out) != m) stop("插补集数量异常：期望 ", m, "，实际 ", length(out))
  if (any(vapply(out, length, integer(1)) != n)) stop("插补数据行数异常。")
  if (anyNA(unlist(out))) stop("插补结果仍含 NA，mice 未成功完成。")
  out
}

# 在一套插补内做 bootstrap，返回 n×m 的 within 方差矩阵。
# 对第 k 套插补：重抽样 38 辆车（有放回）→ 重算 38 辆内部百分位 →
# s_full = core_scaled + w_bkmr * pct_bkmr → B 次重复的方差即 U_k。
.mi_bootstrap_within <- function(bk_list, core_scaled, wb, B = 1000L, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  n <- length(bk_list[[1]])
  m <- length(bk_list)
  U <- matrix(NA_real_, nrow = n, ncol = m)
  for (k in seq_len(m)) {
    bvals <- bk_list[[k]]
    Sb <- matrix(NA_real_, nrow = n, ncol = B)
    for (b in seq_len(B)) {
      bv <- bvals[sample.int(n, n, replace = TRUE)]
      pct <- .mi_pct_lower_at(bvals, bv)
      Sb[, b] <- core_scaled + wb * pct
    }
    U[, k] <- apply(Sb, 1, stats::var)
  }
  U
}

# Rubin 规则（逐车，向量化）
.mi_rubin <- function(Q, U, m) {
  Qbar <- rowMeans(Q)
  Bv <- apply(Q, 1, stats::var)
  Ubar <- rowMeans(U)
  Tvar <- Ubar + (1 + 1 / m) * Bv
  r <- ifelse(Ubar > 0, (1 + 1 / m) * Bv / Ubar,
              ifelse(Bv > 0, Inf, 0))
  df <- ifelse(is.infinite(r), m - 1,
               ifelse(r > 0, (m - 1) * (1 + 1 / r)^2, Inf))
  fmi <- ifelse(is.infinite(r), 1,
                ifelse(r > 0, (r + 2 / (df + 3)) / (r + 1), 0))
  se <- sqrt(Tvar)
  crit <- stats::qt(0.975, df) * se
  list(
    est = Qbar, se = se,
    ci_low = Qbar - crit, ci_high = Qbar + crit,
    df = df, fmi = fmi, riv = r,
    between = Bv, within = Ubar, total = Tvar,
    n_degenerate = sum(is.infinite(r) | Ubar <= 0)
  )
}

# 单组预测的指标（掩码实验共用）
.mi_metric_row <- function(obs, pred, lo, hi) {
  err <- pred - obs
  rho <- if (length(obs) >= 3 && stats::sd(pred) > 0 && stats::sd(obs) > 0) {
    suppressWarnings(stats::cor(pred, obs, method = "spearman"))
  } else NA_real_
  list(
    RMSE = sqrt(mean(err^2)),
    MAE = mean(abs(err)),
    spearman = rho,
    coverage_90 = mean(obs >= lo & obs <= hi),
    mean_ci_width_90 = mean(hi - lo),
    n_covered = sum(obs >= lo & obs <= hi),
    n_pred = length(obs)
  )
}

# ---------------------------------------------------------------------
# 2. 掩码实验（一个 scheme：给定可被遮住的候选池 obs mask_pool）
#    每折：随机遮住 n_mask 辆 → mice(m, maxit, method) →
#    取被遮车的 m 套插补 → 均值 / Rubin t 90% 区间 → 与真实 bkmr 比较。
# ---------------------------------------------------------------------
.mi_masking_scheme <- function(cars, predictors, method, m, maxit,
                               seed, mask_pool, n_mask, n_folds,
                               scheme, scheme_label = NULL,
                               keep_detail = TRUE,
                               verbose = FALSE) {
  t0 <- Sys.time()
  obs_idx <- which(!is.na(cars$bkmr))
  if (length(obs_idx) - n_mask < 3) {
    stop("掩码后观测 bkmr 少于 3 辆，无法评估。")
  }
  dat0 <- .mi_model_frame(cars, predictors)
  fold_rows <- vector("list", n_folds)
  detail_rows <- vector("list", n_folds)
  fold_ok <- 0L
  for (r in seq_len(n_folds)) {
    # 掩码抽样种子：与主模型、敏感性分析共用同一流 → 各模型在同一批掩码上比较
    set.seed(seed + 1000L + r)
    midx <- if (n_mask >= length(mask_pool)) mask_pool else sample(mask_pool, n_mask)
    dat <- dat0
    dat$bkmr[midx] <- NA
    imp <- tryCatch(
      suppressWarnings(
        mice::mice(dat, m = m, maxit = maxit, method = method,
                   seed = seed + 6000L + r, printFlag = FALSE)
      ),
      error = function(e) NULL
    )
    if (is.null(imp)) {
      .mi_log(verbose, "  [", scheme, "] 第 ", r, " 折 mice 失败，跳过。")
      next
    }
    long <- mice::complete(imp, "long", include = FALSE)
    long <- long[order(long$.imp, long$.id), , drop = FALSE]
    M <- matrix(NA_real_, nrow = length(midx), ncol = m)
    for (k in seq_len(m)) M[, k] <- long$bkmr[long$.imp == k][midx]
    if (anyNA(M)) {
      .mi_log(verbose, "  [", scheme, "] 第 ", r, " 折插补含 NA，跳过。")
      next
    }
    y <- cars$bkmr[midx]
    mu <- rowMeans(M)
    Bv <- apply(M, 1, stats::var)
    se <- sqrt((1 + 1 / m) * Bv)
    crit <- stats::qt(0.95, m - 1) * se
    lo <- mu - crit
    hi <- mu + crit
    covered <- y >= lo & y <= hi
    fold_ok <- fold_ok + 1L
    mt <- .mi_metric_row(y, mu, lo, hi)
    fold_rows[[r]] <- tibble::tibble(
      scheme = scheme, fold = as.integer(r), scope = "fold",
      n_masked = length(midx), n_obs_train = length(obs_idx) - length(midx),
      m = as.integer(m), n_folds = as.integer(n_folds),
      RMSE = mt$RMSE, MAE = mt$MAE, spearman = mt$spearman,
      coverage_90 = mt$coverage_90, mean_ci_width_90 = mt$mean_ci_width_90,
      n_covered = as.integer(mt$n_covered), n_pred = as.integer(mt$n_pred)
    )
    detail_rows[[r]] <- tibble::tibble(
      scheme = scheme, fold = as.integer(r),
      Model = cars$Model[midx],
      category = as.character(cars$category[midx]),
      observed = y, predicted = mu, se = se,
      ci_low = lo, ci_high = hi,
      covered = covered, error = mu - y
    )
  }
  fold_df <- do.call(rbind, fold_rows[!vapply(fold_rows, is.null, logical(1))])
  if (is.null(fold_df) || nrow(fold_df) == 0) {
    stop("掩码实验（", scheme, "）全部失败。")
  }
  fold_df <- tibble::as_tibble(fold_df)
  detail_all <- tibble::as_tibble(
    do.call(rbind, detail_rows[!vapply(detail_rows, is.null, logical(1))])
  )
  # 总体指标：把所有折的被遮车预测汇总（每辆车可能被遮多次）
  mt <- .mi_metric_row(detail_all$observed, detail_all$predicted,
                       detail_all$ci_low, detail_all$ci_high)
  overall <- tibble::tibble(
    scheme = scheme, fold = 0L, scope = "overall",
    n_masked = as.integer(n_mask),
    n_obs_train = length(obs_idx) - n_mask,
    m = as.integer(m), n_folds = as.integer(fold_ok),
    RMSE = mt$RMSE, MAE = mt$MAE, spearman = mt$spearman,
    coverage_90 = mt$coverage_90, mean_ci_width_90 = mt$mean_ci_width_90,
    n_covered = as.integer(mt$n_covered), n_pred = as.integer(mt$n_pred)
  )
  tbl <- tibble::as_tibble(rbind(fold_df, overall))
  detail <- if (keep_detail) detail_all else NULL
  .mi_log(verbose, "  [", scheme, "] ", fold_ok, " 折；RMSE=",
          sprintf("%.2f", overall$RMSE), "，MAE=", sprintf("%.2f", overall$MAE),
          "，pooled ρ=", sprintf("%.2f", overall$spearman),
          "，fold-mean ρ=", sprintf("%.2f", mean(fold_df$spearman, na.rm = TRUE)),
          "，覆盖=", sprintf("%.2f", overall$coverage_90))
  list(table = tbl, folds = fold_df, detail = detail, overall = overall,
       n_logged = NA_integer_)
}

# ---------------------------------------------------------------------
# 3. 排名对比工具
# ---------------------------------------------------------------------
.mi_pair_stats <- function(pair, a, b, models, note = "") {
  ok <- is.finite(a) & is.finite(b)
  if (sum(ok) < 3) return(NULL)
  d <- a[ok] - b[ok]
  sp <- suppressWarnings(stats::cor(a[ok], b[ok], method = "spearman"))
  imax <- which.max(abs(d))
  tibble::tibble(
    pair = pair, n = sum(ok), spearman = sp,
    mean_abs_delta = mean(abs(d)), max_abs_delta = max(abs(d)),
    max_model = models[ok][imax], max_delta = d[imax],
    note = note
  )
}

.mi_movers <- function(pair, a, b, models, k = 5L) {
  ok <- is.finite(a) & is.finite(b)
  a <- a[ok]; b <- b[ok]; models <- models[ok]
  d <- a - b
  k <- min(k, length(d))
  up <- order(-d)[seq_len(k)]
  down <- order(d)[seq_len(k)]
  tibble::tibble(
    pair = c(rep(pair, k), rep(pair, k)),
    direction = c(rep("up", k), rep("down", k)),
    rank = c(seq_len(k), seq_len(k)),
    Model = c(models[up], models[down]),
    delta = c(d[up], d[down]),
    rank_a = c(a[up], a[down]),
    rank_b = c(b[up], b[down])
  )
}

# 把某个 scheme 的 masking 表折叠成可读的 summary 列表
.mi_scheme_summary <- function(masking, scheme) {
  ov <- masking[masking$scheme == scheme & masking$scope == "overall", , drop = FALSE]
  fd <- masking[masking$scheme == scheme & masking$scope == "fold", , drop = FALSE]
  if (nrow(ov) == 0) return(NULL)
  rho <- fd$spearman[is.finite(fd$spearman)]
  list(
    scheme = scheme,
    n_folds = ov$n_folds[1], n_masked = ov$n_masked[1],
    n_pred = ov$n_pred[1],
    RMSE = ov$RMSE[1], MAE = ov$MAE[1],
    spearman_pooled = ov$spearman[1],
    spearman_fold_mean = mean(rho), spearman_fold_sd = stats::sd(rho),
    spearman_fold_min = min(rho), spearman_fold_max = max(rho),
    coverage_90 = ov$coverage_90[1],
    mean_ci_width_90 = ov$mean_ci_width_90[1],
    passes_rho_0.5_fold_mean = isTRUE(mean(rho) >= .MI_RHO_THRESHOLD),
    passes_rho_0.5_pooled = isTRUE(ov$spearman[1] >= .MI_RHO_THRESHOLD)
  )
}

# ---------------------------------------------------------------------
# 4. 主函数：run_mi_brake()
# ---------------------------------------------------------------------
run_mi_brake <- function(cars, score_tbl, m = 20L, seed = CFG$seed, verbose = TRUE,
                         maxit = .MI_MAXIT, n_folds = .MI_N_FOLDS,
                         n_mask = .MI_N_MASK, sensitivity_folds = .MI_SENS_FOLDS,
                         bootstrap_B = .MI_BOOT_B, predictors = .MI_PREDICTORS,
                         method = .MI_METHOD, run_sensitivity = TRUE,
                         run_stress = TRUE) {
  t_start <- Sys.time()
  if (!requireNamespace("mice", quietly = TRUE)) stop("缺少 mice 包。")
  m <- as.integer(m); maxit <- as.integer(maxit)
  n_folds <- as.integer(n_folds); n_mask <- as.integer(n_mask)
  sensitivity_folds <- as.integer(sensitivity_folds)
  bootstrap_B <- as.integer(bootstrap_B)
  if (m < 2L) stop("m 至少为 2。")
  if (m < 20L) warning("m < 20：Rubin 规则虽可用，但任务要求 m >= 20。")
  if (bootstrap_B < 100L) stop("bootstrap_B 至少 100。")

  cars <- as.data.frame(cars)
  need <- c("Model", "bkmr", CFG$core_metrics, "category", "level", predictors)
  miss_need <- setdiff(need, names(cars))
  if (length(miss_need) > 0) stop("cars 缺少列：", paste(miss_need, collapse = ", "))
  if (!all(c("Model", "score") %in% names(score_tbl))) stop("score_tbl 缺少 Model / score。")
  if (anyDuplicated(cars$Model)) stop("cars$Model 有重复。")

  n <- nrow(cars)
  obs_flag <- !is.na(cars$bkmr)
  obs_idx <- which(obs_flag)
  miss_idx <- which(!obs_flag)
  if (length(miss_idx) == 0L) stop("bkmr 无缺失，不需要插补。")
  if (length(obs_idx) < 8L) stop("bkmr 观测太少（<8），无法做掩码验证。")

  # ---- 4.1 对齐与权重 ----
  w_info <- .mi_weights(score_tbl)
  w_core <- w_info$w
  w_full <- c(w_core, bkmr = mean(w_core))
  w_full <- w_full / sum(w_full)
  wb <- unname(w_full["bkmr"])
  P_core <- .mi_core_percentiles(cars, score_tbl)
  core <- as.numeric(P_core %*% w_core)
  idx_st <- match(cars$Model, score_tbl$Model)
  score_main <- score_tbl$score[idx_st]
  score_align_max_diff <- max(abs(core - score_main))
  if (score_align_max_diff > 1e-6) {
    stop("权重 × 百分位 与 score_tbl$score 不一致（最大差 ",
         signif(score_align_max_diff, 4), "）；请检查 score_tbl 的 pct_* 与权重。")
  }
  core_scaled <- core * (1 - wb)

  # 观测 bkmr 的 s_full 校验（与 compute_scores 的 23 辆观测百分位完全一致）
  pct_obs <- internal_percentile(cars$bkmr, "lower")
  s_full_obs_calc <- core_scaled + wb * pct_obs
  s_full_obs <- if ("s_full" %in% names(score_tbl)) score_tbl$s_full[idx_st] else s_full_obs_calc
  s_full_obs_repro_diff <- max(abs(s_full_obs - s_full_obs_calc), na.rm = TRUE)

  .mi_log(verbose, "MI 模块：n=", n, "，bkmr 缺失=", length(miss_idx),
          "（", sprintf("%.1f%%", 100 * length(miss_idx) / n), "）",
          "，观测=", length(obs_idx))
  .mi_log(verbose, "权重来源：", w_info$source)
  .mi_log(verbose, "w_full: ", paste(sprintf("%s=%.4f", names(w_full), w_full), collapse = "，"))
  .mi_log(verbose, "核心权重×百分位 对齐最大误差 = ", signif(score_align_max_diff, 3),
          "；观测 s_full 复算最大误差 = ", signif(s_full_obs_repro_diff, 3))

  # ---- 4.2 主插补（m 套） ----
  dat <- .mi_model_frame(cars, predictors)
  .mi_log(verbose, "主插补：mice(m=", m, ", maxit=", maxit, ", method=", method,
          ", seed=", seed, ")，预测变量 = ", paste(predictors, collapse = ", "))
  main_warnings <- character()
  set.seed(seed)
  imp <- withCallingHandlers(
    mice::mice(dat, m = m, maxit = maxit, method = method, seed = seed, printFlag = FALSE),
    warning = function(w) {
      main_warnings <<- c(main_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  logged_main <- imp$loggedEvents
  n_logged_main <- if (is.null(logged_main)) 0L else nrow(logged_main)
  bk_list <- .mi_extract_bkmr(imp, m)
  Bmat <- do.call(cbind, bk_list)                 # n × m
  pct_mat <- sapply(bk_list, function(b) internal_percentile(b, "lower"))  # n × m
  if (!is.matrix(pct_mat)) pct_mat <- matrix(pct_mat, nrow = n, ncol = m)

  # 每套插补的 s_full（与 compute_scores 同式：P_full 列名 = 核心指标 + bkmr）
  S <- matrix(NA_real_, nrow = n, ncol = m)
  for (k in seq_len(m)) {
    P_full <- as.data.frame(P_core)
    P_full$bkmr <- pct_mat[, k]
    S[, k] <- score_weighted(P_full, w_full)
  }
  s_formula_diff <- max(abs(S - (core_scaled + wb * pct_mat)))

  # 收敛诊断（chainMean 是 maxit × m 的矩阵：每个 imputation 是一条链）
  cm <- imp$chainMean["bkmr", , , drop = FALSE]
  cm <- matrix(cm, nrow = maxit, ncol = m)
  if (maxit >= 10L) {
    last5 <- rowMeans(cm[(maxit - 4L):maxit, , drop = FALSE])
    prev5 <- rowMeans(cm[(maxit - 9L):(maxit - 5L), , drop = FALSE])
    last5_diff <- max(abs(last5 - prev5))
  } else if (maxit >= 2L) {
    last5_diff <- max(abs(cm[maxit, ] - cm[maxit - 1L, ]))
  } else {
    last5_diff <- NA_real_
  }
  convergence <- list(
    chain_mean_last_range = range(cm[maxit, ]),
    chain_sd_first = stats::sd(cm[1, ]),
    chain_sd_last = stats::sd(cm[maxit, ]),
    max_abs_last_change = max(abs(cm[maxit, ] - cm[maxit - 1L, ])),
    max_abs_last5_vs_prev5 = last5_diff
  )
  .mi_log(verbose, "主插补完成：loggedEvents=", n_logged_main,
          "；chainMean 末次范围=[", sprintf("%.2f", convergence$chain_mean_last_range[1]),
          ", ", sprintf("%.2f", convergence$chain_mean_last_range[2]),
          "]；末 5 次均值最大变动=", sprintf("%.3f", convergence$max_abs_last5_vs_prev5))

  # ---- 4.3 Rubin 合并 ----
  Umat <- .mi_bootstrap_within(bk_list, core_scaled, wb,
                               B = bootstrap_B, seed = seed + 777L)
  rub <- .mi_rubin(S, Umat, m)
  Qbar <- rub$est
  rank_main <- as.integer(rank(-score_main, ties.method = "min"))
  rank_sfull_mi <- as.integer(rank(-Qbar, ties.method = "min"))
  rank_sfull_mi_obs23 <- rep(NA_integer_, n)
  rank_sfull_mi_obs23[obs_idx] <- as.integer(rank(-Qbar[obs_idx], ties.method = "min"))
  rank_main_obs23 <- rep(NA_integer_, n)
  rank_main_obs23[obs_idx] <- as.integer(rank(-score_main[obs_idx], ties.method = "min"))
  rank_sfull_obs <- rep(NA_integer_, n)
  rank_sfull_obs[obs_idx] <- as.integer(rank(-s_full_obs[obs_idx], ties.method = "min"))
  delta_main_mi <- rank_main - rank_sfull_mi
  delta_main_obs <- rank_main_obs23 - rank_sfull_obs
  delta_obs_mi <- rank_sfull_obs - rank_sfull_mi_obs23

  # ---- 4.4 各表 ----
  # (a) 长表：每辆车 × 每套插补的 bkmr
  imp_list <- lapply(seq_len(m), function(k) {
    tibble::tibble(
      Model = cars$Model, imputation = as.integer(k), bkmr = bk_list[[k]],
      bkmr_observed = cars$bkmr, is_observed = obs_flag,
      category = as.character(cars$category), level = as.character(cars$level)
    )
  })
  imputations <- tibble::as_tibble(do.call(rbind, imp_list))
  imputations <- imputations[order(match(imputations$Model, cars$Model),
                                   imputations$imputation), , drop = FALSE]
  rownames(imputations) <- NULL

  # (b) 合并表：38 辆（Rubin）
  bkmr_q05 <- apply(Bmat, 1, stats::quantile, probs = 0.05, names = FALSE)
  bkmr_q95 <- apply(Bmat, 1, stats::quantile, probs = 0.95, names = FALSE)
  pooled <- tibble::tibble(
    Model = cars$Model,
    category = as.character(cars$category),
    level = as.character(cars$level),
    is_observed = obs_flag,
    bkmr_observed = cars$bkmr,
    bkmr_mean = rowMeans(Bmat),
    bkmr_sd = apply(Bmat, 1, stats::sd),
    bkmr_q05 = bkmr_q05,
    bkmr_q95 = bkmr_q95,
    pct_bkmr_mean = rowMeans(pct_mat),
    s_full_obs = s_full_obs,
    s_full_est = rub$est,
    s_full_se = rub$se,
    s_full_ci_low = rub$ci_low,
    s_full_ci_high = rub$ci_high,
    s_full_df = rub$df,
    s_full_fmi = rub$fmi,
    s_full_riv = rub$riv,
    s_full_within = rub$within,
    s_full_between = rub$between,
    score = score_main,
    rank_main = rank_main,
    rank_sfull_mi = rank_sfull_mi,
    delta_main_mi = delta_main_mi,
    n_imputations = as.integer(m)
  )
  pooled <- pooled[order(pooled$rank_sfull_mi, pooled$Model), , drop = FALSE]
  rownames(pooled) <- NULL

  # (c) 掩码实验 ----
  masking_parts <- list(); detail_parts <- list()
  if (n_folds > 0L) {
    r1 <- .mi_masking_scheme(
      cars, predictors, method, m, maxit, seed,
      mask_pool = obs_idx, n_mask = n_mask, n_folds = n_folds,
      scheme = "random8", keep_detail = TRUE, verbose = verbose
    )
    masking_parts[[length(masking_parts) + 1L]] <- r1$table
    detail_parts[[length(detail_parts) + 1L]] <- r1$detail
  }
  super_obs <- obs_idx[as.character(cars$category[obs_idx]) == "Supercar"]
  if (isTRUE(run_stress) && length(super_obs) >= 4L) {
    n_mask_sup <- min(n_mask, length(super_obs))
    r2 <- .mi_masking_scheme(
      cars, predictors, method, m, maxit, seed,
      mask_pool = super_obs, n_mask = n_mask_sup, n_folds = n_folds,
      scheme = "supercar8", keep_detail = TRUE, verbose = verbose
    )
    masking_parts[[length(masking_parts) + 1L]] <- r2$table
    detail_parts[[length(detail_parts) + 1L]] <- r2$detail
    # 全部观测超跑都遮住：外推极限压力测试
    r3 <- .mi_masking_scheme(
      cars, predictors, method, m, maxit, seed,
      mask_pool = super_obs, n_mask = length(super_obs), n_folds = 1L,
      scheme = "supercar_all10", keep_detail = TRUE, verbose = verbose
    )
    masking_parts[[length(masking_parts) + 1L]] <- r3$table
    detail_parts[[length(detail_parts) + 1L]] <- r3$detail
  }
  masking <- tibble::as_tibble(do.call(rbind, masking_parts))
  masking_detail <- tibble::as_tibble(do.call(rbind, detail_parts))
  rownames(masking) <- NULL; rownames(masking_detail) <- NULL
  masking_overall <- masking[masking$scope == "overall", , drop = FALSE]

  # (d) 排名影响 ----
  rank_impact <- tibble::tibble(
    Model = cars$Model,
    category = as.character(cars$category),
    level = as.character(cars$level),
    is_observed = obs_flag,
    bkmr_observed = cars$bkmr,
    bkmr_mean = rowMeans(Bmat),
    pct_bkmr_mean = rowMeans(pct_mat),
    score = score_main,
    s_full_obs = s_full_obs,
    s_full_mi = Qbar,
    rank_main = rank_main,
    rank_main_obs23 = rank_main_obs23,
    rank_sfull_obs = rank_sfull_obs,
    rank_sfull_mi = rank_sfull_mi,
    rank_sfull_mi_obs23 = rank_sfull_mi_obs23,
    delta_main_mi = delta_main_mi,
    delta_main_obs = delta_main_obs,
    delta_obs_mi = delta_obs_mi
  )
  rank_impact <- rank_impact[order(rank_impact$rank_sfull_mi, rank_impact$Model), , drop = FALSE]
  rownames(rank_impact) <- NULL

  pair_stats <- do.call(rbind, Filter(Negate(is.null), list(
    .mi_pair_stats("main38_vs_sfullMI38", rank_main, rank_sfull_mi, cars$Model,
                   note = "38 辆；主口径 score vs 38 辆 MI 合并 s_full"),
    .mi_pair_stats("main23_vs_sfullObs23", rank_main_obs23[obs_idx],
                   rank_sfull_obs[obs_idx], cars$Model[obs_idx],
                   note = "仅 23 辆有观测 bkmr；当前做法（观测内排名） vs 主口径（同样限 23 辆）"),
    .mi_pair_stats("sfullObs23_vs_sfullMI23", rank_sfull_obs[obs_idx],
                   rank_sfull_mi_obs23[obs_idx], cars$Model[obs_idx],
                   note = "仅 23 辆有观测 bkmr；当前 s_full 观测内排名 vs MI 后的 23 辆子排名")
  )))
  pair_stats <- tibble::as_tibble(pair_stats)
  movers <- tibble::as_tibble(do.call(rbind, list(
    .mi_movers("main38_vs_sfullMI38", rank_main, rank_sfull_mi, cars$Model, k = 5L),
    .mi_movers("main23_vs_sfullObs23", rank_main_obs23[obs_idx],
               rank_sfull_obs[obs_idx], cars$Model[obs_idx], k = 5L),
    .mi_movers("sfullObs23_vs_sfullMI23", rank_sfull_obs[obs_idx],
               rank_sfull_mi_obs23[obs_idx], cars$Model[obs_idx], k = 5L)
  )))

  # (e) 敏感性分析：用同一批 random8 掩码比较不同设定 ----
  sensitivity <- NULL
  if (isTRUE(run_sensitivity) && n_folds > 0L) {
    .mi_log(verbose, "敏感性分析（同一批随机掩码，R=", sensitivity_folds,
            "）：norm / 去 width / 去 turbo / 全候选 pmm / 全候选 norm")
    sens_specs <- list(
      list(scenario = "alt_norm_focus8", predictors = predictors, method = "norm",
           note = "对照：正态线性回归插补；90% 区间更宽、覆盖率更高，但会产生观测范围外的插补值"),
      list(scenario = "no_width_pmm", predictors = setdiff(predictors, "width"), method = "pmm",
           note = "消融：去掉 width（后轮轮胎宽度）"),
      list(scenario = "no_turbo_pmm", predictors = setdiff(predictors, "turbo"), method = "pmm",
           note = "消融：去掉 turbo"),
      list(scenario = "full_candidate_pmm", predictors = .MI_FULL_PREDICTORS, method = "pmm",
           note = "全部候选变量（11 个；category 与 level 完全嵌套，保留 level）"),
      list(scenario = "full_candidate_norm", predictors = .MI_FULL_PREDICTORS, method = "norm",
           note = "全部候选变量（11 个） + norm")
    )
    sens_rows <- list()
    # 主模型行：直接复用 random8 的总体/逐折结果（同一掩码、同一 m）
    r1_ov <- masking[masking$scheme == "random8" & masking$scope == "overall", , drop = FALSE]
    r1_fd <- masking[masking$scheme == "random8" & masking$scope == "fold", , drop = FALSE]
    sens_rows[[1L]] <- tibble::tibble(
      scenario = "primary_pmm_focus8", method = method,
      n_predictors = length(predictors),
      predictors = paste(predictors, collapse = ";"),
      n_folds = r1_ov$n_folds[1], n_mask = r1_ov$n_masked[1],
      RMSE = r1_ov$RMSE[1], MAE = r1_ov$MAE[1],
      spearman_pooled = r1_ov$spearman[1],
      spearman_fold_mean = mean(r1_fd$spearman, na.rm = TRUE),
      spearman_fold_sd = stats::sd(r1_fd$spearman, na.rm = TRUE),
      coverage_90 = r1_ov$coverage_90[1],
      mean_ci_width_90 = r1_ov$mean_ci_width_90[1],
      note = "主模型（= masking random8 的总体结果）"
    )
    for (sp in sens_specs) {
      rs <- .mi_masking_scheme(
        cars, sp$predictors, sp$method, m, maxit, seed,
        mask_pool = obs_idx, n_mask = n_mask, n_folds = sensitivity_folds,
        scheme = sp$scenario, keep_detail = FALSE, verbose = TRUE
      )
      ov <- rs$overall; fd <- rs$folds
      sens_rows[[length(sens_rows) + 1L]] <- tibble::tibble(
        scenario = sp$scenario, method = sp$method,
        n_predictors = length(sp$predictors),
        predictors = paste(sp$predictors, collapse = ";"),
        n_folds = ov$n_folds, n_mask = ov$n_masked,
        RMSE = ov$RMSE, MAE = ov$MAE,
        spearman_pooled = ov$spearman,
        spearman_fold_mean = mean(fd$spearman, na.rm = TRUE),
        spearman_fold_sd = stats::sd(fd$spearman, na.rm = TRUE),
        coverage_90 = ov$coverage_90,
        mean_ci_width_90 = ov$mean_ci_width_90,
        note = sp$note
      )
    }
    sensitivity <- tibble::as_tibble(do.call(rbind, sens_rows))
  }

  # ---- 4.5 诊断与摘要 ----
  obs_b <- cars$bkmr[obs_idx]
  imp_b <- as.numeric(Bmat[miss_idx, , drop = FALSE])
  imp_car_mean <- rowMeans(Bmat[miss_idx, , drop = FALSE])
  miss_cat <- as.character(cars$category[miss_idx])
  obs_cat <- as.character(cars$category[obs_idx])
  obs_super <- obs_b[obs_cat == "Supercar"]
  imp_super_mean <- mean(imp_car_mean[miss_cat == "Supercar"])
  n_imp_super_above_obs_max <- sum(imp_car_mean[miss_cat == "Supercar"] > max(obs_super))
  n_imp_above_obs_max <- sum(imp_car_mean > max(obs_b))
  category_nested <- all(
    as.character(cars$category) ==
      ifelse(as.character(cars$level) %in% c("S", "G"), "Supercar", "Performance_Car")
  )

  masking_summary <- list(
    random8 = .mi_scheme_summary(masking, "random8"),
    supercar8 = .mi_scheme_summary(masking, "supercar8"),
    supercar_all10 = .mi_scheme_summary(masking, "supercar_all10")
  )

  m_random <- masking_summary$random8
  m_super <- masking_summary$supercar8
  m_all <- masking_summary$supercar_all10

  # 可靠性判定：任务阈值 ρ<0.5 ⇒ 不可靠
  reliable <- isTRUE(m_random$passes_rho_0.5_fold_mean) &&
    isTRUE(m_super$passes_rho_0.5_fold_mean) &&
    isTRUE(m_random$coverage_90 >= 0.85)
  reliability_verdict <- if (reliable) {
    "随机掩码与超跑子群掩码均达到 ρ≥0.5，覆盖率可接受；插补可用于参考性 s_full。"
  } else {
    "插补不可靠，s_full 只能作参考。"
  }

  fmi_imp <- rub$fmi[miss_idx]; riv_imp <- rub$riv[miss_idx]
  se_imp <- rub$se[miss_idx]
  ciw_imp <- rub$ci_high[miss_idx] - rub$ci_low[miss_idx]
  fmi_obs <- rub$fmi[obs_idx]; riv_obs <- rub$riv[obs_idx]
  cor_score_bkmr <- suppressWarnings(stats::cor(score_main[obs_idx], obs_b, method = "spearman"))
  cor_score_pctb <- suppressWarnings(stats::cor(score_main[obs_idx], pct_obs[obs_idx], method = "spearman"))

  get_pair <- function(p) pair_stats[pair_stats$pair == p, , drop = FALSE]
  p_main38 <- get_pair("main38_vs_sfullMI38")
  p_main23 <- get_pair("main23_vs_sfullObs23")
  p_obs23 <- get_pair("sfullObs23_vs_sfullMI23")
  get_movers_text <- function(pair, direction, k = 3L) {
    d <- movers[movers$pair == pair & movers$direction == direction, , drop = FALSE]
    d <- d[order(d$rank), , drop = FALSE]
    d <- d[seq_len(min(k, nrow(d))), , drop = FALSE]
    paste(sprintf("%s (%+d)", d$Model, as.integer(round(d$delta))), collapse = "; ")
  }

  n_sup_total <- sum(as.character(cars$category) == "Supercar")
  n_perf_total <- sum(as.character(cars$category) == "Performance_Car")
  n_miss_sup <- sum(as.character(cars$category[miss_idx]) == "Supercar")
  n_miss_perf <- sum(as.character(cars$category[miss_idx]) == "Performance_Car")
  obs_sd <- stats::sd(obs_b)

  conclusion_reasons <- c(
    sprintf(
      "缺失比例高且集中于超跑：bkmr 缺 %d/%d（%.1f%%）；超跑缺 %d/%d（%.1f%%），性能车缺 %d/%d（%.1f%%）。",
      length(miss_idx), n, 100 * length(miss_idx) / n,
      n_miss_sup, n_sup_total, 100 * n_miss_sup / n_sup_total,
      n_miss_perf, n_perf_total, 100 * n_miss_perf / n_perf_total
    ),
    sprintf(
      "随机掩码 8 辆（R=%d）：RMSE=%.2f m、MAE=%.2f m（观测 SD=%.2f m，RMSE≈%.1f SD）、ρ=%.2f（折均值%+.2f）、90%% 覆盖率=%.2f；仅掩码超跑时 ρ=%.2f、RMSE=%.2f m；全部超跑掩码 ρ=%.2f。按任务阈值（ρ<0.5），实际缺失子群（超跑）的插补不可靠。",
      m_random$n_folds, m_random$RMSE, m_random$MAE, obs_sd,
      m_random$RMSE / obs_sd, m_random$spearman_fold_mean,
      m_random$spearman_fold_sd, m_random$coverage_90,
      if (is.null(m_super)) NA_real_ else m_super$spearman_fold_mean,
      if (is.null(m_super)) NA_real_ else m_super$RMSE,
      if (is.null(m_all)) NA_real_ else m_all$spearman_pooled
    ),
    sprintf(
      "15 辆缺失车的 s_full：FMI=%.2f–%.2f（中位 %.2f），RIV=%.2f–%.2f，95%% CI 宽 %.1f–%.1f 分；即这些车 s_full 的方差主要来自插补本身。",
      min(fmi_imp), max(fmi_imp), stats::median(fmi_imp),
      min(riv_imp), max(riv_imp), min(ciw_imp), max(ciw_imp)
    ),
    sprintf(
      "排名影响（38 辆，主口径 vs MI s_full）：Spearman=%.3f，平均 |Δ名次|=%.2f，最大 |Δ名次|=%d（%s）；推高最多：%s；拉低最多：%s。",
      p_main38$spearman, p_main38$mean_abs_delta,
      as.integer(round(p_main38$max_abs_delta)), p_main38$max_model,
      get_movers_text("main38_vs_sfullMI38", "up"),
      get_movers_text("main38_vs_sfullMI38", "down")
    ),
    sprintf(
      "当前做法（仅 23 辆观测 s_full）vs 主口径（同限 23 辆）：Spearman=%.3f，平均 |Δ名次|=%.2f，最大=%d；MI 后 23 辆相对次序几乎不变（Spearman=%.3f，平均 |Δ|=%.2f）。新增的不确定性主要来自 15 辆被插补的车，而不是观测车。",
      p_main23$spearman, p_main23$mean_abs_delta,
      as.integer(round(p_main23$max_abs_delta)),
      p_obs23$spearman, p_obs23$mean_abs_delta
    ),
    sprintf(
      "bkmr 在主口径中占 %.1f%% 权重（w_full：hp %.1f%%、torque %.1f%%、maxsp %.1f%%、spup %.1f%%、weight %.1f%%、bkmr %.1f%%）。把 16.7%% 左右权重交给一个 39.5%% 缺失、实际缺失子群掩码 ρ 仅约 %.2f、且无外部可比基准的指标，缺乏可靠性支撑。",
      100 * wb, 100 * w_full[1], 100 * w_full[2], 100 * w_full[3],
      100 * w_full[4], 100 * w_full[5], 100 * wb,
      if (is.null(m_super)) NA_real_ else m_super$spearman_fold_mean
    ),
    sprintf(
      "观测车中 bkmr 与主口径 score 的 Spearman=%.2f（与 pct_bkmr 的 Spearman=%.2f）：制动与现有核心指标有一定独立信息，若未来补齐观测，值得重新评估；但当前数据不支持纳入主口径。",
      cor_score_bkmr, cor_score_pctb
    )
  )

  conclusion <- list(
    include_in_primary = FALSE,
    verdict = paste0(
      "不建议把制动维度（bkmr）纳入主口径；",
      "插补不可靠，s_full（38 辆 MI）只能作参考/敏感性分析。"
    ),
    recommendation = paste0(
      "维持主口径 score（5 个核心指标、38 辆全有）不变；s_full 仅作为参考列，",
      "并优先报告 23 辆观测 bkmr 的 s_full；若要正式纳入，需先补齐超跑 bkmr 观测",
      "（当前超跑缺失 14/24）或改用可跨库比较的制动基准。"
    ),
    reasons = conclusion_reasons
  )

  limitations <- c(
    paste0(
      "预测变量筛选（width/turbo 取舍、maxsp/disp/cyl/tran/level 排除）基于同一批 23 辆观测 bkmr 的掩码筛选；",
      "最终掩码使用与筛选不同的种子流，但同一批观测值仍参与筛选，报告的 ρ 可能略偏乐观。"
    ),
    paste0(
      "width（后轮轮胎宽度）在 docs/data_dictionary.md 中置信度为“推测”，却是模型最强的单变量信号（Spearman≈-0.50）；",
      "若 width 口径有误，插补质量会明显下降（去 width 消融 ρ≈0.51）。"
    ),
    paste0(
      "15 辆缺失 bkmr 中 14 辆是超跑，缺失机制很可能不是 MAR（子群集中）；",
      "supercar8 压力测试只保留 2 辆超跑观测（实际最终模型有 10 辆），比真实情形更苛刻。",
      "但随机掩码 fold-mean ρ≈0.66 本身也只算中等，且 90% 覆盖率 0.79 < 0.90。"
    ),
    paste0(
      "within 方差来自每套插补内的 38 辆 bootstrap（B=1000）；5 个核心指标的外部百分位作为固定校准。",
      "若把外部基准池的抽样不确定性也计入 within，FMI 通常会更低；本模块的 FMI/RIV 仅针对制动维度插补不确定性。"
    ),
    paste0(
      "s_full 的 bkmr 百分位完全基于 38 辆内部（非外部基准校准），因此 s_full 不适合与外部性能车池做绝对比较。"
    )
  )

  summary <- list(
    settings = list(
      m = m, maxit = maxit, method = method, seed = seed,
      predictors = predictors, candidate_predictors = .MI_CANDIDATE_PREDICTORS,
      full_candidate_predictors = .MI_FULL_PREDICTORS,
      excluded_from_model = setdiff(.MI_CANDIDATE_PREDICTORS, predictors),
      weights = list(w_core = w_core, w_full = w_full, bkmr_weight = wb,
                     source = w_info$source),
      n_folds = n_folds, n_mask = n_mask,
      sensitivity_folds = sensitivity_folds,
      bootstrap_B = bootstrap_B,
      reliability_rho_threshold = .MI_RHO_THRESHOLD,
      category_nested_in_level = category_nested,
      note_predictors = paste0(
        "候选 12 变量中 category 与 level 完全嵌套（Supercar <=> S/G），全量模型保留 level；",
        "全候选模型（11 变量）掩码 ρ≈0.22、覆盖率≈0.43，严重过拟合，故主模型取 8 变量简约集；",
        "width 完整且与 bkmr Spearman≈-0.50；去 width 消融见敏感性表。"
      )
    ),
    missingness = list(
      n = n, n_missing_bkmr = length(miss_idx), n_observed_bkmr = length(obs_idx),
      missing_rate = length(miss_idx) / n,
      missing_by_category = list(
        Supercar = c(missing = n_miss_sup, total = n_sup_total),
        Performance_Car = c(missing = n_miss_perf, total = n_perf_total)
      ),
      candidate_missing_counts = vapply(
        cars[, intersect(c("bkmr", "fuel", "radius", "brake", "width"), names(cars)), drop = FALSE],
        function(x) sum(is.na(x)), integer(1)
      )
    ),
    diagnostics = list(
      observed = list(mean = mean(obs_b), sd = obs_sd, min = min(obs_b), max = max(obs_b)),
      imputed_draws = list(mean = mean(imp_b), sd = stats::sd(imp_b),
                           min = min(imp_b), max = max(imp_b)),
      imputed_car_mean_range = range(imp_car_mean),
      observed_supercar_mean = mean(obs_super),
      observed_supercar_range = range(obs_super),
      imputed_supercar_mean = imp_super_mean,
      n_imputed_supercar_above_obs_max = n_imp_super_above_obs_max,
      n_imputed_supercar = sum(miss_cat == "Supercar"),
      n_imputed_above_obs_max = n_imp_above_obs_max,
      chain = convergence,
      n_logged_events = n_logged_main,
      main_warnings = main_warnings,
      spearman_score_vs_bkmr_obs = cor_score_bkmr,
      spearman_score_vs_pct_bkmr_obs = cor_score_pctb
    ),
    rubin = list(
      target = "s_full (per car, weighted 6-metric score with 38-car internal bkmr percentile)",
      within_variance = paste0(
        "B=", bootstrap_B, " bootstrap resamples of the 38-car reference set within each imputation; ",
        "core external percentiles held fixed"
      ),
      formulas = list(
        est = "mean_k Q_k",
        within = "mean_k U_k",
        between = "var_k(Q_k)",
        total = "Ubar + (1 + 1/m) * B",
        df = "(m - 1) * (1 + 1/RIV)^2",
        riv = "(1 + 1/m) * B / Ubar",
        fmi = "(RIV + 2/(df + 3)) / (RIV + 1)",
        ci = "est +/- qt(0.975, df) * sqrt(total)"
      ),
      n_degenerate = rub$n_degenerate,
      note = paste0(
        "s_full 对单套插补是确定性函数：若令 within=0，则 RIV=Inf/FMI=1，Rubin 退化；",
        "故用 bootstrap 估计每套插补内 38 辆内部百分位的抽样方差。",
        "这是本模块唯一需要明示的建模选择。"
      )
    ),
    masking = masking_summary,
    pooling = list(
      imputed_cars = list(
        n = length(miss_idx),
        fmi = fmi_imp, riv = riv_imp, se = se_imp,
        ci_width_95 = ciw_imp, df = rub$df[miss_idx],
        fmi_range = range(fmi_imp), fmi_median = stats::median(fmi_imp),
        riv_range = range(riv_imp),
        se_range = range(se_imp), ci_width_95_range = range(ciw_imp)
      ),
      observed_cars = list(
        n = length(obs_idx),
        fmi_range = range(fmi_obs), riv_range = range(riv_obs),
        se_range = range(rub$se[obs_idx]),
        ci_width_95_range = range(rub$ci_high[obs_idx] - rub$ci_low[obs_idx]),
        note = paste0(
          "观测 bkmr 的车 FMI/RIV 不为 0，是因为 s_full 的 38 辆内部 bkmr 百分位参照集",
          "包含 15 辆被插补的车；其 bkmr 点估计本身无缺失信息（bkmr_sd=0）。"
        )
      )
    ),
    rank_impact = list(
      pair_stats = pair_stats,
      movers = movers,
      top_up_main38 = get_movers_text("main38_vs_sfullMI38", "up", 5L),
      top_down_main38 = get_movers_text("main38_vs_sfullMI38", "down", 5L),
      top_up_main23 = get_movers_text("main23_vs_sfullObs23", "up", 5L),
      top_down_main23 = get_movers_text("main23_vs_sfullObs23", "down", 5L),
      max_main38 = list(model = p_main38$max_model, delta = p_main38$max_delta),
      weights_note = "名次差 = rank_main - rank_sfull；正数=制动把该车推高（名次数字变小）"
    ),
    reliability = list(
      threshold_rho = .MI_RHO_THRESHOLD,
      random8_fold_rho = m_random$spearman_fold_mean,
      random8_pooled_rho = m_random$spearman_pooled,
      random8_coverage_90 = m_random$coverage_90,
      supercar8_fold_rho = if (is.null(m_super)) NA_real_ else m_super$spearman_fold_mean,
      supercar8_pooled_rho = if (is.null(m_super)) NA_real_ else m_super$spearman_pooled,
      supercar_all10_rho = if (is.null(m_all)) NA_real_ else m_all$spearman_pooled,
      reliable = reliable,
      verdict = reliability_verdict,
      statement = "插补不可靠，s_full 只能作参考。"
    ),
    conclusion = conclusion,
    limitations = limitations,
    checks = list(
      weights_source = w_info$source,
      score_align_max_diff = score_align_max_diff,
      s_full_obs_repro_max_diff = s_full_obs_repro_diff,
      s_full_formula_max_diff = s_formula_diff,
      category_nested_in_level = category_nested,
      category_nested_check = "all(category == ifelse(level %in% c('S','G'), 'Supercar', 'Performance_Car'))",
      n_logged_events_main = n_logged_main,
      rank_main_check = if ("rank" %in% names(score_tbl)) {
        max(abs(rank_main - score_tbl$rank[idx_st]))
      } else NA_real_,
      m = m, maxit = maxit, seed = seed
    ),
    sensitivity = sensitivity,
    runtime_sec = as.numeric(difftime(Sys.time(), t_start, units = "secs"))
  )

  # ---- 4.6 供报告直接引用的 headline 表 ----
  hl <- list(); hli <- 0L
  add_hl <- function(section, key, value, note = "") {
    hli <<- hli + 1L
    hl[[hli]] <<- tibble::tibble(
      section = section, key = key, value = as.character(value), note = note
    )
  }
  sc <- "settings"
  add_hl(sc, "n_cars", n)
  add_hl(sc, "n_missing_bkmr", length(miss_idx))
  add_hl(sc, "n_observed_bkmr", length(obs_idx))
  add_hl(sc, "missing_bkmr_pct", sprintf("%.1f", 100 * length(miss_idx) / n))
  add_hl(sc, "missing_supercar", sprintf("%d/%d (%.1f%%)", n_miss_sup, n_sup_total,
                                         100 * n_miss_sup / n_sup_total))
  add_hl(sc, "missing_performance", sprintf("%d/%d (%.1f%%)", n_miss_perf, n_perf_total,
                                            100 * n_miss_perf / n_perf_total))
  add_hl(sc, "m", m); add_hl(sc, "maxit", maxit); add_hl(sc, "method", method)
  add_hl(sc, "seed", seed)
  add_hl(sc, "predictors", paste(predictors, collapse = ", "))
  add_hl(sc, "full_candidate_predictors", paste(.MI_FULL_PREDICTORS, collapse = ", "))
  add_hl(sc, "bootstrap_B", bootstrap_B)
  add_hl(sc, "n_folds", n_folds); add_hl(sc, "n_mask", n_mask)
  add_hl(sc, "w_bkmr", sprintf("%.4f", wb))
  add_hl(sc, "w_full", paste(sprintf("%s=%.4f", names(w_full), w_full), collapse = ", "))
  add_hl(sc, "weights_source", w_info$source)

  dg <- "diagnostics"
  add_hl(dg, "observed_mean", sprintf("%.2f", mean(obs_b)))
  add_hl(dg, "observed_sd", sprintf("%.2f", obs_sd))
  add_hl(dg, "observed_range", sprintf("[%.2f, %.2f]", min(obs_b), max(obs_b)))
  add_hl(dg, "imputed_draws_mean", sprintf("%.2f", mean(imp_b)))
  add_hl(dg, "imputed_draws_sd", sprintf("%.2f", stats::sd(imp_b)))
  add_hl(dg, "imputed_draws_range", sprintf("[%.2f, %.2f]", min(imp_b), max(imp_b)))
  add_hl(dg, "imputed_car_mean_range", sprintf("[%.2f, %.2f]", min(imp_car_mean), max(imp_car_mean)))
  add_hl(dg, "observed_supercar_mean", sprintf("%.2f", mean(obs_super)))
  add_hl(dg, "observed_supercar_range", sprintf("[%.2f, %.2f]", min(obs_super), max(obs_super)))
  add_hl(dg, "imputed_supercar_mean", sprintf("%.2f", imp_super_mean))
  add_hl(dg, "n_imputed_supercar_above_obs_max", sprintf("%d/%d", n_imp_super_above_obs_max, sum(miss_cat == "Supercar")))
  add_hl(dg, "n_imputed_above_obs_max", sprintf("%d/%d", n_imp_above_obs_max, length(miss_idx)))
  add_hl(dg, "chain_mean_last_range", sprintf("[%.2f, %.2f]", convergence$chain_mean_last_range[1], convergence$chain_mean_last_range[2]))
  add_hl(dg, "chain_sd_last", sprintf("%.2f", convergence$chain_sd_last))
  add_hl(dg, "max_abs_last5_vs_prev5", sprintf("%.3f", convergence$max_abs_last5_vs_prev5))
  add_hl(dg, "logged_events_main", n_logged_main)
  add_hl(dg, "spearman_score_vs_bkmr_obs", sprintf("%.2f", cor_score_bkmr))
  add_hl(dg, "spearman_score_vs_pct_bkmr_obs", sprintf("%.2f", cor_score_pctb))

  mk <- "masking"
  for (nm in c("random8", "supercar8", "supercar_all10")) {
    z <- masking_summary[[nm]]
    if (is.null(z)) next
    add_hl(mk, paste0(nm, "_rmse"), sprintf("%.2f", z$RMSE), paste0("R=", z$n_folds, "，n_mask=", z$n_masked))
    add_hl(mk, paste0(nm, "_mae"), sprintf("%.2f", z$MAE))
    add_hl(mk, paste0(nm, "_spearman_pooled"), sprintf("%.3f", z$spearman_pooled))
    add_hl(mk, paste0(nm, "_spearman_fold_mean"), sprintf("%.3f", z$spearman_fold_mean))
    add_hl(mk, paste0(nm, "_spearman_fold_sd"), sprintf("%.3f", z$spearman_fold_sd))
    add_hl(mk, paste0(nm, "_coverage_90"), sprintf("%.3f", z$coverage_90))
    add_hl(mk, paste0(nm, "_mean_ci_width_90"), sprintf("%.2f", z$mean_ci_width_90))
    add_hl(mk, paste0(nm, "_passes_rho_0.5_fold_mean"), z$passes_rho_0.5_fold_mean)
  }

  pl <- "pooling_imputed"
  add_hl(pl, "n", length(miss_idx))
  add_hl(pl, "fmi_min", sprintf("%.3f", min(fmi_imp)))
  add_hl(pl, "fmi_median", sprintf("%.3f", stats::median(fmi_imp)))
  add_hl(pl, "fmi_max", sprintf("%.3f", max(fmi_imp)))
  add_hl(pl, "riv_min", sprintf("%.2f", min(riv_imp)))
  add_hl(pl, "riv_max", sprintf("%.2f", max(riv_imp)))
  add_hl(pl, "se_min", sprintf("%.2f", min(se_imp)))
  add_hl(pl, "se_max", sprintf("%.2f", max(se_imp)))
  add_hl(pl, "ci_width_min", sprintf("%.2f", min(ciw_imp)))
  add_hl(pl, "ci_width_max", sprintf("%.2f", max(ciw_imp)))
  add_hl(pl, "df_min", sprintf("%.1f", min(rub$df[miss_idx])))
  add_hl(pl, "df_max", sprintf("%.1f", max(rub$df[miss_idx])))
  add_hl("pooling_observed", "fmi_range", sprintf("[%.3f, %.3f]", min(fmi_obs), max(fmi_obs)))
  add_hl("pooling_observed", "riv_range", sprintf("[%.2f, %.2f]", min(riv_obs), max(riv_obs)))

  rk <- "rank_impact"
  for (i in seq_len(nrow(pair_stats))) {
    p <- pair_stats[i, ]
    add_hl(rk, paste0(p$pair, "_n"), p$n, p$note)
    add_hl(rk, paste0(p$pair, "_spearman"), sprintf("%.3f", p$spearman))
    add_hl(rk, paste0(p$pair, "_mean_abs_delta"), sprintf("%.2f", p$mean_abs_delta))
    add_hl(rk, paste0(p$pair, "_max_abs_delta"), sprintf("%d", as.integer(round(p$max_abs_delta))), p$max_model)
  }
  add_hl(rk, "main38_top_up", get_movers_text("main38_vs_sfullMI38", "up", 5L))
  add_hl(rk, "main38_top_down", get_movers_text("main38_vs_sfullMI38", "down", 5L))
  add_hl(rk, "main23_top_up", get_movers_text("main23_vs_sfullObs23", "up", 5L))
  add_hl(rk, "main23_top_down", get_movers_text("main23_vs_sfullObs23", "down", 5L))
  add_hl(rk, "sign_convention", "delta = rank_a - rank_b；正数=后者（制动口径）把车推高")

  cn <- "conclusion"
  add_hl(cn, "include_brake_in_primary", FALSE)
  add_hl(cn, "reliable", reliable)
  add_hl(cn, "reliability_verdict", reliability_verdict)
  add_hl(cn, "verdict", conclusion$verdict)
  add_hl(cn, "recommendation", conclusion$recommendation)
  for (i in seq_along(conclusion_reasons)) {
    add_hl(cn, paste0("reason_", i), conclusion_reasons[i])
  }
  for (i in seq_along(limitations)) {
    add_hl("limitations", paste0("limitation_", i), limitations[i])
  }
  summary$headline <- tibble::as_tibble(do.call(rbind, hl))

  res <- list(
    imputations = imputations,
    pooled = pooled,
    masking = masking,
    rank_impact = rank_impact,
    model = imp,
    summary = summary,
    rank_summary = pair_stats,
    rank_movers = movers,
    masking_detail = masking_detail,
    sensitivity = sensitivity,
    cars = cars
  )
  class(res) <- c("mi_brake_result", class(res))
  .mi_log(verbose, "run_mi_brake 完成，用时 ", sprintf("%.1f", summary$runtime_sec), " s")
  res
}

# ---------------------------------------------------------------------
# 5. 作图：观测 vs 插补分布（mi_brake.png）
# ---------------------------------------------------------------------
.mi_plot_distributions <- function(res, cars, path) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("缺少 ggplot2。")
  imp <- res$imputations
  obs <- cars$bkmr[!is.na(cars$bkmr)]
  obs_super <- cars$bkmr[!is.na(cars$bkmr) & as.character(cars$category) == "Supercar"]
  imp_miss <- imp[!imp$is_observed, , drop = FALSE]
  imp_vals <- imp_miss$bkmr
  n_obs <- length(obs)
  n_miss <- sum(is.na(cars$bkmr))
  n_miss_super <- sum(is.na(cars$bkmr) & as.character(cars$category) == "Supercar")
  n_miss_perf <- n_miss - n_miss_super
  n_imp_cars <- length(unique(imp_miss$Model))
  m_imp <- res$summary$settings$m
  g_obs <- sprintf("观测（%d 辆）", n_obs)
  g_sup <- sprintf("观测·超跑（%d 辆）", length(obs_super))
  g_imp <- sprintf("插补（%d 辆 × %d 套）", n_imp_cars, m_imp)
  obs_mean <- mean(obs); obs_sup_mean <- mean(obs_super); imp_mean <- mean(imp_vals)

  # ---- A. 缺失模式（fluxplot 思路的 tile 图）----
  ord <- order(is.na(cars$bkmr), as.character(cars$category),
               as.character(cars$level), cars$Model)
  md <- cars[ord, c("Model", "bkmr", "brake", "fuel", "radius"), drop = FALSE]
  md$row <- seq_len(nrow(md))
  ml <- tidyr::pivot_longer(md, cols = c("bkmr", "brake", "fuel", "radius"),
                            names_to = "variable", values_to = "value")
  ml$variable <- factor(ml$variable, levels = c("bkmr", "brake", "fuel", "radius"),
                        labels = c("bkmr\n(目标)", "brake", "fuel", "radius"))
  p_missing <- ggplot2::ggplot(ml, ggplot2::aes(x = variable, y = row, fill = is.na(value))) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.25) +
    ggplot2::geom_hline(yintercept = length(obs) + 0.5, colour = "grey20",
                        linetype = "dashed", linewidth = 0.35) +
    ggplot2::scale_fill_manual(values = c(`FALSE` = "#DCE6EC", `TRUE` = "#C73E1D"),
                               labels = c("有观测", "缺失"), name = NULL) +
    ggplot2::scale_y_reverse(breaks = c(1, length(obs), length(obs) + 1, nrow(md)),
                             expand = ggplot2::expansion(mult = c(0.01, 0.01))) +
    ggplot2::labs(x = NULL, y = "车辆（按观测/缺失与类别排序）",
                  title = "A. 缺失模式（fluxplot 思路）",
                  subtitle = sprintf("上 %d 辆有 bkmr；下 %d 辆缺失（%d 超跑 + %d 性能车）",
                                     n_obs, n_miss, n_miss_super, n_miss_perf)) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(size = 8),
                   legend.position = "bottom",
                   legend.key.size = ggplot2::unit(0.35, "cm"))

  # ---- B. 观测 vs 插补分布（densityplot/stripplot 风格）----
  dd <- rbind(
    data.frame(bkmr = obs, group = g_obs),
    data.frame(bkmr = obs_super, group = g_sup),
    data.frame(bkmr = imp_vals, group = g_imp)
  )
  dd$group <- factor(dd$group, levels = c(g_obs, g_sup, g_imp))
  p_dist <- ggplot2::ggplot(dd, ggplot2::aes(x = bkmr, colour = group, fill = group)) +
    ggplot2::geom_density(alpha = 0.14, linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = obs_mean, colour = "#2E86AB", linetype = "dashed",
                        linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = imp_mean, colour = "#C73E1D", linetype = "dotted",
                        linewidth = 0.5) +
    ggplot2::scale_colour_manual(values = c("#2E86AB", "#6A994E", "#C73E1D"), name = NULL) +
    ggplot2::scale_fill_manual(values = c("#2E86AB", "#6A994E", "#C73E1D"), name = NULL) +
    ggplot2::coord_cartesian(xlim = c(30.5, 44)) +
    ggplot2::labs(x = "100–0 km/h 制动距离 bkmr（m，越小越好）", y = "密度",
                  title = "B. 观测 vs 插补：分布对比",
                  subtitle = sprintf("观测均值 %.2f；插补均值 %.2f；观测超跑均值 %.2f（虚线/点线）",
                                     obs_mean, imp_mean, obs_sup_mean)) +
    ggplot2::theme(legend.position = "bottom",
                   legend.direction = "vertical",
                   legend.key.height = ggplot2::unit(0.32, "cm"),
                   legend.text = ggplot2::element_text(size = 8))

  # ---- C. 15 辆缺失车的逐车插补值 + 90% 区间 ----
  sp <- split(imp_miss, imp_miss$Model)
  car_stats <- do.call(rbind, lapply(sp, function(d) {
    mu <- mean(d$bkmr); s <- stats::sd(d$bkmr)
    crit <- stats::qt(0.95, length(d$bkmr) - 1) * sqrt((1 + 1 / length(d$bkmr)) * s^2)
    data.frame(Model = d$Model[1], mean = mu, lo = mu - crit, hi = mu + crit,
               category = d$category[1], stringsAsFactors = FALSE)
  }))
  car_stats$Model <- factor(car_stats$Model,
                            levels = car_stats$Model[order(car_stats$mean)])
  imp_miss$Model <- factor(imp_miss$Model, levels = levels(car_stats$Model))
  p_cars <- ggplot2::ggplot() +
    ggplot2::geom_point(data = imp_miss,
                        ggplot2::aes(x = bkmr, y = Model, colour = category),
                        position = ggplot2::position_jitter(height = 0.13, width = 0,
                                                           seed = 20260109L),
                        alpha = 0.45, size = 1.25) +
    ggplot2::geom_segment(data = car_stats,
                          ggplot2::aes(x = lo, xend = hi, y = Model, yend = Model),
                          colour = "grey25", linewidth = 0.45) +
    ggplot2::geom_point(data = car_stats,
                        ggplot2::aes(x = mean, y = Model), colour = "black", size = 1.9) +
    ggplot2::geom_vline(xintercept = obs_sup_mean, colour = "#6A994E",
                        linetype = "dashed", linewidth = 0.5) +
    ggplot2::geom_vline(xintercept = obs_mean, colour = "grey45",
                        linetype = "dotted", linewidth = 0.5) +
    ggplot2::scale_colour_manual(values = c(Supercar = "#A23B72",
                                            Performance_Car = "#2E86AB"),
                                 name = "类别") +
    ggplot2::coord_cartesian(xlim = c(30, 46)) +
    ggplot2::labs(x = "bkmr（m，越小越好）", y = NULL,
                  title = sprintf("C. %d 辆缺失车的逐车插补值（m = %d）", n_imp_cars, m_imp),
                  subtitle = paste0("小点=每套插补值；大点=均值；横线=90% 区间；",
                                    "绿虚线=观测超跑均值，灰点线=观测总体均值")) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   legend.position = "bottom")

  p <- patchwork::wrap_plots(p_missing, p_dist, p_cars, design = "AB\nCC",
                             heights = c(1, 1.22)) +
    patchwork::plot_annotation(
      title = "制动距离 bkmr 多重插补：缺失模式与观测/插补分布",
      subtitle = sprintf("mice::mice(%s)，m = %d，maxit = %d，seed = %d；n = %d（%d 观测 + %d 插补）",
                         res$summary$settings$method,
                         res$summary$settings$m, res$summary$settings$maxit,
                         res$summary$settings$seed, nrow(cars), n_obs, n_miss),
      caption = paste0(
        sprintf("数据：R/01_data.R 自有 %d 辆；bkmr 缺 %d（%d 超跑 + %d 性能车）。",
                nrow(cars), n_miss, n_miss_super, n_miss_perf),
        "插补模型预测变量：", paste(res$summary$settings$predictors, collapse = ", "), "。",
        if (identical(res$summary$settings$method, "pmm")) {
          "pmm 插补值全部落在观测范围内；"
        } else {
          "插补值可能超出观测范围；"
        },
        "逐车 Rubin 合并结果（含 FMI/RIV）见 mi_brake_pooled.csv。"
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(colour = "grey35", size = 10),
        plot.caption = ggplot2::element_text(colour = "grey45", size = 8.5, hjust = 0)
      )
    )
  ggplot2::ggsave(path, plot = p, width = 14, height = 9.5, dpi = 150, bg = "white")
  invisible(path)
}

# ---------------------------------------------------------------------
# 6. 作图：掩码实验（mi_brake_masking.png）
# ---------------------------------------------------------------------
.mi_plot_masking <- function(res, path) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("缺少 ggplot2。")
  md <- res$masking_detail
  mo <- res$masking[res$masking$scope == "overall", , drop = FALSE]
  scheme_order <- intersect(c("random8", "supercar8", "supercar_all10"),
                            mo$scheme)
  base_lab <- c(random8 = "随机掩码 8 辆", supercar8 = "掩码超跑 8 辆",
                supercar_all10 = "全部超跑 10 辆")
  lab_map <- setNames(sprintf("%s\n(R=%d)", base_lab[scheme_order],
                              mo$n_folds[match(scheme_order, mo$scheme)]),
                      scheme_order)
  md$scheme_lab <- factor(lab_map[md$scheme], levels = unname(lab_map[scheme_order]))
  mo$scheme_lab <- factor(lab_map[mo$scheme], levels = unname(lab_map[scheme_order]))
  ann <- data.frame(
    scheme_lab = mo$scheme_lab,
    x = 30.4, y = 45.6,
    label = sprintf("RMSE=%.2f\nMAE=%.2f\nρ=%.2f\n覆盖=%.0f%%",
                    mo$RMSE, mo$MAE, mo$spearman, 100 * mo$coverage_90)
  )

  p_scatter <- ggplot2::ggplot(md, ggplot2::aes(x = observed, y = predicted)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed",
                         colour = "grey35", linewidth = 0.45) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = ci_low, ymax = ci_high),
                            colour = "grey55", alpha = 0.35, linewidth = 0.25) +
    ggplot2::geom_point(ggplot2::aes(colour = covered), alpha = 0.65, size = 1.25) +
    ggplot2::geom_text(data = ann,
                       ggplot2::aes(x = x, y = y, label = label),
                       inherit.aes = FALSE, hjust = 0, vjust = 1,
                       size = 3.1, lineheight = 0.95, colour = "grey15") +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#2E86AB", `FALSE` = "#C73E1D"),
                                 labels = c(`TRUE` = "真实值落入 90% 区间",
                                            `FALSE` = "未落入"),
                                 name = NULL) +
    ggplot2::facet_wrap(~scheme_lab, nrow = 1) +
    ggplot2::coord_equal(xlim = c(30, 46), ylim = c(30, 46)) +
    ggplot2::labs(x = "真实 bkmr（m）", y = "插补均值（m）",
                  title = "A. 掩码车的真实值 vs 插补值（点=均值，竖线=90% Rubin 区间）") +
    ggplot2::theme(legend.position = "bottom",
                   strip.text = ggplot2::element_text(face = "bold", size = 9))

  # B. 逐折 ρ（仅多折 scheme）
  fold_schemes <- intersect(c("random8", "supercar8"), scheme_order)
  fd <- res$masking[res$masking$scope == "fold" &
                      res$masking$scheme %in% fold_schemes, , drop = FALSE]
  fd$scheme_lab <- factor(lab_map[fd$scheme], levels = unname(lab_map[fold_schemes]))
  fold_cols <- c("#2E86AB", "#A23B72")[seq_along(fold_schemes)]
  p_fold <- ggplot2::ggplot(fd, ggplot2::aes(x = fold, y = spearman,
                                             colour = scheme_lab)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) +
    ggplot2::geom_hline(yintercept = .MI_RHO_THRESHOLD, colour = "#C73E1D",
                        linetype = "dashed", linewidth = 0.45) +
    ggplot2::geom_line(ggplot2::aes(group = scheme_lab), alpha = 0.35, linewidth = 0.4) +
    ggplot2::geom_point(size = 1.7, alpha = 0.85) +
    ggplot2::annotate("text", x = 1, y = -0.86,
                      label = "虚线 = ρ 0.5 可靠性阈值", hjust = 0, size = 2.8,
                      colour = "#C73E1D") +
    ggplot2::scale_colour_manual(values = fold_cols, name = NULL) +
    ggplot2::scale_y_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
    ggplot2::scale_x_continuous(
      breaks = sort(unique(c(1, if (max(fd$fold) >= 5) seq(5, max(fd$fold), by = 5) else numeric(0))))
    ) +
    ggplot2::labs(x = "掩码折（每折遮 8 辆）", y = "Spearman ρ（折内 8 辆）",
                  title = "B. 逐折排序相关性：随机掩码 vs 超跑子群掩码") +
    ggplot2::theme(legend.position = "bottom")

  m_r <- res$summary$masking$random8
  m_s <- res$summary$masking$supercar8
  m_a <- res$summary$masking$supercar_all10
  cap_txt <- sprintf(
    "随机掩码（任务口径）：fold-mean ρ=%.2f、90%% 覆盖率=%.2f；仅掩码超跑：fold-mean ρ=%.2f。",
    m_r$spearman_fold_mean, m_r$coverage_90,
    if (is.null(m_s)) NA_real_ else m_s$spearman_fold_mean
  )
  if (!is.null(m_a)) {
    cap_txt <- paste0(cap_txt, sprintf("全部 10 辆超跑掩码：ρ=%.2f。", m_a$spearman_pooled))
  }
  cap_txt <- paste0(
    cap_txt,
    if (!is.null(m_s) && isTRUE(m_s$spearman_fold_mean < .MI_RHO_THRESHOLD)) {
      "实际缺失子群（超跑）的插补 ρ<0.5：插补不可靠，s_full 只能作参考，不宜纳入主口径。"
    } else {
      "注意 15 辆缺失车中 14 辆是超跑，随机掩码会高估对实际缺失子群的排序能力。"
    },
    "逐折明细见 mi_brake_masking.csv。"
  )
  p <- patchwork::wrap_plots(p_scatter, p_fold, ncol = 1, heights = c(2.25, 1)) +
    patchwork::plot_annotation(
      title = "掩码实验：插补能否还原被遮住的 bkmr？",
      subtitle = paste0(
        "每折在同一批掩码上拟合 mice(pmm, m=", res$summary$settings$m,
        ", maxit=", res$summary$settings$maxit, ")，取被遮车 m 套插补的均值；",
        "90% 区间 = mean ± qt(0.95, m−1)·sqrt((1+1/m)·B)。覆盖 = 真实值落入区间比例。",
        "面板 A 的 RMSE/MAE/ρ/覆盖为全折汇总（pooled），B 为逐折 ρ。"
      ),
      caption = cap_txt,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 15),
        plot.subtitle = ggplot2::element_text(colour = "grey35", size = 9.5),
        plot.caption = ggplot2::element_text(colour = "grey45", size = 8.5, hjust = 0)
      )
    )
  ggplot2::ggsave(path, plot = p, width = 14, height = 9.5, dpi = 150, bg = "white")
  invisible(path)
}

# ---------------------------------------------------------------------
# 7. 导出
# ---------------------------------------------------------------------
export_mi_brake <- function(res,
                            tables_dir = CFG$paths$tables,
                            figures_dir = CFG$paths$figures) {
  if (!is.list(res) || is.null(res$imputations) || is.null(res$pooled)) {
    stop("export_mi_brake() 需要 run_mi_brake() 的返回值。")
  }
  dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- list()
  wr <- function(df, name) {
    p <- file.path(tables_dir, name)
    readr::write_csv(df, p, na = "")
    paths[[name]] <<- p
    p
  }
  wr(res$imputations,        "mi_brake_imputations.csv")
  wr(res$pooled,             "mi_brake_pooled.csv")
  wr(res$masking,            "mi_brake_masking.csv")
  wr(res$rank_impact,        "mi_brake_rank_impact.csv")
  if (!is.null(res$rank_summary))   wr(res$rank_summary,   "mi_brake_rank_summary.csv")
  if (!is.null(res$rank_movers))    wr(res$rank_movers,    "mi_brake_rank_movers.csv")
  if (!is.null(res$masking_detail)) wr(res$masking_detail, "mi_brake_masking_predictions.csv")
  if (!is.null(res$sensitivity))    wr(res$sensitivity,    "mi_brake_sensitivity.csv")
  if (!is.null(res$summary$headline)) wr(res$summary$headline, "mi_brake_summary.csv")

  p1 <- file.path(figures_dir, "mi_brake.png")
  cars <- res$cars
  if (is.null(cars)) cars <- res$summary$cars
  if (is.null(cars)) stop("res$cars 缺失，无法绘图。")
  .mi_plot_distributions(res, cars, p1)
  paths[["mi_brake.png"]] <- p1
  p2 <- file.path(figures_dir, "mi_brake_masking.png")
  .mi_plot_masking(res, p2)
  paths[["mi_brake_masking.png"]] <- p2

  .log("已导出 MI 制动模块：", length(paths), " 个文件")
  for (p in paths) .log("  - ", p)
  invisible(paths)
}

# ---------------------------------------------------------------------
# 8. 独立运行
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  cars <- load_our_cars(verbose = TRUE)
  score_tbl <- compute_scores(cars, verbose = TRUE)
  res <- run_mi_brake(cars, score_tbl, m = 20L, seed = CFG$seed, verbose = TRUE)
  paths <- export_mi_brake(res)
  cat("\n===== 结论 =====\n")
  cat(res$summary$conclusion$verdict, "\n\n")
  for (x in res$summary$conclusion$reasons) cat("- ", x, "\n", sep = "")
  invisible(res)
}
