# =====================================================================
# 13_laptime_v2.R — 赛道圈速预测模型 v2（嵌套 CV + 特征工程 + 集成 + 敏感性）
# ---------------------------------------------------------------------
# 目标：在 v1（R/06_laptime.R）基础上做可审计的升级，并诚实评估是否真的更好。
#
# v1 的主要问题：
#   (1) 算法选择与 CV 评估共用同一套 5 折 × 5 次重复 CV（非嵌套，指标偏乐观）；
#   (2) Nürburgring 的 R² 受 1 条 3×IQR 极端慢车（G55 AMG, 685.5 s）主导；
#   (3) Top Gear 泛化弱（R²≈0.55）；
#   (4) 训练集 173/411 行做同厂商+同车型最近年份特征回填，回填是否帮忙未检验；
#   (5) 未系统尝试对数、交互项、集成。
#
# v2 的应对：
#   - 嵌套 CV：外层 5 折（× 3 次重复）只用于评估；内层 3 折用于算法/超参/
#     特征集选择及堆叠权重。外层指标是可信的泛化估计。
#   - 特征集（只用外部库可获得且自有 38 辆也有的特征；**不使用 year**）：
#       base     : hp, torque, maxsp, spup, weight, drivetrain
#       ratio    : base + ratio = hp/weight（v1 特征集）
#       log      : log(hp), log(torque), log(maxsp), log(spup), log(weight), drivetrain
#       interact : ratio + hp_x_weight = hp*weight/1e5
#       full     : log 特征 + ratio + hp_x_weight
#     驱动形式用 RWD/FWD 两个 0/1 哑变量（AWD 为参照）；FWD 样本少，不能
#     单独拟合，只能以哑变量共享斜率；任何目标下都不把 FWD 中置成独立模型。
#   - 算法：randomForest（mtry 2/3）、ranger（mtry 2/3）、gbm（depth 2/3）、
#     mgcv::gam（k 4/6）、LM；共 45 个候选（9 个超参变体 × 5 个特征集）。
#   - 集成：内层 CV 选出的每个算法族最佳成员，用 NNLS（权重非负、和为 1）
#     在**内层 out-of-fold 预测**上拟合权重（stacking）；另试 top-3 等权平均。
#     内层评估堆叠时用 leave-one-inner-fold-out 重新拟合权重，避免权重在
#     同一批 OOF 上过拟合。
#   - 极端值：主分析保留全部有效行；Nürburgring 另做剔除 G55 的完整嵌套 CV。
#   - 回填：主分析用回填数据；另做 (a) 只用完全观测案例 (n_backfilled==0)
#     的嵌套 CV；(b) 共同评估集（外层仅按完全观测行分折，两个训练臂分别用
#     回填/不回填，在完全相同的测试行上比较），以分离“回填”与“极端值/
#     样本构成”的混淆。Nürburgring 共同评估时两个训练臂均剔除 G55。
#   - 区间：ranger quantile regression forest（5%–95%，名义 90%）；报告
#     外层 out-of-fold 经验覆盖率与区间宽度（含/不含极端值）。
#   - 外推/新颖度/可靠性：与 v1 同口径且更严格——按最终训练集 min-max 的
#     严格 range 外推、按未回填实测值的 range 外推、标准化特征空间最近邻
#     距离（训练 LOO 95 分位为阈值）的新颖度；reliability_flag 为三者之或。
#   - 特征重要性：held-out permutation importance（在外层测试折置换特征，
#     记录 OOF RMSE 的平均增量，单位秒）。
#
# 命名空间：不调用会被 randomForest::margin / mclust::count 掩盖的未限定函数。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# --- 0. 定位项目根并加载只读契约 -------------------------------------
if (!file.exists(file.path("R", "00_config.R"))) {
  .args <- commandArgs(trailingOnly = FALSE)
  .f <- sub("^--file=", "", .args[grep("^--file=", .args)])
  if (length(.f) == 1L && nzchar(.f)) {
    .cand <- dirname(dirname(normalizePath(.f, winslash = "/", mustWork = FALSE)))
    if (file.exists(file.path(.cand, "R", "00_config.R"))) setwd(.cand)
  }
}
source("R/00_config.R", encoding = "UTF-8")
source("R/01_data.R", encoding = "UTF-8")
source("R/06_laptime.R", encoding = "UTF-8")   # 只读：复用 load_laptime_data / .lt_make_folds / .lt_metrics

# --- 1. 常量 ----------------------------------------------------------
LT2_TARGETS <- CFG$laptime$targets

LT2_LABELS <- c(
  nurburgring_lap_sec = "Nurburgring",
  top_gear_lap_sec    = "Top Gear",
  lightning_lap_sec   = "Lightning Lap"
)

LT2_PREFIX <- c(
  nurburgring_lap_sec = "nurburgring",
  top_gear_lap_sec    = "topgear",
  lightning_lap_sec   = "lightning"
)

LT2_OUTER_FOLDS   <- 5L
LT2_INNER_FOLDS   <- 3L
LT2_OUTER_REPEATS <- 3L
LT2_INTERVAL_LEVEL <- 0.90
LT2_N_PERM        <- 3L
LT2_QRF_TREES     <- 1500L   # 每折 QRF 树数（最终模型用 3000）
LT2_QRF_TREES_FINAL <- 3000L
LT2_ENS_TOL       <- 0.01    # 内层：stacking 在内层 RMSE 不差于最优单模型 1% 时优先
# 主 v2 策略：固定使用“每算法族内层最优成员的 NNLS 堆叠”（外侧消融显示 stack 在
# 三个目标上均优于内层 single-vs-stack 选择规则；后者作为消融保留）。
LT2_STRATEGY      <- "stack"
LT2_QRF_FS        <- "ratio"  # 区间模型特征集：沿用 v1，保证区间口径可比

# v1 的连续特征口径（外推/新颖度沿用，保证可比且严格）
LT2_CONTINUOUS <- c("hp", "torque", "maxsp", "spup", "weight", "ratio")
LT2_RAW_FEATURES <- c("hp", "torque", "maxsp", "spup", "weight")
LT2_RAW_ALL <- c("hp", "torque", "maxsp", "spup", "weight", "drivetrain")

# 特征集：所有派生列都由 hp/torque/maxsp/spup/weight 机械计算，不含 year
LT2_FEATURE_SETS <- list(
  base = c("hp", "torque", "maxsp", "spup", "weight", "drv_RWD", "drv_FWD"),
  ratio = c("hp", "torque", "maxsp", "spup", "weight", "ratio", "drv_RWD", "drv_FWD"),
  log = c("log_hp", "log_torque", "log_maxsp", "log_spup", "log_weight", "drv_RWD", "drv_FWD"),
  interact = c("hp", "torque", "maxsp", "spup", "weight", "ratio", "hp_x_weight", "drv_RWD", "drv_FWD"),
  full = c("log_hp", "log_torque", "log_maxsp", "log_spup", "log_weight", "ratio", "hp_x_weight", "drv_RWD", "drv_FWD")
)

LT2_FEATURE_SET_LABELS <- c(
  base = "base (no ratio)",
  ratio = "ratio (v1 features)",
  log = "log transforms",
  interact = "ratio + hp x weight",
  full = "logs + ratio + hp x weight"
)

LT2_DRIVETRAIN_MAP <- c(all = "AWD", fr = "RWD", mr = "RWD", ff = "FWD")

# --- 2. 特征工程 ------------------------------------------------------
.lt2_prep <- function(d) {
  d <- as.data.frame(d)
  stopifnot(all(c("hp", "torque", "maxsp", "spup", "weight", "drivetrain") %in% names(d)))
  d$ratio <- d$hp / d$weight
  d$log_hp <- log(d$hp)
  d$log_torque <- log(d$torque)
  d$log_maxsp <- log(d$maxsp)
  d$log_spup <- log(d$spup)
  d$log_weight <- log(d$weight)
  d$hp_x_weight <- d$hp * d$weight / 1e5
  d$drv_RWD <- as.numeric(as.character(d$drivetrain) == "RWD")
  d$drv_FWD <- as.numeric(as.character(d$drivetrain) == "FWD")
  d
}

# 取某目标的有效训练行，派生特征、y、行号、3×IQR 极端值标记
.lt2_prep_target <- function(train, target) {
  d <- train[!is.na(train[[target]]), , drop = FALSE]
  d <- .lt2_prep(d)
  d$y <- as.numeric(d[[target]])
  d$.row_id <- seq_len(nrow(d))
  q <- stats::quantile(d$y, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  d$extreme <- d$y < q[1] - 3 * iqr | d$y > q[2] + 3 * iqr
  d
}

# --- 3. 候选网格（算法 × 超参 × 特征集） ------------------------------
.lt2_make_grid <- function() {
  algos <- data.frame(
    algo    = c("randomForest", "randomForest", "ranger", "ranger", "gbm", "gbm",
                "mgcv", "mgcv", "lm"),
    variant = c("RF_mtry2", "RF_mtry3", "ranger_mtry2", "ranger_mtry3",
                "GBM_d2", "GBM_d3", "GAM_k4", "GAM_k6", "LM"),
    family  = c("randomForest", "randomForest", "ranger", "ranger", "gbm", "gbm",
                "GAM", "GAM", "LM"),
    ntree   = c(1500L, 1500L, 1500L, 1500L, 1500L, 1500L, NA, NA, NA),
    mtry    = c(2L, 3L, 2L, 3L, NA, NA, NA, NA, NA),
    depth   = c(NA, NA, NA, NA, 2L, 3L, NA, NA, NA),
    k       = c(NA, NA, NA, NA, NA, NA, 4L, 6L, NA),
    stringsAsFactors = FALSE
  )
  g <- do.call(rbind, lapply(seq_len(nrow(algos)), function(i) {
    data.frame(algos[rep(i, length(LT2_FEATURE_SETS)), , drop = FALSE],
               feature_set = names(LT2_FEATURE_SETS), stringsAsFactors = FALSE)
  }))
  g$key <- paste(g$variant, g$feature_set, sep = "|")
  rownames(g) <- NULL
  g
}

LT2_GRID <- .lt2_make_grid()

.lt2_formula <- function(family, feature_set, k = 4L) {
  cols <- LT2_FEATURE_SETS[[feature_set]]
  if (identical(family, "GAM")) {
    cont <- setdiff(cols, c("drv_RWD", "drv_FWD"))
    rhs <- paste(c(sprintf("s(%s, k = %d)", cont, k), "drv_RWD", "drv_FWD"),
                 collapse = " + ")
  } else {
    rhs <- paste(cols, collapse = " + ")
  }
  stats::as.formula(paste("y ~", rhs))
}

.lt2_fit <- function(cand, tr, seed) {
  f <- .lt2_formula(cand$family, cand$feature_set,
                    ifelse(is.na(cand$k), 4L, as.integer(cand$k)))
  set.seed(seed)
  switch(as.character(cand$family),
    randomForest = randomForest::randomForest(
      f, data = tr, ntree = as.integer(cand$ntree), mtry = as.integer(cand$mtry),
      nodesize = 2, importance = FALSE),
    ranger = ranger::ranger(
      f, data = tr, num.trees = as.integer(cand$ntree), mtry = as.integer(cand$mtry),
      min.node.size = 2, seed = seed, num.threads = 1),
    gbm = gbm::gbm(
      f, data = tr, distribution = "gaussian", n.trees = as.integer(cand$ntree),
      interaction.depth = as.integer(cand$depth), shrinkage = 0.02,
      n.minobsinnode = 5, bag.fraction = 0.5, verbose = FALSE, n.cores = 1),
    GAM = mgcv::gam(f, data = tr, method = "REML", select = TRUE),
    LM = stats::lm(f, data = tr),
    stop("未知算法族：", cand$family)
  )
}

.lt2_predict <- function(cand, fit, nd) {
  switch(as.character(cand$family),
    randomForest = as.numeric(stats::predict(fit, newdata = nd)),
    ranger = as.numeric(stats::predict(fit, data = nd)$predictions),
    gbm = as.numeric(stats::predict(fit, newdata = nd, n.trees = fit$n.trees)),
    GAM = as.numeric(stats::predict(fit, newdata = nd, type = "response")),
    LM = as.numeric(stats::predict(fit, newdata = nd)),
    stop("未知算法族：", cand$family)
  )
}

# --- 4. 堆叠权重（NNLS，和为 1） --------------------------------------
.lt2_stack_weights <- function(P, y) {
  k <- ncol(P)
  if (k == 0L) return(numeric(0))
  if (k == 1L) return(1)
  P <- as.matrix(P)
  ok <- is.finite(y) & rowSums(!is.finite(P)) == 0L
  P <- P[ok, , drop = FALSE]; y <- y[ok]
  if (nrow(P) < k + 2L) return(rep(1 / k, k))
  D <- crossprod(P)
  D <- D + diag(1e-8 * max(mean(diag(D)), 1e-8), k)
  d <- crossprod(P, y)
  Amat <- cbind(rep(1, k), diag(k))
  bvec <- c(1, rep(0, k))
  sol <- tryCatch(
    quadprog::solve.QP(D, d, Amat, bvec, meq = 1)$solution,
    error = function(e) rep(1 / k, k)
  )
  sol[!is.finite(sol) | sol < 0] <- 0
  if (sum(sol) <= 0) rep(1 / k, k) else as.numeric(sol / sum(sol))
}

# --- 5. 分位数回归森林（90% 预测区间） --------------------------------
.lt2_fit_qrf <- function(tr, feature_set = "ratio", seed = 1L,
                         num.trees = LT2_QRF_TREES) {
  f <- .lt2_formula("randomForest", feature_set)
  ranger::ranger(
    f, data = tr, num.trees = as.integer(num.trees), mtry = 2L,
    min.node.size = 2L, quantreg = TRUE, seed = seed,
    num.threads = 1L, importance = "none"
  )
}

.lt2_predict_qrf <- function(fit, nd, probs = c(0.05, 0.95)) {
  p <- stats::predict(fit, data = nd, type = "quantiles", quantiles = probs)$predictions
  if (is.null(dim(p))) p <- matrix(p, nrow = nrow(nd), byrow = TRUE)
  p
}

# --- 6. 外层折：内层 CV、集成、选择、外层预测、QRF ---------------------
# 返回 inner_rmse（供特征消融/v1 重评复用）和 O（n_test × n_candidates）。
.lt2_outer_fold <- function(job) {
  tr <- job$tr
  te <- job$te
  grid <- job$grid
  inner_folds <- job$inner_folds
  seed <- job$seed
  n <- nrow(tr)
  m <- nrow(grid)

  inf <- .lt_make_folds(tr$y, inner_folds, seed + 111L)
  P <- matrix(NA_real_, n, m, dimnames = list(NULL, grid$key))
  for (ci in seq_len(m)) {
    for (j in seq_len(inner_folds)) {
      idx_tr <- which(inf != j)
      idx_te <- which(inf == j)
      fit <- tryCatch(.lt2_fit(grid[ci, , drop = FALSE], tr[idx_tr, , drop = FALSE],
                               seed + ci * 13L + j * 7L),
                      error = function(e) NULL)
      if (is.null(fit)) next
      P[idx_te, ci] <- tryCatch(
        .lt2_predict(grid[ci, , drop = FALSE], fit, tr[idx_te, , drop = FALSE]),
        error = function(e) rep(NA_real_, length(idx_te))
      )
    }
  }
  inner_rmse <- sqrt(colMeans((tr$y - P)^2))
  inner_rmse[!is.finite(inner_rmse)] <- Inf
  ord <- order(inner_rmse)
  best_i <- ord[1]
  if (!is.finite(inner_rmse[best_i])) stop("外层折内所有候选均拟合失败")
  top3 <- ord[seq_len(min(3L, sum(is.finite(inner_rmse))))]

  # 每个算法族内层最优成员
  fam_levels <- unique(as.character(grid$family))
  fam_i <- vapply(fam_levels, function(fa) {
    idx <- which(grid$family == fa & is.finite(inner_rmse))
    if (!length(idx)) NA_integer_ else idx[which.min(inner_rmse[idx])]
  }, integer(1))
  fam_i <- fam_i[!is.na(fam_i)]
  if (!length(fam_i)) fam_i <- best_i

  # top3 等权平均：内层 OOF
  ens3_rmse <- if (length(top3) >= 2L) {
    sqrt(mean((tr$y - rowMeans(P[, top3, drop = FALSE]))^2))
  } else inner_rmse[best_i]

  # 家族 stack：内层用 leave-one-inner-fold-out 权重评估
  stack_rmse <- NA_real_
  w_fam <- NULL
  if (length(fam_i) >= 2L && all(is.finite(P[, fam_i]))) {
    lofo <- rep(NA_real_, n)
    for (j in seq_len(inner_folds)) {
      wj <- .lt2_stack_weights(P[inf != j, fam_i, drop = FALSE], tr$y[inf != j])
      lofo[inf == j] <- as.numeric(P[inf == j, fam_i, drop = FALSE] %*% wj)
    }
    stack_rmse <- sqrt(mean((tr$y - lofo)^2))
    w_fam <- .lt2_stack_weights(P[, fam_i, drop = FALSE], tr$y)
  } else {
    fam_i <- best_i
    w_fam <- 1
    stack_rmse <- inner_rmse[best_i]
  }
  if (!is.finite(stack_rmse)) stack_rmse <- inner_rmse[best_i]

  # 主 v2 策略：若 stack 内层 RMSE 不差于最优单模型 tolerance 内，则选 stack
  sel_type <- if (stack_rmse <= inner_rmse[best_i] * (1 + LT2_ENS_TOL)) {
    "ens_stack_family"
  } else "single"
  ens_gain <- 1 - min(ens3_rmse, stack_rmse) / inner_rmse[best_i]

  # 外层：全部候选在 outer-train 上重训，预测 outer-test
  O <- matrix(NA_real_, nrow(te), m, dimnames = list(NULL, grid$key))
  for (ci in seq_len(m)) {
    fit <- tryCatch(.lt2_fit(grid[ci, , drop = FALSE], tr, seed + 50000L + ci * 11L),
                    error = function(e) NULL)
    if (!is.null(fit)) {
      O[, ci] <- tryCatch(
        .lt2_predict(grid[ci, , drop = FALSE], fit, te),
        error = function(e) rep(NA_real_, nrow(te))
      )
    }
  }
  outer_single <- O[, best_i]
  outer_avg3 <- if (length(top3) >= 2L) rowMeans(O[, top3, drop = FALSE]) else outer_single
  outer_stack <- if (length(fam_i) >= 2L && !is.null(w_fam) && length(w_fam) == length(fam_i)) {
    as.numeric(O[, fam_i, drop = FALSE] %*% w_fam)
  } else outer_single
  outer_sel <- if (identical(sel_type, "ens_stack_family")) outer_stack else outer_single

  # QRF（独立于选中的点模型，与 v1 同口径用 ratio 特征集）
  qrf <- tryCatch({
    fq <- .lt2_fit_qrf(tr, job$qrf_fs, seed + 77777L, num.trees = job$qrf_trees)
    .lt2_predict_qrf(fq, te)
  }, error = function(e) NULL)
  q05 <- if (is.null(qrf)) rep(NA_real_, nrow(te)) else qrf[, 1]
  q95 <- if (is.null(qrf)) rep(NA_real_, nrow(te)) else qrf[, 2]

  list(
    target = job$target, analysis = job$analysis, rep = job$rep, fold = job$fold,
    n_train = n, n_test = nrow(te), n_extreme_train = sum(tr$extreme),
    inner_rmse = inner_rmse, best_i = best_i, top3 = top3, fam_i = fam_i,
    ens3_rmse = ens3_rmse, stack_rmse = stack_rmse, ens_gain = ens_gain,
    sel_type = sel_type, w_fam = w_fam,
    P = P, tr_y = tr$y, inf = inf,
    O = O, outer_single = outer_single, outer_avg3 = outer_avg3,
    outer_stack = outer_stack, outer_sel = outer_sel,
    q05 = q05, q95 = q95,
    row_id = te$.row_id, y = te$y, extreme = te$extreme
  )
}

# --- 7. 并行执行（PSOCK；Windows 无 fork） -----------------------------
.lt2_par_lapply <- function(jobs, fun, n_cores = NULL, verbose = TRUE) {
  if (!length(jobs)) return(list())
  if (is.null(n_cores)) {
    n_cores <- max(1L, min(8L, parallel::detectCores(logical = TRUE) - 1L))
  }
  n_cores <- max(1L, min(as.integer(n_cores), length(jobs)))
  if (n_cores <= 1L) return(lapply(jobs, fun))

  root <- CFG$root
  cl <- tryCatch(parallel::makePSOCKcluster(n_cores), error = function(e) NULL)
  if (is.null(cl)) {
    warning("无法创建 PSOCK 集群，改用串行执行：", conditionMessage(e))
    return(lapply(jobs, fun))
  }
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  ok <- tryCatch({
    parallel::clusterExport(cl, c("root"), envir = environment())
    parallel::clusterEvalQ(cl, {
      .libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))
      setwd(root)
      source("R/13_laptime_v2.R", encoding = "UTF-8")
      NULL
    })
    TRUE
  }, error = function(e) {
    warning("worker 初始化失败，改用串行执行：", conditionMessage(e))
    FALSE
  })
  if (!ok) return(lapply(jobs, fun))

  res <- tryCatch(parallel::parLapply(cl, jobs, fun), error = function(e) {
    warning("并行执行失败，改用串行执行：", conditionMessage(e))
    NULL
  })
  if (is.null(res)) return(lapply(jobs, fun))
  res
}

# --- 8. 任务构造 ------------------------------------------------------
LT2_V1_KEYS <- c("RF_mtry2|ratio", "GAM_k4|base", "LM|ratio", "RF_mtry2|interact")

# v1 原始候选严格为 RF(mtry2, ratio) / GAM(k4, base) / LM(ratio)；
# 这里只列这三个（interact 不是 v1 的，不纳入 v1 复评）
LT2_V1_KEYS <- c("RF_mtry2|ratio", "GAM_k4|base", "LM|ratio")

.lt2_nested_jobs <- function(df, target, target_idx, seed = CFG$laptime$seed,
                             outer_folds = LT2_OUTER_FOLDS,
                             outer_repeats = LT2_OUTER_REPEATS,
                             inner_folds = LT2_INNER_FOLDS,
                             grid = LT2_GRID, analysis = "main_backfill_all",
                             qrf_fs = "ratio") {
  jobs <- list()
  for (r in seq_len(outer_repeats)) {
    folds <- .lt_make_folds(df$y, outer_folds,
                            seed + target_idx * 100000L + (r - 1L) * 17L)
    for (k in seq_len(outer_folds)) {
      jobs[[length(jobs) + 1L]] <- list(
        job_type = "nested",
        analysis = analysis, target = target, target_idx = target_idx,
        rep = r, fold = k,
        tr = df[folds != k, , drop = FALSE],
        te = df[folds == k, , drop = FALSE],
        inner_folds = inner_folds, grid = grid,
        seed = seed + target_idx * 100000L + (r - 1L) * 10000L + k * 100L,
        qrf_fs = qrf_fs, qrf_trees = LT2_QRF_TREES
      )
    }
  }
  jobs
}

# 共同评估集：外层折只在完全观测行上分；两个训练臂分别用回填/不回填。
# Nürburgring 两个训练臂均剔除 3×IQR 极端行（G55），以隔离回填效应。
.lt2_common_eval_jobs <- function(df, target, target_idx, seed = CFG$laptime$seed,
                                  outer_folds = LT2_OUTER_FOLDS,
                                  outer_repeats = LT2_OUTER_REPEATS,
                                  inner_folds = LT2_INNER_FOLDS,
                                  grid = LT2_GRID, qrf_fs = "ratio") {
  dobs <- df[df$n_backfilled == 0, , drop = FALSE]
  jobs <- list()
  for (r in seq_len(outer_repeats)) {
    folds <- .lt_make_folds(dobs$y, outer_folds,
                            seed + target_idx * 100000L + (r - 1L) * 17L)
    for (k in seq_len(outer_folds)) {
      test_ids <- dobs$.row_id[folds == k]
      te <- dobs[folds == k, , drop = FALSE]
      tr_full <- df[!df$extreme & !(df$.row_id %in% test_ids), , drop = FALSE]
      tr_obs <- dobs[!(dobs$.row_id %in% test_ids), , drop = FALSE]
      arms <- list(backfill = tr_full, complete = tr_obs)
      for (arm in names(arms)) {
        jobs[[length(jobs) + 1L]] <- list(
          job_type = "nested",
          analysis = paste0("common_eval_", arm, "_train"),
          target = target, target_idx = target_idx,
          rep = r, fold = k,
          tr = arms[[arm]], te = te,
          inner_folds = inner_folds, grid = grid,
          seed = seed + target_idx * 100000L + 60000L +
            (r - 1L) * 20000L + k * 200L + ifelse(arm == "backfill", 0L, 100L),
          qrf_fs = qrf_fs, qrf_trees = LT2_QRF_TREES
        )
      }
    }
  }
  jobs
}

# --- 9. 全数据 CV（非嵌套对照） ---------------------------------------
.lt2_fullcv_jobs <- function(df, target, target_idx, seed = CFG$laptime$seed,
                             outer_folds = LT2_OUTER_FOLDS,
                             outer_repeats = LT2_OUTER_REPEATS,
                             grid = LT2_GRID, qrf_fs = "ratio") {
  jobs <- list()
  for (r in seq_len(outer_repeats)) {
    folds <- .lt_make_folds(df$y, outer_folds,
                            seed + target_idx * 100000L + (r - 1L) * 17L)
    for (k in seq_len(outer_folds)) {
      jobs[[length(jobs) + 1L]] <- list(
        job_type = "fullcv",
        target = target, target_idx = target_idx, rep = r, fold = k,
        tr = df[folds != k, , drop = FALSE], te = df[folds == k, , drop = FALSE],
        grid = grid,
        seed = seed + target_idx * 100000L + 80000L +
          (r - 1L) * 10000L + k * 100L,
        qrf_fs = qrf_fs, qrf_trees = LT2_QRF_TREES
      )
    }
  }
  jobs
}

.lt2_fullcv_fold <- function(job) {
  tr <- job$tr; te <- job$te; grid <- job$grid
  m <- nrow(grid)
  O <- matrix(NA_real_, nrow(te), m, dimnames = list(NULL, grid$key))
  for (ci in seq_len(m)) {
    fit <- tryCatch(.lt2_fit(grid[ci, , drop = FALSE], tr, job$seed + ci * 11L),
                    error = function(e) NULL)
    if (!is.null(fit)) {
      O[, ci] <- tryCatch(
        .lt2_predict(grid[ci, , drop = FALSE], fit, te),
        error = function(e) rep(NA_real_, nrow(te))
      )
    }
  }
  qrf <- tryCatch({
    fq <- .lt2_fit_qrf(tr, job$qrf_fs, job$seed + 77777L,
                       num.trees = job$qrf_trees)
    .lt2_predict_qrf(fq, te)
  }, error = function(e) NULL)
  list(
    target = job$target, rep = job$rep, fold = job$fold,
    O = O, q05 = if (is.null(qrf)) rep(NA_real_, nrow(te)) else qrf[, 1],
    q95 = if (is.null(qrf)) rep(NA_real_, nrow(te)) else qrf[, 2],
    row_id = te$.row_id, y = te$y, extreme = te$extreme
  )
}

# --- 10. 折级指标与汇总 ------------------------------------------------
.lt2_fold_metrics <- function(y, pred, q05 = NULL, q95 = NULL) {
  mm <- .lt_metrics(y, pred)
  cov <- if (!is.null(q05)) mean(y >= q05 & y <= q95, na.rm = TRUE) else NA_real_
  wid <- if (!is.null(q05)) mean(q95 - q05, na.rm = TRUE) else NA_real_
  c(rmse = unname(mm["rmse"]), mae = unname(mm["mae"]), r2 = unname(mm["r2"]),
    spearman = unname(mm["spearman"]), mape_pct = unname(mm["mape_pct"]),
    coverage_90 = cov, mean_width_90 = wid)
}

# 对 preds 表（每重复覆盖全部样本）按重复汇总：mean / sd
.lt2_summarise_oof <- function(preds, pred_col, filter = NULL) {
  d <- preds
  if (!is.null(filter)) d <- d[filter, , drop = FALSE]
  d <- d[is.finite(d$y) & is.finite(d[[pred_col]]), , drop = FALSE]
  reps <- sort(unique(d$rep))
  per <- lapply(reps, function(r) {
    dd <- d[d$rep == r, , drop = FALSE]
    mm <- .lt_metrics(dd$y, dd[[pred_col]])
    cov <- if (all(c("q05", "q95") %in% names(dd))) {
      mean(dd$y >= dd$q05 & dd$y <= dd$q95, na.rm = TRUE)
    } else NA_real_
    wid <- if (all(c("q05", "q95") %in% names(dd))) mean(dd$q95 - dd$q05, na.rm = TRUE) else NA_real_
    c(rmse = unname(mm["rmse"]), mae = unname(mm["mae"]), r2 = unname(mm["r2"]),
      spearman = unname(mm["spearman"]), mape_pct = unname(mm["mape_pct"]),
      coverage_90 = cov, mean_width_90 = wid)
  })
  per <- do.call(rbind, per)
  list(mean = colMeans(per, na.rm = TRUE),
       sd = apply(per, 2, stats::sd, na.rm = TRUE),
       per = per, n_repeats = length(reps))
}

# 收集一次嵌套运行的折级/预测级结果
.lt2_collect_nested <- function(results, grid = LT2_GRID) {
  preds <- list(); folds <- list(); fs_folds <- list(); j <- 0L
  v1_idx <- which(grid$key %in% LT2_V1_KEYS)
  for (r in results) {
    j <- j + 1L
    key <- grid$key
    best_key <- key[r$best_i]
    sel_key <- if (identical(r$sel_type, "ens_stack_family")) {
      paste0("stack[", paste(key[r$fam_i], collapse = "+"), "]")
    } else best_key
    v1_best <- v1_idx[which.min(r$inner_rmse[v1_idx])]
    preds[[j]] <- data.frame(
      target = r$target, analysis = r$analysis, rep = r$rep, fold = r$fold,
      .row_id = r$row_id, y = r$y, extreme = r$extreme,
      pred_single = r$outer_single, pred_avg3 = r$outer_avg3,
      pred_stack = r$outer_stack, pred_sel = r$outer_sel,
      pred_primary = r$outer_stack,
      pred_v1 = r$O[, v1_best],
      q05 = r$q05, q95 = r$q95,
      sel_type = r$sel_type, best_key = best_key,
      sel_key = sel_key, v1_key = key[v1_best],
      stringsAsFactors = FALSE
    )
    fm <- function(pred) .lt2_fold_metrics(r$y, pred, r$q05, r$q95)
    m_single <- fm(r$outer_single); m_avg3 <- fm(r$outer_avg3)
    m_stack <- fm(r$outer_stack); m_sel <- fm(r$outer_sel); m_v1 <- fm(r$O[, v1_best])
    folds[[j]] <- data.frame(
      target = r$target, analysis = r$analysis, rep = r$rep, fold = r$fold,
      n_train = r$n_train, n_test = r$n_test, n_extreme_test = sum(r$extreme),
      best_key = best_key, sel_key = sel_key, sel_type = r$sel_type,
      v1_key = key[v1_best],
      inner_best_rmse = unname(r$inner_rmse[r$best_i]),
      inner_ens3_rmse = unname(r$ens3_rmse),
      inner_stack_rmse = unname(r$stack_rmse),
      ens_gain = unname(r$ens_gain),
      w_fam = paste(sprintf("%s=%.3f", key[r$fam_i], r$w_fam), collapse = "; "),
      rmse_single = unname(m_single["rmse"]), rmse_avg3 = unname(m_avg3["rmse"]),
      rmse_stack = unname(m_stack["rmse"]), rmse_sel = unname(m_sel["rmse"]),
      rmse_v1 = unname(m_v1["rmse"]),
      mae_sel = unname(m_sel["mae"]), r2_sel = unname(m_sel["r2"]),
      spearman_sel = unname(m_sel["spearman"]),
      coverage_90 = unname(m_sel["coverage_90"]),
      mean_width_90 = unname(m_sel["mean_width_90"]),
      stringsAsFactors = FALSE
    )
    # 特征集消融：固定特征集，内层只选算法/超参
    for (fs in names(LT2_FEATURE_SETS)) {
      idx <- which(grid$feature_set == fs & is.finite(r$inner_rmse))
      bi <- idx[which.min(r$inner_rmse[idx])]
      p <- r$O[, bi]
      preds[[j]][[paste0("pred_fs_", fs)]] <- p
      m <- fm(p)
      fs_folds[[length(fs_folds) + 1L]] <- data.frame(
        target = r$target, analysis = r$analysis, rep = r$rep, fold = r$fold,
        feature_set = fs, best_key = key[bi], inner_rmse = unname(r$inner_rmse[bi]),
        rmse = unname(m["rmse"]), mae = unname(m["mae"]), r2 = unname(m["r2"]),
        spearman = unname(m["spearman"]), stringsAsFactors = FALSE
      )
    }
  }
  list(
    preds = do.call(rbind, preds),
    folds = do.call(rbind, folds),
    fs_folds = do.call(rbind, fs_folds),
    v1_idx = v1_idx
  )
}

# --- 11. 全数据 CV（非嵌套）汇总：选成员、stack 权重、OOF 指标 ---------
.lt2_fullcv_summarise <- function(df, target, target_idx, results,
                                  seed = CFG$laptime$seed,
                                  outer_folds = LT2_OUTER_FOLDS,
                                  outer_repeats = LT2_OUTER_REPEATS) {
  n <- nrow(df); y <- df$y
  reps <- sort(unique(vapply(results, function(z) z$rep, integer(1))))
  Olist <- list(); q05 <- list(); q95 <- list(); fold_of <- list()
  for (r in reps) {
    rs <- results[vapply(results, function(z) z$rep == r, logical(1))]
    O <- matrix(NA_real_, n, nrow(LT2_GRID), dimnames = list(NULL, LT2_GRID$key))
    q5 <- rep(NA_real_, n); q9 <- rep(NA_real_, n); fo <- rep(NA_integer_, n)
    for (z in rs) {
      O[z$row_id, ] <- z$O
      q5[z$row_id] <- z$q05; q9[z$row_id] <- z$q95
      fo[z$row_id] <- z$fold
    }
    Olist[[as.character(r)]] <- O
    q05[[as.character(r)]] <- q5; q95[[as.character(r)]] <- q9
    fold_of[[as.character(r)]] <- fo
  }
  cand_rmse <- vapply(seq_len(nrow(LT2_GRID)), function(ci) {
    mean(vapply(reps, function(r) sqrt(mean((y - Olist[[as.character(r)]][, ci])^2)), numeric(1)))
  }, numeric(1))
  names(cand_rmse) <- LT2_GRID$key
  ord <- order(cand_rmse)
  best_i <- ord[1]
  top3 <- ord[seq_len(min(3L, length(ord)))]
  fam_levels <- unique(as.character(LT2_GRID$family))
  fam_i <- vapply(fam_levels, function(fa) {
    idx <- which(LT2_GRID$family == fa)
    idx[which.min(cand_rmse[idx])]
  }, integer(1))
  names(fam_i) <- fam_levels

  dfp <- data.frame(
    target = target, rep = rep(reps, each = n),
    .row_id = rep(seq_len(n), times = length(reps)),
    y = rep(y, times = length(reps)),
    extreme = rep(df$extreme, times = length(reps)),
    pred_single = unlist(lapply(reps, function(r) Olist[[as.character(r)]][, best_i])),
    pred_avg3 = unlist(lapply(reps, function(r) rowMeans(Olist[[as.character(r)]][, top3, drop = FALSE]))),
    pred_stack = NA_real_,
    stringsAsFactors = FALSE
  )
  # 全数据 CV 的 stack OOF：每一折的权重只用其它折的 OOF 拟合（LOFO）
  for (r in reps) {
    O <- Olist[[as.character(r)]]; fo <- fold_of[[as.character(r)]]
    sr <- rep(NA_real_, n)
    for (k in sort(unique(fo))) {
      test <- which(fo == k); train <- which(fo != k)
      w <- .lt2_stack_weights(O[train, fam_i, drop = FALSE], y[train])
      sr[test] <- as.numeric(O[test, fam_i, drop = FALSE] %*% w)
    }
    dfp$pred_stack[dfp$rep == r] <- sr
  }
  dfp$q05 <- unlist(lapply(reps, function(r) q05[[as.character(r)]]))
  dfp$q95 <- unlist(lapply(reps, function(r) q95[[as.character(r)]]))

  # 最终权重：各重复 OOF 预测按观测取平均后，NNLS 拟合
  Pbar <- matrix(0, n, length(fam_i))
  for (r in reps) Pbar <- Pbar + Olist[[as.character(r)]][, fam_i, drop = FALSE]
  Pbar <- Pbar / length(reps)
  wfinal <- .lt2_stack_weights(Pbar, y)

  list(dfp = dfp, Olist = Olist, cand_rmse = cand_rmse,
       best_i = best_i, top3 = top3, fam_i = fam_i, wfinal = wfinal,
       reps = reps, n_repeats = length(reps))
}

# --- 12. 最终模型（stack）与预测辅助 --------------------------------
.lt2_build_final_model <- function(df, target, target_idx, full, seed = CFG$laptime$seed) {
  label <- unname(LT2_LABELS[target])
  prefix <- unname(LT2_PREFIX[target])
  fam_i <- full$fam_i
  w <- full$wfinal
  members <- LT2_GRID[fam_i, , drop = FALSE]
  members$weight <- as.numeric(w)
  members$key <- LT2_GRID$key[fam_i]
  fits <- lapply(seq_along(fam_i), function(j) {
    .lt2_fit(LT2_GRID[fam_i[j], , drop = FALSE], df,
             seed + target_idx * 100000L + 70000L + j * 17L)
  })
  qrf_fit <- .lt2_fit_qrf(df, LT2_QRF_FS, seed + target_idx * 100000L + 90001L,
                          num.trees = LT2_QRF_TREES_FINAL)

  used <- unique(unlist(lapply(fam_i, function(i) LT2_FEATURE_SETS[[LT2_GRID$feature_set[i]]])))
  extra <- intersect("hp_x_weight", used)
  range_features <- unique(c(LT2_CONTINUOUS, extra))
  rng <- do.call(rbind, lapply(range_features, function(f) {
    obs_ok <- switch(f,
      hp = !df$fill_hp,
      torque = !df$fill_torque,
      maxsp = !df$fill_maxsp,
      spup = !df$fill_spup,
      weight = !df$fill_weight,
      ratio = !df$fill_hp & !df$fill_weight,
      hp_x_weight = !df$fill_hp & !df$fill_weight,
      rep(TRUE, nrow(df))
    )
    if (is.null(obs_ok) || !any(obs_ok, na.rm = TRUE)) obs_ok <- rep(TRUE, nrow(df))
    data.frame(feature = f,
               min = min(df[[f]], na.rm = TRUE), max = max(df[[f]], na.rm = TRUE),
               min_obs = min(df[[f]][obs_ok], na.rm = TRUE),
               max_obs = max(df[[f]][obs_ok], na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  drv_levels <- levels(droplevels(factor(as.character(df$drivetrain))))
  drv_obs_df <- df[!is.na(df$fill_drivetrain) & !df$fill_drivetrain, , drop = FALSE]
  drv_levels_obs <- if (nrow(drv_obs_df)) levels(droplevels(factor(as.character(drv_obs_df$drivetrain)))) else drv_levels

  Xc <- as.matrix(df[, LT2_CONTINUOUS])
  X <- scale(Xc)
  center <- attr(X, "scaled:center"); sdev <- attr(X, "scaled:scale")
  D <- as.matrix(stats::dist(X)); diag(D) <- Inf
  nn_train <- apply(D, 1, min)
  novelty_ref <- list(center = center, scale = sdev, X = Xc,
                      nn_q95 = as.numeric(stats::quantile(nn_train, 0.95)),
                      nn_max = max(nn_train))

  label_long <- paste0("stack[", paste(sprintf("%s=%.3f", members$key, w), collapse = "; "), "]")
  list(
    target = target, label = label, prefix = prefix,
    strategy = "ens_stack_family", algorithm = "ens_stack_family",
    members = members, fits = fits, weights = as.numeric(w),
    member_keys = members$key, label_long = label_long,
    qrf_fit = qrf_fit, qrf_feature_set = LT2_QRF_FS,
    train = df, n_train = nrow(df),
    target_mean = mean(df$y), target_sd = stats::sd(df$y),
    ranges = rng, range_features = range_features,
    drivetrain_levels = drv_levels, drivetrain_levels_obs = drv_levels_obs,
    novelty_ref = novelty_ref,
    interval_level = LT2_INTERVAL_LEVEL,
    interval_method = "ranger quantile regression forest, 5th-95th percentile (nominal 90% PI), ratio feature set",
    cv = list(outer_folds = LT2_OUTER_FOLDS, inner_folds = LT2_INNER_FOLDS,
              outer_repeats = LT2_OUTER_REPEATS, seed = seed,
              selection = "best per algorithm family by full-data CV RMSE; NNLS weights from OOF predictions"),
    note = "v2 stack: best member per algorithm family (randomForest/ranger/gbm/GAM/LM) by CV RMSE, NNLS weights."
  )
}

.lt2_predict_with_fits <- function(members, fits, nd) {
  n <- nrow(nd); m <- length(fits)
  P <- matrix(NA_real_, n, m)
  for (j in seq_len(m)) P[, j] <- .lt2_predict(members[j, , drop = FALSE], fits[[j]], nd)
  P
}

.lt2_predict_model <- function(model, nd) {
  P <- .lt2_predict_with_fits(model$members, model$fits, nd)
  as.numeric(P %*% model$weights)
}

.lt2_fit_members <- function(model, tr, seed) {
  lapply(seq_len(nrow(model$members)), function(j) {
    .lt2_fit(model$members[j, , drop = FALSE], tr, seed + j * 13L)
  })
}

# --- 13. Held-out permutation importance -----------------------------
.lt2_permute_raw <- function(d, feature, seed) {
  set.seed(seed)
  d2 <- d
  if (identical(feature, "drivetrain")) {
    d2$drivetrain <- sample(as.character(d$drivetrain))
    d2$drv_RWD <- as.numeric(d2$drivetrain == "RWD")
    d2$drv_FWD <- as.numeric(d2$drivetrain == "FWD")
  } else {
    d2[[feature]] <- sample(d[[feature]])
    d2$ratio <- d2$hp / d2$weight
    d2$log_hp <- log(d2$hp); d2$log_torque <- log(d2$torque)
    d2$log_maxsp <- log(d2$maxsp); d2$log_spup <- log(d2$spup)
    d2$log_weight <- log(d2$weight)
    d2$hp_x_weight <- d2$hp * d2$weight / 1e5
  }
  d2
}

.lt2_permute_col <- function(d, feature, seed) {
  set.seed(seed)
  d2 <- d
  if (identical(feature, "drivetrain")) {
    d2$drivetrain <- sample(as.character(d$drivetrain))
    d2$drv_RWD <- as.numeric(d2$drivetrain == "RWD")
    d2$drv_FWD <- as.numeric(d2$drivetrain == "FWD")
  } else {
    d2[[feature]] <- sample(d[[feature]])
  }
  d2
}

.lt2_importance <- function(model, df, target, target_idx,
                            seed = CFG$laptime$seed,
                            outer_folds = LT2_OUTER_FOLDS,
                            repeats = LT2_OUTER_REPEATS,
                            n_perm = LT2_N_PERM) {
  pos <- which(model$weights > 1e-8)
  used <- unique(unlist(lapply(pos, function(j) {
    LT2_FEATURE_SETS[[model$members$feature_set[j]]]
  })))
  feats_raw <- LT2_RAW_ALL
  feats_model <- unique(c(setdiff(used, c("drv_RWD", "drv_FWD")),
                          if (any(c("drv_RWD", "drv_FWD") %in% used)) "drivetrain"))

  acc_raw <- matrix(NA_real_, nrow = repeats * outer_folds, ncol = length(feats_raw),
                    dimnames = list(NULL, feats_raw))
  acc_mod <- matrix(NA_real_, nrow = repeats * outer_folds, ncol = length(feats_model),
                    dimnames = list(NULL, feats_model))
  ii <- 0L
  for (r in seq_len(repeats)) {
    folds <- .lt_make_folds(df$y, outer_folds,
                            seed + target_idx * 100000L + (r - 1L) * 17L)
    for (k in seq_len(outer_folds)) {
      ii <- ii + 1L
      tr <- df[folds != k, , drop = FALSE]
      te <- df[folds == k, , drop = FALSE]
      fits <- .lt2_fit_members(model, tr, seed + 400000L + r * 10000L + k * 100L)
      base_pred <- .lt2_predict_with_fits(model$members, fits, te) %*% model$weights
      base_rmse <- sqrt(mean((te$y - base_pred)^2))
      # raw-feature permutation：置换原始特征并重建所有派生列
      for (fi in seq_along(feats_raw)) {
        f <- feats_raw[fi]
        inc <- numeric(n_perm)
        for (p in seq_len(n_perm)) {
          te2 <- .lt2_permute_raw(te, f, seed + 500000L + r * 100000L + k * 1000L +
                                    fi * 100L + p)
          pr <- .lt2_predict_with_fits(model$members, fits, te2) %*% model$weights
          inc[p] <- sqrt(mean((te$y - pr)^2)) - base_rmse
        }
        acc_raw[ii, fi] <- mean(inc)
      }
      # model-column permutation（与 v1 的 ratio 口径一致：直接置换列）
      for (fi in seq_along(feats_model)) {
        f <- feats_model[fi]
        inc <- numeric(n_perm)
        for (p in seq_len(n_perm)) {
          te2 <- .lt2_permute_col(te, f, seed + 600000L + r * 100000L + k * 1000L +
                                    fi * 100L + p)
          pr <- .lt2_predict_with_fits(model$members, fits, te2) %*% model$weights
          inc[p] <- sqrt(mean((te$y - pr)^2)) - base_rmse
        }
        acc_mod[ii, fi] <- mean(inc)
      }
    }
  }
  mk <- function(acc, type) {
    d <- data.frame(feature = colnames(acc),
                    importance_rmse_increase = as.numeric(colMeans(acc, na.rm = TRUE)),
                    stringsAsFactors = FALSE)
    d <- d[order(-d$importance_rmse_increase), , drop = FALSE]
    d$importance_rank <- seq_len(nrow(d))
    d$importance_type <- type
    d
  }
  out <- rbind(mk(acc_raw, "raw_feature"), mk(acc_mod, "model_column"))
  out$target <- target
  out$target_label <- unname(LT2_LABELS[target])
  out$model <- model$label_long
  out$n_perm <- as.integer(n_perm)
  out$n_folds <- as.integer(outer_folds)
  out$n_repeats <- as.integer(repeats)
  out$importance_method <- paste0(
    "held-out permutation importance: mean increase in out-of-fold RMSE (s) when the feature is ",
    "permuted on outer test folds; 5 folds x 3 repeats x 3 permutations; final stack weights fixed. ",
    "raw_feature permutes the raw column and rebuilds derived columns; model_column permutes the ",
    "model column directly (v1-compatible for ratio)."
  )
  out[, c("target", "target_label", "model", "importance_type", "feature",
          "importance_rmse_increase", "importance_rank", "n_perm", "n_folds",
          "n_repeats", "importance_method")]
}

# --- 14. 对 38 辆自有车预测：点估计 + 90% PI + 三个风险标记 -----------
.lt2_prepare_cars <- function(cars) {
  d <- as.data.frame(cars)
  if (!("Model" %in% names(d))) stop("cars 缺少 Model 列")
  if (!("drivetrain" %in% names(d))) {
    if (!("form" %in% names(d))) stop("cars 需要 form（all/fr/mr/ff）或 drivetrain 列")
    d$drivetrain <- unname(LT2_DRIVETRAIN_MAP[as.character(d$form)])
  }
  if (anyNA(d$drivetrain)) stop("存在无法映射到 AWD/RWD/FWD 的 form/drivetrain 值")
  need <- c("hp", "torque", "maxsp", "spup", "weight")
  if (any(!(need %in% names(d)))) stop("cars 缺少特征列：", paste(setdiff(need, names(d)), collapse = ", "))
  if (anyNA(d[, need])) stop("cars 的 hp/torque/maxsp/spup/weight 存在缺失值，无法预测")
  .lt2_prep(d)
}

.lt2_predict_v2 <- function(models, cars) {
  if (!is.list(models)) stop("models 必须是 list")
  cd <- .lt2_prepare_cars(cars)
  out <- data.frame(Model = as.character(cars$Model), stringsAsFactors = FALSE)
  flag_cols <- list(); alg_cols <- list(); sel_cols <- list()
  for (target in intersect(LT2_TARGETS, names(models))) {
    m <- models[[target]]
    pfx <- unname(LT2_PREFIX[target])
    pred <- .lt2_predict_model(m, cd)
    pq <- .lt2_predict_qrf(m$qrf_fit, cd)
    lo <- pmin(pq[, 1], pred); hi <- pmax(pq[, 2], pred)

    out[[paste0("lap_", pfx, "_pred")]] <- round(pred, 2)
    out[[paste0("lap_", pfx, "_lower")]] <- round(lo, 2)
    out[[paste0("lap_", pfx, "_upper")]] <- round(hi, 2)

    # 严格 range 外推：最终训练集（含回填）min/max
    ex <- list()
    for (f in m$range_features) {
      r <- m$ranges[m$ranges$feature == f, , drop = FALSE]
      ex[[f]] <- cd[[f]] < r$min[1] | cd[[f]] > r$max[1]
    }
    ex$drivetrain <- !(as.character(cd$drivetrain) %in% m$drivetrain_levels)
    exdf <- as.data.frame(ex)
    ex_any <- rowSums(exdf) > 0L
    ex_feats <- apply(exdf, 1, function(z) paste(names(exdf)[z], collapse = ";"))
    flag_cols[[paste0("extrapolation_", pfx)]] <- ex_any
    flag_cols[[paste0("extrapolation_features_", pfx)]] <- ex_feats

    # 更保守的外推：未回填实测范围
    ex_obs <- list()
    for (f in m$range_features) {
      r <- m$ranges[m$ranges$feature == f, , drop = FALSE]
      lo0 <- r$min_obs[1]; hi0 <- r$max_obs[1]
      if (is.na(lo0) || is.na(hi0)) { lo0 <- r$min[1]; hi0 <- r$max[1] }
      ex_obs[[f]] <- cd[[f]] < lo0 | cd[[f]] > hi0
    }
    ex_obs$drivetrain <- !(as.character(cd$drivetrain) %in% m$drivetrain_levels_obs)
    exdf_obs <- as.data.frame(ex_obs)
    ex_obs_any <- rowSums(exdf_obs) > 0L
    ex_obs_feats <- apply(exdf_obs, 1, function(z) paste(names(exdf_obs)[z], collapse = ";"))
    flag_cols[[paste0("extrapolation_observed_", pfx)]] <- ex_obs_any
    flag_cols[[paste0("extrapolation_observed_features_", pfx)]] <- ex_obs_feats

    # 特征空间新颖度：标准化（six v1 continuous）最近邻距离；训练 LOO 95 分位为阈值
    ref <- m$novelty_ref
    Xr <- sweep(sweep(ref$X, 2, ref$center, "-"), 2, ref$scale, "/")
    Xn <- as.matrix(cd[, LT2_CONTINUOUS])
    Xn <- sweep(sweep(Xn, 2, ref$center, "-"), 2, ref$scale, "/")
    D <- as.matrix(stats::dist(rbind(Xr, Xn)))
    nr <- nrow(Xr)
    nn <- apply(D[(nr + 1L):(nr + nrow(Xn)), 1:nr, drop = FALSE], 1, min)
    flag_cols[[paste0("novelty_flag_", pfx)]] <- nn > ref$nn_q95
    flag_cols[[paste0("novelty_score_", pfx)]] <- round(nn, 3)

    alg_cols[[paste0("algorithm_", pfx)]] <- m$algorithm
    sel_cols[[paste0("selected_model_", pfx)]] <- m$label_long
  }

  out <- cbind(out, as.data.frame(flag_cols, stringsAsFactors = FALSE))
  # 汇总列
  ex_cols <- grep("^extrapolation_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  out$extrapolation_flag <- if (length(ex_cols)) Reduce(`|`, lapply(ex_cols, function(cl) out[[cl]])) else FALSE
  feat_cols <- grep("^extrapolation_features_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  overall <- rep("", nrow(out))
  for (cl in feat_cols) {
    pfx <- sub("^extrapolation_features_", "", cl)
    v <- out[[cl]]
    overall <- ifelse(nzchar(v), ifelse(nzchar(overall), paste0(overall, " | ", pfx, ": ", v), paste0(pfx, ": ", v)), overall)
  }
  out$extrapolation_features <- overall

  obs_cols <- grep("^extrapolation_observed_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  out$extrapolation_observed_flag <- if (length(obs_cols)) Reduce(`|`, lapply(obs_cols, function(cl) out[[cl]])) else FALSE
  obs_feat_cols <- grep("^extrapolation_observed_features_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  obs_overall <- rep("", nrow(out))
  for (cl in obs_feat_cols) {
    pfx <- sub("^extrapolation_observed_features_", "", cl)
    v <- out[[cl]]
    obs_overall <- ifelse(nzchar(v), ifelse(nzchar(obs_overall), paste0(obs_overall, " | ", pfx, ": ", v), paste0(pfx, ": ", v)), obs_overall)
  }
  out$extrapolation_observed_features <- obs_overall

  nv_cols <- grep("^novelty_flag_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  out$novelty_flag <- if (length(nv_cols)) Reduce(`|`, lapply(nv_cols, function(cl) out[[cl]])) else FALSE

  out$reliability_flag <- out$extrapolation_flag | out$extrapolation_observed_flag | out$novelty_flag
  reasons <- rep("", nrow(out))
  add_reason <- function(base, cond, text) {
    cond[is.na(cond)] <- FALSE
    ifelse(cond, ifelse(nzchar(base), paste0(base, "; ", text), text), base)
  }
  reasons <- add_reason(reasons, out$extrapolation_flag, paste0("train_range: ", out$extrapolation_features))
  reasons <- add_reason(reasons, out$extrapolation_observed_flag, paste0("observed_range: ", out$extrapolation_observed_features))
  nv_txt <- vapply(seq_len(nrow(out)), function(i) {
    tg <- c("nurburgring", "topgear", "lightning")[
      c(out$novelty_flag_nurburgring[i], out$novelty_flag_topgear[i], out$novelty_flag_lightning[i])
    ]
    paste(tg, collapse = ";")
  }, character(1))
  reasons <- add_reason(reasons, out$novelty_flag, paste0("high_novelty: ", nv_txt))
  out$reliability_reasons <- reasons

  front <- c("Model",
             "lap_nurburgring_pred", "lap_nurburgring_lower", "lap_nurburgring_upper",
             "lap_topgear_pred", "lap_topgear_lower", "lap_topgear_upper",
             "lap_lightning_pred", "lap_lightning_lower", "lap_lightning_upper")
  flags <- c("extrapolation_flag",
             "extrapolation_nurburgring", "extrapolation_topgear", "extrapolation_lightning",
             "extrapolation_features",
             "extrapolation_features_nurburgring", "extrapolation_features_topgear", "extrapolation_features_lightning",
             "extrapolation_observed_flag",
             "extrapolation_observed_nurburgring", "extrapolation_observed_topgear", "extrapolation_observed_lightning",
             "extrapolation_observed_features",
             "novelty_flag",
             "novelty_flag_nurburgring", "novelty_flag_topgear", "novelty_flag_lightning",
             "novelty_score_nurburgring", "novelty_score_topgear", "novelty_score_lightning",
             "reliability_flag", "reliability_reasons")
  out <- cbind(out, as.data.frame(alg_cols, stringsAsFactors = FALSE),
               as.data.frame(sel_cols, stringsAsFactors = FALSE))
  out$interval_level <- LT2_INTERVAL_LEVEL
  out <- out[, c(front, flags, grep("^algorithm_", names(out), value = TRUE),
                 "interval_level", grep("^selected_model_", names(out), value = TRUE))]
  out
}

# --- 15. 指标行 / 配对 bootstrap -------------------------------------
.lt2_metric_row <- function(target, label, version, validation, backfill, extremes,
                            n, n_repeats, outer_folds = NA_integer_, inner_folds = NA_integer_,
                            rmse, rmse_sd, mae, mae_sd, r2, r2_sd,
                            spearman, spearman_sd,
                            mape_pct = NA_real_, mape_pct_sd = NA_real_,
                            coverage_90 = NA_real_, coverage_90_sd = NA_real_,
                            mean_width_90 = NA_real_, mean_width_90_sd = NA_real_,
                            algorithm, selected_config, source, notes) {
  data.frame(
    target = target, target_label = label, version = version, validation = validation,
    backfill = backfill, extremes = extremes,
    n = as.integer(n), n_repeats = as.integer(n_repeats),
    outer_folds = as.integer(outer_folds), inner_folds = as.integer(inner_folds),
    rmse = as.numeric(rmse), rmse_sd = as.numeric(rmse_sd),
    mae = as.numeric(mae), mae_sd = as.numeric(mae_sd),
    r2 = as.numeric(r2), r2_sd = as.numeric(r2_sd),
    spearman = as.numeric(spearman), spearman_sd = as.numeric(spearman_sd),
    mape_pct = as.numeric(mape_pct), mape_pct_sd = as.numeric(mape_pct_sd),
    coverage_90 = as.numeric(coverage_90), coverage_90_sd = as.numeric(coverage_90_sd),
    mean_width_90 = as.numeric(mean_width_90), mean_width_90_sd = as.numeric(mean_width_90_sd),
    algorithm = algorithm, selected_config = selected_config,
    source = source, notes = notes, stringsAsFactors = FALSE
  )
}

.lt2_row_from_summ <- function(summ, target, label, version, validation, backfill, extremes,
                               n, n_repeats, outer_folds, inner_folds,
                               algorithm, selected_config, source, notes) {
  .lt2_metric_row(
    target = target, label = label, version = version, validation = validation,
    backfill = backfill, extremes = extremes,
    n = n, n_repeats = n_repeats, outer_folds = outer_folds, inner_folds = inner_folds,
    rmse = summ$mean["rmse"], rmse_sd = summ$sd["rmse"],
    mae = summ$mean["mae"], mae_sd = summ$sd["mae"],
    r2 = summ$mean["r2"], r2_sd = summ$sd["r2"],
    spearman = summ$mean["spearman"], spearman_sd = summ$sd["spearman"],
    mape_pct = summ$mean["mape_pct"], mape_pct_sd = summ$sd["mape_pct"],
    coverage_90 = summ$mean["coverage_90"], coverage_90_sd = summ$sd["coverage_90"],
    mean_width_90 = summ$mean["mean_width_90"], mean_width_90_sd = summ$sd["mean_width_90"],
    algorithm = algorithm, selected_config = selected_config,
    source = source, notes = notes
  )
}

.lt2_paired_bootstrap <- function(preds, col_a, col_b, filter = NULL,
                                  B = 2000L, seed = 1L) {
  d <- preds
  if (!is.null(filter)) d <- d[filter, , drop = FALSE]
  d <- d[is.finite(d$y) & is.finite(d[[col_a]]) & is.finite(d[[col_b]]), , drop = FALSE]
  if (!nrow(d)) return(c(delta = NA_real_, ci_low = NA_real_, ci_high = NA_real_,
                         p_two_sided = NA_real_, n = 0L))
  tmp <- data.frame(.row_id = d$.row_id,
                    sq_a = (d$y - d[[col_a]])^2,
                    sq_b = (d$y - d[[col_b]])^2)
  ag <- stats::aggregate(cbind(sq_a, sq_b) ~ .row_id, data = tmp, FUN = mean)
  n <- nrow(ag)
  set.seed(seed)
  bs <- replicate(B, {
    idx <- sample.int(n, n, replace = TRUE)
    sqrt(mean(ag$sq_a[idx])) - sqrt(mean(ag$sq_b[idx]))
  })
  obs <- sqrt(mean(ag$sq_a)) - sqrt(mean(ag$sq_b))
  ci <- stats::quantile(bs, c(0.025, 0.975), names = FALSE)
  p <- min(1, 2 * min(mean(bs <= 0), mean(bs >= 0)))
  c(delta = obs, ci_low = ci[1], ci_high = ci[2], p_two_sided = p, n = n)
}

# --- 16. 图形 ---------------------------------------------------------
.lt2_plot_comparison <- function(wide, out_file, g55 = NULL) {
  series_key <- c("v1_nonnested", "v1_nested", "v2_nested", "v2_nonnested")
  series_lab <- c("v1 reported", "v1 re-check", "v2 nested", "v2 non-nested")
  pal <- c("v1 reported" = "#2E86AB", "v1 re-check" = "#7FB3D5",
           "v2 nested" = "#C73E1D", "v2 non-nested" = "#F18F01")
  mk <- function(suffix) {
    do.call(rbind, lapply(seq_along(series_key), function(i) {
      k <- series_key[i]
      data.frame(target_label = wide$target_label, series = series_lab[i],
                 value = wide[[paste0(k, "_", suffix)]],
                 sd = wide[[paste0(k, "_", suffix, "_sd")]],
                 stringsAsFactors = FALSE)
    }))
  }
  d_rmse <- mk("rmse"); d_r2 <- mk("r2"); d_cov <- mk("coverage_90")
  d_rmse$series <- factor(d_rmse$series, levels = series_lab)
  d_r2$series <- factor(d_r2$series, levels = series_lab)
  d_cov$series <- factor(d_cov$series, levels = series_lab)
  tlev <- unname(LT2_LABELS[LT2_TARGETS])
  d_rmse$target_label <- factor(d_rmse$target_label, levels = tlev)
  d_r2$target_label <- factor(d_r2$target_label, levels = tlev)
  d_cov$target_label <- factor(d_cov$target_label, levels = tlev)

  pA <- ggplot2::ggplot(d_rmse, ggplot2::aes(x = series, y = value, colour = series)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = value - sd, ymax = value + sd),
                           width = 0.16, linewidth = 0.4) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::facet_wrap(~ target_label, scales = "free_y", nrow = 1) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::labs(title = "A. Out-of-fold RMSE (s, lower is better)",
                  x = NULL, y = "RMSE (s)") +
    ggplot2::theme(legend.position = "none",
                   axis.text.x = ggplot2::element_text(angle = 22, hjust = 1, size = 8))

  pB <- ggplot2::ggplot(d_r2, ggplot2::aes(x = series, y = value, colour = series)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = value - sd, ymax = value + sd),
                           width = 0.16, linewidth = 0.4) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::facet_wrap(~ target_label, scales = "free_y", nrow = 1) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::labs(title = "B. Out-of-fold R² (higher is better)", x = NULL, y = "R²") +
    ggplot2::theme(legend.position = "none",
                   axis.text.x = ggplot2::element_text(angle = 22, hjust = 1, size = 8))

  pC <- ggplot2::ggplot(d_cov, ggplot2::aes(x = target_label, y = value, colour = series,
                                            group = series)) +
    ggplot2::geom_hline(yintercept = 0.90, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = value - sd, ymax = value + sd),
                           width = 0.12, linewidth = 0.4,
                           position = ggplot2::position_dodge(width = 0.35)) +
    ggplot2::geom_point(size = 2.4, position = ggplot2::position_dodge(width = 0.35)) +
    ggplot2::scale_colour_manual(values = pal) +
    ggplot2::coord_cartesian(ylim = c(0.82, 0.95)) +
    ggplot2::labs(title = "C. Empirical coverage of nominal 90% prediction interval",
                  subtitle = "Dashed line = nominal 0.90; bars = ±1 SD across outer repeats",
                  x = NULL, y = "Coverage", colour = NULL) +
    ggplot2::theme(legend.position = "bottom",
                   legend.text = ggplot2::element_text(size = 8),
                   axis.text.x = ggplot2::element_text(size = 9))

  wide_n <- wide[wide$target == LT2_TARGETS[1], , drop = FALSE]
  sc <- data.frame(
    scenario = factor(c("All rows\n(n=129)", "Excl. G55 retrain\n(n=128)",
                        "Main model eval.\nexcl. G55 (n=128)"),
                      levels = c("All rows\n(n=129)", "Excl. G55 retrain\n(n=128)",
                                 "Main model eval.\nexcl. G55 (n=128)")),
    v1 = c(wide_n$v1_nested_rmse, wide_n$v1_nested_excl_rmse, wide_n$v1_nested_eval_excl_rmse),
    v2 = c(wide_n$v2_nested_rmse, wide_n$v2_nested_excl_rmse, wide_n$v2_eval_excl_rmse),
    stringsAsFactors = FALSE
  )
  sc_long <- rbind(
    data.frame(scenario = sc$scenario, version = "v1 nested", rmse = sc$v1),
    data.frame(scenario = sc$scenario, version = "v2 stack nested", rmse = sc$v2)
  )
  pD <- ggplot2::ggplot(sc_long, ggplot2::aes(x = scenario, y = rmse, fill = version)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.72), width = 0.64, alpha = 0.92) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", rmse)),
                       position = ggplot2::position_dodge(width = 0.72),
                       vjust = -0.35, size = 3) +
    ggplot2::scale_fill_manual(values = c("v1 nested" = "#2E86AB", "v2 stack nested" = "#C73E1D")) +
    ggplot2::labs(title = "D. Nürburgring: sensitivity to the G55 extreme slow outlier",
                  subtitle = if (is.null(g55)) {
                    "G55 is a 3xIQR extreme slow outlier (685.5 s)"
                  } else {
                    sprintf("G55 actual %.1f s; v2 stack mean OOF prediction %.1f s (error %+.1f s)",
                            g55$actual, g55$v2_pred, g55$error)
                  },
                  x = NULL, y = "RMSE (s)", fill = NULL) +
    ggplot2::theme(legend.position = "bottom",
                   axis.text.x = ggplot2::element_text(size = 8))

  p <- patchwork::wrap_plots(pA, pB, pC, pD, ncol = 2) +
    patchwork::plot_annotation(
      title = "Lap-time model v1 vs v2: honest nested-CV comparison",
      subtitle = paste0("v1 reported = non-nested 5-fold x 5-repeat CV (optimistic); ",
                        "v1 re-check / v2 nested = outer 5-fold x 3-repeat nested CV; ",
                        "v2 non-nested = full-data 5-fold x 3-repeat CV (selection and evaluation share folds)."),
      caption = paste0("Features: hp, torque, maxsp, spup, weight, ratio, drivetrain; ",
                       "year excluded. Extreme rows: only Nürburgring has a 3xIQR outlier (G55 AMG, 685.5 s). ",
                       "v2 stack = NNLS-weighted best-per-family ensemble (randomForest / ranger / gbm / GAM / LM).")
    ) &
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.subtitle = ggplot2::element_text(size = 8.5, colour = "grey35"),
                   plot.caption = ggplot2::element_text(size = 7.5, colour = "grey40"))
  ggplot2::ggsave(out_file, p, width = 12.5, height = 9.5, dpi = 300, bg = "white")
  invisible(out_file)
}

.lt2_plot_predictions <- function(pred, out_file) {
  risk_vec <- pred$reliability_flag
  pd <- do.call(rbind, lapply(LT2_TARGETS, function(t) {
    pfx <- unname(LT2_PREFIX[t])
    data.frame(Model = pred$Model, target = unname(LT2_LABELS[t]),
               pred = pred[[paste0("lap_", pfx, "_pred")]],
               lower = pred[[paste0("lap_", pfx, "_lower")]],
               upper = pred[[paste0("lap_", pfx, "_upper")]],
               risk = risk_vec, stringsAsFactors = FALSE)
  }))
  ord <- stats::aggregate(pred ~ Model, data = pd, FUN = function(z) mean(rank(z)))
  ord <- ord$Model[order(ord$pred)]
  pd$Model <- factor(pd$Model, levels = rev(ord))
  pd$target <- factor(pd$target, levels = unname(LT2_LABELS[LT2_TARGETS]))
  pd$risk <- factor(pd$risk, levels = c(FALSE, TRUE), labels = c("Typical", "High risk"))
  p <- ggplot2::ggplot(pd, ggplot2::aes(x = pred, y = Model, colour = risk)) +
    ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, y = Model, yend = Model),
                          linewidth = 0.55, alpha = 0.75) +
    ggplot2::geom_point(size = 1.7) +
    ggplot2::facet_wrap(~ target, nrow = 1, scales = "free_x") +
    ggplot2::scale_colour_manual(values = c(Typical = "#2E86AB", `High risk` = "#C73E1D")) +
    ggplot2::labs(
      title = "v2 stack: predicted lap times for the 38 cars (point estimate + 90% prediction interval)",
      subtitle = "Bars: ranger quantile-forest 5th-95th percentile (ratio feature set). Red = reliability_flag (outside observed range or high feature-space novelty).",
      x = "Lap time (s)", y = NULL, colour = NULL) +
    ggplot2::theme(legend.position = "bottom",
                   axis.text.y = ggplot2::element_text(size = 7.5),
                   panel.spacing = ggplot2::unit(1.2, "lines"))
  ggplot2::ggsave(out_file, p, width = 12.5, height = 10.5, dpi = 300, bg = "white")
  invisible(out_file)
}

# --- 17. 主流程 -------------------------------------------------------
.lt2_dispatch <- function(job) {
  if (identical(job$job_type, "fullcv")) .lt2_fullcv_fold(job) else .lt2_outer_fold(job)
}

.lt2_freq_str <- function(x) {
  tab <- sort(table(x), decreasing = TRUE)
  paste(sprintf("%s (%d/%d)", names(tab), as.integer(tab), sum(tab)), collapse = "; ")
}

.lt2_round_df <- function(d, digits = 4) {
  if (!is.data.frame(d)) return(d)
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], function(x) {
    if (!length(x) || all(is.na(x))) return(x)
    if (all(x == round(x), na.rm = TRUE)) return(x)
    round(x, digits)
  })
  d
}

#' 运行赛道圈速预测 v2：嵌套 CV + 特征工程 + 集成 + 极端值/回填敏感性 + 38 辆预测
#'
#' @param cars load_our_cars() 返回的 38 行 tibble
#' @param targets 三个圈速目标
#' @param outer_folds 外层折数（评估）
#' @param inner_folds 内层折数（选算法/超参/特征集与堆叠权重）
#' @param seed 随机种子
#' @param verbose 是否打印进度
#' @param outer_repeats 外层重复次数（默认 3）
#' @param n_cores 并行 PSOCK worker 数；NULL = min(8, detectCores()-1)
#' @param n_perm 每个折每个特征置换次数
#' @return list(data, models, metrics_v1, metrics_v2, nested_cv, importance,
#'              predictions, comparison, comparison_wide, ablation, bootstrap,
#'              summary)
run_laptime_v2 <- function(cars = NULL,
                           targets = CFG$laptime$targets,
                           outer_folds = 5L,
                           inner_folds = 3L,
                           seed = CFG$laptime$seed,
                           verbose = TRUE,
                           outer_repeats = LT2_OUTER_REPEATS,
                           n_cores = NULL,
                           n_perm = LT2_N_PERM) {
  t_start <- Sys.time()
  targets <- as.character(targets)
  if (!length(targets) || !all(targets %in% LT2_TARGETS)) {
    stop("targets 必须是：", paste(LT2_TARGETS, collapse = ", "))
  }
  outer_folds <- as.integer(outer_folds)
  inner_folds <- as.integer(inner_folds)
  outer_repeats <- as.integer(outer_repeats)

  if (is.null(cars)) cars <- load_our_cars(verbose = verbose)
  dat <- load_laptime_data(verbose = verbose)
  train <- dat$train
  dfs <- list()
  for (tt in targets) dfs[[tt]] <- .lt2_prep_target(train, tt)

  # ---- 17.1 构造全部任务：main / excl / complete / common-eval / fullcv ----
  jobs <- list()
  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    df <- dfs[[tt]]
    jobs <- c(jobs, .lt2_nested_jobs(df, tt, ti, seed, outer_folds, outer_repeats,
                                     inner_folds, LT2_GRID, "main_backfill_all", LT2_QRF_FS))
    if (any(df$extreme)) {
      jobs <- c(jobs, .lt2_nested_jobs(df[!df$extreme, , drop = FALSE], tt, ti, seed,
                                       outer_folds, outer_repeats, inner_folds, LT2_GRID,
                                       "main_backfill_excl_extreme", LT2_QRF_FS))
    }
    jobs <- c(jobs, .lt2_nested_jobs(df[df$n_backfilled == 0, , drop = FALSE], tt, ti, seed,
                                     outer_folds, outer_repeats, inner_folds, LT2_GRID,
                                     "complete_cases", LT2_QRF_FS))
    jobs <- c(jobs, .lt2_common_eval_jobs(df, tt, ti, seed, outer_folds, outer_repeats,
                                          inner_folds, LT2_GRID, LT2_QRF_FS))
    jobs <- c(jobs, .lt2_fullcv_jobs(df, tt, ti, seed, outer_folds, outer_repeats,
                                     LT2_GRID, LT2_QRF_FS))
  }
  if (verbose) {
    .log("v2: 任务数=", length(jobs), "（main/excl/complete/common-eval/fullcv），并行执行中…")
  }
  res <- .lt2_par_lapply(jobs, .lt2_dispatch, n_cores = n_cores, verbose = verbose)
  if (verbose) {
    .log("v2: 计算完成，用时 ", round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1), " s；开始汇总")
  }

  jt <- vapply(jobs, function(j) as.character(j$job_type), character(1))
  an <- vapply(jobs, function(j) if (is.null(j$analysis)) NA_character_ else as.character(j$analysis), character(1))
  an[is.na(an)] <- "fullcv"   # 避免逻辑下标里的 NA 把 fullcv 结果也选进来
  tg <- vapply(jobs, function(j) as.character(j$target), character(1))

  cols <- list(); fulls <- list(); models <- list()
  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    df <- dfs[[tt]]
    cols[[tt]] <- list(
      main = .lt2_collect_nested(res[an == "main_backfill_all" & tg == tt]),
      excl = if (any(df$extreme)) {
        .lt2_collect_nested(res[an == "main_backfill_excl_extreme" & tg == tt])
      } else NULL,
      cc = .lt2_collect_nested(res[an == "complete_cases" & tg == tt]),
      common_back = .lt2_collect_nested(res[an == "common_eval_backfill_train" & tg == tt]),
      common_comp = .lt2_collect_nested(res[an == "common_eval_complete_train" & tg == tt])
    )
    fc_res <- res[jt == "fullcv" & tg == tt]
    fulls[[tt]] <- .lt2_fullcv_summarise(df, tt, ti, fc_res, seed, outer_folds, outer_repeats)
    models[[tt]] <- .lt2_build_final_model(df, tt, ti, fulls[[tt]], seed)
  }

  # ---- 17.2 nested_cv 折级明细 ----
  fold_list <- unlist(lapply(cols, function(z) {
    x <- list(z$main$folds, z$excl$folds, z$cc$folds,
              z$common_back$folds, z$common_comp$folds)
    x[!vapply(x, is.null, logical(1))]
  }), recursive = FALSE)
  nested_cv <- if (length(fold_list)) do.call(rbind, fold_list) else data.frame()
  nested_cv <- nested_cv[order(match(nested_cv$target, LT2_TARGETS),
                               match(nested_cv$analysis, c("main_backfill_all",
                                                           "main_backfill_excl_extreme",
                                                           "complete_cases",
                                                           "common_eval_backfill_train",
                                                           "common_eval_complete_train")),
                               nested_cv$rep, nested_cv$fold), , drop = FALSE]
  rownames(nested_cv) <- NULL

  # ---- 17.3 指标表（长表） ----
  rows <- list()
  add_row <- function(x) rows[[length(rows) + 1L]] <<- x
  v1_file <- file.path(CFG$paths$tables, "laptime_model_metrics.csv")
  v1_metrics <- if (file.exists(v1_file)) {
    readr::read_csv(v1_file, show_col_types = FALSE, progress = FALSE)
  } else NULL

  # (a) v1 原始报告值（非嵌套）
  if (!is.null(v1_metrics)) {
    v1b <- v1_metrics[v1_metrics$is_best == TRUE & v1_metrics$target %in% targets, , drop = FALSE]
    for (i in seq_len(nrow(v1b))) {
      r <- v1b[i, ]
      add_row(.lt2_metric_row(
        target = r$target, label = r$target_label, version = "v1",
        validation = "nonnested", backfill = "backfilled", extremes = "all",
        n = r$n_train, n_repeats = r$cv_repeats, outer_folds = r$cv_folds,
        inner_folds = NA_integer_,
        rmse = r$rmse, rmse_sd = r$rmse_sd, mae = r$mae, mae_sd = r$mae_sd,
        r2 = r$r2, r2_sd = r$r2_sd, spearman = r$spearman, spearman_sd = r$spearman_sd,
        mape_pct = r$mape_pct, mape_pct_sd = r$mape_sd,
        coverage_90 = r$interval_coverage_90,
        coverage_90_sd = r$interval_coverage_90_sd,
        mean_width_90 = r$interval_mean_width_90,
        mean_width_90_sd = r$interval_mean_width_90_sd,
        algorithm = r$algorithm, selected_config = r$algorithm,
        source = "output/tables/laptime_model_metrics.csv (v1 best row)",
        notes = paste0("v1 reported: non-nested 5-fold x 5-repeat CV; algorithm selection and ",
                       "evaluation share the same CV (optimistic).")
      ))
      if (isTRUE(as.integer(r$n_extreme_outliers) > 0L)) {
        add_row(.lt2_metric_row(
          target = r$target, label = r$target_label, version = "v1",
          validation = "nonnested", backfill = "backfilled", extremes = "excl_extreme",
          n = r$n_train_excl_extreme, n_repeats = r$cv_repeats,
          outer_folds = r$cv_folds, inner_folds = NA_integer_,
          rmse = r$rmse_excl_extreme, rmse_sd = NA_real_,
          mae = r$mae_excl_extreme, mae_sd = NA_real_,
          r2 = r$r2_excl_extreme, r2_sd = NA_real_,
          spearman = NA_real_, spearman_sd = NA_real_,
          coverage_90 = NA_real_, coverage_90_sd = NA_real_,
          mean_width_90 = NA_real_, mean_width_90_sd = NA_real_,
          algorithm = r$algorithm, selected_config = r$algorithm,
          source = "output/tables/laptime_model_metrics.csv (v1 excl-extreme columns)",
          notes = paste0("v1 reported: retrained after excluding the 3xIQR extreme (G55); ",
                         "v1 reported RMSE/MAE/R2 only (no coverage or SD).")
        ))
      }
    }
  }

  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    label <- unname(LT2_LABELS[tt])
    df <- dfs[[tt]]; n <- nrow(df)
    mc <- cols[[tt]]$main
    has_ex <- any(df$extreme)
    n_ex <- sum(!df$extreme)

    # (b) v1 流程在嵌套 CV 下重评
    v1a <- .lt2_summarise_oof(mc$preds, "pred_v1")
    add_row(.lt2_row_from_summ(
      v1a, tt, label, "v1", "nested", "backfilled", "all", n, outer_repeats,
      outer_folds, inner_folds,
      "v1 candidates (inner-selected)",
      paste0("inner-selected among RF_mtry2|ratio, GAM_k4|base, LM|ratio; freq: ",
             .lt2_freq_str(mc$folds$v1_key)),
      "R/13_laptime_v2.R (v1 procedure re-evaluated)",
      paste0("v1 procedure re-evaluated under nested CV: inner 3-fold selects algorithm; ",
             "outer 5-fold x 3-repeat evaluation. QRF interval same as v2 (independent of point model).")
    ))
    if (has_ex) {
      ec <- cols[[tt]]$excl
      v1x <- .lt2_summarise_oof(ec$preds, "pred_v1")
      add_row(.lt2_row_from_summ(
        v1x, tt, label, "v1", "nested", "backfilled", "excl_extreme", n_ex,
        outer_repeats, outer_folds, inner_folds,
        "v1 candidates (inner-selected)",
        paste0("inner-selected among RF_mtry2|ratio, GAM_k4|base, LM|ratio; freq: ",
               .lt2_freq_str(ec$folds$v1_key)),
        "R/13_laptime_v2.R (v1 procedure re-evaluated, excl. G55)",
        "v1 procedure retrained under nested CV after excluding the G55 3xIQR extreme (n=128)."
      ))
      v1e <- .lt2_summarise_oof(mc$preds, "pred_v1", filter = !mc$preds$extreme)
      add_row(.lt2_row_from_summ(
        v1e, tt, label, "v1", "nested", "backfilled", "eval_excl_extreme", n_ex,
        outer_repeats, outer_folds, inner_folds,
        "v1 candidates (inner-selected)",
        paste0("inner-selected among RF_mtry2|ratio, GAM_k4|base, LM|ratio; freq: ",
               .lt2_freq_str(mc$folds$v1_key)),
        "R/13_laptime_v2.R (v1 procedure, main model evaluated excl. G55)",
        paste0("v1 nested main model (trained WITH G55) evaluated on the 128 non-extreme rows; ",
               "shows how the extreme point distorts evaluation.")
      ))
    }

    # (c) v2 主模型（stack）：backfilled all / excl retrain / eval excl
    s_all <- .lt2_summarise_oof(mc$preds, "pred_primary")
    add_row(.lt2_row_from_summ(
      s_all, tt, label, "v2", "nested", "backfilled", "all", n, outer_repeats,
      outer_folds, inner_folds, "ens_stack_family",
      "best-per-family stack; inner CV picks member/hyperparams/feature set per outer fold; NNLS weights from inner OOF",
      "R/13_laptime_v2.R (nested CV)",
      paste0("v2 primary: stack of best-per-algorithm-family members (RF/ranger/gbm/GAM/LM); ",
             "inner 3-fold selects member & feature set and fits NNLS weights; outer 5-fold x 3 repeats. ",
             "QRF interval uses v1 ratio feature set.")
    ))
    if (has_ex) {
      ec <- cols[[tt]]$excl
      s_x <- .lt2_summarise_oof(ec$preds, "pred_primary")
      add_row(.lt2_row_from_summ(
        s_x, tt, label, "v2", "nested", "backfilled", "excl_extreme", n_ex,
        outer_repeats, outer_folds, inner_folds, "ens_stack_family",
        "best-per-family stack; inner CV per outer fold",
        "R/13_laptime_v2.R (nested CV, excl. G55 retrain)",
        "v2 stack retrained under nested CV after excluding the G55 3xIQR extreme (n=128)."
      ))
      s_e <- .lt2_summarise_oof(mc$preds, "pred_primary", filter = !mc$preds$extreme)
      add_row(.lt2_row_from_summ(
        s_e, tt, label, "v2", "nested", "backfilled", "eval_excl_extreme", n_ex,
        outer_repeats, outer_folds, inner_folds, "ens_stack_family",
        "best-per-family stack; inner CV per outer fold",
        "R/13_laptime_v2.R (nested CV, main model evaluated excl. G55)",
        paste0("v2 nested main model (trained WITH G55) evaluated on the 128 non-extreme rows; ",
               "this is the G55-distortion view of the main model.")
      ))
    }

    # (d) v2 非嵌套全数据 CV
    full <- fulls[[tt]]
    s_nn <- .lt2_summarise_oof(full$dfp, "pred_stack")
    add_row(.lt2_row_from_summ(
      s_nn, tt, label, "v2", "nonnested", "backfilled", "all", n, outer_repeats,
      outer_folds, NA_integer_, "ens_stack_family (full-data CV)",
      paste0("final stack members: ",
             paste(sprintf("%s=%.3f", LT2_GRID$key[full$fam_i], full$wfinal), collapse = "; ")),
      "R/13_laptime_v2.R (full-data CV, non-nested)",
      paste0("v2 non-nested: same full-data 5-fold x 3-repeat CV used for member/weight selection ",
             "and evaluation (optimistic); quantifies the optimism gap vs nested CV.")
    ))

    # (e) 完全观测案例（不用回填）
    cc <- cols[[tt]]$cc
    s_cc <- .lt2_summarise_oof(cc$preds, "pred_primary")
    n_cc <- nrow(df[df$n_backfilled == 0, , drop = FALSE])
    add_row(.lt2_row_from_summ(
      s_cc, tt, label, "v2", "nested", "complete_cases", "all", n_cc, outer_repeats,
      outer_folds, inner_folds, "ens_stack_family",
      "best-per-family stack; inner CV per outer fold (complete cases only)",
      "R/13_laptime_v2.R (nested CV, complete cases only)",
      paste0("Only fully observed rows (n_backfilled==0) used for training and evaluation. ",
             if (tt == LT2_TARGETS[1]) "Nurburgring's G55 has 5 backfilled features, so it is not in this sample."
             else "No extreme target outlier in this target.")
    ))

    # (f) 共同评估集：回填 vs 不回填（同测试行）
    for (arm in c("backfill", "complete")) {
      z <- if (arm == "backfill") cols[[tt]]$common_back else cols[[tt]]$common_comp
      s_arm <- .lt2_summarise_oof(z$preds, "pred_primary")
      add_row(.lt2_row_from_summ(
        s_arm, tt, label, "v2", "nested",
        if (arm == "backfill") "common_eval_backfill_train" else "common_eval_complete_train",
        "all", n_cc, outer_repeats, outer_folds, inner_folds, "ens_stack_family",
        if (arm == "backfill") "stack trained on all backfilled rows (minus test)" else "stack trained on fully observed rows only",
        paste0("R/13_laptime_v2.R (common-evaluation-set nested CV, ", arm, " arm)"),
        paste0("Common evaluation set: outer folds defined on fully observed rows only; test rows are ",
               "identical for both arms; training uses ",
               if (arm == "backfill") "all backfilled rows (including backfilled siblings)" else "only fully observed rows",
               ". Nurburgring: both arms exclude G55 from training.")
      ))
    }
  }

  metrics_long <- do.call(rbind, rows)
  rownames(metrics_long) <- NULL
  metrics_long <- metrics_long[order(match(metrics_long$target, LT2_TARGETS),
                                     metrics_long$version,
                                     metrics_long$validation,
                                     match(metrics_long$backfill, c("backfilled", "complete_cases",
                                                                     "common_eval_backfill_train",
                                                                     "common_eval_complete_train")),
                                     match(metrics_long$extremes, c("all", "excl_extreme", "eval_excl_extreme"))), , drop = FALSE]
  rownames(metrics_long) <- NULL

  metrics_v1 <- if (!is.null(v1_metrics)) v1_metrics[v1_metrics$target %in% targets, , drop = FALSE] else data.frame()
  metrics_v2 <- metrics_long[metrics_long$version == "v2", , drop = FALSE]
  rownames(metrics_v2) <- NULL
  comparison <- metrics_long

  # ---- 17.4 宽表 comparison_wide ----
  keyrow <- function(tt, version, validation, backfill, extremes) {
    z <- metrics_long[metrics_long$target == tt & metrics_long$version == version &
                        metrics_long$validation == validation &
                        metrics_long$backfill == backfill &
                        metrics_long$extremes == extremes, , drop = FALSE]
    if (!nrow(z)) return(NULL)
    z[1, , drop = FALSE]
  }
  vv <- function(z, col) if (is.null(z)) NA_real_ else as.numeric(z[[col]][1])

  wide_rows <- lapply(targets, function(tt) {
    label <- unname(LT2_LABELS[tt])
    v1nn <- keyrow(tt, "v1", "nonnested", "backfilled", "all")
    v1n <- keyrow(tt, "v1", "nested", "backfilled", "all")
    v2n <- keyrow(tt, "v2", "nested", "backfilled", "all")
    v2nn <- keyrow(tt, "v2", "nonnested", "backfilled", "all")
    v1nn_x <- keyrow(tt, "v1", "nonnested", "backfilled", "excl_extreme"); if (is.null(v1nn_x)) v1nn_x <- v1nn
    v1n_x <- keyrow(tt, "v1", "nested", "backfilled", "excl_extreme"); if (is.null(v1n_x)) v1n_x <- v1n
    v2n_x <- keyrow(tt, "v2", "nested", "backfilled", "excl_extreme"); if (is.null(v2n_x)) v2n_x <- v2n
    v1n_ex <- keyrow(tt, "v1", "nested", "backfilled", "eval_excl_extreme"); if (is.null(v1n_ex)) v1n_ex <- v1n
    v2n_ex <- keyrow(tt, "v2", "nested", "backfilled", "eval_excl_extreme"); if (is.null(v2n_ex)) v2n_ex <- v2n
    v2cc <- keyrow(tt, "v2", "nested", "complete_cases", "all")
    v2cb <- keyrow(tt, "v2", "nested", "common_eval_backfill_train", "all")
    v2cco <- keyrow(tt, "v2", "nested", "common_eval_complete_train", "all")
    out <- data.frame(
      target = tt, target_label = label,
      n = vv(v2n, "n"), n_excl = vv(v2n_x, "n"), n_complete = vv(v2cc, "n"),
      stringsAsFactors = FALSE
    )
    for (k in c("v1_nonnested", "v1_nested", "v2_nested", "v2_nonnested")) {
      z <- switch(k,
        v1_nonnested = v1nn, v1_nested = v1n,
        v2_nested = v2n, v2_nonnested = v2nn)
      out[[paste0(k, "_rmse")]] <- vv(z, "rmse")
      out[[paste0(k, "_rmse_sd")]] <- vv(z, "rmse_sd")
      out[[paste0(k, "_mae")]] <- vv(z, "mae")
      out[[paste0(k, "_mae_sd")]] <- vv(z, "mae_sd")
      out[[paste0(k, "_r2")]] <- vv(z, "r2")
      out[[paste0(k, "_r2_sd")]] <- vv(z, "r2_sd")
      out[[paste0(k, "_spearman")]] <- vv(z, "spearman")
      out[[paste0(k, "_spearman_sd")]] <- vv(z, "spearman_sd")
      out[[paste0(k, "_coverage_90")]] <- vv(z, "coverage_90")
      out[[paste0(k, "_coverage_90_sd")]] <- vv(z, "coverage_90_sd")
      out[[paste0(k, "_mean_width_90")]] <- vv(z, "mean_width_90")
    }
    out$v1_nonnested_excl_rmse <- vv(v1nn_x, "rmse")
    out$v1_nonnested_excl_r2 <- vv(v1nn_x, "r2")
    out$v1_nested_excl_rmse <- vv(v1n_x, "rmse")
    out$v1_nested_excl_r2 <- vv(v1n_x, "r2")
    out$v1_nested_excl_spearman <- vv(v1n_x, "spearman")
    out$v1_nested_excl_coverage_90 <- vv(v1n_x, "coverage_90")
    out$v2_nested_excl_rmse <- vv(v2n_x, "rmse")
    out$v2_nested_excl_r2 <- vv(v2n_x, "r2")
    out$v2_nested_excl_spearman <- vv(v2n_x, "spearman")
    out$v2_nested_excl_coverage_90 <- vv(v2n_x, "coverage_90")
    out$v1_nested_eval_excl_rmse <- vv(v1n_ex, "rmse")
    out$v1_nested_eval_excl_r2 <- vv(v1n_ex, "r2")
    out$v2_eval_excl_rmse <- vv(v2n_ex, "rmse")
    out$v2_eval_excl_r2 <- vv(v2n_ex, "r2")
    out$v2_complete_rmse <- vv(v2cc, "rmse")
    out$v2_complete_r2 <- vv(v2cc, "r2")
    out$v2_complete_spearman <- vv(v2cc, "spearman")
    out$v2_complete_coverage_90 <- vv(v2cc, "coverage_90")
    out$v2_common_backfill_rmse <- vv(v2cb, "rmse")
    out$v2_common_backfill_r2 <- vv(v2cb, "r2")
    out$v2_common_complete_rmse <- vv(v2cco, "rmse")
    out$v2_common_complete_r2 <- vv(v2cco, "r2")
    out$delta_v2_vs_v1_nonnested_rmse <- out$v2_nested_rmse - out$v1_nonnested_rmse
    out$delta_v2_vs_v1_nonnested_rmse_pct <- 100 * (out$v2_nested_rmse - out$v1_nonnested_rmse) / out$v1_nonnested_rmse
    out$delta_v2_vs_v1_nested_rmse <- out$v2_nested_rmse - out$v1_nested_rmse
    out$delta_v2_vs_v1_nested_rmse_pct <- 100 * (out$v2_nested_rmse - out$v1_nested_rmse) / out$v1_nested_rmse
    out$delta_v2_vs_v1_nonnested_r2 <- out$v2_nested_r2 - out$v1_nonnested_r2
    out$delta_v2_vs_v1_nested_r2 <- out$v2_nested_r2 - out$v1_nested_r2
    out$v2_stack_members <- paste(sprintf("%s=%.3f", models[[tt]]$member_keys, models[[tt]]$weights), collapse = "; ")
    out
  })
  comparison_wide <- do.call(rbind, wide_rows)
  rownames(comparison_wide) <- NULL

  # ---- 17.5 消融表：特征集 / 集成策略 ----
  ab <- list()
  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    label <- unname(LT2_LABELS[tt])
    mc <- cols[[tt]]$main; n <- nrow(dfs[[tt]])
    # 特征集（固定特征集，内层只选算法/超参）
    fs_rows <- lapply(names(LT2_FEATURE_SETS), function(fs) {
      s <- .lt2_summarise_oof(mc$preds, paste0("pred_fs_", fs))
      data.frame(target = tt, target_label = label, analysis = "feature_set_nested",
                 setting = fs, n = n, n_repeats = outer_repeats,
                 rmse = s$mean["rmse"], rmse_sd = s$sd["rmse"],
                 mae = s$mean["mae"], r2 = s$mean["r2"],
                 spearman = s$mean["spearman"],
                 coverage_90 = s$mean["coverage_90"],
                 mean_width_90 = s$mean["mean_width_90"],
                 stringsAsFactors = FALSE)
    })
    fs_rows <- do.call(rbind, fs_rows)
    ref <- fs_rows[fs_rows$setting == "ratio", , drop = FALSE]
    fs_rows$reference <- "ratio (v1 features)"
    fs_rows$delta_rmse_vs_ref <- fs_rows$rmse - ref$rmse[1]
    fs_rows$delta_r2_vs_ref <- fs_rows$r2 - ref$r2[1]
    # 策略（嵌套外层）
    st <- list(best_single = "pred_single", ens_avg_top3 = "pred_avg3",
               ens_stack_family = "pred_stack", ens_selected_inner = "pred_sel",
               v1_candidates = "pred_v1")
    st_rows <- lapply(names(st), function(nm) {
      s <- .lt2_summarise_oof(mc$preds, st[[nm]])
      data.frame(target = tt, target_label = label, analysis = "strategy_nested",
                 setting = nm, n = n, n_repeats = outer_repeats,
                 rmse = s$mean["rmse"], rmse_sd = s$sd["rmse"],
                 mae = s$mean["mae"], r2 = s$mean["r2"],
                 spearman = s$mean["spearman"],
                 coverage_90 = s$mean["coverage_90"],
                 mean_width_90 = s$mean["mean_width_90"],
                 stringsAsFactors = FALSE)
    })
    st_rows <- do.call(rbind, st_rows)
    ref <- st_rows[st_rows$setting == "best_single", , drop = FALSE]
    st_rows$reference <- "best_single"
    st_rows$delta_rmse_vs_ref <- st_rows$rmse - ref$rmse[1]
    st_rows$delta_r2_vs_ref <- st_rows$r2 - ref$r2[1]
    # 策略（全数据 CV）
    full <- fulls[[tt]]
    stn <- list(best_single = "pred_single", ens_avg_top3 = "pred_avg3",
                ens_stack_family = "pred_stack")
    stn_rows <- lapply(names(stn), function(nm) {
      s <- .lt2_summarise_oof(full$dfp, stn[[nm]])
      data.frame(target = tt, target_label = label, analysis = "strategy_nonnested",
                 setting = nm, n = n, n_repeats = outer_repeats,
                 rmse = s$mean["rmse"], rmse_sd = s$sd["rmse"],
                 mae = s$mean["mae"], r2 = s$mean["r2"],
                 spearman = s$mean["spearman"],
                 coverage_90 = s$mean["coverage_90"],
                 mean_width_90 = s$mean["mean_width_90"],
                 stringsAsFactors = FALSE)
    })
    stn_rows <- do.call(rbind, stn_rows)
    ref <- stn_rows[stn_rows$setting == "best_single", , drop = FALSE]
    stn_rows$reference <- "best_single"
    stn_rows$delta_rmse_vs_ref <- stn_rows$rmse - ref$rmse[1]
    stn_rows$delta_r2_vs_ref <- stn_rows$r2 - ref$r2[1]
    ab[[tt]] <- rbind(fs_rows, st_rows, stn_rows)
  }
  ablation <- do.call(rbind, ab)
  rownames(ablation) <- NULL
  ablation <- ablation[, c("target", "target_label", "analysis", "setting", "n", "n_repeats",
                           "rmse", "rmse_sd", "mae", "r2", "spearman", "coverage_90",
                           "mean_width_90", "reference", "delta_rmse_vs_ref", "delta_r2_vs_ref")]

  # ---- 17.6 配对 bootstrap：v2 stack vs v1 nested / v2 single ----
  boot <- list()
  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    mc <- cols[[tt]]$main
    comps <- list(c("v2_stack_vs_v1_nested", "pred_stack", "pred_v1"),
                  c("v2_stack_vs_v2_single", "pred_stack", "pred_single"))
    subsets <- if (any(dfs[[tt]]$extreme)) c("all", "eval_excl_extreme") else "all"
    for (sub in subsets) {
      filt <- if (sub == "all") NULL else !mc$preds$extreme
      for (j in seq_along(comps)) {
        b <- .lt2_paired_bootstrap(mc$preds, comps[[j]][2], comps[[j]][3],
                                   filter = filt, B = 2000L,
                                   seed = seed + ti * 1000L + j * 100L +
                                     ifelse(sub == "all", 1L, 2L))
        boot[[length(boot) + 1L]] <- data.frame(
          target = tt, target_label = unname(LT2_LABELS[tt]), subset = sub,
          comparison = comps[[j]][1],
          delta_rmse = unname(b["delta"]), ci_low = unname(b["ci_low"]),
          ci_high = unname(b["ci_high"]), p_two_sided = unname(b["p_two_sided"]),
          n = as.integer(b["n"]), B = 2000L,
          notes = "negative delta = v2 stack has lower RMSE; paired bootstrap over observations (squared errors averaged over outer repeats)",
          stringsAsFactors = FALSE
        )
      }
    }
  }
  bootstrap <- do.call(rbind, boot)
  rownames(bootstrap) <- NULL

  # ---- 17.7 held-out permutation importance ----
  if (verbose) .log("v2: held-out permutation importance（5 folds x ", outer_repeats, " repeats x ", n_perm, " permutations）…")
  imp_list <- list()
  for (tt in targets) {
    ti <- match(tt, LT2_TARGETS)
    imp_list[[tt]] <- .lt2_importance(models[[tt]], dfs[[tt]], tt, ti, seed,
                                      outer_folds, outer_repeats, n_perm)
  }
  importance <- do.call(rbind, imp_list)
  rownames(importance) <- NULL

  # ---- 17.8 38 辆预测 ----
  predictions <- .lt2_predict_v2(models, cars)

  # ---- 17.9 汇总 ----
  final_models <- do.call(rbind, lapply(targets, function(tt) {
    m <- models[[tt]]
    data.frame(target = tt, target_label = m$label, family = m$members$family,
               variant = m$members$variant, feature_set = m$members$feature_set,
               key = m$members$key, weight = as.numeric(m$weights),
               n_train = m$n_train, stringsAsFactors = FALSE)
  }))
  rownames(final_models) <- NULL

  g55_pred <- NA_real_; g55_actual <- NA_real_
  if (LT2_TARGETS[1] %in% targets && any(dfs[[LT2_TARGETS[1]]]$extreme)) {
    exr <- cols[[LT2_TARGETS[1]]]$main$preds
    exr <- exr[exr$extreme, , drop = FALSE]
    g55_pred <- mean(exr$pred_primary); g55_actual <- exr$y[1]
  }

  n_high <- sum(predictions$reliability_flag)
  risk_summary <- list(
    n_reliability_flag = n_high,
    n_extrapolation_flag = sum(predictions$extrapolation_flag),
    n_extrapolation_observed_flag = sum(predictions$extrapolation_observed_flag),
    n_novelty_flag = sum(predictions$novelty_flag),
    n_extrapolation_nurburgring = sum(predictions$extrapolation_nurburgring),
    n_extrapolation_topgear = sum(predictions$extrapolation_topgear),
    n_extrapolation_lightning = sum(predictions$extrapolation_lightning),
    n_extrapolation_observed_nurburgring = sum(predictions$extrapolation_observed_nurburgring),
    n_extrapolation_observed_topgear = sum(predictions$extrapolation_observed_topgear),
    n_extrapolation_observed_lightning = sum(predictions$extrapolation_observed_lightning),
    n_novelty_nurburgring = sum(predictions$novelty_flag_nurburgring),
    n_novelty_topgear = sum(predictions$novelty_flag_topgear),
    n_novelty_lightning = sum(predictions$novelty_flag_lightning),
    high_risk_models = predictions$Model[predictions$reliability_flag]
  )

  wide_n <- if (LT2_TARGETS[1] %in% targets) comparison_wide[comparison_wide$target == LT2_TARGETS[1], , drop = FALSE] else NULL
  d_nested <- comparison_wide$delta_v2_vs_v1_nested_rmse_pct
  d_rep <- comparison_wide$delta_v2_vs_v1_nonnested_rmse_pct
  n_imp <- sum(d_nested <= -2, na.rm = TRUE)
  material <- (n_imp >= 2L) && all(d_rep <= 0, na.rm = TRUE)
  verdict <- if (material) {
    "v2 在嵌套 CV 下相对 v1 有实质改进，可考虑替换。"
  } else {
    "v2 未带来实质改进，v1 已足够。"
  }

  fs_tab <- ablation[ablation$analysis == "feature_set_nested", , drop = FALSE]
  fs_ratio <- fs_tab[fs_tab$setting == "ratio", c("target", "rmse")]
  fs_tab$ratio_rmse <- fs_ratio$rmse[match(fs_tab$target, fs_ratio$target)]
  fs_tab$pct_vs_ratio <- 100 * (fs_tab$rmse - fs_tab$ratio_rmse) / fs_tab$ratio_rmse
  fs_best <- do.call(rbind, lapply(targets, function(tt) {
    z <- fs_tab[fs_tab$target == tt, , drop = FALSE]
    z[which.min(z$rmse), , drop = FALSE]
  }))
  fs_group <- vapply(c("base", "log", "interact", "full"), function(s) {
    z <- fs_tab[fs_tab$setting == s, , drop = FALSE]
    j <- which.min(z$pct_vs_ratio)
    sprintf("%s %+.1f%% (%s)", s, z$pct_vs_ratio[j], unname(LT2_LABELS[z$target[j]]))
  }, character(1))
  fs_bullet <- paste0(
    "Feature engineering (nested CV, fixed feature set; inner CV only selects algorithm/hyperparameters): best setting per target vs v1 ratio = ",
    paste(sprintf("%s %s (%+.1f%%)", unname(LT2_LABELS[fs_best$target]),
                  fs_best$setting, fs_best$pct_vs_ratio), collapse = "; "),
    ". Best relative change by feature group: ", paste(fs_group, collapse = "; "),
    ". No group is uniformly best; gains are small and inconsistent (see ablation table)."
  )

  st_n <- ablation[ablation$analysis == "strategy_nested", , drop = FALSE]
  st_nn <- ablation[ablation$analysis == "strategy_nonnested", , drop = FALSE]
  gs <- function(tab, tt, setting) {
    vapply(tt, function(t) tab$rmse[tab$target == t & tab$setting == setting], numeric(1))
  }
  ens_bullet <- paste0(
    "Ensemble: nested RMSE best_single -> stack = ",
    paste(sprintf("%s %.2f->%.2f", unname(LT2_LABELS[targets]),
                  gs(st_n, targets, "best_single"), gs(st_n, targets, "ens_stack_family")), collapse = "; "),
    "; non-nested full-data CV best_single -> stack = ",
    paste(sprintf("%s %.2f->%.2f", unname(LT2_LABELS[targets]),
                  gs(st_nn, targets, "best_single"), gs(st_nn, targets, "ens_stack_family")), collapse = "; "),
    ". Stacking helps the nested procedure vs nested single, but not vs the full-data-CV best single on Nurburgring/Lightning; it mainly buys robustness to selection noise."
  )

  key_findings <- c(
    sprintf("Optimism gap: v1 reported vs v1 nested re-check RMSE = %.2f vs %.2f (Nurburgring), %.2f vs %.2f (Top Gear), %.2f vs %.2f (Lightning); R2 = %.3f vs %.3f, %.3f vs %.3f, %.3f vs %.3f.",
            comparison_wide$v1_nonnested_rmse[1], comparison_wide$v1_nested_rmse[1],
            comparison_wide$v1_nonnested_rmse[2], comparison_wide$v1_nested_rmse[2],
            comparison_wide$v1_nonnested_rmse[3], comparison_wide$v1_nested_rmse[3],
            comparison_wide$v1_nonnested_r2[1], comparison_wide$v1_nested_r2[1],
            comparison_wide$v1_nonnested_r2[2], comparison_wide$v1_nested_r2[2],
            comparison_wide$v1_nonnested_r2[3], comparison_wide$v1_nested_r2[3]),
    sprintf("v2 stack nested vs v1 nested RMSE: %.2f vs %.2f (%.1f%%), %.2f vs %.2f (%.1f%%), %.2f vs %.2f (%.1f%%); R2: %.3f vs %.3f, %.3f vs %.3f, %.3f vs %.3f.",
            comparison_wide$v2_nested_rmse[1], comparison_wide$v1_nested_rmse[1], d_nested[1],
            comparison_wide$v2_nested_rmse[2], comparison_wide$v1_nested_rmse[2], d_nested[2],
            comparison_wide$v2_nested_rmse[3], comparison_wide$v1_nested_rmse[3], d_nested[3],
            comparison_wide$v2_nested_r2[1], comparison_wide$v1_nested_r2[1],
            comparison_wide$v2_nested_r2[2], comparison_wide$v1_nested_r2[2],
            comparison_wide$v2_nested_r2[3], comparison_wide$v1_nested_r2[3]),
    sprintf("v2 nested vs v1 reported RMSE: %+.1f%%, %+.1f%%, %+.1f%% (positive = v2 worse); v2 only wins clearly on Top Gear.",
            d_rep[1], d_rep[2], d_rep[3]),
    sprintf("Extreme G55: actual %.1f s, v2 stack mean OOF prediction %.1f s (error %+.1f s). Nurburgring RMSE without G55 (retrain, n=128): v2 %.2f, v1 nested %.2f, v1 reported %.2f; main model evaluated on non-G55 rows: v2 %.2f, v1 nested %.2f. R2 all: v2 %.3f vs v1 nested %.3f; retrained excl G55: v2 %.3f vs v1 nested %.3f.",
            g55_actual, g55_pred, g55_pred - g55_actual,
            wide_n$v2_nested_excl_rmse, wide_n$v1_nested_excl_rmse, wide_n$v1_nonnested_excl_rmse,
            wide_n$v2_eval_excl_rmse, wide_n$v1_nested_eval_excl_rmse,
            wide_n$v2_nested_r2, wide_n$v1_nested_r2,
            wide_n$v2_nested_excl_r2, wide_n$v1_nested_excl_r2),
    sprintf("Backfill sensitivity (common evaluation set, identical complete-case test rows): v2 stack RMSE backfilled vs complete-only = %.2f vs %.2f (Nurburgring), %.2f vs %.2f (Top Gear), %.2f vs %.2f (Lightning). Backfill helps, most on Lightning; complete-only sample sizes are 73/149/60 vs 129/213/148.",
            comparison_wide$v2_common_backfill_rmse[1], comparison_wide$v2_common_complete_rmse[1],
            comparison_wide$v2_common_backfill_rmse[2], comparison_wide$v2_common_complete_rmse[2],
            comparison_wide$v2_common_backfill_rmse[3], comparison_wide$v2_common_complete_rmse[3]),
    sprintf("Coverage of nominal 90%% PI (v2 nested): %.3f / %.3f / %.3f vs v1 reported %.3f / %.3f / %.3f; mean widths %.1f / %.1f / %.1f s. Lightning is under-covered in both.",
            comparison_wide$v2_nested_coverage_90[1], comparison_wide$v2_nested_coverage_90[2],
            comparison_wide$v2_nested_coverage_90[3],
            comparison_wide$v1_nonnested_coverage_90[1], comparison_wide$v1_nonnested_coverage_90[2],
            comparison_wide$v1_nonnested_coverage_90[3],
            comparison_wide$v2_nested_mean_width_90[1], comparison_wide$v2_nested_mean_width_90[2],
            comparison_wide$v2_nested_mean_width_90[3]),
    fs_bullet,
    ens_bullet,
    paste0("Final selected stack: ", paste(vapply(targets, function(tt) {
      w <- models[[tt]]$weights
      paste0(unname(LT2_LABELS[tt]), "/",
             paste(sprintf("%s=%.3f", models[[tt]]$member_keys[w > 1e-8], w[w > 1e-8]), collapse = " + "))
    }, character(1)), collapse = "; "), " (zero-weight members omitted).")
  )

  summary <- list(
    verdict = verdict,
    v2_worth_replacing_v1 = material,
    headline = verdict,
    key_findings = key_findings,
    optimism = data.frame(
      target = comparison_wide$target, target_label = comparison_wide$target_label,
      v1_reported_rmse = comparison_wide$v1_nonnested_rmse,
      v1_nested_rmse = comparison_wide$v1_nested_rmse,
      optimism_rmse = comparison_wide$v1_nested_rmse - comparison_wide$v1_nonnested_rmse,
      v1_reported_r2 = comparison_wide$v1_nonnested_r2,
      v1_nested_r2 = comparison_wide$v1_nested_r2,
      optimism_r2 = comparison_wide$v1_nested_r2 - comparison_wide$v1_nonnested_r2,
      v2_nested_rmse = comparison_wide$v2_nested_rmse,
      v2_nonnested_rmse = comparison_wide$v2_nonnested_rmse,
      v2_optimism_rmse = comparison_wide$v2_nonnested_rmse - comparison_wide$v2_nested_rmse,
      stringsAsFactors = FALSE
    ),
    risk_summary = risk_summary,
    final_models = final_models,
    g55 = list(actual = g55_actual, v2_pred = g55_pred, error = g55_pred - g55_actual),
    settings = list(
      targets = targets, outer_folds = outer_folds, inner_folds = inner_folds,
      outer_repeats = outer_repeats, seed = seed,
      strategy = "ens_stack_family (best member per algorithm family; NNLS weights from OOF)",
      feature_sets = names(LT2_FEATURE_SETS),
      algorithms = unique(LT2_GRID$variant),
      n_candidates = nrow(LT2_GRID),
      qrf_feature_set = LT2_QRF_FS, interval_level = LT2_INTERVAL_LEVEL,
      predictor_definition = paste0(
        "hp, torque(Nm), maxsp(km/h), spup(0-100 s), weight(kg), ratio=hp/weight, ",
        "drivetrain (RWD/FWD dummies, AWD reference); optional log(hp), log(torque), ",
        "log(maxsp), log(spup), log(weight), hp*weight/1e5. year excluded."
      ),
      year_used = FALSE,
      extrapolation_definition = paste(
        "extrapolation_flag = outside final training min/max (incl. backfill) in any range feature;",
        "extrapolation_observed_flag = outside min/max of non-backfilled observed values;",
        "novelty_flag = standardized nearest-neighbour distance (six v1 continuous features) > training LOO 95th pct;",
        "reliability_flag = OR of the three."
      ),
      conclusion_rule = "material improvement requires >=2 targets with >=2% nested RMSE reduction vs v1 nested and no target worse than v1 reported."
    ),
    elapsed_sec = as.numeric(difftime(Sys.time(), t_start, units = "secs")),
    output_files = c(
      "output/tables/laptime_v2_metrics.csv",
      "output/tables/laptime_v2_nested_cv.csv",
      "output/tables/laptime_v2_importance.csv",
      "output/tables/laptime_v2_predictions.csv",
      "output/tables/laptime_v2_ablation.csv",
      "output/tables/laptime_v2_bootstrap.csv",
      "output/tables/laptime_v2_comparison.csv",
      "output/tables/laptime_v2_models.csv",
      "output/figures/laptime_v2.png",
      "output/figures/laptime_v2_predictions.png"
    )
  )

  # data 附带 v2 审计信息
  dat$v2 <- list(
    n_by_target = vapply(targets, function(tt) nrow(dfs[[tt]]), integer(1)),
    n_extreme = vapply(targets, function(tt) sum(dfs[[tt]]$extreme), integer(1)),
    n_complete = vapply(targets, function(tt) sum(dfs[[tt]]$n_backfilled == 0), integer(1)),
    n_common_eval = vapply(targets, function(tt) sum(dfs[[tt]]$n_backfilled == 0), integer(1)),
    grid = LT2_GRID,
    settings = summary$settings
  )

  attr(models, "settings") <- summary$settings
  attr(comparison, "description") <- "v1 vs v2 long comparison table (also written to laptime_v2_metrics.csv)"
  attr(comparison_wide, "description") <- "one row per target side-by-side comparison"

  list(
    data = dat,
    models = models,
    metrics_v1 = metrics_v1,
    metrics_v2 = metrics_v2,
    nested_cv = nested_cv,
    importance = importance,
    predictions = predictions,
    comparison = comparison,
    comparison_wide = comparison_wide,
    ablation = ablation,
    bootstrap = bootstrap,
    summary = summary
  )
}

# --- 18. 导出 ---------------------------------------------------------
export_laptime_v2 <- function(res,
                              table_dir = CFG$paths$tables,
                              figure_dir = CFG$paths$figures) {
  dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character(0)
  wr <- function(d, name, digits = 4) {
    f <- file.path(table_dir, name)
    readr::write_csv(.lt2_round_df(d, digits), f, na = "")
    files[[name]] <<- f
    invisible(f)
  }
  wr(res$comparison, "laptime_v2_metrics.csv", 4)
  wr(res$nested_cv, "laptime_v2_nested_cv.csv", 4)
  wr(res$importance, "laptime_v2_importance.csv", 4)
  wr(res$predictions, "laptime_v2_predictions.csv", 4)
  wr(res$ablation, "laptime_v2_ablation.csv", 4)
  wr(res$bootstrap, "laptime_v2_bootstrap.csv", 4)
  wr(res$comparison_wide, "laptime_v2_comparison.csv", 4)
  wr(res$summary$final_models, "laptime_v2_models.csv", 4)
  fig1 <- file.path(figure_dir, "laptime_v2.png")
  fig2 <- file.path(figure_dir, "laptime_v2_predictions.png")
  .lt2_plot_comparison(res$comparison_wide, fig1, g55 = res$summary$g55)
  .lt2_plot_predictions(res$predictions, fig2)
  invisible(list(files = files, figures = c(fig1, fig2)))
}

# --- 19. 直接执行 -----------------------------------------------------
if (sys.nframe() == 0L) {
  .lt2_v2_res <- run_laptime_v2()
  .lt2_v2_export <- export_laptime_v2(.lt2_v2_res)
  cat("\n", .lt2_v2_res$summary$verdict, "\n", sep = "")
  invisible(.lt2_v2_res)
}

