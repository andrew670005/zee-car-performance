# =====================================================================
# 07_ml_grade.R — 机器学习分级 + 外部标签验证
# ---------------------------------------------------------------------
# 模块职责
#   load_sportscars()             解析 OpenML 43855 SportsCars.arff（唯一带标签外部数据）
#   compute_drift()               量化训练集（SportsCars）与自有 38 辆车的分布漂移
#   fit_sportscar_models()        分层 5 折 CV 训练 RF + GBM，返回模型 / 指标 / 重要性
#   predict_sportscar()           对自有 38 辆车输出外部先验概率
#   validate_against_our_labels() 用自有 level / category 做一致性检验（AUC / 混淆矩阵 / ARI）
#   run_ml_grade()                端到端运行、落盘 CSV 与图（Rscript R/07_ml_grade.R）
#
# 方法学决策（务必与报告一致）
#   1. 外部标签 sports_car 为 0/1，正类 72/475 = 15.16%，存在类别不平衡；
#      分层 5 折 CV 保证每折正负类都有；主模型使用类别权重：
#        - RF : classwt = c(1, n_neg / n_pos)（代价敏感，正类权重约 5.6）
#        - GBM: 逆频率权重，两类总权重相等（bernoulli 损失）
#      另附未加权敏感性分析，比较加权是否改变结论。
#   2. 缺失值：外部数据仅 spup 缺失 24/475 (5.1%)、其余 6 个特征完整；
#      用「训练折中位数」插补（测试折不参与，避免信息泄漏；中位数对偏态稳健）。
#      不采用 na.omit，以免白白丢掉 5% 的样本（其中可能包含正类）。
#   3. 特征只用跨库同口径的 6 个字段：disp_cc, pwr_kw, torque, weight, spup, maxsp；
#      seats / max_rpm 外部独有、自有数据没有，禁止入模（否则无法迁移）。
#   4. 阈值固定 0.5；AUC 为阈值无关主指标，同时报告 Accuracy / Sensitivity /
#      Specificity / Precision / F1 / Brier / LogLoss；AUC 置信区间为 DeLong
#      （基于 pooled OOF 预测，忽略模型拟合方差，仅供描述）。
#   5. 分布漂移：自有 38 辆全部为 2010s 现代高性能车，训练集为 1980s 老车
#      （中位功率 74 kW、0-100 11.7 s、极速 178 km/h）。|SMD| 1.7–4.2，
#      pwr_kw / torque 100% 超出训练集 P95。外部模型对本批车属于强外推。
#   6. p_sportscar 只是「外部先验参考」，不是真值、不是分级标签；更不能把
#      p 高直接解释为「超级跑车」。自有 level 的 A/B/C/D vs S/G 是平台/级别
#      口径，与外部 sports_car 概念并不等同（见 validate_against_our_labels）。
#      本批 38 辆 p_sportscar 全部 >= 0.87（中位 0.995，38/38 >= 0.5），概率已经
#      饱和：0.5 阈值下全部判为 sportscar（特异度 = 0），**不可用于本样本内排序
#      或阈值判别**。样本内 AUC≈0.79、ARI≈0.11–0.16 只是中等且口径错位的排序
#      一致性（例如 A 级钢炮 p≈0.999、高于 C/D 级轿车），不足以支撑分级。
#      因此代码与返回值统一标注：仅作外部先验参考，不可用于本样本内排序。
#
# 依赖：randomForest, gbm, tidyverse；pROC 仅用于 AUC 的 DeLong CI（可选）。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 0. 定位项目根目录并加载共享契约（00_config.R / 01_data.R，只读）
# ---------------------------------------------------------------------
.ml_root <- function() {
  if (exists("CFG", inherits = TRUE)) return(CFG$root)
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && dir.exists(env)) return(normalizePath(env, winslash = "/"))

  cand <- character()
  ca <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", ca[grepl("^--file=", ca)])
  if (length(f)) {
    cand <- c(cand, dirname(dirname(normalizePath(f[1], winslash = "/", mustWork = FALSE))))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    of <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(of) && length(of) && nzchar(of[1])) {
      cand <- c(cand, dirname(dirname(normalizePath(of[1], winslash = "/", mustWork = FALSE))))
    }
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    cand <- c(cand, p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  for (cc in cand) {
    if (file.exists(file.path(cc, "R", "00_config.R"))) return(cc)
  }
  stop("无法定位项目根目录：请设置 ZEE_PROJECT_ROOT，或在项目内运行。")
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.ml_root(), "R", "00_config.R"))
}
if (!exists("load_our_cars", mode = "function", inherits = TRUE)) {
  source(file.path(CFG$root, "R", "01_data.R"))
}

# ---------------------------------------------------------------------
# 1. 常量与超参数（全部固定，不在 CV 上做大规模调参，避免乐观偏差）
# ---------------------------------------------------------------------
ML_FEATURES <- c("disp_cc", "pwr_kw", "torque", "weight", "spup", "maxsp")

ML_FEATURE_LABELS <- c(
  disp_cc = "Displacement (cc)",
  pwr_kw  = "Max power (kW)",
  torque  = "Max torque (Nm)",
  weight  = "Weight (kg)",
  spup    = "0-100 km/h (s)",
  maxsp   = "Top speed (km/h)"
)

ML_FEATURE_UNITS <- c(
  disp_cc = "cc", pwr_kw = "kW", torque = "Nm",
  weight = "kg", spup = "s", maxsp = "km/h"
)

ML_RF_NTREE      <- 1000L
ML_RF_MTRY       <- 2L
ML_GBM_TREES     <- 2000L
ML_GBM_SHRINKAGE <- 0.01
ML_GBM_DEPTH     <- 3L
ML_GBM_MINOBSS   <- 10L
ML_GBM_BAG       <- 0.8
ML_THRESHOLD     <- 0.5

# ARFF 原始属性名 -> 契约规范列名
ML_ARFF_MAP <- c(
  brand            = "brand",
  type             = "type",
  model            = "model",
  cubic_capacity   = "disp_cc",
  max_power        = "pwr_kw",
  max_torque       = "torque",
  seats            = "seats",
  weight           = "weight",
  max_engine_speed = "max_rpm",
  seconds_to_100   = "spup",
  top_speed        = "maxsp",
  sports_car       = "sports_car",
  tau              = "tau"
)

# ---------------------------------------------------------------------
# 2. 基础工具
# ---------------------------------------------------------------------
.ml_auc <- function(y, p) {
  ok <- !is.na(y) & !is.na(p)
  y <- y[ok]; p <- p[ok]
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  r <- rank(p, ties.method = "average")
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

.ml_auc_ci <- function(y, p) {
  out <- c(NA_real_, NA_real_)
  if (!requireNamespace("pROC", quietly = TRUE)) return(out)
  if (length(unique(y[!is.na(y)])) != 2L) return(out)
  dir <- if (.ml_auc(y, p) >= 0.5) "<" else ">"
  ro <- tryCatch(
    suppressWarnings(pROC::roc(y, p, levels = c(0, 1), direction = dir, quiet = TRUE)),
    error = function(e) NULL
  )
  if (is.null(ro)) return(out)
  ci <- tryCatch(as.numeric(pROC::ci.auc(ro, method = "delong")), error = function(e) NULL)
  if (length(ci) == 3L && all(is.finite(ci))) out <- ci[c(1L, 3L)]
  out
}

.ml_confusion <- function(y, p, threshold = ML_THRESHOLD) {
  pred <- as.integer(p >= threshold)
  list(
    tp = sum(pred == 1L & y == 1L),
    fn = sum(pred == 0L & y == 1L),
    tn = sum(pred == 0L & y == 0L),
    fp = sum(pred == 1L & y == 0L)
  )
}

.ml_logloss <- function(y, p) {
  eps <- 1e-15
  p <- pmin(pmax(p, eps), 1 - eps)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}

.ml_brier <- function(y, p) mean((p - y)^2)

# Adjusted Rand Index（无需额外包；两套聚类/分箱的随机一致性校正）
.ml_ari <- function(x, y) {
  tab <- table(x, y)
  n <- sum(tab)
  if (n < 2L) return(NA_real_)
  sum_comb <- sum(choose(tab, 2))
  sum_a <- sum(choose(rowSums(tab), 2))
  sum_b <- sum(choose(colSums(tab), 2))
  expected <- sum_a * sum_b / choose(n, 2)
  denom <- 0.5 * (sum_a + sum_b) - expected
  if (abs(denom) < .Machine$double.eps) return(NA_real_)
  (sum_comb - expected) / denom
}

# 等频分箱：分位切点去重后 cut；p 大量并列时可能少于 k 箱（ARI 仍可计算）
.ml_equal_freq_bins <- function(x, k = 3L) {
  x <- as.numeric(x)
  if (!length(x)) return(integer(0))
  br <- unique(as.numeric(stats::quantile(
    x, probs = seq(0, 1, length.out = k + 1L),
    na.rm = TRUE, names = FALSE, type = 7
  )))
  if (length(br) < 2L) return(rep(1L, length(x)))
  as.integer(cut(x, breaks = br, include.lowest = TRUE, labels = FALSE))
}

# 两样本 KS 距离（不报 p 值：样本非随机抽样 + 大样本下 p 值无意义）
.ml_ks_d <- function(a, b) {
  a <- a[!is.na(a)]; b <- b[!is.na(b)]
  if (!length(a) || !length(b)) return(NA_real_)
  xs <- sort(unique(c(a, b)))
  max(abs(stats::ecdf(a)(xs) - stats::ecdf(b)(xs)))
}

# 自有 cars -> 6 个跨库特征（disp -> disp_cc；其余同名）
.as_ml_features <- function(cars) {
  getv <- function(primary, fallback = NULL) {
    if (primary %in% names(cars)) return(cars[[primary]])
    if (!is.null(fallback) && fallback %in% names(cars)) return(cars[[fallback]])
    stop("缺少特征列：", primary,
         if (!is.null(fallback)) paste0("（或 ", fallback, "）") else "")
  }
  data.frame(
    disp_cc = as.numeric(getv("disp_cc", "disp")),
    pwr_kw  = as.numeric(getv("pwr_kw")),
    torque  = as.numeric(getv("torque")),
    weight  = as.numeric(getv("weight")),
    spup    = as.numeric(getv("spup")),
    maxsp   = as.numeric(getv("maxsp")),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------
# 3. load_sportscars() — 自写 ARFF 解析器
# ---------------------------------------------------------------------
# 行内字段切分：单引号包裹字符串，支持 '' 转义；引号内逗号不作分隔符。
.ml_split_arff_fields <- function(line) {
  ch <- strsplit(line, "", fixed = TRUE)[[1]]
  n <- length(ch)
  out <- character(0)
  buf <- character(0)
  in_quote <- FALSE
  i <- 1L
  while (i <= n) {
    cc <- ch[i]
    if (cc == "'") {
      if (in_quote && i < n && ch[i + 1L] == "'") {
        buf <- c(buf, "'")
        i <- i + 2L
        next
      }
      in_quote <- !in_quote
    } else if (cc == "," && !in_quote) {
      out <- c(out, paste(buf, collapse = ""))
      buf <- character(0)
    } else {
      buf <- c(buf, cc)
    }
    i <- i + 1L
  }
  c(out, paste(buf, collapse = ""))
}

load_sportscars <- function(path = file.path(CFG$paths$external, "SportsCars.arff"),
                            verbose = TRUE) {
  if (!file.exists(path)) stop("ARFF 文件不存在：", path)

  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- sub("\\r$", "", lines)
  if (length(lines)) lines[1] <- sub("^\ufeff", "", lines[1])

  data_pos <- which(tolower(trimws(lines)) == "@data")
  if (!length(data_pos)) stop("ARFF 缺少 @data 段：", path)
  data_pos <- data_pos[1]
  header <- lines[seq_len(data_pos - 1L)]

  attr_lines <- header[grepl("^\\s*@attribute\\s+", header, ignore.case = TRUE)]
  if (!length(attr_lines)) stop("ARFF 缺少 @attribute 声明：", path)
  attr_raw <- sub("^\\s*@attribute\\s+", "", attr_lines, ignore.case = TRUE)
  attr_names <- gsub("^['\"]|['\"]$", "", sub("\\s+.*$", "", attr_raw))
  attr_types <- tolower(trimws(sub("^\\S+\\s*", "", attr_raw)))

  if (anyDuplicated(attr_names)) stop("ARFF @attribute 名称重复")
  missing_attr <- setdiff(names(ML_ARFF_MAP), attr_names)
  if (length(missing_attr)) {
    stop("ARFF 属性缺失：", paste(missing_attr, collapse = ", "))
  }

  data_lines <- lines[(data_pos + 1L):length(lines)]
  data_lines <- data_lines[nzchar(trimws(data_lines))]
  data_lines <- data_lines[!grepl("^\\s*%", data_lines)]
  if (!length(data_lines)) stop("ARFF @data 为空：", path)

  fields <- lapply(data_lines, .ml_split_arff_fields)
  lens <- vapply(fields, length, integer(1))
  if (any(lens != length(attr_names))) {
    bad <- which(lens != length(attr_names))[1]
    stop("ARFF 第 ", bad, " 行数据字段数为 ", lens[bad],
         "，应为 ", length(attr_names), "：", data_lines[bad])
  }
  mat <- do.call(rbind, fields)
  colnames(mat) <- attr_names
  df <- as.data.frame(mat, stringsAsFactors = FALSE, check.names = FALSE)

  # 按契约顺序选列并重命名
  df <- df[, names(ML_ARFF_MAP), drop = FALSE]
  names(df) <- unname(ML_ARFF_MAP)

  # 字符串列
  for (v in c("brand", "type", "model")) {
    df[[v]] <- trimws(as.character(df[[v]]))
    if (anyNA(df[[v]]) || any(!nzchar(df[[v]]))) stop("ARFF 字符串列存在空值：", v)
  }

  # 数值列：第一个 "?" 是缺失；其余必须能转成 numeric
  num_cols <- setdiff(names(df), c("brand", "type", "model"))
  for (v in num_cols) {
    x <- trimws(as.character(df[[v]]))
    x[x %in% c("?", "", "NA")] <- NA_character_
    num <- suppressWarnings(as.numeric(x))
    bad <- !is.na(x) & is.na(num)
    if (any(bad)) {
      stop("ARFF 数值解析失败：", v, "（行 ", paste(head(which(bad), 5), collapse = ", "), "）")
    }
    df[[v]] <- num
  }

  # 标签检查
  if (anyNA(df$sports_car) || !all(df$sports_car %in% c(0, 1))) {
    stop("sports_car 标签必须为 0/1 且无缺失")
  }
  df$sports_car <- as.integer(df$sports_car)

  # 属性类型一致性提醒
  num_expected <- names(ML_ARFF_MAP)[ML_ARFF_MAP %in% num_cols]
  if (any(!attr_types[match(num_expected, attr_names)] %in% c("numeric", "real", "integer"))) {
    warning("ARFF 数值属性的类型声明不是 numeric/real/integer，请核对：",
            paste(num_expected, collapse = ", "))
  }

  out <- tibble::as_tibble(df)
  if (verbose) {
    .log("SportsCars ARFF 解析完成：n = ", nrow(out),
         "，正类 sports_car=1：", sum(out$sports_car == 1L),
         "（", sprintf("%.1f", 100 * mean(out$sports_car == 1L)), "%）",
         "；spup 缺失 ", sum(is.na(out$spup)), " 条",
         "；其余 5 个特征缺失 ",
         sum(is.na(out[c("disp_cc", "pwr_kw", "torque", "weight", "maxsp")])), " 条")
  }
  out
}

# ---------------------------------------------------------------------
# 4. compute_drift() — 训练集 vs 自有 38 辆车的分布漂移量化
# ---------------------------------------------------------------------
compute_drift <- function(train, cars) {
  if (!all(ML_FEATURES %in% names(train))) {
    stop("train 缺少特征列：", paste(setdiff(ML_FEATURES, names(train)), collapse = ", "))
  }
  Xo <- .as_ml_features(cars)

  rows <- lapply(ML_FEATURES, function(v) {
    a <- as.numeric(train[[v]]); b <- as.numeric(Xo[[v]])
    a_ok <- a[!is.na(a)]; b_ok <- b[!is.na(b)]
    qa <- as.numeric(stats::quantile(a_ok, c(.05, .25, .50, .75, .95), names = FALSE, type = 7))
    qb <- as.numeric(stats::quantile(b_ok, c(.05, .25, .50, .75, .95), names = FALSE, type = 7))
    sd_a <- stats::sd(a_ok); sd_b <- stats::sd(b_ok)
    pooled <- sqrt((sd_a^2 + sd_b^2) / 2)
    smd <- (mean(b_ok) - mean(a_ok)) / pooled
    p_above <- 100 * mean(b_ok > qa[5]); p_below <- 100 * mean(b_ok < qa[1])
    tibble::tibble(
      feature = v,
      label = unname(ML_FEATURE_LABELS[v]),
      unit = unname(ML_FEATURE_UNITS[v]),
      n_train = length(a_ok), n_ours = length(b_ok),
      n_missing_train = sum(is.na(a)), n_missing_ours = sum(is.na(b)),
      mean_train = mean(a_ok), sd_train = sd_a,
      mean_ours = mean(b_ok), sd_ours = sd_b,
      train_p05 = qa[1], train_p25 = qa[2], train_p50 = qa[3],
      train_p75 = qa[4], train_p95 = qa[5],
      ours_p05 = qb[1], ours_p25 = qb[2], ours_p50 = qb[3],
      ours_p75 = qb[4], ours_p95 = qb[5],
      smd = smd,
      smd_vs_train_sd = (mean(b_ok) - mean(a_ok)) / sd_a,
      ks_d = .ml_ks_d(b_ok, a_ok),
      pct_ours_above_train_p95 = p_above,
      pct_ours_below_train_p05 = p_below,
      pct_ours_within_train_p05_p95 = 100 - p_above - p_below,
      drift_magnitude = dplyr::case_when(
        abs(smd) >= 0.8 ~ "large",
        abs(smd) >= 0.5 ~ "moderate",
        TRUE ~ "small"
      )
    )
  })
  dplyr::bind_rows(rows)
}

# ---------------------------------------------------------------------
# 5. fit_sportscar_models() — 分层 5 折 CV + 最终全量模型
# ---------------------------------------------------------------------
.make_stratified_folds <- function(y, k, seed) {
  set.seed(seed)
  fold <- integer(length(y))
  for (cl in sort(unique(y))) {
    idx <- which(y == cl)
    fold[idx] <- sample(rep(seq_len(k), length.out = length(idx)))
  }
  fold
}

# 在给定训练/测试折上拟合两种模型（内部函数）
.ml_fit_models <- function(tr, te, seed, weighting, importance = FALSE) {
  med <- vapply(tr[ML_FEATURES], stats::median, numeric(1), na.rm = TRUE)
  for (v in ML_FEATURES) {
    tr[[v]][is.na(tr[[v]])] <- med[[v]]
    te[[v]][is.na(te[[v]])] <- med[[v]]
  }
  ytr <- as.integer(tr$sports_car)
  ntr <- nrow(tr); n1 <- sum(ytr == 1L); n0 <- sum(ytr == 0L)
  Xtr <- tr[, ML_FEATURES, drop = FALSE]
  Xte <- te[, ML_FEATURES, drop = FALSE]

  set.seed(seed)
  if (identical(weighting, "class_weighted")) {
    rf <- randomForest::randomForest(
      x = Xtr, y = factor(ytr, levels = c(0L, 1L)),
      ntree = ML_RF_NTREE, mtry = ML_RF_MTRY, importance = importance,
      classwt = c(1, n0 / n1)
    )
    w <- ifelse(ytr == 1L, ntr / (2 * n1), ntr / (2 * n0))
  } else {
    rf <- randomForest::randomForest(
      x = Xtr, y = factor(ytr, levels = c(0L, 1L)),
      ntree = ML_RF_NTREE, mtry = ML_RF_MTRY, importance = importance
    )
    w <- rep(1, ntr)
  }

  set.seed(seed + 1L)
  gdf <- data.frame(sports_car = ytr, Xtr, check.names = FALSE)
  gb <- gbm::gbm(
    sports_car ~ ., data = gdf, distribution = "bernoulli", weights = w,
    n.trees = ML_GBM_TREES, shrinkage = ML_GBM_SHRINKAGE,
    interaction.depth = ML_GBM_DEPTH, n.minobsinnode = ML_GBM_MINOBSS,
    bag.fraction = ML_GBM_BAG, verbose = FALSE
  )

  p_rf <- as.numeric(predict(rf, newdata = Xte, type = "prob")[, "1"])
  p_gb <- as.numeric(predict(gb, newdata = Xte, n.trees = ML_GBM_TREES, type = "response"))
  list(rf = rf, gbm = gb, p_rf = p_rf, p_gb = p_gb, medians = med)
}

.ml_cv_oof <- function(dat, folds, k, seed, weighting) {
  oof_rf <- rep(NA_real_, nrow(dat))
  oof_gb <- rep(NA_real_, nrow(dat))
  for (kk in seq_len(k)) {
    tr <- dat[folds != kk, , drop = FALSE]
    te <- dat[folds == kk, , drop = FALSE]
    fit_k <- .ml_fit_models(tr, te, seed = seed + 100L * kk, weighting = weighting,
                            importance = FALSE)
    oof_rf[folds == kk] <- fit_k$p_rf
    oof_gb[folds == kk] <- fit_k$p_gb
  }
  list(rf = oof_rf, gbm = oof_gb)
}

.ml_metric_row <- function(model, model_label, weighting, role, y, p, fold_auc,
                           k, threshold = ML_THRESHOLD) {
  cm <- .ml_confusion(y, p, threshold)
  n <- length(y)
  acc <- (cm$tp + cm$tn) / n
  sens <- if ((cm$tp + cm$fn) > 0) cm$tp / (cm$tp + cm$fn) else NA_real_
  spec <- if ((cm$tn + cm$fp) > 0) cm$tn / (cm$tn + cm$fp) else NA_real_
  prec <- if ((cm$tp + cm$fp) > 0) cm$tp / (cm$tp + cm$fp) else NA_real_
  f1 <- if (!is.na(prec) && !is.na(sens) && (prec + sens) > 0) {
    2 * prec * sens / (prec + sens)
  } else NA_real_
  ci <- .ml_auc_ci(y, p)
  tibble::tibble(
    model = model,
    model_label = model_label,
    weighting = weighting,
    role = role,
    n = n,
    n_pos = sum(y == 1L),
    n_neg = sum(y == 0L),
    positive_rate = mean(y == 1L),
    cv_folds = k,
    threshold = threshold,
    auc = .ml_auc(y, p),
    auc_ci_low = ci[1],
    auc_ci_high = ci[2],
    accuracy = acc,
    sensitivity = sens,
    specificity = spec,
    precision = prec,
    f1 = f1,
    brier = .ml_brier(y, p),
    logloss = .ml_logloss(y, p),
    auc_fold_mean = mean(fold_auc, na.rm = TRUE),
    auc_fold_sd = stats::sd(fold_auc, na.rm = TRUE)
  )
}

.ml_fold_rows <- function(model, y, p, folds, threshold = ML_THRESHOLD) {
  rows <- lapply(sort(unique(folds)), function(kk) {
    idx <- folds == kk
    cm <- .ml_confusion(y[idx], p[idx], threshold)
    n <- sum(idx)
    tibble::tibble(
      model = model, fold = kk, n = n, n_pos = sum(y[idx] == 1L),
      auc = .ml_auc(y[idx], p[idx]),
      accuracy = (cm$tp + cm$tn) / n,
      sensitivity = if ((cm$tp + cm$fn) > 0) cm$tp / (cm$tp + cm$fn) else NA_real_,
      specificity = if ((cm$tn + cm$fp) > 0) cm$tn / (cm$tn + cm$fp) else NA_real_
    )
  })
  dplyr::bind_rows(rows)
}

fit_sportscar_models <- function(data, seed = CFG$ml$seed, cv_folds = CFG$ml$cv_folds,
                                 cars = NULL, include_unweighted = TRUE,
                                 verbose = TRUE) {
  if (!is.data.frame(data)) stop("data 必须是 data.frame / tibble")
  need <- c(ML_FEATURES, "sports_car")
  miss <- setdiff(need, names(data))
  if (length(miss)) stop("data 缺少列：", paste(miss, collapse = ", "))
  if (!requireNamespace("randomForest", quietly = TRUE)) {
    stop("缺少 randomForest 包：请先 install.packages('randomForest')")
  }
  if (!requireNamespace("gbm", quietly = TRUE)) {
    stop("缺少 gbm 包：请先 install.packages('gbm')")
  }

  dat <- as.data.frame(data[, need, drop = FALSE])
  y <- as.integer(dat$sports_car)
  if (anyNA(y) || !all(y %in% c(0L, 1L))) stop("sports_car 必须为 0/1 且无缺失")
  k <- as.integer(cv_folds)
  if (is.na(k) || k < 2L) stop("cv_folds 必须 >= 2")
  if (sum(y == 1L) < k || sum(y == 0L) < k) {
    stop("类别样本数不足，无法做 ", k, " 折分层 CV")
  }

  # 分层折（对所有模型共用，保证对比公平）
  folds <- .make_stratified_folds(y, k, seed)

  # ---- 5 折 CV：主方案（类别加权）----
  oof_w <- .ml_cv_oof(dat, folds, k, seed, "class_weighted")
  p_ens_w <- (oof_w$rf + oof_w$gbm) / 2
  fold_rf <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], oof_w$rf[folds == kk]), numeric(1))
  fold_gb <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], oof_w$gbm[folds == kk]), numeric(1))
  fold_en <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], p_ens_w[folds == kk]), numeric(1))

  metrics <- dplyr::bind_rows(
    .ml_metric_row("rf", "Random Forest", "class_weighted", "primary",
                   y, oof_w$rf, fold_rf, k),
    .ml_metric_row("gbm", "Gradient Boosting", "class_weighted", "primary",
                   y, oof_w$gbm, fold_gb, k),
    .ml_metric_row("ensemble", "Ensemble (mean of RF & GBM)", "class_weighted", "primary",
                   y, p_ens_w, fold_en, k)
  )
  fold_tbl <- dplyr::bind_rows(
    .ml_fold_rows("rf", y, oof_w$rf, folds),
    .ml_fold_rows("gbm", y, oof_w$gbm, folds),
    .ml_fold_rows("ensemble", y, p_ens_w, folds)
  )

  cv_tbl <- tibble::tibble(
    sports_car = y, fold = folds,
    p_rf = oof_w$rf, p_gbm = oof_w$gbm, p_ensemble = p_ens_w
  )

  # ---- 5 折 CV：未加权敏感性分析 ----
  oof_u <- NULL
  if (isTRUE(include_unweighted)) {
    oof_u <- .ml_cv_oof(dat, folds, k, seed, "unweighted")
    p_ens_u <- (oof_u$rf + oof_u$gbm) / 2
    fold_rf_u <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], oof_u$rf[folds == kk]), numeric(1))
    fold_gb_u <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], oof_u$gbm[folds == kk]), numeric(1))
    fold_en_u <- vapply(seq_len(k), function(kk) .ml_auc(y[folds == kk], p_ens_u[folds == kk]), numeric(1))
    metrics <- dplyr::bind_rows(
      metrics,
      .ml_metric_row("rf_unweighted", "Random Forest (unweighted)", "unweighted", "sensitivity",
                     y, oof_u$rf, fold_rf_u, k),
      .ml_metric_row("gbm_unweighted", "Gradient Boosting (unweighted)", "unweighted", "sensitivity",
                     y, oof_u$gbm, fold_gb_u, k),
      .ml_metric_row("ensemble_unweighted", "Ensemble (unweighted)", "unweighted", "sensitivity",
                     y, p_ens_u, fold_en_u, k)
    )
    fold_tbl <- dplyr::bind_rows(
      fold_tbl,
      .ml_fold_rows("rf_unweighted", y, oof_u$rf, folds),
      .ml_fold_rows("gbm_unweighted", y, oof_u$gbm, folds),
      .ml_fold_rows("ensemble_unweighted", y, p_ens_u, folds)
    )
  }
  attr(metrics, "fold_metrics") <- fold_tbl

  # ---- 最终模型：全量 475 行拟合（主方案：类别加权）----
  full <- .ml_fit_models(dat, dat, seed = seed, weighting = "class_weighted",
                         importance = TRUE)
  models <- list(rf = full$rf, gbm = full$gbm)
  attr(models, "features") <- ML_FEATURES
  attr(models, "impute_medians") <- full$medians
  attr(models, "gbm_n_trees") <- ML_GBM_TREES
  attr(models, "weighting") <- "class_weighted"

  # ---- 特征重要性 ----
  imp_rf <- randomForest::importance(full$rf, type = 1)
  rf_raw <- if ("MeanDecreaseAccuracy" %in% colnames(imp_rf)) {
    imp_rf[, "MeanDecreaseAccuracy"]
  } else {
    rowMeans(imp_rf)
  }
  rf_raw <- as.numeric(rf_raw[ML_FEATURES]); names(rf_raw) <- ML_FEATURES
  imp_gb <- summary(full$gbm, plotit = FALSE)
  gb_raw <- as.numeric(imp_gb$rel.inf[match(ML_FEATURES, imp_gb$var)])
  names(gb_raw) <- ML_FEATURES

  rf_pct <- if (sum(rf_raw) > 0) 100 * rf_raw / sum(rf_raw) else rep(NA_real_, length(rf_raw))
  gb_pct <- if (sum(gb_raw) > 0) 100 * gb_raw / sum(gb_raw) else rep(NA_real_, length(gb_raw))
  importance <- tibble::tibble(
    feature = ML_FEATURES,
    label = unname(ML_FEATURE_LABELS[ML_FEATURES]),
    rf_mda = rf_raw,
    gbm_relinf = gb_raw,
    rf_pct = as.numeric(rf_pct),
    gbm_pct = as.numeric(gb_pct),
    mean_pct = as.numeric((rf_pct + gb_pct) / 2)
  ) %>%
    dplyr::arrange(dplyr::desc(.data$mean_pct)) %>%
    dplyr::mutate(rank = dplyr::row_number()) %>%
    dplyr::select("rank", dplyr::everything())

  # ---- 分布漂移（需自有 38 辆车；未传入则尝试读取派生 CSV）----
  if (is.null(cars)) {
    cars <- tryCatch({
      pth <- file.path(CFG$paths$derived, "our_cars.csv")
      if (file.exists(pth)) readr::read_csv(pth, show_col_types = FALSE) else load_our_cars(verbose = FALSE)
    }, error = function(e) NULL)
  }
  drift <- if (!is.null(cars)) compute_drift(dat, cars) else NULL

  settings <- list(
    seed = seed, cv_folds = k, features = ML_FEATURES,
    outcome = "sports_car (0/1)",
    threshold = ML_THRESHOLD,
    missing = "median imputation estimated within each training fold (spup: 24/475 missing)",
    weighting = list(
      primary = "class-weighted: RF classwt = c(1, n_neg/n_pos); GBM inverse-frequency weights (equal total weight per class)",
      sensitivity = "unweighted (natural prevalence)"
    ),
    rf = list(ntree = ML_RF_NTREE, mtry = ML_RF_MTRY,
              classwt = "c(1, n_neg/n_pos)", importance = "MeanDecreaseAccuracy (type=1)"),
    gbm = list(n_trees = ML_GBM_TREES, shrinkage = ML_GBM_SHRINKAGE,
               interaction_depth = ML_GBM_DEPTH, n_minobsinnode = ML_GBM_MINOBSS,
               bag_fraction = ML_GBM_BAG, distribution = "bernoulli"),
    caveat = paste(
      "p_sportscar is an external prior only, not ground truth.",
      "Severe covariate drift exists between the 1980s SportsCars training set",
      "and our 2010s+ cars; predictions are extrapolations.",
      "For our 38 cars, all p >= 0.87 (median 0.995; 38/38 >= 0.5): the probability",
      "scale is saturated, so the score must NOT be used for within-sample ranking",
      "or threshold classification."
    ),
    usage_note = paste(
      "仅作外部先验参考，不可用于本样本内排序或阈值分类。",
      "External prior reference only; NOT for within-sample ranking or threshold classification.",
      "On our 38 cars p_sportscar is saturated (all 38 >= 0.87; 38/38 >= 0.5; 0.5 threshold labels every car",
      "as sportscar, specificity = 0). Within-sample AUC ~0.79 and ARI 0.11-0.16 are only",
      "moderate, concept-mismatched rank agreement and do not support grading."
    )
  )

  out <- list(
    models = models,
    metrics = metrics,
    importance = importance,
    drift = drift,
    usage_note = settings$usage_note,
    cv = list(primary = cv_tbl,
              unweighted = if (!is.null(oof_u)) tibble::tibble(
                sports_car = y, fold = folds, p_rf = oof_u$rf,
                p_gbm = oof_u$gbm, p_ensemble = (oof_u$rf + oof_u$gbm) / 2
              ) else NULL),
    folds = folds,
    settings = settings
  )

  if (verbose) {
    .log("5 折分层 CV 完成（n = ", length(y), "，正类 ", sum(y == 1L),
         "，负类 ", sum(y == 0L), "，", k, " 折）")
    m <- metrics %>%
      dplyr::filter(.data$role == "primary") %>%
      dplyr::select("model", "auc", "accuracy", "sensitivity", "specificity")
    print(as.data.frame(m), row.names = FALSE, digits = 4)
    .log("特征重要性（平均归一化 %，Top 3）：",
         paste(head(importance$label, 3), collapse = " > "))
  }
  out
}

# ---------------------------------------------------------------------
# 6. predict_sportscar() — 对自有 38 辆车输出外部先验概率
# ---------------------------------------------------------------------
predict_sportscar <- function(models, cars) {
  if (!is.data.frame(cars)) stop("cars 必须是 data.frame / tibble")

  # 兼容：传入 fit 整体（含 $models）或直接传入 list(rf=, gbm=)
  if (is.null(models$rf) && !is.null(models$models)) {
    fit_obj <- models
    mdl <- models$models
  } else {
    fit_obj <- NULL
    mdl <- models
  }
  if (is.null(mdl$rf) || is.null(mdl$gbm)) {
    stop("models 必须包含 rf 与 gbm（fit_sportscar_models() 的返回值或其 $models）")
  }

  feats <- attr(mdl, "features")
  if (is.null(feats)) feats <- if (!is.null(fit_obj$features)) fit_obj$features else ML_FEATURES
  meds <- attr(mdl, "impute_medians")
  if (is.null(meds)) meds <- if (!is.null(fit_obj$impute_medians)) fit_obj$impute_medians else NULL
  n_trees <- attr(mdl, "gbm_n_trees")
  if (is.null(n_trees)) n_trees <- if (!is.null(fit_obj$gbm_n_trees)) fit_obj$gbm_n_trees else ML_GBM_TREES

  X <- .as_ml_features(cars)
  miss <- setdiff(feats, names(X))
  if (length(miss)) stop("cars 缺少特征：", paste(miss, collapse = ", "))
  X <- X[, feats, drop = FALSE]

  for (v in feats) {
    if (anyNA(X[[v]])) {
      if (is.null(meds) || is.na(meds[v])) {
        stop("cars 的 ", v, " 存在缺失，且模型没有可用的插补中位数")
      }
      X[[v]][is.na(X[[v]])] <- meds[[v]]
    }
  }

  pr <- predict(mdl$rf, newdata = X, type = "prob")
  p_rf <- if ("1" %in% colnames(pr)) pr[, "1"] else pr[, ncol(pr)]
  p_gb <- predict(mdl$gbm, newdata = X, n.trees = n_trees, type = "response")

  model_col <- if ("Model" %in% names(cars)) {
    as.character(cars$Model)
  } else if ("model" %in% names(cars)) {
    as.character(cars$model)
  } else {
    as.character(seq_len(nrow(cars)))
  }

  out <- tibble::tibble(
    Model = model_col,
    p_sportscar_rf = as.numeric(p_rf),
    p_sportscar_gbm = as.numeric(p_gb),
    p_sportscar_ens = (as.numeric(p_rf) + as.numeric(p_gb)) / 2
  )
  attr(out, "usage_note") <- sprintf(
    paste0(
      "External prior reference only; NOT for within-sample ranking or threshold classification. ",
      "%d/%d cars have p_ens >= 0.87 and %d/%d >= 0.5 (probability scale saturated); ",
      "trained on 1980s SportsCars, severe covariate drift to our modern cars."
    ),
    sum(out$p_sportscar_ens >= 0.87), nrow(out),
    sum(out$p_sportscar_ens >= 0.5), nrow(out)
  )
  out
}

# ---------------------------------------------------------------------
# 7. validate_against_our_labels() — 与自有 level / category 的一致性
# ---------------------------------------------------------------------
# 返回 3 行（model = rf / gbm / ensemble）× 35 列 tibble。关键列含义：
#   auc                    : 以 level 映射的 y_super（S/G=1，A/B/C/D=0）为金标准，p 的 ROC AUC
#   threshold              : 混淆矩阵所用阈值（0.5）
#   tp / fn / tn / fp      : 阈值 0.5 下的混淆矩阵计数
#   accuracy / sensitivity / specificity / precision / f1 : 由上述混淆矩阵计算
#   ari                    : 把 p 分成 3 个等频箱（分位切点）后与 category 的调整兰德指数
#   ari_bin2_median        : p 按中位数二分 vs category 的 ARI
#   ari_bin2_thr           : p >= threshold 二分 vs category 的 ARI（本数据全部为 1 箱，故 = 0）
#   spearman_rho           : p 与 y_super 的 Spearman 相关（排序一致性）
#   p_* / n_p_ge_*         : 该模型 38 个 p 的分布摘要（min/q25/median/mean/q75/max、>=0.9/0.99 个数）
#   p_mean_supercar 等     : 按 y_super 分组的 p 均值/中位数
#   ari_binning            : ari 列的分箱定义
# attr(out,"by_level") / attr(out,"by_category") 给出分组 p 摘要；attr(out,"caveat") 为使用警示。
validate_against_our_labels <- function(pred, cars, threshold = ML_THRESHOLD) {
  need_pred <- c("p_sportscar_rf", "p_sportscar_gbm", "p_sportscar_ens")
  miss <- setdiff(need_pred, names(pred))
  if (length(miss)) stop("pred 缺少列：", paste(miss, collapse = ", "))
  if (!all(c("level", "category") %in% names(cars))) stop("cars 必须包含 level 与 category")

  # 对齐（优先按 Model；否则要求行数一致并按行序）
  if ("Model" %in% names(pred) && "Model" %in% names(cars)) {
    idx <- match(as.character(cars$Model), as.character(pred$Model))
    if (anyNA(idx)) {
      stop("pred 与 cars 的 Model 不能一一匹配：",
           paste(cars$Model[is.na(idx)], collapse = ", "))
    }
    pr <- pred[idx, , drop = FALSE]
  } else if (nrow(pred) == nrow(cars)) {
    warning("pred / cars 缺少 Model，按行序对齐")
    pr <- pred
  } else {
    stop("pred 与 cars 行数不一致，且缺少 Model 无法对齐")
  }

  lev <- as.character(cars$level)
  if (!all(lev %in% c("A", "B", "C", "D", "S", "G"))) {
    stop("level 只能为 A/B/C/D/S/G；发现：", paste(setdiff(unique(lev), c("A", "B", "C", "D", "S", "G")), collapse = ", "))
  }
  y_super <- as.integer(lev %in% c("S", "G"))   # A/B/C/D = 非超跑；S/G = 超跑
  y_cat <- as.character(cars$category)
  if (!all(y_cat %in% c("Performance_Car", "Supercar"))) {
    stop("category 只能为 Performance_Car / Supercar")
  }
  if (!identical(y_super == 1L, y_cat == "Supercar")) {
    warning("level 映射的二分类与 category 不一致；AUC 用 level，ARI 用 category")
  }

  specs <- list(
    list(model = "rf", col = "p_sportscar_rf", label = "Random Forest"),
    list(model = "gbm", col = "p_sportscar_gbm", label = "Gradient Boosting"),
    list(model = "ensemble", col = "p_sportscar_ens", label = "Ensemble (mean)")
  )

  rows <- lapply(specs, function(sp) {
    p <- as.numeric(pr[[sp$col]])
    cm <- .ml_confusion(y_super, p, threshold)
    n <- length(y_super)
    prec <- if ((cm$tp + cm$fp) > 0) cm$tp / (cm$tp + cm$fp) else NA_real_
    sens <- if ((cm$tp + cm$fn) > 0) cm$tp / (cm$tp + cm$fn) else NA_real_
    f1 <- if (!is.na(prec) && !is.na(sens) && (prec + sens) > 0) 2 * prec * sens / (prec + sens) else NA_real_
    ci <- .ml_auc_ci(y_super, p)
    q <- as.numeric(stats::quantile(p, c(.25, .50, .75), na.rm = TRUE, names = FALSE, type = 7))

    tibble::tibble(
      model = sp$model,
      n = n,
      n_supercar = sum(y_super == 1L),
      n_nonsupercar = sum(y_super == 0L),
      p_min = min(p, na.rm = TRUE),
      p_q25 = q[1],
      p_median = q[2],
      p_mean = mean(p, na.rm = TRUE),
      p_q75 = q[3],
      p_max = max(p, na.rm = TRUE),
      n_pred_positive = sum(p >= threshold, na.rm = TRUE),
      n_p_ge_0.9 = sum(p >= 0.9, na.rm = TRUE),
      n_p_ge_0.99 = sum(p >= 0.99, na.rm = TRUE),
      p_mean_supercar = mean(p[y_super == 1L], na.rm = TRUE),
      p_mean_nonsupercar = mean(p[y_super == 0L], na.rm = TRUE),
      p_median_supercar = stats::median(p[y_super == 1L], na.rm = TRUE),
      p_median_nonsupercar = stats::median(p[y_super == 0L], na.rm = TRUE),
      auc = .ml_auc(y_super, p),
      auc_ci_low = ci[1],
      auc_ci_high = ci[2],
      threshold = threshold,
      tp = cm$tp, fn = cm$fn, tn = cm$tn, fp = cm$fp,
      accuracy = (cm$tp + cm$tn) / n,
      sensitivity = sens,
      specificity = if ((cm$tn + cm$fp) > 0) cm$tn / (cm$tn + cm$fp) else NA_real_,
      precision = prec,
      f1 = f1,
      ari = .ml_ari(.ml_equal_freq_bins(p, 3L), y_cat),
      ari_bin2_median = .ml_ari(.ml_equal_freq_bins(p, 2L), y_cat),
      ari_bin2_thr = .ml_ari(as.integer(p >= threshold), y_cat),
      spearman_rho = suppressWarnings(stats::cor(p, y_super, method = "spearman")),
      ari_binning = "3 equal-frequency bins (quantiles) of p vs category"
    )
  })
  out <- dplyr::bind_rows(rows)

  # 分组摘要（供报告使用；不强塞进主表）
  base <- cars %>%
    dplyr::transmute(
      level = .data$level, category = .data$category,
      p = as.numeric(pr$p_sportscar_ens)
    )
  attr(out, "by_level") <- base %>%
    dplyr::group_by(.data$level) %>%
    dplyr::summarise(n = dplyr::n(), p_mean = mean(.data$p), p_median = stats::median(.data$p),
                     p_min = min(.data$p), p_max = max(.data$p), .groups = "drop") %>%
    dplyr::arrange(.data$level)
  attr(out, "by_category") <- base %>%
    dplyr::group_by(.data$category) %>%
    dplyr::summarise(n = dplyr::n(), p_mean = mean(.data$p), p_median = stats::median(.data$p),
                     p_min = min(.data$p), p_max = max(.data$p), .groups = "drop") %>%
    dplyr::arrange(.data$category)
  attr(out, "level_map") <- c(A = "non-supercar", B = "non-supercar", C = "non-supercar",
                              D = "non-supercar", S = "supercar", G = "supercar")
  attr(out, "caveat") <- paste(
    "External prior consistency check only: p_sportscar comes from a 1980s SportsCars",
    "classifier applied to modern cars with severe covariate drift. The probability scale is",
    "saturated: all 38 p >= 0.87 and 38/38 >= 0.5, so threshold 0.5 labels every car as sportscar",
    "(specificity 0 vs our platform-based category). AUC ~0.79 / ARI 0.11-0.16 reflect only",
    "moderate, concept-mismatched rank agreement. NOT for within-sample ranking or as a grading rule."
  )
  attr(out, "usage_note") <- paste(
    "仅作外部先验参考，不可用于本样本内排序或阈值分类。",
    "External prior only; NOT for within-sample ranking or threshold classification",
    "(p saturated: 38/38 >= 0.87; 38/38 >= 0.5; 0.5 threshold -> all sportscar, specificity 0)."
  )
  out
}

# ---------------------------------------------------------------------
# 8. 绘图（最多 3 张 ml_*.png）
# ---------------------------------------------------------------------
.ml_roc_curve <- function(y, p) {
  ok <- !is.na(y) & !is.na(p)
  y <- y[ok]; p <- p[ok]
  thrs <- sort(unique(p), decreasing = TRUE)
  tpr <- c(0); fpr <- c(0)
  for (t in thrs) {
    pred <- p >= t
    tpr <- c(tpr, if (any(y == 1L)) mean(pred[y == 1L]) else NA_real_)
    fpr <- c(fpr, if (any(y == 0L)) mean(pred[y == 0L]) else NA_real_)
  }
  data.frame(fpr = fpr, tpr = tpr, threshold = c(Inf, thrs))
}

.plot_ml_roc <- function(fit, path) {
  oof <- fit$cv$primary
  specs <- list(
    list(model = "rf", col = "p_rf", label = "Random Forest", color = "#2E86AB"),
    list(model = "gbm", col = "p_gbm", label = "Gradient Boosting", color = "#A23B72"),
    list(model = "ensemble", col = "p_ensemble", label = "Ensemble", color = "#F18F01")
  )
  curves <- dplyr::bind_rows(lapply(specs, function(sp) {
    d <- .ml_roc_curve(oof$sports_car, oof[[sp$col]])
    d$model <- sp$label
    d$auc <- .ml_auc(oof$sports_car, oof[[sp$col]])
    d
  }))
  labs_vec <- setNames(
    sprintf("%s (AUC = %.3f)", curves$model[!duplicated(curves$model)],
            curves$auc[!duplicated(curves$model)]),
    curves$model[!duplicated(curves$model)]
  )
  cols <- setNames(
    vapply(specs, `[[`, character(1), "color"),
    vapply(specs, `[[`, character(1), "label")
  )
  curves$model <- factor(curves$model, levels = names(labs_vec))

  p <- ggplot(curves, aes(x = .data$fpr, y = .data$tpr, colour = .data$model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey65", linewidth = 0.4) +
    geom_path(linewidth = 0.8) +
    scale_colour_manual(values = cols, labels = labs_vec, name = NULL) +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    labs(
      title = "5-fold CV ROC — SportsCars external labels",
      subtitle = "Pooled OOF predictions, n = 475 (15.2% positive); class-weighted models",
      x = "False positive rate (1 - specificity)",
      y = "True positive rate (sensitivity)"
    ) +
    theme(legend.position = "bottom")
  ggplot2::ggsave(path, plot = p, width = 8.6, height = 6.4, dpi = 150, bg = "white")
  invisible(path)
}

.plot_ml_importance <- function(fit, path) {
  imp <- fit$importance
  long <- imp %>%
    dplyr::select("feature", "label", "rf_pct", "gbm_pct") %>%
    tidyr::pivot_longer(c("rf_pct", "gbm_pct"), names_to = "model", values_to = "pct") %>%
    dplyr::mutate(model = factor(
      .data$model,
      levels = c("rf_pct", "gbm_pct"),
      labels = c("Random Forest (permutation MDA)", "GBM (relative influence)")
    ))
  long$label <- factor(
    as.character(long$label),
    levels = as.character(imp$label[order(imp$mean_pct)])
  )

  p <- ggplot(long, aes(x = .data$label, y = .data$pct, fill = .data$model)) +
    geom_col(position = position_dodge(width = 0.78), width = 0.68) +
    geom_text(
      aes(label = sprintf("%.1f", .data$pct)),
      position = position_dodge(width = 0.78), hjust = -0.12, size = 2.8
    ) +
    coord_flip() +
    scale_fill_manual(values = c("#2E86AB", "#F18F01"), name = NULL) +
    scale_y_continuous(limits = c(0, max(long$pct, na.rm = TRUE) * 1.22),
                       expand = expansion(mult = c(0, 0.01))) +
    labs(
      title = "What separates sportscars? Feature importance (external model)",
      subtitle = paste0(
        "Each model normalised to sum to 100%\n",
        "RF = permutation mean decrease in accuracy; GBM = relative influence"
      ),
      x = NULL, y = "Normalised importance (%)"
    ) +
    theme(legend.position = "bottom", panel.grid.major.y = element_blank())
  ggplot2::ggsave(path, plot = p, width = 8.8, height = 5.7, dpi = 150, bg = "white")
  invisible(path)
}

.plot_ml_drift <- function(train, cars, drift, path) {
  Xtr <- as.data.frame(train[ML_FEATURES])
  Xo <- .as_ml_features(cars)
  long <- dplyr::bind_rows(lapply(ML_FEATURES, function(v) {
    dplyr::bind_rows(
      tibble::tibble(feature = v, group_id = "train",
                     value = as.numeric(Xtr[[v]][!is.na(Xtr[[v]])])),
      tibble::tibble(feature = v, group_id = "ours",
                     value = as.numeric(Xo[[v]][!is.na(Xo[[v]])]))
    )
  }))
  long$group <- factor(long$group_id, levels = c("train", "ours"),
                       labels = c("Training SportsCars (n = 475)", "Our cars (n = 38)"))
  panel_lab <- setNames(
    sprintf("%s\nSMD = %.2f | KS = %.2f",
            drift$label, drift$smd, drift$ks_d),
    drift$feature
  )
  long$panel <- factor(panel_lab[long$feature], levels = unname(panel_lab[ML_FEATURES]))
  ours_lab <- "Our cars (n = 38)"

  p <- ggplot(long, aes(x = .data$group, y = .data$value)) +
    geom_boxplot(aes(fill = .data$group), width = 0.52, alpha = 0.7,
                 outlier.size = 0.7, outlier.alpha = 0.25, outlier.colour = "grey35",
                 linewidth = 0.3, na.rm = TRUE) +
    geom_jitter(
      data = long %>% dplyr::filter(.data$group == ours_lab),
      aes(colour = .data$group), width = 0.11, height = 0, size = 1.1, alpha = 0.55,
      na.rm = TRUE
    ) +
    facet_wrap(~panel, scales = "free_y", ncol = 2) +
    scale_fill_manual(values = c("#9AA5B1", "#2E86AB")) +
    scale_colour_manual(values = c("#123F57")) +
    labs(
      title = "Covariate drift: SportsCars training data vs our 38 cars",
      subtitle = paste0(
        "Box = median/IQR (whiskers 1.5 x IQR, training outliers small grey dots); ",
        "dots = our 38 cars.\nSMD = standardised mean difference (ours - training); ",
        "KS = two-sample Kolmogorov-Smirnov distance. All six features are heavily shifted."
      ),
      x = NULL, y = NULL
    ) +
    theme(
      legend.position = "none",
      strip.text = element_text(size = 8.3, face = "bold", lineheight = 1.05),
      panel.spacing = grid::unit(0.9, "lines"),
      plot.subtitle = element_text(size = 9, lineheight = 1.15)
    )
  ggplot2::ggsave(path, plot = p, width = 10, height = 7.4, dpi = 150, bg = "white")
  invisible(path)
}

# ---------------------------------------------------------------------
# 9. run_ml_grade() — 端到端执行与落盘
# ---------------------------------------------------------------------
run_ml_grade <- function(write = TRUE, verbose = TRUE) {
  sportscars <- load_sportscars(verbose = verbose)
  cars <- load_our_cars(verbose = FALSE)

  fit <- fit_sportscar_models(sportscars, cars = cars, verbose = verbose)
  pred <- predict_sportscar(fit, cars)
  validation <- validate_against_our_labels(pred, cars)
  drift <- fit$drift

  files <- character(0)
  if (isTRUE(write)) {
    metrics_path <- file.path(CFG$paths$tables, "ml_model_metrics.csv")
    pred_path <- file.path(CFG$paths$tables, "ml_predictions.csv")
    drift_path <- file.path(CFG$paths$tables, "ml_drift.csv")
    validation_path <- file.path(CFG$paths$tables, "ml_validation.csv")
    # 落盘保留 6 位小数（返回对象仍为全精度）
    metrics_out <- dplyr::mutate(fit$metrics, dplyr::across(where(is.numeric), ~ round(.x, 6)))
    pred_out <- dplyr::mutate(pred, dplyr::across(where(is.numeric), ~ round(.x, 6)))
    drift_out <- dplyr::mutate(drift, dplyr::across(where(is.numeric), ~ round(.x, 6)))
    validation_out <- dplyr::mutate(validation, dplyr::across(where(is.numeric), ~ round(.x, 6)))
    # 用 base write.csv：6 位小数能写成干净的 0.992562，而 readr 会把某些
    # round() 结果写成 0.99256200000000006；fileEncoding="UTF-8" 不带 BOM。
    utils::write.csv(metrics_out, metrics_path, row.names = FALSE, na = "",
                     fileEncoding = "UTF-8")
    utils::write.csv(pred_out, pred_path, row.names = FALSE, na = "",
                     fileEncoding = "UTF-8")
    utils::write.csv(drift_out, drift_path, row.names = FALSE, na = "",
                     fileEncoding = "UTF-8")
    utils::write.csv(validation_out, validation_path, row.names = FALSE, na = "",
                     fileEncoding = "UTF-8")
    files <- c(files, metrics_path, pred_path, drift_path, validation_path)

    fig_roc <- file.path(CFG$paths$figures, "ml_cv_roc.png")
    fig_imp <- file.path(CFG$paths$figures, "ml_importance.png")
    fig_drf <- file.path(CFG$paths$figures, "ml_drift.png")
    .plot_ml_roc(fit, fig_roc)
    .plot_ml_importance(fit, fig_imp)
    .plot_ml_drift(sportscars, cars, drift, fig_drf)
    files <- c(files, fig_roc, fig_imp, fig_drf)
    .log("已写出：", paste(basename(files), collapse = "、"))
  }

  by_level <- attr(validation, "by_level")
  by_category <- attr(validation, "by_category")

  if (verbose) {
    cat("\n================ 分布漂移（训练集 n=475 vs 自有 n=38） ================\n")
    print(as.data.frame(
      drift %>% dplyr::select("feature", "mean_train", "mean_ours",
                              "smd", "ks_d", "pct_ours_above_train_p95",
                              "pct_ours_below_train_p05")
    ), row.names = FALSE, digits = 3)

    cat("\n================ 自有 38 辆车的外部先验概率 ================\n")
    cat("p_sportscar_ens：min =", sprintf("%.4f", min(pred$p_sportscar_ens)),
        "，Q1 =", sprintf("%.4f", stats::quantile(pred$p_sportscar_ens, .25)),
        "，median =", sprintf("%.4f", stats::median(pred$p_sportscar_ens)),
        "，mean =", sprintf("%.4f", mean(pred$p_sportscar_ens)),
        "，max =", sprintf("%.4f", max(pred$p_sportscar_ens)), "\n")
    cat(">= 0.5:", sum(pred$p_sportscar_ens >= 0.5), "/ 38；>= 0.9:",
        sum(pred$p_sportscar_ens >= 0.9), "/ 38；>= 0.99:",
        sum(pred$p_sportscar_ens >= 0.99), "/ 38\n")
    cat("\n按 category：\n"); print(as.data.frame(by_category), row.names = FALSE, digits = 4)
    cat("\n按 level：\n"); print(as.data.frame(by_level), row.names = FALSE, digits = 4)

    cat("\n================ 与自有 level/category 的一致性检验 ================\n")
    print(as.data.frame(
      validation %>% dplyr::select("model", "auc", "accuracy", "sensitivity",
                                   "specificity", "tp", "fn", "tn", "fp",
                                   "ari", "ari_bin2_median", "ari_bin2_thr",
                                   "spearman_rho")
    ), row.names = FALSE, digits = 4)
    cat("\n注意：p_sportscar 为外部先验参考，不是真值；38/38 辆 p_ens >= 0.87（中位 0.995），",
        "概率饱和；0.5 阈值下全部判为 sportscar（特异度=0）。\n",
        "AUC / ARI 仅反映排序一致性（中等，且口径错位），不可用于本样本内排序或阈值分级。\n")
    cat("ARI = 等频三分箱 vs category；ari_bin2_median = 等频二分；ari_bin2_thr = p >= 0.5 二分。\n")
  }

  out <- list(
    fit = fit,
    predictions = pred,
    validation = validation,
    drift = drift,
    by_level = by_level,
    by_category = by_category,
    files = files
  )
  invisible(out)
}

# ---------------------------------------------------------------------
# 10. 直接运行 Rscript R/07_ml_grade.R 时执行端到端流程
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .ml_result <- run_ml_grade(write = TRUE, verbose = TRUE)
}
