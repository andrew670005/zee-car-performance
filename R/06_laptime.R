# =====================================================================
# 06_laptime.R — 赛道圈速预测建模
# ---------------------------------------------------------------------
# 目标：利用外部车辆性能库（geoffmyers/car-performance-comparison, GPL-3.0）
#       为 38 辆自有车分别预测 Nürburgring / Top Gear / Lightning Lap 圈速。
#
# 方法要点（详见输出与 meta）：
#   1. 三个目标分别建模，绝不合成“综合圈速”；
#   2. 外部圈速列已探查：均为纯秒数 numeric，无 "m:ss.s" 或单位后缀；
#   3. 特征缺失极严重（完整案例仅 73/149/61）。先做“同厂商+同车型名、
#      最近年份”的规格回填（仅使用特征，不使用目标值），完整案例提升到
#      129/213/148；剩余缺失行整行丢弃并计数，不做目标值插补；
#   4. 5 折 × 5 次重复交叉验证（分层），报告 out-of-fold RMSE/MAE/R2/Spearman；
#   5. 候选算法：randomForest、mgcv::gam、线性回归；按平均 CV RMSE 选最优；
#   6. 不确定性：ranger 分位数回归森林（5%–95%，名义 90% 预测区间），
#      并报告 CV 经验覆盖率；
#   7. 外推：逐目标比较 38 辆自有车与训练集各特征 min/max；
#      另给出标准化特征空间的最近邻距离（novelty），作为补充风险诊断；
#   8. 特征重要性：对选中模型做 “held-out permutation importance”
#      （在 CV 测试折上置换单个特征，记录 RMSE 平均增量，单位秒）。
#
# 注意：自有 38 辆车没有 year 字段；year 保留在 train 中供审计，
#       但不进入预测模型（否则需要对自有车虚构年份）。
# =====================================================================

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

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(ggplot2)
  library(randomForest)
  library(ranger)
  library(mgcv)
})

# --- 1. 常量 / 口径 ---------------------------------------------------
LT_TARGETS <- CFG$laptime$targets

LT_LABELS <- c(
  nurburgring_lap_sec = "Nurburgring",
  top_gear_lap_sec    = "Top Gear",
  lightning_lap_sec   = "Lightning Lap"
)

LT_PREFIX <- c(
  nurburgring_lap_sec = "nurburgring",
  top_gear_lap_sec    = "topgear",
  lightning_lap_sec   = "lightning"
)

LT_ALGORITHMS <- c("randomForest", "GAM", "LM")

# 预测变量：hp, torque(Nm), maxsp(km/h), spup(0-100 s), weight(kg), ratio=hp/weight,
#           drivetrain(AWD/RWD/FWD)。year 不进入模型（自有数据没有年份）。
LT_PREDICTORS <- c("hp", "torque", "maxsp", "spup", "weight", "ratio", "drivetrain")
LT_CONTINUOUS <- c("hp", "torque", "maxsp", "spup", "weight", "ratio")

# 特征异常阈值（仅作用于“已观测”值，物理/数据错误级别；异常行整行丢弃）
LT_FEATURE_LIMITS <- list(
  hp     = c(40, 2000),     # hp
  torque = c(50, 2500),     # Nm
  weight = c(363, 3856),    # kg（约 800–8500 lb）
  spup   = c(1.5, 30),      # s
  maxsp  = c(80, 500)       # km/h
)

LT_INTERVAL_LEVEL <- 0.90
LT_CV_REPEATS <- 5L
LT_N_PERM <- 3L

# 由 form 映射到外部库的 drivetrain 三联（外部只有驱动轮信息，无中置/前置之分）
LT_FORM_TO_DRIVETRAIN <- c(all = "AWD", fr = "RWD", mr = "RWD", ff = "FWD")

# --- 2. 解析与通用工具 -----------------------------------------------
.lt_is_target <- function(x) {
  x %in% LT_TARGETS
}

#' 解析圈速为秒。数据探查结果为纯 numeric 秒；同时兼容 "7:32.5" 与 "452.3 s" 之类文本。
.lt_parse_lap_sec <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  s <- trimws(as.character(x))
  s <- stringr::str_replace(s, "(?i)\\s*(seconds?|secs?|s)$", "")
  out <- suppressWarnings(as.numeric(s))
  idx <- is.na(out) & !is.na(s) & grepl("^\\d{1,2}:\\d{1,2}(\\.\\d+)?$", s)
  if (any(idx)) {
    parts <- strsplit(s[idx], ":", fixed = TRUE)
    out[idx] <- vapply(parts, function(p) as.numeric(p[1]) * 60 + as.numeric(p[2]), numeric(1))
  }
  out
}

#' 解析扭矩字符串（"462 lb-ft"）并换算为 Nm；兼容 "xxx Nm" 与纯数字（按 lb-ft 处理）。
.lt_parse_torque <- function(x, lbft_to_nm = CFG$units$lbft_to_nm) {
  if (is.numeric(x)) {
    return(list(value = as.numeric(x) * lbft_to_nm,
                n_nonmissing = sum(!is.na(x)), n_fail = 0L,
                format = c(numeric_assumed_lbft = sum(!is.na(x)))))
  }
  s <- tolower(trimws(as.character(x)))
  unit <- dplyr::case_when(
    grepl("n[\u00b7.]?m", s) ~ "Nm",
    grepl("lb[-. ]?ft", s)   ~ "lb-ft",
    TRUE                     ~ "unitless"
  )
  unit[is.na(x) | !nzchar(s)] <- NA_character_
  num <- suppressWarnings(readr::parse_number(s))
  val <- dplyr::case_when(
    unit == "Nm"      ~ num,
    unit == "lb-ft"   ~ num * lbft_to_nm,
    unit == "unitless" ~ num * lbft_to_nm,
    TRUE ~ NA_real_
  )
  val[is.na(x) | !nzchar(s)] <- NA_real_
  n_fail <- sum(!is.na(x) & nzchar(s) & is.na(num))
  fmt <- table(unit, useNA = "ifany")
  list(value = val, n_nonmissing = sum(!is.na(x) & nzchar(s)),
       n_fail = as.integer(n_fail), format = fmt)
}

.lt_flag_bad_features <- function(df) {
  flags <- list(
    hp     = !is.na(df$hp)     & (df$hp     < LT_FEATURE_LIMITS$hp[1]     | df$hp     > LT_FEATURE_LIMITS$hp[2]),
    torque = !is.na(df$torque) & (df$torque < LT_FEATURE_LIMITS$torque[1] | df$torque > LT_FEATURE_LIMITS$torque[2]),
    weight = !is.na(df$weight) & (df$weight < LT_FEATURE_LIMITS$weight[1] | df$weight > LT_FEATURE_LIMITS$weight[2]),
    spup   = !is.na(df$spup)   & (df$spup   < LT_FEATURE_LIMITS$spup[1]   | df$spup   > LT_FEATURE_LIMITS$spup[2]),
    maxsp  = !is.na(df$maxsp)  & (df$maxsp  < LT_FEATURE_LIMITS$maxsp[1]  | df$maxsp  > LT_FEATURE_LIMITS$maxsp[2])
  )
  Reduce(`|`, flags)
}

#' 分层 K 折：按目标值排序后循环分配，保证每折覆盖目标值全域。
.lt_make_folds <- function(y, k = CFG$laptime$cv_folds, seed = CFG$laptime$seed) {
  n <- length(y)
  set.seed(seed)
  ord <- order(y, runif(n))
  f <- integer(n)
  f[ord] <- rep(seq_len(k), times = ceiling(n / k))[seq_len(n)]
  f
}

.lt_metrics <- function(y, yhat) {
  ok <- is.finite(y) & is.finite(yhat)
  y <- y[ok]; yhat <- yhat[ok]
  c(
    rmse = sqrt(mean((y - yhat)^2)),
    mae  = mean(abs(y - yhat)),
    r2   = 1 - sum((y - yhat)^2) / sum((y - mean(y))^2),
    spearman = suppressWarnings(cor(y, yhat, method = "spearman")),
    mape_pct = mean(abs((y - yhat) / y)) * 100
  )
}

#' 检测 3×IQR 目标端离群点（只标记/记录，不擅自删除；主分析保留全部有效行）。
.lt_detect_target_outliers <- function(df, targets = LT_TARGETS) {
  out <- list()
  for (t in targets) {
    y <- df[[t]]; ok <- !is.na(y)
    if (sum(ok) < 8L) next
    q <- stats::quantile(y[ok], c(0.25, 0.75), names = FALSE)
    iqr <- q[2] - q[1]
    lo <- q[1] - 3 * iqr; hi <- q[2] + 3 * iqr
    flag <- ok & (y < lo | y > hi)
    if (any(flag)) {
      out[[t]] <- df[flag, c("car_id", "manufacturer", "model", "year", t), drop = FALSE] %>%
        mutate(lower_fence = lo, upper_fence = hi)
    }
  }
  out
}

#' 同厂商+同车型名、最近年份的规格回填（只填特征，不用目标值）。
#' 对每个缺失特征独立选择 donor：优先 |year差| 最小的 donor；同年 donor 取中位数。
.lt_backfill_from_siblings <- function(d, target_rows) {
  feats <- c("hp", "torque", "maxsp", "spup", "weight")
  donors <- d %>%
    filter(!is.na(manufacturer), !is.na(model)) %>%
    filter(!is.na(hp) | !is.na(torque) | !is.na(maxsp) | !is.na(spup) |
             !is.na(weight) | !is.na(drivetrain)) %>%
    mutate(key = paste(manufacturer, model, sep = "||"))
  donor_split <- split(donors, donors$key)

  s <- target_rows %>% mutate(key = paste(manufacturer, model, sep = "||"))
  fill_mat <- matrix(FALSE, nrow = nrow(s), ncol = length(feats) + 1L,
                     dimnames = list(NULL, c(feats, "drivetrain")))

  for (i in seq_len(nrow(s))) {
    dns <- donor_split[[s$key[i]]]
    if (is.null(dns) || nrow(dns) == 0L) next

    for (f in feats) {
      if (is.na(s[[f]][i])) {
        sub <- dns[!is.na(dns[[f]]), , drop = FALSE]
        if (nrow(sub) == 0L) next
        if (!is.na(s$year[i]) && any(!is.na(sub$year))) {
          dy <- abs(sub$year - s$year[i]); dy[is.na(dy)] <- Inf
          sub <- sub[dy == min(dy), , drop = FALSE]
        }
        s[[f]][i] <- stats::median(sub[[f]], na.rm = TRUE)
        fill_mat[i, f] <- TRUE
      }
    }

    if (is.na(s$drivetrain[i])) {
      sub <- dns[!is.na(dns$drivetrain), , drop = FALSE]
      if (nrow(sub) > 0L) {
        if (!is.na(s$year[i]) && any(!is.na(sub$year))) {
          dy <- abs(sub$year - s$year[i]); dy[is.na(dy)] <- Inf
          sub <- sub[dy == min(dy), , drop = FALSE]
        }
        s$drivetrain[i] <- names(sort(table(sub$drivetrain), decreasing = TRUE))[1]
        fill_mat[i, "drivetrain"] <- TRUE
      }
    }
  }

  for (f in c(feats, "drivetrain")) s[[paste0("fill_", f)]] <- fill_mat[, f]
  s$n_backfilled <- rowSums(fill_mat)

  list(data = s,
       fill_counts = colSums(fill_mat),
       n_rows_filled = sum(rowSums(fill_mat) > 0))
}

# --- 3. 数据加载 ------------------------------------------------------
#' 读取外部库、解析圈速/扭矩、异常过滤、同车型规格回填、构建训练表
#'
#' @param path 外部 CSV 路径
#' @param verbose 是否打印探查摘要
#' @return list(train = tibble, meta = list(...))
#'   train 列为：car_id, manufacturer, model, year, body_style,
#'   hp, torque, maxsp, spup, weight, ratio, drivetrain,
#'   fill_*（回填标记）, n_backfilled, 三个圈速目标（秒）。
load_laptime_data <- function(path = file.path(CFG$paths$external, "car-performance-data.csv"),
                              verbose = TRUE) {
  stopifnot(file.exists(path))
  raw <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
  n_raw <- nrow(raw)

  need <- c("car_id", "year", "manufacturer", "model", "body_style", "drivetrain",
            "power_hp", "torque", "curb_weight_lb", "0_100_kmh_sec", "top_speed_kmh",
            "sources", LT_TARGETS)
  miss <- setdiff(need, names(raw))
  if (length(miss) > 0L) stop("外部库缺少列：", paste(miss, collapse = ", "))

  meta <- list(
    source = normalizePath(path, winslash = "/", mustWork = FALSE),
    n_raw = n_raw,
    n_col_raw = ncol(raw),
    targets = LT_TARGETS,
    target_labels = LT_LABELS,
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    predictor_definition = "hp, torque(Nm), maxsp(km/h), spup(0-100 s), weight(kg), ratio=hp/weight, drivetrain(AWD/RWD/FWD)",
    year_note = "year 保留在 train 中供审计，但未进入模型（自有 38 辆车没有年份字段）。"
  )

  # 3.1 目标列格式探查 + 解析
  d <- raw %>% transmute(
    car_id = as.character(car_id),
    manufacturer = as.character(manufacturer),
    model = as.character(model),
    body_style = as.character(body_style),
    year = suppressWarnings(as.numeric(year)),
    sources = as.character(sources),
    hp = suppressWarnings(as.numeric(power_hp)),
    torque_raw = torque,
    maxsp = suppressWarnings(as.numeric(top_speed_kmh)),
    spup = suppressWarnings(as.numeric(`0_100_kmh_sec`)),
    weight = suppressWarnings(as.numeric(curb_weight_lb)) * CFG$units$lb_to_kg,
    drivetrain_raw = drivetrain
  )

  probe <- list()
  for (t in LT_TARGETS) {
    rawv <- raw[[t]]
    parsed <- .lt_parse_lap_sec(rawv)
    n_nonmiss <- sum(!is.na(rawv))
    n_fail <- sum(!is.na(rawv) & is.na(parsed))
    invalid <- !is.na(parsed) & (!is.finite(parsed) | parsed <= 0)
    n_invalid <- sum(invalid)
    parsed[invalid] <- NA_real_
    d[[t]] <- parsed

    finite <- parsed[!is.na(parsed)]
    probe[[t]] <- list(
      input_class = class(rawv)[1],
      n_nonmissing = n_nonmiss,
      n_unique = length(unique(rawv[!is.na(rawv)])),
      min = if (length(finite)) min(finite) else NA_real_,
      max = if (length(finite)) max(finite) else NA_real_,
      quantiles = if (length(finite)) round(stats::quantile(finite, c(0, .01, .05, .25, .5, .75, .95, .99, 1)), 2) else NULL,
      n_parse_fail = as.integer(n_fail),
      n_invalid = as.integer(n_invalid),
      sample_values = head(sort(unique(rawv[!is.na(rawv)])), 12)
    )
  }
  meta$lap_format_probe <- probe

  # 3.2 扭矩解析
  tq <- .lt_parse_torque(d$torque_raw)
  d$torque <- tq$value
  meta$torque_parse <- list(
    n_nonmissing = tq$n_nonmissing,
    n_fail = tq$n_fail,
    formats = tq$format,
    rule = "去掉 'lb-ft' 后缀，数值 x 1.3558179483314004 -> Nm"
  )

  # 3.3 驱动形式映射 (4WD/AWD -> AWD; RWD -> RWD; FWD -> FWD)
  d$drivetrain <- dplyr::case_when(
    d$drivetrain_raw %in% c("AWD", "4WD") ~ "AWD",
    d$drivetrain_raw == "RWD"             ~ "RWD",
    d$drivetrain_raw == "FWD"             ~ "FWD",
    TRUE                                  ~ NA_character_
  )
  meta$drivetrain_raw_counts <- table(d$drivetrain_raw, useNA = "ifany")

  # 3.4 年份清理（只保留合理范围；不用于模型）
  yr_bad <- !is.na(d$year) & (d$year < 1950 | d$year > 2026)
  meta$n_year_out_of_range <- sum(yr_bad)
  d$year[yr_bad] <- NA_real_

  # 3.5 有任意圈速的记录
  d$.has_target <- rowSums(!is.na(d[LT_TARGETS])) > 0
  meta$n_with_any_target <- sum(d$.has_target)
  meta$n_nonmissing_raw_by_target <- vapply(LT_TARGETS, function(t) sum(!is.na(d[[t]])), integer(1))

  # 3.6 特征异常（只针对有圈速的记录计数；全库坏行不进入 donor）
  d$.bad_feature <- .lt_flag_bad_features(d)
  bad_rows <- d %>%
    filter(.has_target, .bad_feature) %>%
    select(car_id, manufacturer, model, year, hp, torque, maxsp, spup, weight, all_of(LT_TARGETS))
  meta$n_bad_feature_rows <- nrow(bad_rows)
  meta$bad_feature_rows <- bad_rows
  meta$feature_limits <- LT_FEATURE_LIMITS
  d <- d %>% filter(!.bad_feature)

  meta$n_valid_by_target <- vapply(LT_TARGETS, function(t) sum(!is.na(d[[t]])), integer(1))

  # 3.7 目标端 3×IQR 离群点：只记录，不删除（灵敏度分析在拟合阶段报告）
  meta$target_outliers_detected <- .lt_detect_target_outliers(d %>% filter(.has_target), LT_TARGETS)
  meta$target_outlier_policy <- "3×IQR 仅标记；主训练集保留全部有效记录，剔除前后的 CV 指标在 metrics 的 *_excl_extreme 列中对照。"

  # 3.8 同车型规格回填
  tg <- d %>% filter(.has_target)
  bf <- .lt_backfill_from_siblings(d, tg)
  s <- bf$data
  meta$backfill <- list(
    rule = "同 manufacturer+model 的 donor，按 |year 差| 最小；同年 donor 取中位数（drivetrain 取众数）。仅回填特征，不使用目标值。",
    fill_counts = bf$fill_counts,
    n_rows_filled = bf$n_rows_filled,
    n_rows_partial = sum(bf$fill_counts > 0)
  )

  # 3.9 完整案例（6 个特征；year 不要求）
  feat6 <- c("hp", "torque", "maxsp", "spup", "weight", "drivetrain")
  s$.complete <- stats::complete.cases(s[, feat6])
  meta$n_complete_by_target <- vapply(LT_TARGETS, function(t) {
    sum(!is.na(s[[t]]) & s$.complete)
  }, integer(1))

  s <- s %>% filter(.complete)
  s$ratio <- s$hp / s$weight
  s$drivetrain <- factor(s$drivetrain, levels = c("AWD", "RWD", "FWD"))

  train <- s %>%
    select(car_id, manufacturer, model, year, body_style,
           hp, torque, maxsp, spup, weight, ratio, drivetrain,
           starts_with("fill_"), n_backfilled,
           all_of(LT_TARGETS)) %>%
    arrange(car_id)

  meta$n_train <- nrow(train)
  meta$n_train_by_target <- vapply(LT_TARGETS, function(t) sum(!is.na(train[[t]])), integer(1))
  meta$n_excluded_incomplete <- meta$n_with_any_target - meta$n_bad_feature_rows - nrow(train)
  meta$predictors <- LT_PREDICTORS
  meta$train_ranges <- lapply(LT_TARGETS, function(t) {
    tt <- train[!is.na(train[[t]]), , drop = FALSE]
    tibble(feature = c(LT_CONTINUOUS, "drivetrain"),
           min = c(vapply(LT_CONTINUOUS, function(f) min(tt[[f]]), numeric(1)),
                   NA_real_),
           max = c(vapply(LT_CONTINUOUS, function(f) max(tt[[f]]), numeric(1)),
                   NA_real_))
  }) %>% setNames(LT_TARGETS)

  if (verbose) {
    .log("外部库原始：", n_raw, " 行 × ", ncol(raw), " 列")
    for (t in LT_TARGETS) {
      p <- probe[[t]]
      .log("圈速列 ", t, "：class=", p$input_class, "，非空=", p$n_nonmissing,
           "，唯一值=", p$n_unique, "，范围=[", p$min, ", ", p$max, "] 秒",
           "，解析失败=", p$n_parse_fail, "，非法=", p$n_invalid)
    }
    .log("扭矩解析：非空=", tq$n_nonmissing, "，失败=", tq$n_fail,
         "，格式=", paste(names(tq$format), tq$format, sep = "=", collapse = "，"))
    .log("有任意圈速的记录：", meta$n_with_any_target,
         "；特征异常丢弃：", meta$n_bad_feature_rows, " 行",
         if (meta$n_bad_feature_rows > 0) paste0("（", paste(bad_rows$model, collapse = ", "), "）") else "")
    if (length(meta$target_outliers_detected)) {
      .log("3×IQR 目标端离群点（保留，做灵敏度）：",
           paste(vapply(names(meta$target_outliers_detected), function(t) {
             paste0(t, "=", paste(meta$target_outliers_detected[[t]]$model, collapse = "/"))
           }, character(1)), collapse = "；"))
    }
    .log("规格回填：填充行数=", bf$n_rows_filled, "；各列填充次数=",
         paste(names(bf$fill_counts), bf$fill_counts, sep = "=", collapse = "，"))
    .log("完整案例（6 特征）：", paste(names(meta$n_complete_by_target),
         meta$n_complete_by_target, sep = "=", collapse = "，"))
    .log("训练集（去重并集）：", nrow(train), " 行；目标列非空：",
         paste(names(meta$n_train_by_target), meta$n_train_by_target, sep = "=", collapse = "，"))
  }

  list(train = train, meta = meta)
}

# --- 4. 候选模型 ------------------------------------------------------
.lt_formula <- function(alg) {
  switch(alg,
    randomForest = y ~ hp + torque + maxsp + spup + weight + ratio + drivetrain,
    GAM          = y ~ s(hp, k = 4) + s(torque, k = 4) + s(maxsp, k = 4) +
                       s(spup, k = 4) + s(weight, k = 4) + drivetrain,
    LM           = y ~ hp + torque + maxsp + spup + weight + ratio + drivetrain
  )
}

.lt_fit_candidate <- function(alg, tr, seed, ntree = 1500L) {
  set.seed(seed)
  switch(alg,
    randomForest = randomForest::randomForest(
      .lt_formula(alg), data = tr, ntree = ntree, mtry = 2, nodesize = 2,
      importance = TRUE, seed = seed
    ),
    GAM = mgcv::gam(.lt_formula(alg), data = tr, method = "REML", select = TRUE),
    LM  = stats::lm(.lt_formula(alg), data = tr)
  )
}

.lt_predict_candidate <- function(alg, fit, newdata) {
  switch(alg,
    randomForest = as.numeric(stats::predict(fit, newdata = newdata)),
    GAM          = as.numeric(stats::predict(fit, newdata = newdata)),
    LM           = as.numeric(stats::predict(fit, newdata = newdata)),
    stop("未知算法：", alg)
  )
}

.lt_fit_qrf <- function(tr, seed, num.trees = 1500L) {
  ranger::ranger(
    y ~ hp + torque + maxsp + spup + weight + ratio + drivetrain,
    data = tr, num.trees = num.trees, mtry = 2, min.node.size = 2,
    quantreg = TRUE, seed = seed, importance = "none"
  )
}

.lt_predict_qrf <- function(fit, newdata, probs = c(0.05, 0.95)) {
  p <- stats::predict(fit, data = newdata, type = "quantiles", quantiles = probs)$predictions
  if (is.null(dim(p))) p <- matrix(p, nrow = nrow(newdata), byrow = TRUE)
  p
}

#' 单个算法的重复 K 折 CV（返回 R x n 的 out-of-fold 预测矩阵）
.lt_cv_point <- function(df, alg, seed, cv_folds, cv_repeats, ntree = 1500L) {
  n <- nrow(df)
  preds <- matrix(NA_real_, nrow = cv_repeats, ncol = n)
  for (r in seq_len(cv_repeats)) {
    folds <- .lt_make_folds(df$y, cv_folds, seed + r * 17L)
    for (k in seq_len(cv_folds)) {
      tr <- df[folds != k, , drop = FALSE]
      te <- df[folds == k, , drop = FALSE]
      fit <- .lt_fit_candidate(alg, tr, seed + r * 1000L + k * 10L, ntree = ntree)
      preds[r, folds == k] <- .lt_predict_candidate(alg, fit, te)
    }
  }
  preds
}

#' 单个目标、单个算法的重复 K 折 CV 指标（mean / sd across repeats）
.lt_summarise_cv <- function(y, preds) {
  per <- t(apply(preds, 1, function(p) .lt_metrics(y, p)))
  c(
    rmse = mean(per[, "rmse"]), rmse_sd = stats::sd(per[, "rmse"]),
    mae  = mean(per[, "mae"]),  mae_sd  = stats::sd(per[, "mae"]),
    r2   = mean(per[, "r2"]),   r2_sd   = stats::sd(per[, "r2"]),
    spearman = mean(per[, "spearman"]), spearman_sd = stats::sd(per[, "spearman"]),
    mape_pct = mean(per[, "mape_pct"]), mape_sd = stats::sd(per[, "mape_pct"])
  )
}

#' 分位数森林 CV：用 ranger quantreg，计算 5%-95% 区间覆盖率与平均宽度
.lt_cv_qrf <- function(df, seed, cv_folds, cv_repeats, num.trees = 1500L) {
  n <- nrow(df)
  q05 <- q95 <- matrix(NA_real_, nrow = cv_repeats, ncol = n)
  for (r in seq_len(cv_repeats)) {
    folds <- .lt_make_folds(df$y, cv_folds, seed + r * 17L)
    for (k in seq_len(cv_folds)) {
      tr <- df[folds != k, , drop = FALSE]
      te <- df[folds == k, , drop = FALSE]
      fq <- .lt_fit_qrf(tr, seed + r * 1000L + k * 10L + 7L, num.trees = num.trees)
      pq <- .lt_predict_qrf(fq, te)
      q05[r, folds == k] <- pq[, 1]
      q95[r, folds == k] <- pq[, 2]
    }
  }
  cov_r <- vapply(seq_len(cv_repeats), function(r) mean(df$y >= q05[r, ] & df$y <= q95[r, ]), numeric(1))
  wid_r <- vapply(seq_len(cv_repeats), function(r) mean(q95[r, ] - q05[r, ]), numeric(1))
  list(q05 = q05, q95 = q95,
       coverage = mean(cov_r), coverage_sd = stats::sd(cov_r),
       mean_width = mean(wid_r), mean_width_sd = stats::sd(wid_r))
}

#' Held-out permutation importance：在每折测试集上置换单个特征，记录 RMSE 增量
.lt_permutation_importance <- function(df, alg, seed, cv_folds, cv_repeats,
                                       n_perm = LT_N_PERM, ntree = 1500L) {
  feats <- LT_PREDICTORS
  inc <- matrix(NA_real_, nrow = cv_repeats * cv_folds, ncol = length(feats),
                dimnames = list(NULL, feats))
  ii <- 0L
  for (r in seq_len(cv_repeats)) {
    folds <- .lt_make_folds(df$y, cv_folds, seed + r * 17L)
    for (k in seq_len(cv_folds)) {
      tr <- df[folds != k, , drop = FALSE]
      te <- df[folds == k, , drop = FALSE]
      fit <- .lt_fit_candidate(alg, tr, seed + r * 1000L + k * 10L, ntree = ntree)
      base_pred <- .lt_predict_candidate(alg, fit, te)
      base_rmse <- sqrt(mean((te$y - base_pred)^2))
      ii <- ii + 1L
      for (fi in seq_along(feats)) {
        f <- feats[fi]
        tmp <- numeric(n_perm)
        for (j in seq_len(n_perm)) {
          set.seed(seed + r * 100000L + k * 1000L + fi * 100L + j)
          te2 <- te
          te2[[f]] <- te2[[f]][sample.int(nrow(te2))]
          tmp[j] <- sqrt(mean((te$y - .lt_predict_candidate(alg, fit, te2))^2)) - base_rmse
        }
        inc[ii, f] <- mean(tmp)
      }
    }
  }
  tibble(feature = feats,
         importance_rmse_increase = as.numeric(colMeans(inc, na.rm = TRUE))) %>%
    arrange(desc(importance_rmse_increase)) %>%
    mutate(importance_rank = row_number())
}

.lt_hyperparams <- function(alg) {
  switch(alg,
    randomForest = "ntree=1500 (CV) / 5000 (final), mtry=2, nodesize=2; predictors=hp+torque+maxsp+spup+weight+ratio+drivetrain",
    GAM          = "mgcv::gam, REML, select=TRUE, s(feature,k=4) for hp/torque/maxsp/spup/weight + drivetrain; ratio not in GAM",
    LM           = "OLS; predictors=hp+torque+maxsp+spup+weight+ratio+drivetrain"
  )
}

# --- 5. 拟合与评估 ----------------------------------------------------
#' 对三个圈速目标分别拟合候选模型，重复交叉验证、选最优、计算区间与重要性
#'
#' @param data load_laptime_data() 的返回值，或直接传 train tibble
#' @param targets 目标列名
#' @param seed 随机种子
#' @param cv_folds, cv_repeats CV 折数与重复次数
#' @return list(models = list(...), metrics = tibble, importance = tibble,
#'              sensitivity = tibble, settings = list(...))
#'   models[[target]] 含：algorithm, fit, qrf_fit, train, ranges, novelty_ref 等
fit_laptime_models <- function(data,
                               targets = CFG$laptime$targets,
                               seed = CFG$laptime$seed,
                               cv_folds = CFG$laptime$cv_folds,
                               cv_repeats = LT_CV_REPEATS,
                               verbose = TRUE) {
  if (is.list(data) && !is.data.frame(data)) {
    train <- data$train
    data_meta <- data$meta
  } else {
    train <- data
    data_meta <- NULL
  }
  stopifnot(is.data.frame(train))
  if (!all(targets %in% names(train))) stop("train 中缺少目标列：", paste(setdiff(targets, names(train)), collapse = ", "))
  if (!all(c("hp", "torque", "maxsp", "spup", "weight", "drivetrain") %in% names(train))) {
    stop("train 中缺少建模特征列（hp/torque/maxsp/spup/weight/drivetrain）")
  }

  models <- list()
  metrics_rows <- list()
  importance_rows <- list()
  sensitivity_rows <- list()

  for (ti in seq_along(targets)) {
    target <- targets[ti]
    label <- unname(LT_LABELS[target])

    df <- train %>%
      mutate(ratio = hp / weight,
             drivetrain = factor(as.character(drivetrain), levels = c("AWD", "RWD", "FWD"))) %>%
      filter(!is.na(.data[[target]]),
             stats::complete.cases(across(all_of(c("hp", "torque", "maxsp", "spup",
                                                   "weight", "ratio", "drivetrain"))))) %>%
      mutate(y = as.numeric(.data[[target]]))
    df <- as.data.frame(df)
    n <- nrow(df)
    if (n < 30L) stop("目标 ", target, " 的完整训练样本过少（n=", n, "）")

    if (verbose) .log("拟合目标 ", target, "（", label, "），n=", n)

    # ---- 5.1 重复 K 折 CV：三个候选算法 ----
    cv_mats <- list()
    for (alg in LT_ALGORITHMS) {
      preds <- .lt_cv_point(df, alg, seed + ti * 100000L, cv_folds, cv_repeats)
      cv_mats[[alg]] <- preds
    }

    # ---- 5.2 分位数森林区间（独立于点模型；同一折划分） ----
    qrf <- .lt_cv_qrf(df, seed + ti * 100000L, cv_folds, cv_repeats)

    # ---- 5.3 汇总候选指标 ----
    cand <- list()
    for (alg in LT_ALGORITHMS) {
      s <- .lt_summarise_cv(df$y, cv_mats[[alg]])
      cand[[alg]] <- tibble(
        target = target, target_label = label, algorithm = alg,
        n_train = n, cv_folds = cv_folds, cv_repeats = cv_repeats,
        rmse = s["rmse"], rmse_sd = s["rmse_sd"],
        mae = s["mae"], mae_sd = s["mae_sd"],
        r2 = s["r2"], r2_sd = s["r2_sd"],
        spearman = s["spearman"], spearman_sd = s["spearman_sd"],
        mape_pct = s["mape_pct"], mape_sd = s["mape_sd"]
      )
    }
    cand <- bind_rows(cand)
    best_alg <- cand$algorithm[which.min(cand$rmse)]
    cand$is_best <- cand$algorithm == best_alg

    # ---- 5.4 最终模型（全训练数据） + 最终 QRF ----
    final_fit <- .lt_fit_candidate(best_alg, df, seed + ti * 100000L + 90000L, ntree = 5000L)
    final_qrf <- .lt_fit_qrf(df, seed + ti * 100000L + 90001L, num.trees = 3000L)

    # ---- 5.5 held-out permutation importance（仅最优算法） ----
    imp <- .lt_permutation_importance(df, best_alg, seed + ti * 100000L,
                                      cv_folds, cv_repeats, n_perm = LT_N_PERM)
    imp <- imp %>% mutate(target = target, target_label = label,
                          algorithm = best_alg,
                          importance_method = "held-out permutation importance: mean increase in out-of-fold RMSE (s) when feature is permuted; 5 repeats x 5 folds x 3 permutations")
    importance_rows[[target]] <- imp
    imp_wide <- imp %>% select(feature, importance_rmse_increase) %>%
      pivot_wider(names_from = feature, values_from = importance_rmse_increase)
    ranking <- paste(imp$feature, collapse = " > ")

    # ---- 5.6 目标端极端值灵敏度（3×IQR；仅标记，主训练集保留） ----
    qy <- stats::quantile(df$y, c(0.25, 0.75), names = FALSE)
    iqr <- qy[2] - qy[1]
    extreme <- df$y < qy[1] - 3 * iqr | df$y > qy[2] + 3 * iqr
    n_extreme <- sum(extreme)
    sens <- NULL
    if (n_extreme > 0L) {
      df_sub <- df[!extreme, , drop = FALSE]
      preds_sub <- .lt_cv_point(df_sub, best_alg, seed + ti * 100000L, cv_folds, cv_repeats)
      sens <- .lt_summarise_cv(df_sub$y, preds_sub)
      sensitivity_rows[[target]] <- tibble(
        target = target, target_label = label, algorithm = best_alg,
        n_excluded = n_extreme, n_train_excl_extreme = nrow(df_sub),
        rmse = sens["rmse"], mae = sens["mae"], r2 = sens["r2"],
        excluded_models = paste(df$model[extreme], collapse = "; "),
        excluded_values_sec = paste(round(df$y[extreme], 2), collapse = "; ")
      )
    }

    # ---- 5.7 训练集范围、新颖度参照 ----
    # 同时保存“回填后训练范围”和“仅未经回填的实测值范围”：
    # 后者用于更保守的外推风险标记（回填值来自同车型 donor，可能跨年份/配置）。
    has_fill <- all(paste0("fill_", c("hp", "torque", "maxsp", "spup", "weight")) %in% names(df))
    obs_min <- vapply(LT_CONTINUOUS, function(f) {
      if (!has_fill) return(min(df[[f]]))
      ok <- if (f == "ratio") !df$fill_hp & !df$fill_weight else !df[[paste0("fill_", f)]]
      if (any(ok)) min(df[[f]][ok]) else NA_real_
    }, numeric(1))
    obs_max <- vapply(LT_CONTINUOUS, function(f) {
      if (!has_fill) return(max(df[[f]]))
      ok <- if (f == "ratio") !df$fill_hp & !df$fill_weight else !df[[paste0("fill_", f)]]
      if (any(ok)) max(df[[f]][ok]) else NA_real_
    }, numeric(1))
    rng <- tibble(
      feature = LT_CONTINUOUS,
      min = vapply(LT_CONTINUOUS, function(f) min(df[[f]]), numeric(1)),
      max = vapply(LT_CONTINUOUS, function(f) max(df[[f]]), numeric(1)),
      min_obs = as.numeric(obs_min),
      max_obs = as.numeric(obs_max)
    )
    drv_levels <- levels(droplevels(df$drivetrain))
    drv_levels_obs <- if (has_fill && "fill_drivetrain" %in% names(df)) {
      levels(droplevels(df$drivetrain[!df$fill_drivetrain]))
    } else drv_levels

    X <- scale(as.matrix(df[, LT_CONTINUOUS]))
    Xc <- as.matrix(df[, LT_CONTINUOUS])
    center <- attr(X, "scaled:center"); sdev <- attr(X, "scaled:scale")
    D <- as.matrix(stats::dist(X)); diag(D) <- Inf
    nn_train <- apply(D, 1, min)
    novelty_ref <- list(center = center, scale = sdev, X = Xc,
                        nn_q95 = as.numeric(stats::quantile(nn_train, 0.95)),
                        nn_max = max(nn_train))

    # ---- 5.8 组装 metrics 行 ----
    target_mean <- mean(df$y); target_sd <- stats::sd(df$y)
    base_note <- paste0(
      "year 保留在 train 但未进入模型（自有 38 辆车没有年份字段）；",
      "CV=5 折 x ", cv_repeats, " 次重复，按目标值分层。"
    )
    extra_note <- switch(target,
      nurburgring_lap_sec = if (n_extreme > 0L) {
        sprintf("训练集保留 %d 条极端慢车（%s，%.1f s，3xIQR 离群）；剔除后 CV RMSE=%.2f、MAE=%.2f、R2=%.3f；R2 对该单一极端点高度敏感。",
                n_extreme, paste(df$model[extreme], collapse = "/"), df$y[extreme][1],
                sens["rmse"], sens["mae"], sens["r2"])
      } else "",
      top_gear_lap_sec = "泛化能力弱：R2 仅约 0.56；Einride 164.1 s 为 3xIQR 目标离群但无规格，未进入完整案例训练集。",
      lightning_lap_sec = "线性模型略优（R2 约 0.80）；BMW M5 CS 因整备质量 419 lb 明显错误按特征异常剔除。",
      ""
    )
    note <- paste(base_note, extra_note)

    for (i in seq_len(nrow(cand))) {
      alg <- cand$algorithm[i]
      row <- cand[i, ]
      row$interval_level <- LT_INTERVAL_LEVEL
      row$interval_method <- "ranger quantile regression forest, 5th-95th percentile (nominal 90% PI)"
      row$interval_coverage_90 <- round(qrf$coverage, 3)
      row$interval_coverage_90_sd <- round(qrf$coverage_sd, 3)
      row$interval_mean_width_90 <- round(qrf$mean_width, 2)
      row$interval_mean_width_90_sd <- round(qrf$mean_width_sd, 2)
      row$target_mean <- round(target_mean, 2)
      row$target_sd <- round(target_sd, 2)
      row$n_extreme_outliers <- n_extreme
      row$n_train_excl_extreme <- n - n_extreme
      row$rmse_excl_extreme <- if (!is.null(sens)) round(sens["rmse"], 2) else NA_real_
      row$mae_excl_extreme  <- if (!is.null(sens)) round(sens["mae"], 2) else NA_real_
      row$r2_excl_extreme   <- if (!is.null(sens)) round(sens["r2"], 3) else NA_real_
      row$hyperparameters <- .lt_hyperparams(alg)
      row$importance_method <- if (alg == best_alg) {
        "held-out permutation importance: mean increase in out-of-fold RMSE (s) when feature is permuted; 5 repeats x 5 folds x 3 permutations"
      } else NA_character_
      row$importance_ranking <- if (alg == best_alg) ranking else NA_character_
      for (f in LT_PREDICTORS) {
        row[[paste0("imp_", f)]] <- if (alg == best_alg) round(imp_wide[[f]][1], 2) else NA_real_
      }
      row$notes <- note
      metrics_rows[[paste(target, alg)]] <- row
    }

    # ---- 5.9 模型对象 ----
    models[[target]] <- list(
      target = target,
      label = label,
      prefix = unname(LT_PREFIX[target]),
      algorithm = best_alg,
      fit = final_fit,
      qrf_fit = final_qrf,
      train = df,
      predictors = LT_PREDICTORS,
      continuous_predictors = LT_CONTINUOUS,
      target_mean = target_mean,
      target_sd = target_sd,
      ranges = rng,
      drivetrain_levels = drv_levels,
      drivetrain_levels_obs = drv_levels_obs,
      novelty_ref = novelty_ref,
      n_train = n,
      interval_level = LT_INTERVAL_LEVEL,
      interval_method = "ranger quantile regression forest 5th-95th percentile",
      importance = imp,
      cv = list(folds = cv_folds, repeats = cv_repeats, seed = seed),
      note = note
    )

    if (verbose) {
      cat("\n  [", label, "] n=", n, " 最佳算法=", best_alg, "\n", sep = "")
      for (a in LT_ALGORITHMS) {
        rr <- cand[cand$algorithm == a, ]
        cat(sprintf("    %-12s RMSE=%6.2f (sd %.2f)  MAE=%5.2f  R2=%.3f  rho=%.3f\n",
                    a, rr$rmse, rr$rmse_sd, rr$mae, rr$r2, rr$spearman))
      }
      cat(sprintf("    QRF 90%% PI: coverage=%.3f, mean width=%.2f s\n", qrf$coverage, qrf$mean_width))
      cat("    importance: ", ranking, "\n", sep = "")
    }
  }

  metrics <- bind_rows(metrics_rows) %>%
    mutate(across(c(rmse, rmse_sd, mae, mae_sd, r2, r2_sd, spearman, spearman_sd,
                    mape_pct, mape_sd, interval_coverage_90, interval_coverage_90_sd,
                    interval_mean_width_90, interval_mean_width_90_sd, target_mean,
                    target_sd, rmse_excl_extreme, mae_excl_extreme, r2_excl_extreme,
                    starts_with("imp_")),
                  ~ round(as.numeric(.x), 3))) %>%
    select(target, target_label, algorithm, is_best, n_train, cv_folds, cv_repeats,
           rmse, rmse_sd, mae, mae_sd, r2, r2_sd, spearman, spearman_sd,
           mape_pct, mape_sd, target_mean, target_sd,
           interval_level, interval_method, interval_coverage_90, interval_coverage_90_sd,
           interval_mean_width_90, interval_mean_width_90_sd,
           n_extreme_outliers, n_train_excl_extreme,
           rmse_excl_extreme, mae_excl_extreme, r2_excl_extreme,
           importance_method, importance_ranking,
           all_of(paste0("imp_", LT_PREDICTORS)),
           hyperparameters, notes)
  metrics <- metrics %>%
    mutate(is_best = as.logical(is_best)) %>%
    arrange(match(target, LT_TARGETS), match(algorithm, LT_ALGORITHMS))

  importance <- bind_rows(importance_rows) %>%
    mutate(importance_rmse_increase = round(importance_rmse_increase, 3)) %>%
    select(target, target_label, algorithm, feature, importance_rmse_increase,
           importance_rank, importance_method) %>%
    arrange(match(target, LT_TARGETS), importance_rank)

  sensitivity <- if (length(sensitivity_rows)) bind_rows(sensitivity_rows) else tibble()

  list(
    models = models,
    metrics = metrics,
    importance = importance,
    sensitivity = sensitivity,
    settings = list(
      targets = targets, algorithms = LT_ALGORITHMS, predictors = LT_PREDICTORS,
      cv_folds = cv_folds, cv_repeats = cv_repeats, seed = seed,
      interval_level = LT_INTERVAL_LEVEL,
      interval_method = "ranger quantile regression forest 5th-95th percentile",
      importance_method = "held-out permutation importance (mean OOF RMSE increase, seconds)",
      selection_rule = "lowest mean out-of-fold RMSE across 5 repeats x 5 folds",
      extrapolation_definition = paste(
        "extrapolation_flag = outside final training min/max (incl. sibling backfill) in any target;",
        "extrapolation_observed_flag = outside min/max of non-backfilled observed training values;",
        "novelty_flag = standardized nearest-neighbour distance > training LOO 95th percentile;",
        "reliability_flag = OR of the three."
      ),
      year_used = FALSE,
      note = "year 未进入模型：自有 38 辆车没有 year 字段，不能为预测虚构年份。"
    ),
    data_meta = data_meta
  )
}

# --- 6. 预测 ----------------------------------------------------------
#' 对自有 38 辆车预测三个圈速 + 90% 预测区间 + 外推/新颖度标记
#'
#' @param models fit_laptime_models()$models（也接受整个 fit 对象）
#' @param cars load_our_cars() 返回的 tibble（含 Model, hp, torque, maxsp,
#'             spup, weight, form；如已有 drivetrain 也可用）
#' @return tibble，行数与 cars 相同。列见函数末尾。
predict_laptime <- function(models, cars) {
  if (!is.null(models$models)) models <- models$models
  stopifnot(is.list(models), is.data.frame(cars), nrow(cars) > 0L)
  if (is.null(cars$Model)) stop("cars 缺少 Model 列")

  need <- c("hp", "torque", "maxsp", "spup", "weight")
  miss <- setdiff(need, names(cars))
  if (length(miss) > 0L) stop("cars 缺少特征列：", paste(miss, collapse = ", "))
  if (!("form" %in% names(cars)) && !("drivetrain" %in% names(cars))) {
    stop("cars 需要 form（all/fr/mr/ff）或 drivetrain 列")
  }

  cards <- cars %>% mutate(ratio = hp / weight)
  if ("form" %in% names(cars)) {
    cards$drivetrain <- factor(unname(LT_FORM_TO_DRIVETRAIN[as.character(cars$form)]),
                               levels = c("AWD", "RWD", "FWD"))
  } else {
    cards$drivetrain <- factor(as.character(cars$drivetrain), levels = c("AWD", "RWD", "FWD"))
  }
  if (anyNA(cards$drivetrain)) stop("存在无法映射到 AWD/RWD/FWD 的 form/drivetrain 值")

  out <- tibble(Model = as.character(cars$Model))
  flag_cols <- list()
  nov_cols <- list()
  eps <- list()

  for (target in intersect(LT_TARGETS, names(models))) {
    m <- models[[target]]
    pfx <- unname(LT_PREFIX[target])

    pred <- .lt_predict_candidate(m$algorithm, m$fit, cards)
    pq <- .lt_predict_qrf(m$qrf_fit, cards)
    lo <- pmin(pq[, 1], pred)
    hi <- pmax(pq[, 2], pred)

    out[[paste0("lap_", pfx, "_pred")]]  <- round(pred, 2)
    out[[paste0("lap_", pfx, "_lower")]] <- round(lo, 2)
    out[[paste0("lap_", pfx, "_upper")]] <- round(hi, 2)

    # ---- 外推：逐特征 min/max ----
    ex <- list()
    for (f in LT_CONTINUOUS) {
      r <- m$ranges[m$ranges$feature == f, ]
      ex[[f]] <- cards[[f]] < r$min[1] | cards[[f]] > r$max[1]
    }
    ex$drivetrain <- !(as.character(cards$drivetrain) %in% m$drivetrain_levels)
    exdf <- as.data.frame(ex)
    ex_any <- rowSums(exdf) > 0L
    ex_feats <- apply(exdf, 1, function(z) paste(names(exdf)[z], collapse = ";"))

    flag_cols[[paste0("extrapolation_", pfx)]] <- ex_any
    flag_cols[[paste0("extrapolation_features_", pfx)]] <- ex_feats

    # ---- 更保守的外推：只与“未经回填的实测值”范围比较 ----
    # 训练集里的部分特征来自同车型 donor 回填；若自有车超出实测范围，
    # 即使未超出回填后的范围，也视为外推风险（在 reliability_flag 中体现）。
    ex_obs <- list()
    for (f in LT_CONTINUOUS) {
      r <- m$ranges[m$ranges$feature == f, ]
      lo <- r$min_obs[1]; hi <- r$max_obs[1]
      if (is.na(lo) || is.na(hi)) { lo <- r$min[1]; hi <- r$max[1] }
      ex_obs[[f]] <- cards[[f]] < lo | cards[[f]] > hi
    }
    obs_levels <- if (!is.null(m$drivetrain_levels_obs)) m$drivetrain_levels_obs else m$drivetrain_levels
    ex_obs$drivetrain <- !(as.character(cards$drivetrain) %in% obs_levels)
    exdf_obs <- as.data.frame(ex_obs)
    ex_obs_any <- rowSums(exdf_obs) > 0L
    ex_obs_feats <- apply(exdf_obs, 1, function(z) paste(names(exdf_obs)[z], collapse = ";"))
    flag_cols[[paste0("extrapolation_observed_", pfx)]] <- ex_obs_any
    flag_cols[[paste0("extrapolation_observed_features_", pfx)]] <- ex_obs_feats

    # ---- 特徵空间新颖度：标准化最近邻距离（训练 LOO q95 为阈值） ----
    ref <- m$novelty_ref
    Xr <- sweep(sweep(ref$X, 2, ref$center, "-"), 2, ref$scale, "/")
    Xn <- as.matrix(cards[, LT_CONTINUOUS])
    Xn <- sweep(sweep(Xn, 2, ref$center, "-"), 2, ref$scale, "/")
    D <- as.matrix(stats::dist(rbind(Xr, Xn)))
    nr <- nrow(Xr)
    nn <- apply(D[(nr + 1L):(nr + nrow(Xn)), 1:nr, drop = FALSE], 1, min)

    nov_cols[[paste0("novelty_flag_", pfx)]] <- nn > ref$nn_q95
    nov_cols[[paste0("novelty_score_", pfx)]] <- round(nn, 3)

    eps[[pfx]] <- m$algorithm
  }

  out <- bind_cols(out, as_tibble(flag_cols), as_tibble(nov_cols))

  # 汇总列
  ex_cols <- intersect(grep("^extrapolation_(nurburgring|topgear|lightning)$", names(out), value = TRUE), names(out))
  nv_cols <- intersect(grep("^novelty_flag_(nurburgring|topgear|lightning)$", names(out), value = TRUE), names(out))

  out$extrapolation_flag <- if (length(ex_cols)) {
    Reduce(`|`, lapply(ex_cols, function(cl) out[[cl]]))
  } else FALSE
  out$novelty_flag <- if (length(nv_cols)) {
    Reduce(`|`, lapply(nv_cols, function(cl) out[[cl]]))
  } else FALSE

  # 总体外推特征说明（按目标列出；没有则为空字符串）
  feat_cols <- grep("^extrapolation_features_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  overall <- rep("", nrow(out))
  for (cl in feat_cols) {
    pfx <- sub("^extrapolation_features_", "", cl)
    v <- out[[cl]]
    overall <- ifelse(nzchar(v), ifelse(nzchar(overall), paste0(overall, " | ", pfx, ": ", v), paste0(pfx, ": ", v)), overall)
  }
  out$extrapolation_features <- overall

  # 观测值范围外推（更保守口径）汇总
  obs_ex_cols <- grep("^extrapolation_observed_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  out$extrapolation_observed_flag <- if (length(obs_ex_cols)) {
    Reduce(`|`, lapply(obs_ex_cols, function(cl) out[[cl]]))
  } else FALSE
  obs_feat_cols <- grep("^extrapolation_observed_features_(nurburgring|topgear|lightning)$", names(out), value = TRUE)
  obs_overall <- rep("", nrow(out))
  for (cl in obs_feat_cols) {
    pfx <- sub("^extrapolation_observed_features_", "", cl)
    v <- out[[cl]]
    obs_overall <- ifelse(nzchar(v), ifelse(nzchar(obs_overall), paste0(obs_overall, " | ", pfx, ": ", v), paste0(pfx, ": ", v)), obs_overall)
  }
  out$extrapolation_observed_features <- obs_overall

  # 综合可靠性标记：任一严格外推 / 实测范围外推 / 特征空间高新颖度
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

  # 列顺序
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
  alg_cols <- grep("^algorithm_", names(out), value = TRUE)
  out <- out %>%
    select(any_of(c(front, flags, alg_cols))) %>%
    mutate(interval_level = LT_INTERVAL_LEVEL)
  out$algorithm_nurburgring <- eps[["nurburgring"]]
  out$algorithm_topgear <- eps[["topgear"]]
  out$algorithm_lightning <- eps[["lightning"]]
  alg_cols <- grep("^algorithm_", names(out), value = TRUE)
  out <- out %>% select(any_of(c(front, flags)), any_of(alg_cols), interval_level)
  out
}

# --- 7. 图形 ----------------------------------------------------------
.lt_plot_cv <- function(fit, out_file) {
  m <- fit$metrics
  m <- m %>% mutate(algorithm = factor(algorithm, levels = LT_ALGORITHMS),
                    target_label = factor(target_label, levels = unname(LT_LABELS[LT_TARGETS])))
  pal <- c(randomForest = "#2E86AB", GAM = "#F18F01", LM = "#6A994E")

  p_r2 <- ggplot(m, aes(x = algorithm, y = r2, fill = algorithm)) +
    geom_col(width = 0.68, alpha = 0.92) +
    geom_errorbar(aes(ymin = r2 - r2_sd, ymax = r2 + r2_sd), width = 0.18, linewidth = 0.35) +
    geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey55", linewidth = 0.35) +
    facet_wrap(~ target_label, nrow = 1) +
    coord_cartesian(ylim = c(0, 1)) +
    scale_fill_manual(values = pal) +
    labs(title = "Out-of-fold R² across candidate algorithms",
         subtitle = "5-fold CV x 5 repeats (mean ± SD); dashed line = R² 0.5",
         x = NULL, y = "Out-of-fold R²") +
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 20, hjust = 1))

  p_rmse <- ggplot(m, aes(x = algorithm, y = rmse, fill = algorithm)) +
    geom_col(width = 0.68, alpha = 0.92) +
    geom_errorbar(aes(ymin = rmse - rmse_sd, ymax = rmse + rmse_sd), width = 0.18, linewidth = 0.35) +
    facet_wrap(~ target_label, nrow = 1, scales = "free_y") +
    scale_fill_manual(values = pal) +
    labs(title = "Out-of-fold RMSE (seconds, lower is better)",
         subtitle = "Same CV folds; errors in seconds cannot be compared across the three targets",
         x = NULL, y = "RMSE (s)") +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 20, hjust = 1))

  p <- patchwork::wrap_plots(p_r2, p_rmse, ncol = 1) +
    patchwork::plot_annotation(
      title = "Lap-time model selection: 38-car target vs. external training library",
      theme = theme(plot.title = element_text(face = "bold", size = 14))
    )
  ggsave(out_file, p, width = 10.5, height = 8.2, dpi = 300, bg = "white")
  invisible(out_file)
}

.lt_plot_predictions <- function(pred, out_file) {
  pred_df <- pred
  risk_vec <- if ("reliability_flag" %in% names(pred_df)) pred_df$reliability_flag else pred_df$novelty_flag
  pd <- bind_rows(lapply(LT_TARGETS, function(t) {
    pfx <- unname(LT_PREFIX[t])
    tibble(Model = pred_df$Model,
           target = unname(LT_LABELS[t]),
           pred = pred_df[[paste0("lap_", pfx, "_pred")]],
           lower = pred_df[[paste0("lap_", pfx, "_lower")]],
           upper = pred_df[[paste0("lap_", pfx, "_upper")]],
           risk = risk_vec)
  }))
  ord <- pd %>% group_by(Model) %>% summarise(score = mean(rank(pred)), .groups = "drop") %>%
    arrange(score) %>% pull(Model)
  pd <- pd %>%
    mutate(Model = factor(Model, levels = rev(ord)),
           target = factor(target, levels = unname(LT_LABELS[LT_TARGETS])),
           risk = factor(risk, levels = c(FALSE, TRUE),
                         labels = c("Typical", "High risk")))

  p <- ggplot(pd, aes(x = pred, y = Model, colour = risk)) +
    geom_segment(aes(x = lower, xend = upper, y = Model, yend = Model), linewidth = 0.55, alpha = 0.75) +
    geom_point(size = 1.7) +
    facet_wrap(~ target, nrow = 1, scales = "free_x") +
    scale_colour_manual(values = c(Typical = "#2E86AB", `High risk` = "#C73E1D")) +
    labs(title = "Predicted lap times for the 38 cars (point estimate + 90% prediction interval)",
         subtitle = "Bars: ranger quantile-forest 5th-95th percentile; red = high risk (outside un-backfilled observed range, or high feature-space novelty)",
         x = "Lap time (s)", y = NULL, colour = NULL) +
    theme(legend.position = "bottom",
          axis.text.y = element_text(size = 7.5),
          panel.spacing = unit(1.2, "lines"))
  ggsave(out_file, p, width = 12, height = 10.5, dpi = 300, bg = "white")
  invisible(out_file)
}

.lt_plot_importance <- function(fit, out_file) {
  imp <- fit$importance
  if (is.null(imp) || nrow(imp) == 0L) return(invisible(NULL))
  imp <- imp %>%
    mutate(target_label = factor(target_label, levels = unname(LT_LABELS[LT_TARGETS])),
           label = paste(target_label, feature, sep = "__")) %>%
    group_by(target) %>%
    mutate(label = factor(label, levels = paste(target_label, feature[order(importance_rmse_increase)],
                                                sep = "__"))) %>%
    ungroup()

  p <- ggplot(imp, aes(x = importance_rmse_increase, y = label)) +
    geom_col(fill = "#2E86AB", width = 0.68) +
    facet_wrap(~ target_label, nrow = 1, scales = "free") +
    scale_y_discrete(labels = function(x) sub("^.*__", "", x)) +
    labs(title = "Feature importance in the selected model (held-out permutation importance)",
         subtitle = "Mean increase in out-of-fold RMSE (s) when the feature is permuted; higher = more predictive. Correlated features share credit.",
         x = "Increase in out-of-fold RMSE (s)", y = NULL) +
    theme(axis.text.y = element_text(size = 9))
  ggsave(out_file, p, width = 11.5, height = 4.8, dpi = 300, bg = "white")
  invisible(out_file)
}

# --- 8. 一键管线 ------------------------------------------------------
#' 运行完整圈速模块：读取数据 -> 拟合 -> 预测 -> 写出两个 CSV 与三张图
run_laptime_pipeline <- function(write = TRUE, verbose = TRUE) {
  cars <- load_our_cars(verbose = verbose)
  dat <- load_laptime_data(verbose = verbose)
  fit <- fit_laptime_models(dat, verbose = verbose)
  pred <- predict_laptime(fit$models, cars)

  if (write) {
    dir.create(CFG$paths$tables, recursive = TRUE, showWarnings = FALSE)
    dir.create(CFG$paths$figures, recursive = TRUE, showWarnings = FALSE)
    metrics_file <- file.path(CFG$paths$tables, "laptime_model_metrics.csv")
    pred_file <- file.path(CFG$paths$tables, "laptime_predictions.csv")
    readr::write_csv(fit$metrics, metrics_file, na = "")
    readr::write_csv(pred, pred_file, na = "")
    .lt_plot_cv(fit, file.path(CFG$paths$figures, "laptime_cv_metrics.png"))
    .lt_plot_predictions(pred, file.path(CFG$paths$figures, "laptime_predictions.png"))
    .lt_plot_importance(fit, file.path(CFG$paths$figures, "laptime_importance.png"))
    .log("已写出：", metrics_file)
    .log("已写出：", pred_file)
    .log("已写出图：", file.path(CFG$paths$figures, "laptime_*.png"))
  }
  invisible(list(data = dat, fit = fit, predictions = pred))
}

# --- 9. 直接执行 ------------------------------------------------------
if (sys.nframe() == 0L) {
  .lt_res <- run_laptime_pipeline()
  invisible(.lt_res)
}
