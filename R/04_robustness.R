# =====================================================================
# 04_robustness.R — 排名稳健性：Bootstrap 置信区间 + 权重敏感性 + 留一指标
# ---------------------------------------------------------------------
# 回答一个核心问题："这个名次是真实的，还是权重/基准池抽样造成的偶然？"
#
# 三种不确定性来源：
#   A. 基准池抽样不确定性 —— 外部池本身是更大车系的一个样本；
#   B. 权重不确定性      —— 集成权重仍含主观成分（尤其 AHP 判断矩阵）；
#   C. 指标选择不确定性  —— 留一指标法（LOO）。
#
# A 的实现技巧（关键）：
#   重抽样基准池后，某辆车在重抽样池中的百分位，等价于
#     less_b ~ Binomial(n, #{pool < v}/n)、eq_b ~ Binomial(n, #{pool == v}/n)
#   直接用二项抽样即可精确模拟重抽样池，复杂度 O(1)，
#   避免 iters × n_pool 的重排序（n_pool 可达 3 万）。
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

.require_external_rb <- function() {
  if (!exists("build_benchmark_pool", mode = "function")) {
    f <- file.path(CFG$root, "R", "02_external.R")
    if (!file.exists(f)) stop("缺少 R/02_external.R")
    source(f)
  }
  invisible(TRUE)
}

.rb_direction <- function(metric) {
  d <- CFG$metrics$direction[match(metric, CFG$metrics$var)]
  if (length(d) != 1 || is.na(d)) stop("未注册的指标：", metric)
  d
}

# ---------------------------------------------------------------------
# 基准池重抽样的百分位矩阵（iters × n_cars × n_metrics 的 list）
# ---------------------------------------------------------------------
boot_percentiles <- function(cars, pool_df, metrics, iters, seed) {
  set.seed(seed)
  n_cars <- nrow(cars)
  out <- vector("list", length(metrics))
  names(out) <- metrics
  for (m in metrics) {
    pv  <- pool_df[[m]]
    pv  <- pv[!is.na(pv)]
    n   <- length(pv)
    if (n == 0) stop("基准池指标为空：", m)
    pvs <- sort(pv)
    v   <- cars[[m]]

    p_less <- numeric(n_cars); p_eq <- numeric(n_cars)
    for (i in seq_len(n_cars)) {
      if (is.na(v[i])) { p_less[i] <- NA_real_; p_eq[i] <- NA_real_; next }
      p_less[i] <- findInterval(v[i], pvs, left.open = TRUE) / n
      p_eq[i]   <- sum(pv == v[i]) / n
    }

    less_b <- matrix(NA_real_, nrow = iters, ncol = n_cars)
    eq_b   <- matrix(NA_real_, nrow = iters, ncol = n_cars)
    ok <- !is.na(p_less)
    if (any(ok)) {
      less_b[, ok] <- matrix(
        rbinom(iters * sum(ok), size = n, prob = rep(p_less[ok], each = iters)),
        nrow = iters, ncol = sum(ok))
      eq_b[, ok] <- matrix(
        rbinom(iters * sum(ok), size = n, prob = rep(p_eq[ok], each = iters)),
        nrow = iters, ncol = sum(ok))
    }
    pct <- 100 * (less_b + 0.5 * eq_b) / n
    if (.rb_direction(m) == "lower") pct <- 100 - pct
    out[[m]] <- pct
  }
  out
}

# ---------------------------------------------------------------------
# 权重扰动（对数正态，变异系数由 CFG$robust$weight_cv 控制）
# ---------------------------------------------------------------------
boot_weights <- function(w, iters, cv = CFG$robust$weight_cv, seed) {
  set.seed(seed + 1L)
  sigma <- sqrt(log(1 + cv^2))
  W <- matrix(rep(w, each = iters), nrow = iters) *
       exp(matrix(rnorm(iters * length(w), 0, sigma), nrow = iters))
  W <- W / rowSums(W)
  colnames(W) <- names(w)
  W
}

# ---------------------------------------------------------------------
# 由百分位与权重算出分数矩阵与名次矩阵
# ---------------------------------------------------------------------
score_matrix <- function(pct_list, W) {
  iters <- nrow(W)
  n_cars <- ncol(pct_list[[1]])
  S <- matrix(0, nrow = iters, ncol = n_cars)
  for (j in seq_along(pct_list)) {
    m <- names(pct_list)[j]
    S <- S + pct_list[[m]] * W[, m]
  }
  S
}

rank_matrix <- function(S) {
  t(apply(S, 1, function(x) rank(-x, ties.method = "min")))
}

# ---------------------------------------------------------------------
# 主函数
# ---------------------------------------------------------------------
run_robustness <- function(cars, score_tbl,
                           iters = CFG$robust$boot_iters,
                           conf = CFG$robust$conf_level,
                           seed = CFG$seed,
                           verbose = TRUE) {

  .require_external_rb()
  w        <- attr(score_tbl, "weights")$weights
  pool     <- attr(score_tbl, "pool_info")$pool
  metrics  <- names(w)
  n_cars   <- nrow(cars)
  pool_df  <- build_benchmark_pool(pool)

  if (verbose) .log("稳健性分析：iters = ", iters, "，池 = ", pool, "，指标 = ",
                    paste(metrics, collapse = "/"))

  # ---- 点估计 ----
  base_score <- score_tbl %>% arrange(match(Model, cars$Model)) %>% pull(score)
  base_rank  <- rank(-base_score, ties.method = "min")

  # ---- A. 仅基准池重抽样 ----
  pct_boot <- boot_percentiles(cars, pool_df, metrics, iters, seed)
  W_fixed  <- matrix(rep(w, each = iters), nrow = iters)
  colnames(W_fixed) <- metrics
  S_pool   <- score_matrix(pct_boot, W_fixed)
  R_pool   <- rank_matrix(S_pool)

  # ---- B. 仅权重扰动 ----
  W_boot   <- boot_weights(w, iters, seed = seed)
  P_point  <- attr(score_tbl, "percentile_matrix")
  pct_point <- lapply(metrics, function(m) matrix(rep(P_point[[m]], each = iters),
                                                  nrow = iters))
  names(pct_point) <- metrics
  S_wt  <- score_matrix(pct_point, W_boot)
  R_wt  <- rank_matrix(S_wt)

  # ---- C. 联合（主口径，用于填充 CI 列）----
  S_all <- score_matrix(pct_boot, W_boot)
  R_all <- rank_matrix(S_all)

  alpha <- (1 - conf) / 2
  q <- function(x, p) as.numeric(quantile(x, probs = p, na.rm = TRUE))

  summarise_variant <- function(S, R, label) {
    tibble(
      Model          = cars$Model,
      variant        = label,
      score_point    = base_score,
      score_mean     = colMeans(S),
      score_sd       = apply(S, 2, sd),
      score_ci_low   = apply(S, 2, q, alpha),
      score_ci_high  = apply(S, 2, q, 1 - alpha),
      rank_point     = base_rank,
      rank_median    = apply(R, 2, median),
      rank_ci_low    = apply(R, 2, q, alpha),
      rank_ci_high   = apply(R, 2, q, 1 - alpha),
      # 名次稳定性：该车名次落在点估计 ±2 名内的比例
      stability_pm2  = colMeans(abs(R - rep(base_rank, each = nrow(R))) <= 2)
    )
  }

  boot_tbl <- bind_rows(
    summarise_variant(S_pool, R_pool, "pool_resample"),
    summarise_variant(S_wt,   R_wt,   "weight_perturb"),
    summarise_variant(S_all,  R_all,  "combined")
  )

  # ---- D. 留一指标（LOO）----
  loo_tbl <- NULL
  if (isTRUE(CFG$robust$loo_metrics)) {
    P <- as.matrix(P_point[, metrics])
    loo_list <- list()
    for (m in metrics) {
      keep <- setdiff(metrics, m)
      w_loo <- w[keep] / sum(w[keep])
      s_loo <- as.numeric(P[, keep, drop = FALSE] %*% w_loo)
      r_loo <- rank(-s_loo, ties.method = "min")
      loo_list[[m]] <- tibble(
        Model        = cars$Model,
        dropped      = m,
        score_loo    = s_loo,
        rank_loo     = r_loo,
        rank_delta   = r_loo - base_rank
      )
    }
    loo_tbl <- bind_rows(loo_list)
    if (verbose) {
      imp <- loo_tbl %>%
        group_by(dropped) %>%
        summarise(mean_abs_delta = mean(abs(rank_delta)),
                  max_abs_delta  = max(abs(rank_delta)), .groups = "drop") %>%
        arrange(desc(mean_abs_delta))
      .log("留一指标影响（平均名次变动）：")
      print(imp)
    }
  }

  # ---- E. 分级稳定性（切点固定，考察分数扰动下档位是否跳变）----
  grade_stab <- NULL
  cuts <- attr(score_tbl, "grade_cuts")$cuts
  if (!is.null(cuts) && length(cuts) >= 3L) {
    labels <- CFG$grade$labels
    g_mat <- t(apply(S_all, 1, function(x)
      as.integer(cut(x, breaks = cuts, labels = FALSE, include.lowest = TRUE))))
    g_point <- as.integer(cut(base_score, breaks = cuts, labels = FALSE,
                              include.lowest = TRUE))
    probs <- sapply(seq_along(labels), function(g) colMeans(g_mat == g, na.rm = TRUE))
    colnames(probs) <- labels
    grade_stab <- tibble(Model = cars$Model) %>%
      bind_cols(as_tibble(probs)) %>%
      mutate(
        grade_point     = labels[g_point],
        grade_modal     = labels[apply(probs, 1, which.max)],
        grade_stability = apply(probs, 1, max),
        grade_flips     = apply(probs, 1, function(p) sum(p > 0.05) > 1)
      )
    if (verbose) {
      .log("分级稳定性：", sum(!grade_stab$grade_flips), "/", nrow(grade_stab),
           " 辆档位不跳变；平均档位保持概率 ",
           sprintf("%.1f%%", 100 * mean(grade_stab$grade_stability)))
      risky <- grade_stab %>% filter(grade_flips) %>% arrange(grade_stability)
      if (nrow(risky) > 0) {
        .log("档位易跳变的车型（跨档概率均 >5%）：",
             paste(sprintf("%s(%s→%s, %.0f%%)", risky$Model, risky$grade_point,
                           risky$grade_modal, 100 * risky$grade_stability),
                   collapse = "、"))
      }
    }
  }

  # ---- 填充 CI 列 ----
  combined <- boot_tbl %>% filter(variant == "combined")
  aug <- score_tbl %>%
    select(-any_of(c("ci_low", "ci_high", "score_ci_low", "score_ci_high"))) %>%
    left_join(combined %>%
                select(Model, ci_low = rank_ci_low, ci_high = rank_ci_high,
                       score_ci_low, score_ci_high),
              by = "Model")

  if (verbose) {
    .log("名次稳定性（联合口径，±2 名内比例）：中位数 ",
         sprintf("%.1f%%", 100 * median(combined$stability_pm2)),
         "，最低 ", sprintf("%.1f%%", 100 * min(combined$stability_pm2)))
    unstable <- combined %>% filter(stability_pm2 < 0.5) %>% arrange(stability_pm2)
    if (nrow(unstable) > 0) {
      .log("名次不稳定（<50% 概率落在 ±2 名内）的车型：",
           paste(unstable$Model, collapse = "、"))
    }
  }

  list(
    score_tbl      = aug,
    boot           = boot_tbl,
    loo            = loo_tbl,
    grade_stability = grade_stab,
    variants       = c("pool_resample", "weight_perturb", "combined"),
    iters          = iters,
    conf           = conf
  )
}

export_robustness <- function(rb) {
  p1 <- file.path(CFG$paths$tables, "robustness_bootstrap.csv")
  p2 <- file.path(CFG$paths$tables, "robustness_loo.csv")
  p3 <- file.path(CFG$paths$tables, "robustness_grade_stability.csv")
  readr::write_csv(rb$boot, p1, na = "")
  if (!is.null(rb$loo)) readr::write_csv(rb$loo, p2, na = "")
  if (!is.null(rb$grade_stability)) readr::write_csv(rb$grade_stability, p3, na = "")
  .log("已导出稳健性结果：", paste(c(p1, p2, p3), collapse = "、"))
  invisible(c(p1, p2, p3))
}

if (sys.nframe() == 0L) {
  cars <- load_our_cars()
  st   <- compute_scores(cars)
  rb   <- run_robustness(cars, st)
  print(rb$score_tbl %>% select(Model, score, rank, ci_low, ci_high,
                                score_ci_low, score_ci_high) %>% head(12))
  export_robustness(rb)
}
