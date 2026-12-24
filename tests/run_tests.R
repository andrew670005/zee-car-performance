# =====================================================================
# tests/run_tests.R — 关键不变量断言（可重复执行）
# ---------------------------------------------------------------------
# 用法：Rscript tests/run_tests.R
# 任何一条断言失败都会以非零状态退出，便于 CI/手工复核。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))
source("R/00_config.R")
source("R/01_data.R")

pass <- 0L; fail <- 0L
assert <- function(cond, label, detail = "") {
  ok <- isTRUE(cond)
  if (ok) {
    pass <<- pass + 1L
    cat("  [PASS] ", label, "\n", sep = "")
  } else {
    fail <<- fail + 1L
    cat("  [FAIL] ", label, if (nzchar(detail)) paste0(" —— ", detail) else "", "\n", sep = "")
  }
  invisible(ok)
}

cat("\n=== 1. 数据层 ===\n")
cars <- load_our_cars(verbose = FALSE)
assert(nrow(cars) == 38L, "样本量为 38")
assert(!anyDuplicated(cars$Model), "Model 无重复")
assert(sum(is.na(cars$level)) == 0L, "level 无缺失")
assert(all(CFG$core_metrics %in% names(cars)), "核心指标列齐全")
assert(all(!is.na(cars$hp)) && all(!is.na(cars$weight)), "核心指标无缺失")

lc <- check_legacy_consistency(cars)
assert(lc$ok, "旧报告一致性（10/24/20）",
       sprintf("实际 %s/%s/%s", lc$legacy_perf_car, lc$legacy_supercar, lc$legacy_pca_n))

assert(sum(cars$category == "Performance_Car") == 14L, "Performance_Car = 14（含新增 4 辆）")
assert(sum(cars$category == "Supercar") == 24L, "Supercar = 24")
assert(sum(is.na(cars$bkmr)) == 15L, "bkmr 缺失 15 条")
assert(abs(cars$ratio[1] - cars$hp[1] / cars$weight[1]) < 1e-9, "ratio = hp/weight 口径一致")

cat("\n=== 2. 评分层 ===\n")
if (file.exists(file.path(CFG$root, "R", "02_external.R")) &&
    file.exists(file.path(CFG$root, "R", "03_scoring.R"))) {
  source(file.path(CFG$root, "R", "02_external.R"))
  source(file.path(CFG$root, "R", "03_scoring.R"))
  st <- compute_scores(cars, verbose = FALSE)

  assert(nrow(st) == 38L, "评分表 38 行")
  assert(all(st$score >= 0 & st$score <= 100), "综合分落在 [0,100]")
  assert(!anyNA(st$score), "综合分无缺失")
  assert(all(st$pct_hp >= 0 & st$pct_hp <= 100), "百分位落在 [0,100]")

  # 方向正确性：hp 越高 pct_hp 越高；spup 越低 pct_spup 越高
  assert(cor(st$hp, st$pct_hp, method = "spearman") > 0.99, "pct_hp 与 hp 正相关")
  assert(cor(st$spup, st$pct_spup, method = "spearman") < -0.99, "pct_spup 与 spup 负相关（方向已反转）")
  assert(cor(st$weight, st$pct_weight, method = "spearman") < -0.99, "pct_weight 与 weight 负相关")

  # 排名与分数一致
  assert(identical(st$rank, as.integer(rank(-st$score, ties.method = "min"))),
         "rank 与 score 一致")

  # 分级
  assert(length(levels(st$grade)) == 3L, "分级为 3 档")
  assert(all(table(st$grade) > 0), "每档都有车",
         paste(names(table(st$grade)), table(st$grade), sep = "=", collapse = ", "))

  # 权重
  w <- attr(st, "weights")$weights
  assert(abs(sum(w) - 1) < 1e-8, "权重和为 1")
  assert(all(w > 0), "权重均为正")

  # PCA 方向已被数据驱动确认
  pca <- attr(st, "pca")
  assert(!is.null(pca$flipped), "PCA 方向标记存在")
  assert(cor(pca$score, st$s_equal, use = "complete.obs") > 0,
         "PCA PC1 与等权分正相关（方向正确）")

  # 方法一致性
  ag <- method_agreement(st)
  sp <- ag$spearman
  assert(min(sp, na.rm = TRUE) > 0.5, "各方法 Spearman 相关均 > 0.5",
         sprintf("最小值 %.3f", min(sp, na.rm = TRUE)))

  cat("\n=== 3. 稳健性层 ===\n")
  if (file.exists(file.path(CFG$root, "R", "04_robustness.R"))) {
    source(file.path(CFG$root, "R", "04_robustness.R"))
    rb <- run_robustness(cars, st, iters = 300L, verbose = FALSE)
    st2 <- rb$score_tbl
    assert(all(!is.na(st2$ci_low)) && all(!is.na(st2$ci_high)), "名次区间已填充")
    assert(all(st2$ci_low <= st2$rank + 1e-9 & st2$rank <= st2$ci_high + 1e-9),
           "名次落在置信区间内")
    assert(all(st2$score_ci_low <= st2$score + 1e-9 &
               st2$score <= st2$score_ci_high + 1e-9), "分数落在置信区间内")
    assert(all(st2$ci_low >= 1 & st2$ci_high <= 38), "名次区间在 [1,38]")
    assert(!is.null(rb$loo), "留一指标结果存在")
  } else {
    cat("  [SKIP] 04_robustness.R 不存在\n")
  }
} else {
  cat("  [SKIP] 02_external.R 或 03_scoring.R 不存在\n")
}

cat("\n=== 结果 ===\n")
cat(sprintf("通过 %d 项，失败 %d 项\n", pass, fail))
if (fail > 0) quit(status = 1)
