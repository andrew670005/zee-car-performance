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

cat("\n=== 4. 聚类产物（05）===\n")
f <- file.path(CFG$paths$tables, "cluster_labels.csv")
if (file.exists(f)) {
  cl <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(cl) == 38L, "聚类标签 38 行")
  assert(all(c("Model", "cluster_kmeans", "cluster_hclust",
               "cluster_dbscan", "cluster_gmm") %in% names(cl)), "标签列齐全")
  assert(!anyDuplicated(cl$Model), "聚类标签 Model 无重复")
} else cat("  [SKIP] cluster_labels.csv 不存在\n")

f <- file.path(CFG$paths$tables, "cluster_k_selection.csv")
if (file.exists(f)) {
  ks <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(c("k", "silhouette", "gap", "ch", "db", "wss") %in% names(ks)),
         "k 选择含五准则")
  assert(all(ks$silhouette >= -1 & ks$silhouette <= 1), "轮廓系数在 [-1,1]")
} else cat("  [SKIP] cluster_k_selection.csv 不存在\n")

f <- file.path(CFG$paths$tables, "cluster_stability.csv")
if (file.exists(f)) {
  cs <- readr::read_csv(f, show_col_types = FALSE)
  ari_col <- intersect(c("mean_ari", "ari_mean"), names(cs))[1]
  if (!is.na(ari_col)) {
    assert(all(cs[[ari_col]] >= -1 & cs[[ari_col]] <= 1), "稳定性 ARI 在 [-1,1]")
    assert(max(cs[[ari_col]]) < 0.75,
           "如实记录：无方法达到稳定标准（ARI<0.75）",
           sprintf("最大值 %.3f", max(cs[[ari_col]])))
  }
} else cat("  [SKIP] cluster_stability.csv 不存在\n")

cat("\n=== 5. 圈速产物（06）===\n")
f <- file.path(CFG$paths$tables, "laptime_predictions.csv")
if (file.exists(f)) {
  lp <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(lp) == 38L, "圈速预测 38 行")
  assert(all(c("lap_nurburgring_pred", "lap_topgear_pred",
               "lap_lightning_pred") %in% names(lp)), "三个圈速预测列齐全")
  assert(all(lp$lap_nurburgring_pred > 0, na.rm = TRUE), "纽北预测为正")
  assert("reliability_flag" %in% names(lp), "含 reliability_flag 风险标记")
} else cat("  [SKIP] laptime_predictions.csv 不存在\n")

f <- file.path(CFG$paths$tables, "laptime_model_metrics.csv")
if (file.exists(f)) {
  lm <- readr::read_csv(f, show_col_types = FALSE)
  assert(length(unique(lm$target)) == 3L, "三个圈速目标分别建模")
  if ("r2" %in% names(lm)) assert(all(lm$r2 <= 1, na.rm = TRUE), "R² 不超过 1")
} else cat("  [SKIP] laptime_model_metrics.csv 不存在\n")

cat("\n=== 6. ML 产物（07）===\n")
f <- file.path(CFG$paths$tables, "ml_predictions.csv")
if (file.exists(f)) {
  mp <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(mp) == 38L, "ML 预测 38 行")
  assert(all(c("p_sportscar_rf", "p_sportscar_gbm",
               "p_sportscar_ens") %in% names(mp)), "三个概率列齐全")
  assert(all(mp$p_sportscar_ens >= 0 & mp$p_sportscar_ens <= 1,
             na.rm = TRUE), "概率在 [0,1]")
} else cat("  [SKIP] ml_predictions.csv 不存在\n")

f <- file.path(CFG$paths$tables, "ml_drift.csv")
if (file.exists(f)) {
  md <- readr::read_csv(f, show_col_types = FALSE)
  smd_col <- intersect(c("smd", "SMD", "standardized_mean_diff"), names(md))[1]
  if (!is.na(smd_col)) {
    assert(any(abs(md[[smd_col]]) > 1, na.rm = TRUE),
           "如实记录：存在强分布漂移（|SMD|>1）",
           sprintf("最大 |SMD| = %.2f", max(abs(md[[smd_col]]), na.rm = TRUE)))
  }
} else cat("  [SKIP] ml_drift.csv 不存在\n")

cat("\n=== 7. 可视化产物（08）===\n")
figs <- c("fig01_ranking.png", "fig02_radar.png", "fig03_parallel.png",
          "fig04_corr.png", "fig05_grade_compare.png", "fig06_alluvial.png",
          "fig07_method_agreement.png")
for (fn in figs) {
  p <- file.path(CFG$paths$figures, fn)
  assert(file.exists(p) && file.size(p) > 20000,
         paste0("图存在且非空白：", fn),
         if (file.exists(p)) sprintf("%d 字节", file.size(p)) else "缺失")
}
for (fn in c("compare.html", "ranking.html")) {
  p <- file.path(CFG$paths$output, "interactive", fn)
  assert(file.exists(p) && file.size(p) > 100000,
         paste0("交互 HTML 存在：", fn),
         if (file.exists(p)) sprintf("%d 字节", file.size(p)) else "缺失")
}

cat("\n=== 8. 基准池敏感性产物（10）===\n")
f <- file.path(CFG$paths$tables, "pool_sensitivity_agreement.csv")
if (file.exists(f)) {
  ps <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(ps$spearman >= -1 & ps$spearman <= 1, na.rm = TRUE), "Spearman 在 [-1,1]")
  assert("cohen_kappa" %in% names(ps), "含 Cohen's kappa")
  if ("top10_overlap" %in% names(ps)) {
    assert(min(ps$top10_overlap, na.rm = TRUE) <= 1, "Top10 重叠率 ≤ 1")
  }
} else cat("  [SKIP] pool_sensitivity_agreement.csv 不存在\n")

f <- file.path(CFG$paths$tables, "pool_sensitivity_scores.csv")
if (file.exists(f)) {
  psc <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(psc) == 6L * 38L, "6 口径 × 38 辆 = 228 行", sprintf("实际 %d", nrow(psc)))
  assert(!anyNA(psc$rank), "各口径排名无 NA")
} else cat("  [SKIP] pool_sensitivity_scores.csv 不存在\n")

cat("\n=== 9. 制动多重插补产物（11）===\n")
f <- file.path(CFG$paths$tables, "mi_brake_pooled.csv")
if (file.exists(f)) {
  mp <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(mp) == 38L, "MI 合并表 38 行")
  assert(all(mp$s_full_fmi >= 0 & mp$s_full_fmi <= 1, na.rm = TRUE), "FMI 在 [0,1]")
  assert(all(mp$s_full_ci_low <= mp$s_full_est + 1e-9 &
             mp$s_full_est <= mp$s_full_ci_high + 1e-9, na.rm = TRUE),
         "点估计落在 Rubin 置信区间内")
} else cat("  [SKIP] mi_brake_pooled.csv 不存在\n")

f <- file.path(CFG$paths$tables, "mi_brake_masking.csv")
if (file.exists(f)) {
  mm <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(mm$RMSE > 0, na.rm = TRUE), "掩码 RMSE 为正")
  if ("coverage_90" %in% names(mm)) {
    assert(all(mm$coverage_90 >= 0 & mm$coverage_90 <= 1, na.rm = TRUE),
           "覆盖率在 [0,1]")
  }
} else cat("  [SKIP] mi_brake_masking.csv 不存在\n")

cat("\n=== 10. 外部锚定聚类产物（12）===\n")
f <- file.path(CFG$paths$tables, "transfer_cluster_assignment.csv")
if (file.exists(f)) {
  ta <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(ta) == 38L, "锚定分配 38 行")
  assert(!anyDuplicated(ta$Model), "锚定分配 Model 无重复")
} else cat("  [SKIP] transfer_cluster_assignment.csv 不存在\n")

f <- file.path(CFG$paths$tables, "transfer_cluster_stability.csv")
if (file.exists(f)) {
  ts <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(ts$mean_ari >= -1 & ts$mean_ari <= 1, na.rm = TRUE), "锚定 ARI 在 [-1,1]")
} else cat("  [SKIP] transfer_cluster_stability.csv 不存在\n")

cat("\n=== 11. 圈速 v2 产物（13）===\n")
f <- file.path(CFG$paths$tables, "laptime_v2_comparison.csv")
if (file.exists(f)) {
  l2 <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(l2) == 3L, "三个圈速目标", sprintf("实际 %d", nrow(l2)))
  assert(all(c("v1_nested_rmse", "v2_nested_rmse") %in% names(l2)),
         "含 v1/v2 嵌套 CV 指标")
} else cat("  [SKIP] laptime_v2_comparison.csv 不存在\n")

cat("\n=== 12. 旧版对照产物（14）===\n")
f <- file.path(CFG$paths$tables, "legacy_compare_reproduction.csv")
if (file.exists(f)) {
  lr <- readr::read_csv(f, show_col_types = FALSE)
  # 该表含两套口径：old34_n20（与旧报告同口径，应精确复现）与 all38_n23（加入 3 辆后重算，
  # PCA 载荷改变，最大漂移约 0.70 —— 这是预期行为，不是错误）
  top10 <- lr %>%
    filter(as.character(is_old_top10) %in% c("TRUE", "1", "T"))
  if ("scope" %in% names(top10)) {
    top10_20 <- top10 %>% filter(scope == "old34_n20")
    if (nrow(top10_20) > 0) top10 <- top10_20
  }
  if (nrow(top10) > 0) {
    assert(nrow(top10) == 10L, "旧 Top10 共 10 条（old34_n20 口径）",
           sprintf("实际 %d", nrow(top10)))
    assert(max(top10$abs_error, na.rm = TRUE) < 1e-6,
           "旧 PC1 复现误差 < 1e-6（old34_n20 口径）",
           sprintf("最大 %.3e", max(top10$abs_error, na.rm = TRUE)))
  }
  # 23 辆口径应如实记录漂移（不是错误）
  if ("scope" %in% names(lr)) {
    drift <- lr %>%
      filter(scope == "all38_n23",
             as.character(is_old_top10) %in% c("TRUE", "1", "T"))
    if (nrow(drift) > 0) {
      assert(max(drift$abs_error, na.rm = TRUE) > 1e-3,
             "如实记录：23 辆口径下旧 PC1 发生漂移（样本敏感性）",
             sprintf("最大漂移 %.4f", max(drift$abs_error, na.rm = TRUE)))
    }
  }
} else cat("  [SKIP] legacy_compare_reproduction.csv 不存在\n")

f <- file.path(CFG$paths$tables, "legacy_compare_dropped.csv")
if (file.exists(f)) {
  ld <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(ld) == 15L, "旧法丢弃 15 辆", sprintf("实际 %d", nrow(ld)))
  assert(all(ld$new_rank_global >= 1 & ld$new_rank_global <= 38), "新排名在 [1,38]")
} else cat("  [SKIP] legacy_compare_dropped.csv 不存在\n")

cat("\n=== 13. 权重模拟器产物（15）===\n")
p <- file.path(CFG$paths$output, "interactive", "weight_simulator.html")
if (file.exists(p)) {
  sz <- file.size(p)
  assert(sz > 20000 && sz < 500 * 1024, "模拟器体积合理（20KB–500KB）",
         sprintf("%.1f KB", sz / 1024))
  h <- paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  ext <- length(gregexpr("https?://", h)[[1]])
  if (ext == 1 && gregexpr("https?://", h)[[1]][1] == -1) ext <- 0
  assert(ext == 0, "模拟器无外部 http(s) 依赖", sprintf("命中 %d 次", ext))
  assert(grepl("ZEEWeightCore", h, fixed = TRUE), "含 JS 计算核心")
} else cat("  [SKIP] weight_simulator.html 不存在\n")

cat("\n=== 14. 扩展数据集（16）===\n")
p <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
if (file.exists(p)) {
  ms <- readr::read_csv(p, show_col_types = FALSE)
  assert(nrow(ms) == 5898L, "严格合并表 5,898 行", sprintf("实际 %d", nrow(ms)))
  assert(sum(ms$source == "own") == 38L, "自有 38 辆全部保留")
  assert(all(ms$source %in% c("own", "external")), "source 仅 own/external")
  assert(!anyDuplicated(ms$Model), "Model 全局唯一")
  assert(all(!is.na(ms$hp) & !is.na(ms$torque) & !is.na(ms$maxsp) &
             !is.na(ms$spup) & !is.na(ms$weight)), "核心 5 指标零 NA")
  assert(sum(ms$body_style %in% c("SUV", "Crossover"), na.rm = TRUE) > 1000,
         "含充足 SUV/Crossover 同级样本",
         sprintf("%d 辆", sum(ms$body_style %in% c("SUV", "Crossover"), na.rm = TRUE)))
  # 严格版不应含被误标为 Petrol 的电动车
  assert(!any(grepl("Tesla Model S|Bolt EV|BMW i3|BMW i8", ms$Model, ignore.case = TRUE)),
         "严格版已剔除误标为 Petrol 的电动/混动车")
} else cat("  [SKIP] merged_cars_strict.csv 不存在\n")

cat("\n=== 15. 同级分组与标杆车（17）===\n")
f <- file.path(CFG$paths$tables, "peer_group_overview.csv")
if (file.exists(f)) {
  ov <- readr::read_csv(f, show_col_types = FALSE)
  assert(ov$n_groups[1] >= 20L, "分组数合理", sprintf("%d 组", ov$n_groups[1]))
  assert(ov$min_group_size[1] >= 15L, "每组 n >= 15",
         sprintf("最小 %d", ov$min_group_size[1]))
  assert(ov$n_benchmark_own[1] == 0L, "标杆车全部为外部车（strict 后）")
} else cat("  [SKIP] peer_group_overview.csv 不存在\n")

f <- file.path(CFG$paths$tables, "peer_group_own_positions.csv")
if (file.exists(f)) {
  op <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(op) == 38L, "自有车定位 38 行")
  assert(!anyNA(op$peer_group), "自有 38 辆全部有同级组")
  assert(all(op$rel_pct >= 0 & op$rel_pct <= 100, na.rm = TRUE), "组内百分位在 [0,100]")
  assert(all(is.finite(op$rel_index), na.rm = TRUE), "相对标杆指数无 Inf/NA")
} else cat("  [SKIP] peer_group_own_positions.csv 不存在\n")

f <- file.path(CFG$paths$tables, "peer_group_benchmarks.csv")
if (file.exists(f)) {
  bm <- readr::read_csv(f, show_col_types = FALSE)
  assert(!anyDuplicated(bm$peer_group), "每组恰好一辆标杆")
  assert(all(bm$benchmark_is_own %in% c(FALSE, "FALSE")), "标杆均为外部车")
} else cat("  [SKIP] peer_group_benchmarks.csv 不存在\n")

cat("\n=== 16. 合并集评分与定位（18）===\n")
f <- file.path(CFG$paths$tables, "merged_own_positioning.csv")
if (file.exists(f)) {
  mo <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(mo) == 38L, "合并集自有车定位 38 行")
  assert(all(mo$rank >= 1 & mo$rank <= 5898, na.rm = TRUE), "合并排名在 [1,5898]")
  assert(all(mo$score >= 0 & mo$score <= 100, na.rm = TRUE), "合并分数在 [0,100]")
  if ("old_score" %in% names(mo)) {
    cc <- suppressWarnings(cor(mo$old_score, mo$score, use = "complete.obs"))
    assert(cc > 0.99, "新旧分数高度一致（Spearman/Pearson > 0.99）",
           sprintf("r = %.4f", cc))
  }
} else cat("  [SKIP] merged_own_positioning.csv 不存在\n")

f <- file.path(CFG$paths$tables, "merged_grade_cuts.csv")
if (file.exists(f)) {
  gc2 <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(gc2) >= 2L, "含 38 辆与合并集两套切点")
  assert(all(gc2$cut1 < gc2$cut2, na.rm = TRUE), "切点有序")
} else cat("  [SKIP] merged_grade_cuts.csv 不存在\n")

f <- file.path(CFG$paths$tables, "merged_self_inclusion_summary.csv")
if (file.exists(f)) {
  si <- readr::read_csv(f, show_col_types = FALSE)
  if ("max_abs" %in% names(si) && "metric" %in% names(si)) {
    pct_rows <- si %>% filter(grepl("pct", metric, ignore.case = TRUE))
    if (nrow(pct_rows) > 0) {
      assert(max(pct_rows$max_abs, na.rm = TRUE) < 0.1,
             "自指偏差可忽略（百分位差 < 0.1 pp）",
             sprintf("最大 %.4f pp", max(pct_rows$max_abs, na.rm = TRUE)))
    }
  }
} else cat("  [SKIP] merged_self_inclusion_summary.csv 不存在\n")

f <- file.path(CFG$paths$tables, "merged_suv_sensitivity.csv")
if (file.exists(f)) {
  sv <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(sv) >= 3L, "含自有 3 辆 SUV 的池敏感性")
  if ("scenario" %in% names(sv)) {
    assert(any(grepl("suv", sv$scenario, ignore.case = TRUE)),
           "含 SUV 校准池对照场景")
  }
} else cat("  [SKIP] merged_suv_sensitivity.csv 不存在\n")

cat("\n=== 17. 车身分层百分位（19）===\n")
f <- file.path(CFG$paths$tables, "stratified_suv_check.csv")
if (file.exists(f)) {
  sv <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(sv) == 3L, "含自有 3 辆 SUV")
  if (all(c("score_current", "score_expanded_strat") %in% names(sv))) {
    assert(all(sv$score_expanded_strat > sv$score_current),
           "新口径下 SUV 分数高于现行（池错配被修复）",
           sprintf("%.2f -> %.2f", mean(sv$score_current), mean(sv$score_expanded_strat)))
  }
} else cat("  [SKIP] stratified_suv_check.csv 不存在\n")

f <- file.path(CFG$paths$tables, "stratified_comparison_summary.csv")
if (file.exists(f)) {
  sc <- readr::read_csv(f, show_col_types = FALSE)
  if ("spearman_rank" %in% names(sc)) {
    assert(all(sc$spearman_rank >= -1 & sc$spearman_rank <= 1, na.rm = TRUE),
           "口径间 Spearman 在 [-1,1]")
  }
} else cat("  [SKIP] stratified_comparison_summary.csv 不存在\n")

cat("\n=== 18. 跨口径共识排名（20）===\n")
f <- file.path(CFG$paths$tables, "consensus_ranking.csv")
if (file.exists(f)) {
  cr <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(cr) == 38L, "共识排名 38 行")
  assert(setequal(cr$consensus_rank, 1:38), "共识排名是 1..38 的排列")
  # 注意：consensus_rank 是**重排后的 1..38 名次**，不是 6 口径名次的均值；
  #       重排后的相对位置可以合理地落在单车 [rank_min, rank_max] 之外
  #       （例如 Audi RS4：均值 31.33、区间 31–32，但重排后第 33）。
  #       真正应落在区间内的是 rank_mean_value（6 口径名次的算术平均）。
  if (all(c("rank_min", "rank_max", "rank_mean_value") %in% names(cr))) {
    assert(all(cr$rank_mean_value >= cr$rank_min - 1e-9 &
               cr$rank_mean_value <= cr$rank_max + 1e-9),
           "6 口径名次均值落在 [rank_min, rank_max] 内",
           sprintf("违反 %d 辆",
                   sum(cr$rank_mean_value < cr$rank_min - 1e-9 |
                       cr$rank_mean_value > cr$rank_max + 1e-9)))
    assert(all(cr$rank_min <= cr$rank_max), "区间有序（min <= max）")
    assert(all(cr$rank_min >= 1 & cr$rank_max <= 38), "区间在 [1,38]")
  }
  if ("stability_class" %in% names(cr)) {
    assert(!anyNA(cr$stability_class), "稳定性分类无 NA")
  }
} else cat("  [SKIP] consensus_ranking.csv 不存在\n")

f <- file.path(CFG$paths$tables, "consensus_agreement.csv")
if (file.exists(f)) {
  ca <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(ca) == 6L, "6 个口径", sprintf("实际 %d", nrow(ca)))
  assert(sum(ca$is_primary, na.rm = TRUE) == 1L, "恰好一个主口径")
  if ("is_closest" %in% names(ca)) {
    assert(sum(ca$is_closest, na.rm = TRUE) == 1L, "恰好一个最接近共识的口径")
    assert(!isTRUE(ca$is_closest[ca$is_primary %in% c(TRUE, "TRUE")]),
           "如实记录：主口径不是最接近共识的口径")
  }
} else cat("  [SKIP] consensus_agreement.csv 不存在\n")

f <- file.path(CFG$paths$tables, "consensus_bootstrap_summary.csv")
if (file.exists(f)) {
  cb <- readr::read_csv(f, show_col_types = FALSE)
  if (all(c("is_canonical", "is_primary", "mean_rank_sd") %in% names(cb))) {
    canon <- cb %>% filter(as.character(is_canonical) %in% c("TRUE", "1"))
    prim  <- cb %>% filter(as.character(is_primary) %in% c("TRUE", "1"))
    if (nrow(canon) == 1 && nrow(prim) == 1) {
      assert(canon$mean_rank_sd < prim$mean_rank_sd,
             "共识排名比主口径更稳（SD 更低）",
             sprintf("共识 %.3f vs 主口径 %.3f", canon$mean_rank_sd, prim$mean_rank_sd))
    }
  }
} else cat("  [SKIP] consensus_bootstrap_summary.csv 不存在\n")

cat("\n=== 19. 分级切点方案（21）===\n")
f <- file.path(CFG$paths$tables, "grade_cut_comparison.csv")
if (file.exists(f)) {
  g <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(g$cut1 < g$cut2, na.rm = TRUE), "切点有序")
  assert(all(abs(g$share_general + g$share_advanced + g$share_superior - 1) < 1e-6,
             na.rm = TRUE), "各档占比和为 1")
  assert(all(g$n_general + g$n_advanced + g$n_superior == g$n, na.rm = TRUE),
         "各档数量和等于总体规模")
  if ("kappa_cross_pop" %in% names(g)) {
    km <- g %>% filter(scheme == "kmeans_1d")
    if (nrow(km) > 0) {
      assert(max(km$kappa_cross_pop, na.rm = TRUE) < 0.5,
             "如实记录：kmeans 切点跨总体一致性低（kappa<0.5）",
             sprintf("最大 kappa %.3f", max(km$kappa_cross_pop, na.rm = TRUE)))
    }
  }
} else cat("  [SKIP] grade_cut_comparison.csv 不存在\n")

f <- file.path(CFG$paths$tables, "grade_cut_recommendation.csv")
if (file.exists(f)) {
  gr <- readr::read_csv(f, show_col_types = FALSE)
  assert(nrow(gr) >= 3L, "至少 3 个目标的推荐")
  assert(!anyNA(gr$recommended_scheme), "推荐方案无 NA")
} else cat("  [SKIP] grade_cut_recommendation.csv 不存在\n")

cat("\n=== 20. 权重稳定性（22）===\n")
f <- file.path(CFG$paths$tables, "weight_stability_trajectory.csv")
if (file.exists(f)) {
  wt <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(wt$weight >= 0 & wt$weight <= 1, na.rm = TRUE), "权重在 [0,1]")
  if (all(c("sample_size", "method", "metric", "weight") %in% names(wt))) {
    ent_hp <- wt %>% filter(method == "entropy", metric == "hp")
    if (nrow(ent_hp) > 1) {
      assert(max(ent_hp$weight) > min(ent_hp$weight) + 0.1,
             "如实记录：entropy 的 hp 权重随样本量显著漂移",
             sprintf("%.3f -> %.3f", min(ent_hp$weight), max(ent_hp$weight)))
    }
  }
} else cat("  [SKIP] weight_stability_trajectory.csv 不存在\n")

f <- file.path(CFG$paths$tables, "weight_stability_schemes.csv")
if (file.exists(f)) {
  ws <- readr::read_csv(f, show_col_types = FALSE)
  assert(all(abs(ws$w_hp + ws$w_torque + ws$w_maxsp + ws$w_spup + ws$w_weight - 1) < 1e-6,
             na.rm = TRUE), "各方案权重和为 1")
  assert(all(ws$w_hp > 0 & ws$w_weight > 0, na.rm = TRUE), "权重均为正")
} else cat("  [SKIP] weight_stability_schemes.csv 不存在\n")

cat("\n=== 结果 ===\n")
cat(sprintf("通过 %d 项，失败 %d 项\n", pass, fail))
if (fail > 0) quit(status = 1)
