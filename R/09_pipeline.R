# =====================================================================
# 09_pipeline.R — 流水线装配（run_all.R 与报告共用）
# ---------------------------------------------------------------------
# build_pipeline() 完成"数据 → 评分 → 稳健性 → 聚类 → 圈速 → ML → 可视化"
# 全过程并返回 results 列表；不渲染报告。
#
# 设计：
#   * 每个阶段独立 tryCatch，某模块缺失或失败时记录警告并继续，
#     保证子模块逐步就绪过程中流水线仍可运行；
#   * 阶段间通过 score_tbl 合并列（cluster / lap_* / p_sportscar）。
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

PIPELINE_STAGES <- c("data", "score", "robust", "cluster", "laptime", "ml", "viz",
                     "pool_sens", "transfer", "legacy", "mi", "laptime_v2", "simulator",
                     "extended", "peer", "merged",
                     "stratified", "consensus", "gradecut", "weightstab")

build_pipeline <- function(stages = PIPELINE_STAGES, verbose = TRUE) {
  results <- list()
  warnings_collected <- character()

  .logp <- function(...) if (verbose) .log(...)

  try_stage <- function(name, expr) {
    .logp("========== 阶段：", name, " ==========")
    out <- tryCatch(
      withCallingHandlers(
        expr,
        warning = function(w) {
          msg <- conditionMessage(w)
          if (!grepl("built under R version", msg)) {
            warnings_collected <<- c(warnings_collected, paste0("[", name, "] ", msg))
          }
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        msg <- paste0("[", name, "] 失败：", conditionMessage(e))
        warnings_collected <<- c(warnings_collected, msg)
        .logp("!! ", msg)
        NULL
      }
    )
    if (is.null(out)) .logp("阶段 ", name, " 未产出结果，后续依赖它的步骤将跳过。")
    out
  }

  load_module <- function(file) {
    f <- file.path(CFG$root, "R", file)
    if (!file.exists(f)) {
      warnings_collected <<- c(warnings_collected, paste0("模块缺失：R/", file))
      .logp("!! 模块缺失：R/", file)
      return(FALSE)
    }
    source(f, local = FALSE)
    TRUE
  }

  # ---- 1. 数据 ----
  load_module("01_data.R")
  cars <- if ("data" %in% stages) {
    try_stage("data", { d <- load_our_cars(verbose = verbose); export_canonical(d); d })
  } else {
    try_stage("data", load_our_cars(verbose = FALSE))
  }
  if (is.null(cars)) return(list(warnings = warnings_collected))

  # ---- 2. 评分 ----
  score_tbl <- NULL
  if ("score" %in% stages) {
    if (load_module("02_external.R") && load_module("03_scoring.R")) {
      score_tbl <- try_stage("score", compute_scores(cars, verbose = verbose))
    }
  }

  # ---- 3. 稳健性 ----
  if (!is.null(score_tbl) && "robust" %in% stages) {
    if (load_module("04_robustness.R")) {
      rb <- try_stage("robust", run_robustness(cars, score_tbl, verbose = verbose))
      if (!is.null(rb)) {
        score_tbl <- rb$score_tbl
        try_stage("robust-export", export_robustness(rb))
        results$robust <- rb
      }
    }
  }

  # ---- 4. 聚类 ----
  if ("cluster" %in% stages) {
    if (load_module("05_clustering.R")) {
      cl <- try_stage("cluster", run_clustering(cars))
      if (!is.null(cl) && !is.null(score_tbl) && !is.null(cl$labels)) {
        lab <- cl$labels
        key <- intersect(c("cluster_kmeans", "cluster"), names(lab))[1]
        if (!is.na(key)) {
          score_tbl <- score_tbl %>%
            select(-any_of("cluster")) %>%
            left_join(lab %>% select(Model, cluster = all_of(key)), by = "Model")
          .logp("已并入聚类标签（来源列：", key, "）")
        }
        results$cluster <- cl
      }
    }
  }

  # ---- 5. 圈速预测 ----
  if ("laptime" %in% stages) {
    if (load_module("06_laptime.R")) {
      lt <- try_stage("laptime", {
        dat <- load_laptime_data(verbose = verbose)
        mdl <- fit_laptime_models(dat, verbose = verbose)
        pred <- predict_laptime(mdl, cars)
        list(data = dat, models = mdl, pred = pred)
      })
      if (!is.null(lt) && !is.null(score_tbl) && !is.null(lt$pred)) {
        keep <- intersect(c("Model", "lap_nurburgring_pred", "lap_topgear_pred",
                            "lap_lightning_pred"), names(lt$pred))
        score_tbl <- score_tbl %>%
          select(-any_of(c("lap_nurburgring_pred", "lap_topgear_pred", "lap_lightning_pred"))) %>%
          left_join(lt$pred %>% select(all_of(keep)), by = "Model")
        results$laptime <- lt
        .logp("已并入圈速预测")
      }
    }
  }

  # ---- 6. 机器学习分级 ----
  if ("ml" %in% stages) {
    if (load_module("07_ml_grade.R")) {
      ml <- try_stage("ml", {
        sc  <- load_sportscars(verbose = verbose)
        mdl <- fit_sportscar_models(sc, verbose = verbose)
        pred <- predict_sportscar(mdl, cars)
        val <- validate_against_our_labels(pred, cars)
        list(data = sc, models = mdl, pred = pred, validation = val)
      })
      if (!is.null(ml) && !is.null(score_tbl) && !is.null(ml$pred)) {
        score_tbl <- score_tbl %>%
          select(-any_of("p_sportscar")) %>%
          left_join(ml$pred %>% select(Model, p_sportscar = any_of("p_sportscar_ens")),
                    by = "Model")
        results$ml <- ml
        .logp("已并入外部跑车概率（仅作外部先验，不参与排序）")
      }
    }
  }

  # ---- 7. 导出最终评分表 ----
  if (!is.null(score_tbl)) {
    p <- file.path(CFG$paths$tables, "scores_final.csv")
    readr::write_csv(score_tbl, p, na = "")
    .logp("已导出最终评分表：", p, "（", nrow(score_tbl), " 行 × ", ncol(score_tbl), " 列）")
    results$score_tbl <- score_tbl
    if (exists("export_scores", mode = "function")) {
      try_stage("score-export", export_scores(score_tbl))
    }
  }

  # ---- 8. 可视化 ----
  if (!is.null(score_tbl) && "viz" %in% stages) {
    if (load_module("08_viz.R")) {
      results$figures <- try_stage("viz", render_all_figures(score_tbl, cars))
    }
  }

  # ---- 9. 基准池 × 权重基准敏感性（10）----
  if (!is.null(score_tbl) && "pool_sens" %in% stages) {
    if (load_module("10_pool_sensitivity.R")) {
      ps <- try_stage("pool_sens", {
        r <- run_pool_sensitivity(cars, verbose = verbose)
        export_pool_sensitivity(r)
        r
      })
      if (!is.null(ps)) results$pool_sens <- ps
    }
  }

  # ---- 10. 外部锚定聚类（12）----
  if ("transfer" %in% stages) {
    if (load_module("12_transfer_cluster.R")) {
      tc <- try_stage("transfer", {
        r <- run_transfer_cluster(cars, verbose = verbose)
        export_transfer_cluster(r)
        r
      })
      if (!is.null(tc)) results$transfer <- tc
    }
  }

  # ---- 11. 旧版对照（14）----
  if (!is.null(score_tbl) && "legacy" %in% stages) {
    if (load_module("14_legacy_compare.R")) {
      lg <- try_stage("legacy", {
        r <- run_legacy_compare(cars, score_tbl = score_tbl, verbose = verbose)
        export_legacy_compare(r)
        r
      })
      if (!is.null(lg)) results$legacy <- lg
    }
  }

  # ---- 12. 制动维度多重插补（11）----
  if (!is.null(score_tbl) && "mi" %in% stages) {
    if (load_module("11_mi_brake.R")) {
      mi <- try_stage("mi", {
        r <- run_mi_brake(cars, score_tbl, verbose = verbose)
        export_mi_brake(r)
        r
      })
      if (!is.null(mi)) results$mi <- mi
    }
  }

  # ---- 13. 圈速模型 v2（13）----
  if ("laptime_v2" %in% stages) {
    if (load_module("13_laptime_v2.R")) {
      l2 <- try_stage("laptime_v2", {
        r <- run_laptime_v2(cars, verbose = verbose)
        export_laptime_v2(r)
        r
      })
      if (!is.null(l2)) results$laptime_v2 <- l2
    }
  }

  # ---- 14. 交互式权重模拟器（15）----
  if (!is.null(score_tbl) && "simulator" %in% stages) {
    if (load_module("15_weight_simulator.R")) {
      sim <- try_stage("simulator", {
        s <- build_weight_simulator(score_tbl, verbose = verbose)
        run_weight_simulator_checks(s, verbose = verbose)
        s
      })
      if (!is.null(sim)) results$simulator <- sim
    }
  }

  # ---- 15. 扩展数据集（16）----
  # 注意：严格燃油版 merged_cars_strict.csv 已由 extended-dataset 与 lead 生成并交叉校验（26/26）。
  # 若该文件已存在，本阶段只加载并校验，不重复构建（构建约需数分钟且结果确定）。
  merged_strict <- NULL
  if ("extended" %in% stages) {
    if (load_module("16_extended_dataset.R")) {
      merged_strict <- try_stage("extended", {
        p_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
        if (file.exists(p_strict)) {
          .logp("检测到已生成的严格燃油版合并表，直接加载：", p_strict)
          m <- readr::read_csv(p_strict, show_col_types = FALSE)
          m <- m %>% mutate(
            form     = factor(form, levels = c("all", "fr", "mr", "ff")),
            level    = factor(level, levels = c("A", "B", "C", "D", "S", "G"), ordered = TRUE),
            category = factor(category, levels = c("Performance_Car", "Supercar"))
          )
          m
        } else {
          .logp("未找到严格版，重新构建扩展数据集…")
          res16 <- build_extended_dataset(pool = "all", propulsion = "Petrol",
                                          min_year = 2000L, dedupe = "keep_all",
                                          min_hp = 150, verbose = verbose)
          m <- merge_datasets(cars, res16$extended, verbose = verbose)
          export_extended_dataset(res16, m, verbose = verbose)
          m
        }
      })
      if (!is.null(merged_strict)) results$merged_data <- merged_strict
    }
  }

  # ---- 16. 同级分组与标杆车（17）----
  if (!is.null(merged_strict) && "peer" %in% stages) {
    if (load_module("17_peer_groups.R")) {
      pg <- try_stage("peer", {
        r <- run_peer_groups(merged_strict, min_n = 15L, verbose = verbose)
        export_peer_groups(r, verbose = verbose)
        r
      })
      if (!is.null(pg)) results$peer <- pg
    }
  }

  # ---- 17. 合并数据集评分与定位（18）----
  if (!is.null(merged_strict) && "merged" %in% stages) {
    if (load_module("18_merged_scoring.R")) {
      ms <- try_stage("merged", {
        r <- run_merged_scoring(merged_strict, pool = CFG$benchmark$primary, verbose = verbose)
        export_merged_scoring(r)
        r
      })
      if (!is.null(ms)) results$merged_scoring <- ms
    }
  }

  # ---- 18. 车身类型分层百分位（19）----
  if ("stratified" %in% stages) {
    if (load_module("19_stratified_percentile.R")) {
      sp <- try_stage("stratified", {
        r <- run_stratified_analysis(cars, merged = merged_strict, verbose = verbose)
        export_stratified(r)
        r
      })
      if (!is.null(sp)) results$stratified <- sp
    }
  }

  # ---- 19. 跨口径共识排名（20）----
  if ("consensus" %in% stages) {
    if (load_module("20_consensus_ranking.R")) {
      cs <- try_stage("consensus", {
        r <- run_consensus_ranking(cars, boot_iters = 500L, verbose = verbose)
        export_consensus(r)
        r
      })
      if (!is.null(cs)) results$consensus <- cs
    }
  }

  # ---- 20. 分级切点方案对比（21）----
  if ("gradecut" %in% stages) {
    if (load_module("21_grade_cutpoints.R")) {
      gcut <- try_stage("gradecut", {
        r <- run_grade_cutpoints(cars, merged = merged_strict, boot_iters = 500L, verbose = verbose)
        export_grade_cutpoints(r)
        r
      })
      if (!is.null(gcut)) results$gradecut <- gcut
    }
  }

  # ---- 21. 大样本权重稳定性（22）----
  if ("weightstab" %in% stages) {
    if (load_module("22_weight_stability.R")) {
      ws <- try_stage("weightstab", {
        r <- run_weight_stability(cars, merged = merged_strict, verbose = verbose)
        export_weight_stability(r)
        r
      })
      if (!is.null(ws)) results$weightstab <- ws
    }
  }

  results$cars     <- cars
  results$warnings <- unique(warnings_collected)
  results
}

# 供报告使用的便捷加载器：优先读缓存，否则现算
load_or_build <- function(rds = file.path(CFG$paths$output, "pipeline_results.rds"),
                          stages = PIPELINE_STAGES, verbose = TRUE) {
  if (file.exists(rds)) {
    .log("读取流水线缓存：", rds)
    return(readRDS(rds))
  }
  .log("未找到缓存，现算流水线（stages = ", paste(stages, collapse = "/"), "）")
  build_pipeline(stages = stages, verbose = verbose)
}
