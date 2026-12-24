# =====================================================================
# run_all.R — 一键流水线入口
# ---------------------------------------------------------------------
# 用法：
#   Rscript run_all.R                    # 跑全部阶段并渲染报告
#   Rscript run_all.R --no-report        # 只跑计算，不渲染报告
#   Rscript run_all.R score robust       # 只跑指定阶段
#   Rscript run_all.R --no-cache         # 忽略已有缓存，强制重算
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

source("R/00_config.R")
source("R/09_pipeline.R")

opts <- commandArgs(trailingOnly = TRUE)
no_report  <- "--no-report" %in% opts
no_cache   <- "--no-cache"  %in% opts
stage_args <- setdiff(opts, c("--no-report", "--no-cache"))

stages <- if (length(stage_args) > 0) intersect(PIPELINE_STAGES, stage_args) else PIPELINE_STAGES
if (no_report) stages <- setdiff(stages, "report")

.log("流水线阶段：", paste(stages, collapse = " → "))

rds <- file.path(CFG$paths$output, "pipeline_results.rds")
if (no_cache && file.exists(rds)) {
  .log("--no-cache：删除旧缓存 ", rds)
  unlink(rds)
}

results <- build_pipeline(stages = stages, verbose = TRUE)

saveRDS(results, rds)
.log("结果已缓存：", rds)

# ---------------------------------------------------------------------
# 报告渲染
# ---------------------------------------------------------------------
if (!no_report) {
  rmd <- file.path(CFG$paths$report, "ZEE_Scoring_2026.Rmd")
  if (file.exists(rmd)) {
    out <- tryCatch({
      if (!nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {
        cand <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
        if (dir.exists(cand)) Sys.setenv(RSTUDIO_PANDOC = cand)
      }
      o <- rmarkdown::render(rmd, output_dir = CFG$paths$output, quiet = TRUE)
      .log("报告已渲染：", o)
      o
    }, error = function(e) {
      .log("!! 报告渲染失败：", conditionMessage(e))
      NULL
    })
    results$report <- out
  } else {
    .log("!! 报告文件不存在：", rmd)
  }
}

# ---------------------------------------------------------------------
# 汇总
# ---------------------------------------------------------------------
.log("========== 流水线结束 ==========")
w <- results$warnings
if (length(w) > 0) {
  .log("共 ", length(w), " 条警告/失败：")
  for (x in w) cat("  - ", x, "\n", sep = "")
} else {
  .log("无警告。")
}

invisible(results)
