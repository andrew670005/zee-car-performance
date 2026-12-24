# =====================================================================
# setup/download_external_data.R — 重新获取两份第三方外部数据集
# ---------------------------------------------------------------------
# 这两份数据不纳入版本控制（体积约 9 MB，且为第三方数据），
# 克隆仓库后运行本脚本即可还原：
#   Rscript setup/download_external_data.R
#
# 数据来源与许可：
#   1. geoffmyers/car-performance-comparison —— 仓库许可 GPL-3.0
#      https://github.com/geoffmyers/car-performance-comparison
#   2. SportsCars (OpenML 43855) —— CC0
#      https://portal.mardi4nfdi.de/wiki/SportsCars
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

root <- Sys.getenv("ZEE_PROJECT_ROOT", "")
if (!nzchar(root)) {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- grep("^--file=", args, value = TRUE)
  root <- if (length(fa)) dirname(dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/"))) else getwd()
}
dest <- file.path(root, "data", "external")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)

SOURCES <- c(
  "car-performance-data.csv" =
    "https://raw.githubusercontent.com/geoffmyers/car-performance-comparison/main/public/data/car-performance-data.csv",
  "SportsCars.arff" =
    "https://api.openml.org/data/v1/download/22102705/SportsCars.arff"
)

for (nm in names(SOURCES)) {
  out <- file.path(dest, nm)
  if (file.exists(out) && file.size(out) > 0) {
    cat("[skip] 已存在：", nm, " (", file.size(out), " bytes)\n", sep = "")
    next
  }
  cat("[get ] ", nm, " <- ", SOURCES[[nm]], "\n", sep = "")
  ok <- tryCatch({
    utils::download.file(SOURCES[[nm]], destfile = out, mode = "wb", quiet = TRUE)
    file.exists(out) && file.size(out) > 0
  }, error = function(e) { cat("       失败：", conditionMessage(e), "\n"); FALSE })
  if (ok) cat("       OK (", file.size(out), " bytes)\n", sep = "")
}

cat("\n完成。外部数据目录：", dest, "\n", sep = "")
