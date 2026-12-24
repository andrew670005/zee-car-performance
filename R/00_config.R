# =====================================================================
# ZEE Car Performance — 全局配置（唯一参数来源）
# ---------------------------------------------------------------------
# 设计原则：
#   1. 所有模块共享 CFG 对象，修改评分口径只需改这里；
#   2. 所有硬编码参数（种子、权重、分档、池定义）集中在此，便于审计；
#   3. 指标方向、单位换算系数、基准池定义全部显式声明，不依赖隐含假设。
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 项目根目录定位（不依赖 getwd()，支持任意调用方式）
# ---------------------------------------------------------------------
.find_project_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && dir.exists(env)) return(normalizePath(env, winslash = "/"))

  # 注意：此处不能用 return()，否则会直接跳出本函数（tryCatch 的表达式在当前函数作用域内求值）
  ofile <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && is.character(f) && nzchar(f[1])) {
      ofile <- normalizePath(f[1], winslash = "/", mustWork = FALSE)
      break
    }
  }
  if (!is.null(ofile)) {
    cand <- dirname(dirname(ofile))   # <项目根>/R/00_config.R -> <项目根>
    if (dir.exists(file.path(cand, "data"))) return(cand)
  }

  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    if (file.exists(file.path(p, "R", "00_config.R"))) return(p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  stop("无法定位项目根目录：请设置环境变量 ZEE_PROJECT_ROOT，或在项目内运行。")
}

CFG <- list()
CFG$root <- .find_project_root()

CFG$paths <- list(
  raw      = file.path(CFG$root, "data", "raw"),
  external = file.path(CFG$root, "data", "external"),
  derived  = file.path(CFG$root, "data", "derived"),
  output   = file.path(CFG$root, "output"),
  figures  = file.path(CFG$root, "output", "figures"),
  tables   = file.path(CFG$root, "output", "tables"),
  report   = file.path(CFG$root, "report"),
  models   = file.path(CFG$root, "output", "models")
)
for (p in CFG$paths) dir.create(p, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------
# 可复现性
# ---------------------------------------------------------------------
CFG$seed <- 20260109L
set.seed(CFG$seed)

# ---------------------------------------------------------------------
# 指标注册表
#   direction : higher = 越大越好；lower = 越小越好
#   core      : TRUE  = 外部库存在同口径字段，可做跨库百分位校准
#               FALSE = 仅在自有数据内部比较（制动口径跨库不可比）
#   weight    : 默认等权（各方法可覆盖）
# ---------------------------------------------------------------------
CFG$metrics <- tribble(
  ~var,     ~label,                  ~unit,  ~direction, ~core,  ~weight, ~external_field,      ~note,
  "hp",     "最大功率",              "hp",   "higher",   TRUE,   1,       "power_hp",           "外部库直接提供",
  "torque", "最大扭矩",              "Nm",   "higher",   TRUE,   1,       "torque",             "外部库为带单位字符串，需解析",
  "maxsp",  "最高车速",              "km/h", "higher",   TRUE,   1,       "top_speed_kmh",      "外部库直接提供",
  "spup",   "0-100km/h 加速时间",    "s",    "lower",    TRUE,   1,       "0_100_kmh_sec",      "外部库直接提供",
  "weight", "整备质量",              "kg",   "lower",    TRUE,   1,       "curb_weight_lb",     "外部库为磅，需换算",
  "bkmr",   "100-0km/h 制动距离",    "m",    "lower",    FALSE,  1,       NA_character_,        "外部为 100-0mph/英尺，口径不可比"
)

CFG$core_metrics <- CFG$metrics %>% filter(core) %>% pull(var)
CFG$all_metrics  <- CFG$metrics %>% pull(var)

# 派生指标：默认不进入总分（ratio 与 hp、weight 重复计分）
CFG$derived_metrics <- tribble(
  ~var,       ~label,            ~unit,    ~direction, ~formula,
  "ratio",    "推重比",          "hp/kg",  "higher",   "hp / weight",
  "pwr_kw",   "最大功率(公制)",  "kW",     "higher",   "hp * 0.745699872",
  "torque_kw","扭矩功率比",      "Nm/kW",  "higher",   "torque / pwr_kw"
)

# ---------------------------------------------------------------------
# 单位换算常数（国际标准定义值）
# ---------------------------------------------------------------------
CFG$units <- list(
  lb_to_kg   = 0.45359237,          # 1 lb = 0.45359237 kg
  lbft_to_nm = 1.3558179483314004,  # 1 lb-ft = 1.3558 N·m
  kw_to_hp   = 1.3596216173039043,  # 1 kW = 1.3596 hp (公制马力)
  hp_to_kw   = 0.745699872,         # 1 hp = 0.7457 kW
  ft_to_m    = 0.3048               # 1 ft = 0.3048 m
)

# ---------------------------------------------------------------------
# 分级（用户确认：外部百分位校准 + 3 档）
# ---------------------------------------------------------------------
CFG$grade <- list(
  k          = 3L,
  labels     = c("General", "Advanced", "Superior"),
  labels_cn  = c("普通性能车", "进阶性能车", "顶级性能车"),
  colors     = c(General = "#3498db", Advanced = "#95a5a6", Superior = "#f1c40f"),
  # 切点由 03_scoring.R 依据外部百分位自动确定，此处为兜底分位切点
  fallback_cut = c(0, 1/3, 2/3, 1)
)

# ---------------------------------------------------------------------
# 外部基准池定义
#   all  : 外部库中该指标非空的全部车辆（每指标独立池，样本最大）
#   perf : 性能车池（默认主池），2000 年后、功率达标、乘用车车身
#   era  : 同期池，2010 年后
# ---------------------------------------------------------------------
CFG$benchmark <- list(
  pools   = c("all", "perf", "era"),
  primary = "perf",
  perf = list(year_min = 2000L, hp_min = 250,
              body_styles = c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon")),
  era  = list(year_min = 2010L)
)

# ---------------------------------------------------------------------
# 稳健性分析
# ---------------------------------------------------------------------
CFG$robust <- list(
  boot_iters  = 2000L,
  weight_cv   = 0.30,     # 权重扰动：对数正态扰动的变异系数
  conf_level  = 0.95,
  loo_metrics = TRUE      # 留一指标敏感性
)

# ---------------------------------------------------------------------
# 聚类
# ---------------------------------------------------------------------
CFG$cluster <- list(
  k_range    = 2:6,
  k_final    = 3L,
  boot_iters = 500L,
  methods    = c("kmeans", "hierarchical", "dbscan", "gmm")
)

# ---------------------------------------------------------------------
# 圈速建模
# ---------------------------------------------------------------------
CFG$laptime <- list(
  targets = c("nurburgring_lap_sec", "top_gear_lap_sec", "lightning_lap_sec"),
  seed    = 20260109L,
  cv_folds = 5L
)

# ---------------------------------------------------------------------
# 机器学习分级
# ---------------------------------------------------------------------
CFG$ml <- list(
  seed     = 20260109L,
  cv_folds = 5L,
  models   = c("rf", "gbm")
)

# ---------------------------------------------------------------------
# 绘图主题（全局统一视觉）
# ---------------------------------------------------------------------
CFG$theme <- list(
  base_size = 12,
  palette   = c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D", "#6A994E", "#577590")
)

suppressPackageStartupMessages(library(ggplot2))
theme_set(
  theme_minimal(base_size = CFG$theme$base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = CFG$theme$base_size + 2),
      plot.subtitle    = element_text(color = "grey40"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom"
    )
)

# 统一日志工具
.log <- function(...) {
  msg <- paste0(...)
  cat(format(Sys.time(), "[%H:%M:%S] "), msg, "\n", sep = "")
  invisible(msg)
}

message("CFG 已加载：项目根 = ", CFG$root)
