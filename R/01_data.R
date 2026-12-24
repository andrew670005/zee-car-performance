# =====================================================================
# 01_data.R — 自有数据：读取、清洗、派生、level 推断
# ---------------------------------------------------------------------
# 数据来源：data/raw/Car_performance.xlsx（旧版数据集，38 行 × 17 列）
# 已知事实（由旧报告 ZEE-Studies-2026.html 反推核实）：
#   * 旧 CSV 的 34 行 = 本 xlsx 的第 1–34 行；
#   * bkmr 在第 21–34 行全缺失，故旧 PCA 只剩 20 辆；
#   * 旧报告 category 计数：Performance_Car=10、Supercar=24；
#   * 旧报告残差自由度 28 ⟹ n=34。
# =====================================================================

# ---------------------------------------------------------------------
# 字段口径说明（部分为推测，已在 docs/data_dictionary.md 中标注）
# ---------------------------------------------------------------------
FIELD_NOTES <- tribble(
  ~field,   ~meaning,                              ~unit,  ~confidence,
  "Model",  "车型名称",                            "-",    "确定",
  "disp",   "发动机排量",                          "cc",   "确定",
  "cyl",    "气缸数",                              "个",   "确定",
  "turbo",  "涡轮增压器数量",                      "个",   "确定",
  "hp",     "最大功率",                            "hp",   "确定",
  "torque", "最大扭矩",                            "Nm",   "确定",
  "maxsp",  "最高车速",                            "km/h", "确定",
  "spup",   "0-100 km/h 加速时间",                 "s",    "确定",
  "brake",  "制动规格（前+后活塞总数）",            "个",   "推测",
  "bkmr",   "100-0 km/h 制动距离",                 "m",    "确定",
  "weight", "整备质量",                            "kg",   "确定",
  "ratio",  "推重比 = hp / weight",                "hp/kg","确定",
  "tran",   "变速箱挡位数",                        "个",   "确定",
  "fuel",   "综合油耗",                            "L/100km","推测",
  "width",  "后轮轮胎宽度",                        "mm",   "推测",
  "radius", "最小转弯半径",                        "m",    "确定",
  "form",   "驱动形式 (all=四驱, fr=前置后驱, mr=中置后驱, ff=前置前驱)", "-", "确定"
)

# ---------------------------------------------------------------------
# level / category 推断映射表
# ---------------------------------------------------------------------
# 依据（全部来自旧报告残留证据，非主观臆断）：
#   [H] 历史记录：旧报告 sample_n(5) 输出直接给出 5 条 level；
#   [C] Rmd 注释：L64 "S级 和 G级(KTM) 归为 超级跑车" ⟹ KTM X-BOW GT = G；
#   [K] 计数约束：旧 34 行中 A+B+C+D = 10、S+G = 24；
#   [P] 平台推断：轿车/SUV/掀背平台 ⟹ Performance_Car；跑车/超跑平台 ⟹ Supercar；
#       level 的 A/B/C/D 对应车型级别（紧凑/中型/中大型/大型旗舰），
#       而非纯性能排序——因为锚点 BMW M760Li(D) 的性能并非该组最高。
# 校验：旧 34 行中 Performance_Car 恰为 10、Supercar 恰为 24，与旧报告一致。
# ---------------------------------------------------------------------
LEVEL_MAP <- tribble(
  ~Model,                 ~platform_class,   ~level, ~level_source,
  # ---- 旧 34 行：Performance_Car（10 辆）----
  "Civic Type R",         "Performance_Car", "A",   "historical_record",
  "A45 AMG",              "Performance_Car", "A",   "inferred_platform",
  "Audi RS3",             "Performance_Car", "B",   "inferred_platform",
  "BMW M4",               "Performance_Car", "B",   "inferred_platform",
  "C63 AMG",              "Performance_Car", "B",   "inferred_platform",
  "AMG C63 S",            "Performance_Car", "B",   "inferred_platform",
  "Audi RS4",             "Performance_Car", "C",   "inferred_platform",
  "BMW M5",               "Performance_Car", "C",   "inferred_platform",
  "Audi RS6",             "Performance_Car", "C",   "inferred_platform",
  "BMW M760Li",           "Performance_Car", "D",   "historical_record",
  # ---- 旧 34 行：Supercar（24 辆）----
  "Audi R8",              "Supercar",        "S",   "inferred_platform",
  "AMG GT BS",            "Supercar",        "S",   "inferred_platform",
  "Honda NSX",            "Supercar",        "S",   "inferred_platform",
  "911 Turbo S",          "Supercar",        "S",   "historical_record",
  "Mclaren 570S",         "Supercar",        "S",   "inferred_platform",
  "911 Carrera 4S",       "Supercar",        "S",   "inferred_platform",
  "718 Boxter S",         "Supercar",        "S",   "inferred_platform",
  "KTM X-BOW GT",         "Supercar",        "G",   "historical_rmd_comment",
  "Lotus Evora GT410",    "Supercar",        "S",   "historical_record",
  "Jaguar F-Type SVR",    "Supercar",        "S",   "inferred_platform",
  "Huraran EVO",          "Supercar",        "S",   "inferred_platform",
  "Lamborgini Revuelto",  "Supercar",        "S",   "inferred_platform",
  "Aventador SVJ",        "Supercar",        "S",   "inferred_platform",
  "Lamborgini Gallardo",  "Supercar",        "S",   "inferred_platform",
  "Ferrari F430",         "Supercar",        "S",   "inferred_platform",
  "Ferrari 458",          "Supercar",        "S",   "inferred_platform",
  "Ferrari 599",          "Supercar",        "S",   "inferred_platform",
  "Ferrari 612",          "Supercar",        "S",   "inferred_platform",
  "Ferrari 812",          "Supercar",        "S",   "historical_record",
  "Ferrari 488 GTB",      "Supercar",        "S",   "inferred_platform",
  "Ferrari Roma",         "Supercar",        "S",   "inferred_platform",
  "Ferrari 296 GTB",      "Supercar",        "S",   "inferred_platform",
  "Ferrari SF90",         "Supercar",        "S",   "inferred_platform",
  "Ferrari LaFerrari",    "Supercar",        "S",   "inferred_platform",
  # ---- 新增 4 辆（旧报告中不存在）----
  "MINI Clubman JCW",     "Performance_Car", "A",   "inferred_new",
  "BMW X5 xDrive40i",     "Performance_Car", "C",   "inferred_new",
  "Benz GLE 450 3.0",     "Performance_Car", "C",   "inferred_new",
  "Benz GLE 450 2.5",     "Performance_Car", "C",   "inferred_new"
)

LEVEL_ORDER <- c("A", "B", "C", "D", "S", "G")

# ---------------------------------------------------------------------
# 读取与清洗
# ---------------------------------------------------------------------
load_our_cars <- function(path = file.path(CFG$paths$raw, "Car_performance.xlsx"),
                          verbose = TRUE) {
  stopifnot(file.exists(path))
  raw <- readxl::read_excel(path, sheet = 1, na = c("_", "", "NA", "N/A", "-"))

  num_cols <- c("disp", "cyl", "turbo", "hp", "torque", "maxsp", "spup",
                "brake", "bkmr", "weight", "ratio", "tran", "fuel", "width", "radius")
  df <- raw %>%
    mutate(across(any_of(num_cols), ~ suppressWarnings(as.numeric(.x)))) %>%
    mutate(
      Model = stringr::str_squish(as.character(Model)),
      form  = factor(form, levels = c("all", "fr", "mr", "ff"))
    )

  # 派生指标
  df <- df %>%
    mutate(
      ratio     = hp / weight,                       # 推重比（覆盖原列，保证口径一致）
      pwr_kw    = hp * CFG$units$hp_to_kw,
      torque_kw = torque / pwr_kw,
      .after    = "ratio"
    )

  # 合并 level / category
  df <- df %>%
    left_join(LEVEL_MAP, by = "Model") %>%
    mutate(
      level    = factor(level, levels = LEVEL_ORDER, ordered = TRUE),
      category = factor(platform_class,
                        levels = c("Performance_Car", "Supercar"))
    ) %>%
    select(-platform_class)

  # 校验
  validate_our_cars(df, verbose = verbose)
  df
}

validate_our_cars <- function(df, verbose = TRUE) {
  problems <- character()

  if (any(is.na(df$Model)))      problems <- c(problems, "存在空 Model")
  if (anyDuplicated(df$Model))   problems <- c(problems,
    paste0("Model 重复：", paste(unique(df$Model[duplicated(df$Model)]), collapse = ", ")))
  if (any(is.na(df$level)))      problems <- c(problems,
    paste0("level 缺失：", paste(df$Model[is.na(df$level)], collapse = ", ")))
  if (any(is.na(df$category)))   problems <- c(problems, "category 缺失")

  for (v in CFG$all_metrics) {
    if (!v %in% names(df)) problems <- c(problems, paste0("缺少指标列：", v))
  }
  for (v in c("hp", "torque", "maxsp", "spup", "weight")) {
    if (any(is.na(df[[v]]))) problems <- c(problems, paste0("核心指标存在缺失：", v))
  }

  if (length(problems) > 0) {
    stop("数据校验失败：\n  - ", paste(problems, collapse = "\n  - "))
  }

  if (verbose) {
    .log("自有数据校验通过：n = ", nrow(df),
         "，Performance_Car = ", sum(df$category == "Performance_Car"),
         "，Supercar = ", sum(df$category == "Supercar"))
    .log("核心指标缺失数：", paste(
      CFG$core_metrics, colSums(is.na(df[CFG$core_metrics])), sep = "=", collapse = "，"))
    .log("bkmr 缺失 ", sum(is.na(df$bkmr)), " 条；fuel 缺失 ", sum(is.na(df$fuel)),
         " 条；radius 缺失 ", sum(is.na(df$radius)), " 条")
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# 导出规范化 CSV（供所有下游模块与子智能体使用）
# ---------------------------------------------------------------------
export_canonical <- function(df, path = file.path(CFG$paths$derived, "our_cars.csv")) {
  readr::write_csv(df, path, na = "")
  .log("已导出规范化数据：", path, "（", nrow(df), " 行 × ", ncol(df), " 列）")
  invisible(path)
}

# ---------------------------------------------------------------------
# 与旧报告的一致性自检（可复现性证据）
# ---------------------------------------------------------------------
check_legacy_consistency <- function(df) {
  old34 <- df %>% slice(1:34)
  res <- list(
    n_total            = nrow(df),
    n_legacy           = nrow(old34),
    legacy_perf_car    = sum(old34$category == "Performance_Car"),
    legacy_supercar    = sum(old34$category == "Supercar"),
    legacy_pca_n       = sum(complete.cases(old34[, c("hp", "torque", "maxsp", "spup", "bkmr", "weight")])),
    expect = list(legacy_perf_car = 10L, legacy_supercar = 24L, legacy_pca_n = 20L)
  )
  res$ok <- identical(res$legacy_perf_car, 10L) &&
            identical(res$legacy_supercar, 24L) &&
            identical(res$legacy_pca_n, 20L)
  .log("旧报告一致性自检：", if (res$ok) "通过" else "未通过",
       "（Performance_Car=", res$legacy_perf_car, "/10, Supercar=",
       res$legacy_supercar, "/24, PCA n=", res$legacy_pca_n, "/20）")
  res
}

if (sys.nframe() == 0L) {
  cars <- load_our_cars()
  export_canonical(cars)
  check_legacy_consistency(cars)
  print(cars %>% count(level, category) %>% pivot_wider(names_from = category, values_from = n, values_fill = 0))
}
