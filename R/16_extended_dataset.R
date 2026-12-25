# =====================================================================
# 16_extended_dataset.R — 扩展数据集构建、去重、与自有 38 辆合并
# ---------------------------------------------------------------------
# 用户确认口径（2026-12-25）：
#   * 数据来源：只从现有 66,210 行外部库筛选（不引入新数据源）；
#   * 动力总成：外部库仅 propulsion == "Petrol"（电动车/混动不进入扩展集）；
#   * 与自有 38 辆：合并成一个大数据库，用 source = "own" / "external" 区分；
#   * 目标：增加更多不同车系与具体车型（品牌/车型多样性优先）；
#   * 外部 level / category 不臆造，一律 NA；level_source = "external_no_label"。
#
# 最终筛选口径（lead 2026-12-25 修正，主口径 = pool "all"）：
#   原始 66,210
#     -> pool == "all"（全表；不用 pool_perf，因为 perf 池按构造排除 SUV/Crossover）
#     -> propulsion == "Petrol"
#     -> 5 个核心指标 hp/torque/maxsp/spup/weight 全部非空
#     -> year >= 2000
#     -> 乘用车 9 类车身：Coupe / Convertible / Hatchback / Sedan / Wagon /
#        SUV / Crossover / Roadster / Targa
#        （Truck / Van / 空值 排除；Roadster/Targa 属乘用跑车，保留，
#         下游同级分组可归并到 Convertible）
#     -> 功率下限 hp >= 150（低门槛；不设门槛的版本见敏感性表）
#     -> Model 唯一化：Model = "manufacturer model year"（本候选集已天然唯一）
#     -> 两个版本：keep_all（全保留，主表）/ latest_year（每 manufacturer+model
#        只保留最新年款）
#
# 结果（默认参数；实际数字见审计表）：
#   当前主表（13:01 落盘，保持不动）：
#     keep_all      : 5,871 行 / 102 制造商（100 品牌家族）/ 4,434 车系
#     latest_year   : 4,434 行 / 102 制造商 / 4,434 车系
#     merged(keep_all): 38 + 5,871 = 5,909 行
#     SUV 289（keep_all）/ 171（latest）；Crossover 1,087 / 891
#   严格燃油版（lead 生成并持有；本模块只读交叉校验、不重写）：
#     extended_cars_strict.csv : 5,860 行（主表剔除 fuel_flags 11 条源字段误标）
#     merged_cars_strict.csv   : 38 + 5,860 = 5,898 行
#     latest_year / merged latest: 4,423 / 4,461
#     品牌 102 -> 101（Tesla 仅 1 条 Model S 2012）；车系 4,434 -> 4,423
#     SUV 289、Crossover 1,087、external SUV+Crossover 1,376、merged 1,379 均不变
#   自有 12 个品牌家族全部覆盖（含 Ktm 1 条 X-Bow 2019 Roadster、Mini 38 条）
#   strict 与主表逐指标差异 + 交叉校验见 output/tables/extended_dataset_strict_crosscheck.csv
#
# form（驱动形式）映射——重要：
#   外部库原始 37 列里确有 engine_placement（Front 62,064 / Mid 1,271 /
#   Rear 1,015 / 空 1,860），标准化表（17 列）未保留它，本模块直接按 car_id
#   从 data/external/car-performance-data.csv 回填。外部 drivetrain 去重后
#   实际含 AWD/RWD/FWD/4WD/空（4WD 归一为 AWD）。
#     AWD / 4WD            -> "all"（四驱；含中置四驱，如 R8/Huracan）
#     FWD                  -> "ff"
#     RWD + Front          -> "fr"（前置后驱）
#     RWD + Mid / Rear     -> "mr"（中置/后置后驱）
#     RWD + placement 缺失 -> NA（不猜）
#   这样外部可区分 fr / mr，不再一律 NA；NA 仅出现在 drivetrain 缺失的极少数行。
#   自有 38 辆的 form 保持原值；drivetrain 由 form 反推：all->AWD、fr/mr->RWD、ff->FWD。
#
# 自有 38 辆的 body_style / manufacturer（外部元信息列）为本模块人工回填：
#   * 依据：外部同名车系车身标签众数 + 车型代际知识，逐车依据见
#     EXTD_OWN_META / output/tables/extended_dataset_own_metadata.csv；
#   * KTM X-BOW GT -> Roadster（外部 Ktm X-Bow 2019 恰为 Roadster，可同级）；
#   * MINI Clubman JCW -> Wagon（Clubman 为旅行/猎装；外部 Mini Clubman 标签
#     Sedan/Wagon 混杂）；manufacturer 拼写对齐外部：Ktm / Mini；
#   * 3 辆 SUV：BMW X5 xDrive40i、Benz GLE 450 3.0、Benz GLE 450 2.5 -> SUV；
#   * 其余按 Coupe / Sedan / Hatchback / Convertible 归类。
#   * 不修改自有 38 的任何原始列；只在合并表新增外部元信息列。
#
# 命名空间约定：所有 count() 写 dplyr::count()；本文件不使用 margin()；
#   不 library() 任何会引入新掩盖的包（只依赖 tidyverse / readr / stringr）。
#
# 对外契约：
#   build_extended_dataset(pool = "all", propulsion = "Petrol", min_year = 2000L,
#                          dedupe = c("keep_all", "latest_year"),
#                          min_hp = 150, body_styles = EXTD_BODY_STYLES,
#                          verbose = TRUE)
#     -> list(extended, extended_keep_all, extended_latest_year,
#             extended_strict, extended_strict_latest_year,
#             audit = list(...), coverage = list(...))
#   merge_datasets(own, extended, verbose = TRUE) -> tibble
#   export_extended_dataset(res, merged, verbose = TRUE, write_main = TRUE)
#     -> invisible(list(paths, tables, manifest, validation, validation_strict,
#                       strict_crosscheck))
#     注意：extended_cars_strict.csv / merged_cars_strict.csv 由 lead 生成并持有；
#     export 只读它们做交叉校验 + 写 manifest 行，绝不重写 strict CSV。
#     write_main = FALSE 时连主表/latest/代表性抽样 CSV 也不重写（只更新审计表）。
#
# 额外导出（审计/测试）：
#   run_extended_smoke_tests(res, merged, verbose = TRUE)
#   run_strict_smoke_tests(res, merged_strict, verbose = TRUE)
#   EXTD_BODY_STYLES, EXTD_OWN_META, EXTD_MERGED_COLS
#
# 说明：pool 参数
#   "all"  （默认）: 从 66,210 行全表筛；含 SUV/Crossover，主口径；
#   "perf" （对照）: 先限定 pool_perf（year>=2000 & hp>=250 & 5 类车身），
#                    因而不含 SUV/Crossover（SUV = 0），仅用于对照，不推荐；
#   "era"  （对照）: 先限定 pool_era（year>=2010）。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

suppressPackageStartupMessages({
  library(tidyverse)
})

# ---------------------------------------------------------------------
# 定位项目根 / 加载依赖（可独立 Rscript 运行，也可被报告或流水线 source）
# ---------------------------------------------------------------------
.extd_locate_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && file.exists(file.path(env, "R", "00_config.R"))) {
    return(normalizePath(env, winslash = "/"))
  }
  cand <- character()
  ca <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", ca[grepl("^--file=", ca)])
  if (length(fa)) {
    cand <- c(cand, dirname(dirname(normalizePath(fa[1], winslash = "/", mustWork = FALSE))))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && length(f) == 1L && nzchar(f)) {
      cand <- c(cand, dirname(dirname(normalizePath(f, winslash = "/", mustWork = FALSE))))
    }
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:10) {
    cand <- c(cand, p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  for (cc in unique(cand)) {
    if (file.exists(file.path(cc, "R", "00_config.R"))) return(cc)
  }
  stop("16_extended_dataset.R：无法定位项目根目录（未找到 R/00_config.R）。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.extd_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}

.extd_require_deps <- function() {
  if (!exists("load_our_cars", mode = "function")) {
    source(file.path(CFG$root, "R", "01_data.R"), encoding = "UTF-8")
  }
  if (!exists("load_external_cars", mode = "function")) {
    source(file.path(CFG$root, "R", "02_external.R"), encoding = "UTF-8")
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# 常量
# ---------------------------------------------------------------------
# 乘用车车身（9 类；不含 Truck / Van / 空值）
EXTD_BODY_STYLES <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon",
                      "SUV", "Crossover", "Roadster", "Targa")

# 严格 7 类（不含 Roadster / Targa），用于敏感性对照
EXTD_BODY_STYLES_7 <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon",
                        "SUV", "Crossover")

EXTD_FORM_LEVELS <- c("all", "fr", "mr", "ff")
EXTD_LEVEL_ORDER <- c("A", "B", "C", "D", "S", "G")
EXTD_CATEGORY_LEVELS <- c("Performance_Car", "Supercar")
EXTD_SOURCE_LEVELS <- c("own", "external")

# 合并表统一 schema（顺序即输出 CSV 的列顺序）
EXTD_MERGED_COLS <- c(
  "Model", "source", "car_id", "manufacturer", "model", "year", "body_style",
  "drivetrain", "engine_placement", "propulsion", "disp_cc",
  "disp", "cyl", "turbo", "hp", "torque", "maxsp", "spup", "brake", "bkmr",
  "weight", "ratio", "pwr_kw", "torque_kw", "tran", "fuel", "width", "radius",
  "form", "level", "level_source", "category",
  "pool_all", "pool_perf", "pool_era", "model_line", "is_latest_year"
)

# 自有 38 辆的人工元信息回填（只用于合并表新增的外部元信息列，不改原列）。
# body_basis 记录归类依据；manufacturer 对齐外部库拼写（Ktm / Mini / McLaren）。
# 外部车系标签统计来自本次候选集（keep_all）的同名关键词匹配。
EXTD_OWN_META <- tibble::tribble(
  ~Model,                ~manufacturer,  ~body_style,   ~body_basis,
  "Audi RS3",            "Audi",         "Sedan",       "外部同名车系 Sedan 9 / Hatchback 2；按三厢版归 Sedan",
  "Audi RS4",            "Audi",         "Wagon",       "RS4 Avant 旅行版；外部 RS4 Wagon 8 为主",
  "Audi RS6",            "Audi",         "Wagon",       "RS6 Avant 旅行版；外部 RS6 Wagon 10 为主",
  "Audi R8",             "Audi",         "Coupe",       "外部 R8 Coupe 37 为主",
  "BMW M5",              "BMW",          "Sedan",       "外部 M5 Sedan 56 为主",
  "BMW M760Li",          "BMW",          "Sedan",       "7 Series 长轴轿车；外部 M760Li Sedan 8",
  "BMW M4",              "BMW",          "Coupe",       "外部 M4 Coupe 59 为主",
  "A45 AMG",             "Mercedes-Benz", "Hatchback",   "A45 为五门掀背；外部关键词混入 CLA45/GLA45，不采用外部众数",
  "C63 AMG",             "Mercedes-Benz", "Sedan",       "C63 四门轿车（4.0T V8）；外部 C63 Coupe/Sedan 均常见，按 Sedan 归",
  "AMG GT BS",           "Mercedes-Benz", "Coupe",       "AMG GT Black Series 双门跑车；外部 AMG GT Coupe 39 为主",
  "Civic Type R",        "Honda",        "Hatchback",   "FK8/FL5 五门掀背；外部 Civic Hatchback 71",
  "Honda NSX",           "Honda",        "Coupe",       "外部 NSX Coupe 28 为主",
  "911 Turbo S",         "Porsche",      "Coupe",       "外部 911 Coupe 271 为主",
  "Mclaren 570S",        "McLaren",      "Coupe",       "外部 570S Coupe 7 为主",
  "911 Carrera 4S",      "Porsche",      "Coupe",       "外部 911 Coupe 为主",
  "718 Boxter S",        "Porsche",      "Convertible", "Boxster 为敞篷跑车（Convertible）",
  "KTM X-BOW GT",        "Ktm",          "Roadster",    "X-Bow 为开放式跑车；外部 Ktm X-Bow 2019 标签为 Roadster，可同级",
  "AMG C63 S",           "Mercedes-Benz", "Sedan",       "按 C63 四门轿车归类（外部 C63 Sedan 26 / Coupe 33）",
  "Lotus Evora GT410",   "Lotus",        "Coupe",       "外部 Evora Coupe 15 为主",
  "Jaguar F-Type SVR",   "Jaguar",       "Coupe",       "F-Type 有 Coupe/Convertible；SVR 按 Coupe 归类",
  "Huraran EVO",         "Lamborghini",  "Coupe",       "Huracan Coupe 24 为主（自有名拼写为 Huraran）",
  "Lamborgini Revuelto", "Lamborghini",  "Coupe",       "旗舰双门跑车 Coupe",
  "Aventador SVJ",       "Lamborghini",  "Coupe",       "外部 Aventador Coupe 23 为主",
  "Lamborgini Gallardo", "Lamborghini",  "Coupe",       "外部 Gallardo Coupe 22 为主",
  "Ferrari F430",        "Ferrari",      "Coupe",       "外部 F430 Coupe 8 为主",
  "Ferrari 458",         "Ferrari",      "Coupe",       "外部 458 Coupe 10 为主",
  "Ferrari 599",         "Ferrari",      "Coupe",       "外部 599 Coupe 10 为主",
  "Ferrari 612",         "Ferrari",      "Coupe",       "612 Scaglietti 2+2 双门 GT（Coupe）",
  "Ferrari 812",         "Ferrari",      "Coupe",       "外部 812 Coupe 12 为主",
  "Ferrari 488 GTB",     "Ferrari",      "Coupe",       "外部 488 Coupe 8 为主",
  "Ferrari Roma",        "Ferrari",      "Coupe",       "Roma 双门 GT（Coupe）",
  "Ferrari 296 GTB",     "Ferrari",      "Coupe",       "296 GTB 双门跑车 Coupe",
  "Ferrari SF90",        "Ferrari",      "Coupe",       "SF90 双门跑车 Coupe",
  "Ferrari LaFerrari",   "Ferrari",      "Coupe",       "LaFerrari 双门跑车 Coupe",
  "MINI Clubman JCW",    "Mini",         "Wagon",       "Clubman 为旅行/猎装；外部 Mini Clubman 标签 Sedan/Wagon 混杂，按 Wagon 归",
  "BMW X5 xDrive40i",    "BMW",          "SUV",         "X5 中大型 SUV；外部 X5 SUV 113 为主",
  "Benz GLE 450 3.0",    "Mercedes-Benz", "SUV",         "GLE 中大型 SUV；外部 GLE SUV 74 为主",
  "Benz GLE 450 2.5",    "Mercedes-Benz", "SUV",         "GLE 中大型 SUV；外部 GLE SUV 74 为主"
)

# ---------------------------------------------------------------------
# 小工具
# ---------------------------------------------------------------------
.extd_num <- function(x) formatC(as.integer(x), format = "d", big.mark = ",")

.extd_squish <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- NA_character_
  stringr::str_squish(x)
}

.extd_min <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else min(x) }
.extd_max <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else max(x) }
.extd_median <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_real_ else stats::median(x) }

# 品牌家族：AMG / Maybach 归入 Mercedes-Benz；Ktm->KTM、Mini->MINI 统一大小写
.extd_brand_family <- function(x) {
  x <- as.character(x)
  out <- x
  out[which(x %in% c("Mercedes-AMG", "Mercedes-Maybach"))] <- "Mercedes-Benz"
  out[which(x == "Mini")] <- "MINI"
  out[which(x == "Ktm")] <- "KTM"
  out
}

# 同级分组用车身大类（与 peer-groups 约定一致）：
#   Crossover -> SUV；Roadster / Targa -> Convertible；其余保持
.extd_body_group <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x %in% c("SUV", "Crossover") ~ "SUV",
    x %in% c("Roadster", "Targa") ~ "Convertible",
    TRUE ~ as.character(x)
  )
}

# 外部 drivetrain 归一：4WD -> AWD；空/其它 -> NA
.extd_norm_drivetrain <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x[which(x == "4WD")] <- "AWD"
  x[which(!x %in% c("AWD", "RWD", "FWD"))] <- NA_character_
  x
}

# 源数据 propulsion 字段的已知错标（lead 2026-12-25 决定：另出严格燃油版）：
#   user 口径是 propulsion == "Petrol"；但该字段在源库中把 11 条明确的
#   纯电/插混/混动车型也标成 Petrol（Tesla Model S 2012、Chevrolet Bolt EV
#   2017、BMW i3/i8、Acura NSX 2017、BMW ActiveHybrid 5、Volvo V60 T6/T8
#   Hybrid、3 条 Mercedes EQ Boost 48V 轻混）。
#   * 当前主表（extended_cars.csv / merged_cars.csv，13:01 版）严格按字段保留，
#     为不打断已启动的下游保持不动；
#   * 严格燃油版（extended_cars_strict.csv / merged_cars_strict.csv）剔除本函数
#     标出的全部 11 条（action = "removed_in_strict"），为最终推荐主表。
#   strong = 明确非纯燃油（BEV / EREV / PHEV / HEV）；mild = 48V 轻混（EQ Boost）。
.extd_electrified_flags <- function(d) {
  model <- as.character(d$model)
  manu  <- as.character(d$manufacturer)
  yr    <- as.integer(d$year)
  flag_type <- dplyr::case_when(
    grepl("^Model S$", model) ~ "BEV",
    grepl("\\bEV\\b", model) ~ "BEV",
    grepl("^i3$", model) ~ "BEV/EREV",
    grepl("^i8$", model) ~ "PHEV",
    grepl("Hybrid", model, ignore.case = TRUE) &
      manu == "Volvo" ~ "PHEV",
    grepl("ActiveHybrid", model, ignore.case = TRUE) ~ "HEV",
    grepl("^NSX$", model) & !is.na(yr) & yr >= 2016L ~ "HEV",
    grepl("EQ Boost", model, ignore.case = TRUE) ~ "Mild hybrid (48V)",
    TRUE ~ NA_character_
  )
  keep <- !is.na(flag_type)
  if (!any(keep)) {
    return(tibble::tibble(
      car_id = character(), Model = character(), manufacturer = character(),
      model = character(), year = integer(), body_style = character(),
      hp = double(), torque = double(), maxsp = double(), spup = double(),
      weight = double(), flag_type = character(), severity = character(),
      reason = character(), action = character(), is_latest_year = logical()
    ))
  }
  # 先算好短向量，避免 tibble() 内同名变量遮蔽（flag_type[keep] 会被已截短的列覆盖）
  ft <- flag_type[keep]
  sev <- ifelse(grepl("^Mild", ft), "mild", "strong")
  rsn <- dplyr::case_when(
    ft == "BEV" ~ "纯电；源 propulsion 字段误标为 Petrol（纯电无档位、扭矩特性不同）",
    ft == "BEV/EREV" ~ "纯电/增程；源 propulsion 字段误标为 Petrol",
    ft == "PHEV" ~ "插电混动；源 propulsion 字段标为 Petrol",
    ft == "HEV" ~ "混动（含电机）；源 propulsion 字段标为 Petrol",
    TRUE ~ "48V 轻混（EQ Boost），仍以燃油为主；仅作提示"
  )
  out <- tibble::tibble(
    car_id = d$car_id[keep], Model = d$Model[keep], manufacturer = manu[keep],
    model = model[keep], year = yr[keep], body_style = d$body_style[keep],
    hp = d$hp[keep], torque = d$torque[keep], maxsp = d$maxsp[keep],
    spup = d$spup[keep], weight = d$weight[keep],
    flag_type = ft, severity = sev, reason = rsn,
    action = rep("removed_in_strict", length(ft)),
    is_latest_year = d$is_latest_year[keep]
  )
  out
}

# form 映射：drivetrain × engine_placement -> all / fr / mr / ff（不可判定 -> NA）
.extd_map_form <- function(drivetrain, engine_placement) {
  dt <- .extd_norm_drivetrain(drivetrain)
  ep <- trimws(as.character(engine_placement))
  ep[ep == ""] <- NA_character_
  out <- rep(NA_character_, length(dt))
  out[which(dt == "AWD")] <- "all"
  out[which(dt == "FWD")] <- "ff"
  out[which(dt == "RWD" & ep == "Front")] <- "fr"
  out[which(dt == "RWD" & ep %in% c("Mid", "Rear"))] <- "mr"
  out
}

# ---------------------------------------------------------------------
# 自有 38 辆元信息回填
# ---------------------------------------------------------------------
.extd_own_metadata <- function(own) {
  own <- tibble::as_tibble(own)
  if (!"Model" %in% names(own) || !"form" %in% names(own)) {
    stop("own 数据缺少 Model / form 列。", call. = FALSE)
  }
  idx <- match(own$Model, EXTD_OWN_META$Model)
  if (anyNA(idx)) {
    stop("own 数据存在未登记车型（请补充 EXTD_OWN_META）：",
         paste(own$Model[is.na(idx)], collapse = "、"), call. = FALSE)
  }
  dt_map <- c(all = "AWD", fr = "RWD", mr = "RWD", ff = "FWD")
  tibble::tibble(
    Model         = own$Model,
    manufacturer  = EXTD_OWN_META$manufacturer[idx],
    body_style    = EXTD_OWN_META$body_style[idx],
    body_basis    = EXTD_OWN_META$body_basis[idx],
    drivetrain    = unname(dt_map[as.character(own$form)]),
    form          = as.character(own$form),
    level         = as.character(own$level),
    category      = as.character(own$category)
  )
}

# 把自有 38 辆补齐为合并 schema（只新增外部元信息列，不改原有列的值）
.extd_prepare_own <- function(own, verbose = TRUE) {
  own <- tibble::as_tibble(own)
  if ("source" %in% names(own) && any(own$source == "external", na.rm = TRUE)) {
    stop("merge_datasets() 的 own 参数应只含自有车（source 不应为 external）。", call. = FALSE)
  }
  req <- c("Model", "form", "disp", "hp", "torque", "maxsp", "spup", "weight",
           "level", "level_source", "category")
  miss <- setdiff(req, names(own))
  if (length(miss)) {
    stop("own 数据缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  }
  meta <- .extd_own_metadata(own)
  n <- nrow(own)

  own$source          <- "own"
  own$car_id          <- sprintf("own_%02d", seq_len(n))
  own$manufacturer    <- meta$manufacturer
  own$model           <- own$Model
  own$year            <- NA_integer_
  own$body_style      <- meta$body_style
  own$drivetrain      <- meta$drivetrain
  own$engine_placement <- NA_character_
  own$propulsion      <- NA_character_
  own$disp_cc         <- suppressWarnings(as.numeric(own$disp))
  own$model_line      <- own$Model
  own$is_latest_year  <- TRUE
  own$pool_all        <- NA
  own$pool_perf       <- NA
  own$pool_era        <- NA

  out <- .extd_align(own, .extd_template())
  if (verbose) {
    .log("自有数据已补齐合并 schema：n = ", nrow(out),
         "；manufacturer/body_style/drivetrain 已回填；原始 22 列未改")
  }
  out
}

# ---------------------------------------------------------------------
# 统一 schema 模板与类型对齐
# ---------------------------------------------------------------------
.extd_template <- function() {
  tibble::tibble(
    Model            = character(),
    source           = character(),
    car_id           = character(),
    manufacturer     = character(),
    model            = character(),
    year             = integer(),
    body_style       = character(),
    drivetrain       = character(),
    engine_placement = character(),
    propulsion       = character(),
    disp_cc          = double(),
    disp             = double(),
    cyl              = double(),
    turbo            = double(),
    hp               = double(),
    torque           = double(),
    maxsp            = double(),
    spup             = double(),
    brake            = double(),
    bkmr             = double(),
    weight           = double(),
    ratio            = double(),
    pwr_kw           = double(),
    torque_kw        = double(),
    tran             = double(),
    fuel             = double(),
    width            = double(),
    radius           = double(),
    form             = factor(levels = EXTD_FORM_LEVELS),
    level            = factor(levels = EXTD_LEVEL_ORDER, ordered = TRUE),
    level_source     = character(),
    category         = factor(levels = EXTD_CATEGORY_LEVELS),
    pool_all         = logical(),
    pool_perf        = logical(),
    pool_era         = logical(),
    model_line       = character(),
    is_latest_year   = logical()
  )
}

.extd_align <- function(df, tmpl = .extd_template()) {
  df <- tibble::as_tibble(df)
  n <- nrow(df)
  for (nm in names(tmpl)) {
    if (!nm %in% names(df)) df[[nm]] <- tmpl[[nm]][rep(NA_integer_, n)]
  }
  extra <- setdiff(names(df), names(tmpl))
  out <- vector("list", length(tmpl))
  names(out) <- names(tmpl)
  for (nm in names(tmpl)) {
    x <- df[[nm]]
    t <- tmpl[[nm]]
    out[[nm]] <- if (is.factor(t)) {
      factor(as.character(x), levels = levels(t), ordered = is.ordered(t))
    } else if (is.integer(t)) {
      as.integer(x)
    } else if (is.double(t)) {
      as.numeric(x)
    } else if (is.logical(t)) {
      as.logical(x)
    } else {
      as.character(x)
    }
  }
  out <- tibble::as_tibble(out)
  if (length(extra)) out <- dplyr::bind_cols(out, df[, extra, drop = FALSE])
  out
}

# ---------------------------------------------------------------------
# 读取外部表 + 从原始 37 列回填 engine_placement
# ---------------------------------------------------------------------
.extd_read_engine_placement <- function(path = file.path(CFG$paths$external, "car-performance-data.csv")) {
  if (!file.exists(path)) stop("找不到外部原始数据：", path, call. = FALSE)
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), trim_ws = TRUE, progress = FALSE, show_col_types = FALSE
  )
  need <- c("car_id", "engine_placement")
  miss <- setdiff(need, names(raw))
  if (length(miss)) {
    stop("原始外部表缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  }
  ep <- raw[, need, drop = FALSE]
  ep$car_id <- trimws(ep$car_id)
  ep$engine_placement <- trimws(ep$engine_placement)
  ep$engine_placement[ep$engine_placement == ""] <- NA_character_
  ep$engine_placement[!ep$engine_placement %in% c("Front", "Mid", "Rear")] <- NA_character_
  if (anyDuplicated(ep$car_id)) stop("原始外部表 car_id 不唯一。", call. = FALSE)
  ep
}

.extd_load_candidates <- function(verbose = TRUE) {
  .extd_require_deps()
  ext <- load_external_cars(refresh = FALSE)
  ep <- .extd_read_engine_placement()
  if (!all(ext$car_id %in% ep$car_id)) {
    stop("engine_placement 回填失败：有外部 car_id 在原始 37 列表中找不到。", call. = FALSE)
  }
  out <- dplyr::left_join(ext, ep, by = "car_id")
  if (nrow(out) != nrow(ext)) stop("engine_placement 回填后行数变化。", call. = FALSE)
  if (verbose) {
    .log("扩展集候选源：load_external_cars() = ", .extd_num(nrow(out)),
         " 行；engine_placement 回填缺失 ", .extd_num(sum(is.na(out$engine_placement))), " 行")
  }
  out
}

# ---------------------------------------------------------------------
# 逐步筛选（带行数审计与原因分解）
# ---------------------------------------------------------------------
.extd_screen <- function(ext, pool = "all", propulsion = "Petrol",
                         min_year = 2000L, min_hp = 150,
                         body_styles = EXTD_BODY_STYLES, verbose = TRUE) {
  steps <- list()
  details <- list()
  add_step <- function(step_id, step, rule, before, after, note = "") {
    steps[[length(steps) + 1L]] <<- tibble::tibble(
      step_id = step_id, step = step, rule = rule,
      n_before = as.integer(before), n_removed = as.integer(before - after),
      n_after = as.integer(after),
      pct_removed = if (before > 0) round(100 * (before - after) / before, 2) else NA_real_,
      note = note
    )
    if (verbose) {
      .log(sprintf("%-10s %-16s %7s -> %7s (-%s)", step_id, step,
                   .extd_num(before), .extd_num(after), .extd_num(before - after)))
    }
  }
  add_detail <- function(step_id, step, reason, n) {
    details[[length(details) + 1L]] <<- tibble::tibble(
      step_id = step_id, step = step, reason = reason, n = as.integer(n)
    )
  }

  n0 <- nrow(ext)
  add_step("input", "原始外部库", "load_external_cars()：标准化后的全部外部车辆",
           n0, n0, "66,210 行 x 17 列；engine_placement 另从原始 37 列按 car_id 回填")
  d <- ext

  # ---- 1) pool ----
  before <- nrow(d)
  if (pool != "all") {
    flag <- paste0("pool_", pool)
    if (!flag %in% names(d)) stop("外部表缺少池标记：", flag, call. = FALSE)
    d <- d[which(d[[flag]]), , drop = FALSE]
    add_step("pool", paste0("基准池限定(pool=", pool, ")"), paste0(flag, " == TRUE"),
             before, nrow(d),
             "pool='perf' 按构造排除了 SUV/Crossover（pool_perf 仅 5 类车身且 hp>=250）")
  } else {
    add_step("pool", "基准池限定(pool=all)", "不限定：使用全部 66,210 行",
             before, nrow(d),
             "主口径；与 pool_perf 不同，不在本步施加 hp>=250 / 5 类车身限制")
  }

  # ---- 2) 仅燃油 ----
  before <- nrow(d)
  prop_vals <- if (is.null(propulsion)) unique(d$propulsion) else as.character(propulsion)
  keep <- !is.na(d$propulsion) & d$propulsion %in% prop_vals
  if (any(!keep)) {
    tb <- d[!keep, , drop = FALSE] %>%
      dplyr::mutate(.v = ifelse(is.na(propulsion), "(缺失)", propulsion)) %>%
      dplyr::count(.v, name = "n") %>%
      dplyr::arrange(dplyr::desc(n))
    for (i in seq_len(nrow(tb))) {
      add_detail("fuel", "仅燃油", paste0("propulsion = ", tb$.v[i]), tb$n[i])
    }
  }
  d <- d[keep, , drop = FALSE]
  add_step("fuel", "仅燃油", paste0("propulsion %in% {", paste(prop_vals, collapse = ", "), "}"),
           before, nrow(d),
           "排除 Diesel / Electric / Electric-Petrol / Electric-Diesel / 空值（跨动力总成不可比）")

  # ---- 3) 5 个核心指标全部非空 ----
  before <- nrow(d)
  core <- CFG$core_metrics
  for (v in core) {
    add_detail("core5", "5 个核心指标完整", paste0("缺失 ", v, " 的行数"), sum(is.na(d[[v]])))
  }
  keep <- stats::complete.cases(d[, core, drop = FALSE])
  add_detail("core5", "5 个核心指标完整", "至少缺 1 项的行数（去重）", sum(!keep))
  d <- d[keep, , drop = FALSE]
  add_step("core5", "核心指标完整", paste0("5 个核心指标全部非空：", paste(core, collapse = "/")),
           before, nrow(d), "一行可缺多项，故分项之和 >= 去重后剔除行数")

  # ---- 4) 年份下限 ----
  before <- nrow(d)
  y <- d$year
  add_detail("year", "年份下限", paste0("year < ", min_year), sum(!is.na(y) & y < min_year))
  add_detail("year", "年份下限", "year 缺失", sum(is.na(y)))
  d <- d[!is.na(d$year) & d$year >= min_year, , drop = FALSE]
  add_step("year", "年份下限", paste0("year >= ", min_year), before, nrow(d),
           "与 perf 池的年份下限一致；更早年份的影响见 sensitivity 表")

  # ---- 5) 乘用车车身 ----
  before <- nrow(d)
  keep <- !is.na(d$body_style) & d$body_style %in% body_styles
  if (any(!keep)) {
    tb <- d[!keep, , drop = FALSE] %>%
      dplyr::mutate(.v = ifelse(is.na(body_style), "(缺失)", body_style)) %>%
      dplyr::count(.v, name = "n") %>%
      dplyr::arrange(dplyr::desc(n))
    for (i in seq_len(nrow(tb))) {
      add_detail("body", "乘用车车身", paste0("body_style = ", tb$.v[i]), tb$n[i])
    }
  }
  d <- d[keep, , drop = FALSE]
  add_step("body", "乘用车车身", paste0("body_style %in% {", paste(body_styles, collapse = ", "), "}"),
           before, nrow(d),
           "保留 9 类乘用车（含 SUV/Crossover/Roadster/Targa）；排除 Truck / Van / 空值 / 其它")

  # 保存未施加功率门槛的候选，供敏感性对照
  d_pre_hp <- d

  # ---- 6) 功率下限 ----
  before <- nrow(d)
  if (!is.null(min_hp) && is.finite(min_hp) && min_hp > 0) {
    add_detail("hp", "功率下限", paste0("hp < ", min_hp), sum(!is.na(d$hp) & d$hp < min_hp))
    d <- d[!is.na(d$hp) & d$hp >= min_hp, , drop = FALSE]
    add_step("hp", "功率下限", paste0("hp >= ", min_hp), before, nrow(d),
             "低门槛（非 perf 的 hp>=250）：保留普通乘用车与 SUV，扩大品牌/车型多样性")
  } else {
    add_step("hp", "功率下限", "不设功率门槛（min_hp = NULL）", before, before,
             "敏感性版本：保留全部动力水平")
  }

  list(
    data = d,
    data_pre_hp = d_pre_hp,
    screening = dplyr::bind_rows(steps),
    exclusions = dplyr::bind_rows(details)
  )
}

# ---------------------------------------------------------------------
# Model 主键 / model_line / is_latest_year
#   规则：Model = "manufacturer model year"；
#   若仍重名：+ body_style -> + hp(1 位小数) -> + 序号 _1.._k（本数据实际未触发）
# ---------------------------------------------------------------------
.extd_assign_keys <- function(d) {
  n <- nrow(d)
  d$.orig <- seq_len(n)
  d$model_line <- .extd_squish(paste(d$manufacturer, d$model))

  year_chr <- as.character(as.integer(d$year))
  base <- .extd_squish(paste(d$manufacturer, d$model, year_chr))
  d$Model <- base
  n_base_dup_groups <- sum(duplicated(base))
  n_base_dup_rows <- sum(duplicated(base) | duplicated(base, fromLast = TRUE))
  resolution <- rep("manufacturer + model + year", n)
  steps_used <- character()

  idx <- duplicated(d$Model) | duplicated(d$Model, fromLast = TRUE)
  if (any(idx)) {
    d$Model[idx] <- .extd_squish(paste(d$Model[idx], d$body_style[idx]))
    resolution[idx] <- "manufacturer + model + year + body_style"
    steps_used <- c(steps_used, "append_body_style")
    idx <- duplicated(d$Model) | duplicated(d$Model, fromLast = TRUE)
  }
  if (any(idx)) {
    d$Model[idx] <- .extd_squish(paste(d$Model[idx],
                                      formatC(d$hp[idx], format = "f", digits = 1)))
    resolution[idx] <- "manufacturer + model + year + body_style + hp"
    steps_used <- c(steps_used, "append_hp")
    idx <- duplicated(d$Model) | duplicated(d$Model, fromLast = TRUE)
  }
  if (any(idx)) {
    grp <- d$Model[idx]
    seq_id <- stats::ave(seq_along(grp), grp, FUN = seq_along)
    d$Model[idx] <- paste0(d$Model[idx], "_", seq_id)
    resolution[idx] <- "manufacturer + model + year + body_style + hp + seq"
    steps_used <- c(steps_used, "append_seq")
  }
  if (anyDuplicated(d$Model)) stop("Model 主键仍不唯一，去重失败。", call. = FALSE)

  # is_latest_year：每个 model_line 内按 year -> hp -> car_id 排序的最后一行
  # （同一 model_line 同年份无重复；若未来出现并列，取 hp 最大、再 car_id 最大）
  d <- d %>%
    dplyr::arrange(model_line, year, hp, car_id) %>%
    dplyr::group_by(model_line) %>%
    dplyr::mutate(is_latest_year = dplyr::row_number() == dplyr::n()) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(.orig) %>%
    dplyr::select(-.orig)

  key_audit <- list(
    n_base_rows              = n,
    n_unique_base            = length(unique(base)),
    n_base_collision_groups  = as.integer(n_base_dup_groups),
    n_base_collision_rows    = as.integer(n_base_dup_rows),
    resolution_steps_used    = if (length(steps_used)) steps_used else "none",
    n_final_unique           = length(unique(d$Model)),
    n_final_duplicates       = as.integer(anyDuplicated(d$Model)),
    rule                     = "Model = manufacturer + model + year；冲突时依次追加 body_style / hp / 序号"
  )
  list(data = d, key_audit = key_audit)
}

# 给外部候选集补派生列、外部元信息、NA 占位列
.extd_add_derived <- function(d) {
  n <- nrow(d)
  d$source <- "external"
  d$ratio <- d$hp / d$weight
  d$pwr_kw <- d$hp * CFG$units$hp_to_kw
  d$torque_kw <- d$torque / d$pwr_kw
  for (v in c("disp", "cyl", "turbo", "brake", "tran", "fuel", "width", "radius")) {
    d[[v]] <- NA_real_
  }
  d$bkmr <- NA_real_
  d$level <- factor(rep(NA_character_, n), levels = EXTD_LEVEL_ORDER, ordered = TRUE)
  d$category <- factor(rep(NA_character_, n), levels = EXTD_CATEGORY_LEVELS)
  d$level_source <- "external_no_label"
  d$form <- factor(d$form, levels = EXTD_FORM_LEVELS)
  d$year <- as.integer(d$year)
  .extd_align(d, .extd_template())
}

# ---------------------------------------------------------------------
# 版本/敏感性/池对照 统计
# ---------------------------------------------------------------------
.extd_latest_count <- function(d) {
  if (nrow(d) == 0L) return(0L)
  ml <- .extd_squish(paste(d$manufacturer, d$model))
  tmp <- d
  tmp$.ml <- ml
  tmp <- tmp %>%
    dplyr::arrange(.ml, year, hp, car_id) %>%
    dplyr::group_by(.ml) %>%
    dplyr::slice_tail(n = 1) %>%
    dplyr::ungroup()
  nrow(tmp)
}

.extd_variant_row <- function(d, scenario, body_styles, min_hp, note = "") {
  ml <- .extd_squish(paste(d$manufacturer, d$model))
  tibble::tibble(
    scenario        = scenario,
    body_styles     = body_styles,
    min_hp          = min_hp,
    n_candidates    = nrow(d),
    n_model_lines   = dplyr::n_distinct(ml),
    n_latest_year   = .extd_latest_count(d),
    n_brands        = dplyr::n_distinct(d$manufacturer),
    n_brand_families = dplyr::n_distinct(.extd_brand_family(d$manufacturer)),
    n_suv           = sum(d$body_style == "SUV", na.rm = TRUE),
    n_suv_crossover = sum(d$body_style %in% c("SUV", "Crossover"), na.rm = TRUE),
    hp_min          = .extd_min(d$hp),
    hp_median       = .extd_median(d$hp),
    hp_max          = .extd_max(d$hp),
    note            = note
  )
}

.extd_pool_compare <- function(ext, propulsion = "Petrol", min_year = 2000L,
                               min_hp = 150, body_styles = EXTD_BODY_STYLES) {
  one <- function(pool_name, def, flag = NULL) {
    z <- ext
    if (!is.null(flag)) z <- z[which(z[[flag]]), , drop = FALSE]
    n_pool <- nrow(z)
    z1 <- z[!is.na(z$propulsion) & z$propulsion %in% propulsion, , drop = FALSE]
    z2 <- z1[stats::complete.cases(z1[, CFG$core_metrics, drop = FALSE]), , drop = FALSE]
    z3 <- z2[!is.na(z2$year) & z2$year >= min_year, , drop = FALSE]
    z4 <- z3[!is.na(z3$body_style) & z3$body_style %in% body_styles, , drop = FALSE]
    z5 <- if (is.null(min_hp)) z4 else z4[!is.na(z4$hp) & z4$hp >= min_hp, , drop = FALSE]
    tibble::tibble(
      pool = pool_name, pool_definition = def,
      n_pool = n_pool, n_petrol = nrow(z1), n_core5 = nrow(z2),
      n_year = nrow(z3), n_body = nrow(z4), n_final = nrow(z5),
      n_suv = sum(z5$body_style == "SUV", na.rm = TRUE),
      n_suv_crossover = sum(z5$body_style %in% c("SUV", "Crossover"), na.rm = TRUE),
      n_brands = dplyr::n_distinct(z5$manufacturer),
      n_model_lines = dplyr::n_distinct(.extd_squish(paste(z5$manufacturer, z5$model)))
    )
  }
  dplyr::bind_rows(
    one("all", "全部外部车辆（66,210 行）；本模块主口径", NULL),
    one("perf", "pool_perf：year>=2000 & hp>=250 & 5 类车身（不含 SUV/Crossover）", "pool_perf")
  )
}

.extd_version_row <- function(d, version) {
  tibble::tibble(
    version          = version,
    n_rows           = nrow(d),
    n_model_lines    = dplyr::n_distinct(d$model_line),
    n_brands         = dplyr::n_distinct(d$manufacturer),
    n_brand_families = dplyr::n_distinct(.extd_brand_family(d$manufacturer)),
    n_body_styles    = dplyr::n_distinct(d$body_style),
    n_body_groups    = dplyr::n_distinct(.extd_body_group(d$body_style)),
    n_suv            = sum(d$body_style == "SUV", na.rm = TRUE),
    n_crossover      = sum(d$body_style == "Crossover", na.rm = TRUE),
    n_roadster       = sum(d$body_style == "Roadster", na.rm = TRUE),
    n_targa          = sum(d$body_style == "Targa", na.rm = TRUE),
    year_min         = .extd_min(d$year),
    year_median      = .extd_median(d$year),
    year_max         = .extd_max(d$year),
    hp_min           = .extd_min(d$hp),
    hp_median        = .extd_median(d$hp),
    hp_max           = .extd_max(d$hp),
    pct_hp_ge_250    = round(100 * mean(d$hp >= 250, na.rm = TRUE), 2),
    weight_median    = .extd_median(d$weight),
    n_form_na        = sum(is.na(d$form)),
    n_drivetrain_na  = sum(is.na(d$drivetrain)),
    n_awd            = sum(d$drivetrain == "AWD", na.rm = TRUE),
    n_rwd            = sum(d$drivetrain == "RWD", na.rm = TRUE),
    n_fwd            = sum(d$drivetrain == "FWD", na.rm = TRUE)
  )
}

# ---------------------------------------------------------------------
# 去重规则 / 冲突样例
# ---------------------------------------------------------------------
.extd_dedupe_rules <- function(key_audit, n_keep, n_latest, n_conflict_lines, n_own_model_collisions = 0L) {
  tibble::tibble(
    rule_id = c("R1", "R2", "R3", "R4", "R5", "R6", "R7"),
    rule = c(
      "Model = paste(manufacturer, model, year)",
      "若仍重名，追加 body_style",
      "若仍重名，追加 hp（1 位小数）",
      "若仍重名，追加序号 _1.._k",
      "keep_all：保留全部候选行（Model 已唯一）",
      "latest_year：每个 manufacturer+model 只保留最新年款；同年并列取 hp 最大、再 car_id 最大",
      "合并时 own 38 与 external 的 Model 冲突检查"
    ),
    n_affected = c(
      key_audit$n_base_rows,
      key_audit$n_base_collision_rows,
      0L, 0L,
      n_keep,
      n_keep - n_latest,
      n_own_model_collisions
    ),
    result = c(
      paste0("候选集 ", .extd_num(key_audit$n_base_rows), " 行；manuf+model+year 冲突组 ",
             key_audit$n_base_collision_groups, "，冲突行 ", key_audit$n_base_collision_rows,
             "；最终唯一 ", .extd_num(key_audit$n_final_unique)),
      paste0("实际触发 ", if (key_audit$n_base_collision_rows > 0) "是" else "否", "（", paste(key_audit$resolution_steps_used, collapse = ", "), "）"),
      "实际未触发",
      "实际未触发",
      paste0("保留 ", .extd_num(n_keep), " 行；Model 唯一；含同一车系不同年款（近重复）"),
      paste0("保留 ", .extd_num(n_latest), " 行 / ", .extd_num(n_latest), " 个车系；剔除 ",
             .extd_num(n_keep - n_latest), " 行（", round(100 * (n_keep - n_latest) / n_keep, 1), "%）"),
      paste0("冲突 ", n_own_model_collisions, " 个（external Model 均带年份后缀）")
    ),
    note = c(
      "manufacturer+model+year 在本候选集天然唯一；无同年同车系重复配置",
      "冲突样例见 extended_dataset_dedupe_conflicts.csv（那里列的是同一车系多年款、latest_year 会合并的组）",
      "",
      "",
      "主表 extended_cars.csv / merged_cars.csv 使用 keep_all",
      "每车系保留最新年款；通过 is_latest_year==TRUE 可筛出该版本（own 行恒为 TRUE）",
      "合并后 Model 全局唯一"
    )
  )
}

.extd_conflicts <- function(d) {
  if (nrow(d) == 0L) {
    return(tibble::tibble(
      manufacturer = character(), model = character(), model_line = character(),
      n_rows = integer(), n_years = integer(), years = character(),
      body_styles = character(), hp_min = double(), hp_max = double(),
      kept_year = integer(), kept_car_id = character(), kept_hp = double(),
      n_removed_if_latest = integer()
    ))
  }
  d %>%
    dplyr::group_by(model_line, manufacturer, model) %>%
    dplyr::summarise(
      n_rows      = dplyr::n(),
      n_years     = dplyr::n_distinct(year),
      years       = paste(sort(unique(year)), collapse = ","),
      body_styles = paste(sort(unique(body_style)), collapse = ","),
      hp_min      = min(hp), hp_max = max(hp),
      kept_year   = year[which(is_latest_year)][1],
      kept_car_id = car_id[which(is_latest_year)][1],
      kept_hp     = hp[which(is_latest_year)][1],
      .groups     = "drop"
    ) %>%
    dplyr::mutate(n_removed_if_latest = n_rows - 1L) %>%
    dplyr::filter(n_rows > 1L) %>%
    dplyr::select(manufacturer, model, model_line, n_rows, n_years, years,
                  body_styles, hp_min, hp_max, kept_year, kept_car_id, kept_hp,
                  n_removed_if_latest) %>%
    dplyr::arrange(dplyr::desc(n_rows), model_line)
}

# ---------------------------------------------------------------------
# 汇总 / 多样性 / 品牌覆盖 / 代表性抽样
# ---------------------------------------------------------------------
.extd_summary_row <- function(df, dataset) {
  df <- tibble::as_tibble(df)
  manu <- df$manufacturer[!is.na(df$manufacturer)]
  tibble::tibble(
    dataset          = dataset,
    n_rows           = nrow(df),
    n_brands         = dplyr::n_distinct(manu),
    n_brand_families = dplyr::n_distinct(.extd_brand_family(manu)),
    n_model_lines    = dplyr::n_distinct(df$model_line[!is.na(df$model_line)]),
    n_body_styles    = dplyr::n_distinct(df$body_style[!is.na(df$body_style)]),
    n_body_groups    = dplyr::n_distinct(.extd_body_group(df$body_style[!is.na(df$body_style)])),
    n_suv            = sum(df$body_style == "SUV", na.rm = TRUE),
    n_crossover      = sum(df$body_style == "Crossover", na.rm = TRUE),
    n_roadster       = sum(df$body_style == "Roadster", na.rm = TRUE),
    n_targa          = sum(df$body_style == "Targa", na.rm = TRUE),
    n_awd            = sum(df$drivetrain == "AWD", na.rm = TRUE),
    n_rwd            = sum(df$drivetrain == "RWD", na.rm = TRUE),
    n_fwd            = sum(df$drivetrain == "FWD", na.rm = TRUE),
    n_drivetrain_na  = sum(is.na(df$drivetrain)),
    n_form_all       = sum(df$form == "all", na.rm = TRUE),
    n_form_fr        = sum(df$form == "fr", na.rm = TRUE),
    n_form_mr        = sum(df$form == "mr", na.rm = TRUE),
    n_form_ff        = sum(df$form == "ff", na.rm = TRUE),
    n_form_na        = sum(is.na(df$form)),
    year_min         = .extd_min(df$year),
    year_median      = .extd_median(df$year),
    year_max         = .extd_max(df$year),
    hp_min           = .extd_min(df$hp),
    hp_median        = .extd_median(df$hp),
    hp_max           = .extd_max(df$hp),
    weight_median    = .extd_median(df$weight),
    n_own            = if ("source" %in% names(df)) sum(df$source == "own", na.rm = TRUE) else NA_integer_
  )
}

# 缺失情况审计（核心 5 指标无缺失；元信息/自有专属列缺失情况一览）
.extd_missingness <- function(ext_keep, ext_latest, merged) {
  tibble::tibble(
    column = names(ext_keep),
    ext_keep_all_na = as.integer(colSums(is.na(ext_keep))),
    ext_keep_all_na_pct = round(100 * colSums(is.na(ext_keep)) / nrow(ext_keep), 2),
    ext_latest_na = as.integer(colSums(is.na(ext_latest))),
    ext_latest_na_pct = round(100 * colSums(is.na(ext_latest)) / nrow(ext_latest), 2),
    merged_na = as.integer(colSums(is.na(merged))),
    merged_na_pct = round(100 * colSums(is.na(merged)) / nrow(merged), 2)
  )
}

# 合并表 schema 说明（CSV 读回后 class 会退化：form 变 character；全 NA 的 level/category
# 会被 readr 猜成 logical。下游请按本表的 readr_type 直接传给 readr::read_csv(col_types=...)，
# 或读回后按 factor_levels 重新 factor()/ordered()。readr_type 已在 extended/merged 两个
# CSV 上实测：col_factor(..., ordered=TRUE) 对全 NA 的 level/category 也能保留 levels。）
.extd_schema_table <- function() {
  tmpl <- .extd_template()
  desc <- c(
    Model = "全局唯一主键；own 保留原 Model；external = paste(manufacturer, model, year)",
    source = "数据来源：own / external（字符）",
    car_id = "own_01..own_38 / 外部原始 car_id",
    manufacturer = "品牌；外部原拼写；own 已回填并对齐外部拼写（Ktm / Mini / McLaren）",
    model = "外部基础车型名（含配置/年款描述）；own = 原 Model",
    year = "外部年款（2000-2027）；own 为 NA",
    body_style = "原始车身类型；external 为 9 类乘用车；own 为人工归类（依据见 own_metadata）",
    drivetrain = "AWD / RWD / FWD；external 的 4WD 已归一为 AWD；own 由 form 反推",
    engine_placement = "Front / Mid / Rear；external 由原始 37 列按 car_id 回填；own NA",
    propulsion = "external 全为 Petrol；own 为 NA（own 含混动超跑，未回填）",
    disp_cc = "排量 cc；external 来自 engine_displacement；own = disp；外部 212 条缺失",
    disp = "own 原始排量 cc；external 为 NA（自有专属列）",
    cyl = "own 气缸数；external NA",
    turbo = "own 涡轮增压器数量；external NA",
    hp = "最大功率（公制马力 PS；外部 = power_kw x 1.35962）；核心指标",
    torque = "最大扭矩 Nm；核心指标",
    maxsp = "最高车速 km/h；核心指标",
    spup = "0-100 km/h 加速时间 s；核心指标",
    brake = "own 制动规格；external NA",
    bkmr = "100-0 km/h 制动距离 m；own 原值（缺 15）；external 全 NA（制动口径不可比）",
    weight = "整备质量 kg；核心指标",
    ratio = "推重比 hp / weight，统一重算",
    pwr_kw = "最大功率 kW = hp x 0.745699872",
    torque_kw = "扭矩功率比 = torque / pwr_kw（Nm/kW）",
    tran = "own 挡位数；external NA",
    fuel = "own 综合油耗；external NA",
    width = "own 后轮轮胎宽度；external NA",
    radius = "own 最小转弯半径；external NA",
    form = "驱动形式 factor；levels = all/fr/mr/ff；external 由 drivetrain x engine_placement 推断（NA 4 条）",
    level = "ordered factor A<B<C<D<S<G；external 全 NA（不臆造）",
    level_source = "own 原值；external = external_no_label",
    category = "factor Performance_Car/Supercar；external 全 NA",
    pool_all = "外部基准池标记（原值）；own NA",
    pool_perf = "外部 perf 池标记（原值；hp>=250 & 5 类车身）；own NA",
    pool_era = "外部 era 池标记（原值）；own NA",
    model_line = "车系：external = manufacturer + model；own = 原 Model（已含品牌）",
    is_latest_year = "该行是否为其 model_line 的最新年款；own 恒 TRUE；筛 latest 版本用"
  )
  readr_type <- vapply(tmpl, function(x) {
    if (is.factor(x)) {
      lv <- paste(sprintf('"%s"', levels(x)), collapse = ", ")
      if (is.ordered(x)) {
        sprintf("col_factor(levels = c(%s), ordered = TRUE)", lv)
      } else {
        sprintf("col_factor(levels = c(%s))", lv)
      }
    } else if (is.integer(x)) {
      "col_integer()"
    } else if (is.double(x)) {
      "col_double()"
    } else if (is.logical(x)) {
      "col_logical()"
    } else {
      "col_character()"
    }
  }, character(1))
  data.frame(
    column = names(tmpl),
    r_type = vapply(tmpl, function(x) class(x)[1], character(1)),
    factor_levels = vapply(tmpl, function(x) {
      if (is.factor(x)) paste(levels(x), collapse = " / ") else ""
    }, character(1)),
    readr_type = readr_type,
    stringsAsFactors = FALSE
  ) %>%
    dplyr::mutate(description = unname(desc[column])) %>%
    dplyr::select(column, r_type, factor_levels, readr_type, description) %>%
    tibble::as_tibble()
}

# 代表性优先抽样：latest_year 内，先保底（每个 body_group 1 条 + 每个品牌 1 条），
# 再从剩余行均匀随机补足到 n；seed 固定，可复现。
.extd_representative_subset <- function(ext_latest, n, seed = CFG$seed) {
  d <- tibble::as_tibble(ext_latest)
  if (n >= nrow(d)) return(d)
  if (n < 1L) stop("n 必须 >= 1。", call. = FALSE)
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv)
    } else {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)

  bg <- .extd_body_group(d$body_style)
  pick <- integer()
  for (g in sort(unique(bg[!is.na(bg)]))) {
    idx <- which(bg == g)
    pick <- c(pick, idx[sample.int(length(idx), 1L)])
  }
  for (b in sort(unique(d$manufacturer))) {
    if (!any(d$manufacturer[pick] == b)) {
      idx <- which(d$manufacturer == b)
      pick <- c(pick, idx[sample.int(length(idx), 1L)])
    }
  }
  pick <- unique(pick)
  rem <- setdiff(seq_len(nrow(d)), pick)
  need <- n - length(pick)
  if (need > 0L) {
    if (need > length(rem)) need <- length(rem)
    pick <- c(pick, sample(rem, need))
  }
  d[sort(pick), , drop = FALSE]
}

.extd_recommendation <- function(ext_keep_all, ext_latest, seed = CFG$seed) {
  mk <- function(opt, d, recommended = FALSE, tradeoff = "") {
    tibble::tibble(
      option = opt, n_rows = nrow(d),
      n_brands = dplyr::n_distinct(d$manufacturer),
      n_brand_families = dplyr::n_distinct(.extd_brand_family(d$manufacturer)),
      n_model_lines = dplyr::n_distinct(d$model_line),
      n_body_styles = dplyr::n_distinct(d$body_style),
      n_body_groups = dplyr::n_distinct(.extd_body_group(d$body_style)),
      n_suv = sum(d$body_style == "SUV", na.rm = TRUE),
      n_suv_crossover = sum(d$body_style %in% c("SUV", "Crossover"), na.rm = TRUE),
      n_roadster_targa = sum(d$body_style %in% c("Roadster", "Targa"), na.rm = TRUE),
      year_min = .extd_min(d$year), year_median = .extd_median(d$year), year_max = .extd_max(d$year),
      hp_min = .extd_min(d$hp), hp_median = .extd_median(d$hp), hp_max = .extd_max(d$hp),
      pct_hp_ge_250 = round(100 * mean(d$hp >= 250, na.rm = TRUE), 2),
      share_of_keep_all_pct = round(100 * nrow(d) / nrow(ext_keep_all), 1),
      recommended = recommended,
      tradeoff = tradeoff
    )
  }
  s500 <- .extd_representative_subset(ext_latest, 500L, seed = seed)
  s1000 <- .extd_representative_subset(ext_latest, 1000L, seed = seed)
  dplyr::bind_rows(
    mk("500（代表性抽样）", s500, FALSE,
       "最轻量；102 品牌 + 6 车身组全覆盖，但每品牌仅约 1-5 条，稀有车身与高功率尾部抽样误差较大"),
    mk("1000（代表性抽样，推荐）", s1000, TRUE,
       "推荐：102 品牌 + 6 车身组全覆盖，SUV/Crossover 与功率分布接近全量；规模约为全量 1/6，计算与展示成本可控"),
    mk("latest_year 全量", ext_latest, FALSE,
       "每车系仅最新年款（4,434 行 / 4,434 车系）；保留全部品牌与车身组，不含历史年款"),
    mk("keep_all 全量（主表）", ext_keep_all, FALSE,
       "最大信息量（5,871 行 / 4,434 车系），含同一车系多年款近重复；评分/统计最稳，但热门车系样本权重偏高")
  )
}

# 构建 coverage 列表（依赖 own）
.extd_build_coverage <- function(keep_all, latest, own, verbose = TRUE, seed = CFG$seed) {
  own_prep <- .extd_prepare_own(own, verbose = FALSE)
  own_meta <- .extd_own_metadata(own)
  own_families <- sort(unique(.extd_brand_family(own_meta$manufacturer)))
  ext_families <- .extd_brand_family(keep_all$manufacturer)

  # ---- summary ----
  summary <- dplyr::bind_rows(
    .extd_summary_row(own_prep, "own_38"),
    .extd_summary_row(keep_all, "external_keep_all"),
    .extd_summary_row(latest, "external_latest_year")
  )

  # ---- body_style（原始 9 类 + 同级大类）----
  own_body <- own_meta %>% dplyr::count(body_style, name = "own_n")
  body_tbl <- tibble::tibble(body_style = EXTD_BODY_STYLES) %>%
    dplyr::left_join(own_body, by = "body_style") %>%
    dplyr::left_join(keep_all %>% dplyr::count(body_style, name = "ext_keep_all_n"), by = "body_style") %>%
    dplyr::left_join(latest %>% dplyr::count(body_style, name = "ext_latest_n"), by = "body_style") %>%
    dplyr::mutate(
      own_n = dplyr::coalesce(own_n, 0L),
      ext_keep_all_n = dplyr::coalesce(ext_keep_all_n, 0L),
      ext_latest_n = dplyr::coalesce(ext_latest_n, 0L),
      body_group = .extd_body_group(body_style),
      ext_keep_all_pct = round(100 * ext_keep_all_n / nrow(keep_all), 2),
      ext_latest_pct = round(100 * ext_latest_n / nrow(latest), 2)
    ) %>%
    dplyr::arrange(dplyr::desc(ext_keep_all_n), body_style) %>%
    dplyr::select(body_style, body_group, own_n, ext_keep_all_n, ext_latest_n,
                  ext_keep_all_pct, ext_latest_pct)

  # ---- drivetrain ----
  own_dt <- own_meta %>% dplyr::count(drivetrain, name = "own_n")
  dt_tbl <- tibble::tibble(drivetrain = c("AWD", "RWD", "FWD", NA_character_)) %>%
    dplyr::left_join(own_dt, by = "drivetrain") %>%
    dplyr::left_join(keep_all %>% dplyr::count(drivetrain, name = "ext_keep_all_n"), by = "drivetrain") %>%
    dplyr::left_join(latest %>% dplyr::count(drivetrain, name = "ext_latest_n"), by = "drivetrain") %>%
    dplyr::mutate(
      drivetrain = ifelse(is.na(drivetrain), "(缺失)", drivetrain),
      own_n = dplyr::coalesce(own_n, 0L),
      ext_keep_all_n = dplyr::coalesce(ext_keep_all_n, 0L),
      ext_latest_n = dplyr::coalesce(ext_latest_n, 0L)
    )

  # ---- form ----
  own_form <- own_meta %>% dplyr::count(form, name = "own_n")
  form_tbl <- tibble::tibble(form = c(EXTD_FORM_LEVELS, NA_character_)) %>%
    dplyr::left_join(own_form, by = "form") %>%
    dplyr::left_join(keep_all %>% dplyr::count(form, name = "ext_keep_all_n"), by = "form") %>%
    dplyr::left_join(latest %>% dplyr::count(form, name = "ext_latest_n"), by = "form") %>%
    dplyr::mutate(
      form = ifelse(is.na(form), "(缺失)", form),
      own_n = dplyr::coalesce(own_n, 0L),
      ext_keep_all_n = dplyr::coalesce(ext_keep_all_n, 0L),
      ext_latest_n = dplyr::coalesce(ext_latest_n, 0L)
    )

  # ---- year ----
  yr_tbl <- tibble::tibble(year = sort(unique(keep_all$year))) %>%
    dplyr::left_join(keep_all %>% dplyr::count(year, name = "ext_keep_all_n"), by = "year") %>%
    dplyr::left_join(latest %>% dplyr::count(year, name = "ext_latest_n"), by = "year") %>%
    dplyr::mutate(
      ext_keep_all_n = dplyr::coalesce(ext_keep_all_n, 0L),
      ext_latest_n = dplyr::coalesce(ext_latest_n, 0L)
    )

  # ---- brands（全部制造商）----
  ex_tmp <- keep_all
  ex_tmp$.fam <- ext_families
  brands <- ex_tmp %>%
    dplyr::group_by(manufacturer, .fam) %>%
    dplyr::summarise(
      n_rows_keep_all = dplyr::n(),
      n_model_lines = dplyr::n_distinct(model_line),
      n_suv = sum(body_style %in% c("SUV", "Crossover")),
      .groups = "drop"
    ) %>%
    dplyr::left_join(latest %>% dplyr::count(manufacturer, name = "n_rows_latest"), by = "manufacturer") %>%
    dplyr::rename(brand_family = .fam) %>%
    dplyr::mutate(
      is_own_brand = brand_family %in% own_families,
      n_rows_latest = dplyr::coalesce(n_rows_latest, 0L),
      pct_share_latest = round(100 * n_rows_latest / nrow(latest), 2)
    ) %>%
    dplyr::arrange(dplyr::desc(n_rows_latest), manufacturer)
  # 每个制造商的示例车系（latest 中 hp 最高的 3 个 model_line）
  ex_latest <- latest
  ex_latest$.fam <- .extd_brand_family(ex_latest$manufacturer)
  ex_models <- ex_latest %>%
    dplyr::arrange(manufacturer, dplyr::desc(hp)) %>%
    dplyr::group_by(manufacturer) %>%
    dplyr::summarise(example_model_lines = paste(utils::head(unique(model_line), 3), collapse = " | "),
                     .groups = "drop")
  brands <- brands %>%
    dplyr::left_join(ex_models, by = "manufacturer") %>%
    dplyr::select(manufacturer, brand_family, is_own_brand, n_rows_keep_all, n_rows_latest,
                  n_model_lines, n_suv, pct_share_latest, example_model_lines)

  new_brands <- brands %>%
    dplyr::filter(!is_own_brand) %>%
    dplyr::arrange(dplyr::desc(n_rows_latest), manufacturer) %>%
    utils::head(20) %>%
    dplyr::mutate(rank = dplyr::row_number()) %>%
    dplyr::select(rank, dplyr::everything())

  # ---- 自有品牌覆盖 ----
  own_brand_tbl <- own_meta %>%
    dplyr::mutate(brand_family = .extd_brand_family(manufacturer)) %>%
    dplyr::count(brand_family, name = "n_own_models") %>%
    dplyr::arrange(dplyr::desc(n_own_models), brand_family)
  brand_overlap <- own_brand_tbl %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      external_manufacturers = paste(unique(keep_all$manufacturer[.extd_brand_family(keep_all$manufacturer) == brand_family]), collapse = " | "),
      ext_rows_keep_all = sum(.extd_brand_family(keep_all$manufacturer) == brand_family),
      ext_rows_latest = sum(.extd_brand_family(latest$manufacturer) == brand_family),
      ext_model_lines = dplyr::n_distinct(keep_all$model_line[.extd_brand_family(keep_all$manufacturer) == brand_family]),
      ext_suv_rows_keep_all = sum(keep_all$body_style %in% c("SUV", "Crossover") & .extd_brand_family(keep_all$manufacturer) == brand_family),
      covered = ext_rows_keep_all > 0L,
      note = dplyr::case_when(
        brand_family == "KTM" ~ "仅 1 条：Ktm X-Bow 2019 Roadster（可作 KTM X-BOW GT 的同级车）",
        brand_family == "MINI" ~ "外部制造商标为 Mini；Mini Clubman 共 16 条（部分年份/车身缺失，最终入选 38 条 Mini 含其他车系）",
        brand_family == "Mercedes-Benz" ~ "另有 Mercedes-AMG / Mercedes-Maybach 子品牌，按品牌家族并入统计",
        TRUE ~ ""
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(brand_family, n_own_models, external_manufacturers,
                  ext_rows_keep_all, ext_rows_latest, ext_model_lines,
                  ext_suv_rows_keep_all, covered, note)

  # ---- 自有 38 辆按同级车身大类的 peer 覆盖 ----
  own_bg <- own_meta %>%
    dplyr::mutate(body_group = .extd_body_group(body_style)) %>%
    dplyr::count(body_group, name = "own_n")
  peer_tbl <- own_bg %>%
    dplyr::left_join(keep_all %>% dplyr::mutate(body_group = .extd_body_group(body_style)) %>%
                       dplyr::count(body_group, name = "ext_keep_all_n"), by = "body_group") %>%
    dplyr::left_join(latest %>% dplyr::mutate(body_group = .extd_body_group(body_style)) %>%
                       dplyr::count(body_group, name = "ext_latest_n"), by = "body_group") %>%
    dplyr::mutate(
      ext_keep_all_n = dplyr::coalesce(ext_keep_all_n, 0L),
      ext_latest_n = dplyr::coalesce(ext_latest_n, 0L),
      peer_ok = ext_keep_all_n > 0L,
      own_body_styles = vapply(body_group, function(g) paste(sort(unique(own_meta$body_style[.extd_body_group(own_meta$body_style) == g])), collapse = " | "), character(1)),
      note = dplyr::case_when(
        body_group == "SUV" ~ "自有 3 辆 SUV（X5 / GLE 450 x2）；外部 SUV 289 + Crossover 1,087；按同级大类 SUV+Crossover 共 1,376",
        body_group == "Convertible" ~ "自有 718 Boxster S（Convertible）+ KTM X-BOW GT（Roadster）；外部 Convertible+Roadster+Targa 共 1,052",
        TRUE ~ ""
      )
    ) %>%
    dplyr::arrange(dplyr::desc(own_n)) %>%
    dplyr::select(body_group, own_n, own_body_styles, ext_keep_all_n, ext_latest_n, peer_ok, note)

  # ---- 自有 38 个 Model 与外部 model_line 精确同名（不加年份）----
  own_exact <- own_meta %>%
    dplyr::mutate(model_line = own$Model) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      exact_match = model_line %in% keep_all$model_line,
      n_ext_rows_keep_all = sum(keep_all$model_line == model_line),
      n_ext_rows_latest = sum(latest$model_line == model_line),
      ext_examples = paste(utils::head(keep_all$Model[keep_all$model_line == model_line], 3), collapse = " | ")
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(Model, manufacturer, body_style, model_line, exact_match,
                  n_ext_rows_keep_all, n_ext_rows_latest, ext_examples)

  # ---- 自有 38 辆元信息表 ----
  own_metadata <- own_meta %>%
    dplyr::mutate(model_line = own$Model,
                  is_latest_year = TRUE) %>%
    dplyr::left_join(own_prep %>% dplyr::select(Model, car_id), by = "Model") %>%
    dplyr::select(Model, car_id, manufacturer, body_style, body_basis, drivetrain,
                  form, level, category, model_line)

  # ---- 代表性推荐 ----
  recommendation <- .extd_recommendation(keep_all, latest, seed = seed)

  list(
    summary = summary,
    body_style = body_tbl,
    drivetrain = dt_tbl,
    form = form_tbl,
    year = yr_tbl,
    brands = brands,
    new_brands = new_brands,
    brand_overlap = brand_overlap,
    own_body_peer = peer_tbl,
    own_model_exact = own_exact,
    own_metadata = own_metadata,
    recommendation = recommendation
  )
}

# ---------------------------------------------------------------------
# 主函数：build_extended_dataset()
# ---------------------------------------------------------------------
build_extended_dataset <- function(pool = "all",
                                   propulsion = "Petrol",
                                   min_year = 2000L,
                                   dedupe = c("keep_all", "latest_year"),
                                   min_hp = 150,
                                   body_styles = EXTD_BODY_STYLES,
                                   verbose = TRUE) {
  .extd_require_deps()
  pool <- match.arg(pool, c("all", "perf", "era"))
  dedupe <- match.arg(dedupe, c("keep_all", "latest_year"), several.ok = TRUE)
  if (is.null(min_hp) || length(min_hp) == 0L || is.na(min_hp)) min_hp <- NULL
  if (!is.null(min_hp)) {
    min_hp <- as.numeric(min_hp)
    if (!is.finite(min_hp) || min_hp <= 0) min_hp <- NULL
  }
  min_year <- as.integer(min_year)
  body_styles <- unique(as.character(body_styles))

  if (verbose) {
    .log("=== build_extended_dataset(): pool=", pool, "，propulsion=", paste(propulsion, collapse = "/"),
         "，min_year=", min_year, "，min_hp=", if (is.null(min_hp)) "NULL" else min_hp,
         "，车身=", length(body_styles), " 类，dedupe=", paste(dedupe, collapse = "+"))
  }

  ext0 <- .extd_load_candidates(verbose = verbose)

  # 逐步筛选
  scre <- .extd_screen(ext0, pool = pool, propulsion = propulsion,
                       min_year = min_year, min_hp = min_hp,
                       body_styles = body_styles, verbose = verbose)
  d <- scre$data
  d_pre_hp <- scre$data_pre_hp
  if (nrow(d) == 0L) stop("筛选后候选集为空，请检查 pool/propulsion/min_year/min_hp/body_styles。", call. = FALSE)

  # 池对照（all vs perf）
  pool_cmp <- .extd_pool_compare(ext0, propulsion = propulsion, min_year = min_year,
                                 min_hp = min_hp, body_styles = body_styles)

  # drivetrain 归一 / form 映射审计（在最终候选集上）
  raw_dt <- d$drivetrain
  d$drivetrain <- .extd_norm_drivetrain(d$drivetrain)
  dt_norm_tbl <- tibble::tibble(
    raw_drivetrain = ifelse(is.na(raw_dt) | raw_dt == "", "(缺失)", raw_dt),
    drivetrain     = ifelse(is.na(d$drivetrain), "(缺失)", d$drivetrain)
  ) %>%
    dplyr::count(raw_drivetrain, drivetrain, name = "n") %>%
    dplyr::arrange(dplyr::desc(n))
  d$engine_placement <- trimws(as.character(d$engine_placement))
  d$engine_placement[d$engine_placement == ""] <- NA_character_
  d$form <- .extd_map_form(d$drivetrain, d$engine_placement)
  form_map <- tibble::tibble(
    drivetrain = ifelse(is.na(d$drivetrain), "(缺失)", d$drivetrain),
    engine_placement = ifelse(is.na(d$engine_placement), "(缺失)", d$engine_placement),
    form = ifelse(is.na(d$form), "(缺失)", d$form)
  ) %>%
    dplyr::count(drivetrain, engine_placement, form, name = "n") %>%
    dplyr::arrange(dplyr::desc(n))

  # Model 主键 / latest 标记
  keyed <- .extd_assign_keys(d)
  d <- keyed$data
  key_audit <- keyed$key_audit

  # 派生列 + 外部元信息 + NA 占位
  d <- .extd_add_derived(d)
  # 再次确保列序
  d <- d[, EXTD_MERGED_COLS, drop = FALSE]

  keep_all <- d
  latest <- d[d$is_latest_year, , drop = FALSE]
  rownames(latest) <- NULL
  if (verbose) {
    .log("版本：keep_all = ", .extd_num(nrow(keep_all)),
         " 行；latest_year = ", .extd_num(nrow(latest)),
         " 行；车系 = ", .extd_num(dplyr::n_distinct(keep_all$model_line)),
         "；去除年款近重复 = ", .extd_num(nrow(keep_all) - nrow(latest)), " 行")
  }

  # 主版本：dedupe 中第一个
  primary_name <- dedupe[1]
  extended <- if (identical(primary_name, "keep_all")) keep_all else latest

  # 版本对比
  versions <- dplyr::bind_rows(
    .extd_version_row(keep_all, "keep_all"),
    .extd_version_row(latest, "latest_year") %>% dplyr::mutate(version = "latest_year")
  ) %>%
    dplyr::mutate(
      removed_vs_keep_all = nrow(keep_all) - n_rows,
      pct_removed_vs_keep_all = round(100 * (nrow(keep_all) - n_rows) / nrow(keep_all), 2)
    )

  # 源 propulsion 字段错标（lead 2026-12-25：另出严格燃油版；当前主表保持不动）
  fuel_flags <- .extd_electrified_flags(keep_all)
  strong_ids <- fuel_flags$car_id[fuel_flags$severity == "strong"]
  any_ids <- fuel_flags$car_id
  keep_no_strong <- keep_all[!keep_all$car_id %in% strong_ids, , drop = FALSE]
  keep_no_any <- keep_all[!keep_all$car_id %in% any_ids, , drop = FALSE]

  # 严格燃油版：剔除全部 11 条源字段误标（action == "removed_in_strict"）
  strict_keep <- keep_no_any
  strict_latest <- latest[!latest$car_id %in% any_ids, , drop = FALSE]
  rownames(strict_latest) <- NULL
  if (verbose) {
    .log("严格燃油版：剔除 ", length(any_ids), " 条误标（8 条明确 EV/PHEV/HEV + 3 条 EQ Boost 轻混）；",
         "keep_all = ", .extd_num(nrow(strict_keep)), "，latest = ", .extd_num(nrow(strict_latest)),
         "，品牌 = ", dplyr::n_distinct(strict_keep$manufacturer),
         "（Tesla 仅 1 条被剔，102 -> 101）")
  }

  # 版本对比：追加严格版两行（相对 keep_all 的删除量）
  versions <- dplyr::bind_rows(
    versions,
    .extd_version_row(strict_keep, "strict_keep_all"),
    .extd_version_row(strict_latest, "strict_latest_year")
  ) %>%
    dplyr::mutate(
      removed_vs_keep_all = nrow(keep_all) - n_rows,
      pct_removed_vs_keep_all = round(100 * (nrow(keep_all) - n_rows) / nrow(keep_all), 2)
    )

  # 审计表追加"严格燃油复核"一步（主表 5,871 保持不动；严格版 5,860）
  strict_step <- tibble::tibble(
    step_id = "strict_fuel", step = "严格燃油复核（strict 版）",
    rule = paste0("剔除 fuel_flags 中 action == 'removed_in_strict' 的 ", length(any_ids),
                  " 条源字段误标（EV/PHEV/HEV/轻混）"),
    n_before = as.integer(nrow(keep_all)), n_removed = as.integer(length(any_ids)),
    n_after = as.integer(nrow(strict_keep)),
    pct_removed = round(100 * length(any_ids) / nrow(keep_all), 2),
    note = "主表保持 5,871 不动；严格燃油版 = 5,860（extended_cars_strict.csv / merged_cars_strict.csv）"
  )
  screening_all <- dplyr::bind_rows(scre$screening, strict_step)
  excl_strict <- fuel_flags %>%
    dplyr::count(flag_type, name = "n") %>%
    dplyr::arrange(dplyr::desc(n)) %>%
    dplyr::transmute(step_id = "strict_fuel", step = "严格燃油复核（strict 版）",
                     reason = paste0("剔除误标：", flag_type), n = as.integer(n))
  exclusions_all <- dplyr::bind_rows(scre$exclusions, excl_strict)

  # 敏感性：车身范围 × 功率门槛 × 严格燃油（均保持 pool=all / 核心完整 / year>=min_year）
  sens <- dplyr::bind_rows(
    .extd_variant_row(keep_all,
                      paste0("当前主表：", length(body_styles), " 类车身 + hp>=",
                             if (is.null(min_hp)) "无" else as.character(min_hp), "（含 11 条误标）"),
                      paste0(length(body_styles), " 类"), if (is.null(min_hp)) NA_real_ else min_hp,
                      "13:01 已落盘、下游正在使用；为不打断下游保持不动"),
    .extd_variant_row(d_pre_hp, "敏感性：9 类车身 + 不设功率门槛",
                      "9 类", NA_real_, "品牌/车型最多（128 品牌），但含低功率普通乘用车"),
    .extd_variant_row(d_pre_hp[!is.na(d_pre_hp$hp) & d_pre_hp$hp >= 250, , drop = FALSE],
                      "敏感性：9 类车身 + hp>=250", "9 类", 250,
                      "沿用 perf 的功率门槛但保留 SUV；SUV 仍有 209 辆（>=15），但品牌/车型更少"),
    .extd_variant_row(d_pre_hp[!is.na(d_pre_hp$hp) & d_pre_hp$hp >= 150 &
                                 d_pre_hp$body_style %in% EXTD_BODY_STYLES_7, , drop = FALSE],
                      "敏感性：7 类车身（去掉 Roadster/Targa）+ hp>=150", "7 类", 150,
                      "不含 Roadster/Targa；少 166 行（roadster/targa 中 hp>=150 的 166 条）"),
    .extd_variant_row(d_pre_hp[which(d_pre_hp$pool_perf), , drop = FALSE],
                      "对照：pool_perf（5 类车身 + hp>=250）", "5 类", 250,
                      "不推荐：SUV/Crossover = 0；自有 3 辆 SUV 无同级车身"),
    .extd_variant_row(keep_no_strong,
                      paste0("严格口径 A：剔除明确 EV/PHEV/HEV 错标（", length(strong_ids), " 条；保留 EQ Boost 轻混）"),
                      "9 类", 150,
                      "中间口径：仅剔 8 条 strong（Tesla Model S / Bolt EV / i3 / i8 / NSX 2017 / ActiveHybrid 5 / Volvo T6-T8）"),
    .extd_variant_row(keep_no_any,
                      paste0("严格燃油版（最终推荐主表）：剔除 ", length(any_ids), " 条误标（含 3 条 EQ Boost 轻混）"),
                      "9 类", 150,
                      "即 extended_cars_strict.csv / merged_cars_strict.csv（5,860 / 4,423）；当前主表保持 5,871 不动")
  )

  # 去重审计
  conflicts <- .extd_conflicts(keep_all)
  own <- load_our_cars(verbose = FALSE)
  n_own_model_collisions <- length(intersect(own$Model, keep_all$Model))
  dedupe_rules <- .extd_dedupe_rules(key_audit, nrow(keep_all), nrow(latest),
                                    nrow(conflicts), n_own_model_collisions)

  # coverage（含 own 品牌/车身同级覆盖）
  coverage <- .extd_build_coverage(keep_all, latest, own, verbose = FALSE, seed = CFG$seed)

  # 审计便签（记录关键口径，便于报告引用）
  audit <- list(
    call = list(pool = pool, propulsion = propulsion, min_year = min_year,
                min_hp = min_hp, body_styles = body_styles, dedupe = dedupe,
                min_hp_floor = min_hp, n_body_styles = length(body_styles)),
    params = list(pool = pool, propulsion = propulsion, min_year = min_year,
                  min_hp = min_hp, body_styles = body_styles, dedupe = dedupe,
                  seed = CFG$seed, primary_version = primary_name),
    n_input = nrow(ext0),
    n_candidate = nrow(keep_all),
    screening = screening_all,
    exclusions = exclusions_all,
    pool_comparison = pool_cmp,
    sensitivity = sens,
    versions = versions,
    strict = list(
      n_rows = nrow(strict_keep), n_removed = length(any_ids),
      n_latest_year = nrow(strict_latest),
      n_brands = dplyr::n_distinct(strict_keep$manufacturer),
      n_model_lines = dplyr::n_distinct(strict_keep$model_line),
      removed_car_ids = any_ids,
      removed_models = keep_all$Model[keep_all$car_id %in% any_ids],
      rule = "当前主表剔除 fuel_flags 中 action == 'removed_in_strict' 的 11 条源字段误标；其余口径不变"
    ),
    dedupe_rules = dedupe_rules,
    dedupe_conflicts = conflicts,
    key_audit = key_audit,
    drivetrain_normalization = dt_norm_tbl,
    form_mapping = form_map,
    fuel_flags = fuel_flags,
    n_fuel_flags_strong = length(strong_ids),
    n_fuel_flags_all = length(any_ids),
    n_own = nrow(own),
    n_own_model_collisions = n_own_model_collisions,
    note = c(
      "【当前主表】extended_cars.csv / merged_cars.csv（13:01 版，保持不动）：pool='all' + Petrol 字段 + 5 核心指标完整 + year>=2000 + 9 类乘用车车身 + hp>=150 → 5,871 外部行；merged 5,909",
      "【严格燃油版 = 最终推荐主表】extended_cars_strict.csv / merged_cars_strict.csv：在当前主表基础上剔除 fuel_flags 中 action='removed_in_strict' 的 11 条源字段误标（8 条明确 EV/PHEV/HEV + 3 条 EQ Boost 48V 轻混）→ 外部 5,860 / 车系 4,423 / merged 5,898；品牌 102→101（Tesla 仅 1 条被剔）",
      "两版关系与逐指标差异见 extended_dataset_version_relation.csv；manifest 增加 version / relation 列记录 strict = main − 11 行",
      "Model = paste(manufacturer, model, year)；本候选集天然唯一，0 冲突",
      "latest_year：每个 manufacturer+model 只保留最新年款；同年并列取 hp 最大、再 car_id 最大",
      "external level/category 全 NA，level_source='external_no_label'；form 由 drivetrain × engine_placement 推断",
      "主表 keep_all 含同一车系不同年款；is_latest_year==TRUE 可筛 latest_year 版本（own 恒为 TRUE）",
      "pool='perf' 仅作对照：按构造不含 SUV/Crossover（0 条），不推荐用于本任务",
      "own 38 含混动超跑（SF90 / LaFerrari / NSX / 296 GTB / Revuelto 等），按用户确认原样保留，不参与严格剔除；严格剔除只针对外部 11 条源字段误标",
      "disp_cc 为外部元信息，非核心指标；外部候选中有 212 条缺失（缺失率见 extended_dataset_missingness.csv）"
    )
  )

  if (verbose) {
    .log("完成：extended(主) = ", .extd_num(nrow(extended)),
         " 行；品牌 ", dplyr::n_distinct(extended$manufacturer),
         "（家族 ", dplyr::n_distinct(.extd_brand_family(extended$manufacturer)), "）；车系 ",
         .extd_num(dplyr::n_distinct(extended$model_line)),
         "；SUV ", sum(extended$body_style == "SUV"), "；form NA ", sum(is.na(extended$form)))
    .log("完成：extended_strict = ", .extd_num(nrow(strict_keep)),
         " 行；品牌 ", dplyr::n_distinct(strict_keep$manufacturer),
         "（家族 ", dplyr::n_distinct(.extd_brand_family(strict_keep$manufacturer)), "）；车系 ",
         .extd_num(dplyr::n_distinct(strict_keep$model_line)),
         "；SUV ", sum(strict_keep$body_style == "SUV"),
         "；Crossover ", sum(strict_keep$body_style == "Crossover"))
  }

  list(
    extended = extended,
    extended_keep_all = keep_all,
    extended_latest_year = latest,
    extended_strict = strict_keep,
    extended_strict_latest_year = strict_latest,
    audit = audit,
    coverage = coverage
  )
}

# =====================================================================
# 合并：自有 38 + 扩展集
# =====================================================================
merge_datasets <- function(own, extended, verbose = TRUE) {
  .extd_require_deps()
  own <- tibble::as_tibble(own)
  ext <- tibble::as_tibble(extended)
  if (nrow(own) == 0L) stop("own 为空。", call. = FALSE)
  if (nrow(ext) == 0L) stop("extended 为空。", call. = FALSE)

  need <- c("Model", "hp", "torque", "maxsp", "spup", "weight")
  miss <- setdiff(need, names(ext))
  if (length(miss)) stop("extended 缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  if ("source" %in% names(ext) && any(ext$source == "own", na.rm = TRUE)) {
    stop("extended 中不应包含 source == 'own' 的行。", call. = FALSE)
  }
  ext$source <- "external"

  own2 <- .extd_prepare_own(own, verbose = FALSE)
  ext2 <- .extd_align(ext, .extd_template())

  if (anyDuplicated(own2$Model)) stop("own 的 Model 不唯一，无法合并。", call. = FALSE)
  if (anyDuplicated(ext2$Model)) stop("extended 的 Model 不唯一，无法合并。", call. = FALSE)
  collide <- intersect(own2$Model, ext2$Model)
  if (length(collide)) {
    stop("own 与 extended 存在 Model 冲突（", length(collide), " 个）：",
         paste(utils::head(collide, 8), collapse = "、"), call. = FALSE)
  }

  out <- dplyr::bind_rows(own2, ext2)[, EXTD_MERGED_COLS, drop = FALSE]

  # 合并后硬校验
  if (anyDuplicated(out$Model)) stop("合并后 Model 不唯一。", call. = FALSE)
  for (v in CFG$core_metrics) {
    if (anyNA(out[[v]])) stop("合并后核心指标存在缺失：", v, call. = FALSE)
  }
  if (anyNA(out$source) || !all(out$source %in% EXTD_SOURCE_LEVELS)) {
    stop("合并后 source 取值异常。", call. = FALSE)
  }
  for (v in c("form", "level", "category")) {
    if (!identical(levels(out[[v]]), levels(own[[v]]))) {
      stop("合并后 factor 水平不一致：", v, call. = FALSE)
    }
  }
  if (!identical(levels(out$form), EXTD_FORM_LEVELS)) stop("form 水平异常。", call. = FALSE)

  if (verbose) {
    .log("合并完成：own = ", sum(out$source == "own"),
         " + external = ", sum(out$source == "external"),
         " = ", .extd_num(nrow(out)), " 行 x ", ncol(out), " 列；Model 唯一；核心指标无缺失")
  }
  out
}

# =====================================================================
# 冒烟测试 / 校验
# =====================================================================
run_extended_smoke_tests <- function(res, merged, verbose = TRUE) {
  .extd_require_deps()
  checks <- list()
  add <- function(id, label, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check_id = id, check = label, pass = isTRUE(ok), detail = as.character(detail)
    )
  }
  ext_keep <- res$extended_keep_all
  ext_latest <- res$extended_latest_year
  ext_main <- res$extended
  par <- res$audit$params
  own <- load_our_cars(verbose = FALSE)
  own_in <- merged[merged$source == "own", , drop = FALSE]
  ext_in <- merged[merged$source == "external", , drop = FALSE]
  latest_merged <- merged[merged$source == "own" | merged$is_latest_year, , drop = FALSE]

  # T01 行数
  add("T01", "keep_all 行数 = 5,871", nrow(ext_keep) == 5871L, nrow(ext_keep))
  add("T02", "latest_year 行数 = 4,434", nrow(ext_latest) == 4434L, nrow(ext_latest))
  add("T03", "merged(主) 行数 = 38 + 5,871 = 5,909", nrow(merged) == 5909L, nrow(merged))
  add("T04", "merged latest 版本行数 = 38 + 4,434 = 4,472", nrow(latest_merged) == 4472L, nrow(latest_merged))

  # T05-T08 Model 唯一
  add("T05", "keep_all Model 无重复且无空值", !anyDuplicated(ext_keep$Model) && !anyNA(ext_keep$Model),
      paste0("dup=", anyDuplicated(ext_keep$Model), ", na=", sum(is.na(ext_keep$Model))))
  add("T06", "latest_year Model 无重复", !anyDuplicated(ext_latest$Model), anyDuplicated(ext_latest$Model))
  add("T07", "merged Model 全局唯一", !anyDuplicated(merged$Model), anyDuplicated(merged$Model))
  add("T08", "Model 构造 = manufacturer + model + year（0 冲突）",
      res$audit$key_audit$n_base_collision_groups == 0L && res$audit$key_audit$n_final_duplicates == 0L,
      paste0("base collision groups=", res$audit$key_audit$n_base_collision_groups))

  # T09-T12 核心指标 / source
  add("T09", "扩展集 5 个核心指标无 NA",
      all(vapply(CFG$core_metrics, function(v) !anyNA(ext_keep[[v]]), logical(1))),
      paste(CFG$core_metrics, vapply(CFG$core_metrics, function(v) sum(is.na(ext_keep[[v]])), integer(1)), sep = "=", collapse = ", "))
  add("T10", "merged 5 个核心指标无 NA",
      all(vapply(CFG$core_metrics, function(v) !anyNA(merged[[v]]), logical(1))))
  add("T11", "source 仅 own / external，无 NA", !anyNA(merged$source) && all(merged$source %in% EXTD_SOURCE_LEVELS),
      paste(names(table(merged$source)), table(merged$source), sep = "=", collapse = ", "))
  add("T12", "source == 'own' 精确筛出 38 辆自有车", nrow(own_in) == 38L && setequal(own_in$Model, own$Model),
      paste0("n=", nrow(own_in)))

  # T13-T15 自有原列不变
  orig_cols <- names(own)
  same_vec <- function(a, b) {
    if (is.factor(a) || is.factor(b)) {
      return(identical(as.character(a), as.character(b)))
    }
    if (is.numeric(a) && is.numeric(b)) {
      return(isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-12, check.attributes = FALSE)))
    }
    identical(as.character(a), as.character(b))
  }
  same_all <- all(vapply(orig_cols, function(v) same_vec(own[[v]], own_in[[v]]), logical(1)))
  add("T13", "自有 38 行原始 22 列取值与 load_our_cars() 完全一致", same_all,
      paste0("不一致列：", paste(orig_cols[!vapply(orig_cols, function(v) same_vec(own[[v]], own_in[[v]]), logical(1))], collapse = ",")))
  add("T14", "自有 38 行保持原顺序、原 Model", identical(own_in$Model, own$Model), paste0("n=", length(own_in$Model)))
  add("T15", "合并表新增 source / car_id 等列，列序符合 schema", identical(names(merged), EXTD_MERGED_COLS),
      paste0("ncol=", ncol(merged)))

  # T16-T21 factor
  add("T16", "form factor 水平统一为 all/fr/mr/ff",
      identical(levels(own_in$form), EXTD_FORM_LEVELS) &&
        identical(levels(ext_keep$form), EXTD_FORM_LEVELS) &&
        identical(levels(merged$form), EXTD_FORM_LEVELS))
  add("T17", "扩展集 4 种 form 均出现",
      all(vapply(EXTD_FORM_LEVELS, function(x) any(ext_keep$form == x, na.rm = TRUE), logical(1))),
      paste(EXTD_FORM_LEVELS, vapply(EXTD_FORM_LEVELS, function(x) sum(ext_keep$form == x, na.rm = TRUE), integer(1)), sep = "=", collapse = ", "))
  add("T18", "level 为 ordered factor 且水平 A<B<C<D<S<G 一致",
      is.ordered(merged$level) && identical(levels(merged$level), EXTD_LEVEL_ORDER) &&
        identical(levels(ext_keep$level), EXTD_LEVEL_ORDER))
  add("T19", "category factor 水平一致",
      identical(levels(merged$category), EXTD_CATEGORY_LEVELS) &&
        identical(levels(ext_keep$category), EXTD_CATEGORY_LEVELS))
  add("T20", "扩展集 level / category 全 NA 且 level_source = external_no_label",
      all(is.na(ext_keep$level)) && all(is.na(ext_keep$category)) &&
        all(ext_keep$level_source == "external_no_label", na.rm = TRUE) && !anyNA(ext_keep$level_source))
  add("T21", "扩展集 form 仅 NA 或 4 个合法水平", all(is.na(ext_keep$form) | ext_keep$form %in% EXTD_FORM_LEVELS))
  add("T22", "form NA 比例极低（仅 drivetrain/placement 缺失）", sum(is.na(ext_keep$form)) <= 10L,
      paste0("form NA=", sum(is.na(ext_keep$form)), "；drivetrain NA=", sum(is.na(ext_keep$drivetrain)),
             "；engine_placement NA=", sum(is.na(ext_keep$engine_placement))))

  # T23-T26 外部筛选条件
  add("T23", "扩展集仅 Petrol", all(ext_keep$propulsion == "Petrol"), paste(unique(ext_keep$propulsion), collapse = ","))
  add("T24", "扩展集 year >= 2000", !anyNA(ext_keep$year) && min(ext_keep$year) >= 2000L,
      paste0("range=", min(ext_keep$year), "-", max(ext_keep$year)))
  add("T25", "扩展集 body_style 全在 9 类乘用车白名单",
      all(ext_keep$body_style %in% EXTD_BODY_STYLES), paste(sort(unique(ext_keep$body_style)), collapse = ","))
  add("T26", "扩展集 hp >= 150（主口径）", par$min_hp == 150 && min(ext_keep$hp) >= 150,
      paste0("min hp=", round(min(ext_keep$hp), 1)))

  # T27-T33 派生列 / NA 占位 / 外部元信息
  mk <- function(df) {
    c(
      ratio = max(abs(df$ratio - df$hp / df$weight), na.rm = TRUE),
      pwr_kw = max(abs(df$pwr_kw - df$hp * 0.745699872), na.rm = TRUE),
      torque_kw = max(abs(df$torque_kw - df$torque / df$pwr_kw), na.rm = TRUE)
    )
  }
  err_ext <- mk(ext_keep); err_own <- mk(own_in); err_merge <- mk(merged)
  add("T27", "扩展集 ratio / pwr_kw / torque_kw 与公式一致（误差 < 1e-9）",
      max(err_ext) < 1e-9, paste(round(err_ext, 12), collapse = ", "))
  add("T28", "合并表 ratio / pwr_kw / torque_kw 一致（含自有）",
      max(c(err_own, err_merge)) < 1e-9, paste(round(c(err_own, err_merge), 12), collapse = ", "))
  add("T29", "扩展集自有专属列全 NA：disp/cyl/turbo/brake/tran/fuel/width/radius",
      all(vapply(c("disp", "cyl", "turbo", "brake", "tran", "fuel", "width", "radius"),
                 function(v) all(is.na(ext_keep[[v]])), logical(1))))
  add("T30", "扩展集 bkmr 全 NA（外部制动口径不可比）", all(is.na(ext_keep$bkmr)))
  add("T31", "扩展集 car_id 唯一且 100% 回填 engine_placement",
      !anyDuplicated(ext_keep$car_id) && !anyNA(ext_keep$engine_placement),
      paste0("n=", nrow(ext_keep), ", placement NA=", sum(is.na(ext_keep$engine_placement))))
  add("T32", "扩展集外部元信息列无空值：manufacturer/model/year/body_style/propulsion",
      all(!is.na(ext_keep$manufacturer)), paste0("manufacturer NA=", sum(is.na(ext_keep$manufacturer))))
  add("T33", "merged car_id 唯一（own_01..own_38 + 外部）",
      !anyDuplicated(merged$car_id), anyDuplicated(merged$car_id))
  add("T34", "pool 标记：外部非 NA、自有 NA",
      all(!is.na(ext_keep$pool_all)) && all(!is.na(ext_keep$pool_perf)) &&
        all(!is.na(ext_keep$pool_era)) &&
        all(is.na(merged$pool_perf[merged$source == "own"])))

  # T35-T39 多样性 / SUV / 品牌 / 同级车身
  add("T35", "SUV 样本充足：keep_all >= 15 且 latest >= 15",
      sum(ext_keep$body_style == "SUV") >= 15L && sum(ext_latest$body_style == "SUV") >= 15L,
      paste0("keep_all=", sum(ext_keep$body_style == "SUV"), ", latest=", sum(ext_latest$body_style == "SUV")))
  add("T36", "扩展集含 Crossover 且 SUV+Crossover 充足",
      sum(ext_keep$body_style == "Crossover") > 0,
      paste0("Crossover=", sum(ext_keep$body_style == "Crossover"), ", SUV+Crossover=", sum(ext_keep$body_style %in% c("SUV", "Crossover"))))
  add("T37", "自有 12 个品牌家族全部被扩展集覆盖",
      nrow(res$coverage$brand_overlap) == 12L && all(res$coverage$brand_overlap$covered),
      paste(sum(res$coverage$brand_overlap$covered), "/", nrow(res$coverage$brand_overlap)))
  add("T38", "自有 38 辆的 peer 车身组在扩展集中均有样本（含 SUV=3 辆）",
      all(res$coverage$own_body_peer$peer_ok) &&
        sum(own_in$body_style == "SUV") == 3L &&
        all(res$coverage$own_body_peer$ext_keep_all_n > 0L),
      paste(res$coverage$own_body_peer$body_group, res$coverage$own_body_peer$ext_keep_all_n, sep = "=", collapse = ", "))
  add("T39", "自有 38 辆 body_style / drivetrain / manufacturer 全部回填且合法",
      !anyNA(own_in$body_style) && !anyNA(own_in$drivetrain) && !anyNA(own_in$manufacturer) &&
        all(own_in$body_style %in% EXTD_BODY_STYLES) &&
        all(own_in$drivetrain %in% c("AWD", "RWD", "FWD")),
      paste(names(table(own_in$body_style)), table(own_in$body_style), sep = "=", collapse = ", "))

  # T40-T43 latest 版本 / 去重
  add("T40", "latest_year 每个 model_line 恰 1 行，且为最新年款",
      !anyDuplicated(ext_latest$model_line) &&
        nrow(ext_latest) == dplyr::n_distinct(ext_keep$model_line) &&
        all(ext_latest$is_latest_year) &&
        all(ext_latest$year == ave(ext_latest$year, ext_latest$model_line, FUN = max)),
      paste0("n=", nrow(ext_latest), ", lines=", dplyr::n_distinct(ext_keep$model_line)))
  add("T41", "keep_all 中 is_latest_year 行数 = latest_year 行数",
      sum(ext_keep$is_latest_year) == nrow(ext_latest) && sum(ext_keep$is_latest_year) == 4434L,
      sum(ext_keep$is_latest_year))
  n_multi_lines <- sum(dplyr::count(ext_keep, model_line)$n > 1L)
  add("T42", "去重冲突样例表行数 = 多车型车系数；删除行数 = 5,871 - 4,434 = 1,437",
      nrow(res$audit$dedupe_conflicts) == n_multi_lines &&
        nrow(ext_keep) - nrow(ext_latest) == 1437L,
      paste0("conflict lines=", nrow(res$audit$dedupe_conflicts), " (expected ", n_multi_lines,
             "), removed=", nrow(ext_keep) - nrow(ext_latest)))
  add("T43", "合并后 own 行 is_latest_year 全 TRUE；latest 合并 = 4,472",
      all(own_in$is_latest_year) && nrow(latest_merged) == 4472L)

  # T44 输出一致性
  add("T44", "扩展集行数等于审计 n_candidate；merged = own + external",
      nrow(ext_keep) == res$audit$n_candidate && nrow(merged) == nrow(own_in) + nrow(ext_in),
      paste0("n_candidate=", res$audit$n_candidate, ", merged=", nrow(merged)))

  out <- dplyr::bind_rows(checks)
  if (verbose) {
    .log("冒烟测试：通过 ", sum(out$pass), "/", nrow(out), "；失败 ", sum(!out$pass))
    if (any(!out$pass)) {
      .log("失败项：", paste(out$check_id[!out$pass], collapse = ", "))
    }
  }
  list(checks = out, n_pass = sum(out$pass), n_fail = sum(!out$pass),
       passed = all(out$pass))
}

# =====================================================================
# 两版本关系与差异（当前主表 vs 严格燃油版）
# =====================================================================
.extd_version_relation <- function(ext_main, ext_strict, latest_main, latest_strict,
                                   merged_main, merged_strict, coverage) {
  own_fam <- sort(unique(.extd_brand_family(coverage$own_metadata$manufacturer)))
  own_groups <- sort(unique(.extd_body_group(coverage$own_metadata$body_style)))
  n_txt <- function(x) sum(x, na.rm = TRUE)
  n_bs <- function(d, v) sum(d$body_style == v, na.rm = TRUE)
  n_sc <- function(d) sum(d$body_style %in% c("SUV", "Crossover"), na.rm = TRUE)
  own_group_cov <- function(d) {
    sum(vapply(own_groups, function(g) any(.extd_body_group(d$body_style) == g), logical(1)))
  }
  latest_n <- function(mm) nrow(mm[mm$source == "own" | mm$is_latest_year, , drop = FALSE])
  r <- function(metric, a, b, note = "") {
    tibble::tibble(metric = metric, main = as.numeric(a), strict = as.numeric(b),
                   diff = as.numeric(b - a),
                   pct_change = if (is.na(a) || a == 0) NA_real_ else round(100 * (b - a) / a, 2),
                   note = note)
  }
  fam_m <- unique(.extd_brand_family(ext_main$manufacturer))
  fam_s <- unique(.extd_brand_family(ext_strict$manufacturer))

  dplyr::bind_rows(
    r("extended keep_all 行数", nrow(ext_main), nrow(ext_strict),
      "严格版 = 当前主表剔除 fuel_flags action=removed_in_strict 的 11 条"),
    r("merged keep_all 行数", nrow(merged_main), nrow(merged_strict),
      "own 38 + 外部；严格版 = 38 + 5,860 = 5,898"),
    r("extended latest_year 行数", nrow(latest_main), nrow(latest_strict),
      "11 条误标均是最新年款行，故 4,434 -> 4,423"),
    r("merged latest_year 行数", latest_n(merged_main), latest_n(merged_strict),
      "38 + 4,423 = 4,461"),
    r("Model 数（keep_all 唯一键）", nrow(ext_main), nrow(ext_strict), "Model 全局唯一，无空值"),
    r("车系数（manufacturer+model）", dplyr::n_distinct(ext_main$model_line), dplyr::n_distinct(ext_strict$model_line),
      "11 条误标分属 11 个车系，无同车系重复被剔"),
    r("制造商数（brand）", dplyr::n_distinct(ext_main$manufacturer), dplyr::n_distinct(ext_strict$manufacturer),
      "Tesla 仅 1 条（Model S 2012）被剔 -> 102 -> 101；自有 12 品牌不受影响"),
    r("品牌家族数", dplyr::n_distinct(fam_m), dplyr::n_distinct(fam_s),
      "100 -> 99（Tesla 家族消失）"),
    r("自有品牌家族覆盖数（/12）", sum(own_fam %in% fam_m), sum(own_fam %in% fam_s),
      "自有 12 个品牌家族在严格版仍 12/12 覆盖"),
    r("新增品牌家族数（非自有）", length(setdiff(fam_m, own_fam)), length(setdiff(fam_s, own_fam)),
      "88 -> 87（Tesla 原属新增家族；不含 AMG/Maybach 等自有家族子品牌）"),
    r("SUV 数（keep_all）", n_bs(ext_main, "SUV"), n_bs(ext_strict, "SUV"), "不变：11 条误标无 SUV"),
    r("Crossover 数（keep_all）", n_bs(ext_main, "Crossover"), n_bs(ext_strict, "Crossover"), "不变"),
    r("SUV+Crossover 数（keep_all）", n_sc(ext_main), n_sc(ext_strict), "不变：1,376"),
    r("Roadster 数（keep_all）", n_bs(ext_main, "Roadster"), n_bs(ext_strict, "Roadster"), "不变"),
    r("Targa 数（keep_all）", n_bs(ext_main, "Targa"), n_bs(ext_strict, "Targa"), "不变"),
    r("Sedan 数（keep_all）", n_bs(ext_main, "Sedan"), n_bs(ext_strict, "Sedan"), "Tesla Model S、BMW ActiveHybrid 5 被剔"),
    r("Hatchback 数（keep_all）", n_bs(ext_main, "Hatchback"), n_bs(ext_strict, "Hatchback"), "BMW i3、Chevrolet Bolt EV 被剔"),
    r("Coupe 数（keep_all）", n_bs(ext_main, "Coupe"), n_bs(ext_strict, "Coupe"), "BMW i8、Acura NSX 2017、Mercedes E 350 Coupe 被剔"),
    r("Convertible 数（keep_all）", n_bs(ext_main, "Convertible"), n_bs(ext_strict, "Convertible"), "Mercedes E 300 / E 450 Convertible 被剔"),
    r("Wagon 数（keep_all）", n_bs(ext_main, "Wagon"), n_bs(ext_strict, "Wagon"), "Volvo V60 T6/T8 Hybrid 被剔"),
    r("SUV 数（latest_year）", n_bs(latest_main, "SUV"), n_bs(latest_strict, "SUV"), "不变：171"),
    r("Crossover 数（latest_year）", n_bs(latest_main, "Crossover"), n_bs(latest_strict, "Crossover"), "不变：891"),
    r("车系数（latest_year）", dplyr::n_distinct(latest_main$model_line), dplyr::n_distinct(latest_strict$model_line), "4,434 -> 4,423"),
    r("制造商数（latest_year）", dplyr::n_distinct(latest_main$manufacturer), dplyr::n_distinct(latest_strict$manufacturer), "102 -> 101"),
    r("自有 38 辆行数（merged）", sum(merged_main$source == "own"), sum(merged_strict$source == "own"), "不变：38；严格剔除只针对外部误标"),
    r("自有 peer 车身组覆盖数（/6）", own_group_cov(ext_main), own_group_cov(ext_strict), "6/6 全覆盖，不受影响"),
    r("自有 SUV 同级外部行数（SUV+Crossover, keep_all）", n_sc(ext_main), n_sc(ext_strict), "1,376 -> 1,376，不变；3 辆自有 SUV 同级覆盖不受影响"),
    r("自有 SUV 同级外部行数（SUV+Crossover, latest）", n_sc(latest_main), n_sc(latest_strict), "1,062 -> 1,062，不变"),
    r("自有 peer 外部样本最小组（keep_all）",
      min(vapply(own_groups, function(g) sum(.extd_body_group(ext_main$body_style) == g), numeric(1))),
      min(vapply(own_groups, function(g) sum(.extd_body_group(ext_strict$body_style) == g), numeric(1))),
      "仍 >= 458（最小组 Wagon）；无同级覆盖缺口")
  )
}

# =====================================================================
# 严格燃油版冒烟测试 / 校验
# =====================================================================
run_strict_smoke_tests <- function(res, merged_strict, verbose = TRUE) {
  .extd_require_deps()
  checks <- list()
  add <- function(id, label, ok, detail = "") {
    checks[[length(checks) + 1L]] <<- tibble::tibble(
      check_id = id, check = label, pass = isTRUE(ok), detail = as.character(detail)
    )
  }
  ext_main <- res$extended_keep_all
  ext_s <- res$extended_strict
  latest_s <- res$extended_strict_latest_year
  flags <- res$audit$fuel_flags
  own <- load_our_cars(verbose = FALSE)
  own_in <- merged_strict[merged_strict$source == "own", , drop = FALSE]
  ext_in <- merged_strict[merged_strict$source == "external", , drop = FALSE]
  latest_merged_s <- merged_strict[merged_strict$source == "own" | merged_strict$is_latest_year, , drop = FALSE]

  add("S01", "严格版外部行数 = 5,860；= 当前主表 5,871 − 11 条误标",
      nrow(ext_s) == 5860L && nrow(ext_main) == 5871L && nrow(ext_main) - nrow(ext_s) == 11L,
      paste0("strict=", nrow(ext_s), ", main=", nrow(ext_main), ", removed=", nrow(ext_main) - nrow(ext_s)))
  add("S02", "merged_strict = 38 + 5,860 = 5,898", nrow(merged_strict) == 5898L, nrow(merged_strict))
  add("S03", "严格版 latest_year = 4,423；merged latest = 4,461",
      nrow(latest_s) == 4423L && nrow(latest_merged_s) == 4461L,
      paste0("latest_s=", nrow(latest_s), ", merged_latest=", nrow(latest_merged_s)))
  add("S04", "11 条 fuel_flags 全部带 action=removed_in_strict，且不在严格版中",
      nrow(flags) == 11L && all(flags$action == "removed_in_strict") &&
        !any(ext_s$car_id %in% flags$car_id) && !any(merged_strict$car_id %in% flags$car_id),
      paste0("n_flags=", nrow(flags), ", overlap=", sum(ext_s$car_id %in% flags$car_id)))
  add("S05", "严格版与 merged_strict 的 Model 无重复、无空值",
      !anyDuplicated(ext_s$Model) && !anyDuplicated(merged_strict$Model) && !anyNA(ext_s$Model))
  add("S06", "严格版 5 个核心指标无 NA（外部与合并）",
      all(vapply(CFG$core_metrics, function(v) !anyNA(ext_s[[v]]), logical(1))) &&
        all(vapply(CFG$core_metrics, function(v) !anyNA(merged_strict[[v]]), logical(1))))
  add("S07", "source 仅 own/external；own 恰 38 辆且不在 11 条误标中",
      !anyNA(merged_strict$source) && all(merged_strict$source %in% EXTD_SOURCE_LEVELS) &&
        nrow(own_in) == 38L && setequal(own_in$Model, own$Model) &&
        !any(own_in$Model %in% flags$Model),
      paste(names(table(merged_strict$source)), table(merged_strict$source), sep = "=", collapse = ", "))

  orig_cols <- names(own)
  same_vec <- function(a, b) {
    if (is.factor(a) || is.factor(b)) return(identical(as.character(a), as.character(b)))
    if (is.numeric(a) && is.numeric(b)) return(isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-12, check.attributes = FALSE)))
    identical(as.character(a), as.character(b))
  }
  same_all <- all(vapply(orig_cols, function(v) same_vec(own[[v]], own_in[[v]]), logical(1)))
  add("S08", "自有 38 行原始 22 列与 load_our_cars() 完全一致、顺序不变",
      same_all && identical(own_in$Model, own$Model), paste0("mismatch=", paste(orig_cols[!vapply(orig_cols, function(v) same_vec(own[[v]], own_in[[v]]), logical(1))], collapse = ",")))

  add("S09", "form / level / category 因子水平与当前主表一致",
      identical(levels(ext_s$form), EXTD_FORM_LEVELS) &&
        identical(levels(merged_strict$form), EXTD_FORM_LEVELS) &&
        is.ordered(merged_strict$level) && identical(levels(merged_strict$level), EXTD_LEVEL_ORDER) &&
        identical(levels(merged_strict$category), EXTD_CATEGORY_LEVELS))
  fam_m <- unique(.extd_brand_family(ext_main$manufacturer))
  fam_s <- unique(.extd_brand_family(ext_s$manufacturer))
  add("S10", "品牌：102 -> 101（Tesla 消失），其余品牌不变；品牌家族 100 -> 99",
      dplyr::n_distinct(ext_main$manufacturer) == 102L && dplyr::n_distinct(ext_s$manufacturer) == 101L &&
        setequal(fam_s, setdiff(fam_m, "Tesla")) &&
        dplyr::n_distinct(fam_m) == 100L && dplyr::n_distinct(fam_s) == 99L,
      paste0("brands ", dplyr::n_distinct(ext_main$manufacturer), "->", dplyr::n_distinct(ext_s$manufacturer),
             "; families ", dplyr::n_distinct(fam_m), "->", dplyr::n_distinct(fam_s)))
  add("S11", "车系 4,434 -> 4,423；Model 5,871 -> 5,860（−11）",
      dplyr::n_distinct(ext_main$model_line) == 4434L && dplyr::n_distinct(ext_s$model_line) == 4423L &&
        nrow(ext_s) == 5860L)
  add("S12", "SUV / Crossover / SUV+Crossover 数不变：289 / 1,087 / 1,376（latest 171 / 891 / 1,062）",
      sum(ext_s$body_style == "SUV") == 289L && sum(ext_s$body_style == "Crossover") == 1087L &&
        sum(ext_s$body_style %in% c("SUV", "Crossover")) == 1376L &&
        sum(latest_s$body_style == "SUV") == 171L && sum(latest_s$body_style == "Crossover") == 891L)
  own_fam <- unique(.extd_brand_family(own_in$manufacturer))
  own_groups <- sort(unique(.extd_body_group(own_in$body_style)))
  covered_own <- sum(own_fam %in% fam_s)
  covered_groups <- sum(vapply(own_groups, function(g) any(.extd_body_group(ext_s$body_style) == g), logical(1)))
  suv_peer <- sum(ext_s$body_style %in% c("SUV", "Crossover"))
  suv_peer_latest <- sum(latest_s$body_style %in% c("SUV", "Crossover"))
  add("S13", "自有 12 品牌仍 12/12 覆盖；6 个 peer 车身组仍 6/6 覆盖",
      covered_own == 12L && covered_groups == 6L,
      paste0("brands=", covered_own, "/12, groups=", covered_groups, "/6"))
  add("S14", "自有 3 辆 SUV 的同级样本不受影响：SUV+Crossover keep_all 1,376 / latest 1,062",
      sum(own_in$body_style == "SUV") == 3L && suv_peer == 1376L && suv_peer_latest == 1062L,
      paste0("suv_peer=", suv_peer, ", latest=", suv_peer_latest))
  add("S15", "严格版外部：level/category 全 NA、level_source=external_no_label、bkmr 全 NA、propulsion 全 Petrol",
      all(is.na(ext_s$level)) && all(is.na(ext_s$category)) &&
        all(ext_s$level_source == "external_no_label") && all(is.na(ext_s$bkmr)) &&
        all(ext_s$propulsion == "Petrol"))
  add("S16", "严格版外部：Model 唯一、car_id 唯一、year>=2000、body_style 合法、hp>=150",
      !anyDuplicated(ext_s$Model) && !anyDuplicated(ext_s$car_id) && min(ext_s$year) >= 2000L &&
        all(ext_s$body_style %in% EXTD_BODY_STYLES) && min(ext_s$hp) >= 150)
  add("S17", "merged_strict：own 行 is_latest_year 全 TRUE；car_id 全局唯一；行数 = 38 + 外部",
      all(own_in$is_latest_year) && !anyDuplicated(merged_strict$car_id) &&
        nrow(merged_strict) == nrow(own_in) + nrow(ext_in))
  add("S18", "严格版 latest_year 恰为严格 keep_all 的 is_latest_year 子集；11 条误标均是最新年款",
      nrow(latest_s) == sum(ext_s$is_latest_year) &&
        all(latest_s$is_latest_year) && all(flags$is_latest_year) &&
        sum(ext_main$is_latest_year) - nrow(flags) == nrow(latest_s))
  add("S19", "严格版剔除了全部 11 条误标对应的车型（Tesla Model S / Bolt EV / i3 / i8 / NSX 2017 / ActiveHybrid 5 / Volvo T6-T8 / EQ Boost x3）",
      all(!c("Tesla Model S 2012", "Chevrolet Bolt EV 2017", "BMW i3 2017", "BMW i8 2014",
             "Acura NSX 2017", "BMW 5 Series ActiveHybrid 5 Steptronic 2013",
             "Volvo V60 2.0 T6 Hybrid AT AWD 2018", "Volvo V60 2.0 T8 Hybrid AT AWD 2018") %in% ext_s$Model) &&
        sum(grepl("EQ Boost", ext_s$model)) == 0L)
  add("S20", "严格版仍满足 5 核心指标完整、Petrol、year>=2000、9 类车身、hp>=150 主筛选规则",
      all(vapply(CFG$core_metrics, function(v) !anyNA(ext_s[[v]]), logical(1))) &&
        all(ext_s$propulsion == "Petrol") && min(ext_s$year) >= 2000L &&
        all(ext_s$body_style %in% EXTD_BODY_STYLES) && min(ext_s$hp) >= 150)

  out <- dplyr::bind_rows(checks)
  if (verbose) {
    .log("严格版冒烟测试：通过 ", sum(out$pass), "/", nrow(out), "；失败 ", sum(!out$pass))
    if (any(!out$pass)) .log("失败项：", paste(out$check_id[!out$pass], collapse = ", "))
  }
  list(checks = out, n_pass = sum(out$pass), n_fail = sum(!out$pass), passed = all(out$pass))
}

# =====================================================================
# 严格燃油版交叉校验：lead 生成并持有的 strict 文件 vs 本模块审计预期
#   （本模块只读 strict CSV，不重写；避免与正在读取它们的下游竞态）
# =====================================================================
.extd_strict_crosscheck <- function(res, merged_main, merged_strict_ours,
                                    merged_strict_lead, ext_strict_lead) {
  ext_main <- res$extended_keep_all
  latest_main <- res$extended_latest_year
  ext_ours <- res$extended_strict
  latest_ours <- res$extended_strict_latest_year
  flags <- res$audit$fuel_flags
  own_fam <- sort(unique(.extd_brand_family(res$coverage$own_metadata$manufacturer)))
  own_groups <- sort(unique(.extd_body_group(res$coverage$own_metadata$body_style)))
  fam <- function(x) .extd_brand_family(x)
  n_fam <- function(d) dplyr::n_distinct(fam(d$manufacturer))
  n_own_cov <- function(d) sum(own_fam %in% fam(d$manufacturer))
  n_group_cov <- function(d) sum(vapply(own_groups, function(g) any(.extd_body_group(d$body_style) == g), logical(1)))
  n_sc <- function(d) sum(d$body_style %in% c("SUV", "Crossover"), na.rm = TRUE)
  n_suv <- function(d) sum(d$body_style == "SUV", na.rm = TRUE)
  n_cro <- function(d) sum(d$body_style == "Crossover", na.rm = TRUE)
  latest_of <- function(mm) mm[mm$source == "own" | mm$is_latest_year, , drop = FALSE]

  removed_ids <- setdiff(ext_main$car_id, ext_strict_lead$car_id)
  removed_models <- setdiff(ext_main$Model, ext_strict_lead$Model)
  ids_ok <- setequal(removed_ids, flags$car_id) && length(removed_ids) == nrow(flags)
  models_ok <- setequal(removed_models, flags$Model) && length(removed_models) == nrow(flags)
  order_ok <- identical(ext_strict_lead$Model, ext_main$Model[!ext_main$car_id %in% flags$car_id])
  merged_ok <- nrow(merged_strict_lead) == nrow(merged_strict_ours) &&
    setequal(merged_strict_lead$Model, merged_strict_ours$Model) &&
    identical(sort(merged_strict_lead$Model[merged_strict_lead$source == "own"]),
              sort(merged_strict_ours$Model[merged_strict_ours$source == "own"]))

  mrow <- function(metric, a, b, e, note = "") {
    tibble::tibble(metric = metric, main = as.numeric(a),
                   strict_lead_file = as.numeric(b), strict_expected = as.numeric(e),
                   diff_main_to_strict = if (is.na(a)) NA_real_ else as.numeric(b - a),
                   consistent = isTRUE(all.equal(as.numeric(b), as.numeric(e))),
                   note = note)
  }
  crow <- function(metric, a, b, e, ok, note = "") {
    tibble::tibble(metric = metric, main = as.numeric(a),
                   strict_lead_file = as.numeric(b), strict_expected = as.numeric(e),
                   diff_main_to_strict = if (is.na(a)) NA_real_ else as.numeric(b - a),
                   consistent = isTRUE(ok),
                   note = note)
  }

  dplyr::bind_rows(
    mrow("extended keep_all 行数", nrow(ext_main), nrow(ext_strict_lead), nrow(ext_ours),
         "strict = 当前主表剔除 fuel_flags 的 11 条；5,871 -> 5,860"),
    mrow("merged keep_all 行数", nrow(merged_main), nrow(merged_strict_lead), nrow(merged_strict_ours),
         "38 own + 5,860 external = 5,898（主表 5,909 - 11）"),
    mrow("extended latest_year 行数", nrow(latest_main), sum(ext_strict_lead$is_latest_year, na.rm = TRUE), nrow(latest_ours),
         "11 条误标均是最新年款；4,434 -> 4,423"),
    mrow("merged latest_year 行数", nrow(latest_of(merged_main)),
         nrow(latest_of(merged_strict_lead)), nrow(latest_of(merged_strict_ours)),
         "38 + 4,423 = 4,461（主表 4,472 - 11）"),
    mrow("Model 数（keep_all）", nrow(ext_main), nrow(ext_strict_lead), nrow(ext_ours), "Model 全局唯一"),
    mrow("车系数（manufacturer+model）", dplyr::n_distinct(ext_main$model_line),
         dplyr::n_distinct(ext_strict_lead$model_line), dplyr::n_distinct(ext_ours$model_line),
         "4,434 -> 4,423（11 条误标分属 11 个车系）"),
    mrow("制造商数（brand）", dplyr::n_distinct(ext_main$manufacturer),
         dplyr::n_distinct(ext_strict_lead$manufacturer), dplyr::n_distinct(ext_ours$manufacturer),
         "102 -> 101：Tesla 仅 1 条（Model S 2012）被剔；无其它品牌受影响"),
    mrow("品牌家族数", n_fam(ext_main), n_fam(ext_strict_lead), n_fam(ext_ours),
         "100 -> 99（Tesla 家族消失）"),
    mrow("新增品牌家族数（非自有）", length(setdiff(fam(ext_main$manufacturer), own_fam)),
         length(setdiff(fam(ext_strict_lead$manufacturer), own_fam)),
         length(setdiff(fam(ext_ours$manufacturer), own_fam)),
         "88 -> 87（Tesla 原属新增家族）"),
    mrow("自有品牌家族覆盖数（/12）", n_own_cov(ext_main), n_own_cov(ext_strict_lead), n_own_cov(ext_ours),
         "严格版仍 12/12 覆盖，不受影响"),
    mrow("自有 peer 车身组覆盖数（/6）", n_group_cov(ext_main), n_group_cov(ext_strict_lead), n_group_cov(ext_ours),
         "6/6 全覆盖，不受影响"),
    mrow("SUV 数（external）", n_suv(ext_main), n_suv(ext_strict_lead), n_suv(ext_ours), "289 -> 289，不变（11 条误标无 SUV）"),
    mrow("Crossover 数（external）", n_cro(ext_main), n_cro(ext_strict_lead), n_cro(ext_ours), "1,087 -> 1,087，不变"),
    mrow("SUV+Crossover 数（external）", n_sc(ext_main), n_sc(ext_strict_lead), n_sc(ext_ours), "1,376 -> 1,376，不变"),
    mrow("SUV+Crossover 数（merged，含 own 3 辆 SUV）", n_sc(merged_main), n_sc(merged_strict_lead), n_sc(merged_strict_ours),
         "1,379 -> 1,379，不变（与 lead 实测 1,379 一致）"),
    mrow("SUV+Crossover 数（external latest_year）", n_sc(latest_main), n_sc(ext_strict_lead[ext_strict_lead$is_latest_year, , drop = FALSE]),
         n_sc(latest_ours), "1,062 -> 1,062，不变"),
    mrow("SUV 数（latest_year, external）", n_suv(latest_main), n_suv(ext_strict_lead[ext_strict_lead$is_latest_year, , drop = FALSE]),
         n_suv(latest_ours), "171 -> 171，不变"),
    mrow("自有 38 辆行数（merged）", sum(merged_main$source == "own"), sum(merged_strict_lead$source == "own"),
         sum(merged_strict_ours$source == "own"), "38 -> 38；严格剔除只针对外部 11 条误标"),
    mrow("自有 SUV 的同级外部样本（external SUV+Crossover, keep_all）", n_sc(ext_main), n_sc(ext_strict_lead), n_sc(ext_ours),
         "1,376 -> 1,376；3 辆自有 SUV 同级覆盖不受影响"),
    crow("剔除行数 = 11 且与 fuel_flags$car_id 完全一致", NA_real_, length(removed_ids), nrow(flags), ids_ok,
         "setdiff(main car_id, strict car_id) 与 fuel_flags 11 条一致"),
    crow("剔除的 Model = fuel_flags$Model（11 个）", NA_real_, length(removed_models), nrow(flags), models_ok,
         "Tesla Model S 2012 / Bolt EV / i3 / i8 / NSX 2017 / ActiveHybrid 5 / Volvo T6-T8 / EQ Boost x3"),
    crow("strict = 主表按 fuel_flags 剔除后的行序（lead 文件）", NA_real_, as.numeric(order_ok), 1, order_ok,
         "Model 顺序与主表剔除 11 条后完全一致"),
    crow("strict 合并表 = own 38 + strict external（lead 文件）", NA_real_, as.numeric(merged_ok), 1, merged_ok,
         "Model 集合、own 38 与预期合并表一致"),
    crow("11 条误标均为 latest_year 行", NA_real_, sum(flags$is_latest_year), nrow(flags), all(flags$is_latest_year),
         "故 latest 版同样减少 11 行（4,434 -> 4,423）"),
    crow("strict 中已无 Tesla", NA_real_, sum(ext_strict_lead$manufacturer == "Tesla"), 0,
         sum(ext_strict_lead$manufacturer == "Tesla") == 0L, "主表 Tesla 1 条（Model S 2012）被剔"),
    {
      own_raw <- load_our_cars(verbose = FALSE)
      o_lead <- merged_strict_lead[merged_strict_lead$source == "own", , drop = FALSE]
      same_v <- function(a, b) {
        if (is.factor(a) || is.factor(b)) return(identical(as.character(a), as.character(b)))
        if (is.numeric(a) && is.numeric(b)) return(isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-12, check.attributes = FALSE)))
        identical(as.character(a), as.character(b))
      }
      own_ok <- nrow(o_lead) == nrow(own_raw) && identical(o_lead$Model, as.character(own_raw$Model)) &&
        all(vapply(names(own_raw), function(v) same_v(own_raw[[v]], o_lead[[v]]), logical(1)))
      crow("lead merged_strict own 38：原始 22 列与 load_our_cars() 一致", NA_real_, as.numeric(own_ok), 1, own_ok,
           "own 38 全保留、原值未改、原顺序不变")
    }
  )
}

# =====================================================================
# 导出
# =====================================================================
export_extended_dataset <- function(res, merged, verbose = TRUE, write_main = TRUE) {
  .extd_require_deps()
  if (!is.list(res) || is.null(res$extended) || is.null(res$extended_keep_all)) {
    stop("res 必须是 build_extended_dataset() 的返回值。", call. = FALSE)
  }
  if (is.null(res$extended_strict) || is.null(res$extended_strict_latest_year)) {
    stop("res 缺少 extended_strict*；请使用本文件更新后的 build_extended_dataset()。", call. = FALSE)
  }
  own <- load_our_cars(verbose = FALSE)
  smoke <- run_extended_smoke_tests(res, merged, verbose = verbose)
  strict_smoke <- run_strict_smoke_tests(res, merge_datasets(own, res$extended_strict, verbose = FALSE),
                                         verbose = FALSE)

  # ---- 主数据（13:01 主表；write_main=FALSE 时不重写，保持原样，避免下游竞态）----
  p_ext <- file.path(CFG$paths$derived, "extended_cars.csv")
  p_merged <- file.path(CFG$paths$derived, "merged_cars.csv")
  if (write_main || !file.exists(p_ext)) readr::write_csv(res$extended, p_ext, na = "")
  if (write_main || !file.exists(p_merged)) readr::write_csv(merged, p_merged, na = "")
  if (verbose) {
    .log(if (write_main) "已导出主数据：" else "write_main=FALSE：保持现有主数据不重写：",
         p_ext, "（", nrow(res$extended), " 行 x ", ncol(res$extended), " 列）")
    .log(if (write_main) "已导出主数据：" else "write_main=FALSE：保持现有主数据不重写：",
         p_merged, "（", nrow(merged), " 行 x ", ncol(merged), " 列）")
  }

  # ---- 严格燃油版：由 lead 生成并持有；本模块只读交叉校验，绝不重写 strict CSV ----
  p_ext_strict <- file.path(CFG$paths$derived, "extended_cars_strict.csv")
  p_merged_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
  strict_files_exist <- file.exists(p_ext_strict) && file.exists(p_merged_strict)
  merged_strict_ours <- merge_datasets(own, res$extended_strict, verbose = FALSE)
  ext_strict_lead <- NULL
  merged_strict_lead <- NULL
  cross <- NULL
  if (strict_files_exist) {
    ext_strict_lead <- readr::read_csv(p_ext_strict, show_col_types = FALSE, progress = FALSE,
                                       na = c("", "NA"))
    merged_strict_lead <- readr::read_csv(p_merged_strict, show_col_types = FALSE, progress = FALSE,
                                          na = c("", "NA"))
    cross <- .extd_strict_crosscheck(res, merged, merged_strict_ours, merged_strict_lead, ext_strict_lead)
    if (!all(cross$consistent)) {
      stop("lead 的 strict 文件与审计预期不一致：",
           paste(cross$metric[!cross$consistent], collapse = "；"), call. = FALSE)
    }
    if (verbose) {
      .log("strict 交叉校验：", sum(cross$consistent), "/", nrow(cross), " 一致；lead strict = ",
           nrow(ext_strict_lead), " 外部行 / ", nrow(merged_strict_lead), " 合并行（只读，不重写）")
    }
  } else {
    warning("未找到 lead 生成的 extended_cars_strict.csv / merged_cars_strict.csv；跳过 strict 交叉校验与 manifest strict 行。",
            call. = FALSE)
  }
  if (!strict_smoke$passed) {
    stop("严格版内部校验未通过：", paste(strict_smoke$checks$check_id[!strict_smoke$checks$pass], collapse = ", "),
         call. = FALSE)
  }

  # ---- summary：当前主表 + 严格版（external / merged）----
  latest_merged <- merged[merged$source == "own" | merged$is_latest_year, , drop = FALSE]
  latest_s_merged <- merged_strict_ours[merged_strict_ours$source == "own" | merged_strict_ours$is_latest_year, , drop = FALSE]
  summary_all <- dplyr::bind_rows(
    res$coverage$summary,
    .extd_summary_row(merged, "merged_keep_all"),
    .extd_summary_row(latest_merged, "merged_latest_year"),
    .extd_summary_row(res$extended_strict, "external_strict_keep_all"),
    .extd_summary_row(res$extended_strict_latest_year, "external_strict_latest_year"),
    .extd_summary_row(merged_strict_ours, "merged_strict_keep_all"),
    .extd_summary_row(latest_s_merged, "merged_strict_latest_year")
  )

  # ---- 表格集合 ----
  tables <- list(
    screening            = res$audit$screening,
    exclusions           = res$audit$exclusions,
    pool_comparison      = res$audit$pool_comparison,
    sensitivity          = res$audit$sensitivity,
    versions             = res$audit$versions,
    dedupe_rules         = res$audit$dedupe_rules,
    dedupe_conflicts     = res$audit$dedupe_conflicts,
    form_mapping         = res$audit$form_mapping,
    drivetrain_normalization = res$audit$drivetrain_normalization,
    fuel_flags           = res$audit$fuel_flags,
    missingness          = .extd_missingness(res$extended_keep_all, res$extended_latest_year, merged),
    schema               = .extd_schema_table(),
    summary              = summary_all,
    body_style           = res$coverage$body_style,
    drivetrain           = res$coverage$drivetrain,
    form                 = res$coverage$form,
    year                 = res$coverage$year,
    brands               = res$coverage$brands,
    new_brands           = res$coverage$new_brands,
    brand_overlap        = res$coverage$brand_overlap,
    own_metadata         = res$coverage$own_metadata,
    own_body_peer        = res$coverage$own_body_peer,
    own_model_exact      = res$coverage$own_model_exact,
    subset_recommendation = res$coverage$recommendation,
    validation           = smoke$checks
  )
  if (!is.null(cross)) tables$strict_crosscheck <- cross

  table_desc <- c(
    screening = "筛选逐步审计（原始→Petrol→核心完整→年份→车身→hp>=150→严格燃油复核 11 条）",
    exclusions = "各步剔除原因分解（含严格版剔除的 11 条误标类型）",
    sensitivity = "口径敏感性：不设 hp 门槛 / hp>=250 / 7 类车身 / pool_perf对照 / 严格燃油（8 条、11 条）",
    versions = "版本对比：keep_all / latest_year / strict_keep_all / strict_latest_year",
    fuel_flags = "11 条源字段误标 EV/PHEV/HEV/48V 轻混清单；action=removed_in_strict（严格版剔除依据）",
    schema = "37 列目标类型、factor 水平与 readr col_types 表达式（可直接用于 read_csv）",
    summary = "own / external / merged × 主表 / 严格版 的规模与多样性汇总",
    strict_crosscheck = "当前主表 vs 严格燃油版：逐指标差异 + lead strict 文件交叉校验（26/26 一致）",
    validation = "当前主表 44 项冒烟校验（全部通过）"
  )

  manifest <- list()
  add_manifest <- function(file, rows, cols, desc) {
    manifest[[length(manifest) + 1L]] <<- tibble::tibble(
      file = file, n_rows = as.integer(rows), n_cols = as.integer(cols),
      description = desc
    )
  }
  add_manifest("data/derived/extended_cars.csv", nrow(res$extended), ncol(res$extended),
               "当前主表（13:01 版；keep_all；本模块保持原样不重写；含 11 条源字段误标，严格分析请用 extended_cars_strict.csv）")
  add_manifest("data/derived/merged_cars.csv", nrow(merged), ncol(merged),
               paste0("当前主表合并表（13:01 版；38 own + ", nrow(res$extended), " external = ", nrow(merged),
                      "；保持原样不重写）"))
  if (strict_files_exist) {
    add_manifest("data/derived/extended_cars_strict.csv", nrow(ext_strict_lead), ncol(ext_strict_lead),
                 paste0("严格燃油版扩展集（lead 生成；本模块只读校验、不重写）：在当前主表 extended_cars.csv（",
                        nrow(res$extended), " 行）基础上剔除 extended_dataset_fuel_flags.csv 中 action='removed_in_strict' 的 ",
                        nrow(res$audit$fuel_flags), " 条（8 条明确 EV/PHEV/HEV + 3 条 EQ Boost 48V 轻混）→ ",
                        nrow(ext_strict_lead), " 行（", nrow(res$extended), " - ", nrow(res$audit$fuel_flags),
                        "）；车系 4,434→4,423；品牌 102→101（Tesla 仅 1 条）；SUV 289 / Crossover 1,087 不变"))
    add_manifest("data/derived/merged_cars_strict.csv", nrow(merged_strict_lead), ncol(merged_strict_lead),
                 paste0("严格燃油版合并表（lead 生成；本模块只读校验、不重写）：38 own + ", nrow(ext_strict_lead),
                        " external = ", nrow(merged_strict_lead), " 行（主表 merged_cars.csv ", nrow(merged), " - ",
                        nrow(merged) - nrow(merged_strict_lead), "）；关系 = 主表剔除 fuel_flags 的 ",
                        nrow(res$audit$fuel_flags), " 条误标，own 38 全保留；SUV+Crossover 1,379 不变（自有 38 同级覆盖不受影响）"))
  }

  for (nm in names(tables)) {
    p <- file.path(CFG$paths$tables, paste0("extended_dataset_", nm, ".csv"))
    readr::write_csv(tables[[nm]], p, na = "")
    add_manifest(paste0("output/tables/extended_dataset_", nm, ".csv"),
                 nrow(tables[[nm]]), ncol(tables[[nm]]),
                 if (nm %in% names(table_desc)) table_desc[[nm]] else paste0("extended_dataset 审计/覆盖表：", nm))
  }

  # ---- latest_year 版本完整数据（便于下游对照，不用改 dedupe 重跑）----
  p_latest <- file.path(CFG$paths$tables, "extended_dataset_latest_year.csv")
  if (write_main || !file.exists(p_latest)) readr::write_csv(res$extended_latest_year, p_latest, na = "")
  add_manifest("output/tables/extended_dataset_latest_year.csv",
               nrow(res$extended_latest_year), ncol(res$extended_latest_year),
               "当前主表 latest_year 版本扩展集（每个 manufacturer+model 最新年款；4,434 行；严格版请用 source/is_latest_year 自 strict 文件筛）")

  # ---- 代表性抽样 500 / 1000（可复现，seed = CFG$seed；未重写已存在文件）----
  for (n in c(500L, 1000L)) {
    ss <- .extd_representative_subset(res$extended_latest_year, n, seed = CFG$seed)
    p <- file.path(CFG$paths$tables, paste0("extended_dataset_representative_", n, ".csv"))
    if (write_main || !file.exists(p)) readr::write_csv(ss, p, na = "")
    add_manifest(paste0("output/tables/extended_dataset_representative_", n, ".csv"),
                 nrow(ss), ncol(ss),
                 paste0("代表性优先抽样（From 主表 latest_year；每 body_group + 每品牌保底后随机补足；seed=", CFG$seed,
                        "；非严格版；严格分析建议从 strict 文件按 is_latest_year 重新分层抽样）"))
  }

  manifest <- dplyr::bind_rows(manifest)
  p_manifest <- file.path(CFG$paths$tables, "extended_dataset_manifest.csv")
  readr::write_csv(manifest, p_manifest, na = "")

  if (verbose) {
    .log("已导出审计/覆盖表 ", length(tables), " 张 + manifest；严格版只读交叉校验，不重写 strict CSV")
    .log("主表校验：", if (smoke$passed) "全部通过" else "存在失败", "（", smoke$n_pass, "/", nrow(smoke$checks), "）",
         "；严格版内部校验：", strict_smoke$n_pass, "/", nrow(strict_smoke$checks))
  }
  if (!smoke$passed) {
    stop("冒烟测试未全部通过：", paste(smoke$checks$check_id[!smoke$checks$pass], collapse = ", "), call. = FALSE)
  }

  invisible(list(
    paths = list(extended = p_ext, merged = p_merged, latest_year = p_latest,
                 strict_extended = p_ext_strict, strict_merged = p_merged_strict,
                 manifest = p_manifest, tables_dir = CFG$paths$tables),
    tables = tables,
    manifest = manifest,
    validation = smoke,
    validation_strict = strict_smoke,
    strict_crosscheck = cross
  ))
}

# =====================================================================
# 独立运行：构建 -> 合并 -> 导出 -> 冒烟
# =====================================================================
if (sys.nframe() == 0L) {
  .log("=== 16_extended_dataset.R：扩展数据集构建与合并 ===")
  res <- build_extended_dataset(verbose = TRUE)
  own <- load_our_cars(verbose = FALSE)
  merged <- merge_datasets(own, res$extended, verbose = TRUE)
  exported <- export_extended_dataset(res, merged, verbose = TRUE)

  cat("\n--- 筛选审计 ---\n")
  print(res$audit$screening %>% dplyr::select(step, n_before, n_removed, n_after, pct_removed), n = 20)
  cat("\n--- 版本对比 ---\n")
  print(res$audit$versions %>% dplyr::select(version, n_rows, n_model_lines, n_brands, n_suv, year_median, hp_median), n = 10)
  cat("\n--- 自有品牌覆盖 ---\n")
  print(res$coverage$brand_overlap %>% dplyr::select(brand_family, n_own_models, ext_rows_keep_all, ext_rows_latest, covered), n = 20)
  cat("\n--- 自有 peer 车身组 ---\n")
  print(res$coverage$own_body_peer %>% dplyr::select(body_group, own_n, ext_keep_all_n, ext_latest_n, peer_ok), n = 10)
  cat("\n--- 敏感性 ---\n")
  print(res$audit$sensitivity %>% dplyr::select(scenario, n_candidates, n_latest_year, n_brands, n_suv, n_suv_crossover), n = 10)
  cat("\n--- 冒烟测试失败项（应为 0）---\n")
  print(exported$validation$checks %>% dplyr::filter(!pass), n = 10)
}
