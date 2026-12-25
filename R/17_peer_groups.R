.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# =====================================================================
# 17_peer_groups.R — 同级分组（peer groups）与标杆车选择
# ---------------------------------------------------------------------
# 用户已确认口径：
#   1) 同级定义 = 数据驱动四维交叉：
#        body_style（车身类型）× drive（驱动形式）× 功率带 × 重量带
#      功率带/重量带 = 合并分析样本上的等频三分位切点（quantile terciles），
#      不是手写绝对阈值；样本量变化时切点自动重算。
#   2) 标杆车 = 组内 5 个核心指标（hp/torque/maxsp/spup/weight）方向统一
#      z-score 空间中，到组类中心（组均值）欧氏距离最近的车。
#   3) 额外产出「小众但有代表性」候选清单（每组 3–5 辆），仅作可选替代，
#      不设为默认标杆。
#   4) 相对标杆综合指数（rel_index）与主评分系统的「外部百分位综合分」
#      是两套完全不同的口径：前者是组内相对标杆的比值合成，后者是外部
#      性能车池百分位加权；二者不混合、不互相替代。
#
# 分组算法（确定性，无随机性）：
#   Step 1  6 类车身 × 3 类驱动 × 3 功率带 × 3 重量带 → 种子单元。
#   Step 2  在每个 body×drive 层内（层样本量 N >= min_n），反复把当前最小
#           且 n < min_n 的种子单元并入同层「最相似」单元：
#           score = 0.25·|Δ功率带| + 0.25·|Δ重量带| + 0.35·|Δ类中心|，
#           其中 |Δ类中心| 为 5 维方向统一 z 空间的欧氏距离。
#   Step 3  对整层 N < min_n 的薄层，把整层并入「同车身或同驱动」的
#           最相似最终组（按 车身/驱动 不一致惩罚 + 带距 + 类中心距离）。
#   Step 4  合并后所有组 n >= min_n（默认 15）；自有 38 辆全部有组。
#   注：Step 2 的合并只发生在同车身×同驱动之内，因此最终组大多是
#       「同车身 ⊕ 同驱动」的干净组，仅少数薄层会跨车身/驱动。
#
# 依赖：dplyr / tibble / readr / ggplot2 / patchwork / cluster（仅显式 :: 调用）。
#       不 attach 任何会掩盖 dplyr::count 或 ggplot2::margin 的包。
# 数据：默认优先读取 data/derived/merged_cars_strict.csv（最终口径，5898 行）；
#       若不存在则回退 merged_cars.csv（5909 行，非 strict 对照）或临时构造表。
# 导出（均 output/tables/peer_group_*.csv，见 export_peer_groups）：
#   assignments / cuts / cut_candidates / merge_log / summary / diagnostics /
#   overall_diagnostics / variance_decomposition / brand_coverage /
#   year_coverage / benchmarks / benchmark_metrics(long) / niche_candidates /
#   niche_rule / relative / relative_summary / own_positions /
#   index_definition / index_components / overview / smoke_checks
# 图（最多 3 张）：peer_group_sizes_dispersion.png /
#   peer_group_own_positions.png / peer_group_benchmarks.png
# =====================================================================

# ---------------------------------------------------------------------
# 0. 定位项目根，按需加载项目依赖（支持 source 与 Rscript 直接运行）
# ---------------------------------------------------------------------
.pg_locate_root <- function() {
  env <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (nzchar(env) && dir.exists(env)) return(normalizePath(env, winslash = "/"))
  ofile <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && is.character(f) && nzchar(f[1])) {
      ofile <- normalizePath(f[1], winslash = "/", mustWork = FALSE)
      break
    }
  }
  if (!is.null(ofile)) {
    cand <- dirname(dirname(ofile))
    if (file.exists(file.path(cand, "R", "00_config.R"))) return(cand)
  }
  p <- normalizePath(getwd(), winslash = "/")
  for (i in 1:8) {
    if (file.exists(file.path(p, "R", "00_config.R"))) return(p)
    parent <- dirname(p)
    if (identical(parent, p)) break
    p <- parent
  }
  stop("无法定位项目根目录：请设置 ZEE_PROJECT_ROOT，或在项目内运行。", call. = FALSE)
}

if (!exists("CFG", inherits = TRUE)) {
  source(file.path(.pg_locate_root(), "R", "00_config.R"), encoding = "UTF-8")
}
if (!exists("load_our_cars", inherits = TRUE) &&
    file.exists(file.path(CFG$root, "R", "01_data.R"))) {
  source(file.path(CFG$root, "R", "01_data.R"), encoding = "UTF-8")
}
if (!exists("build_benchmark_pool", inherits = TRUE) &&
    file.exists(file.path(CFG$root, "R", "02_external.R"))) {
  source(file.path(CFG$root, "R", "02_external.R"), encoding = "UTF-8")
}

# ---------------------------------------------------------------------
# 1. 常量（全部可审计）
# ---------------------------------------------------------------------
.PG_BANDS_K      <- 3L              # 功率带 / 重量带数量：等频三分位
.PG_MIN_N_DEFAULT <- 15L            # 每组最小样本量（默认）
.PG_NICHE_TARGET <- 4L              # 每组小众候选目标数（3–5 之间）
.PG_NICHE_MIN    <- 3L
.PG_NICHE_MAX    <- 5L
.PG_VERBOSE      <- TRUE

# 合并相似度权重：body/drive 为离散惩罚；带距为相邻程度；centroid 为 5 维 z 距离
.PG_MERGE_W <- list(body = 1.00, drive = 0.60, hp_band = 0.25,
                    wt_band = 0.25, centroid = 0.35)

# 车身归并（9 类 -> 6 类）：Crossover 并入 SUV；Roadster/Targa 并入 Convertible。
# 理由：四维交叉需要每个 body×drive 层有足够样本；Crossover 与 SUV 同属
# 高车身乘用车，Roadster/Targa 与 Convertible 同属敞篷车；归并后语义仍清晰。
.PG_BODY_ORDER <- c("Sedan", "SUV", "Coupe", "Convertible", "Hatchback", "Wagon", "Other")
.PG_BODY_CN <- c(Sedan = "轿车", SUV = "SUV/跨界", Coupe = "跑车",
                 Convertible = "敞篷车", Hatchback = "掀背车", Wagon = "旅行车",
                 Other = "其他")
.PG_DRIVE_ORDER <- c("AWD", "RWD", "FWD", "Unknown")
.PG_DRIVE_CN <- c(AWD = "四驱", RWD = "后驱", FWD = "前驱", Unknown = "驱动未知")
.PG_HP_LABELS <- c("低功率", "中功率", "高功率")
.PG_WT_LABELS <- c("轻", "中", "重")

.PG_MSG <- function(...) .log(...)

# ---------------------------------------------------------------------
# 2. 小工具
# ---------------------------------------------------------------------
.pg_metric_direction <- function(metric) {
  d <- CFG$metrics$direction[match(metric, CFG$metrics$var)]
  if (length(d) != 1L || is.na(d)) stop("未注册的指标：", metric, call. = FALSE)
  d
}

.pg_min0 <- function(x) { x <- x[!is.na(x)]; if (length(x)) min(x) else NA_real_ }
.pg_max0 <- function(x) { x <- x[!is.na(x)]; if (length(x)) max(x) else NA_real_ }
.pg_med0 <- function(x) { x <- x[!is.na(x)]; if (length(x)) stats::median(x) else NA_real_ }

.pg_own_models <- function() {
  out <- tryCatch({
    if (exists("load_our_cars", mode = "function")) {
      load_our_cars(verbose = FALSE)$Model
    } else {
      p <- file.path(CFG$paths$derived, "our_cars.csv")
      if (file.exists(p)) readr::read_csv(p, show_col_types = FALSE, progress = FALSE)$Model
      else character(0)
    }
  }, error = function(e) character(0))
  as.character(out)
}

.pg_brand_from_model <- function(Model) {
  alias <- c(Benz = "Mercedes-Benz", A45 = "Mercedes-Benz", C63 = "Mercedes-Benz",
             AMG = "Mercedes-Benz", Huraran = "Lamborghini",
             Lamborgini = "Lamborghini", Mclaren = "McLaren",
             KTM = "Ktm", MINI = "Mini", Civic = "Honda",
             `911` = "Porsche", `718` = "Porsche")
  vapply(as.character(Model), function(s) {
    s <- stringr::str_squish(s)
    tok <- strsplit(s, "[[:space:]]+")[[1]][1]
    if (!is.na(tok) && tok %in% names(alias)) return(unname(alias[tok]))
    tok
  }, character(1), USE.NAMES = FALSE)
}

# 车系（用于判断「车系是否在组内占主导」）：取车型名的第一个有效词
.pg_model_family <- function(txt, brand) {
  drop_common <- c("amg", "benz", "mercedes", "mercedes-benz", "mercedes-amg",
                   "mclaren", "ktm", "mini", "audi", "bmw", "ferrari",
                   "lamborghini", "lamborgini", "honda", "lotus", "jaguar",
                   "porsche", "alfa", "alfa-romeo", "land", "rover",
                   "aston", "martin", "rolls-royce")
  vapply(seq_along(txt), function(i) {
    s <- stringr::str_squish(as.character(txt[i]))
    if (is.na(s) || !nzchar(s)) return(NA_character_)
    toks <- strsplit(s, "[[:space:]]+")[[1]]
    toks <- toks[nzchar(toks)]
    b <- tolower(as.character(brand[i]))
    btok <- strsplit(b, "[[:space:]-]+")[[1]]
    drop <- unique(c(btok, drop_common))
    while (length(toks) && tolower(toks[1]) %in% drop) toks <- toks[-1]
    if (!length(toks)) return(NA_character_)
    toks[1]
  }, character(1), USE.NAMES = FALSE)
}

.pg_norm_body <- function(x) {
  b <- stringr::str_squish(as.character(x))
  key <- tolower(b)
  map <- c(coupe = "Coupe", convertible = "Convertible", cabriolet = "Convertible",
           cabrio = "Convertible", roadster = "Convertible", targa = "Convertible",
           hatchback = "Hatchback", sedan = "Sedan", saloon = "Sedan",
           wagon = "Wagon", estate = "Wagon", suv = "SUV", crossover = "SUV",
           mpv = "Other", van = "Other", truck = "Other", pickup = "Other")
  out <- unname(map[key])
  out[is.na(out)] <- "Other"
  out
}

# 驱动归一：4WD 与 AWD 同属四驱；fr/mr 属后驱；ff 属前驱；NA 用 form 兜底
.pg_norm_drive <- function(drivetrain, form = NULL) {
  n <- if (!is.null(drivetrain)) length(drivetrain) else length(form)
  d <- toupper(stringr::str_squish(as.character(drivetrain)))
  out <- rep("Unknown", n)
  out[d %in% c("AWD", "4WD", "4X4", "ALL", "4MOTION")] <- "AWD"
  out[d %in% c("RWD", "FR", "MR", "RR")] <- "RWD"
  out[d %in% c("FWD", "FF")] <- "FWD"
  if (!is.null(form)) {
    f <- tolower(stringr::str_squish(as.character(form)))
    miss <- out == "Unknown"
    out[miss & f == "all"] <- "AWD"
    out[miss & f %in% c("fr", "mr")] <- "RWD"
    out[miss & f == "ff"] <- "FWD"
  }
  out
}

# 组内经验百分位（0–100，平均秩中点；NA 保留）
.pg_pct_rank <- function(x, higher_is_better = TRUE) {
  if (!higher_is_better) x <- -x
  n <- sum(!is.na(x))
  out <- rep(NA_real_, length(x))
  if (n == 0L) return(out)
  r <- rank(x, ties.method = "average", na.last = "keep")
  out[!is.na(x)] <- 100 * (r[!is.na(x)] - 0.5) / n
  out
}

# 频数构成字符串，如 "高功率 100.0%; 中功率 8.3%"
.pg_comp_str <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return("")
  t <- sort(table(x), decreasing = TRUE)
  paste(sprintf("%s %.1f%%", names(t), 100 * as.numeric(t) / sum(t)), collapse = "; ")
}

.pg_top_brands <- function(x, k = 3L) {
  x <- x[!is.na(x)]
  if (!length(x)) return("")
  t <- sort(table(x), decreasing = TRUE)
  n <- min(k, length(t))
  paste(sprintf("%s(%d)", names(t)[seq_len(n)], as.integer(t)[seq_len(n)]), collapse = ", ")
}

.pg_range_label <- function(idx, labels) {
  u <- sort(unique(idx))
  if (length(u) == 1L) labels[u] else paste0(labels[min(u)], "-", labels[max(u)])
}

.pg_make_group_label <- function(body_v, drive_v, hp_v, wt_v) {
  body_part <- paste(.PG_BODY_ORDER[.PG_BODY_ORDER %in% unique(body_v)], collapse = "+")
  if (!nzchar(body_part)) body_part <- paste(sort(unique(body_v)), collapse = "+")
  drive_part <- paste(unname(.PG_DRIVE_CN[.PG_DRIVE_ORDER[.PG_DRIVE_ORDER %in% unique(drive_v)]]),
                      collapse = "+")
  hp_part <- .pg_range_label(hp_v, .PG_HP_LABELS)
  wt_part <- paste0("重量", .pg_range_label(wt_v, .PG_WT_LABELS))
  paste0(body_part, " · ", drive_part, " · ", hp_part, " · ", wt_part)
}

# ---------------------------------------------------------------------
# 3. 数据准备：校验、归并维度、派生品牌/车系、筛除核心指标不完整行
# ---------------------------------------------------------------------
.pg_prepare <- function(merged, verbose = TRUE) {
  if (!is.data.frame(merged)) stop("merged 必须是 data.frame / tibble。", call. = FALSE)
  need <- c("Model", "hp", "torque", "maxsp", "spup", "weight", "body_style", "drivetrain")
  miss <- setdiff(need, names(merged))
  if (length(miss)) {
    stop("merged 缺少必要列：", paste(miss, collapse = ", "), call. = FALSE)
  }
  d <- tibble::as_tibble(merged)
  n_in <- nrow(d)
  d$.pg_row_id <- seq_len(n_in)
  d$Model <- stringr::str_squish(as.character(d$Model))
  if (anyNA(d$Model) || any(!nzchar(d$Model))) {
    stop("merged$Model 存在 NA / 空字符串。", call. = FALSE)
  }
  if (anyDuplicated(d$Model)) {
    stop("merged$Model 不唯一（重复：",
         paste(utils::head(unique(d$Model[duplicated(d$Model)]), 5), collapse = ", "),
         "）。请先保证 Model 全局唯一。", call. = FALSE)
  }
  for (m in CFG$core_metrics) d[[m]] <- suppressWarnings(as.numeric(d[[m]]))

  # ---- 来源 / 自有标记 ----
  own_models <- .pg_own_models()
  if (!"source" %in% names(d)) d$source <- NA_character_
  src <- tolower(stringr::str_squish(as.character(d$source)))
  d$is_own <- (!is.na(src) & src == "own") | (d$Model %in% own_models)
  d$source[is.na(d$source) | !nzchar(d$source)] <- ifelse(d$is_own[is.na(d$source) | !nzchar(d$source)],
                                                          "own", "external")
  d$source <- ifelse(d$is_own, "own", d$source)
  if (length(own_models) == 38L) {
    missing_own <- setdiff(own_models, d$Model)
    if (length(missing_own) && verbose) {
      warning("merged 中缺少 ", length(missing_own), " 辆自有车：",
              paste(missing_own, collapse = ", "), call. = FALSE)
    }
  }

  # ---- 可选列补齐 ----
  if (!"manufacturer" %in% names(d)) d$manufacturer <- NA_character_
  if (!"model" %in% names(d)) d$model <- d$Model
  if (!"year" %in% names(d)) d$year <- NA_real_
  if (!"form" %in% names(d)) d$form <- NA_character_
  if (!"category" %in% names(d)) d$category <- NA_character_
  if (!"level" %in% names(d)) d$level <- NA_character_
  d$year <- suppressWarnings(as.numeric(d$year))
  d$manufacturer <- stringr::str_squish(as.character(d$manufacturer))
  d$model <- stringr::str_squish(as.character(d$model))
  d$form <- as.character(d$form)

  # ---- 品牌 ----
  brand <- d$manufacturer
  fill_b <- is.na(brand) | !nzchar(brand)
  if (any(fill_b)) brand[fill_b] <- .pg_brand_from_model(d$Model[fill_b])
  d$brand <- brand

  # ---- 车系 ----
  fam_src <- rep(NA_character_, n_in)
  if ("model_line" %in% names(d)) fam_src <- stringr::str_squish(as.character(d$model_line))
  need_fill <- is.na(fam_src) | !nzchar(fam_src)
  if (any(need_fill)) fam_src[need_fill] <- d$model[need_fill]
  need_fill <- is.na(fam_src) | !nzchar(fam_src)
  if (any(need_fill)) fam_src[need_fill] <- d$Model[need_fill]
  d$model_family <- .pg_model_family(fam_src, d$brand)
  d$model_family[is.na(d$model_family) | !nzchar(d$model_family)] <- d$brand[is.na(d$model_family) | !nzchar(d$model_family)]

  # ---- 四维维度 ----
  d$body <- .pg_norm_body(d$body_style)
  d$drive <- .pg_norm_drive(d$drivetrain, d$form)

  # ---- 核心指标完整性 ----
  ok_mat <- vapply(CFG$core_metrics, function(m) is.finite(d[[m]]), logical(n_in))
  if (!is.matrix(ok_mat)) ok_mat <- matrix(ok_mat, nrow = n_in)
  ok <- rowSums(!ok_mat) == 0L
  bad_own <- d$Model[d$is_own & !ok]
  if (length(bad_own)) {
    stop("自有车核心指标缺失/非有限，无法分组：", paste(bad_own, collapse = ", "),
         "。请检查 merged。", call. = FALSE)
  }
  excluded <- d[!ok, , drop = FALSE]
  d <- d[ok, , drop = FALSE]
  if (nrow(excluded) && verbose) {
    message("peer_groups: 有 ", nrow(excluded), " 行核心指标不完整，已从分组中剔除（记录在 summary$excluded_models）。")
  }
  d$.row <- seq_len(nrow(d))

  list(data = d, excluded = excluded, own_models = own_models,
       n_input = n_in, n_excluded = nrow(excluded))
}

# ---------------------------------------------------------------------
# 4. 分位切点与切点候选比较
# ---------------------------------------------------------------------
.pg_band_candidates <- function(d, min_n = 15L, ks = 2:4) {
  n <- nrow(d)
  purrr::map_dfr(ks, function(k) {
    probs <- seq(0, 1, length.out = k + 1L)[-c(1L, k + 1L)]
    qh <- as.numeric(stats::quantile(d$hp, probs = probs, names = FALSE, type = 7))
    qw <- as.numeric(stats::quantile(d$weight, probs = probs, names = FALSE, type = 7))
    hb <- cut(d$hp, breaks = c(-Inf, qh, Inf), include.lowest = TRUE, right = TRUE)
    wb <- cut(d$weight, breaks = c(-Inf, qw, Inf), include.lowest = TRUE, right = TRUE)
    cell <- d |>
      dplyr::mutate(.hb = hb, .wb = wb) |>
      dplyr::count(body, drive, .hb, .wb, name = "n")
    th <- as.integer(table(hb)); tw <- as.integer(table(wb))
    tibble::tibble(
      k = as.integer(k),
      hp_cutpoints = paste(sprintf("%.1f", qh), collapse = " | "),
      wt_cutpoints = paste(sprintf("%.1f", qw), collapse = " | "),
      hp_band_n = paste(th, collapse = "/"),
      wt_band_n = paste(tw, collapse = "/"),
      hp_min_band_share = round(min(th) / n, 4),
      wt_min_band_share = round(min(tw) / n, 4),
      seed_cells = nrow(cell),
      seed_cells_below_min_n = sum(cell$n < min_n),
      rows_in_small_cells = sum(cell$n[cell$n < min_n]),
      selected = (k == .PG_BANDS_K)
    )
  })
}

# ---------------------------------------------------------------------
# 5. 分组合并引擎（Step 2 层内 band-merge；Step 3 薄层 stratum-merge）
# ---------------------------------------------------------------------
.pg_gdesc <- function(g) {
  paste0(paste(g$bodies, collapse = "+"), "/", paste(g$drives, collapse = "+"),
         sprintf(" hp%.1f/wt%.1f (n=%d)", g$hp_mean, g$wt_mean, g$n))
}

.pg_merge_members <- function(d, Z, cell_tbl, strata, min_n, verbose = TRUE) {
  W <- .PG_MERGE_W
  G <- list()
  logs <- list()
  add_log <- function(phase, stratum, from, to, n_after, score, rule) {
    logs[[length(logs) + 1L]] <<- tibble::tibble(
      step = length(logs) + 1L, phase = phase, stratum = stratum,
      from = from, to = to, n_after = as.integer(n_after),
      score = as.numeric(score), rule = rule
    )
  }

  # ---- Step 2：N >= min_n 的层，层内合并小单元 ----
  for (s in seq_len(nrow(strata))) {
    b <- strata$body[s]; dr <- strata$drive[s]; N <- strata$N[s]
    if (N < min_n) next
    cells <- cell_tbl[cell_tbl$body == b & cell_tbl$drive == dr, , drop = FALSE]
    S <- lapply(seq_len(nrow(cells)), function(i) {
      list(rows = cells$rows[[i]], n = as.integer(cells$n[i]),
           hp_i = as.numeric(cells$hp_i[i]), wt_i = as.numeric(cells$wt_i[i]),
           cen = colMeans(Z[cells$rows[[i]], , drop = FALSE]))
    })
    repeat {
      ns <- vapply(S, function(g) as.numeric(g$n), numeric(1))
      if (all(ns >= min_n)) break
      ord <- order(ns, vapply(S, function(g) g$hp_i, numeric(1)),
                   vapply(S, function(g) g$wt_i, numeric(1)))
      i <- ord[1]
      others <- setdiff(seq_along(S), i)
      sc <- vapply(others, function(j) {
        W$hp_band * abs(S[[i]]$hp_i - S[[j]]$hp_i) +
          W$wt_band * abs(S[[i]]$wt_i - S[[j]]$wt_i) +
          W$centroid * sqrt(sum((S[[i]]$cen - S[[j]]$cen)^2))
      }, numeric(1))
      oo <- order(sc, -vapply(S[others], function(g) g$n, numeric(1)), others)
      j <- others[oo[1]]
      from <- sprintf("hp%d/wt%d (n=%d)", as.integer(round(S[[i]]$hp_i)),
                      as.integer(round(S[[i]]$wt_i)), S[[i]]$n)
      to <- sprintf("hp%d/wt%d (n=%d)", as.integer(round(S[[j]]$hp_i)),
                    as.integer(round(S[[j]]$wt_i)), S[[j]]$n)
      new_rows <- c(S[[i]]$rows, S[[j]]$rows)
      add_log("band_merge", paste(b, dr, sep = " | "), from, to, length(new_rows),
              sc[oo[1]], "同车身×同驱动层内：最小单元并入最相似相邻单元（带距+类中心距离）")
      S[[j]] <- list(rows = new_rows, n = as.integer(length(new_rows)),
                     hp_i = mean(c(S[[i]]$hp_i, S[[j]]$hp_i)),
                     wt_i = mean(c(S[[i]]$wt_i, S[[j]]$wt_i)),
                     cen = colMeans(Z[new_rows, , drop = FALSE]))
      S <- S[-i]
    }
    for (g in S) {
      G[[length(G) + 1L]] <- list(
        rows = g$rows, n = as.integer(length(g$rows)),
        bodies = b, drives = dr,
        hp_mean = mean(d$hp_i[g$rows]), wt_mean = mean(d$wt_i[g$rows]),
        cen = colMeans(Z[g$rows, , drop = FALSE])
      )
    }
  }

  # ---- Step 3：整层 N < min_n 的薄层，并入相邻最终组 ----
  small <- strata[strata$N < min_n, , drop = FALSE]
  if (nrow(small) > 0L) {
    small <- small[order(small$N, small$body, small$drive), , drop = FALSE]
    for (s in seq_len(nrow(small))) {
      b <- small$body[s]; dr <- small$drive[s]
      rows <- which(d$body == b & d$drive == dr)
      cen_s <- colMeans(Z[rows, , drop = FALSE])
      hp_s <- mean(d$hp_i[rows]); wt_s <- mean(d$wt_i[rows])
      if (!length(G)) {
        G[[1L]] <- list(rows = rows, n = as.integer(length(rows)), bodies = b,
                        drives = dr, hp_mean = hp_s, wt_mean = wt_s, cen = cen_s)
        next
      }
      sc <- vapply(G, function(g) {
        bm <- if (length(intersect(g$bodies, b))) 0 else 1
        dm <- if (length(intersect(g$drives, dr))) 0 else 1
        W$body * bm + W$drive * dm +
          W$hp_band * abs(g$hp_mean - hp_s) +
          W$wt_band * abs(g$wt_mean - wt_s) +
          W$centroid * sqrt(sum((g$cen - cen_s)^2))
      }, numeric(1))
      adj <- vapply(G, function(g) {
        length(intersect(g$bodies, b)) > 0L || length(intersect(g$drives, dr)) > 0L
      }, logical(1))
      if (!any(adj)) adj <- rep(TRUE, length(G))  # 极端兜底：无同车身/同驱动可并
      sc[!adj] <- Inf
      j <- which.min(sc)
      old_desc <- .pg_gdesc(G[[j]])
      new_rows <- c(G[[j]]$rows, rows)
      add_log("stratum_merge", paste(b, dr, sep = " | "),
              sprintf("entire stratum n=%d", length(rows)),
              old_desc, length(new_rows), sc[j],
              "薄层整层并入同车身或同驱动的最相似组（车身/驱动惩罚+带距+类中心距离）")
      G[[j]] <- list(
        rows = new_rows, n = as.integer(length(new_rows)),
        bodies = sort(unique(c(G[[j]]$bodies, b))),
        drives = sort(unique(c(G[[j]]$drives, dr))),
        hp_mean = mean(d$hp_i[new_rows]), wt_mean = mean(d$wt_i[new_rows]),
        cen = colMeans(Z[new_rows, , drop = FALSE])
      )
    }
  }

  merge_log <- if (length(logs)) dplyr::bind_rows(logs) else tibble::tibble(
    step = integer(), phase = character(), stratum = character(),
    from = character(), to = character(), n_after = integer(),
    score = numeric(), rule = character()
  )
  list(groups = G, merge_log = merge_log)
}

# ---------------------------------------------------------------------
# 6. 主入口 1：构造同级分组
# ---------------------------------------------------------------------
build_peer_groups <- function(merged, min_n = 15L, verbose = TRUE) {
  min_n <- as.integer(min_n)
  if (is.na(min_n) || min_n < 2L) stop("min_n 必须是 >= 2 的整数。", call. = FALSE)
  prep <- .pg_prepare(merged, verbose = verbose)
  d <- prep$data
  n <- nrow(d)
  if (n < min_n) {
    stop("可分组样本量 n=", n, " 小于 min_n=", min_n, "，无法保证每组 >= min_n。", call. = FALSE)
  }
  if (verbose) {
    .log("同级分组：可分组 n=", n, "（自有 ", sum(d$is_own), "；剔除 ",
         prep$n_excluded, "）；min_n=", min_n,
         "；车身=", length(unique(d$body)), " 类，驱动=", length(unique(d$drive)), " 类")
  }

  # ---- 6.1 数据驱动切点：等频三分位 ----
  probs <- c(1 / 3, 2 / 3)
  hp_cut <- as.numeric(stats::quantile(d$hp, probs = probs, names = FALSE, type = 7))
  wt_cut <- as.numeric(stats::quantile(d$weight, probs = probs, names = FALSE, type = 7))
  d$hp_band <- cut(d$hp, breaks = c(-Inf, hp_cut, Inf),
                   labels = .PG_HP_LABELS, include.lowest = TRUE, right = TRUE)
  d$wt_band <- cut(d$weight, breaks = c(-Inf, wt_cut, Inf),
                   labels = .PG_WT_LABELS, include.lowest = TRUE, right = TRUE)
  d$hp_i <- as.integer(d$hp_band)
  d$wt_i <- as.integer(d$wt_band)
  if (anyNA(d$hp_i) || anyNA(d$wt_i)) stop("内部错误：分位带出现 NA。", call. = FALSE)

  cut_candidates <- .pg_band_candidates(d, min_n = min_n)
  if (verbose) {
    .log("功率三分位切点：", paste(sprintf("%.1f", hp_cut), collapse = " / "),
         " hp；重量三分位切点：", paste(sprintf("%.1f", wt_cut), collapse = " / "), " kg")
  }

  # ---- 6.2 5 维方向统一 z 空间 ----
  Z <- as.matrix(d[, CFG$core_metrics])
  for (j in seq_along(CFG$core_metrics)) {
    if (.pg_metric_direction(CFG$core_metrics[j]) == "lower") Z[, j] <- -Z[, j]
  }
  Z <- as.matrix(scale(Z))
  colnames(Z) <- CFG$core_metrics
  for (j in seq_along(CFG$core_metrics)) d[[paste0("z_", CFG$core_metrics[j])]] <- Z[, j]

  # ---- 6.3 种子单元 + 合并 ----
  cell_tbl <- d |>
    dplyr::group_by(body, drive, hp_i, wt_i) |>
    dplyr::summarise(rows = list(.row), n = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(body, drive, hp_i, wt_i)
  strata <- cell_tbl |>
    dplyr::group_by(body, drive) |>
    dplyr::summarise(N = sum(n), .groups = "drop") |>
    dplyr::arrange(body, drive)

  merged_g <- .pg_merge_members(d, Z, cell_tbl, strata, min_n, verbose = verbose)
  G <- merged_g$groups
  merge_log <- merged_g$merge_log

  # ---- 6.4 组排序与编号（PG01..；按 车身→驱动→功率→重量） ----
  gkey <- dplyr::bind_rows(lapply(G, function(g) tibble::tibble(
    body_key = min(match(g$bodies, .PG_BODY_ORDER), na.rm = TRUE),
    drive_key = min(match(g$drives, .PG_DRIVE_ORDER), na.rm = TRUE),
    hp_key = g$hp_mean, wt_key = g$wt_mean, n = g$n
  )))
  gord <- order(gkey$body_key, gkey$drive_key, gkey$hp_key, gkey$wt_key, -gkey$n)
  G <- G[gord]
  for (i in seq_along(G)) G[[i]]$peer_group <- sprintf("PG%02d", i)

  # ---- 6.5 回填成员表 ----
  grp_map <- dplyr::bind_rows(lapply(G, function(g) {
    tibble::tibble(.row = g$rows, peer_group = g$peer_group)
  }))
  if (nrow(grp_map) != n || anyDuplicated(grp_map$.row)) {
    stop("内部错误：成员分配不完整或重复。", call. = FALSE)
  }
  d$peer_group <- grp_map$peer_group[match(d$.row, grp_map$.row)]
  if (anyNA(d$peer_group)) stop("内部错误：存在未分配 peer_group 的行。", call. = FALSE)

  # 最终类中心 / 距离 / 组内距离名次
  d$z_dist_to_centroid <- NA_real_
  for (g in G) {
    cen <- colMeans(Z[g$rows, , drop = FALSE])
    d$z_dist_to_centroid[g$rows] <- sqrt(rowSums(
      (Z[g$rows, , drop = FALSE] - matrix(cen, nrow = length(g$rows),
                                           ncol = length(CFG$core_metrics), byrow = TRUE))^2))
  }
  rank_tbl <- d |>
    dplyr::select(.row, peer_group, Model, z_dist_to_centroid) |>
    dplyr::arrange(peer_group, z_dist_to_centroid, Model) |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(centroid_rank = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(.row, centroid_rank)
  d$centroid_rank <- rank_tbl$centroid_rank[match(d$.row, rank_tbl$.row)]
  d$is_benchmark <- d$centroid_rank == 1L

  # 组标签
  g_label <- vapply(G, function(g) {
    .pg_make_group_label(d$body[g$rows], d$drive[g$rows], d$hp_i[g$rows], d$wt_i[g$rows])
  }, character(1))
  # 若标签偶有重复，追加序号保证唯一（一般不会发生）
  if (anyDuplicated(g_label)) {
    for (k in unique(g_label[duplicated(g_label)])) {
      ii <- which(g_label == k); g_label[ii] <- paste0(g_label[ii], " #", seq_along(ii))
    }
  }
  names(g_label) <- vapply(G, function(g) g$peer_group, character(1))
  d$group_label <- unname(g_label[d$peer_group])

  # ---- 6.6 groups 汇总表 ----
  groups <- d |>
    dplyr::group_by(peer_group, group_label) |>
    dplyr::summarise(
      n = dplyr::n(),
      n_own = sum(is_own), n_external = sum(!is_own),
      main_body = names(sort(table(body), decreasing = TRUE))[1],
      main_drive = names(sort(table(drive), decreasing = TRUE))[1],
      n_brands = dplyr::n_distinct(brand, na.rm = TRUE),
      top_brand = names(sort(table(brand), decreasing = TRUE))[1],
      top_brand_n = as.integer(max(table(brand))),
      top_brand_share = round(max(table(brand)) / dplyr::n(), 4),
      top3_brands = .pg_top_brands(brand, 3L),
      n_model_families = dplyr::n_distinct(model_family, na.rm = TRUE),
      top_model_family = names(sort(table(model_family), decreasing = TRUE))[1],
      top_model_family_n = as.integer(max(table(model_family))),
      top_model_family_share = round(max(table(model_family)) / dplyr::n(), 4),
      year_min = .pg_min0(year), year_median = .pg_med0(year),
      year_max = .pg_max0(year), n_year_known = sum(!is.na(year)),
      n_years = dplyr::n_distinct(year, na.rm = TRUE),
      body_composition = .pg_comp_str(body),
      drive_composition = .pg_comp_str(drive),
      hp_band_composition = .pg_comp_str(hp_band),
      wt_band_composition = .pg_comp_str(wt_band),
      hp_bands = paste(.PG_HP_LABELS[sort(unique(hp_i))], collapse = "+"),
      wt_bands = paste(.PG_WT_LABELS[sort(unique(wt_i))], collapse = "+"),
      hp_min = min(hp), hp_median = stats::median(hp), hp_max = max(hp),
      torque_median = stats::median(torque),
      maxsp_median = stats::median(maxsp),
      spup_median = stats::median(spup),
      weight_min = min(weight), weight_median = stats::median(weight),
      weight_max = max(weight),
      n_seed_cells = dplyr::n_distinct(paste(body, drive, hp_i, wt_i)),
      is_band_merged = n_seed_cells > 1L,
      is_stratum_merged = (dplyr::n_distinct(body) > 1L) || (dplyr::n_distinct(drive) > 1L),
      own_models = if (any(is_own)) paste(unique(Model[is_own]), collapse = "; ") else "",
      .groups = "drop"
    ) |>
    dplyr::mutate(
      merge_type = dplyr::case_when(
        is_stratum_merged & is_band_merged ~ "band+stratum",
        is_stratum_merged ~ "stratum",
        is_band_merged ~ "band",
        TRUE ~ "none"
      )
    ) |>
    dplyr::arrange(match(peer_group, vapply(G, function(g) g$peer_group, character(1))))

  # 种子单元构成（哪些 band 被合并进该组）
  seed_detail <- d |>
    dplyr::mutate(.cell = sprintf("%s/%s hp%d wt%d", body, drive, hp_i, wt_i)) |>
    dplyr::count(peer_group, .cell, name = "n_cell") |>
    dplyr::group_by(peer_group) |>
    dplyr::summarise(seed_cells = paste(sprintf("%s (%d)", .cell, n_cell), collapse = " + "),
                     .groups = "drop")
  groups <- groups |>
    dplyr::left_join(seed_detail, by = "peer_group")

  # ---- 6.7 组内一致性诊断 ----
  sil_w <- NULL
  if (length(G) >= 2L) {
    sil <- cluster::silhouette(as.integer(factor(d$peer_group)), stats::dist(Z))
    sil_w <- sil[, "sil_width"]
    names(sil_w) <- d$peer_group
    sil_mean <- tapply(sil_w, d$peer_group, mean)
  } else {
    sil_mean <- setNames(NA_real_, vapply(G, function(g) g$peer_group, character(1)))
  }

  # 5 维方差分解（eta^2 = 组间方差 / 总方差）
  grand <- colMeans(Z)
  tss_m <- colSums((Z - matrix(grand, nrow = n, ncol = length(CFG$core_metrics), byrow = TRUE))^2)
  wss_m <- numeric(length(CFG$core_metrics))
  for (g in G) {
    Zg <- Z[g$rows, , drop = FALSE]
    cg <- colMeans(Zg)
    wss_m <- wss_m + colSums((Zg - matrix(cg, nrow = nrow(Zg),
                                          ncol = length(CFG$core_metrics), byrow = TRUE))^2)
  }
  var_decomp <- tibble::tibble(
    dimension = c(CFG$core_metrics, "TOTAL"),
    tss = c(tss_m, sum(tss_m)),
    wss = c(wss_m, sum(wss_m)),
    eta2 = 1 - c(wss_m, sum(wss_m)) / c(tss_m, sum(tss_m))
  )

  # 组类中心两两距离 → 最近邻组间距离
  cent_mat <- do.call(rbind, lapply(G, function(g) colMeans(Z[g$rows, , drop = FALSE])))
  rownames(cent_mat) <- vapply(G, function(g) g$peer_group, character(1))
  cd <- as.matrix(stats::dist(cent_mat))
  diag(cd) <- NA_real_
  nearest_other <- apply(cd, 1, function(z) min(z, na.rm = TRUE))
  names(nearest_other) <- rownames(cd)

  cv_cols <- c("hp", "torque", "maxsp", "spup", "weight")
  diag_tbl <- d |>
    dplyr::group_by(peer_group) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean_dist = mean(z_dist_to_centroid),
      median_dist = stats::median(z_dist_to_centroid),
      sd_dist = stats::sd(z_dist_to_centroid),
      q90_dist = as.numeric(stats::quantile(z_dist_to_centroid, 0.9, names = FALSE)),
      max_dist = max(z_dist_to_centroid),
      cv_hp = stats::sd(hp) / mean(hp),
      cv_torque = stats::sd(torque) / mean(torque),
      cv_maxsp = stats::sd(maxsp) / mean(maxsp),
      cv_spup = stats::sd(spup) / mean(spup),
      cv_weight = stats::sd(weight) / mean(weight),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      mean_cv = rowMeans(dplyr::across(dplyr::all_of(paste0("cv_", cv_cols)))),
      silhouette = as.numeric(sil_mean[peer_group]),
      nearest_other_dist = as.numeric(nearest_other[peer_group]),
      sep_ratio = nearest_other_dist / mean_dist
    ) |>
    dplyr::mutate(
      cohesion_tier = factor(dplyr::ntile(mean_dist, 3L), levels = 1:3,
                             labels = c("较集中", "中等", "较分散")),
      separation_tier = factor(dplyr::ntile(silhouette, 3L), levels = 1:3,
                               labels = c("较弱", "一般", "较强")),
      quality_flag = dplyr::case_when(
        cohesion_tier == "较集中" & separation_tier == "较强" ~ "较好",
        cohesion_tier == "较分散" | separation_tier == "较弱" ~ "需注意",
        TRUE ~ "一般"
      )
    ) |>
    dplyr::arrange(match(peer_group, groups$peer_group))

  # ---- 6.8 切点定义对象 ----
  hp_n <- as.integer(table(d$hp_band)); wt_n <- as.integer(table(d$wt_band))
  cuts <- list(
    method = "empirical_quantile_tercile",
    k_hp = .PG_BANDS_K, k_wt = .PG_BANDS_K,
    hp = list(
      metric = "hp", label = "最大功率", unit = "hp", direction = "higher",
      method = "quantile", probs = probs, type = 7,
      cutpoints = hp_cut, breaks = c(-Inf, hp_cut, Inf),
      labels = .PG_HP_LABELS,
      lower = c(-Inf, hp_cut), upper = c(hp_cut, Inf),
      n = hp_n, share = hp_n / n
    ),
    weight = list(
      metric = "weight", label = "整备质量", unit = "kg", direction = "lower",
      method = "quantile", probs = probs, type = 7,
      cutpoints = wt_cut, breaks = c(-Inf, wt_cut, Inf),
      labels = .PG_WT_LABELS,
      lower = c(-Inf, wt_cut), upper = c(wt_cut, Inf),
      n = wt_n, share = wt_n / n
    ),
    body_map = c(Crossover = "SUV", Roadster = "Convertible", Targa = "Convertible"),
    body_levels = .PG_BODY_ORDER,
    drive_map = c("4WD->AWD", "AWD->AWD", "RWD/fr/mr->RWD", "FWD/ff->FWD", "NA->Unknown"),
    drive_levels = .PG_DRIVE_ORDER,
    cut_candidates = cut_candidates,
    merge_weights = .PG_MERGE_W,
    merge_rule = paste(
      "Step2 同车身×同驱动层内（N>=min_n）：反复取最小且 n<min_n 的单元，",
      "并入 score=0.25*|Δ功率带|+0.25*|Δ重量带|+0.35*|Δ类中心| 最小的同层单元；",
      "Step3 整层 N<min_n：整层并入 score=1.0*车身不一致+0.6*驱动不一致+0.25*带距+0.35*类中心距离 最小且同车身或同驱动的最终组。"
    ),
    rationale = paste(
      "功率/重量带均采用合并分析样本上的经验等频三分位切点（1/3、2/3 分位），",
      "不使用绝对阈值；样本量或构成变化时切点自动重算。k=3 使每带样本量约为 1/3，",
      "低/中/高语义清晰，并在四维交叉后保留合理的组数；k=2 过粗、k=4 会使种子单元过碎",
      "（见 cut_candidates 的 seed_cells_below_min_n 与 rows_in_small_cells）。",
      "1D kmeans 自然断点未采用：其切点对极值与样本构成敏感且带不等频，",
      "不符合 lead 确认的「分位数切点」口径。"
    )
  )

  # ---- 6.9 summary ----
  overall <- list(
    n_input = prep$n_input,
    n_grouped = n,
    n_excluded = prep$n_excluded,
    excluded_models = prep$excluded$Model,
    n_own = sum(d$is_own),
    n_own_expected = length(prep$own_models),
    own_missing = setdiff(prep$own_models, d$Model),
    n_groups = length(G),
    min_n = min_n,
    min_group_size = min(groups$n),
    median_group_size = stats::median(groups$n),
    max_group_size = max(groups$n),
    n_seed_cells = nrow(cell_tbl),
    n_seed_cells_below_min_n = sum(cell_tbl$n < min_n),
    rows_in_small_cells = sum(cell_tbl$n[cell_tbl$n < min_n]),
    n_strata = nrow(strata),
    n_small_strata = sum(strata$N < min_n),
    n_band_merges = sum(merge_log$phase == "band_merge"),
    n_stratum_merges = sum(merge_log$phase == "stratum_merge"),
    n_groups_band_merged = sum(groups$is_band_merged),
    n_groups_stratum_merged = sum(groups$is_stratum_merged),
    hp_cutpoints = hp_cut,
    wt_cutpoints = wt_cut,
    silhouette_mean = if (length(G) >= 2L) mean(sil_w) else NA_real_,
    eta2_total = var_decomp$eta2[var_decomp$dimension == "TOTAL"],
    eta2_by_metric = stats::setNames(var_decomp$eta2[var_decomp$dimension != "TOTAL"], CFG$core_metrics),
    mean_within_dist = mean(d$z_dist_to_centroid),
    mean_nearest_centroid_dist = mean(nearest_other),
    n_benchmark_own = sum(d$is_benchmark & d$is_own),
    n_groups_own = dplyr::n_distinct(d$peer_group[d$is_own]),
    n_own_in_own_benchmark_group = sum(d$is_own & d$is_benchmark)
  )

  data_out <- d |>
    dplyr::arrange(.pg_row_id) |>
    dplyr::select(-.row, -.pg_row_id)

  groups_out <- groups
  attr(groups_out, "members") <- data_out

  if (verbose) {
    .log("同级分组完成：", length(G), " 组；规模 ", min(groups$n), "–", max(groups$n),
         "（中位 ", stats::median(groups$n), "）；合并 ",
         sum(merge_log$phase == "band_merge"), " 次 band / ",
         sum(merge_log$phase == "stratum_merge"), " 次 stratum；silhouette=",
         sprintf("%.3f", mean(sil_w)), "；eta2=", sprintf("%.3f", overall$eta2_total))
  }

  list(
    data = data_out,
    cuts = cuts,
    groups = groups_out,
    diagnostics = diag_tbl,
    summary = overall,
    merge_log = merge_log,
    cut_candidates = cut_candidates,
    variance_decomp = var_decomp
  )
}

# ---------------------------------------------------------------------
# 7. 成员数据解析与 z 空间补全（让 select_benchmark_cars 既接受
#    build$groups（含 attr members）也接受 build$data / 一键结果）
# ---------------------------------------------------------------------
.pg_resolve_members <- function(x) {
  if (is.data.frame(x)) {
    if (all(c("Model", "peer_group") %in% names(x)) &&
        all(CFG$core_metrics %in% names(x))) {
      return(tibble::as_tibble(x))
    }
    mem <- attr(x, "members", exact = TRUE)
    if (is.data.frame(mem)) return(tibble::as_tibble(mem))
    stop("无法从 groups 解析成员级数据：请传入 build_peer_groups()$data（或带 attr(\"members\") 的 groups）。",
         call. = FALSE)
  }
  if (is.list(x)) {
    if (is.data.frame(x$data) && all(c("Model", "peer_group") %in% names(x$data))) {
      return(tibble::as_tibble(x$data))
    }
    if (is.data.frame(x$members)) return(tibble::as_tibble(x$members))
    if (is.data.frame(x$groups)) return(.pg_resolve_members(x$groups))
  }
  stop("select_benchmark_cars() 需要成员级数据（build_peer_groups()$data 或 build_peer_groups()$groups）。",
       call. = FALSE)
}

.pg_ensure_z <- function(mem) {
  need_z <- paste0("z_", CFG$core_metrics)
  if (!all(need_z %in% names(mem))) {
    Z <- as.matrix(mem[, CFG$core_metrics])
    for (j in seq_along(CFG$core_metrics)) {
      if (.pg_metric_direction(CFG$core_metrics[j]) == "lower") Z[, j] <- -Z[, j]
    }
    Z <- as.matrix(scale(Z))
    colnames(Z) <- CFG$core_metrics
    for (j in seq_along(CFG$core_metrics)) mem[[need_z[j]]] <- Z[, j]
  }
  if (!"z_dist_to_centroid" %in% names(mem)) {
    cent <- mem |>
      dplyr::group_by(peer_group) |>
      dplyr::summarise(dplyr::across(dplyr::all_of(need_z), mean), .groups = "drop")
    idx <- match(mem$peer_group, cent$peer_group)
    Zm <- as.matrix(mem[, need_z])
    Zc <- as.matrix(cent[idx, need_z])
    mem$z_dist_to_centroid <- sqrt(rowSums((Zm - Zc)^2))
  }
  if (!"centroid_rank" %in% names(mem)) {
    tmp <- mem |>
      dplyr::select(peer_group, Model, z_dist_to_centroid) |>
      dplyr::arrange(peer_group, z_dist_to_centroid, Model) |>
      dplyr::group_by(peer_group) |>
      dplyr::mutate(centroid_rank = dplyr::row_number()) |>
      dplyr::ungroup()
    mem$centroid_rank <- tmp$centroid_rank[
      match(paste(mem$peer_group, mem$Model), paste(tmp$peer_group, tmp$Model))
    ]
  }
  if (!"is_benchmark" %in% names(mem)) mem$is_benchmark <- mem$centroid_rank == 1L
  if (!"is_own" %in% names(mem)) mem$is_own <- FALSE
  mem
}

# ---------------------------------------------------------------------
# 8. 主入口 2：标杆车（到类中心欧氏距离最近）与小众候选
# ---------------------------------------------------------------------
.pg_niche_rules <- tibble::tibble(
  rule_level = c("strict", "relaxed1", "relaxed2",
                 "fallback_non_dominant", "fallback_secondary", "fallback_all"),
  d_lo = c(35, 25, 15, 0, 0, 0),
  d_hi = c(70, 78, 88, 100, 100, 100),
  brand_max = c(0.15, 0.20, 0.30, 0.30, 0.50, 1.00),
  family_max = c(0.10, 0.12, 0.20, 0.20, 0.35, 1.00),
  description = c(
    "严格：距离百分位 35–70；品牌份额<=15%；车系份额<=10%",
    "放宽1：距离百分位 25–78；品牌份额<=20%；车系份额<=12%",
    "放宽2：距离百分位 15–88；品牌份额<=30%；车系份额<=20%",
    "兜底A：不再限制距离；仍要求品牌份额<=30%、车系份额<=20%（保证「非主导」）",
    "兜底B：不再限制距离；品牌份额<=50%、车系份额<=35%",
    "兜底C：不限距离与份额；仍排除自有车/默认标杆，按综合分排序"
  )
)

select_benchmark_cars <- function(groups, verbose = TRUE) {
  mem <- .pg_resolve_members(groups)
  need <- c("Model", "peer_group", CFG$core_metrics)
  miss <- setdiff(need, names(mem))
  if (length(miss)) stop("成员数据缺少列：", paste(miss, collapse = ", "), call. = FALSE)
  mem <- .pg_ensure_z(mem)
  if (!"group_label" %in% names(mem)) mem$group_label <- mem$peer_group
  if (!"brand" %in% names(mem)) mem$brand <- NA_character_
  if (!"model_family" %in% names(mem)) mem$model_family <- NA_character_

  # ---- 8.1 每组唯一最近车 = 标杆 ----
  bm_rows <- mem[mem$centroid_rank == 1L, , drop = FALSE]
  g_all <- sort(unique(mem$peer_group))
  g_bm <- sort(unique(bm_rows$peer_group))
  if (length(g_bm) != length(g_all) || !all(g_all %in% g_bm)) {
    stop("存在没有标杆候选的组；请检查 centroid_rank。", call. = FALSE)
  }
  if (anyDuplicated(bm_rows$peer_group)) stop("某组存在多个 centroid_rank==1 的标杆。", call. = FALSE)

  metrics <- CFG$core_metrics
  zcols <- paste0("z_", metrics)
  pct_cols <- paste0("bench_pct_", metrics)

  # 组内基准统计（中位数/均值/距离）
  gstat <- mem |>
    dplyr::group_by(peer_group) |>
    dplyr::summarise(
      n = dplyr::n(),
      group_label = dplyr::first(group_label),
      group_mean_dist = mean(z_dist_to_centroid),
      group_median_dist = stats::median(z_dist_to_centroid),
      group_q90_dist = as.numeric(stats::quantile(z_dist_to_centroid, 0.9, names = FALSE)),
      .groups = "drop"
    )
  med_raw <- mem |>
    dplyr::group_by(peer_group) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(metrics), stats::median), .groups = "drop")
  names(med_raw)[-1] <- paste0("group_median_", metrics)
  med_z <- mem |>
    dplyr::group_by(peer_group) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(zcols), stats::median), .groups = "drop")

  # 方向统一后的组内百分位（对 lower 指标反向；越高 = 该指标越好）
  mem_pct <- mem |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(
      bench_pct_hp = .pg_pct_rank(hp, TRUE),
      bench_pct_torque = .pg_pct_rank(torque, TRUE),
      bench_pct_maxsp = .pg_pct_rank(maxsp, TRUE),
      bench_pct_spup = .pg_pct_rank(spup, FALSE),
      bench_pct_weight = .pg_pct_rank(weight, FALSE)
    ) |>
    dplyr::ungroup()
  bm_pct <- mem_pct[mem_pct$centroid_rank == 1L, c("peer_group", pct_cols), drop = FALSE]

  bm <- bm_rows |>
    dplyr::transmute(
      peer_group, group_label,
      benchmark_model = Model,
      benchmark_car_id = if ("car_id" %in% names(mem)) car_id else NA_character_,
      benchmark_is_own = is_own,
      benchmark_brand = brand,
      benchmark_manufacturer = if ("manufacturer" %in% names(mem)) manufacturer else brand,
      benchmark_year = if ("year" %in% names(mem)) year else NA_real_,
      benchmark_body = if ("body" %in% names(mem)) body else NA_character_,
      benchmark_drive = if ("drive" %in% names(mem)) drive else NA_character_,
      benchmark_hp_band = if ("hp_band" %in% names(mem)) as.character(hp_band) else NA_character_,
      benchmark_wt_band = if ("wt_band" %in% names(mem)) as.character(wt_band) else NA_character_,
      benchmark_category = if ("category" %in% names(mem)) category else NA_character_,
      benchmark_level = if ("level" %in% names(mem)) level else NA_character_,
      benchmark_source = if ("source" %in% names(mem)) source else NA_character_,
      dist_to_centroid = z_dist_to_centroid,
      centroid_rank = centroid_rank,
      bench_z_hp = z_hp, bench_z_torque = z_torque, bench_z_maxsp = z_maxsp,
      bench_z_spup = z_spup, bench_z_weight = z_weight,
      bench_hp = hp, bench_torque = torque, bench_maxsp = maxsp,
      bench_spup = spup, bench_weight = weight
    ) |>
    dplyr::left_join(gstat, by = c("peer_group", "group_label")) |>
    dplyr::left_join(med_raw, by = "peer_group") |>
    dplyr::left_join(bm_pct, by = "peer_group")

  # 标杆 vs 组内中位数的差距（绝对 + 百分比）
  for (m in metrics) {
    bv <- bm[[paste0("bench_", m)]]
    mv <- bm[[paste0("group_median_", m)]]
    bm[[paste0("gap_", m, "_abs")]] <- bv - mv
    bm[[paste0("gap_", m, "_pct")]] <- 100 * (bv - mv) / mv
  }
  # 标杆向量到组内中位数向量的 z 空间距离
  Zm_bench <- as.matrix(bm[, paste0("bench_z_", metrics)])
  Zm_med <- as.matrix(med_z[match(bm$peer_group, med_z$peer_group), zcols])
  bm$median_z_gap <- sqrt(rowSums((Zm_bench - Zm_med)^2))
  bm$dist_ratio_to_median <- bm$dist_to_centroid / bm$group_median_dist
  bm$dist_ratio_to_mean <- bm$dist_to_centroid / bm$group_mean_dist

  bm <- bm |>
    dplyr::select(
      peer_group, group_label, n, benchmark_model, benchmark_is_own,
      benchmark_brand, benchmark_body, benchmark_drive,
      benchmark_hp_band, benchmark_wt_band, benchmark_year,
      benchmark_category, benchmark_level, benchmark_source, benchmark_car_id,
      dist_to_centroid, centroid_rank, group_mean_dist, group_median_dist,
      group_q90_dist, dist_ratio_to_median, dist_ratio_to_mean, median_z_gap,
      dplyr::all_of(pct_cols),
      dplyr::all_of(paste0("bench_", metrics)),
      dplyr::all_of(paste0("group_median_", metrics)),
      dplyr::all_of(as.vector(rbind(paste0("gap_", metrics, "_abs"),
                                    paste0("gap_", metrics, "_pct")))),
      dplyr::all_of(paste0("bench_z_", metrics))
    ) |>
    dplyr::arrange(match(peer_group, g_all))

  # ---- 8.2 小众候选（可选替代，非默认）----
  nm <- mem |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(
      dist_pct = .pg_pct_rank(z_dist_to_centroid, TRUE),
      .n_grp = dplyr::n()
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(peer_group, brand) |>
    dplyr::mutate(brand_n = dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::group_by(peer_group, model_family) |>
    dplyr::mutate(model_family_n = dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      brand_share = brand_n / .n_grp,
      model_family_share = model_family_n / .n_grp
    )

  rules <- .pg_niche_rules
  pick_one <- function(g) {
    sub <- nm[nm$peer_group == g & !nm$is_own & nm$centroid_rank > 1L, , drop = FALSE]
    if (!nrow(sub)) return(NULL)
    chosen <- NULL
    for (r in seq_len(nrow(rules))) {
      cand <- sub[sub$dist_pct >= rules$d_lo[r] & sub$dist_pct <= rules$d_hi[r] &
                    sub$brand_share <= rules$brand_max[r] &
                    sub$model_family_share <= rules$family_max[r], , drop = FALSE]
      if (nrow(cand) < .PG_NICHE_MIN) next
      cand$niche_score <- abs(cand$dist_pct - 50) / 50 +
        0.8 * cand$brand_share + 0.8 * cand$model_family_share
      cand <- cand[order(cand$niche_score, cand$dist_pct, cand$Model), , drop = FALSE]
      # 先追求「品牌/车系分散」；不足 3 辆时再从合格候选里补足（仍满足本层份额/距离门槛）
      sel <- integer(0); used_brand <- character(0); used_fam <- character(0)
      for (i in seq_len(nrow(cand))) {
        if (cand$brand[i] %in% used_brand) next
        if (cand$model_family[i] %in% used_fam) next
        sel <- c(sel, i)
        used_brand <- c(used_brand, cand$brand[i])
        used_fam <- c(used_fam, cand$model_family[i])
        if (length(sel) >= .PG_NICHE_TARGET) break
      }
      if (length(sel) < .PG_NICHE_TARGET) {
        rest <- setdiff(seq_len(nrow(cand)), sel)
        # 补足时优先「品牌未用过」的，再按综合分
        rest <- rest[order(cand$brand[rest] %in% used_brand,
                           cand$niche_score[rest], cand$dist_pct[rest])]
        for (i in rest) {
          sel <- c(sel, i)
          if (length(sel) >= .PG_NICHE_TARGET) break
        }
      }
      if (length(sel) >= .PG_NICHE_MIN) {
        chosen <- cand[sort(sel), , drop = FALSE]
        chosen$rule_level <- rules$rule_level[r]
        chosen$niche_rule_desc <- rules$description[r]
        break
      }
    }
    if (is.null(chosen)) {
      # 最后兜底：按综合分取前三（仍排除自有车与标杆）
      cand <- sub
      cand$niche_score <- abs(cand$dist_pct - 50) / 50 +
        0.8 * cand$brand_share + 0.8 * cand$model_family_share
      cand <- cand[order(cand$niche_score, cand$dist_pct, cand$Model), , drop = FALSE]
      chosen <- utils::head(cand, .PG_NICHE_MIN)
      chosen$rule_level <- "fallback_all"
      chosen$niche_rule_desc <- rules$description[nrow(rules)]
    }
    chosen
  }
  picks <- lapply(g_all, pick_one)
  names(picks) <- g_all
  niche <- dplyr::bind_rows(picks) |>
    dplyr::group_by(peer_group) |>
    dplyr::arrange(peer_group, niche_score, dist_pct, Model, .by_group = TRUE) |>
    dplyr::mutate(candidate_rank = dplyr::row_number()) |>
    dplyr::ungroup()

  if (nrow(niche)) {
    niche <- niche |>
      dplyr::mutate(
        benchmark_model = bm$benchmark_model[match(peer_group, bm$peer_group)],
        benchmark_is_own = bm$benchmark_is_own[match(peer_group, bm$peer_group)],
        why = sprintf(
          "距类中心百分位 %.0f（%s）；品牌份额 %.1f%%、车系份额 %.1f%%（非主导）；到中心 z 距离 %.2f",
          dist_pct, rule_level, 100 * brand_share, 100 * model_family_share,
          z_dist_to_centroid
        )
      ) |>
      dplyr::transmute(
        peer_group, group_label, candidate_rank,
        Model,
        brand, model_family,
        year = if ("year" %in% names(niche)) year else NA_real_,
        body = if ("body" %in% names(niche)) body else NA_character_,
        drive = if ("drive" %in% names(niche)) drive else NA_character_,
        hp, torque, maxsp, spup, weight,
        z_dist_to_centroid, dist_pct = round(dist_pct, 1),
        brand_share = round(brand_share, 4),
        model_family_share = round(model_family_share, 4),
        niche_score = round(niche_score, 4),
        rule_level, why,
        benchmark_model, benchmark_is_own,
        is_own = is_own, is_benchmark = is_benchmark
      ) |>
      dplyr::arrange(match(peer_group, g_all), candidate_rank)
  } else {
    niche <- tibble::tibble(
      peer_group = character(), group_label = character(), candidate_rank = integer(),
      Model = character(), brand = character(), model_family = character(),
      year = numeric(), body = character(), drive = character(),
      hp = numeric(), torque = numeric(), maxsp = numeric(), spup = numeric(),
      weight = numeric(), z_dist_to_centroid = numeric(), dist_pct = numeric(),
      brand_share = numeric(), model_family_share = numeric(),
      niche_score = numeric(), rule_level = character(), why = character(),
      benchmark_model = character(), benchmark_is_own = logical(),
      is_own = logical(), is_benchmark = logical()
    )
  }

  rule_tab <- rules |>
    dplyr::rename(brand_max_share = brand_max, family_max_share = family_max)
  niche_summary <- list(
    n_groups = length(g_all),
    n_groups_with_candidates = dplyr::n_distinct(niche$peer_group),
    n_candidates = nrow(niche),
    min_per_group = if (nrow(niche)) min(table(niche$peer_group)) else 0L,
    median_per_group = if (nrow(niche)) stats::median(as.integer(table(niche$peer_group))) else 0,
    max_per_group = if (nrow(niche)) max(table(niche$peer_group)) else 0L,
    target = .PG_NICHE_TARGET,
    rule_level_counts = as.list(table(niche$rule_level)),
    default_unchanged = TRUE,
    note = "小众候选仅作可选替代，默认标杆仍为距类中心最近的车；候选排除自有车与默认标杆。"
  )

  if (verbose) {
    .log("标杆选择：", length(g_all), " 组各 1 辆；其中自有车为标杆 ",
         sum(bm$benchmark_is_own), " 组（",
         paste(bm$peer_group[bm$benchmark_is_own], collapse = ", "), "）")
    .log("小众候选：", nrow(niche), " 辆；每组 ",
         if (nrow(niche)) paste(range(table(niche$peer_group)), collapse = "–") else "0",
         "；规则层级：",
         paste(names(table(niche$rule_level)), as.integer(table(niche$rule_level)), sep = "=", collapse = ", "))
  }

  list(benchmarks = bm, niche_candidates = niche, niche_rule = rule_tab,
       summary = niche_summary, niche_summary = niche_summary)
}

# ---------------------------------------------------------------------
# 9. 主入口 3：相对标杆的比值与综合指数
# ---------------------------------------------------------------------
score_vs_benchmark <- function(merged, benchmarks, verbose = TRUE) {
  if (!is.data.frame(merged)) stop("merged 必须是成员级 tibble（build_peer_groups()$data）。", call. = FALSE)
  need <- c("Model", "peer_group", CFG$core_metrics, "group_label")
  miss <- setdiff(need, names(merged))
  if (length(miss)) {
    stop("score_vs_benchmark() 的 merged 应为 build_peer_groups()$data；缺少列：",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  if (!is.data.frame(benchmarks)) stop("benchmarks 必须是 select_benchmark_cars()$benchmarks。", call. = FALSE)
  need_b <- c("peer_group", "benchmark_model", "benchmark_is_own",
              paste0("bench_", CFG$core_metrics))
  miss_b <- setdiff(need_b, names(benchmarks))
  if (length(miss_b)) stop("benchmarks 缺少列：", paste(miss_b, collapse = ", "), call. = FALSE)

  metrics <- CFG$core_metrics
  bm_small <- benchmarks |>
    dplyr::select(peer_group, benchmark_model, benchmark_is_own,
                  dplyr::all_of(paste0("bench_", metrics)))
  rel <- merged |>
    dplyr::left_join(bm_small, by = "peer_group")
  if (anyNA(rel$benchmark_model)) {
    stop("存在不属于任何 benchmarks 组的车；请检查输入是否为 build_peer_groups()$data。", call. = FALSE)
  }

  # 原始比值（以标杆为 1）：spup、weight 越小越好，其余越大越好
  rel$hp_ratio <- rel$hp / rel$bench_hp
  rel$torque_ratio <- rel$torque / rel$bench_torque
  rel$maxsp_ratio <- rel$maxsp / rel$bench_maxsp
  rel$spup_ratio <- rel$spup / rel$bench_spup
  rel$weight_ratio <- rel$weight / rel$bench_weight

  # 方向统一比值：全部「越大越好，1 = 与标杆持平」
  rel$dir_hp <- rel$hp_ratio
  rel$dir_torque <- rel$torque_ratio
  rel$dir_maxsp <- rel$maxsp_ratio
  rel$dir_spup <- rel$bench_spup / rel$spup     # 加速时间越短越好 → 取倒数
  rel$dir_weight <- rel$bench_weight / rel$weight  # 重量越轻越好 → 取倒数

  dir_cols <- paste0("dir_", metrics)
  D <- as.matrix(rel[, dir_cols])
  if (any(!is.finite(D)) || any(D <= 0)) {
    stop("方向统一比值存在 NA/Inf/非正值，无法计算相对标杆指数。", call. = FALSE)
  }
  w <- stats::setNames(rep(1 / length(metrics), length(metrics)), metrics)
  rel$rel_index <- 100 * exp(rowMeans(log(D)))
  rel$rel_index_arith <- 100 * rowMeans(D)
  rel$rel_index_vs_bench <- rel$rel_index - 100

  rel$is_benchmark <- paste(rel$peer_group, rel$Model) %in%
    paste(benchmarks$peer_group, benchmarks$benchmark_model)
  rel$peer_group_n <- as.integer(table(rel$peer_group)[rel$peer_group])

  rel <- rel |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(
      rel_rank = as.integer(rank(-rel_index, ties.method = "min")),
      rel_pct = .pg_pct_rank(rel_index, higher_is_better = TRUE)
    ) |>
    dplyr::ungroup()

  rel_out <- rel |>
      dplyr::transmute(
      Model, source, is_own, peer_group, group_label, peer_group_n,
      category = if ("category" %in% names(rel)) category else NA_character_,
      level = if ("level" %in% names(rel)) level else NA_character_,
      benchmark_model, benchmark_is_own, is_benchmark,
      body = if ("body" %in% names(rel)) body else NA_character_,
      drive = if ("drive" %in% names(rel)) drive else NA_character_,
      hp_band = if ("hp_band" %in% names(rel)) as.character(hp_band) else NA_character_,
      wt_band = if ("wt_band" %in% names(rel)) as.character(wt_band) else NA_character_,
      hp, torque, maxsp, spup, weight,
      hp_ratio, torque_ratio, maxsp_ratio, spup_ratio, weight_ratio,
      dplyr::across(dplyr::all_of(dir_cols)),
      rel_index, rel_index_arith, rel_index_vs_bench,
      rel_rank, rel_pct,
      z_dist_to_centroid, centroid_rank
    ) |>
    dplyr::arrange(match(peer_group, benchmarks$peer_group), rel_rank, Model)

  # ---- 每组内指数分布 ----
  rel_summary <- rel_out |>
    dplyr::group_by(peer_group, group_label) |>
    dplyr::summarise(
      n = dplyr::n(),
      benchmark_model = dplyr::first(benchmark_model),
      benchmark_is_own = dplyr::first(benchmark_is_own),
      mean = mean(rel_index),
      sd = stats::sd(rel_index),
      min = min(rel_index),
      q1 = as.numeric(stats::quantile(rel_index, 0.25, names = FALSE)),
      median = stats::median(rel_index),
      q3 = as.numeric(stats::quantile(rel_index, 0.75, names = FALSE)),
      max = max(rel_index),
      iqr = stats::IQR(rel_index),
      n_above_100 = sum(rel_index > 100),
      share_above_100 = mean(rel_index > 100),
      n_own = sum(is_own),
      own_median_pct = if (any(is_own)) stats::median(rel_pct[is_own]) else NA_real_,
      benchmark_rel_pct = rel_pct[is_benchmark][1],
      .groups = "drop"
    ) |>
    dplyr::arrange(match(peer_group, benchmarks$peer_group))

  # ---- 自有 38 辆相对位置 ----
  own <- rel_out |>
    dplyr::filter(is_own) |>
    dplyr::left_join(
      rel_summary |>
        dplyr::select(peer_group, group_median_index = median,
                      group_q1_index = q1, group_q3_index = q3,
                      group_n = n),
      by = "peer_group"
    ) |>
    dplyr::mutate(rel_index_vs_group_median = rel_index - group_median_index) |>
    dplyr::arrange(match(peer_group, benchmarks$peer_group), rel_rank, Model)

  # ---- 指数定义 ----
  components <- tibble::tibble(
    component = metrics,
    weight = as.numeric(w[metrics]),
    raw_ratio = c("hp / hp_bench", "torque / torque_bench", "maxsp / maxsp_bench",
                  "spup / spup_bench", "weight / weight_bench"),
    directional_ratio = c("hp / hp_bench", "torque / torque_bench", "maxsp / maxsp_bench",
                          "spup_bench / spup", "weight_bench / weight"),
    ratio_direction = c("higher_better", "higher_better", "higher_better",
                        "lower_better (raw)", "lower_better (raw)"),
    interpretation = c("1 = 与标杆持平，>1 更强", "1 = 与标杆持平，>1 更强",
                       "1 = 与标杆持平，>1 更快", "1 = 与标杆持平，>1 加速更快",
                       "1 = 与标杆持平，>1 更轻")
  )
  index_def <- list(
    name = "相对标杆综合指数 rel_index",
    formula = "rel_index = 100 * exp( sum_i w_i * log(dir_ratio_i) ) = 100 * prod_i dir_ratio_i^w_i",
    weights = w,
    weight_basis = "等权（每个核心指标 w_i = 1/5 = 0.2）",
    weight_rationale = paste(
      "五个核心指标分别代表功率、扭矩、极速、加速、轻量化五个维度；方向统一后各比值",
      "以标杆为 1，量纲一致，等权避免人为偏好；采用几何平均使指数对倍比变化对称",
      "（1.5 倍与 1/1.5 倍互为倒数），且标杆恒为 100。"
    ),
    direction = "higher_is_better：>100 表示综合优于本组标杆；=100 与标杆持平；<100 劣于标杆",
    range = "(0, +Inf)",
    benchmark_value = 100,
    components = components,
    arithmetic_sensitivity = "rel_index_arith = 100 * mean_i(dir_ratio_i)（等权算术平均；仅作稳健性对照）",
    relation_to_main_score = paste(
      "本指数是「组内相对标杆」的比值型口径，与主评分系统的「外部性能车池百分位加权综合分」",
      "（score，0–100）是两套不同口径：前者只在同级组内以标杆为 100 做相对比较，",
      "不依赖外部池，也不进入主评分；二者不应混用或相加。"
    ),
    notes = c(
      "spup_ratio = spup / spup_bench 为原始比值，越小越好（<1 表示比标杆快）；",
      "weight_ratio = weight / weight_bench 为原始比值，越小越好（<1 表示比标杆轻）；",
      "方向统一时对二者取倒数（dir_spup、dir_weight），使所有分量越大越好。",
      "rel_pct 为 rel_index 的组内经验百分位（0–100，越高越好）；不同组之间的百分位不可直接比较。",
      "rel_rank 为组内名次（1 = 本组最高）；同分按 min 法并列。"
    )
  )

  if (verbose) {
    .log("相对标杆：n=", nrow(rel_out), "；rel_index 范围 ",
         sprintf("%.1f–%.1f", min(rel_out$rel_index), max(rel_out$rel_index)),
         "；标杆 rel_index=100 校验：",
         sprintf("%.6f", max(abs(rel_out$rel_index[rel_out$is_benchmark] - 100))))
  }

  list(relative = rel_out, index_def = index_def,
       own_positions = own, relative_summary = rel_summary)
}

# ---------------------------------------------------------------------
# 10. 临时回退合并表（仅当 data/derived/merged_cars.csv 尚未落盘时使用）
#     口径按 lead 确认：外部全表 → Petrol / year>=2000 / 9 类乘用车车身 /
#     hp>=150 / 5 核心指标完整；自有 38 辆按 extended-dataset 的归类补齐。
#     **正式结果必须使用 merged_cars.csv 重跑切点**；此函数只用于开发自测。
# ---------------------------------------------------------------------
.pg_own_body_map <- c(
  "Audi RS3" = "Sedan", "Audi RS4" = "Wagon", "Audi RS6" = "Wagon",
  "Audi R8" = "Coupe", "BMW M5" = "Sedan", "BMW M760Li" = "Sedan",
  "BMW M4" = "Coupe", "A45 AMG" = "Hatchback", "C63 AMG" = "Sedan",
  "AMG GT BS" = "Coupe", "Civic Type R" = "Hatchback", "Honda NSX" = "Coupe",
  "911 Turbo S" = "Coupe", "Mclaren 570S" = "Coupe",
  "911 Carrera 4S" = "Coupe", "718 Boxter S" = "Convertible",
  "KTM X-BOW GT" = "Roadster", "AMG C63 S" = "Sedan",
  "Lotus Evora GT410" = "Coupe", "Jaguar F-Type SVR" = "Coupe",
  "Huraran EVO" = "Coupe", "Lamborgini Revuelto" = "Coupe",
  "Aventador SVJ" = "Coupe", "Lamborgini Gallardo" = "Coupe",
  "Ferrari F430" = "Coupe", "Ferrari 458" = "Coupe", "Ferrari 599" = "Coupe",
  "Ferrari 612" = "Coupe", "Ferrari 812" = "Coupe", "Ferrari 488 GTB" = "Coupe",
  "Ferrari Roma" = "Coupe", "Ferrari 296 GTB" = "Coupe", "Ferrari SF90" = "Coupe",
  "Ferrari LaFerrari" = "Coupe", "MINI Clubman JCW" = "Wagon",
  "BMW X5 xDrive40i" = "SUV", "Benz GLE 450 3.0" = "SUV",
  "Benz GLE 450 2.5" = "SUV"
)

.pg_build_fallback_merged <- function(verbose = TRUE) {
  if (!exists("load_our_cars", mode = "function")) {
    stop("无法加载 R/01_data.R 的 load_our_cars()，不能构造回退表。", call. = FALSE)
  }
  if (!exists("load_external_cars", mode = "function")) {
    f <- file.path(CFG$root, "R", "02_external.R")
    if (file.exists(f)) source(f, encoding = "UTF-8")
  }
  our <- load_our_cars(verbose = FALSE)
  own <- our |>
    dplyr::transmute(
      Model = Model, source = "own",
      car_id = sprintf("own_%02d", dplyr::row_number()),
      manufacturer = .pg_brand_from_model(Model),
      model = Model, year = NA_real_,
      body_style = unname(.pg_own_body_map[Model]),
      drivetrain = dplyr::case_when(
        form == "all" ~ "AWD", form %in% c("fr", "mr") ~ "RWD",
        form == "ff" ~ "FWD", TRUE ~ NA_character_
      ),
      propulsion = "Petrol", disp_cc = disp,
      hp, torque, maxsp, spup, weight,
      bkmr, level, level_source, category
    )
  own$body_style[is.na(own$body_style)] <- "Other"
  ext <- load_external_cars(refresh = FALSE)
  bodies9 <- c("Coupe", "Convertible", "Hatchback", "Sedan", "Wagon",
               "SUV", "Crossover", "Roadster", "Targa")
  ext <- ext |>
    dplyr::filter(
      propulsion == "Petrol", year >= 2000,
      body_style %in% bodies9, hp >= 150,
      dplyr::if_all(dplyr::all_of(CFG$core_metrics), ~ !is.na(.x))
    ) |>
    dplyr::transmute(
      Model = paste(manufacturer, model, year), source = "external",
      car_id = car_id, manufacturer = manufacturer, model = model,
      year = year, body_style = body_style,
      drivetrain = dplyr::case_when(drivetrain == "4WD" ~ "AWD",
                                    TRUE ~ drivetrain),
      propulsion = propulsion, disp_cc = disp_cc,
      hp, torque, maxsp, spup, weight,
      bkmr, level = NA_character_, level_source = "external_no_label",
      category = NA_character_
    )
  out <- dplyr::bind_rows(own, ext)
  attr(out, "pg_fallback") <- TRUE
  if (verbose) {
    .log("已构造临时回退合并表：自有 ", nrow(own), " + 外部 ", nrow(ext),
         " = ", nrow(out), " 行（仅供开发；正式结果必须用 merged_cars.csv 重跑）")
  }
  out
}

# ---------------------------------------------------------------------
# 11. 一键流程
# ---------------------------------------------------------------------
run_peer_groups <- function(merged = NULL, min_n = 15L, verbose = TRUE) {
  data_source <- "user-supplied"
  if (is.null(merged)) {
    # 最终集成口径 = strict（剔除 11 条被源字段误标为 Petrol 的电动/混动车）；
    # 若 strict 尚未落盘则回退到 merged_cars.csv（非 strict 对照版）。
    p_strict <- file.path(CFG$paths$derived, "merged_cars_strict.csv")
    p <- if (file.exists(p_strict)) p_strict else file.path(CFG$paths$derived, "merged_cars.csv")
    if (file.exists(p)) {
      merged <- readr::read_csv(p, show_col_types = FALSE, progress = FALSE,
                                na = c("", "NA"))
      data_source <- paste0("data/derived/", basename(p))
      if (verbose) .log("读取合并数据：", p, "（", nrow(merged), " 行 × ",
                        ncol(merged), " 列）")
    } else {
      if (verbose) .log("!! 未找到 merged_cars_strict.csv / merged_cars.csv，使用临时回退表构建（仅开发自测）")
      merged <- .pg_build_fallback_merged(verbose = verbose)
      data_source <- "fallback_temp"
    }
  }
  if (verbose) .log("========== 同级分组 + 标杆车 + 相对标杆指数 ==========")
  build <- build_peer_groups(merged, min_n = min_n, verbose = verbose)
  bm <- select_benchmark_cars(build$groups, verbose = verbose)
  sc <- score_vs_benchmark(build$data, bm$benchmarks, verbose = verbose)
  data <- build$data |>
    dplyr::mutate(is_benchmark = paste(peer_group, Model) %in%
                    paste(bm$benchmarks$peer_group, bm$benchmarks$benchmark_model))

  summary <- build$summary
  summary$data_source <- data_source
  summary$n_benchmark_own <- sum(bm$benchmarks$benchmark_is_own)
  summary$n_niche_candidates <- nrow(bm$niche_candidates)
  summary$rel_index_min <- min(sc$relative$rel_index)
  summary$rel_index_median <- stats::median(sc$relative$rel_index)
  summary$rel_index_max <- max(sc$relative$rel_index)
  summary$n_own_benchmark_groups <- length(unique(sc$relative$peer_group[
    sc$relative$is_own & sc$relative$is_benchmark]))

  res <- list(
    data = data,
    cuts = build$cuts,
    groups = build$groups,
    diagnostics = build$diagnostics,
    summary = summary,
    merge_log = build$merge_log,
    cut_candidates = build$cut_candidates,
    variance_decomp = build$variance_decomp,
    benchmarks = bm$benchmarks,
    niche_candidates = bm$niche_candidates,
    niche_rule = bm$niche_rule,
    niche_summary = bm$summary,
    benchmark_summary = bm$summary,
    relative = sc$relative,
    relative_summary = sc$relative_summary,
    index_def = sc$index_def,
    own_positions = sc$own_positions,
    params = list(min_n = as.integer(min_n), bands_k = .PG_BANDS_K,
                  data_source = data_source)
  )
  res$checks <- check_peer_groups(res, verbose = verbose)
  res
}

# ---------------------------------------------------------------------
# 12. 冒烟测试（可单独调用；export 时写 peer_group_smoke_checks.csv）
# ---------------------------------------------------------------------
check_peer_groups <- function(res, verbose = TRUE) {
  rows <- list()
  add <- function(check, pass, detail) {
    rows[[length(rows) + 1L]] <<- tibble::tibble(
      check = check, pass = isTRUE(pass),
      detail = paste(as.character(detail), collapse = "; ")
    )
  }
  d <- res$data; g <- res$groups; bm <- res$benchmarks
  rel <- res$relative; own <- res$own_positions; niche <- res$niche_candidates
  min_n <- if (!is.null(res$summary$min_n)) res$summary$min_n else res$params$min_n
  n_groups <- nrow(g)

  # 1 分组无 NA / 空
  add("assignment_no_na", !anyNA(d$peer_group) && all(nzchar(d$peer_group)) &&
        !anyNA(d$hp_band) && !anyNA(d$wt_band) && !anyNA(d$body) && !anyNA(d$drive),
      sprintf("n=%d；peer_group NA=%d", nrow(d), sum(is.na(d$peer_group))))
  # 2 每组 n >= min_n
  sz <- table(d$peer_group)
  add("group_size_ge_min_n", length(sz) == n_groups && all(sz >= min_n),
      sprintf("min_n=%d；实际组规模 %d–%d；中位 %.1f", min_n, min(sz), max(sz),
              stats::median(as.integer(sz))))
  # 3 自有 38 辆全部有组
  own_expected <- .pg_own_models()
  if (!length(own_expected)) own_expected <- unique(d$Model[d$is_own])
  own_in_data <- d$Model[d$is_own]
  own_missing <- setdiff(own_expected, own_in_data)
  add("all_own_38_grouped",
      length(own_expected) == 38L && length(own_in_data) == 38L &&
        length(own_missing) == 0L && nrow(own) == 38L,
      sprintf("expected=%d；data 内自有=%d；own_positions=%d；缺失=[%s]",
              length(own_expected), length(own_in_data), nrow(own),
              paste(own_missing, collapse = ",")))
  # 4 组数 / 编号一致
  add("group_ids_consistent",
      n_groups == length(unique(d$peer_group)) && n_groups == nrow(res$diagnostics) &&
        setequal(g$peer_group, unique(d$peer_group)),
      sprintf("groups=%d；data 组=%d；diagnostics=%d",
              n_groups, length(unique(d$peer_group)), nrow(res$diagnostics)))
  # 5 标杆唯一、组集合完整
  add("benchmarks_unique_one_per_group",
      nrow(bm) == n_groups && !anyDuplicated(bm$peer_group) &&
        !anyDuplicated(bm$benchmark_model) && setequal(bm$peer_group, unique(d$peer_group)),
      sprintf("benchmarks=%d；唯一组=%d；唯一车=%d", nrow(bm),
              length(unique(bm$peer_group)), length(unique(bm$benchmark_model))))
  # 6 标杆属于该组 + 是组内最近
  belongs <- vapply(seq_len(nrow(bm)), function(i) {
    any(d$peer_group == bm$peer_group[i] & d$Model == bm$benchmark_model[i])
  }, logical(1))
  nearest_ok <- vapply(seq_len(nrow(bm)), function(i) {
    sub <- d[d$peer_group == bm$peer_group[i], , drop = FALSE]
    abs(bm$dist_to_centroid[i] - min(sub$z_dist_to_centroid)) < 1e-8
  }, logical(1))
  add("benchmark_in_group", all(belongs), sprintf("belongs %d/%d", sum(belongs), length(belongs)))
  add("benchmark_is_nearest", all(nearest_ok),
      sprintf("nearest %d/%d；最大偏差 %.2e", sum(nearest_ok), length(nearest_ok),
              max(abs(bm$dist_to_centroid - vapply(seq_len(nrow(bm)), function(i) {
                min(d$z_dist_to_centroid[d$peer_group == bm$peer_group[i]])
              }, numeric(1))))))
  # 7 比值与指数无 NA/Inf，且为正
  ratio_cols <- c("hp_ratio", "torque_ratio", "maxsp_ratio", "spup_ratio",
                  "weight_ratio", paste0("dir_", CFG$core_metrics),
                  "rel_index", "rel_index_arith")
  bad_ratio <- sum(!is.finite(as.matrix(rel[, ratio_cols]))) +
    sum(as.matrix(rel[, ratio_cols]) <= 0, na.rm = TRUE)
  add("ratios_index_finite_positive", bad_ratio == 0L && nrow(rel) == nrow(d),
      sprintf("非有限/非正值=%d；relative n=%d vs data n=%d", bad_ratio, nrow(rel), nrow(d)))
  # 8 标杆 rel_index == 100
  bench_idx <- rel$rel_index[rel$is_benchmark]
  add("benchmark_index_equals_100",
      length(bench_idx) == n_groups && max(abs(bench_idx - 100)) < 1e-6,
      sprintf("benchmark rows=%d；max|rel_index-100|=%.2e",
              length(bench_idx), max(abs(bench_idx - 100))))
  # 9 自有 38 辆相对位置完整
  add("own_positions_complete",
      nrow(own) == 38L && !anyNA(own$rel_pct) && !anyNA(own$rel_index) &&
        all(own$rel_pct >= 0 & own$rel_pct <= 100),
      sprintf("rows=%d；rel_pct 范围 %.1f–%.1f", nrow(own),
              min(own$rel_pct), max(own$rel_pct)))
  # 10 小众候选每组 3–5 辆；不含自有车/默认标杆
  ntab <- table(niche$peer_group)
  niche_ok <- length(ntab) == n_groups && all(ntab >= .PG_NICHE_MIN & ntab <= .PG_NICHE_MAX)
  niche_clean <- !any(niche$is_own) && !any(niche$is_benchmark)
  add("niche_candidates_3_to_5_per_group", niche_ok && niche_clean,
      sprintf("groups 有候选=%d/%d；每组 %s；含自有=%d；含标杆=%d",
              length(ntab), n_groups,
              if (length(ntab)) paste(range(as.integer(ntab)), collapse = "–") else "0",
              sum(niche$is_own), sum(niche$is_benchmark)))
  # 11 切点有效
  hp_c <- res$cuts$hp$cutpoints; wt_c <- res$cuts$weight$cutpoints
  band_sum <- sum(res$cuts$hp$n) == nrow(d) && sum(res$cuts$weight$n) == nrow(d)
  add("cuts_valid",
      length(hp_c) == 2L && length(wt_c) == 2L && all(diff(hp_c) > 0) &&
        all(diff(wt_c) > 0) && band_sum,
      sprintf("hp=(%.1f, %.1f)；weight=(%.1f, %.1f)；band 合计=%s",
              hp_c[1], hp_c[2], wt_c[1], wt_c[2], band_sum))
  # 12 Model 唯一
  add("model_unique", !anyDuplicated(d$Model), sprintf("n=%d；唯一=%d", nrow(d),
                                                        length(unique(d$Model))))
  # 13 relative 与 data 对齐
  add("relative_matches_data",
      nrow(rel) == nrow(d) && setequal(rel$Model, d$Model) && !anyDuplicated(rel$Model),
      sprintf("relative n=%d；data n=%d", nrow(rel), nrow(d)))

  out <- dplyr::bind_rows(rows)
  if (verbose) {
    if (all(out$pass)) {
      .log("冒烟测试全部通过（", nrow(out), "/", nrow(out), "）")
    } else {
      warning("peer_groups 冒烟测试有未通过项：",
              paste(out$check[!out$pass], collapse = ", "), call. = FALSE)
    }
  }
  out
}

# ---------------------------------------------------------------------
# 13. 可视化（最多 3 张图）
# ---------------------------------------------------------------------
.pg_drive_cols <- c(AWD = "#2E86AB", RWD = "#F18F01", FWD = "#6A994E", Unknown = "#999999")
.pg_body_order_by_n <- function(g) {
  t <- sort(table(g$main_body), decreasing = TRUE)
  names(t)
}

.pg_plot_sizes_dispersion <- function(res) {
  g <- res$groups; d <- res$diagnostics
  bo <- .pg_body_order_by_n(g)
  g$body_f <- factor(g$main_body, levels = bo)
  g$drive_f <- factor(unname(.PG_DRIVE_CN[g$main_drive]),
                      levels = c("四驱", "后驱", "前驱", "驱动未知"))
  d <- d |>
    dplyr::left_join(g[, c("peer_group", "body_f", "drive_f")], by = "peer_group")
  min_n <- res$summary$min_n
  mean_d <- mean(d$mean_dist)
  src_label <- if (!is.null(res$params$data_source)) res$params$data_source else "merged_cars"
  worst5 <- res$diagnostics |>
    dplyr::arrange(dplyr::desc(mean_cv)) |>
    dplyr::slice_head(n = 5) |>
    dplyr::pull(peer_group)
  drive_cols_cn <- c("四驱" = "#2E86AB", "后驱" = "#F18F01",
                     "前驱" = "#6A994E", "驱动未知" = "#999999")
  th <- ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = 5.8),
      panel.spacing.x = grid::unit(3, "pt"),
      strip.text = ggplot2::element_text(size = 8.5, face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = 11.5),
      plot.subtitle = ggplot2::element_text(size = 8.5, colour = "grey35")
    )
  p1 <- ggplot2::ggplot(g, ggplot2::aes(x = peer_group, y = n, fill = drive_f)) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::geom_hline(yintercept = min_n, linetype = "dashed",
                        colour = "#C73E1D", linewidth = 0.35) +
    ggplot2::facet_grid(. ~ body_f, scales = "free_x", space = "free_x",
                        labeller = ggplot2::labeller(body_f = ggplot2::as_labeller(.PG_BODY_CN))) +
    ggplot2::scale_fill_manual(values = drive_cols_cn, name = "主导驱动") +
    ggplot2::labs(
      title = "A. 各同级组规模（n）",
      subtitle = sprintf("共 %d 组；虚线 = min_n = %d；按 车身 × 驱动 分面；柱色 = 主导驱动", nrow(g), min_n),
      x = NULL, y = "组内样本量 n"
    ) + th
  p2 <- ggplot2::ggplot(d, ggplot2::aes(x = peer_group, y = mean_dist, fill = drive_f)) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = pmax(mean_dist - sd_dist, 0),
                                        ymax = mean_dist + sd_dist),
                           width = 0.28, linewidth = 0.22, colour = "grey25") +
    ggplot2::geom_hline(yintercept = mean_d, linetype = "dashed",
                        colour = "#C73E1D", linewidth = 0.35) +
    ggplot2::facet_grid(. ~ body_f, scales = "free_x", space = "free_x",
                        labeller = ggplot2::labeller(body_f = ggplot2::as_labeller(.PG_BODY_CN))) +
    ggplot2::scale_fill_manual(values = drive_cols_cn, name = "主导驱动") +
    ggplot2::labs(
      title = "B. 组内离散度：到类中心的平均 z 距离",
      subtitle = sprintf("误差线 = ±1 SD；虚线 = 全部组均值 %.2f；距离为 5 维方向统一 z 空间欧氏距离", mean_d),
      x = "同级组编号", y = "平均欧氏距离（z 空间）"
    ) + th
  patchwork::wrap_plots(p1, p2, ncol = 1, heights = c(1, 1)) +
    patchwork::plot_annotation(
      title = sprintf("同级分组：组规模与组内离散度（%d 组，n = %s）",
                      nrow(g), format(sum(g$n), big.mark = ",")),
      subtitle = "分组 = 车身 × 驱动 × 功率三分位带 × 重量三分位带；样本不足的单元先在同车身×同驱动层内相邻合并，薄层整层并入相邻组",
      caption = paste0(
        "数据：", src_label, "；组号↔组定义、合并记录见 peer_group_summary.csv / peer_group_merge_log.csv。",
        "mean_cv 最高的 5 组：", paste(worst5, collapse = "、"), "（组内最杂，详见 peer_group_diagnostics.csv）。"
      ),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 14),
        plot.subtitle = ggplot2::element_text(size = 9, colour = "grey35"),
        plot.caption = ggplot2::element_text(size = 7.8, colour = "grey45")
      )
    )
}

.pg_plot_own_positions <- function(res) {
  own <- res$own_positions
  own_bench <- own[own$is_benchmark, , drop = FALSE]
  bench_note <- if (nrow(own_bench) == 0L) {
    "自有 38 辆中无任何一辆成为本组标杆（全部组标杆均为外部车）→ 用外部标杆衡量自有车的可解释性较好。"
  } else {
    sprintf(
      "自有车中 %d 辆成为本组标杆：%s；其组内百分位分别为 %s（标杆 = 最接近类中心的典型车，并非最高分车）。",
      nrow(own_bench),
      paste(sprintf("%s（%s）", own_bench$Model, own_bench$peer_group), collapse = "、"),
      paste(sprintf("%.1f", own_bench$rel_pct), collapse = "、")
    )
  }
  own$cat_f <- factor(own$category,
                      levels = c("Performance_Car", "Supercar"),
                      labels = c("性能车 Performance_Car", "超级跑车 Supercar"))
  own$lab <- sprintf(
    "%s  |  %s · 第%d/%d · 指数 %.1f%s",
    own$Model, own$peer_group, own$rel_rank, own$peer_group_n, own$rel_index,
    ifelse(own$is_benchmark, "  ◆ 本组标杆", "")
  )
  own <- own[order(own$cat_f, own$rel_pct), , drop = FALSE]
  own$lab <- factor(own$lab, levels = own$lab)
  p <- ggplot2::ggplot(own, ggplot2::aes(x = rel_pct, y = lab, colour = cat_f)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = rel_pct, y = lab, yend = lab),
                          colour = "grey86", linewidth = 0.45) +
    ggplot2::geom_vline(xintercept = c(25, 50, 75), linetype = "dashed",
                        colour = "grey72", linewidth = 0.3) +
    ggplot2::geom_point(ggplot2::aes(shape = is_benchmark), size = 2.7, stroke = 0.9) +
    ggplot2::scale_shape_manual(
      values = c(`FALSE` = 16, `TRUE` = 18),
      labels = c(`FALSE` = "自有车", `TRUE` = "本组标杆（恰好为自有车）"),
      name = NULL
    ) +
    ggplot2::scale_colour_manual(
      values = c("性能车 Performance_Car" = "#2E86AB", "超级跑车 Supercar" = "#C73E1D"),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20),
                                expand = ggplot2::expansion(mult = c(0.01, 0.01))) +
    ggplot2::facet_grid(cat_f ~ ., scales = "free_y", space = "free_y") +
    ggplot2::labs(
      title = "自有 38 辆在各自同级组内的相对位置",
      subtitle = "x = 相对标杆综合指数 rel_index 的组内经验百分位（0–100，越大越好）；虚线 = 25 / 50 / 75 分位；◆ = 本组标杆（组内距类中心最近）",
      x = "组内百分位（0–100，越大越好）", y = NULL,
      caption = paste0(
        "rel_index = 100 × 几何平均(5 个方向统一比值)，100 = 与标杆持平；只在同组内有意义，不同组百分位不可直接比较。",
        "\n", bench_note,
        "\n完整数值见 peer_group_own_positions.csv；组内指数分布见 peer_group_relative_summary.csv。"
      )
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 6.6),
      strip.text = ggplot2::element_text(size = 8.8, face = "bold"),
      legend.position = "bottom",
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(size = 8.8, colour = "grey35"),
      plot.caption = ggplot2::element_text(size = 7.7, colour = "grey45", hjust = 0)
    )
  p
}

.pg_plot_benchmarks <- function(res) {
  bm <- res$benchmarks; g <- res$groups; d <- res$data
  metrics <- CFG$core_metrics
  bo <- .pg_body_order_by_n(g)
  ylevels <- rev(g$peer_group[order(match(g$main_body, bo), g$peer_group)])
  bm$main_body <- factor(g$main_body[match(bm$peer_group, g$peer_group)], levels = bo)
  d$main_body <- factor(g$main_body[match(d$peer_group, g$peer_group)], levels = bo)
  bm$y <- factor(bm$peer_group, levels = ylevels)
  d$y <- factor(d$peer_group, levels = ylevels)

  pct_cols <- paste0("bench_pct_", metrics)
  hl <- bm |>
    dplyr::select(peer_group, main_body, y, dplyr::all_of(pct_cols)) |>
    tidyr::pivot_longer(cols = dplyr::all_of(pct_cols), names_to = "metric", values_to = "pct") |>
    dplyr::mutate(metric = factor(sub("^bench_pct_", "", metric), levels = metrics))
  mlab <- c(hp = "功率 hp", torque = "扭矩 Nm", maxsp = "极速 km/h",
            spup = "零百 s（反向）", weight = "重量 kg（反向）")
  p_heat <- ggplot2::ggplot(hl, ggplot2::aes(x = metric, y = y, fill = pct)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.25) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f", pct)), size = 1.85, colour = "grey12") +
    ggplot2::scale_fill_gradient2(low = "#2E86AB", mid = "#F7F7F7", high = "#C73E1D",
                                  midpoint = 50, limits = c(0, 100),
                                  name = "组内百分位（越高越好）") +
    ggplot2::scale_x_discrete(labels = mlab) +
    ggplot2::facet_grid(main_body ~ ., scales = "free_y", space = "free_y",
                        labeller = ggplot2::labeller(main_body = ggplot2::as_labeller(.PG_BODY_CN))) +
    ggplot2::labs(
      title = "A. 标杆车在组内各指标分布中的位置",
      subtitle = "方向统一百分位（0–100，越高越好；50 ≈ 组内中位）；50 附近 = 标杆在该指标上居中，越极端 = 标杆在该指标偏强/偏弱",
      x = NULL, y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 6.0),
      axis.text.x = ggplot2::element_text(size = 7.8),
      strip.text.y = ggplot2::element_text(size = 8, face = "bold"),
      legend.position = "bottom",
      legend.key.width = grid::unit(1.3, "cm"),
      legend.key.height = grid::unit(0.28, "cm"),
      plot.title = ggplot2::element_text(face = "bold", size = 11.5),
      plot.subtitle = ggplot2::element_text(size = 8.2, colour = "grey35")
    )
  p_dist <- ggplot2::ggplot(d, ggplot2::aes(x = z_dist_to_centroid, y = y)) +
    ggplot2::geom_boxplot(ggplot2::aes(group = y), outlier.shape = NA,
                          width = 0.58, fill = "grey92", colour = "grey58",
                          linewidth = 0.24) +
    ggplot2::geom_point(data = bm, ggplot2::aes(x = dist_to_centroid, y = y),
                        shape = 18, colour = "#C73E1D", size = 2.3, inherit.aes = FALSE) +
    ggplot2::facet_grid(main_body ~ ., scales = "free_y", space = "free_y",
                        labeller = ggplot2::labeller(main_body = ggplot2::as_labeller(.PG_BODY_CN))) +
    ggplot2::labs(
      title = "B. 标杆车 vs 组内距离分布",
      subtitle = "箱 = 组内各车到类中心的 z 距离；箱内竖线 = 中位；★ = 标杆车（恒为组内最近）",
      x = "到类中心欧氏距离（5 维方向统一 z 空间）", y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      strip.text.y = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = 11.5),
      plot.subtitle = ggplot2::element_text(size = 8.2, colour = "grey35")
    )
  patchwork::wrap_plots(p_heat, p_dist, nrow = 1, widths = c(1.05, 1)) +
    patchwork::plot_annotation(
      title = if (sum(bm$benchmark_is_own) == 0L) {
        sprintf("标杆车与组内分布（%d 组；全部标杆均为外部车，自有车未被选为标杆）", nrow(bm))
      } else {
        sprintf("标杆车与组内分布（%d 组；其中 %d 组标杆为自有车）",
                nrow(bm), sum(bm$benchmark_is_own))
      },
      subtitle = "标杆 = 组内 5 核心指标方向统一 z 空间中距类中心（组均值）最近的车；因此按定义恒为组内最近者，但其各指标未必都在中位",
      caption = "图中 y 轴为组号（PGxx），组定义见 peer_group_summary.csv；距离、百分位与中位差距见 peer_group_benchmarks.csv。反向指标（spup、weight）的百分位已按「越小越好」统一。",
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 14),
        plot.subtitle = ggplot2::element_text(size = 9, colour = "grey35"),
        plot.caption = ggplot2::element_text(size = 7.8, colour = "grey45")
      )
    )
}

# ---------------------------------------------------------------------
# 14. 导出
# ---------------------------------------------------------------------
.pg_flat_kv <- function(s) {
  nm <- names(s)
  val <- vapply(nm, function(k) {
    v <- s[[k]]
    if (is.null(v) || length(v) == 0L) return("")
    if (is.list(v)) {
      return(paste(names(v), vapply(v, function(z) format(z, digits = 6), character(1)),
                   sep = "=", collapse = "; "))
    }
    paste(format(v, digits = 6, trim = TRUE), collapse = "; ")
  }, character(1))
  tibble::tibble(metric = nm, value = unname(val))
}

export_peer_groups <- function(res,
                               output_dir = CFG$paths$tables,
                               figures_dir = CFG$paths$figures,
                               dpi = 150,
                               write_figures = TRUE,
                               verbose = TRUE) {
  if (!is.list(res) || is.null(res$groups) || is.null(res$benchmarks) ||
      is.null(res$relative)) {
    stop("export_peer_groups() 需要 run_peer_groups() 的完整返回值。", call. = FALSE)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character(0)
  wr <- function(df, name) {
    p <- file.path(output_dir, name)
    readr::write_csv(df, p, na = "")
    files <<- c(files, p)
    if (verbose) .log("  + ", name, "（", nrow(df), " 行 × ", ncol(df), " 列）")
    invisible(p)
  }
  metrics <- CFG$core_metrics
  bm <- res$benchmarks
  g <- res$groups
  d <- res$data
  rel <- res$relative

  # 1) 成员分配（含 rel_index / 排名 / 百分位，便于下游直接消费）
  asg <- d |>
    dplyr::left_join(
      rel |>
        dplyr::select(Model, peer_group, peer_group_n,
                      rel_index, rel_rank, rel_pct),
      by = c("Model", "peer_group")
    ) |>
    dplyr::select(dplyr::any_of(c(
      "Model", "car_id", "source", "is_own", "manufacturer", "brand",
      "model", "model_family", "year", "body_style", "drivetrain", "form",
      "body", "drive", "hp", "torque", "maxsp", "spup", "weight",
      "hp_band", "wt_band", "peer_group", "group_label", "peer_group_n",
      "z_dist_to_centroid", "centroid_rank", "is_benchmark",
      "rel_index", "rel_rank", "rel_pct", "category", "level",
      paste0("z_", metrics)
    ))) |>
    dplyr::arrange(peer_group, centroid_rank, Model)
  wr(asg, "peer_group_assignments.csv")

  # 2) 切点
  cuts_tbl <- dplyr::bind_rows(
    tibble::tibble(
      dimension = "hp", label = "最大功率", unit = "hp", direction = "higher",
      band_index = seq_len(.PG_BANDS_K), band_label = .PG_HP_LABELS,
      lower = res$cuts$hp$lower, upper = res$cuts$hp$upper,
      n = as.integer(res$cuts$hp$n), share = round(res$cuts$hp$share, 4)
    ),
    tibble::tibble(
      dimension = "weight", label = "整备质量", unit = "kg", direction = "lower",
      band_index = seq_len(.PG_BANDS_K), band_label = .PG_WT_LABELS,
      lower = res$cuts$weight$lower, upper = res$cuts$weight$upper,
      n = as.integer(res$cuts$weight$n), share = round(res$cuts$weight$share, 4)
    )
  ) |>
    dplyr::mutate(interval = dplyr::if_else(band_index == 1L, "(-Inf, upper]", "(lower, upper]"),
                  method = "empirical quantile (type=7), terciles")
  wr(cuts_tbl, "peer_group_cuts.csv")
  wr(res$cut_candidates, "peer_group_cut_candidates.csv")
  wr(res$merge_log, "peer_group_merge_log.csv")

  # 3) 组汇总 / 诊断 / 方差分解
  wr(g, "peer_group_summary.csv")
  wr(res$diagnostics, "peer_group_diagnostics.csv")
  wr(.pg_flat_kv(res$summary), "peer_group_overall_diagnostics.csv")
  wr(res$variance_decomp, "peer_group_variance_decomposition.csv")

  # 4) 品牌 / 年份覆盖（长表）
  bc <- d |>
    dplyr::count(peer_group, brand, name = "n") |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(peer_group_n = sum(n), share = round(n / peer_group_n, 4)) |>
    dplyr::ungroup() |>
    dplyr::arrange(peer_group, dplyr::desc(n), brand)
  wr(bc, "peer_group_brand_coverage.csv")
  yc <- d |>
    dplyr::filter(!is.na(year)) |>
    dplyr::count(peer_group, year, name = "n") |>
    dplyr::group_by(peer_group) |>
    dplyr::mutate(peer_group_n = sum(n), share = round(n / peer_group_n, 4)) |>
    dplyr::ungroup() |>
    dplyr::arrange(peer_group, year)
  wr(yc, "peer_group_year_coverage.csv")

  # 5) 标杆车 + 长表（便于报告/画图）
  wr(bm, "peer_group_benchmarks.csv")
  bm_long <- dplyr::bind_rows(lapply(metrics, function(m) {
    tibble::tibble(
      peer_group = bm$peer_group, group_label = bm$group_label,
      benchmark_model = bm$benchmark_model,
      benchmark_is_own = bm$benchmark_is_own, n = bm$n,
      metric = m,
      benchmark_value = bm[[paste0("bench_", m)]],
      group_median = bm[[paste0("group_median_", m)]],
      gap_abs = bm[[paste0("gap_", m, "_abs")]],
      gap_pct = bm[[paste0("gap_", m, "_pct")]],
      benchmark_group_pct = bm[[paste0("bench_pct_", m)]],
      benchmark_z = bm[[paste0("bench_z_", m)]]
    )
  })) |>
    dplyr::arrange(match(peer_group, bm$peer_group), match(metric, metrics))
  wr(bm_long, "peer_group_benchmark_metrics.csv")

  # 6) 小众候选
  wr(res$niche_candidates, "peer_group_niche_candidates.csv")
  wr(res$niche_rule, "peer_group_niche_rule.csv")

  # 7) 相对标杆
  wr(rel, "peer_group_relative.csv")
  wr(res$relative_summary, "peer_group_relative_summary.csv")
  wr(res$own_positions, "peer_group_own_positions.csv")

  # 8) 指数定义
  idx <- res$index_def
  def_tbl <- tibble::tibble(
    field = c("name", "formula", "weights", "weight_basis", "weight_rationale",
              "direction", "range", "benchmark_value", "arithmetic_sensitivity",
              "relation_to_main_score", paste0("note_", seq_along(idx$notes))),
    value = c(
      idx$name, idx$formula,
      paste(names(idx$weights), sprintf("%.4f", as.numeric(idx$weights)), sep = "=", collapse = "; "),
      idx$weight_basis, idx$weight_rationale, idx$direction, idx$range,
      as.character(idx$benchmark_value), idx$arithmetic_sensitivity,
      idx$relation_to_main_score, idx$notes
    )
  )
  wr(def_tbl, "peer_group_index_definition.csv")
  wr(idx$components, "peer_group_index_components.csv")

  # 9) 概览（单行宽表）
  s <- res$summary
  ov <- tibble::tibble(
    n_input = s$n_input, n_grouped = s$n_grouped, n_excluded = s$n_excluded,
    n_own = s$n_own, n_groups = s$n_groups, min_n = s$min_n,
    min_group_size = s$min_group_size, median_group_size = s$median_group_size,
    max_group_size = s$max_group_size,
    hp_cutpoints = paste(sprintf("%.1f", s$hp_cutpoints), collapse = " | "),
    wt_cutpoints = paste(sprintf("%.1f", s$wt_cutpoints), collapse = " | "),
    silhouette_mean = s$silhouette_mean, eta2_total = s$eta2_total,
    mean_within_dist = s$mean_within_dist,
    n_seed_cells = s$n_seed_cells,
    n_seed_cells_below_min_n = s$n_seed_cells_below_min_n,
    n_strata = s$n_strata, n_small_strata = s$n_small_strata,
    n_band_merges = s$n_band_merges, n_stratum_merges = s$n_stratum_merges,
    n_benchmark_own = s$n_benchmark_own,
    n_niche_candidates = s$n_niche_candidates,
    rel_index_min = s$rel_index_min, rel_index_median = s$rel_index_median,
    rel_index_max = s$rel_index_max,
    data_source = if (!is.null(res$params$data_source)) res$params$data_source else s$data_source
  )
  wr(ov, "peer_group_overview.csv")

  # 10) 冒烟测试
  checks <- if (!is.null(res$checks)) res$checks else check_peer_groups(res, verbose = FALSE)
  wr(checks, "peer_group_smoke_checks.csv")

  # 11) 图（最多 3 张）
  if (isTRUE(write_figures)) {
    for (p in c("cluster", "patchwork")) {
      if (!requireNamespace(p, quietly = TRUE)) stop("缺少 R 包：", p, call. = FALSE)
    }
    figs <- c(
      "peer_group_sizes_dispersion.png" = .pg_plot_sizes_dispersion(res),
      "peer_group_own_positions.png" = .pg_plot_own_positions(res),
      "peer_group_benchmarks.png" = .pg_plot_benchmarks(res)
    )
    for (nm in names(figs)) {
      fp <- file.path(figures_dir, nm)
      ggplot2::ggsave(fp, plot = figs[[nm]], width = if (nm == "peer_group_sizes_dispersion.png") 20 else if (nm == "peer_group_own_positions.png") 13.5 else 17,
                      height = if (nm == "peer_group_sizes_dispersion.png") 11.5 else if (nm == "peer_group_own_positions.png") 12 else 14,
                      dpi = dpi, bg = "white", limitsize = FALSE)
      files <- c(files, fp)
      if (verbose) .log("  + 图 ", nm)
    }
  }
  if (verbose) {
    .log("export_peer_groups 完成：", length(files), " 个文件（表 + 图）")
  }
  invisible(files)
}

# ---------------------------------------------------------------------
# 15. 主入口：Rscript R/17_peer_groups.R
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  .log("========== 17_peer_groups.R：同级分组 + 标杆车 + 相对标杆指数 ==========")
  res <- run_peer_groups(NULL, min_n = .PG_MIN_N_DEFAULT, verbose = TRUE)
  files <- export_peer_groups(res, verbose = TRUE)
  cat("\n================ 同级分组摘要 ================\n")
  cat("数据来源：", res$summary$data_source, "\n")
  cat("分组样本：n =", res$summary$n_grouped, "；自有", res$summary$n_own,
      "；剔除", res$summary$n_excluded, "\n")
  cat("切点：hp =", paste(round(res$cuts$hp$cutpoints, 1), collapse = " / "),
      "hp；weight =", paste(round(res$cuts$weight$cutpoints, 1), collapse = " / "), "kg\n")
  cat("组数：", res$summary$n_groups, "；规模", res$summary$min_group_size, "–",
      res$summary$max_group_size, "（中位", res$summary$median_group_size, "）\n")
  cat("silhouette =", sprintf("%.3f", res$summary$silhouette_mean),
      "；eta2 =", sprintf("%.3f", res$summary$eta2_total),
      "；组内平均 z 距离 =", sprintf("%.2f", res$summary$mean_within_dist), "\n")
  cat("合并：", res$summary$n_band_merges, " 次 band；", res$summary$n_stratum_merges,
      " 次 stratum；受 band 合并影响组数 =", res$summary$n_groups_band_merged, "\n")
  cat("标杆：", nrow(res$benchmarks), " 组各 1 辆；自有车为标杆 =",
      res$summary$n_benchmark_own, "（",
      paste(res$benchmarks$peer_group[res$benchmarks$benchmark_is_own], collapse = ", "), "）\n")
  cat("自有 38 辆所在组数：", res$summary$n_groups_own, "\n")
  cat("相对标杆指数：范围", sprintf("%.1f–%.1f", res$summary$rel_index_min, res$summary$rel_index_max),
      "；中位", res$summary$rel_index_median, "\n")
  cat("冒烟测试：", sum(res$checks$pass), "/", nrow(res$checks), " 通过\n")
  cat("输出文件：\n", paste0("  ", files, collapse = "\n"), "\n")
}
