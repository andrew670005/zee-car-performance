# =====================================================================
# 15_weight_simulator.R — 交互式权重模拟器（离线单文件 HTML）
# ---------------------------------------------------------------------
# 目标：让用户自己拖动 5 个核心指标的权重，实时看到 38 辆车的综合分与排名变化。
#
# 设计要点：
#   1. 纯原生 JavaScript + 内嵌 JSON，单文件离线可用（无 CDN / 无外部资源）；
#   2. 排名图用原生 SVG 自绘（非 plotly），避免 3–4 MB 的 widget 依赖；
#   3. 38 × 5 百分位矩阵按 score_tbl 行序（车型）对齐后嵌入；JS 端实时做
#      score = P %*% w、w = raw / sum(raw)、rank = rank(-score, ties.method = "min")；
#   4. 正确性：R 端预计算 3 组已知权重 + 20 组随机权重的期望分数写入 HTML，
#      页面加载后由 JS 用同一套逻辑重算并逐项比对（容差 1e-9）；
#      R 端若找到 Chrome/Edge，则用无头浏览器真正执行页面 JS 并回读结果；
#      找不到浏览器时退化为内置自检 + R 端核对（不依赖 V8）。
#
# 重要：attr(score_tbl, "percentile_matrix") 保持**原始 cars 行序**，而
#       score_tbl 已按 rank 排序，两者行不对应（项目 2026-12-25 已确认并修复：
#       03_scoring.R 提供 aligned_percentile_matrix()）。本模块一律使用
#       按 score_tbl 行序对齐的百分位矩阵（优先 aligned_percentile_matrix()）。
#
# 对外接口：
#   build_weight_simulator(score_tbl, out = ..., verbose = TRUE)
#     -> list(path, size_bytes, checks, ...)
#   run_weight_simulator_checks(sim, verbose = TRUE, run_js = TRUE)
#     -> list(ok, checks, structure, data, selfcheck, js, ...)
#
# 典型用法：
#   source("R/00_config.R"); source("R/01_data.R"); source("R/02_external.R"); source("R/03_scoring.R")
#   st <- compute_scores(load_our_cars(verbose = FALSE))
#   source("R/15_weight_simulator.R")
#   sim <- build_weight_simulator(st)
#   sim$checks$ok                   # TRUE
#   sim$checks$js$max_abs_diff      # R ↔ JS 最大绝对误差（应 < 1e-9）
#   run_weight_simulator_checks(sim)  # 重新校验并返回 checks
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---------------------------------------------------------------------
# 0. 小工具
# ---------------------------------------------------------------------
.wtsim_stop <- function(...) stop(paste0(...), call. = FALSE)

.wtsim_or <- function(a, b) {
  if (is.null(a) || length(a) == 0L || all(is.na(a))) b else a
}

.wtsim_max_abs <- function(a, b) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b) || length(a) == 0L) return(NA_real_)
  d <- abs(a - b)
  if (all(is.na(d))) return(NA_real_)
  max(d, na.rm = TRUE)
}

.wtsim_ensure_cfg <- function() {
  if (!exists("CFG", inherits = TRUE)) {
    .wtsim_stop("未找到 CFG：请先 source('R/00_config.R')。")
  }
  invisible(TRUE)
}

.wtsim_ensure_scoring <- function() {
  needed <- c("aligned_percentile_matrix", "score_weighted", "weights_equal",
              "weights_entropy", "weights_critic", "weights_ahp")
  missing <- needed[!vapply(needed, exists, logical(1), mode = "function")]
  if (length(missing) == 0L) return(invisible(TRUE))
  f <- file.path(CFG$root, "R", "03_scoring.R")
  if (!file.exists(f)) .wtsim_stop("缺少 R/03_scoring.R，无法加载评分函数。")
  source(f, local = FALSE)
  missing <- needed[!vapply(needed, exists, logical(1), mode = "function")]
  if (length(missing) > 0L) {
    .wtsim_stop("03_scoring.R 缺少函数：", paste(missing, collapse = ", "))
  }
  invisible(TRUE)
}

# ---------------------------------------------------------------------
# 1. 指标 / 分级元数据
# ---------------------------------------------------------------------
.wtsim_metric_meta <- function(metrics) {
  idx <- match(metrics, CFG$metrics$var)
  if (anyNA(idx)) .wtsim_stop("CFG$metrics 未注册指标：", paste(metrics[is.na(idx)], collapse = ", "))
  m <- CFG$metrics[idx, , drop = FALSE]
  ui_labels <- c(hp = "最大功率", torque = "最大扭矩", maxsp = "最高车速",
                 spup = "0–100 km/h 加速", weight = "整备质量")
  ui_units  <- c(hp = "hp", torque = "N·m", maxsp = "km/h", spup = "s", weight = "kg")
  shorts    <- c(hp = "功率", torque = "扭矩", maxsp = "极速", spup = "加速", weight = "质量")
  pal <- as.character(CFG$theme$palette)
  cols <- unname(pal[seq_along(metrics)])
  cols[is.na(cols)] <- "#64748b"
  dirs <- as.character(m$direction)
  data.frame(
    key       = metrics,
    label     = ifelse(metrics %in% names(ui_labels), unname(ui_labels[metrics]), as.character(m$label)),
    label_full = as.character(m$label),
    short     = ifelse(metrics %in% names(shorts), unname(shorts[metrics]), metrics),
    unit      = ifelse(metrics %in% names(ui_units), unname(ui_units[metrics]), as.character(m$unit)),
    direction = dirs,
    dir_text  = ifelse(dirs == "lower", "越小越好", "越大越好"),
    color     = cols,
    stringsAsFactors = FALSE
  )
}

.wtsim_grade_meta <- function() {
  labs <- as.character(CFG$grade$labels)
  cols <- CFG$grade$colors
  cn <- CFG$grade$labels_cn
  if (is.null(names(cols))) names(cols) <- labs
  data.frame(
    key      = labs,
    label    = labs,
    label_cn = if (!is.null(cn)) as.character(cn)[match(labs, labs)] else labs,
    color    = unname(cols[labs]),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------
# 2. 取得按车型对齐的百分位矩阵
# ---------------------------------------------------------------------
# 优先：aligned_percentile_matrix(score_tbl)（03_scoring.R，2026-12-25 新增）
# 其次：score_tbl 自带的 pct_* 列（同样按车型对齐）
# 最后：attr(percentile_matrix) + percentile_matrix_order（重排）
.wtsim_aligned_pct <- function(score_tbl, metrics) {
  st <- as.data.frame(score_tbl, stringsAsFactors = FALSE)
  pct_cols <- paste0("pct_", metrics)
  P <- NULL
  source <- NA_character_

  if (exists("aligned_percentile_matrix", mode = "function")) {
    tmp <- tryCatch(aligned_percentile_matrix(score_tbl), error = function(e) NULL)
    if (!is.null(tmp)) {
      tmp <- as.data.frame(tmp)
      if (all(pct_cols %in% names(tmp))) {
        P <- as.matrix(tmp[, pct_cols, drop = FALSE])
        source <- "aligned_percentile_matrix(score_tbl) — pct_* 列（按 score_tbl 行序）"
      } else if (all(metrics %in% names(tmp))) {
        P <- as.matrix(tmp[, metrics, drop = FALSE])
        source <- "aligned_percentile_matrix(score_tbl) — 指标列（按 score_tbl 行序）"
      }
    }
  }
  if (is.null(P) && all(pct_cols %in% names(st))) {
    P <- as.matrix(st[, pct_cols, drop = FALSE])
    source <- "score_tbl 的 pct_* 列（按车型对齐）"
  }
  if (is.null(P)) {
    Pa <- attr(score_tbl, "percentile_matrix")
    ord <- attr(score_tbl, "percentile_matrix_order")
    if (!is.null(Pa) && !is.null(ord) && all(metrics %in% colnames(Pa))) {
      idx <- match(as.character(st$Model), as.character(ord))
      if (!anyNA(idx) && length(idx) == nrow(st)) {
        P <- as.matrix(Pa)[idx, metrics, drop = FALSE]
        source <- "attr(percentile_matrix) + percentile_matrix_order（重排为 score_tbl 行序）"
      }
    }
  }
  if (is.null(P)) {
    .wtsim_stop("无法获得按车型对齐的百分位矩阵：score_tbl 缺少 pct_* 列，且 aligned_percentile_matrix() 不可用。")
  }

  storage.mode(P) <- "double"
  colnames(P) <- metrics
  if (anyNA(P)) .wtsim_stop("百分位矩阵存在缺失值（NA），无法进行权重模拟。")
  if (any(!is.finite(P))) .wtsim_stop("百分位矩阵存在非有限值。")
  if (any(P < -1e-8 | P > 100 + 1e-8)) warning("百分位矩阵存在 0–100 范围外的值。", call. = FALSE)
  list(P = P, source = source)
}

# ---------------------------------------------------------------------
# 3. 解析 5 套权重（等权 / 熵权 / CRITIC / AHP / 当前集成权重）
# ---------------------------------------------------------------------
# 优先读 attr(score_tbl, "weights")$by_method 与 $weights（保留与评分口径一致）；
# 若 score_tbl 来自 CSV（无属性），用同样的方法从原始指标列重算：
#   entropy / critic 在 min-max 归一化矩阵上计算（项目 .weight_basis() 默认口径），
#   AHP 用固定判断矩阵；集成权重 = 四法平均。
.wtsim_resolve_weights <- function(st, metrics, P, attrs, verbose = TRUE) {
  L <- length(metrics)
  equal <- stats::setNames(rep(1 / L, L), metrics)
  methods <- list(equal = equal)

  bm <- NULL
  if (is.list(attrs$weights) && is.data.frame(attrs$weights$by_method)) {
    bm <- as.data.frame(attrs$weights$by_method, stringsAsFactors = FALSE)
    if (!"method" %in% names(bm) || !all(metrics %in% names(bm))) bm <- NULL
    if (!is.null(bm)) bm$method <- as.character(bm$method)
  }

  # ---- 备用：由原始值重算 entropy / critic / ahp ----
  basis_used <- "minmax"
  can_raw <- all(metrics %in% names(st)) &&
    all(vapply(st[, metrics, drop = FALSE], is.numeric, logical(1)))
  if (can_raw) {
    X <- as.matrix(st[, metrics, drop = FALSE])
    storage.mode(X) <- "double"
    for (m in metrics) {
      if (as.character(CFG$metrics$direction[match(m, CFG$metrics$var)]) == "lower") X[, m] <- -X[, m]
    }
    for (j in seq_len(L)) {
      z <- X[, j]
      lo <- min(z, na.rm = TRUE); hi <- max(z, na.rm = TRUE)
      X[, j] <- if (is.finite(hi - lo) && hi > lo) 100 * (z - lo) / (hi - lo) else rep(50, length(z))
    }
    Wbasis <- as.data.frame(X)
  } else {
    Wbasis <- as.data.frame(P)
    basis_used <- "percentile"
  }

  computed <- list()
  computed$entropy <- tryCatch(
    stats::setNames(as.numeric(weights_entropy(Wbasis)[metrics]), metrics),
    error = function(e) equal
  )
  computed$critic <- tryCatch(
    suppressWarnings(stats::setNames(as.numeric(weights_critic(Wbasis)[metrics]), metrics)),
    error = function(e) equal
  )
  ahp_vec <- tryCatch(weights_ahp(metrics, verbose = FALSE), error = function(e) NULL)
  computed$ahp <- if (!is.null(ahp_vec)) stats::setNames(as.numeric(ahp_vec[metrics]), metrics) else equal
  ahp_cr <- if (!is.null(ahp_vec)) attr(ahp_vec, "CR") else NA_real_

  # 优先用 attr 中的 by_method（当前集成权重就是这四行的平均）
  for (nm in c("entropy", "critic", "ahp")) {
    ww <- NULL
    if (!is.null(bm)) {
      r <- bm[bm$method == nm, , drop = FALSE]
      if (nrow(r) == 1L) ww <- as.numeric(r[1, metrics])
    }
    if (is.null(ww) || anyNA(ww) || !all(is.finite(ww)) || sum(ww) <= 0) ww <- computed[[nm]]
    methods[[nm]] <- stats::setNames(as.numeric(ww) / sum(ww), metrics)
  }
  if (!is.null(bm)) {
    r <- bm[bm$method == "equal", , drop = FALSE]
    if (nrow(r) == 1L) {
      ww <- as.numeric(r[1, metrics])
      if (all(is.finite(ww)) && sum(ww) > 0) methods$equal <- stats::setNames(as.numeric(ww) / sum(ww), metrics)
    }
  }

  # ---- 当前集成权重 ----
  w_ens <- NULL
  ens_source <- NA_character_
  if (is.list(attrs$weights) && !is.null(attrs$weights$weights)) {
    ww <- attrs$weights$weights
    if (length(ww) == L) {
      if (!is.null(names(ww)) && all(metrics %in% names(ww))) ww <- ww[metrics]
      else if (is.null(names(ww))) names(ww) <- metrics
      else ww <- NULL
      if (!is.null(ww) && all(is.finite(as.numeric(ww))) && sum(as.numeric(ww)) > 0) {
        w_ens <- stats::setNames(as.numeric(ww) / sum(as.numeric(ww)), metrics)
        ens_source <- "attr(score_tbl, 'weights')$weights"
      }
    }
  }
  if (is.null(w_ens)) {
    w_ens <- stats::setNames(as.numeric(colMeans(do.call(rbind, methods[c("equal", "entropy", "critic", "ahp")]))[metrics]), metrics)
    w_ens <- stats::setNames(as.numeric(w_ens) / sum(w_ens), metrics)
    ens_source <- "四法平均（由数据重算，未读取 attr）"
  }
  methods$ensemble <- w_ens

  basis_attr <- if (is.list(attrs$weights) && !is.null(attrs$weights$basis)) as.character(attrs$weights$basis)[1] else NA_character_
  if (!is.na(basis_attr) && nzchar(basis_attr)) basis_used <- basis_attr

  list(methods = methods, ensemble = w_ens, by_method = bm,
       ensemble_source = ens_source, basis = basis_used,
       ahp_cr = .wtsim_or(ahp_cr, if (is.list(attrs$weights)) attrs$weights$ahp_CR else NA_real_),
       used_attr_methods = !is.null(bm))
}

# ---------------------------------------------------------------------
# 4. 准备：对齐矩阵、权重、基准、自检用例
# ---------------------------------------------------------------------
.wtsim_prepare <- function(score_tbl, verbose = TRUE) {
  .wtsim_ensure_cfg()
  .wtsim_ensure_scoring()

  if (!is.data.frame(score_tbl) || nrow(score_tbl) < 1L) .wtsim_stop("score_tbl 必须是非空数据框。")
  metrics <- as.character(CFG$core_metrics)
  if (length(metrics) != 5L) .wtsim_stop("CFG$core_metrics 应为 5 个指标。")

  st <- as.data.frame(score_tbl, stringsAsFactors = FALSE)
  if (!"Model" %in% names(st)) .wtsim_stop("score_tbl 缺少 Model 列。")
  st$Model <- as.character(st$Model)
  if (anyNA(st$Model) || any(!nzchar(st$Model))) .wtsim_stop("score_tbl 的 Model 存在缺失/空值。")
  if (anyDuplicated(st$Model)) warning("score_tbl 存在重复车型名（模拟器仍按行处理）。", call. = FALSE)

  attrs <- list(
    weights               = attr(score_tbl, "weights"),
    percentile_matrix     = attr(score_tbl, "percentile_matrix"),
    percentile_matrix_order = attr(score_tbl, "percentile_matrix_order")
  )

  P_info <- .wtsim_aligned_pct(score_tbl, metrics)
  P <- P_info$P
  n <- nrow(P)
  if (nrow(st) != n) .wtsim_stop("车型数与百分位矩阵行数不一致。")

  # ---- attr percentile_matrix 对齐核对（只读，仅记录，不参与计算） ----
  attr_p_diff <- NA_real_
  attr_order_present <- FALSE
  if (!is.null(attrs$percentile_matrix) && !is.null(attrs$percentile_matrix_order) &&
      all(metrics %in% colnames(attrs$percentile_matrix))) {
    attr_order_present <- TRUE
    idx <- match(st$Model, as.character(attrs$percentile_matrix_order))
    if (!anyNA(idx) && length(idx) == n) {
      Pa <- as.matrix(attrs$percentile_matrix)[idx, metrics, drop = FALSE]
      storage.mode(Pa) <- "double"
      attr_p_diff <- .wtsim_max_abs(Pa, P)
    }
  }

  W <- .wtsim_resolve_weights(st, metrics, P, attrs, verbose = verbose)
  methods <- W$methods
  w_ens <- W$ensemble

  # ---- 基准分 / 排名（用对齐矩阵 + 集成权重重算，保证 JS 可复现） ----
  s0 <- as.numeric(score_weighted(as.data.frame(P), w_ens))
  base_ranks <- as.integer(rank(-s0, ties.method = "min"))
  se <- as.numeric(score_weighted(as.data.frame(P), methods$equal))
  se_ranks <- as.integer(rank(-se, ties.method = "min"))

  # ---- 与 score_tbl 的既有列核对（若存在） ----
  tbl_score_diff <- if ("score" %in% names(st)) .wtsim_max_abs(st$score, s0) else NA_real_
  tbl_rank_same <- if ("rank" %in% names(st)) identical(base_ranks, as.integer(st$rank)) else NA
  se_tbl_diff <- if ("s_equal" %in% names(st)) .wtsim_max_abs(st$s_equal, se) else NA_real_
  se_tbl_rank_same <- if ("s_equal" %in% names(st)) {
    identical(se_ranks, as.integer(rank(-as.numeric(st$s_equal), ties.method = "min")))
  } else NA
  if (isTRUE(!is.na(tbl_score_diff) && tbl_score_diff > 1e-6)) {
    warning(sprintf("基准分与 score_tbl$score 不一致：最大差 %.3g（模拟器仍按 P %%*%% w 重算）。", tbl_score_diff), call. = FALSE)
  }
  if (isTRUE(!is.na(tbl_rank_same) && !tbl_rank_same)) {
    warning("基准排名与 score_tbl$rank 不一致（模拟器仍按 rank(-score, ties.method='min') 重算）。", call. = FALSE)
  }

  # ---- level / grade ----
  if (!"level" %in% names(st)) st$level <- "—"
  st$level <- as.character(st$level)
  st$level[is.na(st$level) | !nzchar(st$level)] <- "—"

  gl <- as.character(CFG$grade$labels)
  grade <- if ("grade" %in% names(st)) as.character(st$grade) else rep(NA_character_, n)
  bad_grade <- is.na(grade) | !(grade %in% gl)
  if (any(bad_grade)) {
    rr <- rank(s0, ties.method = "first")
    q <- cut(rr, breaks = c(0, n / 3, 2 * n / 3, n), labels = gl, include.lowest = TRUE)
    grade[bad_grade] <- as.character(q)[bad_grade]
    if (verbose) .log("部分 grade 缺失/未知，已按基准综合分三分位回退分级。")
  }
  st$grade <- grade

  # ---- 自检用例（R 端期望值；JS 端用同一矩阵重算比对） ----
  known_specs <- list(
    list(id = "equal",    name = "等权（各 20%）",              weights = methods$equal),
    list(id = "ensemble", name = "当前集成权重",                weights = w_ens),
    list(id = "custom",   name = "自定义示例（加速主导）",      weights = stats::setNames(c(0.05, 0.05, 0.05, 0.70, 0.15), metrics))
  )
  make_case <- function(spec) {
    ww <- as.numeric(spec$weights[metrics])
    ww <- ww / sum(ww)
    ss <- as.numeric(score_weighted(as.data.frame(P), stats::setNames(ww, metrics)))
    rr <- as.integer(rank(-ss, ties.method = "min"))
    list(id = spec$id, name = spec$name, weights = unname(ww), scores = unname(ss), ranks = unname(rr))
  }
  known <- lapply(known_specs, make_case)

  # 20 组随机权重（固定种子，可复现；不污染全局 RNG 状态）
  seed <- as.integer(CFG$seed) + 15L
  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv)
    } else {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  random <- vector("list", 20L)
  for (k in seq_len(20L)) {
    raw <- stats::runif(5L, 0.02, 1)
    ww <- raw / sum(raw)
    ss <- as.numeric(score_weighted(as.data.frame(P), stats::setNames(ww, metrics)))
    rr <- as.integer(rank(-ss, ties.method = "min"))
    random[[k]] <- list(id = sprintf("random_%02d", k), weights = unname(ww),
                        scores = unname(ss), ranks = unname(rr))
  }
  selfcheck <- list(
    tolerance = 1e-9,
    known = known,
    random = list(seed = seed, cases = random)
  )

  meta_df <- .wtsim_metric_meta(metrics)
  grades_df <- .wtsim_grade_meta()

  integrity <- list(
    pct_source = P_info$source,
    attr_p_order_present = attr_order_present,
    attr_p_aligned_max_diff = attr_p_diff,
    weights_source = W$ensemble_source,
    weights_basis = W$basis,
    used_attr_methods = W$used_attr_methods,
    baseline_vs_score_tbl_max_diff = tbl_score_diff,
    baseline_vs_score_tbl_rank_identical = tbl_rank_same,
    equal_vs_s_equal_max_diff = se_tbl_diff,
    equal_ranks_vs_s_equal_identical = se_tbl_rank_same
  )

  list(
    st = st, P = P, metrics = metrics, meta_df = meta_df, grades_df = grades_df,
    methods = methods, w_ens = w_ens, W = W,
    baseline = list(weights = w_ens, scores = s0, ranks = base_ranks),
    equal = list(scores = se, ranks = se_ranks),
    selfcheck = selfcheck, integrity = integrity, n = n
  )
}

# ---------------------------------------------------------------------
# 5. 组装内嵌 JSON
# ---------------------------------------------------------------------
.wtsim_payload <- function(prep, verbose = TRUE) {
  st <- prep$st; P <- prep$P; metrics <- prep$metrics
  mm <- prep$meta_df; grades <- prep$grades_df
  s0 <- prep$baseline$scores; base_ranks <- prep$baseline$ranks
  methods <- prep$methods; w_ens <- prep$w_ens
  seed <- prep$selfcheck$random$seed

  ahp_sub <- if (length(prep$W$ahp_cr) == 1L && is.finite(prep$W$ahp_cr)) {
    sprintf("AHP 判断矩阵 · CR %.3f", prep$W$ahp_cr)
  } else "AHP 判断矩阵"

  presets <- list(
    list(key = "equal",    label = "等权",         sub = "各指标 20%",              weights = unname(as.numeric(methods$equal))),
    list(key = "entropy",  label = "熵权",         sub = "按信息熵赋权",            weights = unname(as.numeric(methods$entropy))),
    list(key = "critic",   label = "CRITIC",       sub = "对比强度 × 冲突性",        weights = unname(as.numeric(methods$critic))),
    list(key = "ahp",      label = "AHP",          sub = ahp_sub,                    weights = unname(as.numeric(methods$ahp))),
    list(key = "ensemble", label = "当前集成权重", sub = "四法平均 · 当前基准",      weights = unname(as.numeric(w_ens)))
  )

  cars <- lapply(seq_len(prep$n), function(i) {
    list(id = i - 1L, model = st$Model[i], level = as.character(st$level[i]),
         grade = st$grade[i], pct = unname(as.numeric(P[i, ])),
         baseRank = unname(as.integer(base_ranks[i])), baseScore = unname(as.numeric(s0[i])))
  })

  meta <- list(
    app = "zee-weight-simulator",
    title = "交互式权重模拟器",
    subtitle = "拖动 5 个核心指标权重，实时重算 38 辆车的综合分与排名。",
    n_cars = prep$n,
    n_metrics = length(metrics),
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    r_version = as.character(getRversion()),
    script = "R/15_weight_simulator.R",
    weight_basis = prep$W$basis,
    ahp_cr = prep$W$ahp_cr,
    tolerance = 1e-9,
    metrics = lapply(seq_len(nrow(mm)), function(i) {
      list(key = mm$key[i], label = mm$label[i], label_full = mm$label_full[i],
           short = mm$short[i], unit = mm$unit[i], direction = mm$direction[i],
           dir_text = mm$dir_text[i], color = mm$color[i])
    }),
    grades = lapply(seq_len(nrow(grades)), function(i) {
      list(key = grades$key[i], label = grades$label[i],
           label_cn = grades$label_cn[i], color = grades$color[i])
    })
  )

  list(
    meta = meta,
    cars = cars,
    presets = presets,
    baseline = list(weights = unname(as.numeric(w_ens)),
                    scores = unname(as.numeric(s0)),
                    ranks = unname(as.integer(base_ranks))),
    selfcheck = prep$selfcheck
  )
}

# ---------------------------------------------------------------------
# 6. HTML 模板（原生 SVG + 原生 JS；无任何外部资源）
# ---------------------------------------------------------------------
.wtsim_html_template <- function() {
  r"-----(<!DOCTYPE html>
<html lang="zh-CN" data-app="weight-simulator">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta name="color-scheme" content="light">
<title>交互式权重模拟器 | ZEE Car Performance</title>
<style>
*,*::before,*::after{box-sizing:border-box}
[hidden]{display:none !important}
:root{
  --bg:#eef2f7; --paper:#ffffff; --ink:#122033; --muted:#637287; --faint:#93a0b1;
  --line:#e2e8f0; --line-soft:#eef2f6; --navy:#0d1b2e; --gold:#f1c40f;
  --good:#0e9f6e; --bad:#d64545; --warn-bg:#fff7ed; --warn-line:#fed7aa; --warn-ink:#9a3412;
  --shadow:0 1px 2px rgba(16,24,40,.04), 0 14px 34px -22px rgba(16,24,40,.28);
  --radius:16px;
  --ui:"Segoe UI","Microsoft YaHei UI","Microsoft YaHei","PingFang SC","Hiragino Sans GB",system-ui,-apple-system,sans-serif;
  --num:"Bahnschrift","DIN Alternate","Segoe UI","Microsoft YaHei",ui-monospace,"Cascadia Mono",Consolas,monospace;
}
html{scroll-behavior:smooth}
body{margin:0;font-family:var(--ui);font-size:14px;line-height:1.55;color:var(--ink);
  background:radial-gradient(1100px 520px at 88% -140px,#e4ebf5 0%,rgba(228,235,245,0) 65%),var(--bg);
  -webkit-font-smoothing:antialiased;text-rendering:optimizeLegibility}
button,input{font-family:inherit}
button{cursor:pointer}
code{font-family:ui-monospace,"Cascadia Mono",Consolas,monospace;font-size:.92em;background:#f1f5f9;
  border:1px solid #e6ecf3;border-radius:5px;padding:1px 5px;color:#334155}

/* ---------------- hero ---------------- */
.hero{position:relative;overflow:hidden;color:#fff;padding:30px 0 33px;
  background:linear-gradient(118deg,#0a1422 0%,#10233a 56%,#0c1b2f 100%);border-bottom:1px solid #0b1728}
.hero::before{content:"";position:absolute;width:560px;height:560px;right:-130px;top:-300px;border-radius:50%;
  background:radial-gradient(circle,rgba(241,196,15,.22),rgba(241,196,15,0) 68%);pointer-events:none}
.hero::after{content:"";position:absolute;inset:0;pointer-events:none;opacity:.55;
  background-image:linear-gradient(rgba(255,255,255,.05) 1px,transparent 1px),linear-gradient(90deg,rgba(255,255,255,.05) 1px,transparent 1px);
  background-size:46px 46px;
  -webkit-mask-image:linear-gradient(to right,transparent 0%,#000 62%);
  mask-image:linear-gradient(to right,transparent 0%,#000 62%)}
.hero-in{position:relative;z-index:1;max-width:1380px;margin:0 auto;padding:0 28px;display:flex;align-items:flex-end;justify-content:space-between;gap:26px}
.hero-copy{min-width:0}
.eyebrow{display:flex;align-items:center;gap:9px;font-size:10px;letter-spacing:.18em;font-weight:700;color:#f1c40f;text-transform:uppercase}
.eyebrow-bar{display:inline-block;width:22px;height:2px;border-radius:2px;background:#f1c40f;flex:none}
h1{margin:9px 0 7px;font-size:clamp(27px,2.9vw,36px);line-height:1.15;letter-spacing:.02em;font-weight:700;color:#fff}
.lede{margin:0;max-width:720px;font-size:13.5px;line-height:1.7;color:#b9c7da}
.lede b{color:#fff;font-weight:600}
.hero-badges{display:flex;flex-direction:column;gap:7px;align-items:flex-end;flex:none}
.hbadge{display:inline-flex;align-items:center;gap:7px;font-size:11px;color:#dbe6f3;border:1px solid rgba(255,255,255,.16);
  background:rgba(255,255,255,.06);padding:5px 11px;border-radius:999px;white-space:nowrap;backdrop-filter:blur(4px)}
.hd{width:6px;height:6px;border-radius:50%;display:inline-block;flex:none}
.hd-green{background:#34d399;box-shadow:0 0 0 3px rgba(52,211,153,.15)}
.hd-gold{background:#f1c40f;box-shadow:0 0 0 3px rgba(241,196,15,.15)}
.hd-blue{background:#60a5fa;box-shadow:0 0 0 3px rgba(96,165,250,.15)}

/* ---------------- layout ---------------- */
.layout{max-width:1380px;margin:22px auto 38px;padding:0 24px;display:grid;grid-template-columns:352px minmax(0,1fr);gap:20px;align-items:start}
.side{display:flex;flex-direction:column;gap:12px;position:sticky;top:16px;max-height:calc(100vh - 32px);
  overflow-y:auto;overscroll-behavior:contain;scrollbar-width:thin;padding:0 2px 2px}
.side-foot{font-size:10px;color:var(--faint);text-align:center;line-height:1.65;margin:0;padding:2px 0}
.main{display:flex;flex-direction:column;gap:16px;min-width:0}
.panel{background:var(--paper);border:1px solid var(--line);border-radius:var(--radius);box-shadow:var(--shadow);padding:20px}
.panel-head{display:flex;align-items:flex-start;justify-content:space-between;gap:12px;flex-wrap:wrap}
h2{margin:0;font-size:16px;line-height:1.35;letter-spacing:.015em;font-weight:700;color:#122033}
.sub{margin:3px 0 0;font-size:11px;line-height:1.5;color:var(--faint)}
.hint{font-size:10.5px;color:var(--faint);white-space:nowrap}
.count-pill{display:inline-block;font-size:10px;font-weight:600;color:#53657c;background:#eef2f7;border:1px solid #e3e9f0;
  border-radius:999px;padding:1px 8px;vertical-align:2px;margin-left:5px;letter-spacing:.02em;white-space:nowrap}
.panel-note{margin:8px 0 2px;font-size:10.5px;line-height:1.55;color:var(--muted)}
.panel-note strong{color:#33475d;font-weight:650}

/* ---------------- weights ---------------- */
.weight-list{margin-top:3px}
.w-item{padding:10px 0 8px;border-top:1px solid var(--line-soft)}
.w-item:first-child{border-top:0;padding-top:2px}
.w-head{display:flex;align-items:center;justify-content:space-between;gap:8px;margin-bottom:3px}
.w-name{display:flex;align-items:center;gap:7px;min-width:0;font-size:13px;font-weight:650;color:#1c2f45;cursor:pointer}
.w-dot{width:8px;height:8px;border-radius:3px;background:var(--accent);flex:none}
.w-unit{font-size:10px;font-weight:400;color:var(--faint);white-space:nowrap}
.w-share{font-family:var(--num);font-size:15px;font-weight:700;color:var(--accent);min-width:54px;text-align:right;
  font-variant-numeric:tabular-nums;line-height:1.2}
.w-ctl{display:flex;align-items:center;gap:8px}
.w-range{-webkit-appearance:none;appearance:none;flex:1;min-width:0;height:22px;margin:0;padding:0;background:transparent;cursor:pointer;--fill:50%}
.w-range::-webkit-slider-runnable-track{height:6px;border-radius:999px;
  background:linear-gradient(to right,var(--accent) 0%,var(--accent) var(--fill),#e6ebf2 var(--fill),#e6ebf2 100%)}
.w-range::-webkit-slider-thumb{-webkit-appearance:none;width:16px;height:16px;border-radius:50%;background:#fff;
  border:3px solid var(--accent);margin-top:-5px;box-shadow:0 1px 4px rgba(16,24,40,.28);transition:transform .12s ease}
.w-range:hover::-webkit-slider-thumb{transform:scale(1.12)}
.w-range:focus{outline:none}
.w-range:focus-visible::-webkit-slider-thumb{box-shadow:0 0 0 4px rgba(46,134,171,.22),0 1px 4px rgba(16,24,40,.28)}
.w-range::-moz-range-track{height:6px;border-radius:999px;background:#e6ebf2}
.w-range::-moz-range-progress{height:6px;border-radius:999px;background:var(--accent)}
.w-range::-moz-range-thumb{width:10px;height:10px;border:3px solid var(--accent);border-radius:50%;background:#fff;box-shadow:0 1px 4px rgba(16,24,40,.28)}
.w-num{width:62px;height:28px;flex:none;border:1px solid var(--line);border-radius:8px;background:#fbfcfe;color:#21364c;
  text-align:right;padding:0 6px;font-family:var(--num);font-size:11.5px;font-variant-numeric:tabular-nums;transition:border-color .15s,box-shadow .15s}
.w-num:hover{border-color:#c4d0de}
.w-num:focus{outline:none;border-color:#8fb9d3;box-shadow:0 0 0 3px rgba(46,134,171,.16);background:#fff}
.w-num::-webkit-inner-spin-button{opacity:.35;height:20px}

.mix-block{margin-top:8px}
.mix-title{display:flex;justify-content:space-between;align-items:baseline;font-size:10.5px;color:var(--muted);margin-bottom:5px}
.mix-bar{display:flex;height:9px;border-radius:999px;overflow:hidden;background:#eef2f6}
.mix-seg{height:100%;width:0;transition:width .26s cubic-bezier(.22,.61,.36,1);min-width:0}
.mix-legend{display:flex;flex-wrap:wrap;gap:3px 9px;margin-top:6px;font-size:10px;color:var(--muted)}
.ml-item{display:inline-flex;align-items:center;gap:4px;white-space:nowrap}
.ml-swatch{width:6px;height:6px;border-radius:2px;display:inline-block;flex:none}
.ml-val{font-family:var(--num);color:#263a50;font-weight:650;font-size:10px}
.w-total{display:flex;justify-content:space-between;gap:6px;flex-wrap:wrap;margin-top:8px;padding-top:8px;border-top:1px dashed var(--line);
  font-size:10.5px;color:var(--muted)}
.w-total b{font-family:var(--num);color:#1c2f45;font-weight:700;font-size:11.5px}
.w-norm{color:var(--faint);font-size:10px}

.zero-warn{display:flex;gap:8px;align-items:flex-start;margin-top:9px;padding:9px 10px;border:1px solid var(--warn-line);
  background:var(--warn-bg);border-radius:10px;font-size:10.5px;line-height:1.55;color:var(--warn-ink)}
.zero-warn b{font-weight:700}
.zw-icon{flex:none;display:inline-flex;align-items:center;justify-content:center;width:16px;height:16px;border-radius:50%;
  background:#f59e0b;color:#fff;font-size:10px;font-weight:700;margin-top:1px}

.preset-block{margin-top:12px;border-top:1px solid var(--line-soft);padding-top:10px}
.block-head{display:flex;justify-content:space-between;align-items:baseline;margin-bottom:6px}
.block-title{font-size:11px;font-weight:700;color:#35475d;letter-spacing:.03em}
.presets{display:grid;grid-template-columns:1fr 1fr;gap:6px}
.preset{display:flex;flex-direction:column;gap:1px;align-items:flex-start;text-align:left;border:1px solid var(--line);
  background:#fbfcfe;border-radius:10px;padding:6px 9px 5px;color:var(--ink);transition:border-color .15s,background .15s,box-shadow .15s,color .15s}
.preset:hover{border-color:#b9c7d8;background:#fff;box-shadow:0 2px 8px rgba(16,24,40,.06)}
.preset .preset-name{font-size:12px;font-weight:650;line-height:1.35;white-space:nowrap}
.preset .preset-sub{font-size:9.5px;color:var(--faint);line-height:1.35;white-space:nowrap}
.preset.is-wide{grid-column:1 / -1;flex-direction:row;align-items:center;justify-content:space-between;gap:8px}
.preset.is-wide .preset-name{font-size:12px}
.preset.is-wide .preset-sub{font-size:9.5px}
.preset.is-active{border-color:#0f2137;background:#0f2137;color:#fff;box-shadow:0 6px 16px -9px rgba(15,33,55,.55)}
.preset.is-active .preset-sub{color:#aebdd0}
.preset.is-active .preset-name::after{content:" ✓";font-size:9px;font-weight:700}

.action-block{margin-top:11px;border-top:1px solid var(--line-soft);padding-top:10px}
.btn-primary{width:100%;display:flex;align-items:center;justify-content:center;gap:6px;height:37px;border:0;border-radius:10px;
  background:#0f2137;color:#fff;font-size:12px;font-weight:650;letter-spacing:.02em;transition:background .15s,transform .1s;
  box-shadow:0 8px 18px -11px rgba(15,33,55,.6)}
.btn-primary:hover{background:#17314f}
.btn-primary:active{transform:translateY(1px)}
.btn-ico{font-size:14px;line-height:1;display:inline-block}
.export-head{display:flex;justify-content:space-between;align-items:baseline;margin:10px 0 5px}
.export-row{display:grid;grid-template-columns:1fr 1fr 1fr;gap:5px}
.btn-ghost{height:29px;border:1px solid var(--line);background:#fbfcfe;color:#3f5066;border-radius:8px;font-size:10px;font-weight:600;
  padding:0 3px;white-space:nowrap;transition:border-color .15s,background .15s,box-shadow .15s,color .15s}
.btn-ghost:hover{border-color:#b9c8d9;background:#fff;color:#0f2137;box-shadow:0 2px 6px rgba(16,24,40,.06)}
.btn-ghost:active{transform:translateY(1px)}
.btn-primary:focus-visible,.btn-ghost:focus-visible,.preset:focus-visible{outline:2px solid #2e86ab;outline-offset:2px}
.side-status{display:flex;align-items:center;gap:6px;margin-top:10px;font-size:10px;color:var(--muted)}
.status-dot{width:7px;height:7px;border-radius:50%;background:#22c55e;box-shadow:0 0 0 3px rgba(34,197,94,.12);flex:none;transition:background .15s,box-shadow .15s}
.status-dot.warn{background:#f59e0b;box-shadow:0 0 0 3px rgba(245,158,11,.15)}

/* ---------------- stats ---------------- */
.stats{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px}
.stat{background:#fff;border:1px solid var(--line);border-top:3px solid #dbe3ec;border-radius:14px;padding:12px 15px 11px;
  box-shadow:var(--shadow);min-width:0}
.stat-top{border-top-color:#f1c40f}
.stat-up{border-top-color:#34c38f}
.stat-down{border-top-color:#e57373}
.stat-k{display:flex;justify-content:space-between;align-items:center;gap:6px;font-size:9.5px;letter-spacing:.07em;color:var(--muted);font-weight:650}
.stat-tag{font-family:var(--num);font-size:9px;letter-spacing:.02em;color:var(--faint);font-weight:600}
.stat-v{margin-top:4px;font-size:15px;font-weight:700;letter-spacing:.01em;color:#122033;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.stat-m{margin-top:2px;font-size:10.5px;color:var(--muted);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.stat-m b{color:#122033;font-family:var(--num);font-weight:700}
.stat-up .stat-m b.up-txt{color:var(--good)}
.stat-down .stat-m b.down-txt{color:var(--bad)}

/* ---------------- chart ---------------- */
.chart-panel{padding-bottom:14px}
.chart-head{align-items:flex-start}
.legend{display:flex;flex-wrap:wrap;gap:5px 12px;justify-content:flex-end;padding-top:3px;max-width:430px}
.lg-item{display:inline-flex;align-items:center;gap:5px;font-size:10.5px;color:#4b5d73;white-space:nowrap;font-weight:600}
.lg-dot{width:9px;height:9px;border-radius:3px;display:inline-block;flex:none}
.lg-cn{color:var(--faint);font-weight:400;font-size:10px}
.chart-wrap{overflow-x:auto;margin:2px -4px 0;padding:0 2px;scrollbar-width:thin}
#rankChart{display:block;width:100%;min-width:820px;height:auto}
#rankChart text{font-family:var(--ui);user-select:none}
#rankChart .ax-title{font-size:10px;fill:#8a98aa}
#rankChart .tk{font-family:var(--num);font-size:10px;fill:#8a98aa}
#rankChart .grid{stroke:#e8edf4;stroke-width:1;stroke-dasharray:3 4}
#rankChart .grid.base{stroke:#cbd5e1;stroke-dasharray:none}
#rankChart .bar-row{cursor:default}
#rankChart .row-bg{fill:#eef4fa;opacity:0;transition:opacity .15s ease}
#rankChart .bar-row:hover .row-bg{opacity:1}
#rankChart .rk{font-family:var(--num);font-size:11px;font-weight:600;fill:#94a3b8}
#rankChart .rk.top3{fill:#0f2137;font-weight:700}
#rankChart .md{font-size:12px;font-weight:550;fill:#2a3b50}
#rankChart .sc{font-family:var(--num);font-size:11.5px;font-weight:600;fill:#34455b}
#rankChart.chart-anim .bar-row{transition:transform .32s cubic-bezier(.22,.61,.36,1)}
#rankChart.chart-anim .bar{transition:width .32s cubic-bezier(.22,.61,.36,1)}
.chart-foot{margin:7px 2px 0;font-size:10px;line-height:1.55;color:var(--faint)}

/* ---------------- table ---------------- */
.table-wrap{position:relative;overflow:auto;max-height:560px;border:1px solid var(--line);border-radius:12px;background:#fff;scrollbar-width:thin;margin-top:12px}
#rankTable{width:100%;min-width:860px;border-collapse:separate;border-spacing:0;font-size:12px}
#rankTable thead th{position:sticky;top:0;z-index:3;background:#f7f9fc;color:#4a5b70;font-size:10px;font-weight:650;text-align:left;
  padding:8px 8px;border-bottom:1px solid var(--line);white-space:nowrap;letter-spacing:.01em}
#rankTable thead th small{font-weight:400;color:var(--faint);font-size:9px;margin-left:3px}
#rankTable thead th.c-delta small{display:block;margin-left:0;font-size:8.5px;line-height:1.25}
#rankTable tbody td{padding:5px 8px;border-bottom:1px solid var(--line-soft);vertical-align:middle}
#rankTable tbody tr:last-child td{border-bottom:0}
#rankTable tbody tr:hover td{background:#f8fbff}
#rankTable th.c-rank,#rankTable td.c-rank{width:44px;text-align:center}
#rankTable th.c-level,#rankTable td.c-level{width:46px;text-align:center}
#rankTable th.c-grade,#rankTable td.c-grade{width:92px}
#rankTable th.c-model,#rankTable td.c-model{min-width:154px;max-width:230px}
#rankTable th.c-pct,#rankTable td.c-pct{width:62px;text-align:right;padding-left:3px;padding-right:3px}
#rankTable th.c-score,#rankTable td.c-score{width:64px;text-align:right}
#rankTable th.c-delta,#rankTable td.c-delta{width:74px;text-align:right}
.rn{display:inline-flex;align-items:center;justify-content:center;min-width:24px;height:22px;border-radius:7px;
  font-family:var(--num);font-weight:700;font-size:12px;color:#5a6b80;font-variant-numeric:tabular-nums}
#rankTable tr.is-top3 .rn{background:#10223a;color:#fff}
.m-name{display:block;max-width:224px;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-weight:600;font-size:12.5px;color:#182b42}
.lv{display:inline-flex;align-items:center;justify-content:center;width:26px;height:22px;border-radius:7px;border:1px solid #e3e9f0;
  background:#f8fafc;font-family:var(--num);font-size:11px;font-weight:600;color:#4d5f75}
.gtag{display:inline-flex;align-items:center;gap:5px;font-size:10.5px;color:#42536a;white-space:nowrap}
.gtag i{width:8px;height:8px;border-radius:3px;display:inline-block;flex:none}
.pct{position:relative;display:flex;align-items:center;justify-content:flex-end;height:23px;border-radius:6px;overflow:hidden;padding:0 4px;background:#fbfcfe}
.pct-fill{position:absolute;left:0;top:3px;bottom:3px;border-radius:4px;opacity:.13;transition:width .25s ease}
.pct-v{position:relative;z-index:1;font-family:var(--num);font-size:10.5px;color:#33465b;font-variant-numeric:tabular-nums}
.c-score .cs{font-family:var(--num);font-size:12.5px;font-weight:700;color:#122033;font-variant-numeric:tabular-nums}
.delta{display:inline-flex;align-items:center;gap:2px;font-family:var(--num);font-size:11px;font-weight:700;font-variant-numeric:tabular-nums}
.delta.up{color:var(--good)}
.delta.down{color:var(--bad)}
.delta.flat{color:#96a2b2;font-weight:500}
.delta .arr{font-size:8px;transform:translateY(-1px)}
.scroll-hint{font-size:10px;color:var(--faint);padding-top:3px;white-space:nowrap}
.footnote{margin:10px 2px 0;font-size:10px;line-height:1.65;color:var(--faint)}
.footnote b{color:var(--muted);font-weight:600}

/* ---------------- selfcheck ---------------- */
.selfcheck{background:linear-gradient(180deg,#ffffff 0%,#fbfdff 100%)}
.sc-head{display:flex;justify-content:space-between;align-items:flex-start;gap:16px;flex-wrap:wrap}
.sc-copy{min-width:0}
.sc-badges{display:flex;gap:7px;flex-wrap:wrap}
.sc-badge{min-width:76px;background:#f6f9fc;border:1px solid #e3eaf2;border-radius:11px;padding:6px 10px;display:flex;flex-direction:column;line-height:1.25}
.sc-badge b{font-family:var(--num);font-size:13px;font-weight:700;color:var(--ink);white-space:nowrap}
.sc-badge small{font-size:9px;color:var(--muted);letter-spacing:.01em;white-space:nowrap}
.sc-badge.ok{background:#f2fbf7;border-color:#d5efe3}
.sc-badge.ok b{color:#067a55}
.sc-badge.bad{background:#fef4f4;border-color:#f8dada}
.sc-badge.bad b{color:#b02626}
.sc-chip{display:inline-flex;align-items:center;gap:4px;font-size:10px;font-weight:700;border-radius:999px;padding:2px 9px;
  vertical-align:2px;margin-left:5px;letter-spacing:.02em;background:#eef2f6;color:var(--muted)}
.sc-chip.ok{background:#e8f7f0;color:#067a55}
.sc-chip.bad{background:#fdecec;color:#b02626}
.sc-baseline{margin:9px 0 10px;font-size:10px;color:var(--faint)}
.sc-case{border:1px solid var(--line);border-radius:12px;overflow:hidden;margin-bottom:9px;background:#fff}
.sc-case-head{display:flex;align-items:center;gap:7px 12px;flex-wrap:wrap;padding:7px 11px;background:#f8fafc;border-bottom:1px solid var(--line-soft)}
.sc-case-name{font-size:11.5px;font-weight:700;color:#1c2f45;white-space:nowrap}
.sc-case-w{font-size:9.5px;color:var(--muted);font-family:var(--num);letter-spacing:.01em}
.sc-res{margin-left:auto;font-size:9.5px;font-weight:700;font-family:var(--num);white-space:nowrap;padding:2px 8px;border-radius:999px}
.sc-res.ok{background:#e8f7f0;color:#067a55}
.sc-res.bad{background:#fdecec;color:#b02626}
.sc-table{width:100%;border-collapse:collapse;font-size:10.5px}
.sc-table th{text-align:left;font-weight:600;font-size:9px;color:var(--muted);padding:5px 10px;border-bottom:1px solid var(--line-soft);background:#fff;white-space:nowrap}
.sc-table td{padding:4px 10px;border-bottom:1px solid #f3f6fa;color:#33465b;vertical-align:middle}
.sc-table tr:last-child td{border-bottom:0}
.sc-table .num{font-family:var(--num);font-variant-numeric:tabular-nums;white-space:nowrap}
.sc-table th:nth-child(n+2),.sc-table td:nth-child(n+2){text-align:right}
.sc-model{font-weight:600;color:#263a50}
.sc-wts{font-family:var(--num);font-size:9.5px;color:#4a5c72;white-space:nowrap}
.mini{display:inline-block;font-size:9px;font-weight:700;padding:1px 7px;border-radius:999px;white-space:nowrap}
.mini.ok{background:#e8f7f0;color:#067a55}
.mini.bad{background:#fdecec;color:#b02626}
.sc-random{border:1px solid var(--line);border-radius:12px;background:#fff;margin-top:2px}
.sc-random summary{cursor:pointer;padding:8px 11px;font-size:10.5px;color:#34475d;font-weight:600;list-style:none;display:flex;align-items:center;gap:8px;flex-wrap:wrap}
.sc-random summary::-webkit-details-marker{display:none}
.sc-random summary::before{content:"▸";color:var(--faint);font-size:11px;transition:transform .15s}
.sc-random[open] summary::before{transform:rotate(90deg)}
.sc-sum-title{font-weight:700;color:#1c2f45}
.sc-sum{color:var(--muted);font-size:9.5px;font-family:var(--num)}
.sc-table-wrap{margin:0 10px 10px;max-height:320px;border-radius:9px}
.sc-table-wrap .sc-table th{position:sticky;top:0;z-index:2}
.sc-guards{display:flex;flex-wrap:wrap;gap:5px;margin-top:10px}
.guard{display:inline-flex;align-items:center;gap:4px;font-size:9.5px;padding:3px 8px;border-radius:999px;border:1px solid #d9f0e5;background:#f1fbf7;color:#067a55;white-space:nowrap}
.guard.bad{border-color:#f8dada;background:#fef4f4;color:#b02626}
.sc-foot{margin-top:9px}

/* ---------------- footer / toast / responsive ---------------- */
.page-foot{display:flex;justify-content:space-between;flex-wrap:wrap;gap:5px 18px;padding:4px 4px 0;font-size:10px;color:var(--faint)}
.toast{position:fixed;left:50%;bottom:26px;transform:translate(-50%,14px);background:#0f2137;color:#fff;font-size:12px;
  padding:9px 16px;border-radius:999px;box-shadow:0 12px 32px -10px rgba(15,33,55,.55);opacity:0;pointer-events:none;
  transition:opacity .2s ease,transform .2s ease;z-index:99;max-width:calc(100vw - 32px);text-align:center}
.toast.show{opacity:1;transform:translate(-50%,0)}

@media (max-width:1040px){
  .hero-in{padding:0 20px;flex-direction:column;align-items:flex-start;gap:16px}
  .hero-badges{flex-direction:row;flex-wrap:wrap;align-items:flex-start}
  .layout{grid-template-columns:1fr;padding:0 16px;margin-top:16px}
  .side{position:static;max-height:none;overflow:visible;padding:0}
}
@media (max-height:860px){
  .side{position:static;max-height:none;overflow:visible;padding:0}
}
@media (max-width:760px){
  .hero{padding:24px 0 26px}
  .stats{grid-template-columns:1fr}
  .panel{padding:16px;border-radius:14px}
  .layout{padding:0 12px;gap:12px}
  .main{gap:12px}
  .page-foot{flex-direction:column}
  .sc-badges{width:100%}
  .sc-badge{flex:1;min-width:0}
}
@media (prefers-reduced-motion:reduce){
  *{transition:none !important;animation:none !important}
  html{scroll-behavior:auto}
}
</style>
</head>
<body>

<header class="hero">
  <div class="hero-in">
    <div class="hero-copy">
      <div class="eyebrow"><span class="eyebrow-bar"></span>ZEE CAR PERFORMANCE · INTERACTIVE WEIGHT SIMULATOR</div>
      <h1>交互式权重模拟器</h1>
      <p class="lede">拖动 5 个核心指标权重，<b>实时</b>重算 38 辆车的综合分与排名。权重无需凑满 100：系统自动归一化；也可一键套用等权、熵权、CRITIC、AHP 与当前集成权重。每一步计算都在你的浏览器里完成。</p>
    </div>
    <div class="hero-badges" aria-label="页面特性">
      <span class="hbadge"><i class="hd hd-green"></i>离线单文件 · 零外部依赖</span>
      <span class="hbadge"><i class="hd hd-gold"></i>原生 JavaScript · 实时重算</span>
      <span class="hbadge"><i class="hd hd-blue"></i>38 辆车 × 5 项指标</span>
    </div>
  </div>
</header>

<div class="layout">
  <aside class="side" aria-label="权重设置与操作">
    <section class="panel weight-panel" aria-labelledby="weightTitle">
      <div class="panel-head">
        <h2 id="weightTitle">权重设置</h2>
        <span class="hint">0–100 · 自动归一化</span>
      </div>
      <p class="panel-note">滑块与数字框调整<strong>原始权重</strong>；右上角百分比为归一化后的实际占比 <b>w / Σw</b>。</p>
      <div id="weightList" class="weight-list"></div>
      <div class="mix-block">
        <div class="mix-title"><span>权重构成</span><span class="hint">归一化占比 · Σw = 1</span></div>
        <div class="mix-bar" id="mixBar" aria-hidden="true"></div>
        <div class="mix-legend" id="mixLegend"></div>
      </div>
      <div class="w-total"><span>原始合计 <b id="rawSum">100.00</b> / 100</span><span class="w-norm" id="normSum">自动归一化 · Σw = 1.0000</span></div>
      <div class="zero-warn" id="zeroWarn" role="alert" hidden>
        <span class="zw-icon" aria-hidden="true">!</span>
        <div><b>所有权重均为 0，无法计算排名。</b><br>已保留上一次有效结果；请调高至少一个滑块，或点击「重置为集成权重」。</div>
      </div>
      <div class="preset-block">
        <div class="block-head"><span class="block-title">快捷预设</span><span class="hint">点击即套用</span></div>
        <div class="presets" id="presets"></div>
      </div>
      <div class="action-block">
        <button type="button" class="btn-primary" id="resetBtn"><span class="btn-ico" aria-hidden="true">↺</span>重置为集成权重</button>
        <div class="export-head"><span class="block-title">导出当前结果</span><span class="hint">Blob 本地下载</span></div>
        <div class="export-row">
          <button type="button" class="btn-ghost" id="exportJsonBtn" title="导出当前权重、归一化占比与完整排名快照（JSON）">导出权重 JSON</button>
          <button type="button" class="btn-ghost" id="exportWeightsCsvBtn" title="导出 5 个指标的原始权重与归一化权重（CSV）">导出权重 CSV</button>
          <button type="button" class="btn-ghost" id="exportRankCsvBtn" title="导出当前 38 辆车的排名、百分位、综合分与名次差（CSV）">导出排名 CSV</button>
        </div>
      </div>
      <div class="side-status" id="sideStatus"><span class="status-dot" id="statusDot" aria-hidden="true"></span><span id="statusText">当前方案：当前集成权重</span></div>
    </section>
    <p class="side-foot">排名随权重实时重算 · 无网络请求<br>与 R 端 <code>score_weighted()</code> 同一公式</p>
  </aside>

  <main class="main">
    <section class="stats" aria-label="当前结果摘要">
      <div class="stat stat-top">
        <div class="stat-k"><span>当前榜首</span><span class="stat-tag">TOP 1</span></div>
        <div class="stat-v" id="statTopName">—</div>
        <div class="stat-m" id="statTopMeta">—</div>
      </div>
      <div class="stat stat-up">
        <div class="stat-k"><span>较基准上升最多</span><span class="stat-tag">▲</span></div>
        <div class="stat-v" id="statUpName">—</div>
        <div class="stat-m" id="statUpMeta">—</div>
      </div>
      <div class="stat stat-down">
        <div class="stat-k"><span>较基准下降最多</span><span class="stat-tag">▼</span></div>
        <div class="stat-v" id="statDownName">—</div>
        <div class="stat-m" id="statDownMeta">—</div>
      </div>
    </section>

    <section class="panel chart-panel" aria-labelledby="chartTitle">
      <div class="panel-head chart-head">
        <div>
          <h2 id="chartTitle">实时排名 <span class="count-pill" id="chartCount">—</span></h2>
          <p class="sub">按当前综合分降序 · 条形长度 = 综合分（0–100） · 条形颜色 = 性能分级</p>
        </div>
        <div class="legend" id="gradeLegend" aria-label="分级图例"></div>
      </div>
      <div class="chart-wrap">
        <svg id="rankChart" role="img" aria-label="按当前综合分降序的 38 辆车排名条形图"></svg>
      </div>
      <p class="chart-foot">悬停查看该车的综合分与各指标加权贡献（Σ 权重 × 百分位）。名次相同表示综合分并列，采用最小秩次。</p>
    </section>

    <section class="panel table-panel" aria-labelledby="tableTitle">
      <div class="panel-head">
        <div>
          <h2 id="tableTitle">明细表 <span class="count-pill" id="tableCount">—</span></h2>
          <p class="sub">排名、level、5 个方向调整后的百分位、当前综合分，以及与当前集成权重基准的名次差。</p>
        </div>
        <span class="scroll-hint">表内滚动 · 全部车型</span>
      </div>
      <div class="table-wrap" tabindex="0" aria-label="车辆明细表，可滚动">
        <table id="rankTable">
          <thead id="rankThead"></thead>
          <tbody id="rankTbody"></tbody>
        </table>
      </div>
      <p class="footnote"><b>名次差</b> = 当前集成权重基准名次 − 当前名次：正数（▲）表示上升，负数（▼）表示下降，0 表示不变。百分位已按指标方向调整（越大越好，0–100）；并列时采用最小秩次，与 R 端 <code>rank(-score, ties.method = "min")</code> 一致。</p>
    </section>

    <section class="panel selfcheck" id="selfcheck" aria-labelledby="scTitle">
      <div class="sc-head">
        <div class="sc-copy">
          <h2 id="scTitle">内置自检 <span class="sc-chip" id="scOverall">运行中…</span></h2>
          <p class="sub">R 在构建时预计算期望分数并写入本页；加载后由同一份 JavaScript 逻辑重算并逐项比对（容差 <code>1e-9</code>）。</p>
        </div>
        <div class="sc-badges" aria-label="自检摘要">
          <div class="sc-badge" id="scBadgeKnown"><b id="scKnown">—</b><small>已知权重通过</small></div>
          <div class="sc-badge" id="scBadgeRandom"><b id="scRandom">—</b><small>随机权重通过</small></div>
          <div class="sc-badge" id="scBadgeMax"><b id="scMax">—</b><small>最大 |Δ|</small></div>
          <div class="sc-badge" id="scBadgeRank"><b id="scRank">—</b><small>名次不一致</small></div>
        </div>
      </div>
      <p class="sc-baseline" id="scBaselineNote">基准集成权重：运行中…</p>
      <div id="scKnownCases"></div>
      <details class="sc-random">
        <summary><span class="sc-sum-title">20 组随机权重交叉校验</span><span class="sc-sum" id="scRandomSummary">运行中…</span></summary>
        <div class="table-wrap sc-table-wrap">
          <table class="sc-table">
            <thead><tr><th>#</th><th>随机权重（归一化，%）</th><th>最大 |Δ|</th><th>名次不一致</th><th>结果</th></tr></thead>
            <tbody id="scRandomBody"></tbody>
          </table>
        </div>
      </details>
      <div class="sc-guards" id="scGuards"></div>
      <p class="footnote sc-foot">自检覆盖：等权、当前集成权重、自定义示例共 3 组已知权重（下附 R 期望分 vs JS 实测分），以及 20 组固定种子的随机权重。另含边界守卫：全 0 权重保护、全相等原始权重、缩放不变性、并列名次与基准回放。R 端构建时会尝试用本机 Chrome/Edge 无头浏览器执行本页 JS 并回读结果；若不可用，可在浏览器打开本页直接核对上表。</p>
    </section>

    <footer class="page-foot">
      <span>ZEE Car Performance · 交互式权重模拟器</span>
      <span>38 辆车 · 5 项核心指标 · 外部性能车池百分位</span>
      <span>单文件离线 · 原生 JavaScript · 无第三方依赖</span>
    </footer>
  </main>
</div>

<div class="toast" id="toast" role="status" aria-live="polite"></div>

<script id="sim-data" type="application/json">__ZEE_PAYLOAD_JSON__</script>

<script id="sim-core">
/* =====================================================================
 * ZEEWeightCore — 纯计算核心（无 DOM 依赖）
 *   score_i = Σ_j P[i][j] × w_j ，其中 w = raw / Σ raw
 *   rank_i  = rank(-score, ties.method = "min")
 * 该脚本同时定义 window.ZEEWeightCore；R 端可通过无头浏览器执行本页后
 * 回读 data-selftest-* 属性，完成 R ↔ JS 的独立校验。
 * ===================================================================== */
(function (root) {
  'use strict';

  var TOL = 1e-9;

  /** 原始权重（0–100）→ 归一化权重；全 0 / 非有限 → null（调用方保留上次结果）。 */
  function normalizeWeights(raw) {
    if (!raw || typeof raw.length !== 'number' || raw.length === 0) return null;
    var vals = new Array(raw.length);
    var sum = 0;
    for (var i = 0; i < raw.length; i++) {
      var n = Number(raw[i]);
      if (!isFinite(n) || n < 0) n = 0;
      vals[i] = n;
      sum += n;
    }
    if (!(sum > 0) || !isFinite(sum)) return null;
    for (var j = 0; j < vals.length; j++) vals[j] = vals[j] / sum;
    return vals;
  }

  /** 加权求和：P 为 n×m 百分位矩阵，w 为长度 m 的归一化权重。 */
  function weightedScores(P, w) {
    var n = P.length, m = w.length, out = new Array(n);
    for (var i = 0; i < n; i++) {
      var s = 0, row = P[i];
      for (var j = 0; j < m; j++) s += row[j] * w[j];
      out[i] = s;
    }
    return out;
  }

  /** 等价于 R 的 as.integer(rank(-scores, ties.method = "min"))。 */
  function rankMin(scores) {
    var n = scores.length;
    var idx = new Array(n);
    for (var i = 0; i < n; i++) idx[i] = i;
    idx.sort(function (a, b) { return scores[b] - scores[a]; });
    var ranks = new Array(n);
    var i = 0;
    while (i < n) {
      var j = i + 1;
      while (j < n && scores[idx[j]] === scores[idx[i]]) j++;
      for (var k = i; k < j; k++) ranks[idx[k]] = i + 1;
      i = j;
    }
    return ranks;
  }

  /** 一次完成：归一化 → 加权求和 → 排名。全 0 权重返回 null。 */
  function evaluate(P, rawWeights) {
    var w = normalizeWeights(rawWeights);
    if (!w) return null;
    var scores = weightedScores(P, w);
    return { weights: w, scores: scores, ranks: rankMin(scores) };
  }

  function maxAbs(a, b) {
    var m = 0;
    for (var i = 0; i < a.length; i++) {
      var d = Math.abs(a[i] - b[i]);
      if (d > m) m = d;
    }
    return m;
  }

  function countMismatch(a, b) {
    var c = 0;
    for (var i = 0; i < a.length; i++) if (a[i] !== b[i]) c++;
    return c;
  }

  /** 对一组用例重算，并与 R 预写入的期望分数 / 期望名次比对。 */
  function evalSet(P, list, tol, modelOf) {
    var details = list.map(function (c) {
      var w = normalizeWeights(c.weights);
      var scores = weightedScores(P, w);
      var ranks = rankMin(scores);
      var diff = maxAbs(scores, c.scores);
      var rm = countMismatch(ranks, c.ranks);
      var idx = P.map(function (_, i) { return i; });
      idx.sort(function (a, b) { return (c.ranks[a] - c.ranks[b]) || (a - b); });
      var samples = idx.slice(0, 3).map(function (i) {
        return {
          model: modelOf(i),
          expected: c.scores[i],
          actual: scores[i],
          absDiff: Math.abs(scores[i] - c.scores[i]),
          expectedRank: c.ranks[i],
          actualRank: ranks[i]
        };
      });
      return {
        id: c.id, name: c.name || c.id, weights: c.weights.slice(),
        maxAbsDiff: diff, rankMismatches: rm,
        passed: diff <= tol && rm === 0,
        samples: samples
      };
    });
    var passed = details.filter(function (d) { return d.passed; }).length;
    return {
      details: details,
      passed: passed,
      total: details.length,
      maxAbsDiff: details.reduce(function (m, d) { return Math.max(m, d.maxAbsDiff); }, 0),
      rankMismatches: details.reduce(function (m, d) { return m + d.rankMismatches; }, 0)
    };
  }

  /* ---------- 自检：3 组已知权重 + 20 组随机权重 + 基准 + 边界守卫 ---------- */
  function runSelfCheck(payload) {
    var tol = (payload.selfcheck && payload.selfcheck.tolerance) || TOL;
    var P = payload.cars.map(function (c) { return c.pct; });
    var modelOf = function (i) { return payload.cars[i].model; };

    var known = evalSet(P, payload.selfcheck.known, tol, modelOf);
    var random = evalSet(P, payload.selfcheck.random.cases, tol, modelOf);

    // 基准集成权重复放
    var b = evaluate(P, payload.baseline.weights);
    var bDiff = maxAbs(b.scores, payload.baseline.scores);
    var bRm = countMismatch(b.ranks, payload.baseline.ranks);
    var baseline = {
      maxAbsDiff: bDiff, rankMismatches: bRm,
      passed: bDiff <= tol && bRm === 0
    };

    // 边界守卫
    var guards = [];
    var zero = normalizeWeights([0, 0, 0, 0, 0]);
    guards.push({ id: 'zero', label: '全 0 权重 → 拒绝计算（null）', pass: zero === null });

    var neg = normalizeWeights([0, 0, 0, 0, -5]);
    guards.push({ id: 'negative', label: '负数权重按 0 处理，全 0 → null', pass: neg === null });

    var eq = normalizeWeights([7, 7, 7, 7, 7]);
    var eqOk = !!eq && eq.every(function (v) { return Math.abs(v - 0.2) < 1e-15; });
    guards.push({ id: 'equal-raw', label: '全相等原始权重 → 各 20%', pass: eqOk });

    var ea = evaluate(P, [1, 2, 3, 4, 5]);
    var eb = evaluate(P, [10, 20, 30, 40, 50]);
    var scaleOk = maxAbs(ea.scores, eb.scores) <= 1e-12 && countMismatch(ea.ranks, eb.ranks) === 0;
    guards.push({ id: 'scale', label: '权重同比例缩放 → 结果不变', pass: scaleOk });

    var tieRanks = rankMin([5, 3, 3, 1]);
    guards.push({ id: 'ties', label: '并列名次 = 最小秩次 [1,2,2,4]',
      pass: tieRanks[0] === 1 && tieRanks[1] === 2 && tieRanks[2] === 2 && tieRanks[3] === 4 });

    var eqCase = payload.selfcheck.known.filter(function (c) { return c.id === 'equal'; })[0];
    if (eqCase) {
      var eqRaw = evaluate(P, [1, 1, 1, 1, 1]);
      guards.push({
        id: 'equal-case',
        label: '全相等原始权重 → 与等权口径一致',
        pass: maxAbs(eqRaw.scores, eqCase.scores) <= tol && countMismatch(eqRaw.ranks, eqCase.ranks) === 0
      });
    }
    var guardsPass = guards.every(function (g) { return g.pass; });

    var maxDiff = Math.max(known.maxAbsDiff, random.maxAbsDiff, baseline.maxAbsDiff);
    var rankMismatches = known.rankMismatches + random.rankMismatches + baseline.rankMismatches;
    var ok = known.passed === known.total &&
             random.passed === random.total &&
             baseline.passed && guardsPass;

    return {
      ok: ok,
      tolerance: tol,
      known: known,
      random: random,
      baseline: baseline,
      guards: { pass: guardsPass, items: guards },
      maxAbsDiff: maxDiff,
      rankMismatches: rankMismatches
    };
  }

  var api = {
    normalizeWeights: normalizeWeights,
    weightedScores: weightedScores,
    rankMin: rankMin,
    evaluate: evaluate,
    runSelfCheck: runSelfCheck,
    tolerance: TOL
  };
  root.ZEEWeightCore = api;
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
})(typeof globalThis !== 'undefined' ? globalThis : this);
</script>

<script id="sim-ui">
/* =====================================================================
 * 交互层：原生 DOM + 自绘 SVG 排名条形图
 *   - 5 个滑块 / 数字框 → 原始权重（0–100）→ 归一化 → 重算 → 图表 + 表格
 *   - 预设：等权 / 熵权 / CRITIC / AHP / 当前集成权重
 *   - 全 0 权重：提示 + 保留上一次结果，不除零
 *   - 导出：Blob 下载 JSON / 权重 CSV / 排名 CSV
 * ===================================================================== */
(function () {
  'use strict';

  var payload = JSON.parse(document.getElementById('sim-data').textContent);
  var Core = window.ZEEWeightCore;
  var api = { core: Core };
  window.ZEEWeightSim = api;

  var metrics = payload.meta.metrics;
  var cars = payload.cars;
  var N = cars.length;
  var M = metrics.length;
  var P = cars.map(function (c) { return c.pct; });
  var gradeMap = {};
  payload.meta.grades.forEach(function (g) { gradeMap[g.key] = g; });
  var presetMap = {};
  payload.presets.forEach(function (p) { presetMap[p.key] = p; });
  var baseRaw = payload.baseline.weights.map(function (w) { return w * 100; });
  var TOL = payload.selfcheck.tolerance || 1e-9;

  /* ---------------- 小工具 ---------------- */
  function $(id) { return document.getElementById(id); }
  function esc(s) {
    return String(s).replace(/[&<>"']/g, function (ch) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[ch];
    });
  }
  function clamp(v, lo, hi) { return Math.min(hi, Math.max(lo, v)); }
  function fmtRaw(v) { return String(Math.round(Number(v) * 100) / 100); }
  function fmtSci(x) {
    if (!isFinite(x)) return '—';
    if (x === 0) return '0';
    return x.toExponential(2);
  }
  function pad2(n) { return String(n).padStart(2, '0'); }
  function stamp() {
    var d = new Date();
    return d.getFullYear() + pad2(d.getMonth() + 1) + pad2(d.getDate()) + '-' +
           pad2(d.getHours()) + pad2(d.getMinutes()) + pad2(d.getSeconds());
  }
  function csvCell(v) {
    var s = String(v);
    return /[",\r\n]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s;
  }
  function trimNum(v, digits) {
    var n = Number(v);
    if (!isFinite(n)) return '0';
    return String(Number(n.toFixed(digits)));
  }
  function arraysClose(a, b, tol) {
    if (!a || !b || a.length !== b.length) return false;
    for (var i = 0; i < a.length; i++) if (Math.abs(a[i] - b[i]) > tol) return false;
    return true;
  }

  var toastTimer = null;
  function toast(msg, ms) {
    var el = $('toast');
    if (!el) return;
    el.textContent = msg;
    el.classList.add('show');
    clearTimeout(toastTimer);
    toastTimer = setTimeout(function () { el.classList.remove('show'); }, ms || 2600);
  }

  function download(filename, text, mime) {
    var blob = new Blob([text], { type: mime + ';charset=utf-8' });
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url;
    a.download = filename;
    a.style.display = 'none';
    document.body.appendChild(a);
    a.click();
    setTimeout(function () {
      try { a.remove(); } catch (e) {}
      URL.revokeObjectURL(url);
    }, 1200);
  }

  /* ---------------- 状态 ---------------- */
  var state = {
    raw: baseRaw.slice(),
    weights: null,
    scores: null,
    ranks: null,
    preset: 'ensemble',
    blocked: false
  };
  var els = {};
  var rowsUi = [];   // 图表行（按 car id）
  var tableUi = [];  // 表格行（按 car id）

  /* ---------------- 自检渲染（先于 UI 运行，独立于图表） ---------------- */
  function renderSelfCheck() {
    var root = document.documentElement;
    var res;
    try {
      res = Core.runSelfCheck(payload);
    } catch (err) {
      root.dataset.selftest = 'fail';
      root.dataset.selftestError = String((err && err.message) || err);
      var o = $('scOverall');
      if (o) { o.textContent = '✗ 自检异常'; o.className = 'sc-chip bad'; }
      return null;
    }
    api.selfcheck = res;
    root.dataset.selftest = res.ok ? 'pass' : 'fail';
    root.dataset.selftestKnown = res.known.passed + '/' + res.known.total;
    root.dataset.selftestRandom = res.random.passed + '/' + res.random.total;
    root.dataset.selftestMaxDiff = res.maxAbsDiff.toExponential(3);
    root.dataset.selftestRankMismatch = String(res.rankMismatches);
    root.dataset.selftestBaselineDiff = res.baseline.maxAbsDiff.toExponential(3);
    root.dataset.selftestBaselineRankMismatch = String(res.baseline.rankMismatches);
    root.dataset.selftestGuards = res.guards.pass ? 'pass' : 'fail';

    function weightStr(w, digits) {
      return w.map(function (v, j) { return metrics[j].short + ' ' + (v * 100).toFixed(digits) + '%'; }).join(' · ');
    }

    // 3 组已知权重：每组展示 R 期望分 vs JS 实测分（期望前三）
    var marks = ['①', '②', '③'];
    var knownHtml = res.known.details.map(function (d, idx) {
      var rows = d.samples.map(function (s) {
        return '<tr>' +
          '<td class="sc-model">' + esc(s.model) + '</td>' +
          '<td class="num">' + s.expected.toFixed(6) + '</td>' +
          '<td class="num">' + s.actual.toFixed(6) + '</td>' +
          '<td class="num">' + s.absDiff.toExponential(2) + '</td>' +
          '<td class="num">' + s.expectedRank + ' → ' + s.actualRank + '</td>' +
        '</tr>';
      }).join('');
      return '<div class="sc-case">' +
        '<div class="sc-case-head">' +
          '<span class="sc-case-name">' + (marks[idx] || (idx + 1)) + ' ' + esc(d.name) + '</span>' +
          '<span class="sc-case-w">' + esc(weightStr(d.weights, 2)) + '</span>' +
          '<span class="sc-res ' + (d.passed ? 'ok' : 'bad') + '">' +
            (d.passed ? '✓ 通过' : '✗ 未通过') + ' · 最大 |Δ| = ' + fmtSci(d.maxAbsDiff) +
          '</span>' +
        '</div>' +
        '<table class="sc-table">' +
          '<thead><tr><th>车型（期望前三）</th><th>R 期望分</th><th>JS 实测分</th><th>|差|</th><th>名次 R → JS</th></tr></thead>' +
          '<tbody>' + rows + '</tbody>' +
        '</table>' +
      '</div>';
    }).join('');
    $('scKnownCases').innerHTML = knownHtml;

    // 20 组随机权重明细
    var rrows = res.random.details.map(function (d) {
      var no = String(d.id).replace(/^random_/, '');
      return '<tr>' +
        '<td class="num">' + esc(no) + '</td>' +
        '<td class="sc-wts">' + esc(weightStr(d.weights, 1)) + '</td>' +
        '<td class="num">' + fmtSci(d.maxAbsDiff) + '</td>' +
        '<td class="num">' + d.rankMismatches + '</td>' +
        '<td><span class="mini ' + (d.passed ? 'ok' : 'bad') + '">' + (d.passed ? '通过' : '失败') + '</span></td>' +
      '</tr>';
    }).join('');
    $('scRandomBody').innerHTML = rrows;
    $('scRandomSummary').textContent = res.random.passed + '/' + res.random.total + ' 通过 · 最大 |Δ| ' +
      fmtSci(res.random.maxAbsDiff) + ' · 名次不一致 ' + res.random.rankMismatches;

    // 守卫
    $('scGuards').innerHTML = res.guards.items.map(function (g) {
      return '<span class="guard ' + (g.pass ? 'ok' : 'bad') + '">' + (g.pass ? '✓' : '✗') + ' ' + esc(g.label) + '</span>';
    }).join('');

    // 摘要徽章
    function setBadge(id, text, ok) {
      var el = $(id);
      if (!el) return;
      el.textContent = text;
      var box = el.parentElement;
      if (box) { box.classList.toggle('ok', !!ok); box.classList.toggle('bad', !ok); }
    }
    setBadge('scKnown', res.known.passed + '/' + res.known.total, res.known.passed === res.known.total);
    setBadge('scRandom', res.random.passed + '/' + res.random.total, res.random.passed === res.random.total);
    setBadge('scMax', fmtSci(res.maxAbsDiff), res.maxAbsDiff <= TOL);
    setBadge('scRank', String(res.rankMismatches), res.rankMismatches === 0);
    var overall = $('scOverall');
    overall.textContent = res.ok ? '✓ 全部通过' : '✗ 存在失败';
    overall.className = 'sc-chip ' + (res.ok ? 'ok' : 'bad');
    $('scBaselineNote').textContent = '基准集成权重回放：' + (res.baseline.passed ? '通过' : '未通过') +
      '（最大 |Δ| ' + fmtSci(res.baseline.maxAbsDiff) + '，名次不一致 ' + res.baseline.rankMismatches +
      '） · 随机种子 ' + payload.selfcheck.random.seed + ' · 容差 ' + TOL;
    return res;
  }

  /* ---------------- 图表 ---------------- */
  var CH = { W: 980, X0: 200, PLOT_W: 700, TOP: 40, ROW_H: 24, BAR_H: 14, BAR_Y: 5 };

  function orderOf(scores, ranks) {
    var idx = cars.map(function (_, i) { return i; });
    idx.sort(function (a, b) {
      return (scores[b] - scores[a]) ||
             (ranks[a] - ranks[b]) ||
             (cars[a].baseRank - cars[b].baseRank) ||
             (a - b);
    });
    return idx;
  }

  function gradeLabel(key) {
    var g = gradeMap[key];
    return g ? (g.label + ' ' + g.label_cn) : String(key);
  }

  function buildChart() {
    var svg = els.chart;
    var H = CH.TOP + N * CH.ROW_H + 8;
    svg.setAttribute('viewBox', '0 0 ' + CH.W + ' ' + H);
    svg.setAttribute('preserveAspectRatio', 'xMidYMin meet');
    var html = '';
    html += '<g class="axis" aria-hidden="true">';
    html += '<text class="ax-title" x="38" y="15">综合分（0–100，越高越好）</text>';
    [0, 20, 40, 60, 80, 100].forEach(function (v) {
      var x = CH.X0 + CH.PLOT_W * v / 100;
      html += '<line class="grid' + (v === 0 ? ' base' : '') + '" x1="' + x + '" y1="24" x2="' + x + '" y2="' + (H - 6) + '"></line>';
      html += '<text class="tk" x="' + x + '" y="15" text-anchor="middle">' + v + '</text>';
    });
    html += '</g>';
    cars.forEach(function (c, i) {
      var g = gradeMap[c.grade] || { color: '#94a3b8' };
      html += '<g class="bar-row" data-id="' + i + '">' +
        '<rect class="row-bg" x="4" y="1" width="' + (CH.W - 8) + '" height="22" rx="7"></rect>' +
        '<text class="rk" x="26" y="16" text-anchor="end">' + c.baseRank + '</text>' +
        '<text class="md" x="38" y="16">' + esc(c.model) + '</text>' +
        '<rect class="bar" x="' + CH.X0 + '" y="' + CH.BAR_Y + '" width="0" height="' + CH.BAR_H + '" rx="4" fill="' + g.color + '"></rect>' +
        '<text class="sc" x="' + CH.X0 + '" y="16">0</text>' +
        '<title></title>' +
      '</g>';
    });
    svg.innerHTML = html;
    rowsUi.length = 0;
    Array.prototype.forEach.call(svg.querySelectorAll('.bar-row'), function (g) {
      var id = Number(g.getAttribute('data-id'));
      rowsUi[id] = {
        g: g,
        rk: g.querySelector('.rk'),
        bar: g.querySelector('.bar'),
        sc: g.querySelector('.sc'),
        title: g.querySelector('title')
      };
    });
  }

  function updateChart() {
    if (!state.scores || !state.ranks || !state.weights) return;
    var order = orderOf(state.scores, state.ranks);
    order.forEach(function (ci, pos) {
      var row = rowsUi[ci];
      if (!row) return;
      var y = CH.TOP + pos * CH.ROW_H;
      row.g.style.transform = 'translateY(' + y + 'px)';
      row.g.setAttribute('transform', 'translate(0,' + y + ')');
      var rank = state.ranks[ci];
      row.rk.textContent = rank;
      row.rk.setAttribute('class', 'rk' + (rank <= 3 ? ' top3' : ''));
      var s = state.scores[ci];
      var bw = Math.max(0, Math.min(CH.PLOT_W, s / 100 * CH.PLOT_W));
      row.bar.style.width = bw + 'px';
      row.bar.setAttribute('width', bw.toFixed(2));
      row.sc.setAttribute('x', (CH.X0 + bw + 8).toFixed(2));
      row.sc.textContent = s.toFixed(2);
      var contrib = metrics.map(function (m, j) {
        return m.short + ' ' + (state.weights[j] * cars[ci].pct[j]).toFixed(1);
      }).join(' · ');
      row.title.textContent = '第 ' + rank + ' 名 · ' + cars[ci].model + '\n综合分 ' + s.toFixed(2) +
        ' · ' + gradeLabel(cars[ci].grade) + '\n加权贡献：' + contrib;
    });
  }

  /* ---------------- 表格 ---------------- */
  function deltaHtml(d) {
    if (d > 0) {
      return '<span class="delta up" title="较基准上升 ' + d + ' 位（基准 − 当前 = +' + d + '）"><span class="arr">▲</span>+' + d + '</span>';
    }
    if (d < 0) {
      return '<span class="delta down" title="较基准下降 ' + (-d) + ' 位（基准 − 当前 = ' + d + '）"><span class="arr">▼</span>−' + (-d) + '</span>';
    }
    return '<span class="delta flat" title="与基准排名一致（基准 − 当前 = 0）">0</span>';
  }

  function buildTable() {
    var head = '<tr>' +
      '<th class="c-rank" scope="col">排名</th>' +
      '<th class="c-model" scope="col">车型</th>' +
      '<th class="c-level" scope="col">level</th>' +
      '<th class="c-grade" scope="col">分级</th>';
    metrics.forEach(function (m) {
      head += '<th class="c-pct" scope="col">' + esc(m.label) + '<small>' + esc(m.unit) + '</small></th>';
    });
    head += '<th class="c-score" scope="col">综合分</th>' +
            '<th class="c-delta" scope="col">名次差<small>基准 − 当前</small></th></tr>';
    els.thead.innerHTML = head;

    var body = '';
    cars.forEach(function (c, i) {
      var g = gradeMap[c.grade] || { label: c.grade, label_cn: c.grade, color: '#94a3b8' };
      var pctCells = '';
      metrics.forEach(function (m, j) {
        var v = c.pct[j];
        pctCells += '<td class="c-pct"><div class="pct">' +
          '<span class="pct-fill" style="width:' + clamp(v, 0, 100).toFixed(2) + '%;background:' + m.color + '"></span>' +
          '<span class="pct-v">' + v.toFixed(1) + '</span></div></td>';
      });
      body += '<tr data-id="' + i + '">' +
        '<td class="c-rank"><span class="rn">' + c.baseRank + '</span></td>' +
        '<td class="c-model"><span class="m-name" title="' + esc(c.model) + '">' + esc(c.model) + '</span></td>' +
        '<td class="c-level"><span class="lv">' + esc(c.level) + '</span></td>' +
        '<td class="c-grade"><span class="gtag" title="' + esc(g.label) + ' · ' + esc(g.label_cn) + '"><i style="background:' + g.color + '"></i>' + esc(g.label) + '</span></td>' +
        pctCells +
        '<td class="c-score"><b class="cs">' + c.baseScore.toFixed(2) + '</b></td>' +
        '<td class="c-delta"><span class="cd"><span class="delta flat">0</span></span></td>' +
      '</tr>';
    });
    els.tbody.innerHTML = body;
    tableUi.length = 0;
    Array.prototype.forEach.call(els.tbody.querySelectorAll('tr'), function (tr) {
      var id = Number(tr.getAttribute('data-id'));
      tableUi[id] = {
        tr: tr,
        rn: tr.querySelector('.rn'),
        cs: tr.querySelector('.cs'),
        cd: tr.querySelector('.cd')
      };
    });
  }

  function updateTable() {
    if (!state.scores || !state.ranks) return;
    var order = orderOf(state.scores, state.ranks);
    order.forEach(function (ci) {
      var row = tableUi[ci];
      if (!row) return;
      var rank = state.ranks[ci];
      row.rn.textContent = rank;
      row.tr.classList.toggle('is-top3', rank <= 3);
      row.cs.textContent = state.scores[ci].toFixed(2);
      row.tr.setAttribute('data-rank', String(rank));
      row.tr.setAttribute('data-score', state.scores[ci].toFixed(6));
      row.cd.innerHTML = deltaHtml(cars[ci].baseRank - rank);
      els.tbody.appendChild(row.tr);
    });
  }

  /* ---------------- 摘要 ---------------- */
  function updateStats() {
    if (!state.scores || !state.ranks) return;
    var order = orderOf(state.scores, state.ranks);
    var top = order[0];
    var tg = gradeMap[cars[top].grade] || { label_cn: cars[top].grade };
    els.statTopName.textContent = cars[top].model;
    els.statTopName.title = cars[top].model;
    els.statTopMeta.innerHTML = '综合分 <b>' + state.scores[top].toFixed(2) + '</b> · 第 ' +
      state.ranks[top] + ' 名 · ' + esc(tg.label_cn || tg.label || '');

    var up = null, down = null;
    for (var i = 0; i < N; i++) {
      var d = cars[i].baseRank - state.ranks[i];
      if (d > 0) {
        if (!up || d > up.d || (d === up.d && state.ranks[i] < state.ranks[up.i])) up = { i: i, d: d };
      } else if (d < 0) {
        var ad = -d;
        if (!down || ad > down.d || (ad === down.d && state.ranks[i] < state.ranks[down.i])) down = { i: i, d: ad };
      }
    }
    if (up) {
      els.statUpName.textContent = cars[up.i].model;
      els.statUpName.title = cars[up.i].model;
      els.statUpMeta.innerHTML = '<b class="up-txt">▲ 上升 ' + up.d + ' 位</b> · 现第 ' + state.ranks[up.i] +
        ' 名（基准第 ' + cars[up.i].baseRank + ' 名）';
    } else {
      els.statUpName.textContent = '—';
      els.statUpMeta.textContent = '与集成权重基准一致';
    }
    if (down) {
      els.statDownName.textContent = cars[down.i].model;
      els.statDownName.title = cars[down.i].model;
      els.statDownMeta.innerHTML = '<b class="down-txt">▼ 下降 ' + down.d + ' 位</b> · 现第 ' + state.ranks[down.i] +
        ' 名（基准第 ' + cars[down.i].baseRank + ' 名）';
    } else {
      els.statDownName.textContent = '—';
      els.statDownMeta.textContent = '与集成权重基准一致';
    }
  }

  /* ---------------- 权重显示 / 状态 ---------------- */
  function paintRawControls(raw) {
    for (var j = 0; j < M; j++) {
      var r = els.ranges[j], n = els.nums[j];
      r.value = String(raw[j]);
      r.style.setProperty('--fill', clamp(raw[j], 0, 100) + '%');
      n.value = fmtRaw(raw[j]);
      n.title = '原始权重：' + raw[j] + '（0–100）';
    }
  }

  function paintShares(weights, raw, blocked) {
    var rawSum = 0;
    for (var k = 0; k < raw.length; k++) rawSum += Number(raw[k]) || 0;
    els.rawSum.textContent = (blocked ? 0 : rawSum).toFixed(2);
    els.normSum.textContent = blocked ? '—（权重合计为 0）' : '自动归一化 · Σw = 1.0000';
    for (var j = 0; j < M; j++) {
      var w = blocked ? 0 : weights[j];
      var share = blocked ? '—' : (w * 100).toFixed(1) + '%';
      els.shares[j].textContent = share;
      els.shares[j].title = blocked ? '权重合计为 0' : '归一化占比 ' + (w * 100).toFixed(2) + '%（w / Σw）';
      els.mixVals[j].textContent = blocked ? '—' : (w * 100).toFixed(1) + '%';
      els.mixSegs[j].style.width = blocked ? '0%' : (w * 100).toFixed(3) + '%';
      els.mixSegs[j].title = metrics[j].label + '：' + (blocked ? '—' : (w * 100).toFixed(2) + '%');
      els.ranges[j].setAttribute('aria-valuetext', fmtRaw(raw[j]) + '（归一化 ' + share + '）');
    }
  }

  function setActivePreset(key) {
    els.presetBtns.forEach(function (btn) {
      var on = btn.dataset.preset === key;
      btn.classList.toggle('is-active', on);
      btn.setAttribute('aria-pressed', on ? 'true' : 'false');
    });
  }

  function paintStatus() {
    var txt;
    if (state.blocked) txt = '权重合计为 0 · 已保留上一次结果';
    else if (state.preset && presetMap[state.preset]) txt = '当前方案：' + presetMap[state.preset].label;
    else txt = '当前方案：自定义权重';
    els.statusText.textContent = txt;
    els.statusDot.classList.toggle('warn', state.blocked);
  }

  /* ---------------- 状态迁移 ---------------- */
  function readRaw() {
    return els.ranges.map(function (el) {
      var v = Number(el.value);
      return isFinite(v) ? clamp(v, 0, 100) : 0;
    });
  }

  function applySuccess(raw, res, presetKey) {
    state.raw = raw.slice();
    state.weights = res.weights.slice();
    state.scores = res.scores.slice();
    state.ranks = res.ranks.slice();
    state.preset = presetKey || null;
    state.blocked = false;
    els.zeroWarn.hidden = true;
    paintRawControls(state.raw);
    paintShares(state.weights, state.raw, false);
    setActivePreset(state.preset);
    paintStatus();
    updateChart();
    updateTable();
    updateStats();
  }

  function applyZero(raw) {
    state.raw = raw.slice();
    state.preset = null;
    state.blocked = true;
    els.zeroWarn.hidden = false;
    paintRawControls(state.raw);
    paintShares(null, state.raw, true);
    setActivePreset(null);
    paintStatus();
    // 图表 / 表格 / 摘要保持上一次有效结果，不清空、不除零
  }

  function evaluateRaw(raw, presetKey) {
    var res = Core.evaluate(P, raw);
    if (!res) { applyZero(raw); return false; }
    applySuccess(raw, res, presetKey);
    return true;
  }

  function applyPreset(key) {
    var p = presetMap[key];
    if (!p) return;
    var raw = p.weights.map(function (w) { return w * 100; });
    els.zeroWarn.hidden = true;
    evaluateRaw(raw, key);
  }

  function nudgeRange(idx, delta) {
    var cur = Number(els.ranges[idx].value);
    if (!isFinite(cur)) cur = 0;
    var v = clamp(cur + delta, 0, 100);
    v = Math.round(v * 100) / 100;
    els.ranges[idx].value = String(v);
    var raw = readRaw();
    evaluateRaw(raw, null);
  }

  function setRawWeights(arr) {
    if (!Array.isArray(arr) || arr.length !== M) return false;
    var raw = arr.map(function (v) {
      var n = Number(v);
      return isFinite(n) ? clamp(n, 0, 100) : 0;
    });
    paintRawControls(raw);
    evaluateRaw(raw, null);
    return true;
  }

  function getState() {
    return {
      preset: state.preset,
      blocked: state.blocked,
      raw: state.raw.slice(),
      weights: state.weights ? state.weights.slice() : null,
      scores: state.scores ? state.scores.slice() : null,
      ranks: state.ranks ? state.ranks.slice() : null
    };
  }

  /* ---------------- 导出 ---------------- */
  function snapshot() {
    var order = orderOf(state.scores, state.ranks);
    var presetLabel = state.preset && presetMap[state.preset] ? presetMap[state.preset].label : '自定义权重';
    return {
      generator: 'ZEE Car Performance · 交互式权重模拟器',
      generated_at: new Date().toISOString(),
      preset: state.preset || 'custom',
      preset_label: presetLabel,
      metric_order: metrics.map(function (m) { return m.key; }),
      formula: 'score = sum(normalized_weight * percentile); rank = rank(-score, ties.method="min")',
      raw_weights_sum: state.raw.reduce(function (s, v) { return s + Number(v || 0); }, 0),
      weights: metrics.map(function (m, j) {
        return {
          key: m.key, label: m.label, unit: m.unit,
          raw_weight: state.raw[j],
          normalized_weight: state.weights[j],
          normalized_percent: state.weights[j] * 100
        };
      }),
      baseline_weights: metrics.map(function (m, j) {
        return { key: m.key, label: m.label, normalized_weight: payload.baseline.weights[j] };
      }),
      ranking: order.map(function (ci) {
        return {
          rank: state.ranks[ci],
          model: cars[ci].model,
          level: cars[ci].level,
          grade: cars[ci].grade,
          pct: cars[ci].pct,
          score: state.scores[ci],
          baseline_rank: cars[ci].baseRank,
          rank_delta: cars[ci].baseRank - state.ranks[ci]
        };
      })
    };
  }

  function canExport() {
    if (state.blocked || !state.weights) {
      toast('权重合计为 0：请先调高至少一个权重或重置，再导出。');
      return false;
    }
    return true;
  }

  function exportJson() {
    if (!canExport()) return;
    var data = snapshot();
    var name = 'zee_weights_' + (state.preset || 'custom') + '_' + stamp() + '.json';
    download(name, JSON.stringify(data, null, 2) + '\n', 'application/json');
    toast('已导出 JSON：' + name + '（权重 + 完整排名快照）');
  }

  function exportWeightsCsv() {
    if (!canExport()) return;
    var rows = [['metric', 'label', 'unit', 'raw_weight', 'normalized_weight', 'normalized_percent']];
    metrics.forEach(function (m, j) {
      rows.push([m.key, m.label, m.unit, trimNum(state.raw[j], 6),
                 state.weights[j].toFixed(12), (state.weights[j] * 100).toFixed(6)]);
    });
    var csv = '\uFEFF' + rows.map(function (r) { return r.map(csvCell).join(','); }).join('\r\n') + '\r\n';
    var name = 'zee_weights_' + (state.preset || 'custom') + '_' + stamp() + '.csv';
    download(name, csv, 'text/csv');
    toast('已导出权重 CSV：' + name);
  }

  function exportRankCsv() {
    if (!canExport()) return;
    var header = ['rank', 'model', 'level', 'grade'].concat(
      metrics.map(function (m) { return 'pct_' + m.key; }),
      ['score', 'baseline_rank', 'rank_delta']
    );
    var order = orderOf(state.scores, state.ranks);
    var rows = [header];
    order.forEach(function (ci) {
      rows.push([state.ranks[ci], cars[ci].model, cars[ci].level, cars[ci].grade]
        .concat(cars[ci].pct.map(function (v) { return v.toFixed(6); }))
        .concat([state.scores[ci].toFixed(6), cars[ci].baseRank, cars[ci].baseRank - state.ranks[ci]]));
    });
    var csv = '\uFEFF' + rows.map(function (r) { return r.map(csvCell).join(','); }).join('\r\n') + '\r\n';
    var name = 'zee_ranking_' + (state.preset || 'custom') + '_' + stamp() + '.csv';
    download(name, csv, 'text/csv');
    toast('已导出排名 CSV：' + name + '（38 行）');
  }

  /* ---------------- 界面构建 ---------------- */
  function buildLegend() {
    els.legend.innerHTML = payload.meta.grades.map(function (g) {
      return '<span class="lg-item"><i class="lg-dot" style="background:' + g.color + '"></i><span>' +
        esc(g.label) + '</span><span class="lg-cn">' + esc(g.label_cn) + '</span></span>';
    }).join('');
  }

  function buildWeightControls() {
    els.weightList.innerHTML = metrics.map(function (m, j) {
      return '<div class="w-item" style="--accent:' + m.color + '">' +
        '<div class="w-head">' +
          '<label class="w-name" for="w-range-' + m.key + '">' +
            '<span class="w-dot" aria-hidden="true"></span>' +
            '<span>' + esc(m.label) + '</span>' +
            '<span class="w-unit">' + esc(m.unit) + ' · ' + esc(m.dir_text) + '</span>' +
          '</label>' +
          '<span class="w-share" id="w-share-' + m.key + '" title="归一化后的实际权重">—</span>' +
        '</div>' +
        '<div class="w-ctl">' +
          '<input class="w-range" id="w-range-' + m.key + '" type="range" min="0" max="100" step="any" value="' + fmtRaw(baseRaw[j]) + '" aria-label="' + esc(m.label) + '权重滑块（0–100）">' +
          '<input class="w-num" id="w-num-' + m.key + '" type="number" min="0" max="100" step="0.01" value="' + fmtRaw(baseRaw[j]) + '" aria-label="' + esc(m.label) + '原始权重数字输入（0–100）" title="原始权重（0–100）">' +
        '</div>' +
      '</div>';
    }).join('');
    els.ranges = metrics.map(function (m) { return $('w-range-' + m.key); });
    els.nums = metrics.map(function (m) { return $('w-num-' + m.key); });
    els.shares = metrics.map(function (m) { return $('w-share-' + m.key); });

    els.ranges.forEach(function (r, j) {
      r.addEventListener('input', function () {
        var v = Number(r.value);
        if (!isFinite(v)) v = 0;
        v = clamp(v, 0, 100);
        v = Math.round(v * 100) / 100;     // 用户拖动量化到 0.01
        r.value = String(v);
        evaluateRaw(readRaw(), null);
      });
      r.addEventListener('keydown', function (ev) {
        var step = ev.shiftKey ? 0.1 : 1;
        if (ev.key === 'ArrowRight' || ev.key === 'ArrowUp') {
          ev.preventDefault(); nudgeRange(j, step);
        } else if (ev.key === 'ArrowLeft' || ev.key === 'ArrowDown') {
          ev.preventDefault(); nudgeRange(j, -step);
        }
      });
    });
    els.nums.forEach(function (n, j) {
      function commit() {
        var v = Number(n.value);
        if (!isFinite(v)) v = 0;
        v = clamp(v, 0, 100);
        v = Math.round(v * 100) / 100;
        els.ranges[j].value = String(v);
        evaluateRaw(readRaw(), null);
      }
      n.addEventListener('change', commit);
      n.addEventListener('keydown', function (ev) {
        if (ev.key === 'Enter') { ev.preventDefault(); n.blur(); }
      });
    });

    els.mixBar.innerHTML = metrics.map(function (m) {
      return '<span class="mix-seg" style="background:' + m.color + '"></span>';
    }).join('');
    els.mixLegend.innerHTML = metrics.map(function (m) {
      return '<span class="ml-item"><i class="ml-swatch" style="background:' + m.color + '"></i>' +
        esc(m.short) + ' <b class="ml-val">—</b></span>';
    }).join('');
    els.mixSegs = Array.prototype.slice.call(els.mixBar.children);
    els.mixVals = Array.prototype.slice.call(els.mixLegend.querySelectorAll('.ml-val'));
  }

  function buildPresets() {
    els.presets.innerHTML = payload.presets.map(function (p) {
      var wstr = p.weights.map(function (w, j) { return metrics[j].short + ' ' + (w * 100).toFixed(1) + '%'; }).join(' · ');
      return '<button type="button" class="preset' + (p.key === 'ensemble' ? ' is-wide' : '') + '" data-preset="' +
        esc(p.key) + '" aria-pressed="false" title="' + esc(wstr) + '">' +
        '<span class="preset-name">' + esc(p.label) + '</span>' +
        '<span class="preset-sub">' + esc(p.sub) + '</span>' +
      '</button>';
    }).join('');
    els.presetBtns = Array.prototype.slice.call(els.presets.querySelectorAll('.preset'));
    els.presetBtns.forEach(function (btn) {
      btn.addEventListener('click', function () { applyPreset(btn.dataset.preset); });
    });
  }

  /* ---------------- 启动时的 UI 级自检（同步执行，不闪烁） ---------------- */
  function runUiGuards() {
    var root = document.documentElement;
    var detail = {};
    try {
      // 1) 全 0 权重：显示提示、保留上一次结果
      var before = getState();
      setRawWeights([0, 0, 0, 0, 0]);
      var afterZero = getState();
      detail.zero = afterZero.blocked === true &&
        els.zeroWarn.hidden === false &&
        arraysClose(afterZero.scores, before.scores, 1e-12) &&
        arraysClose(afterZero.ranks, before.ranks, 0) &&
        !!afterZero.weights && arraysClose(afterZero.weights, before.weights, 1e-12);

      // 2) 等权预设按钮 → 与 R 期望的等权一致
      var eqBtn = els.presetBtns.filter(function (b) { return b.dataset.preset === 'equal'; })[0];
      if (eqBtn) eqBtn.click();
      var eqState = getState();
      var eqExpected = payload.selfcheck.known.filter(function (c) { return c.id === 'equal'; })[0];
      detail.equal = eqState.preset === 'equal' &&
        arraysClose(eqState.weights, [0.2, 0.2, 0.2, 0.2, 0.2], 1e-12) &&
        !!eqExpected && arraysClose(eqState.scores, eqExpected.scores, 1e-9) &&
        arraysClose(eqState.ranks, eqExpected.ranks, 0);

      // 3) 滑块 input 事件 → 实时归一化重算
      els.resetBtn.click();
      var base = getState();
      var others = base.raw.slice(1).reduce(function (s, v) { return s + v; }, 0);
      var r0 = els.ranges[0];
      r0.value = '42';
      r0.dispatchEvent(new Event('input', { bubbles: true }));
      var slid = getState();
      detail.slider = slid.preset === null && !slid.blocked &&
        Math.abs(slid.weights[0] - 42 / (42 + others)) < 1e-9 &&
        els.nums[0].value === '42';

      // 4) 数字框 change 事件 → 同样实时重算
      var n0 = els.nums[0];
      n0.value = '33.33';
      n0.dispatchEvent(new Event('change', { bubbles: true }));
      var numState = getState();
      detail.number = numState.preset === null && !numState.blocked &&
        Math.abs(numState.weights[0] - 33.33 / (33.33 + others)) < 1e-9;

      // 5) 重置回集成权重 → 基准分 / 排名 / delta 归零 / 提示隐藏
      els.resetBtn.click();
      var back = getState();
      detail.reset = back.preset === 'ensemble' && back.blocked === false &&
        arraysClose(back.weights, payload.baseline.weights, 1e-12) &&
        arraysClose(back.scores, payload.baseline.scores, 1e-9) &&
        arraysClose(back.ranks, payload.baseline.ranks, 0) &&
        els.zeroWarn.hidden === true;

      // 6) 行数 / 预设数 / delta 初始值 / Blob 能力
      detail.chartRows = els.chart.querySelectorAll('.bar-row').length === N;
      detail.tableRows = els.tbody.querySelectorAll('tr').length === N;
      detail.presets = els.presetBtns.length === 5;
      var firstDelta = els.tbody.querySelector('.delta');
      detail.flatDelta = !!firstDelta && firstDelta.classList.contains('flat');
      detail.blob = typeof Blob === 'function' && typeof URL.createObjectURL === 'function';
      detail.exportButtons = !!($('exportJsonBtn') && $('exportWeightsCsvBtn') && $('exportRankCsvBtn'));
    } catch (err) {
      root.dataset.uiGuardError = String((err && err.message) || err);
      try { applyPreset('ensemble'); } catch (e2) {}
      return false;
    }
    var ok = Object.keys(detail).every(function (k) { return detail[k]; });
    root.dataset.uiGuards = ok ? 'pass' : 'fail';
    root.dataset.zeroGuard = detail.zero ? 'pass' : 'fail';
    root.dataset.sliderGuard = detail.slider ? 'pass' : 'fail';
    root.dataset.equalGuard = detail.equal ? 'pass' : 'fail';
    root.dataset.resetGuard = detail.reset ? 'pass' : 'fail';
    root.dataset.uiGuardDetail = JSON.stringify(detail);
    return ok;
  }

  /* ---------------- 初始化 ---------------- */
  function initUI() {
    els = {
      weightList: $('weightList'), mixBar: $('mixBar'), mixLegend: $('mixLegend'),
      rawSum: $('rawSum'), normSum: $('normSum'), zeroWarn: $('zeroWarn'),
      presets: $('presets'), resetBtn: $('resetBtn'),
      exportJsonBtn: $('exportJsonBtn'), exportWeightsCsvBtn: $('exportWeightsCsvBtn'),
      exportRankCsvBtn: $('exportRankCsvBtn'),
      statusText: $('statusText'), statusDot: $('statusDot'),
      statTopName: $('statTopName'), statTopMeta: $('statTopMeta'),
      statUpName: $('statUpName'), statUpMeta: $('statUpMeta'),
      statDownName: $('statDownName'), statDownMeta: $('statDownMeta'),
      chart: $('rankChart'), legend: $('gradeLegend'),
      chartCount: $('chartCount'), tableCount: $('tableCount'),
      thead: $('rankThead'), tbody: $('rankTbody')
    };

    buildLegend();
    buildWeightControls();
    buildPresets();
    buildChart();
    buildTable();

    els.chartCount.textContent = N + ' 辆';
    els.tableCount.textContent = N + ' 辆 × ' + M + ' 指标';

    els.resetBtn.addEventListener('click', function () { applyPreset('ensemble'); });
    els.exportJsonBtn.addEventListener('click', exportJson);
    els.exportWeightsCsvBtn.addEventListener('click', exportWeightsCsv);
    els.exportRankCsvBtn.addEventListener('click', exportRankCsv);

    applyPreset('ensemble');
    runUiGuards();

    var root = document.documentElement;
    root.dataset.uiChartRows = String(els.chart.querySelectorAll('.bar-row').length);
    root.dataset.uiTableRows = String(els.tbody.querySelectorAll('tr').length);
    root.dataset.uiPresets = String(els.presetBtns.length);
    root.dataset.uiReady = 'true';

    // 首次绘制完成后再开启过渡动画（避免首屏从 0 飞入）
    requestAnimationFrame(function () {
      try { els.chart.classList.add('chart-anim'); } catch (e) {}
    });
  }

  /* ---------------- API（调试 / 校验 / UI 守卫） ---------------- */
  api.getState = getState;
  api.setRawWeights = setRawWeights;
  api.applyPreset = applyPreset;
  api.snapshot = snapshot;

  /* ---------------- 启动 ---------------- */
  renderSelfCheck();
  try {
    initUI();
  } catch (err) {
    document.documentElement.dataset.uiError = String((err && err.message) || err);
    if (window.console && console.error) console.error(err);
  }
})();
</script>

</body>
</html>
)-----"
}

# ---------------------------------------------------------------------
# 7. 无头浏览器执行 JS（Chrome / Edge；找不到则优雅退化）
# ---------------------------------------------------------------------
.wtsim_find_browser <- function() {
  cand <- character(0)
  env <- Sys.getenv("ZEE_BROWSER", "")
  if (nzchar(env)) cand <- c(cand, env)
  for (nm in c("chrome", "google-chrome", "chromium", "chromium-browser", "msedge", "microsoft-edge")) {
    p <- Sys.which(nm)
    if (nzchar(p)) cand <- c(cand, unname(p))
  }
  cand <- c(cand,
    "C:/Program Files/Google/Chrome/Application/chrome.exe",
    "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
    "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
    "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
    "/usr/bin/google-chrome", "/usr/bin/chromium", "/usr/bin/chromium-browser")
  cand <- unique(cand[nzchar(cand)])
  hit <- cand[file.exists(cand)]
  if (length(hit) > 0L) hit[1] else NA_character_
}

.wtsim_run_headless <- function(path, n_cars = 38L, n_metrics = 5L, timeout = 90) {
  browser <- .wtsim_find_browser()
  if (is.na(browser)) {
    return(list(engine = NA_character_, browser = NA_character_, available = FALSE,
                ran = FALSE, status = "unavailable", ok = NA,
                note = "未找到 Chrome/Edge；已使用内嵌自检数据 + R 端核对，未在 R 内执行 JS。"))
  }

  tmp <- tempfile("zee_wtsim_headless_")
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  html_tmp <- file.path(tmp, "sim.html")
  ok_copy <- file.copy(path, html_tmp, overwrite = TRUE)
  if (!isTRUE(ok_copy)) {
    return(list(engine = "headless", browser = basename(browser), available = TRUE,
                ran = FALSE, status = "error", ok = NA, note = "无法复制 HTML 到临时目录。"))
  }
  prof <- file.path(tmp, "profile")
  dir.create(prof, showWarnings = FALSE)
  out_file <- file.path(tmp, "dom.html")
  err_file <- file.path(tmp, "chrome.log")
  url <- paste0("file:///", gsub("\\\\", "/", html_tmp))
  args <- c("--headless=new", "--disable-gpu", "--no-sandbox", "--hide-scrollbars",
            "--no-first-run", "--no-default-browser-check", "--disable-extensions",
            "--disable-background-networking", "--disable-component-update",
            "--disable-sync", "--mute-audio", "--allow-file-access-from-files",
            paste0("--user-data-dir=", gsub("\\\\", "/", prof)),
            "--window-size=1440,1400", "--virtual-time-budget=6000",
            "--dump-dom", url)

  t0 <- Sys.time()
  run_res <- tryCatch({
    if (requireNamespace("processx", quietly = TRUE)) {
      processx::run(browser, args, timeout = timeout, error_on_status = FALSE,
                    stdout = out_file, stderr = err_file, cleanup_tree = TRUE)
    } else {
      st <- system2(browser, args, stdout = out_file, stderr = err_file)
      list(status = st)
    }
  }, error = function(e) e)
  elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)

  base <- list(engine = "chrome-headless", browser = basename(browser), available = TRUE,
               ran = TRUE, elapsed_sec = elapsed)
  if (inherits(run_res, "error")) {
    return(c(base, list(status = "error", ok = NA,
                        note = paste0("无头浏览器执行失败：", conditionMessage(run_res)))))
  }
  if (!file.exists(out_file) || file.info(out_file)$size <= 0) {
    return(c(base, list(status = "error", ok = NA,
                        note = "无头浏览器未输出 DOM（可能在超时前未完成）。")))
  }

  raw_dom <- readBin(out_file, "raw", file.info(out_file)$size)
  dom <- rawToChar(raw_dom)
  Encoding(dom) <- "UTF-8"
  get_attr <- function(name) {
    m <- regexec(paste0('data-', name, '="([^"]*)"'), dom, perl = TRUE)
    r <- regmatches(dom, m)[[1]]
    if (length(r) >= 2L) r[2] else NA_character_
  }
  num_attr <- function(name) suppressWarnings(as.numeric(get_attr(name)))

  ui_ready   <- identical(get_attr("ui-ready"), "true")
  ui_guards  <- get_attr("ui-guards")
  zero_guard <- get_attr("zero-guard")
  slider_guard <- get_attr("slider-guard")
  equal_guard <- get_attr("equal-guard")
  reset_guard <- get_attr("reset-guard")
  selftest   <- get_attr("selftest")
  st_known   <- get_attr("selftest-known")
  st_random  <- get_attr("selftest-random")
  st_max     <- num_attr("selftest-max-diff")
  st_rm      <- num_attr("selftest-rank-mismatch")
  st_bdiff   <- num_attr("selftest-baseline-diff")
  st_brm     <- num_attr("selftest-baseline-rank-mismatch")
  st_guards  <- get_attr("selftest-guards")
  chart_rows <- num_attr("ui-chart-rows")
  table_rows <- num_attr("ui-table-rows")
  ui_presets <- num_attr("ui-presets")
  ui_error   <- get_attr("ui-error")
  sc_error   <- get_attr("selftest-error")

  expected_known  <- paste0(3L, "/", 3L)
  expected_random <- paste0(20L, "/", 20L)
  checks <- c(
    ui_ready = ui_ready,
    ui_guards = identical(ui_guards, "pass"),
    zero_guard = identical(zero_guard, "pass"),
    slider_guard = identical(slider_guard, "pass"),
    equal_guard = identical(equal_guard, "pass"),
    reset_guard = identical(reset_guard, "pass"),
    selftest_pass = identical(selftest, "pass"),
    selftest_known = identical(st_known, expected_known),
    selftest_random = identical(st_random, expected_random),
    selftest_max_diff_ok = isTRUE(is.finite(st_max) && st_max <= 1e-9),
    selftest_rank_ok = isTRUE(is.finite(st_rm) && st_rm == 0),
    selftest_baseline_ok = isTRUE(is.finite(st_bdiff) && st_bdiff <= 1e-9 &&
                                    is.finite(st_brm) && st_brm == 0),
    selftest_guards = identical(st_guards, "pass"),
    chart_rows_ok = isTRUE(is.finite(chart_rows) && chart_rows == n_cars),
    table_rows_ok = isTRUE(is.finite(table_rows) && table_rows == n_cars),
    presets_ok = isTRUE(is.finite(ui_presets) && ui_presets == 5)
  )
  no_error <- is.na(ui_error) && is.na(sc_error)
  passed <- all(checks) && no_error
  status <- if (passed) "pass" else "fail"

  list(
    engine = "chrome-headless", browser = basename(browser), available = TRUE, ran = TRUE,
    status = status, ok = passed, elapsed_sec = elapsed,
    known = st_known, random = st_random,
    max_abs_diff = st_max, rank_mismatches = st_rm,
    baseline_max_abs_diff = st_bdiff, baseline_rank_mismatches = st_brm,
    baseline_guard = st_guards,
    ui_ready = ui_ready, ui_guards = ui_guards,
    zero_guard = zero_guard, slider_guard = slider_guard,
    equal_guard = equal_guard, reset_guard = reset_guard,
    chart_rows = chart_rows, table_rows = table_rows, presets = ui_presets,
    ui_error = ui_error, selftest_error = sc_error,
    checks = checks,
    note = if (passed) "无头浏览器已执行页面 JS：20 组随机 + 3 组已知权重 + 基准 + UI 交互全部通过。"
           else paste0("无头浏览器校验未通过：", paste(names(checks)[!checks], collapse = ", "),
                       if (!no_error) "；页面报错", "")
  )
}

# ---------------------------------------------------------------------
# 8. 校验 run_weight_simulator_checks(sim)
# ---------------------------------------------------------------------
run_weight_simulator_checks <- function(sim, verbose = TRUE, run_js = TRUE) {
  .wtsim_ensure_cfg()
  .wtsim_ensure_scoring()
  path <- sim$path
  base_fail <- list(ok = FALSE, path = path, checks = c(file_exists = FALSE),
                    error = "HTML 文件不存在")
  if (is.null(path) || !file.exists(path)) {
    if (verbose) .log("校验失败：HTML 文件不存在：", path)
    return(base_fail)
  }
  size <- as.numeric(file.info(path)$size)
  raw <- readBin(path, "raw", size)
  bom <- length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  valid_utf8 <- isTRUE(validUTF8(txt))

  # ---- 提取内嵌 JSON ----
  json_txt <- NA_character_
  m <- regexec('(?s)<script id="sim-data" type="application/json">(.*?)</script>', txt, perl = TRUE)
  r <- regmatches(txt, m)[[1]]
  if (length(r) >= 2L) json_txt <- r[2]
  payload <- NULL
  json_ok <- FALSE
  if (!is.na(json_txt)) {
    payload <- tryCatch(jsonlite::fromJSON(json_txt, simplifyVector = FALSE), error = function(e) NULL)
    json_ok <- !is.null(payload)
  }

  metrics <- as.character(CFG$core_metrics)
  n_cars <- if (!is.null(sim$n_cars)) as.integer(sim$n_cars) else length(sim$models)
  n_metrics <- length(metrics)

  # ---- 结构 ----
  P_emb <- NULL; models_emb <- character(0)
  if (json_ok) {
    cars_l <- payload$cars
    if (is.list(cars_l) && length(cars_l) > 0L) {
      P_emb <- do.call(rbind, lapply(cars_l, function(c) as.numeric(unlist(c$pct))))
      models_emb <- vapply(cars_l, function(c) as.character(c$model), character(1))
    }
  }
  # JSON 解析后数值向量会丢失 names / colnames；先补回指标名，score_weighted() 依赖 names(w)。
  if (!is.null(P_emb) && ncol(P_emb) == n_metrics) colnames(P_emb) <- metrics
  structure_ok <- json_ok && !is.null(P_emb) &&
    nrow(P_emb) == n_cars && ncol(P_emb) == n_metrics &&
    length(models_emb) == n_cars && identical(models_emb, as.character(sim$models))
  pct_missing <- if (!is.null(P_emb)) sum(is.na(P_emb)) else NA_integer_
  pct_range_ok <- !is.null(P_emb) && all(is.finite(P_emb)) && min(P_emb) >= -1e-8 && max(P_emb) <= 100 + 1e-8
  pct_max_diff <- if (!is.null(P_emb)) .wtsim_max_abs(P_emb, sim$r_pct) else NA_real_
  pct_matches_r <- isTRUE(!is.na(pct_max_diff) && pct_max_diff < 1e-9)

  # ---- 基线 / 预设 ----
  w_emb <- s_emb <- r_emb <- NULL
  if (json_ok) {
    w_emb <- as.numeric(unlist(payload$baseline$weights))
    s_emb <- as.numeric(unlist(payload$baseline$scores))
    r_emb <- as.integer(unlist(payload$baseline$ranks))
  }
  baseline_weights_diff <- if (!is.null(w_emb)) .wtsim_max_abs(w_emb, sim$baseline$weights) else NA_real_
  baseline_scores_diff <- if (!is.null(s_emb)) .wtsim_max_abs(s_emb, sim$baseline$scores) else NA_real_
  baseline_ranks_same <- !is.null(r_emb) && identical(r_emb, as.integer(sim$baseline$ranks))
  baseline_weights_sum <- if (!is.null(w_emb)) sum(w_emb) else NA_real_

  # 用嵌入的 P + 嵌入的 w 在 R 端再算一遍，核对嵌入的 baseline 分数
  baseline_recompute_diff <- NA_real_
  baseline_recompute_ranks_same <- NA
  if (!is.null(P_emb) && !is.null(w_emb) && all(is.finite(w_emb)) && sum(w_emb) > 0) {
    w_re <- stats::setNames(w_emb, metrics)
    s_re <- as.numeric(score_weighted(as.data.frame(P_emb), w_re))
    r_re <- as.integer(rank(-s_re, ties.method = "min"))
    baseline_recompute_diff <- .wtsim_max_abs(s_re, s_emb)
    baseline_recompute_ranks_same <- identical(r_re, r_emb)
  }

  # 预设与 R 端一致
  preset_keys <- c("equal", "entropy", "critic", "ahp", "ensemble")
  presets_emb <- list(); preset_labels <- character(0); preset_max_diff <- NA_real_
  if (json_ok && is.list(payload$presets)) {
    for (p in payload$presets) {
      presets_emb[[as.character(p$key)]] <- as.numeric(unlist(p$weights))
      preset_labels <- c(preset_labels, as.character(p$label))
    }
  }
  presets_ok <- all(preset_keys %in% names(presets_emb))
  if (presets_ok) {
    diffs <- vapply(preset_keys, function(k) {
      d <- .wtsim_max_abs(presets_emb[[k]], sim$presets[[k]])
      if (is.na(d)) Inf else d
    }, numeric(1))
    preset_max_diff <- max(diffs)
    presets_ok <- preset_max_diff < 1e-9 &&
      all(vapply(preset_keys, function(k) abs(sum(presets_emb[[k]]) - 1) < 1e-9, logical(1)))
  }
  labels_ok <- all(c("等权", "熵权", "CRITIC", "AHP", "当前集成权重") %in% preset_labels)

  # ---- 自检期望值：与 R 公式核对 ----
  sc <- sim$selfcheck
  sc_known <- sc$known; sc_random <- sc$random$cases
  check_case <- function(c, P) {
    w <- as.numeric(unlist(c$weights)); s_exp <- as.numeric(unlist(c$scores)); r_exp <- as.integer(unlist(c$ranks))
    w <- w / sum(w)
    w <- stats::setNames(w, colnames(P))
    s_re <- as.numeric(score_weighted(as.data.frame(P), w))
    r_re <- as.integer(rank(-s_re, ties.method = "min"))
    list(diff = .wtsim_max_abs(s_re, s_exp), ranks_same = identical(r_re, r_exp), n = length(s_exp))
  }
  sc_known_res <- lapply(sc_known, check_case, P = sim$r_pct)
  sc_random_res <- lapply(sc_random, check_case, P = sim$r_pct)
  sc_known_diff <- if (length(sc_known_res)) max(vapply(sc_known_res, `[[`, numeric(1), "diff")) else NA_real_
  sc_random_diff <- if (length(sc_random_res)) max(vapply(sc_random_res, `[[`, numeric(1), "diff")) else NA_real_
  sc_known_ranks_ok <- all(vapply(sc_known_res, `[[`, logical(1), "ranks_same"))
  sc_random_ranks_ok <- all(vapply(sc_random_res, `[[`, logical(1), "ranks_same"))
  sc_counts_ok <- length(sc_known) == 3L && length(sc_random) == 20L
  sc_expected_ok <- sc_counts_ok && sc_known_ranks_ok && sc_random_ranks_ok &&
    isTRUE(sc_known_diff < 1e-9) && isTRUE(sc_random_diff < 1e-9)

  # 嵌入的 known 等权期望 vs R 的 s_equal / 等权排名
  eq_idx <- which(vapply(sc_known, function(c) identical(as.character(c$id), "equal"), logical(1)))
  equal_case <- if (length(eq_idx) > 0L) sc_known[[eq_idx[1]]] else NULL
  equal_embed_diff <- if (!is.null(equal_case)) .wtsim_max_abs(as.numeric(unlist(equal_case$scores)), sim$equal$scores) else NA_real_
  equal_embed_ranks_same <- !is.null(equal_case) && identical(as.integer(unlist(equal_case$ranks)), as.integer(sim$equal$ranks))

  # ---- 外部资源 / 离线 ----
  http_refs <- regmatches(txt, gregexpr("https?://[^\"'<> )]+", txt, perl = TRUE))[[1]]
  if (length(http_refs) == 1L && identical(http_refs, character(0))) http_refs <- character(0)
  http_refs <- http_refs[!grepl("^https?://www\\.w3\\.org/", http_refs)]  # 仅允许 xmlns
  tag_refs <- regmatches(txt, gregexpr("(?i)<(?:script|link|img|iframe|source|audio|video)\\b[^>]*\\b(?:src|href)\\s*=", txt, perl = TRUE))[[1]]
  css_refs <- regmatches(txt, gregexpr("(?i)@import|url\\(\\s*['\"]?(?:https?:)?//", txt, perl = TRUE))[[1]]
  net_calls <- regmatches(txt, gregexpr("(?i)\\bfetch\\s*\\(|XMLHttpRequest|WebSocket\\s*\\(|navigator\\.sendBeacon|\\bimport\\s*\\(", txt, perl = TRUE))[[1]]
  forbidden <- c("cdn.jsdelivr.net", "unpkg.com", "cdnjs.cloudflare.com", "fonts.googleapis.com",
                 "fonts.gstatic.com", "plotly", "requirejs", "googleapis")
  txt_lower <- tolower(txt)
  forbidden_hits <- forbidden[vapply(forbidden, function(f) grepl(tolower(f), txt_lower, fixed = TRUE), logical(1))]
  external_ok <- length(http_refs) == 0L && length(tag_refs) == 0L && length(css_refs) == 0L &&
    length(net_calls) == 0L && length(forbidden_hits) == 0L

  # ---- 边界 / 功能静态检查 ----
  feature_txt <- c(
    "所有权重均为 0" = "无法计算排名提示",
    "重置为集成权重" = "重置按钮",
    "导出权重 JSON" = "JSON 导出按钮",
    "导出权重 CSV" = "权重 CSV 导出按钮",
    "导出排名 CSV" = "排名 CSV 导出按钮",
    "ZEEWeightCore" = "纯 JS 评分核心",
    "runSelfCheck" = "JS 自检函数",
    "URL.createObjectURL" = "Blob 下载",
    "normalizeWeights" = "归一化函数",
    "rankMin" = "排名函数",
    "weightedScores" = "加权求和函数",
    "addEventListener('input'" = "滑块 input 监听"
  )
  feature_ok <- vapply(names(feature_txt), function(k) grepl(k, txt, fixed = TRUE), logical(1))
  names(feature_ok) <- unname(feature_txt)

  # ---- JS 运行时校验（可选） ----
  js <- if (isTRUE(run_js)) {
    tryCatch(.wtsim_run_headless(path, n_cars = n_cars, n_metrics = n_metrics),
             error = function(e) list(engine = NA_character_, available = FALSE, ran = FALSE,
                                      status = "error", ok = NA,
                                      note = paste0("无头浏览器校验异常：", conditionMessage(e))))
  } else {
    list(engine = NA_character_, available = FALSE, ran = FALSE, status = "skipped", ok = NA,
         note = "run_js = FALSE：跳过浏览器内 JS 执行；使用内嵌自检数据 + R 端核对。")
  }
  js_ok <- if (identical(js$status, "pass")) TRUE else if (identical(js$status, "fail")) FALSE else NA

  integrity <- sim$integrity
  tbl_score_ok <- is.na(integrity$baseline_vs_score_tbl_max_diff) ||
    isTRUE(integrity$baseline_vs_score_tbl_max_diff < 1e-9)
  tbl_rank_ok <- is.na(integrity$baseline_vs_score_tbl_rank_identical) ||
    isTRUE(integrity$baseline_vs_score_tbl_rank_identical)
  attr_p_ok <- is.na(integrity$attr_p_aligned_max_diff) ||
    isTRUE(integrity$attr_p_aligned_max_diff < 1e-9)
  equal_score_ok <- is.na(integrity$equal_vs_s_equal_max_diff) ||
    isTRUE(integrity$equal_vs_s_equal_max_diff < 1e-9)
  equal_rank_ok <- is.na(integrity$equal_ranks_vs_s_equal_identical) ||
    isTRUE(integrity$equal_ranks_vs_s_equal_identical)

  checks <- c(
    file_exists = TRUE,
    size_under_500kb = size < 500 * 1024,
    size_bytes_matches = isTRUE(all.equal(size, as.numeric(sim$size_bytes))),
    utf8_valid = valid_utf8,
    no_bom = !bom,
    json_embedded = json_ok,
    structure_38x5 = structure_ok,
    pct_no_missing = isTRUE(pct_missing == 0L),
    pct_range_0_100 = pct_range_ok,
    pct_matches_r = pct_matches_r,
    attr_p_aligned = attr_p_ok,
    baseline_weights_match = isTRUE(!is.na(baseline_weights_diff) && baseline_weights_diff < 1e-9 && abs(baseline_weights_sum - 1) < 1e-9),
    baseline_scores_match = isTRUE(!is.na(baseline_scores_diff) && baseline_scores_diff < 1e-9),
    baseline_ranks_match = baseline_ranks_same,
    baseline_recompute_r = isTRUE(!is.na(baseline_recompute_diff) && baseline_recompute_diff < 1e-9 && isTRUE(baseline_recompute_ranks_same)),
    baseline_matches_score_tbl = tbl_score_ok && tbl_rank_ok,
    presets_match = presets_ok,
    preset_labels = labels_ok,
    equal_consistent_with_s_equal = equal_score_ok && equal_rank_ok &&
      isTRUE(!is.na(equal_embed_diff) && equal_embed_diff < 1e-9) && equal_embed_ranks_same,
    selfcheck_counts_3_20 = sc_counts_ok,
    selfcheck_expected_matches_r = sc_expected_ok && isTRUE(!is.na(sc_known_diff) && sc_known_diff < 1e-9) &&
      isTRUE(!is.na(sc_random_diff) && sc_random_diff < 1e-9),
    no_external_refs = external_ok,
    features_present = all(feature_ok),
    js_selfcheck_pass = js_ok
  )

  all_ok <- all(checks, na.rm = TRUE)
  res <- list(
    ok = isTRUE(all_ok),
    all_passed = isTRUE(all_ok),
    path = path,
    size_bytes = size,
    size_kb = round(size / 1024, 1),
    checked_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    checks = checks,
    encoding = list(valid_utf8 = valid_utf8, bom = bom),
    external = list(ok = external_ok, http_refs = http_refs, tag_refs = tag_refs,
                    css_refs = css_refs, net_calls = net_calls, forbidden = forbidden_hits,
                    note = "仅允许 xmlns；本页未引用任何外部 http(s) 资源。"),
    structure = list(ok = structure_ok, n_cars = if (!is.null(P_emb)) nrow(P_emb) else NA_integer_,
                     n_metrics = if (!is.null(P_emb)) ncol(P_emb) else NA_integer_,
                     models_unique = length(unique(models_emb)),
                     pct_missing = pct_missing,
                     pct_min = if (!is.null(P_emb)) min(P_emb) else NA_real_,
                     pct_max = if (!is.null(P_emb)) max(P_emb) else NA_real_),
    data = list(ok = all(checks[c("pct_matches_r", "baseline_weights_match", "baseline_scores_match",
                                   "baseline_ranks_match", "baseline_recompute_r", "attr_p_aligned")], na.rm = TRUE),
                pct_embedded_max_diff = pct_max_diff,
                baseline_weights_max_diff = baseline_weights_diff,
                baseline_scores_max_diff = baseline_scores_diff,
                baseline_ranks_identical = baseline_ranks_same,
                baseline_recompute_max_diff = baseline_recompute_diff,
                baseline_recompute_ranks_identical = baseline_recompute_ranks_same,
                baseline_vs_score_tbl_max_diff = integrity$baseline_vs_score_tbl_max_diff,
                baseline_vs_score_tbl_rank_identical = integrity$baseline_vs_score_tbl_rank_identical,
                attr_p_aligned_max_diff = integrity$attr_p_aligned_max_diff,
                attr_p_order_present = integrity$attr_p_order_present,
                equal_vs_s_equal_max_diff = integrity$equal_vs_s_equal_max_diff,
                equal_ranks_vs_s_equal_identical = integrity$equal_ranks_vs_s_equal_identical,
                pct_source = integrity$pct_source,
                weights_source = integrity$weights_source,
                weights_basis = integrity$weights_basis),
    presets = list(ok = presets_ok, keys = names(presets_emb), labels = preset_labels,
                   max_diff = preset_max_diff),
    selfcheck = list(ok = sc_expected_ok, known_cases = length(sc_known), random_cases = length(sc_random),
                     known_max_expected_diff = sc_known_diff, random_max_expected_diff = sc_random_diff,
                     known_ranks_identical = sc_known_ranks_ok, random_ranks_identical = sc_random_ranks_ok,
                     equal_embedded_diff = equal_embed_diff, equal_ranks_identical = equal_embed_ranks_same,
                     tolerance = sc$tolerance, random_seed = sc$random$seed),
    features = feature_ok,
    js = js,
    note = paste0(
      "R 端核对：嵌入 P / 基线 / 预设 / 自检期望值均与 R 的 score_weighted() 一致；",
      "JS 端：", if (identical(js$status, "pass")) "无头浏览器实际执行并全部通过"
                 else if (identical(js$status, "fail")) "无头浏览器执行未通过"
                 else "未在 R 内执行（由 HTML 内置自检 + R 端核对兜底）", "。"
    )
  )
  if (verbose) {
    n_pass <- sum(checks, na.rm = TRUE); n_tot <- sum(!is.na(checks))
    .log("权重模拟器校验：", if (res$ok) "全部通过" else "存在失败", "（", n_pass, "/", n_tot, "）",
         "；大小 ", res$size_kb, " KB；无外部资源=", external_ok)
    .log("  R↔嵌入数据：P 差 ", format(pct_max_diff, digits = 3),
         "；基线分差 ", format(baseline_scores_diff, digits = 3),
         "；自检期望（3 已知 + 20 随机）最大差 ",
         format(max(c(sc_known_diff, sc_random_diff), na.rm = TRUE), digits = 3))
    if (!is.na(js$status)) {
      .log("  JS 运行时：", js$status, "（", .wtsim_or(js$engine, "—"), "；",
           .wtsim_or(js$note, ""), "）")
    }
    if (!res$ok) {
      bad <- names(checks)[!is.na(checks) & !checks]
      if (length(bad)) .log("  未通过项：", paste(bad, collapse = ", "))
    }
  }
  res
}

# ---------------------------------------------------------------------
# 9. 构建入口
# ---------------------------------------------------------------------
build_weight_simulator <- function(score_tbl,
                                   out = file.path(CFG$paths$output, "interactive", "weight_simulator.html"),
                                   verbose = TRUE) {
  .wtsim_ensure_cfg()
  .wtsim_ensure_scoring()

  prep <- .wtsim_prepare(score_tbl, verbose = verbose)
  payload <- .wtsim_payload(prep, verbose = verbose)
  json_txt <- as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, digits = 17,
                                            na = "null", null = "null", pretty = FALSE))
  if (grepl("</", json_txt, fixed = TRUE)) json_txt <- gsub("</", "<\\/", json_txt, fixed = TRUE)

  tpl <- .wtsim_html_template()
  parts <- strsplit(tpl, "__ZEE_PAYLOAD_JSON__", fixed = TRUE)[[1]]
  if (length(parts) != 2L) .wtsim_stop("HTML 模板占位符 __ZEE_PAYLOAD_JSON__ 异常（应恰好出现 1 次）。")
  html <- paste0(parts[1], json_txt, parts[2])
  Encoding(html) <- "UTF-8"

  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw(enc2utf8(html)), out)
  norm_path <- normalizePath(out, winslash = "/", mustWork = TRUE)
  size <- as.numeric(file.info(out)$size)
  if (verbose) .log("已生成权重模拟器：", norm_path, "（", sprintf("%.1f", size / 1024), " KB）")

  metrics <- prep$metrics
  sim <- list(
    path = norm_path,
    size_bytes = size,
    checks = NULL,
    n_cars = prep$n,
    n_metrics = length(metrics),
    metrics = metrics,
    models = prep$st$Model,
    r_pct = prep$P,
    baseline = prep$baseline,
    equal = prep$equal,
    presets = lapply(prep$methods[c("equal", "entropy", "critic", "ahp", "ensemble")], function(w) unname(as.numeric(w[metrics]))),
    selfcheck = prep$selfcheck,
    integrity = prep$integrity,
    alignment = list(source = prep$integrity$pct_source,
                     attr_p_order_present = prep$integrity$attr_p_order_present,
                     attr_p_aligned_max_diff = prep$integrity$attr_p_aligned_max_diff)
  )
  if (verbose) {
    .log("集成权重：", paste(sprintf("%s=%.4f", metrics, as.numeric(prep$w_ens[metrics])), collapse = "，"))
    .log("自检用例：3 组已知权重 + 20 组随机权重（seed = ", prep$selfcheck$random$seed, "）")
  }
  sim$checks <- run_weight_simulator_checks(sim, verbose = verbose)
  sim
}

# ---------------------------------------------------------------------
# 10. 直接运行（Rscript R/15_weight_simulator.R）：数据 → 评分 → 构建 → 校验
# ---------------------------------------------------------------------
if (sys.nframe() == 0L) {
  if (!exists("CFG", inherits = TRUE)) source("R/00_config.R")
  for (f in c("R/01_data.R", "R/02_external.R", "R/03_scoring.R")) source(file.path(CFG$root, f))
  cars <- load_our_cars(verbose = FALSE)
  st <- compute_scores(cars, verbose = FALSE)
  sim <- build_weight_simulator(st, verbose = TRUE)
  print(sim$checks$checks)
}
