# =====================================================================
# 08_viz.R — 可视化数据对比框架
# ---------------------------------------------------------------------
# 本模块负责把评分结果（score_tbl，由 03_scoring.R / 04_robustness.R 产出）
# 与原始车辆数据（cars，由 01_data.R 的 load_our_cars() 产出）渲染成：
#   * 7 张静态 PNG（统一 10 × 6 in，150 dpi，中文标题/轴标签）
#   * 2 个交互式 HTML（plotly；悬停显示明细）
#
# 导出函数（契约）：
#   plot_ranking(score_tbl, top_n = NULL, show_ci = TRUE)
#   plot_radar(score_tbl, models = NULL,
#              metrics = c("pct_hp","pct_torque","pct_maxsp","pct_spup","pct_weight"))
#   plot_parallel(score_tbl, metrics = NULL, color_by = "score")
#   plot_corr(cars, metrics = CFG$all_metrics, method = "spearman")
#   plot_grade_compare(score_tbl, metrics = c("hp","spup","weight","score"))
#   plot_alluvial(score_tbl, from = "grade", to = "cluster")
#   plot_method_agreement(score_tbl)
#   interactive_compare(score_tbl, metrics = NULL)   -> htmlwidget（同时写 compare.html）
#   interactive_ranking(score_tbl)                  -> htmlwidget（同时写 ranking.html）
#   render_all_figures(score_tbl, cars)              -> list(paths = chr)
#   mock_score_tbl(seed = NULL)                      -> 38 行冒烟测试假数据
#
# 稳健性区间口径（与 lead 约定，所有相关图均遵守）：
#   * ci_low / ci_high               = 名次置信区间（1–38 的名次尺度）
#   * score_ci_low / score_ci_high   = 综合分 0–100 的置信区间（04_robustness.R 新增列）
#   plot_ranking()：
#     - 条形长度 = score（0–100）；
#     - 误差条画 score_ci_low / score_ci_high（若两列存在且非全 NA）；
#     - 条形末端文本标注 "第 {rank} 名 [{ci_low}–{ci_high}]"；
#     - 若 score_ci_* 缺失但 ci_low/ci_high 存在：只标注名次区间，不画误差条；
#     - 两组列均缺失：误差条与名次区间标注都省略，图注写明“未提供稳健性区间”。
#
# 设计约束：
#   * 不改动 CFG 的全局主题（theme_set）；只做局部 theme() 增补；
#   * 所有分级配色统一来自 CFG$grade$colors（经 .viz_grade_pal()）；
#   * 每个绘图函数独立运行，输入含 NA 时不报错；无有效数据时返回带说明的空白 ggplot。
# =====================================================================

.libPaths(c("C:/Users/31150/AppData/Local/R/win-library/4.6", .libPaths()))

# ---- 0. 配置与依赖 ----------------------------------------------------
if (!exists("CFG", inherits = TRUE)) {
  .viz_root <- Sys.getenv("ZEE_PROJECT_ROOT", "")
  if (!nzchar(.viz_root) || !file.exists(file.path(.viz_root, "R", "00_config.R"))) {
    # 优先当前工作目录（项目根）；否则再由 --file= 的上级目录推断
    .viz_root <- getwd()
  }
  if (!file.exists(file.path(.viz_root, "R", "00_config.R"))) {
    .viz_cmd <- commandArgs(trailingOnly = FALSE)
    .viz_file <- sub("^--file=", "", .viz_cmd[grepl("^--file=", .viz_cmd)])
    .viz_root <- if (length(.viz_file) == 1L) {
      dirname(dirname(normalizePath(.viz_file, winslash = "/", mustWork = FALSE)))
    } else {
      getwd()
    }
  }
  if (!file.exists(file.path(.viz_root, "R", "00_config.R"))) {
    stop("无法定位项目根目录：请设置 ZEE_PROJECT_ROOT，或在项目根目录运行。")
  }
  source(file.path(.viz_root, "R", "00_config.R"), encoding = "UTF-8")
}

suppressPackageStartupMessages(library(ggplot2))

# ---- 1. 通用工具 ------------------------------------------------------

# 百分位指标的简短中文名（雷达图轴标签 / 平行坐标轴标签）
.viz_pct_short <- c(
  pct_hp     = "最大功率",
  pct_torque = "最大扭矩",
  pct_maxsp  = "最高车速",
  pct_spup   = "加速性能",
  pct_weight = "轻量化",
  pct_bkmr   = "制动性能"
)

# 非原始指标列的中文名
.viz_special_labels <- c(
  score        = "综合得分",
  rank         = "最终排名",
  cluster      = "聚类标签",
  s_equal      = "等权法",
  s_entropy    = "熵权法",
  s_critic     = "CRITIC 法",
  s_topsis     = "TOPSIS 法",
  s_pca        = "PCA 法",
  s_ahp        = "AHP 法",
  s_full       = "含制动完整分",
  p_sportscar  = "跑车概率（%）",
  ratio        = "推重比",
  pwr_kw       = "最大功率（kW）",
  torque_kw    = "扭矩功率比"
)

.viz_grade_cn <- c(General = "普通性能车", Advanced = "进阶性能车", Superior = "顶级性能车")

# 统一使用 CFG$grade$colors；未知分级 / 未分级用灰色兜底
.viz_grade_pal <- function(extra = character(0)) {
  pal <- c(General = "#3498db", Advanced = "#95a5a6", Superior = "#f1c40f")
  if (exists("CFG", inherits = TRUE) && !is.null(CFG$grade$colors)) {
    p <- CFG$grade$colors
    if (all(c("General", "Advanced", "Superior") %in% names(p))) {
      pal <- p[c("General", "Advanced", "Superior")]
    }
  }
  extra <- setdiff(as.character(extra), c(names(pal), "未分级"))
  c(pal, "未分级" = "grey75", stats::setNames(rep("grey65", length(extra)), extra))
}

# grade → 因子（NA / 空串显示为“未分级”）；未知值保留为额外水平（灰色）
.viz_grade_factor <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(x)] <- "未分级"
  extra <- setdiff(unique(x), c("General", "Advanced", "Superior", "未分级"))
  factor(x, levels = c("General", "Advanced", "Superior", "未分级", sort(extra)))
}

# 分级填充/颜色标度（自动读取 CFG$grade$colors，并补齐未分级/额外水平）
.viz_grade_scale <- function(x, aesthetic = c("fill", "colour"), title = "分级") {
  aesthetic <- match.arg(aesthetic)
  x_chr <- as.character(x)
  vals <- .viz_grade_pal(extra = unique(x_chr[!is.na(x_chr)]))
  labs <- c(.viz_grade_cn, "未分级" = "未分级")
  labs <- labs[names(vals)]
  labs[is.na(labs)] <- names(vals)[is.na(labs)]
  if (aesthetic == "fill") {
    scale_fill_manual(values = vals, labels = labs, name = title,
                      na.value = "grey75", drop = TRUE)
  } else {
    scale_colour_manual(values = vals, labels = labs, name = title,
                        na.value = "grey75", drop = TRUE)
  }
}

# 指标元信息：label / unit / direction / short / 是否百分位列
.viz_metric_info <- function(var) {
  var <- as.character(var)[1]
  is_pct <- startsWith(var, "pct_")
  base <- if (is_pct) substring(var, 5L) else var
  label <- var
  unit <- ""
  direction <- NA_character_
  if (exists("CFG", inherits = TRUE)) {
    hit <- integer(0)
    if (!is.null(CFG$metrics)) hit <- which(CFG$metrics$var == base)
    if (length(hit) == 1L) {
      label <- as.character(CFG$metrics$label[hit])
      unit <- as.character(CFG$metrics$unit[hit])
      direction <- as.character(CFG$metrics$direction[hit])
    } else if (!is.null(CFG$derived_metrics)) {
      hit2 <- which(CFG$derived_metrics$var == base)
      if (length(hit2) == 1L) {
        label <- as.character(CFG$derived_metrics$label[hit2])
        unit <- as.character(CFG$derived_metrics$unit[hit2])
        direction <- as.character(CFG$derived_metrics$direction[hit2])
      }
    }
  }
  if (!is_pct && var %in% names(.viz_special_labels)) {
    label <- unname(.viz_special_labels[var])
  }
  short <- if (var %in% names(.viz_pct_short)) unname(.viz_pct_short[var]) else label
  list(var = var, base = base, is_pct = is_pct, label = label, unit = unit,
       direction = direction, short = short)
}

# 指标中文名；with_unit = TRUE 时附单位；short = TRUE 时用雷达短名
.viz_label <- function(var, with_unit = FALSE, short = FALSE) {
  info <- .viz_metric_info(var)
  if (isTRUE(short)) return(info$short)
  if (isTRUE(with_unit) && nzchar(info$unit)) {
    return(paste0(info$label, "（", info$unit, "）"))
  }
  info$label
}

# 把任意数值指标转成 0–100 “越大越好”的百分位：
#   * pct_* 列：直接使用（契约：已按方向调整的外部百分位）
#   * 原始指标（hp / spup / weight / bkmr ...）：按方向做百分位秩变换
#   * score / s_* / p_* 等 0–100 得分列：原样返回；p_sportscar 由 0–1 放大到 0–100
#   * NA 一律保留为 NA
.viz_pct_value <- function(tbl, metric) {
  if (!metric %in% names(tbl)) return(rep(NA_real_, nrow(tbl)))
  v <- suppressWarnings(as.numeric(tbl[[metric]]))
  if (startsWith(metric, "pct_")) return(v)
  if (identical(metric, "p_sportscar")) return(v * 100)
  if (metric %in% c("score", "rank") || startsWith(metric, "s_") || startsWith(metric, "p_")) {
    return(v)
  }
  info <- .viz_metric_info(metric)
  n_ok <- sum(!is.na(v))
  if (n_ok < 2L) return(rep(NA_real_, length(v)))
  r <- rank(if (identical(info$direction, "lower")) -v else v,
            na.last = "keep", ties.method = "average")
  as.numeric((r - 1) / (n_ok - 1) * 100)
}

# 由 score 计算名次（若 rank 列全为 NA）；用于 rankings 的排序与标注
.viz_rank_of <- function(df) {
  n <- nrow(df)
  if ("rank" %in% names(df)) {
    r <- suppressWarnings(as.integer(df$rank))
    if (!all(is.na(r))) return(r)
  }
  if ("score" %in% names(df)) {
    sc <- suppressWarnings(as.numeric(df$score))
    return(as.integer(rank(-sc, ties.method = "min", na.last = "keep")))
  }
  rep(NA_integer_, n)
}

# 空数据 / 全 NA 时的占位图（仍是 ggplot，不会报错）
.viz_blank <- function(title = "", msg = "暂无可用数据") {
  ggplot() +
    annotate("text", x = 0, y = 0, label = msg, size = 5, colour = "grey45") +
    labs(title = title) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 15, hjust = 0.5, margin = ggplot2::margin(b = 10)),
      plot.margin = ggplot2::margin(20, 20, 20, 20)
    )
}

# 无数据时的空 htmlwidget（保证交互函数始终返回 htmlwidget）
.viz_empty_widget <- function(title = "", msg = "暂无可用数据") {
  p <- plotly::plot_ly(height = 420) |>
    plotly::add_trace(type = "scatter", mode = "text", x = 0, y = 0, text = msg,
                      textfont = list(size = 16, color = "#777777"), hoverinfo = "skip")
  plotly::layout(
    p,
    title = list(text = title),
    xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
    paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff"
  )
}

# 数值格式化帮助（用于悬停明细 / 标注）
.viz_fmt <- function(x, digits = 1) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits))
}

# 原始指标字段 → 带单位的字符串（用于悬停明细）
.viz_raw_field <- function(df, col, digits = 0, unit = "") {
  n <- nrow(df)
  if (!col %in% names(df)) return(rep("—", n))
  v <- suppressWarnings(as.numeric(df[[col]]))
  out <- ifelse(is.na(v), "—", formatC(v, format = "f", digits = digits))
  if (nzchar(unit)) out[out != "—"] <- paste0(out[out != "—"], " ", unit)
  out
}

# 显著性星号
.viz_stars <- function(p) {
  out <- rep("", length(p))
  ok <- !is.na(p)
  out[ok & p < 0.001] <- "***"
  out[ok & p >= 0.001 & p < 0.01] <- "**"
  out[ok & p >= 0.01 & p < 0.05] <- "*"
  out
}

# 颜色 → rgba() 字符串（plotly fillcolor 使用）
.viz_rgba <- function(col, alpha = 0.15) {
  rgb <- grDevices::col2rgb(col)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1, 1], rgb[2, 1], rgb[3, 1], alpha)
}

# 同一分级内多个车型：以 CFG$grade$colors 为基色做明度渐变，保证可区分
.viz_model_palette <- function(models, grades) {
  n <- length(models)
  if (is.null(grades)) grades <- rep(NA_character_, n)
  grades <- as.character(grades)
  pal <- rep("grey55", n)
  gp <- .viz_grade_pal()
  for (g in unique(grades[!is.na(grades)])) {
    idx <- which(grades == g)
    base <- if (g %in% names(gp)) unname(gp[g]) else "grey55"
    if (length(idx) == 1L) {
      pal[idx] <- base
    } else if (requireNamespace("colorspace", quietly = TRUE)) {
      pal[idx] <- colorspace::lighten(base, seq(0, -0.48, length.out = length(idx)))
    } else {
      pal[idx] <- grDevices::colorRampPalette(c(base, "#3a3a3a"))(length(idx))
    }
  }
  idx_na <- which(is.na(grades) | !nzchar(grades))
  if (length(idx_na)) {
    pal[idx_na] <- if (length(idx_na) == 1L) "grey60" else
      grDevices::colorRampPalette(c("grey72", "grey35"))(length(idx_na))
  }
  pal
}

# 模型图例标签：车型（中文分级）
.viz_model_legend <- function(models, grades) {
  g <- as.character(grades)
  g_lab <- ifelse(is.na(g) | !nzchar(g), "未分级",
                  ifelse(g %in% names(.viz_grade_cn), unname(.viz_grade_cn[g]), g))
  sprintf("%s（%s）", as.character(models), g_lab)
}

# 0–100 百分位指标的默认集合（5 个核心指标；不含仅 23 辆有值的 pct_bkmr）
.viz_default_pct_metrics <- function(tbl = NULL) {
  core <- if (exists("CFG", inherits = TRUE) && !is.null(CFG$core_metrics)) {
    CFG$core_metrics
  } else {
    c("hp", "torque", "maxsp", "spup", "weight")
  }
  cand <- paste0("pct_", core)
  if (!is.null(tbl)) cand <- cand[cand %in% names(tbl)]
  cand
}

# 保存 PNG：统一 10 × 6 in / 150 dpi / 白底；返回路径并打印
.viz_save_png <- function(p, filename) {
  path <- file.path(CFG$paths$figures, filename)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(path, plot = p, width = 10, height = 6, dpi = 150, bg = "white")
  .log("已保存图形：", path)
  path
}


# =====================================================================
# 2. plot_ranking() — 排名条形图 + 置信区间
# =====================================================================
# CI 口径（见文件头）：条长 = score；误差条 = score_ci_low/high；
# 条形末端文本 = "第 {rank} 名 [{ci_low}–{ci_high}]"。
# 若 score_ci_* 缺失/全 NA → 不画误差条；若 ci_low/high 也缺失 → 文本只保留
# "分数｜第 x 名"，图注写明“未提供稳健性区间”。
plot_ranking <- function(score_tbl, top_n = NULL, show_ci = TRUE) {
  title <- "车辆性能综合得分排名"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L || !"score" %in% names(df)) {
    return(.viz_blank(title, "暂无可用评分数据（缺少 score 列）"))
  }
  df$score <- suppressWarnings(as.numeric(df$score))
  if (all(is.na(df$score))) {
    return(.viz_blank(title, "暂无可用评分数据（score 全为 NA）"))
  }
  if (!"Model" %in% names(df)) df$Model <- paste0("车型 ", seq_len(nrow(df)))
  df$Model <- as.character(df$Model)
  df$rank <- .viz_rank_of(df)
  df <- df[!is.na(df$score), , drop = FALSE]
  if (nrow(df) == 0L) return(.viz_blank(title, "暂无可用评分数据（score 全为 NA）"))

  # 按综合分降序（名次升序）排序
  df <- df[order(-df$score, df$rank, df$Model), , drop = FALSE]
  n_total <- nrow(df)
  if (!is.null(top_n) && is.numeric(top_n) && length(top_n) >= 1L &&
      is.finite(top_n[1]) && top_n[1] >= 1) {
    df <- utils::head(df, as.integer(min(top_n[1], nrow(df))))
  }
  n <- nrow(df)
  df$.y <- rev(seq_len(n))
  show_ci <- isTRUE(show_ci)

  # --- 稳健性区间可用性（按当前展示的子集判断） ---
  num_or_na <- function(x) suppressWarnings(as.numeric(x))
  has_score_ci <- all(c("score_ci_low", "score_ci_high") %in% names(df))
  if (has_score_ci) {
    df$.slo <- num_or_na(df$score_ci_low)
    df$.shi <- num_or_na(df$score_ci_high)
    has_score_ci <- any(!is.na(df$.slo) & !is.na(df$.shi))
  } else {
    df$.slo <- rep(NA_real_, n)
    df$.shi <- rep(NA_real_, n)
  }
  has_rank_ci <- all(c("ci_low", "ci_high") %in% names(df))
  if (has_rank_ci) {
    df$.rlo <- num_or_na(df$ci_low)
    df$.rhi <- num_or_na(df$ci_high)
    has_rank_ci <- any(!is.na(df$.rlo) & !is.na(df$.rhi))
  } else {
    df$.rlo <- rep(NA_real_, n)
    df$.rhi <- rep(NA_real_, n)
  }

  # --- 分级 ---
  has_grade <- "grade" %in% names(df)
  if (has_grade) df$grade <- .viz_grade_factor(df$grade)

  # --- 文本：分数｜第 x 名 [名次 CI] ---
  rtxt <- ifelse(is.na(df$rank), "名次未定", paste0("第 ", df$rank, " 名"))
  if (show_ci && has_rank_ci) {
    add_ci <- !is.na(df$.rlo) & !is.na(df$.rhi)
    # 04_robustness 的 rank_ci 为分位数（可能带小数），展示时四舍五入为整数名次
    rtxt[add_ci] <- paste0(rtxt[add_ci], " [", round(df$.rlo[add_ci]), "–",
                           round(df$.rhi[add_ci]), "]")
  }
  df$.lab <- paste0(sprintf("%.1f", df$score), " 分｜", rtxt)

  # --- 文本位置：误差条右端之后 ---
  end_x <- df$score
  if (show_ci && has_score_ci) {
    end_x <- pmax(end_x, pmin(100, pmax(0, df$.shi, na.rm = TRUE)), na.rm = TRUE)
  }
  df$.text_x <- end_x + 1.5
  x_max <- max(100, max(df$.text_x, na.rm = TRUE) + 28)

  # --- 图注（明确说明区间口径与缺失分支） ---
  if (!show_ci) {
    cap <- "已关闭稳健性区间显示（show_ci = FALSE）。"
  } else {
    parts <- character(0)
    if (has_score_ci) {
      parts <- c(parts, "误差条：综合分 95% 置信区间（score_ci_low–score_ci_high）")
    }
    if (has_rank_ci) {
      parts <- c(parts, "条形末端：最终名次与 95% 名次置信区间（ci_low–ci_high）")
    }
    if (!has_score_ci && !has_rank_ci) {
      parts <- c(parts, "未提供稳健性区间（score_ci_* 与 ci_low/ci_high 均缺失或全为 NA）")
    } else if (!has_score_ci && has_rank_ci) {
      parts <- c(parts, "未提供综合分置信区间（score_ci_* 缺失或全为 NA），未绘制误差条")
    } else if (has_score_ci && !has_rank_ci) {
      parts <- c(parts, "未提供名次区间（ci_low/ci_high 缺失或全为 NA）")
    }
    cap <- paste0(parts, collapse = "；")
  }
  if (!has_grade) cap <- paste0(cap, " 未提供 grade 列，未按分级着色。")

  # --- 绘图 ---
  p <- ggplot(df, aes(x = score, y = .y))
  if (has_grade) {
    p <- p + geom_col(aes(fill = grade), width = 0.72, orientation = "y")
  } else {
    p <- p + geom_col(fill = CFG$theme$palette[1], width = 0.72, orientation = "y")
  }
  if (show_ci && has_score_ci) {
    p <- p + geom_errorbar(
      aes(y = .y,
          xmin = pmax(0, pmin(100, .slo)),
          xmax = pmax(0, pmin(100, .shi))),
      orientation = "y", width = 0.28, linewidth = 0.38, colour = "grey20",
      na.rm = TRUE
    )
  }
  p <- p +
    geom_text(aes(x = .text_x, y = .y, label = .lab), hjust = 0, size = if (n > 24L) 2.15 else 2.55,
              colour = "grey20", na.rm = TRUE) +
    scale_x_continuous(limits = c(0, x_max), breaks = seq(0, 100, 20),
                       expand = expansion(mult = c(0, 0.01))) +
    scale_y_continuous(breaks = df$.y, labels = df$Model,
                       expand = expansion(add = c(0.6, 0.6))) +
    labs(
      title = title,
      subtitle = if (n < n_total) {
        sprintf("按综合分降序展示前 %d 名（共 %d 辆）；柱长 = 综合分，颜色 = 性能分级", n, n_total)
      } else {
        sprintf("按综合分降序展示全部 %d 辆车型；柱长 = 综合分，颜色 = 性能分级", n)
      },
      x = "综合得分（0–100）", y = NULL, caption = cap
    ) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
      axis.text.y = element_text(size = if (n > 24L) 7.0 else 8.8, colour = "grey15", margin = ggplot2::margin(r = 4)),
      axis.text.x = element_text(size = 8.5),
      axis.title.x = element_text(size = 9.5),
      plot.caption = element_text(hjust = 0, size = 7.5, colour = "grey42", lineheight = 1.05),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.key.size = unit(0.38, "cm"),
      legend.text = element_text(size = 8.5),
      legend.title = element_text(size = 9),
      plot.margin = ggplot2::margin(10, 16, 8, 10)
    )
  if (has_grade) p <- p + .viz_grade_scale(df$grade, "fill", "分级")
  p
}


# =====================================================================
# 3. plot_radar() — 多车型性能雷达图（0–100 百分位）
# =====================================================================
# 手工 ggplot 绘制：五个指标轴以 0–100 百分位为半径，颜色取 CFG$grade$colors
# 的“分级色系”（同一分级多辆车时做明度渐变，便于区分；图例标注分级）。
# models = NULL 时自动选综合分最高 3 辆 + 最低 1 辆。
plot_radar <- function(score_tbl, models = NULL,
                       metrics = c("pct_hp", "pct_torque", "pct_maxsp", "pct_spup", "pct_weight")) {
  title <- "多车型性能雷达对比（0–100 百分位）"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))
  if (!"Model" %in% names(df)) df$Model <- paste0("车型 ", seq_len(nrow(df)))
  df$Model <- as.character(df$Model)

  # --- 指标解析：允许传入 0–100 百分位列或原始指标（原始指标自动做百分位变换） ---
  metrics <- unique(as.character(metrics))
  metrics <- metrics[metrics %in% names(df)]
  if (!length(metrics)) return(.viz_blank(title, "所选指标均不存在或不可用"))

  pct_all <- as.data.frame(lapply(metrics, function(m) .viz_pct_value(df, m)))
  names(pct_all) <- metrics
  pct_all <- as.data.frame(lapply(pct_all, function(z) suppressWarnings(as.numeric(z))))
  names(pct_all) <- metrics

  # --- 选车 ---
  auto <- is.null(models)
  if (auto) {
    sc <- if ("score" %in% names(df)) suppressWarnings(as.numeric(df$score)) else rep(NA_real_, nrow(df))
    if (all(is.na(sc))) sc <- rowMeans(pct_all, na.rm = TRUE)
    valid <- which(rowSums(!is.na(pct_all)) > 0L)
    if (!length(valid)) return(.viz_blank(title, "所选指标全为 NA，无法绘制雷达图"))
    ord <- valid[order(-sc[valid])]
    sel <- unique(c(utils::head(ord, 3L), utils::tail(ord, 1L)))
    df <- df[sel, , drop = FALSE]
    pct_all <- pct_all[sel, , drop = FALSE]
  } else {
    want <- unique(as.character(models))
    sel <- match(want, df$Model)
    keep <- !is.na(sel)
    if (!any(keep)) return(.viz_blank(title, "指定的车型均不在 score_tbl 中"))
    sel <- sel[keep]
    df <- df[sel, , drop = FALSE]
    pct_all <- pct_all[sel, , drop = FALSE]
  }

  # 去掉所选车型全为 NA 的指标；有效指标不足 3 个则返回空白图
  keep_m <- vapply(pct_all, function(z) any(!is.na(z)), logical(1))
  metrics <- metrics[keep_m]
  pct_all <- pct_all[, keep_m, drop = FALSE]
  if (length(metrics) < 3L) {
    return(.viz_blank(title, "有效指标不足 3 个，无法绘制雷达图"))
  }
  n <- nrow(df)
  if (n == 0L) return(.viz_blank(title, "没有可绘制的车型"))

  na_n <- sum(is.na(pct_all))
  pct_all[is.na(pct_all)] <- 0
  pct_all[] <- lapply(pct_all, function(z) pmin(100, pmax(0, z)))

  grade <- if ("grade" %in% names(df)) as.character(df$grade) else rep(NA_character_, n)
  grade[is.na(grade) | !nzchar(grade)] <- "未分级"
  pal <- .viz_model_palette(df$Model, grade)
  ids <- as.character(seq_len(n))
  leg_labs <- .viz_model_legend(df$Model, grade)

  k <- length(metrics)
  ang <- pi / 2 - 2 * pi * (seq_len(k) - 1) / k

  # --- 多边形顶点 ---
  mat <- as.matrix(pct_all)
  xm <- sweep(mat, 2, cos(ang), "*") / 100
  ym <- sweep(mat, 2, sin(ang), "*") / 100
  pts <- data.frame(
    .id = factor(rep(ids, each = k), levels = ids),
    x = as.vector(t(xm)),
    y = as.vector(t(ym)),
    stringsAsFactors = FALSE
  )
  # 闭合多边形路径（用于描边；geom_path 的图例键比 geom_polygon 更清爽）
  pts_path <- do.call(rbind, lapply(split(pts, pts$.id), function(d) {
    rbind(d, d[1, , drop = FALSE])
  }))

  # --- 网格：同心圆 + 辐条 ---
  ring_vals <- seq(20, 100, 20)
  ring_df <- do.call(rbind, lapply(ring_vals, function(rv) {
    a <- seq(0, 2 * pi, length.out = 241)
    data.frame(rv = rv, x = rv / 100 * cos(a), y = rv / 100 * sin(a))
  }))
  ring_df$rv <- factor(ring_df$rv, levels = ring_vals)
  spokes <- data.frame(x = 0, y = 0, xend = cos(ang), yend = sin(ang))

  # --- 轴标签 ---
  axis_df <- data.frame(
    x = cos(ang) * 1.17,
    y = sin(ang) * 1.17,
    hjust = ifelse(cos(ang) > 0.12, 0, ifelse(cos(ang) < -0.12, 1, 0.5)),
    vjust = ifelse(sin(ang) > 0.5, 0, ifelse(sin(ang) < -0.5, 1, 0.5)),
    label = vapply(metrics, function(m) .viz_label(m, short = TRUE), character(1)),
    stringsAsFactors = FALSE
  )

  shapes <- rep_len(c(16, 17, 15, 18, 8, 4, 3, 1), n)

  p <- ggplot() +
    geom_path(data = ring_df, aes(x = x, y = y, group = rv),
              colour = "grey88", linewidth = 0.28) +
    geom_segment(data = spokes, aes(x = x, y = y, xend = xend, yend = yend),
                 colour = "grey88", linewidth = 0.28) +
    geom_polygon(data = pts, aes(x = x, y = y, group = .id, fill = .id),
                 alpha = 0.16, colour = NA) +
    geom_path(data = pts_path, aes(x = x, y = y, group = .id, colour = .id),
              linewidth = 0.8, lineend = "round") +
    geom_point(data = pts, aes(x = x, y = y, colour = .id, shape = .id),
               size = 2.0) +
    geom_text(data = axis_df, aes(x = x, y = y, label = label, hjust = hjust, vjust = vjust),
              size = 3.25, fontface = "bold", colour = "grey20", lineheight = 0.95) +
    scale_fill_manual(values = stats::setNames(pal, ids), guide = "none") +
    scale_colour_manual(values = stats::setNames(pal, ids), labels = stats::setNames(leg_labs, ids),
                        name = NULL) +
    scale_shape_manual(values = stats::setNames(shapes, ids), guide = "none") +
    scale_x_continuous(limits = c(-1.68, 1.68), expand = expansion(mult = c(0, 0))) +
    scale_y_continuous(limits = c(-1.32, 1.58), expand = expansion(mult = c(0, 0))) +
    coord_equal(ratio = 1, clip = "off") +
    labs(
      title = title,
      subtitle = if (auto) {
        sprintf("自动选取：综合分最高的 %d 辆 + 最低的 %d 辆（共 %d 辆）",
                min(3L, n), if (n > 3L) 1L else 0L, n)
      } else {
        paste0("对比车型：", paste(df$Model, collapse = "、"))
      },
      caption = paste0(
        "各轴为 0–100 百分位（已按指标方向调整，越大越好）；越靠外表示该指标越强。\n",
        "同心圆由内向外依次为 20 / 40 / 60 / 80 / 100 百分位",
        if (na_n > 0L) sprintf("；%d 个缺失值按 0 绘制", na_n) else "", "。"
      )
    ) +
    theme_void(base_size = CFG$theme$base_size) +
    theme(
      plot.title = element_text(face = "bold", size = 15, hjust = 0, margin = ggplot2::margin(b = 2)),
      plot.subtitle = element_text(size = 9.5, colour = "grey40", margin = ggplot2::margin(b = 2)),
      plot.caption = element_text(size = 7.8, colour = "grey42", hjust = 0, lineheight = 1.05,
                                  margin = ggplot2::margin(t = 6)),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.text = element_text(size = 8.5),
      legend.key.width = unit(0.8, "cm"),
      legend.key.height = unit(0.42, "cm"),
      legend.spacing.y = unit(0.1, "cm"),
      plot.margin = ggplot2::margin(10, 14, 8, 14)
    ) +
    guides(colour = guide_legend(nrow = 2, byrow = TRUE,
                                 override.aes = list(linewidth = 1.0, size = 2.4),
                                 title = NULL))

  p
}


# =====================================================================
# 4. plot_parallel() — 全部车型平行坐标图
# =====================================================================
# 默认 5 个核心 pct_* 百分位（不含只有 23 辆有值的 pct_bkmr；可通过 metrics 传入）。
# 折线颜色映射综合分（连续渐变），可传 color_by = "grade" 改为分级配色。
plot_parallel <- function(score_tbl, metrics = NULL, color_by = "score") {
  title <- "全部车型多指标平行坐标对比"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))
  if (!"Model" %in% names(df)) df$Model <- paste0("车型 ", seq_len(nrow(df)))
  df$Model <- as.character(df$Model)

  # --- 指标解析：NULL → 5 个核心 pct_*；否则按给定顺序（缺失列忽略） ---
  if (is.null(metrics)) {
    metrics <- .viz_default_pct_metrics(df)
    if (!length(metrics)) {
      metrics <- if (exists("CFG", inherits = TRUE)) CFG$core_metrics else c("hp", "torque", "maxsp", "spup", "weight")
      metrics <- metrics[metrics %in% names(df)]
    }
  }
  metrics <- unique(as.character(metrics))
  metrics <- metrics[metrics %in% names(df)]
  if (!length(metrics)) return(.viz_blank(title, "没有可用的指标列"))

  pct <- as.data.frame(lapply(metrics, function(m) .viz_pct_value(df, m)))
  names(pct) <- metrics
  pct <- as.data.frame(lapply(pct, function(z) suppressWarnings(as.numeric(z))))
  names(pct) <- metrics

  keep <- vapply(pct, function(z) any(!is.na(z)), logical(1))
  metrics <- metrics[keep]
  pct <- pct[, keep, drop = FALSE]
  if (!length(metrics)) return(.viz_blank(title, "所选指标全为 NA"))

  row_ok <- rowSums(!is.na(pct)) > 0L
  if (!any(row_ok)) return(.viz_blank(title, "所选指标全为 NA"))

  d <- df[row_ok, , drop = FALSE]
  pct <- pct[row_ok, , drop = FALSE]
  nr <- nrow(d)
  k <- length(metrics)

  long <- data.frame(
    .row = rep(which(row_ok), times = k),
    Model = rep(d$Model, times = k),
    metric = factor(rep(metrics, each = nr), levels = metrics),
    value = as.vector(t(as.matrix(pct))),
    stringsAsFactors = FALSE
  )

  # --- color_by 解析 ---
  has_grade <- "grade" %in% names(d)
  color_label <- NULL
  color_by <- as.character(color_by)[1]
  if (is.na(color_by) || !nzchar(color_by)) color_by <- "score"
  if (!color_by %in% names(d)) {
    color_by <- if ("score" %in% names(d)) "score" else NA_character_
  }
  use_grade <- FALSE
  use_discrete <- FALSE
  if (!is.na(color_by) && identical(color_by, "grade") && has_grade) {
    use_grade <- TRUE
    g <- .viz_grade_factor(d$grade)
    long$.grade <- rep(g, times = k)
    color_label <- "性能分级"
  } else if (!is.na(color_by)) {
    cv <- suppressWarnings(as.numeric(d[[color_by]]))
    if (is.character(d[[color_by]]) || is.factor(d[[color_by]])) {
      # 非数值列：按离散分组着色（分级列除外）
      cv_f <- factor(as.character(d[[color_by]]))
      long$.discrete <- rep(cv_f, times = k)
      use_discrete <- TRUE
      color_label <- .viz_label(color_by)
    } else {
      if (all(is.na(cv))) {
        # 全 NA → 退化为指标百分位均值；仍全 NA 则用行号
        cv <- rowMeans(pct, na.rm = TRUE)
        cv[!is.finite(cv)] <- NA_real_
        if (all(is.na(cv))) cv <- as.numeric(seq_len(nr))
        color_label <- "指标百分位均值"
      } else {
        color_label <- .viz_label(color_by)
      }
      long$.colour <- rep(cv, times = k)
    }
  } else {
    long$.colour <- rep(seq_len(nr), times = k)
    color_label <- "行号"
  }
  if (is.null(color_label)) color_label <- "指标百分位均值"

  # --- 顶部 3 名标注（按综合分；在最后一个指标处） ---
  sc <- if ("score" %in% names(d)) suppressWarnings(as.numeric(d$score)) else rep(NA_real_, nr)
  top_rows <- integer(0)
  if (!all(is.na(sc))) {
    ok_top <- which(!is.na(sc))
    top_rows <- utils::head(ok_top[order(-sc[ok_top])], 3L)
  }
  last_metric <- metrics[k]
  lab_df <- long[long$metric == last_metric & long$.row %in% top_rows & !is.na(long$value), , drop = FALSE]

  p <- ggplot(long, aes(x = metric, y = value, group = .row))
  if (use_grade) {
    p <- p +
      geom_line(aes(colour = .grade), linewidth = 0.55, alpha = 0.8, na.rm = TRUE) +
      geom_point(aes(colour = .grade), size = 0.95, alpha = 0.85, na.rm = TRUE) +
      .viz_grade_scale(long$.grade, "colour", "性能分级")
  } else if (isTRUE(use_discrete)) {
    p <- p +
      geom_line(aes(colour = .discrete), linewidth = 0.55, alpha = 0.8, na.rm = TRUE) +
      geom_point(aes(colour = .discrete), size = 0.95, alpha = 0.85, na.rm = TRUE) +
      scale_colour_manual(values = stats::setNames(rep_len(CFG$theme$palette, nlevels(long$.discrete)),
                                                   levels(long$.discrete)),
                          name = color_label, na.value = "grey75")
  } else {
    p <- p +
      geom_line(aes(colour = .colour), linewidth = 0.55, alpha = 0.8, na.rm = TRUE) +
      geom_point(aes(colour = .colour), size = 0.95, alpha = 0.85, na.rm = TRUE) +
      scale_colour_viridis_c(option = "D", end = 0.92, na.value = "grey80",
                             name = color_label)
  }

  if (nrow(lab_df)) {
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      p <- p + ggrepel::geom_text_repel(
        data = lab_df, aes(x = metric, y = value, label = Model),
        inherit.aes = FALSE, size = 2.65, colour = "grey15", fontface = "bold",
        direction = "y", hjust = 0, nudge_x = 0.22, segment.size = 0.25,
        segment.colour = "grey60", min.segment.length = 0, max.overlaps = Inf,
        box.padding = 0.22, point.padding = 0.08, seed = CFG$seed
      )
    } else {
      p <- p + geom_text(data = lab_df, aes(x = metric, y = value, label = Model),
                         inherit.aes = FALSE, size = 2.65, colour = "grey15",
                         fontface = "bold", hjust = 0, nudge_x = 0.22)
    }
  }

  p <- p +
    scale_x_discrete(
      labels = stats::setNames(vapply(metrics, function(m) .viz_label(m, short = TRUE), character(1)), metrics),
      expand = expansion(add = c(0.55, 1.9))
    ) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20),
                       expand = expansion(mult = c(0.02, 0.02))) +
    labs(
      title = title,
      subtitle = sprintf(
        "%d 辆车型 × %d 个核心指标（0–100 百分位，方向已统一为越大越好）；颜色映射：%s",
        nr, k, color_label
      ),
      x = NULL, y = "百分位得分（0–100）",
      caption = paste0(
        "每条折线代表一辆车型；百分位越高表示该指标越强（加速时间、整备质量、制动距离已反向计分）",
        if (nrow(lab_df) > 0L) "；右侧标注综合分前 3 名" else "",
        if (anyNA(long$value)) "；个别缺失值不绘制（na.rm）" else "", "。"
      )
    ) +
    theme(
      panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
      panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
      axis.text.x = element_text(size = 9.5, face = "bold", colour = "grey20"),
      axis.text.y = element_text(size = 8.5, colour = "grey35"),
      axis.title.y = element_text(size = 9.5),
      plot.caption = element_text(hjust = 0, size = 7.6, colour = "grey42", lineheight = 1.05),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.key.width = unit(1.0, "cm"),
      legend.text = element_text(size = 8.5),
      legend.title = element_text(size = 9),
      plot.margin = ggplot2::margin(10, 18, 8, 10)
    )
  if (!use_grade && !isTRUE(use_discrete)) {
    p <- p + guides(colour = guide_colourbar(
      order = 1,
      theme = theme(legend.key.height = unit(0.36, "cm"), legend.key.width = unit(5.0, "cm"))
    ))
  }
  p
}


# =====================================================================
# 5. plot_corr() — 原始指标相关性热力图
# =====================================================================
# cars：01_data.R 的 load_our_cars() 输出（原始 hp/torque/maxsp/spup/weight/bkmr）。
# 下三角热力图 + 数值 + 显著性星号；成对完整观测；bkmr 仅 23 辆有值。
plot_corr <- function(cars, metrics = CFG$all_metrics, method = "spearman") {
  title <- "原始性能指标相关性热力图"

  df <- tryCatch(as.data.frame(cars), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))
  method <- tolower(as.character(method)[1])
  if (!method %in% c("spearman", "pearson", "kendall")) method <- "spearman"
  method_cn <- c(spearman = "Spearman 秩相关", pearson = "Pearson 线性相关",
                 kendall = "Kendall 秩相关")[[method]]
  cor_name <- c(spearman = "Spearman ρ", pearson = "Pearson r", kendall = "Kendall τ")[[method]]

  if (is.null(metrics)) metrics <- CFG$all_metrics
  metrics <- unique(as.character(metrics))
  metrics <- metrics[metrics %in% names(df)]
  if (length(metrics)) {
    for (m in metrics) df[[m]] <- suppressWarnings(as.numeric(df[[m]]))
    metrics <- metrics[vapply(df[metrics], function(z) sum(!is.na(z)) >= 3L, logical(1))]
  }
  if (length(metrics) < 2L) {
    return(.viz_blank(title, "有效指标不足 2 个（每个指标至少需 3 个非缺失值）"))
  }

  # 成对完整观测相关矩阵
  R <- suppressWarnings(stats::cor(df[metrics], method = method, use = "pairwise.complete.obs"))
  R <- as.matrix(R)
  R[!is.finite(R)] <- NA_real_
  diag(R) <- 1

  # p 值（cor.test；失败 / 样本不足 → NA）
  P <- matrix(NA_real_, length(metrics), length(metrics), dimnames = list(metrics, metrics))
  for (i in seq_along(metrics)) {
    for (j in seq_along(metrics)) {
      if (i <= j) next
      x <- df[[metrics[i]]]; y <- df[[metrics[j]]]
      ok <- !is.na(x) & !is.na(y)
      if (sum(ok) >= 3L && stats::sd(x[ok]) > 0 && stats::sd(y[ok]) > 0) {
        ct <- tryCatch(suppressWarnings(stats::cor.test(x[ok], y[ok], method = method)),
                       error = function(e) NULL)
        if (!is.null(ct)) P[i, j] <- ct$p.value
      }
    }
  }

  # 全矩阵（对称矩阵）：上三角 p 值补全
  P[upper.tri(P)] <- t(P)[upper.tri(P)]

  grid <- expand.grid(i = seq_along(metrics), j = seq_along(metrics))
  grid$var1 <- factor(metrics[grid$i], levels = metrics)
  grid$var2 <- factor(metrics[grid$j], levels = metrics)
  grid$rho <- R[cbind(grid$i, grid$j)]
  grid$p <- P[cbind(grid$i, grid$j)]
  grid$lab <- ifelse(is.na(grid$rho), "—", paste0(sprintf("%.2f", grid$rho), .viz_stars(grid$p)))
  grid$txt_col <- ifelse(is.na(grid$rho), "grey45",
                         ifelse(abs(grid$rho) > 0.60, "white", "grey15"))
  grid$txt_size <- ifelse(is.na(grid$rho), 3.0, 2.75 + 0.85 * abs(grid$rho))

  n_counts <- vapply(metrics, function(m) sum(!is.na(df[[m]])), integer(1))
  min_n <- min(n_counts)
  min_nm <- names(n_counts)[which.min(n_counts)]

  axis_lab <- stats::setNames(vapply(metrics, function(m) {
    info <- .viz_metric_info(m)
    if (nzchar(info$unit)) paste0(info$label, "\n(", info$unit, ")") else info$label
  }, character(1)), metrics)

  p <- ggplot(grid, aes(x = var2, y = var1)) +
    geom_tile(aes(fill = rho), width = 1, height = 1, colour = "white", linewidth = 0.9) +
    geom_text(aes(label = lab), colour = grid$txt_col, size = grid$txt_size,
              fontface = "bold", lineheight = 0.9) +
    scale_fill_gradient2(
      low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0,
      limits = c(-1, 1), breaks = c(-1, -0.5, 0, 0.5, 1),
      labels = c("−1.0", "−0.5", "0", "0.5", "1.0"),
      name = cor_name, na.value = "grey88"
    ) +
    scale_x_discrete(limits = metrics, labels = axis_lab, expand = expansion(add = c(0.05, 0.05))) +
    scale_y_discrete(limits = rev(metrics), labels = axis_lab, expand = expansion(add = c(0.05, 0.05))) +
    labs(
      title = title,
      subtitle = sprintf("%s系数（对称矩阵）；颜色越蓝正相关越强，越红负相关越强", method_cn),
      x = NULL, y = NULL,
      caption = paste0(
        method_cn, "；成对完整观测（pairwise.complete.obs）；* p<0.05，** p<0.01，*** p<0.001\n",
        sprintf("最小非缺失样本量 = %d（%s）/%d 辆；相关按成对完整观测计算。",
                min_n, .viz_label(min_nm, short = TRUE), nrow(df))
      )
    ) +
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 30, hjust = 1, vjust = 1, size = 8.6,
                                 colour = "grey20", lineheight = 0.9),
      axis.text.y = element_text(size = 8.6, colour = "grey20", lineheight = 0.9),
      axis.ticks = element_blank(),
      legend.position = "right",
      legend.title = element_text(size = 8.8),
      legend.text = element_text(size = 8.0),
      plot.caption = element_text(hjust = 0, size = 7.5, colour = "grey42", lineheight = 1.15),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      plot.margin = ggplot2::margin(10, 16, 8, 10)
    ) +
    guides(fill = guide_colourbar(order = 1, title = cor_name))
  p
}


# =====================================================================
# 6. plot_grade_compare() — 分级对比（箱线 + 抖动）
# =====================================================================
plot_grade_compare <- function(score_tbl, metrics = c("hp", "spup", "weight", "score")) {
  title <- "不同性能分级的关键指标对比"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))
  metrics <- unique(as.character(metrics))
  metrics <- metrics[metrics %in% names(df)]
  if (!length(metrics)) return(.viz_blank(title, "所选指标均不存在"))

  if ("grade" %in% names(df)) {
    g <- .viz_grade_factor(df$grade)
  } else {
    g <- factor(rep("未分级", nrow(df)), levels = "未分级")
  }

  long <- do.call(rbind, lapply(metrics, function(m) {
    data.frame(grade = g, metric = m, value = suppressWarnings(as.numeric(df[[m]])),
               stringsAsFactors = FALSE)
  }))
  long <- long[!is.na(long$value), , drop = FALSE]
  if (nrow(long) == 0L) return(.viz_blank(title, "所选指标全为 NA"))

  present <- metrics[vapply(metrics, function(m) any(long$metric == m), logical(1))]
  long$metric <- factor(long$metric, levels = present)

  # 分面标题：中文名（单位）+ 方向
  facet_lab <- vapply(present, function(m) {
    info <- .viz_metric_info(m)
    base_lab <- if (info$is_pct) paste0(info$label, "百分位") else .viz_label(m, with_unit = TRUE)
    dir_txt <- if (m %in% c("score", "rank") || startsWith(m, "s_") || startsWith(m, "pct_") || startsWith(m, "p_")) {
      "越高越好"
    } else if (identical(info$direction, "lower")) {
      "越低越好"
    } else if (identical(info$direction, "higher")) {
      "越高越好"
    } else {
      ""
    }
    if (nzchar(dir_txt)) paste0(base_lab, "\n", dir_txt) else base_lab
  }, character(1))
  names(facet_lab) <- present

  # 各组样本量（按车辆数，不随指标缺失变化）
  cnt <- table(g)
  glev <- names(cnt)[cnt > 0L]
  xlab <- stats::setNames(vapply(glev, function(gl) {
    nm <- if (gl %in% names(.viz_grade_cn)) unname(.viz_grade_cn[gl]) else gl
    paste0(nm, "\n(n=", as.integer(cnt[[gl]]), ")")
  }, character(1)), glev)

  p <- ggplot(long, aes(x = grade, y = value)) +
    geom_boxplot(aes(fill = grade), width = 0.58, alpha = 0.55, outlier.shape = NA,
                 colour = "grey28", linewidth = 0.42, na.rm = TRUE) +
    geom_point(aes(colour = grade),
               position = position_jitter(width = 0.13, height = 0, seed = CFG$seed),
               size = 1.5, alpha = 0.8, na.rm = TRUE, show.legend = FALSE) +
    facet_wrap(~ metric, scales = "free_y", ncol = 2,
               labeller = as_labeller(facet_lab)) +
    .viz_grade_scale(g, "fill", "分级") +
    .viz_grade_scale(g, "colour", "分级") +
    scale_x_discrete(labels = xlab, drop = TRUE) +
    scale_y_continuous(expand = expansion(mult = c(0.06, 0.08))) +
    labs(
      title = title,
      subtitle = "箱线图展示中位数与四分位距（IQR），散点为各车型实际值；各子图纵轴独立",
      x = "性能分级（横轴标签为车辆数）", y = "指标取值",
      caption = paste0(
        "指标方向：最大功率、综合得分越高越好；0–100 km/h 加速时间、整备质量越低越好。",
        "缺失值不参与绘制；grade 缺失的车型单列为“未分级”。"
      )
    ) +
    theme(
      panel.border = element_rect(colour = "grey88", fill = NA, linewidth = 0.35),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
      panel.spacing.x = unit(0.9, "lines"),
      panel.spacing.y = unit(0.8, "lines"),
      strip.background = element_rect(fill = "grey96", colour = NA),
      strip.text = element_text(face = "bold", size = 8.4, lineheight = 0.92,
                                colour = "grey20", margin = ggplot2::margin(3, 3, 3, 3)),
      axis.text.x = element_text(size = 8.2, lineheight = 0.9, colour = "grey20"),
      axis.text.y = element_text(size = 8.0, colour = "grey35"),
      axis.title = element_text(size = 9.2),
      plot.caption = element_text(hjust = 0, size = 7.5, colour = "grey42", lineheight = 1.05),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.key.size = unit(0.38, "cm"),
      legend.text = element_text(size = 8.5),
      legend.title = element_text(size = 9),
      plot.margin = ggplot2::margin(10, 12, 8, 10)
    ) +
    guides(fill = guide_legend(override.aes = list(alpha = 1, colour = "grey28")),
           colour = "none")
  p
}


# =====================================================================
# 7. plot_alluvial() — 桑基图：分级 → 聚类
# =====================================================================
# 流带颜色 = 性能分级（CFG$grade$colors）；左轴 grade，右轴 cluster。
# NA 分别单列为“未分级” / “未聚类”；图注给出调整兰德指数 ARI。
.viz_group_axis <- function(x, col, na_label = "未分组") {
  is_na <- is.na(x)
  vals <- as.character(x)
  if (is.numeric(x) && !is.factor(x)) {
    u <- sort(unique(x[!is.na(x)]))
    out <- ifelse(is_na, na_label, paste0("簇 ", x))
    lev <- c(paste0("簇 ", u), if (any(is_na)) na_label)
    return(list(f = factor(out, levels = lev), kind = "cluster"))
  }
  grade_values <- c("General", "Advanced", "Superior", "普通性能车", "进阶性能车", "顶级性能车")
  if (identical(col, "grade") || all(unique(vals[!is.na(vals)]) %in% grade_values)) {
    out <- vals
    out[out == "General"] <- "普通性能车"
    out[out == "Advanced"] <- "进阶性能车"
    out[out == "Superior"] <- "顶级性能车"
    out[is_na] <- "未分级"
    lev <- c("普通性能车", "进阶性能车", "顶级性能车", if (any(is_na)) "未分级")
    return(list(f = factor(out, levels = lev), kind = "grade"))
  }
  u <- sort(unique(vals[!is.na(vals)]))
  out <- ifelse(is_na, na_label, vals)
  lev <- c(u, if (any(is_na)) na_label)
  list(f = factor(out, levels = lev), kind = "other")
}

plot_alluvial <- function(score_tbl, from = "grade", to = "cluster") {
  title <- "性能分级与聚类结果的一致性（桑基图）"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))
  from <- as.character(from)[1]
  to <- as.character(to)[1]
  if (!all(c(from, to) %in% names(df))) {
    miss <- setdiff(c(from, to), names(df))
    return(.viz_blank(title, paste0("缺少分组列：", paste(miss, collapse = "、"))))
  }
  x_from <- df[[from]]
  x_to <- df[[to]]
  if (all(is.na(x_from)) && all(is.na(x_to))) {
    return(.viz_blank(title, "两个分组列全为 NA，无法绘制桑基图"))
  }

  from_info <- .viz_group_axis(x_from, from, "未分级")
  to_info <- .viz_group_axis(x_to, to, "未聚类")
  from_fac <- from_info$f
  to_fac <- to_info$f
  n <- nrow(df)

  # 分层标签附样本量；使用因子水平顺序
  cf <- table(from_fac); ct <- table(to_fac)
  from_lev <- names(cf)[cf > 0L]
  to_lev <- names(ct)[ct > 0L]
  from_lab <- stats::setNames(paste0(from_lev, "\n(n=", as.integer(cf[from_lev]), ")"), from_lev)
  to_lab <- stats::setNames(paste0(to_lev, "\n(n=", as.integer(ct[to_lev]), ")"), to_lev)

  long <- data.frame(
    .id = factor(rep(as.character(seq_len(n)), 2L), levels = as.character(seq_len(n))),
    .axis = factor(c(rep("from", n), rep("to", n)), levels = c("from", "to")),
    .stratum = c(unname(from_lab[as.character(from_fac)]), unname(to_lab[as.character(to_fac)])),
    .fill = c(as.character(from_fac), as.character(from_fac)),
    stringsAsFactors = FALSE
  )
  long$.stratum <- factor(long$.stratum, levels = unique(c(unname(from_lab), unname(to_lab))))
  # 图例顺序：普通 → 进阶 → 顶级（与 CFG$grade$labels 一致），而非按数据出现的顺序
  fill_levels <- if (identical(from_info$kind, "grade")) {
    c("普通性能车", "进阶性能车", "顶级性能车", "未分级")
  } else {
    unique(c(from_lev, "未分级"))
  }
  long$.fill <- factor(long$.fill, levels = fill_levels)

  # 轴显示名（grade / cluster / level / category 用中文；其余用列名）
  .axis_display <- function(col, kind) {
    if (identical(kind, "grade")) return("性能分级")
    if (identical(kind, "cluster")) return("聚类结果")
    if (identical(col, "level")) return("车型级别")
    if (identical(col, "category")) return("车型类别")
    col
  }
  from_axis_lab <- .axis_display(from, from_info$kind)
  to_axis_lab <- .axis_display(to, to_info$kind)
  axis_labs <- c(from = from_axis_lab, to = to_axis_lab)

  # 填充色：from 为 grade → 分级色；否则按簇/类别给色
  if (identical(from_info$kind, "grade")) {
    gp <- .viz_grade_pal()
    fill_vals <- c("普通性能车" = unname(gp["General"]), "进阶性能车" = unname(gp["Advanced"]),
                   "顶级性能车" = unname(gp["Superior"]), "未分级" = "grey75")
    fill_name <- "性能分级"
  } else {
    lev <- from_lev
    base_cols <- rep_len(c(CFG$theme$palette, "#8E44AD", "#16A085", "#D35400"), length(lev))
    fill_vals <- stats::setNames(base_cols, lev)
    fill_vals[lev %in% c("未分级", "未聚类")] <- "grey75"
    fill_name <- from_axis_lab
  }
  fill_vals <- fill_vals[names(fill_vals) %in% unique(long$.fill)]

  # 一致性：调整兰德指数（成对完整观测）
  ok <- !is.na(x_from) & !is.na(x_to)
  ari <- NA_real_
  if (sum(ok) >= 2L && length(unique(x_from[ok])) > 1L && length(unique(x_to[ok])) > 1L &&
      requireNamespace("mclust", quietly = TRUE)) {
    ari <- tryCatch(mclust::adjustedRandIndex(as.character(x_from[ok]), as.character(x_to[ok])),
                    error = function(e) NA_real_)
  }
  ari_txt <- if (is.na(ari)) {
    "两套分组的一致性指数 ARI 无法计算（成对观测不足或分组无变异）"
  } else {
    sprintf("调整兰德指数 ARI = %.2f（越接近 1 表示两套分组越一致）", ari)
  }

  if (identical(from_info$kind, "grade") && identical(to_info$kind, "cluster")) {
    title <- "性能分级与聚类结果的一致性（桑基图）"
  } else {
    title <- sprintf("分组对照桑基图：%s → %s", from_axis_lab, to_axis_lab)
  }

  n_miss_cluster <- sum(is.na(x_to))
  cap <- paste0(
    "流带宽度 = 车型数量（每辆车一条流带）；颜色 = ", fill_name, "；", ari_txt,
    if (n_miss_cluster > 0L) sprintf("；%d 辆未聚类单列", n_miss_cluster) else "", "。"
  )

  p <- ggplot(long, aes(x = .axis, y = 1)) +
    ggalluvial::geom_alluvium(aes(alluvium = .id, stratum = .stratum, fill = .fill),
                              width = 1 / 4, alpha = 0.72, curve_type = "cubic",
                              knot.pos = 1 / 3, na.rm = TRUE) +
    ggalluvial::geom_stratum(aes(stratum = .stratum), width = 1 / 4,
                             fill = "grey94", colour = "grey55", linewidth = 0.35,
                             na.rm = TRUE) +
    geom_text(stat = ggalluvial::StatStratum,
              aes(stratum = .stratum, label = after_stat(stratum)),
              size = 2.8, lineheight = 0.9, colour = "grey15") +
    scale_fill_manual(values = fill_vals, name = fill_name, na.value = "grey75") +
    scale_x_discrete(labels = axis_labs, expand = expansion(add = 0.38)) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.03))) +
    labs(
      title = title,
      subtitle = sprintf("左：%s；右：%s；流带交叉显示两套分组的对应关系", from_axis_lab, to_axis_lab),
      x = NULL, y = NULL, caption = cap
    ) +
    theme_minimal(base_size = CFG$theme$base_size) +
    theme(
      panel.grid = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      axis.line.x = element_line(colour = "grey70", linewidth = 0.3),
      axis.text.x = element_text(size = 10, face = "bold", colour = "grey20"),
      plot.subtitle = element_text(size = 9.5, colour = "grey40"),
      plot.caption = element_text(hjust = 0, size = 7.7, colour = "grey42", lineheight = 1.05),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.text = element_text(size = 8.5),
      legend.title = element_text(size = 9),
      legend.key.size = unit(0.42, "cm"),
      plot.margin = ggplot2::margin(10, 16, 8, 12)
    ) +
    guides(fill = guide_legend(nrow = 1, byrow = TRUE,
                               override.aes = list(alpha = 0.85)))
  p
}


# =====================================================================
# 8. plot_method_agreement() — 多方法得分相关性散点矩阵
# =====================================================================
# 手工绘制 n × n 矩阵（非分面，避免 free scale 下上三角文本错位）：
#   下三角：两两散点（虚线为 y = x 参考线；点按分级着色）
#   上三角：Spearman 相关系数 + 显著性星号（色块填充 = 相关系数）
#   对角线：方法名称、均值、标准差
# 纳入 s_equal / s_entropy / s_critic / s_topsis / s_pca / s_ahp (+ score)；
# s_full 仅 23 辆有值，不纳入。
plot_method_agreement <- function(score_tbl) {
  title <- "多方法得分一致性：相关性散点矩阵"

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) return(.viz_blank(title, "暂无可用数据"))

  method_vars <- c("s_equal", "s_entropy", "s_critic", "s_topsis", "s_pca", "s_ahp")
  vars <- method_vars[method_vars %in% names(df)]
  vars <- vars[vapply(vars, function(v) sum(!is.na(suppressWarnings(as.numeric(df[[v]])))) >= 3L, logical(1))]
  if ("score" %in% names(df) && sum(!is.na(suppressWarnings(as.numeric(df$score)))) >= 3L) {
    vars <- c(vars, "score")
  }
  if (length(vars) < 2L) {
    return(.viz_blank(title, "可用方法得分列不足 2 个（每个方法至少需 3 个非缺失值）"))
  }

  nvar <- length(vars)
  mat <- matrix(NA_real_, nrow = nrow(df), ncol = nvar,
                dimnames = list(NULL, vars))
  for (v in vars) mat[, v] <- suppressWarnings(as.numeric(df[[v]]))

  full_lab <- c(s_equal = "等权法", s_entropy = "熵权法", s_critic = "CRITIC 法",
                s_topsis = "TOPSIS 法", s_pca = "PCA 法", s_ahp = "AHP 法",
                score = "最终综合分")[vars]
  short_lab <- c(s_equal = "等权法", s_entropy = "熵权法", s_critic = "CRITIC",
                 s_topsis = "TOPSIS", s_pca = "PCA", s_ahp = "AHP",
                 score = "最终综合分")[vars]
  full_lab <- as.character(full_lab)
  short_lab <- as.character(short_lab)

  g <- if ("grade" %in% names(df)) .viz_grade_factor(df$grade) else
    factor(rep("未分级", nrow(df)), levels = "未分级")

  # --- 相关矩阵（Spearman；成对完整观测） ---
  R <- matrix(NA_real_, nvar, nvar, dimnames = list(vars, vars))
  P <- matrix(NA_real_, nvar, nvar, dimnames = list(vars, vars))
  for (i in seq_len(nvar)) {
    for (j in seq_len(nvar)) {
      if (i == j) { R[i, j] <- 1; next }
      ok <- !is.na(mat[, i]) & !is.na(mat[, j])
      if (sum(ok) >= 3L && stats::sd(mat[ok, i]) > 0 && stats::sd(mat[ok, j]) > 0) {
        ct <- tryCatch(suppressWarnings(stats::cor.test(mat[ok, i], mat[ok, j], method = "spearman")),
                       error = function(e) NULL)
        if (!is.null(ct)) { R[i, j] <- unname(ct$estimate); P[i, j] <- ct$p.value }
      }
    }
  }
  diag(R) <- 1

  # --- 坐标：第 i 行（从上到下）第 j 列（从左到右）占据 [j-1, j] × [nvar-i, nvar-i+1] ---
  tx <- function(j, v) (j - 1) + 0.08 + 0.84 * pmin(100, pmax(0, v)) / 100
  ty <- function(i, v) (nvar - i) + 0.08 + 0.84 * pmin(100, pmax(0, v)) / 100

  # 对角背景 + 单元格边框
  cells <- expand.grid(i = seq_len(nvar), j = seq_len(nvar))
  cells$xmin <- cells$j - 1; cells$xmax <- cells$j
  cells$ymin <- nvar - cells$i; cells$ymax <- nvar - cells$i + 1
  diag_rect <- cells[cells$i == cells$j, , drop = FALSE]

  # 上三角：色块 + 相关系数
  up <- cells[cells$i < cells$j, , drop = FALSE]
  up$rho <- R[cbind(up$i, up$j)]
  up$p <- P[cbind(up$i, up$j)]
  up$lab <- ifelse(is.na(up$rho), "—", paste0(sprintf("%.2f", up$rho), .viz_stars(up$p)))
  up$txt_col <- ifelse(is.na(up$rho), "grey45",
                       ifelse(abs(up$rho) > 0.55, "white", "grey15"))
  up$cx <- up$j - 0.5; up$cy <- nvar - up$i + 0.5

  # 下三角：散点 + y=x 参考线
  pts_list <- list(); seg_list <- list()
  for (i in 2:nvar) {
    for (j in 1:(i - 1)) {
      ok <- !is.na(mat[, i]) & !is.na(mat[, j])
      if (!any(ok)) next
      pts_list[[length(pts_list) + 1L]] <- data.frame(
        x = tx(j, mat[ok, j]), y = ty(i, mat[ok, i]),
        grade = g[ok], stringsAsFactors = FALSE
      )
      seg_list[[length(seg_list) + 1L]] <- data.frame(
        x = (j - 1) + 0.08, y = (nvar - i) + 0.08,
        xend = (j - 1) + 0.92, yend = (nvar - i) + 0.92
      )
    }
  }
  pts <- if (length(pts_list)) do.call(rbind, pts_list) else
    data.frame(x = numeric(0), y = numeric(0), grade = factor(character(0)))
  segs <- if (length(seg_list)) do.call(rbind, seg_list) else
    data.frame(x = numeric(0), y = numeric(0), xend = numeric(0), yend = numeric(0))

  # 对角线：方法名 + 均值 ± SD
  diag_df <- data.frame(
    x = seq_len(nvar) - 0.5,
    y = nvar - seq_len(nvar) + 0.5,
    lab = vapply(seq_len(nvar), function(i) {
      m <- mean(mat[, i], na.rm = TRUE); s <- stats::sd(mat[, i], na.rm = TRUE)
      if (!is.finite(m)) m <- NA_real_
      if (!is.finite(s)) s <- NA_real_
      paste0(full_lab[i], "\nμ=", .viz_fmt(m, 1), "  σ=", .viz_fmt(s, 1))
    }, character(1)),
    stringsAsFactors = FALSE
  )

  # 轴标签
  xaxis_df <- data.frame(x = seq_len(nvar) - 0.5, y = -0.12, lab = short_lab)
  yaxis_df <- data.frame(x = -0.10, y = nvar - seq_len(nvar) + 0.5, lab = short_lab)

  upper_rho <- R[upper.tri(R)]
  upper_rho <- upper_rho[!is.na(upper_rho)]
  med_txt <- if (length(upper_rho)) sprintf("；两两相关中位数 = %.2f", stats::median(upper_rho)) else ""

  p <- ggplot() +
    geom_rect(data = diag_rect, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = "grey96", colour = NA) +
    geom_rect(data = up, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = rho),
              colour = NA, na.rm = FALSE) +
    geom_segment(data = segs, aes(x = x, y = y, xend = xend, yend = yend),
                 colour = "grey72", linewidth = 0.28, linetype = "dashed", na.rm = TRUE) +
    geom_point(data = pts, aes(x = x, y = y, colour = grade),
               size = 0.85, alpha = 0.72, na.rm = TRUE) +
    geom_rect(data = cells, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = NA, colour = "grey86", linewidth = 0.28) +
    geom_text(data = diag_df, aes(x = x, y = y, label = lab),
              size = 2.45, lineheight = 0.92, fontface = "bold", colour = "grey15",
              inherit.aes = FALSE) +
    geom_text(data = up, aes(x = cx, y = cy, label = lab),
              colour = up$txt_col, size = 2.85, fontface = "bold", inherit.aes = FALSE) +
    geom_text(data = xaxis_df, aes(x = x, y = y, label = lab),
              size = 2.85, angle = 22, hjust = 0.5, vjust = 1, colour = "grey15",
              inherit.aes = FALSE) +
    geom_text(data = yaxis_df, aes(x = x, y = y, label = lab),
              size = 2.85, hjust = 1, vjust = 0.5, colour = "grey15", inherit.aes = FALSE) +
    scale_fill_gradient2(
      low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0,
      limits = c(-1, 1), breaks = c(-1, -0.5, 0, 0.5, 1),
      name = "Spearman 相关系数", na.value = "grey88"
    ) +
    .viz_grade_scale(g, "colour", "分级") +
    scale_x_continuous(limits = c(-1.30, nvar + 0.04), expand = c(0, 0)) +
    scale_y_continuous(limits = c(-0.78, nvar + 0.04), expand = c(0, 0)) +
    coord_fixed(ratio = 1, clip = "off") +
    labs(
      title = title,
      subtitle = paste0(
        "下三角：两两散点（虚线为 y = x 参考线，点按分级着色）；上三角：Spearman 相关系数；",
        "对角线：方法名称、均值（μ）与标准差（σ）"
      ),
      caption = paste0(
        "成对完整观测；* p<0.05，** p<0.01，*** p<0.001", med_txt,
        "；纳入 ", nvar, " 个得分列（",
        if ("score" %in% vars) "含最终综合分" else "未含最终综合分", "）；",
        "含制动的 s_full 仅 23 辆有值，未纳入矩阵。"
      )
    ) +
    theme_void(base_size = CFG$theme$base_size) +
    theme(
      plot.title = element_text(face = "bold", size = 15, hjust = 0, margin = ggplot2::margin(b = 2)),
      plot.subtitle = element_text(size = 8.8, colour = "grey40", lineheight = 1.1, margin = ggplot2::margin(b = 4)),
      plot.caption = element_text(size = 7.4, colour = "grey42", hjust = 0, lineheight = 1.05,
                                  margin = ggplot2::margin(t = 8)),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.position = "right",
      legend.box = "vertical",
      legend.title = element_text(size = 8.8),
      legend.text = element_text(size = 8.2),
      plot.margin = ggplot2::margin(10, 14, 8, 10)
    ) +
    guides(
      fill = guide_colourbar(order = 1),
      colour = guide_legend(order = 2, override.aes = list(size = 2.3, alpha = 0.9))
    )
  p
}


# =====================================================================
# 9. 交互式 HTML 保存工具（selfcontained 失败 → 退化并内联依赖）
# =====================================================================
# 说明：本机没有 pandoc 时 htmlwidgets::saveWidget(selfcontained = TRUE) 会失败。
# 退化流程：
#   1) 先尝试 selfcontained = TRUE；
#   2) 失败则用 selfcontained = FALSE 保存到临时目录，并把本地 JS/CSS 以
#      “原始字节”内联进单个 HTML（避免 readLines/writeLines 破坏 plotly.js 的
#      多字节字符 / 换行；我们已在 Edge 无头浏览器中验证渲染成功）；
#   3) 若内联也失败，则直接 selfcontained = FALSE 保存到目标位置（旁带
#      compare_files/ 依赖目录），并在日志里说明。
# 返回值均为写入后的 HTML 路径（不可见）。

.viz_inline_widget_html <- function(html_in, html_out) {
  raw_all <- readBin(html_in, "raw", file.info(html_in)$size)
  if (!length(raw_all)) return(FALSE)
  txt <- rawToChar(raw_all)
  Encoding(txt) <- "UTF-8"

  mk <- function(pat) {
    m <- gregexpr(pat, txt, perl = TRUE, useBytes = TRUE)[[1]]
    if (length(m) == 1L && m[1] == -1L) return(list(pos = numeric(0), len = integer(0)))
    list(pos = as.numeric(m), len = as.integer(attr(m, "match.length")))
  }
  s1 <- mk('<script[^>]*src="[^"]+"[^>]*>[[:space:]]*</script>')
  s2 <- mk('<link[^>]*href="[^"]+"[^>]*>')
  pos <- c(s1$pos, s2$pos)
  len <- c(s1$len, s2$len)
  kind <- c(rep("script", length(s1$pos)), rep("link", length(s2$pos)))
  if (!length(pos)) return(FALSE)

  ord <- order(pos)
  pos <- pos[ord]; len <- len[ord]; kind <- kind[ord]
  base <- dirname(html_in)
  chunks <- list()
  cursor <- 1L
  for (k in seq_along(pos)) {
    if (pos[k] > cursor) chunks[[length(chunks) + 1L]] <- raw_all[cursor:(pos[k] - 1L)]
    tag <- rawToChar(raw_all[pos[k]:(pos[k] + len[k] - 1L)])
    ref <- sub('.*(?:src|href)="([^"]+)".*', '\\1', tag)
    f <- file.path(base, ref)
    if (!file.exists(f)) return(FALSE)
    asset <- readBin(f, "raw", file.info(f)$size)
    # 安全校验：资源中不能含结束标签（否则无法安全内联）
    if (kind[k] == "script" && length(grepRaw("</script", asset, ignore.case = TRUE, all = TRUE))) return(FALSE)
    if (kind[k] == "link" && length(grepRaw("</style", asset, ignore.case = TRUE, all = TRUE))) return(FALSE)
    repl <- if (kind[k] == "script") {
      c(charToRaw("<script>\n"), asset, charToRaw("\n</script>"))
    } else {
      c(charToRaw("<style>\n"), asset, charToRaw("\n</style>"))
    }
    chunks[[length(chunks) + 1L]] <- repl
    cursor <- pos[k] + len[k]
  }
  if (cursor <= length(raw_all)) chunks[[length(chunks) + 1L]] <- raw_all[cursor:length(raw_all)]
  out <- do.call(c, chunks)
  writeBin(out, html_out)

  lib_pat <- paste0(tools::file_path_sans_ext(basename(html_in)), "_files")
  length(grepRaw(lib_pat, out, fixed = TRUE, all = TRUE)) == 0L
}

.viz_save_widget_html <- function(widget, path, title = "ZEE Car Performance") {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  # 注意：saveWidget(selfcontained = TRUE) 在缺少 pandoc 时会先创建 <name>_files/
  # 再报错；成功内联单文件后需要清掉这个残留目录。
  sidecar <- paste0(tools::file_path_sans_ext(path), "_files")

  # 1) 首选 selfcontained = TRUE（需要 pandoc）
  sc_ok <- tryCatch({
    htmlwidgets::saveWidget(widget, path, selfcontained = TRUE, title = title)
    TRUE
  }, error = function(e) {
    .log("htmlwidgets::saveWidget(selfcontained = TRUE) 失败：",
         substr(conditionMessage(e), 1, 140))
    FALSE
  })
  if (sc_ok) {
    unlink(sidecar, recursive = TRUE, force = TRUE)
    .log("已保存交互式 HTML（selfcontained = TRUE）：", path)
    return(invisible(path))
  }

  # 2) 退化：暂时 selfcontained = FALSE，随后把依赖内联为单文件
  tmpdir <- tempfile("zee_widget_")
  dir.create(tmpdir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmpdir, recursive = TRUE, force = TRUE), add = TRUE)
  tmp_html <- file.path(tmpdir, basename(path))
  saved <- tryCatch({
    htmlwidgets::saveWidget(widget, tmp_html, selfcontained = FALSE, title = title)
    TRUE
  }, error = function(e) {
    .log("saveWidget(selfcontained = FALSE) 保存失败：", substr(conditionMessage(e), 1, 140))
    FALSE
  })
  if (saved) {
    inlined <- tryCatch(.viz_inline_widget_html(tmp_html, path),
                        error = function(e) {
                          .log("内联 widget 依赖失败：", substr(conditionMessage(e), 1, 140))
                          FALSE
                        })
    if (isTRUE(inlined)) {
      unlink(sidecar, recursive = TRUE, force = TRUE)
      .log("已退化为 selfcontained = FALSE 保存，并将本地 JS/CSS 依赖内联为单文件 HTML：", path)
      return(invisible(path))
    }
  }

  # 3) 最终兜底：直接 selfcontained = FALSE 写到目标路径（旁带 *_files 目录）
  htmlwidgets::saveWidget(widget, path, selfcontained = FALSE, title = title)
  .log("已退化为 selfcontained = FALSE 保存（依赖目录：",
       paste0(tools::file_path_sans_ext(basename(path)), "_files"), "）：", path)
  invisible(path)
}


# =====================================================================
# 10. interactive_compare() — 车型对比面板（plotly 雷达 + 下拉组合 + 悬停明细）
# =====================================================================
# 默认显示综合分前 6 名；下拉菜单可切换“前 3 / 前 6 / 前 10 / 前 15 / 三档各前 3 / 全部”。
# 每个顶点悬停显示：车型、综合分、名次、分级、当前指标百分位与原始值、
# 以及功率/扭矩/极速/加速/整备质量/制动距离的完整明细。
# 颜色：以 CFG$grade$colors 为基色的分级色系（同一分级多车做明度渐变 + 线型区分）；
# 缺失指标保持 NA（connectgaps = TRUE 连接），不会报错。
interactive_compare <- function(score_tbl, metrics = NULL) {
  title <- "车型性能对比面板"
  out_path <- file.path(CFG$paths$output, "interactive", "compare.html")

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L) {
    w <- .viz_empty_widget(title, "暂无可用数据")
    .viz_save_widget_html(w, out_path, title = "车型性能对比面板 | ZEE Car Performance")
    return(w)
  }
  if (!"Model" %in% names(df)) df$Model <- paste0("车型 ", seq_len(nrow(df)))
  df$Model <- as.character(df$Model)

  # 指标：NULL → 5 个核心 pct_*；允许任意数值列（原始指标自动转百分位）
  if (is.null(metrics)) {
    metrics <- .viz_default_pct_metrics(df)
    if (!length(metrics)) {
      metrics <- if (exists("CFG", inherits = TRUE)) CFG$core_metrics else c("hp", "torque", "maxsp", "spup", "weight")
      metrics <- metrics[metrics %in% names(df)]
    }
  }
  metrics <- unique(as.character(metrics))
  metrics <- metrics[metrics %in% names(df)]
  if (!length(metrics)) {
    w <- .viz_empty_widget(title, "所选指标均不存在或不可用")
    .viz_save_widget_html(w, out_path, title = "车型性能对比面板 | ZEE Car Performance")
    return(w)
  }

  pct <- as.data.frame(lapply(metrics, function(m) .viz_pct_value(df, m)))
  names(pct) <- metrics
  pct <- as.data.frame(lapply(pct, function(z) suppressWarnings(as.numeric(z))))
  names(pct) <- metrics
  keep_m <- vapply(pct, function(z) any(!is.na(z)), logical(1))
  metrics <- metrics[keep_m]
  pct <- pct[, keep_m, drop = FALSE]
  if (length(metrics) < 3L) {
    w <- .viz_empty_widget(title, "有效指标不足 3 个，无法绘制雷达对比面板")
    .viz_save_widget_html(w, out_path, title = "车型性能对比面板 | ZEE Car Performance")
    return(w)
  }

  # 行排序：综合分降序（无 score 用百分位均值）
  sc <- if ("score" %in% names(df)) suppressWarnings(as.numeric(df$score)) else rep(NA_real_, nrow(df))
  sc_all_na <- all(is.na(sc))
  if (sc_all_na) sc <- rowMeans(pct, na.rm = TRUE)
  sc[!is.finite(sc)] <- NA_real_
  ord <- order(-sc, na.last = TRUE)
  df <- df[ord, , drop = FALSE]
  pct <- pct[ord, , drop = FALSE]
  n <- nrow(df)
  ok_row <- rowSums(!is.na(pct)) > 0L
  if (!any(ok_row)) {
    w <- .viz_empty_widget(title, "所选指标全为 NA")
    .viz_save_widget_html(w, out_path, title = "车型性能对比面板 | ZEE Car Performance")
    return(w)
  }
  df <- df[ok_row, , drop = FALSE]
  pct <- pct[ok_row, , drop = FALSE]
  sc <- sc[ok_row]
  n <- nrow(df)

  pct[is.na(pct)] <- NA_real_
  k <- length(metrics)

  # 分级、颜色、线型、点形
  g <- if ("grade" %in% names(df)) .viz_grade_factor(df$grade) else factor(rep("未分级", n), levels = "未分级")
  g_chr <- as.character(g)
  if ("grade" %in% names(df)) {
    pal <- .viz_model_palette(df$Model, g_chr)
    within <- stats::ave(seq_len(n), g_chr, FUN = seq_along)
    dash_levels <- c("solid", "dash", "dot", "dashdot", "longdash", "longdashdot")
    dashes <- dash_levels[(within - 1L) %% length(dash_levels) + 1L]
  } else {
    pal <- grDevices::hcl.colors(n, palette = "Dark 3")
    dashes <- rep_len(c("solid", "dash", "dot", "dashdot"), n)
  }
  symbols <- rep_len(c("circle", "diamond", "triangle-up", "square", "cross", "x", "star", "hexagon"), n)

  # 名次 / 分级 / 原始值文本（score 缺失时显示“—”，排序仍可退回百分位均值）
  rk <- .viz_rank_of(df)
  score_disp <- if ("score" %in% names(df)) suppressWarnings(as.numeric(df$score)) else rep(NA_real_, n)
  score_txt <- .viz_fmt(score_disp, 1)
  rank_txt <- ifelse(is.na(rk), "—", as.character(rk))
  grade_txt <- ifelse(g_chr %in% names(.viz_grade_cn), unname(.viz_grade_cn[g_chr]), g_chr)
  fld <- list(
    hp = .viz_raw_field(df, "hp", 0, "hp"),
    torque = .viz_raw_field(df, "torque", 0, "Nm"),
    maxsp = .viz_raw_field(df, "maxsp", 0, "km/h"),
    spup = .viz_raw_field(df, "spup", 2, "s"),
    weight = .viz_raw_field(df, "weight", 0, "kg"),
    bkmr = .viz_raw_field(df, "bkmr", 1, "m")
  )
  base_cd <- cbind(score_txt, rank_txt, grade_txt,
                   fld$hp, fld$torque, fld$maxsp, fld$spup, fld$weight, fld$bkmr)

  # 每个指标的原始值文本（pct_* → 对应原始列；得分列 → 自身）
  metric_raw <- matrix("—", nrow = n, ncol = k)
  for (j in seq_len(k)) {
    m <- metrics[j]
    info <- .viz_metric_info(m)
    if (info$is_pct && info$base %in% names(df)) {
      dt <- if (info$base == "spup") 2L else if (info$base == "bkmr") 1L else 0L
      metric_raw[, j] <- .viz_raw_field(df, info$base, dt, info$unit)
    } else if (m %in% c("score") || startsWith(m, "s_") || startsWith(m, "p_")) {
      metric_raw[, j] <- .viz_fmt(df[[m]], 1)
    } else {
      dt <- if (info$base == "spup") 2L else if (info$base == "bkmr") 1L else 1L
      metric_raw[, j] <- .viz_raw_field(df, m, dt, info$unit)
    }
  }

  theta_lab <- vapply(metrics, function(m) .viz_label(m, short = TRUE), character(1))

  # 默认可见 & 下拉组合：
  #   默认 = 综合分前 3 名 + 最低 1 名（与 plot_radar 的自动选取一致；跨分级便于对比，
  #   避免只选前 3 名时全部挤在 0–100 外圈、难以看出差异）；
  #   左上角下拉菜单可切换前 3 / 前 6 / 前 10 / 前 15 / 三档各前 3 / 全部车型。
  sets <- list()
  sc_ok <- which(!is.na(sc))
  default_set <- seq_len(n)
  if (length(sc_ok) >= 4L) {
    sc_ord <- sc_ok[order(-sc[sc_ok])]
    default_set <- sort(unique(c(utils::head(sc_ord, 3L), utils::tail(sc_ord, 1L))))
    sets[["默认：前 3 名 + 最低 1 名"]] <- default_set
  }
  sizes <- c(3L, 6L, 10L, 15L)
  sizes <- sizes[sizes < n]
  for (sz in sizes) sets[[sprintf("综合分前 %d 名", sz)]] <- seq_len(sz)
  if ("grade" %in% names(df)) {
    per_grade <- unlist(lapply(c("General", "Advanced", "Superior"), function(gl) {
      idx <- which(g_chr == gl)
      utils::head(idx, 3L)
    }), use.names = FALSE)
    per_grade <- sort(unique(per_grade))
    if (length(per_grade) >= 3L && length(per_grade) < n) {
      sets[["三档各前 3 名"]] <- per_grade
    }
  }
  sets[["全部车型"]] <- seq_len(n)
  default_idx <- 1L
  for (b in seq_along(sets)) {
    if (length(sets[[b]]) == length(default_set) && setequal(sets[[b]], default_set)) {
      default_idx <- b
      break
    }
  }

  ht <- paste0(
    "<b>%{fullData.name}</b><br>",
    "综合分 %{customdata[0]}｜第 %{customdata[1]} 名｜%{customdata[2]}<br>",
    "<b>%{theta}</b>：百分位 %{r:.1f}（原始值 %{customdata[3]}）<br>",
    "<span style='font-size:11px'>功率 %{customdata[4]}｜扭矩 %{customdata[5]}｜极速 %{customdata[6]}<br>",
    "0–100 km/h %{customdata[7]}｜整备质量 %{customdata[8]}｜制动 %{customdata[9]}</span>",
    "<extra></extra>"
  )

  p <- plotly::plot_ly(height = 720)
  for (i in seq_len(n)) {
    r_row <- as.numeric(pct[i, ])
    cd <- cbind(
      rep(score_txt[i], k), rep(rank_txt[i], k), rep(grade_txt[i], k),
      metric_raw[i, ],
      rep(fld$hp[i], k), rep(fld$torque[i], k), rep(fld$maxsp[i], k),
      rep(fld$spup[i], k), rep(fld$weight[i], k), rep(fld$bkmr[i], k)
    )
    # 闭合多边形
    r_plot <- c(r_row, r_row[1])
    th_plot <- c(theta_lab, theta_lab[1])
    cd_plot <- rbind(cd, cd[1, , drop = FALSE])
    p <- plotly::add_trace(
      p, type = "scatterpolar", mode = "lines+markers",
      r = r_plot, theta = th_plot, name = df$Model[i],
      customdata = cd_plot,
      line = list(color = pal[i], width = 2.2, dash = dashes[i]),
      marker = list(color = pal[i], size = 5, symbol = symbols[i],
                    line = list(color = "white", width = 0.7)),
      fill = "toself", fillcolor = .viz_rgba(pal[i], 0.12),
      hovertemplate = ht, connectgaps = TRUE,
      visible = i %in% default_set, showlegend = FALSE
    )
  }

  buttons <- lapply(seq_along(sets), function(b) {
    vis <- as.list(rep(FALSE, n))
    vis[sets[[b]]] <- TRUE
    list(method = "restyle", args = list("visible", vis), label = names(sets)[b])
  })

  sub_txt <- if (length(sets) >= 2L && length(sc_ok) >= 4L) {
    paste0("默认展示综合分前 3 名 + 最低 1 名（共 ", length(default_set), " 辆）；",
           "左上角下拉菜单切换对比组合；颜色 = 分级色系（同分级以明度/线型区分）；悬停顶点查看完整明细")
  } else if (length(sets) >= 2L) {
    paste0("默认展示全部 ", n, " 辆车型；左上角下拉菜单切换对比组合；悬停顶点查看完整明细")
  } else {
    "颜色 = 分级色系；悬停顶点查看该车型完整明细"
  }

  lay <- list(
    title = list(
      text = paste0("<b>", title, "</b><br><span style='font-size:12px;color:#666666'>", sub_txt, "</span>"),
      x = 0.5, xanchor = "center", y = 0.965, yanchor = "top",
      font = list(size = 19, color = "#1a1a1a")
    ),
    polar = list(
      radialaxis = list(visible = TRUE, range = c(0, 100), tickvals = seq(0, 100, 20),
                        tickfont = list(size = 9, color = "#777777"),
                        gridcolor = "#e3e3e3", linecolor = "#c8c8c8",
                        angle = 90, tickangle = 90),
      angularaxis = list(rotation = 90, direction = "clockwise",
                         tickfont = list(size = 12, color = "#222222"),
                         gridcolor = "#dcdcdc", linecolor = "#bdbdbd")
    ),
    paper_bgcolor = "#ffffff",
    margin = list(l = 70, r = 70, t = 112, b = 50),
    font = list(family = "Microsoft YaHei, Noto Sans SC, Arial, sans-serif", size = 12, color = "#222222"),
    hovermode = "closest",
    hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#cccccc",
                      font = list(size = 12, family = "Microsoft YaHei, Noto Sans SC, Arial, sans-serif"))
  )
  if (length(sets) >= 2L) {
    lay$updatemenus <- list(list(
      type = "dropdown", direction = "down",
      x = 0.01, xanchor = "left", y = 1.13, yanchor = "top",
      showactive = TRUE, active = default_idx - 1L,
      bgcolor = "#ffffff", bordercolor = "#cfcfcf", font = list(size = 12),
      buttons = buttons
    ))
  }
  p <- do.call(plotly::layout, c(list(p), lay))
  p <- plotly::config(p, displaylogo = FALSE, responsive = TRUE)

  .viz_save_widget_html(p, out_path, title = "车型性能对比面板 | ZEE Car Performance")
  p
}


# =====================================================================
# 11. interactive_ranking() — 交互式排名条形图（plotly）
# =====================================================================
# 横向条形（自适应高度，38 辆约 1080 px）；颜色 = 性能分级（CFG$grade$colors）；
# 误差条 = 综合分 95% CI（score_ci_low/high）；悬停显示名次区间、分数区间与关键指标。
interactive_ranking <- function(score_tbl) {
  title <- "车辆性能综合得分排名"
  out_path <- file.path(CFG$paths$output, "interactive", "ranking.html")

  df <- tryCatch(as.data.frame(score_tbl), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0L || !"score" %in% names(df)) {
    w <- .viz_empty_widget(title, "暂无可用评分数据（缺少 score 列）")
    .viz_save_widget_html(w, out_path, title = "车辆性能综合得分排名 | ZEE Car Performance")
    return(w)
  }
  df$score <- suppressWarnings(as.numeric(df$score))
  if (all(is.na(df$score))) {
    w <- .viz_empty_widget(title, "暂无可用评分数据（score 全为 NA）")
    .viz_save_widget_html(w, out_path, title = "车辆性能综合得分排名 | ZEE Car Performance")
    return(w)
  }
  if (!"Model" %in% names(df)) df$Model <- paste0("车型 ", seq_len(nrow(df)))
  df$Model <- as.character(df$Model)
  df$rank <- .viz_rank_of(df)
  df <- df[!is.na(df$score), , drop = FALSE]
  df <- df[order(-df$score, df$rank, df$Model), , drop = FALSE]
  n <- nrow(df)
  df$.y <- rev(seq_len(n))

  # 分级
  has_grade <- "grade" %in% names(df)
  g <- if (has_grade) .viz_grade_factor(df$grade) else factor(rep("全部车型", n), levels = "全部车型")
  g_chr <- as.character(g)
  g_lab <- ifelse(g_chr %in% names(.viz_grade_cn), unname(.viz_grade_cn[g_chr]), g_chr)

  # 分数 CI / 名次 CI
  has_score_ci <- all(c("score_ci_low", "score_ci_high") %in% names(df))
  if (has_score_ci) {
    slo <- suppressWarnings(as.numeric(df$score_ci_low))
    shi <- suppressWarnings(as.numeric(df$score_ci_high))
    has_score_ci <- any(!is.na(slo) & !is.na(shi))
  } else {
    slo <- rep(NA_real_, n); shi <- rep(NA_real_, n)
  }
  if (!has_score_ci) { slo <- rep(NA_real_, n); shi <- rep(NA_real_, n) }
  slo_c <- pmin(100, pmax(0, slo)); shi_c <- pmin(100, pmax(0, shi))
  ci_txt <- ifelse(is.na(slo) | is.na(shi), "—",
                   sprintf("[%.1f, %.1f]", slo_c, shi_c))
  # 名次 CI
  has_rank_ci <- all(c("ci_low", "ci_high") %in% names(df))
  if (has_rank_ci) {
    rlo <- suppressWarnings(as.numeric(df$ci_low)); rhi <- suppressWarnings(as.numeric(df$ci_high))
    has_rank_ci <- any(!is.na(rlo) & !is.na(rhi))
  } else {
    rlo <- rep(NA_real_, n); rhi <- rep(NA_real_, n)
  }
  rci_txt <- ifelse(is.na(rlo) | is.na(rhi), "—",
                    sprintf("[%d–%d]", round(rlo), round(rhi)))

  # 明细字段
  fld <- list(
    hp = .viz_raw_field(df, "hp", 0, "hp"),
    torque = .viz_raw_field(df, "torque", 0, "Nm"),
    maxsp = .viz_raw_field(df, "maxsp", 0, "km/h"),
    spup = .viz_raw_field(df, "spup", 2, "s"),
    weight = .viz_raw_field(df, "weight", 0, "kg"),
    bkmr = .viz_raw_field(df, "bkmr", 1, "m")
  )
  cd <- cbind(
    df$Model, ifelse(is.na(df$rank), "—", as.character(df$rank)), g_lab,
    ci_txt, rci_txt, fld$hp, fld$torque, fld$maxsp, fld$spup, fld$weight, fld$bkmr
  )

  ht <- paste0(
    "<b>%{customdata[0]}</b><br>",
    "综合分 %{x:.1f}｜第 %{customdata[1]} 名｜%{customdata[2]}<br>",
    "综合分 95% CI：%{customdata[3]}<br>",
    "名次 95% CI：%{customdata[4]}<br>",
    "<span style='font-size:11px'>功率 %{customdata[5]}｜扭矩 %{customdata[6]}｜极速 %{customdata[7]}<br>",
    "0–100 km/h %{customdata[8]}｜整备质量 %{customdata[9]}｜制动 %{customdata[10]}</span>",
    "<extra></extra>"
  )

  # 误差条（仅当 score_ci 可用）；NA 处补 0 → 不显示
  if (has_score_ci) {
    err_plus <- pmax(0, shi_c - df$score); err_plus[is.na(err_plus)] <- 0
    err_minus <- pmax(0, df$score - slo_c); err_minus[is.na(err_minus)] <- 0
  }

  h <- max(560, 24L * n + 175L)
  p <- plotly::plot_ly(height = h)

  if (has_grade) {
    grade_levels <- levels(g)[table(g) > 0L]
    grade_levels <- c(intersect(c("General", "Advanced", "Superior"), grade_levels),
                      setdiff(grade_levels, c("General", "Advanced", "Superior")))
    gp <- .viz_grade_pal(extra = g_chr)
    for (gl in grade_levels) {
      idx <- which(g_chr == gl)
      col <- if (gl %in% names(gp)) unname(gp[gl]) else "grey65"
      tr <- list(
        type = "bar", orientation = "h",
        x = df$score[idx], y = df$.y[idx],
        name = if (gl %in% names(.viz_grade_cn)) unname(.viz_grade_cn[gl]) else gl,
        marker = list(color = col, line = list(color = "white", width = 0.4)),
        customdata = cd[idx, , drop = FALSE],
        hovertemplate = ht, showlegend = FALSE,
        cliponaxis = FALSE
      )
      if (has_score_ci) {
        tr$error_x <- list(type = "data", symmetric = FALSE,
                           array = err_plus[idx], arrayminus = err_minus[idx],
                           color = "#2b2b2b", thickness = 1.1, width = 4, visible = TRUE)
      }
      p <- do.call(plotly::add_trace, c(list(p), tr))
    }
  } else {
    tr <- list(
      type = "bar", orientation = "h",
      x = df$score, y = df$.y,
      name = "全部车型",
      marker = list(color = CFG$theme$palette[1], line = list(color = "white", width = 0.4)),
      customdata = cd, hovertemplate = ht, showlegend = FALSE, cliponaxis = FALSE
    )
    if (has_score_ci) {
      tr$error_x <- list(type = "data", symmetric = FALSE,
                         array = err_plus, arrayminus = err_minus,
                         color = "#2b2b2b", thickness = 1.1, width = 4, visible = TRUE)
    }
    p <- do.call(plotly::add_trace, c(list(p), tr))
  }

  # 分数标签：放在误差条右端之外（避免误差条横线穿过文字）
  text_x <- df$score
  if (has_score_ci) text_x <- pmax(df$score, shi_c, na.rm = TRUE)
  text_x <- pmin(100, pmax(0, text_x)) + 2.0
  p <- plotly::add_trace(
    p, type = "scatter", mode = "text",
    x = text_x, y = df$.y, text = sprintf("%.1f", df$score),
    textfont = list(size = if (n > 24L) 9.5 else 11, color = "#333333"),
    showlegend = FALSE, hoverinfo = "skip", cliponaxis = FALSE
  )

  # 颜色图例（用 annotation 绘制，避免与标题/轴标题争空间）
  ann <- list()
  if (has_grade) {
    gp2 <- .viz_grade_pal(extra = g_chr)
    present <- c("General", "Advanced", "Superior")
    parts <- character(0)
    for (gl in present) {
      if (!gl %in% g_chr) next
      cn <- unname(.viz_grade_cn[gl])
      col <- unname(gp2[gl])
      parts <- c(parts, sprintf("<span style='color:%s'>●</span> %s", col, cn))
    }
    if ("未分级" %in% g_chr) parts <- c(parts, "<span style='color:grey75'>●</span> 未分级")
    ann[[length(ann) + 1L]] <- list(
      text = paste(parts, collapse = "　　"),
      xref = "paper", yref = "paper", x = 1, y = 1.06, xanchor = "right", yanchor = "bottom",
      showarrow = FALSE, font = list(size = 11, color = "#444444"),
      align = "right"
    )
  }
  p <- plotly::layout(
    p,
    barmode = "overlay", bargap = 0.25,
    title = list(
      text = paste0("<b>", title, "</b><br><span style='font-size:12px;color:#666666'>",
                    "按综合分降序；颜色 = 性能分级；悬停柱体查看完整明细与 95% 置信区间；",
                    if (has_score_ci) "误差条 = 综合分 95% 置信区间" else "未提供综合分置信区间（score_ci_* 缺失或全为 NA）",
                    "</span>"),
      x = 0.01, xanchor = "left", y = 0.975, yanchor = "top",
      font = list(size = 20, color = "#1a1a1a")
    ),
    xaxis = list(range = c(0, 108), title = list(text = "综合得分（0–100）", standoff = 10),
                 gridcolor = "#ececec", zeroline = FALSE, linecolor = "#bbbbbb",
                 tickfont = list(size = 10, color = "#555555")),
    yaxis = list(tickvals = df$.y, ticktext = df$Model, range = c(0.4, n + 0.6),
                 tickfont = list(size = if (n > 24L) 10.5 else 12, color = "#222222"),
                 showgrid = FALSE, zeroline = FALSE, title = ""),
    annotations = ann,
    margin = list(l = 185, r = 40, t = 105, b = 78),
    paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff",
    font = list(family = "Microsoft YaHei, Noto Sans SC, Arial, sans-serif", size = 12, color = "#222222"),
    hovermode = "closest",
    hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#cccccc",
                      font = list(size = 12, family = "Microsoft YaHei, Noto Sans SC, Arial, sans-serif"))
  )
  p <- plotly::config(p, displaylogo = FALSE, responsive = TRUE)

  .viz_save_widget_html(p, out_path, title = "车辆性能综合得分排名 | ZEE Car Performance")
  p
}


# =====================================================================
# 12. mock_score_tbl() — 38 行假数据（列名与真实契约完全一致，含合理 NA）
# =====================================================================
# 用途：真实评分表尚未到位时对所有绘图函数做冒烟测试。
# 额外包含 lead 约定的 score_ci_low / score_ci_high（综合分 95% CI，含少量 NA）。
# 采用固定随机种子（且退出时恢复全局 RNG 状态），结果可复现。
mock_score_tbl <- function(seed = NULL) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  if (is.null(seed)) seed <- if (exists("CFG", inherits = TRUE)) CFG$seed + 2026L else 20260109L
  set.seed(seed)

  spec <- data.frame(
    Model = c(
      "Civic Type R", "A45 AMG", "Audi RS3", "BMW M4", "C63 AMG", "AMG C63 S",
      "Audi RS4", "BMW M5", "Audi RS6", "BMW M760Li", "MINI Clubman JCW",
      "BMW X5 xDrive40i", "Benz GLE 450 3.0", "Benz GLE 450 2.5",
      "Audi R8", "AMG GT BS", "Honda NSX", "911 Turbo S", "Mclaren 570S",
      "911 Carrera 4S", "718 Boxter S", "KTM X-BOW GT", "Lotus Evora GT410",
      "Jaguar F-Type SVR", "Huraran EVO", "Lamborgini Revuelto", "Aventador SVJ",
      "Lamborgini Gallardo", "Ferrari F430", "Ferrari 458", "Ferrari 599",
      "Ferrari 612", "Ferrari 812", "Ferrari 488 GTB", "Ferrari Roma",
      "Ferrari 296 GTB", "Ferrari SF90", "Ferrari LaFerrari"
    ),
    category = c(rep("Performance_Car", 14L), rep("Supercar", 24L)),
    level = c(
      "A", "A", "B", "B", "B", "B", "C", "C", "C", "D", "A", "C", "C", "C",
      "S", "S", "S", "S", "S", "S", "S", "G", "S", "S", "S", "S", "S", "S",
      "S", "S", "S", "S", "S", "S", "S", "S", "S", "S"
    ),
    level_source = c(
      "historical_record", "inferred_platform", "inferred_platform", "inferred_platform",
      "inferred_platform", "inferred_platform", "inferred_platform", "inferred_platform",
      "inferred_platform", "historical_record", "inferred_new", "inferred_new",
      "inferred_new", "inferred_new",
      "inferred_platform", "inferred_platform", "inferred_platform", "historical_record",
      "inferred_platform", "inferred_platform", "inferred_platform", "historical_rmd_comment",
      "historical_record", "inferred_platform", "inferred_platform", "inferred_platform",
      "inferred_platform", "inferred_platform", "inferred_platform", "inferred_platform",
      "inferred_platform", "inferred_platform", "historical_record", "inferred_platform",
      "inferred_platform", "inferred_platform", "inferred_platform", "inferred_platform"
    ),
    stringsAsFactors = FALSE
  )
  n <- nrow(spec)

  is_super <- spec$category == "Supercar"
  hp <- ifelse(is_super, round(stats::runif(n, 480, 1000)), round(stats::runif(n, 280, 650)))
  torque <- round(hp * stats::runif(n, 1.00, 1.60))
  maxsp <- round(ifelse(is_super, stats::runif(n, 290, 350), stats::runif(n, 240, 320)))
  spup <- round(ifelse(is_super, stats::runif(n, 2.4, 3.6), stats::runif(n, 3.2, 5.0)), 2)
  weight <- round(ifelse(is_super, stats::runif(n, 1350, 1800), stats::runif(n, 1450, 2300)))
  bkmr <- round(stats::runif(n, 31, 40), 1)
  bkmr[sample.int(n, 15L)] <- NA_real_

  pct_of <- function(x, lower = FALSE) {
    ok <- !is.na(x)
    m <- sum(ok)
    if (m < 2L) return(rep(NA_real_, length(x)))
    r <- rank(if (lower) -x else x, na.last = "keep", ties.method = "average")
    round((r - 1) / (m - 1) * 100, 2)
  }
  pct_hp <- pct_of(hp)
  pct_torque <- pct_of(torque)
  pct_maxsp <- pct_of(maxsp)
  pct_spup <- pct_of(spup, lower = TRUE)
  pct_weight <- pct_of(weight, lower = TRUE)
  pct_bkmr <- pct_of(bkmr, lower = TRUE)

  # 基础分：加权百分位后拉伸到 28–96，再叠加方法特定噪声
  base01 <- 0.30 * pct_hp + 0.20 * pct_torque + 0.20 * pct_maxsp +
    0.20 * pct_spup + 0.10 * pct_weight
  base <- scales::rescale(base01, to = c(28, 96))
  clip100 <- function(x) round(pmin(100, pmax(0, x)), 2)
  s_equal <- clip100(base + stats::rnorm(n, 0, 1.8))
  s_entropy <- clip100(base + stats::rnorm(n, 0, 2.0))
  s_critic <- clip100(base * 0.96 + 2 + stats::rnorm(n, 0, 2.0))
  s_topsis <- clip100(base + 0.25 * (pct_maxsp - 50) + stats::rnorm(n, 0, 1.8))
  s_pca <- clip100(0.88 * base + 6 + stats::rnorm(n, 0, 2.4))
  s_ahp <- clip100(0.90 * base + 4 + 0.10 * pct_torque + stats::rnorm(n, 0, 1.8))
  s_full <- ifelse(is.na(pct_bkmr), NA_real_,
                   clip100(0.82 * base + 0.18 * pct_bkmr + stats::rnorm(n, 0, 1.2)))
  score <- clip100(0.82 * base + 0.18 * rowMeans(cbind(s_equal, s_entropy, s_critic, s_topsis, s_pca, s_ahp)) +
                     stats::rnorm(n, 0, 0.8))

  rank <- as.integer(rank(-score, ties.method = "min"))

  # 分级：按综合分三分位切分（与 03 的分档逻辑同构的 mock 版）
  br <- stats::quantile(score, probs = c(0, 1 / 3, 2 / 3, 1), names = FALSE)
  grade <- as.character(cut(score, breaks = br, labels = c("General", "Advanced", "Superior"),
                            include.lowest = TRUE))
  grade[is.na(grade)] <- "General"

  # 聚类：与分级大体一致（做 5 个扰动），并留 2 个 NA 供 NA 容忍测试
  cluster <- ifelse(grade == "Superior", 1L, ifelse(grade == "Advanced", 2L, 3L))
  flip <- sample.int(n, 5L)
  for (k in flip) cluster[k] <- sample(setdiff(1:3, cluster[k]), 1L)
  cluster[sample.int(n, 2L)] <- NA_integer_

  p_sportscar <- round(stats::plogis((score - 58) / 9 + stats::rnorm(n, 0, 0.4)), 3)
  p_sportscar[sample.int(n, 2L)] <- NA_real_
  lap_nurburgring_pred <- round(465 - (score - 50) * 1.25 + stats::rnorm(n, 0, 5), 1)
  lap_topgear_pred <- round(96 - (score - 50) * 0.34 + stats::rnorm(n, 0, 1.6), 2)
  lap_lightning_pred <- round(84 - (score - 50) * 0.34 + stats::rnorm(n, 0, 1.6), 2)
  lap_nurburgring_pred[sample.int(n, 2L)] <- NA_real_
  lap_topgear_pred[sample.int(n, 2L)] <- NA_real_
  lap_lightning_pred[sample.int(n, 2L)] <- NA_real_

  # 名次置信区间（1–38，整数；少量 NA）
  ci_low <- as.integer(pmax(1L, rank - sample.int(4L, n, replace = TRUE)))
  ci_high <- as.integer(pmin(n, rank + sample.int(4L, n, replace = TRUE)))
  miss_ci <- sample.int(n, 3L)
  ci_low[miss_ci] <- NA_integer_
  ci_high[miss_ci] <- NA_integer_

  # 综合分 95% CI（少量 NA）
  halfw <- stats::runif(n, 1.8, 4.8)
  score_ci_low <- clip100(score - halfw)
  score_ci_high <- clip100(score + halfw)
  miss_sci <- sample.int(n, 4L)
  score_ci_low[miss_sci] <- NA_real_
  score_ci_high[miss_sci] <- NA_real_

  out <- tibble::tibble(
    Model = spec$Model,
    category = factor(spec$category, levels = c("Performance_Car", "Supercar")),
    level = factor(spec$level, levels = c("A", "B", "C", "D", "S", "G")),
    level_source = spec$level_source,
    hp = as.numeric(hp), torque = as.numeric(torque), maxsp = as.numeric(maxsp),
    spup = as.numeric(spup), weight = as.numeric(weight), bkmr = as.numeric(bkmr),
    pct_hp = pct_hp, pct_torque = pct_torque, pct_maxsp = pct_maxsp,
    pct_spup = pct_spup, pct_weight = pct_weight, pct_bkmr = pct_bkmr,
    s_equal = s_equal, s_entropy = s_entropy, s_critic = s_critic,
    s_topsis = s_topsis, s_pca = s_pca, s_ahp = s_ahp, s_full = s_full,
    score = score, rank = rank, ci_low = ci_low, ci_high = ci_high,
    grade = factor(grade, levels = c("General", "Advanced", "Superior")),
    cluster = as.integer(cluster),
    p_sportscar = p_sportscar,
    lap_nurburgring_pred = lap_nurburgring_pred,
    lap_topgear_pred = lap_topgear_pred,
    lap_lightning_pred = lap_lightning_pred,
    score_ci_low = score_ci_low,
    score_ci_high = score_ci_high
  )

  # 行顺序打乱（模拟真实评分表不一定按名次排序）
  out[sample.int(n), , drop = FALSE]
}


# =====================================================================
# 13. render_all_figures() — 一键产出全部图
# =====================================================================
# 依次调用：
#   1 plot_ranking        → fig01_ranking.png
#   2 plot_radar          → fig02_radar.png
#   3 plot_parallel       → fig03_parallel.png
#   4 plot_corr           → fig04_corr.png
#   5 plot_grade_compare  → fig05_grade_compare.png
#   6 plot_alluvial       → fig06_alluvial.png
#   7 plot_method_agreement → fig07_method_agreement.png
#   8 interactive_compare → output/interactive/compare.html
#   9 interactive_ranking → output/interactive/ranking.html
# 返回 list(paths = chr)；每张图保存时打印路径。
render_all_figures <- function(score_tbl, cars) {
  dir.create(CFG$paths$figures, recursive = TRUE, showWarnings = FALSE)
  int_dir <- file.path(CFG$paths$output, "interactive")
  dir.create(int_dir, recursive = TRUE, showWarnings = FALSE)

  .log("开始产出全部图形（7 张 PNG + 2 个交互式 HTML）…")
  paths <- character(0)

  paths <- c(paths, .viz_save_png(plot_ranking(score_tbl), "fig01_ranking.png"))
  paths <- c(paths, .viz_save_png(plot_radar(score_tbl), "fig02_radar.png"))
  paths <- c(paths, .viz_save_png(plot_parallel(score_tbl), "fig03_parallel.png"))
  paths <- c(paths, .viz_save_png(plot_corr(cars), "fig04_corr.png"))
  paths <- c(paths, .viz_save_png(plot_grade_compare(score_tbl), "fig05_grade_compare.png"))
  paths <- c(paths, .viz_save_png(plot_alluvial(score_tbl), "fig06_alluvial.png"))
  paths <- c(paths, .viz_save_png(plot_method_agreement(score_tbl), "fig07_method_agreement.png"))

  # interactive_* 内部负责保存 HTML，并返回 htmlwidget
  invisible(interactive_compare(score_tbl))
  paths <- c(paths, file.path(int_dir, "compare.html"))
  invisible(interactive_ranking(score_tbl))
  paths <- c(paths, file.path(int_dir, "ranking.html"))

  .log("全部图件产出完成：", length(paths), " 个文件（",
       sum(grepl("\\.png$", paths)), " PNG + ",
       sum(grepl("\\.html$", paths)), " HTML）")
  list(paths = paths)
}
