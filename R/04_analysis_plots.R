# ============================================================
# R/04_analysis_plots.R
# 그림 3-5 ~ 3-8, 5-1 ~ 5-8, 6-1 ~ 6-4
# (루브릭 4종은 03_rubric_plots.R)
# ============================================================


# ── 그림 3-5: 7편 G·N·C 프로파일 ──────────────────────────

#' 그림 3-5: 핵심 7편 G·N·C 막대 프로파일
#'
#' @param films7 core7_scores() 에 compute_indices() 를 적용한 data.frame
#' @param base_family 폰트 패밀리
#' @export
plot_gnc_profile <- function(films7, base_family = "") {
  profile_long <- films7 |>
    dplyr::select(film, G, N, C) |>
    tidyr::pivot_longer(c(G, N, C), names_to = "axis", values_to = "score") |>
    dplyr::mutate(
      axis = factor(axis, levels = c("G", "N", "C"),
                    labels = c("G (\uc7a5\ub974\uc801 \ud544\uc5f0\uc131)",
                               "N (\uc11c\uc0ac\uc801 \ubc29\ud5a5\uc131)",
                               "C (\uc778\uc9c0\uc801 \uc804\ubcf5\uc131)"))
    )

  ggplot2::ggplot(
    profile_long,
    ggplot2::aes(x = film, y = score, fill = axis)
  ) +
    ggplot2::geom_col(
      position = ggplot2::position_dodge(width = 0.75),
      width = 0.68, color = "black", linewidth = 0.35
    ) +
    ggplot2::geom_hline(
      yintercept = c(1, 2, 3, 4, 5),
      color = "grey80", linewidth = 0.3, linetype = "dotted"
    ) +
    ggplot2::scale_fill_manual(
      name   = "\ucd95",
      values = c(
        "G (\uc7a5\ub974\uc801 \ud544\uc5f0\uc131)" = "grey20",
        "N (\uc11c\uc0ac\uc801 \ubc29\ud5a5\uc131)" = "grey60",
        "C (\uc778\uc9c0\uc801 \uc804\ubcf5\uc131)" = "grey88"
      )
    ) +
    ggplot2::scale_y_continuous(breaks = 0:5, limits = c(0, 5.4)) +
    ggplot2::labs(
      title    = "\ubd84\uc11d \ub300\uc0c1 7\ud3b8 G\u00b7N\u00b7C \ud504\ub85c\ud30c\uc77c",
      subtitle = "\uc9c4\ud55c \ub9c9\ub300: G  |  \uc911\uac04 \ub9c9\ub300: N  |  \uc61b\uc740 \ub9c9\ub300: C",
      x = NULL, y = "\uc810\uc218 (0\u20135)"
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      axis.text.x     = ggplot2::element_text(size = 10, angle = 15, hjust = 1),
      legend.position = "bottom"
    )
}


# ── 그림 3-6: 7편 S값 수평 막대 ────────────────────────────

#' 그림 3-6: 핵심 7편 S 수평 막대 비교
#'
#' @param films7 compute_indices() 가 적용된 7편 data.frame
#' @param base_family 폰트 패밀리
#' @export
plot_s_bar <- function(films7, base_family = "") {
  dat <- films7 |>
    dplyr::mutate(
      bar_fill  = dplyr::if_else(film == "\ubbf8\ud0a4 17", "grey10", "grey50"),
      bar_hjust = dplyr::if_else(S > 0.6, 1.1, -0.15),
      bar_tcol  = dplyr::if_else(S > 0.6, "white", "black")
    )

  ggplot2::ggplot(dat, ggplot2::aes(x = S, y = film)) +
    ggplot2::annotate("rect", xmin = 0,   xmax = 1.5,
                      ymin = -Inf, ymax = Inf, fill = "grey96", alpha = 0.7) +
    ggplot2::annotate("rect", xmin = 1.5, xmax = 3.5,
                      ymin = -Inf, ymax = Inf, fill = "grey86", alpha = 0.7) +
    ggplot2::annotate("rect", xmin = 3.5, xmax = 5.3,
                      ymin = -Inf, ymax = Inf, fill = "grey72", alpha = 0.7) +
    ggplot2::geom_vline(
      xintercept = c(1.5, 3.5),
      linetype = "dashed", color = "grey35", linewidth = 0.5
    ) +
    ggplot2::geom_col(
      ggplot2::aes(fill = bar_fill),
      width = 0.65, color = "black", linewidth = 0.35
    ) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("S = %.2f", S),
                   hjust = bar_hjust, color = bar_tcol),
      size = 3.8, family = base_family
    ) +
    ggplot2::annotate("text", x = 0.75, y = 7.55,
                      label = "\ub099\uc740 \uc804\ubcf5\uc131\n(0\u20131.5)",
                      size = 2.8, color = "grey25",
                      family = base_family, lineheight = 0.85) +
    ggplot2::annotate("text", x = 2.5, y = 7.55,
                      label = "\uc911\uac04 \uc804\ubcf5\uc131\n(1.5\u20133.5)",
                      size = 2.8, color = "grey25",
                      family = base_family, lineheight = 0.85) +
    ggplot2::annotate("text", x = 4.25, y = 7.55,
                      label = "\ub192\uc740 \uc804\ubcf5\uc131\n(3.5\u20135.0)",
                      size = 2.8, color = "grey25",
                      family = base_family, lineheight = 0.85) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(limits = c(0, 5.3), breaks = 0:5) +
    ggplot2::labs(
      title    = "\ubd84\uc11d \ub300\uc0c1 7\ud3b8 \uc885\ud569 \uc804\ubcf5\uc131 \uc9c0\uc218(S) \ube44\uad50",
      subtitle = "S = 0.2 \u00d7 G \u00d7 (N + C) / 2   |   \ucd5c\ub300\uac12 5.0",
      x = "S (\uc885\ud569 \uc804\ubcf5\uc131 \uc9c0\uc218)", y = NULL
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      axis.text.y     = ggplot2::element_text(size = 11),
      legend.position = "none"
    )
}


# ── 그림 3-7: S–AI 매트릭스 산점도 (7편) ───────────────────

#' 그림 3-7: 핵심 7편 S–AI 매트릭스 산점도
#'
#' @param films7 compute_indices() 가 적용된 7편 data.frame
#' @param base_family 폰트 패밀리
#' @export
plot_s_ai_matrix <- function(films7, base_family = "") {
  dat <- films7 |>
    dplyr::mutate(is_miki = film == "\ubbf8\ud0a4 17")

  ggplot2::ggplot(
    dat,
    ggplot2::aes(x = AI, y = S, shape = is_miki, size = is_miki)
  ) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = 2, ymin = 1.5, ymax = Inf,
                      fill = "grey93", alpha = 0.7) +
    ggplot2::annotate("rect", xmin = 2, xmax = Inf, ymin = 1.5, ymax = Inf,
                      fill = "grey80", alpha = 0.7) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = 2, ymin = -Inf, ymax = 1.5,
                      fill = "grey80", alpha = 0.7) +
    ggplot2::annotate("rect", xmin = 2, xmax = Inf, ymin = -Inf, ymax = 1.5,
                      fill = "grey62", alpha = 0.7) +
    ggplot2::geom_vline(xintercept = 2.0, linetype = "longdash",
                        color = "grey30", linewidth = 0.6) +
    ggplot2::geom_hline(yintercept = 1.5, linetype = "longdash",
                        color = "grey30", linewidth = 0.6) +
    ggplot2::annotate("text", x = 0.55, y = 4.4,
                      label = "\uc815\ub82c\ud615\n(\uace0\uc804\ubcf5\u00b7\uc800\ub2e8\uc808)",
                      size = 3.1, color = "grey15",
                      family = base_family, lineheight = 0.9, fontface = "bold") +
    ggplot2::annotate("text", x = 3.55, y = 4.4,
                      label = "\uacfc\ub3c4\uae30\ud615\n(\uace0\uc804\ubcf5\u00b7\uace0\ub2e8\uc808)",
                      size = 3.1, color = "grey15",
                      family = base_family, lineheight = 0.9) +
    ggplot2::annotate("text", x = 0.55, y = 0.08,
                      label = "\uc7a5\uc2dd\ud615\n(\uc800\uc804\ubcf5\u00b7\uc800\ub2e8\uc808)",
                      size = 3.1, color = "grey15",
                      family = base_family, lineheight = 0.9) +
    ggplot2::annotate("text", x = 3.55, y = 0.08,
                      label = "\ub2e8\uc808\ud615\n(\uc800\uc804\ubcf5\u00b7\uace0\ub2e8\uc808)",
                      size = 3.1, color = "grey15",
                      family = base_family, lineheight = 0.9, fontface = "bold") +
    ggplot2::geom_point(fill = "grey15", color = "black", stroke = 1.0) +
    ggrepel::geom_text_repel(
      ggplot2::aes(label = film),
      family = base_family, size = 3.8,
      box.padding = 0.55, segment.color = "grey40"
    ) +
    ggplot2::scale_shape_manual(
      values = c("TRUE" = 23, "FALSE" = 21), guide = "none") +
    ggplot2::scale_size_manual(
      values = c("TRUE" = 5.5, "FALSE" = 3.5), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(0, 4.5), breaks = 0:4) +
    ggplot2::scale_y_continuous(limits = c(0, 4.8), breaks = 0:4) +
    ggplot2::labs(
      title    = "\ubd84\uc11d \ub300\uc0c1 7\ud3b8 S\u2013AI \ub9e4\ud2b8\ub9ad\uc2a4",
      subtitle = "S: \uc885\ud569 \uc804\ubcf5\uc131  |  AI: \ub2e8\uc808 \uc9c0\uc218  |  \u25c6 \u300a\ubbf8\ud0a4 17\u300b  \u25cf \ud55c\uad6d SF 6\ud3b8",
      x = "AI (\ub2e8\uc808 \uc9c0\uc218)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131 \uc9c0\uc218)"
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 3-8: S–AI 사분면 개념도 ───────────────────────────

#' 그림 3-8: S–AI 사분면 개념도
#'
#' @param base_family 폰트 패밀리
#' @export
plot_concept_quad <- function(base_family = "") {
  concept_quad <- data.frame(
    quad   = c("\uc815\ub82c\ud615\n(\ubaa9\ud45c \uad6c\uc870)",
               "\uacfc\ub3c4\uae30\ud615\n(\ubd80\ubd84 \uc804\ud658)",
               "\uc7a5\uc2dd\ud615\n(\uc800G\ud615)",
               "\ub2e8\uc808\ud615\n(\ubb38\uc81c \uc601\uc5ed)"),
    x      = c(0.75, 3.25, 0.75, 3.25),
    y      = c(3.75, 3.75, 0.75, 0.75),
    bfill  = c("grey93", "grey80", "grey80", "grey62"),
    detail = c(
      "G\u2191 N\u2191 C\u2191\n\uae30\uc220\u2013\uc11c\uc0ac\u2013\uc778\uc9c0 \uc815\ub82c\n\uc804\ubcf5\uc131 \ucd5c\ub300 \uc2e4\ud604",
      "G\u2191 N\u2191\u2193 C\u2191\u2193\n\uae30\uc220 \uc870\uac74 \uac15\ud558\uc9c0\ub9cc\n\ubd80\ubd84\uc801 \uc804\ud658\ub9cc \ub2ec\uc131",
      "G\u2193 N\u2193 C\u2193\n\uae30\uc220 \ubc30\uacbd \uc18c\ube44\n\uc7a5\ub974 \uc678\ud53c\ub9cc \uc720\uc9c0",
      "G\u2191 N\u2193 C\u2193\n\uae30\uc220 \uac15\ud558\uc9c0\ub9cc\n\uc11c\uc0ac\u00b7\uc778\uc9c0 \ub2e8\uc808\n(\ud55c\uad6d SF \ub2e4\uc218)"
    ),
    bold   = c(TRUE, FALSE, FALSE, TRUE),
    stringsAsFactors = FALSE
  )

  ggplot2::ggplot(concept_quad) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = x - 1.22, xmax = x + 1.22,
                   ymin = y - 1.22, ymax = y + 1.22,
                   fill = bfill),
      color = "black", linewidth = 0.8
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(
      ggplot2::aes(x = x, y = y + 0.72, label = quad,
                   fontface = ifelse(bold, "bold", "plain")),
      size = 4.2, family = base_family, color = "black", lineheight = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = x, y = y - 0.12, label = detail),
      size = 3.1, family = base_family, color = "grey15", lineheight = 0.85
    ) +
    ggplot2::geom_hline(yintercept = 2, linetype = "dashed",
                        color = "grey25", linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = 2, linetype = "dashed",
                        color = "grey25", linewidth = 0.8) +
    ggplot2::annotate(
      "segment",
      x = 0.1, xend = 3.9, y = -0.35, yend = -0.35,
      arrow = ggplot2::arrow(
        length = ggplot2::unit(0.25, "cm"), type = "closed"),
      color = "black", linewidth = 0.8
    ) +
    ggplot2::annotate("text", x = 2, y = -0.58,
                      label = "AI (\ub2e8\uc808 \uc9c0\uc218) \u2192",
                      size = 3.8, family = base_family, fontface = "bold") +
    ggplot2::annotate(
      "segment",
      x = -0.45, xend = -0.45, y = 0.1, yend = 3.9,
      arrow = ggplot2::arrow(
        length = ggplot2::unit(0.25, "cm"), type = "closed"),
      color = "black", linewidth = 0.8
    ) +
    ggplot2::annotate("text", x = -0.82, y = 2,
                      label = "S (\uc885\ud569 \uc804\ubcf5\uc131) \u2192",
                      size = 3.8, family = base_family,
                      fontface = "bold", angle = 90) +
    ggplot2::coord_cartesian(
      xlim = c(-1.2, 4.6), ylim = c(-0.85, 4.85), clip = "off") +
    ggplot2::labs(
      title    = "S\u2013AI \uc0ac\ubd84\uba74 \uac1c\ub150\ub3c4",
      subtitle = "\uae30\uc220(G)\u00b7\uc11c\uc0ac(N)\u00b7\uc778\uc9c0(C) \uc815\ub82c \uc5ec\ubd80\uc5d0 \ub530\ub978 4\uac00\uc9c0 \uc11c\uc0ac \uad6c\uc870 \uc720\ud615"
    ) +
    ggplot2::theme_void(base_family = base_family) +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(
        face = "bold", size = 14, margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(
        size = 11, color = "grey30", margin = ggplot2::margin(b = 10)),
      plot.margin   = ggplot2::margin(10, 10, 10, 35)
    )
}


# ── 그림 5-1: 시기별 S·AI 평균 추이 ────────────────────────

#' 그림 5-1: 시기별 S·AI 평균 추이
#'
#' @param df prepare_data() 출력
#' @param base_family 폰트 패밀리
#' @export
plot_trend <- function(df, base_family = "") {
  period_stats <- df |>
    dplyr::group_by(period) |>
    dplyr::summarise(S_mean = mean(S), AI_mean = mean(AI), .groups = "drop")

  period_stats |>
    tidyr::pivot_longer(c(S_mean, AI_mean),
                        names_to = "index", values_to = "value") |>
    dplyr::mutate(
      index = dplyr::case_when(
        index == "S_mean"  ~ "S (\uc885\ud569 \uc804\ubcf5\uc131)",
        index == "AI_mean" ~ "AI (\ub2e8\uc808 \uc9c0\uc218)"
      )
    ) |>
    ggplot2::ggplot(
      ggplot2::aes(x = period, y = value,
                   group = index, linetype = index, shape = index)
    ) +
    ggplot2::geom_line(linewidth = 1.0, color = "black") +
    ggplot2::geom_point(
      size = 4, color = "black", fill = "white", stroke = 1.2) +
    ggplot2::geom_text(
      ggplot2::aes(label = round(value, 2)),
      vjust = -1.0, size = 4, family = base_family, show.legend = FALSE
    ) +
    ggplot2::scale_linetype_manual(
      values = c("S (\uc885\ud569 \uc804\ubcf5\uc131)"  = "solid",
                 "AI (\ub2e8\uc808 \uc9c0\uc218)" = "dashed")
    ) +
    ggplot2::scale_shape_manual(
      values = c("S (\uc885\ud569 \uc804\ubcf5\uc131)"  = 16,
                 "AI (\ub2e8\uc808 \uc9c0\uc218)" = 21)
    ) +
    ggplot2::coord_cartesian(ylim = c(0, 2.5)) +
    ggplot2::labs(
      title    = "\uc2dc\uae30\ubcc4 S\u00b7AI \ud3c9\uade0 \ucd94\uc774",
      x = NULL, y = "\ud3c9\uade0\uac12",
      linetype = NULL, shape = NULL
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 5-2: S–AI 산점도 51편 ─────────────────────────────

#' 그림 5-2: 한국 SF 51편 S–AI 산점도
#'
#' @param df prepare_data() 출력
#' @param base_family 폰트 패밀리
#' @export
plot_scatter <- function(df, base_family = "") {
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = AI, y = S,
                 shape = period, fill = period, size = core)
  ) +
    ggplot2::geom_point(stroke = 0.8, color = "black", alpha = 0.9) +
    ggrepel::geom_text_repel(
      ggplot2::aes(label = label),
      size = 3.2, na.rm = TRUE, family = base_family,
      box.padding = 0.45, max.overlaps = 20,
      segment.color = "grey50", segment.linewidth = 0.4
    ) +
    ggplot2::geom_vline(xintercept = 2.0, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = 1.5, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::annotate("text", x = 0.4, y = 4.15, size = 3.0, color = "grey30",
                      label = "\uace0\uc804\ubcf5\u00b7\uc800\ub2e8\uc808\n(\uc815\ub82c\ud615)",
                      family = base_family) +
    ggplot2::annotate("text", x = 3.5, y = 4.15, size = 3.0, color = "grey30",
                      label = "\uace0\uc804\ubcf5\u00b7\uace0\ub2e8\uc808\n(\uacfc\ub3c4\uae30\ud615)",
                      family = base_family) +
    ggplot2::annotate("text", x = 0.4, y = 0.05, size = 3.0, color = "grey30",
                      label = "\uc800\uc804\ubcf5\u00b7\uc800\ub2e8\uc808\n(\uc7a5\uc2dd\ud615)",
                      family = base_family) +
    ggplot2::annotate("text", x = 3.5, y = 0.05, size = 3.0, color = "grey30",
                      label = "\uc800\uc804\ubcf5\u00b7\uace0\ub2e8\uc808\n(\ub2e8\uc808\ud615)",
                      family = base_family) +
    ggplot2::scale_shape_manual(name = "\uc2dc\uae30", values = PERIOD_SHAPE) +
    ggplot2::scale_fill_manual( name = "\uc2dc\uae30", values = PERIOD_GREY) +
    ggplot2::scale_size_manual(
      values = c("TRUE" = 4.5, "FALSE" = 2.5), guide = "none") +
    ggplot2::labs(
      title = "\ud55c\uad6d SF 51\ud3b8 S\u2013AI \uc0b0\uc810\ub3c4",
      x = "AI (\ub2e8\uc808 \uc9c0\uc218)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131)"
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 5-3: k-means 군집 분석 ─────────────────────────────

#' 그림 5-3: k-means 군집 분석 결과 (k=3)
#'
#' @param df prepare_data() 출력 (km_cluster 열 포함, \code{run_kmeans()} 이후)
#' @param base_family 폰트 패밀리
#' @export
plot_kmeans <- function(df, base_family = "") {
  km_centers <- df |>
    dplyr::group_by(km_cluster) |>
    dplyr::summarise(S_c = mean(S), AI_c = mean(AI), .groups = "drop")

  cluster_labels <- c(
    "1" = "\uad70\uc9d1 1\n\uc800G\u00b7\uc800N\u00b7\uc800C\n(\uc800\uae30\uc220 \uc7a5\uc2dd\ud615)",
    "2" = "\uad70\uc9d1 2\n\uc911G\u00b7\uc911N\u00b7\uc911C\n(\uc911\uac04\ud615)",
    "3" = "\uad70\uc9d1 3\n\uace0G\u00b7\uace0N\u00b7\uace0C\n(\uace0\uc804\ubcf5\ud615)"
  )

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = AI, y = S, shape = km_cluster, fill = km_cluster)
  ) +
    ggplot2::stat_ellipse(
      ggplot2::aes(group = km_cluster, linetype = km_cluster),
      type = "norm", level = 0.75,
      color = "black", linewidth = 0.5,
      geom = "polygon", alpha = 0.08, fill = "grey50"
    ) +
    ggplot2::geom_point(size = 2.8, color = "black", stroke = 0.7) +
    ggplot2::geom_point(
      data = km_centers,
      ggplot2::aes(x = AI_c, y = S_c),
      shape = 13, size = 6, color = "black", stroke = 1.2,
      inherit.aes = FALSE
    ) +
    ggrepel::geom_text_repel(
      ggplot2::aes(label = ifelse(df$core, df$film, NA_character_)),
      na.rm = TRUE, size = 3.2, family = base_family,
      box.padding = 0.45, segment.color = "grey50",
      segment.linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = km_centers,
      ggplot2::aes(x = AI_c, y = S_c,
                   label = cluster_labels[as.character(km_cluster)]),
      vjust = -1.1, size = 3.0, family = base_family,
      lineheight = 0.85, color = "black",
      inherit.aes = FALSE
    ) +
    ggplot2::scale_shape_manual(
      name = "\uad70\uc9d1",
      values = c("1" = 21, "2" = 24, "3" = 22)
    ) +
    ggplot2::scale_fill_manual(
      name = "\uad70\uc9d1",
      values = c("1" = "grey80", "2" = "grey45", "3" = "grey10")
    ) +
    ggplot2::scale_linetype_manual(
      name = "\uad70\uc9d1",
      values = c("1" = "dotted", "2" = "dashed", "3" = "solid")
    ) +
    ggplot2::geom_vline(xintercept = 2.0, linetype = "longdash",
                        color = "grey40", linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = 1.5, linetype = "longdash",
                        color = "grey40", linewidth = 0.4) +
    ggplot2::labs(
      title    = "k-means \uad70\uc9d1 \ubd84\uc11d \uacb0\uacfc (k=3, G\u00b7N\u00b7C \uae30\uc900)",
      subtitle = "\u00d7 \ud45c\uc2dc: \uad70\uc9d1 \uc911\uc2ec(centroid)  |  \ub808\uc774\ube14: \ud575\uc2ec \ubd84\uc11d 7\ud3b8",
      x = "AI (\ub2e8\uc808 \uc9c0\uc218)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131 \uc9c0\uc218)"
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(legend.position = "bottom")
}


# ── 그림 5-4: Ward 덴드로그램 ───────────────────────────────

#' 그림 5-4: Ward 덴드로그램 (핵심 7편)
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @param outfile 저장 파일 경로
#' @param base_family 폰트 패밀리
#' @export
plot_dendrogram <- function(df,
                            outfile     = "output/figures/fig5_4_dendrogram.png",
                            base_family = "") {
  core7 <- df[df$core, c("film", "G", "N", "C")]
  hc_data <- scale(core7[, c("G", "N", "C")])
  rownames(hc_data) <- core7$film

  hc_fit <- stats::hclust(stats::dist(hc_data), method = "ward.D2")
  dend    <- stats::as.dendrogram(hc_fit)
  dend_bw <- dendextend::color_branches(
    dend, k = 3, col = c("grey10", "grey50", "grey80"))

  grDevices::png(outfile, width = 900, height = 650, res = 150)
  graphics::par(family = base_family, mar = c(4, 4, 3, 1))
  graphics::plot(
    dend_bw,
    main = "\uacc4\uce35\uc801 \uad70\uc9d1\ud654 \u2014 Ward \ubc29\ubc95 (\ud575\uc2ec 7\ud3b8)",
    ylab = "\uac70\ub9ac (\ud45c\uc900\ud654 \uc720\ud074\ub9ac\ub4dc)",
    cex = 0.95, lwd = 1.5
  )
  graphics::abline(h = 1.5, lty = 2, col = "grey40", lwd = 1.2)
  grDevices::dev.off()
  invisible(outfile)
}


# ── 그림 5-5 / 6-3: ψ 질서 매개변수 ────────────────────────

#' 그림 5-5 / 6-3: ψ 질서 매개변수 (핵심 7편)
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @param base_family 폰트 패밀리
#' @export
plot_psi <- function(df, base_family = "") {
  psi_dat <- df[df$core, ] |>
    dplyr::mutate(
      film      = forcats::fct_reorder(film, dplyr::desc(psi)),
      fill_grp  = dplyr::if_else(psi < 0, "\uc804\ubcf5 \uc6b0\uc138", "\ub2e8\uc808 \uc6b0\uc138"),
      lbl_hjust = dplyr::if_else(psi >= 0, -0.18, 1.18)
    )

  x_lo <- min(psi_dat$psi) - 0.22
  x_hi <- max(psi_dat$psi) + 0.22

  ggplot2::ggplot(
    psi_dat,
    ggplot2::aes(x = film, y = psi, fill = fill_grp)
  ) +
    ggplot2::annotate("rect",
                      xmin = -Inf, xmax = Inf, ymin = x_lo, ymax = 0,
                      fill = "grey92", alpha = 0.6) +
    ggplot2::annotate("rect",
                      xmin = -Inf, xmax = Inf, ymin = 0, ymax = x_hi,
                      fill = "grey78", alpha = 0.4) +
    ggplot2::geom_col(width = 0.65, color = "black", linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 1.0, color = "black") +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.3f", psi), hjust = lbl_hjust),
      size = 3.8, family = base_family
    ) +
    ggplot2::annotate("text", x = 0.55, y = x_lo + 0.04,
                      label = "\u25c4 \uc804\ubcf5 \uc6b0\uc138 (\u03c8 < 0)",
                      hjust = 0, size = 3.2, color = "grey20",
                      family = base_family) +
    ggplot2::annotate("text", x = 0.55, y = x_hi - 0.04,
                      label = "\ub2e8\uc808 \uc6b0\uc138 (\u03c8 > 0) \u25ba",
                      hjust = 1, size = 3.2, color = "grey40",
                      family = base_family) +
    ggplot2::scale_fill_manual(
      values = c("\uc804\ubcf5 \uc6b0\uc138" = "grey15",
                 "\ub2e8\uc808 \uc6b0\uc138" = "grey75"),
      guide  = "none"
    ) +
    ggplot2::scale_y_continuous(
      limits = c(x_lo, x_hi), breaks = c(-0.8, -0.4, 0, 0.4, 0.8)) +
    ggplot2::coord_flip(clip = "off") +
    ggplot2::labs(
      title    = "\u03c8 \uc9c8\uc11c \ub9e4\uac1c\ubcc0\uc218 \u2014 \ud575\uc2ec 7\ud3b8",
      subtitle = "\u03c8 = (AI \u2212 S) / \u221a(AI\u00b2 + S\u00b2)   |   \u03c8 < 0: \uc804\ubcf5 \uc6b0\uc138  |  \u03c8 > 0: \ub2e8\uc808 \uc6b0\uc138",
      x = NULL, y = "\u03c8"
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      legend.position    = "none",
      axis.text.y        = ggplot2::element_text(size = 11),
      panel.grid.major.y = ggplot2::element_blank()
    )
}


# ── 그림 5-6: 시기별 S 분포 히스토그램 ──────────────────────

#' 그림 5-6: 시기별 S 분포 히스토그램
#'
#' @param df prepare_data() 출력
#' @param base_family 폰트 패밀리
#' @export
plot_hist <- function(df, base_family = "") {
  ggplot2::ggplot(df, ggplot2::aes(x = S, fill = period)) +
    ggplot2::geom_histogram(binwidth = 0.4, color = "black", linewidth = 0.35) +
    ggplot2::facet_wrap(~period, ncol = 1) +
    ggplot2::scale_fill_manual(values = PERIOD_GREY) +
    ggplot2::labs(
      title = "\uc2dc\uae30\ubcc4 S \ubd84\ud3ec",
      x = "S (\uc885\ud569 \uc804\ubcf5\uc131)", y = "\ud3b8\uc218"
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(legend.position = "none")
}


# ── 그림 5-7: 핵심 7편 NEAF 위치 비교 ──────────────────────

#' 그림 5-7: 핵심 7편의 NEAF 위치 비교
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @param base_family 폰트 패밀리
#' @export
plot_core7 <- function(df, base_family = "") {
  dat <- df[df$core, ] |>
    dplyr::mutate(is_miki = film == "\ubbf8\ud0a4 17")

  ggplot2::ggplot(
    dat,
    ggplot2::aes(x = AI, y = S,
                 shape = is_miki, size = is_miki, label = film)
  ) +
    ggplot2::geom_point(fill = "grey30", color = "black", stroke = 1.0) +
    ggrepel::geom_text_repel(
      family = base_family, size = 4.0,
      box.padding = 0.5, segment.color = "grey50"
    ) +
    ggplot2::geom_vline(xintercept = 2.0, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = 1.5, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::scale_shape_manual(
      values = c("TRUE" = 23, "FALSE" = 21), guide = "none") +
    ggplot2::scale_size_manual(
      values = c("TRUE" = 5.5, "FALSE" = 3.5), guide = "none") +
    ggplot2::labs(
      title    = "\ud575\uc2ec 7\ud3b8\uc758 NEAF \uc704\uce58 \ube44\uad50",
      subtitle = "\u25c6 \u300a\ubbf8\ud0a4 17\u300b   \u25cf \ub098\uba38\uc9c0 6\ud3b8",
      x = "AI (\ub2e8\uc808 \uc9c0\uc218)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131)"
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 5-8 / 6-4: S–Year 계보도 ──────────────────────────

#' 그림 5-8 / 6-4: 한국 SF 계보적 분포
#'
#' @param df prepare_data() 출력
#' @param highlight 레이블 강조 작품 이름 벡터
#' @param base_family 폰트 패밀리
#' @export
plot_genealogy <- function(
    df,
    highlight   = c("\uc9c0\uad6c\ub97c \uc9c0\ucf1c\ub77c",
                    "\uad34\ubb3c",
                    "\uc124\uad6d\uc5f4\ucc28",
                    "\ubbf8\ud0a4 17"),
    base_family = ""
) {
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = year, y = S, shape = period, fill = period)
  ) +
    ggplot2::geom_point(size = 3, color = "black", stroke = 0.7, alpha = 0.9) +
    ggplot2::geom_smooth(
      method = "loess", se = FALSE,
      color = "black", linewidth = 1.0, linetype = "solid"
    ) +
    ggrepel::geom_text_repel(
      data         = df[df$film %in% highlight, ],
      ggplot2::aes(label = film),
      family       = base_family, size = 3.8,
      box.padding  = 0.5, max.overlaps = 20,
      segment.color = "grey40"
    ) +
    ggplot2::scale_shape_manual(name = "\uc2dc\uae30", values = PERIOD_SHAPE) +
    ggplot2::scale_fill_manual( name = "\uc2dc\uae30", values = PERIOD_GREY) +
    ggplot2::labs(
      title    = "\ud55c\uad6d SF\uc758 \uacc4\ubcf4\uc801 \ubd84\ud3ec",
      subtitle = "S\uac12\uc758 \uc2dc\uae30\ubcc4 \ubcc0\ud654: \uc81c1\uae30 \uc800\uc804\ubcf5 \u2192 \uc81c2\uae30 \uc0c1\uc2b9 \u2192 \uc81c3\uae30 \uc7ac\uc218\ub834 \u2192 \u300a\ubbf8\ud0a4 17\u300b \ub3cc\ucd9c",
      x = "\uac1c\ubd09 \uc5f0\ub3c4", y = "S (\uc885\ud569 \uc804\ubcf5\uc131)"
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 6-1: 핵심 6편의 제3기 내 위치 ─────────────────────

#' 그림 6-1: 핵심 6편의 제3기 내 위치
#'
#' @param df prepare_data() 출력
#' @param base_family 폰트 패밀리
#' @export
plot_period3_position <- function(df, base_family = "") {
  core6 <- c("\ub354 \ubb38", "\uc6d0\ub354\ub79c\ub4dc",
             "\ub300\ud64d\uc218", "\uc2b9\ub9ac\ud638",
             "\uc815\uc774", "\uc11c\ubcf5")

  period3_plot <- df[df$period == "\uc81c3\uae30\n(2020\u20132025)", ] |>
    dplyr::mutate(
      group = dplyr::case_when(
        film == "\ubbf8\ud0a4 17" ~ "\u300a\ubbf8\ud0a4 17\u300b",
        film %in% core6           ~ "\ud575\uc2ec 6\ud3b8",
        TRUE                      ~ "\uc81c3\uae30 \uae30\ud0c0"
      ),
      group      = factor(group, levels = c(
        "\ud575\uc2ec 6\ud3b8", "\u300a\ubbf8\ud0a4 17\u300b", "\uc81c3\uae30 \uae30\ud0c0")),
      label_show = ifelse(film %in% c(core6, "\ubbf8\ud0a4 17"), film, NA_character_)
    )

  ggplot2::ggplot(
    period3_plot,
    ggplot2::aes(x = AI, y = S, shape = group, fill = group, size = group)
  ) +
    ggplot2::geom_point(color = "black", stroke = 0.8) +
    ggrepel::geom_text_repel(
      ggplot2::aes(label = label_show),
      na.rm = TRUE, family = base_family,
      size = 3.5, box.padding = 0.5, segment.color = "grey50"
    ) +
    ggplot2::geom_vline(xintercept = 2.0, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = 1.5, linetype = "longdash",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::scale_shape_manual(
      name   = NULL,
      values = c("\ud575\uc2ec 6\ud3b8" = 21,
                 "\u300a\ubbf8\ud0a4 17\u300b" = 23,
                 "\uc81c3\uae30 \uae30\ud0c0" = 1)
    ) +
    ggplot2::scale_fill_manual(
      name   = NULL,
      values = c("\ud575\uc2ec 6\ud3b8" = "grey50",
                 "\u300a\ubbf8\ud0a4 17\u300b" = "grey10",
                 "\uc81c3\uae30 \uae30\ud0c0" = "white")
    ) +
    ggplot2::scale_size_manual(
      name   = NULL,
      values = c("\ud575\uc2ec 6\ud3b8" = 4.0,
                 "\u300a\ubbf8\ud0a4 17\u300b" = 5.5,
                 "\uc81c3\uae30 \uae30\ud0c0" = 2.5)
    ) +
    ggplot2::labs(
      title    = "\ud575\uc2ec 6\ud3b8\uc758 \uc81c3\uae30 \ub0b4 \uc704\uce58",
      subtitle = "\uc81c3\uae30(2020\u20132025) \ubd84\ud3ec \uc704 \ud575\uc2ec 6\ud3b8 \ubc0f \u300a\ubbf8\ud0a4 17\u300b \ud45c\uc2dc",
      x = "AI (\ub2e8\uc808 \uc9c0\uc218)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131)"
    ) +
    theme_bw_print(base_family = base_family)
}


# ── 그림 6-2: 전체 51편 S값 분포 ───────────────────────────

#' 그림 6-2: 전체 51편 S값 분포
#'
#' @param df prepare_data() 출력
#' @param base_family 폰트 패밀리
#' @export
plot_s_distribution <- function(df, base_family = "") {
  df_sorted <- df |>
    dplyr::arrange(S, year) |>
    dplyr::mutate(
      rank_no = dplyr::row_number(),
      grp = dplyr::case_when(
        film == "\ubbf8\ud0a4 17" ~ "\u300a\ubbf8\ud0a4 17\u300b",
        S >= 3.5                  ~ "S \u2265 3.5 (\uace0\uc804\ubcf5)",
        TRUE                      ~ "\uc77c\ubc18"
      ),
      grp = factor(grp, levels = c(
        "\uc77c\ubc18", "S \u2265 3.5 (\uace0\uc804\ubcf5)", "\u300a\ubbf8\ud0a4 17\u300b"))
    )

  ggplot2::ggplot(
    df_sorted,
    ggplot2::aes(x = rank_no, y = S, shape = grp, fill = grp, size = grp)
  ) +
    ggplot2::geom_hline(yintercept = 3.5, linetype = "dashed",
                        color = "grey40", linewidth = 0.5) +
    ggplot2::geom_point(color = "black", stroke = 0.8) +
    ggrepel::geom_text_repel(
      data = df_sorted[df_sorted$grp != "\uc77c\ubc18", ],
      ggplot2::aes(label = film),
      na.rm = TRUE, family = base_family,
      size = 3.5, box.padding = 0.5, segment.color = "grey50"
    ) +
    ggplot2::annotate("text", x = 51, y = 3.55,
                      label = "S = 3.5", size = 3.2,
                      hjust = 1, color = "grey30", family = base_family) +
    ggplot2::scale_shape_manual(
      name   = NULL,
      values = c("\uc77c\ubc18" = 1,
                 "S \u2265 3.5 (\uace0\uc804\ubcf5)" = 17,
                 "\u300a\ubbf8\ud0a4 17\u300b" = 23)
    ) +
    ggplot2::scale_fill_manual(
      name   = NULL,
      values = c("\uc77c\ubc18" = "white",
                 "S \u2265 3.5 (\uace0\uc804\ubcf5)" = "grey50",
                 "\u300a\ubbf8\ud0a4 17\u300b" = "grey10")
    ) +
    ggplot2::scale_size_manual(
      name   = NULL,
      values = c("\uc77c\ubc18" = 2.0,
                 "S \u2265 3.5 (\uace0\uc804\ubcf5)" = 3.5,
                 "\u300a\ubbf8\ud0a4 17\u300b" = 5.0)
    ) +
    ggplot2::labs(
      title    = "\uc804\uccb4 51\ud3b8 S\uac12 \ubd84\ud3ec \u2014 \u300a\ubbf8\ud0a4 17\u300b\uc758 \uc218\uce58\uc801 \uc704\uce58",
      subtitle = "S\uac12 \uc624\ub984\ucc28\uc21c \uc815\ub82c. \u25b2 S \u2265 3.5 \uc791\ud488,  \u25c6 \u300a\ubbf8\ud0a4 17\u300b(S = 4.00)",
      x = "\uc21c\uc704 (S \uc624\ub984\ucc28\uc21c)", y = "S (\uc885\ud569 \uc804\ubcf5\uc131)"
    ) +
    theme_bw_print(base_family = base_family)
}
