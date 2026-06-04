# ============================================================
# R/rubric_plots.R
# 그림 3-1: 루브릭 구조 개요
# 그림 3-2: G축 루브릭
# 그림 3-3: N축 루브릭
# 그림 3-4: C축 루브릭
# ============================================================

# ── 내부 헬퍼 ───────────────────────────────────────────────

#' 루브릭 타일 차트 공통 생성 함수 (내부용)
#' @noRd
.make_rubric_tile <- function(dat, title_str, subtitle_str,
                              base_family = "",
                              x_breaks = 0:5,
                              x_labels = NULL) {
  p <- ggplot2::ggplot(dat, ggplot2::aes(x = score, y = 0.5)) +
    ggplot2::geom_tile(
      ggplot2::aes(fill = tile_fill),
      color = "grey40", linewidth = 0.5,
      width = 0.95, height = 0.92
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.80, label = stage_label, color = txt_col),
      size = 3.8, fontface = "bold", family = base_family
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.55, label = desc, color = txt_col),
      size = 3.0, family = base_family, lineheight = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.24, label = sub, color = txt_col),
      size = 2.7, family = base_family, lineheight = 0.85
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(
      title    = title_str,
      subtitle = subtitle_str,
      x = "점수", y = NULL
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      axis.text.y     = ggplot2::element_blank(),
      axis.ticks.y    = ggplot2::element_blank(),
      panel.grid      = ggplot2::element_blank(),
      legend.position = "none"
    )

  if (is.null(x_labels)) {
    p <- p + ggplot2::scale_x_continuous(breaks = x_breaks)
  } else {
    p <- p + ggplot2::scale_x_continuous(breaks = x_breaks, labels = x_labels)
  }
  p
}


# ── 그림 3-1: 루브릭 구조 개요 ─────────────────────────────

#' 그림 3-1: G·N·C 루브릭 구조 개요 타일 차트
#'
#' @param base_family 폰트 패밀리
#' @export
plot_rubric_overview <- function(base_family = "") {
  rubric <- data.frame(
    axis = rep(c(
      "G (\uc7a5\ub974\uc801 \ud544\uc5f0\uc131)",
      "N (\uc11c\uc0ac\uc801 \ubc29\ud5a5\uc131)",
      "C (\uc778\uc9c0\uc801 \uc804\ubcf5\uc131)"
    ), each = 6),
    score = rep(0:5, 3),
    label = c(
      # G
      "\uae30\uc220\uc774 \uc11c\uc0ac \uc678\ubd80\uc5d0 \uc874\uc7ac",
      "\uae30\uc220\uc774 \ubc30\uacbd(\uc7a5\uc2dd)\uc73c\ub85c\ub9cc \uc874\uc7ac",
      "\uae30\uc220\uc774 \uc778\ubb3c \ub3c4\uad6c\ub85c \uc791\uc6a9",
      "\uae30\uc220\uc801 \uc704\uae30\ub85c \uc778\ud55c \uc131\uc7a5",
      "\uc874\uc7ac\uc758 \uc774\uc9c8\ud654\ub85c \uc778\ud55c \ud30c\uc5f4",
      "\uae30\uc220 \ubd80\uc7ac \uc2dc \uc11c\uc0ac \ub3d9\uc2dc \uc18c\uba78",
      # N
      "\uad6c\uc870\uc801 \ubb38\uc81c \ud68c\ud53c\uc2f7\ubbf8\ud654",
      "\uac10\uc815\uc73c\ub85c \uad6c\uc870 \ubb38\uc81c \ubd09\ud569",
      "\ubb38\uc81c \uc704\uce58 \uc774\ub3d9(\uce58\ud658)",
      "\uad6c\uc870\uc801 \uacb0\uc190 \uc778\uc2dd\uc218\uc815",
      "\uc2dc\uc2a4\ud15c \uad6c\uc870 \uac1d\uad00\ud654\ud3ed\ub85c",
      "\uaddc\uce59 \ubd95\uad34 \ubc0f \uc8fc\uccb4\uc131 \uc804\ud658",
      # C (0\uc810\uc740 \ud574\ub2f9 \uc5c6\uc74c \ud45c\uc2dc)
      "\ud574\ub2f9 \uc5c6\uc74c\n(C\ucd95 \ucd5c\uc19f\uac12: 1\uc810)",
      "\ucd08\uae30 \uc124\uba85 \ubaa8\ub378 \uadf8\ub300\ub85c \uc720\uc9c0",
      "\uc815\ubcf4 \ucd94\uac00, \uae30\ubcf8 \ud574\uc11d \uc720\uc9c0",
      "\ucd08\uae30 \uc608\uc0c1 \uc77c\ubd80 \uc218\uc815",
      "\ucd08\uae30 \uc124\uba85 \ubaa8\ub378 \uc804\uba74 \ud3d0\uae30",
      "\uc124\uba85 \ubaa8\ub378 \ubc18\ubcf5 \uc7ac\ud3b8\uc131"
    ),
    stringsAsFactors = FALSE
  )

  rubric$axis    <- factor(rubric$axis, levels = unique(rubric$axis))
  rubric$score_f <- factor(rubric$score, levels = 0:5)
  rubric$tile_fill <- dplyr::case_when(
    rubric$score <= 1 ~ "grey92",
    rubric$score <= 3 ~ "grey65",
    TRUE              ~ "grey30"
  )
  # C=0 행은 회색 텍스트
  rubric$txt_col <- dplyr::if_else(
    rubric$axis == "C (\uc778\uc9c0\uc801 \uc804\ubcf5\uc131)" & rubric$score == 0,
    "grey60",
    dplyr::if_else(rubric$score >= 4, "white", "black")
  )

  ggplot2::ggplot(rubric, ggplot2::aes(x = axis, y = score_f)) +
    ggplot2::geom_tile(
      ggplot2::aes(fill = tile_fill),
      color = "grey50", linewidth = 0.5,
      width = 0.82, height = 0.88
    ) +
    ggplot2::geom_text(
      ggplot2::aes(label = label, color = txt_col),
      size = 3.0, family = base_family, lineheight = 0.95
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::scale_y_discrete(
      labels = c("0" = "0 (\uc5c6\uc74c/\ucd5c\uc800)", "1" = "1", "2" = "2",
                 "3" = "3", "4" = "4", "5" = "5 (\ucd5c\uace0)")
    ) +
    ggplot2::labs(
      title    = "G\u00b7N\u00b7C \ub8e8\ube0c\ub9ad \uad6c\uc870 \uac1c\uc694",
      subtitle = "\uac01 \ucd95\uc758 \uc810\uc218\ubcc4 \ud310\uc815 \uadfc\uac70 \uc694\uc57d (\uc74c\uc601 \uc9c4\ud560\uc218\ub85d \uc804\ubcf5\uc131 \ub192\uc74c)\n\u203b C\ucd95\uc740 1\ub2f55\uc810 \uccb4\uacc4 (0\uc810 \uc5c6\uc74c)",
      x = NULL, y = "\uc810\uc218"
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      panel.grid  = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(face = "bold", size = 11)
    )
}


# ── 그림 3-2: G축 루브릭 ────────────────────────────────────

#' 그림 3-2: G축 루브릭 타일 차트
#' @param base_family 폰트 패밀리
#' @export
plot_g_rubric <- function(base_family = "") {
  dat <- data.frame(
    score       = 0:5,
    stage_label = c("0\uc810  [\uc678\ubd80]","1\uc810  [\uc7a5\uc2dd]",
                    "2\uc810  [\uc7a5\uc2dd]","3\uc810  [\ubcf4\uac15]",
                    "4\uc810  [\uad6c\uc870]","5\uc810  [\uad6c\uc870]"),
    desc        = c("\uae30\uc220\uc774 \uc7a5\ub974 \uc11c\uc0ac \uc678\ubd80",
                    "\uae30\uc220\uc774 \ubc30\uacbd\uc73c\ub85c\ub9cc \uc874\uc7ac",
                    "\uae30\uc220\uc774 \uc778\ubb3c \ub3c4\uad6c\ub85c \uc791\uc6a9",
                    "\uae30\uc220\uc801 \uc704\uae30\ub85c \uc778\ud55c \uc131\uc7a5",
                    "\uc874\uc7ac\uc758 \uc774\uc9c8\ud654\ub85c \uc778\ud55c \ud30c\uc5f4",
                    "\uae30\uc220 \ubd80\uc7ac \uc2dc \uc11c\uc0ac \uc18c\uba78"),
    sub         = c("X: \u2013\nY\u2081: \u2013",
                    "X: 0 (\uc720\uc9c0)\nY\u2081: 0 (\uc720\uc9c0)",
                    "X: 1 (\uc57d\ud654)\nY\u2081: 0 (\uc720\uc9c0)",
                    "X: 1 (\uc57d\ud654)\nY\u2081: 1 (\ubd95\uad34)",
                    "X: 2 (\ubcc0\uc774)\nY\u2081: 1 (\ubd95\uad34)",
                    "X: 3 (\uc774\ud0c8)\nY\u2081: 1 (\ubd95\uad34)"),
    tile_fill   = c("grey88","grey88","grey88","grey60","grey22","grey22"),
    txt_col     = c("black","black","black","black","white","white"),
    stringsAsFactors = FALSE
  )
  .make_rubric_tile(
    dat,
    title_str    = "G\ucd95 \ub8e8\ube0c\ub9ad \u2014 \uc7a5\ub974\uc801 \ud544\uc5f0\uc131 (\uae30\uc220 \uc18c\uac70 \uac80\uc99d\ubc95)",
    subtitle_str = "\uc74c\uc601 \uc9c4\ud560\uc218\ub85d \uae30\uc220\uc774 \uc11c\uc0ac\uc758 \uc874\uc7ac \uc870\uac74\uc5d0 \uae4a\uc774 \uac1c\uc785\ud568",
    base_family  = base_family
  )
}


# ── 그림 3-3: N축 루브릭 ────────────────────────────────────

#' 그림 3-3: N축 루브릭 타일 차트
#' @param base_family 폰트 패밀리
#' @export
plot_n_rubric <- function(base_family = "") {
  dat <- data.frame(
    score       = 0:5,
    stage_label = c("0\uc810  [\ubbf8\ud654]","1\uc810  [\ubd09\ud569]",
                    "2\uc810  [\uce58\ud658]","3\uc810  [\uade0\uc5f4]",
                    "4\uc810  [\ud3ed\ub85c]","5\uc810  [\ud574\uccb4]"),
    desc        = c("\uad6c\uc870\uc801 \ubb38\uc81c \ud68c\ud53c",
                    "\uac10\uc815\uc73c\ub85c \uad6c\uc870 \ubb38\uc81c \ubd09\ud569",
                    "\uad6c\uc870 \ub0b4 \ubb38\uc81c \uc704\uce58 \uc774\ub3d9",
                    "\uad6c\uc870 \uc720\uc9c0\u00b7\ubd80\ubd84 \uc218\uc815",
                    "\uc2dc\uc2a4\ud15c \uad6c\uc870 \uac00\uc2dc\ud654",
                    "\uaddc\uce59 \ubd95\uad34 \ubc0f \uc8fc\uccb4\uc131 \uc804\ud658"),
    sub         = c("\ubcc0\ud615 \ubc29\ud5a5: \ud68c\ud53c\n\uad6c\uc870 \ubb38\uc81c \uc740\ud398",
                    "\ubcc0\ud615 \ubc29\ud5a5: \uac10\uc815\ud654\n\uac10\uc815\uc801 \uc885\uacb0",
                    "\ubcc0\ud615 \ubc29\ud5a5: \uc774\ub3d9\n\ub300\ub9ac \ud574\uacb0 \uc2dc\ub3c4",
                    "\ubcc0\ud615 \ubc29\ud5a5: \uc218\uc815\n\uacb0\uc190 \uc778\uc2dd",
                    "\ubcc0\ud615 \ubc29\ud5a5: \uac00\uc2dc\ud654\n\uad6c\uc870\uc801 \uacb0\uc190 \ud3ed\ub85c",
                    "\ubcc0\ud615 \ubc29\ud5a5: \uc804\ubcf5\n\uc2dc\uc2a4\ud15c \uc885\ub8cc"),
    tile_fill   = c("grey90","grey90","grey62","grey62","grey22","grey22"),
    txt_col     = c("black","black","black","black","white","white"),
    stringsAsFactors = FALSE
  )
  .make_rubric_tile(
    dat,
    title_str    = "N\ucd95 \ub8e8\ube0c\ub9ad \u2014 \uc11c\uc0ac\uc801 \ubc29\ud5a5\uc131 (\uc790\uae30\uc774\ud574 \ubcc0\ud615\uc758 \ubc29\ud5a5)",
    subtitle_str = "t\u2080(\ucd08\uae30 \uc790\uae30\uc774\ud574) \u2192 t\u2081(\ucd5c\uc885 \uc790\uae30\uc774\ud574)\uc758 \ubcc0\ud615 \ubc29\ud5a5\uc744 6\ub2e8\uacc4\ub85c \ubd84\ub958",
    base_family  = base_family
  )
}


# ── 그림 3-4: C축 루브릭 ────────────────────────────────────

#' 그림 3-4: C축 루브릭 타일 차트 (1~5점 체계)
#' @param base_family 폰트 패밀리
#' @export
plot_c_rubric <- function(base_family = "") {
  dat <- data.frame(
    score       = 1:5,
    stage_label = c("1\uc810  [\ud655\uc778]","2\uc810  [\ub3d9\uc870]",
                    "3\uc810  [\ucd94\ub860]","4\uc810  [\uc804\ubcf5]",
                    "5\uc810  [\uc7ac\uad6c\uc131]"),
    desc        = c("\ucd08\uae30 \uc124\uba85 \ubaa8\ub378 \uc720\uc9c0",
                    "\uc815\ubcf4 \ucd94\uac00, \ud574\uc11d \uc720\uc9c0",
                    "\ucd08\uae30 \uc608\uc0c1 \uc77c\ubd80 \uc218\uc815",
                    "\ucd08\uae30 \uc124\uba85 \ubaa8\ub378 \uc804\uba74 \ud3d0\uae30",
                    "\uc124\uba85 \ubaa8\ub378 \ubc18\ubcf5 \uc7ac\ud3b8\uc131"),
    sub         = c("M\u2080 = M\u2082\n\ucd08\uae30 \uc608\uc0c1 \uadf8\ub300\ub85c",
                    "M\u2080 + \uc815\ubcf4\n\uae30\ubcf8 \ud574\uc11d \ub3d9\uc77c",
                    "M\u2080 \uc77c\ubd80 \uc218\uc815\n\uac00\uc124 \ubd80\ubd84 \uad50\uccb4",
                    "M\u2080 \ud3d0\uae30\n\uc644\uc804\ud788 \ub2e4\ub978 \uc774\uc57c\uae30",
                    "M\u2080\u2192M\u2081\u2192M\u2082\n\ub2e4\uce35\uc801 \uc7ac\uad6c\uc131"),
    tile_fill   = c("grey90","grey90","grey62","grey22","grey22"),
    txt_col     = c("black","black","black","white","white"),
    stringsAsFactors = FALSE
  )

  ggplot2::ggplot(dat, ggplot2::aes(x = score, y = 0.5)) +
    ggplot2::geom_tile(
      ggplot2::aes(fill = tile_fill),
      color = "grey40", linewidth = 0.5,
      width = 0.95, height = 0.92
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.80, label = stage_label, color = txt_col),
      size = 3.8, fontface = "bold", family = base_family
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.55, label = desc, color = txt_col),
      size = 3.0, family = base_family, lineheight = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(y = 0.24, label = sub, color = txt_col),
      size = 2.7, family = base_family, lineheight = 0.85
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(
      breaks = 1:5,
      labels = c("1\n(\ucd5c\uc800)", "2", "3", "4", "5\n(\ucd5c\uace0)")
    ) +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(
      title    = "C\ucd95 \ub8e8\ube0c\ub9ad \u2014 \uc778\uc9c0\uc801 \uc804\ubcf5\uc131 (M\u2080\u2192M\u2082 \uc124\uba85 \ubaa8\ub378 \ubcc0\ud654)",
      subtitle = "\uad00\uac1d\uc758 \ucd08\uae30 \uc124\uba85 \ubaa8\ub378(M\u2080)\uc774 \ucd5c\uc885(M\u2082)\uae4c\uc9c0 \uc5bc\ub9c8\ub098 \ubcc0\ud615\ub418\ub294\uac00\n\u203b C\ucd95\uc740 1\ub2f55\uc810 \uccb4\uacc4 (0\uc810 \uc5c6\uc74c)",
      x = "\uc810\uc218", y = NULL
    ) +
    theme_bw_print(base_family = base_family) +
    ggplot2::theme(
      axis.text.y     = ggplot2::element_blank(),
      axis.ticks.y    = ggplot2::element_blank(),
      panel.grid      = ggplot2::element_blank(),
      legend.position = "none"
    )
}
