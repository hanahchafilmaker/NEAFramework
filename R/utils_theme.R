# ============================================================
# R/theme.R
# 흑백 인쇄 최적화 테마 및 공통 스케일 상수
# ============================================================

#' NanumMyeongjo 폰트 등록 및 BASE_FONT 설정
#'
#' @return 등록된 폰트 패밀리 이름 (없으면 "")
#' @export
setup_font <- function() {
  candidates <- list(
    regular = c(
      "C:/Windows/Fonts/NanumMyeongjo.ttf",
      "C:/Windows/Fonts/NanumMyeongjo-Regular.ttf",
      "/Library/Fonts/NanumMyeongjo.ttf",
      "/usr/share/fonts/truetype/nanum/NanumMyeongjo.ttf",
      Sys.getenv("NANUM_FONT_PATH")
    ),
    bold = c(
      "C:/Windows/Fonts/NanumMyeongjoBold.ttf",
      "C:/Windows/Fonts/NanumMyeongjo-Bold.ttf",
      "/Library/Fonts/NanumMyeongjoBold.ttf",
      "/usr/share/fonts/truetype/nanum/NanumMyeongjoBold.ttf",
      Sys.getenv("NANUM_BOLD_FONT_PATH")
    )
  )
  reg  <- Filter(nzchar, candidates$regular)  |> Filter(file.exists, x = _)
  bold <- Filter(nzchar, candidates$bold)     |> Filter(file.exists, x = _)

  if (length(reg) > 0) {
    args <- list(family = "NanumMyeongjo", regular = reg[1])
    if (length(bold) > 0) args$bold <- bold[1]
    do.call(showtext::font_add, args)
    showtext::showtext_auto()
    message("\u2714 NanumMyeongjo \ub85c\ub4dc \uc644\ub8cc: ", reg[1])
    return("NanumMyeongjo")
  }
  warning("\u26a0 NanumMyeongjo \uc5c6\uc74c. \ud3f0\ud2b8 \uc5c6\uc774 \uc9c4\ud589.")
  ""
}


#' 흑백 인쇄 최적화 ggplot2 테마
#'
#' @param base_size 기본 폰트 크기
#' @param base_family 폰트 패밀리
#' @export
theme_bw_print <- function(base_size = 13, base_family = "") {
  ggplot2::theme_bw(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.major  = ggplot2::element_line(color = "grey85", linewidth = 0.4),
      panel.grid.minor  = ggplot2::element_blank(),
      panel.border      = ggplot2::element_rect(color = "black", linewidth = 0.8),
      plot.title        = ggplot2::element_text(face = "bold",
                                                size = base_size + 1,
                                                margin = ggplot2::margin(b = 6)),
      plot.subtitle     = ggplot2::element_text(size = base_size - 2,
                                                color = "grey30",
                                                margin = ggplot2::margin(b = 8)),
      legend.background = ggplot2::element_rect(color = "grey70", linewidth = 0.4),
      legend.key        = ggplot2::element_rect(fill = "white"),
      legend.position   = "bottom",
      strip.background  = ggplot2::element_rect(fill = "grey20"),
      strip.text        = ggplot2::element_text(color = "white", face = "bold",
                                                size = base_size - 1),
      axis.title        = ggplot2::element_text(size = base_size - 1)
    )
}


# ── 공통 스케일 상수 ────────────────────────────────────────

#' 시기별 포인트 모양
#' @export
PERIOD_SHAPE <- c(
  "제1기\n(1960\u20131999)" = 1,
  "제2기\n(2000\u20132019)" = 17,
  "제3기\n(2020\u20132025)" = 16
)

#' 시기별 선 유형
#' @export
PERIOD_LINETYPE <- c(
  "제1기\n(1960\u20131999)" = "dotted",
  "제2기\n(2000\u20132019)" = "dashed",
  "제3기\n(2020\u20132025)" = "solid"
)

#' 시기별 회색조 채우기
#' @export
PERIOD_GREY <- c(
  "제1기\n(1960\u20131999)" = "grey80",
  "제2기\n(2000\u20132019)" = "grey45",
  "제3기\n(2020\u20132025)" = "grey10"
)
