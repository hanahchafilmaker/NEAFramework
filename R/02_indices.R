# ============================================================
# R/indices.R
# NEAF 지수 산출 — S, AI, psi, period 레이블
# ============================================================

#' NEAF 지수 산출
#'
#' G·N·C 원시 점수를 받아 S·AI·psi를 추가한 data.frame을 반환한다.
#'
#' @param df G, N, C 열을 포함하는 data.frame
#' @return 원본 df에 S, AI, psi 열이 추가된 data.frame
#'
#' @details
#' \itemize{
#'   \item S   = 0.2 × G × (N + C) / 2
#'   \item AI  = G × (10 − (N + C)) / 10
#'   \item psi = (AI − S) / √(AI² + S² + ε)
#' }
#' @export
compute_indices <- function(df) {
  df$S   <- round(0.2 * df$G * (df$N + df$C) / 2, 2)
  df$AI  <- round(df$G * (10 - (df$N + df$C)) / 10, 2)
  df$psi <- round(
    (df$AI - df$S) / sqrt(df$AI^2 + df$S^2 + 1e-9),
    3
  )
  df
}


#' 시기 레이블 부여
#'
#' @param df year 열을 포함하는 data.frame
#' @return period factor 열이 추가된 data.frame
#' @export
add_period <- function(df) {
  LEVELS <- c(
    "제1기\n(1960–1999)",
    "제2기\n(2000–2019)",
    "제3기\n(2020–2025)"
  )
  df$period <- factor(
    dplyr::case_when(
      df$year <= 1999 ~ LEVELS[1],
      df$year <= 2019 ~ LEVELS[2],
      TRUE            ~ LEVELS[3]
    ),
    levels = LEVELS
  )
  df
}


#' core 플래그 및 label 열 추가
#'
#' @param df film 열을 포함하는 data.frame
#' @param core_films 핵심 작품 이름 벡터
#' @export
add_core_flag <- function(
    df,
    core_films = c("미키 17","더 문","원더랜드","대홍수",
                   "승리호","정이","서복")
) {
  df$core  <- df$film %in% core_films
  df$label <- ifelse(df$core, df$film, NA_character_)
  df
}


#' 전체 전처리 파이프라인 (원시 데이터 → 분석 준비 완료)
#'
#' @param raw raw_scores() 출력
#' @param core_films 핵심 작품 이름 벡터
#' @export
prepare_data <- function(raw = raw_scores(), core_films = NULL) {
  if (is.null(core_films)) {
    core_films <- c("미키 17","더 문","원더랜드","대홍수",
                    "승리호","정이","서복")
  }
  raw |>
    compute_indices() |>
    add_period()      |>
    add_core_flag(core_films)
}
