# ============================================================
# R/utils_fonts.R
# NanumMyeongjo 폰트 등록 래퍼
# (실제 등록 로직은 utils_theme.R > setup_font() 에 있음)
# 패키지 로드 시 자동으로 BASE_FONT 환경 변수를 설정한다.
# ============================================================

#' 패키지 수준 BASE_FONT 초기화
#'
#' `neaf` 패키지 로드 시 자동 호출된다. \code{setup_font()} 결과를
#' 패키지 내부 환경 \code{.neaf_env$BASE_FONT} 에 저장한다.
#'
#' @keywords internal
.neaf_env <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) {
  .neaf_env$BASE_FONT <- setup_font()
}

#' 현재 등록된 BASE_FONT 반환
#'
#' @return 폰트 패밀리 이름 문자열. 폰트가 없으면 \code{""}.
#' @export
get_base_font <- function() {
  if (exists("BASE_FONT", envir = .neaf_env)) {
    .neaf_env$BASE_FONT
  } else {
    ""
  }
}
