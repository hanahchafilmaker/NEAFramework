# ============================================================
# R/05_models.R
# 통계 모델 — k-means 군집 / Ward 계층적 군집
# ============================================================

#' k-means 군집 분석 실행 및 클러스터 열 부여
#'
#' @param df prepare_data() 출력 (G, N, C 열 포함)
#' @param k 군집 수 (기본값 3)
#' @param seed 재현성 seed (기본값 42)
#' @return df 에 km_cluster factor 열이 추가된 data.frame
#' @export
run_kmeans <- function(df, k = 3, seed = 42) {
  set.seed(seed)
  km_data <- scale(df[, c("G", "N", "C")])
  km_fit  <- stats::kmeans(km_data, centers = k, nstart = 50, iter.max = 100)
  df$km_cluster <- factor(km_fit$cluster)
  df
}


#' Ward 계층적 군집 할당 반환
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @param k 군집 수 (기본값 3)
#' @return 군집 레이블이 포함된 data.frame (Ward 군집 결과)
#' @export
run_ward <- function(df, k = 3) {
  core7 <- df[df$core, c("film", "G", "N", "C")]
  hc_data <- scale(core7[, c("G", "N", "C")])
  rownames(hc_data) <- core7$film

  hc_fit  <- stats::hclust(stats::dist(hc_data), method = "ward.D2")
  cluster_assignment <- stats::cutree(hc_fit, k = k)

  ward_tbl <- df[df$core, c("film", "G", "N", "C", "S", "AI", "psi")]
  ward_tbl$cluster <- cluster_assignment[ward_tbl$film]

  cluster_means <- tapply(ward_tbl$S, ward_tbl$cluster, mean)
  rank_order    <- order(cluster_means)
  label_map     <- setNames(
    c("\uc7a5\uc2dd\uc801 SF", "\uad6c\uc870\uc801 SF", "\uc804\ubcf5\uc801 SF"),
    as.character(rank_order)
  )
  ward_tbl$label <- label_map[as.character(ward_tbl$cluster)]
  ward_tbl[order(ward_tbl$label, -ward_tbl$S), ]
}
