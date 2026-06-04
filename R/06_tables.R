# ============================================================
# R/06_tables.R
# 논문용 표 출력 및 CSV 저장
# ============================================================

#' Ward 군집 결과 표 출력 및 저장
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @param outfile CSV 저장 경로 (NULL 이면 저장 안 함)
#' @return ward 군집 data.frame (invisible)
#' @export
table_ward_cluster <- function(
    df,
    outfile = "output/tables/ward_cluster_table.csv"
) {
  ward_tbl <- run_ward(df)

  cat("\n=== Ward \uad70\uc9d1 \uacb0\uacfc (\ub17c\ubb38 \ud45c\uc6a9, v2) ===\n")
  print(ward_tbl, row.names = FALSE)

  if (!is.null(outfile)) {
    utils::write.csv(ward_tbl, outfile,
                     row.names = FALSE, fileEncoding = "UTF-8")
    message("\u2714 ", outfile, " \uc800\uc7a5")
  }
  invisible(ward_tbl)
}


#' 시기별 기술통계 출력
#'
#' @param df prepare_data() 출력
#' @export
print_period_stats <- function(df) {
  cat("\n=== v2 \uc2dc\uae30\ubcc4 \uae30\uc220\ud1b5\uacc4 ===\n")
  stats <- df |>
    dplyr::group_by(period) |>
    dplyr::summarise(
      n       = dplyr::n(),
      S_mean  = round(mean(S),  2),
      S_sd    = round(stats::sd(S),  2),
      AI_mean = round(mean(AI), 2),
      AI_sd   = round(stats::sd(AI), 2),
      .groups = "drop"
    )
  print(stats)
  invisible(stats)
}


#' 핵심 7편 지수 요약 출력
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @export
print_core7_stats <- function(df) {
  cat("\n=== \ud575\uc2ec 7\ud3b8 NEAF \uc9c0\uc218 \ubc0f \u03c8 (v2) ===\n")
  result <- df[df$core, c("film", "G", "N", "C", "S", "AI", "psi")]
  result <- result[order(result$psi), ]
  print(result, row.names = FALSE)
  invisible(result)
}


#' 거리 행렬 출력 (핵심 7편)
#'
#' @param df prepare_data() 출력 (core 열 포함)
#' @export
print_dist_matrix <- function(df) {
  core7 <- df[df$core, c("film", "G", "N", "C")]
  hc_data <- scale(core7[, c("G", "N", "C")])
  rownames(hc_data) <- core7$film
  dist_mat <- round(as.matrix(stats::dist(hc_data)), 3)

  cat("\n=== \uac70\ub9ac \ud589\ub82c (\ud575\uc2ec 7\ud3b8, \uc720\ud074\ub9ac\ub4dc) ===\n")
  print(dist_mat)

  miki_row <- "\ubbf8\ud0a4 17"
  if (miki_row %in% rownames(dist_mat)) {
    cat("\n--- \u300a\ubbf8\ud0a4 17\u300b \uae30\uc900 \uac70\ub9ac \uc21c\uc704 ---\n")
    print(sort(dist_mat[miki_row, ]))
  }
  invisible(dist_mat)
}
