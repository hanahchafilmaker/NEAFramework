# ============================================================
# run.R  — NEAFramework 전체 파이프라인 엔트리
# ============================================================
# 사용법:
#   Rscript run.R
#   또는 RStudio 에서 source("run.R")
# ============================================================

# 패키지가 설치된 경우 library(neaf) 로 대체 가능.
# 개발 중에는 아래처럼 devtools::load_all() 을 사용한다.
if (requireNamespace("devtools", quietly = TRUE)) {
  devtools::load_all(".")
} else {
  # fallback: R/ 디렉터리의 파일을 직접 소싱
  invisible(lapply(list.files("R", pattern = "\\.R$", full.names = TRUE), source))
}

run_pipeline <- function(
    out_dir_fig   = "output/figures",
    out_dir_table = "output/tables",
    dpi           = 300
) {
  # 출력 디렉터리 확인
  dir.create(out_dir_fig,   showWarnings = FALSE, recursive = TRUE)
  dir.create(out_dir_table, showWarnings = FALSE, recursive = TRUE)

  fig <- function(name) file.path(out_dir_fig, name)
  tbl <- function(name) file.path(out_dir_table, name)

  # 0. 폰트 설정
  bf <- get_base_font()

  # 1. 데이터 준비
  df      <- prepare_data()
  films7  <- compute_indices(core7_scores()) |>
    (\(x) { x$film <- forcats::fct_reorder(x$film, x$S); x })()

  # 2. k-means
  df <- run_kmeans(df)

  # 3. 표 출력
  print_period_stats(df)
  print_core7_stats(df)
  print_dist_matrix(df)
  table_ward_cluster(df, outfile = tbl("ward_cluster_table.csv"))

  # 4. 그림 저장 헬퍼
  save_fig <- function(p, fname, w, h) {
    ggplot2::ggsave(fig(fname), p, width = w, height = h, dpi = dpi)
    message("\u2714 ", fname, " \uc800\uc7a5")
  }

  # 그림 3-1 ~ 3-8
  save_fig(plot_rubric_overview(bf), "fig3_1_rubric_overview.png", 9, 6)
  save_fig(plot_g_rubric(bf),        "fig3_2_g_rubric.png",        10, 4)
  save_fig(plot_n_rubric(bf),        "fig3_3_n_rubric.png",        10, 4)
  save_fig(plot_c_rubric(bf),        "fig3_4_c_rubric.png",        10, 4)
  save_fig(plot_gnc_profile(films7, bf), "fig3_5_gnc_profile.png", 9, 5.5)
  save_fig(plot_s_bar(films7, bf),   "fig3_6_s_bar.png",           8.5, 5)
  save_fig(plot_s_ai_matrix(films7, bf), "fig3_7_s_ai_matrix.png", 8, 6.5)
  save_fig(plot_concept_quad(bf),    "fig3_8_concept_quad.png",    8, 7)

  # 그림 5-1 ~ 5-8
  save_fig(plot_trend(df, bf),       "fig5_1_trend.png",           7, 5)
  save_fig(plot_scatter(df, bf),     "fig5_2_scatter.png",         8, 6)
  save_fig(plot_kmeans(df, bf),      "fig5_3_kmeans.png",          8.5, 6.5)

  plot_dendrogram(df,
                  outfile     = fig("fig5_4_dendrogram.png"),
                  base_family = bf)
  message("\u2714 fig5_4_dendrogram.png \uc800\uc7a5")

  p_psi <- plot_psi(df, bf)
  save_fig(p_psi, "fig5_5_psi.png",       8, 5)
  save_fig(p_psi, "fig6_3_psi_core7.png", 8, 5)

  save_fig(plot_hist(df, bf),            "fig5_6_hist.png",         6, 7.5)
  save_fig(plot_core7(df, bf),           "fig5_7_core7.png",        7, 5.5)

  p_gen <- plot_genealogy(df, base_family = bf)
  save_fig(p_gen, "fig5_8_genealogy.png", 8.5, 5.5)
  save_fig(p_gen, "fig6_4_genealogy.png", 8.5, 5.5)

  # 그림 6-1 ~ 6-2
  save_fig(plot_period3_position(df, bf), "fig6_1_period3_position.png", 8, 6)
  save_fig(plot_s_distribution(df, bf),   "fig6_2_s_distribution.png",   8.5, 5.5)

  cat("\n", strrep("=", 60), "\n")
  cat("NEAF \ubd84\uc11d \uc644\ub8cc (v2 \u2014 Appendix A \ub8e8\ube0c\ub9ad \uc7ac\ud3c9\uac00 \ubc18\uc601)\n")
  cat(strrep("=", 60), "\n")
}

# 스크립트로 직접 실행 시 파이프라인 구동
if (!interactive()) {
  run_pipeline()
}
