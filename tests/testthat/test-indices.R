# tests/testthat/test-indices.R

test_that("compute_indices S·AI·psi 수식 검증", {
  df <- data.frame(G = 5, N = 4, C = 4)
  out <- compute_indices(df)
  expect_equal(out$S,   round(0.2 * 5 * (4 + 4) / 2, 2))  # 4.00
  expect_equal(out$AI,  round(5 * (10 - (4 + 4)) / 10, 2)) # 1.00
  expect_true(out$psi < 0)  # 전복 우세
})

test_that("add_period 시기 레이블 정확성", {
  df <- data.frame(year = c(1967, 2006, 2025))
  out <- add_period(df)
  expect_equal(as.character(out$period),
               c("제1기\n(1960–1999)",
                 "제2기\n(2000–2019)",
                 "제3기\n(2020–2025)"))
})

test_that("raw_scores 51편 행 수 검증", {
  df <- raw_scores()
  expect_equal(nrow(df), 51)
  expect_true(all(c("G", "N", "C") %in% names(df)))
})

test_that("core7_scores 7편 행 수 및 점수 범위", {
  df <- core7_scores()
  expect_equal(nrow(df), 7)
  expect_true(all(df$G >= 0 & df$G <= 5))
  expect_true(all(df$N >= 0 & df$N <= 5))
  expect_true(all(df$C >= 1 & df$C <= 5))  # C축 최솟값 1
})

test_that("run_kmeans km_cluster 열 생성", {
  df <- prepare_data()
  out <- run_kmeans(df)
  expect_true("km_cluster" %in% names(out))
  expect_equal(nlevels(out$km_cluster), 3)
})
