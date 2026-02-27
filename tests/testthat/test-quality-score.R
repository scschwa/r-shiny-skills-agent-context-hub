library(testthat)
source("../../R/utils_quality_score.R")

make_str <- function(s) list(structure_score = s)
make_thr <- function(t) list(threat_score = t)

test_that("max scores produce 100", {
  result <- compute_quality_score(make_str(50), make_thr(50))
  expect_equal(result$quality_score, 100L)
  expect_equal(result$grade, "A")
  expect_equal(result$grade_label, "Excellent")
})

test_that("zero scores produce 0", {
  result <- compute_quality_score(make_str(0), make_thr(0))
  expect_equal(result$quality_score, 0L)
  expect_equal(result$grade, "F")
  expect_equal(result$grade_label, "Poor")
})

test_that("mid-range scores sum correctly", {
  result <- compute_quality_score(make_str(30), make_thr(35))
  expect_equal(result$quality_score, 65L)
  expect_equal(result$grade, "C")
})

test_that("scores are clamped to [0, 100]", {
  result <- compute_quality_score(make_str(60), make_thr(60))
  expect_lte(result$quality_score, 100L)
  expect_gte(result$quality_score, 0L)
})

test_that("sub-scores match inputs", {
  result <- compute_quality_score(make_str(42), make_thr(18))
  expect_equal(result$structure_score, 42L)
  expect_equal(result$threat_score, 18L)
  expect_equal(result$quality_score, 60L)
})

test_that("grade B at 80", {
  result <- compute_quality_score(make_str(40), make_thr(40))
  expect_equal(result$quality_score, 80L)
  expect_equal(result$grade, "B")
})

test_that("grade D at 50", {
  result <- compute_quality_score(make_str(25), make_thr(25))
  expect_equal(result$quality_score, 50L)
  expect_equal(result$grade, "D")
})
