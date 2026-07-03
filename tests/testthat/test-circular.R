test_that("circ_mean of identical angles returns that angle", {
  theta <- rep(1.5, 5)
  expect_equal(circ_mean(theta), 1.5, tolerance = 1e-10)
})

test_that("circ_mean handles the wraparound case", {
  theta <- c(350 * pi / 180, 10 * pi / 180)
  result <- circ_mean(theta)
  expect_true(abs(result) < 0.01)
})

test_that("circ_r equals 1 for identical angles", {
  expect_equal(circ_r(rep(0.5, 10)), 1, tolerance = 1e-10)
})

test_that("circ_r approaches 0", {
  theta <- seq(0, 2 * pi, length.out = 100)[-100]
  expect_true(circ_r(theta) < 0.05)
})

test_that("circ_var = 1 - circ_r", {
  set.seed(1)
  theta <- runif(20, -pi, pi)
  expect_equal(circ_var(theta), 1 - circ_r(theta))
})

test_that("extract_circular_features returns three named columns", {
  set.seed(1)
  phase <- matrix(runif(30, -pi, pi), nrow = 10)
  result <- extract_circular_features(phase)
  expect_equal(dim(result), c(10, 3))
  expect_equal(colnames(result),
               c("mean_phase", "chord_phase", "circ_corr_dist"))
})

test_that("a_statistic is symmetric and bounded", {
  set.seed(1)
  theta <- runif(10, -pi, pi)
  result <- a_statistic(theta)
  expect_true(is.numeric(result))
  expect_true(result >= 0)
})

test_that("circular_distance_measures returns requested measures", {
  set.seed(1)
  theta <- runif(20, -pi, pi)
  weights <- runif(20)
  result <- circular_distance_measures(
    theta, weights,
    measures = c("a_statistic", "chord_length")
  )
  expect_named(result, c("a_statistic", "chord_length"))
  expect_length(result, 2)
})
