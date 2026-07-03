test_that("wrap_to_pi brings angles into [-pi, pi)", {
  expect_equal(wrap_to_pi(0), 0)
  expect_equal(wrap_to_pi(pi), -pi)
  expect_equal(wrap_to_pi(2 * pi), 0)
  expect_equal(wrap_to_pi(3 * pi), -pi)
  expect_equal(wrap_to_pi(-3 * pi), -pi)
})

test_that("wrap_to_pi works on vectors", {
  result <- wrap_to_pi(c(-4, 0, 4))
  expect_length(result, 3)
  expect_true(all(result > -pi & result <= pi))
})

test_that("find_elbow returns the index of the bend point", {
  values <- c(seq(0, 1, length.out = 10), seq(2, 10, length.out = 10))
  values <- sort(values)
  elbow <- find_elbow(values)
  expect_true(elbow > 5 && elbow < 18)
})

test_that("normalize_features zscore produces mean 0 and sd 1", {
  set.seed(1)
  X <- matrix(rnorm(50, mean = 5, sd = 3), ncol = 2)
  Z <- normalize_features(X, method = "zscore")
  expect_equal(colMeans(Z), c(0, 0), tolerance = 1e-10)
  expect_equal(apply(Z, 2, sd), c(1, 1), tolerance = 1e-10)
})

test_that("normalize_features range produces [0, 1] output", {
  set.seed(1)
  X <- matrix(rnorm(50), ncol = 2)
  R <- normalize_features(X, method = "range")
  expect_equal(apply(R, 2, min), c(0, 0))
  expect_equal(apply(R, 2, max), c(1, 1))
})

test_that("flatten_with_zones uses column-major order", {
  X <- matrix(1:12, nrow = 4)
  result <- flatten_with_zones(X)
  expect_equal(result$values, 1:12)
  expect_equal(result$zones, c(1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3))
})
