test_that("rolling_stats returns a list", {
  X <- matrix(1:20, ncol = 2)
  result <- rolling_stats(X, window_size = 4,
                          stats = c("mean", "sd"))
  expect_named(result, c("mean", "sd"))
  expect_equal(dim(result$mean), dim(X))
  expect_equal(dim(result$sd), dim(X))
})

test_that("rolling_stats mean matches", {
  x <- matrix(1:8, ncol = 1)
  result <- rolling_stats(x, window_size = 4, stats = "mean")
  expect_equal(result$mean[4, 1], 3.5)
  expect_equal(result$mean[5, 1], 4.5)
})

test_that("first_difference", {
  X <- matrix(c(10, 20, 30, 40), nrow = 4)
  result <- first_difference(X)
  expect_equal(dim(result), dim(X))
  expect_equal(result[1, 1], 0)
  expect_equal(result[2, 1], 10)
})

test_that("window_moments", {
  set.seed(1)
  x <- rnorm(20)
  result <- window_moments(x, window_size = 4,
                           stats = c("mean", "sd"))
  expect_equal(nrow(result), 5)
  expect_equal(colnames(result), c("mean", "sd"))
})
