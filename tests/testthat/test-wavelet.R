test_that("wavelet_transform db1 reproduces values", {
  x <- c(10, 20, 30, 40, 50, 60, 70, 80)
  result <- wavelet_transform(x, wavelet = "db1")
  expect_length(result$cA, 4)
  expect_length(result$cD, 4)
  expect_equal(result$cA[1], 30 / sqrt(2))
  expect_equal(result$cD[1], -10 / sqrt(2))
})

test_that("wavelet_transform db4 returns expected output length", {
  set.seed(1)
  x <- rnorm(64)
  result <- wavelet_transform(x, wavelet = "db4")
  expected_len <- floor((64 + 8 - 1) / 2)
  expect_length(result$cA, expected_len)
  expect_length(result$cD, expected_len)
})

test_that("wavelet_transform rejects unknown wavelet name", {
  expect_error(wavelet_transform(1:10, wavelet = "db8"))
})
