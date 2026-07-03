test_that("thin_data keeps every kth row", {
  df <- data.frame(x = 1:100)
  thinned <- thin_data(df, step = 10)
  expect_equal(nrow(thinned), 10)
  expect_equal(thinned$x, seq(1, 100, by = 10))
})

test_that("label_by_quantile", {
  set.seed(1)
  values <- rnorm(900)
  labels <- label_by_quantile(values, probs = c(1/3, 2/3))
  counts <- table(labels)
  expect_equal(length(counts), 3)
  expect_true(all(counts >= 290 & counts <= 310))
})

test_that("select_numeric_columns", {
  df <- data.frame(
    a = 1:5,
    b = letters[1:5],
    c = rnorm(5),
    stringsAsFactors = FALSE
  )
  result <- select_numeric_columns(df)
  expect_equal(ncol(result), 2)
  expect_equal(colnames(result), c("a", "c"))
})

test_that("segment_signal splits into equal windows", {
  x <- 1:12
  segs <- segment_signal(x, window_size = 4)
  expect_length(segs, 3)
  expect_equal(segs[[1]], 1:4)
  expect_equal(segs[[2]], 5:8)
  expect_equal(segs[[3]], 9:12)
})

test_that("segment_signal drops partial windows", {
  x <- 1:14
  segs <- segment_signal(x, window_size = 4)
  expect_length(segs, 3)
  expect_equal(segs[[3]], 9:12)
})

test_that("prepare_features replaces NA with zero", {
  X <- matrix(c(1, NA, 3, 4), nrow = 2)
  result <- prepare_features(X)
  expect_equal(sum(is.na(result)), 0)
  expect_equal(result[1, 2], 3)
  expect_equal(result[2, 1], 0)
})
