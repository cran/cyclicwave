test_that("run_dbscan returns standardized list structure", {
  set.seed(1)
  X <- rbind(
    matrix(rnorm(30, mean = 0), ncol = 2),
    matrix(rnorm(30, mean = 5), ncol = 2),
    matrix(rnorm(30, mean = 10), ncol = 2)
  )
  result <- run_dbscan(X, eps = 1, min_pts = 3)
  expect_named(result, c("cluster", "n_clusters", "n_noise",
                         "method", "params"))
  expect_equal(result$method, "dbscan")
  expect_equal(length(result$cluster), nrow(X))
})


test_that("run_dbscan detects well-separated clusters", {
  set.seed(1)
  X <- rbind(
    matrix(rnorm(50, mean = 0, sd = 0.3), ncol = 2),
    matrix(rnorm(50, mean = 10, sd = 0.3), ncol = 2)
  )
  result <- run_dbscan(X, eps = 1, min_pts = 5)
  expect_equal(result$n_clusters, 2)
})


test_that("run_optics returns reachability and order", {
  set.seed(1)
  X <- matrix(rnorm(40), ncol = 2)
  result <- run_optics(X, eps = 1, min_pts = 3)
  expect_named(result, c("cluster", "n_clusters", "n_noise",
                         "reachability", "order", "method", "params"))
  expect_length(result$reachability, nrow(X))
  expect_length(result$order, nrow(X))
})


test_that("davies_bouldin returns NA for fewer than 2 clusters", {
  X <- matrix(rnorm(20), ncol = 2)
  expect_true(is.na(davies_bouldin(X, rep(0, 10))))
  expect_true(is.na(davies_bouldin(X, rep(1, 10))))
})


test_that("davies_bouldin is lower for tightly clustered data", {
  set.seed(1)
  X_tight <- rbind(
    matrix(rnorm(60, mean = 0, sd = 0.1), ncol = 2),
    matrix(rnorm(60, mean = 5, sd = 0.1), ncol = 2)
  )
  labels <- c(rep(1, 30), rep(2, 30))
  dbi_tight <- davies_bouldin(X_tight, labels)
  expect_true(dbi_tight < 1)
})


test_that("best_map and cluster_accuracy work on permuted labels", {
  true_labels <- c(1, 1, 1, 2, 2, 2, 3, 3, 3)
  pred_labels <- c(3, 3, 3, 1, 1, 1, 2, 2, 2)
  acc <- cluster_accuracy(true_labels, pred_labels)
  expect_equal(acc, 1)
})
