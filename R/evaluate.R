# evaluate.R
# Functions for evaluating clustering results.


#' Davies-Bouldin Index
#'
#' Calculates the Davies-Bouldin Index for a clustering result.
#' The index compares within-cluster spread with the distance between
#' cluster centers. Lower values indicate more compact and separated clusters.
#'
#' @param X Numeric feature matrix. Rows represent observations and
#'   columns represent features.
#' @param labels Integer vector containing the cluster label of each observation.
#' @param noise_label Label used for noise observations. Default is 0.
#'
#' @return A numeric value containing the Davies-Bouldin Index.
#'   Returns NA when fewer than two clusters remain after removing noise.
#'
#' @export
davies_bouldin <- function(X, labels, noise_label = 0) {
  
  # Convert the feature data to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  # Remove observations labelled as noise.
  keep <- labels != noise_label
  X <- X[keep, , drop = FALSE]
  labels <- labels[keep]
  
  # Identify the remaining clusters.
  unique_clusters <- sort(unique(labels))
  k <- length(unique_clusters)
  
  if (k < 2) {
    return(NA_real_)
  }
  
  # Calculate the center and average spread of each cluster.
  centroids <- matrix(0, k, ncol(X))
  spreads <- numeric(k)
  
  for (i in seq_len(k)) {
    cluster_data <- X[
      labels == unique_clusters[i],
      ,
      drop = FALSE
    ]
    
    centroids[i, ] <- colMeans(cluster_data)
    
    diffs <- sweep(
      cluster_data,
      2,
      centroids[i, ],
      "-"
    )
    
    spreads[i] <- mean(
      sqrt(rowSums(diffs^2))
    )
  }
  
  # Compare each cluster with its most similar cluster.
  eps <- .Machine$double.eps
  db_values <- numeric(k)
  
  for (i in seq_len(k)) {
    max_ratio <- 0
    
    for (j in seq_len(k)) {
      if (i != j) {
        dist_ij <- sqrt(
          sum((centroids[i, ] - centroids[j, ])^2)
        )
        
        ratio <- (
          spreads[i] + spreads[j]
        ) / max(dist_ij, eps)
        
        if (ratio > max_ratio) {
          max_ratio <- ratio
        }
      }
    }
    
    db_values[i] <- max_ratio
  }
  
  # Return the average cluster comparison value.
  mean(db_values)
}


#' Match Predicted Cluster Labels
#'
#' Matches each predicted cluster label to the true label with which
#' it has the largest overlap.
#'
#' @param true_labels Vector containing the known class labels.
#' @param pred_labels Vector containing the predicted cluster labels.
#'
#' @return A numeric vector containing the matched predicted labels.
#'
#' @export
best_map <- function(true_labels, pred_labels) {
  
  # Convert both label vectors to numeric values.
  true_labels <- as.numeric(true_labels)
  pred_labels <- as.numeric(pred_labels)
  
  # Check that both vectors describe the same observations.
  if (length(true_labels) != length(pred_labels)) {
    stop("true_labels and pred_labels must have the same length")
  }
  
  # Identify the unique true and predicted labels.
  u_true <- unique(true_labels)
  u_pred <- unique(pred_labels)
  
  n <- length(u_true)
  m <- length(u_pred)
  
  # Build the overlap table between true and predicted labels.
  confmat <- matrix(0, n, m)
  
  for (i in seq_len(n)) {
    for (j in seq_len(m)) {
      confmat[i, j] <- sum(
        true_labels == u_true[i] &
          pred_labels == u_pred[j]
      )
    }
  }
  
  # Find the true label with the largest overlap for each cluster.
  best_true_idx <- apply(
    confmat,
    2,
    which.max
  )
  
  # Replace predicted labels with their matched true labels.
  new_labels <- numeric(length(pred_labels))
  
  for (j in seq_len(m)) {
    new_labels[
      pred_labels == u_pred[j]
    ] <- u_true[best_true_idx[j]]
  }
  
  new_labels
}


#' Clustering Accuracy
#'
#' Calculates clustering accuracy after matching predicted cluster labels
#' to the known class labels.
#'
#' @param true_labels Vector containing the known class labels.
#' @param pred_labels Vector containing the predicted cluster labels.
#'
#' @return A numeric accuracy value between 0 and 1.
#'
#' @export
cluster_accuracy <- function(true_labels, pred_labels) {
  
  # Match predicted cluster labels to known class labels.
  remapped <- best_map(
    true_labels,
    pred_labels
  )
  
  # Calculate the proportion of correctly matched observations.
  mean(remapped == true_labels)
}
