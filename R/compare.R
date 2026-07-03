# compare.R
# Compares feature extraction and clustering method combinations.


#' Compare Feature and Clustering Methods
#'
#' Applies multiple feature extraction and clustering methods to the same
#' dataset. Each feature and clustering combination is evaluated using the
#' selected performance measures.
#'
#' @param data Numeric matrix or data frame containing the input data.
#' @param feature_methods Named list of feature extraction functions.
#'   Each function must accept data as input and return a feature matrix.
#' @param cluster_methods Named list of clustering method specifications.
#'   Each entry must contain a clustering function and may contain its
#'   parameter values.
#' @param metrics Character vector containing the evaluation measures.
#'   Available options are "dbi", "accuracy", "n_clusters", and "n_noise".
#' @param true_labels Optional vector containing the known class labels.
#'   It is required when accuracy is selected.
#' @param normalize Optional normalization method passed to prepare_features.
#'   Available options are "zscore", "range", or NULL.
#' @param verbose Logical value indicating whether progress information
#'   should be displayed.
#'
#' @return A data frame containing one row for each feature and clustering
#'   method combination and the selected evaluation results.
#'
#' @export
compare_methods <- function(data,
                            feature_methods,
                            cluster_methods,
                            metrics = c("dbi", "n_clusters", "n_noise"),
                            true_labels = NULL,
                            normalize = NULL,
                            verbose = TRUE) {
  
  # Check and standardize the selected evaluation measures.
  valid_metrics <- c("dbi", "accuracy", "n_clusters", "n_noise")
  metrics <- match.arg(metrics, valid_metrics, several.ok = TRUE)
  
  # Accuracy requires known class labels.
  if ("accuracy" %in% metrics && is.null(true_labels)) {
    stop("true_labels must be provided when 'accuracy' is requested")
  }
  
  # Check that feature and clustering methods are supplied.
  if (length(feature_methods) == 0) {
    stop("feature_methods must contain at least one entry")
  }
  
  if (length(cluster_methods) == 0) {
    stop("cluster_methods must contain at least one entry")
  }
  
  # Method names are used in the output table.
  if (is.null(names(feature_methods)) || any(names(feature_methods) == "")) {
    stop("every entry of feature_methods must have a name")
  }
  
  if (is.null(names(cluster_methods)) || any(names(cluster_methods) == "")) {
    stop("every entry of cluster_methods must have a name")
  }
  
  # Extract and store each feature matrix once.
  feature_cache <- list()
  n_features <- length(feature_methods)
  
  if (verbose) {
    message(
      "Extracting features (",
      n_features,
      " method",
      if (n_features != 1) "s" else "",
      ")..."
    )
    
    pb_feat <- utils::txtProgressBar(
      min = 0,
      max = n_features,
      style = 3
    )
  }
  
  for (i in seq_along(feature_methods)) {
    fname <- names(feature_methods)[i]
    fn <- feature_methods[[fname]]
    
    # Apply the feature extraction method.
    X <- fn(data)
    
    # Prepare and optionally normalize the extracted features.
    X <- prepare_features(
      X,
      normalize = normalize
    )
    
    feature_cache[[fname]] <- X
    
    if (verbose) {
      utils::setTxtProgressBar(pb_feat, i)
    }
  }
  
  if (verbose) {
    close(pb_feat)
    message("Feature extraction done.\n")
  }
  
  # Prepare the result list and progress counter.
  results <- list()
  total <- length(feature_methods) * length(cluster_methods)
  
  if (verbose) {
    message(
      "Running ",
      total,
      " feature/cluster combination",
      if (total != 1) "s" else "",
      "..."
    )
    
    pb_clust <- utils::txtProgressBar(
      min = 0,
      max = total,
      style = 3
    )
  }
  
  done <- 0L
  
  # Run every clustering method on every feature matrix.
  for (fname in names(feature_methods)) {
    X <- feature_cache[[fname]]
    
    for (cname in names(cluster_methods)) {
      spec <- cluster_methods[[cname]]
      cluster_fn <- spec$fn
      
      params <- if (is.null(spec$params)) {
        list()
      } else {
        spec$params
      }
      
      # Apply the clustering function with its parameter values.
      cluster_result <- do.call(
        cluster_fn,
        c(list(X), params)
      )
      
      # Store the method names for the current combination.
      row <- list(
        feature_method = fname,
        cluster_method = cname
      )
      
      # Calculate the requested evaluation measures.
      for (m in metrics) {
        row[[m]] <- switch(
          m,
          dbi = davies_bouldin(
            X,
            cluster_result$cluster
          ),
          accuracy = cluster_accuracy(
            true_labels,
            cluster_result$cluster
          ),
          n_clusters = cluster_result$n_clusters,
          n_noise = cluster_result$n_noise
        )
      }
      
      results[[length(results) + 1L]] <- row
      
      done <- done + 1L
      
      if (verbose) {
        utils::setTxtProgressBar(pb_clust, done)
      }
    }
  }
  
  if (verbose) {
    close(pb_clust)
    message("Done.")
  }
  
  # Combine all comparison results into one data frame.
  do.call(
    rbind,
    lapply(
      results,
      as.data.frame,
      stringsAsFactors = FALSE
    )
  )
}
