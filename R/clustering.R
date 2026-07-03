
# clustering.R
# Density-based clustering functions for DBSCAN and OPTICS.
#' DBSCAN Clustering
#'
#' Applies DBSCAN to a numeric feature matrix. The algorithm identifies
#' dense groups of observations and labels observations outside these
#' groups as noise.
#'
#' @param X Numeric matrix or data frame. Rows represent observations and
#'   columns represent features.
#' @param eps Maximum distance used to define the neighbourhood of a point.
#' @param min_pts Minimum number of points required to form a dense region.
#'
#' @return A list containing cluster labels, the number of clusters,
#'   the number of noise observations, the method name, and parameter values.
#'
#' @examples
#' set.seed(1)
#'
#' X <- rbind(
#'   matrix(rnorm(60, mean = 0, sd = 0.5), ncol = 2),
#'   matrix(rnorm(60, mean = 5, sd = 0.5), ncol = 2)
#' )
#'
#' result <- run_dbscan(X, eps = 1, min_pts = 5)
#'
#' result$n_clusters
#' result$n_noise
#' table(result$cluster)
#'
#' @export
run_dbscan <- function(X, eps, min_pts) {
  
  # Check whether the required package is available.
  if (!requireNamespace("dbscan", quietly = TRUE)) {
    stop("Package 'dbscan' is required for run_dbscan().")
  }
  
  # Convert the input into a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  # Apply DBSCAN with the supplied parameters.
  res <- dbscan::dbscan(
    X,
    eps = eps,
    minPts = min_pts
  )
  
  # Extract cluster labels. Label 0 represents noise.
  labels <- res$cluster
  
  # Return cluster assignments and summary information.
  list(
    cluster = labels,
    n_clusters = length(unique(labels[labels > 0])),
    n_noise = sum(labels == 0),
    method = "dbscan",
    params = list(
      eps = eps,
      min_pts = min_pts
    )
  )
}


#' OPTICS Clustering
#'
#' Applies an OPTICS-based procedure to a numeric feature matrix.
#' The function orders observations according to local density and
#' calculates reachability values used to represent cluster structure.
#'
#' @param X Numeric matrix or data frame. Rows represent observations and
#'   columns represent features.
#' @param eps Maximum distance used to find neighbouring observations.
#' @param min_pts Minimum number of neighbouring points required to define
#'   a dense region.
#' @param distance Distance measure. Available options are "euclidean"
#'   and "manhattan".
#'
#' @return A list containing cluster labels, the number of clusters,
#'   the number of noise observations, reachability values, observation
#'   order, the method name, and parameter values.
#'
#' @examples
#' set.seed(1)
#'
#' X <- rbind(
#'   matrix(rnorm(60, mean = 0, sd = 0.5), ncol = 2),
#'   matrix(rnorm(60, mean = 5, sd = 0.5), ncol = 2)
#' )
#'
#' result <- run_optics(
#'   X,
#'   eps = 1.5,
#'   min_pts = 5,
#'   distance = "euclidean"
#' )
#'
#' result$n_clusters
#' result$n_noise
#' head(result$reachability)
#'
#' @export
run_optics <- function(
    X,
    eps,
    min_pts,
    distance = c("euclidean", "manhattan")
) {
  
  # Select the requested distance measure.
  distance <- match.arg(distance)
  
  # Convert the input into a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  n <- nrow(X)
  
  # Calculate distances from one observation to selected observations.
  pairwise <- function(i, idx_vec) {
    if (length(idx_vec) == 0) {
      return(numeric(0))
    }
    
    diffs <- sweep(
      X[idx_vec, , drop = FALSE],
      2,
      X[i, ],
      "-"
    )
    
    if (distance == "euclidean") {
      sqrt(rowSums(diffs^2))
    } else {
      rowSums(abs(diffs))
    }
  }
  
  # Initialize reachability values, processing status, and observation order.
  reachability <- rep(Inf, n)
  processed <- rep(FALSE, n)
  order_vec <- integer(0)
  
  # Calculate the core distance of an observation.
  core_distance <- function(i, neighbors) {
    if (length(neighbors) >= min_pts) {
      sort(pairwise(i, neighbors))[min_pts]
    } else {
      Inf
    }
  }
  
  # Update candidate observations using reachability distance.
  update_seeds <- function(i, neighbors, seeds) {
    cd <- core_distance(i, neighbors)
    
    for (nb in neighbors) {
      if (!processed[nb]) {
        new_reach <- max(cd, pairwise(i, nb))
        
        if (is.infinite(reachability[nb])) {
          reachability[nb] <<- new_reach
          seeds <- rbind(seeds, c(nb, new_reach))
        } else {
          if (!is.null(seeds) && nrow(seeds) > 0) {
            row_idx <- which(seeds[, 1] == nb)
            
            if (
              length(row_idx) > 0 &&
              new_reach < seeds[row_idx[1], 2]
            ) {
              seeds[row_idx[1], 2] <- new_reach
            }
          }
        }
      }
    }
    
    # Process observations with lower reachability values first.
    if (!is.null(seeds) && nrow(seeds) > 0) {
      seeds <- seeds[
        order(seeds[, 2]),
        ,
        drop = FALSE
      ]
    }
    
    seeds
  }
  
  # Visit each observation and build the OPTICS ordering.
  for (i in seq_len(n)) {
    if (processed[i]) {
      next
    }
    
    d_all <- pairwise(i, seq_len(n))
    neighbors <- which(d_all <= eps)
    
    processed[i] <- TRUE
    order_vec <- c(order_vec, i)
    
    if (length(neighbors) >= min_pts) {
      seeds <- matrix(
        numeric(0),
        nrow = 0,
        ncol = 2
      )
      
      seeds <- update_seeds(
        i,
        neighbors,
        seeds
      )
      
      # Continue with the next observation having the lowest reachability.
      while (!is.null(seeds) && nrow(seeds) > 0) {
        next_point <- seeds[1, 1]
        
        seeds <- if (nrow(seeds) == 1) {
          matrix(
            numeric(0),
            nrow = 0,
            ncol = 2
          )
        } else {
          seeds[-1, , drop = FALSE]
        }
        
        d_next <- pairwise(
          next_point,
          seq_len(n)
        )
        
        neighbors_next <- which(d_next <= eps)
        
        processed[next_point] <- TRUE
        order_vec <- c(
          order_vec,
          next_point
        )
        
        if (!is.null(seeds) && nrow(seeds) > 0) {
          reachability[next_point] <- seeds[1, 2]
        }
        
        if (length(neighbors_next) >= min_pts) {
          seeds <- update_seeds(
            next_point,
            neighbors_next,
            seeds
          )
        }
      }
    }
  }
  
  # Derive flat cluster labels from the reachability ordering.
  cluster_labels <- integer(n)
  cluster_id <- 0L
  
  for (ii in seq_len(n)) {
    oi <- order_vec[ii]
    
    if (reachability[oi] > eps) {
      if (
        ii > 1L &&
        reachability[order_vec[ii - 1L]] <= eps
      ) {
        cluster_id <- cluster_id + 1L
      }
    } else {
      cluster_labels[oi] <- cluster_id
    }
  }
  
  # Return cluster assignments, ordering, and reachability information.
  list(
    cluster = cluster_labels,
    n_clusters = length(
      unique(cluster_labels[cluster_labels > 0])
    ),
    n_noise = sum(cluster_labels == 0),
    reachability = reachability,
    order = order_vec,
    method = "optics",
    params = list(
      eps = eps,
      min_pts = min_pts,
      distance = distance
    )
  )
}
