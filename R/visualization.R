# visualization.R
# Visualization functions for clustering analysis.


#' Plot k-Distance Graph
#'
#' Creates a sorted k-nearest-neighbor distance graph to support
#' the selection of the epsilon parameter for density-based clustering.
#'
#' @param X Numeric feature matrix. Rows represent observations and
#'   columns represent features.
#' @param k Number of nearest neighbors used in the distance calculation.
#' @param distance Distance measure. Available options are "euclidean"
#'   and "manhattan".
#'
#' @return A ggplot object containing the sorted k-distance graph.
#'
#' @export
plot_k_distance <- function(
    X,
    k = 5,
    distance = c("euclidean", "manhattan")
) {
  
  # Check whether the plotting package is available.
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plot_k_distance().")
  }
  
  # Select the distance measure.
  distance <- match.arg(distance)
  
  # Convert the input to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  n <- nrow(X)
  
  # Calculate k-nearest-neighbor distances.
  if (
    distance == "euclidean" &&
    requireNamespace("FNN", quietly = TRUE)
  ) {
    nn <- FNN::get.knn(X, k = k)
    kth_dist <- nn$nn.dist[, k]
  } else {
    kth_dist <- numeric(n)
    
    for (i in seq_len(n)) {
      diffs <- sweep(
        X,
        2,
        X[i, ],
        "-"
      )
      
      d_i <- if (distance == "euclidean") {
        sqrt(rowSums(diffs^2))
      } else {
        rowSums(abs(diffs))
      }
      
      # Remove the distance of the point to itself.
      d_i <- d_i[-i]
      
      kth_dist[i] <- sort(d_i)[k]
    }
  }
  
  # Sort distances for the graph.
  df <- data.frame(
    index = seq_along(kth_dist),
    kdist = sort(kth_dist)
  )
  
  # Create the k-distance graph.
  ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = index,
      y = kdist
    )
  ) +
    ggplot2::geom_line(
      linewidth = 0.7
    ) +
    ggplot2::labs(
      x = "Points (sorted by distance)",
      y = sprintf(
        "%d-th Nearest Neighbor Distance",
        k
      ),
      title = sprintf(
        "k-Distance Graph (k = %d, %s)",
        k,
        distance
      )
    ) +
    ggplot2::theme_minimal(
      base_size = 13
    )
}


#' Plot OPTICS Reachability
#'
#' Creates a reachability graph from an OPTICS result. Lower values
#' generally represent denser regions, while higher values may indicate
#' sparse regions or transitions between clusters.
#'
#' @param optics_result Result returned by run_optics.
#' @param log_scale Logical value indicating whether reachability values
#'   should be shown on a logarithmic scale.
#' @param epsilon Optional numeric value displayed as a horizontal
#'   reference line.
#'
#' @return A ggplot object containing the reachability graph.
#'
#' @export
plot_reachability <- function(
    optics_result,
    log_scale = FALSE,
    epsilon = NULL
) {
  
  # Check whether the plotting package is available.
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plot_reachability().")
  }
  
  # Arrange reachability values according to the OPTICS order.
  reach <- optics_result$reachability[
    optics_result$order
  ]
  
  # Replace infinite values for plotting.
  if (any(is.infinite(reach))) {
    finite_max <- max(
      reach[is.finite(reach)],
      na.rm = TRUE
    )
    
    reach[is.infinite(reach)] <- finite_max
  }
  
  # Apply logarithmic transformation when requested.
  if (log_scale) {
    reach <- log(reach + 1)
  }
  
  df <- data.frame(
    index = seq_along(reach),
    reach = reach
  )
  
  y_label <- if (log_scale) {
    "log(Reachability + 1)"
  } else {
    "Reachability Distance"
  }
  
  # Create the reachability graph.
  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = index,
      y = reach
    )
  ) +
    ggplot2::geom_line(
      linewidth = 0.7,
      color = "steelblue"
    ) +
    ggplot2::labs(
      x = "Ordered Points",
      y = y_label,
      title = "OPTICS Reachability Plot"
    ) +
    ggplot2::theme_minimal(
      base_size = 13
    )
  
  # Add an optional epsilon reference line.
  if (!is.null(epsilon)) {
    eps_y <- if (log_scale) {
      log(epsilon + 1)
    } else {
      epsilon
    }
    
    p <- p +
      ggplot2::geom_hline(
        yintercept = eps_y,
        linetype = "dashed",
        color = "red"
      ) +
      ggplot2::annotate(
        "text",
        x = nrow(df),
        y = eps_y,
        label = sprintf(
          "eps = %.3g",
          epsilon
        ),
        hjust = 1,
        vjust = -0.5,
        color = "red",
        size = 3.5
      )
  }
  
  p
}


#' Plot Clusters Using PCA
#'
#' Projects a feature matrix onto its first two principal components
#' and displays the clustering result in two dimensions.
#'
#' @param X Numeric feature matrix. Rows represent observations and
#'   columns represent features.
#' @param labels Cluster label assigned to each observation.
#' @param noise_label Label used for noise observations. Default is 0.
#'
#' @return A ggplot object containing the two-dimensional cluster graph.
#'
#' @export
plot_clusters_pca <- function(
    X,
    labels,
    noise_label = 0
) {
  
  # Check whether the plotting package is available.
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required for plot_clusters_pca().")
  }
  
  # Convert the feature data to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  # Project observations onto the first two principal components.
  pcs <- stats::prcomp(
    X,
    center = TRUE,
    scale. = FALSE
  )$x[, 1:2, drop = FALSE]
  
  # Prepare plotting data.
  df <- data.frame(
    PC1 = pcs[, 1],
    PC2 = pcs[, 2],
    cluster = factor(labels)
  )
  
  # Separate noise observations from clustered observations.
  noise_df <- df[
    labels == noise_label,
    ,
    drop = FALSE
  ]
  
  cluster_df <- df[
    labels != noise_label,
    ,
    drop = FALSE
  ]
  
  p <- ggplot2::ggplot(
    mapping = ggplot2::aes(
      x = PC1,
      y = PC2
    )
  )
  
  # Add noise observations.
  if (nrow(noise_df) > 0) {
    p <- p +
      ggplot2::geom_point(
        data = noise_df,
        color = "grey70",
        alpha = 0.4,
        size = 1.2
      )
  }
  
  # Add clustered observations.
  if (nrow(cluster_df) > 0) {
    p <- p +
      ggplot2::geom_point(
        data = cluster_df,
        ggplot2::aes(
          color = cluster
        ),
        alpha = 0.8,
        size = 1.4
      )
  }
  
  p +
    ggplot2::labs(
      x = "PC1",
      y = "PC2",
      title = "Cluster Visualization (PCA Projection)",
      color = "Cluster"
    ) +
    ggplot2::theme_minimal(
      base_size = 13
    )
}


# Declare variable names used in ggplot expressions.
utils::globalVariables(
  c(
    "PC1",
    "PC2",
    "cluster",
    "index",
    "kdist",
    "reach"
  )
)
