# utils.R
# General utility functions used across the package.

#' Wrap Angles
#'
#' Converts angular values to the standard interval from -pi to pi.
#'
#' @param x Numeric vector or matrix containing angles in radians.
#'
#' @return Values with the same dimensions as the input, wrapped to
#'   the interval from -pi inclusive to pi exclusive.
#'
#' @export
wrap_to_pi <- function(x) {
  
  # Shift angular values into the standard interval.
  ((x + pi) %% (2 * pi)) - pi
}


#' Find an Elbow Point
#'
#' Finds the point with the largest perpendicular distance from the line
#' connecting the first and last values of a sorted sequence.
#'
#' @param values Numeric vector sorted in ascending order.
#'
#' @return Integer index of the detected elbow point.
#'
#' @export
find_elbow <- function(values) {
  
  # Convert the input to a numeric vector.
  values <- as.numeric(values)
  n <- length(values)
  
  # Return the final index when fewer than three values are available.
  if (n < 3) {
    return(n)
  }
  
  # Define the line between the first and last points.
  first_point <- c(1, values[1])
  last_point <- c(n, values[n])
  
  line_vec <- last_point - first_point
  line_vec <- line_vec / sqrt(sum(line_vec^2))
  
  # Calculate the position of each point relative to the first point.
  all_idx <- seq_len(n)
  
  vec_from_first <- cbind(
    all_idx - first_point[1],
    values - first_point[2]
  )
  
  # Calculate perpendicular distances from the reference line.
  scalar_proj <- as.numeric(
    vec_from_first %*% line_vec
  )
  
  proj <- outer(
    scalar_proj,
    line_vec
  )
  
  perp_dist <- sqrt(
    rowSums((vec_from_first - proj)^2)
  )
  
  # Return the point with the greatest distance from the line.
  which.max(perp_dist)
}


#' Normalize Feature Columns
#'
#' Normalizes each feature column using z-score or range scaling.
#'
#' @param X Numeric matrix or data frame. Rows represent observations and
#'   columns represent features.
#' @param method Normalization method. Available options are "zscore"
#'   and "range".
#'
#' @return Numeric matrix with the same dimensions as the input.
#'
#' @export
normalize_features <- function(
    X,
    method = c("zscore", "range")
) {
  
  # Select the normalization method.
  method <- match.arg(method)
  
  # Convert the input to a matrix.
  X <- as.matrix(X)
  
  # Center each column and divide by its standard deviation.
  if (method == "zscore") {
    return(
      scale(
        X,
        center = TRUE,
        scale = TRUE
      )
    )
  }
  
  # Calculate the minimum and maximum of each column.
  col_min <- apply(
    X,
    2,
    min,
    na.rm = TRUE
  )
  
  col_max <- apply(
    X,
    2,
    max,
    na.rm = TRUE
  )
  
  col_range <- col_max - col_min
  
  # Prevent division by zero for constant columns.
  col_range[col_range == 0] <- 1
  
  # Rescale each column between zero and one.
  out <- sweep(
    X,
    2,
    col_min,
    "-"
  )
  
  out <- sweep(
    out,
    2,
    col_range,
    "/"
  )
  
  out
}


#' Flatten Data with Group Labels
#'
#' Converts a wide matrix into a single value vector and creates a matching
#' group label for each original column.
#'
#' @param X Numeric matrix. Rows represent observations and columns represent
#'   groups or zones.
#'
#' @return A list containing the flattened values and their corresponding
#'   group labels.
#'
#' @export
flatten_with_zones <- function(X) {
  
  # Convert the input to a matrix.
  X <- as.matrix(X)
  
  num_samples <- nrow(X)
  num_zones <- ncol(X)
  
  # Flatten the matrix column by column.
  values <- as.vector(X)
  
  # Create the matching column or zone labels.
  zones <- rep(
    seq_len(num_zones),
    each = num_samples
  )
  
  list(
    values = values,
    zones = zones
  )
}
