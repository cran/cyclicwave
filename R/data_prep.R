# data_prep.R
# Functions for preparing data and feature matrices.


#' Thin a Dataset
#'
#' Reduces the number of rows by keeping every selected row interval.
#'
#' @param data Data frame or matrix.
#' @param step Positive integer indicating the interval between retained rows.
#'   A value of 1 keeps all rows.
#'
#' @return A data frame or matrix containing the selected rows.
#'
#' @export
thin_data <- function(data, step = 1) {
  
  # Check the row interval.
  if (step < 1) {
    stop("step must be >= 1")
  }
  
  # Select every step-th row, starting from the first row.
  indices <- seq(1, nrow(data), by = step)
  
  # Return the selected rows while preserving the data structure.
  data[indices, , drop = FALSE]
}


#' Create Labels from Quantile Groups
#'
#' Divides numeric values into groups using selected quantile cut points
#' and assigns an integer label to each value.
#'
#' @param values Numeric vector to be labelled.
#' @param probs Numeric vector containing quantile cut points between 0 and 1.
#'   The default values create three groups.
#'
#' @return An integer vector containing one group label for each value.
#'
#' @export
label_by_quantile <- function(values, probs = c(1 / 3, 2 / 3)) {
  
  # Calculate the quantile thresholds.
  q <- stats::quantile(
    values,
    probs = probs,
    na.rm = TRUE,
    type = 5
  )
  
  # Assign all observations to the first group.
  labels <- rep(1L, length(values))
  
  # Move observations above each threshold to the next group.
  for (i in seq_along(q)) {
    labels[values > q[i]] <- i + 1L
  }
  
  labels
}


#' Select Numeric Columns
#'
#' Extracts numeric columns from a data frame and returns them as a matrix.
#'
#' @param data Data frame containing numeric and non-numeric columns.
#'
#' @return A numeric matrix containing only the numeric columns.
#'
#' @export
select_numeric_columns <- function(data) {
  
  # Identify numeric columns.
  is_num <- sapply(data, is.numeric)
  
  # Return the selected columns as a matrix.
  as.matrix(data[, is_num, drop = FALSE])
}


#' Segment a Signal
#'
#' Divides a numeric signal into consecutive non-overlapping windows.
#' Values that do not complete a full window are omitted.
#'
#' @param x Numeric vector containing the signal.
#' @param window_size Positive integer defining the number of values
#'   in each window.
#'
#' @return A list of numeric vectors with equal window lengths.
#'
#' @export
segment_signal <- function(x, window_size) {
  
  # Convert the input to a numeric vector.
  x <- as.numeric(x)
  
  # Determine the number of complete windows.
  num_windows <- floor(length(x) / window_size)
  
  if (num_windows < 1) {
    stop("signal length is shorter than window_size")
  }
  
  # Create non-overlapping signal segments.
  segments <- vector("list", num_windows)
  
  for (w in seq_len(num_windows)) {
    idx <- ((w - 1) * window_size + 1):(w * window_size)
    segments[[w]] <- x[idx]
  }
  
  segments
}


#' Prepare a Feature Matrix
#'
#' Converts input features to a matrix, replaces missing values,
#' and optionally applies normalization before clustering.
#'
#' @param X Numeric matrix or data frame containing extracted features.
#' @param normalize Optional normalization method. Available options are
#'   "zscore", "range", or NULL.
#'
#' @return A numeric matrix prepared for further analysis.
#'
#' @export
prepare_features <- function(X, normalize = NULL) {
  
  # Convert the input to a matrix.
  X <- as.matrix(X)
  
  # Use the real component when complex values are supplied.
  if (is.complex(X)) {
    X <- Re(X)
  }
  
  # Replace missing values with zero.
  X[is.na(X)] <- 0
  
  # Apply normalization when requested.
  if (!is.null(normalize)) {
    X <- normalize_features(
      X,
      method = normalize
    )
  }
  
  X
}
