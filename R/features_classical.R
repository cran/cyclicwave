# features_classical.R
# Classical statistical features for numeric signals.


#' Rolling Statistics
#'
#' Calculates moving summary statistics for each column of a numeric signal.
#' The window is centered on each observation and becomes shorter near the
#' beginning and end of the signal.
#'
#' @param X Numeric vector, matrix, or data frame. Rows represent observations
#'   and columns represent signals.
#' @param window_size Positive integer defining the moving window length.
#' @param stats Character vector containing the statistics to calculate.
#'   Available options are "mean", "sd", "max", and "min".
#'
#' @return A named list containing one numeric matrix for each selected
#'   statistic.
#'
#' @export
rolling_stats <- function(
    X,
    window_size = 10,
    stats = c("mean", "sd", "max", "min")
) {
  
  # Convert the input to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  n <- nrow(X)
  m <- ncol(X)
  
  # Define the number of values before and after each observation.
  before <- ceiling((window_size - 1L) / 2L)
  after <- floor((window_size - 1L) / 2L)
  
  # Create one output matrix for each selected statistic.
  out <- list()
  
  for (s in stats) {
    out[[s]] <- matrix(
      NA_real_,
      nrow = n,
      ncol = m
    )
  }
  
  # Define the available summary functions.
  fn_map <- list(
    mean = function(v) mean(v, na.rm = TRUE),
    sd = function(v) stats::sd(v, na.rm = TRUE),
    max = function(v) max(v, na.rm = TRUE),
    min = function(v) min(v, na.rm = TRUE)
  )
  
  # Calculate rolling statistics for each signal column.
  for (j in seq_len(m)) {
    x_col <- X[, j]
    
    for (i in seq_len(n)) {
      L <- max(1L, i - before)
      R <- min(n, i + after)
      
      window_vals <- x_col[L:R]
      
      for (s in stats) {
        out[[s]][i, j] <- fn_map[[s]](window_vals)
      }
    }
  }
  
  out
}


#' First Differences
#'
#' Calculates the difference between consecutive observations in each column.
#' A row of zeros is added at the beginning so that the output has the same
#' number of rows as the input.
#'
#' @param X Numeric vector, matrix, or data frame.
#'
#' @return A numeric matrix containing first differences.
#'
#' @export
first_difference <- function(X) {
  
  # Convert the input to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  # Create the leading zero row.
  zero_row <- matrix(
    0,
    nrow = 1,
    ncol = ncol(X)
  )
  
  # Calculate column-wise differences and preserve the original row count.
  rbind(
    zero_row,
    apply(X, 2, diff)
  )
}


#' Window Summary Statistics
#'
#' Divides a numeric signal into consecutive non-overlapping windows and
#' calculates selected summary statistics for each window.
#'
#' @param x Numeric vector containing the signal.
#' @param window_size Positive integer defining the number of observations
#'   in each window.
#' @param stats Character vector containing the statistics to calculate.
#'   Available options are "mean", "sd", "skewness", "kurtosis", "range",
#'   and "energy".
#'
#' @return A numeric matrix in which rows represent windows and columns
#'   represent the selected statistics.
#'
#' @export
window_moments <- function(
    x,
    window_size = 4,
    stats = c("mean", "sd", "skewness", "kurtosis")
) {
  
  # Check whether the required package is available.
  if (!requireNamespace("e1071", quietly = TRUE)) {
    stop(
      "Package 'e1071' is required for skewness/kurtosis. ",
      "Please install it."
    )
  }
  
  # Divide the signal into non-overlapping windows.
  segments <- segment_signal(
    x,
    window_size
  )
  
  num_windows <- length(segments)
  
  # Define the available feature functions.
  fn_map <- list(
    mean = function(v) mean(v),
    sd = function(v) stats::sd(v),
    skewness = function(v) e1071::skewness(v, type = 1),
    kurtosis = function(v) e1071::kurtosis(v, type = 1) + 3,
    range = function(v) max(v) - min(v),
    energy = function(v) sum(v^2)
  )
  
  # Create the output feature matrix.
  out <- matrix(
    NA_real_,
    nrow = num_windows,
    ncol = length(stats)
  )
  
  colnames(out) <- stats
  
  # Calculate the selected statistics for each window.
  for (w in seq_len(num_windows)) {
    seg <- segments[[w]]
    
    for (s in stats) {
      out[w, s] <- fn_map[[s]](seg)
    }
  }
  
  out
}
