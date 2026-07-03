# features_hilbert.R
# Hilbert transform and phase extraction functions.


#' Analytic Signal
#'
#' Calculates the complex analytic signal of a numeric vector or matrix
#' using the Hilbert transform.
#'
#' @param X Numeric vector, matrix, or data frame.
#' @param axis Direction in which the Hilbert transform is applied.
#'   Available options are "time" and "feature".
#'
#' @return A complex matrix with the same dimensions as the input.
#'
#' @export
analytic_signal <- function(
    X,
    axis = c("time", "feature")
) {
  
  # Check whether the required package is available.
  if (!requireNamespace("gsignal", quietly = TRUE)) {
    stop(
      "Package 'gsignal' is required for analytic_signal(). ",
      "Please install it."
    )
  }
  
  # Select the transformation direction.
  axis <- match.arg(axis)
  
  # Convert the input to a numeric matrix.
  X <- as.matrix(X)
  storage.mode(X) <- "double"
  
  # Apply the Hilbert transform across rows or columns.
  if (axis == "feature") {
    out <- t(
      gsignal::hilbert(
        t(X)
      )
    )
  } else {
    out <- gsignal::hilbert(X)
  }
  
  # Return the conjugated analytic signal.
  Conj(out)
}


#' Instantaneous Phase
#'
#' Calculates instantaneous phase from the Hilbert analytic signal.
#'
#' @param X Numeric vector, matrix, or data frame.
#' @param axis Direction in which the Hilbert transform is applied.
#'   Available options are "time" and "feature".
#'
#' @return A numeric matrix with the same dimensions as the input.
#'   Phase values are returned in radians between -pi and pi.
#'
#' @export
compute_phase <- function(
    X,
    axis = c("time", "feature")
) {
  
  # Select the transformation direction.
  axis <- match.arg(axis)
  
  # Calculate the analytic signal.
  z <- analytic_signal(
    X,
    axis = axis
  )
  
  # Extract and wrap phase values.
  wrap_to_pi(
    Arg(z)
  )
}
