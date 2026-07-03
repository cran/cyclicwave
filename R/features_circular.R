# features_circular.R
# Circular statistics, phase features, and circular distance measures.


#' Circular Mean
#'
#' Calculates the weighted or unweighted mean direction of angular values.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Optional numeric vector containing observation weights.
#'
#' @return Mean direction in radians between -pi and pi.
#'
#' @export
circ_mean <- function(theta, weights = NULL) {
  
  # Convert angles to a numeric vector.
  theta <- as.numeric(theta)
  
  # Use equal weights when no weights are supplied.
  if (is.null(weights)) {
    weights <- rep(1, length(theta))
  }
  
  # Normalize the weights.
  weights <- as.numeric(weights) / sum(weights)
  
  # Calculate the weighted cosine and sine components.
  C <- sum(weights * cos(theta))
  S <- sum(weights * sin(theta))
  
  # Return the mean direction.
  atan2(S, C)
}


#' Mean Resultant Length
#'
#' Measures the concentration of angular values around their mean direction.
#' Values close to 1 indicate strong concentration, while values close to
#' 0 indicate greater angular dispersion.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Optional numeric vector containing observation weights.
#'
#' @return Numeric value between 0 and 1.
#'
#' @export
circ_r <- function(theta, weights = NULL) {
  
  # Convert angles to a numeric vector.
  theta <- as.numeric(theta)
  
  # Use equal weights when no weights are supplied.
  if (is.null(weights)) {
    weights <- rep(1, length(theta))
  }
  
  # Normalize the weights.
  weights <- as.numeric(weights) / sum(weights)
  
  # Calculate the weighted cosine and sine components.
  C <- sum(weights * cos(theta))
  S <- sum(weights * sin(theta))
  
  # Return the resultant length.
  sqrt(C^2 + S^2)
}


#' Circular Variance
#'
#' Measures angular dispersion using the mean resultant length.
#' Values close to 0 indicate low dispersion, while values close to
#' 1 indicate high dispersion.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Optional numeric vector containing observation weights.
#'
#' @return Numeric value between 0 and 1.
#'
#' @export
circ_var <- function(theta, weights = NULL) {
  
  # Calculate circular variance from the resultant length.
  1 - circ_r(theta, weights)
}


#' Circular Standard Deviation
#'
#' Calculates circular standard deviation from the mean resultant length.
#' Larger values indicate greater angular dispersion.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Optional numeric vector containing observation weights.
#'
#' @return Non-negative numeric value.
#'
#' @export
circ_std <- function(theta, weights = NULL) {
  
  # Calculate the mean resultant length.
  R <- circ_r(theta, weights)
  
  # Convert the resultant length to circular standard deviation.
  sqrt(-2 * log(R))
}


# Calculate the shortest signed angular difference.
# Internal helper function.
.circ_dist <- function(a, b) {
  wrap_to_pi(a - b)
}


#' Extract Circular Features
#'
#' Extracts row-based circular features from a phase matrix. Each row is
#' treated as one observation and each column as one phase value.
#'
#' @param phase Numeric matrix containing phase values in radians.
#'
#' @return Numeric matrix containing mean phase, chord-based phase
#'   difference, and circular correlation distance for each row.
#'
#' @export
extract_circular_features <- function(phase) {
  
  # Convert input to a matrix and wrap phases to the standard interval.
  phase <- as.matrix(phase)
  phase <- wrap_to_pi(phase)
  
  n_obs <- nrow(phase)
  
  # Initialize feature vectors.
  mean_phase <- numeric(n_obs)
  chord_phase <- numeric(n_obs)
  circ_corr_dist <- numeric(n_obs)
  
  # Calculate circular features for each observation.
  for (i in seq_len(n_obs)) {
    row_phase <- phase[i, ]
    
    # Calculate the mean phase of the current observation.
    mean_phase[i] <- circ_mean(row_phase)
    
    # Calculate the average chord-based difference from the mean phase.
    diffs <- .circ_dist(row_phase, mean_phase[i])
    chord_phase[i] <- mean(2 * sin(diffs / 2))
    
    # Use all other observations as a reference phase pattern.
    others <- phase[-i, , drop = FALSE]
    mean_ref <- wrap_to_pi(colMeans(others))
    
    xi_bar <- circ_mean(row_phase)
    yi_bar <- circ_mean(mean_ref)
    
    # Calculate a circular correlation between the observation and reference.
    dx <- sin(.circ_dist(row_phase, xi_bar))
    dy <- sin(.circ_dist(mean_ref, yi_bar))
    
    num <- sum(dx * dy)
    den <- sqrt(sum(dx^2) * sum(dy^2))
    
    rho <- if (den != 0) {
      num / den
    } else {
      0
    }
    
    # Convert correlation strength to a distance-like value.
    circ_corr_dist[i] <- 1 - abs(rho)
  }
  
  # Return the extracted feature matrix.
  cbind(
    mean_phase = mean_phase,
    chord_phase = chord_phase,
    circ_corr_dist = circ_corr_dist
  )
}


#' Mardia Kurtosis
#'
#' Calculates a weighted multivariate kurtosis measure after representing
#' angular values as points on the unit circle.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Numeric vector containing observation weights.
#'
#' @return Numeric kurtosis value.
#'
#' @export
mardia_kurtosis <- function(theta, weights) {
  
  # Check whether the required package is available.
  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Package 'MASS' is required for mardia_kurtosis().")
  }
  
  # Convert inputs and normalize the weights.
  theta <- as.numeric(theta)
  weights <- as.numeric(weights) / sum(weights)
  
  # Represent angles using unit-circle coordinates.
  x <- cos(theta)
  y <- sin(theta)
  
  # Calculate the weighted center.
  mu_x <- sum(weights * x)
  mu_y <- sum(weights * y)
  
  diff_mat <- cbind(
    x - mu_x,
    y - mu_y
  )
  
  # Calculate the weighted covariance matrix.
  S <- matrix(0, 2, 2)
  
  for (i in seq_along(theta)) {
    v <- diff_mat[i, ]
    S <- S + weights[i] * tcrossprod(v)
  }
  
  # Use a generalized inverse when the covariance matrix is singular.
  Sinv <- MASS::ginv(S)
  
  # Calculate the squared multivariate distances.
  quad_vals <- numeric(length(theta))
  
  for (i in seq_along(theta)) {
    v <- diff_mat[i, ]
    quad_vals[i] <- as.numeric(
      t(v) %*% Sinv %*% v
    )
  }
  
  # Return the average squared distance value.
  mean(quad_vals^2)
}


#' M Statistic
#'
#' Calculates a leave-one-out circular statistic that measures how strongly
#' one angular observation affects the mean resultant length.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Numeric vector containing observation weights.
#'
#' @return Maximum M statistic across all observations.
#'
#' @export
M_statistic <- function(theta, weights) {
  
  # Convert inputs to numeric vectors.
  theta <- as.numeric(theta)
  weights <- as.numeric(weights)
  
  n <- length(theta)
  
  # Calculate the resultant length using all observations.
  R <- circ_r(theta, weights)
  
  # Recalculate the resultant length after removing each observation.
  m_vals <- numeric(n)
  
  for (i in seq_len(n)) {
    R_i <- circ_r(
      theta[-i],
      weights[-i]
    )
    
    m_vals[i] <- (R_i - R + 1) / (n - R)
  }
  
  # Return the largest observation-level value.
  max(m_vals)
}


#' A Statistic
#'
#' Calculates an observation-level circular distance measure based on
#' pairwise cosine differences.
#'
#' @param theta Numeric vector containing angles in radians.
#'
#' @return Maximum normalized distance value.
#'
#' @export
a_statistic <- function(theta) {
  
  # Convert angles to a numeric vector.
  theta <- as.numeric(theta)
  n <- length(theta)
  
  D <- numeric(n)
  
  # Calculate the total cosine distance for each observation.
  for (j in seq_len(n)) {
    s <- 0
    
    for (i in seq_len(n)) {
      if (i != j) {
        s <- s + (1 - cos(theta[i] - theta[j]))
      }
    }
    
    D[j] <- s
  }
  
  # Return the largest normalized value.
  max(D / (2 * (n - 1)))
}


#' A-Star Statistic
#'
#' Calculates an observation-level circular distance measure using the
#' shortest angular separation between pairs of angles.
#'
#' @param theta Numeric vector containing angles in radians.
#'
#' @return Maximum normalized angular distance value.
#'
#' @export
a_star_statistic <- function(theta) {
  
  # Convert angles to a numeric vector.
  theta <- as.numeric(theta)
  n <- length(theta)
  
  D <- numeric(n)
  
  # Calculate the total angular distance for each observation.
  for (j in seq_len(n)) {
    s <- 0
    
    for (i in seq_len(n)) {
      if (i != j) {
        d <- pi - abs(pi - abs(theta[i] - theta[j]))
        s <- s + d
      }
    }
    
    D[j] <- s
  }
  
  # Return the largest normalized value.
  max(D / (2 * (n - 1)))
}


#' Chord Length Statistic
#'
#' Calculates an observation-level distance measure using chord lengths
#' between angular values on the unit circle.
#'
#' @param theta Numeric vector containing angles in radians.
#'
#' @return Maximum normalized chord-length value.
#'
#' @export
chord_length <- function(theta) {
  
  # Convert angles to a numeric vector.
  theta <- as.numeric(theta)
  n <- length(theta)
  
  S <- numeric(n)
  
  # Calculate total chord length for each observation.
  for (j in seq_len(n)) {
    s <- 0
    
    for (i in seq_len(n)) {
      if (i != j) {
        d <- pi - abs(pi - abs(theta[i] - theta[j]))
        s <- s + 2 * sin(d / 2)
      }
    }
    
    S[j] <- s
  }
  
  # Return the largest normalized value.
  max(S / (2 * (n - 1)))
}


#' Calculate Circular Distance Measures
#'
#' Calculates one or more circular statistics for the same angular vector.
#'
#' @param theta Numeric vector containing angles in radians.
#' @param weights Optional numeric vector containing observation weights.
#'   Weights are required for Mardia kurtosis and the M statistic.
#' @param measures Character vector containing the names of the measures
#'   to calculate.
#'
#' @return Named numeric vector containing the selected measure values.
#'
#' @export
circular_distance_measures <- function(
    theta,
    weights = NULL,
    measures = c(
      "mardia_kurtosis",
      "M_statistic",
      "a_statistic",
      "a_star_statistic",
      "chord_length"
    )
) {
  
  # Check the requested measure names.
  measures <- match.arg(
    measures,
    several.ok = TRUE
  )
  
  # Check whether weights are available for weighted measures.
  if (
    is.null(weights) &&
    any(c("mardia_kurtosis", "M_statistic") %in% measures)
  ) {
    stop(
      "weights must be provided for mardia_kurtosis or M_statistic"
    )
  }
  
  # Initialize the output vector.
  out <- numeric(length(measures))
  names(out) <- measures
  
  # Calculate each selected measure.
  for (m in measures) {
    out[m] <- switch(
      m,
      mardia_kurtosis = mardia_kurtosis(theta, weights),
      M_statistic = M_statistic(theta, weights),
      a_statistic = a_statistic(theta),
      a_star_statistic = a_star_statistic(theta),
      chord_length = chord_length(theta)
    )
  }
  
  out
}
