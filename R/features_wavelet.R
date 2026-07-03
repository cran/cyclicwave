
# features_wavelet.R
# Wavelet-based feature extraction functions.


# Daubechies-4 low-pass decomposition filter coefficients.
.LoD_db4 <- c(
  -0.0105974017849973,  0.0328830116669829,  0.0308413818359870,
  -0.1870348117188810, -0.0279837694169838,  0.6308807679295900,
  0.7148465705525420,  0.2303778133088550
)


# Create the high-pass decomposition filter from the low-pass filter.
.qmf_high_pass <- function(LoD) {
  L <- length(LoD)
  i <- seq_len(L)
  
  (-1)^(i - 1L) * LoD[L - i + 1L]
}


# Reflect indices that fall outside the signal boundaries.
.reflect_index <- function(i, n) {
  while (i < 1L || i > n) {
    if (i < 1L) {
      i <- 1L - i
    } else if (i > n) {
      i <- 2L * n - i + 1L
    }
  }
  
  i
}


# Apply a single-level Haar wavelet transform.
.wavelet_db1 <- function(x) {
  
  # Convert the input to a numeric vector.
  x <- as.numeric(x)
  
  n <- length(x)
  inv_sqrt2 <- 1 / sqrt(2)
  out_len <- ceiling(n / 2)
  
  # Initialize approximation and detail coefficients.
  cA <- numeric(out_len)
  cD <- numeric(out_len)
  
  # Process the signal in pairs.
  for (j in seq_len(out_len)) {
    i1 <- 2L * j - 1L
    i2 <- 2L * j
    
    # Reflect the final index when the signal length is odd.
    if (i2 > n) {
      i2 <- 2L * n - i2 + 1L
    }
    
    x1 <- x[i1]
    x2 <- x[i2]
    
    cA[j] <- (x1 + x2) * inv_sqrt2
    cD[j] <- (x1 - x2) * inv_sqrt2
  }
  
  list(
    cA = cA,
    cD = cD
  )
}


# Apply a single-level Daubechies-4 wavelet transform.
.wavelet_db4 <- function(x) {
  
  # Convert the input to a numeric vector.
  x <- as.numeric(x)
  
  n <- length(x)
  L <- length(.LoD_db4)
  
  # Create the high-pass decomposition filter.
  HiD <- .qmf_high_pass(.LoD_db4)
  
  # Determine the number of output coefficients.
  out_len <- floor((n + L - 1L) / 2L)
  
  cA <- numeric(out_len)
  cD <- numeric(out_len)
  
  # Apply the low-pass and high-pass filters.
  for (j in seq_len(out_len)) {
    sA <- 0
    sD <- 0
    base <- 2L * j
    
    for (k in 1L:L) {
      idx <- .reflect_index(
        base - k + 1L,
        n
      )
      
      val <- x[idx]
      
      sA <- sA + .LoD_db4[k] * val
      sD <- sD + HiD[k] * val
    }
    
    cA[j] <- sA
    cD[j] <- sD
  }
  
  list(
    cA = cA,
    cD = cD
  )
}


#' Single-Level Wavelet Transform
#'
#' Applies a single-level discrete wavelet transform to a numeric signal.
#' The function returns approximation and detail coefficients.
#'
#' @param x Numeric vector containing the signal.
#' @param wavelet Wavelet type. Available options are "db1" and "db4".
#'
#' @return A list containing the approximation coefficients in cA and
#'   the detail coefficients in cD.
#'
#' @export
wavelet_transform <- function(
    x,
    wavelet = c("db1", "db4")
) {
  
  # Select the requested wavelet type.
  wavelet <- match.arg(wavelet)
  
  # Apply the selected single-level transform.
  switch(
    wavelet,
    db1 = .wavelet_db1(x),
    db4 = .wavelet_db4(x)
  )
}


#' Multi-Level Wavelet Approximation
#'
#' Applies a multi-level discrete wavelet decomposition and reconstructs
#' the signal using only the approximation information.
#'
#' @param x Numeric vector containing the signal.
#' @param wavelet Wavelet filter name accepted by the waveslim package.
#' @param n_levels Positive integer defining the number of decomposition
#'   levels.
#'
#' @return Numeric vector containing the reconstructed approximation signal.
#'
#' @export
wavelet_approx <- function(
    x,
    wavelet = "d4",
    n_levels = 2
) {
  
  # Check whether the required package is available.
  if (!requireNamespace("waveslim", quietly = TRUE)) {
    stop(
      "Package 'waveslim' is required for wavelet_approx(). ",
      "Please install it."
    )
  }
  
  # Convert the input to a numeric vector.
  x <- as.numeric(x)
  
  # Apply the multi-level wavelet decomposition.
  wt <- waveslim::dwt(
    x,
    wf = wavelet,
    n.levels = n_levels
  )
  
  # Set all detail coefficients to zero.
  for (lvl in seq_len(n_levels)) {
    d_name <- paste0("d", lvl)
    
    wt[[d_name]] <- rep(
      0,
      length(wt[[d_name]])
    )
  }
  
  # Reconstruct the signal from approximation coefficients.
  as.numeric(
    waveslim::idwt(wt)
  )
}

