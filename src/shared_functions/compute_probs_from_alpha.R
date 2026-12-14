compute_probs_from_alpha <- function(alpha, V, includes_ref_col = FALSE) {

  #----------------------------------------------------------------------------
  # Computes choice probabilities from alpha and V matrices.
  #
  # Model:
  #   p_ij = exp(alpha_ij + V_ij) / sum_k exp(alpha_ik + V_ik)
  #
  # Alpha matrix is stored with K-1 columns (alpha_1 = 0 for normalization).
  # By default this function prepends a zero column to reconstruct the full
  # alpha matrix. A caller that already holds the full matrix (zero column
  # included) passes includes_ref_col = TRUE.
  #
  # Uses numerically stable softmax (subtract row max before exp).
  #
  # Params:
  #   - alpha (dbl matrix): n x (K-1) normalized alpha values (alpha_1 = 0),
  #       or n x K with the zero column first when includes_ref_col = TRUE
  #   - V (dbl matrix): n x K utility values
  #   - includes_ref_col (lgl): TRUE when alpha already has the leading zero
  #       column for choice 1
  #
  # Returns:
  #   dbl matrix: n x K choice probabilities (rows sum to 1)
  #----------------------------------------------------------------------------

  n <- nrow(alpha)
  K <- ncol(V)

  # Prepend zero column for alpha_1 (normalization), unless already there
  alpha_full <- if (includes_ref_col) alpha else cbind(0, alpha)

  # Compute log-unnormalized probabilities
  log_unnorm <- alpha_full + V

  # Numerically stable softmax: subtract row max before exp. matrixStats
  # gives the same row maxima (including NA, NaN, and Inf) several times
  # faster than apply(); fall back to apply() when it is not installed
  row_max <- if (requireNamespace('matrixStats', quietly = TRUE)) {
    matrixStats::rowMaxs(log_unnorm)
  } else {
    apply(log_unnorm, 1, max)
  }
  exp_shifted <- exp(log_unnorm - row_max)
  Z <- rowSums(exp_shifted)

  # Normalize
  result <- exp_shifted / Z

  # Validate result. A row can only produce NaN/Inf when its maximum is not
  # finite: with a finite maximum every exp() of a shifted value lies in [0, 1], one
  # of them equals 1, and the row sum lies in [1, K]. So the full scan of the
  # result is needed only when some row maximum is not finite
  if (!all(is.finite(row_max))) {
    bad_rows <- rowSums(!is.finite(result)) > 0
    if (any(bad_rows)) {
      n_bad <- sum(bad_rows)
      stop(sprintf('compute_probs_from_alpha: %d rows produced NaN/Inf. Check alpha and V values.', n_bad))
    }
  }

  result
}
