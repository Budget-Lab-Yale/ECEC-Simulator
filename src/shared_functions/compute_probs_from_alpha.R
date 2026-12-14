compute_probs_from_alpha <- function(alpha, V) {

  #----------------------------------------------------------------------------
  # Computes choice probabilities from alpha and V matrices.
  #
  # Model:
  #   p_ij = exp(alpha_ij + V_ij) / sum_k exp(alpha_ik + V_ik)
  #
  # Choice 1 is the reference choice, alpha_1 = 0. Calibration stores alpha
  # without that column (K-1 columns), and a zero column is prepended here;
  # the simulation matches alpha to its rows with the zero column already in
  # place (K columns, match_alpha_to_parent_units()), and it is used as is.
  #
  # Uses numerically stable softmax (subtract row max before exp).
  #
  # Params:
  #   - alpha (dbl matrix): n x (K-1) alpha values without the zero column for
  #       choice 1, or n x K with it
  #   - V (dbl matrix): n x K utility values
  #
  # Returns:
  #   dbl matrix: n x K choice probabilities (rows sum to 1)
  #----------------------------------------------------------------------------

  K <- ncol(V)

  # Choice 1 is the reference choice (alpha = 0). Accept either K-1 columns
  # (calibration format, auto-prepending the zero column) or K columns
  # (simulation format, where match_alpha_to_parent_units() already prepended it).
  alpha_full <- if (ncol(alpha) == K - 1L) {
    cbind(0, alpha)
  } else if (ncol(alpha) == K) {
    alpha
  } else {
    stop(sprintf('compute_probs_from_alpha: alpha has %d columns and V has %d. ', ncol(alpha), K),
         'alpha needs K-1 columns (no zero column for choice 1) or K. Check that alpha and V are for the same type.')
  }

  # Compute log-unnormalized probabilities
  log_unnorm <- alpha_full + V

  # Numerically stable softmax: subtract each row's max before exp().
  # matrixStats::rowMaxs() computes row maxima in C instead of R's slow apply().
  row_max <- matrixStats::rowMaxs(log_unnorm)
  exp_shifted <- exp(log_unnorm - row_max)
  Z <- rowSums(exp_shifted)

  # Normalize
  result <- exp_shifted / Z

  # Skip scanning the full n x K matrix for NaN/Inf when every row max is finite:
  # if max_k is finite, every shifted exp() is in [0, 1] with at least one 1,
  # so Z >= 1 and every resulting probability is guaranteed finite.
  if (!all(is.finite(row_max))) {
    bad_rows <- rowSums(!is.finite(result)) > 0
    if (any(bad_rows)) {
      n_bad <- sum(bad_rows)
      stop(sprintf('compute_probs_from_alpha: %d rows produced NaN/Inf. Check alpha and V values.', n_bad))
    }
  }

  result
}
