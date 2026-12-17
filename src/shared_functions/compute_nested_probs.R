#------------------------------------------------------------------------------
# compute_nested_probs.R
#
# Choice probabilities of the nested logit in the calibration redesign
# (docs/calibration_redesign_memo.md, Part 2): nests are the primary
# caregiver's employment states e in {none, pt, ft}, one dissimilarity
# parameter lambda for all families.
#
#   P(c | e) = exp(U_{e,c} / lambda) / sum_c' exp(U_{e,c'} / lambda)
#   I_e      = log sum_c exp(U_{e,c} / lambda)          (inclusive value)
#   P(e)     = exp(a_e + lambda I_e) / sum_e' exp(a_e' + lambda I_e')
#
# U_{e,c} is the care-and-budget part of utility of joint choice (e, c):
# care preferences, sibling concordance, and V = beta u(net income). a_e is
# the employment preference (alpha^E plus any targeting shift; a_none = 0).
# For families with m >= 3 under-5 children (pseudofamily pair rows), the
# employment choice is made once per family on I_{f,e} = (1/(m-1)) sum over
# the family's pairs of I_{p,e}; each pair then chooses care within the nest.
# Units with a pinned employment state (caregiver units) have P(e) = 1 on it.
#
# Called from: 2a (calibration inner loop), 3c (demand at given prices)
#------------------------------------------------------------------------------



compute_nested_probs <- function(U, a_emp, lambda, employment_choices,
                                 family_id = NULL, m = NULL, fixed_emp = NULL) {

  #----------------------------------------------------------------------------
  # Nested-logit probabilities of every joint (employment, care) choice.
  #
  # Params:
  #   - U (dbl matrix): n_rows x n_choices care-and-budget utility U_{e,c},
  #       columns in get_choice_catalog() order
  #   - a_emp (dbl matrix): n_rows x 3 employment preferences, columns
  #       none, pt, ft (none = 0 by normalization); a family's rows must
  #       carry the same values
  #   - lambda (dbl): nest dissimilarity parameter, in (0, 1]
  #   - employment_choices (chr vec): catalog$employment_choice, length
  #       n_choices
  #   - family_id (vec): real-family id of each row, or NULL when every row is
  #       its own family
  #   - m (int vec): under-5 children in each row's real family (m >= 3 rows
  #       are pairs whose family averages I over pairs with weight 1/(m-1));
  #       NULL = treat every row as its own family
  #   - fixed_emp (chr vec): pinned employment state per row ('none', 'pt',
  #       'ft') or NA for a free choice; NULL = all free
  #
  # Returns: (list) p (n_rows x n_choices probabilities, rows sum to 1),
  #   p_emp (n_rows x 3 employment probabilities), p_care_given_emp
  #   (n_rows x n_choices), I (n_rows x 3 pair-level inclusive values),
  #   I_family (n_rows x 3 inclusive values used for the employment choice)
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  stopifnot(is.matrix(U), ncol(U) == length(employment_choices),
            is.matrix(a_emp), ncol(a_emp) == 3, nrow(a_emp) == nrow(U),
            length(lambda) == 1, lambda > 0, lambda <= 1)
  n <- nrow(U)

  # Within-nest logit and inclusive values (log-sum-exp, stabilized)
  p_care <- matrix(0, n, ncol(U))
  I <- matrix(NA_real_, n, 3, dimnames = list(NULL, states))
  for (k in seq_along(states)) {
    cols <- which(employment_choices == states[k])
    z <- U[, cols, drop = FALSE] / lambda
    zmax <- matrixStats::rowMaxs(z)
    ez <- exp(z - zmax)
    s <- rowSums(ez)
    p_care[, cols] <- ez / s
    I[, k] <- zmax + log(s)
  }

  # Inclusive values for the employment choice: averaged over a family's
  # pairs (exact when utility is additive across children)
  I_family <- I
  if (!is.null(family_id) && !is.null(m)) {
    big <- which(m >= 3)
    if (length(big) > 0) {
      fam <- as.character(family_id[big])
      sums <- rowsum(I[big, , drop = FALSE], fam, reorder = FALSE)
      I_family[big, ] <- sums[fam, , drop = FALSE] / (m[big] - 1)
    }
  }

  # Employment probabilities
  v <- a_emp + lambda * I_family
  vmax <- matrixStats::rowMaxs(v)
  ev <- exp(v - vmax)
  p_emp <- ev / rowSums(ev)
  colnames(p_emp) <- states

  if (!is.null(fixed_emp)) {
    pinned <- which(!is.na(fixed_emp))
    if (length(pinned) > 0) {
      stopifnot(all(fixed_emp[pinned] %in% states))
      p_emp[pinned, ] <- 0
      p_emp[cbind(pinned, match(fixed_emp[pinned], states))] <- 1
    }
  }

  # Joint probabilities
  p <- p_care * unname(p_emp[, match(employment_choices, states), drop = FALSE])

  list(p = p, p_emp = p_emp, p_care_given_emp = p_care, I = I, I_family = I_family)
}
