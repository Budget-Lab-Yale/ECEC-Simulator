#------------------------------------------------------------------------------
# draw_nested_choices.R
#
# Discrete choices under the nested logit of the calibration redesign
# (docs/calibration_redesign_memo.md, Part 4), with Cardell's construction
# of the shocks: eps_{e,c} = eta_e + lambda nu_{e,c}, nu iid Gumbel and
# eta_e = lambda log S_e, S_e positive lambda-stable (Kanter's formula).
# The joint shock then has the nested-logit GEV distribution, so the argmax
# reproduces compute_nested_probs() exactly, and every draw is a fixed
# function of the same shocks in every scenario.
#
# The care shocks nu are streamed one choice column at a time in catalog
# order, as v2-dev's flat-logit draw loop does (same RNG use, so lambda = 1
# reproduces it for families with 1 or 2 children). The nest shocks eta come
# from a separate seeded stream.
#
# Families with m >= 3 under-5 children (pair rows): one employment draw per
# family and draw, from the realized excess of each pair's best care option
# in each nest, G_{p,e} = max_c (U_{p,e,c}/lambda + nu_{p,e,c}) - I_{p,e}
# (standard Gumbel, independent of which option wins, iid across pairs),
# combined into a family term G_{f,e} that is again standard Gumbel:
#   - 'average' (default): G_{f,e} = -log(-log F_K(mean_p G_{p,e})), F_K the
#     tabulated CDF of the mean of K iid standard Gumbels
#     (gumbel_mean_to_gumbel(); K = choose(m, 2)), so every pair counts
#     equally;
#   - 'max': G_{f,e} = max_p G_{p,e} - log K (the luckiest pair; the rule
#     before Dec 2026, kept for comparison).
# Employment maximizes a_e + lambda I_{f,e} + eta_{f,e} + lambda G_{f,e};
# each pair then takes its own best care option in that nest. Both rules give
# the same employment probabilities; they differ only in which pairs' care
# shocks drive the family's employment draw. Families with m <= 2 are
# unaffected by the rule.
#
# Called from: 3c (collapse to discrete choices)
#------------------------------------------------------------------------------



draw_stable_eta <- function(n, lambda) {

  #----------------------------------------------------------------------------
  # Draws eta = lambda log S, S positive lambda-stable with Laplace transform
  # E[exp(-t S)] = exp(-t^lambda), by Kanter's formula
  #   S = sin(lambda U) / sin(U)^(1/lambda) * (sin((1-lambda) U) / E)^((1-lambda)/lambda)
  # with U ~ Uniform(0, pi), E ~ Exponential(1). Then eta + lambda nu is
  # standard Gumbel for nu standard Gumbel independent of eta. lambda = 1
  # gives eta = 0.
  #
  # Params:
  #   - n (int): number of draws
  #   - lambda (dbl): nest dissimilarity parameter, in (0, 1]
  #
  # Returns: (dbl vec) n draws of eta
  #----------------------------------------------------------------------------

  u <- runif(n, 0, pi)
  e <- rexp(n)
  if (lambda >= 1) return(rep(0, n))
  log_s <- log(sin(lambda * u)) - log(sin(u)) / lambda +
    ((1 - lambda) / lambda) * (log(sin((1 - lambda) * u)) - log(e))
  lambda * log_s
}



combine_pair_excess <- function(G, key, K, pair_rule = 'average') {

  #----------------------------------------------------------------------------
  # Combines the pairs' realized excesses G_{p,e} into one standard Gumbel
  # family term G_{f,e} per (family, draw) and nest.
  #
  # Params:
  #   - G (dbl matrix): pair rows x nests of realized excesses (iid standard
  #       Gumbel across the pairs of a family)
  #   - key (chr vec): (family, draw) id of each row
  #   - K (int vec): number of pairs in each row's family, choose(m, 2); must
  #       equal the number of rows sharing the key
  #   - pair_rule (chr): 'average' (Gumbel quantile of F_K at the pair mean)
  #       or 'max' (max over pairs minus log K)
  #
  # Returns: (dbl matrix) G_{f,e} broadcast to the rows of G
  #----------------------------------------------------------------------------

  n_rows <- rowsum(rep(1, length(key)), key)[key, 1]
  if (any(n_rows != K)) {
    bad <- unique(key[n_rows != K])
    stop('draw_nested_choices(): ', length(bad), ' (family, draw) groups do not ',
         'have choose(m, 2) pair rows (e.g. ', bad[1], '). Check that sampling keeps ',
         'all pairs of a family together.')
  }
  if (pair_rule == 'max') {
    G_max <- apply(G, 2, function(g) tapply(g, key, max))
    G_max <- matrix(G_max, ncol = ncol(G))
    rownames(G_max) <- sort(unique(key))
    return(G_max[key, , drop = FALSE] - log(K))
  }
  G_mean <- rowsum(G, key)[key, , drop = FALSE] / K
  out <- apply(G_mean, 2, gumbel_mean_to_gumbel, K = K)
  matrix(out, ncol = ncol(G))
}



draw_nested_choices <- function(U, a_emp, lambda, I, employment_choices, unit_row,
                                family_draw = NULL, m = NULL, fixed_emp = NULL,
                                eta_seed, pair_rule = 'average') {

  #----------------------------------------------------------------------------
  # Draws one joint (employment, care) choice per draw row.
  #
  # Params:
  #   - U (dbl matrix): n_units x n_choices care-and-budget utility U_{e,c}
  #   - a_emp (dbl matrix): n_units x 3 employment preferences (none, pt, ft)
  #   - lambda (dbl): nest dissimilarity parameter, in (0, 1]
  #   - I (dbl matrix): n_units x 3 pair-level inclusive values
  #       (compute_nested_probs()$I)
  #   - employment_choices (chr vec): catalog$employment_choice
  #   - unit_row (int vec): unit (row of U) of each draw row; draw rows must
  #       be in a fixed order across scenarios
  #   - family_draw (vec): id of (real family, draw) for each draw row, or
  #       NULL when every draw row chooses employment on its own (1-2 child
  #       units)
  #   - m (int vec): under-5 children in each unit's real family (per unit)
  #   - fixed_emp (chr vec): pinned employment state per unit, or NA
  #   - eta_seed (int): seed of the nest-shock stream (the care shocks use the
  #       caller's RNG state, as the flat-logit loop did)
  #   - pair_rule (chr): family term for m >= 3, 'average' (default) or 'max'
  #       (see combine_pair_excess())
  #
  # Returns: (int vec) chosen column of U for each draw row
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  n_total <- length(unit_row)
  emp_idx <- match(employment_choices, states)
  stopifnot(!anyNA(emp_idx))
  stopifnot(pair_rule %in% c('average', 'max'))

  # Care shocks, streamed by choice column: best option and value per nest
  best_val <- matrix(-Inf, n_total, 3)
  best_col <- matrix(0L, n_total, 3)
  for (col_j in seq_len(ncol(U))) {
    nu_j <- -log(-log(runif(n_total)))
    k <- emp_idx[col_j]
    val <- U[unit_row, col_j] / lambda + nu_j
    better <- which(val > best_val[, k])
    if (length(better) > 0L) {
      best_val[better, k] <- val[better]
      best_col[better, k] <- col_j
    }
  }

  # Realized excess over the inclusive value: standard Gumbel per nest
  G <- best_val - I[unit_row, , drop = FALSE]

  # Families with m >= 3: one employment draw per (family, draw)
  I_emp <- I[unit_row, , drop = FALSE]
  fam_key <- seq_len(n_total)
  if (!is.null(family_draw) && !is.null(m)) {
    m_row <- m[unit_row]
    big <- which(m_row >= 3)
    if (length(big) > 0) {
      key <- as.character(family_draw[big])
      K <- choose(m_row[big], 2)
      G[big, ] <- combine_pair_excess(G[big, , drop = FALSE], key, K, pair_rule)
      I_sum <- rowsum(I_emp[big, , drop = FALSE], key)
      I_emp[big, ] <- I_sum[key, , drop = FALSE] / (m_row[big] - 1)
      fam_key[big] <- n_total + match(key, unique(key))
    }
  }

  # Nest shocks eta: one per (family, draw) and nest, from their own stream
  old_seed <- if (exists('.Random.seed', envir = globalenv())) get('.Random.seed', envir = globalenv()) else NULL
  set.seed(eta_seed)
  fam_ids <- unique(fam_key)
  eta <- matrix(draw_stable_eta(3 * length(fam_ids), lambda), ncol = 3)
  if (is.null(old_seed)) rm('.Random.seed', envir = globalenv()) else assign('.Random.seed', old_seed, envir = globalenv())
  eta_row <- eta[match(fam_key, fam_ids), , drop = FALSE]

  # Employment, then the best care option within the chosen nest
  w <- a_emp[unit_row, , drop = FALSE] + lambda * I_emp + eta_row + lambda * G
  if (!is.null(fixed_emp)) {
    pinned <- which(!is.na(fixed_emp[unit_row]))
    if (length(pinned) > 0) {
      w[pinned, ] <- -Inf
      w[cbind(pinned, match(fixed_emp[unit_row][pinned], states))] <- 0
    }
  }
  e_star <- max.col(w, ties.method = 'first')
  best_col[cbind(seq_len(n_total), e_star)]
}
