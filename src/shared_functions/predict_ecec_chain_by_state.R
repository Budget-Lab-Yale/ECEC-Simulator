#------------------------------------------------------------------------------
# predict_ecec_chain_by_state.R
#
# Inversion calibration (--calib-method inversion): the fitted ECEC
# imputation chain predicted with the primary caregiver in each work state
# (none / pt / ft). The per-family inversion needs P(care | work state) in
# all three states; the chain's ordinary output gives it in the observed one.
#
# What "predicted at a state" means. Two of the chain's features depend on
# the caregiver's work:
#   - employment_choice_pc, the caregiver's work status (features_core, so it
#     enters all six stages A, C1, B, C2, BR, C2R): set to the state
#   - income_pctile, the household income percentile: household income is
#     moved by the caregiver's earnings change,
#       adjusted income = household income - caregiver's observed earnings
#                         + caregiver's earnings in the state,
#     and the percentile is re-assigned against the SAME cutpoints
#     (assign_income_pctile(); incomes at or below the lowest cutpoint,
#     negative ones included, are percentile 1)
# The pair tables are rebuilt from the changed child table and the whole
# chain is predicted again: marginals A x C1, pair joints as the symmetric
# average of the older-first and younger-first chains. Prediction has no
# random draws. Everything else is held at its observed value: who the
# primary caregiver is, the partner's work status, all demographics. In a
# household with several parent units only this unit's caregiver's earnings
# move. At a family's observed state neither feature changes, so the result
# is the chain's ordinary output.
#
# Called from: 1b (ECEC imputation, inversion calibration only)
#------------------------------------------------------------------------------



ecec_state_income_pctiles <- function(state_earnings, households, income_pctiles,
                                      states = ECEC_EMPLOYMENT_LEVELS) {

  #----------------------------------------------------------------------------
  # Household income percentile of every parent unit with its caregiver in
  # each work state.
  #
  # Params:
  #   - state_earnings (df): one row per parent unit and work state: hh_id,
  #       parent_unit_id, state (none / pt / ft), observed (lgl: the unit's
  #       observed state), earnings_observed (caregiver's observed annual
  #       earnings, 1b's earnings_pc; NA = 0), earnings_state (caregiver's
  #       annual earnings in the state, 1b's earnings_choice; NA = 0)
  #   - households (df): hh_id, income (ACS HHINCOME)
  #   - income_pctiles (num vec): the 99 ACS cutpoints the chain's features
  #       were built with (compute_income_pctiles())
  #   - states (chr vec): work states
  #
  # Returns: (df) hh_id, parent_unit_id, state, observed, income (household
  #   income as observed), income_adjusted, income_pctile_observed (the
  #   chain's feature), income_pctile (at the state; equal to
  #   income_pctile_observed at the observed state, where income is left as
  #   it is)
  #----------------------------------------------------------------------------

  need <- c('hh_id', 'parent_unit_id', 'state', 'observed', 'earnings_observed', 'earnings_state')
  if (!all(need %in% names(state_earnings))) {
    stop('ecec_state_income_pctiles: state_earnings needs columns ', paste(need, collapse = ', '), '.')
  }
  if (!all(state_earnings$state %in% states)) {
    stop('ecec_state_income_pctiles: unknown work state(s) in state_earnings.')
  }
  n_obs <- state_earnings %>%
    group_by(hh_id, parent_unit_id) %>%
    summarise(n = n(), n_observed = sum(observed), .groups = 'drop')
  if (any(n_obs$n != length(states)) || any(n_obs$n_observed != 1)) {
    stop('ecec_state_income_pctiles: every parent unit needs one row per work state, exactly one of them observed.')
  }

  out <- state_earnings %>%
    select(all_of(need)) %>%
    left_join(households %>% select(hh_id, income), by = 'hh_id') %>%
    mutate(
      # The observed state keeps household income as it is (the chain's
      # ordinary feature); the other two move it by the earnings change
      income_adjusted = if_else(observed, income,
                                income - coalesce(earnings_observed, 0) + coalesce(earnings_state, 0)),
      income_pctile_observed = assign_income_pctile(income, income_pctiles),
      income_pctile = assign_income_pctile(income_adjusted, income_pctiles)
    )
  if (anyNA(out$income_pctile)) {
    stop('ecec_state_income_pctiles: ', sum(is.na(out$income_pctile)), ' unit-states have no income percentile ',
         '(missing household income). Check households$income.')
  }
  out %>%
    select(hh_id, parent_unit_id, state, observed, income, income_adjusted, income_pctile_observed, income_pctile)
}



ecec_features_at_state <- function(child_features, state, income_pctile_by_state = NULL) {

  #----------------------------------------------------------------------------
  # The chain's child feature table with the caregiver in one work state.
  #
  # Params:
  #   - child_features (df): build_ecec_features() output
  #   - state (chr): work state
  #   - income_pctile_by_state (df): ecec_state_income_pctiles() output, or
  #       NULL to leave the income percentile as observed
  #
  # Returns: (df) child_features with employment_choice_pc (and
  #   income_pctile) at the state
  #----------------------------------------------------------------------------

  out <- child_features
  out$employment_choice_pc <- factor(state, levels = ECEC_EMPLOYMENT_LEVELS)
  if (!is.null(income_pctile_by_state)) {
    at <- income_pctile_by_state[income_pctile_by_state$state == state, ]
    idx <- match(paste(out$hh_id, out$parent_unit_id), paste(at$hh_id, at$parent_unit_id))
    if (anyNA(idx)) {
      stop('ecec_features_at_state: ', sum(is.na(idx)), ' children belong to parent units without an income ',
           'percentile at work state ', state, '.')
    }
    out$income_pctile <- at$income_pctile[idx]
  }
  out
}



predict_ecec_chain_by_state <- function(stages, child_features, income_pctile_by_state = NULL,
                                        states = ECEC_EMPLOYMENT_LEVELS, chunk_size = 5000,
                                        observed_marginals = NULL) {

  #----------------------------------------------------------------------------
  # Marginals and pair joints of the chain with the caregiver in each work
  # state in turn.
  #
  # Params:
  #   - stages (list): fitted stages (fit_ecec_chain())
  #   - child_features (df): build_ecec_features() output (complete rows)
  #   - income_pctile_by_state (df): ecec_state_income_pctiles() output; NULL
  #       switches the work status only
  #   - states (chr vec): work states to predict at
  #   - chunk_size (int): pairs per prediction chunk
  #   - observed_marginals (matrix): the chain's child marginals on
  #       child_features as they are (predict_ecec_chain()'s marginal_matrix),
  #       when the caller has them. A child whose features do not change at a
  #       state (its caregiver's observed state) then takes its row from here
  #       instead of being predicted again; the values are the same
  #       (predict_ecec_marginals_reusing()). NULL = predict every row
  #
  # Returns: (list) With elements:
  #   - marginal_matrices (list): by state, the children x classes marginal
  #     matrix at that state (rows = child_features)
  #   - marginals (data.table): hh_id, parent_unit_id, child_id,
  #     child_weight, ecec_choice, ecec_hours_choice, p_enrollment.<state>
  #   - joint (data.table): hh_id, parent_unit_id, child_id_1, child_id_2,
  #     ecec_choice_1, ecec_hours_choice_1, ecec_choice_2,
  #     ecec_hours_choice_2, p_joint.<state> (youngest-first; no rows and no
  #     probability columns when there are no pairs)
  #   Rows are in predict_ecec_chain()'s order, the same for every state.
  #----------------------------------------------------------------------------

  if (!'employment_choice_pc' %in% names(child_features)) {
    stop('predict_ecec_chain_by_state: child_features has no employment_choice_pc column. ',
         'Pass the build_ecec_features() table the chain was predicted with.')
  }
  bad_states <- setdiff(states, ECEC_EMPLOYMENT_LEVELS)
  if (length(bad_states) > 0) {
    stop('predict_ecec_chain_by_state: unknown work state(s): ', paste(bad_states, collapse = ', '),
         '. Use ', paste(ECEC_EMPLOYMENT_LEVELS, collapse = ', '), '.')
  }

  # xgboost prediction threads set once for all states
  xgb_threads <- hold_ecec_xgb_threads(stages)
  on.exit(release_ecec_xgb_threads(xgb_threads), add = TRUE)

  specs <- get_ecec_imputation_specs()
  marginal_matrices <- list()
  marginals <- NULL
  joint <- NULL
  marginal_keys <- c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')
  joint_keys <- c('hh_id', 'parent_unit_id', 'child_id_1', 'child_id_2', 'ecec_choice_1',
                  'ecec_hours_choice_1', 'ecec_choice_2', 'ecec_hours_choice_2')

  for (state in states) {
    cat('    care chain with the caregiver\'s work state set to', state, '\n')
    features_s <- ecec_features_at_state(child_features, state, income_pctile_by_state)
    pairs_s <- build_ecec_pairs(features_s)
    marginal_matrices[[state]] <- predict_ecec_marginals_reusing(
      stages, features_s, specs, known_features = if (!is.null(observed_marginals)) child_features,
      known_marginals = observed_marginals
    )
    chain_s <- predict_ecec_chain(stages, features_s, pairs_s, chunk_size = chunk_size,
                                  marginal_matrix = marginal_matrices[[state]])

    if (is.null(marginals)) {
      marginals <- data.table::copy(chain_s$marginals)
      data.table::setnames(marginals, 'p_enrollment', paste0('p_enrollment.', state))
    } else {
      if (!isTRUE(all.equal(marginals[, ..marginal_keys], chain_s$marginals[, ..marginal_keys],
                            check.attributes = FALSE))) {
        stop('predict_ecec_chain_by_state: marginal rows are not in the same order in every work state.')
      }
      marginals[[paste0('p_enrollment.', state)]] <- chain_s$marginals$p_enrollment
    }

    if (nrow(chain_s$joint) > 0) {
      if (is.null(joint)) {
        joint <- chain_s$joint
        data.table::setnames(joint, 'p_joint', paste0('p_joint.', state))
      } else {
        if (!isTRUE(all.equal(joint[, ..joint_keys], chain_s$joint[, ..joint_keys], check.attributes = FALSE))) {
          stop('predict_ecec_chain_by_state: pair rows are not in the same order in every work state.')
        }
        joint[[paste0('p_joint.', state)]] <- chain_s$joint$p_joint
      }
    }
    rm(chain_s, pairs_s, features_s)
  }

  list(marginal_matrices = marginal_matrices, marginals = marginals,
       joint = if (is.null(joint)) data.table::data.table() else joint)
}



attach_ecec_state_probabilities <- function(enrollment, enrollment_joint, by_state, observed_state,
                                            tolerance = 1e-12) {

  #----------------------------------------------------------------------------
  # Adds the per-state columns (p_enrollment.<state>, p_joint.<state>) to the
  # enrollment tables. The original columns are not touched.
  #   - Rows of the chain: the per-state predictions, matched by key. At the
  #     unit's observed state the prediction must agree with the chain's own
  #     output within `tolerance` (same features, so it is the same
  #     prediction); the stored value is then the original probability
  #     itself, so the observed-state column equals p_enrollment / p_joint
  #     exactly.
  #   - Rows outside the chain (caregiver units: their care distribution
  #     does not depend on the work state and their work is held at
  #     observed): the original probability in every state.
  #
  # Params:
  #   - enrollment (df): hh_id, child_id, parent_unit_id, child_weight,
  #       ecec_choice, ecec_hours_choice, p_enrollment
  #   - enrollment_joint (df): pair joints (..., p_joint); may have no rows
  #   - by_state (list): predict_ecec_chain_by_state() output
  #   - observed_state (df): hh_id, parent_unit_id, employment_observed
  #       (chr), one row per parent unit of the chain
  #   - tolerance (dbl): largest allowed absolute difference at the observed
  #       state before the original value is stored
  #
  # Returns: (list) enrollment, enrollment_joint with the per-state columns,
  #   max_diff (largest observed-state differences found, marginal / joint),
  #   n_outside (rows outside the chain, marginal / joint)
  #----------------------------------------------------------------------------

  states <- sub('^p_enrollment\\.', '', grep('^p_enrollment\\.', names(by_state$marginals), value = TRUE))
  unit_key <- function(df) paste(df$hh_id, df$parent_unit_id)
  obs_key <- unit_key(observed_state)
  if (anyDuplicated(obs_key) > 0) {
    stop('attach_ecec_state_probabilities: observed_state has more than one row for a parent unit.')
  }

  attach_one <- function(tab, add, keys, p_col) {
    if (nrow(tab) == 0) return(list(tab = tab, max_diff = 0, n_outside = 0L))
    row_key <- function(df) do.call(paste, c(lapply(keys, function(k) as.character(df[[k]])), sep = '\r'))
    idx <- if (nrow(add) > 0) match(row_key(tab), row_key(add)) else rep(NA_integer_, nrow(tab))
    inside <- !is.na(idx)
    if (nrow(add) > 0 && (anyDuplicated(idx[inside]) > 0 || sum(inside) != nrow(add))) {
      stop('attach_ecec_state_probabilities: the ', p_col, ' table and the per-state predictions do not ',
           'have the same chain rows. Predict both from the same feature table.')
    }
    obs <- as.character(observed_state$employment_observed)[match(unit_key(tab), obs_key)]
    if (anyNA(obs[inside]) || !all(obs[inside] %in% states)) {
      stop('attach_ecec_state_probabilities: ', sum(inside & (is.na(obs) | !obs %in% states)), ' rows of the ',
           p_col, ' table belong to parent units without an observed work state among ',
           paste(states, collapse = ', '), '.')
    }
    max_diff <- 0
    for (state in states) {
      col <- paste0(p_col, '.', state)
      v <- tab[[p_col]]
      v[inside] <- add[[col]][idx[inside]]
      at_obs <- inside & obs == state
      if (any(at_obs)) {
        max_diff <- max(max_diff, max(abs(v[at_obs] - tab[[p_col]][at_obs])))
        v[at_obs] <- tab[[p_col]][at_obs]
      }
      tab[[col]] <- v
    }
    if (!is.finite(max_diff) || max_diff > tolerance) {
      stop('attach_ecec_state_probabilities: at the observed work state the per-state ', p_col,
           ' differs from the chain\'s by up to ', signif(max_diff, 3), ' (tolerance ', tolerance, '). ',
           'The feature table\'s employment_choice_pc must equal the parent unit\'s observed work state, ',
           'and the income percentile must be unchanged there.')
    }
    list(tab = tab, max_diff = max_diff, n_outside = sum(!inside))
  }

  marg <- attach_one(enrollment, by_state$marginals,
                     c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice'), 'p_enrollment')
  jnt <- attach_one(enrollment_joint, by_state$joint,
                    c('hh_id', 'parent_unit_id', 'child_id_1', 'child_id_2', 'ecec_choice_1',
                      'ecec_hours_choice_1', 'ecec_choice_2', 'ecec_hours_choice_2'), 'p_joint')

  list(enrollment = marg$tab, enrollment_joint = jnt$tab,
       max_diff = c(marginal = marg$max_diff, joint = jnt$max_diff),
       n_outside = c(marginal = marg$n_outside, joint = jnt$n_outside))
}



ecec_state_income_diagnostic <- function(stages, child_features, income_pctile_by_state,
                                         states = ECEC_EMPLOYMENT_LEVELS, adjusted_marginals = NULL) {

  #----------------------------------------------------------------------------
  # What the income adjustment does to the care probabilities of the
  # unobserved work states: child marginals (stages A x C1; no pair stages)
  # predicted at each state with the income percentile adjusted and with it
  # left as observed, summarized by the caregiver's observed state.
  #
  # Params:
  #   - stages (list): fitted stages
  #   - child_features (df): build_ecec_features() output
  #   - income_pctile_by_state (df): ecec_state_income_pctiles() output
  #   - states (chr vec): work states
  #   - adjusted_marginals (list): by state, the child marginals with the
  #       income percentile adjusted, when the caller has them
  #       (predict_ecec_chain_by_state()'s marginal_matrices); NULL = predict
  #       them here. The marginals with the percentile left as observed are
  #       predicted only for children whose percentile moves at the state; the
  #       others' rows are the adjusted ones (same features)
  #
  # Returns: (df) one row per observed state x predicted state x care class:
  #   observed_state, state, ecec_choice, ecec_hours_choice, children
  #   (weighted), share_adjusted, share_unadjusted (child-weighted mean
  #   probabilities), mean_pctile_observed, mean_pctile_adjusted,
  #   share_pctile_moved (child-weighted)
  #----------------------------------------------------------------------------

  xgb_threads <- hold_ecec_xgb_threads(stages)
  on.exit(release_ecec_xgb_threads(xgb_threads), add = TRUE)

  specs <- get_ecec_imputation_specs()
  classes <- specs$classes
  obs <- as.character(child_features$employment_choice_pc)
  w <- child_features$child_weight
  rows <- list()
  for (state in states) {
    f_adj <- ecec_features_at_state(child_features, state, income_pctile_by_state)
    f_raw <- ecec_features_at_state(child_features, state, NULL)
    m_adj <- adjusted_marginals[[state]]
    if (is.null(m_adj)) m_adj <- predict_ecec_marginals(stages, f_adj, specs)
    m_raw <- predict_ecec_marginals_reusing(stages, f_raw, specs, known_features = f_adj, known_marginals = m_adj)
    for (o in states) {
      r <- which(obs == o)
      if (length(r) == 0) next
      rows[[length(rows) + 1]] <- tibble(
        observed_state = o, state = state,
        ecec_choice = as.character(classes$ecec_type), ecec_hours_choice = as.character(classes$hours_choice),
        children = sum(w[r]),
        share_adjusted = colSums(w[r] * m_adj[r, , drop = FALSE]) / sum(w[r]),
        share_unadjusted = colSums(w[r] * m_raw[r, , drop = FALSE]) / sum(w[r]),
        mean_pctile_observed = weighted.mean(f_raw$income_pctile[r], w[r]),
        mean_pctile_adjusted = weighted.mean(f_adj$income_pctile[r], w[r]),
        share_pctile_moved = weighted.mean(f_adj$income_pctile[r] != f_raw$income_pctile[r], w[r])
      )
    }
  }
  bind_rows(rows)
}
