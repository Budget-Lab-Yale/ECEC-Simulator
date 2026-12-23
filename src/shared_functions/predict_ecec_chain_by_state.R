#------------------------------------------------------------------------------
# predict_ecec_chain_by_state.R
#
# Legacy-calibration fallback (--calib-method legacy): the fitted ECEC
# imputation chain predicted with the primary caregiver in each work state
# (none / pt / ft), for the per-family alpha inversion of 2a, which needs
# P(care | work state) in all three states.
#
# What "predicted at a state" means: the chain's only feature that depends on
# the caregiver's work is the factor employment_choice_pc (features_core in
# get_ecec_imputation_specs(), so it enters all six stages A, C1, B, C2, BR,
# C2R). It is set to the state for every child, the pair tables are rebuilt
# from the changed child table, and the whole chain is predicted again:
# marginals A x C1, pair joints as the symmetric average of the older-first
# (A, C1, B, C2) and younger-first (A, C1, BR, C2R) chains. Prediction has no
# random draws. Everything else is held at its observed value: the identity
# of the primary caregiver, household income percentile (it is not moved to
# the earnings the budget side gives the state), the partner's work status,
# and all demographics. At a family's observed state the feature table is
# the one 1b predicts with, so the result is the chain's ordinary output.
#
# Called from: 1b (ECEC imputation, legacy calibration only)
#------------------------------------------------------------------------------



predict_ecec_chain_by_state <- function(stages, child_features, states = ECEC_EMPLOYMENT_LEVELS,
                                        chunk_size = 5000) {

  #----------------------------------------------------------------------------
  # Marginals and pair joints of the chain with the caregiver's work status
  # set to each state in turn.
  #
  # Params:
  #   - stages (list): fitted stages (fit_ecec_chain())
  #   - child_features (df): build_ecec_features() output (complete rows)
  #   - states (chr vec): work states to predict at
  #   - chunk_size (int): pairs per prediction chunk
  #
  # Returns: (list) With elements:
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

  marginals <- NULL
  joint <- NULL
  marginal_keys <- c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')
  joint_keys <- c('hh_id', 'parent_unit_id', 'child_id_1', 'child_id_2', 'ecec_choice_1',
                  'ecec_hours_choice_1', 'ecec_choice_2', 'ecec_hours_choice_2')

  for (state in states) {
    cat('    care chain with the caregiver\'s work state set to', state, '\n')
    features_s <- child_features
    features_s$employment_choice_pc <- factor(state, levels = ECEC_EMPLOYMENT_LEVELS)
    pairs_s <- build_ecec_pairs(features_s)
    chain_s <- predict_ecec_chain(stages, features_s, pairs_s, chunk_size = chunk_size)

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

  list(marginals = marginals, joint = if (is.null(joint)) data.table::data.table() else joint)
}



attach_ecec_state_probabilities <- function(enrollment, enrollment_joint, by_state, observed_state,
                                            tolerance = 1e-12) {

  #----------------------------------------------------------------------------
  # Adds the per-state columns to the chain's enrollment tables and checks
  # that, at each family's observed work state, they equal the probabilities
  # the chain wrote (p_enrollment, p_joint).
  #
  # Params:
  #   - enrollment (df): chain marginals (hh_id, child_id, parent_unit_id,
  #       child_weight, ecec_choice, ecec_hours_choice, p_enrollment), rows
  #       as predict_ecec_chain() returned them
  #   - enrollment_joint (df): chain pair joints (..., p_joint), likewise
  #   - by_state (list): predict_ecec_chain_by_state() output
  #   - observed_state (df): hh_id, parent_unit_id, employment_observed
  #       (chr), one row per parent unit
  #   - tolerance (dbl): largest allowed absolute difference at the observed
  #       state
  #
  # Returns: (list) enrollment, enrollment_joint with p_enrollment.<state> /
  #   p_joint.<state> added, and max_diff (largest differences found)
  #----------------------------------------------------------------------------

  states <- sub('^p_enrollment\\.', '', grep('^p_enrollment\\.', names(by_state$marginals), value = TRUE))
  unit_key <- function(df) paste(df$hh_id, df$parent_unit_id)
  obs_key <- unit_key(observed_state)
  if (anyDuplicated(obs_key) > 0) {
    stop('attach_ecec_state_probabilities: observed_state has more than one row for a parent unit.')
  }

  attach_one <- function(tab, add, keys, p_col) {
    if (nrow(tab) == 0) return(list(tab = tab, max_diff = 0))
    # Both tables come from predict_ecec_chain() on the same children, so
    # their rows are in the same order
    same_rows <- nrow(tab) == nrow(add) &&
      all(vapply(keys, function(k) all(as.character(tab[[k]]) == as.character(add[[k]])), logical(1)))
    if (!same_rows) {
      stop('attach_ecec_state_probabilities: the chain\'s ', p_col, ' table and the per-state predictions ',
           'do not have the same rows in the same order. Predict both from the same feature table.')
    }
    obs <- as.character(observed_state$employment_observed)[match(unit_key(tab), obs_key)]
    if (anyNA(obs) || !all(obs %in% states)) {
      stop('attach_ecec_state_probabilities: ', sum(is.na(obs) | !obs %in% states), ' rows of the ', p_col,
           ' table belong to parent units without an observed work state among ',
           paste(states, collapse = ', '), '.')
    }
    at_observed <- rep(NA_real_, nrow(tab))
    for (state in states) {
      col <- paste0(p_col, '.', state)
      tab[[col]] <- add[[col]]
      at_observed[obs == state] <- tab[[col]][obs == state]
    }
    max_diff <- max(abs(at_observed - tab[[p_col]]))
    if (!is.finite(max_diff) || max_diff > tolerance) {
      stop('attach_ecec_state_probabilities: at the observed work state the per-state ', p_col,
           ' differs from the chain\'s by up to ', signif(max_diff, 3), ' (tolerance ', tolerance, '). ',
           'The feature table\'s employment_choice_pc must equal the parent unit\'s observed work state.')
    }
    list(tab = tab, max_diff = max_diff)
  }

  marg <- attach_one(enrollment, by_state$marginals,
                     c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice'), 'p_enrollment')
  jnt <- attach_one(enrollment_joint, by_state$joint,
                    c('hh_id', 'parent_unit_id', 'child_id_1', 'child_id_2', 'ecec_choice_1',
                      'ecec_hours_choice_1', 'ecec_choice_2', 'ecec_hours_choice_2'), 'p_joint')

  list(enrollment = marg$tab, enrollment_joint = jnt$tab,
       max_diff = c(marginal = marg$max_diff, joint = jnt$max_diff))
}
