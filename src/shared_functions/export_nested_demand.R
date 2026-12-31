#------------------------------------------------------------------------------
# export_nested_demand.R
#
# Turns an inverted model into the per-row demand inputs the simulation
# reads (alpha_<type>_<year>.rds). Each calibration row (parent unit, or pair
# row of a 3+ child family) keeps the price-independent parts of its utility:
#   - care_alpha: U_{e,c} - V_{e,c}, care preferences and sibling
#       concordance (U = care_alpha + beta u(NI - B) at any prices)
#   - a_emp: employment preferences (none = 0)
# plus what the nested probabilities and draws need (real family size m,
# pinned employment of caregiver units) and, for pair rows of 3+ child
# families, the calibrated care probabilities within each nest, which give
# the budget term B (other children's expected out-of-pocket cost) at any
# prices. Rows are keyed on (hh_id, parent_unit_id, pseudofamily_id); per-row
# preferences stay fixed over simulation years.
#
# Called from: run_calibration_inversion()
#------------------------------------------------------------------------------



export_nested_demand <- function(fit, data) {

  #----------------------------------------------------------------------------
  # Per-row nested-logit demand inputs from an inverted model.
  #
  # Params:
  #   - fit (calib_inversion_fit): invert_calibration_alphas() result
  #   - data (list): build_calibration_inner_data() output the inversion was
  #       made on (NI net of the budget term B)
  #
  # Returns: (list) by type: model, care_alpha (n x K), a_emp (n x 3),
  #   row_ids (hh_id, parent_unit_id, pseudofamily_id, child ids), m,
  #   fixed_emp, big_rows (rows with m >= 3), p_care_ref (care probabilities
  #   within nest of big_rows, length(big_rows) x K)
  #----------------------------------------------------------------------------

  pred <- predict_calibration_inversion(fit, data)
  out <- list()
  for (type in names(pred)) {
    d <- data[[type]]
    V <- calib_crra_V(d$NI, fit$beta, fit$rho)
    care_alpha <- pred[[type]]$U - V
    if (any(!is.finite(care_alpha))) {
      stop('export_nested_demand: non-finite care preferences for ', type, '.')
    }
    fixed <- rep(NA_character_, nrow(d$NI))
    fixed[d$caregiver] <- d$e_obs[d$caregiver]
    a_emp <- pred[[type]]$a_emp
    colnames(a_emp) <- c('none', 'pt', 'ft')
    big <- which(d$m >= 3)
    out[[type]] <- list(
      model      = 'nested_logit',
      care_alpha = unname(care_alpha),
      a_emp      = a_emp,
      row_ids    = d$units,
      m          = d$m,
      fixed_emp  = fixed,
      big_rows   = big,
      p_care_ref = pred[[type]]$probs$p_care_given_emp[big, , drop = FALSE]
    )
  }
  out
}
