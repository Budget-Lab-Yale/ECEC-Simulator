#------------------------------------------------------------------------------
# build_calibration_targets.R
#
# Target elasticities of the calibration from the command line
# (--calib-care-target, --calib-care-measure, --calib-emp-target,
# --calib-hours-target), with defaults from constants.R.
#
# Called from: 2a (run_calibration)
#------------------------------------------------------------------------------



build_calibration_targets <- function(care_target = NULL, care_measure = 'participation',
                                      emp_target = NULL, hours_target = NULL) {

  #----------------------------------------------------------------------------
  # Named target vector for run_calibration_inversion().
  #
  # Params:
  #   - care_target (dbl): center-care own-price elasticity (NULL =
  #       DEFAULT_CARE_ELASTICITY_TARGET)
  #   - care_measure (chr): outcome of that target: 'participation' (children
  #       in center care) or 'hours' (center child-hours)
  #   - emp_target (dbl): care-cost elasticity of employment (NULL =
  #       DEFAULT_CARE_COST_ELASTICITY_TARGET)
  #   - hours_target (dbl): income-effect elasticity of hours (NULL =
  #       DEFAULT_INCOME_ELASTICITY_TARGET)
  #
  # Returns: (num vec) named center_participation or center_hours,
  #   employment_cost, hours_income
  #----------------------------------------------------------------------------

  if (!care_measure %in% c('participation', 'hours')) {
    stop('build_calibration_targets: care measure must be participation or hours, not ', care_measure)
  }
  targets <- c(
    if (is.null(care_target)) DEFAULT_CARE_ELASTICITY_TARGET else care_target,
    if (is.null(emp_target)) DEFAULT_CARE_COST_ELASTICITY_TARGET else emp_target,
    if (is.null(hours_target)) DEFAULT_INCOME_ELASTICITY_TARGET else hours_target
  )
  names(targets) <- c(paste0('center_', care_measure), 'employment_cost', 'hours_income')
  if (any(!is.finite(targets)) || any(targets == 0)) {
    stop('build_calibration_targets: targets must be finite and nonzero (relative errors).')
  }
  targets
}
