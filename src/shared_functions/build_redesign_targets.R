#------------------------------------------------------------------------------
# build_redesign_targets.R
#
# Target elasticities of the redesigned calibration from the command line
# (--calib-care-target, --calib-care-measure, --calib-emp-target,
# --calib-hours-target), with defaults from constants.R.
#
# Called from: 2a (run_calibration)
#------------------------------------------------------------------------------


build_redesign_targets <- function(care_target = NULL, care_measure = 'participation',
                                   emp_target = NULL, hours_target = NULL) {

  #----------------------------------------------------------------------------
  # Named target vector for run_calibration_redesign().
  #
  # Params:
  #   - care_target (dbl): target (a), center own-price elasticity (NULL =
  #       DEFAULT_CARE_ELASTICITY_TARGET)
  #   - care_measure (chr): outcome of target (a): 'participation' (children
  #       in center care) or 'hours' (center child-hours)
  #   - emp_target (dbl): target (b), employment w.r.t. care cost (NULL =
  #       DEFAULT_CARE_COST_ELASTICITY_TARGET)
  #   - hours_target (dbl): target (c), hours w.r.t. income (NULL =
  #       DEFAULT_INCOME_ELASTICITY_TARGET)
  #
  # Returns: (num vec) named center_participation or center_hours,
  #   employment_cost, hours_income
  #----------------------------------------------------------------------------

  if (!care_measure %in% c('participation', 'hours')) {
    stop('build_redesign_targets: care measure must be participation or hours, not ', care_measure)
  }
  targets <- c(
    if (is.null(care_target)) DEFAULT_CARE_ELASTICITY_TARGET else care_target,
    if (is.null(emp_target)) DEFAULT_CARE_COST_ELASTICITY_TARGET else emp_target,
    if (is.null(hours_target)) DEFAULT_INCOME_ELASTICITY_TARGET else hours_target
  )
  names(targets) <- c(paste0('center_', care_measure), 'employment_cost', 'hours_income')
  if (any(!is.finite(targets)) || any(targets == 0)) {
    stop('build_redesign_targets: targets must be finite and nonzero (relative errors).')
  }
  targets
}
