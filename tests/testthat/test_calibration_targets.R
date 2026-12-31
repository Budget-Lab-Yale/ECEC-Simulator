#------------------------------------------------------------------------------
# test_calibration_targets.R
#
# build_calibration_targets(): the calibration's three target elasticities
# from the command-line options, with defaults from constants.R.
#------------------------------------------------------------------------------

test_that('calibration targets: defaults, the hours measure and validation', {
  tg <- build_calibration_targets()
  expect_equal(names(tg), c('center_participation', 'employment_cost', 'hours_income'))
  expect_equal(unname(tg), c(DEFAULT_CARE_ELASTICITY_TARGET, DEFAULT_CARE_COST_ELASTICITY_TARGET,
                             DEFAULT_INCOME_ELASTICITY_TARGET))

  tg <- build_calibration_targets(care_target = -0.8, care_measure = 'hours', emp_target = -0.2,
                                  hours_target = -0.1)
  expect_equal(tg, c(center_hours = -0.8, employment_cost = -0.2, hours_income = -0.1))

  expect_error(build_calibration_targets(care_measure = 'slots'), 'participation or hours')
  expect_error(build_calibration_targets(emp_target = 0), 'nonzero')
})
