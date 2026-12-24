#------------------------------------------------------------------------------
# test_calib_method.R
#
# The calibration method: inversion unless --calib-method redesign is given.
#------------------------------------------------------------------------------

test_that('the calibration method defaults to inversion and the older method stays selectable', {
  had <- exists('calib_method', envir = globalenv())
  old <- if (had) get('calib_method', envir = globalenv()) else NULL
  on.exit(if (had) assign('calib_method', old, envir = globalenv()) else
            suppressWarnings(rm('calib_method', envir = globalenv())), add = TRUE)

  suppressWarnings(rm('calib_method', envir = globalenv()))
  expect_identical(get_calib_method(), 'inversion')          # nothing set: the default

  assign('calib_method', 'redesign', envir = globalenv())
  expect_identical(get_calib_method(), 'redesign')           # --calib-method redesign
  assign('calib_method', 'inversion', envir = globalenv())
  expect_identical(get_calib_method(), 'inversion')
  assign('calib_method', 'something_else', envir = globalenv())
  expect_error(get_calib_method(), 'Unknown calibration method')

  # The command-line default and the three readers of the switch
  src <- function(...) paste(readLines(test_path('..', '..', 'src', ...)), collapse = '\n')
  expect_match(src('misc', 'config.R'), "calib_method            <- 'inversion'", fixed = TRUE)
  expect_match(src('misc', 'config.R'), "c('redesign', 'inversion')", fixed = TRUE)   # both still accepted
  expect_false(grepl("exists('calib_method')", paste(src('1_processing', '1b_acs_processing.R'), src('2_calibration', '2a_calibration.R')), fixed = TRUE))
  expect_match(src('2_calibration', '2a_calibration.R'), 'run_calibration_redesign(', fixed = TRUE)   # older path kept
})
