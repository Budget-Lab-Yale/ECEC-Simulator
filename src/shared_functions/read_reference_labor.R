read_reference_labor <- function(estimation_dir, year) {

  #----------------------------------------------------------------------------
  # Reads the reference labor quantity L_0 of a calibration: care-worker
  # hours the calibrated model demands at base prices in the data year
  # (compute_reference_labor()). Stops when the calibration has none or was
  # made under another rule: wages are w_0 x wage growth x (L / L_0)^(1/e), so
  # a simulation on another L_0 does not start from survey wages and base
  # prices.
  #
  # Params:
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - year (int): calibration (ACS base) year
  #
  # Returns: (list) the file's contents; labor_demand$no_ba and
  #   labor_demand$ba are L_0 in worker hours
  #----------------------------------------------------------------------------

  path <- get_reference_labor_path(estimation_dir, year)
  if (!file.exists(path)) {
    stop('This calibration has no reference labor quantity (', path, ').\n',
         '  It was made before the simulation took L_0 from the model\'s own labor demand at base prices\n',
         '  (Dec 29, 2026), so it cannot be simulated with this code.\n',
         '  Next step: run the calibration again (drop -C, or -C a calibration made with this code).')
  }
  ref <- yaml::read_yaml(path)
  if (!identical(ref$rule, REFERENCE_LABOR_RULE)) {
    stop('The calibration\'s reference labor quantity was made under another rule (', path, ').\n',
         '  file: ', ref$rule %||% 'none recorded', '\n  this code: ', REFERENCE_LABOR_RULE, '\n',
         '  Next step: run the calibration again.')
  }
  L <- c(ref$labor_demand$no_ba, ref$labor_demand$ba)
  if (length(L) != 2 || any(!is.finite(L)) || any(L <= 0)) {
    stop('The reference labor quantity in ', path, ' is missing or not positive. Run the calibration again.')
  }
  ref
}
