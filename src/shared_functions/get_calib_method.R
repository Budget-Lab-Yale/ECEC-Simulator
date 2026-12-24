get_calib_method <- function() {

  #----------------------------------------------------------------------------
  # Returns the calibration method of the run: 'inversion' (the default: the
  # per-family inversion calibration, for which ACS processing also writes
  # care probabilities with the caregiver in each work state and noiseless
  # predicted wages) or 'redesign' (the older fitted-preference calibration,
  # kept behind --calib-method redesign until a later cleanup). Read from the
  # global calib_method that config.R sets from the command line; code that
  # runs without it (tests, standalone scripts) gets the default.
  #
  # Params: none
  #
  # Returns: (chr) 'inversion' or 'redesign'
  #----------------------------------------------------------------------------

  method <- get0('calib_method', envir = globalenv(), ifnotfound = NULL)
  if (is.null(method)) return('inversion')
  if (!method %in% c('inversion', 'redesign')) {
    stop('Unknown calibration method \'', method, '\'. Use --calib-method inversion (default) or redesign.')
  }
  method
}
