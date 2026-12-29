get_reference_labor_path <- function(estimation_dir, year) {

  #----------------------------------------------------------------------------
  # Returns the path of the reference labor quantity file inside a run's
  # estimation folder (written by compute_reference_labor() at the end of
  # calibration; copied with -C).
  #
  # Params:
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - year (int): calibration (ACS base) year
  #
  # Returns: (chr) Path to reference_labor_<year>.yaml
  #----------------------------------------------------------------------------

  file.path(estimation_dir, paste0('reference_labor_', year, '.yaml'))
}
