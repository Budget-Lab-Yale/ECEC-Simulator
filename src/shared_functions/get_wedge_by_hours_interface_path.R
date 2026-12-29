get_wedge_by_hours_interface_path <- function(estimation_dir, nsece_year = DEFAULT_NSECE_YEAR) {

  #----------------------------------------------------------------------------
  # Returns the path of the hours-specific price-wedge file inside a run's
  # estimation folder (factors and models for part-time and full-time
  # arrangements; --wedge-by-hours). 1a writes it next to the price models,
  # in the models folder copy_interface() copies with -N, -A and -C.
  #
  # Params:
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - nsece_year (int): NSECE survey year (default: DEFAULT_NSECE_YEAR)
  #
  # Returns: (chr) Path to the file in the interface
  #----------------------------------------------------------------------------

  file.path(estimation_dir, 'models', paste0('price_wedge_by_hours_', nsece_year, '.rds'))
}
