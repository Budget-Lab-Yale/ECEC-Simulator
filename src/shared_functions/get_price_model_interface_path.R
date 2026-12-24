get_price_model_interface_path <- function(estimation_dir, nsece_year = DEFAULT_NSECE_YEAR) {

  #----------------------------------------------------------------------------
  # Returns the path of the price heterogeneity models inside a run's own
  # estimation folder. 1a writes the file there; because copy_interface()
  # copies the whole models folder, it travels with -N, -A and -C to every
  # run built on that interface. Calibration (2a) and simulation
  # initialization (3a) read it through load_price_models().
  #
  # Params:
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - nsece_year (int): NSECE survey year (default: DEFAULT_NSECE_YEAR)
  #
  # Returns: (chr) Path to the price model file in the interface
  #----------------------------------------------------------------------------

  file.path(estimation_dir, 'models', paste0('price_qrf_models_', nsece_year, '.rds'))
}
