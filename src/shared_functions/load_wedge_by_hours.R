load_wedge_by_hours <- function(nsece_year, estimation_dir, wedge_by_hours = 'off') {

  #----------------------------------------------------------------------------
  # Returns the hours-specific price-wedge factors of a run's
  # interface (written by 1a), or NULL when --wedge-by-hours is off.
  #
  # Params:
  #   - nsece_year (int): NSECE survey year
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - wedge_by_hours (chr): 'off' or 'scaled'
  #
  # Returns: (list or NULL) hours_cut and, per wedge model (center_low_price,
  #   ...), stats (summarise_wedge_by_hours())
  #----------------------------------------------------------------------------

  if (identical(wedge_by_hours, 'off')) return(NULL)

  path <- get_wedge_by_hours_interface_path(estimation_dir, nsece_year)
  if (!file.exists(path)) {
    stop('--wedge-by-hours ', wedge_by_hours, ': the interface has no hours-specific price-wedge file (', path, ').\n',
         '  It was built before the option existed. Rerun NSECE processing to build a new interface,\n',
         '  or pass --wedge-by-hours off (calibration and simulation) for one wedge at any hours.')
  }
  by_hours <- readRDS(path)
  if (!identical(by_hours$hours_cut, WEDGE_HOURS_CUT)) {
    stop('--wedge-by-hours: the interface file was built with a part-time cut of ', by_hours$hours_cut,
         ' hours; this code uses ', WEDGE_HOURS_CUT, ' (WEDGE_HOURS_CUT). Rerun NSECE processing.')
  }
  for (key in PRICE_WEDGE_TYPES) {
    st <- by_hours[[key]]$stats
    cat(sprintf('  Price wedge by hours, %-17s: part-time factor %.3f (%d arrangements), full-time factor %.3f (%d)\n',
                key, st$factor_pt, st$n_pt, st$factor_ft, st$n_ft))
  }
  by_hours
}
