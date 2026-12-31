load_price_models <- function(nsece_year, estimation_dir, cache_path = get_price_model_cache_path(nsece_year)) {

  #----------------------------------------------------------------------------
  # Returns the price heterogeneity models of a run, read from the run's own
  # estimation folder, so that calibration and simulation use the models the
  # interface was built with and not whatever the code folder's cache holds.
  #
  # 1. The interface holds the models (models/price_qrf_models_<year>.rds,
  #    written by 1a and copied along with -N, -A, -C): they are used, after
  #    a check against the interface's price_summary.csv.
  # 2. The interface was built before the models were stored in it: the code
  #    folder's cache (cache/price_models/) is used only if it reproduces the
  #    interface's price_summary.csv (check_price_models_against_summary()).
  #    and its models carry the current PRICE_WEDGE_SPECS (constants.R).
  #    The verified file is then copied into the run's estimation folder, so
  #    runs built on this run carry the models. A cache that does not match,
  #    or a missing cache, stops the run. The check covers the training rows,
  #    the base prices and the model specifications; it cannot tell apart two
  #    files trained on the same rows with the same specifications by
  #    different training code or package versions (an older interface holds
  #    no record of the fitted models themselves).
  # 3. The interface has neither the models nor price_summary.csv (nothing to
  #    verify against): the cache is used as before, with a warning.
  #
  # Params:
  #   - nsece_year (int): NSECE survey year
  #   - estimation_dir (chr): the run's estimation folder (<run>/estimation)
  #   - cache_path (chr): the code folder's price-model cache file
  #
  # Returns: (list) price models (four wedge models and summary_stats)
  #----------------------------------------------------------------------------

  interface_path <- get_price_model_interface_path(estimation_dir, nsece_year)
  summary_path   <- file.path(estimation_dir, 'models', 'price_summary.csv')

  # 1. Models stored in the interface
  if (file.exists(interface_path)) {
    price_qrf_models <- readRDS(interface_path)
    if (file.exists(summary_path)) {
      check <- check_price_models_against_summary(price_qrf_models, summary_path)
      if (!check$ok) {
        stop('Price models in the interface do not match its own price_summary.csv (', check$detail, ').\n',
             '  File: ', interface_path, '\n',
             '  The estimation folder mixes files of different NSECE processing runs. ',
             'Rebuild the interface (rerun processing) or point -N / -A / -C at an intact one.')
      }
    }
    cat('  Price models: read from the interface (', interface_path, ')\n', sep = '')
    return(price_qrf_models)
  }

  # 2. and 3. Interface built before the models were stored in it
  if (!file.exists(cache_path)) {
    stop('Price models not found.\n',
         '  The interface does not hold them (', interface_path, '; it was built before they were stored there)\n',
         '  and this code folder has no cache (', cache_path, ').\n',
         '  Next steps: copy price_qrf_models_', nsece_year, '.rds from the code folder that built the interface ',
         'into this code folder\'s cache/price_models/ (it is checked against the interface\'s price_summary.csv ',
         'before use), or rerun processing to build a new interface.')
  }
  price_qrf_models <- readRDS(cache_path)

  if (!file.exists(summary_path)) {
    warning('Price models taken from the code folder\'s cache (', cache_path, ') WITHOUT verification: the ',
            'interface holds neither the models nor price_summary.csv. If the cache was written by a different ',
            'processing run, the price wedges differ from the ones the calibration used.',
            call. = FALSE, immediate. = TRUE)
    return(price_qrf_models)
  }

  check <- check_price_models_against_summary(price_qrf_models, summary_path)
  if (!check$ok) {
    stop('The price-model cache of this code folder was not built with this interface.\n',
         '  Cache: ', cache_path, '\n',
         '  Interface record: ', summary_path, '\n',
         '  First difference: ', check$detail, '\n',
         '  The interface was built before price models were stored in it, so the cache is the only source, ',
         'and this one belongs to another processing run.\n',
         '  Next steps: copy price_qrf_models_', nsece_year, '.rds from the code folder that built the interface ',
         'into cache/price_models/, or rerun processing to build a new interface.')
  }
  spec_differs <- names(PRICE_WEDGE_SPECS)[!vapply(names(PRICE_WEDGE_SPECS), function(key) {
    identical(price_qrf_models[[key]]$wedge_spec, PRICE_WEDGE_SPECS[[key]])
  }, logical(1))]
  if (length(spec_differs) > 0) {
    stop('The price-model cache of this code folder was trained with different specifications than ',
         'PRICE_WEDGE_SPECS (constants.R): ', paste(spec_differs, collapse = ', '), '.\n',
         '  Cache: ', cache_path, '\n',
         '  Its training rows match the interface, but the models are not the ones this code trains.\n',
         '  Next steps: copy price_qrf_models_', nsece_year, '.rds from the code folder that built the interface ',
         'into cache/price_models/, or rerun processing to build a new interface.')
  }
  cat('  Price models: the interface does not hold them (built before they were stored there); using the code ',
      'folder\'s cache, verified against the interface\'s price_summary.csv (', check$detail,
      ') and against PRICE_WEDGE_SPECS\n', sep = '')

  # Store the verified models in this run's estimation folder, so that runs
  # built on this run read them from the interface
  dir.create(dirname(interface_path), recursive = TRUE, showWarnings = FALSE)
  if (file.copy(cache_path, interface_path, overwrite = FALSE)) {
    cat('  Price models copied into this run\'s interface (', interface_path, ')\n', sep = '')
  }

  price_qrf_models
}
