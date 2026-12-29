get_tax_shell_dir <- function(base_year = acs_base_year) {

  #----------------------------------------------------------------------------
  # Folder of precalculated taxes (tax shells) for one ACS base year.
  #
  # Params:
  #   - base_year (int): ACS year of the interface, 2019 or 2024
  #
  # Returns: (chr) path
  #----------------------------------------------------------------------------

  file.path(get_dependency_paths()$`Tax-Shells`, base_year)
}



read_shell_manifest <- function(shell_dir) {

  #----------------------------------------------------------------------------
  # Reads a tax-shell folder's manifest: what the shells were built from.
  #
  # Params:
  #   - shell_dir (chr): Tax-shell folder of one base year
  #
  # Returns: (list) manifest; $shell_id names this build
  #----------------------------------------------------------------------------

  path <- file.path(shell_dir, 'manifest.json')
  if (!file.exists(path)) {
    stop('No tax shells in ', shell_dir, '\n',
         'Build them (src/tax_shells/README.md) or point --tax-shells-dir at a finished set ',
         '(folder with 2019/ and 2024/ subfolders).')
  }
  read_yaml(path)
}



tax_states_match_numerically <- function(states_path, manifest, tol = 0.005) {

  #----------------------------------------------------------------------------
  # Whether a run's acs_tax_states file equals the one the shells were built
  # on up to floating-point noise: same rows, keys and text, every number
  # within tol dollars (half a cent; the shells' own earnings check allows a
  # cent). Rebuilding the same interface reproduces the file only up to the
  # last digit of some earnings (multithreaded forests, CPU differences),
  # which the byte-level fingerprint rejects.
  #
  # Params:
  #   - states_path (chr): this run's acs_tax_states_<year>.csv
  #   - manifest (list): read_shell_manifest() of the shells
  #   - tol (dbl): largest allowed absolute difference of a number
  #
  # Returns: (lgl) TRUE when the files match up to tol
  #----------------------------------------------------------------------------

  # The shells' interface lives under the configured output root; a run with
  # --output-root elsewhere still finds it there
  roots <- unique(c(
    if (exists('default_paths')) default_paths$roots$output,
    yaml::read_yaml('config/default_paths.yaml')$roots$output
  ))
  ref_paths <- file.path(roots, manifest$interface$run, 'estimation', 'data', manifest$interface$file)
  ref_path <- ref_paths[file.exists(ref_paths)][1]
  if (is.na(ref_path)) return(FALSE)

  a <- data.table::fread(states_path)
  b <- data.table::fread(ref_path)
  if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) return(FALSE)
  max_gap <- 0
  for (col in names(a)) {
    x <- a[[col]]; y <- b[[col]]
    if (is.numeric(x) && is.numeric(y)) {
      if (!identical(is.na(x), is.na(y))) return(FALSE)
      gap <- max(abs(x - y), 0, na.rm = TRUE)
      if (gap > tol) return(FALSE)
      max_gap <- max(max_gap, gap)
    } else if (!identical(as.character(x), as.character(y))) {
      return(FALSE)
    }
  }
  cat('  acs_tax_states matches the shells\' interface', manifest$interface$run,
      'up to floating-point noise (largest gap $', signif(max_gap, 3), ')\n')
  TRUE
}



validate_tax_shells <- function(data_dir, base_year, demand_params_path = NULL) {

  #----------------------------------------------------------------------------
  # Stops a run whose ACS interface or calibration does not belong to the tax
  # shells, by file fingerprint.
  #
  # Params:
  #   - data_dir (chr): Run's estimation/data folder
  #   - base_year (int): ACS base year
  #   - demand_params_path (chr): demand_params YAML to check too, or NULL
  #
  # Returns: (chr) the shells' id, invisibly
  #----------------------------------------------------------------------------

  shell_dir <- get_tax_shell_dir(base_year)
  manifest  <- read_shell_manifest(shell_dir)

  states_path <- file.path(data_dir, paste0('acs_tax_states_', base_year, '.csv'))
  found <- if (file.exists(states_path)) unname(tools::md5sum(states_path)) else 'missing'
  # A rebuilt interface can differ from the shells' only by floating-point
  # noise (discussion item 8); accept it when every number is within tol
  if (found != manifest$interface$md5 && found != 'missing' &&
      tax_states_match_numerically(states_path, manifest)) {
    found <- manifest$interface$md5
  }
  if (found != manifest$interface$md5) {
    stop('This run\'s ACS data are not the data the tax shells were built on.\n',
         '  Tax shells: ', shell_dir, ' (', manifest$shell_id, ')\n',
         '  built on ACS interface ', manifest$interface$run, '\n',
         '  This run\'s ', basename(states_path), ' has fingerprint ', found, ', shells expect ',
         manifest$interface$md5, '\n',
         '  Reuse that interface with -A or -C,\n',
         '  or rebuild the shells on this one (src/tax_shells/README.md).')
  }

  if (!is.null(demand_params_path)) {
    stamp <- read_yaml(demand_params_path)$tax_shells
    if (is.null(stamp) || stamp != manifest$shell_id) {
      stop('Demand parameters were calibrated on other taxes.\n',
           '  ', demand_params_path, ': ', stamp %||% 'no tax-shell stamp (calibrated before tax shells)', '\n',
           '  Tax shells now: ', manifest$shell_id, ' (', shell_dir, ')\n',
           '  Recalibrate: reuse the ACS interface with -A instead of -C.')
    }
  }

  cat('Tax shells:', manifest$shell_id, 'in', shell_dir, '\n')
  invisible(manifest$shell_id)
}



write_shell_record <- function(shell_id) {

  #----------------------------------------------------------------------------
  # Records the tax shells a run used in its metadata file
  # (inputs: tax_shells), where --baseline-interface reuse checks them. The
  # shells are IRS-PUF-derived: only their id and folder are recorded.
  #
  # Params:
  #   - shell_id (chr): validate_tax_shells()
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  try_update_run_metadata(output_root, function(meta) {
    meta$inputs$tax_shells <- list(id = shell_id, folder = gsub('//+', '/', get_tax_shell_dir()),
                                   checked_against_run_data = TRUE)
    meta
  }, create = TRUE)
  invisible(NULL)
}



load_tax_shells <- function(shell_dir, year) {

  #----------------------------------------------------------------------------
  # One simulation year's precalculated taxes.
  #
  # Params:
  #   - shell_dir (chr): Tax-shell folder of one base year
  #   - year (int): Simulation year
  #
  # Returns: (list) shells -- one row per parent unit, return slot, work state;
  #   child_slots -- return slot claiming each child; credit_params -- year's
  #   credit law; agi_stats -- population AGI median, percentiles
  #----------------------------------------------------------------------------

  shell_path <- file.path(shell_dir, paste0('shells_', year, '.parquet'))
  if (!file.exists(shell_path)) {
    stop('No tax shells for ', year, ': ', shell_path, '\n',
         'Build that year (src/tax_shells/README.md) or change the runscript\'s years.')
  }

  # Not named year: data.table would read it as the column
  target_year <- as.integer(year)
  agi_stats <- fread(file.path(shell_dir, 'population_agi_stats.csv'))
  agi_stats <- agi_stats[agi_stats$year == target_year, ]
  if (nrow(agi_stats) != 1) stop('population_agi_stats.csv has no row for ', year, ': ', shell_dir)

  list(
    shells        = as.data.table(read_parquet(shell_path)),
    child_slots   = as.data.table(read_parquet(file.path(shell_dir, 'child_slots.parquet'))),
    credit_params = load_credit_params(shell_dir, year),
    agi_stats     = agi_stats
  )
}
