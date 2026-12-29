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



# Match on identifiers, never CSV order. Each sampled unit needs all three
# work choices or all five tax states, including the two elasticity shocks.
match_shell_rows <- function(rows, expected, keys, label) {
  if (!all(keys %in% names(rows)) || !nrow(expected) || nrow(rows) != nrow(expected) ||
      vctrs::vec_duplicate_any(rows[keys])) {
    stop('Missing, extra or duplicate ', label, ' rows for the sampled parent units.')
  }
  index <- vctrs::vec_match(expected[keys], rows[keys])
  if (anyNA(index)) stop('Unmatched parent unit or work state in ', label, '.')
  rows[index, ]
}


# Read dollar amounts as written so copying the sample through fwrite cannot
# round a tax input a second time. Only the keys are used for the join.
read_tax_state_rows <- function(path) {
  fread(path, colClasses = 'character', na.strings = 'NA') %>%
    as_tibble() %>%
    mutate(hh_id = as.numeric(hh_id))
}


# Only the labor-supply columns come from the build. The identifiers and
# survey weights are read to check the sampled data, including -A/-C reuse.
read_shell_parents <- function(data_dir, base_year) {
  path <- file.path(data_dir, paste0('acs_parent_units_', base_year, '.csv'))
  columns <- c('hh_id', 'parent_unit_id', 'primary_caregiver', 'employment_choice', 'employment_observed',
               'tax_unit_id1', 'tax_unit_id2', 'per_weight1', 'per_weight2',
               'hours1', 'weeks1', 'hours2', 'weeks2', 'baseline_earnings1', 'baseline_earnings2',
               'hourly_earnings1', 'hourly_earnings2', 'imputed_earnings1', 'imputed_earnings2',
               'earnings1', 'earnings2')
  parents <- fread(path, select = columns, colClasses = c(parent_unit_id = 'character'),
                   integer64 = 'double') %>% as_tibble()
  if (!all(columns %in% names(parents))) stop('Missing parent columns in ', path)
  parents
}


read_shell_sample <- function(manifest, base_year, parent_units) {

  # The manifest identifies the original 1b run, even when -N points
  # elsewhere. Look in --output-root first, then the shared run directory.
  roots <- unique(c(default_paths$roots$output, default_paths$shared_output))
  dirs <- file.path(roots, manifest$interface$run, 'estimation', 'data')
  filename <- paste0('acs_tax_states_', base_year, '.csv')
  paths <- file.path(dirs, filename)
  path <- paths[file.exists(paths)][1]
  if (is.na(path)) stop('Cannot find the tax shells\' ACS interface. Looked for ', paste(paths, collapse = ', '))
  if (!identical(unname(tools::md5sum(path)), manifest$interface$md5)) {
    stop('The shell-build ACS interface no longer matches the manifest checksum: ', path)
  }

  unit_key <- c('hh_id', 'parent_unit_id')
  units <- parent_units %>% distinct(hh_id, parent_unit_id)
  choices <- c('none', 'pt', 'ft')
  # Sampling is by household. Include every parent unit in a drawn household
  # and reject changed unit definitions instead of silently dropping records.
  states <- read_tax_state_rows(path) %>%
    filter(hh_id %in% units$hh_id) %>%
    match_shell_rows(expand_grid(units, emp_state = c(choices, 'pt_101', 'ft_101')),
                     c(unit_key, 'emp_state'), 'shell-build tax state')

  parents <- read_shell_parents(dirname(path), base_year) %>%
    filter(hh_id %in% units$hh_id) %>%
    match_shell_rows(expand_grid(units, employment_choice = choices),
                     c(unit_key, 'employment_choice'), 'shell-build parent')

  # The manifest fingerprints the tax file only. Check that the companion
  # parent file describes the same caregiver and earnings in each choice.
  base <- filter(states, emp_state %in% choices)
  earnings <- if_else(parents$primary_caregiver == 1, parents$earnings1, parents$earnings2)
  if (!isTRUE(all(earnings == as.numeric(base$earnings_pc) &
                  parents$primary_caregiver == base$primary_caregiver &
                  parents$employment_observed == base$employment_observed))) {
    stop('Parent earnings or caregiver choices disagree with the shell-build tax states in ', dirname(path))
  }

  list(parents = parents, states = states)
}


validate_shell_sample <- function(data_dir, base_year, manifest, sample_pct) {
  parents <- read_shell_parents(data_dir, base_year)
  states <- read_tax_state_rows(file.path(data_dir, paste0('acs_tax_states_', base_year, '.csv')))
  reference <- read_shell_sample(manifest, base_year, parents)

  # A full interface (or a different percentage) can have valid tax rows
  # but incorrect weights for this -a. Allow only CSV rounding of weights.
  reference$parents <- reference$parents %>%
    mutate(across(c(per_weight1, per_weight2), ~ .x / (sample_pct / 100)))

  check_rows <- function(rows, expected, state_key, label) {
    if (!setequal(names(rows), names(expected))) stop('Wrong columns in sampled ', label, ' file.')
    rows <- match_shell_rows(rows, expected, c('hh_id', 'parent_unit_id', state_key), label)
    for (column in names(expected)) {
      if (column %in% c('per_weight1', 'per_weight2')) {
        if (!isTRUE(all.equal(as.numeric(rows[[column]]), as.numeric(expected[[column]]), tolerance = 1e-12))) {
          stop('Sample weights disagree with -a ', sample_pct, '. Reuse the same -a as the source run.')
        }
      } else if (!all(vctrs::vec_equal(rows[[column]], expected[[column]], na_equal = TRUE))) {
        stop('Sampled ', label, ' column ', column, ' differs from shell-build ACS interface ',
             manifest$interface$run, '.')
      }
    }
  }
  check_rows(states, reference$states, 'emp_state', 'tax state')
  check_rows(parents, reference$parents, 'employment_choice', 'parent')
  cat('  Verified', nrow(states), 'sampled tax states against ACS interface', manifest$interface$run, '\n')
}


validate_tax_shells <- function(data_dir, base_year, demand_params_path = NULL, sample_pct = 100) {

  #----------------------------------------------------------------------------
  # Stops a run whose ACS interface or calibration does not belong to the tax
  # shells. Check full runs by file fingerprint. For a calibration sample,
  # check each row against the original, fingerprinted ACS interface.
  #
  # Params:
  #   - data_dir (chr): Run's estimation/data folder
  #   - base_year (int): ACS base year
  #   - demand_params_path (chr): demand_params YAML to check too, or NULL
  #   - sample_pct (int): ACS calibration percentage, before simulation sampling
  #
  # Returns: (chr) the shells' id, invisibly
  #----------------------------------------------------------------------------

  shell_dir <- get_tax_shell_dir(base_year)
  manifest  <- read_shell_manifest(shell_dir)

  if (sample_pct < 100) {
    validate_shell_sample(data_dir, base_year, manifest, sample_pct)
  } else {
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
           '  Reuse that interface with -A or -C, use -a 1 for a calibration smoke test,\n',
           '  or rebuild the shells on this one (src/tax_shells/README.md).')
    }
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
