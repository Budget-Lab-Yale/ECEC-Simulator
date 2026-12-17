STATE_INPUT_DIR <- file.path('config', 'state')

# Base-year state inputs keyed by year as main keys national ones
# (supply_2019.yaml): <kind>/<GEO>_<year>.<ext>. Employment paths span all
# years -- one file per geo, no year.
STATE_INPUT_EXT <- c(demand = 'csv', demand_counts = 'csv', supply = 'yaml', employment = 'csv')



state_input_path <- function(kind, geo, year = NULL) {

  #----------------------------------------------------------------------------
  # Path of one state input file.
  #
  # Params:
  #   - kind (chr): demand, demand_counts, supply, or employment
  #   - geo (chr): USPS code or sub-state code (NYC)
  #   - year (int): base year (NSECE survey year); ignored for employment,
  #     required otherwise
  #
  # Returns: (chr) config/state/<kind>/<GEO>_<year>.<ext>
  #----------------------------------------------------------------------------

  if (!kind %in% names(STATE_INPUT_EXT)) {
    stop('Unknown state input kind: ', kind, '. Use one of: ', paste(names(STATE_INPUT_EXT), collapse = ', '))
  }
  if (kind == 'employment') {
    return(file.path(STATE_INPUT_DIR, kind, paste0(geo, '.', STATE_INPUT_EXT[[kind]])))
  }
  if (is.null(year) || length(year) != 1 || is.na(year)) {
    stop('state_input_path(', kind, '): base year required')
  }
  file.path(STATE_INPUT_DIR, kind, paste0(geo, '_', as.integer(year), '.', STATE_INPUT_EXT[[kind]]))
}



state_input_files <- function(kind, year) {

  #----------------------------------------------------------------------------
  # Every state input file of one kind and base year.
  #
  # Params:
  #   - kind (chr): demand, demand_counts, or supply
  #   - year (int): base year
  #
  # Returns: (chr) paths, sorted; names = geo codes
  #----------------------------------------------------------------------------

  pat <- paste0('_', as.integer(year), '\\.', STATE_INPUT_EXT[[kind]], '$')
  f <- sort(list.files(file.path(STATE_INPUT_DIR, kind), pattern = pat, full.names = TRUE))
  setNames(f, sub(pat, '', basename(f)))
}
