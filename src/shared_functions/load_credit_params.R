load_credit_params <- function(shell_dir, year) {

  #----------------------------------------------------------------------------
  # One year's child tax, earned income and child care credit law, from the
  # tax shells' credit_params.csv (written from the pinned tax calculator).
  #
  # Params:
  #   - shell_dir (chr): Tax-shell folder of the survey year
  #   - year (int): Simulation year
  #
  # Returns: (list) ctc, eitc, cdctc -- each a list of parameters, every
  #   parameter a vector over filing status 1 single, 2 joint, 3 separate,
  #   4 head of household
  #----------------------------------------------------------------------------

  path <- file.path(shell_dir, 'credit_params.csv')
  if (!file.exists(path)) {
    stop('No credit parameters: ', path, '\n',
         'Build the tax shells (src/tax_shells/README.md) or point --tax-shells-dir at a finished set.')
  }

  target_year <- as.integer(year)
  law <- fread(path, na.strings = 'NA')
  law <- law[law$year == target_year & law$credit %in% c('ctc', 'eitc', 'cdctc'), ]
  if (nrow(law) == 0) stop('credit_params.csv has no law for ', target_year, ': ', path)

  lapply(split(law, law$credit), function(section) {
    section <- section[order(section$filing_status), ]
    lapply(split(as.numeric(section$value), section$param), function(x) {
      stopifnot(length(x) == 4)
      x
    })
  })
}
