#------------------------------------------------------------------------------
# nsece_read.R -- one NSECE public-use file, either survey year, selected
# columns in 2019 spelling (HH9_, HHC9_, CB9_, HB9_, WF9_). Files, year digit,
# home-file code harmonisation: 1a's get_nsece_year_settings(),
# harmonize_nsece_2024_home(). Centre-file harmonisation (enrolment, rates,
# fills) not applied -- needs whole file; callers read classroom, region,
# density, design columns only, which it leaves alone.
#
# Sourced by state_data/cluster/nsece_*.R. Run from repo root.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(data.table); library(dplyr); library(stringr); library(tibble)
})
source('src/1_processing/1a_nsece_processing.R')   # settings + harmonize fns only



nsece_read <- function(root, year, type, cols) {

  #----------------------------------------------------------------------------
  # Params:
  #   - root (chr): NSECE root holding 2019/ and 2024/
  #   - year (int): 2019 or 2024
  #   - type (chr): 'household', 'center', 'home', 'workforce'
  #   - cols (chr): columns in 2019 spelling
  # Returns: (data.table) cols, 2019 spelling; stops if any missing
  #----------------------------------------------------------------------------

  s <- get_nsece_year_settings(year)
  f <- file.path(root, s$folder, s$files[[type]])
  if (!file.exists(f)) stop('MISSING INPUT: ', f)
  harm <- s$harmonize[[type]]
  # Home recode reads both items it rewrites
  read <- if (type == 'home' && !is.null(harm)) union(cols, c('HB9_H2_NUMHELP', 'HB9_STAFF_EDUC_PRCNT_4YR')) else cols
  yr_cols <- str_replace(read, '^(HHC|HH|CB|HB|WF)9_', paste0('\\1', s$prefix_digit, '_'))
  miss <- setdiff(yr_cols, names(fread(f, nrows = 0)))
  if (length(miss)) stop(f, ' lacks ', paste(miss, collapse = ', '))
  d <- fread(f, select = yr_cols)
  setnames(d, yr_cols, read)
  if (type == 'home' && !is.null(harm)) d <- as.data.table(harm(d))
  d[, ..cols]
}
