#------------------------------------------------------------------------------
# make_tax_unit_crosswalk.R
#
# Converts Affordability-Index ACS tax units, AGI (Budget-Lab-Yale/
# Affordability-Index, full income chain) to 1b tax-unit crosswalk
# (serialno, sporder, tax_unit, agi, magi, agi_wages,
# acs_wages_box1, premium_tier, filer). 1b reads it as
# tax_unit_crosswalk_magi_<year>.csv beside ipums_usa.csv for ACS years where
# IPUMS lacks TAXID, ADJGINC (2024).
#
# Inputs, under <ai_income_dir>/<year>/ (Affordability-Index
# data/interim/income): tax_units_<year>.parquet (person -> unit),
# files/*_federal.parquet (one per implicate -- PUF donor returns taxed by
# pinned Tax-Simulator), contrib/donor_pool_<year>.parquet (donor pool,
# same run as federal files -- MAGI parts), taxdata/tax_units_<year>.csv
# (Tax-Data year file of pool's vintage -- only for donors missing from pool).
#
# AGI: primary returns only (dependents' own returns excluded), married-
# filing-separately rows summed, mean over implicates; unit w/o return -> 0.
# Also per unit: agi_wages (donor Box 1 wages in that AGI, same averaging),
# acs_wages_box1 (unit's ACS wages, Box 1 concept), premium_tier (section 125
# premium tier); per person: filer (1 = primary or spouse). 1b uses these to
# move AGI by taxable, not gross, wages in unchosen work choices.
# Final files (John Iselin, 2026-11-30): shared model_data/Affordability-Index/
# v1/2026113014_income_V7_census/household_tax/<year>/ -- link as
# <ai_income_dir>/<year>/files beside interim tax_units_<year>.parquet. tax_unit = household serial * 100 +
# primary filer PERNUM.
#
# --check: stale (exit 1) if any input newer than crosswalk.
#
# Usage:
#   Rscript src/misc/make_tax_unit_crosswalk.R [--check] <year> <ai_income_dir> <out.csv>
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(data.table)
})



build_tax_unit_crosswalk <- function(year, ai_income_dir) {

  #----------------------------------------------------------------------------
  # Builds 1b crosswalk from Affordability-Index units, AGI.
  #
  # Params:
  #   - year (int): ACS year
  #   - ai_income_dir (chr): Affordability-Index data/interim/income
  #
  # Returns: (tibble) serialno, sporder, tax_unit, agi, magi, agi_wages,
  #   acs_wages_box1, premium_tier, filer -- one row per person
  #----------------------------------------------------------------------------

  year_dir <- file.path(ai_income_dir, year)
  units <- read_parquet(
    file.path(year_dir, sprintf('tax_units_%d.parquet', year)),
    col_select = c('hh_id', 'tu_id', 'PERNUM', 'CBSERIAL', 'person_role')
  )

  fed_files <- list.files(file.path(year_dir, 'files'), pattern = '_federal[.]parquet$', full.names = TRUE)
  if (length(fed_files) == 0) {
    stop('No *_federal.parquet files in ', file.path(year_dir, 'files'), '\n',
         'Run the Affordability-Index income chain through tax_federal for this year first.')
  }
  # Wage parts of AGI, for 1b's work-choice AGI: agi_wages = matched donor's
  # Box 1 wages (wage part of agi), acs_wages_box1 = unit's ACS wages on Box 1
  # concept (donor matched on these), premium_tier = unit's section 125
  # premium tier (0 = none) -- see compute_box1_wages()
  # MAGI (utility, demand policy income; Harris/John/Anna meeting 2026-12-04) =
  # AGI + pre-tax retirement deferrals, health premiums (donor's compensation
  # y_wages minus Box 1 y_wages_box1 -- AI D72 gross-up) + tax-exempt interest
  # + nontaxable pensions (gross minus taxable) + nontaxable Social Security
  # (donor gross benefit y_social_security, AI D77, minus calculator txbl_ss).
  # Federal file lacks exempt_int, pension split -- from AI donor pool by donor_id
  fed_cols <- c('tu_id', 'is_dependent_return', 'donor_id', 'agi', 'txbl_ss', 'y_wages', 'y_wages_box1',
                'y_social_security', 'acs_wages_box1', 'wage_premium_tier')
  miss <- setdiff(fed_cols, names(open_dataset(fed_files[1])$schema))
  if (length(miss) > 0) {
    stop('Federal file lacks ', paste(miss, collapse = ', '), ': ', fed_files[1], '\n',
         'Needs an Affordability-Index income chain with the Box 1 wage concept (D68, D72, D77).')
  }
  pool_file <- file.path(year_dir, 'contrib', sprintf('donor_pool_%d.parquet', year))
  pool_cols <- c('id', 'exempt_int', 'gross_pens_dist', 'txbl_pens_dist')
  if (!file.exists(pool_file)) {
    stop('No Affordability-Index donor pool: ', pool_file, '\n',
         'Link the income run\'s contrib/ folder (same run as the federal files) as <ai_income_dir>/<year>/contrib.')
  }
  miss <- setdiff(pool_cols, names(open_dataset(pool_file)$schema))
  if (length(miss) > 0) stop('Donor pool lacks ', paste(miss, collapse = ', '), ': ', pool_file)
  pool <- read_parquet(pool_file, col_select = all_of(pool_cols)) %>%
    transmute(donor_id = as.integer(id),
              magi_exempt = exempt_int + gross_pens_dist - txbl_pens_dist)

  # Married filing separately: two rows per tu_id (part 1, 2) -- sum within
  # implicate, then mean over implicates. ACS-side wages, tier same in every
  # implicate (set before donor match)
  unit_agi <- bind_rows(lapply(seq_along(fed_files), function(k) {
      read_parquet(fed_files[k], col_select = all_of(fed_cols)) %>% mutate(imp = k)
    })) %>%
    filter(!is_dependent_return) %>%
    mutate(donor_id = as.integer(donor_id)) %>%
    left_join(pool, by = 'donor_id')
  # Pool rebuilt after published 2026113014 files: ~0.04% of their returns
  # (3,479 2019, 2,714 2024, all implicates) have donor no longer in it. Those
  # donors read from Tax-Data year file pool was drawn from (link as
  # <ai_income_dir>/<year>/taxdata/tax_units_<year>.csv -- rebuild 2026111310:
  # every pool donor there w/ same exempt_int, pension split; every missing
  # donor there, reproduces published y_interest, y_pensions; m1204 td.out)
  n_miss <- sum(is.na(unit_agi$magi_exempt))
  cat('  Returns w/ donor not in donor pool:', n_miss, sprintf('(%.3f%%)', 100 * n_miss / nrow(unit_agi)), '\n')
  if (n_miss > 0) {
    td_file <- file.path(year_dir, 'taxdata', sprintf('tax_units_%d.csv', year))
    if (!file.exists(td_file)) {
      stop(n_miss, ' return(s) with donor not in donor pool, no Tax-Data file: ', td_file, '\n',
           'Link the Tax-Data vintage of the donor pool (donor_vintage) as <ai_income_dir>/<year>/taxdata.')
    }
    td <- fread(td_file, select = pool_cols) %>%
      transmute(donor_id = as.integer(id), magi_exempt_td = exempt_int + gross_pens_dist - txbl_pens_dist)
    unit_agi <- unit_agi %>%
      left_join(td, by = 'donor_id') %>%
      mutate(magi_exempt = coalesce(magi_exempt, magi_exempt_td)) %>%
      select(-magi_exempt_td)
    if (anyNA(unit_agi$magi_exempt)) {
      stop(sum(is.na(unit_agi$magi_exempt)), ' return(s) with donor in neither donor pool nor Tax-Data: ', td_file)
    }
  }
  unit_agi <- unit_agi %>%
    mutate(magi =agi + (y_wages - y_wages_box1) + magi_exempt + (y_social_security - txbl_ss)) %>%
    group_by(tu_id, imp) %>%
    summarise(agi = sum(agi), magi = sum(magi), agi_wages = sum(y_wages_box1), acs_wages_box1 = sum(acs_wages_box1),
              premium_tier = sum(wage_premium_tier), .groups = 'drop') %>%
    group_by(tu_id) %>%
    summarise(agi = sum(agi) / length(fed_files), magi = sum(magi) / length(fed_files),
              agi_wages = sum(agi_wages) / length(fed_files),
              acs_wages_box1 = first(acs_wages_box1), premium_tier = first(premium_tier), .groups = 'drop')
  cat('  Persons', nrow(units), '| units', n_distinct(units$tu_id), '| federal files', length(fed_files),
      '| units w/o AGI', n_distinct(setdiff(units$tu_id, unit_agi$tu_id)), '\n')

  # hh_id, tu_id end in household serial, primary filer PERNUM
  out <- units %>%
    left_join(unit_agi, by = 'tu_id') %>%
    mutate(
      across(c(agi, magi, agi_wages, acs_wages_box1, premium_tier), ~ coalesce(.x, 0)),
      tax_unit = as.numeric(sub('^.*-', '', hh_id)) * 100 + as.numeric(sub('^.*-', '', tu_id)),
      serialno = as.numeric(CBSERIAL) - year * 1e9,
      filer    = as.integer(person_role %in% c('primary', 'spouse'))
    )
  stopifnot(n_distinct(out$tax_unit) == n_distinct(out$tu_id))

  out <- out %>%
    transmute(serialno, sporder = PERNUM, tax_unit, agi, magi, agi_wages, acs_wages_box1, premium_tier, filer)
  stopifnot(!anyNA(out))
  out
}



if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  check_only <- length(args) > 0 && args[1] == '--check'
  if (check_only) args <- args[-1]
  if (length(args) != 3) {
    stop('Usage: Rscript src/misc/make_tax_unit_crosswalk.R [--check] <year> <ai_income_dir> <out.csv>')
  }
  year <- as.integer(args[1])

  if (check_only) {
    year_dir <- file.path(args[2], year)
    inputs   <- c(file.path(year_dir, sprintf('tax_units_%d.parquet', year)),
                  list.files(file.path(year_dir, 'files'), pattern = '_federal[.]parquet$', full.names = TRUE),
                  file.path(year_dir, 'contrib', sprintf('donor_pool_%d.parquet', year)))
    newer    <- inputs[!file.exists(args[3]) | file.mtime(inputs) > file.mtime(args[3])]
    if (length(newer) == 0) {
      cat('Crosswalk', year, 'is current.\n')
    } else {
      cat('Crosswalk', year, 'is STALE. Newer inputs:\n', paste0('  ', newer, '\n'))
      cat('Rebuild: Rscript src/misc/make_tax_unit_crosswalk.R', year, args[2], args[3], '\n')
      quit(status = 1)
    }
  } else {
    crosswalk <- build_tax_unit_crosswalk(year, args[2])
    fwrite(crosswalk, args[3])
    cat('Wrote', args[3], ':', nrow(crosswalk), 'persons,', n_distinct(crosswalk$tax_unit), 'tax units\n')
  }
}
