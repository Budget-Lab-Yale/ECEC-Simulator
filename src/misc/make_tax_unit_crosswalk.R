#------------------------------------------------------------------------------
# make_tax_unit_crosswalk.R
#
# Converts Affordability-Index ACS tax units, AGI (Budget-Lab-Yale/
# Affordability-Index, full income chain) to 1b tax-unit crosswalk
# (serialno, sporder, tax_unit, agi, magi, agi_wages,
# acs_wages_box1, premium_tier, filer, mars, n_returns). 1b reads it as
# tax_unit_crosswalk_r1_<year>.csv beside ipums_usa.csv for ACS years where
# IPUMS lacks TAXID, ADJGINC (2024).
#
# Inputs, under <ai_income_dir>/<year>/ (Affordability-Index
# data/interim/income): tax_units_<year>.parquet (person -> unit),
# files/*_m1_<year>_federal.parquet (implicate 1 -- PUF donor returns taxed by
# pinned Tax-Simulator), contrib/donor_pool_<year>.parquet (donor pool,
# same run as federal files -- MAGI parts), taxdata/tax_units_<year>.csv
# (Tax-Data year file of pool's vintage -- only for donors missing from pool).
#
# AGI: primary returns only (dependents' own returns excluded), two returns
# of couple living together (separate or unmarried) summed, implicate 1 only -- same
# returns the tax shells run (src/tax_shells/; Anna, 2026-12-07, was mean over 5
# implicates). Unit w/o return -> 0.
# Also per unit: agi_wages (donor Box 1 wages in that AGI),
# acs_wages_box1 (unit's ACS wages, Box 1 concept), n_returns (number of
# primary returns in the unit, 0 if none); per person: premium_tier (section
# 125 premium tier of that person's own return; 0 for dependents on a
# two-return unit), filer (1 = primary or spouse). 1b passes the caregiver's
# return premium and computes Box 1 changes on the caregiver's own return,
# holding the partner's return fixed when a couple files two returns.
# Source: John Iselin's newest production income run -- R1_census (2026-12-12, D192)
# in his data/interim/weights_census/income/<year>, already in this layout --
# snapshot it (his folders get overwritten on promote). Earlier: V10_census
# (2026-12-09, D191), V9_census
# (2026-12-03, Affordability-Index 8810f30), V7_census
# published files (2026-11-30), shared model_data/Affordability-Index/v1/
# 2026113014_income_V7_census/household_tax/<year>/ linked as files/.
# tax_unit = household serial * 100 + primary filer PERNUM.
#
# --check: stale (exit 1) if any input (Tax-Data file included) newer than
# crosswalk.
#
# Usage:
#   Rscript src/misc/make_tax_unit_crosswalk.R [--check] <year> <ai_income_dir> <out.csv>
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(data.table)
})



implicate1_federal_file <- function(year_dir, year) {

  #----------------------------------------------------------------------------
  # Finds implicate 1 federal file (<variant>_m1_<year>_federal.parquet).
  #
  # Params:
  #   - year_dir (chr): <ai_income_dir>/<year>
  #   - year (int): ACS year
  #
  # Returns: (chr) path -- stops unless exactly one
  #----------------------------------------------------------------------------

  f <- list.files(file.path(year_dir, 'files'), pattern = sprintf('_m1_%d_federal[.]parquet$', year), full.names = TRUE)
  if (length(f) != 1) {
    stop(length(f), ' implicate-1 federal files (*_m1_', year, '_federal.parquet) in ', file.path(year_dir, 'files'), '\n',
         'Run the Affordability-Index income chain through tax_federal for this year first.')
  }
  f
}



build_tax_unit_crosswalk <- function(year, ai_income_dir) {

  #----------------------------------------------------------------------------
  # Builds 1b crosswalk from Affordability-Index units, AGI.
  #
  # Params:
  #   - year (int): ACS year
  #   - ai_income_dir (chr): Affordability-Index data/interim/income
  #
  # Returns: (tibble) serialno, sporder, tax_unit, agi, magi, agi_wages,
  #   acs_wages_box1, premium_tier, filer, mars, n_returns -- one row per person
  #----------------------------------------------------------------------------

  year_dir <- file.path(ai_income_dir, year)
  units <- read_parquet(
    file.path(year_dir, sprintf('tax_units_%d.parquet', year)),
    col_select = c('hh_id', 'tu_id', 'PERNUM', 'CBSERIAL', 'person_role')
  )

  fed_files <- implicate1_federal_file(year_dir, year)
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
  fed_cols <- c('tu_id', 'part', 'mars', 'is_dependent_return', 'donor_id', 'agi', 'txbl_ss', 'y_wages', 'y_wages_box1',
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

  # Couple living together filing two returns: two rows per tu_id (part 1, 2)
  # -- separate (mars 3, AI D187) or unmarried, single/HoH (AI D67) -- summed below
  unit_agi <- read_parquet(fed_files, col_select = all_of(fed_cols)) %>%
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
  # For two-return couples (part 1 = primary, part 2 = spouse), keep each
  # return's own premium tier so 1b does not pool or reassign premiums across
  # separate returns.
  two_ids <- unique(unit_agi$tu_id[duplicated(unit_agi$tu_id)])
  split_ret_prem <- unit_agi %>%
    filter(tu_id %in% two_ids)
  stopifnot(all(split_ret_prem$part %in% c(1L, 2L)))
  split_ret_prem <- split_ret_prem %>%
    transmute(
      tu_id,
      person_role        = if_else(part == 1L, 'primary', 'spouse'),
      split_premium_tier = wage_premium_tier
    )
  stopifnot(!anyDuplicated(split_ret_prem[c('tu_id', 'person_role')]))

  unit_agi <- unit_agi %>%
    mutate(magi = agi + (y_wages - y_wages_box1) + magi_exempt + (y_social_security - txbl_ss)) %>%
    as.data.table()
  unit_agi <- unit_agi[, .(
    agi               = sum(agi),
    magi              = sum(magi),
    agi_wages         = sum(y_wages_box1),
    acs_wages_box1    = sum(acs_wages_box1),
    unit_premium_tier = sum(wage_premium_tier),
    has_mfs           = any(mars == 3L),
    first_mars        = as.integer(mars[1L]),
    n_returns         = .N
  ), by = tu_id] %>%
    as_tibble() %>%
    mutate(
      # Filing status of unit's return (1 single, 2 joint, 3 separate, 4 HoH) --
      # separate filers' two rows -> 3. Couple's two unmarried returns -> 2:
      # 1b keeps the couple one unit w/ summed AGI (Anna, 2026-12-09); tax
      # shells keep the two returns apart
      mars = if_else(has_mfs, 3L, if_else(n_returns > 1L, 2L, first_mars))
    ) %>%
    select(-has_mfs, -first_mars)
  stopifnot(all(unit_agi$n_returns %in% c(1L, 2L)))
  cat('  Units w/ two returns: separate', sum(unit_agi$mars == 3L & unit_agi$n_returns > 1L),
      '| unmarried split -> joint', sum(unit_agi$mars == 2L & unit_agi$n_returns > 1L), '\n')
  cat('  Persons', nrow(units), '| units', n_distinct(units$tu_id), '| federal file', basename(fed_files),
      '| units w/o AGI', n_distinct(setdiff(units$tu_id, unit_agi$tu_id)), '\n')

  # hh_id, tu_id end in household serial, primary filer PERNUM
  out <- units %>%
    left_join(unit_agi, by = 'tu_id') %>%
    left_join(split_ret_prem, by = c('tu_id', 'person_role')) %>%
    mutate(
      n_returns    = coalesce(n_returns, 0L),
      premium_tier = if_else(n_returns > 1L, coalesce(split_premium_tier, 0), coalesce(unit_premium_tier, 0)),
      across(c(agi, magi, agi_wages, acs_wages_box1, premium_tier), ~ coalesce(.x, 0)),
      mars     = coalesce(mars, 0L),  # 0 = unit w/o return
      tax_unit = as.numeric(sub('^.*-', '', hh_id)) * 100 + as.numeric(sub('^.*-', '', tu_id)),
      serialno = as.numeric(CBSERIAL) - year * 1e9,
      is_primary_or_spouse = as.integer(person_role %in% c('primary', 'spouse'))
    )
  stopifnot(n_distinct(out$tax_unit) == n_distinct(out$tu_id))
  # Each two-return couple's per-return premiums must sum to the unit total
  split_check <- out %>%
    filter(n_returns > 1L) %>%
    group_by(tu_id) %>%
    summarise(sum_prem = sum(premium_tier), unit_prem = first(unit_premium_tier), .groups = 'drop')
  stopifnot(all(abs(split_check$sum_prem - split_check$unit_prem) < 1e-6))

  # Retain the crosswalk CSV header. The federal return's filer flag is a separate field.
  out <- out %>%
    transmute(serialno, sporder = PERNUM, tax_unit, agi, magi, agi_wages, acs_wages_box1, premium_tier,
              filer = is_primary_or_spouse, mars, n_returns)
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
    # Tax-Data file only read when a donor is missing from pool -- checked when present
    td_file  <- file.path(year_dir, 'taxdata', sprintf('tax_units_%d.csv', year))
    inputs   <- c(file.path(year_dir, sprintf('tax_units_%d.parquet', year)),
                  implicate1_federal_file(year_dir, year),
                  file.path(year_dir, 'contrib', sprintf('donor_pool_%d.parquet', year)),
                  td_file[file.exists(td_file)])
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
