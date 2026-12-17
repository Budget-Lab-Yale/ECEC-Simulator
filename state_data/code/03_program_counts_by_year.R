#------------------------------------------------------------------------------
# 03_program_counts_by_year.R -- program counts (step 4) for a base year other
# than 2019, same programs, definitions as states.R (2018-19):
#   prek              CCD public-school pre-K, school year, county file summed
#                     to state; CA, MI (PREK_FROM_NIEER): NIEER state pre-K
#                     (CA: CSPP only)
#   head_start        NIEER federal Head Start ages 3-4 in state (federal,
#                     AIAN, Migrant & Seasonal) -- yearbook series = Appendix B
#   early_head_start  OHS Head Start Program Facts, EHS funded enrollment by
#                     state (federal grantees only) + AIAN, Migrant & Seasonal
#                     EHS slots located in state (ACF service-location file,
#                     types 4, 6 -- the only state split of those programs)
#   prek_all_settings NYC only: DOE pre-K + 3-K registered, all settings
# NYC Head Start, EHS: New York's count x city's share of New York's open
# funded slots (service-location file), as states.R.
#
# Writes state_data/program_counts_<year>.csv: geo, prek, head_start,
# early_head_start, prek_all_settings -- read by get_spec() when
# PROGRAM_COUNTS_FILE set (00_build_demand_targets.R, use_base_year()).
#
# Usage (repo root): Rscript state_data/code/03_program_counts_by_year.R --year 2024
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(dplyr); library(readr) })
source('src/shared_functions/constants.R')
source('state_data/code/shared_setup.R')

# School year per base year (spring = base year)
SCHOOL_YEAR <- c('2024' = '2023-24')

# NYC pre-K, every setting (district schools, Pre-K Centers, CBOs, charters,
# family child care 3-K), per school year. 2018-19 value in states.R (Council
# Finance Division, registered October). 2023-24: NYC IBO, 'Utilization Up,
# Capacity Down' (May 2025), p. 2 -- pre-K 59,841 + 3-K 43,914 enrolled, June
# 2024 snapshot (no October 2023 register published); PDF in
# state_data/raw/NYC/.
NYC_PREK_ALL <- c('2023-24' = 59841 + 43914)   # 103,755

HSSL_FILE <- file.path('resources', 'head_start',
                       'US_HSSL__head_start_funded_slots_by_service_location__2026-09-23.csv')
NYC_COUNTY_FIPS <- with(SUBSTATE_GEOGRAPHIES$NYC, sprintf('%02d%03d', statefip, countyfip))
PREK_FROM_NIEER <- c('CA', 'MI')

# CA pre-K = CSPP alone (TK left out, states.R CA note), per school year --
# NIEER yearbook CA CSPP profile, 'Total state pre-K enrollment'. Series
# file holds CSPP + TK. MI = GSRP, series file as is (41,120 in 2023-24).
CA_CSPP <- c('2023-24' = 101335)   # State of Preschool 2024, CSPP profile



ccd_prek <- function(sy) {

  #----------------------------------------------------------------------------
  # CCD pre-K children by state, NYC (five boroughs).
  #
  # Params: sy (chr) school year, e.g. '2023-24'
  # Returns: (named num) by state postal, plus NYC
  #----------------------------------------------------------------------------

  f <- file.path('resources', 'ccd',
                 paste0('US_CCD__public_school_prekindergarten_children_by_county__', sy, '.csv'))
  d <- read_csv(f, col_types = cols(.default = 'c')) %>% mutate(n = as.numeric(pk_enrollment))
  s <- c(tapply(d$n, d$state, sum))
  c(s, NYC = sum(d$n[d$county_fips %in% NYC_COUNTY_FIPS]))
}



nieer_csv <- function(stem, sy) {

  # Returns: (tibble) NIEER by-year file, state + age 3, age 4 columns
  read_csv(file.path('resources', 'nieer', paste0(stem, sy, '.csv')), show_col_types = FALSE)
}



nyc_shares <- function() {

  #----------------------------------------------------------------------------
  # NYC share of New York's open funded slots, Head Start (types 1, 3, 5),
  # EHS (types 2, 4, 6) -- same rule, file as states.R.
  #
  # Returns: (named num) hs, ehs
  #----------------------------------------------------------------------------

  d <- read_csv(HSSL_FILE, show_col_types = FALSE) %>%
    filter(status == 'Open', state == 'NY') %>%
    mutate(nyc = county %in% paste(c('Bronx', 'Kings', 'New York', 'Queens', 'Richmond'), 'County'),
           prog = ifelse(program_type %% 2 == 1, 'hs', 'ehs'))
  s <- d %>% group_by(prog) %>% summarise(r = sum(funded_slots[nyc]) / sum(funded_slots))
  setNames(s$r, s$prog)
}



aian_mshs_ehs <- function() {

  # Returns: (named num) open AIAN, Migrant & Seasonal EHS slots by state
  d <- read_csv(HSSL_FILE, show_col_types = FALSE) %>%
    filter(status == 'Open', program_type %in% c(4, 6))
  tapply(d$funded_slots, d$state, sum)
}



build_counts <- function(year) {

  #----------------------------------------------------------------------------
  # Program counts, every geography, one base year.
  #
  # Params: year (int)
  # Returns: (tibble) geo, prek, head_start, early_head_start, prek_all_settings
  #----------------------------------------------------------------------------

  sy <- SCHOOL_YEAR[[as.character(year)]]
  geos <- names(STATE_POSTAL_TO_FIPS)

  ccd <- ccd_prek(sy)
  t2 <- nieer_csv('US_NIEER__state_prek_enrollment_age_3_4__', sy)
  prek <- setNames(unname(ccd[geos]), geos)
  prek[is.na(prek)] <- 0
  nieer_prek <- setNames(t2$prek_age3 + t2$prek_age4, t2$state)
  prek[PREK_FROM_NIEER] <- nieer_prek[PREK_FROM_NIEER]
  prek[['CA']] <- CA_CSPP[[sy]]

  hs <- nieer_csv('US_NIEER__head_start_enrollment_age_3_4__', sy)
  hs <- setNames(round(hs$hs_age3 + hs$hs_age4), hs$state)

  ohs <- read_csv(file.path('resources', 'head_start',
                            paste0('US_OHS__funded_enrollment_by_state__FY', year, '.csv')),
                  show_col_types = FALSE)
  add <- aian_mshs_ehs()
  ehs <- setNames(ohs$ehs_funded, ohs$state)
  a <- as.numeric(add[names(ehs)])
  ehs <- ehs + ifelse(is.na(a), 0, a)

  out <- tibble(geo = geos, prek = prek[geos], head_start = hs[geos],
                early_head_start = ehs[geos], prek_all_settings = NA_real_)
  if (anyNA(out[, c('prek', 'head_start', 'early_head_start')])) {
    stop('missing count for ', paste(out$geo[!complete.cases(out[, 2:4])], collapse = ', '))
  }

  sh <- nyc_shares()
  ny <- out[out$geo == 'NY', ]
  nyc <- tibble(geo = 'NYC', prek = ccd[['NYC']],
                head_start = round(ny$head_start * sh[['hs']]),
                early_head_start = round(ny$early_head_start * sh[['ehs']]),
                prek_all_settings = NYC_PREK_ALL[[sy]])
  if (is.na(nyc$prek_all_settings)) stop('NYC_PREK_ALL missing for ', sy)
  bind_rows(out, nyc)
}



main <- function(args = commandArgs(trailingOnly = TRUE)) {
  year <- as.integer(cli_value('--year', args = args))
  if (is.na(year) || !as.character(year) %in% names(SCHOOL_YEAR)) {
    stop('--year: one of ', paste(names(SCHOOL_YEAR), collapse = ', '),
         ' (2019 counts live in states.R)')
  }
  out <- build_counts(year)
  f <- file.path(STATE_DATA_ROOT, paste0('program_counts_', year, '.csv'))
  con <- file(f, 'wb'); write.csv(out, con, row.names = FALSE, quote = FALSE, na = ''); close(con)
  cat('wrote', f, '--', nrow(out), 'geographies; totals (states + DC): prek',
      sum(out$prek[out$geo != 'NYC']), 'HS', sum(out$head_start[out$geo != 'NYC']),
      'EHS', sum(out$early_head_start[out$geo != 'NYC']), '\n')
}

if (sys.nframe() == 0) main()
