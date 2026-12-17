#------------------------------------------------------------------------------
# nieer_enrollment_by_year.R -- one school year of NIEER state enrolment, in
# 2018-19 file layouts, from NIEER yearbook data series (2002-2025 yearbooks;
# copied from Affordability-Index data/raw/nieer, NIEER State of Preschool
# 2025 data downloads).
#
# Yearbook label = spring of school year (2019 -> 2018-19, 2024 -> 2023-24).
# Check: 2019 rows reproduce shipped 2018-19 files -- state pre-K 48 of 51
# states (AL, CT, NE, VT revised in series), Head Start 3-4 = states.R
# head_start (Appendix B funded slots) 44 of 50 exact, rest +-1.
#
# Writes resources/nieer/:
#   US_NIEER__state_prek_enrollment_age_3_4__<sy>.csv   state, prek_age3, prek_age4
#   US_NIEER__head_start_enrollment_age_3_4__<sy>.csv   state, hs_age3, hs_age4
#     (federal HS funded slots in state, ages 3-4 -- Appendix B row)
#   US_NIEER__special_education_age_3_4__<sy>.csv       state, sped_age3, sped_age4
# State rows only (program name blank); 'Data not available' -> NA.
#
# Usage (repo root): Rscript resources/nieer/nieer_enrollment_by_year.R --year 2024
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

DIR    <- file.path('resources', 'nieer')
SERIES <- c(prek = 'US_NIEER__state_prek_enrollment_by_age_series__2002-2025.xlsx',
            hs   = 'US_NIEER__federal_head_start_enrollment_by_age_series__2002-2025.xlsx',
            sped = 'US_NIEER__special_education_enrollment_by_age_series__2002-2025.xlsx')
# Variable -> output column, per series
VARS <- list(
  prek = c('Number of 3-year-olds Enrolled in State Pre-K' = 'prek_age3',
           'Number of 4-year-olds Enrolled in State Pre-K' = 'prek_age4'),
  hs   = c('Number of 3-year-olds Enrolled in Head Start in state' = 'hs_age3',
           'Number of 4-year-olds Enrolled in Head Start in state' = 'hs_age4'),
  sped = c('Number of 3-year-olds Receiving Special Education in state' = 'sped_age3',
           'Number of 4-year-olds Receiving Special Education in state' = 'sped_age4'))
OUT_STEM <- c(prek = 'US_NIEER__state_prek_enrollment_age_3_4__',
              hs   = 'US_NIEER__head_start_enrollment_age_3_4__',
              sped = 'US_NIEER__special_education_age_3_4__')



read_series <- function(key, yearbook) {

  #----------------------------------------------------------------------------
  # Params: key (chr) SERIES name; yearbook (int) NIEER yearbook year
  # Returns: (tibble) state (postal), one column per VARS[[key]]
  #----------------------------------------------------------------------------

  d <- suppressWarnings(readxl::read_excel(file.path(DIR, SERIES[[key]]), .name_repair = 'minimal'))
  names(d) <- c('year', 'state_name', 'program', 'var', 'n')
  ab <- c(setNames(state.abb, state.name), 'District of Columbia' = 'DC')
  # 50 states + DC (series also holds Guam, National)
  x <- d %>% filter(year == yearbook, is.na(program), var %in% names(VARS[[key]]), state_name %in% names(ab)) %>%
    distinct(state_name, var, n) %>%
    mutate(state = unname(ab[state_name]), col = unname(VARS[[key]][var]),
           n = suppressWarnings(as.numeric(n)))
  if (anyNA(x$state)) stop(key, ': unknown state names: ', paste(unique(x$state_name[is.na(x$state)]), collapse = ', '))
  dup <- x %>% count(state, col) %>% filter(n > 1)
  if (nrow(dup)) stop(key, ': several state rows for ', paste(dup$state, collapse = ', '))
  x %>% select(state, col, n) %>% pivot_wider(names_from = col, values_from = n) %>%
    select(state, all_of(unname(VARS[[key]]))) %>% arrange(state)
}



main <- function() {
  a <- commandArgs(TRUE)
  yearbook <- if ('--year' %in% a) as.integer(a[which(a == '--year') + 1]) else stop('pass --year <base year>')
  # 2018-19 files read by hand from 2019 yearbook PDF -- kept, not rewritten
  if (yearbook <= 2019L) stop('--year ', yearbook, ': 2018-19 inputs come from the 2019 yearbook PDF')
  sy <- paste0(yearbook - 1, '-', substr(yearbook, 3, 4))
  for (key in names(SERIES)) {
    x <- read_series(key, yearbook)
    if (nrow(x) != 51) stop(key, ': ', nrow(x), ' state rows, expected 51')
    f <- file.path(DIR, paste0(OUT_STEM[[key]], sy, '.csv'))
    write_csv(x, f, na = '')
    cat('wrote ', f, ' (', nrow(x), ' states; NA cells ', sum(is.na(x[-1])), ')\n', sep = '')
  }
}



if (sys.nframe() == 0) main()
