# Rscript src/tax_shells/verify_caregivers.R <old shells/base> <new shells/base> <year> <acs_tax_states.csv>
# Verify the income, payroll and income tax contributions of the extra return
# through the same functions used by calibration and simulation.
if (sys.nframe() == 0) {
  suppressPackageStartupMessages({
    library(tidyverse)
    library(data.table)
    library(arrow, exclude = 'duration')
  })
  for (f in c('prepare_parent_units', 'get_choice_catalog', 'compute_policy_components',
              'load_scenario_policies', 'load_credit_params', 'calc_ctc', 'calc_eitc', 'stack_credits')) {
    source(file.path('src/shared_functions', paste0(f, '.R')))
  }
  args <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(args) == 4)
  year <- as.integer(args[3])
  for (name in c('child_slots.parquet', 'population_agi_stats.csv', 'credit_params.csv')) {
    read_table <- if (endsWith(name, '.csv')) fread else read_parquet
    stopifnot(isTRUE(all.equal(read_table(file.path(args[1], name)), read_table(file.path(args[2], name)))))
  }
  params <- load_credit_params(args[2], year)
  policies <- list(
    tax  = function(df, ...) df,
    eitc = function(x) calc_eitc(x, params$eitc),
    ctc  = function(x, eitc) calc_ctc(x, params$ctc, eitc)
  )
  keys <- c('hh_id', 'parent_unit_id')
  read_year <- function(dir) as.data.table(read_parquet(file.path(dir, paste0('shells_', year, '.parquet'))))
  new <- read_year(args[2])
  old <- read_year(args[1])
  # Check work incentives on every parent unit, excluding pinned caregiver units.
  states <- unique(fread(args[4], select = c(keys, 'caregiver_unit')))
  stopifnot(!anyDuplicated(states, by = keys))
  flat <- function(rows) {
    totals <- rows[, .(income = sum(magi), earnings = max(taxed_earnings_pc)),
                   by = .(hh_id, parent_unit_id, emp_state)]
    wide <- dcast(totals, hh_id + parent_unit_id ~ emp_state, value.var = c('income', 'earnings'))
    wide <- states[wide, on = keys]
    stopifnot(!anyNA(wide$caregiver_unit))
    wide[caregiver_unit == 0, .(
      pt = sum(earnings_pt > 0 & abs(income_pt - income_none) < 1e-6),
      ft = sum(earnings_ft > 0 & abs(income_ft - income_none) < 1e-6)
    )]
  }
  counts <- rbind(before = flat(old), after = flat(new), idcol = 'build')
  print(counts)
  stopifnot(counts$pt[2] == 0, counts$ft[2] == 0)
  own <- new[return_slot == 3]
  stopifnot(nrow(own) > 0, all(own$dep_status == 1), all(own$n_dep == 0))
  families <- unique(own[, ..keys])
  original <- old[families, on = keys]
  changed <- new[families, on = keys]
  stopifnot(isTRUE(all.equal(original, changed[return_slot != 3], tolerance = 1e-9)))

  # Fit a zero-care choice for every work state, comparing each family's
  # change in income taxes to the dependent's standalone liability.
  catalog <- tibble(employment_choice = EMPLOYMENT_CHOICES)
  budget <- function(rows) {
    wide <- pivot_tax_shells(rows) %>% arrange(hh_id, parent_unit_id)
    wide <- apply_tax_policies(wide, policies, n_children = 1, year = year)
    list(units = wide, taxes = compute_pre_care_taxes(wide, catalog))
  }
  a <- budget(original)
  b <- budget(changed)
  check <- function(x, y) stopifnot(length(x) == length(y), all(abs(x - y) < 1e-6))
  check(a$taxes$ctc_matrix, b$taxes$ctc_matrix)
  for (emp in EMPLOYMENT_CHOICES) {
    one <- own[emp_state == emp][order(hh_id, parent_unit_id)]
    col <- match(emp, EMPLOYMENT_CHOICES)
    for (key in keys) {
      stopifnot(identical(one[[key]], b$units[[key]]), identical(one[[key]], a$units[[key]]))
    }
    diff_col <- function(name) {
      field <- paste0(name, '.', emp)
      b$units[[field]] - a$units[[field]]
    }
    check(diff_col('agi'), one$agi)
    check(diff_col('magi'), one$magi)
    check(diff_col('payroll_tax'), one$liab_pr_hh)
    check(diff_col('employer_payroll_tax'), one$liab_pr_er)
    check(diff_col('eitc'), rep(0, nrow(one)))
    liability <- with(one, liab_pr_hh + pmax(0, liab_bc - nonref_before_ctc - nonref_after_ctc) +
                        liab_niit + liab_surtax - other_ref)
    check(b$taxes$taxes_matrix[, col] - a$taxes$taxes_matrix[, col], liability)
    cat(year, emp, nrow(one), 'dependent returns included exactly once\n')
  }
}
