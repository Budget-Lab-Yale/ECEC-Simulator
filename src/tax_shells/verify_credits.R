#------------------------------------------------------------------------------
# verify_credits.R
#
# Check 2, model half: model's R credit functions vs pinned calculator on
# same returns (verify_credits.py writes both).
#   Test A -- child tax credit, earned income credit (child care credit off)
#   Test B -- all three, over a grid of care expenses
#
# Usage: Rscript src/tax_shells/verify_credits.R <verify_dir> <base> <years...>
#------------------------------------------------------------------------------

# main.R sources every file under src/; run only when called directly
if (sys.nframe() == 0) {

  suppressPackageStartupMessages({
    library(tidyverse)
    library(data.table)
    library(arrow, exclude = 'duration')
  })
  for (f in c('calc_eitc', 'calc_ctc', 'calc_cdctc', 'stack_credits', 'load_credit_params')) {
    source(file.path('src/shared_functions', paste0(f, '.R')))
  }
  policy <- function(dir, fn) {
    e <- new.env()
    source(file.path('config', dir, 'baseline.R'), local = e)
    get(fn, e)
  }
  do_eitc_policy  <- policy('policy_eitc', 'do_eitc_policy')
  do_ctc_policy   <- policy('policy_ctc', 'do_ctc_policy')
  do_cdctc_policy <- policy('cdctc', 'do_cdctc_policy')

  args  <- commandArgs(trailingOnly = TRUE)
  dir   <- args[1]
  base  <- args[2]
  years <- as.integer(args[-(1:2)])
  rows  <- list()

  # One comparison: error in dollars by kind of return
  compare <- function(test, year, d, model, calc, what, note = '') {
    err <- abs(model - calc)
    bind_rows(
      tibble(kind = d$kind, emp_state = d$emp_state, err = err, calc = calc),
      tibble(kind = 'Three or more CTC children', emp_state = d$emp_state[d$many_ctc], err = err[d$many_ctc], calc = calc[d$many_ctc]),
      tibble(kind = 'All', emp_state = d$emp_state, err = err, calc = calc)
    ) %>%
      group_by(kind, emp_state) %>%
      summarise(n = n(), max_error = max(err), mean_error = mean(err), over_1_dollar = sum(err > 1),
                mean_amount = mean(calc), nonzero = sum(calc != 0), .groups = 'drop') %>%
      mutate(test = test, base = !!base, year = year, what = what, note = note, .before = 1)
  }

  for (year in years) {
    d <- read_parquet(file.path(dir, sprintf('credits_%s_%d.parquet', base, year)))
    tmp <- file.path(tempdir(), year)
    dir.create(tmp, showWarnings = FALSE)
    file.copy(file.path(dir, sprintf('credit_params_%s_%d.csv', base, year)), file.path(tmp, 'credit_params.csv'), overwrite = TRUE)
    params <- load_credit_params(tmp, year)

    # Calculator's dependent counts (three youngest)
    r <- d %>% mutate(n_dep_ctc_young = n3_young, n_dep_ctc_old = n3_old, n_dep_odc = n3_odc)
    eitc <- do_eitc_policy(r, params)
    ctc  <- do_ctc_policy(r, params, eitc)
    net  <- function(st, cdctc) {
      r$liab_bc - st$nonref_used - st$ctc_nonref - cdctc + r$liab_niit + r$liab_surtax - r$other_ref - eitc - st$ctc_ref
    }

    # Returns where calculator's charitable form changes with credits on
    same_leg <- abs(d$A.agi - d$agi) < 0.01
    st <- stack_credits(r$liab_bc, r$nonref_before_ctc, r$nonref_after_ctc, 0, ctc$ctc_qc, ctc$ctc_odc, ctc$ctc_ref_cap)
    rows <- c(rows, list(
      compare('A', year, d, eitc, d$A.eitc, 'eitc'),
      compare('A', year, d, st$ctc_nonref + st$ctc_ref, d$A.ctc_nonref + d$A.ctc_ref, 'ctc'),
      compare('A', year, d, net(st, 0), d$A.liab_iit_net, 'net income tax'),
      compare('A', year, d[same_leg, ], net(st, 0)[same_leg], d$A.liab_iit_net[same_leg], 'net income tax', 'same charitable form')
    ))
    # Full dependent counts: the model's own credit, where returns have four or more
    eitc_full <- do_eitc_policy(d, params)
    ctc_full  <- do_ctc_policy(d, params, eitc_full)
    st_full   <- stack_credits(d$liab_bc, d$nonref_before_ctc, d$nonref_after_ctc, 0, ctc_full$ctc_qc, ctc_full$ctc_odc, ctc_full$ctc_ref_cap)
    rows <- c(rows, list(compare('A', year, d, st_full$ctc_nonref + st_full$ctc_ref, d$A.ctc_nonref + d$A.ctc_ref, 'ctc', 'all dependents counted')))

    # Test B: take-up returns, filing statuses the model pays (IRC 21(e)(2))
    for (care in c('0', '1500', '3000', '6000', '12000', 'puf')) {
      b <- function(col) d[[paste0('B', care, '.', col)]]
      limit <- if_else(r$filing_status == 2, pmin(r$earned_inc1, r$earned_inc2), r$earned_inc1)
      credit <- do_cdctc_policy(
        expenses = matrix(b('care_exp'), ncol = 1),
        state    = list(agi = r$agi, earned_limit = limit, filer = 1,
                        filing_status = r$filing_status, n_children = r$n3_u13),
        tax_room = pmax(0, r$liab_bc - r$nonref_before_cdctc),
        params   = params
      )
      cd <- as.numeric(credit$nonref)
      st_b <- stack_credits(r$liab_bc, r$nonref_before_ctc, r$nonref_after_ctc, cd, ctc$ctc_qc, ctc$ctc_odc, ctc$ctc_ref_cap)
      use <- d$takeup & d$filing_status != 3 & abs(b('agi') - d$agi) < 0.01
      tag <- paste('care expenses', care)
      rows <- c(rows, list(
        compare('B', year, d[use, ], cd[use], (b('cdctc_nonref') + b('cdctc_ref'))[use], 'cdctc', tag),
        compare('B', year, d[use, ], (st_b$ctc_nonref + st_b$ctc_ref)[use], (b('ctc_nonref') + b('ctc_ref'))[use], 'ctc', tag),
        compare('B', year, d[use, ], net(st_b, cd)[use], b('liab_iit_net')[use], 'net income tax', tag)
      ))
    }
    cat(base, year, 'compared', nrow(d), 'return-states\n')
  }

  options(width = 200)
  out <- bind_rows(rows)
  write_csv(out, file.path(dir, sprintf('credit_parity_%s.csv', base)))
  out %>%
    group_by(test, what, note, kind) %>%
    summarise(mean_error = weighted.mean(mean_error, n), mean_amount = weighted.mean(mean_amount, n), n = sum(n), nonzero = sum(nonzero),
              max_error = max(max_error), over_1_dollar = sum(over_1_dollar), .groups = 'drop') %>%
    as.data.frame() %>%
    print(digits = 4, row.names = FALSE)
}
