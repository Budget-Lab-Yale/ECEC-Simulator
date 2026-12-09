#------------------------------------------------------------------------------
# make_acs_puf_tax_donors.R -- ECEC tax donor files from Affordability-Index
# ACS-PUF returns (Anna, 2026-12-01: "tax donor should be these acs-puf files
# run through the taxsim")
#
# Each ACS tax unit's return in John Iselin's income build (implicate 1) =
# Tax-Data rebuild record (donor_id) w/ unit's signature (filing status,
# dependents, ages) written over it. For year Y: same donor_id's Tax-Data
# lines for Y, same signature, through John's pinned Tax-Simulator (pin in his
# config/income/tax_simulator_pin.csv -- 41ab251 for V9_census, V10_census, 70aafa8 V7),
# baseline law w/ CDCTC off (ECEC computes CDCTC itself). MTR schedule over
# wage percentiles = Tax-Simulator mtr-all-type (9c107ff) calc_mtrs_all(),
# pr = F -- same as old donors (Tax-Simulator 202512180813 baseline_ex_cdctc).
# Output matches Tax-Simulator layout: static/detail/<Y>.csv,
# static/supplemental/percentiles_<Y>.csv -- point Tax-Simulator in
# config/default_paths.yaml at it.
#
# Years: 2019 from 2019 ACS units; 2024-2055 from 2024 ACS units (same units,
# signatures, weights every year; Tax-Data ages incomes).
#
# Returns, signatures: snapshot of one Affordability-Index income run, same
# layout make_tax_unit_crosswalk.R reads -- <income_dir>/<base>/files/
# B_m1_<base>_federal.parquet (implicate 1), <income_dir>/<base>/contrib/
# signatures_<base>.parquet. Copied from John's data/interim/weights_census/
# income/<base> (V10_census since 2026-12-09, V9_census 2026-12-07, V7_census = published
# household_tax files) -- his folders get overwritten on promote. Bouchet only.
# Stages:
#   prep  <Y> <base>            overlay, chunk, percentile grid
#   calc  <Y> <base> <chunk>    taxes + 32 MTR passes for one chunk (array)
#   merge <Y> <base>            bind chunks -> detail/<Y>.csv
#   check <base>                round trip vs John's liab_iit_net (default law;
#                               exact on 20k rows, 2019 + 2024, 2026-12-01)
#   record <run> [donor_dir]    source_run.csv in donor_dir (default: this
#                               build's out folder) -- size, mtime, md5 of
#                               John's live files for each base year; stops
#                               unless snapshot = live. main.R
#                               check_tax_inputs_current() compares live
#                               files to it every run
# Run w/ module R/4.4.1-foss-2022b, R_LIBS_USER=~/R/libs,
# GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=safe.directory GIT_CONFIG_VALUE_0='*'.
# ~5 s per 20k records per pass; 100k-row chunks ~15 min.
#------------------------------------------------------------------------------

# Runs only from Rscript -- main.R sources every file under src/
if (sys.nframe() == 0) {

args  <- commandArgs(trailingOnly = TRUE)
stage <- args[1]

# Machine paths from config/tax_donor_paths.yaml (git-ignored) -- copy
# config/tax_donor_paths.example.yaml, fill in
path_file <- 'config/tax_donor_paths.yaml'
if (!file.exists(path_file)) {
  stop('Missing ', path_file, ' -- copy config/tax_donor_paths.example.yaml to it and fill in the Bouchet paths, ',
       'then run from the repo root.')
}
P     <- yaml::read_yaml(path_file)
A     <- P$work_dir             # work + output root for this build
JR    <- P$affordability_index  # John Iselin's Affordability-Index clone
TS    <- P$tax_simulator        # John's pinned Tax-Simulator clone, at income run's pin
AI    <- P$income_dir           # income run snapshot: <base>/files, <base>/contrib
TD    <- P$tax_data             # income run's donor vintage (V7, V9, V10: Tax-Data rebuild 2026111310 issue33 run3)
OUT   <- file.path(A, 'out', 'baseline_ex_cdctc', 'static')
CHUNK_ROWS <- 100000
BATCH_ROWS <- 50000

# Household sample rates (1 = every household; 20k records ~5 s a pass) -- weight / rate
RATE_KIDS  <- 1
RATE_OTHER <- 1

suppressPackageStartupMessages({
  library(dplyr); library(arrow); library(readr); library(data.table); library(tidyr)
})
setwd(JR)
source('R/00_utils.R'); source('R/00_inputs.R'); source('R/03_income/06_tax_contrib.R')



load_sim <- function(year) {
  # John's load_simulator() w/o pin assert (his checkout, read only), w/o
  # usincometaxes, dineq (not used by do_taxes)
  macro_root <- dirname(resolve_input('macro_projections')$path)
  old <- setwd(TS); on.exit(setwd(old), add = TRUE)
  req <- setdiff(readLines('requirements.txt'), c('usincometaxes', 'dineq'))
  suppressPackageStartupMessages(invisible(lapply(req, library, character.only = TRUE)))
  assign('return_vars', list(), envir = globalenv())
  f <- list.files('src', recursive = TRUE, pattern = '\\.[Rr]$')
  f <- setdiff(f[!startsWith(f, 'slurm/') & !startsWith(f, 'tests/') & !startsWith(f, 'behavior/')], 'main.R')
  for (x in f) source(file.path('src', x))
  vat <- tibble(year = 1970:2100, cpi_factor = 1, gdp_deflator_factor = 1)
  indexes <- generate_indexes(macro_root, vat)
  tax_law <- build_tax_law_from_id('default', years = as.integer(year), indexes = indexes)
  commit <- system(paste('git -C', TS, 'rev-parse HEAD'), intern = TRUE)
  cat('Tax-Simulator', commit, '| macro', macro_root, '\n')
  list(root = TS, commit = commit, tax_law_id = 'default', year = as.integer(year),
       tax_law = tax_law, indexes = indexes, vat = vat,
       vars_1040 = fed_calc_vars(incl_payroll = FALSE), vars_payroll = return_vars$calc_pr)
}



cdctc_off <- function(sim) {
  # ex-CDCTC law: expense limit 0 -> no credit
  cols <- grep('^cdctc\\.exp_limit', names(sim$tax_law), value = TRUE)
  if (length(cols) == 0) stop('no cdctc.exp_limit column in tax law: ', paste(grep('cdctc', names(sim$tax_law), value = TRUE), collapse = ' '))
  for (c in cols) sim$tax_law[[c]] <- 0
  cat('CDCTC off via', paste(cols, collapse = ', '), '\n')
  sim
}



build_records <- function(year, base, rows) {
  # Overlay each row's signature on its donor's year-Y Tax-Data lines
  sigs <- read_parquet(file.path(AI, base, 'contrib', sprintf('signatures_%d.parquet', base)))
  # file columns that are also Tax-Data columns -- rename / drop before join
  rows <- rows %>% rename(f_mars = mars, f_n_dep = n_dep) %>% select(-any_of('filer'))
  k <- rows %>% left_join(sigs %>% select(-sig_key) %>% rename_with(~ paste0('sig_', .x), all_of(.SIG_COLS)), by = 'sig_id')
  if (anyNA(k$sig_mars)) stop(sum(is.na(k$sig_mars)), ' rows w/o signature')
  bad <- sum(k$sig_mars != k$f_mars | k$sig_n_dep != k$f_n_dep)
  cat('signature check: mars/n_dep mismatch', bad, 'of', nrow(k), '\n')
  if (bad > 0) stop('signatures do not match file')

  dpath <- file.path(TD, sprintf('tax_units_%d.csv', year))
  donors <- read_csv_arrow(dpath) %>% filter(id %in% unique(k$donor_id)) %>%
    mutate(across(where(function(x) all(is.na(x))), as.numeric))
  ids <- read_csv_arrow(dpath, col_select = c('id', 'weight'))
  pos <- sort(ids$id[ids$weight > 0])
  donors$rng_rank <- match(donors$id, pos)
  # zero-weight donor in this year -> rank after positive ones (draw key only)
  na_r <- is.na(donors$rng_rank)
  donors$rng_rank[na_r] <- length(pos) + match(donors$id[na_r], sort(ids$id))
  miss <- setdiff(unique(k$donor_id), donors$id)
  cat('donors: ', n_distinct(k$donor_id), ' needed, ', length(miss), ' absent from ', basename(dpath),
      ', ', sum(na_r), ' zero weight\n', sep = '')
  # Dropping these would lose their households' weight -- stop instead (0 in
  # every year 2019-2055 of V7_census build, 2026-12-01)
  if (length(miss) > 0) {
    stop(length(miss), ' donor(s) absent from ', dpath, ' (e.g. ', paste(head(miss, 5), collapse = ', '), ')\n',
         'Point tax_data in config/tax_donor_paths.yaml at the income run\'s Tax-Data vintage.')
  }

  k <- k %>% left_join(donors %>% rename(donor_weight = weight), by = c('donor_id' = 'id'))
  fs_diff <- sum(k$filing_status != k$sig_mars)
  cat('donor filing status differs from signature (year ', year, '): ', fs_diff, ' -- set to signature\n', sep = '')
  k$filing_status <- k$sig_mars

  sig_rows   <- k %>% select(all_of(paste0('sig_', .SIG_COLS))) %>% rename_with(~ sub('^sig_', '', .x))
  donor_rows <- k %>% select(-all_of(paste0('sig_', .SIG_COLS))) %>% mutate(id = donor_id)
  overlay_signature(donor_rows, sig_rows, read_contrib_params())
}



read_returns <- function(base) {
  # Income run snapshot, implicate 1 (crosswalk uses same implicate)
  cols <- c('hh_id', 'tu_id', 'part', 'mars', 'donor_id', 'sig_id', 'hhwt',
            'is_dependent_return', 'n_dep', 'filer', 'liab_iit_net', 'agi')
  r <- read_parquet(file.path(AI, base, 'files', sprintf('B_m1_%d_federal.parquet', base)), col_select = all_of(cols))
  cat('rows', nrow(r), '| weighted hh', round(sum(distinct(r, hh_id, hhwt)$hhwt) / 1e6, 2), 'mil\n')
  r
}



wage_targets <- function(rec) {
  # Tax-Simulator calc_mtrs_all() grid: weighted percentiles of nonzero wages
  nz <- rec$wages != 0
  probs  <- c(seq(0.05, 0.90, by = 0.05), seq(0.91, 0.99, by = 0.01), 0.999, 0.9999, 1.0)
  labels <- c(paste0('p', seq(5, 90, by = 5)), paste0('p', 91:99), 'p99.9', 'p99.99', 'p100')
  v <- Hmisc::wtd.quantile(rec$wages[nz], weights = rec$weight[nz], probs = probs, normwt = TRUE)
  tibble(percentile = c('p0', labels), wages = c(0, as.numeric(v)))
}



if (stage == 'prep') {
  year <- as.integer(args[2]); base <- as.integer(args[3])
  W <- file.path(A, 'work', year); dir.create(W, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(OUT, 'supplemental'), recursive = TRUE, showWarnings = FALSE)
  rows <- read_returns(base)
  # Same household sample in every year from one base (seed by base)
  set.seed(20261201 + base)
  hh <- rows %>% group_by(hh_id) %>% summarise(kids = any(n_dep > 0), .groups = 'drop') %>%
    arrange(hh_id) %>%
    mutate(rate = if_else(kids, RATE_KIDS, RATE_OTHER), keep = runif(n()) < rate)
  cat('base', base, ': rows', nrow(rows), '| hh', nrow(hh), '| kept hh', sum(hh$keep), '\n')
  rows <- rows %>% inner_join(hh %>% filter(keep) %>% select(hh_id, rate), by = 'hh_id') %>%
    mutate(weight_acs = hhwt / rate) %>% select(-liab_iit_net, -agi)
  rec <- build_records(year, base, rows)
  rec$weight <- rec$weight_acs
  rec$chunk  <- (seq_len(nrow(rec)) - 1L) %/% CHUNK_ROWS + 1L
  write_parquet(rec, file.path(W, 'rec.parquet'))
  pct <- wage_targets(rec) %>% mutate(year = year)
  write_csv(pct, file.path(OUT, 'supplemental', paste0('percentiles_', year, '.csv')))
  writeLines(as.character(max(rec$chunk)), file.path(W, 'n_chunks.txt'))
  cat('records', nrow(rec), '| chunks', max(rec$chunk), '| weighted returns (filer donor)',
      round(sum(rec$weight[rec$filer == 1]) / 1e6, 1), 'mil\n')
  print(pct, n = 40)
}



if (stage == 'calc') {
  year <- as.integer(args[2]); base <- as.integer(args[3]); ch <- as.integer(args[4])
  W <- file.path(A, 'work', year)
  sim <- cdctc_off(load_sim(year))
  rec <- open_dataset(file.path(W, 'rec.parquet')) %>% filter(chunk == ch) %>% collect()
  pct <- read_csv(file.path(OUT, 'supplemental', paste0('percentiles_', year, '.csv')), show_col_types = FALSE)
  t0 <- Sys.time()
  base_tax <- calculate_records(rec, sim, BATCH_ROWS)
  cat('chunk', ch, ':', nrow(rec), 'records, base pass', round(as.numeric(Sys.time() - t0, units = 'secs')), 's\n')
  actual <- rec$wages
  mtr <- list()
  for (i in seq_len(nrow(pct))) {
    target <- pct$wages[i]
    sf <- if_else(actual == 0, 0, target / actual)
    sf <- if_else(is.infinite(sf), 0, sf)
    nv <- rec %>% mutate(wages = target, wages1 = wages1 * sf, wages2 = wages2 * sf,
                         tips = tips * sf, tips1 = tips1 * sf, tips2 = tips2 * sf,
                         ot = ot * sf, ot1 = ot1 * sf, ot2 = ot2 * sf)
    nt <- calculate_records(nv, sim, BATCH_ROWS)
    dv <- target - actual
    mtr[[paste0('mtr_wages_', pct$percentile[i])]] <- if_else(dv == 0, NA_real_, (nt$liab_iit_net - base_tax$liab_iit_net) / dv)
  }
  out <- bind_cols(
    tibble(hh_id = rec$hh_id, tu_id = rec$tu_id, part = rec$part, donor_id = rec$donor_id,
           weight = rec$weight, filer = base_tax$filer, filer_donor = base_tax$filer_donor,
           dep_status = rec$dep_status, filing_status = rec$filing_status,
           age1 = rec$age1, age2 = rec$age2, n_dep = rec$n_dep,
           dep_age1 = rec$dep_age1, dep_age2 = rec$dep_age2, dep_age3 = rec$dep_age3,
           wages = rec$wages, wages1 = rec$wages1, wages2 = rec$wages2,
           agi = base_tax$agi, liab_iit = base_tax$liab_iit, liab_iit_net = base_tax$liab_iit_net,
           eitc = base_tax$eitc, ctc_ref = base_tax$ctc_ref, ctc_nonref = base_tax$ctc_nonref,
           cdctc_nonref = base_tax$cdctc_nonref, cdctc_ref = base_tax$cdctc_ref),
    as_tibble(mtr))
  write_parquet(out, file.path(W, sprintf('chunk_%03d.parquet', ch)))
  cat('chunk', ch, 'done in', round(as.numeric(Sys.time() - t0, units = 'mins'), 1), 'min\n')
}



if (stage == 'merge') {
  year <- as.integer(args[2]); base <- as.integer(args[3])
  W <- file.path(A, 'work', year)
  n <- as.integer(readLines(file.path(W, 'n_chunks.txt')))
  f <- file.path(W, sprintf('chunk_%03d.parquet', seq_len(n)))
  if (!all(file.exists(f))) stop('missing chunks: ', paste(which(!file.exists(f)), collapse = ' '))
  d <- bind_rows(lapply(f, read_parquet)) %>% mutate(id = row_number(), year = year) %>% relocate(id, year)
  dir.create(file.path(OUT, 'detail'), recursive = TRUE, showWarnings = FALSE)
  fwrite(d, file.path(OUT, 'detail', paste0(year, '.csv')))
  w <- d$weight; nd <- d$dep_status == 0
  cat(sprintf('year %d (base %d): %s records | returns (filer, non-dep) %.1f mil | AGI %.0f bil | liab_iit_net %.0f bil | CDCTC %.2f bil\n',
              year, base, format(nrow(d), big.mark = ','), sum(w[d$filer == 1 & nd]) / 1e6,
              sum(w * d$agi) / 1e9, sum(w * d$liab_iit_net) / 1e9, sum(w * (d$cdctc_nonref + d$cdctc_ref)) / 1e9))
  m <- grep('^mtr_wages_', names(d), value = TRUE)
  cat('NA share by MTR column (non-dep):\n'); print(round(colMeans(is.na(d[nd, m])), 4))
}



if (stage == 'check') {
  # Round trip: base year, default law (CDCTC on), 20k rows vs John's liab_iit_net
  base <- as.integer(args[2])
  rows <- read_returns(base)
  set.seed(1); rows <- rows[sample(nrow(rows), 20000), ]
  ref <- rows %>% select(tu_id, part, mars, ref_liab = liab_iit_net, ref_agi = agi)
  rows <- rows %>% mutate(weight_acs = hhwt) %>% select(-liab_iit_net, -agi)
  rec <- build_records(base, base, rows)
  sim <- load_sim(base)
  t0 <- Sys.time()
  tx <- calculate_records(rec, sim, BATCH_ROWS)
  cat('20k records in', round(as.numeric(Sys.time() - t0, units = 'secs')), 's\n')
  cmp <- tibble(tu_id = rec$tu_id, part = rec$part, mars = rec$filing_status, agi = tx$agi, liab = tx$liab_iit_net) %>%
    left_join(ref, by = c('tu_id', 'part', 'mars'))
  cat('rows', nrow(cmp), '| AGI |diff| > 1:', sum(abs(cmp$agi - cmp$ref_agi) > 1, na.rm = TRUE),
      '| liab |diff| > 1:', sum(abs(cmp$liab - cmp$ref_liab) > 1, na.rm = TRUE), '| NA ref:', sum(is.na(cmp$ref_liab)), '\n')
  print(summary(cmp$liab - cmp$ref_liab))
}



if (stage == 'record') {
  # Fingerprint of John's live production run -- snapshot must still equal it
  run     <- args[2]
  rec_dir <- if (length(args) >= 3) args[3] else dirname(OUT)
  if (is.na(run)) stop('Usage: Rscript src/misc/make_acs_puf_tax_donors.R record <run, e.g. V10_census> [donor_dir]')
  if (is.null(P$live_income_dir)) stop('Add live_income_dir (John\'s data/interim/weights_census/income) to ', path_file)
  rec <- bind_rows(lapply(c(2019L, 2024L), function(y) {
    fed <- basename(list.files(file.path(AI, y, 'files'), pattern = sprintf('_m1_%d_federal[.]parquet$', y)))
    if (length(fed) != 1) stop('need one implicate 1 federal file in ', file.path(AI, y, 'files'))
    rel <- c(sprintf('tax_units_%d.parquet', y), file.path('files', fed),
             file.path('contrib', sprintf('signatures_%d.parquet', y)),
             file.path('contrib', sprintf('donor_pool_%d.parquet', y)))
    live <- file.path(P$live_income_dir, y, rel)
    snap <- file.path(AI, y, rel)
    if (!all(file.exists(live))) stop('missing live files: ', paste(live[!file.exists(live)], collapse = ', '))
    md5_live <- unname(tools::md5sum(live))
    if (any(md5_live != unname(tools::md5sum(snap)))) {
      stop('snapshot differs from John\'s live run (rebuild from his newest run first): ',
           paste(rel[md5_live != unname(tools::md5sum(snap))], collapse = ', '))
    }
    info <- file.info(live)
    tibble(run = run, year = y, file = rel, live_path = live, size = info$size,
           mtime = as.numeric(info$mtime), md5 = md5_live)
  }))
  write.csv(rec, file.path(rec_dir, 'source_run.csv'), row.names = FALSE)
  cat('Wrote', file.path(rec_dir, 'source_run.csv'), ':', nrow(rec), 'files of run', run, '\n')
}

}  # sys.nframe() == 0
