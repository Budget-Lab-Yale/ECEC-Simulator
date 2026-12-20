#------------------------------------------------------------------------------
# t_cf_hours_weeks.R -- fill test: primary caregiver's hours, weeks in work
# choices not made (fill_cf_hours_weeks(), 1b, both years). Four fills per
# year: cf_hours_pt, cf_weeks_pt, cf_hours_ft, cf_weeks_ft. Truth: hours_pc
# (weekly) or weeks_pc (annual) of non-caregiver units observed in state s
# (production training rows). Masked by household, 5 folds x 3, seed 76.
# Loss: hours or weeks, MAE. Weight: per_weight_pc (weighted parent units).
# Current: weighted regression (fill_reg_x(), fill_reg_predict()) on the 17
# fixed inputs (no own wage; household income less own earnings). Forest:
# 1000 trees, mtry 4, min node 5, seed base + 1213 (best forest setting of
# the 2026-12-19 test). Hours clamped >= 0, weeks [0, 52], all methods.
# Step 7: recipients = units not observed in s, NA predictors replaced as in
# production.
#
# Inputs: rebuilt from a processed 1b interface (acs_parent_units,
# households, children_<year>.csv; observed row = employment_choice ==
# employment_observed), not from captures -- production has no ranger call
# to capture since 2026-12-19. Mirrors 1b's predictor frame (check: the
# rebuilt training rows match 1b's counts, 41,116 / 133,994 households in
# 2024).
#
# Run from repo root:
#   FILL_RESULT_DIR=<dir> Rscript src/fill_tests/t_cf_hours_weeks.R <year> <interface data dir> [fill ...]
#   fill = cf_hours_pt | cf_weeks_pt | cf_hours_ft | cf_weeks_ft (default all)
# Threads: SLURM_CPUS_PER_TASK, forest only.
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
args <- commandArgs(TRUE)
if (length(args) < 2) stop('Usage: Rscript src/fill_tests/t_cf_hours_weeks.R <year> <interface data dir> [fill ...]')
year <- as.integer(args[1]); data_dir <- args[2]
out <- Sys.getenv('FILL_RESULT_DIR')
if (!nzchar(out)) stop('Set FILL_RESULT_DIR (see fill_test_lib.R header).')
dir.create(out, recursive = TRUE, showWarnings = FALSE)
ft <- list(year = year, cap = data_dir, out = out)
nthr <- max(1L, as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))

fills <- c('cf_hours_pt', 'cf_weeks_pt', 'cf_hours_ft', 'cf_weeks_ft')
if (length(args) > 2) fills <- intersect(fills, args[-(1:2)])

xs    <- c('age', 'male', 'educ', 'married', 'race', 'hispanic', 'has_partner',
           'partner_hours', 'partner_earn', 'n_children', 'k02', 'k35', 'k612', 'kmin',
           'region', 'other_income', 'n_members')
cat_x <- c('male', 'educ', 'married', 'race', 'hispanic', 'has_partner', 'region')
seed  <- random_seed_base + 1213



cf_test_x <- function(data_dir, year) {

  #----------------------------------------------------------------------------
  # Predictor frame of fill_cf_hours_weeks() from a processed interface.
  #
  # Params:
  #   - data_dir (chr): interface data folder
  #   - year (int): ACS year (file suffix)
  #
  # Returns: (df) one row per parent unit: xs, state, hours_pc, weeks_pc,
  #   w, train_ok
  #----------------------------------------------------------------------------

  rd <- function(f) read_csv(file.path(data_dir, paste0(f, '_', year, '.csv')), show_col_types = FALSE,
                             guess_max = 1e6)
  kids <- rd('acs_children') %>%
    group_by(hh_id, parent_unit_id) %>%
    summarise(k02 = sum(age <= 2), k35 = sum(age >= 3 & age <= 5), k612 = sum(age >= 6 & age <= 12),
              kmin = min(age), .groups = 'drop')
  rd('acs_parent_units') %>%
    filter(employment_choice == employment_observed) %>%
    transmute(
      hh_id, parent_unit_id,
      pc1           = primary_caregiver == 1,
      age           = if_else(pc1, age1, age2),
      male          = if_else(pc1, male1, male2),
      educ          = if_else(pc1, educ1, educ2),
      married       = if_else(pc1, married1, married2),
      race          = if_else(pc1, race1, race2),
      hispanic      = if_else(pc1, hispanic1, hispanic2),
      has_partner   = as.integer(n_parents == 2),
      partner_hours = if_else(n_parents == 2, coalesce(if_else(pc1, hours2, hours1), 0), 0),
      partner_earn  = if_else(n_parents == 2, coalesce(if_else(pc1, baseline_earnings2, baseline_earnings1), 0), 0),
      earnings_pc   = coalesce(if_else(pc1, baseline_earnings1, baseline_earnings2), 0),
      n_children    = coalesce(n_children_original, 0L),
      state         = employment_observed,
      hours_pc      = if_else(pc1, hours1, hours2),
      weeks_pc      = if_else(pc1, weeks1, weeks2),
      w             = if_else(pc1, per_weight1, per_weight2),
      train_ok      = !(caregiver_unit %in% 1L)
    ) %>%
    left_join(rd('acs_households') %>% select(hh_id, region, income, n_members), by = 'hh_id') %>%
    left_join(kids, by = c('hh_id', 'parent_unit_id')) %>%
    mutate(
      other_income = income - earnings_pc,
      k02  = coalesce(k02, 0L),
      k35  = coalesce(k35, 0L),
      k612 = coalesce(k612, 0L),
      kmin = coalesce(as.numeric(kmin), 99)
    ) %>%
    mutate(across(all_of(xs), ~ as.numeric(.x)))
}



memo <- function(f) {

  # Cache fitter output by training, test row ids (forest, wls shared w/ avg)
  cache <- new.env()
  function(tr, te) {
    k <- rlang::hash(list(tr$.id, te$.id))
    if (is.null(cache[[k]])) cache[[k]] <- f(tr, te)
    cache[[k]]
  }
}



cf_forest <- function(y, cols) {

  # Fitter: weighted regression forest, 1000 trees, mtry 4, min node 5
  function(tr, te) {
    rf <- ranger(x = as.data.frame(tr[, cols]), y = tr[[y]], num.trees = 1000L, min.node.size = 5L,
                 mtry = 4L, case.weights = tr$w, seed = seed, num.threads = nthr)
    predict(rf, data = as.data.frame(te[, cols]), num.threads = nthr)$predictions
  }
}



X <- cf_test_x(data_dir, year)
wmedian <- function(x, w) { o <- order(x); x[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }
wmode   <- function(x, w) { s <- tapply(w, x, sum); as.numeric(names(s)[which.max(s)]) }

for (fill in fills) {
  s <- sub('.*_', '', fill)
  v <- if (grepl('hours', fill)) 'hours_pc' else 'weeks_pc'

  # Training rows as production; recipients = units not observed in s, NA predictors replaced
  tr <- X %>%
    filter(train_ok, state == s, !is.na(hours_pc), !is.na(weeks_pc), !is.na(w)) %>%
    filter(if_all(all_of(xs), ~ !is.na(.x)))
  Xp <- X[X$state != s & !is.na(X$w), xs]
  for (x in xs) {
    miss <- is.na(Xp[[x]])
    if (any(miss)) Xp[[x]][miss] <- if (x %in% cat_x) wmode(tr[[x]], tr$w) else wmedian(tr[[x]], tr$w)
  }

  d <- tr %>%
    mutate(.id = row_number(), y = .data[[v]], unit = hh_id,
           band = case_when(kmin <= 2 ~ '0-2', kmin <= 5 ~ '3-5', kmin <= 12 ~ '6-12', TRUE ~ 'none'))
  cat('\n==', fill, year, '| rows', nrow(d), '| households', n_distinct(d$unit), '| recipients', nrow(Xp), '\n')

  wls_f    <- memo(ft_wls('y', xs, cat_x))
  forest_f <- memo(cf_forest('y', xs))
  fitters <- list(
    wmean  = ft_wmean('y'),
    cell   = ft_cellmean('y', c('male', 'band')),
    wls    = wls_f,
    forest = forest_f,
    avg    = ft_avg(wls_f, forest_f)
  )
  cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = if (v == 'hours_pc') c(0, Inf) else c(0, 52))
  saveRDS(cvd %>% select(.row, .rep, .fold, unit, w, y, all_of(names(fitters))),
          file.path(ft$out, paste0(fill, '_', year, '_cv.rds')))

  m <- names(fitters)
  note <- paste('weight = per_weight_pc (weighted parent units); unit = household; truth', v, 'in state', s)
  ft_compare(ft, fill, cvd, 'y', m, 'wls', note = note)
  ft_similarity(ft, fill, cvd, 'y', m, 'wls', x_masked = as.data.frame(d[, xs]), x_missing = as.data.frame(Xp))
  rm(d, cvd, tr, Xp); gc()
}
