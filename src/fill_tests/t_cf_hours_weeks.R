#------------------------------------------------------------------------------
# t_cf_hours_weeks.R -- fill test: primary caregiver's hours, weeks in work
# choices not made (fill_cf_hours_weeks(), 1b, both years). Four fills per
# year: cf_hours_pt, cf_weeks_pt, cf_hours_ft, cf_weeks_ft. Truth: hours_pc
# (weekly) or weeks_pc (annual) of non-caregiver units observed in state s
# (production training rows, tr). Masked by household, 5 folds x 3, seed 76.
# Loss: hours or weeks, MAE. Weight: per_weight_pc (weighted parent units).
# Current: forest (1000 trees, mtry all 18, min node 5, seed base + 1213).
# Hours clamped >= 0, weeks [0, 52], all methods. Step 7: recipients = units
# not observed in s (X rows w/ state != s), NA predictors replaced as in
# production (Xp).
#
# Source: ranger_seed1289 capture, 4 calls per year in order pt hours, pt
# weeks, ft hours, ft weeks (.caller = fill_cf_hours_weeks frame).
#
# Run from repo root: Rscript src/fill_tests/t_cf_hours_weeks.R <year> [fill]
#   fill = cf_hours_pt | cf_weeks_pt | cf_hours_ft | cf_weeks_ft (default all)
# Threads: SLURM_CPUS_PER_TASK, forest only (fitted forests same by seed).
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
args <- commandArgs(TRUE)
ft <- ft_setup(as.integer(args[1]))
nthr <- max(1L, as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))

fills <- c('cf_hours_pt', 'cf_weeks_pt', 'cf_hours_ft', 'cf_weeks_ft')
if (length(args) > 1) fills <- intersect(fills, args[-1])
call_of <- c(cf_hours_pt = 1L, cf_weeks_pt = 2L, cf_hours_ft = 3L, cf_weeks_ft = 4L)
cap_files <- sort(list.files(ft$cap, pattern = '^[0-9]{3}_ranger_seed1289\\.rds$', full.names = TRUE))
if (length(cap_files) != 4) stop('Expected 4 ranger_seed1289 captures in ', ft$cap, ', found ', length(cap_files))


memo <- function(f) {

  # Cache fitter output by training, test row ids (forest shared by forest, avg)
  cache <- new.env()
  function(tr, te) {
    k <- rlang::hash(list(tr$.id, te$.id))
    if (is.null(cache[[k]])) cache[[k]] <- f(tr, te)
    cache[[k]]
  }
}


cf_forest <- function(y, cols, seed) {

  # Fitter: production forest, same settings as fill_cf_hours_weeks()
  function(tr, te) {
    rf <- ranger(x = as.data.frame(tr[, cols]), y = tr[[y]], num.trees = CF_HOURS_RF_NUM_TREES,
                 min.node.size = CF_HOURS_RF_MIN_NODE_SIZE, mtry = length(cols), case.weights = tr$w,
                 seed = seed, num.threads = nthr)
    predict(rf, data = as.data.frame(te[, cols]), num.threads = nthr)$predictions
  }
}


for (fill in fills) {
  cap <- readRDS(cap_files[call_of[[fill]]])
  cl  <- cap$.caller
  s <- cl$s; v <- cl$v; xs <- cl$xs; cat_x <- cl$cat_x
  stopifnot(identical(paste0('cf_', if (v == 'hours_pc') 'hours_' else 'weeks_', s), fill))
  tr <- cl$tr
  stopifnot(nrow(tr) == length(cap$y), all(tr[[v]] == cap$y))
  seed <- cap$seed

  # Recipients: units not observed in s (production fills only those), predictors after NA replacement
  rec <- cl$X$state != s & !is.na(cl$X$w)
  x_missing <- as.data.frame(cl$Xp[rec, xs])
  rm(cap, cl); gc()

  d <- tr %>%
    mutate(.id = row_number(), y = .data[[v]], unit = hh_id,
           band = case_when(kmin <= 2 ~ '0-2', kmin <= 5 ~ '3-5', kmin <= 12 ~ '6-12', TRUE ~ 'none'))
  cat('\n==', fill, ft$year, '| rows', nrow(d), '| households', n_distinct(d$unit), '| recipients', nrow(x_missing), '\n')

  wls_f    <- memo(ft_wls('y', xs, cat_x))
  forest_f <- memo(cf_forest('y', xs, seed))
  fitters <- list(
    wmean  = ft_wmean('y'),
    cell   = ft_cellmean('y', c('male', 'band')),
    wls    = wls_f,
    forest = forest_f,
    avg    = ft_avg(wls_f, forest_f)
  )
  cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = if (v == 'hours_pc') c(0, Inf) else c(0, 52))
  saveRDS(cvd %>% select(.row, .rep, .fold, unit, w, y, all_of(names(fitters))),
          file.path(ft$out, paste0(fill, '_', ft$year, '_cv.rds')))

  m <- names(fitters)
  ft_compare(ft, fill, cvd, 'y', m, 'forest', note = paste('weight = per_weight_pc (weighted parent units); unit = household; truth', v, 'in state', s))
  ft_similarity(ft, fill, cvd, 'y', m, 'forest', x_masked = as.data.frame(d[, xs]), x_missing = x_missing)
  rm(d, cvd, tr, x_missing); gc()
}
