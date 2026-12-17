#------------------------------------------------------------------------------
# 18a_fill_tests_programs.R -- fill test, Head Start / pre-K overlap share
# (docs/state_level_analysis.md sec. 14). Fill: pooled_overlap_share() in
# 00_build_demand_targets.R, applied to geographies w/o own share.
#
# Masked truth: every state w/ observed NIEER share (Table 4 unduplicated),
# left out one at a time. Training set = other states on NIEER branch
# (overlap_branch()), same pool current rule uses.
# Methods: (a) slot-weighted mean (current), (b) unweighted mean, (c) median,
# (d) HS-slot-weighted regression of share on log(pre-K slots / HS slots),
# (e) slot-weighted mean over all other observed states (wider pool).
# Scored by compare_fills() (fill_test_scoring.R), weight = children 0-4.
#
# Needs: 00_build_demand_targets.R (load_spec(), overlap_branch(),
#   pooled_overlap_share(), STATE_POSTAL_TO_FIPS; main() guarded),
#   fill_test_scoring.R.
#
# Usage: Rscript state_data/code/18a_fill_tests_programs.R  (repo root)
#   writes state_data/out/fill_tests_programs.csv
#------------------------------------------------------------------------------

source('state_data/code/00_build_demand_targets.R')
source('state_data/code/fill_test_scoring.R')

FILL_PROGRAMS_OUT <- file.path(STATE_DATA_ROOT, 'out', 'fill_tests_programs.csv')



observed_overlap <- function() {

  #----------------------------------------------------------------------------
  # One row per state w/ observed NIEER share.
  #
  # Returns: (df) state, statefip, share, hs (HS slots), prek (all-settings
  #   pre-K), in_pool (lgl, NIEER branch)
  #----------------------------------------------------------------------------

  rows <- lapply(names(STATE_POSTAL_TO_FIPS), function(g) {
    s <- load_spec(g)
    ob <- overlap_branch(s)
    if (is.na(ob$share_nieer)) return(NULL)
    data.frame(state = g, statefip = as.integer(STATE_POSTAL_TO_FIPS[[g]]),
               share = ob$share_nieer,
               hs = s$programs$n_children[s$programs$program == 'Head Start'],
               prek = s$prek_all_settings,
               in_pool = ob$branch == 'nieer')
  })
  do.call(rbind, rows)
}



predict_left_out <- function(d, i) {

  #----------------------------------------------------------------------------
  # Predictions for row i of d from other states.
  #
  # Params:
  #   - d (df): observed_overlap() result
  #   - i (int): masked row
  #
  # Returns: (named num) one prediction per method
  #----------------------------------------------------------------------------

  tr   <- d[-i, ]
  pool <- tr[tr$in_pool, ]
  fit  <- stats::lm(share ~ log(prek / hs), data = pool, weights = hs)
  nd   <- data.frame(prek = d$prek[i], hs = d$hs[i])
  c(wmean  = sum(pool$hs * pool$share) / sum(pool$hs),
    mean   = mean(pool$share),
    median = stats::median(pool$share),
    regr   = min(max(unname(stats::predict(fit, nd)), 0), 1),
    wmean_all = sum(tr$hs * tr$share) / sum(tr$hs))
}



main_fill_programs <- function() {

  d <- observed_overlap()
  cat('Observed shares: ', nrow(d), ' states; on NIEER branch: ', sum(d$in_pool), '\n', sep = '')
  cat('pooled_overlap_share() shipped value: ', round(pooled_overlap_share(), 4), '\n', sep = '')
  pool <- d[d$in_pool, ]
  cat('Reproduced slot-weighted pool mean:   ',
      round(sum(pool$hs * pool$share) / sum(pool$hs), 4), '\n', sep = '')
  stopifnot(abs(pooled_overlap_share() - sum(pool$hs * pool$share) / sum(pool$hs)) < 1e-12)

  pr <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) predict_left_out(d, i)))
  w  <- child_weights_by_state()
  d$weight <- w$children[match(d$statefip, w$statefip)]
  if (anyNA(d$weight)) stop('no children 0-4 weight for: ', paste(d$state[is.na(d$weight)], collapse = ', '))

  preds <- list('slot-weighted mean (current)' = pr[, 'wmean'],
                'unweighted mean'              = pr[, 'mean'],
                'median'                       = pr[, 'median'],
                'regression on log slot ratio' = pr[, 'regr'],
                'slot-weighted mean, all observed states' = pr[, 'wmean_all'])
  res <- compare_fills(fill = 'HS pre-K overlap share', truth = d$share, preds = preds,
                       weight = d$weight, unit = d$state,
                       current = 'slot-weighted mean (current)')
  write.csv(res, FILL_PROGRAMS_OUT, row.names = FALSE)
  print(cbind(res[, 'method', drop = FALSE], round(res[, c('mae', 'mae_lo', 'mae_hi', 'bias', 'bias_lo', 'bias_hi', 'rmse', 'loss_change', 'cut_contrast_hi')], 4),
               res[, c('qualifies', 'chosen')]), row.names = FALSE)
  cat('wrote ', FILL_PROGRAMS_OUT, '\n', sep = '')
  invisible(res)
}



if (sys.nframe() == 0) main_fill_programs()
