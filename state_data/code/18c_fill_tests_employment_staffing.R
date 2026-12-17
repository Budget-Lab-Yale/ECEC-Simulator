#------------------------------------------------------------------------------
# 18c_fill_tests_employment_staffing.R
#
# Out-of-sample fill tests, employment + staffing group (docs/
# state_level_analysis.md sec. 14). Scoring, bootstrap, fill rule:
# fill_test_scoring.R (MAE/bias/RMSE weighted by children 0-4, 500 draws by
# state, seed 20261203).
#
#   1. Employment rate gap after last ACS year (state_epop_projections.R):
#      current = hold gap(k); alts = partial reversion (pooled AR(1) on log
#      gap), 5-yr linear trend. Anchors k = 2008..2019, horizons 1..5.
#   2. Small employment cells, no shrinkage: current = raw two-year pooled
#      state cell rate; alt = empirical-Bayes shrinkage to region cell.
#      Anchors k = 2008..2018 step 2 (non-overlapping), truth = pooled rate
#      at k + 2. Also scored on small cells only (< 500 records).
#   3. State staffing per child (observed_indices()): current = NSECE region
#      x density index; truth = ACS staff hours per child index. Leave one
#      state out. Also restricted to states with 100+ ACS records.
#
# Usage: Rscript state_data/code/18c_fill_tests_employment_staffing.R
#   reads resources/epop, resources/supply, state_data/out/observed_staffing_by_state.csv
#   writes state_data/out/fill_tests_employment_staffing.csv
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(dplyr); library(readr); library(tidyr)})
source('state_data/code/fill_test_scoring.R')
source('resources/epop/state_epop_projections.R')   # local_rates(), SIM_CELLS, STATES
source('resources/supply/state_supply_params.R')    # observed_indices(), NDCP_LOCAL

OUT_CSV  <- 'state_data/out/fill_tests_employment_staffing.csv'
OBS_CSV  <- 'state_data/out/observed_staffing_by_state.csv'
ANCHORS1 <- 2008:2019
MAX_H    <- 5L
SMALL_N  <- 500   # records, two-year pooled state cell, at anchor

W <- child_weights_by_state() %>%
  mutate(geo = names(STATE_POSTAL_TO_FIPS)[match(statefip, STATE_POSTAL_TO_FIPS)]) %>%
  filter(!is.na(geo))
REGION <- local({e <- new.env(); sys.source(NDCP_LOCAL, envir = e); e$REGION_OF})



pooled_cells <- function(acs) {

  #----------------------------------------------------------------------------
  # Two-year pooled ACS cell rate + record count, 50 states + DC, SIM_CELLS.
  # Same pooling as local_rates() (y-1, y); adds n = records pooled.
  #
  # Returns: (tibble) geo, col, year, emp, pop, n, rate (percent)
  #----------------------------------------------------------------------------

  fips_to_postal <- setNames(names(STATE_POSTAL_TO_FIPS), STATE_POSTAL_TO_FIPS)
  acs %>%
    mutate(geo = unname(fips_to_postal[as.character(state_fips)]),
           col = paste0('epop_', sex, '_', age_bin)) %>%
    filter(!is.na(geo), col %in% SIM_CELLS) %>%
    arrange(geo, col, year) %>%
    group_by(geo, col) %>%
    mutate(emp2 = employed_wt + lag(employed_wt), pop2 = pop_wt + lag(pop_wt), n2 = n + lag(n)) %>%
    ungroup() %>%
    filter(!is.na(emp2)) %>%
    transmute(geo, col, year, emp = emp2, pop = pop2, n = n2, rate = 100 * emp2 / pop2)
}



test_gap <- function(loc) {

  #----------------------------------------------------------------------------
  # Test 1. Gap = state pooled cell rate / US rate (relative_gc, as the
  # script). Scored unit = state aggregate gap: sum over 20 SIM_CELLS of
  # (cell share of state's 16-59 pop in target year) x relative_gc. Truth and
  # predictions use the same target-year shares, so error is the gap's alone.
  # Predictions: cell-level relative from data <= k, then aggregated.
  # 2020: script treats it like any year (no special case) -- kept as anchor
  # data and as target.
  #
  # Returns: (df) fill comparison rows
  #----------------------------------------------------------------------------

  d <- loc %>% filter(geo %in% STATES, col %in% SIM_CELLS)
  d <- d %>% filter(geo != 'US')
  us <- loc %>% filter(geo == 'US', col %in% SIM_CELLS) %>% select(col, year, us = rate)
  d <- d %>% inner_join(us, by = c('col', 'year')) %>% mutate(lrel = log(rate / us))
  geos <- sort(unique(d$geo)); cols <- SIM_CELLS; yrs <- sort(unique(d$year))
  L <- array(NA_real_, c(length(geos), length(cols), length(yrs)), list(geos, cols, yrs))
  S <- L
  L[cbind(match(d$geo, geos), match(d$col, cols), match(d$year, yrs))] <- d$lrel
  S[cbind(match(d$geo, geos), match(d$col, cols), match(d$year, yrs))] <- d$share
  stopifnot(!anyNA(L))
  agg <- function(g, y, lrel) {   # share-weighted gap, shares of year y
    s <- S[g, , as.character(y)]; sum(s / sum(s) * exp(lrel))
  }
  cat('test 1: ', length(geos), ' states, years ', min(yrs), '-', max(yrs), '\n', sep = '')

  rows <- list()
  for (k in ANCHORS1) {
    tr <- as.character(yrs[yrs <= k])
    # pooled AR(1) through origin on log gap, years <= k, all state x cells
    x <- as.vector(L[, , tr[-length(tr)]]); y1 <- as.vector(L[, , tr[-1]])
    rho <- sum(x * y1) / sum(x^2)
    tt <- max(min(yrs), k - 4):k   # first pooled year 2007: window short for k < 2011
    win <- as.character(tt)
    # per state-cell OLS slope + intercept over 5 yrs ending k
    tbar <- mean(tt)
    slope <- apply(L[, , win], c(1, 2), function(v) sum((tt - tbar) * (v - mean(v))) / sum((tt - tbar)^2))
    lbar  <- apply(L[, , win], c(1, 2), mean)
    for (h in 1:MAX_H) {
      y <- k + h
      if (y > max(yrs)) next
      for (g in geos) {
        lk <- L[g, , as.character(k)]
        rows[[length(rows) + 1L]] <- data.frame(
          geo = g, k = k, h = h,
          truth = agg(g, y, L[g, , as.character(y)]),
          hold  = agg(g, y, lk),
          revert = agg(g, y, lk * rho^h),
          trend = agg(g, y, lbar[g, ] + slope[g, ] * (y - tbar)))
      }
    }
  }
  r <- bind_rows(rows) %>% left_join(W %>% select(geo, children), by = 'geo')
  cat('test 1: ', nrow(r), ' state x anchor x horizon masked values, ', n_distinct(r$geo), ' states\n', sep = '')
  compare_fills('Employment rate gap after last ACS year', r$truth,
                list('Hold last gap' = r$hold, 'Partial reversion (AR1)' = r$revert,
                     'Linear trend (5 yr)' = r$trend),
                r$children, r$geo, current = 'Hold last gap', time = r$k)
}



test_small_cells <- function(pc) {

  #----------------------------------------------------------------------------
  # Test 2. Anchor k: training pooled rate at k (years k-1, k) and all pooled
  # rates years <= k. Truth = pooled rate at k + 2 (years k+1, k+2; no overlap
  # with training). Current = raw state cell rate at k. Alt = empirical Bayes
  # normal approximation toward region cell rate at k (summed employed / summed
  # pop, region states): pred = R + B (r - R), B = tau2 / (tau2 + s2_g),
  # s2_g = p(1-p) / n (n = pooled ACS records, no design effect -- file has
  # record counts, not effective n), tau2 per sex x age cell = mean over
  # states + years <= k of (r - R)^2 - s2_g, floored at 0.1 pt^2.
  # Weight = children 0-4 of state x cell's share of state's 16-59 pop at k.
  # Unit = state.
  #
  # Returns: (df) fill comparison rows, all cells then small cells only
  #----------------------------------------------------------------------------

  pc <- pc %>% mutate(region = unname(REGION[geo]))
  # region cell rate by year
  pc <- pc %>% group_by(region, col, year) %>%
    mutate(R = 100 * sum(emp) / sum(pop)) %>% ungroup() %>%
    mutate(p = rate / 100, s2 = (100^2) * p * (1 - p) / n, d2 = (rate - R)^2 - s2)
  rows <- list()
  for (k in seq(2008, 2018, by = 2)) {
    tau2 <- pc %>% filter(year <= k) %>% group_by(col) %>%
      summarise(tau2 = max(mean(d2), 0.1), .groups = 'drop')
    a <- pc %>% filter(year == k) %>% inner_join(tau2, by = 'col') %>%
      mutate(B = tau2 / (tau2 + s2), eb = R + B * (rate - R)) %>%
      group_by(geo) %>% mutate(share = pop / sum(pop)) %>% ungroup() %>%
      select(geo, col, n_train = n, share, raw = rate, eb)
    tg <- pc %>% filter(year == k + 2) %>% select(geo, col, truth = rate)
    rows[[length(rows) + 1L]] <- inner_join(a, tg, by = c('geo', 'col')) %>% mutate(k = k)
  }
  r <- bind_rows(rows) %>% left_join(W %>% select(geo, children), by = 'geo') %>%
    mutate(w = children * share)
  cat('test 2: ', nrow(r), ' state x cell x anchor masked values; ', sum(r$n_train < SMALL_N),
      ' small (<', SMALL_N, ' records)\n', sep = '')
  f <- function(d, name) compare_fills(name, d$truth,
         list('Raw two-year pool' = d$raw, 'Empirical-Bayes shrinkage' = d$eb),
         d$w, d$geo, current = 'Raw two-year pool', time = d$k)
  bind_rows(f(r, 'Small employment cells, no shrinkage'),
            f(r[r$n_train < SMALL_N, ], 'Small employment cells, no shrinkage (cells < 500 records)'))
}



test_staffing <- function() {

  #----------------------------------------------------------------------------
  # Test 3. Index relative to national (children-weighted mean, 50 states +
  # DC). Truth = ACS centre staff hours per child-hour, all centre hours
  # (obs_centre_all); paid-hours variant (obs_centre_paid) scored as a
  # second fill. Leave one state out, NYC excluded (inside NY).
  # Current = observed_indices()$centre (NSECE region x density cell index),
  # rescaled by one constant so its pop-weighted mean over the other states
  # equals truth's -- compares pattern, not level. Alt b = pop-weighted
  # region mean of other states' truth. Alt c = weighted regression of truth
  # on NSECE index + legal-ratio index (legal_centre) fit on other states.
  #
  # Returns: (df) fill comparison rows
  #----------------------------------------------------------------------------

  o <- read_csv(OBS_CSV, show_col_types = FALSE) %>% filter(state %in% STATES)
  ni <- observed_indices() %>% select(state, nsece = centre)
  o <- o %>% inner_join(ni, by = 'state') %>% left_join(W %>% select(state = geo, children), by = 'state')
  stopifnot(nrow(o) == 51, !anyNA(o$children))
  cat('test 3: ', nrow(o), ' states; ', sum(o$n_centre >= 100), ' with 100+ centre ACS records\n', sep = '')
  run <- function(truth_col, name) {
    o$truth <- o[[truth_col]]
    p <- data.frame(state = o$state, cur = NA_real_, reg = NA_real_, reg_fit = NA_real_)
    for (i in seq_len(nrow(o))) {
      tr <- o[-i, ]; te <- o[i, ]
      k <- weighted.mean(tr$truth, tr$pop) / weighted.mean(tr$nsece, tr$pop)
      p$cur[i] <- k * te$nsece
      same <- tr$region == te$region
      p$reg[i] <- weighted.mean(tr$truth[same], tr$pop[same])
      m <- lm(truth ~ nsece + legal_centre, data = tr, weights = pop)
      p$reg_fit[i] <- unname(predict(m, te))
    }
    f <- function(sel, nm) compare_fills(nm, o$truth[sel],
           list('NSECE cell index (rescaled)' = p$cur[sel], 'Region mean of other states' = p$reg[sel],
                'Regression on NSECE + legal index' = p$reg_fit[sel]),
           o$children[sel], o$state[sel], current = 'NSECE cell index (rescaled)')
    bind_rows(f(rep(TRUE, nrow(o)), name),
              f(o$n_centre >= 100, paste0(name, ' (100+ ACS records)')))
  }
  bind_rows(run('obs_centre_all', 'State staffing per child'),
            run('obs_centre_paid', 'State staffing per child, paid centre hours'))
}



main <- function() {

  acs <- read_csv(ACS_EPOP, show_col_types = FALSE)
  loc <- local_rates(acs)
  pc  <- pooled_cells(acs)
  chk <- inner_join(pc, loc %>% filter(geo != 'US'), by = c('geo', 'col', 'year'), suffix = c('', '_loc'))
  stopifnot(nrow(chk) > 0, max(abs(chk$rate - chk$rate_loc)) < 1e-8)
  cat('pooled rates match local_rates() on ', nrow(chk), ' cells\n', sep = '')

  out <- bind_rows(test_gap(loc), test_small_cells(pc), test_staffing())
  write.csv(out, OUT_CSV, row.names = FALSE)
  cat('wrote ', OUT_CSV, '\n', sep = '')
  print(out %>% mutate(across(where(is.numeric), ~ signif(.x, 4))) %>%
          select(fill, method, mae, mae_lo, mae_hi, bias, bias_lo, bias_hi, loss_change, cut_contrast_hi, qualifies, chosen),
        width = 250)
  invisible(out)
}



main()
