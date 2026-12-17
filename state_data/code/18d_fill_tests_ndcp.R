#------------------------------------------------------------------------------
# 18d_fill_tests_ndcp.R
#
# Out-of-sample fill tests, NDCP price fallbacks (docs/state_level_analysis.md
# sec. 14). Criteria fixed there; scored by fill_test_scoring.R (child-weighted
# MAE, bias, RMSE, 500 state-cluster bootstrap draws, fill rule). Error unit =
# percent: truth passed as 0, preds = 100 * (pred / truth - 1). Both settings
# (centre, home) pooled in each fill, unit = state, weight = children 0-4
# (Census PEP 2019). Scored quantity = ndcp_ratio (state price / US price, both
# at national model age weights, ndcp_local_prices_2019.R).
#
#   1. NDCP year when 2019 is missing. Truth: states with a 2019 price AND
#      prices in neighbouring years; 2019 masked. Scenarios, each its own fill:
#        A (ndcp_year_A): mask 2019 only; state needs 2018 or 2020.
#        B (ndcp_year_B): mask 2016-2021; state needs 2022 (only 2022 left in
#           window).
#        C (ndcp_year_C): mask 2017-2021; state needs 2016 and 2022.
#      Current: nearest year in 2016-2022 (ties averaged), each age group x
#      national 2019 / that-year price. Alts: (b) same, no scaling; (c) linear
#      interpolation by age group between nearest unmasked years before and
#      after 2019 (any year 2008-2022; falls back to current if one side
#      missing); (d) state's own log-linear trend by age group over all
#      unmasked years 2008-2022 (needs 2 years; falls back to current); (e)
#      cpi_scaling (Affordability Index rule): as current, but scaled by BLS CPI-U
#      day care and preschool, 2019 / that year, not national NDCP age-group price
#      change (resources/bls/US_BLS__cpi_u_day_care_preschool__annual.csv). Note
#      only: Index breaks ties between equidistant years to later year, ours
#      averages them (kept). US 2019
#      price in ratio and scaling leaves the masked state out (as for a state w/
#      no 2019 price in practice); other years' US prices keep it.
#   2. NDCP counties with no price. Truth: state price from all counties w/ a
#      2019 price (NDCP-imputed values kept as observed, as in build). Masked:
#      counties w/ non-imputed prices (every priced age group w/o digits 3-5),
#      20% of a state's such counties per fold, 5 folds x 3 repeats, seed 76.
#      Current (a): drop masked, child-weighted mean of rest. (b) fill w/ NDCP's
#      own model value: NOT AVAILABLE -- NDCP carries model (imputed) values
#      only where it did not observe, so none exists for an observed county.
#      (c) fill masked county w/ child-weighted mean of other priced counties of
#      same state + urbanicity group (county tract-urban share, cut at 0.30 and
#      0.85 as urban_density.R; falls back to state mean if group empty). A
#      sensitivity (not a fill choice): state price w/ imputed counties dropped
#      vs kept, and child weight on observed vs imputed prices (printed). Strict
#      rule leaves few testable states (observed = no digit 3-5 in any priced age
#      group), so ndcp_counties_loose reruns w/ observed = no digit 3 (own survey
#      or interpolated, not statewide-regression) as imputed flag.
#      (d) county_covariates (Affordability Index rule, D173): masked county =
#      child-weighted mean of its state's unmasked priced counties x exp(pred),
#      pred from county_cov_fit(): weighted (county total pop) regression, per
#      age group x setting, over unmasked priced counties nationally (within
#      fold) of log(price / state mean) on log median household income, log
#      pop, women's LFPR, family poverty, management share, each relative to
#      state's priced counties (log of pop-weighted mean for the logged ones).
#      Needs >= 2 priced counties w/ covariates in state, >= 50 fit rows; else,
#      or w/ missing covariates, state mean (= current).
#
# Reads: resources/ndcp (91 MB county file, read once, in memory), census_
# population, acs. Local run, ~2 min.
# Usage, from repo root: Rscript state_data/code/18d_fill_tests_ndcp.R
# Writes: state_data/out/fill_tests_ndcp.csv
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(dplyr); library(readr)})

# read_ndcp helpers (ndcp_county_rows), NDCP_FILE, PEP_FILE, P0_FILE, TRACTS,
# SETTING_TYPES, AGE_GROUPS, STATE_POSTAL_TO_FIPS; main() guarded, not run
source('resources/supply/ndcp_local_prices_2019.R')
source('state_data/code/fill_test_scoring.R')

OUT_FILE <- file.path('state_data', 'out', 'fill_tests_ndcp.csv')
STATES   <- names(STATE_POSTAL_TO_FIPS)   # 50 + DC
AGES     <- names(AGE_GROUPS)
ALL_YRS  <- 2008:2022
N_FOLDS  <- 5L
N_REPS   <- 3L
CPI_FILE <- file.path('resources', 'bls', 'US_BLS__cpi_u_day_care_preschool__annual.csv')
CC_MIN_FIT <- 50L   # fit rows a county-covariate regression needs (Index CHILDCARE_FILL_MIN_COUNTIES)



load_ndcp <- function() {

  #----------------------------------------------------------------------------
  # County file once, long county rows by setting, joined to PEP children 0-4.
  #
  # Returns: (list) center, home tibbles: year, fips, st, age_group, price,
  #   imputed (NA flag = not imputed), kids0_4; attribute 'cov' = 2019 county
  #   covariates (ndcp_covariates())
  #----------------------------------------------------------------------------

  cat('reading', NDCP_FILE, '\n')
  d <- readxl::read_excel(NDCP_FILE, sheet = 1, col_types = 'text')
  cov <- ndcp_covariates(d, 2019L)
  pep <- read_csv(PEP_FILE, col_types = cols(.default = 'c')) %>%
    transmute(fips = paste0(STATE, COUNTY), kids0_4 = as.numeric(TOT_POP))
  out <- lapply(c(center = 'center', home = 'home'), function(s) {
    ndcp_county_rows(d, s) %>% filter(st %in% STATES) %>% inner_join(pep, by = 'fips') %>%
      mutate(imputed = ifelse(is.na(imputed), FALSE, imputed), d3 = ifelse(is.na(d3), FALSE, d3))
  })
  rm(d)
  attr(out, 'cov') <- cov
  out
}



ndcp_covariates <- function(d, year) {

  #----------------------------------------------------------------------------
  # County covariates, one year, from NDCP county file (as Affordability Index
  # ndcp_county_covariates()): drops counties w/ income <= 0, pop <= 0, or
  # missing LFPR, poverty, management share.
  #
  # Params: d (df) raw NDCP sheet, all text; year (int)
  # Returns: (tibble) fips, mhi (2022 $), tpop, flfp (women 20-64), pov (family
  #   poverty rate), mgmt (management-occupation share)
  #----------------------------------------------------------------------------

  num <- function(x) suppressWarnings(as.numeric(x))
  d <- d[d$STUDYYEAR == as.character(year), , drop = FALSE]
  cf <- as.integer(d$COUNTY_FIPS_CODE)
  fips <- if (max(cf, na.rm = TRUE) < 1000) paste0(sprintf('%02d', as.integer(d$STATE_FIPS)), sprintf('%03d', cf))
          else sprintf('%05d', cf)
  tibble(fips = fips, mhi = num(d$MHI_2022), tpop = num(d$TOTALPOP), flfp = num(d$FLFPR_20to64),
         pov = num(d$PR_F), mgmt = num(d$EMP_M)) %>%
    filter(mhi > 0, tpop > 0, !is.na(flfp), !is.na(pov), !is.na(mgmt)) %>%
    distinct(fips, .keep_all = TRUE)
}



national_age_weights <- function() {

  #----------------------------------------------------------------------------
  # Model children by age group, 50 states + DC, per setting (as
  # ndcp_local_prices_2019.R main()).
  #
  # Returns: (list) center, home named num vecs over AGES
  #----------------------------------------------------------------------------

  ag <- bind_rows(lapply(AGES, function(a) tibble(age = AGE_GROUPS[[a]]$ages, age_group = a)))
  p0 <- read_csv(P0_FILE, show_col_types = FALSE) %>% filter(kindergarten == 0) %>% inner_join(ag, by = 'age')
  lapply(SETTING_TYPES, function(tp) {
    w <- p0 %>% filter(ecec_type %in% tp, geo %in% STATES) %>% group_by(age_group) %>%
      summarise(w = sum(children), .groups = 'drop')
    setNames(w$w[match(AGES, w$age_group)], AGES)
  })
}



geo_ratio <- function(p, p_us, w) {

  #----------------------------------------------------------------------------
  # ndcp_ratio at national age weights; missing age group -> observed groups x
  # national ratio of all / observed groups (as geo_prices()).
  #
  # Params: p (num vec over AGES, NA ok), p_us (num vec), w (num vec) weights
  # Returns: (dbl) geo price / US price
  #----------------------------------------------------------------------------

  ok <- is.finite(p)
  if (!any(ok)) return(NA_real_)
  obs <- sum((w * p)[ok]) / sum(w[ok])
  adj <- (sum(w * p_us) / sum(w)) / (sum((w * p_us)[ok]) / sum(w[ok]))
  obs * adj / (sum(w * p_us) / sum(w))
}



state_year_arrays <- function(nd) {

  #----------------------------------------------------------------------------
  # Child-weighted county mean price by state x year x age group, plus the
  # weighted numerator / child-weight denominator (for US leave-state-out).
  #
  # Returns: (list) p, num, den arrays [STATES, ALL_YRS, AGES]
  #----------------------------------------------------------------------------

  g <- nd %>% filter(!is.na(price)) %>% group_by(st, year, age_group) %>%
    summarise(num = sum(price * kids0_4), den = sum(kids0_4), .groups = 'drop')
  mk <- function(v) {
    a <- array(NA_real_, c(length(STATES), length(ALL_YRS), length(AGES)),
               dimnames = list(STATES, ALL_YRS, AGES))
    a[cbind(match(g$st, STATES), match(g$year, ALL_YRS), match(g$age_group, AGES))] <- g[[v]]
    a
  }
  num <- mk('num'); den <- mk('den')
  list(p = num / den, num = num, den = den)
}



year_prediction <- function(P, US, st_unmasked, win_avail, us19, method, cpi = NULL) {

  #----------------------------------------------------------------------------
  # Predicted 2019 age-group prices for a state w/ 2019 masked.
  #
  # Params:
  #   - P (matrix): state price, years x AGES (rownames years)
  #   - US (matrix): US price, years x AGES (full, all states)
  #   - st_unmasked (int vec): years the state has (any age group) and not masked
  #     (2008-2022)
  #   - win_avail (int vec): unmasked years inside 2016-2022
  #   - us19 (num vec): US 2019 price by age group, state left out
  #   - method (chr): current, noscale, interp, trend, cpi
  #   - cpi (num vec): CPI-U day care and preschool by year (names = years),
  #     method cpi only
  #
  # Returns: (list) p (num vec), fell_back (lgl)
  #----------------------------------------------------------------------------

  cur <- function(scale, by_cpi = FALSE) {
    d <- abs(win_avail - 2019L)
    use <- as.character(win_avail[d == min(d)])   # ties kept, averaged (Index: later year)
    X <- P[use, , drop = FALSE]
    if (scale) X <- X * matrix(us19, length(use), length(AGES), byrow = TRUE) / US[use, , drop = FALSE]
    if (by_cpi) X <- X * unname(cpi['2019'] / cpi[use])   # one factor per year, all age groups
    r <- colMeans(X, na.rm = TRUE)
    r[is.nan(r)] <- NA_real_
    r
  }
  if (method == 'cpi') return(list(p = cur(FALSE, TRUE), fell_back = FALSE))
  if (method == 'current') return(list(p = cur(TRUE), fell_back = FALSE))
  if (method == 'noscale') return(list(p = cur(FALSE), fell_back = FALSE))
  if (method == 'interp') {
    bef <- st_unmasked[st_unmasked < 2019L]; aft <- st_unmasked[st_unmasked > 2019L]
    if (!length(bef) || !length(aft)) return(list(p = cur(TRUE), fell_back = TRUE))
    y0 <- max(bef); y1 <- min(aft)
    p <- P[as.character(y0), ] + (P[as.character(y1), ] - P[as.character(y0), ]) * (2019 - y0) / (y1 - y0)
    if (!any(is.finite(p))) return(list(p = cur(TRUE), fell_back = TRUE))
    return(list(p = p, fell_back = FALSE))
  }
  # trend: log-linear in year per age group, >= 2 years
  p <- vapply(AGES, function(a) {
    y <- st_unmasked[is.finite(P[as.character(st_unmasked), a])]
    if (length(y) < 2) return(NA_real_)
    fit <- stats::lm(log(P[as.character(y), a]) ~ y)
    unname(exp(stats::coef(fit)[1] + stats::coef(fit)[2] * 2019))
  }, numeric(1))
  if (!any(is.finite(p))) return(list(p = cur(TRUE), fell_back = TRUE))
  list(p = p, fell_back = FALSE)
}



test_ndcp_year <- function(arrs, nat_w, kids, cpi) {

  #----------------------------------------------------------------------------
  # Test 1, three scenarios.
  #
  # Params: arrs (list) setting -> state_year_arrays(); nat_w (list) setting ->
  #   weights; kids (named num vec) children 0-4 by postal; cpi (named num vec)
  #   CPI-U day care and preschool by year
  # Returns: (df) compare_fills output, all scenarios
  #----------------------------------------------------------------------------

  scen <- list(A = list(mask = 2019L, need = function(h) any(h %in% c(2018L, 2020L))),
               B = list(mask = 2016:2021, need = function(h) 2022L %in% h),
               C = list(mask = 2017:2021, need = function(h) all(c(2016L, 2022L) %in% h)))
  methods <- c(current = 'current', no_scaling = 'noscale', interpolate = 'interp', own_trend = 'trend',
               cpi_scaling = 'cpi')
  res <- list(); all_r <- list()
  for (sn in names(scen)) {
    sc <- scen[[sn]]
    rows <- list(); fb <- c(interp = 0L, trend = 0L)
    for (setting in names(arrs)) {
      A <- arrs[[setting]]
      for (s in STATES) {
        P <- A$p[s, , ]
        has <- ALL_YRS[apply(P, 1, function(r) any(is.finite(r)))]
        if (!(2019L %in% has) || !sc$need(has)) next
        us_full <- apply(A$num, c(2, 3), sum, na.rm = TRUE) / apply(A$den, c(2, 3), sum, na.rm = TRUE)
        us19 <- (colSums(A$num[, '2019', ], na.rm = TRUE) - A$num[s, '2019', ]) /
          (colSums(A$den[, '2019', ], na.rm = TRUE) - A$den[s, '2019', ])
        truth <- geo_ratio(P['2019', ], us19, nat_w[[setting]])
        un <- setdiff(has, sc$mask)
        win <- un[un >= 2016L & un <= 2022L]
        pr <- lapply(methods, function(m) year_prediction(P, us_full, un, win, us19, m, cpi))
        fb <- fb + c(interp = pr$interpolate$fell_back, trend = pr$own_trend$fell_back)
        rows[[length(rows) + 1]] <- data.frame(
          st = s, setting = setting, w = kids[[s]],
          as.data.frame(lapply(pr, function(x) 100 * (geo_ratio(x$p, us19, nat_w[[setting]]) / truth - 1))))
      }
    }
    r <- bind_rows(rows)
    cat(sprintf('scenario %s: %d state-setting rows, %d states; fell back to current: interp %d, trend %d\n',
                sn, nrow(r), n_distinct(r$st), fb[['interp']], fb[['trend']]))
    res[[sn]] <- compare_fills(paste0('ndcp_year_', sn), truth = rep(0, nrow(r)),
                               preds = as.list(r[, names(methods)]), weight = r$w, unit = r$st,
                               current = 'current') %>% mutate(scenario = sn)
    all_r[[sn]] <- r
  }
  # One rule per fill -- choice on all three scenarios stacked, state = cluster
  r <- bind_rows(all_r)
  res$all <- compare_fills('ndcp_year_all', truth = rep(0, nrow(r)), preds = as.list(r[, names(methods)]),
                           weight = r$w, unit = r$st, current = 'current') %>% mutate(scenario = 'A+B+C')
  bind_rows(res)
}



county_density <- function() {

  #----------------------------------------------------------------------------
  # County urbanicity group from 2010 tracts: county urban share = urban pop /
  # total pop, >= 0.85 -> 1, >= 0.30 -> 2, else 3 (urban_density.R cuts).
  #
  # Returns: (tibble) fips, density
  #----------------------------------------------------------------------------

  read_csv(TRACTS, col_types = cols(.default = 'c')) %>%
    mutate(across(c(pop_total, pop_urban), as.numeric), fips = paste0(state, county)) %>%
    group_by(fips) %>% summarise(u = sum(pop_urban) / sum(pop_total), .groups = 'drop') %>%
    mutate(u = ifelse(is.finite(u), u, 0), density = ifelse(u >= 0.85, 1L, ifelse(u >= 0.30, 2L, 3L))) %>%
    select(fips, density)
}



state_price <- function(Pc, k, w) {

  # Child-weighted mean over counties w/ a price by age group, then ratio parts.
  # Pc (matrix counties x AGES), k (num vec) weights; returns age price vec.
  ok <- is.finite(Pc)
  num <- colSums(ifelse(ok, Pc * k, 0)); den <- colSums(ifelse(ok, k, 0))
  ifelse(den > 0, num / den, NA_real_)
}



cc_design <- function(price, k, CV) {

  #----------------------------------------------------------------------------
  # One state's regression rows, Affordability Index childcare_county_fill():
  # priced counties w/ complete covariates, covariates relative to state.
  #
  # Params: price (num vec) county price, NA = none; k (num vec) children 0-4;
  #   CV (df) mhi, tpop, flfp, pov, mgmt, NA rows = no covariates
  # Returns: (list) sm (state child-weighted mean price, all priced), X, y, w
  #   (rows), relx(i) (relative covariates for county rows i); NULL if < 2 rows
  #----------------------------------------------------------------------------

  ok <- is.finite(price) & is.finite(k)
  if (!any(ok) || sum(k[ok]) <= 0) return(NULL)
  sm <- weighted.mean(price[ok], k[ok])
  cm <- ok & stats::complete.cases(CV)
  if (sum(cm) < 2) return(NULL)
  wm <- function(x) weighted.mean(x[cm], CV$tpop[cm])
  mu <- c(log(wm(CV$mhi)), log(wm(CV$tpop)), wm(CV$flfp), wm(CV$pov), wm(CV$mgmt))
  relx <- function(i) cbind(log(CV$mhi[i]), log(CV$tpop[i]), CV$flfp[i], CV$pov[i], CV$mgmt[i]) -
    matrix(mu, length(i), 5, byrow = TRUE)
  i <- which(cm)
  list(sm = sm, X = relx(i), y = log(price[i] / sm), w = CV$tpop[i], relx = relx)
}



cc_pre <- function(ng, cov) {

  #----------------------------------------------------------------------------
  # Regression rows of every state, one age group, no masking.
  #
  # Params: ng (df) 2019 county rows, one age group: st, fips, price, kids0_4;
  #   cov (df) ndcp_covariates()
  # Returns: (list) X, y, w, st over all states w/ >= 2 rows
  #----------------------------------------------------------------------------

  CV <- cov[match(ng$fips, cov$fips), c('mhi', 'tpop', 'flfp', 'pov', 'mgmt')]
  parts <- lapply(split(seq_len(nrow(ng)), ng$st), function(i) {
    d <- cc_design(ng$price[i], ng$kids0_4[i], CV[i, ])
    if (is.null(d)) return(NULL)
    list(X = d$X, y = d$y, w = d$w, st = rep(ng$st[i[1]], length(d$y)))
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  list(X = do.call(rbind, lapply(parts, `[[`, 'X')), y = unlist(lapply(parts, `[[`, 'y')),
       w = unlist(lapply(parts, `[[`, 'w')), st = unlist(lapply(parts, `[[`, 'st')))
}



cc_fill <- function(pre, s, price_a, k, CV, ms) {

  #----------------------------------------------------------------------------
  # Covariate factor exp(pred) for masked counties of state s: weighted
  # regression over all other states (unmasked) + s's unmasked priced counties.
  #
  # Params: pre (list) cc_pre(); s (chr) state; price_a (num vec) state's
  #   county prices, masked = NA; k, CV as cc_design(); ms (int vec) masked rows
  # Returns: (num vec) factor per ms, NA = take state mean
  #----------------------------------------------------------------------------

  f <- rep(NA_real_, length(ms))
  d <- cc_design(price_a, k, CV)
  if (is.null(d)) return(f)
  keep <- pre$st != s
  y <- c(pre$y[keep], d$y)
  if (length(y) < CC_MIN_FIT) return(f)
  X <- rbind(pre$X[keep, , drop = FALSE], d$X)
  w <- c(pre$w[keep], d$w)
  b <- stats::lm.wfit(cbind(1, X), y, w)$coefficients
  b[is.na(b)] <- 0
  has <- stats::complete.cases(CV[ms, ])
  if (any(has)) f[has] <- exp(drop(cbind(1, d$relx(ms[has])) %*% b))
  f
}



test_ndcp_counties <- function(nds, nat_w, kids, usp, imp_col = 'imputed', tag = 'ndcp_counties') {

  #----------------------------------------------------------------------------
  # Test 2 + imputation sensitivity + weight shares.
  #
  # Params: nds (list) setting -> 2019 county rows; nat_w; kids; usp (list)
  #   setting -> US 2019 age-group price vec
  # Returns: (df) compare_fills output + sensitivity rows
  #----------------------------------------------------------------------------

  dens <- county_density()
  cov <- attr(nds, 'cov')
  set.seed(FILL_FOLD_SEED)
  rows <- list(); sens <- list(); shr <- list()
  for (setting in names(nds)) {
    nd <- nds[[setting]] %>% filter(year == 2019L) %>% left_join(dens, by = 'fips') %>%
      mutate(density = ifelse(is.na(density), 3L, density))
    w <- nat_w[[setting]]; us <- usp[[setting]]
    ratio <- function(p) geo_ratio(p, us, w)
    pre <- lapply(setNames(AGES, AGES), function(g) cc_pre(nd %>% filter(age_group == g), cov))
    for (s in STATES) {
      x <- nd %>% filter(st == s)
      cty <- sort(unique(x$fips))
      if (!length(cty)) next
      P <- IM <- matrix(NA, length(cty), length(AGES), dimnames = list(cty, AGES))
      m <- cbind(match(x$fips, cty), match(x$age_group, AGES))
      P[m] <- x$price; IM[m] <- x[[imp_col]]
      k <- x$kids0_4[match(cty, x$fips)]
      dn <- x$density[match(cty, x$fips)]
      CV <- cov[match(cty, cov$fips), c('mhi', 'tpop', 'flfp', 'pov', 'mgmt')]
      priced <- rowSums(is.finite(P)) > 0
      obs <- priced & rowSums(IM & is.finite(P)) == 0   # no priced age group imputed
      truth <- ratio(state_price(P, k, w))
      if (!is.finite(truth)) next
      # shares + sensitivity (counties w/ a price)
      shr[[length(shr) + 1]] <- data.frame(setting = setting, st = s, k_obs = sum(k[obs]), n_obs = sum(obs),
                                           k_imp = sum(k[priced & !obs]), k_none = sum(k[!priced]))
      Pd <- P; Pd[!obs, ] <- NA
      dropped <- ratio(state_price(Pd, k, w))
      sens[[length(sens) + 1]] <- data.frame(setting = setting, st = s, w = kids[[s]],
                                             drop_imputed = 100 * (dropped / truth - 1))
      # masking
      el <- which(obs)
      if (length(el) < 2) next
      for (rp in seq_len(N_REPS)) {
        fold <- sample(rep_len(seq_len(N_FOLDS), length(el)))
        for (f in seq_len(N_FOLDS)) {
          ms <- el[fold == f]
          if (!length(ms) || sum(priced) - length(ms) < 1) next
          Pa <- P; Pa[ms, ] <- NA
          a <- ratio(state_price(Pa, k, w))
          Pc <- Pv <- Pa
          for (i in ms) for (g in AGES) if (is.finite(P[i, g])) {
            same <- is.finite(Pa[, g]) & dn == dn[i]
            use <- if (any(same)) same else is.finite(Pa[, g])
            if (any(use)) Pc[i, g] <- weighted.mean(Pa[use, g], k[use])
          }
          # county_covariates: state mean x covariate factor (state mean if none)
          for (g in AGES) {
            mg <- ms[is.finite(P[ms, g])]
            ug <- is.finite(Pa[, g])
            if (!length(mg) || !any(ug)) next
            fac <- cc_fill(pre[[g]], s, Pa[, g], k, CV, mg)
            Pv[mg, g] <- weighted.mean(Pa[ug, g], k[ug]) * ifelse(is.finite(fac), fac, 1)
          }
          cc <- ratio(state_price(Pc, k, w))
          if (!all(is.finite(c(a, cc)))) next
          cv <- ratio(state_price(Pv, k, w))
          if (!is.finite(cv)) cv <- a   # state mean
          rows[[length(rows) + 1]] <- data.frame(st = s, setting = setting, w = kids[[s]],
                                                 current = 100 * (a / truth - 1),
                                                 density_cell_mean = 100 * (cc / truth - 1),
                                                 county_covariates = 100 * (cv / truth - 1))
        }
      }
    }
  }
  r <- bind_rows(rows)
  cat(sprintf('test 2: %d masked folds, %d states, %d state-setting units\n', nrow(r), n_distinct(r$st),
              nrow(distinct(r, st, setting))))
  out <- compare_fills(tag, truth = rep(0, nrow(r)), preds = as.list(r[, c('current', 'density_cell_mean', 'county_covariates')]),
                       weight = r$w, unit = r$st, current = 'current') %>% mutate(scenario = 'counties')

  # weight shares + sensitivity
  sh <- bind_rows(shr)
  for (sg in unique(sh$setting)) {
    z <- sh[sh$setting == sg, ]
    cat(sprintf('%s: child weight on counties with a price: non-imputed %.1f%%, imputed %.1f%%; no price %.1f%% (all counties, raw PEP children 0-4)\n',
                sg, 100 * sum(z$k_obs) / sum(z$k_obs + z$k_imp), 100 * sum(z$k_imp) / sum(z$k_obs + z$k_imp),
                100 * sum(z$k_none) / sum(z$k_obs + z$k_imp + z$k_none)))
    cat(sprintf('%s: states with no non-imputed priced county: %d of %d; with 1 or fewer: %d\n', sg,
                sum(z$k_obs == 0), nrow(z), sum(z$n_obs <= 1)))
  }
  sn <- bind_rows(sens) %>% filter(is.finite(drop_imputed))
  cat(sprintf('sensitivity (drop imputed counties vs keep, %d state-setting units): weighted MAE %.1f%%, bias %.1f%%\n',
              nrow(sn), weighted.mean(abs(sn$drop_imputed), sn$w), weighted.mean(sn$drop_imputed, sn$w)))
  # Sensitivity, not a fill choice: point stats, percentile intervals over
  # state-cluster draws (shared scorer's boot_weights())
  W  <- boot_weights(sn$st, NULL, FILL_MIN_DRAWS) * sn$w
  bt <- weighted_stats(sn$drop_imputed, W)
  pt <- weighted_stats(sn$drop_imputed, sn$w)[1, ]
  q <- function(x, p) unname(stats::quantile(x, p, na.rm = TRUE))
  sr <- data.frame(fill = paste0(tag, '_sensitivity'), method = 'drop_imputed_vs_keep', loss = 'level',
                   mae = pt[['mae']], mae_lo = q(bt[, 'mae'], 0.025), mae_hi = q(bt[, 'mae'], 0.975),
                   bias = pt[['bias']], bias_lo = q(bt[, 'bias'], 0.025), bias_hi = q(bt[, 'bias'], 0.975),
                   rmse = sqrt(pt[['mse']]), qualifies = NA, chosen = FALSE, scenario = 'sensitivity')
  bind_rows(out, sr)
}



main <- function() {

  #----------------------------------------------------------------------------
  # Runs both tests, writes OUT_FILE.
  #
  # Returns: (df) all results, invisibly
  #----------------------------------------------------------------------------

  for (f in c(NDCP_FILE, PEP_FILE, P0_FILE, TRACTS)) if (!file.exists(f)) stop('MISSING INPUT: ', f)
  cw <- child_weights_by_state()
  kids <- setNames(cw$children[match(STATE_POSTAL_TO_FIPS[STATES], cw$statefip)], STATES)
  if (anyNA(kids)) stop('missing child weights: ', paste(names(kids)[is.na(kids)], collapse = ', '))
  nat_w <- national_age_weights()
  nds <- load_ndcp()
  arrs <- lapply(nds, state_year_arrays)
  # US 2019 age-group price, all counties w/ a price (50 states + DC)
  usp <- lapply(arrs, function(A) colSums(A$num[, '2019', ], na.rm = TRUE) / colSums(A$den[, '2019', ], na.rm = TRUE))

  cat('\n== Test 1: NDCP year when 2019 is missing\n')
  cpi_d <- read_csv(CPI_FILE, show_col_types = FALSE)
  cpi <- setNames(cpi_d$index, cpi_d$year)
  stopifnot(all(as.character(2016:2022) %in% names(cpi)), !any(cpi_d$partial[cpi_d$year <= 2022]))
  t1 <- test_ndcp_year(arrs, nat_w, kids, cpi)
  cat('\n== Test 2: NDCP counties with no price\n')
  t2 <- test_ndcp_counties(nds, nat_w, kids, usp, 'imputed', 'ndcp_counties')
  cat('\n== Test 2 loose: observed = no statewide-regression fill (digit 3 only)\n')
  t2b <- test_ndcp_counties(nds, nat_w, kids, usp, 'd3', 'ndcp_counties_loose')

  out <- bind_rows(t1, t2, t2b) %>% select(fill, scenario, everything())
  utils::write.csv(out, OUT_FILE, row.names = FALSE)
  print(as.data.frame(out %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
  cat('wrote', OUT_FILE, '\n')
  invisible(out)
}



if (sys.nframe() == 0) main()
