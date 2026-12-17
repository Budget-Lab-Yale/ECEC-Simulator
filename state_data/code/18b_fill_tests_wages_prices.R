#------------------------------------------------------------------------------
# 18b_fill_tests_wages_prices.R
#
# Out-of-sample fill tests, wages + prices (docs/state_level_analysis.md sec. 14).
# Criteria fixed there; scored by fill_test_scoring.R (child-weighted MAE, bias,
# RMSE, 500 state-cluster bootstrap draws, fill rule).
#
#   1. OEWS suppressed occupation -- mask one reported basket occupation per
#      state-group (2019), predict group wage ratio. Current: drop occupation,
#      renormalize weights (group_ratio()). Alts: (b) national occupation wage x
#      state's mean ratio on its other occupations, (c) national occupation wage
#      x Census-region mean ratio of the occupation (other states). Pooled over
#      groups + occupations, one fill. Note: weighted version of (b) (ratio on
#      other occupations weighted by w) is algebraically identical to current --
#      (b) uses unweighted mean of occupation-level ratios.
#   2. Wage ratio carry-forward -- anchors 2019-2023, horizons 1-4 yrs, data
#      <= anchor only. Current: carry ratio(k). Alts: (b) partial reversion to 1,
#      rho from pooled AR(1) of (ratio - 1) over years <= k (rho = 1 at k = 2019,
#      no pair), (c) carry + h x region mean annual change over up to 3 yrs
#      before k. Pooled over groups (primary fill), group fills as diagnostics.
#   3. NDCP ratio, states with no price (IN, NM) -- leave one of 49 priced states
#      out, per setting. Current: lm(log ratio ~ log no_ba + log ba + log RPP).
#      Alts: (b) region mean of log ratio (script defines no urbanicity group),
#      (c) 5 nearest states on standardized covariates (header's "most similar"
#      not reproducible), (d) ranger forest, seed 76, defaults, (e) county_model
#      (Affordability Index rule for IN/NM, D173): per setting x age group
#      (infant, toddler, preschool), weighted (county total pop) regression of
#      log 2019 county price, counties of the other priced states, on log median
#      household income, log state OEWS wage ratios (no_ba, ba), log BEA 2019
#      RPP, women's LFPR, family poverty, management share (NDCP county file).
#      Predicts every county of held-out state (covariates complete), child-
#      weighted state mean by age group, ratio at national age weights / NDCP US
#      price (us_week of shipped ndcp file) -- as ndcp_ratio. Index's single wage
#      (OEWS 39-9011) replaced by our two ratios.
#
# Reads: resources/supply|bls_oews|bea|census_population. Local run.
# Usage, from repo root: Rscript state_data/code/18b_fill_tests_wages_prices.R
# Writes: state_data/out/fill_tests_wages_prices.csv
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(dplyr); library(readr)})

# read_weights(), group_ratio(), OCC, EXTRACT, STATE_POSTAL_TO_FIPS
source('resources/supply/oes_childcare_wage_ratios_2019.R')
source('state_data/code/fill_test_scoring.R')
# load_ndcp(), national_age_weights(), AGES (main() guarded, not run)
source('state_data/code/18d_fill_tests_ndcp.R')

OUT_FILE   <- file.path('state_data', 'out', 'fill_tests_wages_prices.csv')
ANNUAL     <- file.path('resources', 'supply', 'state_childcare_wage_ratios_annual.csv')
SHIPPED    <- file.path('resources', 'supply', 'state_childcare_wage_ratios_oes_2019.csv')
NDCP_LOCAL <- file.path('resources', 'supply', 'US_DOL_NDCP__local_care_prices__2019.csv')
RPP_FILE   <- file.path('resources', 'bea', 'US_BEA__regional_price_parities_all_items__2019.csv')
STATES     <- names(STATE_POSTAL_TO_FIPS)   # 50 + DC

# Census region, as ndcp_local_prices_2019.R
REGION_OF <- c(CT = 1, ME = 1, MA = 1, NH = 1, RI = 1, VT = 1, NJ = 1, NY = 1, PA = 1,
               IL = 2, IN = 2, MI = 2, OH = 2, WI = 2, IA = 2, KS = 2, MN = 2, MO = 2, NE = 2, ND = 2, SD = 2,
               DE = 3, FL = 3, GA = 3, MD = 3, NC = 3, SC = 3, VA = 3, DC = 3, WV = 3, AL = 3, KY = 3,
               MS = 3, TN = 3, AR = 3, LA = 3, OK = 3, TX = 3,
               AZ = 4, CO = 4, ID = 4, MT = 4, NV = 4, NM = 4, UT = 4, WY = 4, AK = 4, CA = 4, HI = 4,
               OR = 4, WA = 4)



state_children <- function() {

  #----------------------------------------------------------------------------
  # Children 0-4 by postal code, named num vec.
  #----------------------------------------------------------------------------

  cw <- child_weights_by_state()
  setNames(cw$children[match(STATE_POSTAL_TO_FIPS, cw$statefip)], STATES)
}



test_oews_suppressed <- function(kids) {

  #----------------------------------------------------------------------------
  # Test 1. Mask one occupation per state-group, 2019. Returns compare_fills df.
  #----------------------------------------------------------------------------

  cat('Test 1: OEWS suppressed occupation\n')
  d <- read_csv(EXTRACT, col_types = cols(.default = col_character()))
  W <- read_weights()
  num <- function(x) suppressWarnings(as.numeric(x))
  us <- setNames(num(d$h_median[d$geo == 'US']), d$occ_code[d$geo == 'US'])[OCC]
  H <- t(vapply(STATES, function(g) {
    x <- d[d$geo == g, ]
    setNames(num(x$h_median), x$occ_code)[OCC]
  }, numeric(length(OCC))))
  colnames(H) <- OCC

  # Reproduce shipped ratios from unmasked data
  sh <- read_csv(SHIPPED, show_col_types = FALSE)
  cmp <- do.call(rbind, lapply(setdiff(unique(d$geo), 'US'), function(g) {
    do.call(rbind, lapply(names(W), function(grp) {
      r <- group_ratio(d[d$geo == g, ], us, W[[grp]])$ratio
      data.frame(state = g, educ_group = grp, mine = r)
    }))
  }))
  cmp <- merge(cmp, sh, by = c('state', 'educ_group'))
  ok <- !cmp$fallback
  cat('  shipped reproduction: ', sum(ok), ' non-fallback rows, max |diff| = ',
      format(max(abs(cmp$mine[ok] - cmp$wage_ratio[ok])), digits = 3),
      ' (shipped rounded to 4 dp, so <= 5e-5 expected); fallback rows skipped: ', sum(!ok), '\n', sep = '')

  rows <- list()
  max_id <- 0
  for (g in STATES) {
    dg <- d[d$geo == g, ]
    for (grp in names(W)) {
      w <- W[[grp]]
      basket <- names(w)[w > 0]
      if (length(basket) < 2 || any(!is.finite(H[g, basket]))) next   # need all reported + one left after mask
      truth <- group_ratio(dg, us, w)$ratio
      for (o in basket) {
        mk <- function(v) { x <- dg; x$h_median[x$occ_code == o] <- v; group_ratio(x, us, w)$ratio }
        cur <- mk(NA_character_)
        others <- setdiff(basket, o)
        # (b) unweighted mean ratio on other occupations
        r_other <- mean(H[g, others] / us[others])
        b <- mk(as.character(us[o] * r_other))
        # (b') weighted version, identity check only
        r_w <- sum(w[others] * H[g, others]) / sum(w[others] * us[others])
        max_id <- max(max_id, abs(mk(as.character(us[o] * r_w)) - cur))
        # (c) region mean ratio for occupation, other states only
        oth <- setdiff(STATES[REGION_OF[STATES] == REGION_OF[[g]]], g)
        rr <- mean(H[oth, o] / us[o], na.rm = TRUE)
        cc <- mk(as.character(us[o] * rr))
        rows[[length(rows) + 1]] <- data.frame(state = g, group = grp, occ = o, truth = truth,
                                               cur = cur, b = b, c = cc)
      }
    }
  }
  r <- do.call(rbind, rows)
  cat('  weighted (b) vs current max |diff| = ', format(max_id, digits = 3), ' (identity check)\n', sep = '')
  cat('  masked cells: ', nrow(r), ' state-group-occupation over ', length(unique(r$state)), ' states\n', sep = '')
  compare_fills(fill = 'OEWS suppressed occupation (2019)', truth = r$truth,
                preds = list(drop_renormalize = r$cur, own_other_occ_ratio = r$b, region_occ_ratio = r$c),
                weight = unname(kids[r$state]), unit = r$state, current = 'drop_renormalize')
}



test_carry_forward <- function(kids) {

  #----------------------------------------------------------------------------
  # Test 2. Anchor-year back-test of last-observed-year carry-forward.
  # Returns compare_fills df (pooled fill + one per group).
  #----------------------------------------------------------------------------

  cat('Test 2: wage ratio carry-forward\n')
  a <- read_csv(ANNUAL, show_col_types = FALSE) %>% filter(geo %in% STATES)
  years <- sort(unique(a$year)); last <- max(years)
  grp <- c('no_ba', 'ba')
  R <- lapply(setNames(grp, grp), function(gp) {
    x <- a %>% filter(educ_group == gp)
    m <- matrix(NA_real_, length(STATES), length(years), dimnames = list(STATES, years))
    m[cbind(match(x$geo, STATES), match(x$year, years))] <- x$wage_ratio
    m
  })
  cat('  years ', min(years), '-', last, ', ', length(STATES), ' states (NYC excluded)\n', sep = '')

  rows <- list()
  for (k in 2019:(last - 1)) {
    # rho: pooled AR(1) through origin on (ratio - 1), pairs with t + 1 <= k
    ts <- years[years + 1 <= k]
    rho <- 1
    if (length(ts)) {
      x <- unlist(lapply(R, function(m) as.vector(m[, as.character(ts), drop = FALSE]) - 1))
      y <- unlist(lapply(R, function(m) as.vector(m[, as.character(ts + 1), drop = FALSE]) - 1))
      rho <- min(1, max(0, sum(x * y) / sum(x * x)))
    }
    w0 <- max(2019L, k - 3L)
    for (gp in grp) {
      m <- R[[gp]]
      chg <- if (k > w0) (m[, as.character(k)] - m[, as.character(w0)]) / (k - w0) else rep(0, length(STATES))
      reg_chg <- tapply(chg, REGION_OF[STATES], mean)[as.character(REGION_OF[STATES])]
      for (h in 1:min(4, last - k)) {
        base <- m[, as.character(k)]
        rows[[length(rows) + 1]] <- data.frame(
          state = STATES, group = gp, anchor = k, h = h, truth = m[, as.character(k + h)],
          cur = base, b = 1 + rho^h * (base - 1), c = base + h * unname(reg_chg), rho = rho)
      }
    }
  }
  r <- do.call(rbind, rows)
  print(unique(r[, c('anchor', 'rho')]), row.names = FALSE)
  cat('  masked state-year-group cells: ', nrow(r), ' (', length(STATES), ' states)\n', sep = '')
  run <- function(x, nm) compare_fills(fill = nm, truth = x$truth,
                                       preds = list(carry_forward = x$cur, revert_to_1 = x$b, region_mean_change = x$c),
                                       weight = unname(kids[x$state]), unit = x$state, current = 'carry_forward')
  rbind(run(r, 'Wage ratio carry-forward (pooled groups)'),
        run(r[r$group == 'no_ba', ], 'Wage ratio carry-forward (no_ba)'),
        run(r[r$group == 'ba', ], 'Wage ratio carry-forward (ba)'))
}



county_model_ratio <- function(cty, g, st_cov, w, us_week) {

  #----------------------------------------------------------------------------
  # Index national county model, state g held out: predicted ndcp_ratio.
  #
  # Params:
  #   - cty (df) 2019 county rows, one setting: st, fips, age_group, price,
  #     kids0_4, mhi, tpop, flfp, pov, mgmt (NA = no covariates)
  #   - g (chr) held-out priced state
  #   - st_cov (df) priced states: geo, l1 (log no_ba), l2 (log ba), l3 (log RPP)
  #   - w (num vec) national age weights over AGES
  #   - us_week (dbl) NDCP US price at national age weights
  #
  # Returns: (dbl) predicted state price / US price
  #----------------------------------------------------------------------------

  cty <- cty %>% left_join(st_cov, by = c('st' = 'geo'))
  p <- vapply(AGES, function(a) {
    d <- cty %>% filter(age_group == a, is.finite(l1), is.finite(mhi), is.finite(flfp), is.finite(pov),
                        is.finite(mgmt))
    tr <- d %>% filter(st != g, is.finite(price), price > 0)
    te <- d %>% filter(st == g)
    fit <- lm(log(price) ~ log(mhi) + l1 + l2 + l3 + flfp + pov + mgmt, data = tr, weights = tpop)
    weighted.mean(exp(predict(fit, newdata = te)), te$kids0_4)
  }, numeric(1))
  sum(w * p) / sum(w) / us_week
}



test_ndcp_ratio <- function(kids) {

  #----------------------------------------------------------------------------
  # Test 3. Leave one priced state out, per setting. Returns compare_fills df.
  #----------------------------------------------------------------------------

  cat('Test 3: NDCP ratio, states with no price\n')
  nd <- read_csv(NDCP_LOCAL, show_col_types = FALSE)
  wr <- read_csv(SHIPPED, show_col_types = FALSE) %>% select(geo = state, educ_group, wage_ratio) %>%
    tidyr::pivot_wider(names_from = educ_group, values_from = wage_ratio)
  rp <- read_csv(RPP_FILE, show_col_types = FALSE) %>% filter(bea_geography == 'state') %>%
    select(geo, rpp = rpp_all_items_2019)
  nds <- load_ndcp(); cov <- attr(nds, 'cov'); nat_w <- national_age_weights()
  out <- list(); pooled <- list()
  for (s in c('center', 'home')) {
    x <- nd %>% filter(setting == s, geo %in% STATES, !grepl('^imputed', source), !is.na(ndcp_ratio)) %>%
      left_join(wr, by = 'geo') %>% left_join(rp, by = 'geo') %>%
      mutate(lr = log(ndcp_ratio), l1 = log(no_ba), l2 = log(ba), l3 = log(rpp), region = REGION_OF[geo])
    stopifnot(all(is.finite(c(x$lr, x$l1, x$l2, x$l3))))
    n <- nrow(x)
    cat('  ', s, ': ', n, ' priced states\n', sep = '')
    cty <- nds[[s]] %>% filter(year == 2019L) %>% left_join(cov, by = 'fips')
    st_cov <- x %>% select(geo, l1, l2, l3)
    us_week <- unique(nd$us_week[nd$setting == s & !is.na(nd$us_week)])
    stopifnot(length(us_week) == 1)
    P <- matrix(NA_real_, n, 5, dimnames = list(NULL, c('regression', 'region_mean', 'nearest_5', 'forest',
                                                        'county_model')))
    for (i in seq_len(n)) {
      tr <- x[-i, ]; te <- x[i, ]
      P[i, 'regression'] <- predict(lm(lr ~ l1 + l2 + l3, data = tr), newdata = te)
      P[i, 'region_mean'] <- mean(tr$lr[tr$region == te$region])
      cv <- c('l1', 'l2', 'l3')
      mu <- colMeans(tr[cv]); sdv <- apply(tr[cv], 2, sd)
      z <- function(m) sweep(sweep(as.matrix(m), 2, mu), 2, sdv, '/')
      dist <- sqrt(rowSums(sweep(z(tr[cv]), 2, as.numeric(z(te[cv])))^2))
      P[i, 'nearest_5'] <- mean(tr$lr[order(dist)[1:5]])
      set.seed(FILL_FOLD_SEED)
      rf <- ranger::ranger(lr ~ l1 + l2 + l3, data = as.data.frame(tr))
      P[i, 'forest'] <- predict(rf, data = as.data.frame(te))$predictions
      P[i, 'county_model'] <- log(county_model_ratio(cty, te$geo, st_cov, nat_w[[s]], us_week))
    }
    pct <- function(p) abs(exp(p) / x$ndcp_ratio - 1)
    cat('  ', s, ' unweighted LOO MAE, regression: ', sprintf('%.1f%%', 100 * mean(pct(P[, 'regression']))),
        ' (header: ', if (s == 'center') '12.5%' else '12.0%', ')\n', sep = '')
    rel <- function(p) exp(p) / x$ndcp_ratio   # truth = 1, error = pred / truth - 1
    out[[s]] <- compare_fills(fill = paste0('NDCP ratio, no-price states (', s, ')'), truth = rep(1, n),
                              preds = list(regression = rel(P[, 'regression']), region_mean = rel(P[, 'region_mean']),
                                           nearest_5 = rel(P[, 'nearest_5']), forest = rel(P[, 'forest']),
                                           county_model = rel(P[, 'county_model'])),
                              weight = unname(kids[x$geo]), unit = x$geo, current = 'regression')
    pooled[[s]] <- list(P = apply(P, 2, rel), geo = x$geo)
  }
  # One rule per fill -- choice on both settings stacked, state = bootstrap cluster
  pp <- do.call(rbind, lapply(pooled, `[[`, 'P'))
  pg <- unlist(lapply(pooled, `[[`, 'geo'))
  out$both <- compare_fills(fill = 'NDCP ratio, no-price states (both settings)', truth = rep(1, length(pg)),
                            preds = lapply(setNames(colnames(pp), colnames(pp)), function(m) pp[, m]),
                            weight = unname(kids[pg]), unit = pg, current = 'regression')
  do.call(rbind, out)
}



main <- function() {
  kids <- state_children()
  stopifnot(all(is.finite(kids)))
  res <- rbind(test_oews_suppressed(kids), test_carry_forward(kids), test_ndcp_ratio(kids))
  rownames(res) <- NULL
  dir.create(dirname(OUT_FILE), showWarnings = FALSE, recursive = TRUE)
  write.csv(res, OUT_FILE, row.names = FALSE)
  cat('wrote ', OUT_FILE, ' (', nrow(res), ' rows)\n', sep = '')
  print(res %>% mutate(across(where(is.numeric), ~ signif(.x, 3))) %>%
          select(fill, method, mae, mae_lo, mae_hi, bias, bias_lo, bias_hi, loss_change, cut_contrast_hi, qualifies, chosen),
        width = 250)
  invisible(res)
}



main()
