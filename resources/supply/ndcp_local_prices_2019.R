#------------------------------------------------------------------------------
# ndcp_local_prices_2019.R -- 2019 local care price per child-hour, centre and
# paid home, every geography (50 states, DC, NYC). Feeds local per-unit
# residual in state_supply_params.R: residual = local price - local labour cost.
#
# NDCP side: 2019 county median full-time weekly price (centre MC*, family
# child care MFCC*; infant, toddler, preschool -- 11_ndcp_price_comparison.R
# AGE_GROUPS), all values incl. NDCP-imputed. Geo x age group price = mean of
# county prices weighted by Census PEP 2019 children 0-4, counties w/ a price.
# NYC = five NYC counties.
#
# Geo price = age groups weighted by model children in the setting (p0, ACS
# 2019, kindergarten dropped): centre = Low- + High-Priced Center-Based,
# home = Paid Home-Based. Age group w/out NDCP price -> geo price over
# observed groups x national ratio (all groups / observed groups, national
# age-group prices at geo's weights) -- missing age does not shift level.
# Fills, each chosen by out-of-sample test (docs/state_level_analysis.md sec.
# 14): county w/o price -> state mean x county-covariate factor
# (fill_county_prices()); geo w/out 2019 price -> linear interpolation
# between nearest years before + after 2019, else nearest year in 2016-2022
# scaled by national change; no NDCP price in any year 2008-2022 (IN, NM) ->
# national county model (county_model_ratio()). Same formula as other geos
# from there.
#
# Level: NSECE national price kept (beta, rho calibrated at NSECE prices) --
# NDCP gives geography only, as OES does for wages (oes_childcare_wage_ratios_
# 2019.R: w_0 = NSECE wage x state / national ratio, composition fixed at
# national weights). target price = NSECE national price x ndcp_ratio, where
# ndcp_ratio = NDCP geo price / NDCP US price, both at NATIONAL model age
# weights (US = PEP-0-4-weighted county mean, 2019), NSECE centre price at
# national tier mix (low-tier share of model centre children, 50 states +
# DC), home: NSECE home price. Ratio moves w/ local prices only, not w/ geo's
# age or tier mix (Anna, 2026-11-06). Before: NDCP geo price at geo's own age
# weights x one level (NSECE price at each geo's tier mix / NDCP, both
# child-weighted over states).
#
# Other base years (--year, STATE_BASE_YEARS): NDCP_YEAR = base year, or
# 2022 (NDCP's last year) for a later base year -- every rule above runs at
# NDCP_YEAR, ratio carried forward to base year (fill test 18f, 2-year
# back-test: carry forward kept). Level: NSECE base-year national price.
# PEP, p0 age weights, OEWS ratios, RPP (IN/NM county model): base year.
#
# Usage: Rscript resources/supply/ndcp_local_prices_2019.R [--year 2019]
#   writes resources/supply/US_DOL_NDCP__local_care_prices__<year>.csv (+ .provenance.txt)
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(dplyr); library(readr); library(yaml)})

# read_ndcp(), AGE_GROUPS, NDCP_FILE, PEP_FILE, P0_FILE, SUBSTATE_GEOGRAPHIES
source('state_data/code/11_ndcp_price_comparison.R')

ALL_YEARS <- 2008:2022  # interpolation window
BASE_YEAR <- local({ a <- commandArgs(TRUE); if ('--year' %in% a) as.integer(a[which(a == '--year') + 1]) else 2019L })
NDCP_YEAR <- min(BASE_YEAR, max(ALL_YEARS))   # last NDCP year for later base years
if (BASE_YEAR != 2019L) {
  PEP_FILE <- file.path('resources', 'census_population',
                        paste0('US_PEP__population_children_age_0_4_by_county__', BASE_YEAR, '.csv'))
  P0_FILE  <- file.path('resources', 'acs', paste0('US_ACS__p0_children_by_care_type_hours_age__', BASE_YEAR, '.csv'))
}

NATIONAL <- file.path('resources', 'supply', paste0('US_NSECE__national_supply_parameters__', BASE_YEAR, '.yaml'))
OUT      <- file.path('resources', 'supply', paste0('US_DOL_NDCP__local_care_prices__', BASE_YEAR, '.csv'))
TRACTS   <- file.path('resources', 'census_population', 'US_Census__tract_urban_rural_children_under5__2010.csv')
WAGES    <- file.path('resources', 'supply', paste0('state_childcare_wage_ratios_oes_', BASE_YEAR, '.csv'))   # oes_childcare_wage_ratios_2019.R
# 2019: BEA 2019 state file; other years: annual RPP panel (geo, year, all_items)
RPP      <- if (BASE_YEAR == 2019L) file.path('resources', 'bea', 'US_BEA__regional_price_parities_all_items__2019.csv') else
              file.path('resources', 'bea', 'regional_price_parities_annual.csv')
YEARS    <- 2016:2022   # nearest-year fallback window
CC_MIN_FIT <- 50L       # fit rows county-covariate fill needs (Index CHILDCARE_FILL_MIN_COUNTIES)
# Census region (NSECE CB9 / HH9 _REGION: 1 Northeast, 2 Midwest, 3 South, 4 West)
REGION_OF <- c(CT = 1, ME = 1, MA = 1, NH = 1, RI = 1, VT = 1, NJ = 1, NY = 1, PA = 1,
               IL = 2, IN = 2, MI = 2, OH = 2, WI = 2, IA = 2, KS = 2, MN = 2, MO = 2, NE = 2, ND = 2, SD = 2,
               DE = 3, FL = 3, GA = 3, MD = 3, NC = 3, SC = 3, VA = 3, DC = 3, WV = 3, AL = 3, KY = 3,
               MS = 3, TN = 3, AR = 3, LA = 3, OK = 3, TX = 3,
               AZ = 4, CO = 4, ID = 4, MT = 4, NV = 4, NM = 4, UT = 4, WY = 4, AK = 4, CA = 4, HI = 4,
               OR = 4, WA = 4)
SETTING_TYPES <- list(center = c('Low-Priced Center-Based', 'High-Priced Center-Based'),
                      home   = 'Paid Home-Based')



national_prices <- function(path = NATIONAL) {

  #----------------------------------------------------------------------------
  # NSECE base-year national price per child-hour by sector: (L_req x M) %*% w
  # + residual (M = labor_cost_multipliers, 1 when absent -- as
  # get_labor_cost_matrix()).
  #
  # Params:
  #   - path (chr): national supply yaml
  #
  # Returns: (num vec) low, high, home
  #----------------------------------------------------------------------------

  y <- read_yaml(path)
  m <- function(s) if (is.null(y$labor_cost_multipliers)) 1 else unlist(y$labor_cost_multipliers[[s]])[c('no_ba', 'ba')]
  p <- function(s) sum(unlist(y$labor_requirements[[s]])[c('no_ba', 'ba')] * m(s) *
                         unlist(y$wages)[c('no_ba', 'ba')]) + y$per_unit_residual[[s]]
  c(low = p('low_price_center_based'), high = p('high_price_center_based'), home = p('paid_home_based'))
}



geo_prices <- function(setting, weights, pep) {

  #----------------------------------------------------------------------------
  # NDCP weekly price per geo for one setting, model age weights, missing age
  # groups adjusted by national ratio.
  #
  # Params:
  #   - setting (chr): 'center' or 'home'
  #   - weights (tibble): geo, age_group, w (model children)
  #   - pep (tibble): fips, kids0_4
  #
  # Returns: (tibble) geo, ndcp_week, age_groups_observed
  #----------------------------------------------------------------------------

  nd <- ndcp_county_rows(ndcp_sheet(), setting) %>%
    filter(st %in% names(STATE_POSTAL_TO_FIPS), year %in% ALL_YEARS) %>%
    inner_join(pep, by = 'fips') %>% fill_county_prices(ndcp_county_covariates())
  nyc <- SUBSTATE_GEOGRAPHIES[['NYC']]
  nyc_fips <- paste0(sprintf('%02d', nyc$statefip), sprintf('%03d', nyc$countyfip))
  nd <- bind_rows(nd %>% mutate(geo = st), nd %>% filter(fips %in% nyc_fips) %>% mutate(geo = 'NYC'))
  gya <- nd %>% filter(!is.na(price)) %>% group_by(geo, year, age_group) %>%
    summarise(p = weighted.mean(price, kids0_4), .groups = 'drop')
  usy <- nd %>% filter(!is.na(price), geo != 'NYC') %>% group_by(year, age_group) %>%
    summarise(p_us = weighted.mean(price, kids0_4), .groups = 'drop')
  # Year per geo: 2019; else linear interpolation by age group between geo's
  # nearest NDCP years before + after 2019 (2008-2022); else nearest year(s)
  # in 2016-2022 (ties averaged), scaled to 2019 by national age-group price
  # change. Fill test 2026-12-17 (state_data/code/18d, 2019 masked, three gap
  # patterns pooled): MAE 2.24% interpolation vs 3.08% nearest year scaled.
  # NDCP_YEAR in place of 2019 for later base years
  yrs <- gya %>% distinct(geo, year) %>% group_by(geo) %>%
    summarise(has19 = any(year == NDCP_YEAR),
              y0 = suppressWarnings(max(year[year < NDCP_YEAR])), y1 = suppressWarnings(min(year[year > NDCP_YEAR])),
              .groups = 'drop')
  near <- gya %>% filter(year %in% YEARS) %>% distinct(geo, year) %>% mutate(dist = abs(year - NDCP_YEAR)) %>%
    group_by(geo) %>% filter(dist == min(dist)) %>% ungroup() %>% select(geo, year)
  pick <- yrs %>% mutate(rule = ifelse(has19, 'obs', ifelse(is.finite(y0) & is.finite(y1), 'interp', 'near')))
  g19 <- gya %>% semi_join(pick %>% filter(rule == 'obs'), by = 'geo') %>% filter(year == NDCP_YEAR) %>%
    transmute(geo, age_group, p, ndcp_years = as.character(NDCP_YEAR))
  gin <- pick %>% filter(rule == 'interp') %>%
    inner_join(gya %>% rename(y0 = year, p0 = p), by = c('geo', 'y0')) %>%
    inner_join(gya %>% rename(y1 = year, p1 = p), by = c('geo', 'y1', 'age_group')) %>%
    transmute(geo, age_group, p = p0 + (p1 - p0) * (NDCP_YEAR - y0) / (y1 - y0),
              ndcp_years = paste0('interp_', y0, '_', y1))
  gnr <- gya %>% inner_join(near %>% semi_join(pick %>% filter(rule == 'near'), by = 'geo'),
                            by = c('geo', 'year')) %>%
    left_join(usy, by = c('year', 'age_group')) %>%
    left_join(usy %>% filter(year == NDCP_YEAR) %>% select(age_group, p_us19 = p_us), by = 'age_group') %>%
    group_by(geo, age_group) %>%
    summarise(p = mean(p * p_us19 / p_us), ndcp_years = paste(sort(unique(year)), collapse = ';'), .groups = 'drop')
  ga <- bind_rows(g19, gin, gnr)
  us <- usy %>% filter(year == NDCP_YEAR) %>% select(age_group, p_us)
  weights %>%
    left_join(ga, by = c('geo', 'age_group')) %>%
    left_join(us, by = 'age_group') %>%
    group_by(geo) %>%
    summarise(age_groups_observed = sum(!is.na(p)),
              ndcp_years = paste(unique(na.omit(ndcp_years)), collapse = ';'),
              obs   = sum((w * p)[!is.na(p)]) / sum(w[!is.na(p)]),
              ratio = sum(w * p_us) / sum(w) / (sum((w * p_us)[!is.na(p)]) / sum(w[!is.na(p)])),
              us_week = sum(w * p_us) / sum(w),
              .groups = 'drop') %>%
    mutate(ndcp_week = ifelse(age_groups_observed > 0, obs * ratio, NA_real_)) %>%
    select(geo, ndcp_week, us_week, age_groups_observed, ndcp_years)
}



ndcp_sheet <- local({

  # NDCP county sheet, all years, all text -- read once per session (91 MB)
  cache <- NULL
  function() {
    if (is.null(cache)) {
      if (!file.exists(NDCP_FILE)) stop('MISSING INPUT: ', NDCP_FILE)
      cache <<- readxl::read_excel(NDCP_FILE, sheet = 1, col_types = 'text')
    }
    cache
  }
})



ndcp_county_covariates <- function(d = ndcp_sheet()) {

  #----------------------------------------------------------------------------
  # County covariates by year from NDCP county file (Affordability Index
  # ndcp_county_covariates()): drops counties w/ income <= 0, pop <= 0, or
  # missing LFPR, poverty, management share.
  #
  # Params:
  #   - d (df): raw NDCP sheet, all text
  #
  # Returns: (tibble) fips, year, mhi (2022 $), tpop, flfp (women 20-64), pov
  #   (family poverty rate), mgmt (management-occupation share)
  #----------------------------------------------------------------------------

  num <- function(x) suppressWarnings(as.numeric(x))
  cf <- as.integer(d$COUNTY_FIPS_CODE)
  fips <- if (max(cf, na.rm = TRUE) < 1000) paste0(sprintf('%02d', as.integer(d$STATE_FIPS)), sprintf('%03d', cf))
          else sprintf('%05d', cf)
  tibble(fips = fips, year = as.integer(d$STUDYYEAR), mhi = num(d$MHI_2022), tpop = num(d$TOTALPOP),
         flfp = num(d$FLFPR_20to64), pov = num(d$PR_F), mgmt = num(d$EMP_M)) %>%
    filter(mhi > 0, tpop > 0, !is.na(flfp), !is.na(pov), !is.na(mgmt)) %>%
    distinct(fips, year, .keep_all = TRUE)
}



fill_county_prices <- function(nd, cov) {

  #----------------------------------------------------------------------------
  # County w/ no NDCP price -> child-weighted mean of state's priced counties
  # x exp(predicted log price relative to state mean), Affordability Index
  # county-covariate fill (D173). Regression per year x age group, weighted by
  # county population, over priced counties of every state w/ >= 2 priced
  # counties w/ covariates: log(price / state mean) on log income, log
  # population, women's LFPR, family poverty, management share, each relative
  # to state (log or plain difference from population-weighted state mean).
  # County w/o covariates, or < CC_MIN_FIT fit rows -> state mean. Fill test
  # 2026-12-17 (state_data/code/18d): MAE 0.98% vs 1.57% for state mean,
  # 1.29% for density-cell mean; bias -0.03% vs -0.17%.
  #
  # Params:
  #   - nd (tibble): NDCP county rows w/ fips, st, year, age_group, price, kids0_4
  #   - cov (tibble): ndcp_county_covariates()
  #
  # Returns: (tibble) nd, price filled where state has a priced county
  #----------------------------------------------------------------------------

  x <- nd %>% left_join(cov, by = c('fips', 'year'))
  has_cov <- stats::complete.cases(x[, c('mhi', 'tpop', 'flfp', 'pov', 'mgmt')])
  for (idx in split(seq_len(nrow(x)), list(x$year, x$age_group), drop = TRUE)) {
    parts <- lapply(split(idx, x$st[idx]), function(i) {
      ok <- is.finite(x$price[i]) & is.finite(x$kids0_4[i])
      if (!any(ok) || sum(x$kids0_4[i][ok]) <= 0) return(NULL)
      sm <- weighted.mean(x$price[i][ok], x$kids0_4[i][ok])
      cm <- ok & has_cov[i]
      R <- matrix(NA_real_, length(i), 5)
      if (sum(cm) >= 2) {
        wm <- function(v) weighted.mean(v[cm], x$tpop[i][cm])
        mu <- c(log(wm(x$mhi[i])), log(wm(x$tpop[i])), wm(x$flfp[i]), wm(x$pov[i]), wm(x$mgmt[i]))
        R <- cbind(log(x$mhi[i]), log(x$tpop[i]), x$flfp[i], x$pov[i], x$mgmt[i]) -
          matrix(mu, length(i), 5, byrow = TRUE)
      } else {
        cm[] <- FALSE
      }
      list(i = i, sm = sm, R = R, fit = cm)
    })
    parts <- parts[!vapply(parts, is.null, logical(1))]
    if (!length(parts)) next
    X <- do.call(rbind, lapply(parts, function(q) q$R[q$fit, , drop = FALSE]))
    y <- unlist(lapply(parts, function(q) log(x$price[q$i][q$fit] / q$sm)))
    w <- unlist(lapply(parts, function(q) x$tpop[q$i][q$fit]))
    b <- if (length(y) >= CC_MIN_FIT) stats::lm.wfit(cbind(1, X), y, w)$coefficients else NULL
    if (!is.null(b)) b[is.na(b)] <- 0
    for (q in parts) {
      m <- which(!is.finite(x$price[q$i]))
      if (!length(m)) next
      f <- rep(1, length(m))
      use <- stats::complete.cases(q$R[m, , drop = FALSE])
      if (!is.null(b) && any(use)) f[use] <- exp(drop(cbind(1, q$R[m[use], , drop = FALSE]) %*% b))
      x$price[q$i[m]] <- q$sm * f
    }
  }
  x %>% select(all_of(names(nd)))
}



county_model_ratio <- function(cty, st_cov, target, w, us_week) {

  #----------------------------------------------------------------------------
  # NDCP ratio of state w/ no NDCP price in any year (IN, NM), Affordability
  # Index national county model (D173): per age group, population-weighted
  # regression of log 2019 county price over every priced county on log
  # county income, log state OEWS childcare wage ratios (no BA, BA), log state
  # 2019 RPP, women's LFPR, family poverty, management share. Target's
  # counties take predicted price; state price = child-weighted mean. Fill
  # test 2026-12-17 (state_data/code/18b, 49 states left out, both settings):
  # MAE 0.081 vs 0.111 state regression, 0.104 five nearest states; bias
  # -0.001.
  #
  # Params:
  #   - cty (tibble): 2019 county rows, one setting: st, fips, age_group,
  #     price, kids0_4, mhi, tpop, flfp, pov, mgmt
  #   - st_cov (tibble): geo, l1 (log no_ba), l2 (log ba), l3 (log RPP)
  #   - target (chr): state postal code
  #   - w (num vec): national age weights, named by age group
  #   - us_week (dbl): NDCP US price at national age weights
  #
  # Returns: (dbl) predicted state price / US price
  #----------------------------------------------------------------------------

  d <- cty %>% inner_join(st_cov, by = c('st' = 'geo')) %>%
    filter(is.finite(l1), is.finite(l2), is.finite(l3), is.finite(mhi), is.finite(flfp),
           is.finite(pov), is.finite(mgmt))
  p <- vapply(names(w), function(a) {
    da <- d %>% filter(age_group == a)
    tr <- da %>% filter(st != target, is.finite(price), price > 0)
    te <- da %>% filter(st == target)
    if (!nrow(te)) stop('county model: no ', target, ' counties w/ covariates, age group ', a)
    fit <- lm(log(price) ~ log(mhi) + l1 + l2 + l3 + flfp + pov + mgmt, data = tr, weights = tpop)
    weighted.mean(exp(predict(fit, newdata = te)), te$kids0_4)
  }, numeric(1))
  sum(w * p) / sum(w) / us_week
}



# Source-label suffix when NDCP_YEAR ratio carried to later base year
carry_tag <- function() if (BASE_YEAR == NDCP_YEAR) '' else paste0('_carried_', NDCP_YEAR, '_', BASE_YEAR)



parent_geo_postal <- function(geo) if (geo %in% names(SUBSTATE_GEOGRAPHIES)) 'NY' else geo



density_mix <- function(path = TRACTS) {

  #----------------------------------------------------------------------------
  # Geo child-under-5 shares by NSECE community urban density, 2010 tracts:
  # tract urban share >= 0.85 -> 1, >= 0.30 -> 2, else 3 (urban_density.R;
  # tract's own share stands in for NSECE's 2-mile circle). NYC = 5 counties.
  #
  # Params:
  #   - path (chr): acquire_tract_urban_children_2010.R output
  #
  # Returns: (tibble) geo, density, share
  #----------------------------------------------------------------------------

  tr <- read_csv(path, col_types = cols(.default = 'c')) %>%
    mutate(across(c(pop_total, pop_urban, children_under5), as.numeric),
           u = ifelse(pop_total > 0, pop_urban / pop_total, 0),
           density = ifelse(u >= 0.85, 1L, ifelse(u >= 0.30, 2L, 3L)),
           geo = names(STATE_POSTAL_TO_FIPS)[match(as.integer(state), STATE_POSTAL_TO_FIPS)])
  nyc <- SUBSTATE_GEOGRAPHIES[['NYC']]
  bind_rows(tr, tr %>% filter(as.integer(state) == nyc$statefip[1], as.integer(county) %in% nyc$countyfip) %>%
              mutate(geo = 'NYC')) %>%
    group_by(geo, density) %>% summarise(k = sum(children_under5), .groups = 'drop') %>%
    group_by(geo) %>% mutate(share = k / sum(k)) %>% ungroup() %>% select(geo, density, share)
}



main <- function() {

  #----------------------------------------------------------------------------
  # Writes OUT: one row per geo x setting.
  #
  # Returns: (tibble) output rows, invisibly
  #----------------------------------------------------------------------------

  for (f in c(NDCP_FILE, PEP_FILE, P0_FILE, NATIONAL, WAGES, RPP)) if (!file.exists(f)) stop('MISSING INPUT: ', f)
  pn <- national_prices()
  pep <- read_csv(PEP_FILE, col_types = cols(.default = 'c')) %>%
    transmute(fips = paste0(STATE, COUNTY), state = as.integer(STATE), kids0_4 = as.numeric(TOT_POP))
  ag <- bind_rows(lapply(names(AGE_GROUPS), function(a) tibble(age = AGE_GROUPS[[a]]$ages, age_group = a)))
  p0 <- read_csv(P0_FILE, show_col_types = FALSE) %>% filter(kindergarten == 0) %>% inner_join(ag, by = 'age')

  # National age weights (50 states + DC) by setting, same for every geo
  nat_weights <- lapply(setNames(names(SETTING_TYPES), names(SETTING_TYPES)), function(s) {
    nw <- p0 %>% filter(ecec_type %in% SETTING_TYPES[[s]], geo %in% names(STATE_POSTAL_TO_FIPS)) %>%
      group_by(age_group) %>% summarise(w = sum(children), .groups = 'drop')
    setNames(nw$w, nw$age_group)
  })
  out <- bind_rows(lapply(names(SETTING_TYPES), function(s) {
    cs <- p0 %>% filter(ecec_type %in% SETTING_TYPES[[s]])
    nat_w <- tibble(age_group = names(nat_weights[[s]]), w = unname(nat_weights[[s]]))
    wt <- tidyr::crossing(geo = unique(cs$geo), nat_w)
    tier <- p0 %>% filter(ecec_type %in% SETTING_TYPES$center) %>% group_by(geo) %>%
      summarise(low_tier_share = sum(children[ecec_type == 'Low-Priced Center-Based']) / sum(children),
                .groups = 'drop')
    cn <- p0 %>% filter(ecec_type %in% SETTING_TYPES$center, geo %in% names(STATE_POSTAL_TO_FIPS))
    nat_low <- sum(cn$children[cn$ecec_type == 'Low-Priced Center-Based']) / sum(cn$children)
    nsece_national <- if (s == 'center') nat_low * pn['low'] + (1 - nat_low) * pn['high'] else pn['home']
    geo_prices(s, wt, pep %>% select(fips, kids0_4)) %>% left_join(tier, by = 'geo') %>%
      mutate(setting = s, nsece_national = unname(nsece_national), ndcp_ratio = ndcp_week / us_week,
             target_price = nsece_national * ndcp_ratio,
             source = ifelse(is.na(ndcp_week), NA_character_, paste0('ndcp_', gsub(';', '_', ndcp_years),
                                                                      carry_tag())))
  })) %>%
    select(geo, setting, ndcp_week, us_week, ndcp_ratio, age_groups_observed, ndcp_years, low_tier_share,
           nsece_national, target_price, source) %>%
    arrange(setting, geo)

  # No NDCP price in any year (IN, NM): ndcp_ratio from national county model
  wr <- read_csv(WAGES, show_col_types = FALSE) %>% select(geo = state, educ_group, wage_ratio) %>%
    tidyr::pivot_wider(names_from = educ_group, values_from = wage_ratio)
  rp <- if (BASE_YEAR == 2019L) {
    read_csv(RPP, show_col_types = FALSE) %>% filter(bea_geography == 'state') %>% select(geo, rpp = rpp_all_items_2019)
  } else {
    read_csv(RPP, show_col_types = FALSE) %>% filter(year == BASE_YEAR) %>% select(geo, rpp = all_items)
  }
  st_cov <- wr %>% inner_join(rp, by = 'geo') %>% transmute(geo, l1 = log(no_ba), l2 = log(ba), l3 = log(rpp))
  cov19 <- ndcp_county_covariates() %>% filter(year == NDCP_YEAR) %>% select(-year)
  miss <- which(is.na(out$target_price))
  for (k in miss) {
    s <- out$setting[k]
    cty <- ndcp_county_rows(ndcp_sheet(), s) %>% filter(year == NDCP_YEAR, st %in% names(STATE_POSTAL_TO_FIPS)) %>%
      inner_join(pep %>% select(fips, kids0_4), by = 'fips') %>% left_join(cov19, by = 'fips')
    out$ndcp_ratio[k] <- county_model_ratio(cty, st_cov, out$geo[k], nat_weights[[s]], out$us_week[k])
    cat(s, ':', out$geo[k], 'ndcp_ratio', round(out$ndcp_ratio[k], 3), '(county model)\n')
  }
  out$target_price[miss] <- out$nsece_national[miss] * out$ndcp_ratio[miss]
  out$source[miss]       <- paste0('imputed_county_model', carry_tag())

  geos <- c(names(STATE_POSTAL_TO_FIPS), names(SUBSTATE_GEOGRAPHIES))
  for (s in names(SETTING_TYPES)) {
    x <- out[out$setting == s, ]
    if (!setequal(x$geo, geos) || any(!is.finite(x$target_price) | x$target_price <= 0)) {
      stop(s, ': geographies missing or local price invalid')
    }
  }
  write_csv(out, OUT)
  inputs <- c(NDCP_FILE, PEP_FILE, P0_FILE, NATIONAL, WAGES, RPP)
  writeLines(c('script: resources/supply/ndcp_local_prices_2019.R',
               paste('run at:', format(Sys.time(), '%Y-%m-%d %H:%M:%S %Z')),
               paste0('input md5: ', unname(tools::md5sum(inputs)), '  ', inputs)),
             paste0(OUT, '.provenance.txt'))
  cat('wrote', OUT, '\n')
  print(out %>% group_by(setting, source) %>%
          summarise(n = n(), min = min(target_price), max = max(target_price), .groups = 'drop'))
  invisible(out)
}



if (sys.nframe() == 0) main()
