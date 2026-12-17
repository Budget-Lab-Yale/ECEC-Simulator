#------------------------------------------------------------------------------
# 18e_fill_tests_nsch_rate.R -- fill test: state participation rate for a base
# year w/ no NSCH wave (docs/state_level_analysis.md sec. 14).
#
# NSCH k6q20 (10+ hrs/week non-parental care) runs 2016-2022; 2023 drops it.
# 2024 base year needs a state rate anyway. Every rule fixes state PATTERN
# only -- level set from NSECE 2024 in the build, so each prediction here
# scaled to held-out wave's child-weighted national mean (oracle level).
#
# Back-test: target wave t, info = waves <= t - h, h = 1, 2; t in 2020-2022
# (post-2019 targets, as 2024). 5 target sets x 51 states. Truth = target
# wave's state rate (design se ~5 pts -- same noise every rule).
#
# Rules (pools = inverse-variance mean of wave rates, se_design):
#   Pre-COVID pool 2016-19 (proposed current: 2019 build's own pool)
#   Latest wave; latest 2 waves; all waves in info set
#   Shrink latest toward 2016-19 pool (precision weights, between-wave var)
#   Region mean of 2016-19 pool; national (no state pattern)
#
# Writes state_data/out/fill_tests_nsch_rate.csv. Run from repo root.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(dplyr); library(readr) })
source('state_data/code/shared_setup.R')
source('state_data/code/fill_test_scoring.R')

PRE_COVID <- 2016:2019
TARGETS   <- 2020:2022
HORIZONS  <- 1:2



ivw_pool <- function(w, waves) {

  #----------------------------------------------------------------------------
  # Inverse-variance mean of wave rates by geo.
  #   - w (df): single-wave rows (geo, wave int, rate, se_design)
  #   - waves (int): waves to pool
  # Returns: (df) geo, rate
  #----------------------------------------------------------------------------

  w %>% filter(wave %in% waves) %>%
    group_by(geo) %>%
    summarise(rate = sum(rate / se_design^2) / sum(1 / se_design^2),
              var  = 1 / sum(1 / se_design^2), .groups = 'drop')
}



scale_to <- function(pred, children, level) {

  # Prediction rescaled so child-weighted mean equals level. Returns: (num)
  pred * level / (sum(pred * children) / sum(children))
}



main <- function() {

  w <- read_csv(file.path(STATE_DATA_ROOT, 'out', 'nsch_participation_rate_by_wave.csv'),
                show_col_types = FALSE) %>%
    filter(grepl('^[0-9]{4}$', wave)) %>% mutate(wave = as.integer(wave))
  fips <- read_csv('resources/census_population/US_PEP__population_children_age_0_4_by_county__2019.csv',
                   col_types = 'ccccd') %>%
    group_by(statefip = as.integer(STATE)) %>% summarise(children = sum(TOT_POP), .groups = 'drop')
  geo_meta <- tibble(geo = c(state.abb, 'DC'),
                     statefip = c(1, 2, 4, 5, 6, 8, 9, 10, 12, 13, 15, 16, 17, 18, 19, 20, 21, 22,
                                  23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38,
                                  39, 40, 41, 42, 44, 45, 46, 47, 48, 49, 50, 51, 53, 54, 55, 56, 11),
                     region = c(as.character(state.region), 'South')) %>%
    left_join(fips, by = 'statefip')

  rows <- list()
  for (t in TARGETS) for (h in HORIZONS) {
    info <- min(w$wave):(t - h)
    if (max(info) < max(PRE_COVID)) next
    tr  <- w %>% filter(wave == t) %>% select(geo, truth = rate)
    pre <- ivw_pool(w, PRE_COVID)
    lat <- ivw_pool(w, max(info))
    l2  <- ivw_pool(w, tail(info, 2))
    all <- ivw_pool(w, info)
    # Between-wave variance of state deviation from pre-COVID pool -> shrink
    # weight on latest wave: tau2 / (tau2 + var_latest)
    dev  <- w %>% filter(wave %in% info) %>% inner_join(pre, by = 'geo', suffix = c('', '_p')) %>%
      mutate(d = (rate - mean(rate)) - (rate_p - mean(rate_p)))
    tau2 <- max(var(dev$d) - mean(dev$se_design^2), 1e-6)
    d <- geo_meta %>% inner_join(tr, by = 'geo') %>%
      left_join(select(pre, geo, pre = rate), by = 'geo') %>%
      left_join(select(lat, geo, lat = rate, lat_var = var), by = 'geo') %>%
      left_join(select(l2, geo, l2 = rate), by = 'geo') %>%
      left_join(select(all, geo, all = rate), by = 'geo') %>%
      mutate(shrink = pre + (tau2 / (tau2 + lat_var)) * ((lat - mean(lat)) - (pre - mean(pre))),
             nat = 1) %>%
      group_by(region) %>% mutate(reg = weighted.mean(pre, children)) %>% ungroup()
    lvl <- weighted.mean(d$truth, d$children)
    for (m in c('pre', 'lat', 'l2', 'all', 'shrink', 'reg', 'nat')) d[[m]] <- scale_to(d[[m]], d$children, lvl)
    rows[[length(rows) + 1]] <- mutate(d, target = t, horizon = h)
  }
  r <- bind_rows(rows)
  cat('masked state x target-set rows: ', nrow(r), ' (', n_distinct(paste(r$target, r$horizon)),
      ' target sets)\n', sep = '')

  res <- compare_fills('State NSCH rate, no wave in base year', r$truth,
                       list('Pre-COVID pool 2016-19'          = r$pre,
                            'Latest wave'                     = r$lat,
                            'Latest 2 waves'                  = r$l2,
                            'All waves to date'               = r$all,
                            'Shrink latest toward 2016-19'    = r$shrink,
                            'Region mean of 2016-19 pool'     = r$reg,
                            'National (no state pattern)'     = r$nat),
                       r$children, r$geo, current = 'Pre-COVID pool 2016-19',
                       time = r$target, select_by = 'mse')   # noisy survey truth (skill step 7)
  show_df(res)
  write_csv(res, file.path(STATE_DATA_ROOT, 'out', 'fill_tests_nsch_rate.csv'))
  invisible(res)
}



if (sys.nframe() == 0) main()
