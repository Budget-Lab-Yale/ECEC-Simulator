#------------------------------------------------------------------------------
# 18f_fill_tests_ndcp_projection.R -- fill test: NDCP local price ratio for a
# base year after NDCP's last year (docs/state_level_analysis.md sec. 14).
#
# NDCP county file ends 2022; 2024 base year needs ndcp_ratio (state price /
# US price, national model age weights, ndcp_local_prices_2019.R) for 2024.
# Level comes from NSECE 2024 national price -- only ratio projected.
#
# Back-test: anchor t = 2010-2020, predict ratio at t + 2 from years <= t
# (2022 -> 2024 gap). Truth = observed state ratio at t + 2. Both settings
# pooled, unit = state, weight = children 0-4 (PEP 2019), error in percent
# (truth 0, pred = 100 * (pred / truth - 1)). US price per year from all
# states' counties. NDCP-imputed county values kept as observed (as build).
#
# Rules (state needs ratio at t; trend rules need >= 3 years in window, else
# carry forward):
#   Carry forward (current proposal)
#   Mean of t-2..t
#   Partial reversion toward 1: 1 + phi (r_t - 1), phi = 0.9, 0.75
#   Log-linear trend over t-4..t, extrapolated; same, slope halved (damped)
#   Region mean change: r_t x region's child-weighted mean ratio change over
#     t-2..t carried 2 more years
#
# Writes state_data/out/fill_tests_ndcp_projection.csv. Run from repo root.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({ library(dplyr); library(readr) })
source('state_data/code/18d_fill_tests_ndcp.R')   # load_ndcp(), state_year_arrays(), geo_ratio(), ...

H       <- 2L
ANCHORS <- 2010:(max(ALL_YRS) - H)
OUT_PROJ <- file.path('state_data', 'out', 'fill_tests_ndcp_projection.csv')



ratio_matrix <- function(A, w) {

  #----------------------------------------------------------------------------
  # State ratio by year, US price = all states' counties that year.
  #   - A (list): state_year_arrays(); w (num vec): age weights
  # Returns: (matrix) STATES x ALL_YRS
  #----------------------------------------------------------------------------

  us <- apply(A$num, c(2, 3), sum, na.rm = TRUE) / apply(A$den, c(2, 3), sum, na.rm = TRUE)
  R <- matrix(NA_real_, length(STATES), length(ALL_YRS), dimnames = list(STATES, ALL_YRS))
  for (s in STATES) for (y in as.character(ALL_YRS)) R[s, y] <- geo_ratio(A$p[s, y, ], us[y, ], w)
  R
}



predict_ratio <- function(r, yrs, t, reg_change) {

  #----------------------------------------------------------------------------
  # Params: r (num vec): one state's ratio by year (names = years); yrs (int):
  #   years; t (int): anchor; reg_change (dbl): region 2-year log change
  # Returns: (named num) prediction per rule
  #----------------------------------------------------------------------------

  rt <- r[as.character(t)]
  win3 <- r[as.character((t - 2):t)]
  win5 <- (t - 4):t
  ok5 <- win5[is.finite(r[as.character(win5)])]
  slope <- if (length(ok5) >= 3) unname(coef(lm(log(r[as.character(ok5)]) ~ ok5))[2]) else 0
  c(carry      = unname(rt),
    mean3      = mean(win3, na.rm = TRUE),
    revert90   = unname(1 + 0.90 * (rt - 1)),
    revert75   = unname(1 + 0.75 * (rt - 1)),
    trend5     = unname(rt * exp(slope * H)),
    trend5_damp = unname(rt * exp(0.5 * slope * H)),
    region_chg = unname(rt * exp(reg_change)))
}



main <- function() {

  cw <- child_weights_by_state()
  kids <- setNames(cw$children[match(STATE_POSTAL_TO_FIPS[STATES], cw$statefip)], STATES)
  nat_w <- national_age_weights()
  nds <- load_ndcp()
  arrs <- lapply(nds, state_year_arrays)
  region <- setNames(as.character(state.region[match(STATES, state.abb)]), STATES)
  region['DC'] <- 'South'

  rows <- list()
  for (setting in names(arrs)) {
    R <- ratio_matrix(arrs[[setting]], nat_w[[setting]])
    for (t in ANCHORS) {
      tc <- as.character(t); tt <- as.character(t + H); t2 <- as.character(t - 2)
      # Region child-weighted log ratio change t-2 -> t, states w/ both years
      both <- is.finite(R[, tc]) & is.finite(R[, t2])
      lc <- log(R[both, tc] / R[both, t2])
      reg <- tapply(lc * kids[both], region[both], sum) / tapply(kids[both], region[both], sum)
      for (s in STATES) {
        if (!is.finite(R[s, tc]) || !is.finite(R[s, tt])) next
        rc <- if (is.na(reg[region[s]])) 0 else unname(reg[region[s]])
        p <- predict_ratio(R[s, ], ALL_YRS, t, rc)
        rows[[length(rows) + 1]] <- data.frame(st = s, setting = setting, anchor = t, w = kids[[s]],
                                               t(100 * (p / R[s, tt] - 1)))
      }
    }
  }
  r <- bind_rows(rows)
  cat(sprintf('state x setting x anchor rows: %d (%d states, anchors %d-%d, horizon %d)\n',
              nrow(r), n_distinct(r$st), min(ANCHORS), max(ANCHORS), H))
  rules <- c('carry', 'mean3', 'revert90', 'revert75', 'trend5', 'trend5_damp', 'region_chg')
  res <- compare_fills('ndcp_projection_2yr', truth = rep(0, nrow(r)), preds = as.list(r[, rules]),
                       weight = r$w, unit = r$st, current = 'carry', time = r$anchor)
  print(as.data.frame(res %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
  write_csv(res, OUT_PROJ)
  cat('wrote', OUT_PROJ, '\n')
  invisible(res)
}



if (sys.nframe() == 0) main()
