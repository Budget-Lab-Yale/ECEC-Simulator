# Rscript tests/labor_cost_multipliers.R from the project root. Synthetic data only.
suppressPackageStartupMessages({
  library(dplyr)
})

source('src/shared_functions/constants.R')
source('src/shared_functions/get_labor_cost_matrix.R')
source('src/1_processing/1a_nsece_processing.R')
source('src/misc/make_labor_cost_multipliers.R')

# 1. Side-script derivation matches hardcoded constants.R exactly
res <- compute_base_labor_cost_multipliers()
stopifnot(
  identical(names(res$multipliers), names(LABOR_COST_MULTIPLIERS)),
  all(abs(res$multipliers - LABOR_COST_MULTIPLIERS) < 1e-12),
  abs(res$earnings_discount - HB_OWNER_EARNINGS_DISCOUNT) < 1e-12,
  abs(LABOR_COST_MULTIPLIERS[['hb_owner']] - HB_OWNER_EARNINGS_DISCOUNT) < 1e-12
)

# 2. Separate earnings discount assumption scales hb_owner independently
inp_alt <- get_labor_cost_multiplier_inputs()
inp_alt$hb_owner_earnings_discount <- 0.90
res_alt <- compute_base_labor_cost_multipliers(inp_alt)
stopifnot(
  abs(res_alt$multipliers[['hb_owner']] - 0.90) < 1e-12,
  abs(res_alt$multipliers[['center_private']] - res$multipliers[['center_private']]) < 1e-12,
  abs(res_alt$multipliers[['center_public']]  - res$multipliers[['center_public']])  < 1e-12,
  abs(res_alt$multipliers[['hb_helper']]      - res$multipliers[['hb_helper']])      < 1e-12
)

# 3. Center public/private blending across 0%, 50%, 100% public-school shares
m_center <- blend_center_labor_multipliers(
  no_ba_total  = c(100, 100, 100),
  ba_total     = c(100, 100, 100),
  no_ba_pubsch = c(0,   50,  100),
  ba_pubsch    = c(25,  100, 0),
  m            = LABOR_COST_MULTIPLIERS
)
m_priv <- LABOR_COST_MULTIPLIERS[['center_private']]
m_pub  <- LABOR_COST_MULTIPLIERS[['center_public']]
stopifnot(
  abs(m_center$mult_no_ba[1] - m_priv) < 1e-12,
  abs(m_center$mult_no_ba[2] - (0.5 * m_priv + 0.5 * m_pub)) < 1e-12,
  abs(m_center$mult_no_ba[3] - m_pub) < 1e-12,
  abs(m_center$mult_ba[1]    - (0.75 * m_priv + 0.25 * m_pub)) < 1e-12,
  abs(m_center$mult_ba[2]    - m_pub) < 1e-12,
  abs(m_center$mult_ba[3]    - m_priv) < 1e-12
)

# Out-of-range public-school share errors cleanly
err_center <- tryCatch(
  {
    blend_center_labor_multipliers(100, 100, 120, 50, m = LABOR_COST_MULTIPLIERS)
    FALSE
  },
  error = function(e) TRUE
)
stopifnot(err_center)

# 4. Home-based owner/helper blending
m_hb <- blend_home_labor_multipliers(
  list(owner_no_ba = 60, helper_no_ba = 40, owner_ba = 75, helper_ba = 25),
  m = LABOR_COST_MULTIPLIERS
)
stopifnot(
  identical(names(m_hb), c('no_ba', 'ba')),
  abs(m_hb[['no_ba']] - (0.60 * LABOR_COST_MULTIPLIERS[['hb_owner']] + 0.40 * LABOR_COST_MULTIPLIERS[['hb_helper']])) < 1e-12,
  abs(m_hb[['ba']]    - (0.75 * LABOR_COST_MULTIPLIERS[['hb_owner']] + 0.25 * LABOR_COST_MULTIPLIERS[['hb_helper']])) < 1e-12
)

# 5. get_labor_cost_matrix multiplies L_req * M elementwise and falls back when M is NULL
L_req <- matrix(c(0.10, 0.05, 0.18, 0.04, 0.15, 0.08, 0.16, 0.04), nrow = 4, byrow = TRUE)
M     <- rbind(
  c(m_center$mult_no_ba[2], m_center$mult_ba[2]),
  c(m_center$mult_no_ba[1], m_center$mult_ba[1]),
  c(m_center$mult_no_ba[1], m_center$mult_ba[3]),
  c(m_hb[['no_ba']],        m_hb[['ba']])
)
stopifnot(
  all(abs(get_labor_cost_matrix(list(L_req = L_req, M = M)) - (L_req * M)) < 1e-12),
  all(abs(get_labor_cost_matrix(list(L_req = L_req, M = NULL)) - L_req) < 1e-12)
)

cat('Labor-cost multiplier checks passed.\n')
