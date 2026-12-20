# Rscript tests/two_return_box1.R from the project root. Synthetic data only.
suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
  library(data.table)
})
source('src/shared_functions/constants.R')
source('src/shared_functions/compute_box1_wages.R')
source('src/misc/make_tax_unit_crosswalk.R')
source('src/1_processing/1b_acs_processing.R')

root <- tempfile('two-return-')
year <- 2024L
year_dir <- file.path(root, year)
dir.create(file.path(year_dir, 'files'), recursive = TRUE)
dir.create(file.path(year_dir, 'contrib'), recursive = TRUE)

# Four synthetic tax units:
#   tu1 (hh 10): married joint, 1 return (part 0), premium 6000
#   tu2 (hh 20): two-return unmarried couple (parts 1, 2), primary has premium 6000, spouse has 0, plus dependent
#   tu3 (hh 30): two-return MFS couple (parts 1, 2), primary has 0, spouse has premium 6000
#   tu4 (hh 40): no return (n_returns = 0)
units <- tibble(
  hh_id       = c('2024-10', '2024-10', '2024-20', '2024-20', '2024-20', '2024-30', '2024-30', '2024-40'),
  tu_id       = c('2024-10-1', '2024-10-1', '2024-20-1', '2024-20-1', '2024-20-1', '2024-30-1', '2024-30-1', '2024-40-1'),
  PERNUM      = c(1L, 2L, 1L, 2L, 3L, 1L, 2L, 1L),
  CBSERIAL    = c(2024000000010, 2024000000010, 2024000000020, 2024000000020, 2024000000020,
                  2024000000030, 2024000000030, 2024000000040),
  person_role = c('primary', 'spouse', 'primary', 'spouse', 'dependent', 'primary', 'spouse', 'primary')
)
fed <- tibble(
  tu_id               = c('2024-10-1', '2024-20-1', '2024-20-1', '2024-30-1', '2024-30-1'),
  part                = c(0L, 1L, 2L, 1L, 2L),
  mars                = c(2L, 4L, 1L, 3L, 3L),
  is_dependent_return = c(FALSE, FALSE, FALSE, FALSE, FALSE),
  donor_id            = c(101L, 102L, 103L, 104L, 105L),
  agi                 = c(69000, 39000, 30000, 20000, 24000),
  txbl_ss             = c(0, 0, 0, 0, 0),
  y_wages             = c(75000, 45000, 30000, 20000, 30000),
  y_wages_box1        = c(69000, 39000, 30000, 20000, 24000),
  y_social_security   = c(0, 0, 0, 0, 0),
  acs_wages_box1      = c(69000, 39000, 30000, 20000, 24000),
  wage_premium_tier   = c(6000, 6000, 0, 0, 6000)
)
pool <- tibble(
  id              = 101L:105L,
  exempt_int      = 0,
  gross_pens_dist = 0,
  txbl_pens_dist  = 0
)

write_parquet(units, file.path(year_dir, 'tax_units_2024.parquet'))
write_parquet(fed, file.path(year_dir, 'files', 'B_m1_2024_federal.parquet'))
write_parquet(pool, file.path(year_dir, 'contrib', 'donor_pool_2024.parquet'))

xw <- build_tax_unit_crosswalk(year, root)
stopifnot(all(c('premium_tier', 'n_returns') %in% names(xw)))

# 1. Joint unit (hh 10): n_returns = 1, both filers see the 6000 premium
hh10 <- filter(xw, serialno == 10)
stopifnot(all(hh10$n_returns == 1L), all(hh10$mars == 2L), all(hh10$premium_tier == 6000))

# 2. Unmarried two-return couple (hh 20): n_returns = 2, primary = 6000, spouse = 0, dependent = 0
hh20 <- filter(xw, serialno == 20) %>% arrange(sporder)
stopifnot(all(hh20$n_returns == 2L), all(hh20$mars == 2L), hh20$premium_tier == c(6000, 0, 0))

# 3. MFS two-return couple (hh 30): n_returns = 2, primary = 0, spouse = 6000
hh30 <- filter(xw, serialno == 30) %>% arrange(sporder)
stopifnot(all(hh30$n_returns == 2L), all(hh30$mars == 3L), hh30$premium_tier == c(0, 6000))

# 4. Unit without return (hh 40): n_returns = 0, premium_tier = 0
hh40 <- filter(xw, serialno == 40)
stopifnot(hh40$n_returns == 0L, hh40$mars == 0L, hh40$premium_tier == 0)

# 5. Verify build_tax_states() keeps partner fixed for n_returns == 2 and co-filing for n_returns == 1
make_work_states <- function(hh_id, n_returns, wages_obs, wages_pt, wages_ft, wages_partner_raw,
                             premium_tier_pc, observed_state) {
  same_return <- n_returns == 1L
  tibble(
    hh_id                    = hh_id,
    parent_unit_id           = '1_2',
    hhm_id1                  = 1L,
    hhm_id2                  = 2L,
    hhm_id_pc                = 1L,
    primary_caregiver        = 1L,
    caregiver_unit           = 0L,
    pc_is_primary_or_spouse  = 1L,
    tax_unit_id1             = hh_id * 100 + 1,
    tax_unit_id2             = hh_id * 100 + 1,
    tax_unit_id_pc           = hh_id * 100 + 1,
    premium_tier_pc          = premium_tier_pc,
    employment_choice        = c('none', 'pt', 'ft'),
    p_employment             = as.integer(c('none', 'pt', 'ft') == observed_state),
    wages_partner            = if (same_return) wages_partner_raw else 0,
    wages_pc                 = wages_obs,
    se_pc                    = 0,
    se_partner               = 0,
    wages_choice             = c(0, wages_pt, wages_ft),
    se_choice                = 0,
    earnings_choice          = c(0, wages_pt, wages_ft)
  )
}

ws <- bind_rows(
  # Joint (hh 10): caregiver 45k -> 20k PT, partner 30k, shared 6k premium (partner takes premium in PT)
  make_work_states(10, 1L, 45000, 20000, 45000, 30000, 6000, 'ft'),
  # Two-return (hh 20): caregiver paid 6k observed (45k -> 20k PT), partner 30k held fixed
  make_work_states(20, 2L, 45000, 20000, 45000, 30000, 6000, 'ft'),
  # Two-return (hh 30): partner paid 6k observed, caregiver has 0 premium (20k -> 45k FT)
  make_work_states(30, 2L, 20000, 20000, 45000, 30000, 0, 'pt')
)

states <- build_tax_states(ws, ref_wages = 1, ref_se = 1, acs_year = year)

# Joint (hh 10): partner wages included, premium shifts within joint return (25% cap does NOT bind on 30k partner)
s10_pt <- filter(states, hh_id == 10, emp_state == 'pt')
stopifnot(
  s10_pt$wages_partner == 30000,
  abs(s10_pt$box1_obs - compute_box1_wages(45000, 30000, 6000, year)) < 1e-9,
  abs(s10_pt$box1_state - compute_box1_wages(20000, 30000, 6000, year)) < 1e-9
)

# Two-return caregiver-pays (hh 20): partner excluded; caregiver keeps own 6k premium capped at 25% of post-deferral 20k
s20_pt <- filter(states, hh_id == 20, emp_state == 'pt')
exp20_obs <- compute_box1_wages(45000, 0, 6000, year)
exp20_pt  <- compute_box1_wages(20000, 0, 6000, year)
stopifnot(
  s20_pt$wages_partner == 0,
  s20_pt$premium_tier == 6000,
  abs(s20_pt$box1_obs - exp20_obs) < 1e-9,
  abs(s20_pt$box1_state - exp20_pt) < 1e-9,
  # Crucially: 25% cap binds on caregiver's 20k wages, so Box 1 drop is strictly smaller than the old couple-level drop
  (s20_pt$box1_state - s20_pt$box1_obs) > (s10_pt$box1_state - s10_pt$box1_obs) + 1000
)

# Two-return partner-pays (hh 30): caregiver has 0 premium, so FT Box 1 has no partner premium deducted
s30_ft <- filter(states, hh_id == 30, emp_state == 'ft')
stopifnot(
  s30_ft$wages_partner == 0,
  s30_ft$premium_tier == 0,
  abs(s30_ft$box1_obs - compute_box1_wages(20000, 0, 0, year)) < 1e-9,
  abs(s30_ft$box1_state - compute_box1_wages(45000, 0, 0, year)) < 1e-9
)

cat('Two-return Box 1 checks passed.\n')
