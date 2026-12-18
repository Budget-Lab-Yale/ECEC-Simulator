#------------------------------------------------------------------------------
# make_labor_cost_multipliers.R
#
# Derives the supply-side employer labor-cost multipliers hardcoded in
# src/shared_functions/constants.R (LABOR_COST_MULTIPLIERS) from:
#   1. Statutory employer payroll taxes (FICA OASDI + HI, FUTA) + DOL ETA
#      national average SUTA rate + BLS ECEC Private Workers' Compensation;
#   2. Voluntary employer benefits (insurance + retirement) from BLS ECEC
#      (Dec 2024: Private Service occupations for private centers; State &
#      Local Government Elementary & Secondary Schools for public-school
#      centers), cross-checked against BEA NIPA Social Assistance (2024);
#   3. A separate self-employed earnings discount assumption for home-based
#      owners (HB_OWNER_EARNINGS_DISCOUNT, not a nonwage benefit parameter).
#
# Paid leave is excluded from the primary multipliers because salaried NSECE
# wages (WF9_WORK_WAGE = pay / scheduled hours) can already embed paid time
# off, matching BEA NIPA / Census payroll conventions; paid-leave and SECA
# sensitivities are printed for reference.
#
# Usage (from repo root):
#   Rscript src/misc/make_labor_cost_multipliers.R [--check]
#   Rscript src/misc/make_labor_cost_multipliers.R --nsece-year 2024
#   Rscript src/misc/make_labor_cost_multipliers.R --nsece-year all
#
# Flags:
#   --check            Verify computed multipliers match constants.R (exit 1 on mismatch)
#   --nsece-year <yr>  Also compute public-school & owner/helper blended sector
#                      multipliers from NSECE raw data (2019, 2024, or 'all')
#   --nsece-root <dir> Override NSECE root dir (default from config/default_paths.yaml)
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
})



get_labor_cost_multiplier_inputs <- function() {

  #----------------------------------------------------------------------------
  # Returns the published statutory, BLS ECEC, DOL ETA, and BEA NIPA inputs
  # used to compute the base worker-type labor-cost multipliers (2024 data).
  #
  # Params: none
  #
  # Returns: (list) Named list of raw inputs and source metadata
  #----------------------------------------------------------------------------

  list(
    year = 2024L,

    # Statutory federal payroll taxes (IRS / SSA, CY 2024)
    # OASDI cap ($168,600 in 2024) is non-binding for childcare workers.
    oasdi_rate          = 0.062,
    hi_rate             = 0.0145,
    futa_rate           = 0.006,    # IRS Form 940 net rate after 5.4% credit
    futa_wage_cap       = 7000,
    ref_annual_hours    = 2000,     # 40 hrs/wk x 50 wks/yr (FT_CARE_HOURS * WEEKS_PER_YEAR)
    seca_net_factor     = 0.9235,   # Schedule SE net-earnings factor (1 - 0.0765)

    # State unemployment insurance (DOL ETA, Estimated Employer Contribution
    # Rates, CY 2024): 0.47% of total wages (2.03% of taxable wages)
    suta_rate_total     = 0.0047,

    # BLS ECEC Dec 2024, Private industry (all workers): Workers' compensation
    # ($0.42 / hr on $31.47 / hr wages & salaries)
    bls_priv_all_wage   = 31.47,
    bls_priv_all_wc     = 0.42,

    # BLS ECEC Dec 2024, Table 4, Private industry - Service occupations ($/hr worked)
    # Avg wage ($17.21/hr) closely tracks private childcare center staff.
    bls_svc_wage        = 17.21,
    bls_svc_ins         = 1.16,
    bls_svc_ret         = 0.34,
    bls_svc_paid_leave  = 0.93,
    bls_svc_supp        = 0.56,
    bls_svc_leg_req     = 1.97,

    # BLS ECEC Dec 2024, Table 3, State & Local Gov - Elementary & Secondary
    # Schools ($/hr worked). Used for public-school center staff; lower
    # legally required % reflects FUTA exemption and non-Social-Security states.
    bls_pub_wage        = 41.78,
    bls_pub_leg_req     = 3.07,
    bls_pub_ins         = 7.33,
    bls_pub_ret         = 9.29,
    bls_pub_paid_leave  = 3.28,
    bls_pub_supp        = 0.27,

    # BEA NIPA 2024, Social Assistance (NAICS 624, $ millions) - top-down check
    # Table 6.2D Compensation of Employees; Table 6.3D Wage & Salary Accruals
    bea_soc_asst_comp   = 207009,
    bea_soc_asst_wages  = 174313,

    # Separate self-employed earnings discount assumption for home-based owners
    # (captures lower effective hourly earnings / opportunity cost vs center
    # wages, distinct from employer nonwage benefits; 0% employer tax wedge)
    hb_owner_earnings_discount = 0.80,
    hb_owner_se_tax_rate       = 0.00
  )
}



compute_base_labor_cost_multipliers <- function(inp = get_labor_cost_multiplier_inputs()) {

  #----------------------------------------------------------------------------
  # Computes the four base worker-type labor-cost multipliers and component
  # breakdowns from published statutory and BLS/DOL/BEA inputs.
  #
  # Params:
  #   - inp (list): Input parameters from get_labor_cost_multiplier_inputs()
  #
  # Returns: (list) Rounded multipliers (matching constants.R), exact values,
  #   component table, and sensitivities / cross-checks
  #----------------------------------------------------------------------------

  # Part A: Statutory payroll taxes + Workers' Compensation (private W-2)
  ref_annual_wage <- inp$bls_svc_wage * inp$ref_annual_hours
  fica_rate       <- inp$oasdi_rate + inp$hi_rate
  futa_eff_rate   <- (inp$futa_rate * inp$futa_wage_cap) / ref_annual_wage
  suta_eff_rate   <- inp$suta_rate_total
  wc_rate         <- inp$bls_priv_all_wc / inp$bls_priv_all_wage
  priv_leg_req    <- fica_rate + futa_eff_rate + suta_eff_rate + wc_rate

  # Part B: Voluntary benefits (insurance + retirement)
  priv_ins_rate <- inp$bls_svc_ins / inp$bls_svc_wage
  priv_ret_rate <- inp$bls_svc_ret / inp$bls_svc_wage
  priv_vol_rate <- priv_ins_rate + priv_ret_rate

  # Public-school centers: legally required + insurance + retirement
  pub_leg_req   <- inp$bls_pub_leg_req / inp$bls_pub_wage
  pub_ins_rate  <- inp$bls_pub_ins / inp$bls_pub_wage
  pub_ret_rate  <- inp$bls_pub_ret / inp$bls_pub_wage
  pub_vol_rate  <- pub_ins_rate + pub_ret_rate

  # Exact base multipliers
  exact <- c(
    center_private = 1 + priv_leg_req + priv_vol_rate,
    center_public  = 1 + pub_leg_req  + pub_vol_rate,
    hb_helper      = 1 + priv_leg_req,
    hb_owner       = inp$hb_owner_earnings_discount * (1 + inp$hb_owner_se_tax_rate)
  )

  # Rounded to 3 decimal places for constants.R
  multipliers <- round(exact, 3)

  components <- tibble(
    worker_type         = c('center_private', 'center_public', 'hb_helper', 'hb_owner'),
    base                = c(1, 1, 1, 1),
    payroll_tax_wc      = c(priv_leg_req, pub_leg_req, priv_leg_req, inp$hb_owner_se_tax_rate),
    health_retirement   = c(priv_vol_rate, pub_vol_rate, 0, 0),
    earnings_discount   = c(1, 1, 1, inp$hb_owner_earnings_discount),
    exact_multiplier    = unname(exact),
    rounded_multiplier  = unname(multipliers)
  )

  # Sensitivities and top-down cross-checks
  priv_paid_leave_rate <- inp$bls_svc_paid_leave / inp$bls_svc_wage
  pub_paid_leave_rate  <- inp$bls_pub_paid_leave / inp$bls_pub_wage
  seca_employer_half   <- fica_rate * inp$seca_net_factor

  checks <- list(
    payroll_tax_breakdown = c(
      oasdi = inp$oasdi_rate,
      hi    = inp$hi_rate,
      futa  = futa_eff_rate,
      suta  = suta_eff_rate,
      wc    = wc_rate,
      total = priv_leg_req
    ),
    bea_social_assistance_ratio = inp$bea_soc_asst_comp / inp$bea_soc_asst_wages,
    bls_svc_all_leg_req_ratio   = inp$bls_svc_leg_req / inp$bls_svc_wage,
    center_private_with_leave   = unname(exact['center_private']) + priv_paid_leave_rate,
    center_public_with_leave    = unname(exact['center_public'])  + pub_paid_leave_rate,
    hb_owner_with_seca_half     = inp$hb_owner_earnings_discount * (1 + seca_employer_half),
    seca_employer_half_rate     = seca_employer_half
  )

  list(
    year               = inp$year,
    earnings_discount  = inp$hb_owner_earnings_discount,
    multipliers        = multipliers,
    exact              = exact,
    components         = components,
    checks             = checks
  )
}



print_base_multiplier_report <- function(res) {

  #----------------------------------------------------------------------------
  # Prints the base multiplier derivation table and cross-checks to console.
  #
  # Params:
  #   - res (list): Output of compute_base_labor_cost_multipliers()
  #
  # Returns: nothing (prints to stdout)
  #----------------------------------------------------------------------------

  cat('========================================================================\n')
  cat('Supply-Side Employer Labor-Cost Multipliers (', res$year, ' inputs)\n', sep = '')
  cat('========================================================================\n\n')

  b <- res$checks$payroll_tax_breakdown
  cat('Part A - Private W-2 Statutory Payroll Tax + Workers\' Comp:\n')
  cat(sprintf('  OASDI (IRS/SSA)                   : %5.2f%%\n', 100 * b['oasdi']))
  cat(sprintf('  Medicare HI (IRS/SSA)             : %5.2f%%\n', 100 * b['hi']))
  cat(sprintf('  FUTA ($42 / $34,420 ref FT wage)  : %5.2f%%\n', 100 * b['futa']))
  cat(sprintf('  SUTA (DOL ETA total-wage avg)     : %5.2f%%\n', 100 * b['suta']))
  cat(sprintf('  Workers\' Comp (BLS ECEC Private)  : %5.2f%%\n', 100 * b['wc']))
  cat(sprintf('  Total Part A                      : %5.2f%%\n\n', 100 * b['total']))

  cat('Base Worker-Type Multipliers:\n')
  cat(sprintf('  %-16s %8s %10s %10s %10s %8s %8s\n',
              'Worker Type', 'Base', 'Tax+WC', 'Ins+Ret', 'Discount', 'Exact', 'Const'))
  for (i in seq_len(nrow(res$components))) {
    r <- res$components[i, ]
    cat(sprintf('  %-16s %8.3f %+10.3f %+10.3f %10.2f %8.4f %8.3f\n',
                r$worker_type, r$base, r$payroll_tax_wc, r$health_retirement,
                r$earnings_discount, r$exact_multiplier, r$rounded_multiplier))
  }

  cat('\nCross-Checks & Sensitivities:\n')
  cat(sprintf('  BEA NIPA Social Assistance (6.2D / 6.3D)     : %.3f (vs center_private %.3f)\n',
              res$checks$bea_social_assistance_ratio, res$multipliers['center_private']))
  cat(sprintf('  center_private + BLS ECEC paid leave         : %.3f\n', res$checks$center_private_with_leave))
  cat(sprintf('  center_public  + BLS ECEC paid leave         : %.3f\n', res$checks$center_public_with_leave))
  cat(sprintf('  hb_owner x (1 + SECA half %.2f%%)            : %.3f (discount %.2f)\n',
              100 * res$checks$seca_employer_half_rate, res$checks$hb_owner_with_seca_half,
              res$earnings_discount))
  cat('\nSuggested constants.R snippet:\n')
  cat(sprintf('  HB_OWNER_EARNINGS_DISCOUNT <- %.2f\n', res$earnings_discount))
  cat(sprintf('  LABOR_COST_MULTIPLIERS <- c(center_private = %.3f, center_public = %.3f, hb_helper = %.3f, hb_owner = HB_OWNER_EARNINGS_DISCOUNT)\n',
              res$multipliers['center_private'], res$multipliers['center_public'],
              res$multipliers['hb_helper']))
}



compute_nsece_sector_multipliers <- function(nsece_year, nsece_root, m = LABOR_COST_MULTIPLIERS) {

  #----------------------------------------------------------------------------
  # Computes NSECE public-school staff shares (centers) and owner/helper hours
  # shares (home-based) for a survey year using the exact same rules as
  # 1a_nsece_processing.R, and returns the resulting 4 x 2 sector multipliers
  # alongside the old Stanford multipliers (1.25 / 1.10 / 0.80) for comparison.
  #
  # Params:
  #   - nsece_year (int): 2019 or 2024
  #   - nsece_root (chr): Path to NSECE raw data root (contains 2019/, 2024/)
  #   - m (num): Named vector with center_private, center_public, hb_helper, hb_owner
  #
  # Returns: (tibble) Sector x education breakdown of shares and multipliers
  #----------------------------------------------------------------------------

  suppressPackageStartupMessages({
    library(tidyverse)
    library(Hmisc)
    library(ranger)
    library(data.table)
  })
  source('src/shared_functions/constants.R')
  source('src/1_processing/1a_nsece_processing.R')

  nsece_settings <- get_nsece_year_settings(nsece_year)
  nsece_cb <- read_nsece_file(nsece_root, nsece_settings, 'center')
  nsece_wf <- read_nsece_file(nsece_root, nsece_settings, 'workforce')
  nsece_hb <- read_nsece_file(nsece_root, nsece_settings, 'home')

  # Match 1a's center preprocessing exactly
  if (nsece_year == 2019) {
    for (rate_age in c('INF', '2YR', '3YR', '4YR')) {
      flag_col <- paste0('CB9_B1_3A_AGERATE_', rate_age, '_R')
      dk_free  <- nsece_cb$CB9_B1_3_FAMPAY %in% 3 & nsece_cb[[flag_col]] %in% -8
      nsece_cb[[flag_col]] <- if_else(dk_free, 3, nsece_cb[[flag_col]])
    }
  }
  nsece_cb_admin <- nsece_cb %>% filter(CB9_METH_DATA_SOURCE %in% 2)
  nsece_cb       <- nsece_cb %>% filter(!(CB9_METH_DATA_SOURCE %in% 2))
  for (rate_age in c('INF', '2YR', '3YR', '4YR')) {
    rate_col <- paste0('CB9_STDRATE_WKLY_', rate_age)
    too_high <- !is.na(nsece_cb[[rate_col]]) & nsece_cb[[rate_col]] > 2000
    nsece_cb[[rate_col]] <- if_else(too_high, -20, nsece_cb[[rate_col]])
  }
  nsece_cb <- fill_censored_rates(nsece_cb, nsece_year, nsece_root)

  random_seed_base <- 76
  set.seed(random_seed_base)
  enroll_cols   <- grep('^CB9_ENRL_(INF|1YR|2YR|3YR|4YR|5YR)$',    names(nsece_cb), value = TRUE)
  ft_share_cols <- grep('^CB9_ENRL_FT_(INF|1YR|2YR|3YR|4YR|5YR)$', names(nsece_cb), value = TRUE)
  price_cols    <- grep('^CB9_STDRATE_WKLY_(INF|2YR|3YR|4YR)$',    names(nsece_cb), value = TRUE)
  flag_cols     <- grep('^CB9_B1_3A_AGERATE_(INF|2YR|3YR|4YR)_R$', names(nsece_cb), value = TRUE)

  processed_nsece_cb <- nsece_cb %>%
    select(id = CB9_METH_CASEID, center_weight = CB9_METH_WEIGHT,
           all_of(enroll_cols), all_of(ft_share_cols), all_of(price_cols), all_of(flag_cols)) %>%
    pivot_longer(
      cols          = all_of(c(enroll_cols, ft_share_cols, price_cols, flag_cols)),
      names_to      = c('.value', 'age_bin'),
      names_pattern = '^CB9_(.+?)_(INF|1YR|2YR|3YR|4YR|5YR)(?:_R)?$'
    ) %>%
    mutate(
      price_status = case_when(
        is.na(STDRATE_WKLY) ~ 'NIU',
        ENRL ==  0          ~ 'NIU',
        B1_3A_AGERATE == -8 ~ 'FREE',
        B1_3A_AGERATE ==  2 ~ 'NORATE',
        STDRATE_WKLY  <   0 ~ 'MISS',
        TRUE                ~ 'OK'
      ),
      price = case_when(
        price_status == 'OK'   ~ STDRATE_WKLY / 40,
        price_status == 'FREE' ~ 0,
        TRUE                   ~ NA_real_
      )
    ) %>%
    group_by(
      id,
      age_bin = case_when(
        age_bin %in% c('INF', '1YR') ~ '0-1',
        age_bin %in% c('2YR', '3YR') ~ '2-3',
        age_bin %in% c('4YR', '5YR') ~ '4-5'
      )
    ) %>%
    summarise(
      center_weight = mean(center_weight),
      enrollment    = sum(ENRL),
      share_ft      = case_when(
        all(ENRL_FT < 0) ~ 0,
        any(ENRL_FT < 0) ~ mean(ENRL_FT[ENRL_FT >= 0]) / 100,
        TRUE             ~ mean(ENRL_FT) / 100
      ),
      price         = if_else(all(is.na(price)), NA_real_, mean(price, na.rm = TRUE)),
      .groups       = 'drop'
    ) %>%
    mutate(enrollment_fte = enrollment * (share_ft + 0.5 * (1 - share_ft))) %>%
    select(id, center_weight, age_bin, enrollment, enrollment_fte, price)

  medians <- processed_nsece_cb %>%
    filter(!is.na(price), price > 0) %>%
    group_by(age_bin) %>%
    summarise(median = wtd.quantile(x = price, weight = center_weight * enrollment_fte, probs = 0.5))

  classified <- processed_nsece_cb %>%
    left_join(medians, by = 'age_bin') %>%
    mutate(
      ecec_choice = case_when(
        is.na(price)    ~ NA_character_,
        price == 0      ~ 'Unpaid Center-Based',
        price < median  ~ 'Low-Priced Center-Based',
        price >= median ~ 'High-Priced Center-Based'
      )
    )
  processed_centers <- fill_unpriced_center_cells(classified, nsece_cb, seed = random_seed_base + 1211)

  processed_classrooms <- nsece_cb %>%
    select(id = CB9_METH_CASEID, age_youngest = CB9_F3_YOUNGMONTHS_R) %>%
    mutate(
      age_youngest = if_else(age_youngest %in% c(-1, -8) | age_youngest < 0, NA_real_, as.numeric(age_youngest)),
      age_bin = case_when(
        floor(age_youngest / 12) %in% 0:1 ~ '0-1',
        floor(age_youngest / 12) %in% 2:3 ~ '2-3',
        floor(age_youngest / 12) %in% 4:5 ~ '4-5',
        TRUE                              ~ NA_character_
      )
    )

  processed_wf <- nsece_wf %>%
    mutate(
      role    = if_else(WF9_WORK_ROLE %in% c(1, 2, 3), as.numeric(WF9_WORK_ROLE), NA_real_),
      college = case_when(
        WF9_CHAR_EDUC %in% c(7, 8)          ~ 1,
        WF9_CHAR_EDUC %in% c(1, 3, 4, 5, 6) ~ 0,
        TRUE                                ~ NA_real_
      ),
      ft      = case_when(WF9_WORK_FT == 1 ~ 1, WF9_WORK_FT == 2 ~ 0.5, TRUE ~ NA_real_)
    ) %>%
    select(id = CB9_METH_CASEID, worker_weight = WF9_METH_WEIGHT, role, college, ft)

  # Interviewed center staff split by public-school flag
  center_staff <- processed_wf %>%
    left_join(processed_classrooms %>% select(id, age_bin), by = 'id') %>%
    left_join(processed_centers %>% select(id, age_bin, ecec_choice, cell_share),
              by = c('id', 'age_bin'), relationship = 'many-to-many') %>%
    left_join(nsece_cb %>% select(id = CB9_METH_CASEID, pubsch = CB9_METH_PUBSCHFLAG), by = 'id') %>%
    filter(role %in% 1:2, !is.na(age_bin), !is.na(ecec_choice), !is.na(college), !is.na(ft)) %>%
    mutate(is_pubsch = as.numeric(pubsch %in% 1)) %>%
    group_by(ecec_choice) %>%
    summarise(
      no_ba        = sum((college == 0) * ft * worker_weight * cell_share),
      ba           = sum(college        * ft * worker_weight * cell_share),
      no_ba_pubsch = sum(is_pubsch * (college == 0) * ft * worker_weight * cell_share),
      ba_pubsch    = sum(is_pubsch * college        * ft * worker_weight * cell_share),
      .groups      = 'drop'
    )

  # Admin-data centers (matching 1a's admin_supply block)
  ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
  n_adm <- nrow(nsece_cb_admin)
  col_adm <- function(x) if (x %in% names(nsece_cb_admin)) as.numeric(nsece_cb_admin[[x]]) else rep(NA_real_, n_adm)
  adm_flags <- as.matrix(nsece_cb_admin[grep('^CB9_B1_3A_AGERATE_(INF|2YR|3YR|4YR)_R$', names(nsece_cb_admin), value = TRUE)])
  adm_free   <- rowSums(adm_flags == -8, na.rm = TRUE) > 0
  adm_paying <- !adm_free & (rowSums(adm_flags == 1 | adm_flags == 2, na.rm = TRUE) > 0 | col_adm('CB9_B1_3_FAMPAY') %in% 1)

  fte_by_age <- rep(0, n_adm)
  head_by_age <- rep(0, n_adm)
  for (age in ages) {
    enrl <- col_adm(paste0('CB9_ENRL_', age))
    ft_a <- col_adm(paste0('CB9_ENRL_FT_', age))
    enrl <- if_else(!is.na(enrl) & enrl > 0, enrl, 0)
    s_a  <- if_else(!is.na(ft_a) & ft_a >= 0, ft_a / 100, 0)
    fte_by_age  <- fte_by_age + enrl * (s_a + 0.5 * (1 - s_a))
    head_by_age <- head_by_age + enrl
  }
  full_a <- col_adm('CB9_ADMIN_FULLTIME_CARE')
  part_a <- col_adm('CB9_ADMIN_PARTTIME_CARE')
  s_adm  <- if (nsece_year == 2024) {
    predict_admin_ft_share(nsece_cb, nsece_cb_admin, seed = random_seed_base + 1212)
  } else {
    case_when(full_a %in% 1 & part_a %in% 2 ~ 1, full_a %in% 2 & part_a %in% 1 ~ 0, TRUE ~ 0.5)
  }
  tot_a <- col_adm('CB9_ENRL_0TO5')
  fte_a <- case_when(fte_by_age > 0 ~ fte_by_age, !is.na(tot_a) & tot_a > 0 ~ tot_a * (s_adm + 0.5 * (1 - s_adm)), TRUE ~ 0)
  staff_a <- col_adm('CB9_STAFF_TYPE_TOTAL_NUM')
  w_a     <- nsece_cb_admin$CB9_METH_WEIGHT
  imp_a   <- col_adm('CB9_ADMIN_STAFF_IMP')
  if (any(imp_a %in% 1)) {
    kids  <- if_else(!is.na(tot_a) & tot_a >= 0, tot_a, head_by_age)
    lvl   <- function(x, levels) factor(if_else(x %in% levels, x, levels[1]), levels = levels)
    cat_f <- function(x) factor(if_else(is.na(x), -99, x))
    fit_df <- tibble(
      lk      = log(pmax(kids, 1)),
      fed     = lvl(col_adm('CB9_RVNU_GOVT_FEDERAL'), c(2, 1)),
      state   = lvl(col_adm('CB9_RVNU_GOVT_STATE'), c(2, 1)),
      mix     = lvl(col_adm('CB9_RVNU_CENTER_FUND_COMBO'), c(2, 4, 6, 8, 7)),
      pk      = lvl(col_adm('CB9_RVNU_PK_STATE_LOC'), c(3, 1, 2, -1)),
      poverty = cat_f(col_adm('CB9_COMM_POVERTY_DENSITY')),
      urban   = cat_f(col_adm('CB9_COMM_URBAN_DENSITY'))
    )
    fit_rows <- imp_a %in% 0 & !is.na(staff_a) & staff_a > 0 & !is.na(kids) & kids > 0 & !is.na(w_a) & w_a > 0
    y_adm    <- log(staff_a[fit_rows] / kids[fit_rows])
    fit_adm  <- ranger(y = y_adm, x = as.data.frame(fit_df[fit_rows, ]), case.weights = w_a[fit_rows],
                       num.trees = ADMIN_STAFF_RF_NUM_TREES, min.node.size = ADMIN_STAFF_RF_MIN_NODE_SIZE,
                       mtry = ceiling(ncol(fit_df) / 2), seed = 1117, num.threads = 1)
    oob      <- !is.na(fit_adm$predictions)
    smear    <- weighted.mean(exp(y_adm[oob] - fit_adm$predictions[oob]), w_a[fit_rows][oob])
    refit    <- imp_a %in% 1 & !is.na(kids) & kids > 0
    staff_a[refit] <- kids[refit] * exp(predict(fit_adm, data = as.data.frame(fit_df[refit, ]), num.threads = 1)$predictions) * smear
  }
  pubsch_adm <- col_adm('CB9_METH_PUBSCHFLAG') %in% 1
  adm_group <- function(in_group, fampay) {
    keep  <- in_group & fte_a > 0
    valid <- keep & !is.na(staff_a) & staff_a >= 0
    if (!any(keep)) return(c(no_ba = 0, ba = 0, no_ba_pubsch = 0, ba_pubsch = 0))
    staff_per_fte <- sum((staff_a * w_a)[valid]) / sum((fte_a * w_a)[valid])
    fte_total     <- sum((fte_a * w_a)[keep])
    pub_share_adm <- sum((fte_a * w_a)[keep & pubsch_adm]) / fte_total
    pub_workers   <- processed_wf %>%
      filter(id %in% nsece_cb$CB9_METH_CASEID[nsece_cb$CB9_METH_PUBSCHFLAG %in% 1 & nsece_cb$CB9_B1_3_FAMPAY %in% fampay],
             role %in% 1:2, !is.na(college), !is.na(ft))
    ft_factor <- weighted.mean(pub_workers$ft, pub_workers$worker_weight)
    ba_share  <- weighted.mean(pub_workers$college, pub_workers$ft * pub_workers$worker_weight)
    staff_fte <- staff_per_fte * ft_factor * fte_total
    c(no_ba        = staff_fte * (1 - ba_share),
      ba           = staff_fte * ba_share,
      no_ba_pubsch = staff_fte * (1 - ba_share) * pub_share_adm,
      ba_pubsch    = staff_fte * ba_share * pub_share_adm)
  }
  pay_pub <- processed_centers %>%
    filter(id %in% nsece_cb$CB9_METH_CASEID[nsece_cb$CB9_METH_PUBSCHFLAG %in% 1 & nsece_cb$CB9_B1_3_FAMPAY %in% 1],
           ecec_choice %in% c('Low-Priced Center-Based', 'High-Priced Center-Based'))
  low_share <- with(pay_pub, sum((enrollment_fte * center_weight)[ecec_choice == 'Low-Priced Center-Based']) /
                               sum(enrollment_fte * center_weight))
  free_adm <- adm_group(adm_free, 2)
  pay_adm  <- adm_group(adm_paying, 1)
  adm_by_sec <- list(
    'Unpaid Center-Based'      = free_adm,
    'Low-Priced Center-Based'  = pay_adm * low_share,
    'High-Priced Center-Based' = pay_adm * (1 - low_share)
  )
  add_adm <- function(sector, item) sapply(sector, function(s) adm_by_sec[[s]][[item]])

  center_blended <- center_staff %>%
    mutate(
      no_ba        = no_ba + add_adm(ecec_choice, 'no_ba'),
      ba           = ba + add_adm(ecec_choice, 'ba'),
      no_ba_pubsch = no_ba_pubsch + add_adm(ecec_choice, 'no_ba_pubsch'),
      ba_pubsch    = ba_pubsch + add_adm(ecec_choice, 'ba_pubsch'),
      pub_share_no_ba = no_ba_pubsch / no_ba,
      pub_share_ba    = ba_pubsch / ba
    ) %>%
    bind_cols(
      blend_center_labor_multipliers(
        no_ba_total  = .$no_ba,
        ba_total     = .$ba,
        no_ba_pubsch = .$no_ba_pubsch,
        ba_pubsch    = .$ba_pubsch,
        m            = m
      )
    )

  # Home-based owner/helper mix (matching 1a's hb_hours + hb_mix block)
  hb_hours_raw <- {
    open_cols <- grep('^HB9_HRSOPEN_R_(MON|TUE|TUES|WED|THU|THURS|FRI)$', names(nsece_hb), value = TRUE)
    oh <- as.matrix(as.data.frame(lapply(nsece_hb[open_cols], as.numeric)))
    oh[!is.finite(oh) | oh < 0] <- NA
    u10 <- as.numeric(nsece_hb$HB9_STAFF_PRCNT_UNDER10HRS)
    o30 <- as.numeric(nsece_hb$HB9_STAFF_PRCNT_OVER30HRS)
    tibble(
      hb_id      = nsece_hb$HB9_METH_CASEID,
      own_hrs    = if_else(rowSums(!is.na(oh)) > 0, pmin(60, rowSums(oh, na.rm = TRUE)), NA_real_),
      helper_hrs = if_else(u10 >= 0 & o30 >= 0 & u10 + o30 <= 100,
                           (u10 * 5 + (100 - u10 - o30) * 20 + o30 * 40) / 100, NA_real_)
    )
  }
  hb_hours <- fill_hb_hours(nsece_hb, hb_hours_raw)
  hb_mix <- nsece_hb %>%
    filter(HB9_METH_SAMPLE_SOURCE == 2, HB9_ENRL_TOTAL >= 0, HB9_CAREER_EDUC > 0, HB9_H2_NUMHELP > -4,
           HB9_STAFF_EDUC_PRCNT_4YR != -1, HB9_STAFF_EDUC_PRCNT_4YR != -3) %>%
    mutate(n_helpers = if_else(HB9_H2_NUMHELP == -2, 0, HB9_H2_NUMHELP),
           pct_ba    = pmax(HB9_STAFF_EDUC_PRCNT_4YR, 0) / 100,
           own_ba    = as.numeric(HB9_CAREER_EDUC >= 6),
           w         = HB9_METH_WEIGHT,
           hb_id     = HB9_METH_CASEID) %>%
    left_join(hb_hours, by = 'hb_id') %>%
    mutate(helper_hrs = if_else(n_helpers > 0, helper_hrs, 0)) %>%
    summarise(owner_no_ba  = sum(w * (1 - own_ba) * own_hrs),
              owner_ba     = sum(w * own_ba * own_hrs),
              helper_no_ba = sum(w * n_helpers * (1 - pct_ba) * helper_hrs),
              helper_ba    = sum(w * n_helpers * pct_ba * helper_hrs))

  m_hb_new <- blend_home_labor_multipliers(hb_mix, m)
  m_hb_old <- blend_home_labor_multipliers(hb_mix, c(hb_owner = 0.8, hb_helper = 1.1))

  sector_order <- c('Unpaid Center-Based', 'Low-Priced Center-Based', 'High-Priced Center-Based', 'Home-Based')
  bind_rows(
    center_blended %>%
      transmute(
        year        = nsece_year,
        sector      = ecec_choice,
        mix_label   = 'public-school share',
        share_no_ba = pub_share_no_ba,
        share_ba    = pub_share_ba,
        new_no_ba   = mult_no_ba,
        new_ba      = mult_ba,
        old_no_ba   = 1.25,
        old_ba      = 1.25
      ),
    tibble(
      year        = nsece_year,
      sector      = 'Home-Based',
      mix_label   = 'helper hours share',
      share_no_ba = hb_mix$helper_no_ba / (hb_mix$owner_no_ba + hb_mix$helper_no_ba),
      share_ba    = hb_mix$helper_ba    / (hb_mix$owner_ba    + hb_mix$helper_ba),
      new_no_ba   = unname(m_hb_new['no_ba']),
      new_ba      = unname(m_hb_new['ba']),
      old_no_ba   = unname(m_hb_old['no_ba']),
      old_ba      = unname(m_hb_old['ba'])
    )
  ) %>%
    arrange(match(sector, sector_order))
}



if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  check_only <- '--check' %in% args

  get_flag <- function(name, default = NULL) {
    i <- which(args == name)
    if (length(i) == 0) return(default)
    if (i == length(args)) stop('Flag ', name, ' requires a value.')
    args[i + 1]
  }

  nsece_year_arg <- get_flag('--nsece-year', NULL)
  nsece_root_arg <- get_flag('--nsece-root', NULL)

  res <- compute_base_labor_cost_multipliers()
  print_base_multiplier_report(res)

  if (check_only) {
    source('src/shared_functions/constants.R')
    if (!identical(names(res$multipliers), names(LABOR_COST_MULTIPLIERS)) ||
        any(abs(res$multipliers - LABOR_COST_MULTIPLIERS) > 1e-12) ||
        abs(res$earnings_discount - HB_OWNER_EARNINGS_DISCOUNT) > 1e-12) {
      stop('LABOR_COST_MULTIPLIERS in constants.R does not match make_labor_cost_multipliers.R!')
    }
    cat('\nCHECK PASSED: constants.R matches make_labor_cost_multipliers.R exactly.\n')
  }

  if (!is.null(nsece_year_arg)) {
    suppressPackageStartupMessages(library(yaml))
    if (is.null(nsece_root_arg)) {
      paths <- read_yaml('config/default_paths.yaml')
      nsece_root_arg <- paste0(paths$roots$input, paths$dependencies$NSECE)
    }
    years <- if (tolower(nsece_year_arg) == 'all') c(2019L, 2024L) else as.integer(nsece_year_arg)
    for (yr in years) {
      cat('\n------------------------------------------------------------------------\n')
      cat('Implied Sector Multipliers — NSECE', yr, '\n')
      cat('------------------------------------------------------------------------\n')
      tbl <- compute_nsece_sector_multipliers(yr, nsece_root_arg, m = res$multipliers)
      cat(sprintf('  %-26s %-19s %8s %8s | %7s %7s | %7s %7s\n',
                  'Sector', 'Mix Share', 'no_ba', 'ba', 'New_nBA', 'New_BA', 'Old_nBA', 'Old_BA'))
      for (i in seq_len(nrow(tbl))) {
        r <- tbl[i, ]
        cat(sprintf('  %-26s %-19s %7.1f%% %7.1f%% | %7.3f %7.3f | %7.3f %7.3f\n',
                    r$sector, r$mix_label, 100 * r$share_no_ba, 100 * r$share_ba,
                    r$new_no_ba, r$new_ba, r$old_no_ba, r$old_ba))
      }
    }
  }
}
