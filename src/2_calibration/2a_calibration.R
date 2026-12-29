#------------------------------------------------------------------------------
# 2a_calibration.R
#
# Demand calibration: loads the processed ACS data, the tax shells, the base
# prices and the price wedges, and runs the inversion calibration
# (run_calibration_inversion(); docs/calibration_memo.md).
# Primary function: run_calibration()
#
# Called from: main.R (Phase 2)
#------------------------------------------------------------------------------



run_calibration <- function(nsece_year = DEFAULT_NSECE_YEAR) {

  #----------------------------------------------------------------------------
  # Runs the demand calibration (per-family inversion of preferences) and
  # writes the demand parameters (beta, rho, lambda) and the per-family
  # preference files to the estimation folder.
  # The calibration year is the ACS year paired with the NSECE survey year
  # (NSECE_ACS_YEAR_PAIRS): it selects the processed ACS and supply files,
  # the tax shells, and the suffix of the files written here. Variable names below still say 2019; they hold
  # whichever year is calibrated.
  #
  # Params:
  #   - nsece_year (int): NSECE survey year (default: DEFAULT_NSECE_YEAR)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  # Calibration year: the ACS year paired with the NSECE survey year
  calib_year <- unname(NSECE_ACS_YEAR_PAIRS[as.character(nsece_year)])

  # Get estimation data info
  estimation_info <- get_estimation_info()


  #-------------------------------------------
  # Load processed ACS data (required for calibration)
  #-------------------------------------------

  # Check that ACS data exists
  acs_parent_units_path <- file.path(estimation_info$paths$data, paste0('acs_parent_units_', calib_year, '.csv'))
  if (!file.exists(acs_parent_units_path)) {
    stop('ACS data not found. Run run_acs_processing() first or specify --acs-interface.')
  }

  cat('Loading processed ACS data for calibration...\n')

  # Load core ACS tables needed for calibration
  processed_acs_2019 <- list()
  acs_tables <- c('households', 'household_members', 'parent_units', 'children', 'tax_units',
                  'enrollment', 'enrollment_joint')
  for (table_name in acs_tables) {
    # The joint enrollment table is written gzipped (it is large); read either form
    table_path <- file.path(estimation_info$paths$data, paste0('acs_', table_name, '_', calib_year, '.csv'))
    if (!file.exists(table_path) && file.exists(paste0(table_path, '.gz'))) {
      table_path <- paste0(table_path, '.gz')
    }
    if (file.exists(table_path)) {
      processed_acs_2019[[table_name]] <- fread(table_path)
    }
  }



  #-------------------------------------------
  # Prepare calibration data
  # Wide-format data with net_income and choice probabilities for demand estimation
  #-------------------------------------------

  cat('Preparing calibration data for demand estimation...\n')

  # Precalculated taxes for the calibration year
  tax_shell_id <- validate_tax_shells(estimation_info$paths$data, calib_year, sample_pct = calib_sample)
  write_shell_record(tax_shell_id)  # run metadata: shells checked against this run's ACS data
  tax_shells   <- load_tax_shells(get_tax_shell_dir(calib_year), calib_year)
  policies     <- load_scenario_policies(list(), c(tax_shells$credit_params, inflation_2026 = 1))


  # Load supply prices and compute price_wedge cache
  # This ensures calibration costs = simulation costs via identity:
  #   cost = price_wedge x supply_price x hours
  #-------------------------------------------

  cat('  Loading supply prices and computing price_wedge cache...\n')

  # Load supply params to get baseline prices
  supply_params_path <- file.path(output_root, 'estimation', 'supply', paste0('supply_', calib_year, '.yaml'))
  if (!file.exists(supply_params_path)) {
    stop('Supply params not found. Run run_nsece_processing() first, or use -C to specify a calibration interface.')
  }
  supply_params_yaml <- yaml::read_yaml(supply_params_path)

  # Compute baseline supply prices: P = unit_cost + delta_0
  L_req <- matrix(c(
    supply_params_yaml$labor_requirements$unpaid_center_based$no_ba,
    supply_params_yaml$labor_requirements$unpaid_center_based$ba,
    supply_params_yaml$labor_requirements$low_price_center_based$no_ba,
    supply_params_yaml$labor_requirements$low_price_center_based$ba,
    supply_params_yaml$labor_requirements$high_price_center_based$no_ba,
    supply_params_yaml$labor_requirements$high_price_center_based$ba,
    supply_params_yaml$labor_requirements$home_based$no_ba,
    supply_params_yaml$labor_requirements$home_based$ba
  ), nrow = 4, byrow = TRUE)

  # Labor cost multipliers (absent in supply files before 2026-11-23 -> 1)
  sector_keys <- c('unpaid_center_based', 'low_price_center_based', 'high_price_center_based', 'home_based')
  M <- NULL
  if (!is.null(supply_params_yaml$labor_cost_multipliers)) {
    M <- do.call(rbind, lapply(sector_keys, function(s) {
      c(supply_params_yaml$labor_cost_multipliers[[s]]$no_ba, supply_params_yaml$labor_cost_multipliers[[s]]$ba)
    }))
  }

  wages <- c(supply_params_yaml$wages$no_ba, supply_params_yaml$wages$ba)
  unit_costs <- as.vector(get_labor_cost_matrix(list(L_req = L_req, M = M)) %*% wages)

  delta_0 <- c(
    0,  # Unpaid center (free)
    supply_params_yaml$per_unit_residual$low_price_center_based,
    supply_params_yaml$per_unit_residual$high_price_center_based,
    supply_params_yaml$per_unit_residual$home_based
  )

  supply_prices <- unit_costs + delta_0
  supply_prices[1] <- 0  # Unpaid center is free

  cat('  Baseline supply prices: Low=$', round(supply_prices[2], 2),
      ', High=$', round(supply_prices[3], 2),
      ', Home=$', round(supply_prices[4], 2), '\n', sep = '')

  # Load price models and compute price_wedge cache for ACS parent units
  price_models <- {
    price_qrf_models <- load_price_models(nsece_year, estimation_info$paths$output)
    list(
      price_qrf_models = price_qrf_models
    )
  }

  if (is.null(price_models)) {
    stop('Price models not found. Run run_nsece_processing() first.')
  }

  # Extract Other Paid base price for calibration cost consistency
  other_paid_base_price <- price_models$price_qrf_models$summary_stats$other_paid_base_price
  cat('  Other Paid base price: $', round(other_paid_base_price, 2), '/hr\n', sep = '')

  price_wedge_cache <- compute_price_wedge_cache(
    parent_units   = processed_acs_2019$parent_units,
    children       = processed_acs_2019$children,
    households     = processed_acs_2019$households,
    qrf_models     = price_models$price_qrf_models,
    wedge_by_hours = get_wedge_by_hours(),
    by_hours       = load_wedge_by_hours(nsece_year, estimation_info$paths$output, get_wedge_by_hours())
  )

  cat('  Computed price_wedge for', nrow(price_wedge_cache), 'parent units\n')

  # Optionally disable price wedge heterogeneity (set all wedges to 1.0)
  if (exists('disable_price_wedge') && isTRUE(disable_price_wedge)) {
    cat('  --no-price-wedge flag set: setting all price wedges to 1.0\n')
    price_wedge_cache <- price_wedge_cache %>%
      mutate(
        price_wedge.center_low  = 1.0,
        price_wedge.center_high = 1.0,
        price_wedge.home        = 1.0,
        price_wedge.other_paid  = 1.0
      ) %>%
      mutate(across(matches('^price_wedge_(pt|ft)\\.'), ~ 1.0))
  }


  # Per-family inversion of preferences, on an ACS interface with the care
  # probabilities for the caregiver in each work state
  {
    run_calibration_inversion(
      processed_acs         = processed_acs_2019,
      tax_shells            = tax_shells,
      tax_shell_id          = tax_shell_id,
      price_wedge_cache     = price_wedge_cache,
      supply_prices         = supply_prices,
      other_paid_base_price = other_paid_base_price,
      policies              = policies,
      calib_year            = calib_year,
      output_dir            = estimation_info$paths$output,
      data_dir              = estimation_info$paths$data,
      targets               = build_calibration_targets(
        care_target  = if (exists('calib_care_target')) calib_care_target else NULL,
        care_measure = if (exists('calib_care_measure') && !is.null(calib_care_measure)) calib_care_measure else 'participation',
        emp_target   = if (exists('calib_emp_target')) calib_emp_target else NULL,
        hours_target = if (exists('calib_hours_target')) calib_hours_target else NULL
      ),
      emp_check             = exists('calib_emp_check') && isTRUE(calib_emp_check),
      emp_features          = if (!exists('calib_emp_features') || is.null(calib_emp_features)) {
        CALIB_INVERSION_EMP_FEATURES
      } else if (length(calib_emp_features) == 1 && calib_emp_features %in% names(CALIB_INVERSION_EMP_FEATURE_SETS)) {
        CALIB_INVERSION_EMP_FEATURE_SETS[[calib_emp_features]]
      } else {
        calib_emp_features
      },
      emp_reuse             = if (exists('calib_emp_reuse')) calib_emp_reuse else NULL
    )
  }

  cat('Calibration complete!\n')
  invisible(NULL)
}
