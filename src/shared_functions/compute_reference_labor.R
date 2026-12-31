compute_reference_labor <- function() {

  #----------------------------------------------------------------------------
  # Reference labor quantity L_0 of the supply side: the care-worker hours the
  # calibrated model itself demands at base prices in the data year. Run at
  # the end of calibration; written to estimation/reference_labor_<year>.yaml,
  # which the simulation reads in place of the supply file's provider-side
  # value (kept in the file for reference) and holds fixed in every year.
  #
  # Care wages are w = w_0 x wage growth x (L / L_0)^(1/e). With L_0 equal to
  # the model's own demand, the data-year baseline solves at survey wages and
  # at the base prices the demand side is calibrated at.
  #
  # The quantity comes from the simulation's own code on the simulation's own
  # data-year tables: initialize_simulation() (full calibration sample),
  # prepare_year_context() for the data year, and the demand run_scenario()
  # hands the price solver (child weights, HOURS_ANNUAL, per-family
  # preferences, the employment shifts of baseline targeting), evaluated once
  # at the base prices. Nothing is solved or drawn.
  #
  # Params: none (uses the run's global settings, as initialize_simulation())
  #
  # Returns: (list) the file's contents (invisible)
  #----------------------------------------------------------------------------

  cat('\nReference labor quantity: the model\'s labor demand at base prices in ', acs_base_year, '\n', sep = '')
  t_start <- Sys.time()

  sim_ctx <- initialize_simulation(for_reference_labor = TRUE)
  yc <- prepare_year_context(
    sim_base_hh        = sim_ctx$sim_base_hh,
    macro_projections  = sim_ctx$macro_projections,
    base_supply_params = sim_ctx$base_supply_params,
    base_demand_params = sim_ctx$base_demand_params,
    cached_price_wedge = sim_ctx$cached_price_wedge,
    year               = acs_base_year,
    aging_base_year    = acs_base_year,
    seed_offset        = seed_offset,
    tax_shell_id       = sim_ctx$tax_shell_id
  )

  # Baseline employment targeting, as run_simulation_year() sets it up
  targeting <- !is.null(sim_ctx$base_employment_rates)
  target_emp_rates <- NULL
  if (targeting) {
    target_emp_rates <- get_employment_targets(
      base_employment_rates = sim_ctx$base_employment_rates,
      macro_projections     = sim_ctx$macro_projections,
      base_year             = as.integer(sim_ctx$base_demand_params$calibration_year %||% acs_base_year),
      year                  = acs_base_year
    )
  }

  base_prices <- get_base_prices(yc$supply_params)
  demand <- run_scenario(
    scenario_info      = sim_ctx$baseline_info,
    supply_params      = yc$supply_params,
    demand_params      = yc$demand_params,
    parent_units_list  = yc$parent_units_list,
    year               = acs_base_year,
    initial_prices     = NULL,
    n_draws_per_record = 1,
    year_seed          = yc$year_seed,
    macro_projections  = sim_ctx$macro_projections,
    target_employment_rates = target_emp_rates,
    credit_params      = yc$credit_params,
    solved_prices      = base_prices,
    demand_only        = TRUE
  )
  if (any(!is.finite(demand$L)) || any(demand$L <= 0)) {
    stop('compute_reference_labor: labor demand at base prices is not positive (',
         paste(signif(demand$L, 6), collapse = ', '), ').')
  }

  sectors  <- c('unpaid_center_based', 'low_price_center_based', 'high_price_center_based', 'home_based')
  provider <- sim_ctx$base_supply_params$L_provider
  ref <- list(
    year         = as.integer(acs_base_year),
    rule         = REFERENCE_LABOR_RULE,
    description  = paste('L_0 of the wage equation: care-worker hours the calibrated model demands at base',
                         'prices in the data year (baseline policies, full calibration sample). Fixed in',
                         'every simulation year.'),
    labor_demand = list(no_ba = demand$L[1], ba = demand$L[2]),
    provider_side_labor = list(no_ba = provider[1], ba = provider[2]),
    ratio_to_provider_side = list(no_ba = demand$L[1] / provider[1], ba = demand$L[2] / provider[2]),
    base_prices  = setNames(as.list(base_prices), sectors),
    survey_wages = list(no_ba = yc$supply_params$w[1], ba = yc$supply_params$w[2]),
    care_hours_demanded  = setNames(as.list(demand$Qd), sectors),
    employment_targeting = targeting,
    employment_shifts    = if (is.null(demand$employment_shifts)) NULL else as.list(demand$employment_shifts),
    wedge_by_hours       = get_wedge_by_hours(),
    sample_pct           = as.integer(calib_sample)
  )
  path <- get_reference_labor_path(file.path(output_root, 'estimation'), acs_base_year)
  yaml::write_yaml(ref, path, precision = 15)

  cat(sprintf('  Base prices ($/hour): low-priced centers %.4f, high-priced centers %.4f, home-based %.4f\n',
              base_prices[2], base_prices[3], base_prices[4]))
  cat(sprintf('  Labor demand at base prices (billion worker hours): no BA %.4f, BA %.4f\n',
              demand$L[1] / 1e9, demand$L[2] / 1e9))
  cat(sprintf('  Provider-side workforce in the supply file:          no BA %.4f, BA %.4f (model / provider: %.3f, %.3f)\n',
              provider[1] / 1e9, provider[2] / 1e9, demand$L[1] / provider[1], demand$L[2] / provider[2]))
  if (!is.null(demand$employment_shifts)) {
    cat('  Employment shifts at base prices: ',
        paste(sprintf('%s %.4f', names(demand$employment_shifts), demand$employment_shifts), collapse = ', '), '\n', sep = '')
  }
  cat(sprintf('  Written to %s (%.1f min)\n', path, as.numeric(difftime(Sys.time(), t_start, units = 'mins'))))
  invisible(ref)
}
