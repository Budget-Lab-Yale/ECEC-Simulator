#------------------------------------------------------------------------------
# 3a_initialize_simulation.R
#
# Simulation initialization: load base data, price models, compute caches.
# Primary function: initialize_simulation()
#------------------------------------------------------------------------------



initialize_simulation <- function(for_reference_labor = FALSE) {

  #----------------------------------------------------------------------------
  # Initialize simulation context with all configuration and base data.
  # Loads scenarios, microdata, supply/demand parameters, price models,
  # and computes caches needed for the simulation loop.
  #
  # Params:
  #   - for_reference_labor (logical): TRUE when compute_reference_labor()
  #       calls this at the end of calibration: the full calibration sample
  #       is kept whatever --sim-sample says, and the reference labor
  #       quantity, which does not exist yet, is not read
  #
  # Returns: (list) simulation context containing scenarios, microdata,
  #   supply/demand params, macro projections, summary accumulators,
  #   price models, and cached price wedges
  #----------------------------------------------------------------------------

  # The reference labor quantity is a property of the calibration: always on
  # the calibration's sample
  if (for_reference_labor) sim_sample <- calib_sample

  all_scenarios <- runscript %>%
    pull(id) %>%
    unique()

  baseline_id <- 'baseline'
  counterfactual_ids <- all_scenarios[all_scenarios != baseline_id]

  cat('Baseline:', baseline_id, '\n')
  cat('Counterfactuals:', paste(counterfactual_ids, collapse = ', '), '\n\n')

  baseline_info <- get_scenario_info(baseline_id)

  counterfactual_infos <- counterfactual_ids %>%
    map(get_scenario_info) %>%
    set_names(counterfactual_ids)

  # Validate baseline interface compatibility before any simulation work
  if (exists('baseline_interface') && !is.null(baseline_interface)) {
    validate_baseline_interface(
      baseline_interface   = baseline_interface,
      years_to_run         = baseline_info$years,
      counterfactual_infos = counterfactual_infos
    )
  }


  # ACS interface and calibration must belong to these tax shells
  tax_shell_id <- validate_tax_shells(
    data_dir           = file.path(output_root, 'estimation', 'data'),
    base_year          = acs_base_year,
    sample_pct         = calib_sample,
    demand_params_path = file.path(output_root, 'estimation', paste0('demand_params_', acs_base_year, '.yaml'))
  )
  write_shell_record(tax_shell_id)

  # Read simulation base year microdata
  {
    table_names <- c('households', 'household_members', 'parent_units', 'children', 'tax_units')

    base_path <- file.path(
      default_paths$roots$output,
      time_stamp,
      'estimation',
      'data'
    )

    sim_base_hh <- setNames(lapply(table_names, function(name) {
      filepath <- file.path(base_path, paste0('acs_', name, '_', acs_base_year, '.csv'))
      if (file.exists(filepath)) return(tibble(fread(filepath)))
      cat('Warning: Simulation base data file not found:', filepath, '\n')
      NULL
    }), table_names)
    sim_base_hh <- compact(sim_base_hh)

    # Read SPM data files (optional - for poverty analysis)
    spm_units_path <- file.path(base_path, paste0('acs_spm_units_', acs_base_year, '.csv'))
    pu_spm_xwalk_path <- file.path(base_path, paste0('acs_pu_spm_xwalk_', acs_base_year, '.csv'))
    spm_parent_earnings_path <- file.path(base_path, paste0('acs_spm_parent_earnings_', acs_base_year, '.csv'))

    if (file.exists(spm_units_path) && file.exists(pu_spm_xwalk_path)) {
      sim_base_hh$spm_units <- tibble(fread(spm_units_path))
      sim_base_hh$pu_spm_xwalk <- tibble(fread(pu_spm_xwalk_path))
      if (file.exists(spm_parent_earnings_path)) {
        sim_base_hh$spm_parent_earnings <- tibble(fread(spm_parent_earnings_path))
      }
      cat('  SPM data loaded for poverty analysis\n')
    }

    # The enrollment tables (acs_enrollment_<year>.csv, acs_enrollment_joint_
    # <year>.csv.gz) are not read: nothing in the simulation uses them
    # (calibration reads its own copy), and the joint table alone took about
    # 5 s to read and stayed in memory for the whole run
  }


  # Per-family preferences (inversion calibration: demand_params has
  # per_family_preferences) hold each family's own calibration price wedges:
  # care_alpha = lambda log q - beta u(NI at those wedges). The wedges are
  # random draws over the rows of the tables passed to
  # compute_price_wedge_cache(), so a sub-sample would give every family new
  # draws, and families whose new draw is low would crowd into paid care.
  # With such demand files the wedges are drawn on the full tables, as in
  # calibration, and then cut to the sample. Fitted preferences (the default
  # calibration) do not depend on a family's own draw; those runs are
  # unchanged
  wedge_tables_full <- NULL
  if (sim_sample < calib_sample) {
    demand_file <- file.path(output_root, 'estimation', paste0('demand_params_', acs_base_year, '.yaml'))
    if (file.exists(demand_file) && isTRUE(read_yaml(demand_file)$per_family_preferences)) {
      wedge_tables_full <- sim_base_hh[c('parent_units', 'children', 'households')]
    }
  }

  # Sub-sample households for simulation if sim_sample < calib_sample
  if (sim_sample < calib_sample) {
    sampling_fraction <- sim_sample / calib_sample
    weight_inflation  <- calib_sample / sim_sample

    cat('Simulation sub-sampling: ', sim_sample, '% of full ACS (',
        round(sampling_fraction * 100, 1), '% of calibration data)\n', sep = '')

    set.seed(random_seed_base + 1000)
    sampled_hh_ids <- sim_base_hh$households %>%
      slice_sample(prop = sampling_fraction) %>%
      pull(hh_id)

    cat('  Households: ', length(sampled_hh_ids), ' of ',
        nrow(sim_base_hh$households), '\n', sep = '')

    # Filter all tables to sampled households and inflate weights
    sim_base_hh$households <- sim_base_hh$households %>%
      filter(hh_id %in% sampled_hh_ids) %>%
      mutate(hh_weight = hh_weight * weight_inflation)

    for (tbl_name in c('household_members', 'parent_units', 'children',
                        'tax_units', 'enrollment', 'enrollment_joint')) {
      if (!is.null(sim_base_hh[[tbl_name]]) && 'hh_id' %in% names(sim_base_hh[[tbl_name]])) {
        sim_base_hh[[tbl_name]] <- sim_base_hh[[tbl_name]] %>%
          filter(hh_id %in% sampled_hh_ids)
      }
    }

    # Inflate all survey weights to maintain population-level aggregates
    # (hh_weight already inflated above; these are the per-person/child weights
    # used by the equilibrium solver and output aggregation)
    sim_base_hh$household_members <- sim_base_hh$household_members %>%
      mutate(per_weight = per_weight * weight_inflation)

    sim_base_hh$parent_units <- sim_base_hh$parent_units %>%
      mutate(
        per_weight1 = per_weight1 * weight_inflation,
        per_weight2 = per_weight2 * weight_inflation
      )

    sim_base_hh$children <- sim_base_hh$children %>%
      mutate(child_weight = child_weight * weight_inflation)

    sim_base_hh$tax_units <- sim_base_hh$tax_units %>%
      mutate(tax_unit_weight = tax_unit_weight * weight_inflation)

    # SPM tables: filter by hh_id via pu_spm_xwalk
    if (!is.null(sim_base_hh$pu_spm_xwalk)) {
      sim_base_hh$pu_spm_xwalk <- sim_base_hh$pu_spm_xwalk %>%
        filter(hh_id %in% sampled_hh_ids)

      if (!is.null(sim_base_hh$spm_units)) {
        kept_spm_ids <- unique(sim_base_hh$pu_spm_xwalk$spm_unit_id)
        sim_base_hh$spm_units <- sim_base_hh$spm_units %>%
          filter(spm_unit_id %in% kept_spm_ids) %>%
          mutate(
            spm_weight = spm_weight * weight_inflation,
            n_members_weighted = n_members_weighted * weight_inflation,
            n_children_weighted = n_children_weighted * weight_inflation
          )
      }

      if (!is.null(sim_base_hh$spm_parent_earnings)) {
        sim_base_hh$spm_parent_earnings <- sim_base_hh$spm_parent_earnings %>%
          filter(hh_id %in% sampled_hh_ids)
      }
    }

    cat('  Parent units after sampling: ', nrow(sim_base_hh$parent_units), '\n', sep = '')
  }


  # Load supply model parameters from estimation output
  {
    supply_params_path <- file.path(output_root, 'estimation', 'supply', paste0('supply_', acs_base_year, '.yaml'))

    if (!file.exists(supply_params_path)) {
      stop(paste0('Supply params file not found: ', supply_params_path, '\n',
                  'Run NSECE processing first, or use -C to specify a calibration interface.\n',
                  'When reusing a run calibrated on another NSECE year, pass the same --nsece-year.'))
    }

    supply_yaml_data <- read_yaml(supply_params_path)

    sector_keys <- c('unpaid_center_based', 'low_price_center_based',
                     'high_price_center_based', 'home_based')
    L_req <- do.call(rbind, lapply(sector_keys, function(s) {
      c(supply_yaml_data$labor_requirements[[s]]$no_ba,
        supply_yaml_data$labor_requirements[[s]]$ba)
    }))

    # Labor cost multipliers (added 2026-11-23). Absent -> older file w/
    # multipliers folded into staffing; M stays NULL, L_req used for cost
    M <- NULL
    if (!is.null(supply_yaml_data$labor_cost_multipliers)) {
      M <- do.call(rbind, lapply(sector_keys, function(s) {
        c(supply_yaml_data$labor_cost_multipliers[[s]]$no_ba,
          supply_yaml_data$labor_cost_multipliers[[s]]$ba)
      }))
    } else {
      cat('  Note: supply file has no labor_cost_multipliers -- multipliers (if any) are in staffing,',
          'so labor demand and payroll subsidies count cost hours. Rerun 1a to separate them.\n')
    }

    # Reference labor quantity L_0 of the wage equation: the calibrated
    # model's own labor demand at base prices in the data year, fixed over the
    # projection (compute_reference_labor(), end of calibration). The supply
    # file's provider-side workforce is kept for reference only (L_provider)
    L_provider <- c(supply_yaml_data$labor_supply$no_ba, supply_yaml_data$labor_supply$ba)
    if (for_reference_labor) {
      L_reference <- L_provider  # placeholder: the caller evaluates demand only
    } else {
      reference_labor <- read_reference_labor(file.path(output_root, 'estimation'), acs_base_year)
      L_reference <- c(reference_labor$labor_demand$no_ba, reference_labor$labor_demand$ba)
      cat(sprintf(paste0('  Reference labor quantity (model labor demand at base prices, %d; billion worker hours): ',
                         'no BA %.4f, BA %.4f (supply file\'s provider-side workforce: %.4f, %.4f)\n'),
                  as.integer(acs_base_year), L_reference[1] / 1e9, L_reference[2] / 1e9,
                  L_provider[1] / 1e9, L_provider[2] / 1e9))
    }

    base_supply_params <- list(
      L_req   = L_req,
      M       = M,
      w       = c(supply_yaml_data$wages$no_ba, supply_yaml_data$wages$ba),
      L       = L_reference,
      L_provider = L_provider,
      e       = c(supply_yaml_data$elasticities$no_ba, supply_yaml_data$elasticities$ba),
      delta_0 = c(
        supply_yaml_data$per_unit_residual$unpaid_center_based,
        supply_yaml_data$per_unit_residual$low_price_center_based,
        supply_yaml_data$per_unit_residual$high_price_center_based,
        supply_yaml_data$per_unit_residual$home_based
      )
    )
  }


  # Load demand model parameters from estimation output
  {
    estimation_dir <- file.path(output_root, 'estimation')
    demand_params_path <- file.path(estimation_dir, paste0('demand_params_', acs_base_year, '.yaml'))

    if (!file.exists(demand_params_path)) {
      stop(paste0('Demand params file not found: ', demand_params_path, '\n',
                  'Run calibration first, or use -C to specify a calibration interface.'))
    }

    demand_yaml_data <- read_yaml(demand_params_path)

    # Parse demand params - supports per-type or uniform format
    {
      pu_types <- c('c1', 'c2plus')

      # Check for old 4-type format
      old_4type_found <- intersect(names(demand_yaml_data), c('c1_p1', 'c1_p2', 'c2plus_p1', 'c2plus_p2'))
      if (length(old_4type_found) > 0) {
        stop(paste0(
          'Old 4-type demand format detected in demand_params.yaml.\n',
          '  Found old type name (', old_4type_found[1], ').\n',
          '  The model now uses 2 types: c1, c2plus (n_parents distinction removed).\n',
          '  Please re-run calibration to generate a new demand_params.yaml file.\n',
          '  Run: Rscript src/main.R -r <runscript> with estimation enabled.'
        ))
      }

      has_per_type <- all(sapply(pu_types, function(t) !is.null(demand_yaml_data[[t]])))

      if (has_per_type) {
        base_demand_params <- list()
        for (pu_type in pu_types) {
          type_data <- demand_yaml_data[[pu_type]]
          if (!is.null(type_data$beta) && !is.null(type_data$rho)) {
            base_demand_params[[pu_type]] <- list(beta = type_data$beta, rho = type_data$rho)
          } else if (!is.null(type_data$beta_0)) {
            stop(paste0(
              'Old beta_0/beta_1 format detected in demand_params.yaml for type ', pu_type, '.\n',
              'This format is no longer supported. Please re-run calibration.'
            ))
          } else if (!is.null(type_data$beta)) {
            base_demand_params[[pu_type]] <- list(beta = type_data$beta, rho = 0.1)
          } else {
            stop(paste0('Missing beta/rho for type ', pu_type, ' in demand_params.yaml'))
          }
        }
      } else if (identical(demand_yaml_data$model, 'nested_logit')) {
        # Redesigned calibration: one beta, rho and nest parameter lambda
        if (is.null(demand_yaml_data$lambda)) {
          stop('demand_params.yaml: nested_logit model without lambda. Re-run calibration.')
        }
        uniform_params <- list(model = 'nested_logit', beta = demand_yaml_data$beta,
                               rho = demand_yaml_data$rho, lambda = demand_yaml_data$lambda)
        base_demand_params <- setNames(rep(list(uniform_params), length(pu_types)), pu_types)
        cat('  Demand model: nested logit (beta', signif(uniform_params$beta, 4), ', rho',
            round(uniform_params$rho, 4), ', lambda', round(uniform_params$lambda, 3), ')\n')
      } else if (!is.null(demand_yaml_data$beta) && !is.null(demand_yaml_data$rho)) {
        uniform_params <- list(beta = demand_yaml_data$beta, rho = demand_yaml_data$rho)
        base_demand_params <- setNames(rep(list(uniform_params), length(pu_types)), pu_types)
      } else if (!is.null(demand_yaml_data$beta_0)) {
        stop('Old beta_0/beta_1 format no longer supported. Please re-run calibration.')
      } else if (!is.null(demand_yaml_data$beta)) {
        uniform_params <- list(beta = demand_yaml_data$beta, rho = 0.1)
        base_demand_params <- setNames(rep(list(uniform_params), length(pu_types)), pu_types)
      } else {
        old_6type_found <- intersect(names(demand_yaml_data), c('c2_p1', 'c2_p2', 'c3plus_p1', 'c3plus_p2'))
        if (length(old_6type_found) > 0) {
          stop(paste0(
            'Old 6-type demand format detected in demand_params.yaml.\n',
            '  Found old type name (', old_6type_found[1], '). The model now uses 2 types: c1, c2plus.\n',
            '  Please re-run calibration.'
          ))
        }

        stop('Invalid demand_params.yaml format. Expected per-type or uniform beta/rho.')
      }
    }

    calibration_year <- demand_yaml_data$year %||% acs_base_year

    # Load alpha matrices for each parent unit type
    for (pu_type in c('c1', 'c2plus')) {
      alpha_path <- file.path(estimation_dir, paste0('alpha_', pu_type, '_', calibration_year, '.rds'))
      if (file.exists(alpha_path)) {
        alpha_data <- readRDS(alpha_path)
        if (identical(base_demand_params[[pu_type]]$model, 'nested_logit')) {
          # Per-row nested-logit inputs (export_nested_demand())
          if (!identical(alpha_data$model, 'nested_logit')) {
            stop('3a: ', alpha_path, ' is not a nested-logit demand file but demand_params.yaml is. Re-run calibration.')
          }
          base_demand_params[[pu_type]]$nested <- alpha_data
          base_demand_params[[pu_type]]$row_ids <- alpha_data$row_ids
        } else {
          base_demand_params[[pu_type]]$alpha <- alpha_data$alpha
          base_demand_params[[pu_type]]$row_ids <- alpha_data$row_ids
        }
      }
    }

    # Price models of this run's interface (read once; the price wedge cache
    # below uses the same models). load_price_models() stops if the
    # interface does not hold them and the code folder's cache cannot be
    # shown to belong to it
    price_qrf_models <- load_price_models(nsece_year, estimation_dir)
    base_demand_params$other_paid_base_price <- price_qrf_models$summary_stats$other_paid_base_price
    if (!is.null(base_demand_params$other_paid_base_price)) {
      cat('  Loaded other_paid_base_price: $', round(base_demand_params$other_paid_base_price, 2), '/hr\n', sep = '')
    }

    base_demand_params$calibration_year <- calibration_year
  }


  macro_projections <- bind_rows(
    read_csv(file.path(baseline_info$paths$`Macro-Projections`, 'historical.csv'),  show_col_types = FALSE),
    read_csv(file.path(baseline_info$paths$`Macro-Projections`, 'projections.csv'), show_col_types = FALSE)
  )

  # Initialize summary accumulators
  summary_accumulators <- {
    empty_accum <- function(fields) setNames(lapply(fields, function(x) tibble()), fields)

    baseline_fields <- c('allocation', 'employment', 'fiscal_cost', 'median_income_thresholds')
    cf_fields <- c('allocation', 'employment', 'fiscal_cost', 'mechanical_fiscal',
                   'child_earnings_overall', 'child_earnings_by_quintile',
                   'child_earnings_by_transition', 'child_earnings_by_age',
                   'fiscal_npv', 'fiscal_npv_by_quintile', 'distributional', 'poverty')

    c(
      setNames(list(empty_accum(baseline_fields)), baseline_id),
      setNames(lapply(counterfactual_ids, function(x) empty_accum(cf_fields)), counterfactual_ids)
    )
  }

  # Base employment rates of the targeting groups, on the data year's
  # weights: computed here, on the base tables before any aging, once per run
  # (compute_base_employment_rates()). With --sim-sample below 100 they are
  # the rates of the simulated sample, the population the targets are solved on
  base_employment_rates <- NULL
  if (!(exists('disable_employment_targeting') && isTRUE(disable_employment_targeting))) {
    base_employment_rates <- compute_base_employment_rates(sim_base_hh$parent_units, sim_base_hh$children)
    cat('  Base employment rates for targeting (data year ', acs_base_year, ', un-aged weights): ',
        paste(sprintf('%s %.4f', names(base_employment_rates), base_employment_rates), collapse = ', '), '\n', sep = '')
  }

  # Load price models and compute price_wedge cache
  price_models <- {
    list(price_qrf_models = price_qrf_models)
  }

  # --wedge-by-hours: per-family preferences were solved at the calibration's
  # wedges, so the simulation must use the same setting
  calib_wedge_by_hours <- read_yaml(file.path(output_root, 'estimation',
                                              paste0('demand_params_', acs_base_year, '.yaml')))$wedge_by_hours
  if (is.null(calib_wedge_by_hours)) calib_wedge_by_hours <- 'off'
  if (!identical(calib_wedge_by_hours, get_wedge_by_hours())) {
    stop('--wedge-by-hours mismatch: the calibration used "', calib_wedge_by_hours,
         '", this run asks for "', get_wedge_by_hours(), '".\n',
         '  Pass --wedge-by-hours ', calib_wedge_by_hours, ', or recalibrate with the setting you want.')
  }
  wedge_by_hours_models <- load_wedge_by_hours(nsece_year, estimation_dir, get_wedge_by_hours())

  if (is.null(wedge_tables_full)) {
    cached_price_wedge <- compute_price_wedge_cache(
      parent_units   = sim_base_hh$parent_units,
      children       = sim_base_hh$children,
      households     = sim_base_hh$households,
      qrf_models     = price_models$price_qrf_models,
      wedge_by_hours = get_wedge_by_hours(),
      by_hours       = wedge_by_hours_models
    )
  } else {
    cat('  Per-family preferences with a sub-sample: price wedges drawn on the full tables, as in calibration\n')
    cached_price_wedge <- compute_price_wedge_cache(
      parent_units = wedge_tables_full$parent_units,
      children     = wedge_tables_full$children,
      households   = wedge_tables_full$households,
      qrf_models   = price_models$price_qrf_models,
      wedge_by_hours = get_wedge_by_hours(),
      by_hours       = wedge_by_hours_models
    ) %>%
      semi_join(distinct(sim_base_hh$parent_units, hh_id, parent_unit_id), by = c('hh_id', 'parent_unit_id'))
    rm(wedge_tables_full)
  }

  # Optionally disable price wedge heterogeneity (set all wedges to 1.0)
  if (exists('disable_price_wedge') && isTRUE(disable_price_wedge)) {
    cat('--no-price-wedge flag set: disabling price heterogeneity (all wedges = 1.0)\n')
    cached_price_wedge <- NULL
  }

  # Return simulation context
  list(
    baseline_id              = baseline_id,
    tax_shell_id             = tax_shell_id,
    counterfactual_ids       = counterfactual_ids,
    baseline_info            = baseline_info,
    counterfactual_infos     = counterfactual_infos,
    years_to_run             = baseline_info$years,
    base_employment_rates    = base_employment_rates,
    sim_base_hh              = sim_base_hh,
    base_supply_params       = base_supply_params,
    base_demand_params       = base_demand_params,
    macro_projections        = macro_projections,
    summary_accumulators     = summary_accumulators,
    baseline_results         = list(),
    prev_baseline_prices     = INITIAL_PRICES,
    prev_counterfactual_prices = setNames(
      lapply(counterfactual_ids, function(x) INITIAL_PRICES),
      counterfactual_ids
    ),
    price_models             = price_models,
    cached_price_wedge       = cached_price_wedge
  )
}
