#------------------------------------------------------------------------------
# 3b_run_simulation_year.R
#
# Year-level simulation orchestration: age data, prepare parent units,
# run scenarios (baseline + counterfactual), accumulate results.
# Primary function: run_simulation_year()
#------------------------------------------------------------------------------



get_gdp_per_capita_growth_factor <- function(macro_projections, base_year, target_year) {

  #----------------------------------------------------------------------------
  # Compute GDP per capita growth factor between base and target year.
  # Used by age_spm_units for income aging.
  #
  # Params:
  #   - macro_projections (df): macro projections with year, gdp, population cols
  #   - base_year (int): starting year for growth calculation
  #   - target_year (int): ending year for growth calculation
  #
  # Returns: (dbl) ratio of GDP per capita in target_year vs base_year
  #----------------------------------------------------------------------------

  if (target_year <= base_year) {
    return(1.0)
  }
  pop_factor <- macro_projections %>%
    filter(year %in% c(base_year, target_year)) %>%
    select(year, contains('married_'), contains('unmarried_')) %>%
    pivot_longer(cols = -year) %>%
    group_by(year) %>%
    summarise(pop = sum(value), .groups = 'drop') %>%
    mutate(pop = pop / lag(pop)) %>%
    tail(1) %>%
    pull(pop)
  econ_factors <- macro_projections %>%
    filter(year %in% c(base_year, target_year)) %>%
    select(year, gdp) %>%
    mutate(gdp = gdp / lag(gdp)) %>%
    tail(1)
  return(econ_factors$gdp / pop_factor)
}



run_simulation_year <- function(sim_ctx, year) {

  #----------------------------------------------------------------------------
  # Runs one simulation year. National runs execute the year directly; state
  # runs (sim_ctx$state_contexts set, see docs/state_level_analysis.md) loop
  # over states, running full year per state on that state's filtered data,
  # parameters, warm-start prices. accumulate() stamps summaries with a
  # state column.
  #
  # Params:
  #   - sim_ctx (list): Simulation context from initialize_simulation()
  #   - year (int): Simulation year
  #
  # Returns: (list) Updated simulation context
  #----------------------------------------------------------------------------

  if (is.null(sim_ctx$state_contexts)) {
    return(run_simulation_year_core(sim_ctx, year))
  }

  for (st in names(sim_ctx$state_contexts)) {
    cat('\n########## STATE:', st, '##########\n')

    view <- state_view(sim_ctx, st)
    view$prev_baseline_prices       <- sim_ctx$state_contexts[[st]]$prev_baseline_prices
    view$prev_counterfactual_prices <- sim_ctx$state_contexts[[st]]$prev_counterfactual_prices
    view$baseline_emp_rates_2019    <- sim_ctx$state_contexts[[st]]$baseline_emp_rates_2019
    view$baseline_results           <- list()

    view <- run_simulation_year_core(view, year)

    # Carry state's summaries forward, stash its warm starts, caches
    sim_ctx$summary_accumulators <- view$summary_accumulators
    sim_ctx$state_contexts[[st]]$prev_baseline_prices       <- view$prev_baseline_prices
    sim_ctx$state_contexts[[st]]$prev_counterfactual_prices <- view$prev_counterfactual_prices
    sim_ctx$state_contexts[[st]]$baseline_emp_rates_2019    <- view$baseline_emp_rates_2019
  }

  sim_ctx
}



state_view <- function(ctx, st) {

  #----------------------------------------------------------------------------
  # Per-state view of a simulation context: same scenarios, projections; the
  # state's data, parameters, caches swapped in; scenario output redirected
  # to <output>/states/<ST>. Shared by sequential (3b), SLURM (slurm.R) paths.
  #
  # Params:
  #   - ctx (list): sim_ctx (3b) or parallel ctx (slurm.R) with state_contexts
  #   - st (chr): State key in ctx$state_contexts
  #
  # Returns: (list) ctx with state_contexts dropped, current_state,
  #   current_epop_path, state data and parameters set
  #----------------------------------------------------------------------------

  st_ctx <- ctx$state_contexts[[st]]

  view <- ctx
  view$state_contexts     <- NULL
  view$current_state      <- st
  view$current_epop_path  <- st_ctx$epop_path
  view$sim_base_hh        <- st_ctx$sim_base_hh
  view$base_supply_params <- st_ctx$base_supply_params
  view$base_demand_params <- st_ctx$base_demand_params
  view$cached_price_wedge <- st_ctx$cached_price_wedge

  view$baseline_info$paths$output <- file.path(view$baseline_info$paths$output, 'states', st)
  for (sid in names(view$counterfactual_infos)) {
    view$counterfactual_infos[[sid]]$paths$output <-
      file.path(view$counterfactual_infos[[sid]]$paths$output, 'states', st)
  }

  view
}



run_simulation_year_core <- function(sim_ctx, year) {

  #----------------------------------------------------------------------------
  # Run all scenarios (baseline + counterfactuals) for a single simulation
  # year. Ages microdata, prepares parent units, solves equilibrium for each
  # scenario, and accumulates year-level results into summary accumulators.
  #
  # Params:
  #   - sim_ctx (list): simulation context from initialize_simulation
  #   - year (int): simulation year to run
  #
  # Returns: (list) updated simulation context with accumulated results
  #----------------------------------------------------------------------------

  # Accumulate summary fields into sim_ctx accumulators
  accumulate <- function(scenario_id, summaries) {

    #--------------------------------------------------------------------------
    # Append summary tibbles to the sim_ctx accumulators for a given scenario.
    # Uses <<- to modify the parent environment sim_ctx in place. State runs
    # stamp each appended row with the current state.
    #
    # Params:
    #   - scenario_id (chr): scenario identifier (e.g., 'baseline')
    #   - summaries (list): named list of summary tibbles to accumulate
    #
    # Returns: nothing (side effects only)
    #--------------------------------------------------------------------------

    for (field in names(summaries)) {
      new_rows <- summaries[[field]]
      if (!is.null(sim_ctx$current_state) && is.data.frame(new_rows) && nrow(new_rows) > 0) {
        new_rows <- new_rows %>%
          mutate(state = sim_ctx$current_state, .before = 1)
      }
      sim_ctx$summary_accumulators[[scenario_id]][[field]] <<- bind_rows(
        sim_ctx$summary_accumulators[[scenario_id]][[field]],
        new_rows
      )
    }
  }

  cat('\n========================================\n')
  cat('YEAR:', year, '\n')
  cat('========================================\n')

  baseline_id          <- sim_ctx$baseline_id
  baseline_info        <- sim_ctx$baseline_info
  counterfactual_ids   <- sim_ctx$counterfactual_ids
  counterfactual_infos <- sim_ctx$counterfactual_infos

  yc <- prepare_year_context(
    sim_base_hh        = sim_ctx$sim_base_hh,
    macro_projections  = sim_ctx$macro_projections,
    base_supply_params = sim_ctx$base_supply_params,
    base_demand_params = sim_ctx$base_demand_params,
    cached_price_wedge = sim_ctx$cached_price_wedge,
    year               = year,
    aging_base_year    = acs_base_year,
    seed_offset        = seed_offset,
    tax_shell_id       = sim_ctx$tax_shell_id
  )
  supply_params     <- yc$supply_params
  demand_params     <- yc$demand_params
  parent_units_list <- yc$parent_units_list
  year_seed         <- yc$year_seed
  credit_params        <- yc$credit_params
  population_agi_stats <- yc$population_agi_stats
  aged_spm                 <- yc$aged_spm
  aged_spm_parent_earnings <- yc$aged_spm_parent_earnings
  median_income_lookup     <- yc$median_income_lookup
  cpi_chain_factor_2019    <- yc$cpi_chain_factor_2019
  cpi_chain_factor_2026    <- yc$cpi_chain_factor_2026
  wage_growth_factor_2019  <- yc$wage_growth_factor_2019 %||% 1.0
  wage_growth_factor_2026  <- yc$wage_growth_factor_2026 %||% 1.0

  # Free yc after extracting all fields
  rm(yc)

  #---------------------------------
  # Compute employment targeting
  #---------------------------------

  # Check if employment targeting is disabled via CLI flag
  employment_targeting_enabled <- !(exists('disable_employment_targeting') &&
                                     isTRUE(disable_employment_targeting))

  target_emp_rates <- NULL
  if (employment_targeting_enabled) {
    # Targets are group-specific primary-caregiver employment rates:
    #   target_g(year) = emp_rate_g(2019) * overall_emp_growth(year vs 2019)
    # Note: RF probabilities (p_employment.pt, p_employment.ft) are from 2019
    # calibration and don't change by simulation year, so we can compute baseline
    # rates from any year's parent_units data.
    demand_base_year <- as.integer(sim_ctx$base_demand_params$calibration_year %||% 2019)

    if (is.null(sim_ctx$baseline_emp_rates_2019)) {
      sim_ctx$baseline_emp_rates_2019 <- compute_baseline_employment_rates(parent_units_list)
    }

    growth_factor <- get_employment_rate_growth_factor(
      macro_projections = sim_ctx$macro_projections,
      base_year = demand_base_year,
      target_year = year,
      epop_path = sim_ctx$current_epop_path
    )

    target_emp_rates <- pmin(sim_ctx$baseline_emp_rates_2019 * growth_factor, 0.999999)

    cat('  Employment targeting:\n')
    for (g in EMPLOYMENT_TARGETING_GROUPS) {
      cat(sprintf('    %s: target=%.4f\n', g, target_emp_rates[g]))
    }
  } else {
    cat('  Employment targeting: DISABLED\n')
  }

  #--------------
  # Run baseline
  #--------------

  use_baseline_interface <- exists('baseline_interface') && !is.null(baseline_interface)

  if (use_baseline_interface) {
    cat('\n  --- Baseline (reusing interface', baseline_interface, ') ---\n')

    baseline_result <- load_baseline_year_result(
      baseline_interface    = baseline_interface,
      year                  = year,
      parent_units_list     = parent_units_list,
      median_income_lookup  = median_income_lookup,
      cpi_factor_2019       = supply_params$cpi_factor,
      cpi_chain_factor_2019 = cpi_chain_factor_2019,
      cpi_chain_factor_2026 = cpi_chain_factor_2026,
      n_draws_per_record    = n_draws_per_record,
      wage_growth_factor_2019 = wage_growth_factor_2019,
      wage_growth_factor_2026 = wage_growth_factor_2026,
      policies                = load_scenario_policies(baseline_info, credit_params),
      state                   = sim_ctx$current_state
    )

    # Port the source run's baseline outputs (record-level parent units,
    # solver diagnostics, supply and targeting files) so this interface is
    # self-contained and can serve as a future -b source
    port_baseline_interface_files(baseline_interface, year,
                                  baseline_info$paths$output,
                                  state = sim_ctx$current_state)
  } else {
    cat('\n  --- Baseline ---\n')

    baseline_result <- run_scenario(
      scenario_info      = baseline_info,
      supply_params      = supply_params,
      demand_params      = demand_params,
      parent_units_list  = parent_units_list,
      year               = year,
      initial_prices     = sim_ctx$prev_baseline_prices,
      n_draws_per_record = n_draws_per_record,
      year_seed          = year_seed,
      macro_projections  = sim_ctx$macro_projections,
      target_employment_rates = target_emp_rates,
      credit_params      = credit_params
    )
  }

  if (baseline_result$converged) {
    sim_ctx$prev_baseline_prices <- baseline_result$prices

    # Write employment targeting diagnostics to CSV (skipped when the baseline
    # was loaded from an interface -- diagnostics were copied from the source run)
    if (!use_baseline_interface &&
        employment_targeting_enabled &&
        !is.null(baseline_result$employment_shifts) && !is.null(target_emp_rates)) {
      baseline_policies <- load_scenario_policies(baseline_info, credit_params)
      diag_units <- Map(function(pu_name, n_children) {
        apply_tax_policies(parent_units_list[[pu_name]], baseline_policies, n_children, year)
      }, PARENT_UNIT_NAMES, PARENT_UNIT_N_CHILDREN)
      names(diag_units) <- PARENT_UNIT_NAMES

      # Create output directory if needed
      eq_output_dir <- file.path(baseline_info$paths$output, 'models', 'equilibrium')
      dir.create(eq_output_dir, showWarnings = FALSE, recursive = TRUE)

      # Compute achieved employment rates at final solution
      achieved_rates <- setNames(rep(NA_real_, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS)

      for (g in EMPLOYMENT_TARGETING_GROUPS) {
        achieved_rates[g] <- compute_group_employment_rate(
          P = baseline_result$prices,
          group = g,
          parent_units_list = diag_units,
          demand_params = demand_params,
          employment_shifts = baseline_result$employment_shifts,
          policies = baseline_policies,
          cpi_growth_factor = supply_params$cpi_factor
        )
      }

      # Build diagnostics dataframe
      diag_df <- tibble(
        year = year,
        group = EMPLOYMENT_TARGETING_GROUPS,
        target_rate = target_emp_rates[EMPLOYMENT_TARGETING_GROUPS],
        achieved_rate = achieved_rates[EMPLOYMENT_TARGETING_GROUPS],
        delta_shift = baseline_result$employment_shifts[EMPLOYMENT_TARGETING_GROUPS],
        rate_gap = achieved_rates[EMPLOYMENT_TARGETING_GROUPS] - target_emp_rates[EMPLOYMENT_TARGETING_GROUPS]
      )

      # Write CSV
      output_file <- file.path(eq_output_dir, paste0('employment_targeting_', year, '.csv'))
      fwrite(diag_df, output_file, na = 'NA')

      # Print summary
      cat('  Employment targeting diagnostics:\n')
      for (g in EMPLOYMENT_TARGETING_GROUPS) {
        cat(sprintf('    %s: target=%.4f, achieved=%.4f, delta=%.4f\n',
                    g, target_emp_rates[g], achieved_rates[g], baseline_result$employment_shifts[g]))
      }
    }
  }

  # Aggregate summaries
  baseline_year_summaries <- list(
    allocation               = aggregate_year_allocation(baseline_result, year),
    employment               = aggregate_year_employment(baseline_result, year),
    fiscal_cost              = aggregate_year_fiscal_cost(baseline_result, year),
    median_income_thresholds = tibble(
      year = year,
      family_size_1 = median_income_lookup['1'],
      family_size_2 = median_income_lookup['2'],
      family_size_3 = median_income_lookup['3'],
      family_size_4 = median_income_lookup['4'],
      family_size_5_plus = median_income_lookup['5']
    )
  )
  accumulate(baseline_id, baseline_year_summaries)

  sim_ctx$baseline_results[[as.character(year)]] <- NULL
  if (baseline_result$converged) {
    sim_ctx$baseline_results[[as.character(year)]] <- baseline_result
  }

  # Baseline net-income matrix at baseline prices (used by distributional EV)
  runs_distributional <- vapply(counterfactual_ids, function(id) {
    isTRUE(sim_ctx$years_to_run[which(counterfactual_infos[[id]]$phase_in >= 1.0)[1]] == year)
  }, logical(1))
  baseline_pc_list <- if (baseline_result$converged && any(runs_distributional)) {
    compute_household_components(baseline_result, load_scenario_policies(baseline_info, credit_params),
                                 baseline_result$prices, year, demand_params, supply_params$cpi_factor,
                                 net_income_only = TRUE)
  }

  #---------------------
  # Run counterfactuals
  #---------------------

  for (scenario_id in counterfactual_ids) {
    {
      cat('\n  --- Counterfactual:', scenario_id, '---\n')

      scenario_info <- sim_ctx$counterfactual_infos[[scenario_id]]
      policies <- load_scenario_policies(scenario_info, credit_params)
      first_year <- min(sim_ctx$years_to_run)
      is_first_year <- (year == first_year)

      # Distributional impact runs at first year of full phase-in (or year 1 if no phase-in)
      dist_idx <- which(scenario_info$phase_in >= 1.0)[1]
      distributional_year <- sim_ctx$years_to_run[dist_idx]
      is_distributional_year <- (year == distributional_year)

      run_fiscal_npv <- exists('fiscal_npv') && fiscal_npv
      baseline_year_result <- sim_ctx$baseline_results[[as.character(year)]]

      # Run full equilibrium for counterfactual
      initial_prices_cf <- sim_ctx$prev_counterfactual_prices[[scenario_id]]
      if (baseline_result$converged &&
          !is.null(baseline_result$prices) &&
          isTRUE(all.equal(initial_prices_cf, INITIAL_PRICES))) {
        # Warm-start counterfactual from baseline equilibrium in the same year
        initial_prices_cf <- baseline_result$prices
      }

      result <- run_scenario(
        scenario_info      = scenario_info,
        supply_params      = supply_params,
        demand_params      = demand_params,
        parent_units_list  = parent_units_list,
        year               = year,
        initial_prices     = initial_prices_cf,
        n_draws_per_record = n_draws_per_record,
        year_seed          = year_seed,
        macro_projections  = sim_ctx$macro_projections,
        target_employment_rates = target_emp_rates,
        baseline_employment_shifts = baseline_result$employment_shifts,
        credit_params      = credit_params,
        solved_prices      = if (baseline_result$converged && has_baseline_policies(scenario_info, baseline_info)) baseline_result$prices
      )

      # Update warm start for next year
      if (result$converged) {
        sim_ctx$prev_counterfactual_prices[[scenario_id]] <- result$prices
      }

      # Scenario's rules at baseline prices, on one copy of each household.
      # Shared by the mechanical, distributional and poverty accounting, and
      # built after the solve so it is not held in memory during it. Rationed
      # policy: needs the policy run's offer draws, so a converged policy run
      rationed <- !is.null(policies$demand_policy$rationing)
      mech_pc_list <- if (baseline_result$converged && (result$converged || !rationed)) {
        compute_household_components(baseline_result, policies, baseline_result$prices,
                                     year, demand_params, supply_params$cpi_factor,
                                     policy_result = if (rationed) result)
      }

      # MECHANICAL effect (policy cost with no behavioral response)
      if (!is.null(mech_pc_list)) {
        # Compute employer subsidy rate for mechanical effect
        # Rate = L_req %*% subsidy ($/hour of care by sector)
        if (isTRUE(scenario_info$employer_subsidy_config$enabled)) {
          config <- scenario_info$employer_subsidy_config
          if (config$type == 'percentage') {
            # Percentage-based: use baseline wages to compute dollar equivalent
            dollar_equiv <- baseline_result$w * config$rate
            employer_subsidy_rate <- as.vector(supply_params$L_req %*% dollar_equiv)
          } else {
            # Dollar-based: adjust for inflation
            subsidy_base_year <- config$base_year %||% 2019
            subsidy_growth_factor <- get_hourly_wage_growth_factor(sim_ctx$macro_projections, subsidy_base_year, year)
            adjusted_subsidy <- config$subsidy * subsidy_growth_factor
            employer_subsidy_rate <- as.vector(supply_params$L_req %*% adjusted_subsidy)
          }
          # Zero out uncovered sectors
          covered <- config$covered_sectors %||% seq_along(employer_subsidy_rate)
          employer_subsidy_rate[!seq_along(employer_subsidy_rate) %in% covered] <- 0
        } else {
          employer_subsidy_rate <- c(0, 0, 0, 0)
        }

        mechanical_effect <- compute_mechanical_fiscal_effect(
          baseline_result       = baseline_result,
          mech_pc_list          = mech_pc_list,
          policy_supply_file    = scenario_info$equilibrium$policy_supply,
          year                  = year,
          employer_subsidy_rate = employer_subsidy_rate
        )

        accumulate(scenario_id, list(mechanical_fiscal = mechanical_effect))
        write_rationing_diagnostics(result, mechanical_effect, scenario_info, year)
      }

      # Aggregate scenario results
      scenario_allocation <- aggregate_year_allocation(result, year)
      scenario_employment <- aggregate_year_employment(result, year)
      scenario_fiscal <- aggregate_year_fiscal_cost(result, year)

      accumulate(scenario_id, list(
        allocation = scenario_allocation,
        employment = scenario_employment,
        fiscal_cost = scenario_fiscal
      ))

      # Compute child earnings impact (first year only, requires --fiscal-npv flag)
      if (run_fiscal_npv && is_first_year && result$converged && !is.null(baseline_year_result)) {
        child_earnings_micro <- calculate_child_earnings(
          baseline_result   = baseline_year_result,
          policy_result     = result,
          year              = year,
          tax_data_path     = sim_ctx$baseline_info$paths$`Tax-Data`,
          macro_projections = sim_ctx$macro_projections
        )

        if (nrow(child_earnings_micro) > 0) {
          child_earnings_agg <- aggregate_child_earnings(child_earnings_micro)

          accumulate(scenario_id, list(
            child_earnings_overall       = child_earnings_agg$overall,
            child_earnings_by_quintile   = child_earnings_agg$by_quintile,
            child_earnings_by_transition = child_earnings_agg$by_transition,
            child_earnings_by_age        = child_earnings_agg$by_age_group
          ))

          # Calculate fiscal NPV using raw fiscal data (not phase-in adjusted)
          baseline_fiscal <- aggregate_year_fiscal_cost(baseline_year_result, year)
          policy_fiscal <- aggregate_year_fiscal_cost(result, year)

          baseline_fiscal_by_age <- aggregate_year_fiscal_cost_by_age(baseline_year_result, year)
          policy_fiscal_by_age <- aggregate_year_fiscal_cost_by_age(result, year)

          child_fiscal_npv <- calculate_child_fiscal_npv(
            child_earnings_micro    = child_earnings_micro,
            baseline_fiscal         = baseline_fiscal,
            policy_fiscal           = policy_fiscal,
            baseline_fiscal_by_age  = baseline_fiscal_by_age,
            policy_fiscal_by_age    = policy_fiscal_by_age,
            year                    = year,
            tax_data_path           = sim_ctx$baseline_info$paths$`Tax-Data`,
            macro_projections       = sim_ctx$macro_projections,
            tax_sim_full_mtr_path   = sim_ctx$baseline_info$paths$`Tax-Simulator-Full-MTR`
          )

          accumulate(scenario_id, list(
            fiscal_npv = child_fiscal_npv$summary,
            fiscal_npv_by_quintile = child_fiscal_npv$by_quintile
          ))
        }
      }

      # Compute distributional impact (at full phase-in year)
      if (is_distributional_year && result$converged && !is.null(baseline_year_result)) {
        distributional_impact <- aggregate_year_distributional_impact(
          baseline_result    = baseline_year_result,
          policy_result      = result,
          policies           = policies,
          year               = year,
          population_agi_stats = population_agi_stats,
          mech_pc_list       = mech_pc_list,
          baseline_pc_list   = baseline_pc_list,
          demand_params      = demand_params,
          cpi_growth_factor  = supply_params$cpi_factor
        )

        # Deflate dollar amounts to year-1 dollars using CPI-U
        if (distributional_year != first_year) {
          cpi_deflator <- get_cpi_growth_factor(sim_ctx$macro_projections, first_year, distributional_year)
          distributional_impact <- distributional_impact %>%
            mutate(
              avg_baseline_net_income = avg_baseline_net_income / cpi_deflator,
              avg_mechanical_income_change = avg_mechanical_income_change / cpi_deflator,
              avg_welfare_income_change = avg_welfare_income_change / cpi_deflator,
              avg_total_income_change = avg_total_income_change / cpi_deflator
            )
        }

        accumulate(scenario_id, list(distributional = distributional_impact))
      }

      # Compute poverty impact (first year only)
      if (is_first_year && result$converged && !is.null(baseline_year_result)) {
        if (!is.null(aged_spm) && !is.null(sim_ctx$sim_base_hh$pu_spm_xwalk)) {
          poverty_impact <- aggregate_year_poverty_impact(
            baseline_result        = baseline_year_result,
            policy_result          = result,
            mech_pc_list           = mech_pc_list,
            year                   = year,
            aged_spm               = aged_spm,
            pu_spm_xwalk           = sim_ctx$sim_base_hh$pu_spm_xwalk,
            spm_parent_earnings    = aged_spm_parent_earnings
          )

          if (nrow(poverty_impact) > 0) {
            accumulate(scenario_id, list(poverty = poverty_impact))
          }
        }
      }

      if (result$converged && !is.null(baseline_year_result)) {
        write_price_deltas(
          baseline_result = baseline_year_result,
          result          = result,
          year            = year,
          scenario_info   = scenario_info
        )
      }

      # Free this counterfactual's budget matrices before the next solve
      rm(mech_pc_list)
    }
  }
  rm(baseline_pc_list)

  return(sim_ctx)
}



age_microdata_to_year <- function(exogenous_hh, macro_projections, target_year, acs_base_year) {

  #----------------------------------------------------------------------------
  # Age exogenous household microdata from base year to target year by
  # applying demographic and economic growth factors.
  #
  # Params:
  #   - exogenous_hh (list): household microdata tables from base year
  #   - macro_projections (df): macro projections for growth factors
  #   - target_year (int): year to age data to
  #   - acs_base_year (int): ACS base year of the microdata
  #
  # Returns: (list) household microdata tables aged to target year
  #----------------------------------------------------------------------------

  # Apply demographic and economic aging
  aged_hh <- exogenous_hh %>%
    age_demographics(macro_projections, target_year, acs_base_year) %>%
    age_economics(macro_projections, target_year, acs_base_year)

  return(aged_hh)
}



age_demographics <- function(processed_acs, macro_projections, target_year, acs_base_year) {

  #----------------------------------------------------------------------------
  # Apply demographic growth factors to microdata weights for a given target
  # year. Adjusts household, person, parent unit, child, and tax unit weights
  # based on projected population changes by age and marital status.
  #
  # Params:
  #   - processed_acs (list): processed ACS microdata tables
  #   - macro_projections (df): macro projections with demographic columns
  #   - target_year (int): year to project weights to
  #   - acs_base_year (int): ACS base year of the microdata
  #
  # Returns: (list) microdata tables with updated weights
  #----------------------------------------------------------------------------

  # Skip base year
  if (target_year <= acs_base_year) {
    return(processed_acs)
  }

  # Extract and process demographic projections
  demog <- macro_projections %>%
    select(year, contains('married_')) %>%
    pivot_longer(
      cols      = -year,
      names_sep = '_',
      names_to  = c('married', 'age'),
      values_to = 'n'
    ) %>%
    mutate(
      married = as.integer(married == 'married'),
      age     = as.integer(age)
    ) %>%
    group_by(year, married, age) %>%
    summarise(n = sum(n), .groups = 'drop')

  # Calculate demographic growth factors for this year
  growth_factors <- demog %>%
    filter(year %in% c(acs_base_year, target_year)) %>%
    mutate(year = if_else(year == target_year, 'target', 'base')) %>%
    pivot_wider(
      names_from  = year,
      values_from = n
    ) %>%
    mutate(growth_factor = target / base) %>%

    # Give under-16 married records population average
    filter(age > 15 | married == 0) %>%
    bind_rows(
      (.) %>%
        summarise(growth_factor = weighted.mean(growth_factor, base)) %>%
        expand_grid(age = 0:15, married = 1)
    ) %>%
    select(age, married, growth_factor)

  # Attach factors to all household members
  person_growth_factors = processed_acs$household_members %>%
    left_join(growth_factors, by = c('age', 'married')) %>%
    select(ends_with('_id'), growth_factor)

  # Aggregate over households and tax units
  hh_growth_factors = person_growth_factors %>%
    group_by(hh_id) %>%
    summarise(growth_factor = mean(growth_factor))
  tax_unit_growth_factors = person_growth_factors %>%
    group_by(tax_unit_id) %>%
    summarise(growth_factor = mean(growth_factor))

  # Apply growth factors to households
  processed_acs$households <- processed_acs$households %>%
    left_join(hh_growth_factors, by = 'hh_id') %>%
    mutate(hh_weight = hh_weight * growth_factor) %>%
    select(-growth_factor)

  # Apply growth factors to household_members
  processed_acs$household_members <- processed_acs$household_members %>%
    mutate(per_weight = per_weight * person_growth_factors$growth_factor)

  # Apply person-specific growth factors to parent_units
  processed_acs$parent_units <- processed_acs$parent_units %>%
    left_join(
      person_growth_factors %>%
        filter(!is.na(hhm_id)) %>%
        select(hh_id, hhm_id1 = hhm_id, growth_factor1 = growth_factor),
      by = c('hh_id', 'hhm_id1')
    ) %>%
    left_join(
      person_growth_factors %>%
        filter(!is.na(hhm_id)) %>%
        select(hh_id, hhm_id2 = hhm_id, growth_factor2 = growth_factor),
      by = c('hh_id', 'hhm_id2')
    ) %>%
    mutate(
      per_weight1 = per_weight1 * growth_factor1,
      per_weight2 = per_weight2 * growth_factor2
    ) %>%
    select(-starts_with('growth_factor'))

  # Apply growth factors to children
  processed_acs$children <- processed_acs$children %>%
    left_join(
      person_growth_factors %>%
        filter(!is.na(child_id)) %>%
        select(hh_id, child_id, growth_factor),
      by = c('hh_id', 'child_id')
    ) %>%
    mutate(child_weight = child_weight * growth_factor) %>%
    select(-growth_factor)

  # Apply growth factors to tax_units
  processed_acs$tax_units <- processed_acs$tax_units %>%
    left_join(tax_unit_growth_factors, by = 'tax_unit_id') %>%
    mutate(tax_unit_weight = tax_unit_weight * growth_factor) %>%
    select(-growth_factor)

  return(processed_acs)
}



age_economics <- function(processed_acs, macro_projections, target_year, acs_base_year) {

  #----------------------------------------------------------------------------
  # Ages parents' earnings by hourly wage growth. Incomes and taxes are not
  # aged here: the tax shells carry them for each year.
  #
  # Params:
  #   - processed_acs (list): processed ACS microdata tables
  #   - macro_projections (df): macro projections with wage data
  #   - target_year (int): year to project income/earnings to
  #   - acs_base_year (int): ACS base year of the microdata
  #
  # Returns: (list) microdata tables with updated earnings
  #----------------------------------------------------------------------------

  # Skip base year
  if (target_year <= acs_base_year) {
    return(processed_acs)
  }

  hourly_wage_growth <- get_hourly_wage_growth_factor(macro_projections, acs_base_year, target_year)

  processed_acs$parent_units <- processed_acs$parent_units %>%
    mutate(across(c(earnings1, earnings2, hourly_earnings1, hourly_earnings2), ~ .x * hourly_wage_growth))

  return(processed_acs)
}



age_spm_units <- function(spm_units, macro_projections, target_year, acs_base_year) {

  #----------------------------------------------------------------------------
  # Age SPM unit data by applying growth factors: GDP per capita for resources
  # and expenses, CPI for thresholds, and hourly wage growth for earnings.
  #
  # Params:
  #   - spm_units (df): SPM unit data with resources, thresholds, expenses
  #   - macro_projections (df): macro projections for growth factors
  #   - target_year (int): year to age data to
  #   - acs_base_year (int): ACS base year of the microdata
  #
  # Returns: (df) tibble of aged SPM units with updated monetary values
  #----------------------------------------------------------------------------

  # No aging needed for base year
  if (target_year <= acs_base_year) {
    return(spm_units)
  }

  # Get growth factors
  income_growth <- get_gdp_per_capita_growth_factor(macro_projections, acs_base_year, target_year)
  hourly_wage_growth <- get_hourly_wage_growth_factor(macro_projections, acs_base_year, target_year)
  cpi_growth <- get_cpi_growth_factor(macro_projections, acs_base_year, target_year)

  # Age monetary values
  spm_units %>%
    mutate(
      # Resources scale with nominal GDP per capita
      spm_resources = spm_resources * income_growth,

      # Threshold scales with CPI (poverty line tracks inflation)
      spm_threshold = spm_threshold * cpi_growth,

      # Expense amounts scale with nominal GDP per capita
      spm_childcare_exp = spm_childcare_exp * income_growth,
      spm_work_exp = spm_work_exp * income_growth,
      spm_capped_exp = spm_capped_exp * income_growth,

      # Scale the expense cap reference by hourly wage growth (pure wage variable)
      min_adult_earnings = min_adult_earnings * hourly_wage_growth,

      # Recompute baseline poverty status
      is_poor_baseline = (spm_resources < spm_threshold)
    )
}



age_spm_parent_earnings <- function(spm_parent_earnings, macro_projections, target_year, acs_base_year) {

  #----------------------------------------------------------------------------
  # Age SPM parent earnings by applying hourly wage growth factor from base
  # year to target year.
  #
  # Params:
  #   - spm_parent_earnings (df): SPM parent earnings with baseline_earnings col
  #   - macro_projections (df): macro projections for wage growth
  #   - target_year (int): year to age earnings to
  #   - acs_base_year (int): ACS base year of the microdata
  #
  # Returns: (df) tibble with aged baseline_earnings column
  #----------------------------------------------------------------------------

  if (is.null(spm_parent_earnings) || nrow(spm_parent_earnings) == 0) {
    return(spm_parent_earnings)
  }

  # No aging needed for base year
  if (target_year <= acs_base_year) {
    return(spm_parent_earnings)
  }

  # Get hourly wage growth factor and scale earnings
  hourly_wage_growth <- get_hourly_wage_growth_factor(macro_projections, acs_base_year, target_year)

  spm_parent_earnings %>%
    mutate(baseline_earnings = baseline_earnings * hourly_wage_growth)
}



compute_baseline_employment_rates <- function(parent_units_list) {

  #----------------------------------------------------------------------------
  # Compute weighted baseline employment rates by demographic group from
  # random forest employment probabilities. Groups are sex x age bin
  # combinations (e.g., F_u25, M_35_45).
  #
  # Params:
  #   - parent_units_list (list): named list of parent unit dataframes by type
  #
  # Returns: (num vec) named numeric vector of employment rates per
  #   sex x age bin group, with zeros for missing groups
  #----------------------------------------------------------------------------


  # Combine all parent units
  all_pu <- bind_rows(lapply(names(parent_units_list), function(nm) {
    df <- parent_units_list[[nm]]
    if (is.null(df) || nrow(df) == 0) return(NULL)
    df %>%
      select(pc_group, per_weight1, per_weight2, primary_caregiver, p_employment.pt, p_employment.ft, any_of('per_weight_pc')) %>%
      mutate(pu_type = nm)
  }))

  if (is.null(all_pu) || nrow(all_pu) == 0) {
    warning('compute_baseline_employment_rates: no parent units found')
    return(setNames(rep(0, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS))
  }

  # Compute employment probability = pt + ft for each unit
  # Use primary caregiver weight (per_weight1 if PC is parent 1, per_weight2 if PC is parent 2)
  all_pu <- all_pu %>%
    mutate(emp_prob = replace_na(p_employment.pt, 0) + replace_na(p_employment.ft, 0))

  if ('per_weight_pc' %in% names(all_pu)) {
    all_pu <- all_pu %>%
      mutate(weight = if_else(
        !is.na(per_weight_pc),
        replace_na(per_weight_pc, 0),
        if_else(primary_caregiver == 1, replace_na(per_weight1, 0), replace_na(per_weight2, 0))
      ))
  } else {
    all_pu <- all_pu %>%
      mutate(weight = if_else(primary_caregiver == 1, replace_na(per_weight1, 0), replace_na(per_weight2, 0)))
  }

  # Compute weighted employment rate by group
  rates <- all_pu %>%
    group_by(pc_group) %>%
    summarise(
      emp_rate = sum(emp_prob * weight) / sum(weight),
      .groups = 'drop'
    )

  # Convert to named vector with all groups (missing groups get 0)
  result <- setNames(rep(0, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS)
  for (i in seq_len(nrow(rates))) {
    g <- rates$pc_group[i]
    if (g %in% EMPLOYMENT_TARGETING_GROUPS) {
      result[g] <- rates$emp_rate[i]
    }
  }

  return(result)
}



