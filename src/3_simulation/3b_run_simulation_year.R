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
    # Uses <<- to modify the parent environment sim_ctx in place.
    #
    # Params:
    #   - scenario_id (chr): scenario identifier (e.g., 'baseline')
    #   - summaries (list): named list of summary tibbles to accumulate
    #
    # Returns: nothing (side effects only)
    #--------------------------------------------------------------------------

    for (field in names(summaries)) {
      sim_ctx$summary_accumulators[[scenario_id]][[field]] <<- bind_rows(
        sim_ctx$summary_accumulators[[scenario_id]][[field]],
        summaries[[field]]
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
    # Group targets: the data year's base rate of each group (computed once,
    # on un-aged weights, in initialize_simulation()) times the projected
    # growth of the group's employment rate from the data year to this year
    demand_base_year <- as.integer(sim_ctx$base_demand_params$calibration_year %||% 2019)
    if (is.null(sim_ctx$base_employment_rates)) {
      stop('Employment targeting is on but the simulation context holds no base employment rates. ',
           'initialize_simulation() computes them; rerun from the start.')
    }

    target_emp_rates <- get_employment_targets(
      base_employment_rates = sim_ctx$base_employment_rates,
      macro_projections     = sim_ctx$macro_projections,
      base_year             = demand_base_year,
      year                  = year
    )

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

  # --expected-only: no choice draws; probability-linear outputs only (3e)
  run_expected_only <- exists('expected_only') && isTRUE(expected_only)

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
      target_employment_rates = target_emp_rates
    )

    # Port the source run's baseline outputs (record-level parent units,
    # solver diagnostics, supply and targeting files) so this interface is
    # self-contained and can serve as a future -b source
    port_baseline_interface_files(baseline_interface, year,
                                  baseline_info$paths$output)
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
      credit_params      = credit_params,
      expected_only      = run_expected_only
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

  # Only this year's baseline is read (by its counterfactuals below). Earlier
  # years' results, each with one row per household and draw, were kept in
  # sim_ctx until the end of the run: about 3 GB per year at full sample
  sim_ctx$baseline_results <- list()
  if (baseline_result$converged) {
    sim_ctx$baseline_results[[as.character(year)]] <- baseline_result
  }

  # Baseline net-income matrix at baseline prices (used by distributional EV)
  runs_distributional <- vapply(counterfactual_ids, function(id) {
    isTRUE(sim_ctx$years_to_run[which(counterfactual_infos[[id]]$phase_in >= 1.0)[1]] == year)
  }, logical(1))
  baseline_pc_list <- if (baseline_result$converged && any(runs_distributional) && !run_expected_only) {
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
      # A run that ends before full phase-in has no such year (NA): no
      # distributional table, as in any other year
      is_distributional_year <- isTRUE(year == distributional_year)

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
        solved_prices      = if (baseline_result$converged && has_baseline_policies(scenario_info, baseline_info)) baseline_result$prices,
        expected_only      = run_expected_only
      )

      # Update warm start for next year
      if (result$converged) {
        sim_ctx$prev_counterfactual_prices[[scenario_id]] <- result$prices
      }

      # Scenario's rules at baseline prices, on one copy of each household.
      # Shared by the mechanical, distributional and poverty accounting, and
      # built after the solve so it is not held in memory during it
      mech_pc_list <- if (baseline_result$converged) {
        compute_household_components(baseline_result, policies, baseline_result$prices,
                                     year, demand_params, supply_params$cpi_factor)
      }

      # MECHANICAL effect (policy cost with no behavioral response)
      if (baseline_result$converged) {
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

      # Distributional and poverty tables are nonlinear in the choice: not
      # available without draws
      if (run_expected_only && is_first_year) {
        cat('  --expected-only: skipping distributional and poverty impact (need choice draws)\n')
      }

      # Compute distributional impact (at full phase-in year)
      if (is_distributional_year && result$converged && !is.null(baseline_year_result) && !run_expected_only) {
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
      if (is_first_year && result$converged && !is.null(baseline_year_result) && !run_expected_only) {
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



age_microdata_to_year <- function(exogenous_hh, macro_projections, target_year, acs_base_year,
                                  family_weights_follow_children = TRUE) {

  #----------------------------------------------------------------------------
  # Age exogenous household microdata from base year to target year by
  # applying demographic and economic growth factors.
  #
  # Params:
  #   - exogenous_hh (list): household microdata tables from base year
  #   - macro_projections (df): macro projections for growth factors
  #   - target_year (int): year to age data to
  #   - acs_base_year (int): ACS base year of the microdata
  #   - family_weights_follow_children (lgl): see age_demographics()
  #
  # Returns: (list) household microdata tables aged to target year
  #----------------------------------------------------------------------------

  # Apply demographic and economic aging
  aged_hh <- exogenous_hh %>%
    age_demographics(macro_projections, target_year, acs_base_year,
                     family_weights_follow_children = family_weights_follow_children) %>%
    age_economics(macro_projections, target_year, acs_base_year)

  return(aged_hh)
}



age_demographics <- function(processed_acs, macro_projections, target_year, acs_base_year,
                             family_weights_follow_children = TRUE) {

  #----------------------------------------------------------------------------
  # Apply demographic growth factors to microdata weights for a given target
  # year. Adjusts household, person, parent unit, child, and tax unit weights
  # based on projected population changes by age and marital status.
  #
  # Families with a child under 5 follow their children (Dec 25, 2026). Each
  # person's weight grows with the projected population of that person's age
  # and marital status. For the parents (or the caregiver) of a parent unit
  # with at least one child under 5 that rule let the number of such families
  # drift away from the number of young children: the projections have fewer
  # children under 5 and more adults of parenting age, and nothing in them
  # ties the two. Aged from 2019 to 2024 the old rule gave 8% too many such
  # families while the children were right to 0.3%. So the weights that
  # stand for such a family (per_weight1, per_weight2 in parent_units, from
  # which prepare_parent_units() builds per_weight_pc, per_weight_pair and
  # the pair-row weights) are aged with ONE factor, the family's: the mean of
  # its under-5 children's growth factors, weighted by their base-year child
  # weights. A family's weight then moves exactly with its children's, and
  # weighted counts of families and of children under 5 move together. The
  # same factor replaces the parents' own in the person table, so the
  # household-member, household and tax-unit weights of these families are
  # aged consistently (a person who is a parent in two such units gets the
  # mean of the two; each unit's own weights get that unit's factor).
  # Children's weights, and people and units with no child under 5, keep the
  # age x marital-status rule. Consequence: aged totals of ADULTS by age and
  # marital status no longer equal the projections for parents of young
  # children; nothing in the simulation uses those totals.
  #
  # Params:
  #   - processed_acs (list): processed ACS microdata tables
  #   - macro_projections (df): macro projections with demographic columns
  #   - target_year (int): year to project weights to
  #   - acs_base_year (int): ACS base year of the microdata
  #   - family_weights_follow_children (lgl): TRUE (default) = the rule above;
  #       FALSE = the rule before Dec 25, 2026 (every person by own age and
  #       marital status), kept for backtests and comparisons only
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

  # Families with a child under 5: one factor per parent unit, the weighted
  # mean of its under-5 children's factors (base-year child weights)
  family_factors <- NULL
  if (family_weights_follow_children) {
    family_factors <- processed_acs$children %>%
      filter(age < 5) %>%
      left_join(
        person_growth_factors %>%
          filter(!is.na(child_id)) %>%
          select(hh_id, child_id, child_factor = growth_factor),
        by = c('hh_id', 'child_id')
      ) %>%
      group_by(hh_id, parent_unit_id) %>%
      summarise(
        family_factor = if (sum(child_weight) > 0) sum(child_weight * child_factor) / sum(child_weight) else mean(child_factor),
        .groups = 'drop'
      )
    stopifnot(!anyNA(family_factors$family_factor))

    # The parents (or caregiver) of these units take the family factor in the
    # person table too, so household and tax-unit weights follow
    parent_family_factors <- processed_acs$parent_units %>%
      distinct(hh_id, parent_unit_id, hhm_id1, hhm_id2) %>%
      inner_join(family_factors, by = c('hh_id', 'parent_unit_id')) %>%
      pivot_longer(cols = c(hhm_id1, hhm_id2), names_to = NULL, values_to = 'hhm_id') %>%
      filter(!is.na(hhm_id)) %>%
      group_by(hh_id, hhm_id) %>%
      summarise(family_factor = mean(family_factor), .groups = 'drop')

    n_persons <- nrow(person_growth_factors)
    person_growth_factors <- person_growth_factors %>%
      left_join(parent_family_factors, by = c('hh_id', 'hhm_id')) %>%
      mutate(growth_factor = coalesce(family_factor, growth_factor)) %>%
      select(-family_factor)
    stopifnot(nrow(person_growth_factors) == n_persons)
  }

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
  base_parent_weights <- processed_acs$parent_units[c('per_weight1', 'per_weight2')]
  n_parent_unit_rows <- nrow(processed_acs$parent_units)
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

  # Units with a child under 5: both weights grow with the unit's own family
  # factor (overrides the person factors applied above, which differ from it
  # only for a person who is a parent in two such units)
  if (!is.null(family_factors)) {
    processed_acs$parent_units <- processed_acs$parent_units %>%
      left_join(family_factors, by = c('hh_id', 'parent_unit_id')) %>%
      mutate(
        per_weight1 = if_else(is.na(family_factor), per_weight1, base_parent_weights$per_weight1 * family_factor),
        per_weight2 = if_else(is.na(family_factor), per_weight2, base_parent_weights$per_weight2 * family_factor)
      ) %>%
      select(-family_factor)
  }
  stopifnot(nrow(processed_acs$parent_units) == n_parent_unit_rows)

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
