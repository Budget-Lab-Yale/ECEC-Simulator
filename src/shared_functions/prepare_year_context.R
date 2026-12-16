prepare_year_context <- function(sim_base_hh, macro_projections, base_supply_params,
                                  base_demand_params, cached_price_wedge,
                                  year, aging_base_year, seed_offset, tax_shell_id = NULL) {

  #----------------------------------------------------------------------------
  # Prepares all year-level data: age microdata, growth factors, taxes,
  # parent units, simulation variables. Shared by 3b and slurm year handlers.
  #
  # Params:
  #   - sim_base_hh (list): Base household data from initialization
  #   - macro_projections (df): Macro projection table
  #   - base_supply_params (list): Base supply-side parameters
  #   - base_demand_params (list): Base demand-side parameters
  #   - cached_price_wedge (df): Pre-computed price wedge cache
  #   - year (int): Simulation year
  #   - aging_base_year (int): Base year for aging microdata
  #   - seed_offset (int): Seed offset for random number generation
  #   - tax_shell_id (chr): Tax shells the run was set up with; NULL = unchecked
  #
  # Returns: (list) supply_params, demand_params, parent_units_list,
  #   credit_params, population_agi_stats, aged_spm, aged_spm_parent_earnings,
  #   median_income_lookup, year_seed
  #----------------------------------------------------------------------------

  get_chained_cpi_growth_factor <- function(macro_projections, base_year, target_year) {

    #--------------------------------------------------------------------------
    # Computes chained CPI-U growth factor between two years.
    # Tries ccpiu_irs first, falls back to ccpiu column.
    #
    # Params:
    #   - macro_projections (df): Macro projection table
    #   - base_year (int): Base year
    #   - target_year (int): Target year
    #
    # Returns: (dbl) Chained CPI growth factor
    #--------------------------------------------------------------------------

    if (target_year <= base_year) return(1.0)

    candidate_cols <- c('ccpiu_irs', 'ccpiu')
    col <- candidate_cols[candidate_cols %in% names(macro_projections)][1]

    if (is.na(col) || is.null(col)) {
      stop('get_chained_cpi_growth_factor: no chained CPI column found. Expected one of: ',
           paste(candidate_cols, collapse = ', '))
    }

    get_macro_ratio(macro_projections, base_year, target_year, col, 'get_chained_cpi_growth_factor')
  }

  # Age data
  aged_hh <- age_microdata_to_year(sim_base_hh, macro_projections, year, aging_base_year)

  aged_spm <- NULL
  aged_spm_parent_earnings <- NULL
  if (!is.null(sim_base_hh$spm_units)) {
    aged_spm <- age_spm_units(
      sim_base_hh$spm_units, macro_projections, year, aging_base_year
    )
    if (!is.null(sim_base_hh$spm_parent_earnings)) {
      aged_spm_parent_earnings <- age_spm_parent_earnings(
        sim_base_hh$spm_parent_earnings, macro_projections, year, aging_base_year
      )
    }
  }

  # Supply params with growth factors. Factors run from the model base year
  # (the ACS year, aging_base_year) to the simulation year; the '_2019' in
  # variable and column names below means 'from the base year'.
  supply_params <- base_supply_params
  supply_params$nominal_wage_factor <- get_hourly_wage_growth_factor(macro_projections, aging_base_year, year)
  supply_params$cpi_factor <- get_cpi_growth_factor(macro_projections, aging_base_year, year)
  if (!is.null(base_supply_params$wage_path)) {
    # State wage path 2019-relative -- rebase to model base year (2024 runs)
    supply_params$w <- base_supply_params$w *
      get_state_supply_year_factors(base_supply_params$wage_path, year) /
      get_state_supply_year_factors(base_supply_params$wage_path, aging_base_year)
  }
  cpi_chain_factor_2019 <- get_chained_cpi_growth_factor(macro_projections, aging_base_year, year)

  # -- Assertions: growth factors are economically plausible ----
  # CPI and wages grow over time. If these are <= 1.0 for years after the
  # base year, either the wrong base year was passed, or macro_projections
  # has bad data. (Deflation is theoretically possible but hasn't happened
  # in the US since the Great Depression — if these fire, it's almost
  # certainly a bug.)
  if (year > aging_base_year) {
    stopifnot(supply_params$cpi_factor > 1.0)
    stopifnot(supply_params$nominal_wage_factor > 1.0)
  }
  # Growth factors should be reasonable magnitude (not 0.5, not 10x)
  if (year <= 2035) {
    stopifnot(supply_params$cpi_factor < 3.0)
    stopifnot(supply_params$nominal_wage_factor < 3.0)
  }
  cpi_chain_factor_2026 <- get_chained_cpi_growth_factor(macro_projections, aging_base_year, 2026)

  # Nominal wage growth factors for wage-indexed transfer/UBI policies
  # (same gdp_wages / agg_hours_index series that updates care worker wages)
  wage_growth_factor_2019 <- supply_params$nominal_wage_factor
  wage_growth_factor_2026 <- get_hourly_wage_growth_factor(macro_projections, aging_base_year, 2026)

  demand_params <- base_demand_params

  # Precalculated taxes, credit law, population AGI statistics
  shell_dir  <- get_tax_shell_dir(aging_base_year)
  if (!is.null(tax_shell_id) && read_shell_manifest(shell_dir)$shell_id != tax_shell_id) {
    stop('The tax shells in ', shell_dir, ' changed since this run was set up (', tax_shell_id, ' then). Start a new run.')
  }
  tax_shells <- load_tax_shells(shell_dir, year)
  credit_params <- tax_shells$credit_params
  # Reforms stated in 2026 dollars grow with chained CPI after 2026
  credit_params$inflation_2026 <- max(cpi_chain_factor_2019 / cpi_chain_factor_2026, 1)

  # Prepare parent units
  prepared <- prepare_parent_units(
    parent_units       = aged_hh$parent_units,
    children           = aged_hh$children,
    households         = aged_hh$households,
    tax_shells         = tax_shells,
    cached_price_wedge = cached_price_wedge
  )

  parent_units_list <- prepared[PARENT_UNIT_NAMES]

  # Constant wedges valid in small groups; check keyed cache agreement.
  validate_prepared_price_wedges(parent_units_list, cached_price_wedge)

  # Parent units must be covered by the calibrated alpha row_ids. When the
  # simulation sample is smaller than the calibration sample (sim_sample <
  # calib_sample), parent_units is a strict subset of the calibrated units,
  # so pu_df may have fewer rows than row_ids -- allow that. The keyed alpha
  # match in run_scenario (match_alpha_to_parent_units) loudly errors on any
  # parent unit lacking a matching alpha row, so a silent mismatch cannot
  # occur; here we only guard against aging creating MORE rows than exist in
  # the calibrated alpha.
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    pu_name <- PARENT_UNIT_NAMES[i]
    pu_df <- parent_units_list[[pu_name]]
    if (!is.null(pu_df) && nrow(pu_df) > 0 && !is.null(demand_params[[pu_name]]$row_ids)) {
      stopifnot(nrow(pu_df) <= nrow(demand_params[[pu_name]]$row_ids))
    }
  }

  # Median income thresholds
  # -- Inlined: compute_median_income_by_family_size() ---
  # Demand-policy income tests divide unit AGI by this median (Harris,
  # 2026-12-10, MAGI median of 2026-12-08 reverted). Median AGI of 4-person
  # filers over all returns, from the tax shells' population_agi_stats.csv
  median_income_lookup <- {
    adjustment_factors <- c('1' = 0.52, '2' = 0.68, '3' = 0.84, '4' = 1.00, '5' = 1.16)

    baseline_median <- tax_shells$agi_stats$median_agi_4
    if (!is.finite(baseline_median) || baseline_median <= 0) {
      stop('Median AGI of 4-person filers missing or invalid (', format(baseline_median),
           ') in population_agi_stats.csv: ', shell_dir)
    }
    cat(sprintf('  Median income: 4-person filer AGI, all returns $%s\n',
                format(round(baseline_median), big.mark = ',')))

    baseline_median * adjustment_factors
  }

  cat('  Median income thresholds (by family size):\n')
  cat(sprintf('    1-person: $%s | 2-person: $%s | 3-person: $%s | 4-person: $%s | 5+-person: $%s\n',
              format(round(median_income_lookup['1']), big.mark = ','),
              format(round(median_income_lookup['2']), big.mark = ','),
              format(round(median_income_lookup['3']), big.mark = ','),
              format(round(median_income_lookup['4']), big.mark = ','),
              format(round(median_income_lookup['5']), big.mark = ',')))

  # Add simulation context variables
  parent_units_list <- add_simulation_variables(
    parent_units_list,
    median_income_lookup,
    cpi_factor_2019 = supply_params$cpi_factor,
    cpi_chain_factor_2019 = cpi_chain_factor_2019,
    cpi_chain_factor_2026 = cpi_chain_factor_2026,
    wage_growth_factor_2019 = wage_growth_factor_2019,
    wage_growth_factor_2026 = wage_growth_factor_2026
  )

  year_seed <- year * 1000 + seed_offset

  list(
    supply_params            = supply_params,
    demand_params            = demand_params,
    parent_units_list        = parent_units_list,
    credit_params            = credit_params,
    population_agi_stats     = tax_shells$agi_stats,
    aged_spm                 = aged_spm,
    aged_spm_parent_earnings = aged_spm_parent_earnings,
    median_income_lookup     = median_income_lookup,
    year_seed                = year_seed,
    cpi_chain_factor_2019    = cpi_chain_factor_2019,
    cpi_chain_factor_2026    = cpi_chain_factor_2026,
    wage_growth_factor_2019  = wage_growth_factor_2019,
    wage_growth_factor_2026  = wage_growth_factor_2026
  )
}



validate_prepared_price_wedges <- function(parent_units_list, cached_price_wedge) {

  # Check prepared wedges against cache; permit identical household values.
  # Params:
  #   - parent_units_list (list): Prepared parent-unit groups
  #   - cached_price_wedge (df or NULL): Keyed cache, NULL when disabled
  # Returns: (logical) TRUE invisibly; stops on invalid values or join
  keys <- c('hh_id', 'parent_unit_id')
  cols <- paste0('price_wedge.', c('center_low', 'center_high', 'home'))
  if (!is.null(cached_price_wedge)) {
    if (!all(c(keys, cols) %in% names(cached_price_wedge))) {
      stop('Price wedge cache lacks keys or required columns. Rebuild the cache.')
    }
    if (anyDuplicated(cached_price_wedge[keys])) {
      stop('Price wedge cache has duplicate parent-unit keys. Rebuild the cache.')
    }
    if ('price_wedge.other_paid' %in% names(cached_price_wedge)) {
      cols <- c(cols, 'price_wedge.other_paid')
    }
  }
  for (pu_name in names(parent_units_list)) {
    x <- parent_units_list[[pu_name]]
    if (is.null(x) || !nrow(x)) next
    if (!all(c(keys, cols) %in% names(x))) {
      stop('Prepared price wedges lack keys or required columns: ', pu_name,
           '. Check parent-unit preparation.')
    }
    for (nm in cols) {
      if (!is.numeric(x[[nm]]) || any(!is.finite(x[[nm]]) | x[[nm]] <= 0)) {
        stop('Prepared price wedge must be finite and positive: ', pu_name, '/', nm,
             '. Check cache coverage and the parent-unit join.')
      }
    }
    if (is.null(cached_price_wedge)) {
      if (any(as.matrix(x[cols]) != 1)) {
        stop('Disabled price wedges must equal one: ', pu_name, '.')
      }
      next
    }
    if (nrow(dplyr::anti_join(x[keys], cached_price_wedge[keys], by = keys))) {
      stop('Prepared parent units missing from price wedge cache: ', pu_name,
           '. Rebuild the cache with matching household keys.')
    }
    expected <- x[keys] %>%
      dplyr::left_join(cached_price_wedge[c(keys, cols)], by = keys)
    for (nm in cols) {
      if (!isTRUE(all.equal(x[[nm]], expected[[nm]], check.attributes = FALSE))) {
        stop('Prepared price wedge differs from keyed cache: ', pu_name, '/', nm,
             '. Check the parent-unit join.')
      }
    }
  }
  invisible(TRUE)
}
