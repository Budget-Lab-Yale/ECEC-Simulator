#------------------------------------------------------------------------------
# compute_price_wedge_cache.R
#
# Computes price heterogeneity (price_wedge) cache for all parent units.
#
# Called from: 2a (run_calibration), 3a (initialize_simulation)
#------------------------------------------------------------------------------



compute_price_wedge_cache <- function(parent_units, children, households, qrf_models,
                                      wedge_by_hours = 'off', by_hours = NULL) {

  #----------------------------------------------------------------------------
  # Computes price heterogeneity (price_wedge) cache for all parent units.
  #
  # This function draws price_wedge values ONCE at initialization, creating a cache
  # that persists across simulation years. This ensures each household has
  # a stable price_wedge that doesn't change year-to-year.
  #
  # Draws 4 separate price_wedge values:
  #   - price_wedge.center_low: for low-priced center-based care (sector 2)
  #   - price_wedge.center_high: for high-priced center-based care (sector 3)
  #   - price_wedge.home: for home-based care (sector 4; can be exactly 0)
  #   - price_wedge.other_paid: for Other Paid care (non-market sector)
  #
  # Ranks families on household income (HHINCOME), with child-weighted
  # percentile cutpoints over children under 5 (compute_income_pctiles()):
  # the income concept and rule of the NSECE training records and the
  # care-choice imputation (Harris, 2026-12-17; previously tax-unit AGI with
  # family weights).
  #
  # Params:
  #   - parent_units (tibble): base parent units (hh_id, parent_unit_id, n_parents)
  #   - children (tibble): children data with ages and child_weight
  #   - households (tibble): households data with region and income
  #   - qrf_models (list): trained wedge models from 1a (train_price_wedge_model)
  #       with center_low_price, center_high_price, home_price, other_paid_price models
  #   - wedge_by_hours (chr): 'off' (default; one wedge per family and care
  #       type, whatever the hours), 'scaled' or 'separate': also a part-time
  #       and a full-time wedge per care type, in columns
  #       price_wedge_pt.<type> and price_wedge_ft.<type>
  #       (compute_base_matrices() and compute_other_paid_cost() use them for
  #       the hours of each child's care).
  #       'scaled': the family's pooled wedge times the care type's factor
  #       for those hours (summarise_wedge_by_hours()), clipped again to the
  #       pooled wedge's bounds; a wedge of 0 stays 0.
  #       'separate': the family's drawn percentile read off the model fit on
  #       arrangements of those hours only, same bounds; an hours group below
  #       WEDGE_BY_HOURS_MIN_N arrangements or WEDGE_BY_HOURS_MIN_ESS
  #       effective sample size uses the 'scaled' wedge
  #   - by_hours (list or NULL): hours-specific factors and models from 1a
  #       (load_wedge_by_hours()); required unless wedge_by_hours is 'off'
  #
  # Returns: tibble with (hh_id, parent_unit_id, price_wedge.center_low, price_wedge.center_high, price_wedge.home, price_wedge.other_paid)
  #   and, unless wedge_by_hours is 'off', the eight hours-specific columns
  #----------------------------------------------------------------------------

  # Cached models must match the current specs: a cache trained before a
  # spec change would silently give the old wedge distribution
  for (key in names(PRICE_WEDGE_SPECS)) {
    if (!identical(qrf_models[[key]]$wedge_spec, PRICE_WEDGE_SPECS[[key]])) {
      stop('Cached price-wedge model "', key, '" does not match PRICE_WEDGE_SPECS (constants.R). ',
           'Rerun NSECE processing (1a) to retrain the price models.')
    }
  }

  if (!wedge_by_hours %in% c('off', 'scaled', 'separate')) {
    stop('compute_price_wedge_cache: wedge_by_hours must be off, scaled or separate')
  }
  if (wedge_by_hours != 'off' && is.null(by_hours)) {
    stop('compute_price_wedge_cache: wedge_by_hours = "', wedge_by_hours, '" needs the hours-specific ',
         'price-wedge file of the interface (load_wedge_by_hours()).')
  }

  # Set seed for reproducible random operations
  set.seed(random_seed_base + 2)


  # Get one row per parent unit (deduplicate from employment choice expansion)
  parent_units_unique <- parent_units %>%
    distinct(hh_id, parent_unit_id, .keep_all = TRUE)

  # Calculate mean child age per parent unit
  child_ages <- children %>%
    filter(age < 5) %>%
    group_by(hh_id, parent_unit_id) %>%
    summarise(child_age = mean(age, na.rm = TRUE), .groups = 'drop')

  # Join parent units with child ages, region and household income
  cache_df <- parent_units_unique %>%
    select(hh_id, parent_unit_id, n_parents) %>%
    left_join(child_ages, by = c('hh_id', 'parent_unit_id')) %>%
    left_join(households %>% select(hh_id, region, income), by = 'hh_id')

  # Household income percentile, child-weighted over children under 5: the
  # income concept and rule of the NSECE training records
  income_pctiles <- compute_income_pctiles(children, households %>% select(hh_id, income))

  cache_df <- cache_df %>%
    mutate(
      income_pctile = assign_income_pctile(income, income_pctiles),
      region_factor = factor(region, levels = qrf_models$center_low_price$region_levels)
    )

  n_total <- nrow(cache_df)

  # Identify complete cases for imputation
  complete_mask <- !is.na(cache_df$income_pctile) &
                   !is.na(cache_df$region_factor) &
                   !is.na(cache_df$n_parents) &
                   !is.na(cache_df$child_age)

  n_complete <- sum(complete_mask)

  # Initialize price_wedge columns with NA (will be filled for complete cases only)
  cache_df$price_wedge.center_low <- NA_real_
  cache_df$price_wedge.center_high <- NA_real_
  cache_df$price_wedge.home <- NA_real_
  cache_df$price_wedge.other_paid <- NA_real_

  if (n_complete > 0) {
    # Prepare prediction data frame for complete cases only
    pred_df <- cache_df[complete_mask, ] %>%
      select(income_pctile, region = region_factor, n_parents, child_age)

    # Draw a SINGLE random percentile for each parent unit (consistent across care types)
    # This ensures that if a family is at the 80th percentile for center prices,
    # they're also at the 80th percentile for home prices (same underlying factors)
    quantile_levels <- seq(0.01, 0.99, 0.01)
    drawn_pctile_idx <- sample(1:99, n_complete, replace = TRUE)

    # Get full quantile grid from each model (n_complete x 99 matrix)
    # Then extract each row's value at its drawn percentile
    q_center_low  <- predict_price_wedge_quantiles(qrf_models$center_low_price, pred_df, quantile_levels)
    q_center_high <- predict_price_wedge_quantiles(qrf_models$center_high_price, pred_df, quantile_levels)
    q_home        <- predict_price_wedge_quantiles(qrf_models$home_price, pred_df, quantile_levels)
    q_other_paid  <- predict_price_wedge_quantiles(qrf_models$other_paid_price, pred_df, quantile_levels)

    # Extract the drawn percentile for each parent unit
    price_wedge.center_low  <- q_center_low[cbind(1:n_complete, drawn_pctile_idx)]
    price_wedge.center_high <- q_center_high[cbind(1:n_complete, drawn_pctile_idx)]
    price_wedge.home        <- q_home[cbind(1:n_complete, drawn_pctile_idx)]
    price_wedge.other_paid  <- q_other_paid[cbind(1:n_complete, drawn_pctile_idx)]

    # Clip to reasonable bounds
    price_wedge.center_low  <- pmax(0.1, pmin(5.0, price_wedge.center_low))
    price_wedge.center_high <- pmax(0.1, pmin(5.0, price_wedge.center_high))
    # Home-Based allows exact zero: unpaid users (zero net payment) part of
    # sector, so QRF carries point mass at 0 (Harris Eppsteiner's merge)
    price_wedge.home        <- pmax(0.0, pmin(5.0, price_wedge.home))
    price_wedge.other_paid  <- pmax(0.1, pmin(5.0, price_wedge.other_paid))

    # Assign to complete cases
    cache_df$price_wedge.center_low[complete_mask]  <- price_wedge.center_low
    cache_df$price_wedge.center_high[complete_mask] <- price_wedge.center_high
    cache_df$price_wedge.home[complete_mask]        <- price_wedge.home
    cache_df$price_wedge.other_paid[complete_mask]  <- price_wedge.other_paid

    # Hours-specific wedges (--wedge-by-hours): no further random draws, so
    # the pooled columns above are the same with the option on or off
    if (wedge_by_hours != 'off') {
      pooled <- list(center_low = price_wedge.center_low, center_high = price_wedge.center_high,
                     home = price_wedge.home, other_paid = price_wedge.other_paid)
      for (type in names(PRICE_WEDGE_TYPES)) {
        bh     <- by_hours[[PRICE_WEDGE_TYPES[[type]]]]
        bounds <- PRICE_WEDGE_BOUNDS[[type]]
        for (h in c('pt', 'ft')) {
          thin <- bh$stats[[paste0('n_', h)]] < WEDGE_BY_HOURS_MIN_N ||
            bh$stats[[paste0('ess_', h)]] < WEDGE_BY_HOURS_MIN_ESS || is.null(bh$models[[h]])
          if (wedge_by_hours == 'scaled' || thin) {
            w <- pooled[[type]] * bh$stats[[paste0('factor_', h)]]
            if (wedge_by_hours == 'separate') {
              cat('  Price wedge by hours: ', type, ' ', h, ' uses the scaled wedge (',
                  bh$stats[[paste0('n_', h)]], ' arrangements, effective sample size ',
                  round(bh$stats[[paste0('ess_', h)]]), ')\n', sep = '')
            }
          } else {
            q <- predict_price_wedge_quantiles(bh$models[[h]], pred_df, quantile_levels)
            w <- q[cbind(1:n_complete, drawn_pctile_idx)]
          }
          col <- paste0('price_wedge_', h, '.', type)
          cache_df[[col]] <- NA_real_
          cache_df[[col]][complete_mask] <- pmax(bounds[1], pmin(bounds[2], w))
        }
      }
    }
  }


  # Return only the columns needed for joining
  cache_df %>%
    select(hh_id, parent_unit_id, price_wedge.center_low, price_wedge.center_high, price_wedge.home, price_wedge.other_paid,
           any_of(as.vector(outer(c('price_wedge_pt.', 'price_wedge_ft.'), names(PRICE_WEDGE_TYPES), paste0))))
}
