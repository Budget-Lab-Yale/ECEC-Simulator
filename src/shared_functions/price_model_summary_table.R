price_model_summary_table <- function(price_qrf_models) {

  #----------------------------------------------------------------------------
  # One row per price-wedge model with the summary of its training rows
  # (number of rows, weighted mean, sd and quartiles of the wedge) and the
  # base price the wedge multiplies. 1a writes this table as
  # models/price_summary.csv (the base-price column then carries the base
  # year in its name); check_price_models_against_summary() rebuilds it from
  # a model file to test whether that file belongs to an interface.
  #
  # Params:
  #   - price_qrf_models (list): price models from 1a, with summary_stats
  #
  # Returns: (tibble) model, n_obs, mean, sd, q25, q50, q75, base_price
  #----------------------------------------------------------------------------

  model_keys <- c('center_low_price', 'center_high_price', 'home_price', 'other_paid_price')
  base_price_keys <- c('supply_price_center_low', 'supply_price_center_high',
                       'supply_price_home', 'other_paid_base_price')

  map_dfr(seq_along(model_keys), function(i) {
    s <- price_qrf_models$summary_stats[[model_keys[i]]]
    tibble(
      model = model_keys[i], n_obs = s$n, mean = s$mean, sd = s$sd,
      q25 = s$q25, q50 = s$q50, q75 = s$q75,
      base_price = price_qrf_models$summary_stats[[base_price_keys[i]]]
    )
  })
}
