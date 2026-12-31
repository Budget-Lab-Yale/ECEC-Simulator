#------------------------------------------------------------------------------
# predict_price_wedge_quantiles.R
#
# Quantiles of the price wedge for new records from one fitted wedge model
# (quantile forest or income-tercile cell quantiles; see PRICE_WEDGE_SPECS).
# Used by compute_price_wedge_cache() for calibration (2a) and simulation (3a).
#------------------------------------------------------------------------------


predict_price_wedge_quantiles <- function(model, pred_df, quantile_levels) {

  #----------------------------------------------------------------------------
  # Predicts wedge quantiles for each row of pred_df.
  #
  # Params:
  #   - model (ranger or list): fitted wedge model from 1a. A ranger quantile
  #       forest, or a list of class 'wedge_cell_quantiles' with breaks,
  #       quantile_levels and a cells x quantiles matrix
  #   - pred_df (df): income_pctile, region, n_parents, child_age
  #   - quantile_levels (num vec): quantiles to return; for cell models they
  #       must equal the levels stored at training
  #
  # Returns: (matrix) nrow(pred_df) x length(quantile_levels)
  #----------------------------------------------------------------------------

  if (inherits(model, 'ranger')) {
    # A record's quantiles depend only on its own predictors, and the four
    # predictors take few distinct combinations (thousands, against hundreds
    # of thousands of parent units), so predict each combination once.
    # ranger computes the quantiles row by row in R, which made this the
    # slowest step of initialization
    unique_df <- dplyr::distinct(pred_df)
    if (nrow(unique_df) < nrow(pred_df)) {
      unique_q <- predict(model, data = unique_df, type = 'quantiles', quantiles = quantile_levels)$predictions
      return(unique_q[vctrs::vec_match(pred_df, unique_df), , drop = FALSE])
    }
    return(predict(model, data = pred_df, type = 'quantiles', quantiles = quantile_levels)$predictions)
  }

  if (!inherits(model, 'wedge_cell_quantiles')) {
    stop('predict_price_wedge_quantiles: unknown wedge model class (',
         paste(class(model), collapse = '/'), '). Rerun NSECE processing (1a).')
  }
  if (length(quantile_levels) != length(model$quantile_levels) ||
      any(abs(quantile_levels - model$quantile_levels) > 1e-12)) {
    stop('predict_price_wedge_quantiles: cell model stores quantiles at different levels than requested')
  }

  cell <- as.integer(cut(pred_df$income_pctile, model$breaks, include.lowest = TRUE))
  if (any(is.na(cell))) {
    stop('predict_price_wedge_quantiles: income percentile outside ', min(model$breaks), '-', max(model$breaks))
  }
  model$cell_quantiles[cell, , drop = FALSE]
}
