check_price_models_against_summary <- function(price_qrf_models, summary_path, tolerance = 1e-12) {

  #----------------------------------------------------------------------------
  # Tests whether a set of price models is the one an interface was built
  # with, using the record every interface holds: models/price_summary.csv,
  # which 1a wrote from the models' own summary statistics at full precision
  # (training rows, weighted mean, sd and quartiles of each wedge, and the
  # four base prices).
  #
  # What the test can and cannot show: models trained on other NSECE rows,
  # other weights or other base prices fail it. Models trained on the same
  # rows by different training code or forest settings pass it; the settings
  # are checked separately (PRICE_WEDGE_SPECS, in compute_price_wedge_cache()).
  #
  # Params:
  #   - price_qrf_models (list): price models to test
  #   - summary_path (chr): path of the interface's models/price_summary.csv
  #   - tolerance (num): largest relative difference accepted (the CSV holds
  #       the shortest text that reads back as the same number, so this only
  #       allows for the text round trip)
  #
  # Returns: (list) ok (logical), detail (chr): what matched or what differs
  #----------------------------------------------------------------------------

  recorded <- read_csv(summary_path, show_col_types = FALSE, progress = FALSE)
  names(recorded) <- sub('^base_price_.*$', 'base_price', names(recorded))
  rebuilt <- tryCatch(price_model_summary_table(price_qrf_models), error = function(e) NULL)

  value_cols <- c('n_obs', 'mean', 'sd', 'q25', 'q50', 'q75', 'base_price')
  if (is.null(rebuilt) || !all(c('model', value_cols) %in% names(recorded)) ||
      !all(c('model', value_cols) %in% names(rebuilt)) || nrow(rebuilt) != nrow(recorded)) {
    return(list(ok = FALSE, detail = 'the model file or price_summary.csv does not have the expected contents'))
  }
  if (!identical(as.character(recorded$model), as.character(rebuilt$model))) {
    return(list(ok = FALSE, detail = 'the two list different price models'))
  }

  # Largest relative difference over all recorded values
  worst <- 0
  worst_at <- ''
  for (col in value_cols) {
    a <- as.numeric(recorded[[col]])
    b <- as.numeric(rebuilt[[col]])
    if (anyNA(a) || anyNA(b)) {
      return(list(ok = FALSE, detail = paste0('missing value in column ', col)))
    }
    rel <- abs(a - b) / pmax(abs(a), abs(b), 1e-300)
    rel[a == b] <- 0
    if (max(rel) > worst) {
      i <- which.max(rel)
      worst <- max(rel)
      worst_at <- sprintf('%s of %s: interface %.10g, model file %.10g', col, rebuilt$model[i], a[i], b[i])
    }
  }

  if (worst > tolerance) {
    return(list(ok = FALSE, detail = worst_at))
  }
  list(ok = TRUE, detail = sprintf('%d values equal (largest relative difference %.1e)',
                                   length(value_cols) * nrow(rebuilt), worst))
}
