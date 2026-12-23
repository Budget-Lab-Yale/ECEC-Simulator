#------------------------------------------------------------------------------
# predict_ecec_stage.R
#
# Predicts outcome probabilities from a stage fitted by fit_ecec_stage(),
# applying the spec's shrinkage toward the stage baseline:
#   p = (1 - lambda) p_model + lambda p_baseline
#
# Called from: 1b (ECEC imputation), predict_ecec_chain(),
#   tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



predict_ecec_stage <- function(stage, newdata, lambda = NULL, raw = FALSE) {

  #----------------------------------------------------------------------------
  # Predict a probability matrix (rows = newdata, columns = outcome levels).
  #
  # Params:
  #   - stage (list): fitted stage from fit_ecec_stage()
  #   - newdata (df): rows to predict (must contain the stage features and,
  #     if the baseline is grouped, the baseline_by column)
  #   - lambda (num): shrinkage override (NULL = use stage$spec$lambda)
  #   - raw (logical): if TRUE return list(model = , baseline = ) matrices
  #     without shrinkage (used to tune lambda without refitting)
  #
  # Returns: (matrix) probabilities, or a list of two matrices if raw = TRUE
  #----------------------------------------------------------------------------

  lv <- stage$outcome_levels
  n <- nrow(newdata)

  # Baseline matrix
  p_base <- matrix(rep(stage$baseline$marginal, each = n), nrow = n, dimnames = list(NULL, lv))
  if (!is.null(stage$baseline_by)) {
    g <- as.character(newdata[[stage$baseline_by]])
    idx <- match(g, rownames(stage$baseline$by_table))
    hit <- !is.na(idx)
    if (any(hit)) {
      p_base[hit, ] <- stage$baseline$by_table[idx[hit], lv, drop = FALSE]
    }
  }

  if (stage$spec$family == 'baseline') {
    p_model <- p_base
  } else {
    p_model <- predict_ecec_model(stage$fit, stage$spec, newdata, stage$features, lv, p_base)
  }

  if (raw) {
    return(list(model = p_model, baseline = p_base))
  }

  lam <- lambda %||% stage$spec$lambda %||% 0
  p <- (1 - lam) * p_model + lam * p_base
  p / rowSums(p)
}



predict_ecec_model <- function(fit, spec, newdata, features, lv, p_base) {

  #----------------------------------------------------------------------------
  # Model-component predictions aligned to the outcome levels (levels the
  # model never saw get probability 0).
  #
  # Params:
  #   - fit (list): family-specific fit from fit_ecec_model()
  #   - spec (list): model spec
  #   - newdata (df): rows to predict
  #   - features (chr vec): feature names
  #   - lv (chr vec): outcome levels
  #   - p_base (matrix): baseline probabilities (used if the training
  #     outcome was degenerate)
  #
  # Returns: (matrix) n x length(lv) probabilities
  #----------------------------------------------------------------------------

  n <- nrow(newdata)
  out <- matrix(0, nrow = n, ncol = length(lv), dimnames = list(NULL, lv))

  if (spec$family == 'ensemble') {
    parts <- lapply(seq_along(spec$components), function(i) {
      predict_ecec_model(fit[[i]], spec$components[[i]], newdata, features, lv, p_base)
    })
    return(Reduce(`+`, parts) / length(parts))
  }

  if (fit$type == 'constant') {
    out[, fit$present] <- 1 / length(fit$present)
    return(out)
  }

  if (fit$type == 'ranger') {
    pr <- predict(fit$model, data = newdata[, features, drop = FALSE],
                  num.threads = getOption('ecec_num_threads', NULL))$predictions
    out[, colnames(pr)] <- pr
    return(out)
  }

  if (fit$type == 'glmnet') {
    x <- build_ecec_design(newdata, features, design_info = fit$design_info)$x
    if (fit$fam == 'binomial') {
      p2 <- as.numeric(predict(fit$model, newx = x, s = 'lambda.min', type = 'response'))
      out[, fit$classes[2]] <- p2
      out[, fit$classes[1]] <- 1 - p2
    } else {
      pr <- predict(fit$model, newx = x, s = 'lambda.min', type = 'response')[, , 1, drop = TRUE]
      if (is.null(dim(pr))) pr <- matrix(pr, nrow = n, dimnames = list(NULL, fit$classes))
      out[, colnames(pr)] <- pr
    }
    return(out)
  }

  if (fit$type == 'xgboost') {
    x <- build_ecec_design(newdata, features, design_info = fit$design_info)$x
    # Seed ensembles: average the members' predicted probabilities (fits
    # saved before Nov 2026 carry a single 'model')
    dx <- xgboost::xgb.DMatrix(x)
    models <- fit$models %||% list(fit$model)
    pr <- Reduce(`+`, lapply(models, function(m) predict_xgb_booster(m, dx))) / length(models)
    if (fit$K == 2) {
      out[, lv[2]] <- pr
      out[, lv[1]] <- 1 - pr
    } else {
      out[, ] <- matrix(pr, nrow = n, ncol = fit$K, byrow = TRUE)
    }
    return(out)
  }

  if (fit$type == 'grf') {
    x <- build_ecec_design(newdata, features, design_info = fit$design_info)$x
    pr <- predict(fit$model, newdata = x,
                  num.threads = getOption('ecec_num_threads', NULL))$predictions
    colnames(pr) <- fit$classes
    out[, fit$classes] <- pr
    return(out)
  }

  if (fit$type == 'xgboost_rf') {
    x <- build_ecec_design(newdata, features, design_info = fit$design_info)$x
    dx <- xgboost::xgb.DMatrix(x, base_margin = rep(fit$margin0, times = n))
    pr <- predict_xgb_booster(fit$model, dx)
    if (fit$K == 2) {
      out[, lv[2]] <- pr
      out[, lv[1]] <- 1 - pr
    } else {
      out[, ] <- matrix(pr, nrow = n, ncol = fit$K, byrow = TRUE)
    }
    return(out)
  }

  if (fit$type == 'rfsrc') {
    x <- newdata[, features, drop = FALSE] %>%
      mutate(across(all_of(fit$char_features), factor))
    # Always one core per forest evaluation: with several, rfsrc adds the
    # trees' class frequencies in the order its threads finish, and the
    # predicted probabilities then differ in the last digit from run to run
    # (about 1e-15; hre2/v2dev_review/repro_enrollment). One core gives the
    # same bits on every run and CPU count. With option ecec_rfsrc_workers the
    # rows are split over worker processes, one core each, with the same
    # values (predict_rfsrc_rows())
    pr <- predict_rfsrc_rows(fit$model, data.frame(x, check.names = FALSE))
    out[, fit$classes] <- pr[, fit$classes, drop = FALSE]
    return(out)
  }

  stop('predict_ecec_model: unknown fit type ', fit$type)
}



ecec_predict_threads <- function() {

  #----------------------------------------------------------------------------
  # Threads for xgboost predictions of the care-choice chain: option
  # ecec_num_threads when set (the model-selection harness sets it to 1,
  # because it predicts inside forked workers), else option
  # ecec_predict_threads, else the CPUs of the SLURM allocation, else 1.
  #
  # Params: none
  #
  # Returns: (int) threads
  #----------------------------------------------------------------------------

  n <- getOption('ecec_num_threads', NULL)
  if (is.null(n)) n <- getOption('ecec_predict_threads', NULL)
  if (is.null(n)) n <- suppressWarnings(as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))
  n <- suppressWarnings(as.integer(n))
  if (is.na(n) || n < 1) n <- 1L
  n
}



predict_xgb_booster <- function(model, dmatrix) {

  #----------------------------------------------------------------------------
  # Predictions of one xgboost booster, with ecec_predict_threads() threads.
  # The boosters are trained (and stored) with one thread, which predict()
  # would also use. A row's prediction is the sum of its leaves over the
  # trees, in tree order, whatever the number of threads, so the predictions
  # are identical; the booster's thread setting is put back afterwards.
  #
  # Params:
  #   - model (xgb.Booster): fitted booster
  #   - dmatrix (xgb.DMatrix): rows to predict
  #
  # Returns: (num vec) predict(model, dmatrix)
  #----------------------------------------------------------------------------

  n_threads <- ecec_predict_threads()
  train_threads <- getOption('ecec_num_threads', NULL) %||% 1
  if (n_threads == train_threads) return(predict(model, dmatrix))

  # Threads already set for a whole chain prediction (hold_ecec_xgb_threads())
  if (ecec_xgb_threads_held(model)) return(predict(model, dmatrix))

  # A booster whose thread setting cannot be changed (for example one read
  # back from disk and not yet completed) predicts as it is
  changed <- tryCatch({
    xgboost::xgb.parameters(model) <- list(nthread = n_threads)
    TRUE
  }, error = function(e) FALSE)
  if (!changed) return(predict(model, dmatrix))
  on.exit(xgboost::xgb.parameters(model) <- list(nthread = train_threads), add = TRUE)
  predict(model, dmatrix)
}




# Boosters whose prediction threads are set for the length of a chain
# prediction (hold_ecec_xgb_threads()): their handles
.ecec_xgb_held <- new.env(parent = emptyenv())
.ecec_xgb_held$handles <- list()



ecec_xgb_threads_held <- function(model) {

  #----------------------------------------------------------------------------
  # Whether a booster's prediction threads are currently set by
  # hold_ecec_xgb_threads().
  #
  # Params:
  #   - model (xgb.Booster): fitted booster
  #
  # Returns: (logical) TRUE if held
  #----------------------------------------------------------------------------

  for (h in .ecec_xgb_held$handles) {
    if (identical(h, model$handle)) return(TRUE)
  }
  FALSE
}



collect_xgb_boosters <- function(x) {

  #----------------------------------------------------------------------------
  # Every xgboost booster inside a nested list (fitted stages, their seed
  # ensembles and model ensembles).
  #
  # Params:
  #   - x: fitted stages, one stage, or any part of one
  #
  # Returns: (list) xgb.Booster objects
  #----------------------------------------------------------------------------

  if (inherits(x, 'xgb.Booster')) return(list(x))
  if (!is.list(x) || is.data.frame(x)) return(list())
  out <- list()
  for (el in x) out <- c(out, collect_xgb_boosters(el))
  out
}



hold_ecec_xgb_threads <- function(stages) {

  #----------------------------------------------------------------------------
  # Sets the prediction threads of every booster of the chain once, for the
  # length of a chain prediction. predict_xgb_booster() otherwise sets and
  # restores them around each predict() call, and each change makes xgboost
  # serialize the booster: thousands of serializations in one chain
  # prediction, more time than the predictions themselves. The predictions
  # are the same either way (same boosters, same thread count while
  # predicting). Call release_ecec_xgb_threads() with the result when done
  # (on.exit); the boosters' thread setting is then what it was.
  #
  # Boosters already held (a chain prediction inside another), or whose
  # setting cannot be changed here (no live handle, for example read back
  # from disk), are left alone: predict_xgb_booster() treats them as before.
  #
  # Params:
  #   - stages (list): fitted stages (fit_ecec_chain())
  #
  # Returns: (list) The boosters this call set, for release_ecec_xgb_threads()
  #----------------------------------------------------------------------------

  n_threads <- ecec_predict_threads()
  train_threads <- getOption('ecec_num_threads', NULL) %||% 1
  held <- list(boosters = list(), train_threads = train_threads)
  if (n_threads == train_threads) return(held)

  for (booster in collect_xgb_boosters(stages)) {
    if (ecec_xgb_threads_held(booster)) next
    # The setting lives in the handle, which the stage's own copy of the
    # booster shares; a booster without a live handle would get a new one on
    # this copy only
    live <- tryCatch(!is.null(booster$handle) && !xgboost:::is.null.handle(booster$handle),
                     error = function(e) FALSE)
    if (!live) next
    changed <- tryCatch({
      xgboost::xgb.parameters(booster) <- list(nthread = n_threads)
      TRUE
    }, error = function(e) FALSE)
    if (!changed) next
    .ecec_xgb_held$handles[[length(.ecec_xgb_held$handles) + 1L]] <- booster$handle
    held$boosters[[length(held$boosters) + 1L]] <- booster
  }
  held
}



release_ecec_xgb_threads <- function(held) {

  #----------------------------------------------------------------------------
  # Puts back the thread setting of the boosters set by
  # hold_ecec_xgb_threads().
  #
  # Params:
  #   - held (list): hold_ecec_xgb_threads() output
  #
  # Returns: NULL (invisible)
  #----------------------------------------------------------------------------

  for (booster in held$boosters) {
    keep <- !vapply(.ecec_xgb_held$handles, function(h) identical(h, booster$handle), logical(1))
    .ecec_xgb_held$handles <- .ecec_xgb_held$handles[keep]
    tryCatch(xgboost::xgb.parameters(booster) <- list(nthread = held$train_threads), error = function(e) NULL)
  }
  invisible(NULL)
}
