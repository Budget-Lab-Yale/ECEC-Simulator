#------------------------------------------------------------------------------
# build_ecec_design.R
#
# Numeric design matrices for the penalized-logit (glmnet) and boosting
# (xgboost) families of the ECEC imputation chain. Forests use the raw
# feature frame instead.
#
# Transformations (glmnet, splines = TRUE):
#   - integer ages (age, age_y) and sibling ages -> unordered factors, with
#     the no-sibling placeholder (PLACEHOLDER_SIB_AGE) as its own 'none' level
#   - income_pctile, p.age_pc -> natural cubic splines (basis fit on the
#     training data and reused at prediction)
#   - p.age_partner -> has_partner x (age - 30) / 10, so the single-parent
#     placeholder carries no slope
#   - n_members -> capped at 12
#   - all factors one-hot (full dummy sets; the penalty handles collinearity)
#   - optional pairwise interactions between listed features
# Boosting (splines = FALSE) uses raw numerics and one-hot factors.
#
# Called from: fit_ecec_stage(), predict_ecec_stage()
#------------------------------------------------------------------------------



build_ecec_design <- function(df, features, design_info = NULL, splines = TRUE,
                              interactions = list()) {

  #----------------------------------------------------------------------------
  # Build (or rebuild, given stored design_info) the numeric design matrix.
  #
  # Params:
  #   - df (df): feature frame
  #   - features (chr vec): feature names to include
  #   - design_info (list): stored info from the training call (NULL when
  #     building the training design)
  #   - splines (logical): use spline / factor transformations (glmnet) or
  #     raw numerics (xgboost)
  #   - interactions (list): list of length-2 chr vectors naming feature
  #     pairs to interact
  #
  # Returns: (list) With elements 'x' (numeric matrix) and 'info' (design
  #   info to pass back in at prediction)
  #----------------------------------------------------------------------------

  training <- is.null(design_info)
  if (training) {
    design_info <- list(features = features, splines = splines,
                        interactions = interactions, bases = list(), levels = list())
  } else {
    splines <- design_info$splines
  }

  spline_df   <- c(income_pctile = 4, p.age_pc = 3)
  age_factors <- c('age', 'age_y', 'sib_age_min', 'sib_age_max')

  d <- list()
  term_of <- list()

  for (f in features) {
    v <- df[[f]]

    if (splines && f %in% names(spline_df)) {
      if (training) {
        design_info$bases[[f]] <- splines::ns(v, df = spline_df[[f]])
      }
      basis <- predict(design_info$bases[[f]], v)
      cols <- paste0(make.names(f), '_s', seq_len(ncol(basis)))
      for (j in seq_along(cols)) d[[cols[j]]] <- basis[, j]
      term_of[[f]] <- paste0('(', paste(cols, collapse = ' + '), ')')

    } else if (splines && f %in% age_factors) {
      # Placeholder ages (no sibling) get their own 'none' level
      lv <- c('none', as.character(0:4))
      vv <- if_else(v == PLACEHOLDER_SIB_AGE, 'none', as.character(v))
      nm <- make.names(f)
      d[[nm]] <- factor(vv, levels = lv)
      design_info$levels[[nm]] <- lv
      term_of[[f]] <- nm

    } else if (splines && f == 'p.age_partner') {
      nm <- 'partner_age_slope'
      d[[nm]] <- if_else(df$has_partner == 1L, (v - 30) / 10, 0)
      term_of[[f]] <- nm

    } else if (splines && f == 'n_members') {
      d[['n_members']] <- pmin(v, 12)
      term_of[[f]] <- 'n_members'

    } else if (is.factor(v)) {
      nm <- make.names(f)
      if (training) design_info$levels[[nm]] <- levels(v)
      d[[nm]] <- factor(as.character(v), levels = design_info$levels[[nm]])
      term_of[[f]] <- nm

    } else {
      nm <- make.names(f)
      d[[nm]] <- as.numeric(v)
      term_of[[f]] <- nm
    }
  }

  d <- as.data.frame(d)

  terms <- unlist(term_of, use.names = FALSE)
  for (pair in design_info$interactions) {
    if (all(pair %in% names(term_of))) {
      terms <- c(terms, paste0(term_of[[pair[1]]], ':', term_of[[pair[2]]]))
    }
  }
  form <- as.formula(paste('~ 0 +', paste(terms, collapse = ' + ')))

  factor_cols <- names(d)[vapply(d, is.factor, logical(1))]
  contr <- lapply(factor_cols, function(nm) contrasts(d[[nm]], contrasts = FALSE))
  names(contr) <- factor_cols

  x <- model.matrix(form, data = d, contrasts.arg = if (length(contr) > 0) contr else NULL)

  if (training) {
    design_info$colnames <- colnames(x)
  } else {
    # Align to training columns (unseen columns dropped, missing filled 0)
    missing <- setdiff(design_info$colnames, colnames(x))
    if (length(missing) > 0) {
      x <- cbind(x, matrix(0, nrow(x), length(missing), dimnames = list(NULL, missing)))
    }
    x <- x[, design_info$colnames, drop = FALSE]
  }

  list(x = x, info = design_info)
}
