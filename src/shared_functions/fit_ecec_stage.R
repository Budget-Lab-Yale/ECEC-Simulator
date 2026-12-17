#------------------------------------------------------------------------------
# fit_ecec_stage.R
#
# Fits one stage of the ECEC imputation chain under a model spec. Shared by
# 1b (production fit) and the cross-validation harness so both use exactly
# the same estimator.
#
# Spec (list):
#   family  'baseline' | 'ranger' | 'glmnet' | 'xgboost' | 'grf' | 'xgboost_rf' |
#           'rfsrc' | 'ensemble'
#   lambda  shrinkage weight toward the stage baseline, applied at prediction:
#           p = (1 - lambda) p_model + lambda p_baseline
#   ranger  : num.trees, min.node.size, mtry
#   glmnet  : alpha, interactions (list of feature pairs), inner_folds
#   xgboost : max_depth, eta, min_child_weight, subsample, colsample_bytree,
#             max_rounds, early_stopping_rounds, round_folds (rounds chosen
#             by household-grouped K-fold xgb.cv, default 5 folds), n_seeds
#             (default 1; > 1 = seed ensemble: each member draws its own
#             CV folds, chooses its own rounds by xgb.cv, and is refit with
#             its own row/column subsampling; predicted probabilities are
#             averaged across members)
#   grf     : honest probability forest (grf::probability_forest) on the
#             boosting design matrix; num.trees, min.node.size, mtry
#             ('sqrt', 'all', or a count of design columns), honesty;
#             clustered by household (group_col)
#   xgboost_rf: xgboost random-forest mode (one round of num_parallel_tree
#             trees, eta = 1, row subsampling, per-split column sampling),
#             grown on the log-likelihood objective from a margin of the
#             weighted marginal log shares; max_depth, min_child_weight,
#             colsample_bynode, subsample, num_parallel_tree, nrounds
#             (default 1; > 1 = 'boosted forest', extra Newton steps)
#   rfsrc   : randomForestSRC classification forest set up to differ from
#             the ranger family only where intended: splitrule ('gini' or
#             'entropy'), num.trees, min.node.size (passed as rfsrc
#             'nodesize', a MINIMUM TERMINAL node size; ranger's
#             min.node.size is the minimum size of a node to split, so
#             leaves are not directly comparable), mtry (raw features);
#             weighted bootstrap with replacement of size n (case.wt), and
#             nsplit = 0 (every split point; unordered factors: every
#             complementary level partition, like ranger's 'partition').
#             Caveat (randomForestSRC 3.2.3): the 'entropy' rule ignores
#             nodesize on continuous features and grows near-singleton
#             leaves (any nsplit, with or without replacement); 'gini'
#             honors it
#   ensemble: components (list of specs; predictions averaged)
#
# Weights: survey weights normalized to mean 1 within the training data.
# ranger uses them only through the bootstrap (case.weights, with
# replacement), as does rfsrc; glmnet, xgboost, and xgboost_rf use them in
# the loss; grf
# uses them as sample weights in its split criterion and leaf estimates.
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



fit_ecec_stage <- function(df, outcome, features, weight_col, spec, outcome_levels,
                           baseline_by = NULL, group_col = 'hh_id', seed = 1) {

  #----------------------------------------------------------------------------
  # Fit a stage model and its baseline.
  #
  # Params:
  #   - df (df): training rows (complete features, non-missing outcome)
  #   - outcome (chr): outcome column name
  #   - features (chr vec): feature column names
  #   - weight_col (chr): survey weight column name
  #   - spec (list): model spec (see file header)
  #   - outcome_levels (chr vec): full set of outcome levels (prediction
  #     columns follow this order even if a level is absent in training)
  #   - baseline_by (chr): grouping column for the baseline (NULL = marginal)
  #   - group_col (chr): clustering column for inner validation folds
  #   - seed (int): RNG seed
  #
  # Returns: (list) fitted stage object for predict_ecec_stage()
  #----------------------------------------------------------------------------

  y <- factor(as.character(df[[outcome]]), levels = outcome_levels)
  if (anyNA(y)) {
    stop('fit_ecec_stage: outcome ', outcome, ' has values outside outcome_levels or NA.')
  }
  w <- df[[weight_col]]
  w <- w / mean(w)

  baseline <- fit_ecec_baseline(y, w, if (is.null(baseline_by)) NULL else df[[baseline_by]],
                                outcome_levels)

  obj <- list(
    spec = spec, outcome = outcome, features = features, outcome_levels = outcome_levels,
    baseline_by = baseline_by, baseline = baseline, fit = NULL
  )

  obj$fit <- fit_ecec_model(df, y, w, features, spec, outcome_levels, group_col, seed)
  obj
}



fit_ecec_model <- function(df, y, w, features, spec, outcome_levels, group_col, seed) {

  #----------------------------------------------------------------------------
  # Fit the non-baseline model component of a stage spec.
  #
  # Params:
  #   - df (df): training rows
  #   - y (factor): outcome with levels outcome_levels
  #   - w (num vec): normalized weights
  #   - features (chr vec): feature names
  #   - spec (list): model spec
  #   - outcome_levels (chr vec): outcome levels
  #   - group_col (chr): clustering column for inner folds
  #   - seed (int): RNG seed
  #
  # Returns: (list) family-specific fit (NULL for the baseline family)
  #----------------------------------------------------------------------------

  family <- spec$family
  n_threads <- getOption('ecec_num_threads', NULL)

  if (family == 'baseline') {
    return(NULL)
  }

  if (family == 'ensemble') {
    return(lapply(seq_along(spec$components), function(i) {
      fit_ecec_model(df, y, w, features, spec$components[[i]], outcome_levels, group_col, seed + i)
    }))
  }

  present <- levels(droplevels(y))
  if (length(present) < 2) {
    # Degenerate training outcome: the baseline carries the prediction
    return(list(type = 'constant', present = present))
  }

  if (family == 'ranger') {
    rf <- ranger::ranger(
      x                         = df[, features, drop = FALSE],
      y                         = droplevels(y),
      case.weights              = w,
      probability               = TRUE,
      num.trees                 = spec$num.trees %||% 1000,
      min.node.size             = spec$min.node.size %||% 10,
      mtry                      = min(spec$mtry %||% floor(sqrt(length(features))), length(features)),
      replace                   = TRUE,
      respect.unordered.factors = 'partition',
      num.threads               = n_threads,
      seed                      = seed,
      verbose                   = FALSE
    )
    return(list(type = 'ranger', model = rf))
  }

  if (family == 'glmnet') {
    design <- build_ecec_design(df, features, splines = TRUE,
                                interactions = spec$interactions %||% list())
    # glmnet needs at least 2 observations per class in every inner training
    # fold: drop thin classes (they get probability 0 from the model and
    # baseline mass via lambda), raising the threshold if an inner fold
    # still ends up with a near-empty class
    counts <- table(y)
    min_n <- spec$min_class_n %||% 10
    for (attempt in 1:4) {
      keep_lv <- names(counts)[counts >= min_n]
      if (length(keep_lv) < 2) {
        return(list(type = 'constant', present = levels(droplevels(y))))
      }
      keep <- y %in% keep_lv
      yy <- droplevels(y[keep])
      groups <- df[[group_col]][keep]
      set.seed(seed)
      ug <- unique(groups)
      fold_of_group <- sample(rep_len(seq_len(spec$inner_folds %||% 5), length(ug)))
      foldid <- fold_of_group[match(groups, ug)]
      fam <- if (nlevels(yy) == 2) 'binomial' else 'multinomial'
      cvfit <- tryCatch(
        glmnet::cv.glmnet(
          x = design$x[keep, , drop = FALSE], y = yy, weights = w[keep],
          family = fam, alpha = spec$alpha %||% 0.5, foldid = foldid,
          type.measure = 'deviance'
        ),
        error = function(e) e
      )
      if (!inherits(cvfit, 'error')) break
      if (!grepl('observations', conditionMessage(cvfit))) stop(cvfit)
      min_n <- min_n * 2
    }
    if (inherits(cvfit, 'error')) stop(cvfit)
    return(list(type = 'glmnet', model = cvfit, design_info = design$info,
                classes = levels(yy), fam = fam))
  }

  if (family == 'xgboost') {
    design <- build_ecec_design(df, features, splines = FALSE)
    label <- as.integer(y) - 1L
    K <- length(outcome_levels)
    params <- list(
      eta              = spec$eta %||% 0.05,
      max_depth        = spec$max_depth %||% 3,
      min_child_weight = spec$min_child_weight %||% 1,
      subsample        = spec$subsample %||% 0.8,
      colsample_bytree = spec$colsample_bytree %||% 0.8,
      nthread          = n_threads %||% 1
    )
    if (K == 2) {
      params$objective   <- 'binary:logistic'
      params$eval_metric <- 'logloss'
    } else {
      params$objective   <- 'multi:softprob'
      params$num_class   <- K
      params$eval_metric <- 'mlogloss'
    }

    # Number of rounds by household-grouped K-fold CV (xgb.cv; early stopping
    # on the mean held-out weighted log-loss across folds), then refit on all
    # rows. Replaced a single random 20% validation split (Nov 12, 2026),
    # whose selected round count moved with the seed.
    #
    # Seed ensemble (spec$n_seeds, Nov 2026): the CV is run once PER MEMBER,
    # not once for all. The remaining seed noise after K-fold CV comes mostly
    # from the round count (fold assignment) and the subsampling; a shared
    # round count would leave the first source common to every member, so
    # it would not average out
    groups <- df[[group_col]]
    ug <- unique(groups)
    n_cv <- min(spec$round_folds %||% 5, length(ug))
    dall <- xgboost::xgb.DMatrix(design$x, label = label, weight = w)
    n_seeds <- spec$n_seeds %||% 1
    member_seeds <- seed + 10007L * (seq_len(n_seeds) - 1L)

    members <- lapply(member_seeds, function(s) {
      set.seed(s)
      fold_of_group <- sample(rep_len(seq_len(n_cv), length(ug)))
      row_fold <- fold_of_group[match(groups, ug)]
      cv_folds <- lapply(seq_len(n_cv), function(k) which(row_fold == k))
      cv <- xgboost::xgb.cv(
        params = params, data = dall, nrounds = spec$max_rounds %||% 2000,
        folds = cv_folds, early_stopping_rounds = spec$early_stopping_rounds %||% 50,
        verbose = 0
      )
      n_rounds <- max(1, cv$best_iteration)
      list(model = xgboost::xgb.train(params = params, data = dall, nrounds = n_rounds, verbose = 0),
           n_rounds = n_rounds)
    })

    return(list(type = 'xgboost', models = map(members, 'model'), design_info = design$info,
                K = K, n_rounds = map_dbl(members, 'n_rounds'), member_seeds = member_seeds))
  }

  if (family == 'grf') {
    design <- build_ecec_design(df, features, splines = FALSE)
    p_cols <- ncol(design$x)
    mtry <- spec$mtry %||% 'sqrt'
    mtry <- if (identical(mtry, 'sqrt')) {
      ceiling(sqrt(p_cols))
    } else if (identical(mtry, 'all')) {
      p_cols
    } else {
      min(as.integer(mtry), p_cols)
    }
    # Clusters: household ids (bootstrap and honesty splits by household)
    clusters <- if (!is.null(group_col) && group_col %in% names(df)) {
      as.integer(factor(df[[group_col]]))
    } else {
      NULL
    }
    yy <- droplevels(y)
    pf <- grf::probability_forest(
      X              = design$x,
      Y              = yy,
      sample.weights = w,
      clusters       = clusters,
      num.trees      = spec$num.trees %||% 2000,
      min.node.size  = spec$min.node.size %||% 5,
      mtry           = mtry,
      honesty        = spec$honesty %||% TRUE,
      num.threads    = n_threads,
      seed           = seed
    )
    return(list(type = 'grf', model = pf, design_info = design$info, classes = levels(yy)))
  }

  if (family == 'xgboost_rf') {
    design <- build_ecec_design(df, features, splines = FALSE)
    label <- as.integer(y) - 1L
    K <- length(outcome_levels)

    # Starting margin: weighted marginal log shares (floored), so the one
    # Newton step of each tree moves away from the population shares
    tot <- tapply(w, y, sum)
    tot[is.na(tot)] <- 0
    shares <- pmax(as.numeric(tot[outcome_levels]) / sum(tot), 1e-4)
    shares <- shares / sum(shares)
    margin0 <- if (K == 2) qlogis(shares[2]) else log(shares)

    params <- list(
      eta               = 1,
      num_parallel_tree = spec$num_parallel_tree %||% 500,
      subsample         = spec$subsample %||% 0.632,
      colsample_bynode  = spec$colsample_bynode %||% 0.5,
      max_depth         = spec$max_depth %||% 6,
      min_child_weight  = spec$min_child_weight %||% 1,
      lambda            = spec$reg_lambda %||% 1,
      nthread           = n_threads %||% 1
    )
    if (K == 2) {
      params$objective <- 'binary:logistic'
    } else {
      params$objective <- 'multi:softprob'
      params$num_class <- K
    }
    set.seed(seed)
    dall <- xgboost::xgb.DMatrix(design$x, label = label, weight = w,
                                 base_margin = rep(margin0, times = nrow(design$x)))
    model <- xgboost::xgb.train(params = params, data = dall, nrounds = spec$nrounds %||% 1,
                                verbose = 0)
    return(list(type = 'xgboost_rf', model = model, design_info = design$info, K = K,
                margin0 = margin0))
  }

  if (family == 'rfsrc') {
    x <- df[, features, drop = FALSE] %>%
      mutate(across(where(is.character), factor))
    dat <- data.frame(.y = droplevels(y), x, check.names = FALSE)
    # rfsrc reads its thread count from the rf.cores option
    if (!is.null(n_threads)) {
      old_opt <- options(rf.cores = n_threads)
      on.exit(options(old_opt), add = TRUE)
    }
    rf <- randomForestSRC::rfsrc(
      .y ~ ., data = dat,
      ntree      = spec$num.trees %||% 1000,
      splitrule  = spec$splitrule %||% 'gini',
      nodesize   = spec$min.node.size %||% 10,
      mtry       = min(spec$mtry %||% floor(sqrt(length(features))), length(features)),
      nsplit     = 0,
      bootstrap  = 'by.root',
      samptype   = 'swr',
      sampsize   = nrow(dat),
      case.wt    = w,
      perf.type  = 'none',
      importance = 'none',
      forest     = TRUE,
      seed       = -abs(as.integer(seed)) - 1L
    )
    return(list(type = 'rfsrc', model = rf, classes = levels(droplevels(y)),
                char_features = features[map_lgl(df[, features, drop = FALSE], is.character)]))
  }

  stop('fit_ecec_model: unknown model family "', family, '". ',
       'Use baseline, ranger, glmnet, xgboost, grf, xgboost_rf, rfsrc, or ensemble.')
}



fit_ecec_baseline <- function(y, w, by, outcome_levels, smooth = 2, floor_p = 1e-4) {

  #----------------------------------------------------------------------------
  # Weighted baseline distribution: the marginal (by = NULL) or a crosstab
  # by one grouping variable, smoothed toward the marginal with 'smooth'
  # pseudo-observations (weights are normalized to mean 1, so this is in
  # effective-observation units). A small floor keeps every level positive.
  #
  # Params:
  #   - y (factor): outcome
  #   - w (num vec): normalized weights
  #   - by (vector or NULL): grouping variable
  #   - outcome_levels (chr vec): outcome levels
  #   - smooth (num): pseudo-observations toward the marginal
  #   - floor_p (num): probability floor before renormalization
  #
  # Returns: (list) With 'marginal' (named num vec) and 'by_table' (matrix
  #   of group x level probabilities, or NULL)
  #----------------------------------------------------------------------------

  tot <- tapply(w, y, sum)
  tot[is.na(tot)] <- 0
  marginal <- pmax(as.numeric(tot[outcome_levels]) / sum(tot), floor_p)
  marginal <- marginal / sum(marginal)
  names(marginal) <- outcome_levels

  by_table <- NULL
  if (!is.null(by)) {
    g <- as.character(by)
    groups <- sort(unique(g))
    by_table <- t(vapply(groups, function(gg) {
      sel <- g == gg
      tg <- tapply(w[sel], y[sel], sum)
      tg[is.na(tg)] <- 0
      tg <- as.numeric(tg[outcome_levels])
      p <- (tg + smooth * marginal) / (sum(tg) + smooth)
      p <- pmax(p, floor_p)
      p / sum(p)
    }, numeric(length(outcome_levels))))
    if (length(groups) == 1) by_table <- matrix(by_table, nrow = 1)
    dimnames(by_table) <- list(groups, outcome_levels)
  }

  list(marginal = marginal, by_table = by_table)
}
