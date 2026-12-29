#------------------------------------------------------------------------------
# calib_prepare_inner_data.R
#
# Shared pieces of the calibration (docs/calibration_memo.md) that work on
# the inner-loop data: the control settings of the employment model
# (calib_inner_control()), the CRRA money term (calib_crra_V()), the numeric
# design matrix of the boosted trees (calib_build_design()), and the
# validation and index structures of the data (calib_prepare_inner_data()).
#
# Inner-loop data (build_calibration_inner_data()): a named list with one
# element per parent-unit type (c1: one child, 39 choices; c2plus: pair rows,
# 507 choices). Each element is a list:
#   NI        (dbl matrix) n x K net income Y - C - B by choice, catalog
#             order, deflated to base-year dollars
#   labels    (dbl matrix) care labels within the OBSERVED nest: n x 13
#             child class probabilities (c1) or n x 169 joint cell
#             probabilities (c2plus; child 1 slowest, as in the catalog)
#   e_obs     (chr) observed employment state 'none' / 'pt' / 'ft'
#   X         (df) child features (c1); X1, X2 (df) for the two children of a
#             pair (same columns)
#   Z         (df) employment features, one row per unit row, constant within
#             a real family
#   w_care    (dbl) care weight: W for c1, per-pair W / (m - 1)
#   w_child   (dbl, optional) child weights: vector (c1) or n x 2 matrix
#             (pairs); default w_care
#   w_emp     (dbl, optional) family-level weight on unit rows
#             (per_weight_pc = W / choose(m, 2); sums to W_f over a family's
#             rows); default derived from w_care and m
#   family_id (optional) real-family id (required for 3+ child families)
#   m         (int, optional) under-5 children in the family (c1: 1,
#             c2plus: 2 by default)
#   caregiver (lgl, optional) caregiver_unit flag (default FALSE)
#   group     (chr) employment targeting group (pc_group; 'caregiver' for
#             caregiver units)
#   hh_id     (optional) household id for the CV folds (default family)
#
# Called from: run_calibration_inversion(), fit_inversion_employment.R,
#   invert_calibration_alphas.R, export_nested_demand(), tests
#------------------------------------------------------------------------------



calib_inner_control <- function(control = list()) {

  #----------------------------------------------------------------------------
  # Default settings of the employment model (fit_inversion_employment.R),
  # overridden by 'control'.
  #
  # Employment booster: grid of depth x min_child_weight, rounds by
  # household-grouped CV with early stopping.
  #
  # Params:
  #   - control (list): overrides
  #
  # Returns: (list) control settings
  #----------------------------------------------------------------------------

  defaults <- list(
    care_features         = NULL,     # NULL = all columns of X / X1
    emp_features          = NULL,     # NULL = all columns of Z
    emp_grid              = expand.grid(max_depth = c(2, 3, 4), min_child_weight = c(5, 20)),
    emp_eta               = 0.05,
    emp_subsample         = 0.8,
    emp_colsample         = 0.8,
    emp_reg_lambda        = 1,
    emp_folds             = 5,
    emp_max_rounds        = 2000,
    emp_early_stopping    = 50,
    # Worker processes for the employment CV grid (one grid point each; same
    # results as serial). Default: the SLURM allocation's CPUs
    emp_cv_workers        = calib_default_workers(),
    seed                  = 1,
    nthread               = getOption('ecec_num_threads', 1)
  )
  unknown <- setdiff(names(control), names(defaults))
  if (length(unknown) > 0) {
    stop('calib_inner_control: unknown settings: ', paste(unknown, collapse = ', '),
         '. See calib_inner_control() for the list.')
  }
  # Non-recursive merge (modifyList() would merge emp_grid column-wise)
  defaults[names(control)] <- control
  defaults
}



calib_default_workers <- function() {

  #----------------------------------------------------------------------------
  # Default number of parallel workers of the employment model: option
  # ecec_calib_workers, else the CPUs of the SLURM allocation, else 1.
  #
  # Params: none
  #
  # Returns: (int) workers
  #----------------------------------------------------------------------------

  w <- getOption('ecec_calib_workers', NA)
  if (is.na(w)) w <- suppressWarnings(as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))
  if (is.na(w) || w < 1) w <- 1L
  as.integer(w)
}



calib_crra_V <- function(NI, beta, rho) {

  #----------------------------------------------------------------------------
  # V = beta u_rho(NI), CRRA with NI floored at 1 (log when rho ~ 1). Same
  # form as compute_V_crra() / crra_utility() in 3c, which are not in
  # shared_functions.
  #
  # Params:
  #   - NI (dbl matrix): net income
  #   - beta (dbl): utility scale
  #   - rho (dbl): CRRA curvature
  #
  # Returns: (dbl matrix) V, same shape as NI
  #----------------------------------------------------------------------------

  x <- pmax(NI, 1)
  if (abs(rho - 1) < 1e-6) {
    return(beta * log(x))
  }
  beta * x^(1 - rho) / (1 - rho)
}



calib_build_design <- function(df, features, design = NULL) {

  #----------------------------------------------------------------------------
  # Numeric design matrix for the boosters (build_ecec_design(), raw
  # numerics and one-hot factors). Character and factor features become
  # factors with levels fixed at training; logicals become 0/1.
  #
  # Params:
  #   - df (df): feature frame
  #   - features (chr vec): feature names
  #   - design (list): stored design from training (NULL when training)
  #
  # Returns: (list) x (dbl matrix), design (list: features, levels, info)
  #----------------------------------------------------------------------------

  df <- as.data.frame(df)
  missing <- setdiff(features, names(df))
  if (length(missing) > 0) {
    stop('calib_build_design: feature columns missing: ', paste(missing, collapse = ', '), '.')
  }
  training <- is.null(design)
  levels_list <- if (training) list() else design$levels
  out <- df[, features, drop = FALSE]
  for (f in features) {
    v <- out[[f]]
    if (is.logical(v)) v <- as.integer(v)
    if (is.character(v) || is.factor(v)) {
      if (training) {
        levels_list[[f]] <- if (is.factor(v)) levels(v) else sort(unique(v))
      }
      vv <- factor(as.character(v), levels = levels_list[[f]])
      if (any(is.na(vv) & !is.na(v))) {
        stop('calib_build_design: feature ', f, ' has levels not seen in training: ',
             paste(unique(as.character(v)[is.na(vv) & !is.na(v)]), collapse = ', '), '.')
      }
      v <- vv
    }
    if (anyNA(v)) {
      stop('calib_build_design: feature ', f, ' has missing values; impute or drop them first.')
    }
    out[[f]] <- v
  }
  bd <- build_ecec_design(out, features, design_info = if (training) NULL else design$info,
                          splines = FALSE)
  list(x = bd$x, design = list(features = features, levels = levels_list, info = bd$info))
}



calib_with_emp <- function(X, e) {

  #----------------------------------------------------------------------------
  # Child feature frame with the caregiver's employment state as the
  # feature 'employment_choice_pc'.
  #
  # Params:
  #   - X (df): child features
  #   - e (int vec or int): employment state index (1 none, 2 pt, 3 ft)
  #
  # Returns: (df) X with employment_choice_pc (factor none / pt / ft)
  #----------------------------------------------------------------------------

  X <- as.data.frame(X)
  X$employment_choice_pc <- factor(c('none', 'pt', 'ft')[rep_len(e, nrow(X))],
                                   levels = c('none', 'pt', 'ft'))
  X
}



calib_prepare_inner_data <- function(data, control, care_design = NULL, emp_design = NULL,
                                     require_labels = TRUE, build_care_design = TRUE) {

  #----------------------------------------------------------------------------
  # Validate the inner-loop input and build the index structures: per type,
  # observed-nest indices, caregiver and non-caregiver rows, weights, real
  # families; and, on request, a design matrix of the child features at the
  # observed nest (one row per child of every non-caregiver unit: c1
  # children, then pair child 1, then pair child 2, type by type). The
  # calibration calls it without labels and without that design
  # (calib_inversion_family_table()).
  #
  # Params:
  #   - data (list): input by type (file header)
  #   - control (list): calib_inner_control() settings
  #   - care_design, emp_design (list): stored designs or NULL
  #   - require_labels (lgl): labels and care weights required
  #   - build_care_design (lgl): build x_obs
  #
  # Returns: (list) types (by type), x_obs (design of the child features at
  #   the observed nest; NULL when not built), care_design, emp_design,
  #   care_features, emp_features
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  if (!is.list(data) || is.null(names(data)) || any(names(data) == '')) {
    stop('calib_prepare_inner_data: data must be a named list by parent-unit type (e.g. c1, c2plus).')
  }

  types <- list()
  frames <- list()
  wb_raw <- list()
  offset <- 0
  for (nm in names(data)) {
    d <- data[[nm]]
    if (!is.matrix(d$NI)) stop('calib_prepare_inner_data: ', nm, '$NI must be a matrix.')
    K <- ncol(d$NI)
    pair <- if (K == 507) TRUE else if (K == 39) FALSE else
      stop('calib_prepare_inner_data: ', nm, '$NI has ', K, ' columns; expected 39 or 507.')
    n <- nrow(d$NI)
    ncell <- if (pair) 169 else 13
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    nest_cols <- lapply(states, function(s) which(catalog$employment_choice == s))

    e_obs <- match(as.character(d$e_obs), states)
    if (length(e_obs) != n || anyNA(e_obs)) {
      stop('calib_prepare_inner_data: ', nm, '$e_obs must have one of none/pt/ft per row.')
    }
    cg <- rep_len(as.logical(d$caregiver %||% FALSE), n)
    m <- rep_len(as.integer(d$m %||% (if (pair) 2L else 1L)), n)
    if (any(m >= 3) && is.null(d$family_id)) {
      stop('calib_prepare_inner_data: ', nm, ' has 3+ child families (m >= 3) but no family_id.')
    }
    fam <- paste(nm, as.character(d$family_id %||% seq_len(n)), sep = ':')
    hh <- as.character(d$hh_id %||% fam)
    group <- as.character(d$group %||% rep('all', n))
    if (length(group) != n) stop('calib_prepare_inner_data: ', nm, '$group must have one value per row.')

    # Family-level fields must be constant within a real family
    for (fld in list(list('e_obs', e_obs), list('caregiver', cg), list('group', group))) {
      # A family with two distinct values appears twice among the distinct
      # (family, value) pairs
      fv <- !duplicated(paste(fam, fld[[2]], sep = '\r'))
      if (anyDuplicated(fam[fv]) > 0) {
        stop('calib_prepare_inner_data: ', nm, '$', fld[[1]], ' varies within a real family.')
      }
    }

    w_care <- d$w_care
    if (is.null(w_care)) {
      if (require_labels) stop('calib_prepare_inner_data: ', nm, '$w_care is required.')
      w_care <- rep(1, n)
    }
    nch <- if (pair) 2 else 1
    w_child <- if (is.null(d$w_child)) matrix(w_care, n, nch) else matrix(d$w_child, n, nch)
    mm <- pmax(m, 2)
    w_emp <- d$w_emp %||% (if (pair) w_care * (mm - 1) / choose(mm, 2) else w_care)

    labels <- d$labels
    if (require_labels) {
      if (!is.matrix(labels) || nrow(labels) != n || ncol(labels) != ncell) {
        stop('calib_prepare_inner_data: ', nm, '$labels must be an n x ', ncell, ' matrix.')
      }
      rs <- rowSums(labels)
      if (any(abs(rs - 1) > 1e-6)) {
        stop('calib_prepare_inner_data: ', nm, '$labels rows must sum to 1 (max gap ',
             signif(max(abs(rs - 1)), 3), ').')
      }
    }

    X1 <- if (pair) d$X1 else (d$X %||% d$X1)
    X2 <- if (pair) d$X2 else NULL
    if (is.null(X1) || nrow(X1) != n || (pair && (is.null(X2) || nrow(X2) != n))) {
      stop('calib_prepare_inner_data: ', nm, ' needs child features ',
           if (pair) 'X1 and X2' else 'X', ' with one row per unit.')
    }
    if (is.null(d$Z) || nrow(d$Z) != n) {
      stop('calib_prepare_inner_data: ', nm, '$Z must have one row per unit.')
    }

    nc <- which(!cg)
    cg_rows <- which(cg)
    n_nc <- length(nc)

    b1 <- offset + seq_len(n_nc)
    b2 <- if (pair) offset + n_nc + seq_len(n_nc) else NULL
    offset <- offset + n_nc * nch
    if (build_care_design) {
      frames[[length(frames) + 1]] <- calib_with_emp(as.data.frame(X1)[nc, , drop = FALSE], e_obs[nc])
      if (pair) {
        frames[[length(frames) + 1]] <- calib_with_emp(as.data.frame(X2)[nc, , drop = FALSE], e_obs[nc])
      }
    }
    wb_raw[[nm]] <- rep(w_care[nc], nch)

    types[[nm]] <- list(
      name = nm, pair = pair, n = n, K = K, ncell = ncell, nest_cols = nest_cols,
      e_obs = e_obs, cg = cg, nc = nc, cg_rows = cg_rows, e_nc = e_obs[nc],
      w_work_cg = as.integer(e_obs[cg_rows] > 1),
      labels = labels,
      lab_nc = if (!is.null(labels)) labels[nc, , drop = FALSE] else NULL,
      lab_cg = if (!is.null(labels)) labels[cg_rows, , drop = FALSE] else NULL,
      w_care = w_care, w_child = w_child, w_emp = w_emp, fam = fam, m = m, group = group,
      hh = hh, b1 = b1, b2 = b2, X1 = X1, X2 = X2, Z = as.data.frame(d$Z), NI = d$NI
    )
  }

  # Care weights normalized to mean 1 over the rows of the child-feature design
  wb_mean <- mean(unlist(wb_raw))
  if (!is.finite(wb_mean) || wb_mean <= 0) wb_mean <- 1
  for (nm in names(types)) {
    types[[nm]]$wb_nc <- types[[nm]]$w_care[types[[nm]]$nc] / wb_mean
  }

  care_features <- care_design$features %||%
    unique(c(setdiff(control$care_features %||% names(types[[1]]$X1), 'employment_choice_pc'),
             'employment_choice_pc'))
  emp_features <- emp_design$features %||% control$emp_features %||% names(types[[1]]$Z)

  x_obs <- NULL
  if (offset > 0 && build_care_design) {
    bd <- calib_build_design(do.call(rbind, frames), care_features, care_design)
    x_obs <- bd$x
    care_design <- bd$design
  } else if (is.null(care_design)) {
    care_design <- list(features = care_features, levels = NULL, info = NULL)
  }

  list(types = types, x_obs = x_obs, care_design = care_design, emp_design = emp_design,
       care_features = care_features, emp_features = emp_features)
}
