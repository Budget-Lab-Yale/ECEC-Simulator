#------------------------------------------------------------------------------
# fit_calibration_inner.R
#
# Inner loop of the redesigned demand calibration
# (docs/calibration_redesign_memo.md, Part 3): given (beta, rho, lambda), fit
#   Step 1  care preferences alpha^C (boosted, soft labels at the observed
#           nest) with sibling concordance kappa, plus the caregiver-unit
#           constants (fit_calibration_care.R);
#   Step 2  inclusive values I_{p,e} for all three nests, family-averaged
#           for 3+ child families (compute_nested_probs());
#   Step 3  employment preferences alpha^E by ML on observed employment, one
#           row per real family, offset lambda I_{f,e}
#           (fit_calibration_employment.R);
#   Step 4  exact constants: care shares within each observed nest,
#           same-type concordance, caregiver-unit care shares by work status,
#           employment shares by targeting group.
# With 'structure' (a previous fit, Part 5.2) the tree splits of alpha^C and
# alpha^E are kept and only leaf values and constants are refit.
#
# Input data: a named list with one element per parent-unit type (c1: one
# child, 39 choices; c2plus: pair rows, 507 choices). Each element is a list:
#   NI        (dbl matrix) n x K net income Y - C - B by choice, catalog
#             order, deflated to base-year dollars
#   labels    (dbl matrix) care labels within the OBSERVED nest: n x 13
#             child class probabilities (c1) or n x 169 joint cell
#             probabilities (c2plus; child 1 slowest, as in the catalog).
#             Needed for fitting only
#   e_obs     (chr) observed employment state 'none' / 'pt' / 'ft'
#   X         (df) child features (c1); X1, X2 (df) for the two children of a
#             pair (same columns). The employment state is added as the
#             feature 'employment_choice_pc'
#   Z         (df) employment features, one row per unit row, constant within
#             a real family
#   w_care    (dbl) care-fit weight: W for c1, per-pair W / (m - 1)
#   w_child   (dbl, optional) child weights for care exactness: vector (c1)
#             or n x 2 matrix (pairs); default w_care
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
#   care_cell (int, with control$care_cells) cell of each child: vector (c1)
#             or n x 2 matrix (pair rows; child 1, child 2)
#   emp_cell  (int, with control$emp_cells) cell of the family, constant
#             within a real family
#
# Called from: 2a (calibration, to be written), outer loop, tests
#------------------------------------------------------------------------------



calib_inner_control <- function(control = list()) {

  #----------------------------------------------------------------------------
  # Default settings of the inner loop, overridden by 'control'.
  #
  # Care booster (Stage A settings, get_ecec_production_specs()$A, with the
  # fit_ecec_model() defaults for subsampling): depth 2, eta 0.05,
  # min_child_weight 20, subsample 1 (not 0.8: exact frozen refits), colsample 0.8, L2 1. Rounds: grown in
  # blocks of block_rounds until the weighted mean child TV to the labels is
  # <= tv_target, or improves by < tv_plateau over the last plateau_rounds
  # rounds, or max_rounds. hess_factor 2 = xgboost multi:softprob convention.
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
    care_max_depth        = 2,
    care_eta              = 0.05,
    care_min_child_weight = 20,
    # Row subsampling 1: the frozen-structure refits of the outer loop replay
    # every row, so a refit at the reference point reproduces the fit exactly
    care_subsample        = 1,
    care_colsample        = 0.8,
    care_reg_lambda       = 1,
    care_hess_factor      = 2,
    # Compiled kernels for the pair care gradient and the tree traversals
    # (calib_care_kernels(); R code if they cannot be compiled). Same results
    # up to floating-point rounding
    compiled_kernels      = TRUE,
    # OpenMP threads of the row-wise kernels (same results for any count).
    # Default: the SLURM allocation's CPUs
    kernel_threads        = calib_default_workers(),
    tv_target             = 0.01,
    tv_plateau            = 5e-4,
    plateau_rounds        = 50,
    block_rounds          = 10,
    max_rounds            = 2000,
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
    const_tol             = 1e-12,
    const_max_iter        = 200,
    # Intercepts by cell fit by maximum likelihood (experiments; defaults
    # leave the model unchanged). care_cells: care intercepts by nest, care
    # option and the child's cell (data$care_cell) replace the care booster.
    # emp_cells: additive employment constants by family cell
    # (data$emp_cell) on top of the targeting-group constants; combine with
    # emp_max_rounds = 0 for a model without employment trees. Cells with
    # fewer than cell_min_n families (unweighted) are shrunk toward the
    # pooled shares with a pseudo-count of cell_pseudo_n families
    care_cells            = FALSE,
    emp_cells             = FALSE,
    cell_min_n            = 30,
    cell_pseudo_n         = 10,
    seed                  = 1,
    nthread               = getOption('ecec_num_threads', 1),
    verbose               = TRUE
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
  # Default number of parallel workers of the inner loop: option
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
  # families; and the care booster design at the observed nest (one row per
  # child of every non-caregiver unit: c1 children, then pair child 1, then
  # pair child 2, type by type).
  #
  # Params:
  #   - data (list): input by type (file header)
  #   - control (list): inner-loop control
  #   - care_design, emp_design (list): stored designs (prediction and
  #     frozen refits) or NULL (training)
  #   - require_labels (lgl): labels and care weights required (fitting)
  #   - build_care_design (lgl): build x_obs (fitting only; prediction
  #     builds its designs per nest in calib_care_margins_all())
  #
  # Returns: (list) types (by type), x_obs (care design at the observed
  #   nest; NULL when not built), care_design, care_features, emp_features,
  #   n_care_cells, n_emp_cells (largest cell index in the data; 0 without
  #   cells)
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

    # Cells of the intercept-by-cell models (non-caregiver rows need them)
    cc1 <- NULL; cc2 <- NULL; ecell <- NULL
    if (isTRUE(control$care_cells)) {
      cc <- d$care_cell
      if (is.null(cc) || NROW(cc) != n || NCOL(cc) != (if (pair) 2 else 1)) {
        stop('calib_prepare_inner_data: ', nm, '$care_cell must give the cell of every child (',
             if (pair) 'n x 2 matrix' else 'one per row', ') when care_cells = TRUE.')
      }
      cc <- matrix(as.integer(cc), n)
      if (anyNA(cc[nc, ]) || any(cc[nc, ] < 1)) {
        stop('calib_prepare_inner_data: ', nm, '$care_cell must be a positive integer for every ',
             'child outside caregiver units.')
      }
      cc1 <- cc[, 1]
      if (pair) cc2 <- cc[, 2]
    }
    if (isTRUE(control$emp_cells)) {
      ecell <- as.integer(d$emp_cell)
      if (length(ecell) != n || anyNA(ecell[nc]) || any(ecell[nc] < 1)) {
        stop('calib_prepare_inner_data: ', nm, '$emp_cell must be a positive integer for every ',
             'row outside caregiver units when emp_cells = TRUE.')
      }
      fv <- !duplicated(paste(fam[nc], ecell[nc], sep = '\r'))
      if (anyDuplicated(fam[nc][fv]) > 0) {
        stop('calib_prepare_inner_data: ', nm, '$emp_cell varies within a real family.')
      }
    }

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
      hh = hh, b1 = b1, b2 = b2, X1 = X1, X2 = X2, Z = as.data.frame(d$Z), NI = d$NI,
      cc1 = cc1, cc2 = cc2, ecell = ecell
    )
  }

  # Booster weights: care weights normalized to mean 1 over booster rows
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

  n_cells_of <- function(fields) {
    v <- unlist(lapply(types, function(tp) unlist(lapply(fields, function(f) tp[[f]][tp$nc]))))
    if (length(v) == 0) 0L else max(v)
  }
  list(types = types, x_obs = x_obs, care_design = care_design, emp_design = emp_design,
       care_features = care_features, emp_features = emp_features,
       n_care_cells = n_cells_of(c('cc1', 'cc2')), n_emp_cells = n_cells_of('ecell'))
}



calib_set_V <- function(prep, beta, rho, lambda, NI = NULL) {

  #----------------------------------------------------------------------------
  # Attach V = beta u_rho(NI) (all choices) and V / lambda at the observed
  # nest (non-caregiver and caregiver rows) to every prepared type.
  #
  # Params:
  #   - prep (list): prepared data
  #   - beta, rho, lambda (dbl): outer parameters
  #   - NI (list): optional NI matrices by type replacing the stored ones
  #
  # Returns: (list) prep with V, Vobs_nc, Vobs_cg per type
  #----------------------------------------------------------------------------

  for (nm in names(prep$types)) {
    tp <- prep$types[[nm]]
    ni <- if (!is.null(NI) && !is.null(NI[[nm]])) NI[[nm]] else tp$NI
    if (!identical(dim(ni), c(tp$n, tp$K))) {
      stop('calib_set_V: NI for ', nm, ' must be ', tp$n, ' x ', tp$K, '.')
    }
    V <- calib_crra_V(ni, beta, rho)
    Vobs <- matrix(0, tp$n, tp$ncell)
    for (e in 1:3) {
      r <- which(tp$e_obs == e)
      if (length(r) > 0) Vobs[r, ] <- V[r, tp$nest_cols[[e]], drop = FALSE] / lambda
    }
    tp$V <- V
    tp$Vobs_nc <- Vobs[tp$nc, , drop = FALSE]
    tp$Vobs_cg <- Vobs[tp$cg_rows, , drop = FALSE]
    prep$types[[nm]] <- tp
  }
  prep
}



calib_care_margins_all <- function(structure, leafval, prep, kernels = NULL, delta_cell = NULL) {

  #----------------------------------------------------------------------------
  # Booster margins a(X, e) of every child at every nest e (Step 2 input).
  # Caregiver rows get zeros (their care model is constants only).
  #
  # Params:
  #   - structure (list): care tree table, or NULL (constants-only model)
  #   - leafval (dbl matrix): care leaf values
  #   - prep (list): prepared data
  #   - kernels (list): calib_care_kernels() or NULL (R code)
  #   - delta_cell (dbl array): 3 x n_cells x 13 intercepts by nest and the
  #       child's cell (control$care_cells), added to the margins; NULL = none
  #
  # Returns: (list) by type: A1, A2 (lists of three n x 13 matrices by nest;
  #   A2 NULL for c1)
  #----------------------------------------------------------------------------

  lapply(prep$types, function(tp) {
    one <- function(X, cell) {
      lapply(1:3, function(e) {
        A <- matrix(0, tp$n, 13)
        if (!is.null(structure) && length(tp$nc) > 0) {
          x <- calib_build_design(calib_with_emp(as.data.frame(X)[tp$nc, , drop = FALSE], e),
                                  prep$care_features, prep$care_design)$x
          A[tp$nc, ] <- calib_tree_margin(structure, leafval, x, kernels = kernels)
        }
        if (!is.null(delta_cell) && length(tp$nc) > 0) {
          if (is.null(cell)) {
            stop('calib_care_margins_all: the model has care intercepts by cell but the data ',
                 'have no care_cell.')
          }
          A[tp$nc, ] <- A[tp$nc, ] + calib_care_cell_margin(delta_cell, e, cell[tp$nc])
        }
        A
      })
    }
    list(A1 = one(tp$X1, tp$cc1), A2 = if (tp$pair) one(tp$X2, tp$cc2) else NULL)
  })
}



calib_care_utility <- function(tp, mg, const, lambda, maps) {

  #----------------------------------------------------------------------------
  # Care-and-budget utility U_{e,c} (alpha scale) of every choice for one
  # type: lambda (a + delta [+ kappa~]) + V for non-caregiver rows;
  # lambda (delta^cg [+ phi^cg 1[c1 = c2]]) + V for caregiver rows.
  #
  # Params:
  #   - tp (list): prepared type with V
  #   - mg (list): margins of this type (calib_care_margins_all())
  #   - const (list): constants layer
  #   - lambda (dbl): nest parameter
  #   - maps (list): calib_cell_maps()
  #
  # Returns: (dbl matrix) n x K utilities in catalog order
  #----------------------------------------------------------------------------

  U <- matrix(0, tp$n, tp$K)
  kap <- calib_kappa_matrix(const$theta, const$phi, maps)
  cgr <- tp$cg_rows
  for (e in 1:3) {
    wcg <- if (e == 1) 1 else 2
    D <- matrix(const$delta[e, ], tp$n, 13, byrow = TRUE)
    if (length(cgr) > 0) D[cgr, ] <- rep(const$delta_cg[wcg, ], each = length(cgr))
    if (!tp$pair) {
      Za <- mg$A1[[e]] + D
    } else {
      A1 <- mg$A1[[e]] + D
      A2 <- mg$A2[[e]] + D
      KP <- matrix(kap[e, ], tp$n, 169, byrow = TRUE)
      if (length(cgr) > 0) KP[cgr, ] <- rep(const$phi_cg[wcg] * maps$Fv, each = length(cgr))
      Za <- A1[, maps$c1, drop = FALSE] + A2[, maps$c2, drop = FALSE] + KP
    }
    cols <- tp$nest_cols[[e]]
    U[, cols] <- lambda * Za + tp$V[, cols, drop = FALSE]
  }
  U
}



calib_emp_alpha_rows <- function(emp, delta_emp, prep, emp_design, kernels = NULL) {

  #----------------------------------------------------------------------------
  # Employment preferences a_e = alpha^E_e(Z) + delta^E_{g,e} on every unit
  # row (none = 0); caregiver rows get 0 (their nest is pinned).
  #
  # Params:
  #   - emp (list): employment fit (structure, leafval; delta_cell, cells x
  #       3 constants by family cell, when fitted)
  #   - delta_emp (dbl matrix): group x 3 constants
  #   - prep (list): prepared data
  #   - emp_design (list): stored employment design
  #   - kernels (list): calib_care_kernels() or NULL (R code)
  #
  # Returns: (list) by type, n x 3 matrices (columns none, pt, ft)
  #----------------------------------------------------------------------------

  lapply(prep$types, function(tp) {
    a <- matrix(0, tp$n, 3, dimnames = list(NULL, c('none', 'pt', 'ft')))
    nc <- tp$nc
    if (length(nc) == 0) return(a)
    if (!is.null(emp$structure)) {
      x <- calib_build_design(tp$Z[nc, , drop = FALSE], prep$emp_features, emp_design)$x
      F <- calib_tree_margin(emp$structure, emp$leafval, x, kernels = kernels)
      a[nc, ] <- F - F[, 1]
    }
    g <- tp$group[nc]
    unknown <- setdiff(unique(g), rownames(delta_emp))
    if (length(unknown) > 0) {
      stop('calib_emp_alpha_rows: targeting groups without fitted constants: ',
           paste(unknown, collapse = ', '), '.')
    }
    a[nc, ] <- a[nc, ] + delta_emp[g, , drop = FALSE]
    # Additive constants by family cell (control$emp_cells)
    if (!is.null(emp$delta_cell)) {
      cell <- tp$ecell[nc]
      if (is.null(cell) || anyNA(cell) || any(cell < 1 | cell > nrow(emp$delta_cell))) {
        stop('calib_emp_alpha_rows: the model has employment constants by cell; the data need ',
             'emp_cell in 1..', nrow(emp$delta_cell), '.')
      }
      a[nc, ] <- a[nc, ] + emp$delta_cell[cell, , drop = FALSE]
    }
    a
  })
}



fit_calibration_inner <- function(data, beta, rho, lambda, structure = NULL, control = list()) {

  #----------------------------------------------------------------------------
  # Inner loop of the demand calibration (Steps 1-4) at given (beta, rho,
  # lambda).
  #
  # Params:
  #   - data (list): input by parent-unit type (see file header)
  #   - beta (dbl): utility scale on net income
  #   - rho (dbl): CRRA curvature
  #   - lambda (dbl): nest dissimilarity parameter in (0, 1]
  #   - structure (list): NULL (select tree structures), or a previous
  #     fit_calibration_inner() result whose tree splits are kept (Part 5.2:
  #     leaf values and constants are refit). Its control settings are the
  #     defaults for this call
  #   - control (list): settings (calib_inner_control())
  #
  # Returns: (list, class 'calib_inner_fit') beta, rho, lambda, control,
  #   care (tree table, leaf values, design, rounds, stop reason, TV history,
  #   TV and LL reached), constants (a-scale delta, theta, phi, delta_cg,
  #   phi_cg; with care_cells also delta_cell, 3 x cells x 13, and
  #   delta_pooled; multiply by lambda for the alpha scale), emp (tree table,
  #   leaf values, design, CV results; delta_cell with emp_cells), delta_emp
  #   (group x 3), cells (cell tables, with care_cells / emp_cells), exactness (max
  #   absolute share residuals), diagnostics (tables), margins (care margins
  #   of the training rows at every nest, reusable by
  #   predict_calibration_inner() on the same data), timing
  #----------------------------------------------------------------------------

  t_start <- Sys.time()
  if (!(lambda > 0 && lambda <= 1)) stop('fit_calibration_inner: lambda must be in (0, 1].')
  base_control <- structure$control %||% list()
  base_control[names(control)] <- control
  control <- calib_inner_control(base_control)
  maps <- calib_cell_maps()

  if (control$verbose) {
    cat(sprintf('Calibration inner loop: beta = %.6g, rho = %.4f, lambda = %.3f%s\n', beta, rho,
                lambda, if (is.null(structure)) '' else ' (frozen tree structure)'))
  }

  prep <- calib_prepare_inner_data(data, control, care_design = structure$care$design,
                                   emp_design = structure$emp$design)
  prep <- calib_set_V(prep, beta, rho, lambda)

  #--- Step 1: care
  t1 <- Sys.time()
  care <- calib_fit_care(prep, maps, control, structure = structure$care)
  t_care <- as.numeric(difftime(Sys.time(), t1, units = 'secs'))

  #--- Step 2: inclusive values at every nest
  margins <- calib_care_margins_all(care$structure, care$leafval, prep, calib_kernels_for(control),
                                    delta_cell = care$const$delta_cell)
  fam <- calib_family_rows(prep)
  offset <- list()
  for (nm in names(prep$types)) {
    tp <- prep$types[[nm]]
    U <- calib_care_utility(tp, margins[[nm]], care$const, lambda, maps)
    pr <- compute_nested_probs(U, matrix(0, tp$n, 3), lambda,
                               get_choice_catalog(if (tp$pair) 2 else 1)$employment_choice,
                               family_id = tp$fam, m = tp$m)
    offset[[nm]] <- lambda * pr$I_family[fam[[nm]]$row, , drop = FALSE]
  }

  #--- Step 3: employment, one row per real non-caregiver family
  t3 <- Sys.time()
  z_fam <- do.call(rbind, lapply(names(prep$types), function(nm) {
    prep$types[[nm]]$Z[fam[[nm]]$row, prep$emp_features, drop = FALSE]
  }))
  bd <- calib_build_design(z_fam, prep$emp_features, prep$emp_design)
  prep$emp_design <- bd$design
  off <- do.call(rbind, offset)
  y <- unlist(lapply(fam, `[[`, 'e_obs'), use.names = FALSE)
  W <- unlist(lapply(fam, `[[`, 'W'), use.names = FALSE)
  grp <- unlist(lapply(fam, `[[`, 'group'), use.names = FALSE)
  hh <- unlist(lapply(fam, `[[`, 'hh'), use.names = FALSE)
  emp <- calib_fit_employment(bd$x, off, y, W, hh, control, structure = structure$emp)
  aE <- emp$margin - emp$margin[, 1]
  t_emp <- as.numeric(difftime(Sys.time(), t3, units = 'secs'))

  #--- Step 4: employment constants by targeting group (care constants were
  # solved exactly at the end of Step 1)
  # (with emp_cells: plus additive constants by family cell, shares exact by
  # group and by cell)
  groups <- sort(unique(grp))
  if (isTRUE(control$emp_cells)) {
    ecell <- unlist(lapply(fam, `[[`, 'cell'), use.names = FALSE)
    ec <- calib_solve_employment_cell_constants(aE + off, y, W, grp, groups, ecell,
                                                prep$n_emp_cells, control$cell_min_n,
                                                control$cell_pseudo_n, control$const_tol,
                                                control$const_max_iter)
  } else {
    ec <- calib_solve_employment_constants(aE + off, y, W, grp, groups, control$const_tol,
                                           control$const_max_iter)
  }

  fit <- list(
    beta = beta, rho = rho, lambda = lambda, control = control,
    care = list(structure = care$structure, leafval = care$leafval, block_rounds = care$block_rounds,
                design = prep$care_design, n_rounds = care$n_rounds, stop_reason = care$stop_reason,
                history = care$history, tv = care$tv, tv_by_type = care$tv_by_type, ll = care$ll,
                solver = care$info, solver_cg = care$info_cg),
    constants = care$const,
    emp = list(structure = emp$structure, leafval = emp$leafval, params = emp$params, cv = emp$cv,
               n_rounds = emp$n_rounds, design = prep$emp_design, delta_cell = ec$delta_cell),
    delta_emp = ec$delta,
    margins = margins
  )
  # Intercept-by-cell models: cell tables (sizes, shrunk cells) and the
  # largest residual of the solved share equations
  if (!is.null(care$cells) || !is.null(ec$cells)) {
    fit$cells <- list(care = care$cells$info, care_max_resid = care$cells$max_resid,
                      emp = ec$cells, emp_max_resid = ec$max_resid)
  }
  class(fit) <- 'calib_inner_fit'

  #--- Check: exactness on the fitted model's own predictions
  pred <- predict_calibration_inner(fit, data, margins = margins)
  diag <- calib_inner_diagnostics(pred, data)
  fit$diagnostics <- diag
  fit$exactness <- diag$max_residual
  fit$flat_income_share <- diag$flat_income_share
  fit$timing <- c(care = t_care, employment = t_emp,
                  total = as.numeric(difftime(Sys.time(), t_start, units = 'secs')))

  if (control$verbose) {
    mr <- diag$max_residual
    cat(sprintf(paste0('  employment: %d rounds (depth %s, mcw %s); exactness max |residual|: ',
                       'care %.2e, concordance %.2e, caregiver %.2e, employment %.2e\n'),
                emp$n_rounds, emp$params$max_depth %||% '-', emp$params$min_child_weight %||% '-',
                mr$care_share, mr$concordance, mr$caregiver, mr$employment))
    cat(sprintf('  done in %.1f s (care %.1f s, employment %.1f s)\n', fit$timing['total'],
                t_care, t_emp))
  }
  fit
}



predict_calibration_inner <- function(fit, data, NI = NULL, margins = NULL) {

  #----------------------------------------------------------------------------
  # Model quantities of a fitted inner loop on (possibly perturbed) budgets:
  # care-and-budget utility U, employment preferences a_emp, and the
  # nested-logit probabilities (compute_nested_probs()) by type. Caregiver
  # units are pinned to their observed nest.
  #
  # Params:
  #   - fit (calib_inner_fit): fit_calibration_inner() result
  #   - data (list): input by type (labels and care weights not needed)
  #   - NI (list): optional NI matrices by type replacing data[[type]]$NI
  #     (e.g. perturbed costs for the outer-loop elasticities)
  #   - margins (list): optional care margins (calib_care_margins_all() or
  #     fit$margins when data are the training data); recomputed if NULL
  #
  # Returns: (list) by type: U (n x K), a_emp (n x 3), probs
  #   (compute_nested_probs() output), plus element 'margins' (reusable)
  #----------------------------------------------------------------------------

  # Per-family inversion (Experiment 3): the preference terms are stored per
  # row (invert_calibration_alphas.R)
  if (inherits(fit, 'calib_inversion_fit')) {
    return(predict_calibration_inversion(fit, data, NI = NI))
  }

  maps <- calib_cell_maps()
  prep <- calib_prepare_inner_data(data, fit$control, care_design = fit$care$design,
                                   emp_design = fit$emp$design, require_labels = FALSE,
                                   build_care_design = FALSE)
  prep <- calib_set_V(prep, fit$beta, fit$rho, fit$lambda, NI)
  if (is.null(margins)) {
    margins <- calib_care_margins_all(fit$care$structure, fit$care$leafval, prep,
                                      calib_kernels_for(fit$control),
                                      delta_cell = fit$constants$delta_cell)
  }
  a_rows <- calib_emp_alpha_rows(fit$emp, fit$delta_emp, prep, fit$emp$design,
                                 calib_kernels_for(fit$control))

  out <- list()
  for (nm in names(prep$types)) {
    tp <- prep$types[[nm]]
    U <- calib_care_utility(tp, margins[[nm]], fit$constants, fit$lambda, maps)
    fixed <- rep(NA_character_, tp$n)
    fixed[tp$cg_rows] <- c('none', 'pt', 'ft')[tp$e_obs[tp$cg_rows]]
    probs <- compute_nested_probs(U, a_rows[[nm]], fit$lambda,
                                  get_choice_catalog(if (tp$pair) 2 else 1)$employment_choice,
                                  family_id = tp$fam, m = tp$m, fixed_emp = fixed)
    out[[nm]] <- list(U = U, a_emp = a_rows[[nm]], probs = probs)
  }
  out$margins <- margins
  out
}



calib_inner_diagnostics <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Weighted fit diagnostics of model predictions against the data:
  # employment shares by targeting group (real families, caregiver units
  # excluded, w_emp), child care shares within the observed nest (child
  # weights; non-caregiver by nest, caregiver units by work status),
  # same-type and same-cell concordance (pair weights, non-caregiver), care
  # shares mixed over the model's employment distribution, and the weighted
  # share of non-caregiver units whose net income does not vary with
  # employment (memo 2.1).
  #
  # Params:
  #   - pred (list): predict_calibration_inner() output
  #   - data (list): input by type (labels needed for the care tables)
  #
  # Returns: (list) employment, care_obs, concordance, caregiver_tie,
  #   care_mixed (data frames), max_residual (list: care_share, concordance,
  #   caregiver, employment), flat_income_share (dbl)
  #----------------------------------------------------------------------------

  maps <- calib_cell_maps()
  states <- c('none', 'pt', 'ft')
  classes <- paste(CHILD_CARE_CHOICES$ecec_type, CHILD_CARE_CHOICES$hours_choice, sep = ' | ')
  emp_rows <- list(); care_rows <- list(); conc_rows <- list(); tie_rows <- list()
  mixed_rows <- list(); flat_num <- 0; flat_den <- 0

  for (nm in setdiff(names(pred), 'margins')) {
    d <- data[[nm]]
    pr <- pred[[nm]]$probs
    n <- nrow(pr$p)
    pair <- ncol(pr$p) == 507
    nest_cols <- lapply(states, function(s) {
      which(get_choice_catalog(if (pair) 2 else 1)$employment_choice == s)
    })
    e_obs <- match(as.character(d$e_obs), states)
    cg <- rep_len(as.logical(d$caregiver %||% FALSE), n)
    group <- as.character(d$group %||% rep('all', n))
    m <- rep_len(as.integer(d$m %||% (if (pair) 2L else 1L)), n)
    mm <- pmax(m, 2)
    w_care <- d$w_care %||% rep(1, n)
    w_emp <- d$w_emp %||% (if (pair) w_care * (mm - 1) / choose(mm, 2) else w_care)
    nch <- if (pair) 2 else 1
    w_child <- if (is.null(d$w_child)) matrix(w_care, n, nch) else matrix(d$w_child, n, nch)

    # Employment (rows of a family share P_f(e); w_emp sums to W_f)
    nc <- which(!cg)
    Y <- matrix(0, n, 3); Y[cbind(seq_len(n), e_obs)] <- 1
    emp_rows[[nm]] <- data.frame(group = group[nc], w = w_emp[nc],
                                 obs = Y[nc, , drop = FALSE], model = pr$p_emp[nc, , drop = FALSE])

    # Net income flat in employment: every cell equal across nests (within $1)
    NI <- d$NI
    flat <- rowSums(abs(NI[, nest_cols[[2]], drop = FALSE] - NI[, nest_cols[[1]], drop = FALSE]) +
                      abs(NI[, nest_cols[[3]], drop = FALSE] - NI[, nest_cols[[1]], drop = FALSE])) <
      ncol(NI)
    flat_num <- flat_num + sum(w_emp[nc] * flat[nc]); flat_den <- flat_den + sum(w_emp[nc])

    # Model care probabilities within the observed nest, and mixed over P(e)
    P_obs <- matrix(0, n, if (pair) 169 else 13)
    P_mix <- matrix(0, n, if (pair) 169 else 13)
    for (e in 1:3) {
      r <- which(e_obs == e)
      if (length(r) > 0) P_obs[r, ] <- pr$p_care_given_emp[r, nest_cols[[e]], drop = FALSE]
      P_mix <- P_mix + pr$p[, nest_cols[[e]], drop = FALSE]
    }
    lab <- d$labels
    if (is.null(lab)) next
    kind <- ifelse(cg, 'caregiver', 'parent')
    cell <- ifelse(cg, ifelse(e_obs > 1, 'working', 'not_working'), states[e_obs])
    Ms <- if (pair) list(maps$M1, maps$M2) else list(diag(13))
    for (k in seq_len(nch)) {
      care_rows[[paste(nm, k)]] <- data.frame(kind = kind, cell = cell, w = w_child[, k],
                                              label = lab %*% Ms[[k]], model = P_obs %*% Ms[[k]],
                                              mixed = P_mix %*% Ms[[k]])
    }
    if (pair) {
      S <- cbind(maps$Tm, maps$Fv)
      conc_rows[[nm]] <- data.frame(kind = kind, cell = cell, w = w_care,
                                    label = lab %*% S, model = P_obs %*% S)
    }
  }

  # Employment table
  er <- do.call(rbind, emp_rows)
  emp_tab <- function(df, g) {
    data.frame(group = g, weight = sum(df$w),
               obs_none = sum(df$w * df$obs.1) / sum(df$w), obs_pt = sum(df$w * df$obs.2) / sum(df$w),
               obs_ft = sum(df$w * df$obs.3) / sum(df$w),
               model_none = sum(df$w * df$model.none) / sum(df$w),
               model_pt = sum(df$w * df$model.pt) / sum(df$w),
               model_ft = sum(df$w * df$model.ft) / sum(df$w))
  }
  employment <- do.call(rbind, c(lapply(sort(unique(er$group)), function(g) emp_tab(er[er$group == g, ], g)),
                                 list(emp_tab(er, 'all'))))
  emp_resid <- max(abs(as.matrix(employment[, c('model_none', 'model_pt', 'model_ft')]) -
                         as.matrix(employment[, c('obs_none', 'obs_pt', 'obs_ft')])))

  out <- list(employment = employment, flat_income_share = if (flat_den > 0) flat_num / flat_den else NA)
  if (length(care_rows) == 0) {
    out$max_residual <- list(care_share = NA, concordance = NA, caregiver = NA, employment = emp_resid)
    return(out)
  }

  # Care shares within the observed nest
  cr <- do.call(rbind, care_rows)
  lab_m <- as.matrix(cr[, grep('^label', names(cr))])
  mod_m <- as.matrix(cr[, grep('^model', names(cr))])
  mix_m <- as.matrix(cr[, grep('^mixed', names(cr))])
  key <- paste(cr$kind, cr$cell, sep = '|')
  wl <- rowsum(cr$w * lab_m, key); wm <- rowsum(cr$w * mod_m, key); ws <- rowsum(cr$w, key)[, 1]
  care_obs <- data.frame(kind = sub('\\|.*', '', rep(rownames(wl), 13)),
                         cell = sub('.*\\|', '', rep(rownames(wl), 13)),
                         class = rep(classes, each = nrow(wl)),
                         label = as.vector(wl / ws), model = as.vector(wm / ws))
  care_obs$diff <- care_obs$model - care_obs$label

  # Care shares mixed over the model's employment (all children)
  care_mixed <- data.frame(class = classes, label = colSums(cr$w * lab_m) / sum(cr$w),
                           model_mixed = colSums(cr$w * mix_m) / sum(cr$w))

  # Concordance (pairs)
  concordance <- NULL; caregiver_tie <- NULL
  conc_resid <- 0; tie_resid <- 0
  if (length(conc_rows) > 0) {
    cc <- do.call(rbind, conc_rows)
    lab_c <- as.matrix(cc[, grep('^label', names(cc))])
    mod_c <- as.matrix(cc[, grep('^model', names(cc))])
    key <- paste(cc$kind, cc$cell, sep = '|')
    wl <- rowsum(cc$w * lab_c, key); wm <- rowsum(cc$w * mod_c, key); ws <- rowsum(cc$w, key)[, 1]
    stat <- c(paste('same type:', maps$types), 'same cell')
    tab <- data.frame(kind = sub('\\|.*', '', rep(rownames(wl), length(stat))),
                      cell = sub('.*\\|', '', rep(rownames(wl), length(stat))),
                      stat = rep(stat, each = nrow(wl)),
                      label = as.vector(wl / ws), model = as.vector(wm / ws))
    tab$diff <- tab$model - tab$label
    concordance <- tab[tab$kind == 'parent', ]
    caregiver_tie <- tab[tab$kind == 'caregiver' & tab$stat == 'same cell', ]
    conc_resid <- max(c(0, abs(concordance$diff)))
    tie_resid <- max(c(0, abs(caregiver_tie$diff)))
  }

  out$care_obs <- care_obs
  out$care_mixed <- care_mixed
  out$concordance <- concordance
  out$caregiver_tie <- caregiver_tie
  out$max_residual <- list(
    care_share = max(c(0, abs(care_obs$diff[care_obs$kind == 'parent']))),
    concordance = conc_resid,
    caregiver = max(c(0, abs(care_obs$diff[care_obs$kind == 'caregiver']), tie_resid)),
    employment = emp_resid
  )
  out
}
