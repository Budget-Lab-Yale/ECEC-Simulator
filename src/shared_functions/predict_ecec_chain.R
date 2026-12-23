#------------------------------------------------------------------------------
# predict_ecec_chain.R
#
# Applies the fitted ECEC imputation chain to child and pair feature tables
# and assembles:
#   - per-child marginals over care classes:  A(type) x C1(hours | type)
#   - per-pair joints over (younger class, older class). With the reversed
#     stages BR / C2R fitted (production since Nov 12, 2026), the joint is the
#     symmetric average of the two conditioning orders:
#       1/2 [A(o) C1(o) B(y | o) C2(y | o) + A(y) C1(y) BR(o | y) C2R(o | y)]
#     Without them it is the older-first chain alone (pinned D3). Stored
#     youngest-first (pinned D6: child_id_1 = younger child = 2a/3b child
#     slot 1)
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



predict_ecec_chain <- function(stages, child_features, pair_features, chunk_size = 5000,
                               symmetric = !is.null(stages$BR) && !is.null(stages$C2R),
                               marginal_matrix = NULL) {

  #----------------------------------------------------------------------------
  # Predict marginals for every child and joints for every pair.
  #
  # Params:
  #   - stages (list): fitted stages A, C1, B, C2[, BR, C2R]
  #     (fit_ecec_stage objects)
  #   - child_features (df): build_ecec_features() output (complete rows)
  #   - pair_features (df): build_ecec_pairs() output (complete rows)
  #   - chunk_size (int): pairs per prediction chunk (bounds memory)
  #   - symmetric (logical): average the older-first and younger-first
  #     chains (requires stages BR and C2R); default TRUE when they exist
  #   - marginal_matrix (matrix): the children's A x C1 marginals when the
  #     caller already has them (predict_ecec_marginals() of these stages on
  #     child_features, rows in its order); NULL = predict them here
  #
  # Returns: (list) With elements:
  #   - marginals (data.table): hh_id, parent_unit_id, child_id,
  #     child_weight, ecec_choice, ecec_hours_choice, p_enrollment
  #   - marginal_matrix (matrix): children x classes (rows = child_features)
  #   - joint (data.table): hh_id, parent_unit_id, child_id_1, child_id_2,
  #     ecec_choice_1, ecec_hours_choice_1, ecec_choice_2,
  #     ecec_hours_choice_2, p_joint (youngest-first)
  #   - implied_younger (matrix): pairs x classes chain-implied marginal of
  #     the younger child (rows = pair_features)
  #   - implied_older (matrix): pairs x classes chain-implied marginal of
  #     the older child (rows = pair_features)
  #----------------------------------------------------------------------------

  if (symmetric && (is.null(stages$BR) || is.null(stages$C2R))) {
    stop('predict_ecec_chain: symmetric = TRUE needs fitted stages BR and C2R. ',
         'Fit the chain with specs that include BR and C2R (get_ecec_production_specs()).')
  }

  # xgboost prediction threads set once for the whole chain, not per call
  xgb_threads <- hold_ecec_xgb_threads(stages)
  on.exit(release_ecec_xgb_threads(xgb_threads), add = TRUE)

  specs <- get_ecec_imputation_specs()
  classes <- specs$classes
  class_names <- paste(classes$ecec_type, classes$hours_choice, sep = '_')
  K <- nrow(classes)

  #--------------------------
  # Child marginals: A x C1
  #--------------------------

  if (is.null(marginal_matrix)) {
    marginal_matrix <- predict_ecec_marginals(stages, child_features, specs)
  } else if (!identical(dim(marginal_matrix), c(nrow(child_features), K))) {
    stop('predict_ecec_chain: marginal_matrix is ', nrow(marginal_matrix), ' x ', ncol(marginal_matrix),
         '; expected one row per child and one column per care class (', nrow(child_features), ' x ', K, ').')
  }

  marginals <- data.table::data.table(
    hh_id          = rep(child_features$hh_id, times = K),
    parent_unit_id = rep(child_features$parent_unit_id, times = K),
    child_id       = rep(child_features$child_id, times = K),
    child_weight   = rep(child_features$child_weight, times = K),
    ecec_choice       = rep(classes$ecec_type, each = nrow(child_features)),
    ecec_hours_choice = rep(classes$hours_choice, each = nrow(child_features)),
    p_enrollment   = as.vector(marginal_matrix)
  )
  data.table::setorder(marginals, hh_id, parent_unit_id, child_id, ecec_choice, ecec_hours_choice)

  #--------------------------
  # Pair joints (chunked)
  #--------------------------

  if (nrow(pair_features) == 0) {
    return(list(marginals = marginals, marginal_matrix = marginal_matrix,
                joint = data.table::data.table(), implied_younger = matrix(0, 0, K),
                implied_older = matrix(0, 0, K)))
  }

  # Older child's A x C1 marginal, looked up by child key
  child_key <- paste(child_features$hh_id, child_features$parent_unit_id, child_features$child_id)
  older_idx <- match(paste(pair_features$hh_id, pair_features$parent_unit_id, pair_features$child_id_o), child_key)
  younger_idx <- match(paste(pair_features$hh_id, pair_features$parent_unit_id, pair_features$child_id_y), child_key)
  if (anyNA(older_idx) || anyNA(younger_idx)) {
    stop('predict_ecec_chain: ', sum(is.na(older_idx) | is.na(younger_idx)), ' pairs reference a child ',
         'missing from child_features. Build both tables from the same feature set.')
  }

  # Younger-first pair rows for the reversed stages (same row order)
  if (symmetric) {
    pair_rev <- reverse_ecec_pairs(pair_features, child_features, specs$features$A)
    stages_rev <- list(B = stages$BR, C2 = stages$C2R)
  }

  chunks <- split(seq_len(nrow(pair_features)), ceiling(seq_len(nrow(pair_features)) / chunk_size))
  joint_parts <- vector('list', length(chunks))
  implied_y_parts <- vector('list', length(chunks))
  implied_o_parts <- vector('list', length(chunks))

  for (ci in seq_along(chunks)) {
    rows <- chunks[[ci]]
    pf <- pair_features[rows, , drop = FALSE]
    m_o <- marginal_matrix[older_idx[rows], , drop = FALSE]
    J <- predict_ecec_pair_joint(stages, pf, m_o, specs)   # n x K_o x K_y
    if (symmetric) {
      # Reversed chain gives n x K_y (conditioning) x K_o (predicted);
      # transpose to n x K_o x K_y before averaging
      m_y <- marginal_matrix[younger_idx[rows], , drop = FALSE]
      J_rev <- predict_ecec_pair_joint(stages_rev, pair_rev[rows, , drop = FALSE], m_y, specs)
      J <- 0.5 * (J + aperm(J_rev, c(1, 3, 2)))
    }
    implied_y_parts[[ci]] <- apply(J, c(1, 3), sum)
    implied_o_parts[[ci]] <- apply(J, c(1, 2), sum)
    joint_parts[[ci]] <- format_ecec_pair_joint(J, pf, classes)
  }

  implied_younger <- do.call(rbind, implied_y_parts)
  implied_older <- do.call(rbind, implied_o_parts)
  colnames(implied_younger) <- class_names
  colnames(implied_older) <- class_names

  list(
    marginals       = marginals,
    marginal_matrix = marginal_matrix,
    joint           = data.table::rbindlist(joint_parts),
    implied_younger = implied_younger,
    implied_older   = implied_older
  )
}



predict_ecec_marginals <- function(stages, child_features, specs) {

  #----------------------------------------------------------------------------
  # Child-level class probabilities A(type) x C1(hours | type).
  #
  # Params:
  #   - stages (list): fitted stages (A, C1 used)
  #   - child_features (df): child feature rows
  #   - specs (list): get_ecec_imputation_specs() output
  #
  # Returns: (matrix) n_children x n_classes, columns in catalog class order
  #----------------------------------------------------------------------------

  classes <- specs$classes
  n <- nrow(child_features)
  pA <- predict_ecec_stage(stages$A, child_features)

  out <- matrix(0, nrow = n, ncol = nrow(classes),
                dimnames = list(NULL, paste(classes$ecec_type, classes$hours_choice, sep = '_')))

  # Hours given each non-parental type, first role
  for (tp in specs$hours_types) {
    nd <- child_features
    nd$ecec_type <- factor(tp, levels = specs$hours_types)
    p_hours <- predict_ecec_stage(stages$C1, nd)
    for (h in specs$hours_levels) {
      k <- which(classes$ecec_type == tp & classes$hours_choice == h)
      out[, k] <- pA[, tp] * p_hours[, h]
    }
  }
  for (tp in specs$no_hours_types) {
    k <- which(classes$ecec_type == tp)
    out[, k] <- pA[, tp]
  }

  out
}



predict_ecec_marginals_reusing <- function(stages, child_features, specs, known_features = NULL,
                                           known_marginals = NULL) {

  #----------------------------------------------------------------------------
  # predict_ecec_marginals(), predicting only the rows that are not already
  # known. A child's marginal depends on its own row of features and on
  # nothing else (stages A and C1 predict row by row), so a row whose features
  # all equal the same row of known_features has known_marginals' row as its
  # prediction. Features compared: everything stages A and C1 read (their
  # feature lists and baseline groups), except the care type that
  # predict_ecec_marginals() sets itself.
  #
  # Params:
  #   - stages (list): fitted stages (A, C1 used)
  #   - child_features (df): child feature rows to predict
  #   - specs (list): get_ecec_imputation_specs() output
  #   - known_features (df): child feature rows, same children in the same
  #       order, at which the marginals are known; NULL = predict every row
  #   - known_marginals (matrix): predict_ecec_marginals() of these stages on
  #       known_features
  #
  # Returns: (matrix) n_children x n_classes, as predict_ecec_marginals()
  #----------------------------------------------------------------------------

  if (is.null(known_features) || is.null(known_marginals)) {
    return(predict_ecec_marginals(stages, child_features, specs))
  }
  n <- nrow(child_features)
  if (nrow(known_features) != n || nrow(known_marginals) != n) {
    stop('predict_ecec_marginals_reusing: known_features (', nrow(known_features), ' rows) and known_marginals (',
         nrow(known_marginals), ' rows) must have one row per row of child_features (', n, ').')
  }

  cols <- setdiff(unique(c(stages$A$features, stages$C1$features, stages$A$baseline_by, stages$C1$baseline_by)),
                  'ecec_type')
  same <- rep(TRUE, n)
  for (col in cols) {
    a <- child_features[[col]]
    b <- known_features[[col]]
    if (is.null(a) || is.null(b)) {
      stop('predict_ecec_marginals_reusing: feature ', col, ' is missing from a feature table.')
    }
    if (is.factor(a)) a <- as.character(a)
    if (is.factor(b)) b <- as.character(b)
    equal <- (a == b) | (is.na(a) & is.na(b))
    equal[is.na(equal)] <- FALSE
    same <- same & equal
  }

  out <- known_marginals
  predict_rows <- which(!same)
  if (length(predict_rows) > 0) {
    out[predict_rows, ] <- predict_ecec_marginals(stages, child_features[predict_rows, , drop = FALSE], specs)
  }
  out
}



predict_ecec_pair_joint <- function(stages, pair_features, m_o, specs) {

  #----------------------------------------------------------------------------
  # Joint over (conditioning class, predicted class) for a set of pairs:
  # m_o x B x C2. Older-first with stages B / C2 and the older child's
  # marginal; younger-first with stages BR / C2R (passed as B / C2), a
  # reverse_ecec_pairs() table, and the younger child's marginal.
  #
  # Params:
  #   - stages (list): fitted stages (B, C2 used)
  #   - pair_features (df): pair rows
  #   - m_o (matrix): conditioning child's A x C1 marginal (pairs x classes)
  #   - specs (list): get_ecec_imputation_specs() output
  #
  # Returns: (array) n_pairs x K (conditioning class) x K (predicted class)
  #----------------------------------------------------------------------------

  classes <- specs$classes
  K <- nrow(classes)
  n <- nrow(pair_features)
  J <- array(0, dim = c(n, K, K))

  for (ko in seq_len(K)) {
    nd <- pair_features
    nd$older_type  <- factor(classes$ecec_type[ko], levels = specs$types)
    nd$older_hours <- factor(classes$hours_choice[ko], levels = ECEC_HOURS_OUTCOME_LEVELS)
    pB <- predict_ecec_stage(stages$B, nd)

    for (tp in specs$no_hours_types) {
      ky <- which(classes$ecec_type == tp)
      J[, ko, ky] <- m_o[, ko] * pB[, tp]
    }
    for (tp in specs$hours_types) {
      nd2 <- nd
      nd2$ecec_type_y <- factor(tp, levels = specs$hours_types)
      p_hours <- predict_ecec_stage(stages$C2, nd2)
      for (h in specs$hours_levels) {
        ky <- which(classes$ecec_type == tp & classes$hours_choice == h)
        J[, ko, ky] <- m_o[, ko] * pB[, tp] * p_hours[, h]
      }
    }
  }

  J
}



format_ecec_pair_joint <- function(J, pair_features, classes) {

  #----------------------------------------------------------------------------
  # Convert an older-first joint array into the youngest-first long storage
  # format read by 2a: child_id_1 / ecec_*_1 refer to the YOUNGER child.
  #
  # Params:
  #   - J (array): n_pairs x K (older class) x K (younger class)
  #   - pair_features (df): pair rows (hh_id, parent_unit_id, child_id_o,
  #     child_id_y) aligned with J
  #   - classes (df): ecec_type, hours_choice (catalog class order)
  #
  # Returns: (data.table) one row per pair x younger class x older class
  #----------------------------------------------------------------------------

  n <- dim(J)[1]
  K <- dim(J)[2]

  # Index grid with pair fastest, then older class, then younger class,
  # matching as.vector(J) for an n x K x K array
  pair_i <- rep(seq_len(n), times = K * K)
  ko     <- rep(rep(seq_len(K), each = n), times = K)
  ky     <- rep(seq_len(K), each = n * K)

  data.table::data.table(
    hh_id               = pair_features$hh_id[pair_i],
    parent_unit_id      = pair_features$parent_unit_id[pair_i],
    child_id_1          = pair_features$child_id_y[pair_i],
    child_id_2          = pair_features$child_id_o[pair_i],
    ecec_choice_1       = classes$ecec_type[ky],
    ecec_hours_choice_1 = classes$hours_choice[ky],
    ecec_choice_2       = classes$ecec_type[ko],
    ecec_hours_choice_2 = classes$hours_choice[ko],
    p_joint             = as.vector(J)
  )
}
