#------------------------------------------------------------------------------
# predict_ecec_chain.R
#
# Applies the fitted ECEC imputation chain (stages A, C1, B, C2) to child and
# pair feature tables and assembles:
#   - per-child marginals over care classes:  A(type) x C1(hours | type)
#   - per-pair joints over (younger class, older class):
#       A(o) x C1(o) x B(type_y | class_o) x C2(hours_y | type_y, class_o)
#     computed older-first (pinned D3) and stored youngest-first (pinned D6:
#     child_id_1 = younger child = 2a/3b child slot 1)
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



predict_ecec_chain <- function(stages, child_features, pair_features, chunk_size = 5000) {

  #----------------------------------------------------------------------------
  # Predict marginals for every child and joints for every pair.
  #
  # Params:
  #   - stages (list): fitted stages A, C1, B, C2 (fit_ecec_stage objects)
  #   - child_features (df): build_ecec_features() output (complete rows)
  #   - pair_features (df): build_ecec_pairs() output (complete rows)
  #   - chunk_size (int): pairs per prediction chunk (bounds memory)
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
  #----------------------------------------------------------------------------

  specs <- get_ecec_imputation_specs()
  classes <- specs$classes
  class_names <- paste(classes$ecec_type, classes$hours_choice, sep = '_')
  K <- nrow(classes)

  #--------------------------
  # Child marginals: A x C1
  #--------------------------

  marginal_matrix <- predict_ecec_marginals(stages, child_features, specs)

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
                joint = data.table::data.table(), implied_younger = matrix(0, 0, K)))
  }

  # Older child's A x C1 marginal, looked up by child key
  child_key <- paste(child_features$hh_id, child_features$parent_unit_id, child_features$child_id)
  older_idx <- match(paste(pair_features$hh_id, pair_features$parent_unit_id, pair_features$child_id_o), child_key)
  if (anyNA(older_idx)) {
    stop('predict_ecec_chain: ', sum(is.na(older_idx)), ' pairs reference an older child ',
         'missing from child_features. Build both tables from the same feature set.')
  }

  chunks <- split(seq_len(nrow(pair_features)), ceiling(seq_len(nrow(pair_features)) / chunk_size))
  joint_parts <- vector('list', length(chunks))
  implied_parts <- vector('list', length(chunks))

  for (ci in seq_along(chunks)) {
    rows <- chunks[[ci]]
    pf <- pair_features[rows, , drop = FALSE]
    m_o <- marginal_matrix[older_idx[rows], , drop = FALSE]
    J <- predict_ecec_pair_joint(stages, pf, m_o, specs)   # n x K_o x K_y
    implied_parts[[ci]] <- apply(J, c(1, 3), sum)
    joint_parts[[ci]] <- format_ecec_pair_joint(J, pf, classes)
  }

  implied_younger <- do.call(rbind, implied_parts)
  colnames(implied_younger) <- class_names

  list(
    marginals       = marginals,
    marginal_matrix = marginal_matrix,
    joint           = data.table::rbindlist(joint_parts),
    implied_younger = implied_younger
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



predict_ecec_pair_joint <- function(stages, pair_features, m_o, specs) {

  #----------------------------------------------------------------------------
  # Older-first joint over (older class, younger class) for a set of pairs.
  #
  # Params:
  #   - stages (list): fitted stages (B, C2 used)
  #   - pair_features (df): pair rows
  #   - m_o (matrix): older child's A x C1 marginal (pairs x classes)
  #   - specs (list): get_ecec_imputation_specs() output
  #
  # Returns: (array) n_pairs x K (older class) x K (younger class)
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
