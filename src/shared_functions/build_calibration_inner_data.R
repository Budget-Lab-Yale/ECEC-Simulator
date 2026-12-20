#------------------------------------------------------------------------------
# build_calibration_inner_data.R
#
# Data step of the calibration redesign (docs/calibration_redesign_memo.md,
# Parts 2-3): turns the ACS tables and the parent units of
# prepare_parent_units() into the per-type input of fit_calibration_inner(),
# plus the matrices the outer loop's elasticities and the 3+ family budget
# term need. Budgets come from compute_policy_components() only.
#
# Called from: 2a (run_calibration)
#------------------------------------------------------------------------------



# mom_educ added Dec 20, 2026: adopted in the imputation's Stage A, and
# adopted imputation challengers enter the care preferences too (Harris,
# Dec 19)
CALIB_CARE_FEATURES <- c('age', 'male', 'n_members', 'region', 'has_partner', 'p.age_pc',
                         'p.age_partner', 'single_father', 'partner_employment', 'n_under5',
                         'mom_educ')
CALIB_EMP_FEATURES  <- c('pc_male', 'pc_age', 'has_partner', 'partner_employment', 'single_father',
                         'n_under5', 'youngest_age', 'oldest_age', 'n_members', 'region')



build_calibration_inner_data <- function(parent_units_by_type, child_features, enrollment,
                                         enrollment_joint, budget_fn) {

  #----------------------------------------------------------------------------
  # Per-type input of fit_calibration_inner().
  #
  # Params:
  #   - parent_units_by_type (list): prepare_parent_units() output by type
  #       (c1, c2plus), pseudofamily rows for 3+ child families
  #   - child_features (df): build_ecec_features() on the ACS (one row per
  #       under-5 child outside caregiver units; hh_id, parent_unit_id,
  #       child_id + feature columns)
  #   - enrollment (df): imputed child marginals (hh_id, child_id,
  #       ecec_choice, ecec_hours_choice, p_enrollment), incl. caregiver units
  #   - enrollment_joint (df): imputed pair joints (hh_id, parent_unit_id,
  #       child_id_1 (younger), child_id_2, ecec_choice_1, ecec_hours_choice_1,
  #       ecec_choice_2, ecec_hours_choice_2, p_joint)
  #   - budget_fn (function): function(units, n_children) returning
  #       compute_policy_components() output for those rows at baseline
  #       prices and policies
  #
  # Returns: (list) by type: the fields fit_calibration_inner() reads (NI,
  #   labels, e_obs, X / X1, X2, Z, w_care, w_child, w_emp, family_id, m,
  #   caregiver, group, hh_id) and extras for the outer loop: C, oop1, oop2
  #   (per-child out-of-pocket cost, n x K), work_hours (n x K), units (ids)
  #----------------------------------------------------------------------------

  classes <- CHILD_CARE_CHOICES
  class_key <- paste(classes$ecec_type, classes$hours_choice)
  states <- c('none', 'pt', 'ft')

  # Family-level employment features from the child table (constant within a
  # unit) plus youngest/oldest under-5 ages
  fam_feats <- child_features %>%
    group_by(hh_id, parent_unit_id) %>%
    summarise(
      across(any_of(c('has_partner', 'partner_employment', 'single_father', 'n_under5',
                      'n_members', 'region')), first),
      youngest_age = min(age), oldest_age = max(age),
      .groups = 'drop'
    )

  out <- list()
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    type <- PARENT_UNIT_NAMES[i]
    n_children <- PARENT_UNIT_N_CHILDREN[i]
    pu <- parent_units_by_type[[type]]
    if (is.null(pu) || nrow(pu) == 0) next
    pair <- n_children == 2
    catalog <- get_choice_catalog(n_children)
    n <- nrow(pu)
    cat('  Calibration data', type, ':', n, 'rows\n')

    # Budgets at baseline prices and policies
    pc <- budget_fn(pu, n_children)
    oop <- child_oop_matrices(pc, n_children)
    NI <- pc$net_income_matrix

    # Annual caregiver work hours by choice
    work_hours <- matrix(0, n, nrow(catalog))
    for (e in states) {
      cols <- catalog$employment_choice == e
      work_hours[, cols] <- coalesce(pu[[paste0('hours_pc.', e)]], 0) * coalesce(pu[[paste0('weeks_pc.', e)]], 0)
    }

    # Care labels within the observed nest
    if (!pair) {
      lab <- enrollment %>%
        mutate(cls = match(paste(ecec_choice, ecec_hours_choice), class_key)) %>%
        select(hh_id, child_id, cls, p_enrollment)
      stopifnot(!anyNA(lab$cls))
      labels <- matrix(0, n, nrow(classes))
      idx <- match(paste(lab$hh_id, lab$child_id), paste(pu$hh_id, pu$child_id.1))
      keep <- !is.na(idx)
      labels[cbind(idx[keep], lab$cls[keep])] <- lab$p_enrollment[keep]
    } else {
      lab <- enrollment_joint %>%
        mutate(c1 = match(paste(ecec_choice_1, ecec_hours_choice_1), class_key),
               c2 = match(paste(ecec_choice_2, ecec_hours_choice_2), class_key),
               cell = (c1 - 1L) * nrow(classes) + c2)
      stopifnot(!anyNA(lab$cell))
      labels <- matrix(0, n, nrow(classes)^2)
      idx <- match(paste(lab$hh_id, lab$parent_unit_id, lab$child_id_1, lab$child_id_2),
                   paste(pu$hh_id, pu$parent_unit_id, pu$child_id.1, pu$child_id.2))
      keep <- !is.na(idx)
      labels[cbind(idx[keep], lab$cell[keep])] <- lab$p_joint[keep]
    }
    bad <- abs(rowSums(labels) - 1) > 1e-6
    if (any(bad)) {
      stop('build_calibration_inner_data: ', sum(bad), ' ', type, ' rows have care labels that do not sum to 1 ',
           '(e.g. hh_id ', pu$hh_id[which(bad)[1]], '). Check that 1b wrote a marginal/joint for every child/pair.')
    }

    # Child features (caregiver units have none; their rows get placeholders,
    # unused: they are fit by constants)
    child_x <- function(slot) {
      key <- paste(pu$hh_id, pu$parent_unit_id, pu[[paste0('child_id.', slot)]])
      x <- child_features[match(key, paste(child_features$hh_id, child_features$parent_unit_id,
                                           child_features$child_id)),
                          intersect(CALIB_CARE_FEATURES, names(child_features)), drop = FALSE]
      miss <- !complete.cases(x) & !(pu$caregiver_unit %in% 1L)
      if (any(miss)) {
        stop('build_calibration_inner_data: ', sum(miss), ' ', type, ' rows lack child features (slot ', slot, ').')
      }
      fill <- which(!complete.cases(x))
      if (length(fill) > 0) x[fill, ] <- x[which(complete.cases(x))[1], ]
      as.data.frame(x)
    }

    Z <- pu %>%
      select(hh_id, parent_unit_id, pc_male, pc_age) %>%
      left_join(fam_feats, by = c('hh_id', 'parent_unit_id')) %>%
      select(any_of(CALIB_EMP_FEATURES))
    fill <- which(!complete.cases(Z))
    if (length(fill) > 0) {
      if (any(!(pu$caregiver_unit[fill] %in% 1L))) {
        stop('build_calibration_inner_data: ', sum(!(pu$caregiver_unit[fill] %in% 1L)), ' ', type,
             ' non-caregiver rows lack employment features.')
      }
      Z[fill, ] <- Z[which(complete.cases(Z))[1], ]
    }

    d <- list(
      NI        = NI,
      labels    = labels,
      e_obs     = as.character(pu$employment_observed),
      Z         = as.data.frame(Z),
      w_care    = pu$per_weight_pair,
      w_child   = if (pair) cbind(pu$child_weight.1, pu$child_weight.2) else pu$child_weight.1,
      w_emp     = pu$per_weight_pc,
      family_id = paste(pu$hh_id, pu$parent_unit_id, sep = '_'),
      m         = as.integer(coalesce(pu$n_children_original, as.integer(n_children))),
      caregiver = pu$caregiver_unit %in% 1L,
      group     = pu$pc_group,
      hh_id     = pu$hh_id,
      # Extras for the outer loop
      C          = pc$C_matrix,
      oop1       = oop$child1,
      oop2       = oop$child2,
      work_hours = work_hours,
      units      = pu %>% select(hh_id, parent_unit_id, pseudofamily_id, any_of(c('child_id.1', 'child_id.2')))
    )
    if (pair) {
      d$X1 <- child_x(1); d$X2 <- child_x(2)
    } else {
      d$X <- child_x(1)
    }
    out[[type]] <- d
  }
  out
}



expected_child_oop <- function(data, p_care_given_emp) {

  #----------------------------------------------------------------------------
  # Expected out-of-pocket cost of each child in each employment nest, from
  # care probabilities within the nest: E_{i,e} = sum_c P(c | e) oop_i(e, c).
  # For a child in several pairs (3+ child families), the average over its
  # pairs.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output
  #   - p_care_given_emp (list): by type, n x K within-nest care
  #       probabilities (compute_nested_probs()$p_care_given_emp, or the
  #       labels spread over all nests at initialization)
  #
  # Returns: (df) hh_id, parent_unit_id, child_id, e (none/pt/ft), eoop
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  rows <- list()
  for (type in names(data)) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    P <- p_care_given_emp[[type]]
    for (e in states) {
      cols <- catalog$employment_choice == e
      for (slot in if (is.null(d$oop2)) 1 else 1:2) {
        oop <- if (slot == 1) d$oop1 else d$oop2
        rows[[length(rows) + 1]] <- tibble(
          hh_id = d$units$hh_id, parent_unit_id = d$units$parent_unit_id,
          child_id = d$units[[paste0('child_id.', slot)]], e = e,
          eoop = rowSums(P[, cols, drop = FALSE] * oop[, cols, drop = FALSE])
        )
      }
    }
  }
  bind_rows(rows) %>%
    group_by(hh_id, parent_unit_id, child_id, e) %>%
    summarise(eoop = mean(eoop), .groups = 'drop')
}



budget_term_B <- function(data, eoop) {

  #----------------------------------------------------------------------------
  # Budget term of 3+ child families (memo 2.5): for each pair row and nest,
  # the expected out-of-pocket cost of the family's other under-5 children.
  # 0 for families with <= 2 children.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output
  #   - eoop (df): expected_child_oop() output
  #
  # Returns: (list) by type, n x 3 matrix (columns none, pt, ft)
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  fam_tot <- eoop %>%
    group_by(hh_id, parent_unit_id, e) %>%
    summarise(tot = sum(eoop), .groups = 'drop')
  out <- list()
  for (type in names(data)) {
    d <- data[[type]]
    B <- matrix(0, nrow(d$NI), 3, dimnames = list(NULL, states))
    big <- which(d$m >= 3)
    if (length(big) > 0) {
      u <- d$units[big, ]
      for (k in seq_along(states)) {
        e <- states[k]
        ft <- fam_tot %>% filter(e == !!e)
        tot <- ft$tot[match(paste(u$hh_id, u$parent_unit_id), paste(ft$hh_id, ft$parent_unit_id))]
        ek <- eoop %>% filter(e == !!e)
        own <- function(cid) ek$eoop[match(paste(u$hh_id, u$parent_unit_id, cid),
                                            paste(ek$hh_id, ek$parent_unit_id, ek$child_id))]
        B[big, k] <- tot - own(u$child_id.1) - coalesce(own(u$child_id.2), 0)
      }
    }
    out[[type]] <- B
  }
  out
}



apply_budget_term <- function(data, B) {

  #----------------------------------------------------------------------------
  # Net income net of the budget term: NI_{e,c} - B_e, stored as NI (the
  # field fit_calibration_inner() reads); the budget-free net income is kept
  # as NI_raw.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output
  #   - B (list): budget_term_B() output
  #
  # Returns: (list) data with NI updated
  #----------------------------------------------------------------------------

  for (type in names(data)) {
    d <- data[[type]]
    if (is.null(d$NI_raw)) d$NI_raw <- d$NI
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    emp <- match(catalog$employment_choice, c('none', 'pt', 'ft'))
    d$NI <- d$NI_raw - B[[type]][, emp, drop = FALSE]
    data[[type]] <- d
  }
  data
}
