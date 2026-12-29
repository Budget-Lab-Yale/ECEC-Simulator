#------------------------------------------------------------------------------
# run_calibration_inversion.R
#
# The inversion calibration (the default method; --calib-method inversion). Every family gets
# its own preference terms, solved in closed form so that the nested logit
# reproduces given baseline probabilities exactly for any (beta, rho,
# lambda):
#
#   care        alpha^C_f(c | e) = lambda log q_f(c | e) - V_f(e, c)
#   employment  a_f(e) = log P_f(e) - log P_f(none)
#
# q_f(c | e): the imputation chain's care probabilities with the caregiver
#   in work state e (1b with the same switch: p_enrollment.<e>, p_joint.<e>;
#   the observed state is the chain's ordinary output).
# P_f(e): the employment model of fit_inversion_employment.R, fit once
#   before the search (out-of-fold boosted-tree scores, one scale, constants
#   by targeting group and by income quintile).
# V = beta u_rho(net income at baseline budgets). The family's money term is
# absorbed by its care terms, so the inclusive values are the same for every
# family at baseline and a_f(e) is the target log odds.
#
# (beta, rho, lambda) are then searched for the three elasticity targets
# with nothing refit inside the search (calibrate_outer_inversion(), damped
# Gauss-Newton; lambda at most 1).
#
# Called from: 2a (run_calibration), unless --calib-method redesign
#------------------------------------------------------------------------------



calib_inversion_care_targets <- function(data, enrollment, enrollment_joint, tolerance = 1e-12) {

  #----------------------------------------------------------------------------
  # Care probabilities within each work state, in choice-catalog order, from
  # the enrollment tables' per-state columns.
  #
  # Params:
  #   - data (list): build_calibration_inner_data() output (labels = the
  #       chain's probabilities at the observed state)
  #   - enrollment (df): child marginals with p_enrollment.none / .pt / .ft
  #   - enrollment_joint (df): pair joints with p_joint.none / .pt / .ft
  #   - tolerance (dbl): largest allowed gap between the observed-state
  #       column and the labels
  #
  # Returns: (list) by type: q (n x K; each work state's block sums to 1)
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  if (!all(paste0('p_enrollment.', states) %in% names(enrollment))) {
    stop('The inversion calibration (the default method) needs an ACS interface processed with --calib-method inversion ',
         '(the enrollment table has no p_enrollment.none / .pt / .ft columns; the interface was processed ',
         'with --calib-method redesign or before inversion became the default). Rerun ACS processing and pass ',
         'that interface with -A, or pass --calib-method redesign to calibrate this interface with the older method.')
  }
  classes <- CHILD_CARE_CHOICES
  class_key <- paste(classes$ecec_type, classes$hours_choice)
  enrollment <- data.table::as.data.table(enrollment)
  out <- list()
  for (type in names(data)) {
    d <- data[[type]]
    pair <- !is.null(d$oop2)
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    n <- nrow(d$NI)
    q <- matrix(0, n, ncol(d$NI))
    if (!pair) {
      idx <- match(paste(enrollment$hh_id, enrollment$child_id), paste(d$units$hh_id, d$units$child_id.1))
      cls <- match(paste(enrollment$ecec_choice, enrollment$ecec_hours_choice), class_key)
      keep <- !is.na(idx)
      for (e in states) {
        block <- matrix(0, n, nrow(classes))
        block[cbind(idx[keep], cls[keep])] <- enrollment[[paste0('p_enrollment.', e)]][keep]
        q[, catalog$employment_choice == e] <- block
      }
    } else {
      if (!all(paste0('p_joint.', states) %in% names(enrollment_joint))) {
        stop('--calib-method inversion: the pair-joint enrollment table has no p_joint.none / .pt / .ft columns.')
      }
      ej <- data.table::as.data.table(enrollment_joint)
      idx <- match(paste(ej$hh_id, ej$parent_unit_id, ej$child_id_1, ej$child_id_2),
                   paste(d$units$hh_id, d$units$parent_unit_id, d$units$child_id.1, d$units$child_id.2))
      cell <- (match(paste(ej$ecec_choice_1, ej$ecec_hours_choice_1), class_key) - 1L) * nrow(classes) +
        match(paste(ej$ecec_choice_2, ej$ecec_hours_choice_2), class_key)
      keep <- !is.na(idx)
      for (e in states) {
        block <- matrix(0, n, nrow(classes)^2)
        block[cbind(idx[keep], cell[keep])] <- ej[[paste0('p_joint.', e)]][keep]
        q[, catalog$employment_choice == e] <- block
      }
      rm(ej)
    }
    for (e in states) {
      cols <- catalog$employment_choice == e
      bad <- abs(rowSums(q[, cols, drop = FALSE]) - 1) > 1e-6
      if (any(bad)) {
        stop('calib_inversion_care_targets: ', sum(bad), ' ', type, ' rows have care probabilities at work state ',
             e, ' that do not sum to 1 (e.g. hh_id ', d$units$hh_id[which(bad)[1]], ').')
      }
      r <- which(as.character(d$e_obs) == e)
      gap <- if (length(r) > 0) max(abs(q[r, cols, drop = FALSE] - d$labels[r, , drop = FALSE])) else 0
      if (gap > tolerance) {
        stop('calib_inversion_care_targets: ', type, ' care probabilities at the observed work state (', e,
             ') differ from the chain\'s output by up to ', signif(gap, 3), '.')
      }
    }
    out[[type]] <- list(q = q)
  }
  out
}



calib_income_quintiles <- function(data) {

  #----------------------------------------------------------------------------
  # Income quintile of every row: family income net of taxes if the
  # caregiver does not work, before care costs; quintile cutpoints over
  # non-caregiver families (family weights). (As the calibration experiments'
  # drivers, tests/analyze_calib_mle_experiments.R.)
  #
  # Params:
  #   - data (list): inner-loop data
  #
  # Returns: (list) by type: quintile 1..5 per row
  #----------------------------------------------------------------------------

  y <- lapply(data, function(d) {
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    (d$NI + d$C + B)[, which(catalog$employment_choice == 'none')[1]]
  })
  yy <- unlist(lapply(names(data), function(t) y[[t]][!data[[t]]$caregiver]))
  ww <- unlist(lapply(names(data), function(t) data[[t]]$w_emp[!data[[t]]$caregiver]))
  o <- order(yy)
  cw <- cumsum(ww[o]) / sum(ww)
  breaks <- sapply(c(0.2, 0.4, 0.6, 0.8), function(q) yy[o][which(cw >= q)[1]])
  lapply(y, function(v) findInterval(v, breaks, left.open = TRUE) + 1L)
}



calib_inversion_summary <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Summary measures of a model's baseline probabilities (non-caregiver
  # families, family weights), defined as in the calibration experiments'
  # memos:
  #   - employment uncertainty: mean of p (1 - p), p = the model's
  #     probability that the caregiver works
  #   - cost gap: expected out-of-pocket care cost (incl. the budget term of
  #     3+ child families) if the caregiver works full time minus if she does
  #     not, at the model's care probabilities within each state
  #   - employment log-likelihood: mean log probability of the observed state
  #   - employment rate by income quintile (calib_income_quintiles())
  #
  # Params:
  #   - pred (list): predict_calibration_inner() output
  #   - data (list): inner-loop data
  #
  # Returns: (list) uncertainty, employment, cost_gap (all, c1, c2plus),
  #   emp_ll, p_obs_below_0.01, by_income (df), paid_care_by_state (df:
  #   child-weighted share in paid care within each work state, by observed
  #   state)
  #----------------------------------------------------------------------------

  states <- c('none', 'pt', 'ft')
  paid_types <- c('High-Priced Center-Based', 'Low-Priced Center-Based', 'Home-Based', 'Other Paid')
  q5 <- calib_income_quintiles(data)
  fam <- list(); paid <- list()
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    pr <- pred[[type]]$probs
    pair <- !is.null(d$oop2)
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    keep <- !d$caregiver
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    cost <- d$C + B
    nest_cost <- sapply(states, function(e) {
      cols <- catalog$employment_choice == e
      rowSums(pr$p_care_given_emp[, cols, drop = FALSE] * cost[, cols, drop = FALSE])
    })
    e <- match(d$e_obs, states)
    pw <- pr$p_emp[, 'pt'] + pr$p_emp[, 'ft']
    fam[[type]] <- tibble(type = type, quintile = q5[[type]], w = d$w_emp, work_obs = d$e_obs != 'none',
                          pw = pw, gap = nest_cost[, 'ft'] - nest_cost[, 'none'],
                          p_obs = pr$p_emp[cbind(seq_along(e), e)])[keep, ]
    wc <- cbind(d$w_child)
    for (slot in seq_len(ncol(wc))) {
      type_col <- if (slot == 1) catalog$child1_ecec_type else catalog$child2_ecec_type
      share <- sapply(states, function(s) {
        rowSums(pr$p_care_given_emp[, catalog$employment_choice == s & type_col %in% paid_types, drop = FALSE])
      })
      paid[[paste(type, slot)]] <- tibble(observed_state = d$e_obs, w = wc[, slot], none = share[, 'none'],
                                          pt = share[, 'pt'], ft = share[, 'ft'])[keep, ]
    }
  }
  fam <- bind_rows(fam)
  list(uncertainty = weighted.mean(fam$pw * (1 - fam$pw), fam$w),
       employment = weighted.mean(fam$pw, fam$w),
       cost_gap = c(all = weighted.mean(fam$gap, fam$w),
                    c1 = with(fam[fam$type == 'c1', ], weighted.mean(gap, w)),
                    c2plus = with(fam[fam$type == 'c2plus', ], weighted.mean(gap, w))),
       emp_ll = weighted.mean(log(pmax(fam$p_obs, 1e-300)), fam$w),
       p_obs_below_0.01 = weighted.mean(fam$p_obs < 0.01, fam$w),
       by_income = fam %>% group_by(quintile) %>%
         summarise(families = sum(w), emp_data = weighted.mean(work_obs, w),
                   emp_model = weighted.mean(pw, w), uncertainty = weighted.mean(pw * (1 - pw), w),
                   cost_gap = weighted.mean(gap, w), .groups = 'drop'),
       paid_care_by_state = bind_rows(paid) %>% group_by(observed_state) %>%
         summarise(children = sum(w), paid_none = weighted.mean(none, w), paid_pt = weighted.mean(pt, w),
                   paid_ft = weighted.mean(ft, w), .groups = 'drop'))
}



write_demand_params_full_precision <- function(params, path) {

  #----------------------------------------------------------------------------
  # Writes the demand parameter file with every number at 17 significant
  # digits (enough to read a double back exactly). yaml::write_yaml()'s
  # `precision` caps at 15, which is what the default calibration writes.
  #
  # Params:
  #   - params (list): parameter list
  #   - path (chr): output file
  #
  # Returns: (chr) path (invisible)
  #----------------------------------------------------------------------------

  full <- function(x) {
    if (is.list(x)) return(lapply(x, full))
    if (is.double(x)) {
      out <- sprintf('%.17g', x)
      # A float needs a decimal point or exponent to be read back as one
      plain <- !grepl('[.eE]|Inf|NaN', out)
      out[plain] <- paste0(out[plain], '.0')
      class(out) <- 'verbatim'
      return(out)
    }
    x
  }
  writeLines(yaml::as.yaml(full(params)), path, sep = '')
  invisible(path)
}



raise_caregiver_wages <- function(parent_units_wide) {

  #----------------------------------------------------------------------------
  # Parent units with the caregiver's earnings 1% higher in part-time and
  # full-time work: the tax shells' pt_101 and ft_101 states take the place
  # of pt and ft (as the legacy calibration's wage elasticity did).
  #
  # Params:
  #   - parent_units_wide (df): prepare_parent_units() output of one type
  #
  # Returns: (df) same columns
  #----------------------------------------------------------------------------

  for (emp in c('pt', 'ft')) {
    from <- grep(paste0('\\.', emp, '_101$'), names(parent_units_wide), value = TRUE)
    if (length(from) == 0) {
      stop('raise_caregiver_wages: the tax shells have no ', emp, '_101 state. ',
           'Rebuild them with src/tax_shells/build_year.py.')
    }
    parent_units_wide[sub('_101$', '', from)] <- parent_units_wide[from]
  }
  parent_units_wide
}



calib_wage_elasticity <- function(fit, data, pert = 0.01) {

  #----------------------------------------------------------------------------
  # Response of caregiver employment and expected annual work hours to the
  # caregiver's wage: budgets with her earnings 1% higher in the part-time
  # and full-time states (data$NI_wage_raw, after taxes and credits, less
  # the 3+ child budget term), hours per state unchanged. Non-caregiver
  # families, family weights, as targets (b) and (c). Not a calibration
  # target.
  #
  # Params:
  #   - fit (calib_inner_fit or calib_inversion_fit): model
  #   - data (list): inner-loop data with NI_wage_raw
  #   - pert (dbl): the earnings change the data carry
  #
  # Returns: (num vec) employment (elasticity of the employment rate), hours
  #   (of expected hours), employment_female, hours_female (female
  #   caregivers), dni_pt, dni_ft (mean change in net income in the two
  #   working states, dollars)
  #----------------------------------------------------------------------------

  base <- predict_calibration_inner(fit, data)
  types <- setdiff(names(base), 'margins')
  ni_w <- lapply(types, function(type) {
    d <- data[[type]]
    if (is.null(d$NI_wage_raw)) stop('calib_wage_elasticity: the data have no NI_wage_raw (', type, ').')
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    d$NI_wage_raw - B
  })
  names(ni_w) <- types
  up <- predict_calibration_inner(fit, data, NI = ni_w, margins = base$margins)
  agg <- function(pred, female_only) {
    emp <- 0; hours <- 0; w <- 0
    for (type in types) {
      d <- data[[type]]
      keep <- !d$caregiver & (!female_only | d$Z$pc_male == 0)
      p <- pred[[type]]$probs$p[keep, , drop = FALSE]
      catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
      emp <- emp + sum(d$w_emp[keep] * rowSums(p[, catalog$employment_choice != 'none', drop = FALSE]))
      hours <- hours + sum(d$w_emp[keep] * rowSums(p * d$work_hours[keep, , drop = FALSE]))
      w <- w + sum(d$w_emp[keep])
    }
    c(emp = emp / w, hours = hours / w)
  }
  out <- c()
  for (fo in c(FALSE, TRUE)) {
    a0 <- agg(base, fo); a1 <- agg(up, fo)
    e <- c(employment = log(a1[['emp']] / a0[['emp']]) / log(1 + pert),
           hours = (a1[['hours']] / a0[['hours']] - 1) / pert)
    if (fo) names(e) <- paste0(names(e), '_female')
    out <- c(out, e)
  }
  dni <- sapply(c('pt', 'ft'), function(e) {
    num <- 0; den <- 0
    for (type in types) {
      d <- data[[type]]
      catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
      col <- which(catalog$employment_choice == e)[1]
      keep <- !d$caregiver
      num <- num + sum((d$w_emp * (ni_w[[type]][, col] - d$NI[, col]))[keep]); den <- den + sum(d$w_emp[keep])
    }
    num / den
  })
  c(out, dni_pt = dni[['pt']], dni_ft = dni[['ft']])
}



run_calibration_inversion <- function(processed_acs, tax_shells, tax_shell_id, price_wedge_cache,
                                      supply_prices, other_paid_base_price, policies, calib_year,
                                      output_dir, data_dir, start = NULL, targets = NULL,
                                      control = list(), max_evals = 150, fixed_lambda = NULL,
                                      emp_check = FALSE, stop_tol = CALIB_OUTER_STOP_TOL,
                                      emp_features = CALIB_INVERSION_EMP_FEATURES,
                                      emp_reuse = NULL) {

  #----------------------------------------------------------------------------
  # Runs the inversion calibration and writes its outputs (same files as the
  # default calibration, so the simulation reads them unchanged, plus
  # calibration_inversion_<year>.rds with the employment model, its check
  # tables and the search).
  #
  # Params:
  #   - processed_acs (list): ACS tables (households, household_members,
  #       parent_units, children, enrollment, enrollment_joint), processed
  #       with --calib-method inversion
  #   - tax_shells (list): load_tax_shells() for the calibration year
  #   - tax_shell_id (chr): validate_tax_shells() id, recorded in the output
  #   - price_wedge_cache (df): compute_price_wedge_cache() output
  #   - supply_prices (num vec): baseline prices by sector
  #   - other_paid_base_price (dbl): Other Paid base price
  #   - policies (list): baseline policies (load_scenario_policies())
  #   - calib_year (int): calibration (ACS base) year
  #   - output_dir (chr): estimation output folder (demand params, alphas)
  #   - data_dir (chr): estimation data folder (diagnostics)
  #   - start (num vec): named beta, rho, lambda starting point; NULL =
  #       CALIB_DEFAULT_START
  #   - targets (num vec): named center_participation (or center_hours),
  #       employment_cost, hours_income; NULL = defaults from constants.R
  #   - control (list): calib_inner_control() settings of the employment
  #       model (emp_*)
  #   - max_evals (int): cap on elasticity evaluations of one search
  #   - fixed_lambda (dbl): hold lambda fixed (NULL = estimate it, at most 1)
  #   - emp_check (lgl): also run calib_employment_model_check()
  #   - stop_tol (dbl): the production stopping rule: the search stops once
  #       the sum of squared relative target misses is below this
  #   - emp_features (chr vec): features of the employment model, among
  #       CALIB_INVERSION_EMP_KNOWN_FEATURES (default: the 'plus' set)
  #   - emp_reuse (chr): path to an earlier run's
  #       calibration_employment_fit_<year>.rds. The employment model does
  #       not depend on the elasticity targets, so runs that differ only in
  #       the targets can share one fit: it is read instead of fit again
  #       (it must be on the same families and features). The inner-loop
  #       data and inversion targets, identical to the earlier run's, are
  #       then not saved again
  #
  # Returns: (list) search result (invisible)
  #----------------------------------------------------------------------------

  t_start <- Sys.time()
  if (is.null(targets)) {
    targets <- c(center_participation = DEFAULT_CARE_ELASTICITY_TARGET,
                 employment_cost      = DEFAULT_CARE_COST_ELASTICITY_TARGET,
                 hours_income         = DEFAULT_INCOME_ELASTICITY_TARGET)
  }
  stopifnot(length(targets) == 3,
            names(targets)[1] %in% c('center_participation', 'center_hours'),
            identical(names(targets)[2:3], c('employment_cost', 'hours_income')))
  if (!is.null(fixed_lambda) && !(fixed_lambda > 0 && fixed_lambda <= 1)) {
    stop('run_calibration_inversion: fixed lambda must be in (0, 1].')
  }
  states <- c('none', 'pt', 'ft')
  known_features <- CALIB_INVERSION_EMP_KNOWN_FEATURES
  if (length(emp_features) == 0 || anyDuplicated(emp_features) > 0 || !all(emp_features %in% known_features)) {
    stop('run_calibration_inversion: employment features must be distinct names among ',
         paste(known_features, collapse = ', '), '.')
  }
  cat('Inversion calibration: targets', paste(names(targets), round(targets, 3), sep = ' = ', collapse = ', '), '\n')

  #--- Inner-loop data (as the default calibration builds it)
  parent_units_by_type <- prepare_parent_units(
    parent_units       = tibble(processed_acs$parent_units),
    children           = tibble(processed_acs$children),
    households         = tibble(processed_acs$households),
    tax_shells         = tax_shells,
    cached_price_wedge = price_wedge_cache
  )
  acs_income_pctiles <- compute_income_pctiles(processed_acs$children, processed_acs$households)
  child_features <- build_ecec_features(
    children          = processed_acs$children,
    parent_units      = processed_acs$parent_units,
    households        = processed_acs$households,
    household_members = processed_acs$household_members,
    enrollment        = NULL,
    income_pctiles    = acs_income_pctiles,
    source_label      = 'ACS (calibration)',
    is_nsece          = FALSE
  )
  budget_fn <- function(units, n_children) {
    units %>%
      apply_tax_policies(policies, n_children, calib_year) %>%
      compute_policy_components(supply_prices, n_children,
                                list(other_paid_base_price = other_paid_base_price), policies)
  }
  data <- build_calibration_inner_data(parent_units_by_type, child_features,
                                       processed_acs$enrollment, processed_acs$enrollment_joint,
                                       budget_fn)
  # Net income with the caregiver's earnings 1% higher in the working states
  # (tax shells' pt_101 / ft_101 rows), for the wage elasticity reported
  # beside the targets; not used by the calibration
  for (i in seq_along(PARENT_UNIT_NAMES)) {
    type <- PARENT_UNIT_NAMES[i]
    if (is.null(data[[type]])) next
    data[[type]]$NI_wage_raw <- budget_fn(raise_caregiver_wages(parent_units_by_type[[type]]),
                                          PARENT_UNIT_N_CHILDREN[i])$net_income_matrix
    stopifnot(identical(dim(data[[type]]$NI_wage_raw), dim(data[[type]]$NI)))
  }
  rm(parent_units_by_type, child_features)

  #--- Care probabilities within each work state; budget term of 3+ child
  # families from them (the inverted model's own care probabilities)
  inv_targets <- calib_inversion_care_targets(data, processed_acs$enrollment, processed_acs$enrollment_joint)
  data <- apply_budget_term(data, budget_term_B(data, expected_child_oop(data, lapply(inv_targets, `[[`, 'q'))))

  #--- Employment model: fit once, money term off
  data <- calib_inversion_employment_features(data, processed_acs$parent_units, processed_acs$households)
  if (is.null(emp_reuse)) {
    saveRDS(data, file.path(data_dir, paste0('calibration_inner_data_', calib_year, '.rds')))
  }
  have_features <- intersect(known_features, names(data[[1]]$Z))
  if (!all(emp_features %in% have_features)) {
    stop('run_calibration_inversion: the ACS interface lacks the employment feature(s) ',
         paste(setdiff(emp_features, have_features), collapse = ', '), '. pc_hourly_earnings_pred needs ',
         'hourly_earnings_pred1/2 in the parent units: rerun ACS processing with --calib-method inversion.')
  }
  fam <- calib_inversion_family_table(data, have_features)
  groups <- sort(unique(fam$group))
  cat('Inversion calibration: employment model on', length(fam$y), 'families,', length(emp_features),
      'features', if (identical(emp_features, CALIB_INVERSION_EMP_FEATURES)) '(the default list)' else
        paste0('(NOT the default list: ', paste(emp_features, collapse = ', '), ')'), '\n')
  # Income quintile of each family (calibration tables)
  q5 <- calib_income_quintiles(data)
  fam_q5 <- unlist(lapply(names(data), function(type) {
    q5[[type]][match(fam$family[fam$type == type], calib_inversion_rows(data[[type]], type)$family)]
  }))
  fit_path <- file.path(data_dir, paste0('calibration_employment_fit_', calib_year, '.rds'))
  if (!is.null(emp_reuse)) {
    if (!file.exists(emp_reuse)) stop('run_calibration_inversion: employment fit to reuse not found: ', emp_reuse)
    E <- readRDS(emp_reuse)
    if (!identical(E$features, emp_features)) {
      stop('run_calibration_inversion: the employment fit to reuse has other features (',
           paste(E$features, collapse = ', '), ').')
    }
    if (!identical(E$family, fam$family) || !isTRUE(all.equal(E$w, fam$w)) || !identical(E$y, fam$y)) {
      stop('run_calibration_inversion: the employment fit to reuse is not on this interface\'s families.')
    }
    cat('  employment model READ from', emp_reuse, '(not fit again)\n')
    E$reused_from <- emp_reuse
  } else {
    t_emp <- Sys.time()
    emp <- fit_inversion_employment(fam$Z, fam$y, fam$w, fam$hh, emp_features, control)
    sc <- calib_fit_employment_scale(emp$F, fam$y, fam$w, fam$group, groups)
    tabs <- function(P, label) {
      rbind(
        calib_emp_calibration_table(P, fam$y, fam$w, fam$hh, calib_weighted_bins(P[, 2] + P[, 3], fam$w, 10),
                                    paste(label, '| decile of predicted work')),
        calib_emp_calibration_table(P, fam$y, fam$w, fam$hh, fam$group, paste(label, '| targeting group')),
        calib_emp_calibration_table(P, fam$y, fam$w, fam$hh, fam_q5, paste(label, '| income quintile'))
      )
    }
    # Scale, group constants and income-quintile constants, jointly: the
    # model the calibration uses. (sc, without the quintile constants, is
    # kept for the tables only.)
    qc <- calib_fit_employment_scale_cells(emp$F, fam$y, fam$w, fam$group, groups, fam_q5, 5)
    tables <- list(raw = tabs(calib_softmax_rows(emp$F)$P, 'held-out scores, no scale or constants'),
                   scaled = tabs(sc$P, 'after scale and group constants'),
                   quintile = tabs(qc$P, 'after scale, group and income-quintile constants'))
    dec <- tables$quintile[grepl('decile', tables$quintile$table), ]
    E <- list(features = emp_features, family = fam$family, w = fam$w, y = fam$y, quintile = fam_q5,
              emp = emp[setdiff(names(emp), 'x')], sc = sc, qc = qc, tables = tables,
              max_decile_z = max(abs(dec$z)),
              ll_in = calib_emp_loglik(calib_softmax_rows(emp$F_insample)$P, fam$y, fam$w),
              rounds_at_cap = emp$params$n_rounds >= calib_inner_control(control)$emp_max_rounds,
              minutes_emp = as.numeric(difftime(Sys.time(), t_emp, units = 'mins')), reused_from = NULL)
    saveRDS(E, fit_path)
    rm(emp, sc, qc, tables, dec)
  }
  if (is.null(E$qc) || !identical(E$quintile, fam_q5)) {
    stop('run_calibration_inversion: the employment fit to reuse has no income-quintile constants for these ',
         'families (it was made before they were added, or on other budgets). Fit it again.')
  }
  emp <- E$emp; sc <- E$sc; qc <- E$qc; tables <- E$tables
  ll_in <- E$ll_in; minutes_emp <- E$minutes_emp
  cat(sprintf(paste0('  boosted trees: depth %d, min child weight %g, %d rounds%s | held-out log-likelihood %.5f ',
                     '(same-family %.5f)\n'),
              emp$params$max_depth, emp$params$min_child_weight, emp$params$n_rounds,
              if (isTRUE(E$rounds_at_cap)) ' (THE CAP: the cross-validation did not stop early)' else '',
              sc$loglik_raw, ll_in))
  cat(sprintf('  scale and group constants only: s = %.4f | log-likelihood %.5f\n', sc$s, sc$loglik))
  cat(sprintf(paste0('  with income-quintile constants (used): s = %.4f%s | log-likelihood %.5f | largest share gap, ',
                     'groups and quintiles %.1e\n'),
              qc$s, if (qc$at_bound) ' (AT A BOUND of its search interval)' else '', qc$loglik, qc$max_resid))
  cat(sprintf('  deciles of predicted work: largest |actual - predicted| / SE = %.2f (no correction by decile is applied)\n',
              E$max_decile_z))
  uncertainty_of <- function(P) sum(fam$w * (P[, 2] + P[, 3]) * P[, 1]) / sum(fam$w)
  cat(sprintf('  employment uncertainty: scale and groups %.4f | with quintile constants %.4f\n',
              uncertainty_of(sc$P), uncertainty_of(qc$P)))

  check <- NULL
  if (emp_check) {
    cat('Inversion calibration: employment-model check\n')
    t_chk <- Sys.time()
    if (is.null(emp$x)) emp$x <- calib_build_design(fam$Z, emp_features)$x
    check <- calib_employment_model_check(
      fam, emp, qc, control,
      challengers = lapply(CALIB_INVERSION_EMP_CHALLENGERS, setdiff, emp_features) %>% purrr::keep(~ length(.x) > 0)
    )
    check$minutes <- as.numeric(difftime(Sys.time(), t_chk, units = 'mins'))
    print(check$learners, digits = 5)
    print(check$challengers[, c('challenger', 'settings', 'gain', 'se_household', 'se_nb', 'meets_rule',
                                'uncertainty')], digits = 5)
  }

  #--- Search for (beta, rho, lambda)
  if (is.null(start)) {
    start <- CALIB_DEFAULT_START
    cat('Inversion calibration: default starting point (CALIB_DEFAULT_START)\n')
  }
  rows_P <- function(P) {
    # Family probabilities on every row of the family (caregiver rows get
    # placeholders: their state is pinned)
    out <- list()
    for (type in names(data)) {
      idx <- match(calib_inversion_rows(data[[type]], type)$family, fam$family)
      p <- P[idx, , drop = FALSE]
      p[is.na(idx), ] <- 1 / 3
      if (anyNA(p[!data[[type]]$caregiver, ])) {
        stop('run_calibration_inversion: non-caregiver rows of ', type, ' without employment probabilities.')
      }
      out[[type]] <- unname(p)
    }
    out
  }
  search <- function(P, label) {
    tg <- inv_targets
    rp <- rows_P(P)
    for (type in names(tg)) tg[[type]]$p_emp <- rp[[type]]
    cat('Inversion calibration: search for beta, rho, lambda (', label, ')\n', sep = '')
    t0 <- Sys.time()
    res <- calibrate_outer_inversion(data, tg, targets, start, max_evals = max_evals, tol = stop_tol,
                                     fixed_lambda = fixed_lambda)
    res$minutes <- as.numeric(difftime(Sys.time(), t0, units = 'mins'))
    got <- unlist(res$elasticities[names(targets)])
    res$hit <- res$err < stop_tol
    cat(sprintf('  %s: beta %.6g rho %.5f lambda %.5f | (a) %.4f (b) %.4f (c) %.4f | err %.3g | %s | %s | binding: %s\n',
                label, res$par[['beta']], res$par[['rho']], res$par[['lambda']], got[1], got[2], got[3], res$err,
                if (res$hit) 'targets met (production stopping rule)' else 'TARGETS NOT MET',
                res$method, if (length(res$binding) == 0) 'none' else paste(res$binding, collapse = ', ')))

    # (b) / (a) at lambda = 1 (at the solution's beta and rho)
    f1 <- invert_calibration_alphas(data, tg, res$par[['beta']], res$par[['rho']], 1)
    e1 <- unlist(calib_elasticities(f1, data)[names(targets)])
    res$at_lambda_1 <- c(e1, b_over_a = e1[[2]] / e1[[1]])
    rm(f1)
    cat(sprintf('  at lambda = 1 (same beta, rho): (a) %.4f (b) %.4f (c) %.4f | (b)/(a) %.4f (targets: %.4f)\n',
                e1[1], e1[2], e1[3], e1[[2]] / e1[[1]], targets[[2]] / targets[[1]]))

    # Targets not jointly reachable: the two-target solutions at lambda = 1
    res$two_target_solutions <- list()
    if (!res$hit) {
      for (drop in names(targets)[2:1]) {
        r2 <- calibrate_outer_inversion(data, tg, targets[setdiff(names(targets), drop)], res$par,
                                        max_evals = max_evals, tol = 1e-10, fixed_lambda = 1)
        e2 <- unlist(r2$elasticities[names(targets)])
        res$two_target_solutions[[paste('free', drop)]] <- c(r2$par, e2, err_two = r2$err)
        cat(sprintf('  two targets exact at lambda = 1 (%s free): beta %.6g rho %.5f | (a) %.4f (b) %.4f (c) %.4f\n',
                    drop, r2$par[['beta']], r2$par[['rho']], e2[1], e2[2], e2[3]))
        rm(r2)
      }
    }
    res$summary <- calib_inversion_summary(predict_calibration_inner(res$fit, data), data)
    res$wage <- calib_wage_elasticity(res$fit, data)
    cat(sprintf('  wage elasticity of caregiver employment %.3f (expected hours %.3f) | uncertainty %.4f | cost gap $%.0f\n',
                res$wage[['employment']], res$wage[['hours']], res$summary$uncertainty, res$summary$cost_gap[['all']]))
    res$inv_targets <- tg
    res
  }
  result <- search(qc$P, 'scale, group and income-quintile constants')

  #--- Outputs
  el <- result$elasticities
  params <- list(
    year = as.numeric(calib_year), tax_shells = tax_shell_id, model = 'nested_logit',
    calib_method = 'inversion', per_family_preferences = TRUE,
    beta = unname(result$par[['beta']]), rho = unname(result$par[['rho']]),
    lambda = unname(result$par[['lambda']]),
    targets = as.list(targets),
    lambda_fixed = !is.null(fixed_lambda),
    targets_met = result$hit,
    achieved = list(center_participation = el$center_participation, center_hours = el$center_hours,
                    employment_cost = el$employment_cost, hours_income = el$hours_income),
    employment_model = list(features = paste(emp_features, collapse = ', '),
                            reused_from = if (is.null(E$reused_from)) 'fit in this run' else E$reused_from,
                            scale = qc$s, income_quintile_constants = TRUE, max_depth = emp$params$max_depth,
                            min_child_weight = emp$params$min_child_weight, n_rounds = emp$params$n_rounds)
  )
  # Recorded only when on (simulation checks it against its own setting), so
  # calibrations without the experiment write the same file
  if (!identical(get_wedge_by_hours(), 'off')) params$wedge_by_hours <- get_wedge_by_hours()
  write_demand_params_full_precision(params, file.path(output_dir, paste0('demand_params_', calib_year, '.yaml')))
  rows <- export_nested_demand(result$fit, data)
  for (type in names(rows)) {
    saveRDS(rows[[type]], file.path(output_dir, paste0('alpha_', type, '_', calib_year, '.rds')))
  }
  readr::write_csv(result$trace, file.path(data_dir, paste0('calibration_outer_trace_', calib_year, '.csv')))
  if (is.null(emp_reuse)) {
    saveRDS(result$inv_targets, file.path(data_dir, paste0('calibration_inversion_targets_', calib_year, '.rds')))
  }

  minutes_total <- as.numeric(difftime(Sys.time(), t_start, units = 'mins'))
  strip <- function(r) { r$fit <- NULL; r$inv_targets <- NULL; r$elasticities$margins <- NULL; r }
  saveRDS(list(
    par = result$par, targets = targets, elasticities = unlist(el[names(targets)]), center_hours = el$center_hours,
    err = result$err, hit = result$hit, binding = result$binding, method = result$method,
    result = strip(result),
    exactness = result$fit$exactness, floored = result$fit$floored,
    employment = list(features = emp_features, cv = emp$cv, params = emp$params,
                      loglik_heldout_raw = sc$loglik_raw, loglik_insample_raw = ll_in,
                      s = qc$s, s_at_bound = qc$at_bound, loglik = qc$loglik, loglik_s1 = qc$loglik_s1,
                      delta = qc$delta, delta_quintile = qc$delta_cell, group_share_resid = qc$resid,
                      quintile_share_resid = qc$resid_cell, max_share_resid = qc$max_resid, cells = qc$cells,
                      groups_only = sc[c('s', 'loglik', 'loglik_s1', 'delta', 'max_resid', 'profile')],
                      max_decile_z = E$max_decile_z, rounds_at_cap = E$rounds_at_cap, reused_from = E$reused_from,
                      uncertainty_groups_only = uncertainty_of(sc$P), uncertainty = uncertainty_of(qc$P),
                      tables = tables, check = check,
                      family = data.frame(family = fam$family, type = fam$type, group = fam$group, hh = fam$hh,
                                          quintile = fam_q5, y = fam$y, w = fam$w, fold = emp$fold, F = emp$F,
                                          P_groups_only = sc$P, P = qc$P)),
    minutes = c(employment_model = minutes_emp, search = result$minutes, total = minutes_total)
  ), file.path(data_dir, paste0('calibration_inversion_', calib_year, '.rds')))

  cat(sprintf('Inversion calibration: beta %.6g rho %.5f lambda %.5f | (a) %.4f (b) %.4f (c) %.4f | exactness care %.1e employment %.1e | %.1f min\n',
              params$beta, params$rho, params$lambda, el$center_participation, el$employment_cost,
              el$hours_income, result$fit$exactness[['care']], result$fit$exactness[['employment']], minutes_total))
  invisible(result)
}
