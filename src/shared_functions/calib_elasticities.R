#------------------------------------------------------------------------------
# calib_elasticities.R
#
# The three target elasticities of an inverted model (the calibration
# targets; docs/calibration_memo.md):
#
#   (a) own-price participation elasticity of paid center care: out-of-pocket
#       cost of High- and Low-Priced Center-Based care +1% (each child's
#       share of the pair's cost), outcome = children in those options, child
#       weights, caregiver units (children with no parent in the household)
#       excluded, as in (b) and (c)
#       (or, as center_hours, outcome = center child-hours, the hours option
#       of target (a))
#   (b) employment w.r.t. care cost: all out-of-pocket costs +1% (incl. the
#       3+ family budget term), outcome = caregiver employment share,
#       family weights, caregiver units excluded
#   (c) hours w.r.t. income: lump sum of 1% of expected income added to every
#       choice, outcome = expected caregiver annual work hours, family
#       weights, caregiver units excluded
#
# Called from: run_calibration_inversion(), calibrate_outer_inversion()
#------------------------------------------------------------------------------



calib_elasticities <- function(fit, data, pert = 0.01) {

  #----------------------------------------------------------------------------
  # The three target elasticities of an inverted model.
  #
  # Params:
  #   - fit (calib_inversion_fit): invert_calibration_alphas() result
  #   - data (list): build_calibration_inner_data() output (NI incl. budget
  #       term B; NI_raw without it when apply_budget_term() was used)
  #   - pert (dbl): proportional perturbation
  #
  # Returns: (list) center_participation, center_hours, employment_cost,
  #   hours_income, plus the baseline levels
  #----------------------------------------------------------------------------

  center_types <- c('High-Priced Center-Based', 'Low-Priced Center-Based')
  base <- predict_calibration_inversion(fit, data)

  ni_a <- list(); ni_b <- list(); ni_c <- list()
  for (type in names(base)) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    emp <- match(catalog$employment_choice, c('none', 'pt', 'ft'))
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI

    # (a) center out-of-pocket cost of each child
    cc <- d$oop1 * outer(rep(1, nrow(d$NI)), as.numeric(catalog$child1_ecec_type %in% center_types))
    if (!is.null(d$oop2)) {
      cc <- cc + d$oop2 * outer(rep(1, nrow(d$NI)), as.numeric(catalog$child2_ecec_type %in% center_types))
    }
    ni_a[[type]] <- d$NI - pert * cc

    # (b) every out-of-pocket cost, incl. the other children's (B)
    ni_b[[type]] <- d$NI - pert * (d$C + B)

    # (c) lump sum of pert x expected income (Y = NI + C + B)
    Y <- d$NI + d$C + B
    EY <- rowSums(base[[type]]$probs$p * Y)
    ni_c[[type]] <- d$NI + pert * EY
  }
  pa <- predict_calibration_inversion(fit, data, NI = ni_a)
  pb <- predict_calibration_inversion(fit, data, NI = ni_b)
  pcx <- predict_calibration_inversion(fit, data, NI = ni_c)

  # Annual care hours of each child in each choice (0 outside center care)
  center_hours_of <- function(catalog, slot) {
    type_col <- if (slot == 1) catalog$child1_ecec_type else catalog$child2_ecec_type
    hours_col <- if (slot == 1) catalog$child1_hours_choice else catalog$child2_hours_choice
    h <- unname(HOURS_ANNUAL[as.character(hours_col)])
    ifelse(type_col %in% center_types & !is.na(h), h, 0)
  }

  agg <- function(pred) {
    center <- 0; center_h <- 0; emp <- 0; hours <- 0; w_emp_tot <- 0
    for (type in names(pred)) {
      d <- data[[type]]
      p <- pred[[type]]$probs$p
      catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
      wc <- if (is.matrix(d$w_child)) d$w_child else cbind(d$w_child)
      # Caregiver units are outside all three targets (children's weights set
      # to 0 here for (a); rows dropped below for (b) and (c))
      keep <- !d$caregiver
      wc <- wc * as.numeric(keep)
      center <- center + sum(wc[, 1] * rowSums(p[, catalog$child1_ecec_type %in% center_types, drop = FALSE]))
      center_h <- center_h + sum(wc[, 1] * (p %*% center_hours_of(catalog, 1)))
      if (!is.null(d$oop2)) {
        center <- center + sum(wc[, 2] * rowSums(p[, catalog$child2_ecec_type %in% center_types, drop = FALSE]))
        center_h <- center_h + sum(wc[, 2] * (p %*% center_hours_of(catalog, 2)))
      }
      working <- catalog$employment_choice != 'none'
      emp <- emp + sum(d$w_emp[keep] * rowSums(p[keep, working, drop = FALSE]))
      hours <- hours + sum(d$w_emp[keep] * rowSums(p[keep, , drop = FALSE] * d$work_hours[keep, , drop = FALSE]))
      w_emp_tot <- w_emp_tot + sum(d$w_emp[keep])
    }
    c(center = center, center_h = center_h, emp = emp / w_emp_tot, hours = hours)
  }
  a0 <- agg(base); aa <- agg(pa); ab <- agg(pb); ac <- agg(pcx)

  list(
    center_participation = log(aa[['center']] / a0[['center']]) / log(1 + pert),
    center_hours         = log(aa[['center_h']] / a0[['center_h']]) / log(1 + pert),
    employment_cost      = log(ab[['emp']] / a0[['emp']]) / log(1 + pert),
    hours_income         = (ac[['hours']] / a0[['hours']] - 1) / pert,
    levels               = a0
  )
}
