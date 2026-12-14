calc_cdctc <- function(expenses, state, tax_room, params) {

  #----------------------------------------------------------------------------
  # Child and dependent care credit on one return slot in one work state,
  # every care choice. Expenses up to the limit per child and the lower
  # earner's earnings, times a rate that falls with AGI. All children here are
  # under 5, so the law's younger-child parameters apply. Take-up 100%.
  # Married people filing separately get none (IRC 21(e)(2)).
  #
  # Params:
  #   - expenses (matrix): n_units x n_choices care cost net of subsidies for
  #       children this return claims
  #   - state (list): The return, vectors over units -- agi, earned_limit,
  #       filing_status, n_children
  #   - tax_room (num vec): Liability this credit may offset
  #   - params (list): One year's CDCTC law (load_credit_params()$cdctc)
  #
  # Returns: (list) nonref, ref -- n_units x n_choices matrices; 0 if none
  #----------------------------------------------------------------------------

  status <- pmax(state$filing_status, 1)
  p      <- function(name) params[[name]][status]

  # Credit rate: up to three layers, each with own phaseout
  step    <- p('discrete_step')
  rounded <- which(step > 0)
  na_step <- which(is.na(step))
  rate    <- 0
  for (k in 1:3) {
    excess <- pmax(state$agi - p(paste0('young_po_thresh', k)), 0)
    # Round only rows with a positive step; indexed assignment avoids if_else() on every row
    excess[rounded] <- ceiling(excess[rounded] / step[rounded]) * step[rounded]
    excess[na_step] <- NA_real_
    rate   <- rate + pmax(p(paste0('young_rate', k)) - excess * p(paste0('young_po_rate', k)), 0)
  }
  claims <- state$filing_status %in% c(1, 2, 4) & state$n_children > 0
  rate   <- rate * claims

  limit  <- pmin(pmin(state$n_children, p('n_dep_limit')) * p('exp_limit'), pmax(state$earned_limit, 0))

  # Matrix first: pmin() keeps shape of its first argument
  credit <- pmin(expenses, limit) * rate
  if (params$refundable[1] == 1) {
    list(nonref = 0, ref = credit)
  } else {
    list(nonref = pmin(credit, tax_room), ref = 0)
  }
}
