calc_eitc <- function(returns, params) {

  #----------------------------------------------------------------------------
  # Earned income tax credit on each return. Phases in on earned income, out
  # on the larger of earned income and AGI; refundable. Dependents and, unless
  # the law says otherwise, married people filing separately get none. Without
  # a qualifying child, one filer (either spouse on a joint return) must be
  # within the age limits.
  #
  # Params:
  #   - returns (df): One row per return and work state, with filing_status
  #       (int; 0 = no return), dep_status, age1, age2, n_dep_eitc, agi,
  #       earned_inc, inv_inc
  #   - params (list): One year's EITC law (load_credit_params()$eitc), each
  #       element a vector over filing status 1-4
  #
  # Returns: (num vec) credit, one per row
  #----------------------------------------------------------------------------

  status <- pmax(returns$filing_status, 1)
  by_children <- function(stub) {
    schedule <- do.call(cbind, params[paste0(stub, '_', 0:3)])
    schedule[cbind(status, pmin(returns$n_dep_eitc, 3) + 1)]
  }

  has_child <- returns$n_dep_eitc > 0
  in_range  <- function(age) !is.na(age) & age >= params$min_age[status] & age <= params$max_age[status]
  joint     <- returns$filing_status == 2

  eligible <- (has_child | in_range(returns$age1) | (joint & in_range(returns$age2))) &
    returns$filing_status > 0 &
    returns$dep_status == 0 &
    (returns$filing_status != 3 | params$mfs_eligible[status] == 1) &
    returns$inv_inc <= params$inv_inc_limit[status]

  earned     <- if_else(eligible, returns$earned_inc, 0)
  pi_rate    <- by_children('pi_rate')
  pi_end     <- by_children('pi_end')
  phase_in   <- pmin(earned, pi_end) * pi_rate
  phase_out  <- pmax(pmax(returns$agi, earned) - by_children('po_thresh'), 0) * by_children('po_rate')

  pmax(pmin(phase_in, pi_end * pi_rate - phase_out), 0)
}
