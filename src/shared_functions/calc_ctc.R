calc_ctc <- function(returns, params, eitc) {

  #----------------------------------------------------------------------------
  # Child tax credit and credit for other dependents on each return, before
  # the limit to tax liability (that limit depends on the child care credit,
  # so compute_policy_components() applies it by care choice). Follows
  # tax-simulator-gpu's calc_ctc(), all dependents counted.
  #
  # Params:
  #   - returns (df): One row per return and work state, with filing_status
  #       (int; 0 = no return), agi, earned_inc, liab_pr_ctc_base,
  #       n_dep_ctc_young, n_dep_ctc_old, n_dep_odc, dep_ssn_ok
  #   - params (list): One year's CTC law (load_credit_params()$ctc), each
  #       element a vector over filing status 1-4
  #   - eitc (num vec): Earned income credit on the same rows
  #
  # Returns: (df) ctc_qc -- child credit after phaseout; ctc_odc -- credit for
  #   other dependents after phaseout; ctc_ref_cap -- most that can be refunded
  #----------------------------------------------------------------------------

  status <- pmax(returns$filing_status, 1)
  p      <- function(name) params[[name]][status]
  ssn    <- p('need_ssn') != 1 | returns$dep_ssn_ok == 1
  young  <- returns$n_dep_ctc_young * ssn
  old    <- returns$n_dep_ctc_old * ssn
  other  <- returns$n_dep_odc + (returns$n_dep_ctc_young - young) + (returns$n_dep_ctc_old - old)

  # Credit has up to two layers with separate phaseouts (2021 law had two)
  young_value <- function(layer) {
    if_else(p('young_level') == 1, p(paste0('value_young', layer)), p(paste0('value_old', layer)) + p(paste0('bonus_young', layer)))
  }
  max1      <- young_value(1) * young + p('value_old1') * old
  max2      <- young_value(2) * young + p('value_old2') * old
  max_other <- p('value_other') * other

  # Income over threshold; rounded up to a step only if the law says so
  excess_over <- function(threshold) {
    excess <- pmax(returns$agi - threshold, 0)
    step   <- p('po_discrete_step')
    if_else(p('po_discrete') == 1 & step > 0, ceiling(excess / if_else(step > 0, step, 1)) * step, excess)
  }
  excess1 <- excess_over(p('po_thresh1'))
  excess2 <- excess_over(p('po_thresh2'))

  by_rate    <- p('po_type') == 1
  sequential <- p('po_sequential') == 1
  rate1      <- if_else(by_rate, p('po_rate1'), max1 / p('po_range1'))
  rate2      <- if_else(by_rate, p('po_rate2'), max2 / p('po_range2'))
  rate_other <- if_else(by_rate, p('po_rate_other'), max_other / p('po_range_other'))

  reduction1 <- excess1 * rate1
  odc        <- pmax(max_other - if_else(sequential, excess2, excess1) * rate_other, 0)
  # One reduction for the whole credit: the other-dependent credit absorbs it first
  reduction_child <- if_else(by_rate & p('po_rate_other') == p('po_rate1'),
                             pmax(reduction1 - (max_other - odc), 0), reduction1)

  first  <- if_else(sequential, pmax(max1 + max2 - reduction1, 0), pmax(max1 - reduction_child, 0))
  second <- if_else(sequential, pmax(first - excess2 * rate2, 0), pmax(max2 - excess2 * rate2, 0))
  qc     <- if_else(sequential, first, first + second)

  allowed <- returns$filing_status > 0 & (returns$filing_status != 3 | p('mfs_eligible') == 1)
  qc  <- qc * allowed
  odc <- odc * allowed

  # Refundable limit: earned-income formula, or for larger families payroll tax
  # less EITC if greater; never more than per-child maximum
  min_refund <- if_else(p('min_refund_level') == 1,
                        young * p('min_refund_young') + old * p('min_refund_old'),
                        p('min_refund_share') * (max1 + max2))
  pi_rate    <- if_else(p('pi_type') == 1, p('pi_rate'), (max1 + max2) / p('pi_range'))
  phase_in   <- min_refund + pmax(returns$earned_inc - p('pi_thresh'), 0) * pi_rate
  payroll    <- if_else(young + old >= p('ss_alt_min_children'), pmax(returns$liab_pr_ctc_base - eitc, 0), 0)
  # 0 children x unlimited (Inf) maximum = 0
  max_refund <- if_else(young > 0, young * p('max_refund_young'), 0) + if_else(old > 0, old * p('max_refund_old'), 0)

  data.frame(ctc_qc = qc, ctc_odc = odc, ctc_ref_cap = pmin(pmax(phase_in, payroll), max_refund))
}
