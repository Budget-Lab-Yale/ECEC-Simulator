stack_credits <- function(liab_bc, nonref_before_ctc, nonref_after_ctc, cdctc_nonref,
                          ctc_qc, ctc_odc, ctc_ref_cap) {

  #----------------------------------------------------------------------------
  # Applies nonrefundable credits against a return's liability in statutory
  # order: foreign tax, child care, education, saver's, elderly credits; then
  # the child tax credit; then the rest. The child care credit is settled
  # already (it only depends on the foreign tax credit). What the child tax
  # credit cannot use against liability may be refunded, up to ctc_ref_cap.
  # Vectors over units; cdctc_nonref may be a units x choices matrix, then so
  # are the results.
  #
  # Params:
  #   - liab_bc (num): Income tax before credits
  #   - nonref_before_ctc (num): Nonrefundable credits ahead of the child tax
  #       credit, other than the child care credit
  #   - nonref_after_ctc (num): Nonrefundable credits behind it
  #   - cdctc_nonref (num): Nonrefundable child care credit
  #   - ctc_qc, ctc_odc, ctc_ref_cap (num): Child tax credit, credit for other
  #       dependents, refund limit (calc_ctc())
  #
  # Returns: (list) ctc_nonref, ctc_ref, and nonref_used -- the other
  #   nonrefundable credits used (excludes child care credit, child tax credit)
  #----------------------------------------------------------------------------

  # Matrix first in pmin(), pmax(): result keeps shape of first argument
  room       <- pmax(liab_bc - nonref_before_ctc - cdctc_nonref, 0)
  ctc_nonref <- pmin(room, ctc_qc + ctc_odc)

  # The other-dependent credit is used first: only the child credit refunds
  ctc_ref    <- pmin(pmax(ctc_qc - pmax(ctc_nonref - ctc_odc, 0), 0), ctc_ref_cap)

  # A child care credit that leaves too little liability displaces credits after it
  before     <- pmin(pmax(liab_bc - cdctc_nonref, 0), nonref_before_ctc)
  after      <- pmin(pmax(room - ctc_nonref, 0), nonref_after_ctc)

  list(ctc_nonref = ctc_nonref, ctc_ref = ctc_ref, nonref_used = before + after)
}
