#------------------------------------------------------------------------------
# get_primary_caregiver.R
#
# Identifies the primary caregiver within a parent unit using the rule shared
# by NSECE (training) and ACS (prediction): the mother in two-parent units,
# parent 1 otherwise (including when parent 2's sex is unknown).
#
# Called from: 1b (feature construction, labor supply expansion, reports),
#   build_ecec_features()
#------------------------------------------------------------------------------



get_primary_caregiver <- function(hhm_id2, male1, male2) {

  #----------------------------------------------------------------------------
  # Identify primary caregiver: mother in two-parent families, parent 1
  # otherwise. Returns 1L or 2L indicating which parent is primary.
  #
  # Params:
  #   - hhm_id2 (int): Household member ID for parent 2 (NA if single-parent)
  #   - male1 (int): Sex indicator for parent 1 (0 = female, 1 = male)
  #   - male2 (int): Sex indicator for parent 2 (0 = female, 1 = male)
  #
  # Returns: (int) 1L or 2L indicating the primary caregiver parent index
  #----------------------------------------------------------------------------

  dplyr::case_when(
    !is.na(hhm_id2) & male1 == 0 ~ 1L,
    !is.na(hhm_id2) & male2 == 0 ~ 2L,
    !is.na(hhm_id2)              ~ 1L,
    TRUE                         ~ 1L
  )
}
