#------------------------------------------------------------------------------
# get_primary_caregiver.R
#
# Identifies the primary caregiver within a parent unit using the rule shared
# by NSECE (training) and ACS (prediction, tax states): the mother in
# two-parent units; in a same-sex couple, the parent with fewer weekly work
# hours (parent 1 on a tie or when hours are missing); parent 1 otherwise
# (including when parent 2's sex is unknown).
#
# Called from: 1b (feature construction, labor supply expansion, reports),
#   build_ecec_features()
#------------------------------------------------------------------------------



get_primary_caregiver <- function(hhm_id2, male1, male2, hours1 = NA, hours2 = NA) {

  #----------------------------------------------------------------------------
  # Identify primary caregiver: mother in two-parent families; same-sex
  # couple -> parent w/ fewer weekly work hours (Anna, 2026-11-23; parent
  # who works less is mother in ~75% of NSECE couples w/ known sexes), tie
  # or hours missing -> parent 1; single parent -> parent 1. Returns 1L or
  # 2L indicating which parent is primary.
  #
  # Params:
  #   - hhm_id2 (int): Household member ID for parent 2 (NA if single-parent)
  #   - male1 (int): Sex indicator for parent 1 (0 = female, 1 = male)
  #   - male2 (int): Sex indicator for parent 2 (0 = female, 1 = male)
  #   - hours1, hours2 (num): weekly work hours of parent 1, 2 (optional;
  #       used only for same-sex couples)
  #
  # Returns: (int) 1L or 2L indicating the primary caregiver parent index
  #----------------------------------------------------------------------------

  same_sex <- !is.na(hhm_id2) & (male1 == male2) %in% TRUE
  h1 <- dplyr::coalesce(as.numeric(hours1), 0)
  h2 <- dplyr::coalesce(as.numeric(hours2), 0)
  dplyr::case_when(
    same_sex & h2 < h1           ~ 2L,
    same_sex                     ~ 1L,
    !is.na(hhm_id2) & male1 == 0 ~ 1L,
    !is.na(hhm_id2) & male2 == 0 ~ 2L,
    !is.na(hhm_id2)              ~ 1L,
    TRUE                         ~ 1L
  )
}
