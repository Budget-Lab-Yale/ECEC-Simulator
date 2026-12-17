#------------------------------------------------------------------------------
# derive_employment_choice.R
#
# Maps weekly hours worked to the employment choice used throughout the
# model (none / pt / ft). The part-time line is 35 hours in the ACS and
# NSECE_WORK_LINE[[survey year]] in NSECE training data (26 in 2019, 28 in
# 2024), so the NSECE share of workers below the line matches the ACS share
# below 35 hours.
#
# Called from: 1b, build_ecec_features()
#------------------------------------------------------------------------------



derive_employment_choice <- function(hours, pt_line = 35) {

  #----------------------------------------------------------------------------
  # Map weekly hours worked to an employment choice factor with levels
  # 'none', 'pt' (part-time), and 'ft' (full-time).
  #
  # Params:
  #   - hours (num vec): Weekly hours worked (NA or 0 treated as 'none')
  #   - pt_line (num): hours at or above which work is full-time (35 for the
  #       ACS, NSECE_WORK_LINE for NSECE training data)
  #
  # Returns: (factor) Employment choice with levels c('none', 'pt', 'ft')
  #----------------------------------------------------------------------------

  factor(dplyr::case_when(
    is.na(hours) | hours == 0 ~ 'none',
    hours < pt_line           ~ 'pt',
    TRUE                      ~ 'ft'
  ), levels = c('none', 'pt', 'ft'))
}
