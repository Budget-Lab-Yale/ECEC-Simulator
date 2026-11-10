#------------------------------------------------------------------------------
# derive_employment_choice.R
#
# Maps weekly hours worked to the employment choice used throughout the
# model (none / pt / ft, 35-hour threshold).
#
# Called from: 1b, build_ecec_features()
#------------------------------------------------------------------------------



derive_employment_choice <- function(hours) {

  #----------------------------------------------------------------------------
  # Map weekly hours worked to an employment choice factor with levels
  # 'none', 'pt' (part-time), and 'ft' (full-time). Threshold at 35 hours.
  #
  # Params:
  #   - hours (num vec): Weekly hours worked (NA or 0 treated as 'none')
  #
  # Returns: (factor) Employment choice with levels c('none', 'pt', 'ft')
  #----------------------------------------------------------------------------

  factor(dplyr::case_when(
    is.na(hours) | hours == 0 ~ 'none',
    hours < 35                ~ 'pt',
    TRUE                      ~ 'ft'
  ), levels = c('none', 'pt', 'ft'))
}
