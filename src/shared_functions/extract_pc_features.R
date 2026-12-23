#------------------------------------------------------------------------------
# extract_pc_features.R
#
# Primary-caregiver and partner features of the expanded parent units, as v1
# (main) and origin/v2-dev's 1b define them for the employment-probability
# forest. The helper was deleted from 1b with that forest and is restored
# here unchanged; the inversion calibration's employment model takes its
# caregiver and partner features from it.
#
# Called from: calib_inversion_employment_features()
#------------------------------------------------------------------------------



extract_pc_features <- function(df, primary_caregiver_col = 'primary_caregiver') {

  #----------------------------------------------------------------------------
  # Extract primary-caregiver features from expanded parent_units. Selects
  # the correct parent's attributes (age, educ, race, etc.) based on which
  # parent is the primary caregiver, and computes partner earnings/hours.
  # (origin/v2-dev 1b, unchanged.)
  #
  # Params:
  #   - df (df): Expanded parent_units dataframe with parent 1/2 columns
  #   - primary_caregiver_col (chr): Column name indicating primary caregiver
  #
  # Returns: (df) Input df with added pc_* and partner_* feature columns
  #----------------------------------------------------------------------------

  df %>%
    mutate(
      pc_age             = if_else(.data[[primary_caregiver_col]] == 1, age1, age2),
      pc_educ            = if_else(.data[[primary_caregiver_col]] == 1, educ1, educ2),
      pc_married         = if_else(.data[[primary_caregiver_col]] == 1, married1, married2),
      pc_race            = if_else(.data[[primary_caregiver_col]] == 1, race1, race2),
      pc_hispanic        = if_else(.data[[primary_caregiver_col]] == 1, hispanic1, hispanic2),
      pc_hourly_earnings = if_else(.data[[primary_caregiver_col]] == 1, hourly_earnings1, hourly_earnings2),
      pc_male            = if_else(.data[[primary_caregiver_col]] == 1, male1, male2),
      partner_earnings = case_when(
        n_parents == 1                           ~ 0,
        .data[[primary_caregiver_col]] == 1 ~ replace_na(baseline_earnings2, 0),
        .data[[primary_caregiver_col]] == 2 ~ replace_na(baseline_earnings1, 0)
      ),
      partner_hours = case_when(
        n_parents == 1                           ~ 0,
        .data[[primary_caregiver_col]] == 1 ~ replace_na(hours2, 0),
        .data[[primary_caregiver_col]] == 2 ~ replace_na(hours1, 0)
      ),
      n_children  = n_children_original,
      has_partner = as.integer(n_parents == 2)
    )
}
