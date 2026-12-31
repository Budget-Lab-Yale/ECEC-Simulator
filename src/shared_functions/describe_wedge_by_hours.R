describe_wedge_by_hours <- function(mode = get_wedge_by_hours()) {

  #----------------------------------------------------------------------------
  # The --wedge-by-hours setting in words, for the run metadata: the setting,
  # the paid care types whose price wedge differs between part-time and
  # full-time care, and the weekly hours at which a survey arrangement counts
  # as full-time.
  #
  # Params:
  #   - mode (chr): 'off' or 'scaled' (default: this run's setting)
  #
  # Returns: (list) setting, care_types (chr vec; 'none' when off),
  #   full_time_from_weekly_hours, rule
  #----------------------------------------------------------------------------

  type_labels <- c(center_low = 'low-priced centers', center_high = 'high-priced centers',
                   home = 'home-based', other_paid = 'other paid')
  if (identical(mode, 'off')) {
    return(list(setting = 'off', care_types = 'none', full_time_from_weekly_hours = NULL,
                rule = 'one price wedge per family and care type at any hours'))
  }
  list(
    setting    = mode,
    care_types = unname(type_labels[names(PRICE_WEDGE_TYPES)]),
    full_time_from_weekly_hours = WEDGE_HOURS_CUT,
    rule       = paste('family wedge times the care type\'s part-time or full-time factor',
                       '(mean wedge of that hours group over the pooled mean, from NSECE processing)')
  )
}
