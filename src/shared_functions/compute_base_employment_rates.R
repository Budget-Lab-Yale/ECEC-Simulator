compute_base_employment_rates <- function(parent_units, children) {

  #----------------------------------------------------------------------------
  # Base employment rates of the employment-targeting groups: the share of
  # primary caregivers at work (part time or full time) in the data year, by
  # sex and age group, on the data year's person weights.
  #
  # The employment target of a group in simulation year t is this rate times
  # the projected growth of the group's employment rate from the data year to
  # t (get_employment_targets()). The rate therefore has to be the group's
  # rate on the data year's population. It is computed once per run, on the
  # simulation's base tables BEFORE they are aged (initialize_simulation()),
  # and used unchanged in every simulated year, by single-process runs and
  # SLURM year jobs alike. Computing it on a simulated year's parent units
  # instead (as was done until Dec 24, 2026) would count the model's own
  # reweighting between the data year and that year a second time, on top of
  # the projected growth.
  #
  # Same families, weights and probabilities as the solver's group rates
  # (compute_group_employment_rate()): parent units with a child under 5,
  # caregiver units left out (no parent in the household; not targeted), the
  # primary caregiver's person weight, and the stored baseline employment
  # probabilities (p_employment of the part-time and full-time rows; in
  # current interfaces the indicator of the observed work state, so the rate
  # is the observed share). A family with three or more children under 5
  # enters the simulation as one row per pair of children with its weight
  # split evenly over the pairs, which sums to the one family row used here.
  #
  # Params:
  #   - parent_units (df): base parent units, un-aged, one row per unit and
  #       work state (hh_id, parent_unit_id, employment_choice, p_employment,
  #       primary_caregiver, per_weight1/2, age1/2, male1/2; caregiver_unit
  #       if the interface has caregiver units)
  #   - children (df): base children (hh_id, parent_unit_id, age)
  #
  # Returns: (num vec) employment rate by group, named by
  #   EMPLOYMENT_TARGETING_GROUPS (0 for a group with no family)
  #----------------------------------------------------------------------------

  if (!('caregiver_unit' %in% names(parent_units))) {
    parent_units <- parent_units %>% mutate(caregiver_unit = 0L)
  }

  families <- parent_units %>%
    semi_join(children %>% filter(age < 5) %>% distinct(hh_id, parent_unit_id),
              by = c('hh_id', 'parent_unit_id')) %>%
    filter(!(caregiver_unit %in% 1L)) %>%
    mutate(
      pc_male   = if_else(primary_caregiver == 1, male1, male2),
      pc_age    = if_else(primary_caregiver == 1, age1, age2),
      weight    = replace_na(if_else(primary_caregiver == 1, per_weight1, per_weight2), 0),
      # Age bins and group labels as in prepare_parent_units()
      pc_age_bin = case_when(
        pc_age < 25 ~ 'u25',
        pc_age < 35 ~ '25_35',
        pc_age < 45 ~ '35_45',
        TRUE ~ '45plus'
      ),
      pc_group = paste0(if_else(pc_male == 1, 'M', 'F'), '_', pc_age_bin)
    ) %>%
    group_by(hh_id, parent_unit_id, pc_group) %>%
    summarise(
      weight   = weight[1],
      emp_prob = sum(replace_na(p_employment[employment_choice %in% c('pt', 'ft')], 0)),
      .groups  = 'drop'
    )

  result <- setNames(rep(0, length(EMPLOYMENT_TARGETING_GROUPS)), EMPLOYMENT_TARGETING_GROUPS)
  if (nrow(families) == 0) {
    warning('compute_base_employment_rates: no parent units with a child under 5 found')
    return(result)
  }

  rates <- families %>%
    group_by(pc_group) %>%
    summarise(emp_rate = sum(emp_prob * weight) / sum(weight), .groups = 'drop')

  known <- rates$pc_group %in% EMPLOYMENT_TARGETING_GROUPS
  result[rates$pc_group[known]] <- rates$emp_rate[known]

  result
}
