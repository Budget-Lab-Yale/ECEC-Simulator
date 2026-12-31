#------------------------------------------------------------------------------
# prepare_parent_units.R
#
# Parent units in the model's working form: one row per unit (3+ child
# families split into pairs), taxes from the year's tax shells, values by work
# state in columns <name>.{none,pt,ft}.
#
# Called from: 2a (calibration), prepare_year_context (simulation)
#------------------------------------------------------------------------------



prepare_parent_units <- function(parent_units, children, households, tax_shells,
                                 cached_price_wedge) {

  #----------------------------------------------------------------------------
  # Prepare parent units in wide format for calibration and equilibrium
  # solving. Joins children and the year's tax shells, splits 3+ child
  # families into pseudofamilies, computes demographic groups, and pivots to
  # wide format.
  #
  # Params:
  #   - parent_units (df): parent unit microdata, one row per work state,
  #       dollars of the shells' year
  #   - children (df): child microdata with age and weights
  #   - households (df): household data with region
  #   - tax_shells (list): load_tax_shells()
  #   - cached_price_wedge (df or NULL): pre-computed price wedge values
  #
  # Returns: (list) named list with c1 and c2plus parent unit dataframes
  #   in wide format
  #----------------------------------------------------------------------------

  if (!all(c('job_absent1', 'job_absent2') %in% names(parent_units))) {
    stop('parent_units lack job_absent1/job_absent2 (second-parent job-absent flag, added 2026-12-11). ',
         'Interface built before that date -- rerun ACS processing (1b) without -C.')
  }

  parent_units <- parent_units %>%
    mutate(
      hours_pc = if_else(primary_caregiver == 1, hours1, hours2),
      hours_pc = replace_na(hours_pc, 0),
      weeks_pc = if_else(primary_caregiver == 1, weeks1, weeks2),
      weeks_pc = replace_na(weeks_pc, 0),
      hours_secondary = if_else(primary_caregiver == 1, hours2, hours1),
      # Demand-policy work test, second parent: single parent, at work last
      # week (hours > 0), or has job but not at work (leave, illness,
      # vacation; Anna, 2026-12-11 -- 96.3% work next year in CPS ASEC
      # linked years)
      secondary_works = is.na(hours_secondary) | hours_secondary > 0 |
        if_else(primary_caregiver == 1, job_absent2, job_absent1) %in% 1L,
      earnings_pc = if_else(primary_caregiver == 1, earnings1, earnings2)
    )

  # One row per unit ('none' record): second parents passing work test only as job-absent
  leave_only <- parent_units %>%
    filter(employment_choice == 'none', !is.na(hours_secondary), hours_secondary == 0, secondary_works)
  cat('  Second parents absent from job (pass demand-policy work test):', nrow(leave_only), 'units,',
      round(sum(if_else(leave_only$primary_caregiver == 1, leave_only$per_weight2, leave_only$per_weight1), na.rm = TRUE)),
      'weighted\n')

  # Filter to children aged 0-4 and assign within-family index
  # Explicit ordering required for deterministic pseudofamily_id construction
  children_filtered <- children %>%
    filter(age < 5) %>%
    group_by(hh_id, parent_unit_id) %>%
    arrange(age, child_id, .by_group = TRUE) %>%
    mutate(child_index = row_number()) %>%
    ungroup()

  children_wide <- children_filtered %>%
    left_join(
      tax_shells$child_slots %>% as_tibble() %>% select(hh_id, parent_unit_id, child_id, child_slot = claim_slot),
      by = c('hh_id', 'parent_unit_id', 'child_id')
    ) %>%
    # Child claimed on neither of unit's returns: no child care credit for its care
    mutate(child_slot = replace_na(child_slot, 0L)) %>%
    select(hh_id, parent_unit_id, child_index, child_id, age, child_weight, child_slot) %>%
    pivot_wider(
      id_cols     = c(hh_id, parent_unit_id),
      names_from  = child_index,
      values_from = c(child_id, age, child_weight, child_slot),
      names_glue  = '{.value}.{child_index}'
    ) %>%
    rename_with(~ gsub('^age[.]', 'child_age.', .x))

  # Join parent units with child data and split 3+ child families into pseudofamilies
  parent_units_joined <- parent_units %>%
    inner_join(children_wide, by = c('hh_id', 'parent_unit_id')) %>%
    left_join(households %>% select(hh_id, region), by = 'hh_id') %>%
    pseudofamily_split(
      n_child           = 'n_children_original',
      child_weight_stub = 'child_weight',
      other_weights     = c('per_weight1', 'per_weight2')
    )

  # n_children (effective) is min(n_children_original, 2) for choice set sizing
  parent_units_joined <- parent_units_joined %>%
    mutate(n_children = pmin(n_children_original, 2L))

  # Pre-compute minimum parent earnings for SPM poverty analysis
  parent_units_joined <- parent_units_joined %>%
    mutate(
      min_parent_earnings = case_when(
        is.na(earnings2) ~ pmax(0, earnings1),
        is.na(earnings1) ~ pmax(0, earnings2),
        TRUE ~ pmin(pmax(0, earnings1), pmax(0, earnings2))
      )
    )

  # Ensure married2 exists (single-parent units may have no spouse fields in some pipelines)
  if (!('married2' %in% names(parent_units_joined))) {
    parent_units_joined <- parent_units_joined %>% mutate(married2 = NA_integer_)
  }

  # Interfaces built before 2026-11-19 have no caregiver units
  if (!('caregiver_unit' %in% names(parent_units_joined))) {
    parent_units_joined <- parent_units_joined %>% mutate(caregiver_unit = 0L)
  }

  # Compute primary caregiver group for employment targeting
  # pc_male: 1 if primary caregiver is male, 0 if female
  # pc_age: age of primary caregiver
  # pc_age_bin: age bin for employment targeting (u25, 25_35, 35_45, 45plus)
  # pc_group: sex x age bin (e.g., F_u25, M_35_45)
  parent_units_joined <- parent_units_joined %>%
    mutate(
      pc_male = if_else(primary_caregiver == 1, male1, male2),
      pc_married = if_else(primary_caregiver == 1, married1, married2),
      pc_married = replace_na(pc_married, 0L),
      per_weight_pc = if_else(primary_caregiver == 1, per_weight1, per_weight2),
      # Weight of a pair row for child-additive quantities: family weight
      # (W / choose(m,2) on pair rows) times pair_factor = W / (m-1)
      per_weight_pair = (per_weight1 + coalesce(per_weight2, per_weight1)) / 2 * pair_factor,
      pc_age = if_else(primary_caregiver == 1, age1, age2),
      pc_age_bin = case_when(
        pc_age < 25 ~ 'u25',
        pc_age < 35 ~ '25_35',
        pc_age < 45 ~ '35_45',
        TRUE ~ '45plus'
      ),
      pc_group = paste0(if_else(pc_male == 1, 'M', 'F'), '_', pc_age_bin),
      # Caregiver units (no parent; work held at observed): own group, outside
      # EMPLOYMENT_TARGETING_GROUPS -- no targeting, no shift, not in rates
      pc_group = if_else(caregiver_unit %in% 1L, 'caregiver', pc_group)
    )

  # -- Assertions: pre-pivot data integrity ----

  # Each (hh_id, parent_unit_id, pseudofamily_id) must have exactly 3 rows
  # (none, pt, ft). If a household has fewer, the pivot will fill with NA
  # and downstream tax/AGI columns will be silently wrong. If more, the
  # pivot will create list-columns that break everything downstream.
  n_pre_pivot <- nrow(parent_units_joined)
  emp_counts <- parent_units_joined %>%
    count(hh_id, parent_unit_id, pseudofamily_id) %>%
    pull(n)
  stopifnot(all(emp_counts == 3))

  # Employment choices must be exactly {none, pt, ft} — no misspellings,
  # NAs, or extra levels that would create unexpected pivot columns.
  stopifnot(setequal(unique(parent_units_joined$employment_choice), c('none', 'pt', 'ft')))

  # Pivot to wide format by employment_choice
  parent_units_wide <- parent_units_joined %>%
    pivot_wider(
      id_cols = c(hh_id, parent_unit_id, pseudofamily_id,
                  n_children, n_children_original, child_category, n_parents,
                  hhm_id1, hhm_id2,
                  per_weight1, per_weight2, primary_caregiver, male1, male2,
                  pc_male, pc_married, per_weight_pc, per_weight_pair, pair_factor,
                  pc_age, pc_age_bin, pc_group,
                  age1, age2, married1, married2,
                  race1, race2, hispanic1, hispanic2, educ1, educ2, educd1, educd2,
                  hours_secondary, secondary_works, region, any_of(c('caregiver_unit', 'employment_observed')),
                  starts_with('child_id.'), starts_with('child_age.'), starts_with('child_weight.'),
                  starts_with('child_slot.')),
      names_from  = employment_choice,
      values_from = c(hours_pc, weeks_pc, min_parent_earnings, p_employment, earnings1, earnings2, earnings_pc),
      names_sep   = '.'
    )

  # Taxes by work state. Same parent unit and earnings as 1b, or the shells
  # belong to another ACS interface
  stopifnot(all(c('pair_factor', 'per_weight_pair') %in% names(parent_units_wide)))
  n_before <- nrow(parent_units_wide)
  parent_units_wide <- parent_units_wide %>%
    left_join(pivot_tax_shells(tax_shells$shells), by = c('hh_id', 'parent_unit_id'))
  stopifnot(nrow(parent_units_wide) == n_before)
  if (any(is.na(parent_units_wide$r1_filing_status))) {
    stop(sum(is.na(parent_units_wide$r1_filing_status)), ' parent units have no tax shell. ',
         'The shells were built on another ACS interface: see src/tax_shells/README.md.')
  }
  for (emp in EMPLOYMENT_CHOICES) {
    taxed <- parent_units_wide[[paste0('taxed_earnings_pc.', emp)]]
    gap   <- abs(taxed - parent_units_wide[[paste0('earnings_pc.', emp)]])
    if (any(is.na(gap)) || any(gap > 0.01 + 1e-6 * abs(taxed))) {
      stop('Caregiver earnings differ from the earnings taxed in the shells, work state ', emp, ': ',
           sum(is.na(gap) | gap > 0.01 + 1e-6 * abs(taxed)), ' units, largest gap $',
           format(round(max(gap, na.rm = TRUE), 2), big.mark = ','), '.\n',
           '  Either the ACS interface or Macro-Projections changed since the shells were built ',
           '(src/tax_shells/README.md).')
    }
  }

  # Join cached price_wedge values (persists across years)
  if (!is.null(cached_price_wedge)) {
    parent_units_wide <- parent_units_wide %>%
      left_join(cached_price_wedge, by = c('hh_id', 'parent_unit_id'))
  } else {
    parent_units_wide <- parent_units_wide %>%
      mutate(
        price_wedge.center_low  = 1.0,
        price_wedge.center_high = 1.0,
        price_wedge.home        = 1.0
      )
  }

  # -- Assertions: pivot produced expected result ----

  # Pivot should produce exactly 1/3 the rows (3 emp choices -> 1 wide row)
  stopifnot(nrow(parent_units_wide) == n_pre_pivot / 3)

  # The .none, .pt, .ft columns must exist for the key value columns.
  # If pivot silently dropped an employment level, these would be missing.
  stopifnot(all(c('agi.none', 'agi.pt', 'agi.ft') %in% names(parent_units_wide)))
  stopifnot(all(c('payroll_tax.none', 'payroll_tax.pt', 'payroll_tax.ft') %in% names(parent_units_wide)))

  # Key uniqueness: (hh_id, parent_unit_id, pseudofamily_id) must be unique
  # after pivot. If not, two households share an identity and their weights
  # will be silently double-counted in every downstream aggregation.
  n_unique_keys <- parent_units_wide %>%
    distinct(hh_id, parent_unit_id, pseudofamily_id) %>%
    nrow()
  stopifnot(n_unique_keys == nrow(parent_units_wide))

  # Split by child_category
  list(
    c1     = parent_units_wide %>% filter(child_category == '1'),
    c2plus = parent_units_wide %>% filter(child_category == '2+')
  )
}



tax_return_slots <- function(parent_units_df) {
  # Includes the dependent caregiver's own return when present. Older
  # shells and some subsets contain only the original slots.
  cols <- grep('^r[0-9]+_filing_status$', names(parent_units_df), value = TRUE)
  sort(as.integer(sub('^r([0-9]+)_filing_status$', '\\1', cols)))
}


pivot_tax_shells <- function(shells) {

  #----------------------------------------------------------------------------
  # Tax shells as one row per parent unit. Columns r1_*, r2_*, r3_* describe
  # each return (filing_status 0 = absent for this parent unit).
  # r1_<name>.<work state> varies by work state. Unit totals -- AGI, MAGI,
  # payroll taxes -- have no prefix.
  #
  # Params:
  #   - shells (df): load_tax_shells()$shells
  #
  # Returns: (df) one row per (hh_id, parent_unit_id)
  #----------------------------------------------------------------------------

  static_cols <- intersect(
    c('filing_status', 'dep_status', 'age1', 'age2', 'n_dep_ctc_young', 'n_dep_ctc_old',
      'n_dep_ctc_age17', 'n_dep_ctc_newborn', 'n_dep_odc', 'n_dep_cdctc', 'n_dep_eitc', 'dep_ssn_ok'),
    names(shells)
  )
  state_cols  <- c('agi', 'liab_bc', 'liab_other', 'nonref_before_cdctc', 'nonref_before_ctc',
                   'nonref_after_ctc', 'liab_pr_ctc_base', 'earned_inc', 'earned_limit', 'inv_inc')
  keys <- c('hh_id', 'parent_unit_id')

  long <- as.data.table(copy(shells))
  long[, `:=`(
    liab_other   = liab_niit + liab_surtax - other_ref,
    # Child care credit counts care costs up to the lower earner's earnings
    earned_limit = fifelse(filing_status == 2, pmin(earned_inc1, earned_inc2), earned_inc1)
  )]

  units <- dcast(long[, .(agi = sum(agi), magi = sum(magi), payroll_tax = sum(liab_pr_hh),
                          employer_payroll_tax = sum(liab_pr_er),
                          taxed_earnings_pc = max(taxed_earnings_pc)),
                      by = c(keys, 'emp_state')],
                 hh_id + parent_unit_id ~ emp_state,
                 value.var = c('agi', 'magi', 'payroll_tax', 'employer_payroll_tax', 'taxed_earnings_pc'), sep = '.')

  for (slot in sort(unique(long$return_slot))) {
    one <- long[return_slot == slot]
    stub <- paste0('r', slot, '_')

    static <- unique(one[, c(keys, static_cols), with = FALSE])
    stopifnot(!anyDuplicated(static, by = keys))
    states <- dcast(one, hh_id + parent_unit_id ~ emp_state, value.var = state_cols, sep = '.')
    slot_wide <- merge(static, states, by = keys)
    setnames(slot_wide, setdiff(names(slot_wide), keys), paste0(stub, setdiff(names(slot_wide), keys)))

    units <- merge(units, slot_wide, by = keys, all.x = TRUE)
    if (slot != 1) {
      slot_cols <- names(units)[startsWith(names(units), stub)]
      setnafill(units, fill = 0, cols = slot_cols)
    }
  }

  as_tibble(units)
}



pseudofamily_split <- function(df, n_child, child_weight_stub, other_weights = NULL) {

  #----------------------------------------------------------------------------
  # Split 3+ child families into 2-child pseudofamilies using all unordered
  # pairs of children. Adjusts family weights by choose(m,2) and child
  # weights by (m-1) to preserve population and child totals.
  #
  # Params:
  #   - df (df): parent unit dataframe with child-indexed columns (x.1, x.2, ...)
  #   - n_child (chr): column name containing original number of children
  #   - child_weight_stub (chr): stub for child weight columns (e.g., 'child_weight')
  #   - other_weights (chr vec or NULL): family/parent weight column names to adjust
  #
  # Returns: (df) dataframe with 3+ child families expanded into 2-child
  #   pseudofamilies, each with a pseudofamily_id column
  #----------------------------------------------------------------------------


  # Identify child-slot columns x.1, x.2, ..., x.K (K arbitrary)
  child_cols_all <- names(df)[grepl('\\.\\d+$', names(df))]
  if (length(child_cols_all) == 0L) {
    stop('No child-suffixed columns found (expected columns like var.1, var.2, ...).')
  }

  child_idx_all <- as.integer(sub('.*\\.(\\d+)$', '\\1', child_cols_all))

  # We will keep only the .1 and .2 slots in the output
  child_cols_drop <- child_cols_all[!child_idx_all %in% c(1L, 2L)]

  # Split into small (<=2 kids) and big (>=3 kids)
  df_small <- df %>%
    filter(is.na(.data[[n_child]]) | .data[[n_child]] <= 2) %>%
    select(-any_of(child_cols_drop))

  df_big <- df %>%
    filter(.data[[n_child]] >= 3) %>%
    mutate(.orig_row_id = row_number())

  if (nrow(df_big) == 0L) {
    return(df_small)
  }

  # Number of pseudo-families per original family = choose(m, 2)
  # Child appearance count = m - 1 (each child appears in m-1 pairs)
  df_big <- df_big %>%
    mutate(
      .n_children = .data[[n_child]],
      split_count = as.integer(choose(.n_children, 2)),
      child_appear_count = .n_children - 1L
    )

  # Replicate rows using base R (faster than tidyr::uncount)
  reps <- df_big$split_count
  idx_rep <- rep(seq_len(nrow(df_big)), times = reps)
  df_rep <- df_big[idx_rep, , drop = FALSE]

  # Pair id (1..choose(m,2)) within each original row
  df_rep$pair_id <- sequence(reps)

  # Precompute all unordered pairs for each unique m in the data
  m_vals <- sort(unique(df_rep$.n_children))
  pair_map <- setNames(
    lapply(m_vals, function(m) combn(seq_len(m), 2)),  # 2 x choose(m,2)
    as.character(m_vals)
  )

  # Assign the two child indices (child_idx_1, child_idx_2) for each replicated row
  Nrep <- nrow(df_rep)
  child_idx_1 <- integer(Nrep)
  child_idx_2 <- integer(Nrep)

  nchild_vec <- df_rep$.n_children
  for (m in m_vals) {
    rows_m <- which(nchild_vec == m)
    mat_m  <- pair_map[[as.character(m)]]
    rvec   <- df_rep$pair_id[rows_m]
    child_idx_1[rows_m] <- mat_m[1, rvec]
    child_idx_2[rows_m] <- mat_m[2, rvec]
  }

  # Direct-copy approach:
  # For each base variable 'x' with columns x.1, x.2, ..., create:
  #   x.1 <- x.<child_idx_1>
  #   x.2 <- x.<child_idx_2>
  # Then we drop all x.k for k>=3 at the end.
  base_vars <- unique(sub('\\.\\d+$', '', child_cols_all))

  for (b in base_vars) {

    # Candidate source columns for this base var
    # (We check existence because some bases may not have all child slots.)
    # We'll only ever write into b.1 and b.2.
    src_candidates <- names(df_rep)[startsWith(names(df_rep), paste0(b, '.')) & grepl('\\.\\d+$', names(df_rep))]
    if (length(src_candidates) == 0L) next

    # Use the first existing source as a type template
    template <- df_rep[[src_candidates[1]]]
    dest1 <- template; dest1[] <- NA
    dest2 <- template; dest2[] <- NA

    # Fill dest1/dest2 by child index, in chunks (keeps types, avoids reshaping)
    # Only loop over the indices that actually appear.
    for (c in sort(unique(child_idx_1))) {
      col_c <- paste0(b, '.', c)
      if (!col_c %in% names(df_rep)) next
      rows <- which(child_idx_1 == c)
      dest1[rows] <- df_rep[[col_c]][rows]
    }

    for (c in sort(unique(child_idx_2))) {
      col_c <- paste0(b, '.', c)
      if (!col_c %in% names(df_rep)) next
      rows <- which(child_idx_2 == c)
      dest2[rows] <- df_rep[[col_c]][rows]
    }

    df_rep[[paste0(b, '.1')]] <- dest1
    df_rep[[paste0(b, '.2')]] <- dest2
  }

  # Drop all child slots other than .1 and .2
  df_rep <- df_rep %>%
    select(-any_of(child_cols_drop))

  # Adjust weights to account for splitting:
  #   - Family/parent weights: divide by split_count = choose(m,2) to preserve family totals
  #   - Child weights: divide by child_appear_count = (m-1) to preserve child totals
  #
  # Rationale: Each child appears in (m-1) pairs, so dividing by (m-1) ensures
  # that summing across all pseudofamilies recovers the original child weight.
  child_weight_cols <- paste0(child_weight_stub, '.', c(1, 2))
  child_weight_cols <- child_weight_cols[child_weight_cols %in% names(df_rep)]
  family_weight_cols <- other_weights[other_weights %in% names(df_rep)]

  # Adjust family/parent weights by split_count
  if (length(family_weight_cols) > 0L) {
    df_rep <- df_rep %>%
      mutate(across(all_of(family_weight_cols), ~ .x / split_count))
  }

  # Adjust child weights by child_appear_count
  if (length(child_weight_cols) > 0L) {
    df_rep <- df_rep %>%
      mutate(across(all_of(child_weight_cols), ~ .x / child_appear_count))
  }

  # pair_factor = choose(m,2) / (m-1) = m/2: turns a family weight on a pair
  # row (W / choose(m,2)) into the pair weight W / (m-1) that counts each
  # child once for child-additive quantities (subsidies, CDCTC, care hours;
  # the calibration's care fit). 1 for families with <= 2 children.
  df_rep <- df_rep %>%
    mutate(pair_factor = split_count / child_appear_count)

  # Rename pair_id to pseudofamily_id for clarity
  df_rep <- df_rep %>%
    rename(pseudofamily_id = pair_id)

  # Clean up helper columns (keep pseudofamily_id for pivot uniqueness)
  df_rep <- df_rep %>%
    select(-any_of(c('.orig_row_id', 'split_count', 'child_appear_count', '.n_children')))

  # Add pseudofamily_id = 1 to small families for consistency
  df_small <- df_small %>%
    mutate(pseudofamily_id = 1L, pair_factor = 1)

  # Combine back with <=2-kid families
  bind_rows(df_small, df_rep)
}
