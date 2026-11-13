#------------------------------------------------------------------------------
# 1b_acs_processing.R
#
# ACS Processing: demand-side imputations including earnings, ECEC enrollment
# (actual care given observed employment), and SPM unit processing.
#
# Primary function: run_acs_processing()
# Called from: main.R
#------------------------------------------------------------------------------



run_acs_processing <- function() {

  #----------------------------------------------------------------------------
  # Process 2019 ACS data for demand-side calibration. Produces hierarchical
  # household tables, earnings imputations (Heckman), ECEC enrollment
  # imputations (NSECE-trained chain: marginals per child and joints for
  # every under-5 pair), and SPM unit processing. Requires NSECE data from
  # run_nsece_processing() or copy_nsece_interface().
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  # Get estimation data info
  estimation_info <- get_estimation_info()


  #---------------------------------------------------------------------------
  # Local helpers (used multiple times below)
  #---------------------------------------------------------------------------

  fit_heckman <- function(data, suffix, include_married) {

    #--------------------------------------------------------------------------
    # Fit a Heckman two-step selection model for hourly earnings imputation.
    # Estimates selection into employment and outcome (log hourly earnings),
    # then returns exponentiated unconditional predictions with variance.
    #
    # Params:
    #   - data (df): Parent units dataframe with suffixed columns (e.g. age1)
    #   - suffix (chr): Parent column suffix ('1' or '2')
    #   - include_married (logical): Whether to include marital status in
    #     the selection equation
    #
    # Returns: (list) With elements 'model' (sampleSelection object) and
    #   'fitted_values' (num vec of predicted hourly earnings in levels)
    #--------------------------------------------------------------------------

    model_data <- data %>%
      mutate(
        works               = as.integer(!is.na(.data[[paste0('hourly_earnings', suffix)]]) & .data[[paste0('hourly_earnings', suffix)]] > 0),
        log_hourly_earnings = log(if_else(works == 1, .data[[paste0('hourly_earnings', suffix)]], NA_real_))
      ) %>%
      select(
        per_weight = !!sym(paste0('per_weight', suffix)),
        works, log_hourly_earnings,
        age      = !!sym(paste0('age', suffix)),
        male     = !!sym(paste0('male', suffix)),
        educ     = !!sym(paste0('educ', suffix)),
        race     = !!sym(paste0('race', suffix)),
        hispanic = !!sym(paste0('hispanic', suffix)),
        married  = !!sym(paste0('married', suffix)),
        n_kids_0to2,
        n_kids_3to5,
        n_kids_6to12
      )

    selection_formula <- if (include_married) {
      works ~ poly(age, 2) + male + hispanic + as.factor(race) + as.factor(educ) + married + n_kids_0to2 + n_kids_3to5 + n_kids_6to12
    } else {
      works ~ poly(age, 2) + male + hispanic + as.factor(race) + as.factor(educ) + n_kids_0to2 + n_kids_3to5 + n_kids_6to12
    }

    model <- selection(
      selection = selection_formula,
      outcome   = log_hourly_earnings ~ poly(age, 2) + male + hispanic + as.factor(race) + as.factor(educ),
      data      = model_data,
      weights   = model_data$per_weight,
      method    = 'ml'
    )

    predictions <- predict(model, newdata = model_data, type = 'unconditional')
    sigma <- model$estimate['sigma']
    predictions_with_variance <- predictions + rnorm(length(predictions), mean = 0, sd = sigma)

    list(
      model = model,
      fitted_values = exp(predictions_with_variance)
    )
  }

  compute_distribution_by_parents <- function(data, group_var, weight_expr, prefix = '') {

    #--------------------------------------------------------------------------
    # Compute weighted percentage distribution of a variable by parent count.
    # Groups by n_parents and the specified variable, calculates weighted
    # shares, then pivots wide with one column per parent count.
    #
    # Params:
    #   - data (df): Dataframe with n_parents column and the group variable
    #   - group_var (chr): Name of the variable to compute distribution over
    #   - weight_expr (expr): Unquoted expression for the weight column
    #   - prefix (chr): Prefix for pivoted column names (default '')
    #
    # Returns: (df) Wide-format table with columns: subcategory,
    #   {prefix}n_parents_1, {prefix}n_parents_2
    #--------------------------------------------------------------------------

    data %>%
      group_by(n_parents, !!sym(group_var)) %>%
      summarise(weighted_children = sum(!!weight_expr), .groups = 'drop') %>%
      group_by(n_parents) %>%
      mutate(pct = 100 * weighted_children / sum(weighted_children)) %>%
      ungroup() %>%
      select(n_parents, subcategory = !!sym(group_var), pct) %>%
      pivot_wider(
        names_from = n_parents, values_from = pct,
        names_prefix = paste0(prefix, 'n_parents_')
      )
  }

  #-------------------------------------------
  # Load NSECE household data (required for imputations)
  #-------------------------------------------

  nsece_parent_units_path <- file.path(estimation_info$paths$data, 'nsece_parent_units_2019.csv')
  if (!file.exists(nsece_parent_units_path)) {
    stop('NSECE data not found. Run run_nsece_processing() first or specify --nsece-interface.')
  }

  processed_nsece_hh <- list()
  nsece_tables <- c('households', 'household_members', 'children', 'parent_units', 'providers', 'enrollment')
  for (table_name in nsece_tables) {
    table_path <- file.path(estimation_info$paths$data, paste0('nsece_', table_name, '_2019.csv'))
    if (file.exists(table_path)) {
      processed_nsece_hh[[table_name]] <- fread(table_path)
    }
  }


  #------------------------------------------------
  # Process 2019 ACS (for demand model estimation)
  #------------------------------------------------

  cat('Processing 2019 ACS data...\n')

  acs_raw_path <- file.path(estimation_info$paths$ACS, 'ipums_usa.csv')
  if (!file.exists(acs_raw_path)) {
    stop('ACS data file not found: ', acs_raw_path, '\n',
         'Please ensure raw ACS data exists.')
  }

  acs_raw <- acs_raw_path %>%
    fread() %>%
    tibble()

  # Corrected Census tax-unit crosswalk (April 2024 Census correction).
  # The legacy IPUMS TAXID splits nearly all married couples into two
  # separate tax units; see docs/ecec_team_taxid_memo_2026-08-17.md.
  crosswalk_path <- file.path(estimation_info$paths[['Census-ACS-SPM']],
                              'tax_unit_crosswalk_2019.csv')
  if (!file.exists(crosswalk_path)) {
    stop('Corrected Census tax-unit crosswalk not found: ', crosswalk_path, '\n',
         'Build it with make_crosswalk.R in that directory (see its README.md).')
  }

  taxid_crosswalk <- crosswalk_path %>%
    fread(integer64 = 'double') %>%
    tibble() %>%
    transmute(
      census_serialno       = as.numeric(serialno),
      PERNUM                = as.integer(sporder),
      tax_unit_id_corrected = tax_unit,
      agi_corrected         = agi
    )

  # Filter to 2019 and build hierarchical tables
  processed_acs_2019 <- {

    # Join keys: Census serialno = IPUMS CBSERIAL - 2019000000000,
    #            Census sporder  = IPUMS PERNUM
    acs <- acs_raw %>%
      filter(YEAR == 2019) %>%
      filter(GQ == 1 | GQ == 2) %>%
      mutate(census_serialno = as.numeric(CBSERIAL) - 2019000000000) %>%
      left_join(taxid_crosswalk, by = c('census_serialno', 'PERNUM')) %>%
      select(
        hh_id = SERIAL,
        HHWT,
        HHINCOME,
        REGION,
        PERNUM, PERWT,
        AGE, SEX, MARST, RACE, HISPAN, EDUC,
        RELATE,
        SPLOC, MOMLOC, POPLOC, MOMLOC2, POPLOC2,
        UHRSWORK, WKSWORK1, EMPSTATD, INCWAGE, INCBUS00,
        census_serialno,
        tax_unit_id = tax_unit_id_corrected,
        tax_unit_id_legacy = TAXID,
        agi = ADJGINC,
        agi_corrected,
        any_of(c('SPMFAMUNIT', 'SPMTOTRES', 'SPMTHRESH',
                 'SPMCHXPNS', 'SPMWKXPNS', 'SPMCAPXPNS'))
      ) %>%
      mutate(tax_unit_id_legacy = as.numeric(tax_unit_id_legacy))

    # -- Assertions: crosswalk join quality ----

    # Sanity on the reconstructed join key (catches integer64 mishandling)
    stopifnot('census_serialno' %in% names(acs))
    stopifnot(is.finite(min(acs$census_serialno)))
    stopifnot(min(acs$census_serialno) >= 1)
    stopifnot(max(acs$census_serialno) <= 2e6)

    # Every person in the ECEC universe must match a corrected record
    n_unmatched <- sum(is.na(acs$tax_unit_id))
    if (n_unmatched > 0) {
      stop('Corrected tax-unit crosswalk failed to match ', n_unmatched,
           ' of ', nrow(acs), ' persons. Check crosswalk vintage and join keys.')
    }

    # The correction changes identifiers, not AGI: corrected person-level AGI
    # must equal IPUMS ADJGINC within $0.50 for every person
    max_agi_diff <- max(abs(acs$agi_corrected - acs$agi))
    if (is.na(max_agi_diff) || max_agi_diff > 0.51) {
      stop('Corrected AGI differs from ADJGINC by up to $', max_agi_diff,
           '. Expected agreement within $0.50; check crosswalk contents.')
    }

    # Corrected IDs must not collide across households
    n_collisions <- acs %>%
      distinct(hh_id, tax_unit_id) %>%
      count(tax_unit_id) %>%
      filter(n > 1) %>%
      nrow()
    stopifnot(n_collisions == 0)

    acs <- acs %>%
      select(-census_serialno, -agi_corrected)

    cat('  Corrected tax-unit crosswalk: matched', nrow(acs), 'persons;',
        n_distinct(acs$tax_unit_id_legacy), 'legacy units ->',
        n_distinct(acs$tax_unit_id), 'corrected units\n')

    # Subset to specified fraction of households if calib_sample < 100
    if (calib_sample < 100) {
      cat('Using', calib_sample, '% of ACS sample for calibration\n')
      set.seed(random_seed_base)

      random_hh <- acs %>%
        distinct(hh_id, HHWT) %>%
        slice_sample(prop = calib_sample / 100) %>%
        pull(hh_id)

      acs <- acs %>%
        filter(hh_id %in% random_hh) %>%
        mutate(
          HHWT  = HHWT  / (calib_sample / 100),
          PERWT = PERWT / (calib_sample / 100)
        )
    }


    #------------
    # Households
    #------------

    households <- acs %>%
      group_by(hh_id) %>%
      summarise(
        hh_weight = first(HHWT),
        income    = first(HHINCOME),
        # IPUMS REGION is a 2-digit division code (11-42). First digit is region.
        region    = first(REGION) %/% 10L,
        n_members = n(),
        .groups   = 'drop'
      )


    #--------------------------
    # Children (age <= 12 only)
    #--------------------------

    children <- acs %>%
      filter(AGE <= 12) %>%
      mutate(
        child_id     = PERNUM,
        child_weight = PERWT,
        age          = AGE,
        male         = as.integer(SEX == 1)
      ) %>%
      select(hh_id, child_id, tax_unit_id, tax_unit_id_legacy, child_weight, age, male) %>%
      arrange(hh_id, child_id)


    #---------------------------------------
    # Household members (all persons in HH)
    #---------------------------------------

    household_members <- acs %>%
      mutate(
        child_id    = if_else(AGE <= 12, PERNUM, NA),
        hhm_id      = if_else(AGE > 12, PERNUM, NA),
        male        = as.integer(SEX == 1),
        married     = as.integer(MARST %in% 1:2),
        hispanic    = as.integer(HISPAN != 0),
        # Employment is point-in-time: a person works only if at work in
        # the reference week (EMPSTATD 10), matching the NSECE "did any work
        # for pay last week" item the care-choice forest is trained on.
        # Hours and weeks still come from the past 12 months (the ACS has no
        # hours-last-week item) and are zeroed for people not at work.
        # Earnings stay annual, and the hourly wage uses the annual measures
        # so people not at work now keep a wage for counterfactual work.
        at_work     = as.integer(EMPSTATD == 10),
        hours       = if_else(at_work == 1L, as.numeric(UHRSWORK), 0),
        weeks       = if_else(at_work == 1L, as.numeric(WKSWORK1), 0),
        wages       = if_else(INCWAGE  != 999999, INCWAGE,  0),
        se_earnings = if_else(INCBUS00 != 999999, INCBUS00, 0),
        earnings    = wages + se_earnings,
        hourly_earnings = if_else(
          WKSWORK1 > 0 & UHRSWORK > 0 & earnings > 0,
          earnings / (WKSWORK1 * UHRSWORK),
          NA
        )
      ) %>%
      select(
        hh_id, hhm_id, child_id, tax_unit_id, tax_unit_id_legacy, per_weight = PERWT,
        age = AGE, male, married,
        race = RACE, hispanic,
        educ = EDUC,
        hours, weeks, earnings, hourly_earnings
      ) %>%
      arrange(hh_id, hhm_id)


    #-------------------
    # Parent unit table
    #-------------------

    # Build links child (<=12) -> parents using MOMLOC/POPLOC and *_LOC2 (same-sex)
    child_parents_long <- acs %>%
      filter(AGE <= 12) %>%
      select(hh_id, child_id = PERNUM, MOMLOC, POPLOC, MOMLOC2, POPLOC2) %>%
      pivot_longer(
        cols      = c(MOMLOC, POPLOC, MOMLOC2, POPLOC2),
        names_to  = 'which_parent',
        values_to = 'parent_hhm_id'
      ) %>%
      filter(!is.na(parent_hhm_id) & parent_hhm_id > 0) %>%
      arrange(hh_id, child_id, which_parent)

    # For each child, collapse to at most 2 unique parents and make a unit id
    parent_units_core <- child_parents_long %>%
      group_by(hh_id, child_id) %>%
      summarise(
        hhm_id1 = sort(unique(parent_hhm_id))[1],
        hhm_id2 = sort(unique(parent_hhm_id))[2],
        .groups = 'drop'
      ) %>%
      mutate(
        parent_unit_id = if_else(
          is.na(hhm_id2),
          as.character(hhm_id1),
          paste0(hhm_id1, '_', hhm_id2)
        ),
        n_parents = if_else(is.na(hhm_id2), 1L, 2L),
        .after = child_id
      )

    # Add parent_unit_id onto the children table
    children <- children %>%
      left_join(
        parent_units_core %>% select(hh_id, child_id, parent_unit_id),
        by = c('hh_id', 'child_id')
      ) %>%
      relocate(parent_unit_id, .after = child_id) %>%
      relocate(tax_unit_id, .after = parent_unit_id) %>%
      arrange(hh_id, child_id)

    # Count children under 5 per parent unit and create child_category
    child_counts <- children %>%
      filter(age < 5) %>%
      group_by(hh_id, parent_unit_id) %>%
      summarise(n_children_original = n(), .groups = 'drop') %>%
      mutate(
        child_category = case_when(
          n_children_original == 1 ~ '1',
          n_children_original >= 2 ~ '2+'
        )
      )

    # Deduplicate parent_units to one row per unique parent unit per hh
    parent_units_core <- parent_units_core %>%
      distinct(hh_id, parent_unit_id, .keep_all = TRUE) %>%
      select(-child_id) %>%
      left_join(child_counts, by = c('hh_id', 'parent_unit_id')) %>%
      arrange(hh_id, parent_unit_id)

    # Attach parent 1 and parent 2 attributes to the parent unit row
    parent_units <- parent_units_core %>%
      left_join(
        household_members %>%
          filter(is.na(child_id)) %>%
          select(-child_id) %>%
          rename_with(~ paste0(.x, '1'), -c(hh_id, hhm_id)) %>%
          rename(hhm_id1 = hhm_id),
        by = c('hh_id', 'hhm_id1')
      ) %>%
      left_join(
        household_members %>%
          filter(is.na(child_id)) %>%
          select(-child_id) %>%
          rename_with(~ paste0(.x, '2'), -c(hh_id, hhm_id)) %>%
          rename(hhm_id2 = hhm_id),
        by = c('hh_id', 'hhm_id2')
      ) %>%
      select(
        hh_id, parent_unit_id,
        n_parents, n_children_original, child_category,
        hhm_id1, hhm_id2,
        tax_unit_id1, tax_unit_id2,
        per_weight1, per_weight2,
        age1, male1, married1, race1, hispanic1, educ1,
        age2, male2, married2, race2, hispanic2, educ2,
        hours1, weeks1, earnings1, hourly_earnings1,
        hours2, weeks2, earnings2, hourly_earnings2
      ) %>%
      # Filter out parent units where any parent is under 18
      filter(age1 >= 18 & (is.na(age2) | age2 >= 18)) %>%
      arrange(hh_id)


    #----------------
    # Tax unit table
    #----------------

    # AGI cannot be taken as first(agi): person-level AGI is attached to
    # legacy tax-unit fragments (joint AGI on one spouse's record, zero on
    # the other), so corrected-unit AGI is reconstructed from deduplicated
    # fragments. See reconstruct_tax_unit_agi() for the full rule.
    tax_units <- acs %>%
      group_by(hh_id, tax_unit_id) %>%
      summarise(
        tax_unit_weight = mean(PERWT),
        filing_status = case_when(
          any(MARST == 1)   ~ 2,
          sum(AGE < 18) > 0 ~ 4,
          T                 ~ 1
        ),
        n_dep_u13 = pmin(3, sum(AGE <= 12)),
        .groups = 'drop'
      ) %>%
      left_join(
        reconstruct_tax_unit_agi(acs),
        by = c('hh_id', 'tax_unit_id')
      ) %>%
      select(hh_id, tax_unit_id, tax_unit_weight, filing_status, n_dep_u13,
             agi, n_legacy_fragments, has_survivor_fragment) %>%
      arrange(hh_id, tax_unit_id)

    stopifnot(!anyNA(tax_units$agi))


    #-------------------------------------------
    # Tax-unit correction diagnostics
    #-------------------------------------------

    # Reciprocal married spouse pairs: share assigned to one tax unit under
    # the legacy vs corrected identifiers (headline check from the memos:
    # ~0.13% legacy vs ~99.4% corrected in the full sample)
    married_persons <- acs %>%
      filter(MARST == 1, SPLOC > 0) %>%
      select(hh_id, PERNUM, SPLOC, PERWT, tax_unit_id, tax_unit_id_legacy)

    spouse_pairs <- married_persons %>%
      inner_join(
        married_persons %>%
          rename(sp_PERNUM = PERNUM, sp_SPLOC = SPLOC, sp_PERWT = PERWT,
                 sp_tax_unit_id = tax_unit_id,
                 sp_tax_unit_id_legacy = tax_unit_id_legacy),
        by = c('hh_id', 'SPLOC' = 'sp_PERNUM')
      ) %>%
      filter(sp_SPLOC == PERNUM, PERNUM < SPLOC) %>%
      mutate(
        pair_weight    = (PERWT + sp_PERWT) / 2,
        legacy_same    = tax_unit_id_legacy == sp_tax_unit_id_legacy,
        corrected_same = tax_unit_id == sp_tax_unit_id
      )

    # Married two-parent units sharing one corrected tax unit
    married_pu <- parent_units %>%
      filter(n_parents == 2, married1 == 1, married2 == 1) %>%
      mutate(shared_tu = tax_unit_id1 == tax_unit_id2)

    fragment_dist <- tax_units %>% count(n_legacy_fragments)

    diagnostics <- c(
      'Tax-unit correction diagnostics (corrected Census Tax_unit crosswalk)',
      paste('Generated:', format(Sys.time())),
      paste('Sample:', calib_sample, '% of ACS households'),
      '',
      paste('Persons in ECEC universe:', nrow(acs)),
      paste('Distinct legacy tax units:', n_distinct(acs$tax_unit_id_legacy)),
      paste('Distinct corrected tax units:', nrow(tax_units)),
      '',
      'Legacy fragments per corrected unit:',
      paste0('  ', fragment_dist$n_legacy_fragments, ' fragment(s): ',
             fragment_dist$n, ' units'),
      paste('Corrected units without a survivor fragment:',
            sum(!tax_units$has_survivor_fragment)),
      '',
      paste('Reciprocal married spouse pairs:', nrow(spouse_pairs)),
      sprintf('  Legacy same-unit share:    %.5f unweighted; %.5f weighted',
              mean(spouse_pairs$legacy_same),
              weighted.mean(spouse_pairs$legacy_same, spouse_pairs$pair_weight)),
      sprintf('  Corrected same-unit share: %.5f unweighted; %.5f weighted',
              mean(spouse_pairs$corrected_same),
              weighted.mean(spouse_pairs$corrected_same, spouse_pairs$pair_weight)),
      '',
      paste('Married two-parent units:', nrow(married_pu)),
      sprintf('  Shared corrected tax unit: %.5f unweighted; %.5f weighted',
              mean(married_pu$shared_tu),
              weighted.mean(married_pu$shared_tu, married_pu$per_weight1))
    )

    writeLines(diagnostics,
               file.path(estimation_info$paths$models,
                         'taxid_correction_diagnostics.txt'))

    cat('  Married spouse pairs sharing a tax unit: legacy',
        sprintf('%.3f%%,', 100 * mean(spouse_pairs$legacy_same)),
        'corrected', sprintf('%.3f%%\n', 100 * mean(spouse_pairs$corrected_same)))

    # Remove earnings info from household members table -- we only need it for parents
    household_members <- household_members %>%
      select(-hours, -weeks, -earnings, -hourly_earnings)

    list(
      households        = households,
      household_members = household_members,
      children          = children,
      parent_units      = parent_units,
      tax_units         = tax_units
    )
  }

  #------------------------------------------------
  # Earnings imputation (Heckman selection model)
  #------------------------------------------------

  processed_acs_2019$parent_units <- {

    set.seed(random_seed_base + 4)

    # Add children counts for earnings predictors
    parent_units_enhanced <- processed_acs_2019$parent_units %>%
      left_join(
        processed_acs_2019$children %>%
          group_by(hh_id, parent_unit_id) %>%
          summarise(
            n_kids_0to2  = sum(age <= 2),
            n_kids_3to5  = sum(age >= 3 & age <= 5),
            n_kids_6to12 = sum(age >= 6 & age <= 12),
            .groups = 'drop'
          ),
        by = c('hh_id', 'parent_unit_id')
      )

    # Fit Heckman models for parent 1 (all) and parent 2 (couples only)
    heckman_model1 <- fit_heckman(parent_units_enhanced, '1', include_married = TRUE)
    heckman_model2 <- fit_heckman(
      parent_units_enhanced %>% filter(!is.na(hhm_id2)),
      '2', include_married = FALSE
    )

    # Save model summaries
    writeLines(capture.output(summary(heckman_model1$model)), con = file.path(estimation_info$paths$output, 'models/heckman1.txt'))
    writeLines(capture.output(summary(heckman_model2$model)), con = file.path(estimation_info$paths$output, 'models/heckman2.txt'))

    # Assign fitted values
    parent_units <- processed_acs_2019$parent_units
    parent_units$hourly_earnings1_hat <- heckman_model1$fitted_values
    parent_units[!is.na(parent_units$hhm_id2), 'hourly_earnings2_hat'] <- heckman_model2$fitted_values

    # Replace values for nonworkers
    parent_units %>%
      mutate(
        imputed_earnings1 = as.integer(is.na(hourly_earnings1) | hourly_earnings1 <= 0),
        hourly_earnings1 = if_else(
          imputed_earnings1 == 1,
          hourly_earnings1_hat,
          hourly_earnings1
        ),
        imputed_earnings2 = as.integer(!is.na(hhm_id2) & (is.na(hourly_earnings2) | hourly_earnings2 <= 0)),
        hourly_earnings2 = if_else(
          imputed_earnings2 == 1,
          hourly_earnings2_hat,
          hourly_earnings2
        )
      ) %>%
      select(-hourly_earnings1_hat, -hourly_earnings2_hat)
  }


  #----------------------------------------------------------------------------
  # ECEC enrollment imputation
  #
  # NSECE-trained chain (shared_functions/get_ecec_imputation_specs.R) applied
  # to ACS children, predicting ACTUAL care given observed employment (no
  # counterfactual employment states):
  #   Stage A  P(type | X)                child level, all under-5 children
  #   Stage C1 P(ft | type, X)            first role (only / older child)
  #   Stage B  P(type_y | class_o, X)     younger child given older child
  #   Stage C2 P(ft_y | type_y, class_o)  younger child's hours
  # Outputs: per-child marginals (A x C1) and a joint for EVERY under-5 pair
  # in each parent unit (the pseudofamilies 2a/3b build), youngest-first.
  #----------------------------------------------------------------------------

  ecec_result <- {

    set.seed(random_seed_base + 1)
    imputation_specs <- get_ecec_imputation_specs()

    cat('ECEC imputation: building NSECE training features...\n')
    nsece_income_pctiles <- compute_income_pctiles(
      processed_nsece_hh$children, processed_nsece_hh$households
    )
    nsece_child_features <- build_ecec_features(
      children          = processed_nsece_hh$children,
      parent_units      = processed_nsece_hh$parent_units,
      households        = processed_nsece_hh$households,
      household_members = processed_nsece_hh$household_members,
      enrollment        = processed_nsece_hh$enrollment,
      income_pctiles    = nsece_income_pctiles,
      source_label      = 'NSECE',
      is_nsece          = TRUE
    )
    nsece_pair_features <- build_ecec_pairs(nsece_child_features)
    training <- prepare_ecec_training_data(nsece_child_features, nsece_pair_features)
    cat(sprintf('  Training rows: A %d | C1 %d | B %d | C2 %d | BR %d | C2R %d\n',
                nrow(training$A), nrow(training$C1), nrow(training$B), nrow(training$C2),
                nrow(training$BR), nrow(training$C2R)))

    cat('ECEC imputation: building ACS prediction features...\n')
    acs_income_pctiles <- compute_income_pctiles(
      processed_acs_2019$children, processed_acs_2019$households
    )
    acs_child_features <- build_ecec_features(
      children          = processed_acs_2019$children,
      parent_units      = processed_acs_2019$parent_units,
      households        = processed_acs_2019$households,
      household_members = processed_acs_2019$household_members,
      enrollment        = NULL,
      income_pctiles    = acs_income_pctiles,
      source_label      = 'ACS',
      is_nsece          = FALSE
    )

    # Calibration needs a prediction for every under-5 child in a parent
    # unit, so ACS features must be complete
    if (any(!acs_child_features$complete_features)) {
      bad <- acs_child_features %>% filter(!complete_features)
      stop('ECEC imputation: ', nrow(bad), ' ACS children have incomplete features ',
           '(e.g. hh_id ', bad$hh_id[1], ', parent_unit_id ', bad$parent_unit_id[1], '). ',
           'Check parent ages/sex, household income, and region in ACS processing.')
    }
    acs_pair_features <- build_ecec_pairs(acs_child_features)

    cat('ECEC imputation: fitting chain stages (specs from get_ecec_production_specs())...\n')
    stages <- fit_ecec_chain(training, imputation_specs$specs, seed = random_seed_base + 1)

    # Stage reports
    for (stage_name in names(stages)) {
      stage <- stages[[stage_name]]
      out <- capture.output({
        cat('ECEC imputation stage', stage_name, '\n')
        cat('Outcome:', stage$outcome, '| levels:', paste(stage$outcome_levels, collapse = ', '), '\n')
        cat('Training rows:', nrow(training[[stage_name]]), '\n')
        cat('Features:', paste(stage$features, collapse = ', '), '\n')
        cat('Spec:\n'); str(stage$spec)
        cat('\nBaseline (marginal):\n'); print(round(stage$baseline$marginal, 4))
        if (!is.null(stage$fit$model)) { cat('\nModel:\n'); print(stage$fit$model) }
        if (!is.null(stage$fit$models)) {
          cat('\nxgboost seed ensemble:', length(stage$fit$models), 'members; rounds by xgb.cv:',
              paste(stage$fit$n_rounds, collapse = ', '), '\n')
          cat('\nFirst member:\n'); print(stage$fit$models[[1]])
        }
      })
      writeLines(out, file.path(estimation_info$paths$output, 'models',
                                sprintf('ecec_stage_%s.txt', stage_name)))
    }

    cat('ECEC imputation: predicting ACS marginals and pair joints...\n')
    chain <- predict_ecec_chain(stages, acs_child_features, acs_pair_features)

    enrollment <- chain$marginals %>%
      tibble() %>%
      select(hh_id, child_id, parent_unit_id, child_weight,
             ecec_choice, ecec_hours_choice, p_enrollment)

    enrollment_joint <- chain$joint %>%
      tibble()

    # -- Assertions: imputation integrity ----

    # Marginals and joints sum to 1
    marg_sums <- rowSums(chain$marginal_matrix)
    if (any(abs(marg_sums - 1) > 1e-6)) {
      stop('ECEC imputation: child marginals do not sum to 1 (max deviation ',
           signif(max(abs(marg_sums - 1)), 3), ').')
    }
    joint_sums <- chain$joint[, .(s = sum(p_joint)), by = .(hh_id, parent_unit_id, child_id_1, child_id_2)]
    if (any(abs(joint_sums$s - 1) > 1e-6)) {
      stop('ECEC imputation: pair joints do not sum to 1 (max deviation ',
           signif(max(abs(joint_sums$s - 1)), 3), ').')
    }

    # One pair per pseudofamily: choose(m, 2) pairs for every parent unit with
    # m >= 2 under-5 children, matching pseudofamily_split() in 2a/3b
    expected_pairs <- processed_acs_2019$parent_units %>%
      filter(!is.na(n_children_original), n_children_original >= 2) %>%
      summarise(n = sum(choose(n_children_original, 2))) %>%
      pull(n)
    if (nrow(joint_sums) != expected_pairs) {
      stop('ECEC imputation: ', nrow(joint_sums), ' pair joints but parent units imply ',
           expected_pairs, ' pseudofamilies (sum of choose(n_children_original, 2)). ',
           'Check that every under-5 child in a parent unit has features.')
    }

    # Joint storage is youngest-first (child slot 1 = younger, as in 2a/3b)
    slot_check <- acs_pair_features %>%
      select(hh_id, parent_unit_id, child_id_y, child_id_o) %>%
      left_join(acs_child_features %>% select(hh_id, parent_unit_id, child_id_y = child_id, rank_y = child_rank),
                by = c('hh_id', 'parent_unit_id', 'child_id_y')) %>%
      left_join(acs_child_features %>% select(hh_id, parent_unit_id, child_id_o = child_id, rank_o = child_rank),
                by = c('hh_id', 'parent_unit_id', 'child_id_o'))
    stopifnot(all(slot_check$rank_y < slot_check$rank_o))

    # Predictions should vary across children
    po_col <- which(imputation_specs$classes$ecec_type %in% imputation_specs$no_hours_types)[1]
    if (nrow(chain$marginal_matrix) > 1) {
      stopifnot(sd(chain$marginal_matrix[, po_col]) > 0)
    }

    #------------------------------------------------------------------------
    # What calibration consumes, per child: the marginal for only-children;
    # for children in pairs, the average over the child's m - 1 pairs of the
    # pair-implied marginal (each slot = the symmetric joint summed over the
    # other child). Pseudofamily child weights are w / (m - 1),
    # so this average times w reproduces the calibration-weighted total.
    #------------------------------------------------------------------------

    class_names <- paste(imputation_specs$classes$ecec_type, imputation_specs$classes$hours_choice, sep = '_')
    child_key <- paste(acs_child_features$hh_id, acs_child_features$parent_unit_id, acs_child_features$child_id)
    consumed <- chain$marginal_matrix
    multi <- acs_child_features$m >= 2
    consumed[multi, ] <- 0

    if (nrow(acs_pair_features) > 0) {
      idx_o <- match(paste(acs_pair_features$hh_id, acs_pair_features$parent_unit_id, acs_pair_features$child_id_o), child_key)
      idx_y <- match(paste(acs_pair_features$hh_id, acs_pair_features$parent_unit_id, acs_pair_features$child_id_y), child_key)
      share <- 1 / (acs_pair_features$m - 1)
      older_part   <- rowsum(chain$implied_older * share, idx_o)
      younger_part <- rowsum(chain$implied_younger * share, idx_y)
      consumed[as.integer(rownames(older_part)), ]   <- consumed[as.integer(rownames(older_part)), ] + older_part
      consumed[as.integer(rownames(younger_part)), ] <- consumed[as.integer(rownames(younger_part)), ] + younger_part

      # D2 diagnostic: each child's own A x C1 marginal vs pair-implied
      own_y <- chain$marginal_matrix[idx_y, , drop = FALSE]
      own_o <- chain$marginal_matrix[idx_o, , drop = FALSE]
      tv <- 0.5 * rowSums(abs(own_y - chain$implied_younger))
      tv_o <- 0.5 * rowSums(abs(own_o - chain$implied_older))
      w_pair <- acs_pair_features$child_weight_y * share
      w_pair_o <- acs_pair_features$child_weight_o * share
      diag_lines <- c(
        'ECEC chain diagnostics (ACS)',
        paste('Generated:', format(Sys.time())),
        sprintf('Children: %d | parent units: %d | pairs: %d',
                nrow(acs_child_features), n_distinct(acs_child_features$family_id), nrow(acs_pair_features)),
        '',
        'Younger child: Stage A x C1 marginal vs chain-implied marginal',
        sprintf('  Weighted mean total variation distance: %.4f', weighted.mean(tv, w_pair)),
        sprintf('  Weighted 90th pct TV distance: %.4f', Hmisc::wtd.quantile(tv, w_pair, 0.9)),
        'Older child: Stage A x C1 marginal vs pair-implied marginal (symmetric joint)',
        sprintf('  Weighted mean total variation distance: %.4f', weighted.mean(tv_o, w_pair_o)),
        sprintf('  Weighted 90th pct TV distance: %.4f', Hmisc::wtd.quantile(tv_o, w_pair_o, 0.9)),
        '',
        'Class shares among younger children (own marginal | chain-implied):',
        sprintf('  %-32s %.4f | %.4f', class_names,
                colSums(own_y * w_pair) / sum(w_pair),
                colSums(chain$implied_younger * w_pair) / sum(w_pair))
      )
      writeLines(diag_lines, file.path(estimation_info$paths$output, 'models', 'ecec_chain_diagnostics.txt'))
    }

    stopifnot(all(abs(rowSums(consumed) - 1) < 1e-6))

    consumed_long <- tibble(
      hh_id          = rep(acs_child_features$hh_id, times = length(class_names)),
      parent_unit_id = rep(acs_child_features$parent_unit_id, times = length(class_names)),
      child_id       = rep(acs_child_features$child_id, times = length(class_names)),
      child_weight   = rep(acs_child_features$child_weight, times = length(class_names)),
      has_partner    = rep(acs_child_features$has_partner, times = length(class_names)),
      ecec_choice       = rep(imputation_specs$classes$ecec_type, each = nrow(acs_child_features)),
      ecec_hours_choice = rep(imputation_specs$classes$hours_choice, each = nrow(acs_child_features)),
      p_consumed     = as.vector(consumed)
    )

    list(
      enrollment       = enrollment,
      enrollment_joint = enrollment_joint,
      consumed         = consumed_long,
      nsece_training   = training$A
    )
  }

  #-------------------------------------------
  # ECEC imputation report
  #
  # NSECE side: observed care of the Stage A training universe (under-5
  # children in parent units). ACS side: what calibration consumes (see
  # 'consumed' above), not raw marginals.
  #-------------------------------------------
  {

    nsece_children <- ecec_result$nsece_training %>%
      transmute(
        child_weight,
        n_parents         = has_partner + 1L,
        ecec_choice       = as.character(ecec_type),
        ecec_hours_choice = as.character(ecec_hours)
      )

    nsece_distribution <- nsece_children %>%
      count(ecec_choice, ecec_hours_choice, wt = child_weight, name = 'weighted_children') %>%
      mutate(mean_y = weighted_children / sum(weighted_children)) %>%
      select(ecec_choice, ecec_hours_choice, mean_y)

    acs_distribution <- ecec_result$consumed %>%
      group_by(ecec_choice, ecec_hours_choice) %>%
      summarise(predicted_weight = sum(child_weight * p_consumed), .groups = 'drop') %>%
      mutate(mean_yhat = predicted_weight / sum(predicted_weight)) %>%
      select(ecec_choice, ecec_hours_choice, mean_yhat)

    unconditional_comparison <- full_join(
      nsece_distribution,
      acs_distribution,
      by = c('ecec_choice', 'ecec_hours_choice')
    ) %>%
      mutate(
        mean_y    = replace_na(mean_y, 0),
        mean_yhat = replace_na(mean_yhat, 0),
        diff      = mean_yhat - mean_y
      ) %>%
      arrange(-mean_y)

    estimation_info$paths$output %>%
      file.path('models', 'nsece_acs_comp.csv') %>%
      write_csv(unconditional_comparison, .)

    # Distributions by parent count
    choice_by_parents <- compute_distribution_by_parents(
      nsece_children, 'ecec_choice', expr(child_weight)
    ) %>% mutate(category = 'Child care type', .before = 1)

    hours_by_parents <- compute_distribution_by_parents(
      nsece_children, 'ecec_hours_choice', expr(child_weight)
    ) %>% mutate(category = 'Child care hours', .before = 1)

    acs_by_parent_count <- ecec_result$consumed %>%
      mutate(n_parents = has_partner + 1L)

    acs_choice_by_parents <- compute_distribution_by_parents(
      acs_by_parent_count, 'ecec_choice', expr(child_weight * p_consumed), prefix = 'acs_'
    ) %>% mutate(category = 'Child care type', .before = 1)

    acs_hours_by_parents <- compute_distribution_by_parents(
      acs_by_parent_count, 'ecec_hours_choice', expr(child_weight * p_consumed), prefix = 'acs_'
    ) %>% mutate(category = 'Child care hours', .before = 1)

    parent_count_table <- bind_rows(
      choice_by_parents %>%
        left_join(acs_choice_by_parents, by = c('category', 'subcategory')),
      tibble(
        category = 'Child care type',
        subcategory = 'Total',
        n_parents_1 = sum(choice_by_parents$n_parents_1, na.rm = TRUE),
        n_parents_2 = sum(choice_by_parents$n_parents_2, na.rm = TRUE),
        acs_n_parents_1 = sum(acs_choice_by_parents$acs_n_parents_1, na.rm = TRUE),
        acs_n_parents_2 = sum(acs_choice_by_parents$acs_n_parents_2, na.rm = TRUE)
      ),
      hours_by_parents %>%
        left_join(acs_hours_by_parents, by = c('category', 'subcategory')),
      tibble(
        category = 'Child care hours',
        subcategory = 'Total',
        n_parents_1 = sum(hours_by_parents$n_parents_1, na.rm = TRUE),
        n_parents_2 = sum(hours_by_parents$n_parents_2, na.rm = TRUE),
        acs_n_parents_1 = sum(acs_hours_by_parents$acs_n_parents_1, na.rm = TRUE),
        acs_n_parents_2 = sum(acs_hours_by_parents$acs_n_parents_2, na.rm = TRUE)
      )
    ) %>%
      rename(
        Category = category,
        Subcategory = subcategory,
        'NSECE: One' = n_parents_1,
        'NSECE: Two' = n_parents_2,
        'ACS: One' = acs_n_parents_1,
        'ACS: Two' = acs_n_parents_2
      )

    estimation_info$paths$output %>%
      file.path('models', 'nsece_parent_count_comp.csv') %>%
      write_csv(parent_count_table, .)
  }

  processed_acs_2019$enrollment <- ecec_result$enrollment
  processed_acs_2019$enrollment_joint <- ecec_result$enrollment_joint

  #-------------------------------------------
  # Expand parent labor supply
  #-------------------------------------------

  processed_acs_2019$parent_units <- {

    parent_units <- processed_acs_2019$parent_units %>%
      rename(
        baseline_earnings1 = earnings1,
        baseline_earnings2 = earnings2
      )

    # Extract primary caregiver attributes
    caregiver_base <- parent_units %>%
      mutate(
        primary_caregiver = get_primary_caregiver(hhm_id2, male1, male2)
      ) %>%
      mutate(
        hhm_id_pc          = if_else(primary_caregiver == 1, hhm_id1, hhm_id2),
        per_weight_pc      = if_else(primary_caregiver == 1, per_weight1, per_weight2),
        hours_pc           = if_else(primary_caregiver == 1, hours1, hours2),
        weeks_pc           = if_else(primary_caregiver == 1, weeks1, weeks2),
        earnings_pc        = if_else(primary_caregiver == 1, baseline_earnings1, baseline_earnings2),
        hourly_earnings_pc = if_else(primary_caregiver == 1, hourly_earnings1, hourly_earnings2)
      ) %>%
      mutate(
        employment_choice_observed = case_when(
          is.na(hours_pc) | hours_pc == 0 ~ 'none',
          hours_pc < 35 ~ 'pt',
          hours_pc >= 35 ~ 'ft',
          TRUE ~ 'none'
        )
      )

    # Calculate mean hours and weeks by employment status for counterfactuals
    mean_hours_weeks <- caregiver_base %>%
      group_by(employment_choice = employment_choice_observed) %>%
      summarise(
        mean_hours = weighted.mean(hours_pc, per_weight_pc, na.rm = TRUE),
        mean_weeks = weighted.mean(weeks_pc, per_weight_pc, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      complete(employment_choice = c('none', 'pt', 'ft'), fill = list(mean_hours = 0, mean_weeks = 0))

    # Create three records per parent unit (one observed + two counterfactuals)
    expanded_parent_units <- caregiver_base %>%
      expand_grid(employment_choice = c('none', 'pt', 'ft')) %>%
      left_join(mean_hours_weeks, by = 'employment_choice') %>%
      mutate(
        p_employment = as.integer(employment_choice == employment_choice_observed),

        hours_choice    = if_else(p_employment == 1, hours_pc, mean_hours),
        weeks_choice    = if_else(p_employment == 1, weeks_pc, mean_weeks),
        # Observed non-work has no caregiver earnings. Under the point-in-time
        # rule this matters for caregivers not at work now who earned in the
        # past 12 months; their annual earnings would otherwise be counted
        # as income in the non-work choice.
        earnings_choice = case_when(
          p_employment == 1 & employment_choice == 'none' ~ 0,
          p_employment == 1                               ~ earnings_pc,
          TRUE                                            ~ hourly_earnings_pc * hours_choice * weeks_choice
        ),
        earnings_delta = earnings_choice - earnings_pc,

        # Update hours/weeks/earnings for primary caregiver parent
        hours1 = case_when(
          is.na(hhm_id2)        ~ hours_choice,
          primary_caregiver == 1 ~ hours_choice,
          primary_caregiver == 2 ~ hours1
        ),
        hours2 = case_when(
          is.na(hhm_id2)        ~ NA,
          primary_caregiver == 1 ~ hours2,
          primary_caregiver == 2 ~ hours_choice
        ),
        weeks1 = case_when(
          is.na(hhm_id2)        ~ weeks_choice,
          primary_caregiver == 1 ~ weeks_choice,
          primary_caregiver == 2 ~ weeks1
        ),
        weeks2 = case_when(
          is.na(hhm_id2)        ~ NA,
          primary_caregiver == 1 ~ weeks2,
          primary_caregiver == 2 ~ weeks_choice
        ),
        earnings1 = case_when(
          is.na(baseline_earnings2) ~ earnings_choice,
          primary_caregiver == 1    ~ earnings_choice,
          primary_caregiver == 2    ~ baseline_earnings1
        ),
        earnings2 = case_when(
          is.na(baseline_earnings2) ~ NA,
          primary_caregiver == 1    ~ baseline_earnings2,
          primary_caregiver == 2    ~ earnings_choice
        )
      ) %>%
      select(
        -hhm_id_pc, -per_weight_pc, -hours_pc, -weeks_pc, -earnings_pc,
        -hourly_earnings_pc, -employment_choice_observed, -mean_hours, -mean_weeks,
        -hours_choice, -weeks_choice, -earnings_choice
      ) %>%
      relocate(employment_choice, .after = tax_unit_id2)

    # Generate AGI data
    agi_data <- {

      processed_acs_2019_temp_parent_units <- expanded_parent_units

      processed_acs_2019_temp_parent_units %>%
        left_join(
          processed_acs_2019$tax_units %>%
            select(hh_id, tax_unit_id1 = tax_unit_id, filing_status1 = filing_status, n_dep_u13_1 = n_dep_u13, agi1 = agi),
          by = c('hh_id', 'tax_unit_id1')
        ) %>%
        left_join(
          processed_acs_2019$tax_units %>%
            select(hh_id, tax_unit_id2 = tax_unit_id, filing_status2 = filing_status, n_dep_u13_2 = n_dep_u13, agi2 = agi),
          by = c('hh_id', 'tax_unit_id2')
        ) %>%
        mutate(
          across(
            .cols = c(filing_status2, n_dep_u13_2, agi2),
            .fns  = ~ if_else(is.na(tax_unit_id2) | (tax_unit_id1 == tax_unit_id2), NA, .)
          )
        ) %>%
        select(hh_id, parent_unit_id, employment_choice, filing_status1, filing_status2, n_dep_u13_1, n_dep_u13_2, agi1, agi2)
    }

    # Join AGI to expanded parent_units and adjust based on earnings_delta
    expanded_parent_units %>%
      left_join(agi_data, by = c('hh_id', 'parent_unit_id', 'employment_choice')) %>%
      mutate(
        baseline_agi1 = agi1,
        baseline_agi2 = agi2,

        earnings_delta1 = case_when(
          is.na(agi2)            ~ earnings_delta,
          primary_caregiver == 1 ~ earnings_delta,
          primary_caregiver == 2 ~ 0
        ),
        earnings_delta2 = case_when(
          is.na(agi2)            ~ NA_real_,
          primary_caregiver == 1 ~ 0,
          primary_caregiver == 2 ~ earnings_delta
        ),

        agi1 = case_when(
          is.na(agi2)            ~ agi1 + earnings_delta,
          primary_caregiver == 1 ~ agi1 + earnings_delta,
          primary_caregiver == 2 ~ agi1
        ),
        agi2 = case_when(
          is.na(agi2)            ~ NA,
          primary_caregiver == 1 ~ agi2,
          primary_caregiver == 2 ~ agi2 + earnings_delta
        )
      ) %>%
      select(-earnings_delta)
  }

  # Observed employment choice. p_employment stays the observed-state
  # indicator (1 for the observed choice, 0 for the two counterfactual
  # records): the ACS employment-probability RF was removed (Nov 2026 change
  # list item 6) and the calibration redesign that replaces it is pending.
  observed_emp_lookup <- processed_acs_2019$parent_units %>%
    filter(p_employment == 1) %>%
    select(hh_id, parent_unit_id, employment_observed = employment_choice)

  processed_acs_2019$parent_units <- processed_acs_2019$parent_units %>%
    left_join(observed_emp_lookup, by = c('hh_id', 'parent_unit_id'))


  #-------------------------------------------
  # Process SPM units (for poverty analysis)
  #-------------------------------------------

  # Reuse acs_raw already in memory (avoid redundant ~2-4GB reload)
  acs_raw_for_spm <- acs_raw

  sampled_hh_ids <- unique(processed_acs_2019$households$hh_id)
  acs_sampled <- acs_raw_for_spm %>% filter(YEAR == 2019, SERIAL %in% sampled_hh_ids)

  spm_result <- {

    required_vars <- c('SPMFAMUNIT', 'SPMTOTRES', 'SPMTHRESH')
    has_spm_data <- all(required_vars %in% names(acs_sampled))

    if (!has_spm_data) {
      cat('  SPM variables not found in ACS data - poverty analysis will be disabled\n')
      list(
        spm_units = NULL,
        hh_spm_xwalk = NULL,
        has_spm_data = FALSE
      )
    } else {

      cat('  Processing SPM units for poverty analysis...\n')

      acs_spm <- acs_sampled %>%
        filter(
          !is.na(SPMFAMUNIT),
          SPMFAMUNIT != 9999999999,
          SPMTOTRES != 99999999,
          SPMTHRESH != 99999999
        )

      if (nrow(acs_spm) == 0) {
        cat('  No valid SPM records found - poverty analysis will be disabled\n')
        list(
          spm_units = NULL,
          hh_spm_xwalk = NULL,
          has_spm_data = FALSE
        )
      } else {

        wage_col <- 'INCWAGE'
        age_col <- 'AGE'
        weight_col <- 'PERWT'

        if (!'INCBUS00' %in% names(acs_spm)) acs_spm$INCBUS00 <- 0
        if (!'SPMCHXPNS' %in% names(acs_spm)) acs_spm$SPMCHXPNS <- 0
        if (!'SPMWKXPNS' %in% names(acs_spm)) acs_spm$SPMWKXPNS <- 0
        if (!'SPMCAPXPNS' %in% names(acs_spm)) acs_spm$SPMCAPXPNS <- 0

        acs_spm <- acs_spm %>%
          mutate(
            SPMCHXPNS = if_else(SPMCHXPNS == 99999, 0, as.numeric(SPMCHXPNS)),
            SPMWKXPNS = if_else(SPMWKXPNS == 99999, 0, as.numeric(SPMWKXPNS)),
            SPMCAPXPNS = if_else(SPMCAPXPNS == 99999, 0, as.numeric(SPMCAPXPNS))
          )

        spm_units <- acs_spm %>%
          group_by(hh_id = SERIAL, spm_unit_id = SPMFAMUNIT) %>%
          summarise(
            spm_resources = first(SPMTOTRES),
            spm_threshold = first(SPMTHRESH),
            spm_childcare_exp = first(SPMCHXPNS),
            spm_work_exp = first(SPMWKXPNS),
            spm_capped_exp = first(SPMCAPXPNS),
            spm_weight = sum(PERWT, na.rm = TRUE),
            n_members = n(),
            n_children = sum(AGE < 18),
            n_adults = sum(AGE >= 18),
            n_members_weighted = sum(PERWT, na.rm = TRUE),
            n_children_weighted = sum(PERWT * (AGE < 18), na.rm = TRUE),
            .groups = 'drop'
          ) %>%
          mutate(
            is_poor_baseline = (spm_resources < spm_threshold)
          )

        # Compute expense cap: min earnings among parents/spouses in the SPM unit
        has_relate <- 'RELATE' %in% names(acs_spm)
        if (!has_relate) {
          warning('  RELATE not found in ACS SPM data; falling back to all-adult earnings cap.')
        }

        spm_parent_earnings <- acs_spm %>%
          mutate(
            wages = if_else(!is.na(INCWAGE) & INCWAGE < 999999, as.numeric(INCWAGE), 0),
            se_earnings = if_else(!is.na(INCBUS00) & INCBUS00 < 999999, as.numeric(INCBUS00), 0),
            total_earnings = pmax(0, wages) + pmax(0, se_earnings),
            is_parent_proxy = if (has_relate) (!is.na(RELATE) & RELATE %in% c(1, 2, 11)) else TRUE
          ) %>%
          filter(!is.na(AGE) & AGE >= 18 & is_parent_proxy) %>%
          select(
            hh_id = SERIAL,
            spm_unit_id = SPMFAMUNIT,
            per_id = PERNUM,
            baseline_earnings = total_earnings
          )

        spm_caps <- spm_parent_earnings %>%
          filter(baseline_earnings > 0) %>%
          group_by(hh_id, spm_unit_id) %>%
          summarise(
            min_adult_earnings = min(baseline_earnings, na.rm = TRUE),
            .groups = 'drop'
          )

        spm_units <- spm_units %>%
          left_join(spm_caps, by = c('hh_id', 'spm_unit_id')) %>%
          mutate(min_adult_earnings = coalesce(min_adult_earnings, 0))

        # Adjust weights if ACS sample was subsetted
        if (calib_sample < 100) {
          weight_factor <- 100 / calib_sample
          spm_units <- spm_units %>%
            mutate(
              spm_weight = spm_weight * weight_factor,
              n_members_weighted = n_members_weighted * weight_factor,
              n_children_weighted = n_children_weighted * weight_factor
            )
        }

        cat('    SPM units processed:', nrow(spm_units), '\n')
        cat('    SPM parent records:', nrow(spm_parent_earnings), '\n')
        cat('    Baseline poverty rate:',
            round(100 * sum(spm_units$n_members_weighted * spm_units$is_poor_baseline) /
                  sum(spm_units$n_members_weighted), 1), '%\n')

        list(
          spm_units = spm_units,
          spm_parent_earnings = spm_parent_earnings,
          has_spm_data = TRUE
        )
      }
    }
  }

  if (spm_result$has_spm_data) {
    processed_acs_2019$spm_units <- spm_result$spm_units
    processed_acs_2019$spm_parent_earnings <- spm_result$spm_parent_earnings

    # Create parent_unit -> spm_unit crosswalk
    # spm_unit_id is only unique within household, so crosswalk includes hh_id
    if ('SPMFAMUNIT' %in% names(acs_sampled)) {
      pu_spm_xwalk <- processed_acs_2019$children %>%
        select(hh_id, child_id, parent_unit_id) %>%
        left_join(
          acs_sampled %>% select(hh_id = SERIAL, child_id = PERNUM, spm_unit_id = SPMFAMUNIT),
          by = c('hh_id', 'child_id')
        ) %>%
        filter(!is.na(spm_unit_id), spm_unit_id != 9999999999) %>%
        group_by(hh_id, parent_unit_id) %>%
        summarise(spm_unit_id = first(spm_unit_id), .groups = 'drop') %>%
        left_join(
          processed_acs_2019$parent_units %>%
            select(hh_id, parent_unit_id, hhm_id1, hhm_id2) %>%
            distinct(hh_id, parent_unit_id, .keep_all = TRUE),
          by = c('hh_id', 'parent_unit_id')
        )

      processed_acs_2019$pu_spm_xwalk <- pu_spm_xwalk
    }
  }


  # Free raw ACS data no longer needed (~2-4GB)
  rm(acs_raw, acs_raw_for_spm, acs_sampled)

  #-------------------------------------------
  # Write 2019 ACS data to disk
  #-------------------------------------------

  # The pair joint is large (every under-5 pair x 13 x 13 classes), so it is
  # written gzipped; fread reads .csv.gz directly
  c('households', 'household_members', 'parent_units', 'children', 'tax_units',
    'enrollment', 'enrollment_joint') %>%
    walk(
      .f = function(table_name) {
        ext <- if (table_name == 'enrollment_joint') '.csv.gz' else '.csv'
        estimation_info$paths$data %>%
          file.path(paste0('acs_', table_name, '_2019', ext)) %>%
          fwrite(processed_acs_2019[[table_name]], file = ., na = 'NA')
      }
    )

  if (spm_result$has_spm_data && !is.null(processed_acs_2019$pu_spm_xwalk)) {
    fwrite(
      processed_acs_2019$spm_units,
      file.path(estimation_info$paths$data, 'acs_spm_units_2019.csv'),
      na = 'NA'
    )
    fwrite(
      processed_acs_2019$pu_spm_xwalk,
      file.path(estimation_info$paths$data, 'acs_pu_spm_xwalk_2019.csv'),
      na = 'NA'
    )
    fwrite(
      processed_acs_2019$spm_parent_earnings,
      file.path(estimation_info$paths$data, 'acs_spm_parent_earnings_2019.csv'),
      na = 'NA'
    )
  }

  cat('ACS data processing complete!\n')
}
