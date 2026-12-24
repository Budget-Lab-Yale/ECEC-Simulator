#------------------------------------------------------------------------------
# 1b_acs_processing.R
#
# ACS Processing: demand-side imputations including earnings, ECEC enrollment
# (actual care given observed employment), and SPM unit processing.
#
# Primary function: run_acs_processing()
# Called from: main.R
#------------------------------------------------------------------------------



run_acs_processing <- function(nsece_year = DEFAULT_NSECE_YEAR) {

  #----------------------------------------------------------------------------
  # Process ACS data for demand-side calibration. Produces hierarchical
  # household tables, earnings imputations (Heckman), ECEC enrollment
  # imputations (NSECE-trained chain: marginals per child and joints for
  # every under-5 pair), and SPM unit processing. Requires NSECE data from
  # run_nsece_processing() or copy_nsece_interface(). The ACS year is the one
  # paired with the NSECE survey year (NSECE_ACS_YEAR_PAIRS: 2019 -> 2019,
  # 2024 -> 2024), and output files carry it (acs_*_<ACS year>.csv). Variable
  # names below still say 2019 (processed_acs_2019); they hold whichever ACS
  # year is processed.
  #
  # Params:
  #   - nsece_year (int): NSECE survey year whose processed tables are read
  #       (default: DEFAULT_NSECE_YEAR)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  # Get estimation data info
  estimation_info <- get_estimation_info()

  # ACS year paired with the NSECE survey year
  acs_year <- unname(NSECE_ACS_YEAR_PAIRS[as.character(nsece_year)])


  #---------------------------------------------------------------------------
  # Local helpers (used multiple times below)
  #---------------------------------------------------------------------------

  fill_cf_hours_weeks <- function(caregiver_base, households, children) {

    #--------------------------------------------------------------------------
    # Primary caregiver's weekly hours, annual weeks under work choices not
    # made: weighted least squares (1a fill_reg_x(), fill_reg_predict()), one
    # per work state (pt, ft) and target (hours_pc, weeks_pc), trained on
    # non-caregiver units observed in that state, weights per_weight_pc.
    # Replaced regression forests (2026-12-08) once their leaking inputs
    # (own wage, household income w/ own earnings) were dropped: on fixed
    # inputs the regression wins all eight fill tests (2019, 2024 x pt, ft x
    # hours, weeks), mostly by the bias route -- the forests were biased
    # (Harris, 2026-12-19; docs/nsece_2019_to_2024_crosswalk.md). Predicts
    # for every unit -- caller uses prediction only for choice not made. NA
    # predictor at prediction -> training weighted median (numeric),
    # weighted mode (categorical). Hours clamped >= 0, weeks to [0, 52].
    #
    # Params:
    #   - caregiver_base (df): one row per parent unit (hh_id,
    #     parent_unit_id), parent 1/2 attributes, primary_caregiver,
    #     hours_pc, weeks_pc, earnings_pc, per_weight_pc,
    #     employment_choice_observed, caregiver_unit
    #   - households (df): hh_id, region, income, n_members
    #   - children (df): hh_id, parent_unit_id, age (children 12 and under)
    #
    # Returns: (df) caregiver_base w/ cf_hours_pt, cf_weeks_pt, cf_hours_ft,
    #   cf_weeks_ft added
    #--------------------------------------------------------------------------

    # No own wage, own earnings among inputs: for workers (training rows)
    # hourly earnings = annual earnings / (hours x weeks), and household
    # income contains own earnings, so either lets a fill rebuild
    # hours x weeks from its inputs (leak; Harris, 2026-12-19). Household
    # income enters net of the caregiver's own earnings (other_income);
    # partner's earnings, hours stay separate inputs
    xs    <- c('age', 'male', 'educ', 'married', 'race', 'hispanic', 'has_partner',
               'partner_hours', 'partner_earn', 'n_children', 'k02', 'k35', 'k612', 'kmin',
               'region', 'other_income', 'n_members')
    cat_x <- c('male', 'educ', 'married', 'race', 'hispanic', 'has_partner', 'region')

    wmedian <- function(x, w) { o <- order(x); x[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }
    wmode   <- function(x, w) { s <- tapply(w, x, sum); as.numeric(names(s)[which.max(s)]) }

    # Child counts by age band, youngest child age (no children -> 0, 0, 0, 99)
    kids <- children %>%
      group_by(hh_id, parent_unit_id) %>%
      summarise(
        k02  = sum(age <= 2),
        k35  = sum(age >= 3 & age <= 5),
        k612 = sum(age >= 6 & age <= 12),
        kmin = min(age),
        .groups = 'drop'
      )

    # Predictors, one row per caregiver_base row (same order -- keys unique)
    X <- caregiver_base %>%
      transmute(
        hh_id, parent_unit_id,
        pc1           = primary_caregiver == 1,
        age           = if_else(pc1, age1, age2),
        male          = if_else(pc1, male1, male2),
        educ          = if_else(pc1, educ1, educ2),
        married       = if_else(pc1, married1, married2),
        race          = if_else(pc1, race1, race2),
        hispanic      = if_else(pc1, hispanic1, hispanic2),
        earnings_pc   = coalesce(earnings_pc, 0),
        has_partner   = as.integer(n_parents == 2),
        partner_hours = if_else(n_parents == 2, coalesce(if_else(pc1, hours2, hours1), 0), 0),
        partner_earn  = if_else(n_parents == 2, coalesce(if_else(pc1, baseline_earnings2, baseline_earnings1), 0), 0),
        n_children    = coalesce(n_children_original, 0L),
        state         = employment_choice_observed,
        hours_pc, weeks_pc,
        w             = per_weight_pc,
        train_ok      = !(caregiver_unit %in% 1L)
      ) %>%
      left_join(households %>% select(hh_id, region, income, n_members), by = 'hh_id') %>%
      left_join(kids, by = c('hh_id', 'parent_unit_id')) %>%
      mutate(
        # Household income less caregiver's own annual earnings (wages +
        # self-employment, earnings_pc)
        other_income = income - earnings_pc,
        k02  = coalesce(k02, 0L),
        k35  = coalesce(k35, 0L),
        k612 = coalesce(k612, 0L),
        kmin = coalesce(as.numeric(kmin), 99)
      ) %>%
      mutate(across(all_of(xs), ~ as.numeric(.x)))
    stopifnot(nrow(X) == nrow(caregiver_base))

    for (s in c('pt', 'ft')) {

      # Training rows: non-caregiver units observed in s, hours, weeks,
      # weight, all predictors present
      tr <- X %>%
        filter(train_ok, state == s, !is.na(hours_pc), !is.na(weeks_pc), !is.na(w)) %>%
        filter(if_all(all_of(xs), ~ !is.na(.x)))

      # NA predictors at prediction -> training weighted median / mode
      Xp <- X[, xs]
      n_replaced <- 0L
      for (v in xs) {
        miss <- is.na(Xp[[v]])
        if (any(miss)) {
          Xp[[v]][miss] <- if (v %in% cat_x) wmode(tr[[v]], tr$w) else wmedian(tr[[v]], tr$w)
          n_replaced <- n_replaced + sum(miss)
        }
      }

      # Old method's state mean (all non-caregiver units observed in s)
      old <- X %>% filter(train_ok, state == s)
      fill <- X$state != s & !is.na(X$w)

      # Design on training + prediction rows together (same dummy columns),
      # fill_reg_x(): categories -> dummies, negative values (other income,
      # partner earnings below 0) -> 0 plus a flag
      x_all <- fill_reg_x(bind_rows(as.data.frame(tr[, xs]), as.data.frame(Xp)), xs, cat_x)
      i_tr  <- seq_len(nrow(tr))

      for (v in c('hours_pc', 'weeks_pc')) {
        pred <- fill_reg_predict(x_all[i_tr, , drop = FALSE], tr[[v]], tr$w, x_all[-i_tr, , drop = FALSE])
        pred <- if (v == 'hours_pc') pmax(pred, 0) else pmin(pmax(pred, 0), 52)
        out_col <- paste0(if (v == 'hours_pc') 'cf_hours_' else 'cf_weeks_', s)
        caregiver_base[[out_col]] <- pred

        cat('  Regression', s, v, ':', nrow(tr), 'training records;',
            'weighted mean prediction for units not observed in', s, '=',
            round(weighted.mean(pred[fill], X$w[fill], na.rm = TRUE), 2),
            '| old state mean =', round(weighted.mean(old[[v]], old$w, na.rm = TRUE), 2), '\n')
      }
      cat('  Regression', s, ': NA predictor values replaced at prediction (all units):', n_replaced, '\n')
    }

    caregiver_base
  }



  fit_heckman <- function(data, suffix, include_married, fit_rows = NULL) {

    #--------------------------------------------------------------------------
    # Fit a Heckman selection model by maximum likelihood for hourly earnings imputation.
    # Estimates selection into employment and outcome (log hourly earnings),
    # then returns exponentiated unconditional predictions with variance.
    #
    # Params:
    #   - data (df): Parent units dataframe with suffixed columns (e.g. age1)
    #   - suffix (chr): Parent column suffix ('1' or '2')
    #   - include_married (logical): Whether to include marital status in
    #     the selection equation
    #   - fit_rows (lgl vec): Rows to fit on (NULL = all); fitted values
    #     cover all rows
    #
    # Returns: (list) With elements 'model' (sampleSelection object) and
    #   'fitted_values' (num vec of predicted hourly earnings in levels, with
    #   a normal draw added to the log prediction) and 'fitted_noiseless' (the
    #   same prediction without the draw)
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
      data      = if (is.null(fit_rows)) model_data else model_data[fit_rows, ],
      weights   = if (is.null(fit_rows)) model_data$per_weight else model_data$per_weight[fit_rows],
      method    = 'ml'
    )

    predictions <- predict(model, newdata = model_data, type = 'unconditional')
    sigma <- model$estimate['sigma']
    predictions_with_variance <- predictions + rnorm(length(predictions), mean = 0, sd = sigma)

    list(
      model = model,
      fitted_values = exp(predictions_with_variance),
      fitted_noiseless = exp(predictions)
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

  nsece_parent_units_path <- file.path(estimation_info$paths$data, paste0('nsece_parent_units_', nsece_year, '.csv'))
  if (!file.exists(nsece_parent_units_path)) {
    stop('NSECE data not found. Run run_nsece_processing() first or specify --nsece-interface.')
  }

  processed_nsece_hh <- list()
  nsece_tables <- c('households', 'household_members', 'children', 'parent_units', 'providers', 'enrollment')
  for (table_name in nsece_tables) {
    table_path <- file.path(estimation_info$paths$data, paste0('nsece_', table_name, '_', nsece_year, '.csv'))
    if (file.exists(table_path)) {
      processed_nsece_hh[[table_name]] <- fread(table_path)
    }
  }


  #------------------------------------------------
  # Process the ACS year (for demand model estimation)
  #------------------------------------------------

  cat('Processing', acs_year, 'ACS data (paired with the', nsece_year, 'NSECE)...\n')

  # ACS file by year: dependency ACS-<year> in config/default_paths.yaml where
  # one exists (ACS-2024), else ACS (holds 2019 records)
  acs_key      <- paste0('ACS-', acs_year)
  acs_dir      <- estimation_info$paths[[if (acs_key %in% names(estimation_info$paths)) acs_key else 'ACS']]
  acs_raw_path <- file.path(acs_dir, 'ipums_usa.csv')
  if (!file.exists(acs_raw_path)) {
    stop('ACS data file not found: ', acs_raw_path, '\n',
         'Please ensure raw ACS data exists.')
  }
  cat('  ACS file:', acs_raw_path, '\n')

  acs_raw <- acs_raw_path %>%
    fread() %>%
    tibble()

  # Own tax-unit crosswalk: tax_unit_crosswalk_r1_<year>.csv beside ipums_usa.csv
  # (serialno, sporder, tax_unit, agi -- same columns as the 2019 corrected
  # crosswalk below, but tax_unit is a numeric id unique across households and
  # agi is unit AGI repeated on every member -- plus magi, agi_wages,
  # acs_wages_box1, premium_tier, filer, mars, n_returns). From John Iselin's R1_census run,
  # implicate 1 (promoted 2026-12-12, his D192). Older files stay in same folder for older code:
  # tax_unit_crosswalk_v10_<year>.csv (V10_census, implicate 1, 2026-12-09),
  # tax_unit_crosswalk_v9_<year>.csv (V9_census, implicate 1, 2026-12-07),
  # tax_unit_crosswalk_magi_<year>.csv (V7_census, mean of 5 implicates,
  # 2026-12-04), tax_unit_crosswalk_<year>.csv (no MAGI, 2026-11-30). Used for ACS years where IPUMS
  # lacks TAXID, ADJGINC (2024: Census SPM file not out), and for 2019 when
  # present -- takes priority over Census corrected crosswalk, so both years
  # can use Affordability-Index units, AGI (Anna, 2026-11-16). 2019 ACS folder
  # w/ own crosswalk: dependency ACS-2019 in default_paths.yaml. One legacy
  # fragment per unit, so reconstruct_tax_unit_agi() returns unit AGI unchanged.
  own_crosswalk_path <- file.path(acs_dir, paste0('tax_unit_crosswalk_r1_', acs_year, '.csv'))
  use_own_units      <- file.exists(own_crosswalk_path)
  # Both years run on Affordability-Index units, AGI (Anna, 2026-12-01) --
  # no silent fallback to Census corrected 2019 crosswalk
  if (!use_own_units) {
    stop('No Affordability-Index tax-unit crosswalk for ', acs_year, ': ', own_crosswalk_path, '\n',
         'Build it with src/misc/make_tax_unit_crosswalk.R from a snapshot of John Iselin\'s newest production ',
         'income run (data/interim/weights_census/income/', acs_year, '/ in his Affordability-Index clone).')
  }

  # Grandparent caregivers: grandparent_caregivers_<year>.csv beside
  # ipums_usa.csv (IPUMS USA SERIAL, PERNUM, GCRESPON -- grandparent
  # responsible for most basic needs of own grandchildren in household;
  # 1 no, 2 yes). Feeds caregiver rule below. Absent -> householder rule only.
  gc_path <- file.path(acs_dir, paste0('grandparent_caregivers_', acs_year, '.csv'))
  gc_resp <- if (file.exists(gc_path)) {
    cat('  Grandparent caregiver file:', gc_path, '\n')
    fread(gc_path, select = c('SERIAL', 'PERNUM', 'GCRESPON')) %>% tibble()
  } else {
    cat('  Warning: no grandparent caregiver file (', gc_path, '); caregiver = householder\n', sep = '')
    NULL
  }

  # Tax units, AGI from IPUMS TAXID, ADJGINC outside 2019 (no corrected
  # crosswalk) -- not yet released for 2024 -- unless an own crosswalk exists
  missing_tax_vars <- setdiff(c('TAXID', 'ADJGINC'), names(acs_raw))
  if (acs_year != 2019 && !use_own_units && length(missing_tax_vars) > 0) {
    stop('The ', acs_year, ' ACS file lacks ', paste(missing_tax_vars, collapse = ', '), ': ', acs_raw_path, '\n',
         'IPUMS has not released them for ', acs_year, '. The model needs a source of ', acs_year,
         ' tax units and AGI before it can run on the ', nsece_year, ' NSECE.\n',
         'Put an own tax-unit crosswalk at ', own_crosswalk_path, ' (serialno, sporder, tax_unit, agi).')
  }

  # Corrected Census tax-unit crosswalk (April 2024 Census correction).
  # The legacy IPUMS TAXID splits nearly all married couples into two
  # separate tax units; see docs/ecec_team_taxid_memo_2026-08-17.md.
  # The corrected crosswalk exists for 2019 only. For later ACS years the
  # IPUMS TAXID is used as is: in the 2023 ACS it places 99.3% of married
  # persons with a spouse present (MARST 1) in their spouse's tax unit,
  # against 0.13% in the 2019 legacy TAXID and 99.4% in the corrected 2019
  # crosswalk. Unmarried partners, whom IPUMS also links through SPLOC, are
  # in separate tax units in every file.
  use_taxid_crosswalk <- acs_year == 2019 || use_own_units
  if (use_taxid_crosswalk) {
    crosswalk_path <- if (use_own_units) own_crosswalk_path else
      file.path(estimation_info$paths[['Census-ACS-SPM']], 'tax_unit_crosswalk_2019.csv')
    if (use_own_units) {
      cat('  Own tax-unit crosswalk for', acs_year, ':', crosswalk_path, '\n')
    }
    if (!file.exists(crosswalk_path)) {
      stop('Corrected Census tax-unit crosswalk not found: ', crosswalk_path, '\n',
           'Build it with make_crosswalk.R in that directory (see its README.md).')
    }

    taxid_crosswalk <- crosswalk_path %>%
      fread(integer64 = 'double') %>%
      tibble()
    # Wage parts of AGI, MAGI (own crosswalk only) -- work-choice AGI moves by
    # taxable wages (compute_box1_wages()), MAGI by gross earnings
    box1_cols <- c('magi', 'agi_wages', 'acs_wages_box1', 'premium_tier', 'filer', 'mars', 'n_returns')
    if (use_own_units && !all(box1_cols %in% names(taxid_crosswalk))) {
      stop('Tax-unit crosswalk lacks ', paste(setdiff(box1_cols, names(taxid_crosswalk)), collapse = ', '),
           ': ', crosswalk_path, '\n',
           'Rebuild it with src/misc/make_tax_unit_crosswalk.R (adds MAGI, the wage parts of AGI, filing status, and return count).')
    }
    taxid_crosswalk <- taxid_crosswalk %>%
      transmute(
        census_serialno       = as.numeric(serialno),
        PERNUM                = as.integer(sporder),
        tax_unit_id_corrected = tax_unit,
        agi_corrected         = agi,
        magi                  = if (use_own_units) magi else NA_real_,
        agi_wages             = if (use_own_units) agi_wages else NA_real_,
        acs_wages_box1        = if (use_own_units) acs_wages_box1 else NA_real_,
        premium_tier          = if (use_own_units) premium_tier else NA_real_,
        # The crosswalk's legacy "filer" column records the person's tax-unit role.
        is_primary_or_spouse  = if (use_own_units) as.integer(filer) else NA_integer_,
        # Filing status of unit's return (1 single, 2 joint, 3 separate, 4 HoH, 0 none)
        mars                  = if (use_own_units) as.integer(mars) else NA_integer_,
        n_returns             = if (use_own_units) as.integer(n_returns) else NA_integer_
      )
  } else {
    cat('  No corrected tax-unit crosswalk for', acs_year, '- using the IPUMS TAXID as the tax unit\n')
    taxid_crosswalk <- tibble(
      census_serialno       = numeric(0),
      PERNUM                = integer(0),
      tax_unit_id_corrected = numeric(0),
      agi_corrected         = numeric(0),
      magi                  = numeric(0),
      agi_wages             = numeric(0),
      acs_wages_box1        = numeric(0),
      premium_tier          = numeric(0),
      is_primary_or_spouse  = integer(0),
      mars                  = integer(0),
      n_returns             = integer(0)
    )
  }

  # Filter to the ACS year and build hierarchical tables
  processed_acs_2019 <- {

    # Join keys: Census serialno = IPUMS CBSERIAL - <year>000000000,
    #            Census sporder  = IPUMS PERNUM
    acs <- acs_raw %>%
      filter(YEAR == acs_year) %>%
      {
        if (nrow(.) == 0) {
          stop('No ', acs_year, ' records in ', acs_raw_path, '. The ', acs_year, ' ACS (with IPUMS ',
               'TAXID, ADJGINC and SPM variables) is required for the ', nsece_year, ' NSECE; ',
               'see NSECE_ACS_YEAR_PAIRS in constants.R.')
        }
        .
      } %>%
      filter(GQ == 1 | GQ == 2) %>%
      { if (is.null(gc_resp)) mutate(., GCRESPON = NA_integer_) else left_join(., gc_resp, by = c('SERIAL', 'PERNUM')) } %>%
      mutate(census_serialno = as.numeric(CBSERIAL) - acs_year * 1e9) %>%
      left_join(taxid_crosswalk, by = c('census_serialno', 'PERNUM')) %>%
      # Without a crosswalk the IPUMS TAXID is the tax unit. Own units: legacy
      # id = unit id, person AGI = unit AGI (no IPUMS TAXID, ADJGINC to read)
      mutate(
        tax_unit_id_corrected = if (use_taxid_crosswalk) tax_unit_id_corrected else as.numeric(TAXID),
        agi_corrected         = if (use_taxid_crosswalk) agi_corrected else as.numeric(ADJGINC),
        tax_unit_id_legacy    = if (use_own_units) tax_unit_id_corrected else TAXID,
        agi                   = if (use_own_units) agi_corrected else ADJGINC
      ) %>%
      select(
        hh_id = SERIAL,
        HHWT,
        HHINCOME,
        REGION,
        PERNUM, PERWT,
        AGE, SEX, MARST, RACE, HISPAN, EDUC, EDUCD,
        RELATE, GCRESPON,
        SPLOC, MOMLOC, POPLOC, MOMLOC2, POPLOC2,
        UHRSWORK, WKSWORK1, EMPSTATD, INCWAGE, INCBUS00,
        census_serialno,
        tax_unit_id = tax_unit_id_corrected,
        tax_unit_id_legacy,
        agi,
        agi_corrected,
        magi, agi_wages, acs_wages_box1, premium_tier, is_primary_or_spouse, mars, n_returns,
        any_of(c('SPMFAMUNIT', 'SPMTOTRES', 'SPMTHRESH',
                 'SPMCHXPNS', 'SPMWKXPNS', 'SPMCAPXPNS'))
      ) %>%
      mutate(tax_unit_id_legacy = as.numeric(tax_unit_id_legacy))

    # -- Assertions: crosswalk join quality ----

    # Sanity on the reconstructed join key (catches integer64 mishandling)
    stopifnot('census_serialno' %in% names(acs))
    if (use_taxid_crosswalk) {
      stopifnot(is.finite(min(acs$census_serialno)))
      stopifnot(min(acs$census_serialno) >= 1)
      stopifnot(max(acs$census_serialno) <= 2e6)
    }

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

    # Grandparent of a child 12 and under in household (gp, care-forest input;
    # matches NSECE HHCOMP_RELATIONS_GPARENT; Anna, 2026-11-23): a child's
    # linked parent has a linked parent in household, child is householder's
    # grandchild (RELATE 9), or child's parent is householder/spouse and
    # householder's parent or parent-in-law (RELATE 5, 6) present. ACS 2024
    # children under 5 w/ a parent: 14.1% (NSECE 13%; archive npcg1123 gpacs.R).
    households <- {
      locs <- c('MOMLOC', 'POPLOC', 'MOMLOC2', 'POPLOC2')
      par_of <- acs %>%
        select(hh_id, PERNUM, all_of(locs)) %>%
        pivot_longer(all_of(locs), values_to = 'par') %>%
        filter(!is.na(par), par > 0) %>%
        distinct(hh_id, PERNUM, par)
      kid_par <- par_of %>%
        semi_join(acs %>% filter(AGE <= 12) %>% select(hh_id, PERNUM), by = c('hh_id', 'PERNUM'))
      has_par <- par_of %>% distinct(hh_id, par = PERNUM)
      head_sp <- acs %>% filter(RELATE %in% c(1, 2)) %>% select(hh_id, par = PERNUM)
      gp_hh <- bind_rows(
        kid_par %>% semi_join(has_par, by = c('hh_id', 'par')) %>% distinct(hh_id),
        acs %>% filter(AGE <= 12, RELATE == 9) %>% distinct(hh_id),
        kid_par %>%
          semi_join(head_sp, by = c('hh_id', 'par')) %>%
          semi_join(acs %>% filter(RELATE %in% c(5, 6)) %>% distinct(hh_id), by = 'hh_id') %>%
          distinct(hh_id)
      ) %>%
        distinct(hh_id) %>%
        mutate(gp = 1L)
      households %>%
        left_join(gp_hh, by = 'hh_id') %>%
        mutate(gp = coalesce(gp, 0L))
    }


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
        # the reference week (EMPSTATD 10 civilian, 14 armed forces), matching
        # the NSECE "did any work for pay last week" item the care-choice
        # forest is trained on -- its prompt includes military work. Has a
        # job, not at work (12, 15) stays not working, as in the NSECE.
        # Hours and weeks still come from the past 12 months (the ACS has no
        # hours-last-week item) and are zeroed for people not at work.
        # Earnings stay annual, and the hourly wage uses the annual measures
        # so people not at work now keep a wage for counterfactual work.
        at_work     = as.integer(EMPSTATD %in% c(10, 14)),
        hours       = if_else(at_work == 1L, as.numeric(UHRSWORK), 0),
        weeks       = if_else(at_work == 1L, as.numeric(WKSWORK1), 0),
        # Usual hours, weeks of past 12 months, not zeroed -- caregiver not
        # at work now takes own past hours, weeks for matching work choice
        # (Anna, 2026-12-10)
        past_hours  = as.numeric(UHRSWORK),
        past_weeks  = as.numeric(WKSWORK1),
        # Has job, not at work last week (12 civilian, 15 armed forces) --
        # temporarily absent, e.g. leave, illness, vacation (no reason in ACS).
        # Not working here, but passes demand policies' second-parent work
        # test (Anna, 2026-12-11; CPS ASEC linked years, acc1210: 96.3% of
        # such second parents work next year vs 98.6% at work; earnings
        # unchanged for 97.4% w/ past-year earnings)
        job_absent  = as.integer(EMPSTATD %in% c(12, 15)),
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
        educ = EDUC, educd = EDUCD,
        hours, weeks, past_hours, past_weeks, job_absent, earnings, hourly_earnings,
        wages, se_earnings, is_primary_or_spouse, premium_tier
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

    # Inferred mother for great-grandchildren (Anna, 2026-11-23). ACS has no
    # great-grandchild code -- great-grandchild recorded as grandchild (RELATE
    # 9), mother as grandchild too, and IPUMS never links grandchild to
    # grandchild (0 of 2024 grandchildren under 5). Unlinked grandchild w/
    # exactly one woman grandchild 15-45 yrs older -> she is mother; 2+
    # candidates or a grandparent reporting responsibility -> caregiver rule.
    # ACS 2024 under 5: ~32,000 children weighted (archive npcg1123 ggc.R).
    inferred_mothers <- {
      gp_resp_hh <- acs %>% filter(GCRESPON %in% 2L, AGE >= 18) %>% distinct(hh_id)
      kids <- acs %>%
        filter(AGE <= 12, RELATE == 9) %>%
        select(hh_id, child_id = PERNUM, child_age = AGE) %>%
        anti_join(child_parents_long %>% distinct(hh_id, child_id), by = c('hh_id', 'child_id')) %>%
        anti_join(gp_resp_hh, by = 'hh_id')
      women <- acs %>%
        filter(RELATE == 9, SEX == 2, AGE >= 18) %>%
        select(hh_id, mom = PERNUM, mom_age = AGE)
      kids %>%
        inner_join(women, by = 'hh_id', relationship = 'many-to-many') %>%
        filter(mom_age - child_age >= 15, mom_age - child_age <= 45) %>%
        group_by(hh_id, child_id) %>%
        filter(n() == 1) %>%
        ungroup() %>%
        transmute(hh_id, child_id, which_parent = 'MOMLOC_INFERRED', parent_hhm_id = as.numeric(mom))
    }
    cat('  Grandchildren 12 and under linked to an inferred mother (unweighted):', nrow(inferred_mothers), '\n')
    child_parents_long <- child_parents_long %>%
      mutate(parent_hhm_id = as.numeric(parent_hhm_id)) %>%
      bind_rows(inferred_mothers) %>%
      arrange(hh_id, child_id, which_parent)

    # Caregiver for children w/o parent in household (meeting of 2026-11-18;
    # Anna, 2026-11-19, 2026-11-23). ACS names no caregiver -- gives each
    # person's relationship to householder only, plus GCRESPON (grandparent
    # responsible for own grandchildren in household). Order:
    #   1. grandparent w/ GCRESPON = 2 in household -> that grandparent
    #      (householder if among them, else lowest PERNUM)
    #   2. otherwise householder, any age (Anna, 2026-11-23: a 16-year-old
    #      householder can care for a child). In ACS 2024 households where a
    #      grandparent reports being caregiver (3,249), householder is that
    #      caregiver 87.6% of the time; 5-fold CV of data-based pickers --
    #      cell average 88.1%, random forest 87.8%, conditional logit 87.6%,
    #      donor 85.3% -- does no better (archive gc1123 cgpred2.R)
    # Caregiver matters only via income (tax unit -> taxes, eligibility).
    # Caregiver treated like a father -- own work held at observed, only
    # children's care chosen (caregiver_unit = 1). Caregiver already a parent
    # in household -> child joins that unit.
    caregiver_links <- {
      householder <- acs %>%
        filter(PERNUM == 1) %>%
        transmute(hh_id, hh_adult = 1L)
      resp_gp <- acs %>%
        filter(GCRESPON %in% 2L, AGE >= 18) %>%
        group_by(hh_id) %>%
        summarise(gp_pernum = if (any(PERNUM == 1)) 1L else as.integer(min(PERNUM)), .groups = 'drop')
      acs %>%
        filter(AGE <= 12) %>%
        select(hh_id, child_id = PERNUM, RELATE) %>%
        anti_join(child_parents_long %>% distinct(hh_id, child_id), by = c('hh_id', 'child_id')) %>%
        left_join(householder, by = 'hh_id') %>%
        left_join(resp_gp, by = 'hh_id') %>%
        mutate(
          caregiver_tier = case_when(
            !is.na(gp_pernum) ~ 'responsible grandparent',
            hh_adult %in% 1L  ~ 'householder',
            TRUE              ~ 'none (dropped)'
          ),
          parent_hhm_id = case_when(
            caregiver_tier == 'responsible grandparent' ~ gp_pernum,
            caregiver_tier == 'none (dropped)'          ~ NA_integer_,
            TRUE                                        ~ 1L
          )
        )
    }
    cat('  Children 12 and under w/o parent in household, by caregiver (unweighted):',
        paste(names(table(caregiver_links$caregiver_tier)), table(caregiver_links$caregiver_tier),
              collapse = ', '), '\n')
    # Caregiver who is a parent: child takes parents of caregiver's first child
    parent_sets <- {
      links <- child_parents_long %>% distinct(hh_id, child_id, parent_hhm_id)
      links %>%
        group_by(hh_id, caregiver = parent_hhm_id) %>%
        summarise(first_child = min(child_id), .groups = 'drop') %>%
        inner_join(links, by = c('hh_id', 'first_child' = 'child_id'), relationship = 'many-to-many') %>%
        select(hh_id, caregiver, set_hhm_id = parent_hhm_id)
    }
    child_parents_long <- child_parents_long %>%
      bind_rows(
        caregiver_links %>%
          filter(!is.na(parent_hhm_id)) %>%
          select(hh_id, child_id, caregiver = parent_hhm_id) %>%
          left_join(parent_sets %>% mutate(caregiver = as.integer(caregiver)),
                    by = c('hh_id', 'caregiver'), relationship = 'many-to-many') %>%
          transmute(
            hh_id, child_id,
            which_parent  = if_else(is.na(set_hhm_id), 'CAREGIVER', 'CAREGIVER_JOIN'),
            parent_hhm_id = as.numeric(coalesce(as.integer(set_hhm_id), caregiver))
          )
      ) %>%
      arrange(hh_id, child_id, which_parent)

    # For each child, collapse to at most 2 unique parents and make a unit id
    parent_units_core <- child_parents_long %>%
      group_by(hh_id, child_id) %>%
      summarise(
        hhm_id1 = sort(unique(parent_hhm_id))[1],
        hhm_id2 = sort(unique(parent_hhm_id))[2],
        is_cg   = all(which_parent == 'CAREGIVER'),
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

    # Children w/ no parent unit -- none expected, since every household has
    # a householder to act as caregiver; kept as a check
    no_unit <- is.na(children$parent_unit_id)
    cat('  Children 12 and under w/ no parent unit, dropped:', sum(no_unit), 'records,',
        round(sum(children$child_weight[no_unit])), 'weighted\n')
    children <- children[!no_unit, ]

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
    # caregiver_unit = 1: no child in unit has parent in household
    parent_units_core <- parent_units_core %>%
      group_by(hh_id, parent_unit_id) %>%
      mutate(caregiver_unit = as.integer(all(is_cg))) %>%
      ungroup() %>%
      distinct(hh_id, parent_unit_id, .keep_all = TRUE) %>%
      select(-child_id, -is_cg) %>%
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
        n_parents, n_children_original, child_category, caregiver_unit,
        hhm_id1, hhm_id2,
        tax_unit_id1, tax_unit_id2,
        per_weight1, per_weight2,
        age1, male1, married1, race1, hispanic1, educ1, educd1,
        age2, male2, married2, race2, hispanic2, educ2, educd2,
        hours1, weeks1, past_hours1, past_weeks1, job_absent1, earnings1, hourly_earnings1,
        hours2, weeks2, past_hours2, past_weeks2, job_absent2, earnings2, hourly_earnings2,
        wages1, se_earnings1, is_primary_or_spouse1, premium_tier1,
        wages2, se_earnings2, is_primary_or_spouse2, premium_tier2
      ) %>%
      # Parent units w/ parent under 18 kept (Anna, 2026-11-12) -- NSECE
      # training data keep them (0.29% of NSECE children under 5, 2024);
      # ACS side previously dropped them
      arrange(hh_id)


    #----------------
    # Tax unit table
    #----------------

    # AGI cannot be taken as first(agi): person-level AGI is attached to
    # legacy tax-unit fragments (joint AGI on one spouse's record, zero on
    # the other), so corrected-unit AGI is reconstructed from deduplicated
    # fragments. See reconstruct_tax_unit_agi() for the full rule.
    # (summarise_tax_units(): filing status from the crosswalk's return
    # status, else ACS marital status; filers' premium tiers added up)
    tax_units <- summarise_tax_units(acs) %>%
      left_join(
        reconstruct_tax_unit_agi(acs),
        by = c('hh_id', 'tax_unit_id')
      ) %>%
      # No crosswalk MAGI (IPUMS or Census units): MAGI = AGI
      mutate(magi = coalesce(magi, agi),
             n_persons = 1L + as.integer(filing_status %in% c(2, 3)) + pmin(3L, n_u18)) %>%
      select(hh_id, tax_unit_id, tax_unit_weight, filing_status, n_dep_u13, n_persons, filer,
             agi, magi, agi_wages, acs_wages_box1, premium_tier, n_returns,
             n_legacy_fragments, has_survivor_fragment) %>%
      arrange(hh_id, tax_unit_id)

    stopifnot(!anyNA(tax_units$agi), !anyNA(tax_units$magi))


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

    # Keep the existing household-members CSV header for the tax-unit role.
    household_members <- household_members %>%
      select(-hours, -weeks, -earnings, -hourly_earnings, -premium_tier) %>%
      rename(filer = is_primary_or_spouse)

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

  impute_hourly_earnings <- function(parent_units, children) {

    set.seed(random_seed_base + 4)

    # Add children counts for earnings predictors
    parent_units_enhanced <- parent_units %>%
      left_join(
        children %>%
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
    # Fit on parents only -- caregiver units (no parent) predicted, not fit
    heckman_model1 <- fit_heckman(parent_units_enhanced, '1', include_married = TRUE,
                                  fit_rows = !(parent_units_enhanced$caregiver_unit %in% 1L))
    heckman_model2 <- fit_heckman(
      parent_units_enhanced %>% filter(!is.na(hhm_id2)),
      '2', include_married = FALSE
    )

    # Save model summaries
    writeLines(capture.output(summary(heckman_model1$model)), con = file.path(estimation_info$paths$output, 'models/heckman1.txt'))
    writeLines(capture.output(summary(heckman_model2$model)), con = file.path(estimation_info$paths$output, 'models/heckman2.txt'))

    # Assign fitted values
    parent_units$hourly_earnings1_hat <- heckman_model1$fitted_values
    parent_units[!is.na(parent_units$hhm_id2), 'hourly_earnings2_hat'] <- heckman_model2$fitted_values

    # Inversion calibration (the default; not with --calib-method redesign):
    # the wage model's prediction WITHOUT the draw,
    # for every parent, workers and non-workers alike
    # (hourly_earnings_pred1/2). The inversion calibration's employment model
    # uses it in place of hourly_earnings1/2, whose values are reported for
    # workers and imputed (prediction plus draw) for non-workers and so
    # reveal who works. Nothing else changes: no random number is drawn
    if (identical(get_calib_method(), 'inversion')) {
      parent_units$hourly_earnings_pred1 <- unname(heckman_model1$fitted_noiseless)
      parent_units$hourly_earnings_pred2 <- NA_real_
      parent_units[!is.na(parent_units$hhm_id2), 'hourly_earnings_pred2'] <- unname(heckman_model2$fitted_noiseless)
    }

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


  if (calib_sample == 100) {
    processed_acs_2019$parent_units <- impute_hourly_earnings(
      processed_acs_2019$parent_units, processed_acs_2019$children
    )
  } else {
    # Check the sampled units before fitting the enrollment models. Those
    # models still use observed ACS hours, as in the full run.
    manifest <- read_shell_manifest(get_tax_shell_dir(acs_year))
    shell_sample <- read_shell_sample(manifest, acs_year, processed_acs_2019$parent_units)
    cat('  Reusing work choices and tax states from ACS interface', manifest$interface$run, '\n')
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

  #-------------------------------------------
  # Care of children w/o parent in household
  #-------------------------------------------

  # Care distribution of caregiver units (care only, see caregiver_links; applied
  # in ecec_result below). Rule (Anna, 2026-11-23): NSECE care distribution of
  # no-parent children by caregiver work (cg_works from 1a -- guardian, else
  # respondent, worked for pay last week), child weights; cell w/ fewer than
  # 5 records takes pooled shares. Holdout (archive npcg1123, 10 folds x 50):
  # care-hours mix off by 0.9 (2019), 1.3 (2024) points vs 1.4, 2.4 by age;
  # paid-care error within work, income groups 2.1, 0.8 vs 12.7, 2.6. Forests
  # (no-parent, one-parent w/ respondent as parent) 4 to 22 points;
  # logits, donors bias paid hours 3% to 12% (npcv1117, npcg1123).
  # All households, typical-week care as reported (calendar-only limit
  # dropped w/ 1a typical-week fill, 2026-11-30)
  no_parent_care_dist <- {
    is_np <- function(x) is.na(x) | as.character(x) %in% c('', 'NA')
    np_children <- as_tibble(processed_nsece_hh$children) %>%
      filter(age < 5, is_np(parent_unit_id)) %>%
      inner_join(
        as_tibble(processed_nsece_hh$enrollment) %>%
          select(hh_id, child_id, ecec_choice, ecec_hours_choice),
        by = c('hh_id', 'child_id')
      ) %>%
      filter(!is.na(ecec_choice), ecec_choice != '', !is.na(ecec_hours_choice), ecec_hours_choice != '')

    if (nrow(np_children) == 0) {
      stop('No NSECE children under 5 w/o parent unit w/ a care category; cannot build no_parent_care_dist.')
    }

    if (!'cg_works' %in% names(np_children)) {
      stop('NSECE children lack cg_works (caregiver work, 1a). Rerun NSECE processing.')
    }
    np_children <- np_children %>% mutate(cg_works = coalesce(as.integer(cg_works), 0L))

    pooled <- np_children %>%
      count(ecec_choice, ecec_hours_choice, wt = child_weight, name = 'w') %>%
      mutate(share = w / sum(w)) %>%
      select(-w)
    n_by_cell <- np_children %>% count(cg_works, name = 'n')

    shares <- map_dfr(0:1, function(k) {
      if (sum(n_by_cell$n[n_by_cell$cg_works == k]) < 5) return(pooled %>% mutate(cg_works = k))
      np_children %>%
        filter(cg_works == k) %>%
        count(ecec_choice, ecec_hours_choice, wt = child_weight, name = 'w') %>%
        mutate(share = w / sum(w), cg_works = k) %>%
        select(-w)
    }) %>%
      select(cg_works, ecec_choice, ecec_hours_choice, share)

    # Shares sum to 1 within each cell
    stopifnot(all(abs(tapply(shares$share, shares$cg_works, sum) - 1) < 1e-8))
    cat('  No-parent children under 5 (NSECE, unweighted):', nrow(np_children),
        '| caregiver works:', sum(np_children$cg_works == 1L), '| care distribution by caregiver work\n')
    shares
  }


  # Sibling tie rate for caregiver units (Anna, 2026-11-23): two children under
  # 5 in NSECE parent units share care type x hours far more often than
  # independent age shares predict (79% vs 32%, 2019). rho = excess same-care
  # rate, (obs - exp) / (1 - exp), pairs = two youngest per parent unit,
  # pair weight = mean child weight. Caregiver joint = (1 - rho) s(a) s(b) +
  # rho 1[a = b] s(a) -- keeps each child's distribution (archive npcg1123 npcg4).
  # All households -- typical-week care now as reported (2026-11-30).
  sibling_tie_rate <- {
    is_np <- function(x) is.na(x) | as.character(x) %in% c('', 'NA')
    kids <- as_tibble(processed_nsece_hh$children) %>%
      filter(age < 5, !is_np(parent_unit_id)) %>%
      inner_join(as_tibble(processed_nsece_hh$enrollment) %>% select(hh_id, child_id, ecec_choice, ecec_hours_choice),
                 by = c('hh_id', 'child_id')) %>%
      filter(!is.na(ecec_choice), ecec_choice != '', !is.na(ecec_hours_choice), ecec_hours_choice != '') %>%
      mutate(cls = paste(ecec_choice, ecec_hours_choice, sep = '_'))
    age_sh <- kids %>% count(age, cls, wt = child_weight, name = 's') %>% group_by(age) %>% mutate(s = s / sum(s)) %>% ungroup()
    pr <- kids %>%
      arrange(hh_id, parent_unit_id, age, child_id) %>%
      group_by(hh_id, parent_unit_id) %>%
      filter(n() >= 2) %>%
      summarise(age1 = age[1], age2 = age[2], cls1 = cls[1], cls2 = cls[2],
                w = (child_weight[1] + child_weight[2]) / 2, .groups = 'drop')
    if (nrow(pr) == 0) stop('No NSECE parent-unit sibling pairs under 5; cannot set sibling_tie_rate.')
    ex <- pr %>%
      select(age1, age2, w) %>%
      mutate(i = row_number()) %>%
      left_join(age_sh %>% rename(age1 = age, s1 = s), by = 'age1', relationship = 'many-to-many') %>%
      left_join(age_sh %>% rename(age2 = age, cls2 = cls, s2 = s), by = c('age2', 'cls' = 'cls2')) %>%
      group_by(i, w) %>%
      summarise(e = sum(s1 * coalesce(s2, 0)), .groups = 'drop')
    e <- weighted.mean(ex$e, ex$w)
    o <- weighted.mean(pr$cls1 == pr$cls2, pr$w)
    rho <- max(0, min(1, (o - e) / (1 - e)))
    cat('  Sibling pairs (NSECE parent units, unweighted):', nrow(pr), '| same care', round(100 * o, 1),
        '% vs', round(100 * e, 1), '% if independent | tie rate', round(rho, 3), '\n')
    rho
  }


  # Inversion calibration (the default; --calib-method redesign turns this
  # off and writes the interface of the older method): the enrollment tables also get
  # the chain's care probabilities with the caregiver in each work state
  # (p_enrollment.<state>, p_joint.<state>), which the per-family inversion
  # of 2a reads. They are added after the work-state expansion below, which
  # gives the caregiver's earnings in each state
  inversion_calibration <- identical(get_calib_method(), 'inversion')
  if (inversion_calibration && calib_sample < 100) {
    stop('The inversion calibration (the default method) needs the full ACS sample in processing (-a 100): ',
         'the caregiver\'s earnings by work state are not rebuilt on a sub-sample.\n',
         '  Next steps: process the full sample and sub-sample the simulation with --sim-sample ',
         '(for a quick test: -A or -C <a full-sample interface> --sim-sample 1), ',
         'or pass --calib-method redesign to use the older calibration on a sub-sample.')
  }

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
      is_nsece          = TRUE,
      # NSECE hours run lower than the ACS: per-survey line (26 in 2019,
      # 28 in 2024) for caregivers and partners alike
      pt_line           = NSECE_WORK_LINE[[as.character(nsece_year)]]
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

    # -- Caregiver units (children with no parent in the household) ----
    # Not imputed by the chain (build_ecec_features() leaves them out). Each
    # child takes the NSECE care distribution of no-parent children by
    # whether the caregiver works (no_parent_care_dist, above), and each
    # under-5 pair takes (1 - rho) s(a) s(b) + rho 1[a = b] s(a), rho =
    # sibling_tie_rate (v2-dev rule, Anna 2026-11-23; here applied to every
    # choose(m, 2) pair, as the chain does). Shares are the same in every
    # employment state: the caregiver's work is held at observed.
    cg_units <- processed_acs_2019$parent_units %>%
      filter(caregiver_unit %in% 1L) %>%
      distinct(hh_id, parent_unit_id, .keep_all = TRUE) %>%
      transmute(hh_id, parent_unit_id,
                cg_works = as.integer(derive_employment_choice(hours1) != 'none'))
    if (nrow(cg_units) > 0) {
      key <- c('hh_id', 'parent_unit_id')

      # Shares on the full class grid (classes no no-parent child uses get 0)
      class_grid <- imputation_specs$classes %>%
        transmute(ecec_choice = as.character(ecec_type), ecec_hours_choice = as.character(hours_choice))
      sh <- no_parent_care_dist %>%
        mutate(across(c(ecec_choice, ecec_hours_choice), as.character))
      off_grid <- sh %>% anti_join(class_grid, by = c('ecec_choice', 'ecec_hours_choice'))
      if (nrow(off_grid) > 0) {
        stop('ECEC imputation: no-parent care classes not in the choice catalog: ',
             paste(unique(paste(off_grid$ecec_choice, off_grid$ecec_hours_choice)), collapse = '; '))
      }
      sh <- tidyr::crossing(cg_works = 0:1, class_grid) %>%
        left_join(sh, by = c('cg_works', 'ecec_choice', 'ecec_hours_choice')) %>%
        mutate(share = coalesce(share, 0))

      cg_children <- processed_acs_2019$children %>%
        filter(age < 5) %>%
        semi_join(cg_units, by = key) %>%
        select(hh_id, child_id, parent_unit_id, child_weight, age)

      cg_enrollment <- cg_children %>%
        inner_join(cg_units, by = key) %>%
        inner_join(sh, by = 'cg_works', relationship = 'many-to-many') %>%
        transmute(hh_id, child_id, parent_unit_id, child_weight,
                  ecec_choice, ecec_hours_choice, p_enrollment = share)

      # Every under-5 pair, youngest first (age, then child_id), as the chain
      cg_pairs <- cg_children %>%
        arrange(hh_id, parent_unit_id, age, child_id) %>%
        group_by(hh_id, parent_unit_id) %>%
        filter(n() >= 2) %>%
        reframe({
          cb <- combn(seq_along(child_id), 2)
          tibble(child_id_1 = child_id[cb[1, ]], child_id_2 = child_id[cb[2, ]])
        })

      if (nrow(cg_pairs) > 0) {
        sh_k <- function(k) sh %>% rename_with(~ paste0(.x, '_', k), -cg_works)
        cg_joint <- cg_pairs %>%
          inner_join(cg_units, by = key) %>%
          inner_join(sh_k(1), by = 'cg_works', relationship = 'many-to-many') %>%
          inner_join(sh_k(2), by = 'cg_works', relationship = 'many-to-many') %>%
          mutate(
            same    = ecec_choice_1 == ecec_choice_2 & ecec_hours_choice_1 == ecec_hours_choice_2,
            p_joint = (1 - sibling_tie_rate) * share_1 * share_2 + sibling_tie_rate * same * share_1
          ) %>%
          select(all_of(names(enrollment_joint)))
        enrollment_joint <- bind_rows(enrollment_joint, cg_joint)
      }
      enrollment <- bind_rows(enrollment, cg_enrollment)

      cat('  Caregiver units:', nrow(cg_units), '| caregiver works:', sum(cg_units$cg_works),
          '| children under 5 given the no-parent care distribution:', nrow(cg_children),
          '| pairs:', nrow(cg_pairs), '\n')
    }

    # -- Assertions: imputation integrity ----

    # Marginals and joints sum to 1
    marg_sums <- rowSums(chain$marginal_matrix)
    if (any(abs(marg_sums - 1) > 1e-6)) {
      stop('ECEC imputation: child marginals do not sum to 1 (max deviation ',
           signif(max(abs(marg_sums - 1)), 3), ').')
    }
    joint_sums <- data.table::as.data.table(enrollment_joint)[, .(s = sum(p_joint)),
                                                               by = .(hh_id, parent_unit_id, child_id_1, child_id_2)]
    cg_marg_sums <- enrollment %>% group_by(hh_id, child_id) %>% summarise(s = sum(p_enrollment), .groups = 'drop')
    if (any(abs(cg_marg_sums$s - 1) > 1e-6)) {
      stop('ECEC imputation: child marginals (incl. caregiver units) do not sum to 1.')
    }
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
      nsece_training   = training$A,
      # Inversion calibration: what the per-state predictions need
      by_state_inputs  = if (inversion_calibration) {
        list(stages = stages, child_features = acs_child_features, income_pctiles = acs_income_pctiles,
             observed_marginals = chain$marginal_matrix)
      }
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

  if (calib_sample < 100) {
    # Keep this draw's weights and demographics. The stored p_employment is
    # a fitted probability, so restore the observed flag for the RF below.
    expanded_parent_units <- processed_acs_2019$parent_units %>%
      mutate(primary_caregiver = get_primary_caregiver(hhm_id2, male1, male2, hours1, hours2)) %>%
      select(-hours1, -hours2, -weeks1, -weeks2, -past_hours1, -past_hours2,
             -past_weeks1, -past_weeks2, -earnings1, -earnings2,
             -hourly_earnings1, -hourly_earnings2,
             -wages1, -se_earnings1, -is_primary_or_spouse1, -premium_tier1,
             -wages2, -se_earnings2, -is_primary_or_spouse2, -premium_tier2) %>%
      left_join(select(shell_sample$parents, -per_weight1, -per_weight2),
                by = c('hh_id', 'parent_unit_id', 'primary_caregiver', 'tax_unit_id1', 'tax_unit_id2'),
                relationship = 'one-to-many', unmatched = 'error') %>%
      mutate(p_employment = as.integer(employment_choice == employment_observed)) %>%
      select(-employment_observed) %>%
      # Keep the full interface's column order.
      relocate(employment_choice, .after = tax_unit_id2) %>%
      relocate(hours1, weeks1, .before = job_absent1) %>%
      relocate(baseline_earnings1, hourly_earnings1, hours2, weeks2, .before = job_absent2) %>%
      relocate(primary_caregiver, p_employment, .before = earnings1)
    tax_states <- arrange(shell_sample$states, hh_id, parent_unit_id, emp_state)
  } else {
    parent_units <- processed_acs_2019$parent_units %>%
      rename(
        baseline_earnings1 = earnings1,
        baseline_earnings2 = earnings2
      )

    # Extract primary caregiver attributes
    caregiver_base <- parent_units %>%
      mutate(
        primary_caregiver = get_primary_caregiver(hhm_id2, male1, male2, hours1, hours2)
      ) %>%
      mutate(
        hhm_id_pc          = if_else(primary_caregiver == 1, hhm_id1, hhm_id2),
        per_weight_pc      = if_else(primary_caregiver == 1, per_weight1, per_weight2),
        hours_pc           = if_else(primary_caregiver == 1, hours1, hours2),
        weeks_pc           = if_else(primary_caregiver == 1, weeks1, weeks2),
        earnings_pc        = if_else(primary_caregiver == 1, baseline_earnings1, baseline_earnings2),
        hourly_earnings_pc = if_else(primary_caregiver == 1, hourly_earnings1, hourly_earnings2),
        # Taxable-wage inputs (compute_box1_wages()): caregiver's gross wages,
        # self-employment, tax-unit role, own return's health premium tier,
        # and partner's role (partner wages/SE enter only when both share one return)
        wages_pc                     = pmax(coalesce(if_else(primary_caregiver == 1, wages1, wages2), 0), 0),
        se_pc                        = coalesce(if_else(primary_caregiver == 1, se_earnings1, se_earnings2), 0),
        pc_is_primary_or_spouse      = if_else(primary_caregiver == 1, is_primary_or_spouse1, is_primary_or_spouse2),
        premium_tier_pc              = if_else(primary_caregiver == 1, premium_tier1, premium_tier2),
        same_tu                      = !is.na(tax_unit_id2) & tax_unit_id1 == tax_unit_id2,
        partner_is_primary_or_spouse = coalesce(if_else(primary_caregiver == 1, is_primary_or_spouse2, is_primary_or_spouse1), 0L) == 1L,
        tax_unit_id_pc               = if_else(primary_caregiver == 1 | is.na(tax_unit_id2) | same_tu, tax_unit_id1, tax_unit_id2)
      ) %>%
      mutate(
        employment_choice_observed = case_when(
          is.na(hours_pc) | hours_pc == 0 ~ 'none',
          hours_pc < 35 ~ 'pt',
          hours_pc >= 35 ~ 'ft',
          TRUE ~ 'none'
        ),
        # Caregiver not at work now w/ past-year hours, weeks: own past
        # hours, weeks fill work choice they match (pt < 35 h, else ft);
        # other work choice keeps the regression fill. CPS ASEC linked-year
        # test (acc1210, 2026-12-10): next-year earnings MAE $23.7k vs the
        # then forest $31.7k, bias +$3.4k vs +$12.6k (forest w/ own-wage
        # inputs, before 2026-12-19 fix; regression not tested here)
        past_hours_pc = if_else(primary_caregiver == 1, past_hours1, past_hours2),
        past_weeks_pc = if_else(primary_caregiver == 1, past_weeks1, past_weeks2),
        own_past_cls  = case_when(
          employment_choice_observed != 'none'                      ~ NA_character_,
          coalesce(past_hours_pc, 0) <= 0 | coalesce(past_weeks_pc, 0) <= 0 ~ NA_character_,
          past_hours_pc < 35                                        ~ 'pt',
          TRUE                                                      ~ 'ft'
        )
      )
    cat('  Caregivers not at work now w/ own past hours, weeks for matching work choice:',
        sum(!is.na(caregiver_base$own_past_cls)), 'units (pt',
        sum(caregiver_base$own_past_cls %in% 'pt'), '| ft', sum(caregiver_base$own_past_cls %in% 'ft'), ')\n')

    # Mean hours, weeks by observed employment status -- used for 'none'
    # counterfactual only; pt, ft counterfactuals take per-unit regression
    # predictions (fill_cf_hours_weeks(), cf_* columns)
    mean_hours_weeks <- caregiver_base %>%
      filter(!(caregiver_unit %in% 1L)) %>%
      group_by(employment_choice = employment_choice_observed) %>%
      summarise(
        mean_hours = weighted.mean(hours_pc, per_weight_pc, na.rm = TRUE),
        mean_weeks = weighted.mean(weeks_pc, per_weight_pc, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      complete(employment_choice = c('none', 'pt', 'ft'), fill = list(mean_hours = 0, mean_weeks = 0))

    # Per-unit hours, weeks under pt, ft -- weighted regressions
    caregiver_base <- fill_cf_hours_weeks(
      caregiver_base,
      households = processed_acs_2019$households,
      children   = processed_acs_2019$children
    )

    # John's reference-period scalars for ACS base year (1 if none)
    ref_scalars <- ACS_REF_PERIOD_SCALAR[[as.character(acs_year)]]
    ref_wages   <- if (is.null(ref_scalars)) 1 else ref_scalars[['wages']]
    ref_se      <- if (is.null(ref_scalars)) 1 else ref_scalars[['self_employment']]
    cat('  Reference-period scalars (work-choice earnings): wages', ref_wages, '| self-employment', ref_se, '\n')

    # Create three records per parent unit (one observed + two counterfactuals)
    expanded_work_states <- caregiver_base %>%
      expand_grid(employment_choice = c('none', 'pt', 'ft')) %>%
      left_join(mean_hours_weeks, by = 'employment_choice') %>%
      left_join(
        processed_acs_2019$tax_units %>%
          select(hh_id, tax_unit_id_pc = tax_unit_id, agi_wages, acs_wages_box1, n_returns),
        by = c('hh_id', 'tax_unit_id_pc')
      ) %>%
      # Every caregiver's unit carries crosswalk wage parts (crosswalk required,
      # all persons matched, no NAs) -- missing one means a broken join, not a
      # case to fill with gross change
      { if (anyNA(.$agi_wages) || anyNA(.$acs_wages_box1) || anyNA(.$premium_tier_pc) || anyNA(.$n_returns))
          stop(sum(is.na(.$agi_wages)), ' caregiver record(s) lack crosswalk wage parts (agi_wages, ',
               'acs_wages_box1, premium_tier, n_returns) after the tax-unit join. Check that tax_unit_id_pc ',
               'matches tax_units$tax_unit_id and that the crosswalk has no missing values.')
        . } %>%
      mutate(
        # Partner co-files on the caregiver's return only when the unit has a
        # single return (joint). Two-return couples keep separate returns, so
        # the partner's return stays fixed across caregiver work choices.
        same_return   = same_tu & n_returns == 1L & coalesce(pc_is_primary_or_spouse, 0L) == 1L & partner_is_primary_or_spouse,
        wages_partner = if_else(same_return, pmax(coalesce(if_else(primary_caregiver == 1, wages2, wages1), 0), 0), 0),
        se_partner    = if_else(same_return, coalesce(if_else(primary_caregiver == 1, se_earnings2, se_earnings1), 0), 0),
        p_employment = as.integer(employment_choice == employment_choice_observed),

        # Observed choice keeps own hours, weeks; pt, ft not made -> own past
        # hours, weeks if choice matches them (own_past_cls), else unit's
        # regression prediction; 'none' not made -> state mean (as before)
        cf_hours        = case_when((employment_choice == own_past_cls) %in% TRUE ~ past_hours_pc,
                                    employment_choice == 'pt' ~ cf_hours_pt,
                                    employment_choice == 'ft' ~ cf_hours_ft,
                                    TRUE                      ~ mean_hours),
        cf_weeks        = case_when((employment_choice == own_past_cls) %in% TRUE ~ past_weeks_pc,
                                    employment_choice == 'pt' ~ cf_weeks_pt,
                                    employment_choice == 'ft' ~ cf_weeks_ft,
                                    TRUE                      ~ mean_weeks),
        hours_choice    = if_else(p_employment == 1, hours_pc, cf_hours),
        weeks_choice    = if_else(p_employment == 1, weeks_pc, cf_weeks),
        # Observed non-work has no caregiver earnings. Under the point-in-time
        # rule this matters for caregivers not at work now who earned in the
        # past 12 months; their annual earnings would otherwise be counted
        # as income in the non-work choice.
        earnings_choice = case_when(
          p_employment == 1 & employment_choice == 'none' ~ 0,
          p_employment == 1                               ~ earnings_pc,
          TRUE                                            ~ hourly_earnings_pc * hours_choice * weeks_choice
        )
      ) %>%
      mutate(
        # Caregiver's wages, self-employment in each work choice, for the tax
        # shells (build_tax_states()). Observed choice keeps reported split;
        # others split earnings as observed, all wages if none reported
        wage_share   = if_else(wages_pc + pmax(se_pc, 0) > 0, wages_pc / (wages_pc + pmax(se_pc, 0)), 1),
        wages_choice = if_else(p_employment == 1 & employment_choice != 'none', wages_pc, wage_share * earnings_choice),
        se_choice    = if_else(p_employment == 1 & employment_choice != 'none', se_pc, earnings_choice - wages_choice),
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
      )

    # Inversion calibration: care probabilities with the caregiver in each
    # work state, as extra columns of the enrollment tables
    if (inversion_calibration) {
      cat('ECEC imputation (inversion calibration): predicting the chain at every work state...\n')
      # Forest predictions draw a seed from R's random number stream; put the
      # stream back afterwards so every later step is as without the switch
      rng_state <- get0('.Random.seed', envir = .GlobalEnv)
      by_state_inputs <- ecec_result$by_state_inputs
      chain_units <- by_state_inputs$child_features %>%
        transmute(hh_id, parent_unit_id, employment_observed = as.character(employment_choice_pc)) %>%
        distinct()
      state_earnings <- expanded_work_states %>%
        transmute(hh_id, parent_unit_id, state = employment_choice, observed = p_employment == 1,
                  earnings_observed = earnings_pc, earnings_state = earnings_choice)
      # The imputation's work-status feature must be the observed state of
      # the expansion, or the per-state columns would sit at the wrong state
      state_check <- chain_units %>%
        left_join(state_earnings %>% filter(observed) %>% select(hh_id, parent_unit_id, observed_1b = state),
                  by = c('hh_id', 'parent_unit_id'))
      n_state_diff <- sum(is.na(state_check$observed_1b) | state_check$observed_1b != state_check$employment_observed)
      if (n_state_diff > 0) {
        stop('Inversion calibration: for ', n_state_diff, ' parent units the care imputation\'s caregiver work ',
             'status differs from the observed state of the work-state expansion. Check ',
             'derive_employment_choice() against employment_choice_observed.')
      }
      state_pctiles <- ecec_state_income_pctiles(
        state_earnings %>% semi_join(chain_units, by = c('hh_id', 'parent_unit_id')),
        processed_acs_2019$households, by_state_inputs$income_pctiles
      )
      # The forest's rows are predicted on worker processes, one core each,
      # from here to the end of this block (same values; predict_rfsrc_rows()).
      # Not for the chain's own prediction above: an in-process forest
      # prediction also advances R's random number stream, which later steps
      # read, while this block puts the stream back whatever it does
      old_rfsrc_workers <- options(ecec_rfsrc_workers = ecec_predict_threads())
      # Children at their caregiver's observed state keep the chain's own
      # marginals (same features, same prediction); the rest are predicted
      by_state <- predict_ecec_chain_by_state(by_state_inputs$stages, by_state_inputs$child_features, state_pctiles,
                                              observed_marginals = by_state_inputs$observed_marginals)
      attached <- attach_ecec_state_probabilities(
        processed_acs_2019$enrollment, processed_acs_2019$enrollment_joint, by_state, chain_units
      )
      processed_acs_2019$enrollment <- attached$enrollment
      processed_acs_2019$enrollment_joint <- attached$enrollment_joint
      cat('  Largest difference from the chain\'s output at the observed work state (before the original ',
          'value is stored): marginals ', signif(attached$max_diff[['marginal']], 3), ' | pair joints ',
          signif(attached$max_diff[['joint']], 3), '\n', sep = '')
      cat('  Rows outside the chain (caregiver units; same probabilities in every state): marginals',
          attached$n_outside[['marginal']], '| pair joints', attached$n_outside[['joint']], '\n')
      moved <- state_pctiles %>% filter(!observed)
      cat('  Unobserved unit-states:', nrow(moved), '| income percentile moved in',
          sum(moved$income_pctile != moved$income_pctile_observed), '| adjusted income <= 0 in',
          sum(moved$income_adjusted <= 0), '(percentile 1) | observed household income <= 0 in',
          sum(moved$income <= 0), '\n')
      # What the income adjustment does to the unobserved states (marginals)
      write_csv(
        ecec_state_income_diagnostic(by_state_inputs$stages, by_state_inputs$child_features, state_pctiles,
                                     adjusted_marginals = by_state$marginal_matrices),
        file.path(estimation_info$paths$output, 'models', paste0('ecec_state_income_adjustment_', acs_year, '.csv'))
      )
      options(old_rfsrc_workers)
      stop_rfsrc_cluster()
      rm(attached, by_state, by_state_inputs, state_pctiles, state_earnings, chain_units, state_check, moved)
      ecec_result$by_state_inputs <- NULL
      if (!is.null(rng_state)) assign('.Random.seed', rng_state, envir = .GlobalEnv)
    }

    # Caregiver's earnings in each work state, input to the tax-shell build
    # (src/tax_shells/). pt_101, ft_101: same state, caregiver wages 1% higher
    # (2a wage, return-to-work elasticities)
    tax_states <- build_tax_states(expanded_work_states, ref_wages, ref_se, acs_year)

    expanded_parent_units <- expanded_work_states %>%
      select(
        -hhm_id_pc, -per_weight_pc, -hours_pc, -weeks_pc, -earnings_pc,
        -hourly_earnings_pc, -employment_choice_observed, -mean_hours, -mean_weeks,
        -cf_hours, -cf_weeks, -cf_hours_pt, -cf_weeks_pt, -cf_hours_ft, -cf_weeks_ft,
        -past_hours_pc, -past_weeks_pc, -own_past_cls,
        -past_hours1, -past_weeks1, -past_hours2, -past_weeks2,
        -hours_choice, -weeks_choice, -earnings_choice,
        -wages_pc, -se_pc, -pc_is_primary_or_spouse, -premium_tier_pc,
        -same_tu, -partner_is_primary_or_spouse, -same_return, -wages_partner, -se_partner, -tax_unit_id_pc,
        -agi_wages, -acs_wages_box1, -n_returns, -wage_share, -wages_choice, -se_choice,
        -wages1, -se_earnings1, -is_primary_or_spouse1, -premium_tier1,
        -wages2, -se_earnings2, -is_primary_or_spouse2, -premium_tier2
      ) %>%
      relocate(employment_choice, .after = tax_unit_id2)
  }

  processed_acs_2019$parent_units <- {
    # Generate AGI data
    agi_data <- {

      processed_acs_2019_temp_parent_units <- expanded_parent_units

      processed_acs_2019_temp_parent_units %>%
        left_join(
          processed_acs_2019$tax_units %>%
            select(hh_id, tax_unit_id1 = tax_unit_id, filing_status1 = filing_status, n_dep_u13_1 = n_dep_u13,
                   baseline_agi1 = agi),
          by = c('hh_id', 'tax_unit_id1')
        ) %>%
        left_join(
          processed_acs_2019$tax_units %>%
            select(hh_id, tax_unit_id2 = tax_unit_id, filing_status2 = filing_status, n_dep_u13_2 = n_dep_u13,
                   baseline_agi2 = agi),
          by = c('hh_id', 'tax_unit_id2')
        ) %>%
        mutate(
          across(
            .cols = c(filing_status2, n_dep_u13_2, baseline_agi2),
            .fns  = ~ if_else(is.na(tax_unit_id2) | (tax_unit_id1 == tax_unit_id2), NA, .)
          )
        ) %>%
        select(hh_id, parent_unit_id, employment_choice, filing_status1, filing_status2, n_dep_u13_1, n_dep_u13_2,
               baseline_agi1, baseline_agi2)
    }

    # Observed AGI of each parent's tax unit, baseline_agi1/2: income rank in
    # price-wedge model. Taxes, AGI, MAGI by work choice come from tax shells
    expanded_parent_units %>%
      left_join(agi_data, by = c('hh_id', 'parent_unit_id', 'employment_choice'))
  }

  processed_acs_2019$tax_states <- tax_states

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
  acs_sampled <- acs_raw_for_spm %>% filter(YEAR == acs_year, SERIAL %in% sampled_hh_ids)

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
  # Write ACS data to disk (file names carry the ACS year)
  #-------------------------------------------

  # The pair joint is large (every under-5 pair x 13 x 13 classes), so it is
  # written gzipped; fread reads .csv.gz directly
  c('households', 'household_members', 'parent_units', 'children', 'tax_units',
    'enrollment', 'enrollment_joint', 'tax_states') %>%
    walk(
      .f = function(table_name) {
        ext <- if (table_name == 'enrollment_joint') '.csv.gz' else '.csv'
        estimation_info$paths$data %>%
          file.path(paste0('acs_', table_name, '_', acs_year, ext)) %>%
          fwrite(processed_acs_2019[[table_name]], file = ., na = 'NA')
      }
    )

  if (spm_result$has_spm_data && !is.null(processed_acs_2019$pu_spm_xwalk)) {
    fwrite(
      processed_acs_2019$spm_units,
      file.path(estimation_info$paths$data, paste0('acs_spm_units_', acs_year, '.csv')),
      na = 'NA'
    )
    fwrite(
      processed_acs_2019$pu_spm_xwalk,
      file.path(estimation_info$paths$data, paste0('acs_pu_spm_xwalk_', acs_year, '.csv')),
      na = 'NA'
    )
    fwrite(
      processed_acs_2019$spm_parent_earnings,
      file.path(estimation_info$paths$data, paste0('acs_spm_parent_earnings_', acs_year, '.csv')),
      na = 'NA'
    )
  }

  cat('ACS data processing complete!\n')
}



build_tax_states <- function(work_states, ref_wages, ref_se, acs_year) {

  #----------------------------------------------------------------------------
  # Caregiver's earnings under each work choice, in the form the tax-shell
  # build (src/tax_shells/) reads. One row per parent unit and work state:
  # none, pt, ft, plus pt_101 and ft_101 (the same state with caregiver wages
  # and self-employment 1% higher, for the calibration's wage elasticities).
  # box1_* are Box 1 wages of the caregiver's own return (caregiver plus
  # co-filing partner on a joint return; caregiver alone on a separate return)
  # in calendar-year dollars, the concept Affordability-Index returns hold.
  #
  # Params:
  #   - work_states (df): Parent unit x employment_choice rows from
  #       run_acs_processing() with the caregiver's wage, self-employment parts
  #   - ref_wages (dbl): Reference-period scalar on wages
  #   - ref_se (dbl): Reference-period scalar on self-employment
  #   - acs_year (int): ACS base year
  #
  # Returns: (df) Tax-state table
  #----------------------------------------------------------------------------

  base_states <- work_states %>%
    group_by(hh_id, parent_unit_id) %>%
    mutate(employment_observed = employment_choice[p_employment == 1][1]) %>%
    ungroup() %>%
    transmute(
      hh_id, parent_unit_id, hhm_id1, hhm_id2, hhm_id_pc, primary_caregiver, caregiver_unit,
      # The shell manifest fingerprints the CSV, including this legacy header.
      filer_pc = pc_is_primary_or_spouse, tax_unit_id1, tax_unit_id2, tax_unit_id_pc,
      premium_tier = premium_tier_pc,
      emp_state = employment_choice, employment_observed,
      wages_partner, wages_obs = wages_pc, se_obs = se_pc,
      se_partner,
      wages_choice, se_choice,
      earnings_pc   = earnings_choice
    )

  raised <- base_states %>%
    filter(emp_state %in% c('pt', 'ft')) %>%
    mutate(
      emp_state    = paste0(emp_state, '_101'),
      wages_choice = wages_choice * 1.01,
      se_choice    = se_choice * 1.01,
      earnings_pc  = earnings_pc * 1.01
    )

  out <- bind_rows(base_states, raised) %>%
    mutate(
      ref_wages  = ref_wages,
      ref_se     = ref_se,
      box1_obs   = ref_wages * compute_box1_wages(wages_obs, wages_partner, premium_tier, acs_year),
      box1_state = ref_wages * compute_box1_wages(wages_choice, wages_partner, premium_tier, acs_year)
    ) %>%
    arrange(hh_id, parent_unit_id, emp_state)

  # Every parent unit has all five states, and a caregiver out of work earns nothing
  stopifnot(nrow(out) == 5 * nrow(distinct(out, hh_id, parent_unit_id)))
  stopifnot(all(out$earnings_pc[out$emp_state == 'none'] == 0))
  stopifnot(!anyNA(out$box1_state), !anyNA(out$earnings_pc))
  out
}
