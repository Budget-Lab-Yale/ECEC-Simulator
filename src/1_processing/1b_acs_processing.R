#------------------------------------------------------------------------------
# 1b_acs_processing.R
#
# ACS Processing: demand-side imputations including earnings, ECEC enrollment,
# employment probabilities, and SPM unit processing.
#
# Primary function: run_acs_processing()
# Called from: main.R
#------------------------------------------------------------------------------



run_acs_processing <- function(nsece_year = DEFAULT_NSECE_YEAR) {

  #----------------------------------------------------------------------------
  # Process ACS data for demand-side calibration. Produces hierarchical
  # household tables, earnings imputations (Heckman), ECEC enrollment
  # imputations (random forest), employment probability estimates, and SPM
  # unit processing. Requires NSECE data from run_nsece_processing() or
  # copy_nsece_interface(). The ACS year is the one paired with the NSECE
  # survey year (NSECE_ACS_YEAR_PAIRS: 2019 -> 2019, 2024 -> 2024), and output
  # files carry it (acs_*_<ACS year>.csv). Variable names below still say
  # 2019 (processed_acs_2019); they hold whichever ACS year is processed.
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

  get_primary_caregiver <- function(hhm_id2, male1, male2, hours1 = NA, hours2 = NA) {

    #--------------------------------------------------------------------------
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
    #   - hours1, hours2 (num): weekly work hours of parent 1, 2 (optional)
    #
    # Returns: (int) 1L or 2L indicating the primary caregiver parent index
    #--------------------------------------------------------------------------

    same_sex <- !is.na(hhm_id2) & (male1 == male2) %in% TRUE
    h1 <- coalesce(as.numeric(hours1), 0)
    h2 <- coalesce(as.numeric(hours2), 0)
    case_when(
      same_sex & h2 < h1           ~ 2L,
      same_sex                     ~ 1L,
      !is.na(hhm_id2) & male1 == 0 ~ 1L,
      !is.na(hhm_id2) & male2 == 0 ~ 2L,
      !is.na(hhm_id2)              ~ 1L,
      TRUE                         ~ 1L
    )
  }

  derive_employment_choice <- function(hours, pt_line = 35) {

    #--------------------------------------------------------------------------
    # Map weekly hours worked to an employment choice factor with levels
    # 'none', 'pt' (part-time), and 'ft' (full-time). Threshold at pt_line
    # hours: 35 for ACS, NSECE_WORK_LINE for NSECE training data.
    #
    # Params:
    #   - hours (num vec): Weekly hours worked (NA or 0 treated as 'none')
    #   - pt_line (num): hours at or above which work is full-time
    #
    # Returns: (factor) Employment choice with levels c('none', 'pt', 'ft')
    #--------------------------------------------------------------------------

    factor(case_when(
      is.na(hours) | hours == 0 ~ 'none',
      hours < pt_line           ~ 'pt',
      TRUE                      ~ 'ft'
    ), levels = c('none', 'pt', 'ft'))
  }

  compute_income_pctiles <- function(children, households, group_col) {

    #--------------------------------------------------------------------------
    # Child-weighted income percentile cutpoints for children under 5, one set
    # per group -- one national group (rank_group = 0, income_rank.R).
    # Records w/ NA group get no cutpoints.
    #
    # Params:
    #   - children (df): Children table with hh_id, age, child_weight columns
    #   - households (df): Households table with hh_id, income, group_col
    #   - group_col (chr): households column to rank within ('rank_group')
    #
    # Returns: (list) named by group, each a 99-element num vec of cutpoints
    #--------------------------------------------------------------------------

    base <- children %>%
      left_join(households %>% select(hh_id, income, all_of(group_col)), by = 'hh_id') %>%
      filter(age < 5, income > 0, !is.na(.data[[group_col]]))

    lapply(split(base, base[[group_col]]), function(d) {
      wtd.quantile(
        x      = d$income + runif(nrow(d)),
        weight = d$child_weight,
        probs  = seq(0.01, 0.99, 0.01)
      )
    })
  }

  extract_pc_features <- function(df, primary_caregiver_col = 'primary_caregiver') {

    #--------------------------------------------------------------------------
    # Extract primary-caregiver RF features from expanded parent_units. Selects
    # the correct parent's attributes (age, educ, race, etc.) based on which
    # parent is the primary caregiver, and computes partner earnings/hours.
    #
    # Params:
    #   - df (df): Expanded parent_units dataframe with parent 1/2 columns
    #   - primary_caregiver_col (chr): Column name indicating primary caregiver
    #
    # Returns: (df) Input df with added pc_* and partner_* feature columns
    #--------------------------------------------------------------------------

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



  fill_cf_hours_weeks <- function(caregiver_base, households, children, seed) {

    #--------------------------------------------------------------------------
    # Primary caregiver's weekly hours, annual weeks under work choices not
    # made: regression forests, one per work state (pt, ft) and target
    # (hours_pc, weeks_pc), trained on non-caregiver units observed in that
    # state, case weights per_weight_pc. Replaces per-state weighted means
    # (won fill1208 out-of-sample test, Anna, 2026-12-08). Predicts for every
    # unit -- caller uses prediction only for choice not made. NA predictor
    # at prediction -> training weighted median (numeric), weighted mode
    # (categorical). Hours clamped >= 0, weeks to [0, 52].
    #
    # Params:
    #   - caregiver_base (df): one row per parent unit (hh_id,
    #     parent_unit_id), parent 1/2 attributes, primary_caregiver,
    #     hours_pc, weeks_pc, hourly_earnings_pc, per_weight_pc,
    #     employment_choice_observed, caregiver_unit
    #   - households (df): hh_id, region, income, n_members
    #   - children (df): hh_id, parent_unit_id, age (children 12 and under)
    #   - seed (int): ranger seed
    #
    # Returns: (df) caregiver_base w/ cf_hours_pt, cf_weeks_pt, cf_hours_ft,
    #   cf_weeks_ft added
    #--------------------------------------------------------------------------

    xs    <- c('age', 'male', 'educ', 'married', 'race', 'hispanic', 'lwage', 'has_partner',
               'partner_hours', 'partner_earn', 'n_children', 'k02', 'k35', 'k612', 'kmin',
               'region', 'income', 'n_members')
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
        lwage         = log(pmax(hourly_earnings_pc, 0.01)),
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

      for (v in c('hours_pc', 'weeks_pc')) {
        rf <- ranger(
          x             = as.data.frame(tr[, xs]),
          y             = tr[[v]],
          num.trees     = CF_HOURS_RF_NUM_TREES,
          min.node.size = CF_HOURS_RF_MIN_NODE_SIZE,
          mtry          = length(xs),  # all 18 -- earnings dominant, sqrt (4) misses it
          case.weights  = tr$w,
          seed          = seed
        )
        pred <- predict(rf, data = as.data.frame(Xp))$predictions
        pred <- if (v == 'hours_pc') pmax(pred, 0) else pmin(pmax(pred, 0), 52)
        out_col <- paste0(if (v == 'hours_pc') 'cf_hours_' else 'cf_weeks_', s)
        caregiver_base[[out_col]] <- pred

        cat('  Forest', s, v, ':', nrow(tr), 'training records;',
            'weighted mean prediction for units not observed in', s, '=',
            round(weighted.mean(pred[fill], X$w[fill], na.rm = TRUE), 2),
            '| old state mean =', round(weighted.mean(old[[v]], old$w, na.rm = TRUE), 2), '\n')
      }
      cat('  Forest', s, ': NA predictor values replaced at prediction (all units):', n_replaced, '\n')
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
      data      = if (is.null(fit_rows)) model_data else model_data[fit_rows, ],
      weights   = if (is.null(fit_rows)) model_data$per_weight else model_data$per_weight[fit_rows],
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

  prepare_data_for_rf <- function(children, parent_units, households,
                                  household_members, enrollment,
                                  income_pctiles, income_group_col,
                                  source_label, is_nsece = FALSE) {

    #--------------------------------------------------------------------------
    # Prepare child-level data for random forest ECEC enrollment models.
    # Shared logic for both NSECE (training) and ACS (prediction). Joins
    # children to parent/household data, derives features, censors 3+ child
    # families to 2 youngest, and splits into one-child and two-child groups
    # by parent count (0, 1, 2).
    #
    # Params:
    #   - children (df): Children table with hh_id, child_id, age, etc.
    #   - parent_units (df): Parent units table with parent attributes
    #   - households (df): Households table with income, region, n_members
    #   - household_members (df): Household members table with demographics
    #   - enrollment (df): ECEC enrollment table (NSECE only; NULL for ACS)
    #   - income_pctiles (list): Income percentile cutpoints by group
    #     (compute_income_pctiles())
    #   - income_group_col (chr): households column income ranks within
    #     ('rank_group', one national group)
    #   - source_label (chr): Label for error messages ('NSECE' or 'ACS')
    #   - is_nsece (logical): Whether the data source is NSECE (default FALSE)
    #
    # Returns: (list) With elements 'one_child' and 'two_child', each a named
    #   list by parent count ('1', '2') of prepared dataframes
    #--------------------------------------------------------------------------

    # Start with children
    rf_tmp <- children %>%
      select(hh_id, child_id, parent_unit_id, child_weight, age, male) %>%
      filter(age < 5)

    # ACS: every child under 5 has a parent unit (parent or caregiver). One w/o
    # would fall out of both forest groups unseen -- no no-parent forest
    if (!is_nsece && any(is.na(rf_tmp$parent_unit_id))) {
      stop(source_label, ': ', sum(is.na(rf_tmp$parent_unit_id)), ' children under 5 have no parent unit. ',
           'Check caregiver_links in run_acs_processing() (caregiver rule should cover every child).')
    }

    # Add enrollment info (NSECE only - ACS children don't have observed enrollment)
    if (is_nsece && !is.null(enrollment)) {
      rf_tmp <- rf_tmp %>%
        left_join(
          enrollment %>% select(hh_id, child_id, ecec_choice, ecec_hours_choice),
          by = c('hh_id', 'child_id')
        ) %>%
        filter(!is.na(ecec_choice), !is.na(ecec_hours_choice)) %>%
        mutate(ecec_class = paste0(ecec_choice, '_', ecec_hours_choice), .after = child_weight) %>%
        select(-ecec_choice, -ecec_hours_choice)
    }

    # Add parent unit information
    if (is_nsece) {
      # NSECE: parent 2's sex inferred in 1a, so primary caregiver follows the
      # ACS rule below
      rf_tmp <- rf_tmp %>%
        left_join(
          parent_units %>%
            select(hh_id, parent_unit_id, p.hhm_id1 = hhm_id1, p.hhm_id2 = hhm_id2,
                   p.male1 = male1, p.male2 = male2, p.hours1 = hours1, p.hours2 = hours2),
          by = c('hh_id', 'parent_unit_id')
        ) %>%
        left_join(
          household_members %>%
            filter(!is.na(hhm_id)) %>%
            select(hh_id, p.hhm_id1 = hhm_id, p.age1 = age),
          by = c('hh_id', 'p.hhm_id1')
        ) %>%
        left_join(
          household_members %>%
            filter(!is.na(hhm_id)) %>%
            select(hh_id, p.hhm_id2 = hhm_id, p.age2 = age),
          by = c('hh_id', 'p.hhm_id2')
        )
    } else {
      # ACS: need both parents' sex for primary caregiver determination
      rf_tmp <- rf_tmp %>%
        left_join(
          parent_units %>%
            select(hh_id, parent_unit_id, p.hhm_id1 = hhm_id1, p.hhm_id2 = hhm_id2,
                   p.male1 = male1, p.male2 = male2, p.age1 = age1, p.age2 = age2,
                   p.hours1 = hours1, p.hours2 = hours2),
          by = c('hh_id', 'parent_unit_id')
        )
    }

    # Add household characteristics. Income rank within income_group_col
    # (rank_group); group column dropped after unless it's region
    rf_tmp <- rf_tmp %>%
      left_join(
        households %>% select(hh_id, income, n_members, region, gp,
                            all_of(income_group_col)),
        by = 'hh_id'
      ) %>%
      mutate(
        income_pctile = assign_income_pctile_grouped(income, .data[[income_group_col]], income_pctiles),
        region = factor(region)
      ) %>%
      select(-any_of(setdiff(income_group_col, 'region')))

    # Derive primary caregiver employment choice and caregiver/partner ages.
    # Ages are ordered caregiver first because parent 1 means different
    # people in the two sources: the NSECE respondent (usually the mother)
    # versus the lower ACS person number (usually the householder). Raw
    # parent 1 / parent 2 ages would mismatch training and prediction.
    if (is_nsece) {
      # NSECE: same rule as ACS (mother in two-parent families), so the
      # forest trains on the parent it is applied to. Parent 1 is the
      # respondent, the father in about 28% of two-parent units (weighted);
      # using the respondent here mismatched training and prediction.
      # Parent 2's sex unknown -> parent 1, as before. Work line by survey
      # year (NSECE_WORK_LINE) so NSECE part-time share matches ACS's.
      rf_tmp <- rf_tmp %>%
        mutate(
          primary_caregiver = get_primary_caregiver(p.hhm_id2, p.male1, p.male2, p.hours1, p.hours2),
          hours_pc = if_else(primary_caregiver == 1L, p.hours1, p.hours2),
          employment_choice_pc = derive_employment_choice(hours_pc, NSECE_WORK_LINE[[as.character(nsece_year)]]),
          p.age_pc      = if_else(primary_caregiver == 1L, p.age1, p.age2),
          p.age_partner = if_else(primary_caregiver == 1L, p.age2, p.age1)
        ) %>%
        select(-hours_pc, -income, -primary_caregiver, -p.male2)
    } else {
      # ACS: identify primary caregiver then derive employment choice
      rf_tmp <- rf_tmp %>%
        mutate(
          primary_caregiver = get_primary_caregiver(p.hhm_id2, p.male1, p.male2, p.hours1, p.hours2),
          hours_pc = if_else(primary_caregiver == 1L, p.hours1, p.hours2),
          employment_choice_pc = derive_employment_choice(hours_pc),
          p.age_pc      = if_else(primary_caregiver == 1L, p.age1, p.age2),
          p.age_partner = if_else(primary_caregiver == 1L, p.age2, p.age1)
        ) %>%
        select(-income, -hours_pc)
    }

    # Build family_id and count children (NSECE)
    rf_tmp <- rf_tmp %>%
      mutate(
        family_id = if_else(
          is.na(parent_unit_id),
          paste0('np_', hh_id),
          paste0('pu_', hh_id, '_', parent_unit_id)
        )
      ) %>%
      group_by(family_id) %>%
      mutate(n_children = n()) %>%
      ungroup() %>%
      mutate(
        n_children_original = n_children,
        child_category = case_when(
          n_children == 1 ~ '1',
          n_children >= 2 ~ '2+'
        )
      )

    # Censor 3+ child families to 2 youngest, reweight
    if (any(!is.finite(rf_tmp$child_weight))) {
      stop('ecec_imputation: ', source_label, ' child_weight contains NA/Inf before censoring.')
    }
    pre_censor_weight <- sum(rf_tmp$child_weight)

    rf_tmp <- rf_tmp %>%
      arrange(family_id, age, child_id) %>%
      group_by(family_id) %>%
      mutate(child_index_temp = row_number()) %>%
      ungroup() %>%
      filter(child_index_temp <= 2) %>%
      select(-child_index_temp)

    if (any(!is.finite(rf_tmp$child_weight))) {
      stop('ecec_imputation: ', source_label, ' child_weight contains NA/Inf after censoring.')
    }
    post_censor_weight <- sum(rf_tmp$child_weight)

    if (!is.finite(pre_censor_weight) || !is.finite(post_censor_weight) || post_censor_weight <= 0) {
      stop('ecec_imputation: invalid child weights during censoring reweight (', source_label, '). ',
           'pre_censor_weight=', pre_censor_weight, ', post_censor_weight=', post_censor_weight)
    }
    reweight_factor <- pre_censor_weight / post_censor_weight
    if (!is.finite(reweight_factor) || reweight_factor <= 0) {
      stop('ecec_imputation: invalid censoring reweight_factor (', source_label, '): ', reweight_factor)
    }
    rf_tmp <- rf_tmp %>%
      mutate(child_weight = child_weight * reweight_factor)

    # Update n_children to reflect effective count after censoring
    rf_tmp <- rf_tmp %>%
      group_by(family_id) %>%
      mutate(n_children = n()) %>%
      ungroup()

    # Split one-child families
    one_child <- rf_tmp %>% filter(n_children == 1)
    if (is_nsece) {
      one_child <- one_child %>%
        filter(!is.na(ecec_class), !is.na(age), !is.na(male)) %>%
        mutate(model_weight = child_weight)
    }

    # Two-child families: reshape wide
    two_child_base <- rf_tmp %>% filter(n_children == 2)
    if (is_nsece) {
      two_child_base <- two_child_base %>%
        filter(!is.na(ecec_class), !is.na(age), !is.na(male))
    }

    pivot_cols <- if (is_nsece) {
      c('child_id', 'child_weight', 'age', 'male', 'ecec_class')
    } else {
      c('child_id', 'child_weight', 'age', 'male')
    }
    two_child_wide <- two_child_base %>%
      arrange(family_id, age, child_id) %>%
      group_by(family_id) %>%
      mutate(child_index = row_number()) %>%
      ungroup() %>%
      pivot_wider(
        id_cols = c(
          family_id, hh_id, parent_unit_id, n_children_original, child_category,
          income_pctile, n_members, gp, region, p.hhm_id2, p.age1, p.age2, p.age_pc, p.age_partner,
          p.male1, employment_choice_pc
        ),
        names_from  = child_index,
        values_from = all_of(pivot_cols),
        names_glue  = '{.value}_{child_index}'
      )

    if (is_nsece) {
      two_child_wide <- two_child_wide %>%
        mutate(
          model_weight = child_weight_1 + child_weight_2,
          ecec_class   = paste(ecec_class_1, ecec_class_2, sep = '__'),
          is_3plus     = as.integer(n_children_original >= 3)
        )
    } else {
      two_child_wide <- two_child_wide %>%
        mutate(is_3plus = as.integer(n_children_original >= 3))
    }

    # Filter to complete cases with valid region. No no-parent group: NSECE
    # no-parent children feed no_parent_care_dist, ACS ones get caregiver
    # (run 202611201524: 0 ACS children under 5 w/o parent unit)
    one_child_split <- list(
      `1` = one_child %>% filter(!is.na(parent_unit_id), is.na(p.hhm_id2), !is.na(p.male1), !is.na(p.age1), !is.na(region)),
      `2` = one_child %>% filter(!is.na(parent_unit_id), !is.na(p.hhm_id2), !is.na(p.male1), !is.na(p.age1), !is.na(p.age2), !is.na(region))
    )
    two_child_split <- list(
      `1` =two_child_wide %>% filter(!is.na(parent_unit_id), is.na(p.hhm_id2), !is.na(p.male1), !is.na(p.age1), !is.na(region)),
      `2` = two_child_wide %>% filter(!is.na(parent_unit_id), !is.na(p.hhm_id2), !is.na(p.male1), !is.na(p.age1), !is.na(p.age2), !is.na(region))
    )

    list(one_child = one_child_split, two_child = two_child_split)
  }


  #-------------------------------------------
  # Load NSECE household data (required for imputations)
  #-------------------------------------------

  nsece_parent_units_path <- file.path(estimation_info$paths$data, paste0('nsece_parent_units_', nsece_year, '.csv'))
  if (!file.exists(nsece_parent_units_path)) {
    stop('NSECE data not found. Run run_nsece_processing() first or specify --nsece-interface.')
  }

  # NSECE tables built under this run's urban-density setting? (tier labels
  # -- urban_density.R)
  check_interface_urban_density(estimation_info$paths$data, '1a')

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

  # County (sub-state runs, SUBSTATE_GEOGRAPHIES, constants.R). Raw pull lacks
  # COUNTYFIP, PUMA -- join household crosswalk from IPUMS usa:33, same 2019
  # 1-year sample (resources/acs/acs_county_crosswalk_2019.py), on SERIAL --
  # 2019 ACS only (no 2024 crosswalk yet: sub-state runs need 2019 pairing);
  # CBSERIAL must agree, else extracts differ. No crosswalk -> no countyfip
  # (sub-state run fails at simulation init). PUMA no longer read (urban
  # density not a forest feature, 2026-10-14).
  county_xwalk_path <- file.path('resources', 'acs',
                                 'US_ACS__household_county_puma_crosswalk__2019.csv.gz')
  xwalk_cols <- setdiff(c('COUNTYFIP', 'PUMA'), names(acs_raw))
  if (acs_year == 2019 && length(xwalk_cols) > 0 && file.exists(county_xwalk_path)) {
    # Base gzfile reader -- fread needs R.utils for .gz
    county_xwalk <- utils::read.csv(gzfile(county_xwalk_path),
                                    colClasses = 'numeric') %>%
      tibble() %>%
      select(SERIAL, xw_cbserial = CBSERIAL, all_of(xwalk_cols))
    acs_raw <- left_join(acs_raw, county_xwalk, by = 'SERIAL')
    # as.numeric: fread may read 13-digit CBSERIAL as integer64
    bad <- acs_raw$YEAR == 2019 &
      (is.na(acs_raw$xw_cbserial) | acs_raw$xw_cbserial != as.numeric(acs_raw$CBSERIAL))
    if (any(bad)) {
      stop(sum(bad), ' 2019 person records fail the county crosswalk join ',
           '(SERIAL absent or CBSERIAL disagrees): ', county_xwalk_path,
           ' is not built from this raw pull. Rebuild it with ',
           'resources/acs/acs_county_crosswalk_2019.py.')
    }
    acs_raw <- select(acs_raw, -xw_cbserial)
    cat('  County crosswalk joined (', paste(xwalk_cols, collapse = ', '), '): ',
        county_xwalk_path, '\n', sep = '')
  }

  # Own tax-unit crosswalk: tax_unit_crosswalk_r1_<year>.csv beside ipums_usa.csv
  # (serialno, sporder, tax_unit, agi -- same columns as the 2019 corrected
  # crosswalk below, but tax_unit is a numeric id unique across households and
  # agi is unit AGI repeated on every member -- plus magi, agi_wages,
  # acs_wages_box1, premium_tier, filer). From John Iselin's R1_census run,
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
    box1_cols <- c('magi', 'agi_wages', 'acs_wages_box1', 'premium_tier', 'filer', 'mars')
    if (use_own_units && !all(box1_cols %in% names(taxid_crosswalk))) {
      stop('Tax-unit crosswalk lacks ', paste(setdiff(box1_cols, names(taxid_crosswalk)), collapse = ', '),
           ': ', crosswalk_path, '\n',
           'Rebuild it with src/misc/make_tax_unit_crosswalk.R (adds MAGI, the wage parts of AGI, and filing status).')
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
        filer                 = if (use_own_units) as.integer(filer) else NA_integer_,
        # Filing status of unit's return (1 single, 2 joint, 3 separate, 4 HoH, 0 none)
        mars                  = if (use_own_units) as.integer(mars) else NA_integer_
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
      filer                 = integer(0),
      mars                  = integer(0)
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
        any_of(c('STATEFIP', 'COUNTYFIP', 'PUMA')),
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
        magi, agi_wages, acs_wages_box1, premium_tier, filer, mars,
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
        # State FIPS code for state-level analysis (docs/state_level_analysis.md).
        # NA when the raw pull predates STATEFIP; state runs then fail loudly
        # at simulation init.
        statefip  = if ('STATEFIP' %in% names(acs)) first(STATEFIP) else NA_integer_,
        # IPUMS county within state (0 = not identified) for sub-state runs;
        # NA w/out COUNTYFIP -- sub-state run then fails at simulation init
        countyfip = if ('COUNTYFIP' %in% names(acs)) first(COUNTYFIP) else NA_integer_,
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
        wages, se_earnings, filer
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
        wages1, se_earnings1, filer1, wages2, se_earnings2, filer2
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
    tax_units <- acs %>%
      group_by(hh_id, tax_unit_id) %>%
      summarise(
        tax_unit_weight = mean(PERWT),
        # Own crosswalk: unit's return filing status (V10 -- married couple living
        # together may file separately -> 3, no CDCTC; two unmarried returns -> 2
        # (converter); spouse elsewhere may file jointly -> 2). No return, other
        # crosswalks: ACS marital status
        filing_status = case_when(
          any(mars %in% 1:4) ~ as.numeric(max(mars[mars %in% 1:4])),
          any(MARST == 1)    ~ 2,
          sum(AGE < 18) > 0  ~ 4,
          T                  ~ 1
        ),
        n_dep_u13 = pmin(3, sum(AGE <= 12)),
        # Family size (1 + spouse + children < 18 capped at 3), filer = unit
        # files -- built for MAGI policy median (removed 2026-12-10), kept for checks
        n_u18          = sum(AGE < 18),
        filer          = as.integer(any(coalesce(filer, 0L) == 1L)),
        # MAGI, wage parts of crosswalk AGI (unit-level, same on every member)
        magi           = first(magi),
        agi_wages      = first(agi_wages),
        acs_wages_box1 = first(acs_wages_box1),
        premium_tier   = first(premium_tier),
        .groups = 'drop'
      ) %>%
      left_join(
        reconstruct_tax_unit_agi(acs),
        by = c('hh_id', 'tax_unit_id')
      ) %>%
      # No crosswalk MAGI (IPUMS or Census units): MAGI = AGI
      mutate(magi = coalesce(magi, agi),
             n_persons = 1L + as.integer(filing_status %in% c(2, 3)) + pmin(3L, n_u18)) %>%
      select(hh_id, tax_unit_id, tax_unit_weight, filing_status, n_dep_u13, n_persons, filer,
             agi, magi, agi_wages, acs_wages_box1, premium_tier,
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
  #----------------------------------------------------------------------------

  predict_enrollment_by_employment <- function(rf_models, acs_rf) {

    #--------------------------------------------------------------------------
    # Predict ECEC enrollment probabilities for each employment counterfactual
    # (none, pt, ft). Runs trained RF models on ACS data, generating predicted
    # enrollment distributions for one-child and two-child families under each
    # primary caregiver employment state.
    #
    # Params:
    #   - rf_models (list): Trained ranger RF models, nested by family type
    #     and parent count (e.g. rf_models$one_child[['1']])
    #   - acs_rf (list): ACS prediction data prepared by prepare_data_for_rf(),
    #     nested by family type and parent count
    #
    # Returns: (list) With elements 'one_child' (df with p_enrollment.none,
    #   p_enrollment.pt, p_enrollment.ft) and 'two_child' (df with p_joint.none,
    #   p_joint.pt, p_joint.ft) in wide format
    #--------------------------------------------------------------------------

    employment_states <- c('none', 'pt', 'ft')
    parent_keys <- c('1', '2')

    # One-child families: predict for each employment state
    one_child_by_emp <- map(employment_states, function(emp_state) {

      map_dfr(parent_keys, function(parent_count) {
        model <- rf_models$one_child[[parent_count]]
        data  <- acs_rf$one_child[[parent_count]]

        if (is.null(model) || is.null(data) || nrow(data) == 0) {
          return(tibble())
        }

        data_cf <- data %>%
          mutate(employment_choice_pc = factor(emp_state, levels = c('none', 'pt', 'ft')))
        predictions <- predict(model, data = data_cf)$predictions

        as.data.frame(predictions) %>%
          tibble() %>%
          bind_cols(data %>% select(hh_id, parent_unit_id, child_id)) %>%
          pivot_longer(
            cols      = -c(hh_id, parent_unit_id, child_id),
            names_to  = 'ecec_class',
            values_to = 'p_enrollment'
          ) %>%
          separate(
            ecec_class,
            into  = c('ecec_choice', 'ecec_hours_choice'),
            sep   = '_(?=[^_]+$)',
            extra = 'merge',
            fill  = 'right'
          )
      })
    }) %>%
      set_names(employment_states)

    # Combine into wide format: p_enrollment.none, p_enrollment.pt, p_enrollment.ft
    one_child_join_keys <- c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')
    one_child_wide <- map(employment_states, function(s) {
      one_child_by_emp[[s]] %>% rename(!!paste0('p_enrollment.', s) := p_enrollment)
    }) %>% reduce(left_join, by = one_child_join_keys)

    # -- Assertion: reduce/join didn't duplicate rows ----
    # Each (hh_id, parent_unit_id, child_id, ecec_choice, ecec_hours_choice)
    # should appear exactly once. If the join keys don't uniquely identify
    # rows in each employment state's predictions, reduce(left_join) will
    # silently multiply rows.
    n_expected <- nrow(one_child_by_emp[['none']])
    stopifnot(nrow(one_child_wide) == n_expected)

    # Two-child families: predict joint for each employment state
    two_child_by_emp <- map(employment_states, function(emp_state) {

      map_dfr(parent_keys, function(parent_count) {
        model <- rf_models$two_child[[parent_count]]
        data  <- acs_rf$two_child[[parent_count]]

        if (is.null(model) || is.null(data) || nrow(data) == 0) {
          return(tibble())
        }

        data_cf <- data %>%
          mutate(employment_choice_pc = factor(emp_state, levels = c('none', 'pt', 'ft')))
        predictions <- predict(model, data = data_cf)$predictions

        as.data.frame(predictions) %>%
          tibble() %>%
          bind_cols(data %>% select(hh_id, parent_unit_id, child_id_1, child_id_2)) %>%
          pivot_longer(
            cols     = -c(hh_id, parent_unit_id, child_id_1, child_id_2),
            names_to = 'joint_class',
            values_to = 'p_joint'
          ) %>%
          separate(joint_class,  into = c('ecec_class_1', 'ecec_class_2'),         sep = '__', extra = 'merge', fill = 'right') %>%
          separate(ecec_class_1, into = c('ecec_choice_1', 'ecec_hours_choice_1'), sep = '_(?=[^_]+$)', extra = 'merge', fill = 'right') %>%
          separate(ecec_class_2, into = c('ecec_choice_2', 'ecec_hours_choice_2'), sep = '_(?=[^_]+$)', extra = 'merge', fill = 'right')
      })
    }) %>%
      set_names(employment_states)

    # Combine into wide format: p_joint.none, p_joint.pt, p_joint.ft
    two_child_join_keys <- c('hh_id', 'parent_unit_id', 'child_id_1', 'child_id_2',
                             'ecec_choice_1', 'ecec_hours_choice_1', 'ecec_choice_2', 'ecec_hours_choice_2')
    two_child_wide <- map(employment_states, function(s) {
      two_child_by_emp[[s]] %>% rename(!!paste0('p_joint.', s) := p_joint)
    }) %>% reduce(left_join, by = two_child_join_keys)

    # -- Assertion: two-child reduce/join didn't duplicate rows ----
    n_expected_2c <- nrow(two_child_by_emp[['none']])
    stopifnot(nrow(two_child_wide) == n_expected_2c)

    list(
      one_child = one_child_wide,
      two_child = two_child_wide
    )
  }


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


  ecec_result <- {

    set.seed(random_seed_base + 1)

    # Income ranked nationally (income_rank.R).
    # ACS statefip needed for state RPP (national_rpp, income_rank.R)
    acs_no_state <- processed_acs_2019$children %>%
      filter(age < 5) %>%
      distinct(hh_id) %>%
      left_join(processed_acs_2019$households %>% select(hh_id, any_of('statefip')), by = 'hh_id')
    if (get_income_rank_scheme() != 'national' &&
        (!'statefip' %in% names(acs_no_state) || anyNA(acs_no_state$statefip))) {
      n_miss <- if ('statefip' %in% names(acs_no_state)) sum(is.na(acs_no_state$statefip)) else nrow(acs_no_state)
      stop('Care-choice income ranks: ', n_miss, ' ACS households w/ children under 5 lack statefip. ',
           'Check households table statefip (1b_acs_processing.R) -- raw ACS pull needs STATEFIP.')
    }

    # Rank inputs per scheme (income_rank.R): local household copies w/ income
    # to rank (RPP-deflated under national_rpp) + rank_group. income only
    # feeds income_pctile -- copies never leave this block
    rank_hh <- function(households, source) {
      ri <- income_rank_inputs(households$income, households$region,
                               if (source == 'acs') households$statefip else NULL, source)
      households %>% mutate(income = ri$income, rank_group = ri$group)
    }
    nsece_rank_hh <- rank_hh(processed_nsece_hh$households, 'nsece')
    acs_rank_hh   <- rank_hh(processed_acs_2019$households, 'acs')
    cat('  Care-choice income ranks: scheme', get_income_rank_scheme(), '\n')

    # Prepare NSECE data for RF training
    nsece_income_pctiles <- compute_income_pctiles(
      processed_nsece_hh$children, nsece_rank_hh, 'rank_group'
    )
    nsece_hh_rf <- prepare_data_for_rf(
      children         = processed_nsece_hh$children,
      parent_units     = processed_nsece_hh$parent_units,
      households       = nsece_rank_hh,
      household_members = processed_nsece_hh$household_members,
      enrollment       = processed_nsece_hh$enrollment,
      income_pctiles   = nsece_income_pctiles,
      income_group_col = 'rank_group',
      source_label     = 'NSECE',
      is_nsece         = TRUE
    )

    # Prepare ACS data for RF prediction
    acs_income_pctiles <- compute_income_pctiles(
      processed_acs_2019$children, acs_rank_hh, 'rank_group'
    )
    acs_rf <- prepare_data_for_rf(
      children         = processed_acs_2019$children,
      parent_units     = processed_acs_2019$parent_units,
      households       = acs_rank_hh,
      household_members = processed_acs_2019$household_members,
      enrollment       = NULL,
      income_pctiles   = acs_income_pctiles,
      income_group_col = 'rank_group',
      source_label     = 'ACS',
      is_nsece         = FALSE
    )

    # Train ECEC RF models
    rf_models <- {

      # Feature sets include 'region' (Census region: 1=NE, 2=MW, 3=S, 4=W),
      # No community urban density feature (removed 2026-10-14:
      # importance ~0, dropping it changes nothing)
      # employment_choice_pc captures primary caregiver employment status (none/pt/ft)
      # Two-parent models use caregiver and partner ages, not parent 1 and 2
      feature_sets <- list(
        one_child = list(
          `1` = c('age', 'male', 'income_pctile', 'n_members', 'gp', 'region', 'p.age1', 'p.male1', 'employment_choice_pc'),
          `2` = c('age', 'male', 'income_pctile', 'n_members', 'gp', 'region', 'p.age_pc', 'p.age_partner', 'employment_choice_pc')
        ),
        two_child = list(
          `1` = c('age_1', 'age_2', 'male_1', 'male_2', 'income_pctile', 'n_members', 'gp', 'region', 'p.age1', 'p.male1', 'employment_choice_pc', 'is_3plus'),
          `2` = c('age_1', 'age_2', 'male_1', 'male_2', 'income_pctile', 'n_members', 'gp', 'region', 'p.age_pc', 'p.age_partner', 'employment_choice_pc', 'is_3plus')
        )
      )

      imap(nsece_hh_rf, function(family_data, family_name) {
        imap(family_data, function(df, parent_count) {
          if (is.null(df) || nrow(df) == 0) {
            return(NULL)
          }

          features <- feature_sets[[family_name]][[parent_count]]
          train_raw <- df %>%
            select(model_weight, ecec_class, all_of(features))

          if (nrow(train_raw) == 0) {
            return(NULL)
          }

          sample_size  <- 50000
          replace_flag <- nrow(train_raw) < sample_size

          train_df <- train_raw %>%
            sample_n(
              size    = sample_size,
              weight  = model_weight,
              replace = replace_flag
            ) %>%
            mutate(ecec_class = factor(ecec_class))

          rf <- ranger(
            formula        = ecec_class ~ .,
            data           = train_df[, c('ecec_class', features)],
            num.trees      = 500,
            # Published settings -- tuned (mtry sqrt, min node 4000-8000)
            # smoothed choice probabilities, raised response to large price
            # cuts -- reverted (Anna, 2026-12-09)
            min.node.size  = 10,
            mtry           = length(features),
            importance      = 'impurity',
            probability    = TRUE,
            verbose        = FALSE
          )

          # Save RF report
          {
            rf_report_path <- file.path(
              estimation_info$paths$output,
              'models',
              sprintf('ecec_rf_%s_p%s.txt', family_name, parent_count)
            )
            out <- capture.output({
              cat('RANGER MODEL (printed):\n')
              print(rf)
              cat('\nTOP VARIABLE IMPORTANCE:\n')
              if (!is.null(rf$variable.importance)) {
                imp <- sort(rf$variable.importance, decreasing = TRUE)
                print(head(imp, 15))
              } else {
                cat('(not available)\n')
              }
            })
            writeLines(out, con = rf_report_path)
          }

          rf
        })
      })
    }

    # Fit ECEC probabilities from RF predictions
    fit_ecec_probabilities <- function(acs_rf, acs_rank_hh, acs_income_pctiles, acs_children) {

      #------------------------------------------------------------------------
      # Care-choice probabilities (p0 inputs) from trained forests: one-child,
      # two-child joint + marginals, extra children of 3+ families (one-child
      # forest). Run once nationally, once per sub-state geography on own rank
      # inputs (substate_rank_inputs(), income_rank.R).
      #
      # Params:
      #   - acs_rf (list): prepare_data_for_rf() output for acs_children
      #   - acs_rank_hh (df): households w/ rank income + rank_group
      #   - acs_income_pctiles (list): cutpoints by rank_group
      #   - acs_children (df): ACS children to predict (all, or geo's)
      #
      # Returns: (list) enrollment (marginals per child), enrollment_joint
      #   (two-child joint)
      #------------------------------------------------------------------------

      parent_keys <- c('1', '2')
      employment_states <- c('none', 'pt', 'ft')

      # Get counterfactual predictions for all employment states
      cf_predictions <- predict_enrollment_by_employment(rf_models, acs_rf)

      one_child_wide <- cf_predictions$one_child
      two_child_wide <- cf_predictions$two_child

      # Get marginal probabilities from joint for two-child families
      two_child_marginals <- map(1:2, function(k) {
        two_child_wide %>%
          group_by(
            hh_id, parent_unit_id,
            child_id          = .data[[paste0('child_id_', k)]],
            ecec_choice       = .data[[paste0('ecec_choice_', k)]],
            ecec_hours_choice = .data[[paste0('ecec_hours_choice_', k)]]
          ) %>%
          summarise(
            p_enrollment.none = sum(p_joint.none),
            p_enrollment.pt   = sum(p_joint.pt),
            p_enrollment.ft   = sum(p_joint.ft),
            .groups = 'drop'
          )
      })

      imputations_wide <- bind_rows(one_child_wide, two_child_marginals[[1]], two_child_marginals[[2]])

      #------------------------------------------------------------------------
      # Generate marginal probabilities for extra children in 3+ child families
      #------------------------------------------------------------------------

      children_in_3plus <- acs_children %>%
        filter(age < 5) %>%
        group_by(hh_id, parent_unit_id) %>%
        filter(n() >= 3) %>%
        ungroup()

      if (nrow(children_in_3plus) > 0) {
        children_with_imputations <- imputations_wide %>%
          distinct(hh_id, parent_unit_id, child_id)

        extra_children <- children_in_3plus %>%
          anti_join(children_with_imputations, by = c('hh_id', 'parent_unit_id', 'child_id'))

        if (nrow(extra_children) > 0) {
          # Reuse ACS income percentiles computed above
          extra_children_features <- extra_children %>%
            select(hh_id, child_id, parent_unit_id, child_weight, age, male) %>%
            left_join(
              processed_acs_2019$parent_units %>%
                select(
                  hh_id, parent_unit_id, p.hhm_id1 = hhm_id1, p.hhm_id2 = hhm_id2,
                  p.male1 = male1, p.male2 = male2, p.age1 = age1, p.age2 = age2,
                  p.hours1 = hours1, p.hours2 = hours2
                ),
              by = c('hh_id', 'parent_unit_id')
            ) %>%
            left_join(
              acs_rank_hh %>%
                select(hh_id, income, n_members, region, gp, rank_group),
              by = 'hh_id'
            ) %>%
            mutate(
              # Rank per scheme, as prepare_data_for_rf()
              income_pctile = assign_income_pctile_grouped(income, rank_group, acs_income_pctiles),
              primary_caregiver = get_primary_caregiver(p.hhm_id2, p.male1, p.male2, p.hours1, p.hours2),
              hours_pc = if_else(primary_caregiver == 1L, p.hours1, p.hours2),
              employment_choice_pc = derive_employment_choice(hours_pc),
              p.age_pc      = if_else(primary_caregiver == 1L, p.age1, p.age2),
              p.age_partner = if_else(primary_caregiver == 1L, p.age2, p.age1),
              region = factor(region)
            ) %>%
            select(-income, -hours_pc, -primary_caregiver, -rank_group)

          # Run one-child RF model for each employment state
          extra_child_by_emp <- map(employment_states, function(emp_state) {
            map_dfr(parent_keys, function(parent_count) {
              model <- rf_models$one_child[[parent_count]]

              if (parent_count == '1') {
                data <- extra_children_features %>%
                  filter(!is.na(parent_unit_id), is.na(p.hhm_id2),
                         !is.na(p.male1), !is.na(p.age1), !is.na(region))
              } else {
                data <- extra_children_features %>%
                  filter(!is.na(parent_unit_id), !is.na(p.hhm_id2),
                         !is.na(p.male1), !is.na(p.age1), !is.na(p.age2), !is.na(region))
              }

              if (is.null(model) || nrow(data) == 0) {
                return(tibble())
              }

              data_cf <- data %>%
                mutate(employment_choice_pc = factor(emp_state, levels = c('none', 'pt', 'ft')))
              predictions <- predict(model, data = data_cf)$predictions

              as.data.frame(predictions) %>%
                tibble() %>%
                bind_cols(data %>% select(hh_id, parent_unit_id, child_id)) %>%
                pivot_longer(
                  cols      = -c(hh_id, parent_unit_id, child_id),
                  names_to  = 'ecec_class',
                  values_to = 'p_enrollment'
                ) %>%
                separate(
                  ecec_class,
                  into  = c('ecec_choice', 'ecec_hours_choice'),
                  sep   = '_(?=[^_]+$)',
                  extra = 'merge',
                  fill  = 'right'
                )
            })
          }) %>%
            set_names(employment_states)

          # Combine into wide format
          extra_child_wide <- extra_child_by_emp$none %>%
            rename(p_enrollment.none = p_enrollment) %>%
            left_join(
              extra_child_by_emp$pt %>% rename(p_enrollment.pt = p_enrollment),
              by = c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')
            ) %>%
            left_join(
              extra_child_by_emp$ft %>% rename(p_enrollment.ft = p_enrollment),
              by = c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')
            )

          imputations_wide <- bind_rows(imputations_wide, extra_child_wide)
        }
      }

      # Caregiver units (caregiver_unit = 1): care from no-parent care distribution
      # by caregiver work (observed hours > 0 -- caregiver's work held at
      # observed), same in every employment state. Replaces forest
      # predictions (see no_parent_care_dist). Two-child joint ties siblings'
      # care at sibling_tie_rate: (1 - rho) s(a) s(b) + rho 1[a = b] s(a).
      cg_units <- processed_acs_2019$parent_units %>%
        filter(caregiver_unit %in% 1L) %>%
        distinct(hh_id, parent_unit_id, .keep_all = TRUE) %>%
        transmute(hh_id, parent_unit_id,
                  cg_works = as.integer(derive_employment_choice(hours1) != 'none'))
      if (nrow(cg_units) > 0) {
        key   <- c('hh_id', 'parent_unit_id')
        sh    <- no_parent_care_dist %>%
          mutate(ecec_choice = as.character(ecec_choice), ecec_hours_choice = as.character(ecec_hours_choice))
        cg_one <- imputations_wide %>%
          semi_join(cg_units, by = key) %>%
          distinct(hh_id, parent_unit_id, child_id) %>%
          inner_join(cg_units, by = key) %>%
          inner_join(sh, by = 'cg_works', relationship = 'many-to-many') %>%
          transmute(hh_id, parent_unit_id, child_id, ecec_choice, ecec_hours_choice,
                    p_enrollment.none = share, p_enrollment.pt = share, p_enrollment.ft = share)
        imputations_wide <- imputations_wide %>%
          anti_join(cg_units, by = key) %>%
          bind_rows(cg_one)

        pairs <- two_child_wide %>%
          semi_join(cg_units, by = key) %>%
          distinct(hh_id, parent_unit_id, child_id_1, child_id_2)
        if (nrow(pairs) > 0) {
          sh_k <- function(k) sh %>% rename_with(~ paste0(.x, '_', k), -cg_works)
          cg_two <- pairs %>%
            inner_join(cg_units, by = key) %>%
            inner_join(sh_k(1), by = 'cg_works', relationship = 'many-to-many') %>%
            inner_join(sh_k(2), by = 'cg_works', relationship = 'many-to-many') %>%
            mutate(same = ecec_choice_1 == ecec_choice_2 & ecec_hours_choice_1 == ecec_hours_choice_2,
                   p    = (1 - sibling_tie_rate) * share_1 * share_2 + sibling_tie_rate * same * share_1) %>%
            transmute(hh_id, parent_unit_id, child_id_1, child_id_2,
                      ecec_choice_1, ecec_hours_choice_1, ecec_choice_2, ecec_hours_choice_2,
                      p_joint.none = p, p_joint.pt = p, p_joint.ft = p)
          two_child_wide <- two_child_wide %>%
            anti_join(cg_units, by = key) %>%
            bind_rows(cg_two)
        }
        cat('  Caregiver units:', nrow(cg_units), '| caregiver works:', sum(cg_units$cg_works),
            '| children under 5 given no-parent care distribution:',
            n_distinct(paste(cg_one$hh_id, cg_one$child_id)), '\n')
      }

      # Determine who is in the universe
      valid_children <- imputations_wide %>%
        distinct(hh_id, parent_unit_id, child_id)

      # Fit values for universe (marginal probabilities per child)
      enrollment <- acs_children %>%
        filter(age < 5) %>%
        semi_join(valid_children, by = c('hh_id', 'parent_unit_id', 'child_id')) %>%
        expand_grid(
          imputations_wide %>%
            distinct(ecec_choice, ecec_hours_choice)
        ) %>%
        left_join(imputations_wide, by = c('hh_id', 'parent_unit_id', 'child_id', 'ecec_choice', 'ecec_hours_choice')) %>%
        mutate(
          p_enrollment.none = replace_na(p_enrollment.none, 0),
          p_enrollment.pt = replace_na(p_enrollment.pt, 0),
          p_enrollment.ft = replace_na(p_enrollment.ft, 0)
        ) %>%
        select(-tax_unit_id, -tax_unit_id_legacy, -age, -male)

      # -- Assertions: RF imputation integrity ----

      # Enrollment probabilities across care types must sum to ~1 for each
      # (child x employment state). If the RF is miscalibrated or the pivot
      # lost categories, they won't sum correctly.
      prob_sums <- enrollment %>%
        group_by(hh_id, parent_unit_id, child_id) %>%
        summarise(
          sum_none = sum(p_enrollment.none),
          sum_pt = sum(p_enrollment.pt),
          sum_ft = sum(p_enrollment.ft),
          .groups = 'drop'
        )
      stopifnot(all(abs(prob_sums$sum_none - 1.0) < 0.01))
      stopifnot(all(abs(prob_sums$sum_pt - 1.0) < 0.01))
      stopifnot(all(abs(prob_sums$sum_ft - 1.0) < 0.01))

      # Enrollment probabilities should vary across children (if all children
      # get the same distribution, the RF features aren't differentiating)
      if (nrow(prob_sums) > 1) {
        spot_check <- enrollment %>%
          filter(ecec_choice == 'Parent Only', ecec_hours_choice == 'none')
        if (nrow(spot_check) > 1) {
          stopifnot(sd(spot_check$p_enrollment.none) > 0)
        }
      }

      list(
        enrollment = enrollment,
        enrollment_joint = two_child_wide
      )
    }

    # National p0 -- every use but sub-state geography's own run
    ecec_national <- fit_ecec_probabilities(acs_rf, acs_rank_hh, acs_income_pctiles,
                                            processed_acs_2019$children)

    # Sub-state p0 (NYC ranked twice, income_rank.R): geo's households on own
    # rank inputs, same forests, national cutpoints. Own seed, RNG restored after --
    # national outputs, later draws unchanged. Written as
    # acs_enrollment[_joint]_2019_<geo>.csv (calibration ->
    # compute_substate_alpha.R)
    ecec_national$substate <- list()
    for (geo in names(SUBSTATE_GEOGRAPHIES)) {
      geo_hh_ids <- tryCatch(
        select_geo_hh_ids(processed_acs_2019$households, geo,
                          SUBSTATE_GEOGRAPHIES[[geo]]$statefip),
        error = function(e) {
          cat('  Sub-state p0 ', geo, ' skipped -- ', conditionMessage(e), '\n', sep = '')
          NULL
        }
      )
      if (is.null(geo_hh_ids)) next
      hh <- processed_acs_2019$households
      in_geo <- hh$hh_id %in% geo_hh_ids
      si <- substate_rank_inputs(hh$income, hh$region, hh$statefip, in_geo, geo)
      if (is.null(si)) next

      ecec_national$substate[[geo]] <- with_rng_preserved({
        set.seed(random_seed_base + 11)
        geo_children <- processed_acs_2019$children %>% filter(hh_id %in% geo_hh_ids)
        geo_rank_hh <- hh[in_geo, ] %>%
          mutate(income = si$eval_income[in_geo], rank_group = si$group[in_geo])
        geo_rf <- prepare_data_for_rf(
          children          = geo_children,
          parent_units      = processed_acs_2019$parent_units %>% filter(hh_id %in% geo_hh_ids),
          households        = geo_rank_hh,
          household_members = processed_acs_2019$household_members %>% filter(hh_id %in% geo_hh_ids),
          enrollment        = NULL,
          income_pctiles    = acs_income_pctiles,
          income_group_col  = 'rank_group',
          source_label      = paste('ACS', geo),
          is_nsece          = FALSE
        )
        fit_ecec_probabilities(geo_rf, geo_rank_hh, acs_income_pctiles, geo_children)
      })
      cat('  Sub-state p0 ', geo, ': ',
          n_distinct(ecec_national$substate[[geo]]$enrollment$child_id,
                     ecec_national$substate[[geo]]$enrollment$hh_id),
          ' children on own income ranks\n', sep = '')
    }

    ecec_national
  }

  #-------------------------------------------
  # ECEC imputation report
  #-------------------------------------------
  {

    # NSECE distribution
    nsece_enr <- processed_nsece_hh$enrollment
    nsece_children <- processed_nsece_hh$children %>%
      filter(age < 5) %>%
      left_join(
        nsece_enr %>%
          select(hh_id, child_id, ecec_choice, ecec_hours_choice),
        by = c('hh_id', 'child_id')
      ) %>%
      filter(!is.na(ecec_choice), !is.na(ecec_hours_choice))

    total_nsece_weight <- sum(nsece_children$child_weight)

    nsece_distribution <- nsece_children %>%
      count(ecec_choice, ecec_hours_choice, wt = child_weight, name = 'weighted_children') %>%
      mutate(mean_y = weighted_children / total_nsece_weight) %>%
      select(ecec_choice, ecec_hours_choice, mean_y)

    # ACS distribution (using observed employment state probabilities)
    acs_child_weights <- ecec_result$enrollment %>%
      distinct(hh_id, parent_unit_id, child_id, child_weight)

    total_acs_weight <- sum(acs_child_weights$child_weight)

    acs_emp_state <- processed_acs_2019$parent_units %>%
      distinct(hh_id, parent_unit_id, hhm_id2, male1, male2, hours1, hours2) %>%
      mutate(
        primary_caregiver = get_primary_caregiver(hhm_id2, male1, male2, hours1, hours2),
        hours_pc = if_else(primary_caregiver == 1L, hours1, hours2),
        emp_state = case_when(
          is.na(hours_pc) | hours_pc == 0 ~ 'none',
          hours_pc < 35                   ~ 'pt',
          TRUE                            ~ 'ft'
        )
      ) %>%
      select(hh_id, parent_unit_id, emp_state)

    acs_distribution <- ecec_result$enrollment %>%
      left_join(acs_emp_state, by = c('hh_id', 'parent_unit_id')) %>%
      mutate(
        emp_state = replace_na(emp_state, 'none'),
        p_enrollment_obs = case_when(
          emp_state == 'none' ~ p_enrollment.none,
          emp_state == 'pt'   ~ p_enrollment.pt,
          emp_state == 'ft'   ~ p_enrollment.ft,
          TRUE                ~ p_enrollment.none
        )
      ) %>%
      group_by(ecec_choice, ecec_hours_choice) %>%
      summarise(predicted_weight = sum(child_weight * p_enrollment_obs), .groups = 'drop') %>%
      mutate(mean_yhat = predicted_weight / total_acs_weight) %>%
      select(ecec_choice, ecec_hours_choice, mean_yhat)

    # Comparison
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


    # Distribution by parent count
    nsece_by_parent_count <- nsece_children %>%
      left_join(
        processed_nsece_hh$parent_units %>%
          select(hh_id, parent_unit_id, n_parents = hhm_id2) %>%
          mutate(n_parents = if_else(is.na(n_parents), 1, 2)),
        by = c('hh_id', 'parent_unit_id')
      ) %>%
      filter(!is.na(n_parents), n_parents %in% c(1, 2))

    # NSECE distributions by parent count
    choice_by_parents <- compute_distribution_by_parents(
      nsece_by_parent_count, 'ecec_choice', expr(child_weight)
    ) %>% mutate(category = 'Child care type', .before = 1)

    hours_by_parents <- compute_distribution_by_parents(
      nsece_by_parent_count, 'ecec_hours_choice', expr(child_weight)
    ) %>% mutate(category = 'Child care hours', .before = 1)

    # ACS distributions by parent count
    acs_by_parent_count <- ecec_result$enrollment %>%
      left_join(acs_emp_state, by = c('hh_id', 'parent_unit_id')) %>%
      mutate(
        emp_state = replace_na(emp_state, 'none'),
        p_enrollment_obs = case_when(
          emp_state == 'none' ~ p_enrollment.none,
          emp_state == 'pt'   ~ p_enrollment.pt,
          emp_state == 'ft'   ~ p_enrollment.ft,
          TRUE                ~ p_enrollment.none
        )
      ) %>%
      left_join(
        processed_acs_2019$parent_units %>%
          select(hh_id, parent_unit_id, n_parents = hhm_id2) %>%
          mutate(n_parents = if_else(is.na(n_parents), 1, 2)),
        by = c('hh_id', 'parent_unit_id')
      ) %>%
      filter(!is.na(n_parents), n_parents %in% c(1, 2))

    acs_choice_by_parents <- compute_distribution_by_parents(
      acs_by_parent_count, 'ecec_choice', expr(child_weight * p_enrollment_obs), prefix = 'acs_'
    ) %>% mutate(category = 'Child care type', .before = 1)

    acs_hours_by_parents <- compute_distribution_by_parents(
      acs_by_parent_count, 'ecec_hours_choice', expr(child_weight * p_enrollment_obs), prefix = 'acs_'
    ) %>% mutate(category = 'Child care hours', .before = 1)

    # Combine NSECE and ACS data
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
        # self-employment, filer status, co-filing partner's gross wages,
        # caregiver's tax unit (unit whose AGI moves w/ caregiver's work)
        wages_pc       = pmax(coalesce(if_else(primary_caregiver == 1, wages1, wages2), 0), 0),
        se_pc          = coalesce(if_else(primary_caregiver == 1, se_earnings1, se_earnings2), 0),
        filer_pc       = if_else(primary_caregiver == 1, filer1, filer2),
        same_tu        = !is.na(tax_unit_id2) & tax_unit_id1 == tax_unit_id2,
        wages_partner  = if_else(same_tu & coalesce(if_else(primary_caregiver == 1, filer2, filer1), 0L) == 1L,
                                 pmax(coalesce(if_else(primary_caregiver == 1, wages2, wages1), 0), 0), 0),
        tax_unit_id_pc = if_else(primary_caregiver == 1 | is.na(tax_unit_id2) | same_tu, tax_unit_id1, tax_unit_id2)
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
        # other work choice keeps forest. CPS ASEC linked-year test (acc1210,
        # 2026-12-10): next-year earnings MAE $23.7k vs forest $31.7k, bias
        # +$3.4k vs +$12.6k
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
    # counterfactual only; pt, ft counterfactuals take per-unit forest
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

    # Per-unit hours, weeks under pt, ft -- forests (seed offset 1213 -- 1a uses 1208-1212)
    caregiver_base <- fill_cf_hours_weeks(
      caregiver_base,
      households = processed_acs_2019$households,
      children   = processed_acs_2019$children,
      seed       = random_seed_base + 1213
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
          select(hh_id, tax_unit_id_pc = tax_unit_id, agi_wages, acs_wages_box1, premium_tier),
        by = c('hh_id', 'tax_unit_id_pc')
      ) %>%
      # Every caregiver's unit carries crosswalk wage parts (crosswalk required,
      # all persons matched, no NAs) -- missing one means a broken join, not a
      # case to fill with gross change
      { if (anyNA(.$agi_wages) || anyNA(.$acs_wages_box1) || anyNA(.$premium_tier))
          stop(sum(is.na(.$agi_wages)), ' caregiver record(s) lack crosswalk wage parts (agi_wages, ',
               'acs_wages_box1, premium_tier) after the tax-unit join. Check that tax_unit_id_pc ',
               'matches tax_units$tax_unit_id and that the crosswalk has no missing values.')
        . } %>%
      mutate(
        p_employment = as.integer(employment_choice == employment_choice_observed),

        # Observed choice keeps own hours, weeks; pt, ft not made -> own past
        # hours, weeks if choice matches them (own_past_cls), else unit's
        # forest prediction; 'none' not made -> state mean (as before)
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
        -wages_pc, -se_pc, -filer_pc, -same_tu, -wages_partner, -tax_unit_id_pc,
        -agi_wages, -acs_wages_box1, -premium_tier, -wage_share, -wages_choice, -se_choice,
        -wages1, -se_earnings1, -filer1, -wages2, -se_earnings2, -filer2
      ) %>%
      relocate(employment_choice, .after = tax_unit_id2)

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

  # Preserve observed employment choice before RF replacement
  observed_emp_lookup <- processed_acs_2019$parent_units %>%
    filter(p_employment == 1) %>%
    select(hh_id, parent_unit_id, employment_observed = employment_choice)

  processed_acs_2019$parent_units <- processed_acs_2019$parent_units %>%
    left_join(observed_emp_lookup, by = c('hh_id', 'parent_unit_id'))

  #-------------------------------------------
  # Employment probability RF
  #-------------------------------------------

  employment_rf <- {

    # Parents only -- caregiver units' work held at observed
    train_data <- processed_acs_2019$parent_units %>%
      filter(p_employment == 1, !(caregiver_unit %in% 1L)) %>%
      mutate(
        emp_observed = factor(employment_choice, levels = c('none', 'pt', 'ft')),
        per_weight_pc = if_else(primary_caregiver == 1, per_weight1, per_weight2)
      ) %>%
      extract_pc_features() %>%
      select(
        emp_observed, per_weight_pc,
        pc_age, pc_educ, pc_married, pc_race, pc_hispanic, pc_hourly_earnings,
        partner_earnings, partner_hours, n_children, has_partner, pc_male
      ) %>%
      filter(complete.cases(.))

    required_vars <- c(
      'pc_age', 'pc_educ', 'pc_married', 'pc_race', 'pc_hispanic',
      'pc_hourly_earnings', 'partner_earnings', 'partner_hours',
      'n_children', 'has_partner', 'pc_male'
    )
    missing_vars <- setdiff(required_vars, names(train_data))
    if (length(missing_vars) > 0) {
      stop('train_employment_rf: missing required predictors: ',
           paste(missing_vars, collapse = ', '))
    }

    ranger(
      emp_observed ~ pc_age + pc_educ + pc_married + pc_race + pc_hispanic +
        pc_hourly_earnings + partner_earnings + partner_hours + n_children + has_partner + pc_male,
      data = train_data,
      num.trees = 500,
      probability = TRUE,
      case.weights = train_data$per_weight_pc,
      importance = 'impurity',
      seed = 42
    )
  }

  # Predict employment probabilities
  emp_probs <- {

    pred_data <- processed_acs_2019$parent_units %>%
      group_by(hh_id, parent_unit_id) %>%
      slice_max(order_by = coalesce(p_employment, -Inf), n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      extract_pc_features()

    # Handle missing values - use median imputation for prediction
    pred_data <- pred_data %>%
      mutate(
        pc_age = replace_na(pc_age, median(pc_age, na.rm = TRUE)),
        pc_educ = replace_na(pc_educ, median(pc_educ, na.rm = TRUE)),
        pc_married = replace_na(pc_married, 0),
        pc_race = replace_na(pc_race, 1),
        pc_hispanic = replace_na(pc_hispanic, 0),
        pc_hourly_earnings = replace_na(pc_hourly_earnings, median(pc_hourly_earnings, na.rm = TRUE)),
        partner_earnings = replace_na(partner_earnings, 0),
        partner_hours = replace_na(partner_hours, 0),
        n_children = replace_na(n_children, 1),
        has_partner = replace_na(has_partner, 0),
        pc_male = replace_na(pc_male, 0)
      )

    required_vars <- employment_rf$forest$independent.variable.names
    missing_vars <- setdiff(required_vars, names(pred_data))
    if (length(missing_vars) > 0) {
      stop('predict_employment_probs: missing required predictors: ',
           paste(missing_vars, collapse = ', '))
    }

    preds <- predict(employment_rf, data = pred_data, type = 'response')
    prob_matrix <- preds$predictions

    pred_data %>%
      select(hh_id, parent_unit_id) %>%
      mutate(
        p_emp.none = prob_matrix[, 'none'],
        p_emp.pt = prob_matrix[, 'pt'],
        p_emp.ft = prob_matrix[, 'ft']
      )
  }

  # Replace p_employment with RF probabilities; caregiver units keep
  # observed state (probability 1), like fathers' work
  processed_acs_2019$parent_units <- processed_acs_2019$parent_units %>%
    left_join(emp_probs, by = c('hh_id', 'parent_unit_id')) %>%
    mutate(
      p_employment = case_when(
        caregiver_unit %in% 1L      ~ as.numeric(employment_choice == employment_observed),
        employment_choice == 'none' ~ p_emp.none,
        employment_choice == 'pt' ~ p_emp.pt,
        employment_choice == 'ft' ~ p_emp.ft
      )
    ) %>%
    select(-p_emp.none, -p_emp.pt, -p_emp.ft)

  processed_acs_2019$employment_rf <- employment_rf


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

  c('households', 'household_members', 'parent_units', 'children', 'tax_units',
    'enrollment', 'enrollment_joint', 'tax_states') %>%
    walk(
      .f = function(table_name) {
        estimation_info$paths$data %>%
          file.path(paste0('acs_', table_name, '_', acs_year, '.csv')) %>%
          fwrite(processed_acs_2019[[table_name]], file = ., na = 'NA')
      }
    )

  # Sub-state p0 on own income ranks (NYC) -- compute_substate_alpha.R reads
  for (geo in names(ecec_result$substate)) {
    for (table_name in c('enrollment', 'enrollment_joint')) {
      out_f <- file.path(estimation_info$paths$data,
                         paste0('acs_', table_name, '_2019_', geo, '.csv'))
      fwrite(ecec_result$substate[[geo]][[table_name]], file = out_f, na = 'NA')
    }
    cat('  Wrote sub-state p0 for', geo, '\n')
  }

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

  # Setting this stage ran under (2a, 3a check it; urban_density.R)
  write_urban_density_marker(estimation_info$paths$data, '1b')

  cat('ACS data processing complete!\n')
}



build_tax_states <- function(work_states, ref_wages, ref_se, acs_year) {

  #----------------------------------------------------------------------------
  # Caregiver's earnings under each work choice, in the form the tax-shell
  # build (src/tax_shells/) reads. One row per parent unit and work state:
  # none, pt, ft, plus pt_101 and ft_101 (the same state with caregiver wages
  # and self-employment 1% higher, for the calibration's wage elasticities).
  # box1_* are unit Box 1 wages (caregiver plus co-filing partner) in
  # calendar-year dollars, the concept Affordability-Index returns hold.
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
      filer_pc, tax_unit_id1, tax_unit_id2, tax_unit_id_pc, premium_tier,
      emp_state = employment_choice, employment_observed,
      wages_partner, wages_obs = wages_pc, se_obs = se_pc,
      se_partner    = if_else(same_tu, coalesce(if_else(primary_caregiver == 1, se_earnings2, se_earnings1), 0), 0),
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
