# 1a_nsece_processing.R
#
# NSECE processing: household demand data, supply parameters,
# and price heterogeneity model training. Called from main.R.


run_nsece_processing <- function(nsece_year = 2019, use_labor_cost_multipliers = TRUE) {

  #----------------------------------------------------------------------------
  # Processes NSECE data: household demand data, supply parameters,
  # and price heterogeneity QRF models. Writes to estimation output folder.
  # The 2019 survey is the default; the 2024 survey is processed the same way
  # (see get_nsece_year_settings()). Household tables carry the survey year
  # (nsece_*_<survey year>.csv). Supply parameters are written in dollars of
  # the model base year, the ACS year paired with the survey
  # (NSECE_ACS_YEAR_PAIRS), as supply_<base year>.yaml.
  #
  # Params:
  #   - nsece_year (int): Survey year to process, 2019 (default) or 2024
  #   - use_labor_cost_multipliers (lgl): apply LABOR_COST_MULTIPLIERS to unit
  #       labor costs, both survey years. Default TRUE.
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  use_usual_week <- TRUE  # usual-week care concept, both years (Anna, 2026-11-24)

  # Get estimation data info
  estimation_info <- get_estimation_info()

  # File names, the low/high center price cut, and code harmonization for
  # the chosen survey year
  nsece_settings <- get_nsece_year_settings(nsece_year)

  # Model base year: the ACS year paired with this survey (2019 -> 2019,
  # 2024 -> 2024). Supply-side dollar values are written in base-year dollars;
  # with equal years the conversion factors are 1.
  base_year <- unname(NSECE_ACS_YEAR_PAIRS[as.character(nsece_year)])
  dollar_conversion <- get_nsece_dollar_conversion(
    nsece_year, base_year, estimation_info$paths$`Macro-Projections`
  )
  if (nsece_year != base_year) {
    cat('NSECE', nsece_year, 'dollars will be converted to', base_year, 'dollars:',
        'wages divided by', round(dollar_conversion$wage_factor, 4), '(hourly wage index),',
        'non-labor price residuals and the Other Paid price by', round(dollar_conversion$cpi_factor, 4), '(CPI-U)\n')
  }


  # Helper functions
  nsece_admin_classify <- function(value, miss_code = -1, admin_code = -8) {

    #--------------------------------------------------------------------------
    # Classify NSECE values as OK/MISS/ADMIN based on sign codes.
    #
    # Params:
    #   - value (dbl): NSECE variable value to classify
    #   - miss_code (int): Code indicating missing data (default -1)
    #   - admin_code (int): Code indicating administrative suppression (default -8)
    #
    # Returns: (chr) Status string ('OK', 'MISS', or 'ADMIN')
    #--------------------------------------------------------------------------

    case_when(
      value == miss_code  ~ 'MISS',
      value == admin_code ~ 'ADMIN',
      value >= 0          ~ 'OK'
    )
  }

  recode_missing_admin_to_na <- function(value, status) {

    #--------------------------------------------------------------------------
    # Recode MISS/ADMIN status values to NA.
    #
    # Params:
    #   - value (dbl): Original NSECE variable value
    #   - status (chr): Classification status from nsece_admin_classify
    #
    # Returns: (dbl) Value with MISS/ADMIN recoded to NA
    #--------------------------------------------------------------------------

    case_when(
      status %in% c('MISS', 'ADMIN') ~ NA,
      TRUE                            ~ value
    )
  }

  recode_admin_na <- function(value, miss_code = -1, admin_code = -8) {

    #--------------------------------------------------------------------------
    # Combined: classify then recode MISS/ADMIN to NA in one step.
    #
    # Params:
    #   - value (dbl): NSECE variable value to classify and recode
    #   - miss_code (int): Code indicating missing data (default -1)
    #   - admin_code (int): Code indicating administrative suppression (default -8)
    #
    # Returns: (dbl) Value with missing/admin recoded to NA
    #--------------------------------------------------------------------------

    status <- nsece_admin_classify(value, miss_code, admin_code)
    recode_missing_admin_to_na(value, status)
  }


  train_price_wedge_model <- function(df, target_col, name, spec) {

    #--------------------------------------------------------------------------
    # Trains one price-wedge model per its PRICE_WEDGE_SPECS entry.
    #
    # Params:
    #   - df (df): Input dataframe with predictor, target and weight columns
    #   - target_col (chr): Name of the target column to predict
    #   - name (chr): Display name for logging progress
    #   - spec (list): type 'qrf' (min_original_per_leaf, mtry) or 'income3'
    #
    # Returns: (ranger or wedge_cell_quantiles) Fitted model with
    #   region_levels and wedge_spec attached
    #--------------------------------------------------------------------------

    # Filter out NAs
    df <- df %>%
      filter(
        !is.na(income_pctile),
        !is.na(region),
        !is.na(n_parents),
        !is.na(child_age),
        !is.na(.data[[target_col]])
      )

    if (spec$type == 'income3') {

      # Survey-weighted quantiles (inverse of the weighted empirical CDF)
      # within income terciles; a tercile with < 20 records uses all records
      quantile_levels <- seq(0.01, 0.99, 0.01)
      wtd_q <- function(y, w) {
        o  <- order(y)
        y  <- y[o]
        cw <- cumsum(w[o]) / sum(w)
        y[pmin(findInterval(quantile_levels, cw, left.open = TRUE) + 1, length(y))]
      }
      cell <- as.integer(cut(df$income_pctile, PRICE_WEDGE_INCOME_BREAKS, include.lowest = TRUE))
      all_q <- wtd_q(df[[target_col]], df$weight)
      n_cells <- length(PRICE_WEDGE_INCOME_BREAKS) - 1
      cell_quantiles <- t(sapply(seq_len(n_cells), function(k) {
        idx <- which(cell == k)
        if (length(idx) >= 20) wtd_q(df[[target_col]][idx], df$weight[idx]) else all_q
      }))
      cat('  ', name, ': income-tercile quantiles (', paste(tabulate(cell, n_cells), collapse = '/'),
          ' providers)\n', sep = '')

      model <- structure(
        list(
          breaks          = PRICE_WEDGE_INCOME_BREAKS,
          quantile_levels = quantile_levels,
          cell_quantiles  = cell_quantiles,
          region_levels   = levels(df$region),
          wedge_spec      = spec
        ),
        class = 'wedge_cell_quantiles'
      )
      return(model)
    }

    if (spec$type != 'qrf') {
      stop('train_price_wedge_model: unknown spec type "', spec$type, '" for ', name)
    }

    sample_size  <- 50000
    replace_flag <- nrow(df) < sample_size

    # Fixed seed from model-wide base -- resample + forest no longer depend on
    # RNG draws upstream (2019 median-cut test: 2 of 747 arrangements moved
    # across cut -> +$40 bil Universal via resample noise alone; Anna,
    # 2026-12-01)
    set.seed(random_seed_base + 6)

    # Leaf size scaled so a leaf holds about min_original_per_leaf ORIGINAL
    # providers after the resample. Survey weights enter only through the
    # resample: ranger's quantile predictions ignore case.weights
    node_size <- ceiling(spec$min_original_per_leaf * sample_size / nrow(df))

    train_df <- df %>%
      sample_n(size = sample_size, weight = weight, replace = replace_flag) %>%
      rename(target = !!sym(target_col)) %>%
      select(target, income_pctile, region, n_parents, child_age)

    cat('  ', name, ': quantile forest, ~', spec$min_original_per_leaf, ' providers per leaf, mtry ',
        spec$mtry, ' (', nrow(df), ' providers)\n', sep = '')

    # Train ranger with quantreg = TRUE for quantile regression forest
    qrf <- ranger(
      formula       = target ~ income_pctile + region + n_parents + child_age,
      data          = train_df,
      num.trees     = 500,
      mtry          = spec$mtry,
      min.node.size = node_size,
      quantreg      = TRUE,
      keep.inbag    = TRUE,
      seed          = random_seed_base + 6
    )

    # Store factor levels for prediction alignment
    qrf$region_levels <- levels(train_df$region)
    qrf$wedge_spec    <- spec

    qrf
  }


  # --- SECTION 1: Process household (demand-side) NSECE data ---
  cat('Processing', nsece_year, 'NSECE household data...\n')

  nsece_hh <- read_nsece_file(estimation_info$paths$NSECE, nsece_settings, 'household')

  processed_nsece_hh <- {

    nsece_hh <- nsece_hh %>%

      # Normalize the hours naming convention: they come as PROVY_X (provider, child).
      # Rename them to PROV_X_Y (child, provider) so they match the rest.
      rename_with(
        .cols = matches('^HH9_HRS_WEEK_PROV[0-9]+_[0-9]+$'),
        .fn   = ~ str_replace(.x, '^HH9_HRS_WEEK_PROV([0-9]+)_([0-9]+)$', 'HH9_HRS_WEEK_PROV_\\2_\\1')
      ) %>%
      rename_with(
        .cols = matches('^HH9_HOURS_WEEK_PROV[0-9]+_[0-9]+$'),
        .fn   = ~ str_replace(.x, '^HH9_HOURS_WEEK_PROV([0-9]+)_([0-9]+)$','HH9_HRS_WEEK_PROV_\\2_\\1')
      )

    households <- {
      nsece_hh %>%
        mutate(
          resp_male = if_else(HH9_RGENDER != 3, as.integer(HH9_RGENDER == 1), NA),
          resp_has_partner = case_when(
            HH9_RSPOUSEPARTNER_LOOP > 0   ~ 1,
            HH9_RSPOUSEPARTNER_LOOP == -1 ~ 0,
            T ~ NA
          ),
          resp_partner = if_else(HH9_RSPOUSEPARTNER_LOOP < 0, NA, HH9_RSPOUSEPARTNER_LOOP),
          # Census region: 1=Northeast, 2=Midwest, 3=South, 4=West
          region = HH9_REGION,
          # Care reported for a calendar week (2019: all; 2024: QUEXVERSION
          # 1), else typical week -- both read on usual-week concept
          calendar = if ('HH9_METH_QUEXVERSION' %in% names(.)) as.integer(HH9_METH_QUEXVERSION %in% 1) else 1L,
          # Grandparent of a child under 13 in household (care-forest input,
          # 1b builds ACS match). 5-fold CV (archive npcg1123 gpfeat.R): cuts
          # paid-care error for children whose parent did not answer 9.0 -> 7.2
          # pts (2024), 8.4 -> 7.7 (2019); Brier 0.674 -> 0.669, 0.610 -> 0.604
          gp = as.integer(as.numeric(HH9_HHCOMP_RELATIONS_GPARENT) %in% 1)
        ) %>%
        select(
          hh_id        = HH9_METH_CASEID,
          hh_weight    = HH9_METH_WEIGHT,
          n_members    = HH9_HHCOMP_MEMBERS,
          income       = HH9_ECON_INCOME_ANNUAL,
          region,
          resp_male,
          resp_has_partner,
          resp_partner,
          calendar,
          gp
        )
    }

    children <- {
      child_age_cols      <- grep('^HHC9_AGE_[1-9]$',                  names(nsece_hh), value = T)
      # Age in months as of September 1 (variable name includes the relevant year, e.g. "..._18_")
      child_age_sep1_cols <- grep('^HHC9_AGE_AT_SEP1_[0-9]+_[1-9]$',  names(nsece_hh), value = TRUE)
      child_gender_cols   <- grep('^HHC9_GENDER_[1-9]$',               names(nsece_hh), value = T)
      child_wt_cols       <- grep('^HHC9_METH_WEIGHT_[1-9]$',          names(nsece_hh), value = T)
      # Race x Hispanic origin (1-7 non-Hispanic races, 8 Hispanic) and the
      # education of the child's mother in the household (1-7 levels, 9 no
      # mother): imputation challenger features (Dec 19, 2026)
      child_race_cols     <- grep('^HHC9_RACE_[1-9]$',                 names(nsece_hh), value = T)
      child_momsch_cols   <- grep('^HH9_MOMSCH_[1-9]$',                names(nsece_hh), value = T)

      nsece_hh %>%

        # Reshape long in child, wide in variable
        select(
          hh_id = HH9_METH_CASEID,
          all_of(child_age_cols),
          all_of(child_age_sep1_cols),
          all_of(child_gender_cols),
          all_of(child_wt_cols),
          all_of(child_race_cols),
          all_of(child_momsch_cols),
        ) %>%
        pivot_longer(
          cols      = -hh_id,
          names_to  = 'variable',
          values_to = 'value'
        ) %>%
        mutate(
          name = case_when(
            str_detect(variable, 'AGE_AT_SEP1_') ~ 'age_months_sep1',
            str_detect(variable, 'AGE_')         ~ 'age_months',
            str_detect(variable, 'GENDER') ~ 'sex',
            str_detect(variable, 'WEIGHT') ~ 'child_weight',
            str_detect(variable, 'RACE_')  ~ 'race_code',
            str_detect(variable, 'MOMSCH') ~ 'momsch'
          ),
          child_id = as.integer(str_sub(variable, start = -1))
        ) %>%
        select(-variable) %>%
        pivot_wider() %>%
        mutate(
          male = case_when(
            sex == 1 ~ 1,
            sex == 2 ~ 0,
            T ~ NA
          )
        ) %>%
        filter(!is.na(age_months) & age_months >= 0) %>%

        # Clean up
        mutate(
          age = floor(age_months / 12),
          age_months_sep1 = if_else(!is.na(age_months_sep1) & age_months_sep1 >= 0, age_months_sep1, NA_real_),
          age_sep1 = if_else(!is.na(age_months_sep1), floor(age_months_sep1 / 12), NA_real_)
        ) %>%
        { if (!'race_code' %in% names(.)) mutate(., race_code = NA_real_) else . } %>%
        { if (!'momsch' %in% names(.)) mutate(., momsch = NA_real_) else . } %>%
        mutate(
          race_eth = case_when(
            race_code %in% 8   ~ 'hispanic',
            race_code %in% 1   ~ 'nh_white',
            race_code %in% 2   ~ 'nh_black',
            race_code %in% 3:4 ~ 'nh_asian_pi',
            race_code %in% 5:7 ~ 'nh_other',
            TRUE               ~ 'missing'
          ),
          mom_educ = case_when(
            momsch %in% 1:7 ~ c('le8', 'some_hs', 'hs', 'some_college', 'associate', 'ba', 'graduate')[pmax(1, pmin(7, momsch))],
            momsch %in% 9   ~ 'no_mother',
            TRUE            ~ 'missing'
          )
        ) %>%
        select(hh_id, child_id, child_weight, age, age_months, age_sep1, age_months_sep1, male,
               race_eth, mom_educ) %>%
        arrange(hh_id, child_id)
    }

    household_members <- {
      # Member numbers run 1-9 in 2019 and 1-13 in 2024
      hhm_age_cols <- grep('^HH9_HHM_AGE_[0-9]+$', names(nsece_hh), value = TRUE)

      nsece_hh %>%

        # Get adults
        select(hh_id = HH9_METH_CASEID, all_of(hhm_age_cols)) %>%
        pivot_longer(
          cols      = starts_with('HH9_HHM_AGE_'),
          names_to  = 'hhm_id',
          values_to = 'age'
        ) %>%

        # Filter to household member indexes
        filter(age > -9) %>%
        mutate(
          hhm_id   = as.integer(str_extract(hhm_id, '[0-9]+$')),
          age      = if_else(!is.na(age) & age >= 0, age, NA),
          child_id = NA
        ) %>%
        select(hh_id, hhm_id, child_id, age) %>%

        # Add children
        bind_rows(
          children %>%
            mutate(hhm_id = NA) %>%
            select(hh_id, hhm_id, child_id, age)
        ) %>%
        arrange(hh_id, hhm_id, child_id)
    }

    # Household size unknown (HHCOMP_MEMBERS = -1: 18 households in 2019, none
    # in 2024) -> roster count (adults + children under 13), as ACS counts
    # persons. Model read -1 as household of -1 people. Roster count equals
    # HHCOMP_MEMBERS in every household w/ valid code (8,558 in 2019, 6,403
    # in 2024). Harris's input audit (Anna, 2026-11-12).
    households <- households %>%
      left_join(household_members %>% count(hh_id, name = 'n_roster'), by = 'hh_id') %>%
      mutate(n_members = if_else(!is.na(n_members) & n_members >= 0, as.numeric(n_members), as.numeric(n_roster))) %>%
      select(-n_roster)

    parent_units <- {
      parch_cols <- grep('^HH9_PARCH_[1-9]_[0-9]+$', names(nsece_hh), value = T)

      # Start by constructing household - parent - child links
      pu <- nsece_hh %>%
        select(hh_id = HH9_METH_CASEID, all_of(parch_cols)) %>%

        # Reshape long in parent and child
        pivot_longer(
          cols            = starts_with('HH9_PARCH_'),
          names_to        = c('child_id', 'hhm_id'),
          names_pattern   = 'HH9_PARCH_([1-9])_([0-9]+)',
          names_transform = as.integer,
          values_to       = 'is_parent'
        ) %>%
        filter(is_parent == 1) %>%
        arrange(hh_id, child_id, hhm_id) %>%
        select(hh_id, child_id, hhm_id) %>%

        # Respondent's unflagged spouse/partner -> second parent, as ACS
        # family links (Harris, 2026-12-18; add_resp_partner())
        add_resp_partner(nsece_hh) %>%

        # Family holds at most two parents. Child w/ 3+ flagged parents (0.4%
        # of children under 5, 2024): keep respondent + respondent's spouse/
        # partner (RSPOUSEPARTNER_LOOP) when both flagged, else two listed first
        # (Anna, 2026-11-23)
        left_join(
          nsece_hh %>%
            select(hh_id = HH9_METH_CASEID, any_of(c(sp_loop = 'HH9_RSPOUSEPARTNER_LOOP'))),
          by = 'hh_id'
        ) %>%
        { if ('sp_loop' %in% names(.)) . else mutate(., sp_loop = NA_integer_) } %>%
        group_by(hh_id, child_id) %>%
        filter(
          n() <= 2 |
            !(any(hhm_id == 1) & any(hhm_id == sp_loop[1])) |
            hhm_id %in% c(1, sp_loop[1])
        ) %>%
        slice_head(n = 2) %>%

        # Create parent IDs
        mutate(
          parent_index  = dense_rank(hhm_id),
          partner_added = any(added)
        ) %>%
        select(-sp_loop, -added) %>%
        pivot_wider(
          names_from   = parent_index,
          names_prefix = 'hhm_id',
          values_from  = hhm_id
        ) %>%
        ungroup() %>%
        mutate(
          parent_unit_id = if_else(
            is.na(hhm_id2),
            as.character(hhm_id1),
            paste0(hhm_id1, '_', hhm_id2)
          ),
          n_parents = if_else(is.na(hhm_id2), 1L, 2L),
          .before = hhm_id1
        ) %>%

        # Add sex
        left_join(
          nsece_hh %>%
            mutate(
              hhm_id1 = 1,
              male1 = if_else(HH9_RGENDER != 3, as.integer(HH9_RGENDER == 1), NA)
            ) %>%
            select(hh_id = HH9_METH_CASEID, hhm_id1, male1),
          by = c('hh_id', 'hhm_id1')
        ) %>%

        # Sex of parents who aren't the respondent. Public file has the
        # respondent's sex only. Per child, MOMSCH_<child> says whether the
        # child's own mother lives in household (1-7 yes, 9 no, -7 unknown);
        # household counts of mothers, fathers (HH9_HHCOMP_NUMMOTHER /
        # NUMFATHER; negative = missing) cover everyone in household. Rule
        # (Anna, 2026-11-23; replaces count-only rule of 2026-11-13):
        #   - parent who is respondent: respondent's sex
        #   - child has no mother (MOMSCH 9): parents w/o known sex fathers
        #   - child has mother, one parent: that parent mother
        #   - child has mother, two parents, neither respondent: mother =
        #     more likely parent under probability forest (fill1208 t2_sex.R
        #     forest_hard; Anna, 2026-12-08; replaces cell-share draw of
        #     2026-11-23) -- p > 0.5 parent 1, < 0.5 parent 2, exactly 0.5
        #     seeded coin flip. Fit on known couples (respondent father +
        #     MOMSCH mother, or respondent mother + household father; one row
        #     per couple, both orientations, no case weights), y = parent 1
        #     mother; 14 inputs (couple_sex_x()): age gap, which parent has
        #     most work hours (WST_PARCH_HI), reported hours, D1a worked, log
        #     hourly pay (each parent + differences), ages, log income,
        #     region. Other parent opposite sex unless household counts no
        #     fathers
        #   - respondent father, child has mother: other parent mother
        #   - MOMSCH unknown, or respondent mother: household counts --
        #     parent w/o known sex father only if household has fathers, no
        #     mothers; second parent opposite sex unless household counts no
        #     parent of that sex
        # MOMSCH matches respondent's sex for every child w/ a responding
        # parent (2019, 2024). Needed so 1b can pick mother as primary
        # caregiver, as for ACS.
        left_join(
          nsece_hh %>%
            select(hh_id     = HH9_METH_CASEID,
                   n_mothers = HH9_HHCOMP_NUMMOTHER,
                   n_fathers = HH9_HHCOMP_NUMFATHER),
          by = 'hh_id'
        ) %>%
        left_join(
          nsece_hh %>%
            select(hh_id = HH9_METH_CASEID, matches('^HH9_MOMSCH_[1-9]$')) %>%
            pivot_longer(-hh_id, names_to = 'child_id', names_prefix = 'HH9_MOMSCH_',
                         names_transform = as.integer, values_to = 'momsch'),
          by = c('hh_id', 'child_id')
        ) %>%
        left_join(
          nsece_hh %>%
            select(hh_id = HH9_METH_CASEID, matches('^HH9_HHM_AGE_[0-9]+$')) %>%
            pivot_longer(-hh_id, names_to = 'hhm', names_prefix = 'HH9_HHM_AGE_',
                         names_transform = as.integer, values_to = 'p_age') %>%
            mutate(p_age = suppressWarnings(as.numeric(p_age))),
          by = c('hh_id', 'hhm_id1' = 'hhm')
        ) %>%
        rename(p_age1 = p_age) %>%
        left_join(
          nsece_hh %>%
            select(hh_id = HH9_METH_CASEID, matches('^HH9_HHM_AGE_[0-9]+$')) %>%
            pivot_longer(-hh_id, names_to = 'hhm', names_prefix = 'HH9_HHM_AGE_',
                         names_transform = as.integer, values_to = 'p_age') %>%
            mutate(p_age = suppressWarnings(as.numeric(p_age))),
          by = c('hh_id', 'hhm_id2' = 'hhm')
        ) %>%
        rename(p_age2 = p_age) %>%
        left_join(
          nsece_hh %>%
            select(hh_id = HH9_METH_CASEID, matches('^HH9_WST_PARCH_HI_[1-9]$')) %>%
            pivot_longer(-hh_id, names_to = 'child_id', names_prefix = 'HH9_WST_PARCH_HI_',
                         names_transform = as.integer, values_to = 'hi_mem'),
          by = c('hh_id', 'child_id')
        ) %>%
        mutate(
          n_mothers = if_else(n_mothers < 0, NA, n_mothers),
          n_fathers = if_else(n_fathers < 0, NA, n_fathers),
          has_mom   = case_when(momsch %in% 1:7 ~ 1L, momsch %in% 9 ~ 0L, TRUE ~ NA_integer_),
          resp_known = !is.na(male1),
          # row-wise match -- %in% would test against whole column
          hi_side  = case_when(hi_mem == hhm_id1 ~ 'p1', hi_mem == hhm_id2 ~ 'p2', TRUE ~ 'unknown'),
          male1 = case_when(
            resp_known                                                ~ male1,
            has_mom %in% 0L                                           ~ 1L,
            has_mom %in% 1L & is.na(hhm_id2)                          ~ 0L,
            has_mom %in% 1L                                           ~ NA_integer_,  # forest below
            n_fathers >= 1 & n_mothers %in% 0                         ~ 1L,
            TRUE                                                      ~ 0L
          )
        ) %>%
        {
          # Raw reported hours, D1a, hourly pay per member -- labor-supply
          # block below builds them later, so built here too
          wp  <- parent_work_pay_raw(nsece_hh)
          hhv <- nsece_hh %>%
            transmute(hh_id = HH9_METH_CASEID, sx_w = HH9_METH_WEIGHT, sx_inc = HH9_ECON_INCOME_ANNUAL,
                      sx_reg = HH9_REGION)
          add_x <- function(d) {
            d %>%
              left_join(hhv, by = 'hh_id') %>%
              left_join(wp %>% rename(hhm_id1 = hhm_id, h1 = h, wk1 = wk, pay1 = pay), by = c('hh_id', 'hhm_id1')) %>%
              left_join(wp %>% rename(hhm_id2 = hhm_id, h2 = h, wk2 = wk, pay2 = pay), by = c('hh_id', 'hhm_id2'))
          }
          hi_num <- function(s) case_when(s == 'p1' ~ 1, s == 'p2' ~ -1, TRUE ~ 0)

          # Known couples, one row per couple (first child), both orientations
          # (added partners out -- household father/mother counts don't cover them)
          known <- filter(., !is.na(hhm_id2), !partner_added, resp_known, p_age1 > 0, p_age2 > 0,
                          (male1 %in% 1L & has_mom %in% 1L) | (male1 %in% 0L & n_fathers %in% 1:99)) %>%
            distinct(hh_id, hhm_id1, hhm_id2, .keep_all = TRUE) %>%
            add_x() %>%
            filter(!is.na(sx_w), sx_w > 0)
          x_tr <- bind_rows(
            with(known, couple_sex_x(p_age1, p_age2,  hi_num(hi_side), h1, h2, wk1, wk2, pay1, pay2, sx_inc, sx_reg)),
            with(known, couple_sex_x(p_age2, p_age1, -hi_num(hi_side), h2, h1, wk2, wk1, pay2, pay1, sx_inc, sx_reg))
          )
          y_tr <- c(as.numeric(known$male1 == 0L), as.numeric(known$male1 != 0L))

          out  <- .
          draw <- which(is.na(out$male1))
          if (length(draw) > 0) {
            new   <- add_x(out[draw, ])
            x_new <- with(new, couple_sex_x(p_age1, p_age2, hi_num(hi_side), h1, h2, wk1, wk2, pay1, pay2, sx_inc, sx_reg))
            p     <- fill_forest_predict(x_tr, y_tr, x_new, seed = random_seed_base + 1208, probability = TRUE)
            u     <- withr::with_seed(random_seed_base + 1209, runif(length(draw)))
            mom1  <- p > 0.5 | (p == 0.5 & u < 0.5)
            out$male1[draw] <- if_else(mom1, 0L, 1L)
            cat('  Parent sex: mother assigned by forest for', length(draw), 'children (', nrow(known),
                'known couples x 2 orientations) | parent 1 mother', round(mean(mom1), 3),
                '| mean P(parent 1 mother)', round(mean(p), 3), '| coin flips', sum(p == 0.5), '\n')
          }
          out
        } %>%
        mutate(
          male2 = case_when(
            is.na(hhm_id2)                     ~ NA_integer_,
            # Added partner: opposite of respondent -- not child's parent,
            # so MOMSCH, household mother/father counts say nothing of them
            partner_added & !is.na(male1)      ~ 1L - male1,
            has_mom %in% 0L                    ~ 1L,
            has_mom %in% 1L & male1 == 1L      ~ 0L,
            male1 == 1L                        ~ if_else(n_mothers %in% 0, 1L, 0L),
            TRUE                               ~ if_else(n_fathers %in% 0, 0L, 1L)
          ),
          # Same-sex pair only where household counts can hold it: count of
          # that sex = 1 (NUMMOTHER / NUMFATHER, any child in household) ->
          # second parent other sex. Count >= 2 kept -- household-wide counts
          # can't confirm a pair in blended households, only rule one out.
          # Fallback above made 1.8% of 2024 two-parent children under 5
          # same-sex vs 0.8% in ACS (Harris, 2026-12-18)
          male2 = if_else(!is.na(male2) & male2 == male1 & if_else(male1 == 1L, n_fathers, n_mothers) %in% 1,
                          1L - male1, male2)
        ) %>%
        {
          # Check vs MOMSCH: child w/ a mother in household should have a
          # mother among its (at most two) kept parents
          miss <- sum(.$has_mom %in% 1L & .$male1 %in% 1L & !(.$male2 %in% 0L), na.rm = TRUE)
          cat('  Parent sex: children w/ mother in household (MOMSCH) but no kept parent a mother:', miss,
              'of', sum(.$has_mom %in% 1L), '\n')
          .
        } %>%
        select(-n_mothers, -n_fathers, -momsch, -has_mom, -resp_known, -p_age1, -p_age2,
               -hi_mem, -hi_side)

      pu <- {
        labor_hi_cols     <- grep('^HH9_WST_PARCH_HI_[1-9]$',    names(nsece_hh), value = T)
        labor_lo_cols     <- grep('^HH9_WST_PARCH_LO_[1-9]$',    names(nsece_hh), value = T)
        labor_hrs_hi_cols <- grep('^HH9_WST_HRS_TOT_PHI_[1-9]$', names(nsece_hh), value = T)
        labor_hrs_lo_cols <- grep('^HH9_WST_HRS_TOT_PLO_[1-9]$', names(nsece_hh), value = T)

        parent_labor_supply <- nsece_hh %>%
          select(
            hh_id = HH9_METH_CASEID,
            all_of(labor_hi_cols),
            all_of(labor_lo_cols),
            all_of(labor_hrs_hi_cols),
            all_of(labor_hrs_lo_cols),
          ) %>%

          # Reshape long in parent, wide in variable
          pivot_longer(-hh_id) %>%
          mutate(
            variable = if_else(grepl('WST_HRS_TOT_P', name), 'hours', 'hhm_id'),
            earner   = if_else(grepl('HI', name), 'primary', 'secondary'),
            child_id = as.integer(str_sub(name, start = -1))
          ) %>%
          select(-name) %>%
          pivot_wider(
            names_from = variable,
          ) %>%

          # ASSUMPTION: remove records w/ nonresponse -- code -10 (missing
          # calendar block) in 11 / 1 / 5 child loops (HRS_TOT_PHI / PLO,
          # PARCH_HI) in 2019, 412 / 417 / 363 in 2024; missing-hours fill
          # below gives these parents hours
          filter(hhm_id > 0, hours >= 0)

        # Align who counts as working with the ACS, where a parent works if
        # at work in the reference week. The calendar hours above count work,
        # school, training and commuting last week, so they are not a pure
        # work measure. Use survey item D1a ("Last week, did you do any work
        # for pay?": 1 = yes, 2 = no, 3 = DK/refused) instead:
        #   - did not work for pay (school or training only): zero hours
        #   - worked but no calendar hours (about 6% of lower-ranked earners, WST_..._LO, with
        #     a child under 5): forest hours (missing-hours fill below)
        #   - D1a missing or DK/refused: calendar hours as before
        work_cols <- grep('^HH9_D1A_WORK_[0-9]+$', names(nsece_hh), value = T)

        worked_last_week <- nsece_hh %>%
          select(hh_id = HH9_METH_CASEID, all_of(work_cols)) %>%
          mutate(across(all_of(work_cols), as.integer)) %>%
          pivot_longer(
            cols         = -hh_id,
            names_to     = 'hhm_id',
            names_prefix = 'HH9_D1A_WORK_',
            values_to    = 'worked'
          ) %>%
          mutate(hhm_id = as.integer(hhm_id)) %>%
          filter(worked %in% c(1L, 2L))

        # Parent wages (also a work-hours forest input below)
        wage_cols  <- grep('^HH9_D3D_WAGE_TC_[0-9]+$', names(nsece_hh), value = T)
        unit_cols  <- grep('^HH9_D3D_UNIT_[0-9]+$',    names(nsece_hh), value = T)

        wages <- nsece_hh %>%
          select(
            hh_id = HH9_METH_CASEID,
            all_of(wage_cols),
            all_of(unit_cols)
          ) %>%
          pivot_longer(
            cols          = -hh_id,
            names_to      = c('name', 'hhm_id'),
            names_pattern = 'HH9_D3D_(WAGE_TC|UNIT)_([0-9]+)$'
          ) %>%
          mutate(hhm_id = as.integer(hhm_id)) %>%
          pivot_wider() %>%
          select(hh_id, hhm_id, pay = WAGE_TC, pay_unit = UNIT) %>%
          mutate(
            pay      = if_else(is.na(pay)      | pay < 0,           NA, pay),
            pay_unit = if_else(is.na(pay_unit) | pay_unit %in% c(7, 8), NA, pay_unit)  # 7=Other, 8=DK/Ref
          ) %>%
          mutate(
            pay = case_when(
              pay == 0 ~ NA,                     # treat $0 wage -- either a response issue or indication of nonwork -- as missing
              pay_unit == 1 ~ pay,               # per hour
              pay_unit == 2 ~ pay / 8,           # per day -> 8 hrs
              pay_unit == 3 ~ pay / 40,          # per week -> 40 hrs
              pay_unit == 4 ~ pay / 80,          # bi-weekly -> 80 hrs
              pay_unit == 5 ~ pay / (2080 / 12), # per month -> 2080/12 (was 2000/12, 2026-11-13)
              pay_unit == 6 ~ pay / 2080,        # per year -> 2080 hrs
              TRUE ~ NA
            )
          ) %>%
          select(hh_id, hhm_id, pay, pay_unit)

        # One record per parent (a parent appears once per child)
        parent_hours <- parent_labor_supply %>%
          group_by(hh_id, hhm_id) %>%
          summarise(hours = first(hours), earner = first(earner), .groups = 'drop') %>%
          left_join(worked_last_week, by = c('hh_id', 'hhm_id'))

        # Missing work hours, both years (Anna, 2026-11-06; crosswalk mismatch
        # item 3). Parents who said yes to D1a but have zero calendar hours, or
        # no hours record (2024 blanks both parents' hours, code -10, when
        # either has a missing calendar block; some typical-week parents never
        # answer), get hours; parents who said no get zero.
        #   1. 2024 calendar households, no record: own adult calendar (blocks
        #      coded work / school / training x 15 min; a missing block takes
        #      own work share at same time of day on observed days). Reproduces
        #      NORC's hours for all 3,857 complete calendars.
        #   2. Everyone else: predictive mean matching on a regression forest
        #      (Anna, 2026-12-20; replaces forest mean of 2026-12-08, 6-key
        #      donor-cell draw of 2026-11-06). Fit on parents who worked last
        #      week w/ positive hours, household weights; 13 inputs, NA -> -9:
        #      focal child's weekly non-parental care band (0 / 1-19 / 20-34 /
        #      35+), household income quintile, hourly wage band, log pay (+
        #      missing flag), log income, parent age, focal child age in
        #      months, sex, parents in unit, poverty ratio, region, urban
        #      density. Each parent takes hours of random donor among 5 w/
        #      closest OOB predictions (t_parent_hours.R: forest mean puts
        #      nearly every parent above NSECE_WORK_LINE, share error +0.10 /
        #      +0.14 in 2019 / 2024; PMM within 0.01). Earner rank dropped
        #      2026-12-20: calendar HI / LO slot is the parent w/ more hours,
        #      so it carried the target (leak check, t_parent_hours.R).
        hh_traits <- nsece_hh %>%
          transmute(hh_id = HH9_METH_CASEID, hh_weight = HH9_METH_WEIGHT, income = HH9_ECON_INCOME_ANNUAL,
                    region = if_else(HH9_REGION > 0, as.integer(HH9_REGION), 0L),
                    urban  = if_else(HH9_COMM_URBAN_DENSITY > 0, as.integer(HH9_COMM_URBAN_DENSITY), 0L))
        care_cols <- grep('^HHC9_NPC_HRSWEEK_TOC[123458]_[1-9]$', names(nsece_hh), value = T)   # regular ECE types
        child_care <- nsece_hh %>%
          select(hh_id = HH9_METH_CASEID, all_of(care_cols)) %>%
          pivot_longer(-hh_id, names_to = 'child_id', names_pattern = '_([1-9])$',
                       names_transform = as.integer, values_to = 'h') %>%
          group_by(hh_id, child_id) %>%
          summarise(care_hours = sum(pmax(h, 0, na.rm = TRUE)), .groups = 'drop')

        parent_traits <- bind_rows(
          pu %>% transmute(hh_id, child_id, hhm_id = hhm_id1,
                           earner_guess = if_else(n_parents == 2 & male1 %in% 0, 'secondary', 'primary')),
          pu %>% filter(!is.na(hhm_id2)) %>%
            transmute(hh_id, child_id, hhm_id = hhm_id2, earner_guess = if_else(male2 %in% 0, 'secondary', 'primary'))
        ) %>%
          left_join(children %>% select(hh_id, child_id, age_months), by = c('hh_id', 'child_id')) %>%
          left_join(child_care, by = c('hh_id', 'child_id')) %>%
          # Focal child: parent's youngest
          group_by(hh_id, hhm_id) %>%
          slice_min(age_months, n = 1, with_ties = FALSE) %>%
          ungroup() %>%
          left_join(hh_traits, by = 'hh_id') %>%
          left_join(wages %>% select(hh_id, hhm_id, pay), by = c('hh_id', 'hhm_id')) %>%
          left_join(parent_hours %>% select(hh_id, hhm_id, earner), by = c('hh_id', 'hhm_id')) %>%
          mutate(
            earner = coalesce(earner, earner_guess),
            care   = cut(coalesce(care_hours, 0), c(-Inf, 0, 19.999, 34.999, Inf), labels = c('0', '1-19', '20-34', '35+')),
            band   = case_when(is.na(pay) ~ 'none', pay < 15 ~ '<15', pay < 25 ~ '15-25', pay < 40 ~ '25-40', TRUE ~ '40+')
          )
        pos  <- parent_traits %>% filter(!is.na(income), income > 0)
        cuts <- wtd.quantile(pos$income, pos$hh_weight, c(0.2, 0.4, 0.6, 0.8))
        parent_traits <- parent_traits %>%
          mutate(incq = if_else(is.na(income) | income <= 0, 'q0',
                                paste0('q', findInterval(income, cuts, left.open = TRUE) + 1))) %>%
          select(hh_id, hhm_id, earner, care, incq, band, region, urban)

        # Forest inputs per parent: parent_traits cells as codes + parent age,
        # focal child age, sex, parents in unit, log pay, log income, poverty
        unit_x <- bind_rows(
          pu %>% transmute(hh_id, child_id, hhm_id = hhm_id1, n_parents, male = male1),
          pu %>% filter(!is.na(hhm_id2)) %>% transmute(hh_id, child_id, hhm_id = hhm_id2, n_parents, male = male2)
        ) %>%
          left_join(children %>% select(hh_id, child_id, age_months), by = c('hh_id', 'child_id')) %>%
          arrange(hh_id, hhm_id, age_months) %>%
          distinct(hh_id, hhm_id, .keep_all = TRUE) %>%
          select(-child_id)
        age_x <- nsece_hh %>%
          select(hh_id = HH9_METH_CASEID, matches('^HH9_HHM_AGE_[0-9]+$')) %>%
          pivot_longer(-hh_id, names_to = 'hhm_id', names_prefix = 'HH9_HHM_AGE_',
                       names_transform = as.integer, values_to = 'p_age') %>%
          mutate(p_age = suppressWarnings(as.numeric(p_age)))
        hours_vars <- c('care_n', 'incq_n', 'band_n', 'lpay', 'pay_na', 'linc', 'p_age', 'age_months',
                        'male', 'n_parents', 'pov', 'region', 'urban')
        hours_x <- parent_traits %>%
          left_join(unit_x, by = c('hh_id', 'hhm_id')) %>%
          left_join(age_x, by = c('hh_id', 'hhm_id')) %>%
          left_join(wages %>% select(hh_id, hhm_id, pay), by = c('hh_id', 'hhm_id')) %>%
          left_join(nsece_hh %>% transmute(hh_id = HH9_METH_CASEID, w = HH9_METH_WEIGHT, inc = HH9_ECON_INCOME_ANNUAL,
                                           pov = HH9_POV_RATIO_TC), by = 'hh_id') %>%
          transmute(
            hh_id, hhm_id, w,
            care_n     = as.numeric(care) - 1,
            incq_n     = as.numeric(sub('q', '', incq)),
            earner_n   = as.numeric(earner == 'primary'),
            band_n     = as.numeric(match(band, c('none', '<15', '15-25', '25-40', '40+'))),
            lpay       = if_else(is.na(pay), 0, log(pmax(pay, 1e-9))),
            pay_na     = as.numeric(is.na(pay)),
            linc       = if_else(is.na(inc) | inc <= 0, 0, log(pmax(inc, 1e-9))),
            p_age      = if_else(is.na(p_age) | p_age < 0, -9, p_age),
            age_months = coalesce(as.numeric(age_months), -9),
            male       = coalesce(as.numeric(male), -9),
            n_parents  = coalesce(as.numeric(n_parents), -9),
            pov        = if_else(is.na(pov) | pov < 0, -9, as.numeric(pov)),
            region     = as.numeric(region),
            urban      = as.numeric(urban)
          ) %>%
          mutate(across(all_of(hours_vars), ~ coalesce(.x, -9)))

        donors <- parent_hours %>%
          filter(worked %in% 1L, hours > 0) %>%
          select(hh_id, hhm_id, hours) %>%
          inner_join(hours_x, by = c('hh_id', 'hhm_id')) %>%
          filter(!is.na(w), w > 0)

        # Recipients: zero calendar hours (record kept) and no record at all.
        # No record + no D1a answer (worked NA; mostly added partners,
        # add_resp_partner()): own adult calendar hours as reported (2024),
        # as D1a-missing parents w/ a record keep calendar hours; else NA
        # (Anna, 2026-12-18)
        no_record <- parent_traits %>%
          anti_join(parent_hours, by = c('hh_id', 'hhm_id')) %>%
          left_join(worked_last_week, by = c('hh_id', 'hhm_id'))
        if (nsece_year == 2024) {
          cal <- parent_calendar_hours(estimation_info$paths$NSECE, nsece_settings)
          no_record <- no_record %>% left_join(cal, by = c('hh_id', 'hhm_id'))
        } else {
          no_record <- no_record %>% mutate(cal_hours = NA_real_)
        }

        # Work status, no record + no D1a + no own calendar (mostly added
        # partners): seeded draw from weighted logistic regression of D1a
        # on non-respondent parents who answered it (fill test
        # t_parent_worked.R, 2026-12-18: Brier 0.118 / 0.115 vs 0.831 / 0.844
        # for hours left missing, read as 0 in 1b). Inputs only items these
        # parents have (work_status_x()). Drawn workers -> forest hours below
        ws_x  <- work_status_x(hours_x, pu, worked_last_week)
        ws_tr <- ws_x %>%
          filter(hhm_id != 1) %>%
          inner_join(worked_last_week, by = c('hh_id', 'hhm_id')) %>%
          filter(!is.na(w), w > 0)
        no_record <- no_record %>%
          mutate(worked_filled = is.na(worked) & is.na(cal_hours))
        ws_new <- no_record %>% filter(worked_filled) %>% select(hh_id, hhm_id) %>% left_join(ws_x, by = c('hh_id', 'hhm_id'))
        if (nrow(ws_new) > 0) {
          p_work <- fill_logit_predict(ws_tr, as.numeric(ws_tr$worked == 1L), ws_tr$w, ws_new)
          u      <- withr::with_seed(random_seed_base + 1214, runif(nrow(ws_new)))
          ws_new$worked_draw <- if_else(u < p_work, 1L, 2L)
          no_record <- no_record %>%
            left_join(ws_new %>% select(hh_id, hhm_id, worked_draw), by = c('hh_id', 'hhm_id')) %>%
            mutate(worked = coalesce(worked, worked_draw)) %>%
            select(-worked_draw)
          cat('  Work status filled (no record, D1a, calendar):', nrow(ws_new), 'parents | mean P(worked)',
              round(mean(p_work), 3), '| drawn working', sum(ws_new$worked_draw == 1L), '| fit on', nrow(ws_tr),
              'parents, weighted share working', round(weighted.mean(ws_tr$worked == 1L, ws_tr$w), 3), '\n')
        }
        use_cal <- no_record$worked %in% 1L & !is.na(no_record$cal_hours) & no_record$cal_hours > 0
        need <- bind_rows(
          parent_hours %>% filter(worked %in% 1L, hours == 0) %>% select(hh_id, hhm_id) %>%
            semi_join(parent_traits, by = c('hh_id', 'hhm_id')),
          no_record %>% filter(worked %in% 1L, !use_cal) %>% select(hh_id, hhm_id)
        ) %>%
          left_join(hours_x %>% select(-w), by = c('hh_id', 'hhm_id'))
        need$fill_hours <- if (nrow(need) > 0) {
          fill_forest_predict(donors[, hours_vars], donors$hours, need[, hours_vars],
                              seed = random_seed_base + 1210, w_train = donors$w, pmm = TRUE)
        } else {
          numeric(0)
        }

        parent_hours <- parent_hours %>%
          left_join(need %>% select(hh_id, hhm_id, fill_hours), by = c('hh_id', 'hhm_id')) %>%
          mutate(hours_adj = case_when(
            worked %in% 2L              ~ 0,
            worked %in% 1L & hours == 0 ~ fill_hours,
            TRUE                        ~ hours
          ))
        missing_hours <- no_record %>%
          left_join(need %>% select(hh_id, hhm_id, fill_hours), by = c('hh_id', 'hhm_id')) %>%
          mutate(hours_fill = case_when(
            worked %in% 2L                    ~ 0,
            worked %in% 1L & cal_hours %in% 0 ~ fill_hours,
            worked %in% 1L & !is.na(cal_hours) ~ cal_hours,
            worked %in% 1L                    ~ fill_hours,
            is.na(worked)                     ~ cal_hours
          ))

        cat('NSECE parents: worked last week but zero calendar hours (forest hours):',
            sum(parent_hours$worked %in% 1L & parent_hours$hours == 0),
            '| did not work but positive calendar hours (set to zero):',
            sum(parent_hours$worked %in% 2L & parent_hours$hours > 0), '\n')
        cat('  No hours record: worked last week', sum(no_record$worked %in% 1L), '(own calendar:', sum(use_cal),
            '| forest:', sum(no_record$worked %in% 1L & !use_cal), ') | did not work, zero hours:',
            sum(no_record$worked %in% 2L), '\n')
        cat('  No hours record, no D1a answer:', sum(is.na(no_record$worked) | no_record$worked_filled), '| own calendar:',
            sum(is.na(no_record$worked) & !is.na(no_record$cal_hours)), '(',
            sum(is.na(no_record$worked) & no_record$cal_hours %in% 0), 'at zero hours) | work status filled:',
            sum(no_record$worked_filled), '\n')
        cat('  Missing work hours, PMM on forest: filled', nrow(need), 'parents | mean filled',
            round(mean(need$fill_hours), 1), 'h | share at NSECE_WORK_LINE+',
            round(mean(need$fill_hours >= NSECE_WORK_LINE[[as.character(nsece_year)]]), 3),
            '(fit on', nrow(donors), 'parents, weighted mean', round(weighted.mean(donors$hours, donors$w), 1), 'h)\n')

        parent_labor_supply <- parent_labor_supply %>%
          left_join(
            parent_hours %>% select(hh_id, hhm_id, hours_adj),
            by = c('hh_id', 'hhm_id')
          ) %>%
          mutate(hours = hours_adj) %>%
          select(-hours_adj)

        # Add labor supply information to parent units table
        pu <- pu %>%
          left_join(
            parent_labor_supply %>%
              select(hh_id, child_id, hhm_id1 = hhm_id, hours1 = hours),
            by = c('hh_id', 'child_id', 'hhm_id1')
          ) %>%
          left_join(
            parent_labor_supply %>%
              select(hh_id, child_id, hhm_id2 = hhm_id, hours2 = hours),
            by = c('hh_id', 'child_id','hhm_id2')
          )

        # Child row w/out hours: parent's own hours from another child's record
        # (records are per child), else no-record fill -- own calendar, forest,
        # or zero (above)
        parent_fill <- bind_rows(
          parent_hours %>% select(hh_id, hhm_id, h = hours_adj),
          missing_hours %>% select(hh_id, hhm_id, h = hours_fill)
        ) %>%
          filter(!is.na(h))
        pu <- pu %>%
          left_join(parent_fill %>% rename(hhm_id1 = hhm_id, fill1 = h), by = c('hh_id', 'hhm_id1')) %>%
          left_join(parent_fill %>% rename(hhm_id2 = hhm_id, fill2 = h), by = c('hh_id', 'hhm_id2')) %>%
          mutate(
            hours1 = coalesce(hours1, fill1),
            hours2 = if_else(is.na(hhm_id2), hours2, coalesce(hours2, fill2))
          ) %>%
          select(-fill1, -fill2)

        # Add wage info
        pu %>%
          left_join(
            wages %>% rename(pay1 = pay, pay_unit1 = pay_unit, hhm_id1 = hhm_id),
            by = c('hh_id', 'hhm_id1')
          ) %>%
          left_join(
            wages %>% rename(pay2 = pay, pay_unit2 = pay_unit, hhm_id2 = hhm_id),
            by = c('hh_id', 'hhm_id2')
          )
      }

      # keep_child_id = T, so do not remove child_id
      pu
    }

    children <- {
      children %>%
        left_join(
          parent_units %>%
            select(hh_id, child_id, parent_unit_id),
          by = c('hh_id', 'child_id')
        ) %>%
        relocate(parent_unit_id, .after = child_id)
    }

    # Caregiver work for children w/o parent (feeds no_parent_care_dist in
    # 1b). Caregiver = guardian named in PRGCH_X_Y (code 2; respondent if among
    # them, else lowest member), else respondent (hhm 1). cg_works = worked for
    # pay last week (D1A 1); NA for children w/ parent. Holdout (archive
    # npcg1123): care distribution by caregiver work beats one by age on paid care
    # within work, income groups both years (Anna, 2026-11-23)
    children <- {
      prg_cols <- grep('^HH9_PRGCH_[0-9]+_[0-9]+$', names(nsece_hh), value = TRUE)
      d1a_cols <- grep('^HH9_D1A_WORK_[0-9]+$', names(nsece_hh), value = TRUE)
      guard <- nsece_hh %>%
        select(hh_id = HH9_METH_CASEID, all_of(prg_cols)) %>%
        mutate(across(all_of(prg_cols), as.integer)) %>%
        pivot_longer(-hh_id, names_to = c('child_id', 'hhm'), names_pattern = 'HH9_PRGCH_([0-9]+)_([0-9]+)',
                     names_transform = as.integer, values_to = 'v') %>%
        filter(v %in% 2L) %>%
        group_by(hh_id, child_id) %>%
        summarise(cg_hhm = if (any(hhm == 1L)) 1L else as.integer(min(hhm)), .groups = 'drop')
      d1a <- nsece_hh %>%
        select(hh_id = HH9_METH_CASEID, all_of(d1a_cols)) %>%
        mutate(across(all_of(d1a_cols), as.integer)) %>%
        pivot_longer(-hh_id, names_to = 'cg_hhm', names_prefix = 'HH9_D1A_WORK_',
                     names_transform = as.integer, values_to = 'd1a')
      children %>%
        left_join(guard, by = c('hh_id', 'child_id')) %>%
        mutate(cg_hhm = if_else(is.na(parent_unit_id), coalesce(cg_hhm, 1L), NA_integer_)) %>%
        left_join(d1a, by = c('hh_id', 'cg_hhm')) %>%
        mutate(cg_works = if_else(is.na(cg_hhm), NA_integer_, as.integer(d1a %in% 1L))) %>%
        select(-cg_hhm, -d1a)
    }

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

    # Deduplicate parent units and add child category info
    parent_units <- parent_units %>%
      distinct(hh_id, parent_unit_id, .keep_all = T) %>%
      select(-child_id) %>%
      left_join(child_counts, by = c('hh_id', 'parent_unit_id'))

    enrollment_data <- {

      # ---- Column groups (child X provider) ----------------------------------
      children_xy_cols  <- grep('^HH9_CHILDREN_[1-9]_[0-9]+$',          names(nsece_hh), value = T)
      regular_xy_cols   <- grep('^HH9_REGCARE_[1-9]_[0-9]+$',           names(nsece_hh), value = T)
      typeof_xy_cols    <- grep('^HH9_TYPEOFCARE_AGG_[1-9]_[0-9]+$',    names(nsece_hh), value = T)
      headstart_xy_cols <- grep('^HH9_HEADSTART_[1-9]_[0-9]+$',         names(nsece_hh), value = T)
      pubprek_xy_cols   <- grep('^HH9_PUBPREK_[1-9]_[0-9]+$',           names(nsece_hh), value = T)
      hours_xy_cols     <- grep('^HH9_HRS_WEEK_PROV_[1-9]_[0-9]+$',     names(nsece_hh), value = T)
      payment_xy_cols   <- grep('^HH9_WEEKLY_PAYMENT_TC_[1-9]_[0-9]+$', names(nsece_hh), value = T)
      subsidy_xy_cols   <- grep('^HH9_SUBSIDY_[1-9]_[0-9]+$',           names(nsece_hh), value = T)
      careloc_xy_cols   <- grep('^HH9_CARELOC_[1-9]_[0-9]+$',           names(nsece_hh), value = T)

      # Provider-only prior relationship (Y loop) -> prep for join (hh_id, provider_id)
      priorrel_y_cols <- grep('^HH9_PRIORREL_[0-9]+$', names(nsece_hh), value = T)
      priorrel_long <- nsece_hh %>%
        select(hh_id = HH9_METH_CASEID, all_of(priorrel_y_cols)) %>%
        pivot_longer(
          cols          = -hh_id,
          names_to      = 'provider_id',
          names_pattern = 'HH9_PRIORREL_([0-9]+)$',
          values_to     = 'priorrel'
        ) %>%
        mutate(provider_id = as.integer(provider_id))

      # ---- Provider-level table ----------------------------------------------
      providers <- nsece_hh %>%

        # Reshape long in child X provider, wide in variable
        select(
          hh_id = HH9_METH_CASEID,
          all_of(children_xy_cols),
          all_of(regular_xy_cols),
          all_of(typeof_xy_cols),
          all_of(headstart_xy_cols),
          all_of(pubprek_xy_cols),
          all_of(hours_xy_cols),
          all_of(payment_xy_cols),
          all_of(subsidy_xy_cols),
          all_of(careloc_xy_cols)
        ) %>%
        pivot_longer(
          cols          = -hh_id,
          names_to      = c('name', 'child_id', 'provider_id'),
          names_pattern = '(HH9_[A-Z0-9_]+)_([1-9])_([0-9]+)$',
          values_to     = 'value'
        ) %>%
        mutate(
          child_id    = as.integer(child_id),
          provider_id = as.integer(provider_id)
        ) %>%
        pivot_wider() %>%
        filter(HH9_CHILDREN == 1) %>%

        # Bring in prior relationship (provider-level)
        left_join(priorrel_long, by = c('hh_id', 'provider_id')) %>%

        select(
          hh_id, child_id, provider_id,
          regular           = HH9_REGCARE,
          type_raw          = HH9_TYPEOFCARE_AGG,
          headstart         = HH9_HEADSTART,
          pubprek           = HH9_PUBPREK,
          careloc           = HH9_CARELOC,
          priorrel,
          hours             = HH9_HRS_WEEK_PROV,
          net_weekly_cost = HH9_WEEKLY_PAYMENT_TC,
          subsidy_weekly    = HH9_SUBSIDY
        ) %>%

        # 2019 only: care-type coding to 2024 rules (item C17)
        { if (nsece_year == 2019) recode_2019_center_coding(., children, households) else . } %>%

        # Status handling; add CARELOC and PRIORREL
        {
          status_cols <- list(
            regular         = list(miss_threshold = -2),
            headstart       = list(),
            pubprek         = list(),
            net_weekly_cost = list(),
            subsidy_weekly  = list(),
            careloc         = list(),
            priorrel        = list()
          )
          df <- .
          for (col in names(status_cols)) {
            args <- status_cols[[col]]
            status_col <- paste0(col, '_status')

            miss_threshold <- if (!is.null(args$miss_threshold)) args$miss_threshold else -1
            df[[status_col]] <- case_when(
              df[[col]] >= 0               ~ 'OK',
              df[[col]] >= miss_threshold   ~ 'MISS',
              TRUE                          ~ 'NIU'
            )

            df[[col]] <- case_when(
              df[[status_col]] == 'MISS' ~ NA,
              df[[status_col]] == 'NIU'  ~ 0,
              TRUE                       ~ df[[col]]
            )
          }
          df
        }

      # Usual-week care concept (Anna, 2026-11-24): regular arrangement w/ 0
      # reported hours -- calendar households' regular-not-last-week
      # providers, typical-week regular arrangements w/o hours -- counts as
      # care, hours from donor by predictive mean matching (2026-11-30, see
      # function). Puts calendar households on typical week's
      # usual-week concept (docs/nsece_2024/calendar_and_work_hours.md,
      # choices 1c, 2e)
      if (use_usual_week) providers <- impute_usual_week_hours(providers, nsece_hh, children, parent_units)
      if (!'hours_imputed' %in% names(providers)) providers$hours_imputed <- FALSE

      # Low/high center price cut: within-year weighted median (Anna,
      # 2026-11-24) -- follows any processing change (C17 coding, fills)
      center_price_cut <- get_center_price_cut(providers, children)
      cat('  Center price cut (weighted median, paid regular center care, children under 5): $',
          sprintf('%.2f', center_price_cut), '/hr\n', sep = '')

      providers <- providers %>%

        # Derive per-hour costs and categorize providers
        mutate(

          # Paid/free and hourly price
          paid_calc                = as.integer(net_weekly_cost > 0),
          net_hourly_cost        = if_else(hours > 0, net_weekly_cost / hours, NA),
          net_hourly_cost_status = if_else(hours == 0, 'MISS', net_weekly_cost_status),

          # Base provider groups from TOC (paper treats 4=center, 6=K-8)
          is_k8     = type_raw == 6,
          is_center = type_raw == 4,
          is_home   = type_raw %in% c(1, 2, 3),

          # is_other will be derived below using location/relationship.
          # Low/high center split on the household's own out-of-pocket price
          # per hour: the within-year weighted median (get_center_price_cut())
          # A payment of don't know / refused (-1 -> NA) is missing, not
          # unpaid: is_paid stays NA, so the arrangement gets no category and
          # the child is classified by its other arrangements, or is NA
          is_paid      = paid_calc == 1,
          is_lowprice  = is_center & is_paid & net_hourly_cost_status == 'OK' & net_hourly_cost <  center_price_cut,
          is_highprice = is_center & is_paid & net_hourly_cost_status == 'OK' & net_hourly_cost >= center_price_cut,

          # - "Home-Based": individual care (TOC 1-3), outside child's home, no prior relationship
          # - "Other":     individual care with in-home/prior-rel, OR org/irregular/unknown (TOC 5,7,8)
          in_child_home = careloc == 1,
          has_prior_rel = priorrel == 1,

          is_home_based = is_home & !in_child_home & !has_prior_rel,
          is_other_kind = (!is_center & !is_k8) & (!is_home | in_child_home | has_prior_rel),

          ecec_choice = case_when(
            is_k8                                               ~ 'K-8',
            is_center & !is_paid                                ~ 'Unpaid Center-Based',
            is_center & is_paid & is_lowprice                   ~ 'Low-Priced Center-Based',
            is_center & is_paid & is_highprice                  ~ 'High-Priced Center-Based',
            is_center & is_paid & !(is_lowprice | is_highprice) ~ NA,
            # Paid, unpaid, don't-know-cost home-based care: one market
            # sector (Harris Eppsteiner's merge; Anna, 2026-12-17 -- unpriced
            # stays Home-Based, out of price calcs via net_hourly_cost_status)
            is_home_based                                       ~ 'Home-Based',
            is_other_kind & !is_paid                            ~ 'Other Unpaid',
            is_other_kind &  is_paid                            ~ 'Other Paid',
            TRUE                                                ~ NA
          )
        )

      # Child-calendar hours w/ each rostered provider (2024 calendar
      # households; NA otherwise). Feeds non-regular fallback below.
      providers <- providers %>%
        left_join(
          if (!is.null(nsece_settings$files$calendar)) {
            child_calendar_provider_hours(estimation_info$paths$NSECE, nsece_settings)
          } else {
            tibble(hh_id = numeric(0), child_id = integer(0), provider_id = integer(0), cal_hrs = numeric(0))
          },
          by = c('hh_id', 'child_id', 'provider_id')
        )

      # ---- Child-level overlay ('Parent only' + hours buckets) ---------------
      # Priority ranking for primary care assignment when child has multiple arrangements.
      # Center-based care (including unpaid programs like Head Start/pre-K) ranks above
      # home-based and other care because we focus on policies affecting formal ECEC markets.
      category_priority <- c(
        'K-8',
        'High-Priced Center-Based',
        'Low-Priced Center-Based',
        'Unpaid Center-Based',
        'Home-Based',
        'Other Paid',
        'Other Unpaid'
      )

      # One arrangement per child: usable regular hours by category, else
      # non-regular rostered providers w/ 5+ child-calendar hours at their
      # calendar hours (Anna, 2026-11-23; 2024 calendar Parent Only children
      # under 5 w/ a working primary caregiver: 22-27% of hours w/ all parents
      # away are w/ a rostered provider; half of those not regular, nearly all
      # Other Unpaid -- archive npcg1123 pocal.R, poprov.R); then the Borowsky
      # method: privilege paid over unpaid (priority first), hours as
      # tie-break. No usable rows: Parent Only, or NA when the child's
      # provider rows are all NA in the key fields (assign_primary_care())
      enrollment <- assign_primary_care(children, providers, category_priority) %>%
        mutate(
          ecec_hours_choice = case_when(
            is.na(ecec_choice) ~ NA,
            hours == 0         ~ 'none',
            hours < 20         ~ 'pt',
            TRUE               ~ 'ft'
          )
        ) %>%
        select(hh_id, child_id, ecec_choice, hours, ecec_hours_choice) %>%
        arrange(hh_id, child_id)

      list(
        providers = providers,
        enrollment = enrollment
      )
    }

    # -- Assertions: NSECE data integrity after processing ----

    # Every child must appear in exactly one enrollment record (the primary
    # care arrangement). If the enrollment join + group_modify produced
    # duplicates, child_weight is silently double-counted in calibration.
    enrollment <- enrollment_data$enrollment
    n_enrollment_keys <- enrollment %>%
      distinct(hh_id, child_id) %>%
      nrow()
    stopifnot(n_enrollment_keys == nrow(enrollment))

    # Enrollment ecec_choice must only contain known categories or NA.
    # If the recode logic in the provider classification has a gap, an
    # unexpected value could slip through and break downstream RF training.
    # 'K-8' is a legitimate enrollment category here (school-age children
    # whose primary arrangement is school; produced by the provider
    # classification and ranked first in category_priority) even though it
    # is not one of the 7 model care choices.
    valid_ecec_choices <- c(
      'K-8',
      'High-Priced Center-Based', 'Low-Priced Center-Based',
      'Unpaid Center-Based', 'Home-Based',
      'Other Paid', 'Other Unpaid', 'Parent Only', NA_character_
    )
    stopifnot(all(enrollment$ecec_choice %in% valid_ecec_choices))

    # ecec_hours_choice must be {none, pt, ft, NA} only. Unexpected values
    # would create wrong columns in downstream pivots.
    stopifnot(all(enrollment$ecec_hours_choice %in% c('none', 'pt', 'ft', NA_character_)))

    # Parent unit (hh_id, parent_unit_id) must be unique after dedup.
    # If the distinct() call on line 432 didn't work as expected (e.g.,
    # .keep_all = T kept the wrong row), keys would be duplicated.
    n_pu_keys <- parent_units %>%
      distinct(hh_id, parent_unit_id) %>%
      nrow()
    stopifnot(n_pu_keys == nrow(parent_units))

    # Most children should have a parent_unit_id after the join. A modest NA
    # share is expected: some children have no assignable parent unit in the
    # household roster (e.g. grandparent-headed households) and drop from
    # parent-unit-based analysis by design (~4% in the reference 2019 data).
    # A large NA share indicates the parent_unit assignment logic broke.
    n_na_pu <- sum(is.na(children$parent_unit_id))
    na_pu_share <- n_na_pu / nrow(children)
    cat('  Children without an assignable parent unit: ', n_na_pu, ' of ',
        nrow(children), ' (', round(100 * na_pu_share, 1), '%)\n', sep = '')
    if (na_pu_share > 0.10) {
      stop('run_nsece_processing: ', round(100 * na_pu_share, 1), '% of children ',
           'have NA parent_unit_id (expected ~4%). The parent_unit assignment ',
           'join has likely broken; inspect the household roster processing.')
    }

    # Typical-week children (2024 HH9_METH_QUEXVERSION 2, 3) keep reported
    # care -- usual-week concept puts both versions on same week, no fill
    # (Anna, 2026-11-30; calendar forest dropped)
    enrollment_out <- enrollment_data$enrollment

    # Return as list
    list(
      households         = households,
      household_members  = household_members,
      children           = children,
      parent_units       = parent_units,
      providers          = enrollment_data$providers,
      enrollment         = enrollment_out
    )
  }

  # Write processed NSECE household data
  processed_nsece_hh %>%
    names() %>%
    walk(
      .f = function(table_name) {
        estimation_info$paths$data %>%
          file.path(paste0('nsece_', table_name, '_', nsece_year, '.csv')) %>%
          fwrite(processed_nsece_hh[[table_name]], file = ., na = 'NA')
      }
    )


  # --- SECTION 2: Process provider (supply-side) NSECE data ---
  # Must run BEFORE price model training to get supply-side prices
  cat('Processing', nsece_year, 'NSECE supply data...\n')

  # Read center-based provider, home-based provider, and ECEC workforce surveys
  nsece_cb <- read_nsece_file(estimation_info$paths$NSECE, nsece_settings, 'center')
  nsece_hb <- read_nsece_file(estimation_info$paths$NSECE, nsece_settings, 'home')
  nsece_wf <- read_nsece_file(estimation_info$paths$NSECE, nsece_settings, 'workforce')

  # Home-based staff hours for FTE staffing (Anna, 2026-11-23; as Stanford
  # white paper sec. 3.3). Owner = weekly hours open (Mon-Fri HRSOPEN, cap
  # 60). Hours per helper = midpoints of STAFF_PRCNT_UNDER10HRS / OVER30HRS
  # buckets (5, 20, 40 h). NA where not reported -- filled for listed
  # providers by regression (fill_hb_hours(); Anna, 2026-12-08; was weighted
  # means), same values in home_inputs and Stanford mix. Listed providers:
  # owner ~49 h, helper ~24 h (2024); staff per child vs headcount -4% no BA,
  # -2% BA (2024), -6%, -1% (2019) (archive npcg1123 hbfte.R)
  hb_hours <- {
    open_cols <- grep('^HB9_HRSOPEN_R_(MON|TUE|TUES|WED|THU|THURS|FRI)$', names(nsece_hb), value = TRUE)
    oh <- as.matrix(as.data.frame(lapply(nsece_hb[open_cols], as.numeric)))
    oh[!is.finite(oh) | oh < 0] <- NA
    u10 <- as.numeric(nsece_hb$HB9_STAFF_PRCNT_UNDER10HRS)
    o30 <- as.numeric(nsece_hb$HB9_STAFF_PRCNT_OVER30HRS)
    tibble(
      hb_id      = nsece_hb$HB9_METH_CASEID,
      own_hrs    = if_else(rowSums(!is.na(oh)) > 0, pmin(60, rowSums(oh, na.rm = TRUE)), NA_real_),
      helper_hrs = if_else(u10 >= 0 & o30 >= 0 & u10 + o30 <= 100,
                           (u10 * 5 + (100 - u10 - o30) * 20 + o30 * 40) / 100, NA_real_)
    )
  }
  hb_hours <- fill_hb_hours(nsece_hb, hb_hours)

  # 2019 centers answering "don't know" to whether families pay (FAMPAY = 3):
  # NORC flags every age -8 ("no families pay"), which 1a reads as free. They
  # look like paying centers (77% report tuition revenue, 26% for profit) and
  # have no posted rate, so missing price, as 2024 already does (flag 3, as
  # harmonize_nsece_2024_centers() sets). Crosswalk mismatch item 1. Runs
  # before admin split -- admin centers w/ FAMPAY = 3 then stay out of every
  # sector too (were Unpaid until Codex NSECE-03, 2026-12-18)
  if (nsece_year == 2019) {
    for (rate_age in c('INF', '2YR', '3YR', '4YR')) {
      flag_col <- paste0('CB9_B1_3A_AGERATE_', rate_age, '_R')
      dk_free  <- nsece_cb$CB9_B1_3_FAMPAY %in% 3 & nsece_cb[[flag_col]] %in% -8
      nsece_cb[[flag_col]] <- if_else(dk_free, 3, nsece_cb[[flag_col]])
    }
    cat('  Centers w/ don\'t-know family pay, free flag -> missing price:',
        sum(nsece_cb$CB9_B1_3_FAMPAY %in% 3), '| admin-data:',
        sum(nsece_cb$CB9_B1_3_FAMPAY %in% 3 & nsece_cb$CB9_METH_DATA_SOURCE %in% 2), '\n')
  }

  # Administrative-data centers (CB9_METH_DATA_SOURCE = 2: public-school
  # programs built from administrative records, 483 in 2019, 1,141 in 2024)
  # have no prices, classroom data, or workforce data -- their workforce
  # records are empty placeholders. Set aside here, out of price medians,
  # classroom, workforce paths; rejoin supply below w/ own staff count
  # (admin_supply): free ones Unpaid Center-Based, paying ones Low/High by
  # split; 2024 imputed counts refit (Anna, 2026-11-12, memo of
  # 2026-11-13). Dropping them would give public-school
  # programs interviewed-center staffing: 0.17-0.23 staff per FTE child
  # vs their 0.11-0.14 (check 08).
  # See docs/nsece_2019_to_2024_crosswalk.md, Administrative-data centers.
  nsece_cb_admin <- nsece_cb %>% filter(CB9_METH_DATA_SOURCE %in% 2)
  nsece_cb       <- nsece_cb %>% filter(!(CB9_METH_DATA_SOURCE %in% 2))
  cat('  Administrative-data centers set aside (rejoin supply below):', nrow(nsece_cb_admin), '\n')

  # Weekly posted rates above $2,000 ($50/hr at 40 hours): unit errors --
  # monthly or yearly amounts entered as weekly (38 cells w/ enrollment in
  # 2019, up to $146,000; 8 in 2024). Sector prices are means, so they lift
  # the 2019 High-priced residual $1.40. Set to -20 (own missing code -- 2019
  # -2 stays NORC's censoring code, filled below), both years. Crosswalk
  # mismatch item 2.
  for (rate_age in c('INF', '2YR', '3YR', '4YR')) {
    rate_col <- paste0('CB9_STDRATE_WKLY_', rate_age)
    too_high <- !is.na(nsece_cb[[rate_col]]) & nsece_cb[[rate_col]] > 2000
    cat('  Weekly rates above $2,000 set to missing,', rate_age, ':', sum(too_high), '\n')
    nsece_cb[[rate_col]] <- if_else(too_high, -20, nsece_cb[[rate_col]])
  }

  # NORC censors posted rates at 5th, 95th percentile of each pay unit, per
  # age: 2019 deletes them (-2), 2024 sets them to the cap value. Both years:
  # each censored rate gets lognormal mean beyond its cut, so cell keeps its
  # sector (low tail Low-priced, high tail High-priced) instead of dropping
  # out (2019) or pricing at the cap (2024). Anna, 2026-11-06; crosswalk
  # mismatch item 4.
  nsece_cb <- fill_censored_rates(nsece_cb, nsece_year, estimation_info$paths$NSECE)

  supply_params <- {

    processed_centers <- {
      enroll_cols   <- grep('^CB9_ENRL_(INF|1YR|2YR|3YR|4YR|5YR)$',    names(nsece_cb), value = T)
      ft_share_cols <- grep('^CB9_ENRL_FT_(INF|1YR|2YR|3YR|4YR|5YR)$', names(nsece_cb), value = T)
      price_cols    <- grep('^CB9_STDRATE_WKLY_(INF|2YR|3YR|4YR)$',    names(nsece_cb), value = T)
      flag_cols     <- grep('^CB9_B1_3A_AGERATE_(INF|2YR|3YR|4YR)_R$', names(nsece_cb), value = T)

      processed_nsece_cb <- nsece_cb %>%

        # Reshape long in age group, wide in variable
        select(
          id               = CB9_METH_CASEID,
          center_weight    = CB9_METH_WEIGHT,
          all_of(enroll_cols),
          all_of(ft_share_cols),
          all_of(price_cols),
          all_of(flag_cols)
        ) %>%
        pivot_longer(
          cols          = all_of(c(enroll_cols, ft_share_cols, price_cols, flag_cols)),
          names_to      = c('.value', 'age_bin'),
          names_pattern = '^CB9_(.+?)_(INF|1YR|2YR|3YR|4YR|5YR)(?:_R)?$'
        ) %>%

        # Encode types of missingness for price
        mutate(
          price_status = case_when(
            is.na(STDRATE_WKLY) ~ 'NIU',
            ENRL ==  0          ~ 'NIU',
            B1_3A_AGERATE == -8 ~ 'FREE',
            B1_3A_AGERATE ==  2 ~ 'NORATE',
            STDRATE_WKLY  == -1 ~ 'MISS',
            STDRATE_WKLY  == -2 ~ 'MISS',
            # Any other reserve code (e.g. 2024 -9, no rate / no family pays)
            # is not a price. Only -20 (over $2,000, above) reaches this line
            # in the 2019 or 2024 public files (src/misc/nsece_2024_checks/
            # 06_supply_checks.py); a negative value here would be read as a price.
            STDRATE_WKLY  <   0 ~ 'MISS',
            T                   ~ 'OK'
          ),

          # Scale to hourly
          price = case_when(
            price_status == 'OK'   ~ STDRATE_WKLY / 40,
            price_status == 'FREE' ~ 0,
            T                      ~ NA
          )
        ) %>%

        # Aggregate to three age groups
        group_by(
          id,
          age_bin = case_when(
            age_bin %in% c('INF', '1YR') ~ '0-1',
            age_bin %in% c('2YR', '3YR') ~ '2-3',
            age_bin %in% c('4YR', '5YR') ~ '4-5',
          )
        ) %>%

        # Aggregation rules
        summarise(
          center_weight = mean(center_weight),

          # Enrollment is a simple sum
          enrollment = sum(ENRL),

          # For FT share, use nonmissing values where possible
          share_ft = case_when(
            all(ENRL_FT < 0) ~ 0,
            any(ENRL_FT < 0) ~ mean(ENRL_FT[ENRL_FT >= 0]) / 100,
            T                ~ mean(ENRL_FT) / 100
          ),

          # For price, NAs are for 1 and 5 only, so use other value. For 2-3, use simple mean of
          # nonmissing (-1, -2). This is the first layer of aggregation.
          price = case_when(
            all(is.na(price)) ~ NA,
            T                 ~ mean(price, na.rm = T)
          ),
          .groups = 'drop'
        ) %>%

        # Express enrollment in FTE terms
        mutate(
          enrollment_fte = 1 * (enrollment * share_ft) + 0.5 * (enrollment * (1 - share_ft))
        ) %>%
        select(id, center_weight, age_bin, enrollment, enrollment_fte, price)


      # Classify production into one of three types. First, calculate median price
      medians <- processed_nsece_cb %>%
        filter(
          !is.na(price),
          price > 0
        ) %>%
        group_by(age_bin) %>%
        summarise(
          median = wtd.quantile(
            x      = price,
            weight = center_weight * enrollment_fte,
            probs  = 0.5
          )
        )

      # Then do classification
      classified <- processed_nsece_cb %>%
        left_join(medians, by = 'age_bin') %>%
        mutate(
          ecec_choice = case_when(
            is.na(price)    ~ NA,
            price == 0      ~ 'Unpaid Center-Based',
            price < median  ~ 'Low-Priced Center-Based',
            price >= median ~ 'High-Priced Center-Based'
          ),
          .after = age_bin
        )

      # Cells w/ children but no price (not free) -> split Low / High
      # (fill_unpriced_center_cells(); Anna, 2026-12-08; were left out of
      # every sector). cell_share = share of cell in row (1 unless split)
      fill_unpriced_center_cells(classified, nsece_cb, seed = random_seed_base + 1211)
    }

    processed_classrooms <- {
      nsece_cb %>%
        select(
          id               = CB9_METH_CASEID,
          classroom_weight = CB9_WEIGHT_CLSM,
          enrollment       = CB9_F3_ENROLL_TC,
          n_teacher        = CB9_F3_TEACH_TC,
          n_assistant      = CB9_F3_ASSIST_TC,
          age_youngest     = CB9_F3_YOUNGMONTHS_R,
          head_start_flag  = CB9_F15_CHILD_FUND_HS_IND,
          public_pk_flag   = CB9_F16_CHILD_FUND_PK_IND
        ) %>%

        # Handle missing values (-1 = DK/Ref, -8 = ADMIN -> NA, 0+ = keep)
        mutate(across(
          c(enrollment, n_teacher, n_assistant, age_youngest, head_start_flag, public_pk_flag),
          recode_admin_na
        )) %>%

        # Derive variables
        mutate(

          # Staffing ratio
          child_per_staff = enrollment / (n_teacher + n_assistant),

          # Map average age to age bin
          age_bin = case_when(
            floor(age_youngest / 12) %in% 0:1 ~ '0-1',
            floor(age_youngest / 12) %in% 2:3 ~ '2-3',
            floor(age_youngest / 12) %in% 4:5 ~ '4-5',
            T                                 ~ NA
          )
        )
    }

    processed_wf <- {
      nsece_wf %>%

        # Recode missings
        mutate(

          # Wage rate
          wage_status = case_when(
            WF9_WORK_WAGE >  0  ~ 'OK',
            WF9_WORK_WAGE == -1 ~ 'MISS',
            TRUE                ~ 'ADMIN'
          ),
          wage = recode_missing_admin_to_na(WF9_WORK_WAGE, wage_status),

          # Wage imputation flag
          wage_imputed = pmin(WF9_WORK_WAGE_IMP, 1),
          wage_imputed_status = case_when(
            wage_imputed >= 0  ~ 'OK',
            wage_imputed == -8 ~ 'ADMIN'
          ),
          wage_imputed = recode_missing_admin_to_na(wage_imputed, wage_imputed_status),

          # Role
          role_status = case_when(
            WF9_WORK_ROLE %in% c(1, 2, 3) ~ 'OK',
            WF9_WORK_ROLE == -1           ~ 'MISS',
            TRUE                          ~ 'ADMIN'
          ),
          role = recode_missing_admin_to_na(WF9_WORK_ROLE, role_status),


          # Highest education
          college_status = case_when(
            WF9_CHAR_EDUC > 0   ~ 'OK',
            WF9_CHAR_EDUC == -1 ~ 'MISS',
            TRUE                ~ 'ADMIN'
          ),
          college = case_when(
            WF9_CHAR_EDUC %in% c(7, 8)          ~ 1,   # BA or Grad/Prof
            WF9_CHAR_EDUC %in% c(1, 3, 4, 5, 6) ~ 0,   # < BA (per your mapping)
            TRUE                                ~ NA
          ),
          college = recode_missing_admin_to_na(college, college_status),

          # FT/PT indicator
          ft_status = case_when(
            WF9_WORK_FT %in% c(1, 2) ~ 'OK',
            WF9_WORK_FT == -1        ~ 'MISS',
            TRUE                     ~ 'ADMIN'
          ),
          ft = case_when(
            WF9_WORK_FT == 1 ~ 1,
            WF9_WORK_FT == 2 ~ 0.5,
            TRUE             ~ NA
          ),
          ft = recode_missing_admin_to_na(ft, ft_status)
        ) %>%

        # Return only variables needed for later averages
        select(
          id            = CB9_METH_CASEID,
          worker_id     = WF9_METH_CASEID,
          worker_weight = WF9_METH_WEIGHT,
          role, role_status,
          college, college_status,
          wage, wage_status,
          wage_imputed, wage_imputed_status,
          ft, ft_status
        )
    }

    wage_rates <- {
      processed_wf %>%
        filter(
          !is.na(college),
          !is.na(wage),
          role %in% 1:2
        ) %>%
        group_by(college) %>%
        summarise(wage = weighted.mean(wage, worker_weight)) %>%
        arrange(college) %>%
        pull(wage) %>%
        set_names(c('no_ba', 'ba'))
    }

    center_inputs <- {
      # Calculate worker attributes
      worker_totals <- processed_wf %>%
        left_join(
          processed_classrooms %>%
            select(id, classroom_weight, age_bin),
          by = 'id'
        ) %>%
        left_join(
          processed_centers %>%
            select(id, age_bin, ecec_choice, cell_share),
          by = c('id', 'age_bin'),
          # split unpriced cells: two rows (Low, High) per id x age_bin --
          # each worker joins both, cell_share weights sum to 1
          relationship = 'many-to-many'
        ) %>%
        left_join(
          nsece_cb %>%
            select(id = CB9_METH_CASEID, pubsch = CB9_METH_PUBSCHFLAG),
          by = 'id'
        ) %>%
        filter(
          role %in% 1:2,
          !is.na(age_bin),
          !is.na(ecec_choice),
          !is.na(college),
          !is.na(ft)
        ) %>%
        mutate(is_pubsch = as.numeric(pubsch %in% 1)) %>%
        group_by(ecec_choice, age_bin) %>%
        # cell_share -- split unpriced cells' workers go Low / High w/ children
        summarise(
          ba           = sum(college        * ft * worker_weight * cell_share),
          no_ba        = sum((college == 0) * ft * worker_weight * cell_share),
          ba_pubsch    = sum(is_pubsch * college        * ft * worker_weight * cell_share),
          no_ba_pubsch = sum(is_pubsch * (college == 0) * ft * worker_weight * cell_share),
          .groups = 'drop'
        )

      # Calculate total enrollment by age and price
      center_totals <- processed_centers %>%
        filter(
          !is.na(ecec_choice)
        ) %>%
        group_by(ecec_choice, age_bin) %>%
        summarise(
          price          = weighted.mean(price, center_weight * enrollment_fte, na.rm = T),
          enrollment_fte = sum(enrollment_fte * center_weight),
          .groups = 'drop'
        )

      # Join labor input and output to calculate input ratios
      center_totals %>%
        left_join(
          worker_totals %>%
            select(-ends_with('share')),
          by = c('ecec_choice', 'age_bin')
        ) %>%
        group_by(ecec_choice) %>%
        summarise(
          price    = weighted.mean(price, enrollment_fte),
          across(
            .cols = c(enrollment_fte, ba, no_ba, ba_pubsch, no_ba_pubsch),
            .fns  = sum
          )
        ) %>%
        mutate(
          ba_ratio    = ba    / enrollment_fte,
          no_ba_ratio = no_ba / enrollment_fte,
          labor_cost  = wage_rates['ba'] * ba_ratio + wage_rates['no_ba'] * no_ba_ratio,
          residual    = if_else(price > 0, price - labor_cost, NA)
        )
    }

    # Administrative-data centers (public-school programs mostly, 0.11-0.14
    # staff per FTE child vs 0.17-0.23 for interviewed centers) join supply,
    # both years: free ones (no family pays) Unpaid Center-Based; paying ones
    # (179 in 2024, 13 in 2019) Low/High, split by FTE share of interviewed
    # paying public-school centers in each (72/28 in 2024) -- no price in
    # 2024 file, so price-based sector unknown; 2019 uses same rule. Paying
    # ones add enrollment, staff only, not price. Don't-know payment (32 in
    # 2024) stays out, as for interviewed centers.
    # Staff come from own total staff count (CB9_STAFF_TYPE_TOTAL_NUM, only
    # staff item 2024 admin records carry). In 2019 that count equals their
    # 0-5 classroom staff (178 records w/ both), no imputation flag. In 2024
    # NORC imputed it for 623 of 1,141 (CB9_ADMIN_STAFF_IMP = 1: enrollment x
    # district ratio, 0.11 where no district center reported) -- too high for
    # large centers. Those counts refit (Anna, 2026-11-17): random forest
    # (ranger, as model's other forests; 300 trees, leaf 10, center weights)
    # of log(staff per child 0-5) on log 0-5 enrollment, funding items
    # (federal funds, state funds, funding-source mix, state/local pre-K
    # source), community poverty density, urban density; fit on admin
    # centers w/ count from records (IMP = 0), out-of-bag smearing
    # retransform. Holdout tests (cluster nsece_evidence/admincv1116,
    # 10 folds x 20, held-out programs reweighted to look like imputed ones):
    # error 0.53 in log staff per child vs 0.57 log size alone; reweighted
    # total +2% (bootstrap SE 7%); refit total 9.2% below NORC's in model run
    # (seed 1117; 11% in holdout runs). Replaces
    # 2026-11-12 least-squares fit on size bins + funding -- overstated
    # reweighted total by 10% (SE 6%, too high in 98% of draws). No region
    # -- 18 of 518 record counts in Northeast vs 178 of 623 imputed; forests
    # on every item overstate reweighted total by ~7%.
    # Headcount -> FTE, BA split: from teachers and assistants of interviewed
    # public-school centers w/ same payment status (free: FAMPAY = 2, group
    # free admin programs most resemble -- in 2019 all children 3-5 vs 97%;
    # BA share 68.5% 2019, 69.6% 2024; paying: FAMPAY = 1). No admin source
    # for either. Centers w/o valid count take group's staff per FTE child.
    admin_supply <- {
      ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
      n    <- nrow(nsece_cb_admin)
      col  <- function(x) if (x %in% names(nsece_cb_admin)) as.numeric(nsece_cb_admin[[x]]) else rep(NA_real_, n)

      flag_cols <- grep('^CB9_B1_3A_AGERATE_(INF|2YR|3YR|4YR)_R$', names(nsece_cb_admin), value = T)
      flags     <- as.matrix(nsece_cb_admin[flag_cols])
      free      <- rowSums(flags == -8, na.rm = T) > 0
      paying    <- !free & (rowSums(flags == 1 | flags == 2, na.rm = T) > 0 | col('CB9_B1_3_FAMPAY') %in% 1)

      # FTE enrollment under 6 -- by age where file has it (2019; full-time
      # share unknown counts part time, as 1a's age-bin rule), else total
      # 0-5 enrollment w/ full-time share from ADMIN_ care items (2024)
      fte_by_age  <- rep(0, n)
      head_by_age <- rep(0, n)
      for (age in ages) {
        enrl <- col(paste0('CB9_ENRL_', age))
        ft   <- col(paste0('CB9_ENRL_FT_', age))
        enrl <- if_else(!is.na(enrl) & enrl > 0, enrl, 0)
        s    <- if_else(!is.na(ft) & ft >= 0, ft / 100, 0)
        fte_by_age  <- fte_by_age + enrl * (s + 0.5 * (1 - s))
        head_by_age <- head_by_age + enrl
      }
      # Full-time share where only total known: 2024 forest on offering,
      # size, center_cov items (predict_admin_ft_share(); Anna, 2026-12-08);
      # 2019 offering rule 1 / 0 / 0.5 (by-age counts cover nearly all)
      full <- col('CB9_ADMIN_FULLTIME_CARE')
      part <- col('CB9_ADMIN_PARTTIME_CARE')
      s    <- if (nsece_year == 2024) {
        predict_admin_ft_share(nsece_cb, nsece_cb_admin, seed = random_seed_base + 1212)
      } else {
        case_when(
          full %in% 1 & part %in% 2 ~ 1,
          full %in% 2 & part %in% 1 ~ 0,
          TRUE                      ~ 0.5
        )
      }
      total <- col('CB9_ENRL_0TO5')
      fte   <- case_when(
        fte_by_age > 0               ~ fte_by_age,
        !is.na(total) & total > 0    ~ total * (s + 0.5 * (1 - s)),
        TRUE                         ~ 0
      )
      use_s <- !(fte_by_age > 0) & !is.na(total) & total > 0
      cat('  Administrative-data full-time share used for', sum(use_s), 'centers (total only) | mean',
          if (any(use_s)) round(mean(s[use_s]), 3) else 'none', '\n')

      staff <- col('CB9_STAFF_TYPE_TOTAL_NUM')
      w     <- nsece_cb_admin$CB9_METH_WEIGHT

      # 2024: refit NORC-imputed staff counts (2019 file has no flag)
      imp <- col('CB9_ADMIN_STAFF_IMP')
      if (any(imp %in% 1)) {
        kids   <- if_else(!is.na(total) & total >= 0, total, head_by_age)
        # Factor w/ first level as base; codes outside levels -> base
        lvl    <- function(x, levels) factor(if_else(x %in% levels, x, levels[1]), levels = levels)
        # Factor of codes; missing -> own level
        cat_f  <- function(x) factor(if_else(is.na(x), -99, x))
        fit_df <- tibble(
          lk      = log(pmax(kids, 1)),
          fed     = lvl(col('CB9_RVNU_GOVT_FEDERAL'), c(2, 1)),
          state   = lvl(col('CB9_RVNU_GOVT_STATE'), c(2, 1)),
          mix     = lvl(col('CB9_RVNU_CENTER_FUND_COMBO'), c(2, 4, 6, 8, 7)),
          pk      = lvl(col('CB9_RVNU_PK_STATE_LOC'), c(3, 1, 2, -1)),
          poverty = cat_f(col('CB9_COMM_POVERTY_DENSITY')),
          urban   = cat_f(col('CB9_COMM_URBAN_DENSITY'))
        )
        fit_rows <- imp %in% 0 & !is.na(staff) & staff > 0 & !is.na(kids) & kids > 0 & !is.na(w) & w > 0
        y        <- log(staff[fit_rows] / kids[fit_rows])
        fit      <- ranger(
          y = y, x = as.data.frame(fit_df[fit_rows, ]), case.weights = w[fit_rows],
          # 500 trees, mtry half, min node 5 -- 2026-12-08 settings test
          num.trees = ADMIN_STAFF_RF_NUM_TREES, min.node.size = ADMIN_STAFF_RF_MIN_NODE_SIZE,
          mtry = ceiling(ncol(fit_df) / 2), seed = 1117, num.threads = 1
        )
        oob      <- !is.na(fit$predictions)
        smear    <- weighted.mean(exp(y[oob] - fit$predictions[oob]), w[fit_rows][oob])
        refit    <- imp %in% 1 & !is.na(kids) & kids > 0
        new_staff <- kids[refit] * exp(predict(fit, data = as.data.frame(fit_df[refit, ]), num.threads = 1)$predictions) * smear
        cat('  Administrative-data staff counts refit (NORC-imputed):', sum(refit), 'of', sum(imp %in% 1),
            '| fit on', sum(fit_rows), 'from records | weighted total vs NORC:',
            sprintf('%+.1f%%', 100 * (sum(new_staff * w[refit]) / sum(staff[refit] * w[refit]) - 1)), '\n')
        staff[refit] <- new_staff
      }

      # Totals for one payment group: FTE children, BA / no-BA staff FTE
      pubsch_admin <- col('CB9_METH_PUBSCHFLAG') %in% 1
      group_totals <- function(in_group, fampay, label) {
        keep  <- in_group & fte > 0
        valid <- keep & !is.na(staff) & staff >= 0
        staff_per_fte <- sum((staff * w)[valid]) / sum((fte * w)[valid])
        fte_total     <- sum((fte * w)[keep])
        pubsch_share  <- if (fte_total > 0) sum((fte * w)[keep & pubsch_admin]) / fte_total else 0
        pub_workers <- processed_wf %>%
          filter(
            id %in% nsece_cb$CB9_METH_CASEID[nsece_cb$CB9_METH_PUBSCHFLAG %in% 1 & nsece_cb$CB9_B1_3_FAMPAY %in% fampay],
            role %in% 1:2,
            !is.na(college),
            !is.na(ft)
          )
        ft_factor <- weighted.mean(pub_workers$ft, pub_workers$worker_weight)
        ba_share  <- weighted.mean(pub_workers$college, pub_workers$ft * pub_workers$worker_weight)
        staff_fte <- staff_per_fte * ft_factor * fte_total
        cat('  Administrative-data centers,', label, ':', sum(keep), 'of', n, '(staff count valid for', sum(valid), ')\n')
        cat('    FTE children:', round(fte_total), '| staff per FTE child:', round(staff_per_fte * ft_factor, 4),
            '(headcount', round(staff_per_fte, 4), 'x FTE factor', round(ft_factor, 3), ') | BA share:',
            round(ba_share, 3), '| public-school share:', round(pubsch_share, 3), '\n')
        c(
          enrollment_fte = fte_total,
          ba             = staff_fte * ba_share,
          no_ba          = staff_fte * (1 - ba_share),
          ba_pubsch      = staff_fte * ba_share * pubsch_share,
          no_ba_pubsch   = staff_fte * (1 - ba_share) * pubsch_share
        )
      }

      # Low share of paying admin programs: FTE share of interviewed paying
      # public-school centers in Low-priced sector
      pay_pub <- processed_centers %>%
        filter(
          id %in% nsece_cb$CB9_METH_CASEID[nsece_cb$CB9_METH_PUBSCHFLAG %in% 1 & nsece_cb$CB9_B1_3_FAMPAY %in% 1],
          ecec_choice %in% c('Low-Priced Center-Based', 'High-Priced Center-Based')
        )
      low_share <- with(pay_pub, sum((enrollment_fte * center_weight)[ecec_choice == 'Low-Priced Center-Based']) /
                                 sum(enrollment_fte * center_weight))

      free_tot <- group_totals(free,   2, 'free -> Unpaid Center-Based')
      pay_tot  <- if (any(paying & fte > 0)) group_totals(paying, 1, 'families pay -> Low/High') else
        c(enrollment_fte = 0, ba = 0, no_ba = 0, ba_pubsch = 0, no_ba_pubsch = 0)
      cat('    Paying admin programs split', sprintf('%.1f%% Low / %.1f%% High', 100 * low_share, 100 * (1 - low_share)),
          '(interviewed paying public-school FTE)\n')

      list(
        'Unpaid Center-Based'      = free_tot,
        'Low-Priced Center-Based'  = pay_tot * low_share,
        'High-Priced Center-Based' = pay_tot * (1 - low_share)
      )
    }

    # Pool admin centers into sector rows: ratios become staff-weighted
    # averages; enrollment_fte (-> hours_by_sector, L_0) gains their FTE
    # children; prices unchanged; residual recomputed from new labor cost
    add <- function(sector, item) {
      sapply(sector, function(s) if (s %in% names(admin_supply)) admin_supply[[s]][[item]] else 0)
    }
    center_inputs <- center_inputs %>%
      mutate(
        add_fte        = add(ecec_choice, 'enrollment_fte'),
        add_ba         = add(ecec_choice, 'ba'),
        add_no_ba      = add(ecec_choice, 'no_ba'),
        add_ba_pub     = add(ecec_choice, 'ba_pubsch'),
        add_no_ba_pub  = add(ecec_choice, 'no_ba_pubsch'),
        ba_ratio       = (ba_ratio * enrollment_fte + add_ba) / (enrollment_fte + add_fte),
        no_ba_ratio    = (no_ba_ratio * enrollment_fte + add_no_ba) / (enrollment_fte + add_fte),
        ba             = ba + add_ba,
        no_ba          = no_ba + add_no_ba,
        ba_pubsch      = ba_pubsch + add_ba_pub,
        no_ba_pubsch   = no_ba_pubsch + add_no_ba_pub,
        enrollment_fte = enrollment_fte + add_fte,
        labor_cost     = wage_rates['ba'] * ba_ratio + wage_rates['no_ba'] * no_ba_ratio,
        residual       = if_else(price > 0, price - labor_cost, NA)
      ) %>%
      select(-add_fte, -add_ba, -add_no_ba, -add_ba_pub, -add_no_ba_pub)

    home_inputs <- {
      # Get price from household side (we lack sufficient info to do an enrollment-
      # weighted average on this side). Total paid / total hours, child weights
      # (Anna, 2026-11-19) -- mean of each arrangement's hourly price rose 38%
      # 2019-2024 (SE 25 pts), driven by high hourly prices on short part-time
      # arrangements; ratio of totals +18% (SE 16 pts), near CPI-U +23%.
      price_home <- processed_nsece_hh$children %>%
        left_join(
          processed_nsece_hh$providers,
          by = c('hh_id', 'child_id')
        ) %>%
        # Supply price from PAID users only; unpaid Home-Based users enter
        # through zero price wedge, don't-know cost ones not at all
        filter(
          ecec_choice == 'Home-Based',
          is_paid %in% TRUE,
          !hours_imputed %in% TRUE,   # filled hours out of prices (D14)
          age < 5,
          net_hourly_cost_status == 'OK'
        ) %>%
        summarise(price = sum(net_weekly_cost * child_weight) / sum(hours * child_weight)) %>%
        pull()

      nsece_hb %>%
        select(
          hb_id               = HB9_METH_CASEID,
          hb_weight           = HB9_METH_WEIGHT,
          listed_source       = HB9_METH_SAMPLE_SOURCE,
          paid                = HB9_PRGM_PAID,
          enrollment          = HB9_ENRL_TOTAL,
          resp_college        = HB9_CAREER_EDUC,
          n_helpers           = HB9_H2_NUMHELP,
          helpers_pct_college = HB9_STAFF_EDUC_PRCNT_4YR
        ) %>%

        # Drop all the true missings
        filter(
          enrollment >= 0,
          resp_college > 0,
          n_helpers > -4,
          helpers_pct_college != -1, helpers_pct_college != -3
        ) %>%

        # Restrict to listed (licensed/regulated) providers only
        # These are the providers eligible for policy subsidies
        # HB9_METH_SAMPLE_SOURCE: 1 = Unlisted, 2 = Listed
        # Note: Listed implies paid (licensed providers are businesses by definition).
        # Testing confirmed adding explicit paid==1 filter changes ratios by <1%.
        filter(listed_source == 2) %>%

        # FTE staff (hb_hours above): (owner hours + helpers x hours per
        # helper) / 40, split by BA. Unreported hours filled in hb_hours
        # (fill_hb_hours()).
        left_join(hb_hours, by = 'hb_id') %>%
        mutate(
          n_helpers  = if_else(n_helpers == -2, 0, n_helpers),
          pct_ba     = pmax(helpers_pct_college, 0) / 100,
          own_ba     = as.integer(resp_college >= 6),
          helper_hrs = if_else(n_helpers > 0, helper_hrs, 0),
          n_ba       = (own_ba * own_hrs + n_helpers * pct_ba * helper_hrs) / 40,
          n_no_ba    = ((1 - own_ba) * own_hrs + n_helpers * (1 - pct_ba) * helper_hrs) / 40
        ) %>%

        # Get weighted totals. Provider weights make the home-based labor
        # stock and hours national totals, like the center side; unweighted
        # sums made home-based care under 1% of L_0 instead of 7-16%.
        summarise(
          enrollment = sum(enrollment * hb_weight),
          ba         = sum(n_ba       * hb_weight),
          no_ba      = sum(n_no_ba    * hb_weight),
        ) %>%
        mutate(

          # Rename to enrollment_fte for consistency with center-based
          # (home-based enrollment is treated as FTE)
          enrollment_fte = enrollment,

          # Calculate labor input ratios
          ba_ratio    = ba    / enrollment_fte,
          no_ba_ratio = no_ba / enrollment_fte,

          # Calculate labor cost
          labor_cost = wage_rates['ba'] * ba_ratio + wage_rates['no_ba'] * no_ba_ratio,

          # Calculate residual revenue
          price    = price_home,
          residual = price - labor_cost,

          ecec_choice = 'Home-Based'

        )
    }

    # Employer labor-cost multipliers (LABOR_COST_MULTIPLIERS, derived in
    # src/misc/make_labor_cost_multipliers.R; on by default). Unit labor cost =
    # multiplier x payroll; staff ratios, L_0 stay in worker hours. Base-year
    # prices unchanged -- residual absorbs change. Center multipliers blend
    # private vs public-school staff shares per sector x education group;
    # home-based multipliers blend owner vs helper hours of listed providers.
    if (use_labor_cost_multipliers) {
      m <- LABOR_COST_MULTIPLIERS
      m_center <- blend_center_labor_multipliers(
        no_ba_total  = center_inputs$no_ba,
        ba_total     = center_inputs$ba,
        no_ba_pubsch = center_inputs$no_ba_pubsch,
        ba_pubsch    = center_inputs$ba_pubsch,
        m            = m
      )
      hb_mix <- nsece_hb %>%
        filter(HB9_METH_SAMPLE_SOURCE == 2, HB9_ENRL_TOTAL >= 0, HB9_CAREER_EDUC > 0, HB9_H2_NUMHELP > -4,
               HB9_STAFF_EDUC_PRCNT_4YR != -1, HB9_STAFF_EDUC_PRCNT_4YR != -3) %>%
        mutate(n_helpers = if_else(HB9_H2_NUMHELP == -2, 0, HB9_H2_NUMHELP),
               pct_ba    = pmax(HB9_STAFF_EDUC_PRCNT_4YR, 0) / 100,
               own_ba    = as.numeric(HB9_CAREER_EDUC >= 6),
               w         = HB9_METH_WEIGHT,
               hb_id     = HB9_METH_CASEID) %>%
        # Mix by hours, as staffing is FTE (hb_hours, same fills as home_inputs)
        left_join(hb_hours, by = 'hb_id') %>%
        mutate(helper_hrs = if_else(n_helpers > 0, helper_hrs, 0)) %>%
        summarise(owner_no_ba  = sum(w * (1 - own_ba) * own_hrs),
                  owner_ba     = sum(w * own_ba * own_hrs),
                  helper_no_ba = sum(w * n_helpers * (1 - pct_ba) * helper_hrs),
                  helper_ba    = sum(w * n_helpers * pct_ba * helper_hrs))
      m_hb <- blend_home_labor_multipliers(hb_mix, m)

      # Multipliers on cost only -- staff ratios stay in worker hours, so labor
      # demand, L_0, payroll subsidies count workers
      center_inputs <- center_inputs %>%
        mutate(
          mult_no_ba = m_center$mult_no_ba,
          mult_ba    = m_center$mult_ba,
          labor_cost = wage_rates['ba'] * ba_ratio * mult_ba + wage_rates['no_ba'] * no_ba_ratio * mult_no_ba,
          residual   = if_else(price > 0, price - labor_cost, NA)
        )
      home_inputs <- home_inputs %>%
        mutate(
          mult_no_ba = m_hb[['no_ba']],
          mult_ba    = m_hb[['ba']],
          labor_cost = wage_rates['ba'] * ba_ratio * mult_ba + wage_rates['no_ba'] * no_ba_ratio * mult_no_ba,
          residual   = if_else(price > 0, price - labor_cost, NA)
        )
      cat('  Employer labor-cost multipliers (private center', m[['center_private']],
          '| public-school center', m[['center_public']],
          '| hb helper', m[['hb_helper']], '| hb owner discount', m[['hb_owner']], '):\n')
      for (i in seq_len(nrow(center_inputs))) {
        ci <- center_inputs[i, ]
        cat(sprintf('    %-26s: no_ba %.3f (%.1f%% pub), ba %.3f (%.1f%% pub)\n',
                    ci$ecec_choice, ci$mult_no_ba, 100 * ci$no_ba_pubsch / ci$no_ba,
                    ci$mult_ba, 100 * ci$ba_pubsch / ci$ba))
      }
      cat(sprintf('    %-26s: no_ba %.3f, ba %.3f\n',
                  'Home-Based', m_hb[['no_ba']], m_hb[['ba']]))
    }


    #-----------------------------------
    # Construct supply parameter output
    #-----------------------------------

    sector_order <- c('Unpaid Center-Based', 'Low-Priced Center-Based', 'High-Priced Center-Based', 'Home-Based')

    # Get inputs in pre-specified order
    inputs <- center_inputs %>%
      bind_rows(home_inputs) %>%
      arrange(match(ecec_choice, sector_order))

    # Get labor input matrix
    L_req <- inputs %>%
      select(no_ba = no_ba_ratio, ba = ba_ratio) %>%
      as.matrix()
    rownames(L_req) <- sector_order

    # Labor cost multipliers (1 w/o use_labor_cost_multipliers); unit labor
    # cost = (L_req * M) %*% w, see get_labor_cost_matrix()
    if (!'mult_no_ba' %in% names(inputs)) inputs <- inputs %>% mutate(mult_no_ba = 1, mult_ba = 1)
    M <- inputs %>%
      select(no_ba = mult_no_ba, ba = mult_ba) %>%
      as.matrix()
    rownames(M) <- sector_order

    # Extract per-unit residual (delta_0 = price - unit_labor_cost)
    delta_0 <- inputs %>%
      pull(residual) %>%
      set_names(sector_order)

    # Compute total hours of care by sector in calibration year (for L_0 calculation)
    hours_by_sector <- inputs %>%
      pull(enrollment_fte) %>%
      set_names(sector_order)
    hours_by_sector <- hours_by_sector * FT_CARE_HOURS * WEEKS_PER_YEAR

    # Compute L_0: total labor by type in calibration year
    # L_0[type] = sum across sectors of L_req[sector, type] * hours[sector]
    L_0 <- colSums(L_req * hours_by_sector)
    names(L_0) <- c('no_ba', 'ba')

    # Set labor supply elasticities
    e <- c('no_ba' = 4, 'ba' = 2)

    # Extract prices by sector (for price_wedge calculation in price heterogeneity model)
    # These are supply-side gross prices: what providers charge per hour
    prices <- inputs %>%
      pull(price) %>%
      set_names(sector_order)

    # Return as list
    list(
      year    = nsece_year,
      L_req   = L_req,
      M       = M,
      w       = wage_rates,
      L       = L_0,
      e       = e,
      delta_0 = delta_0,
      prices  = prices
    )
  }

  # Keep survey-year dollar values for the price wedges (household price over
  # provider price, both in survey-year dollars), then convert the supply
  # parameters to base-year dollars. No change when the two years are equal.
  supply_params_nsece_dollars <- supply_params
  if (nsece_year != base_year) {
    supply_params$year    <- base_year
    supply_params$w       <- supply_params$w / dollar_conversion$wage_factor
    supply_params$delta_0 <- supply_params$delta_0 / dollar_conversion$cpi_factor
    labor_cost_base       <- as.vector(get_labor_cost_matrix(supply_params) %*% supply_params$w)
    supply_params$prices  <- if_else(
      is.na(supply_params$delta_0),
      supply_params$prices / dollar_conversion$cpi_factor,
      labor_cost_base + supply_params$delta_0
    ) %>%
      set_names(names(supply_params$prices))
  }

  {
    # Convert data to YAML-friendly structure with named elements (flattened)
    yaml_data <- list(
      year = base_year,

      labor_requirements = setNames(lapply(1:4, function(i) {
        list(no_ba = supply_params$L_req[i, 1], ba = supply_params$L_req[i, 2])
      }), c('unpaid_center_based', 'low_price_center_based',
           'high_price_center_based', 'home_based')),

      # Labor cost multipliers (cost per hour of pay); staffing above in worker hours
      labor_cost_multipliers = setNames(lapply(1:4, function(i) {
        list(no_ba = supply_params$M[i, 1], ba = supply_params$M[i, 2])
      }), c('unpaid_center_based', 'low_price_center_based',
           'high_price_center_based', 'home_based')),

      wages = list(
        no_ba = supply_params$w[1],
        ba    = supply_params$w[2]
      ),

      labor_supply = list(
        no_ba = supply_params$L[1],
        ba    = supply_params$L[2]
      ),

      elasticities = list(
        no_ba = supply_params$e[1],
        ba    = supply_params$e[2]
      ),

      per_unit_residual = list(
        unpaid_center_based     = supply_params$delta_0[1],
        low_price_center_based  = supply_params$delta_0[2],
        high_price_center_based = supply_params$delta_0[3],
        home_based              = supply_params$delta_0[4]
      )
    )

    # Record the survey year and the survey-year dollar values when they
    # were converted to base-year dollars
    if (nsece_year != base_year) {
      yaml_data$nsece_year <- nsece_year
      yaml_data$dollar_conversion <- list(
        note        = paste0('Wages and per-unit residuals are in ', base_year, ' dollars. ',
                             'Survey-year values divided by these factors.'),
        wage_factor = dollar_conversion$wage_factor,
        cpi_factor  = dollar_conversion$cpi_factor,
        wages_survey_dollars = list(
          no_ba = supply_params_nsece_dollars$w[1],
          ba    = supply_params_nsece_dollars$w[2]
        ),
        per_unit_residual_survey_dollars = list(
          unpaid_center_based     = supply_params_nsece_dollars$delta_0[1],
          low_price_center_based  = supply_params_nsece_dollars$delta_0[2],
          high_price_center_based = supply_params_nsece_dollars$delta_0[3],
          home_based              = supply_params_nsece_dollars$delta_0[4]
        )
      )
    }

    # Write to estimation output folder (run-specific record)
    estimation_dir <- file.path(output_root, 'estimation', 'supply')
    dir.create(estimation_dir, recursive = TRUE, showWarnings = FALSE)
    write_yaml(yaml_data, file.path(estimation_dir, paste0('supply_', base_year, '.yaml')))

    cat('Supply parameters written to:\n')
    cat('  - ', file.path(estimation_dir, paste0('supply_', base_year, '.yaml')), '\n')
  }


  # --- SECTION 3: Train price heterogeneity models ---
  {
    # Survey-year dollars: price wedges are ratios of household prices to
    # provider prices from the same survey
    supply_prices <- supply_params_nsece_dollars$prices
    tc_output_root <- estimation_info$paths$output

    qrf_data <- {

      # Extract supply-side prices by sector
      supply_price_center_low  <- supply_prices['Low-Priced Center-Based']
      supply_price_center_high <- supply_prices['High-Priced Center-Based']
      supply_price_home        <- supply_prices['Home-Based']


      # Get income percentiles (child-weighted) for the NSECE sample
      income_pctiles <- processed_nsece_hh$children %>%
        left_join(processed_nsece_hh$households, by = 'hh_id') %>%
        filter(age < 5, income > 0) %>%
        reframe(
          income_pctile = wtd.quantile(
            x      = income + runif(n()),
            weight = child_weight,
            probs  = seq(0.01, 0.99, 0.01)
          )
        ) %>%
        deframe()

      # Build base provider data with required joins
      provider_base <- processed_nsece_hh$providers %>%
        # Filled hours (impute_usual_week_hours()) out of wedges, Other Paid base (D14)
        filter(regular == 1, !hours_imputed %in% TRUE) %>%
        left_join(
          processed_nsece_hh$children %>%
            select(hh_id, child_id, age, child_weight, parent_unit_id),
          by = c('hh_id', 'child_id')
        ) %>%
        filter(age < 5) %>%
        left_join(
          processed_nsece_hh$households %>%
            select(hh_id, income, region),
          by = 'hh_id'
        ) %>%
        left_join(
          processed_nsece_hh$parent_units %>%
            select(hh_id, parent_unit_id, n_parents),
          by = c('hh_id', 'parent_unit_id')
        ) %>%
        mutate(
          income_pctile = assign_income_pctile(income, income_pctiles),
          region = factor(region),
          child_age = age
        )

      make_price_wedge_df <- function(choice, base_price, allow_zero = FALSE, keep_hours = FALSE) {

        #--------------------------------------------------------------------------
        # Creates price wedge dataset for a care type.
        #
        # Params:
        #   - choice (chr): ECEC care type choice label
        #   - base_price (dbl): Base supply price for the care type
        #   - allow_zero (logical): keep providers w/ zero net hourly cost
        #     (Home-Based: unpaid users enter w/ wedge of exactly 0)
        #   - keep_hours (logical): also return the arrangement's weekly hours
        #     (the hours the household price divides by), for the
        #     hours-specific wedges
        #
        # Returns: (df) Price wedge data with income_pctile, region, n_parents,
        #   child_age, price_wedge, weight (and hours if keep_hours)
        #--------------------------------------------------------------------------

        provider_base %>%
          filter(
            ecec_choice == choice,
            net_hourly_cost_status == 'OK',
            if (allow_zero) net_hourly_cost >= 0 else net_hourly_cost > 0
          ) %>%
          mutate(price_wedge = net_hourly_cost / base_price) %>%
          select(hh_id, income_pctile, region, n_parents, child_age, price_wedge, weight = child_weight,
                 any_of(if (keep_hours) 'hours' else character(0)))
      }

      # Other Paid has no supply sector; use weighted mean OOP as base price
      other_paid_base_price <- provider_base %>%
        filter(ecec_choice == 'Other Paid', net_hourly_cost_status == 'OK', net_hourly_cost > 0) %>%
        summarise(base_price = weighted.mean(net_hourly_cost, child_weight)) %>%
        pull(base_price)

      center_low_price  <- make_price_wedge_df('Low-Priced Center-Based', supply_price_center_low)
      center_high_price <- make_price_wedge_df('High-Priced Center-Based', supply_price_center_high)
      home_price        <- make_price_wedge_df('Home-Based', supply_price_home, allow_zero = TRUE)
      cat('  Home-Based wedge rows:', nrow(home_price), '| wedge 0 (unpaid), child-weighted share',
          round(weighted.mean(home_price$price_wedge == 0, home_price$weight), 3), '\n')
      other_paid_price  <- make_price_wedge_df('Other Paid', other_paid_base_price)

      # Same arrangements with their weekly hours, for the hours-specific
      # wedges below (kept apart: qrf_data is saved as the training-data file)
      qrf_data_hours <- list(
        center_low_price  = make_price_wedge_df('Low-Priced Center-Based', supply_price_center_low, keep_hours = TRUE),
        center_high_price = make_price_wedge_df('High-Priced Center-Based', supply_price_center_high, keep_hours = TRUE),
        home_price        = make_price_wedge_df('Home-Based', supply_price_home, allow_zero = TRUE, keep_hours = TRUE),
        other_paid_price  = make_price_wedge_df('Other Paid', other_paid_base_price, keep_hours = TRUE)
      )

      list(
        center_low_price         = center_low_price,
        center_high_price        = center_high_price,
        home_price               = home_price,
        other_paid_price         = other_paid_price,
        supply_price_center_low  = supply_price_center_low,
        supply_price_center_high = supply_price_center_high,
        supply_price_home        = supply_price_home,
        other_paid_base_price    = other_paid_base_price
      )
    }

    price_qrf_models <- {

      # One model per care type, specs in PRICE_WEDGE_SPECS (constants.R):
      # chosen by household-grouped cross-validation on the 2024 NSECE
      cat('Training price-wedge models (PRICE_WEDGE_SPECS)...\n')
      qrf_center_low_price  <- train_price_wedge_model(qrf_data$center_low_price, 'price_wedge', 'center_low_price', PRICE_WEDGE_SPECS$center_low_price)
      qrf_center_high_price <- train_price_wedge_model(qrf_data$center_high_price, 'price_wedge', 'center_high_price', PRICE_WEDGE_SPECS$center_high_price)
      qrf_home_price        <- train_price_wedge_model(qrf_data$home_price, 'price_wedge', 'home_price', PRICE_WEDGE_SPECS$home_price)
      qrf_other_paid_price  <- train_price_wedge_model(qrf_data$other_paid_price, 'price_wedge', 'other_paid_price', PRICE_WEDGE_SPECS$other_paid_price)

      model_keys <- c('center_low_price', 'center_high_price', 'home_price', 'other_paid_price')
      summary_stats <- map(model_keys, function(key) {
        d <- qrf_data[[key]]
        list(
          n    = nrow(d),
          mean = weighted.mean(d$price_wedge, d$weight),
          sd   = sqrt(wtd.var(d$price_wedge, d$weight)),
          q25  = wtd.quantile(d$price_wedge, d$weight, 0.25),
          q50  = wtd.quantile(d$price_wedge, d$weight, 0.50),
          q75  = wtd.quantile(d$price_wedge, d$weight, 0.75)
        )
      }) %>% set_names(model_keys)
      summary_stats$supply_price_center_low  <- qrf_data$supply_price_center_low
      summary_stats$supply_price_center_high <- qrf_data$supply_price_center_high
      summary_stats$supply_price_home        <- qrf_data$supply_price_home
      summary_stats$other_paid_base_price    <- qrf_data$other_paid_base_price

      # Base prices in base-year dollars (calibration and simulation multiply
      # the price wedges by these)
      if (nsece_year != base_year) {
        summary_stats$supply_price_center_low  <- supply_params$prices['Low-Priced Center-Based']
        summary_stats$supply_price_center_high <- supply_params$prices['High-Priced Center-Based']
        summary_stats$supply_price_home        <- supply_params$prices['Home-Based']
        summary_stats$other_paid_base_price    <- qrf_data$other_paid_base_price / dollar_conversion$cpi_factor
        summary_stats$other_paid_base_price_survey_dollars <- qrf_data$other_paid_base_price
        summary_stats$nsece_year <- nsece_year
        summary_stats$base_year  <- base_year
      }

      list(
        center_low_price  = qrf_center_low_price,
        center_high_price = qrf_center_high_price,
        home_price        = qrf_home_price,
        other_paid_price  = qrf_other_paid_price,
        summary_stats     = summary_stats
      )
    }

    {
      models_dir <- file.path(tc_output_root, 'models')
      dir.create(models_dir, showWarnings = FALSE, recursive = TRUE)

      #----------------------------------
      # 1. Summary statistics CSV
      #----------------------------------

      summary_df <- price_model_summary_table(price_qrf_models) %>%
        rename_with(~ paste0('base_price_', base_year), .cols = base_price)

      write_csv(summary_df, file.path(models_dir, 'price_summary.csv'))

      #----------------------------------
      # 2. Distribution by region CSV
      #----------------------------------

      care_type_map <- c(center_low_price = 'center_low', center_high_price = 'center_high',
                         home_price = 'home', other_paid_price = 'other_paid')
      price_by_region <- map_dfr(names(care_type_map), function(key) {
        qrf_data[[key]] %>%
          group_by(region) %>%
          summarise(
            n                = n(),
            mean_price_wedge = weighted.mean(price_wedge, weight),
            sd_price_wedge   = sqrt(wtd.var(price_wedge, weight)),
            q25_price_wedge  = wtd.quantile(price_wedge, weight, 0.25),
            q50_price_wedge  = wtd.quantile(price_wedge, weight, 0.50),
            q75_price_wedge  = wtd.quantile(price_wedge, weight, 0.75),
            .groups          = 'drop'
          ) %>%
          mutate(care_type = care_type_map[[key]])
      })

      write_csv(price_by_region, file.path(models_dir, 'price_by_region.csv'))

      #----------------------------------
      # 3. Distribution by income quintile
      #----------------------------------

      price_by_income <- map_dfr(names(care_type_map), function(key) {
        qrf_data[[key]] %>%
          mutate(income_quintile = cut(income_pctile, c(0, 20, 40, 60, 80, 100), labels = 1:5)) %>%
          group_by(income_quintile) %>%
          summarise(
            n                = n(),
            mean_price_wedge = weighted.mean(price_wedge, weight),
            sd_price_wedge   = sqrt(wtd.var(price_wedge, weight)),
            .groups          = 'drop'
          ) %>%
          mutate(care_type = care_type_map[[key]])
      })

      write_csv(price_by_income, file.path(models_dir, 'price_by_income_quintile.csv'))

      #----------------------------------
      # 4. Supply prices and price_wedge info text file
      #----------------------------------

      ss <- price_qrf_models$summary_stats
      base_prices <- list(
        'Low-priced center-based (supply)'  = ss$supply_price_center_low,
        'High-priced center-based (supply)' = ss$supply_price_center_high,
        'Home-based (supply)'               = ss$supply_price_home,
        'Other paid (weighted mean OOP)'    = ss$other_paid_base_price
      )
      wedge_stats <- list(
        'Low-priced center'  = ss$center_low_price,
        'High-priced center' = ss$center_high_price,
        'Home-based'         = ss$home_price,
        'Other paid'         = ss$other_paid_price
      )
      price_info <- capture.output({
        cat('=== BASE PRICES (', base_year, ' $/hour) ===\n', sep = '')
        for (nm in names(base_prices)) cat(nm, ':', round(base_prices[[nm]], 2), '\n')
        cat('\n=== PRICE HETEROGENEITY (price_wedge = household_OOP / base_price) ===\n')
        for (nm in names(wedge_stats)) {
          cat(nm, ': mean =', round(wedge_stats[[nm]]$mean, 3),
              ', sd =', round(wedge_stats[[nm]]$sd, 3), '\n')
        }
      })

      writeLines(price_info, file.path(models_dir, 'price_info.txt'))
    }

    # The models are part of the interface: stored with the run's estimation
    # files, they are copied along with -N, -A and -C, and calibration and
    # simulation read them from there (load_price_models())
    interface_path <- get_price_model_interface_path(tc_output_root, nsece_year)
    saveRDS(price_qrf_models, interface_path)
    cat('Price models written to the interface:', interface_path, '\n')

    # Also cached in the code folder (file name depends on the survey year):
    # the fallback for interfaces built before the models were stored in
    # them, used only after a check against the interface's price_summary.csv
    cache_path <- get_price_model_cache_path(nsece_year)
    dir.create(dirname(cache_path), showWarnings = FALSE, recursive = TRUE)

    saveRDS(price_qrf_models, cache_path)
    cat('Price models cached to', cache_path, '\n')

    # Wedge training rows (with hh_id), for out-of-sample checks of the forests
    training_path <- sub('\\.rds$', '_training_data.rds', cache_path)
    saveRDS(qrf_data, training_path)

    # Hours-specific wedges (--wedge-by-hours scaled | separate): by care
    # type, the factors that turn a pooled wedge into a part-time (under
    # WEDGE_HOURS_CUT weekly hours) and a full-time wedge, and the type's
    # wedge model fit on each hours group alone. Same arrangements and
    # weights as the pooled models (those train_price_wedge_model() keeps).
    # Written to its own interface file after everything else, with the
    # random-number state put back, so the files above do not depend on it
    rng_state <- get0('.Random.seed', envir = globalenv(), ifnotfound = NULL)
    cat('Price wedges by hours of care (part-time = under ', WEDGE_HOURS_CUT, ' hours a week):\n', sep = '')
    wedge_by_hours <- list(hours_cut = WEDGE_HOURS_CUT)
    for (key in PRICE_WEDGE_TYPES) {
      d <- qrf_data_hours[[key]] %>%
        filter(!is.na(income_pctile), !is.na(region), !is.na(n_parents), !is.na(child_age), !is.na(price_wedge))
      st <- summarise_wedge_by_hours(d)
      cat(sprintf('  %-17s pooled mean %.3f | part-time: %d arrangements, effective %.0f, weight share %.3f, mean %.3f, factor %.3f | full-time: %d, effective %.0f, mean %.3f, factor %.3f\n',
                  key, st$mean, st$n_pt, st$ess_pt, st$weight_share_pt, st$mean_pt, st$factor_pt,
                  st$n_ft, st$ess_ft, st$mean_ft, st$factor_ft))
      models <- list(pt = NULL, ft = NULL)
      for (h in c('pt', 'ft')) {
        dh <- if (h == 'pt') filter(d, hours < WEDGE_HOURS_CUT) else filter(d, hours >= WEDGE_HOURS_CUT)
        # Region levels of the pooled data, so predictions line up
        if (nrow(dh) >= 20) {
          models[[h]] <- train_price_wedge_model(dh, 'price_wedge', paste0(key, ' (', h, ')'), PRICE_WEDGE_SPECS[[key]])
          if (PRICE_WEDGE_SPECS[[key]]$type == 'income3') {
            cell <- as.integer(cut(dh$income_pctile, PRICE_WEDGE_INCOME_BREAKS, include.lowest = TRUE))
            models[[h]]$cell_n <- tabulate(cell, length(PRICE_WEDGE_INCOME_BREAKS) - 1)
          }
        } else {
          cat('    ', key, ' (', h, '): under 20 arrangements, no separate model\n', sep = '')
        }
      }
      wedge_by_hours[[key]] <- list(stats = st, models = models)
    }
    by_hours_path <- get_wedge_by_hours_interface_path(tc_output_root, nsece_year)
    saveRDS(wedge_by_hours, by_hours_path)
    write_csv(
      map_dfr(unname(PRICE_WEDGE_TYPES), function(key) {
        as_tibble(wedge_by_hours[[key]]$stats) %>% mutate(model = key, .before = 1)
      }),
      file.path(models_dir, 'price_wedge_by_hours.csv')
    )
    cat('Hours-specific price wedges written to the interface:', by_hours_path, '\n')
    if (is.null(rng_state)) {
      if (exists('.Random.seed', envir = globalenv())) rm('.Random.seed', envir = globalenv())
    } else {
      assign('.Random.seed', rng_state, envir = globalenv())
    }
  }

  cat('NSECE estimation data preparation complete!\n')
}



impute_usual_week_hours <- function(providers, nsece_hh, children, parent_units, seed = 1124) {
  #----------------------------------------------------------------------------
  # Usual-week care concept. Regular arrangement (5+ hrs in usual week) w/ 0
  # reported hours -- calendar household's regular-not-last-week provider, or
  # typical-week arrangement w/o hours -- gets weekly hours of a donor by
  # predictive mean matching (Anna, 2026-11-30): regression forest on regular
  # arrangements w/ hours (child weights; 500 trees, leaf 10) predicts hours;
  # each arrangement takes hours of random donor among 5 w/ closest OOB
  # predictions. Inputs: child's other regular care (hours, count), type of
  # care, child age, prior relationship, primary caregiver's, other parent's
  # work hours, poverty group, care location, two parents, region,
  # typical-week household, Head Start, public pre-K, subsidy. Weekly cost,
  # payment status dropped 2026-12-20: NORC builds HH9_WEEKLY_PAYMENT_TC
  # from rate x calendar hours, so cost carried the target, 0 hours -> free
  # (leak check, t_usual_week_hours.R). Arrangements needing hours predicted as typical-week (usual
  # week defines concept). Masking check, 3 x 5 folds (uw1130 uw_cmp.R):
  # same side of 20 hrs 0.80 (2019), 0.78 (2024) vs 0.71, 0.70 for old
  # TOC x payment donors; 0.76, 0.75 for donor cells dropping inputs to 20
  # donors; filled spread 1.02x true. Own RNG stream; global seed restored.
  # Which arrangements: every regular arrangement w/ 0 hrs, incl. providers
  # flagged LASTWEEK = 1 (household-level flag; 86-90% have no calendar hrs
  # w/ any child -- care reported, missed by calendar). Rule test, children
  # under 5 (uw1130 rule_test.R): calendar children reweighted to typical-week
  # composition; Parent Only gap vs typical week 0.0 (2024 May), +3.4 (2024
  # fall), -5.4 (2019 May; se 3.4-5.3) vs +7.3, +11.4, +2.1 w/ no fill,
  # +4.0, +7.6, -3.2 filling LASTWEEK = 0 only; dropping 0-hr other-org
  # arrangements within noise.
  #
  # Params:
  #   - providers (df): provider rows after status handling (hh_id, child_id,
  #       regular, type_raw, hours, net_weekly_cost, headstart, pubprek,
  #       careloc, priorrel, subsidy_weekly)
  #   - nsece_hh (df): household file (questionnaire version, poverty, region)
  #   - children (df): hh_id, child_id, parent_unit_id, age_months, child_weight
  #   - parent_units (df): hh_id, parent_unit_id, hhm_id2, male1, male2,
  #       hours1, hours2
  #   - seed (int): seed for forest, donor draws
  #
  # Returns: (df) providers w/ hours filled for those arrangements, flag
  #   hours_imputed (TRUE = filled here). Filled rows count for care type,
  #   stay out of every price statistic: Low/High cut, Home-Based supply
  #   price, Other Paid base price, price-wedge forests (D14; Anna,
  #   2026-12-17 -- fill test 20261217-filltest: paid center w/ filled hours
  #   on right side of cut 69% (2019) / 71% (2024), hourly price off 0.51 /
  #   0.56 log points)
  #----------------------------------------------------------------------------

  providers$hours_imputed <- FALSE
  hhv <- nsece_hh %>%
    transmute(
      hh_id   = HH9_METH_CASEID,
      typical = (if ('HH9_METH_QUEXVERSION' %in% names(nsece_hh)) HH9_METH_QUEXVERSION %in% c(2, 3) else FALSE) |
                (if ('HH9_SUMMERQUEX' %in% names(nsece_hh)) HH9_SUMMERQUEX %in% 1 else FALSE),
      pov     = case_when(is.na(HH9_POV_RATIO_TC) | HH9_POV_RATIO_TC < 0 ~ 'na', HH9_POV_RATIO_TC < 1 ~ '<1',
                          HH9_POV_RATIO_TC < 2 ~ '1-2', HH9_POV_RATIO_TC < 4 ~ '2-4', TRUE ~ '4+'),
      region  = as.character(HH9_REGION)
    )

  # Primary caregiver -- 1b get_primary_caregiver() rule: mother; same-sex
  # couple -> parent w/ fewer hours; one parent -> that parent
  pc <- parent_units %>%
    mutate(
      h1   = coalesce(as.numeric(hours1), 0),
      h2   = coalesce(as.numeric(hours2), 0),
      two  = !is.na(hhm_id2),
      same = two & (male1 == male2) %in% TRUE,
      pc_h = case_when(!two ~ h1, same ~ pmin(h1, h2), male1 %in% 0L ~ h1, male2 %in% 0L ~ h2, TRUE ~ h1),
      oth_h = case_when(!two ~ -1, same ~ pmax(h1, h2), male1 %in% 0L ~ h2, male2 %in% 0L ~ h1, TRUE ~ h2)
    ) %>%
    select(hh_id, parent_unit_id, two, pc_h, oth_h)

  kid <- children %>%
    select(hh_id, child_id, parent_unit_id, age_months, child_weight) %>%
    left_join(pc, by = c('hh_id', 'parent_unit_id'))

  p <- providers %>%
    mutate(row_id = row_number()) %>%
    left_join(hhv, by = 'hh_id') %>%
    left_join(kid %>% select(-parent_unit_id), by = c('hh_id', 'child_id'))
  reg <- p %>% filter(regular %in% 1)
  tot <- reg %>%
    group_by(hh_id, child_id) %>%
    summarise(n_reg = n(), tot_h = sum(pmax(hours, 0, na.rm = TRUE)), .groups = 'drop')
  reg <- reg %>%
    left_join(tot, by = c('hh_id', 'child_id')) %>%
    mutate(
      type      = factor(as.character(type_raw)),
      age_m     = coalesce(as.numeric(age_months), -1),
      pc_h      = coalesce(pc_h, -1),
      oth_h     = coalesce(oth_h, -1),
      two       = as.numeric(coalesce(two, FALSE)),
      careloc   = factor(as.character(coalesce(careloc, -9))),
      headstart = coalesce(as.numeric(headstart), 0),
      pubprek   = coalesce(as.numeric(pubprek), 0),
      priorrel  = coalesce(as.numeric(priorrel), -9),
      subs      = as.numeric(coalesce(subsidy_weekly, 0) > 0),
      n_reg     = coalesce(n_reg, 1L),
      other_h   = pmax(coalesce(tot_h, 0) - pmax(coalesce(hours, 0), 0), 0),
      pov       = factor(coalesce(pov, 'na')),
      region    = factor(coalesce(region, 'na')),
      typical   = as.numeric(typical %in% TRUE),
      w         = coalesce(child_weight, 0)
    )
  feats  <- c('type', 'age_m', 'pc_h', 'oth_h', 'two', 'careloc', 'headstart', 'pubprek',
              'priorrel', 'subs', 'n_reg', 'other_h', 'pov', 'region', 'typical')
  need   <- reg %>% filter(hours %in% 0)
  donors <- reg %>% filter(hours > 0, w > 0)
  if (nrow(need) == 0) return(providers)

  old_seed <- if (exists('.Random.seed', envir = globalenv())) get('.Random.seed', envir = globalenv()) else NULL
  set.seed(seed)
  fit <- ranger(
    x = as.data.frame(donors[, feats]), y = donors$hours, case.weights = donors$w,
    num.trees = 500, min.node.size = 10, seed = seed, num.threads = 1
  )
  x_need         <- as.data.frame(need[, feats])
  x_need$typical <- 1
  pred_need  <- predict(fit, x_need, num.threads = 1)$predictions
  pred_donor <- fit$predictions  # out-of-bag
  drawn <- vapply(pred_need, function(v) {
    nn <- order(abs(pred_donor - v))[1:5]
    donors$hours[nn[sample.int(5, 1)]]
  }, numeric(1))
  if (is.null(old_seed)) rm('.Random.seed', envir = globalenv()) else assign('.Random.seed', old_seed, envir = globalenv())

  cat('  Usual-week concept: regular arrangements w/ 0 hours given donor hours (PMM):', nrow(need),
      '(calendar', sum(need$typical == 0), '| typical week', sum(need$typical == 1),
      ') | mean donor hours', round(mean(drawn), 1), '| share 20+', round(mean(drawn >= 20), 3), '\n')
  providers$hours[need$row_id]         <- drawn
  providers$hours_imputed[need$row_id] <- TRUE
  providers
}



get_center_price_cut <- function(providers, children) {
  #----------------------------------------------------------------------------
  # Low/high center price cut: within-year weighted median of household
  # out-of-pocket price per hour, paid regular center care (TOC 4) of
  # children under 5, child weights, positive prices only. Replaces typed-in
  # $4.75 (2019) / $6.86 (2024): those sat at 48th / 51st percentile under
  # current processing (memo 2026-12-01, sec 2). Lower median: smallest
  # price w/ cumulative weight >= half.
  #
  # Params:
  #   - providers (df): provider rows after status handling (regular,
  #       type_raw, hours, net_weekly_cost, net_weekly_cost_status)
  #   - children (df): hh_id, child_id, age, child_weight
  #
  # Returns: (dbl) cut, $/hour
  #----------------------------------------------------------------------------

  # Filled hours (impute_usual_week_hours()) out of price stats (D14)
  if (!'hours_imputed' %in% names(providers)) providers$hours_imputed <- FALSE
  z <- providers %>%
    filter(regular %in% 1, type_raw %in% 4, net_weekly_cost_status == 'OK',
           hours > 0, net_weekly_cost > 0, !hours_imputed %in% TRUE) %>%
    mutate(price = net_weekly_cost / hours) %>%
    inner_join(children %>% filter(age < 5, child_weight > 0) %>% select(hh_id, child_id, child_weight),
               by = c('hh_id', 'child_id')) %>%
    arrange(price)
  if (nrow(z) == 0) {
    stop('get_center_price_cut: no paid regular center arrangements for children under 5; ',
         'check provider status handling and the children join.')
  }
  z$price[which(cumsum(z$child_weight) >= sum(z$child_weight) / 2)[1]]
}



get_nsece_year_settings <- function(nsece_year) {

  #----------------------------------------------------------------------------
  # Returns the file names, variable-name year digit, low/high center price
  # cut, and code-harmonization functions for one NSECE survey year.
  #
  # The 2024 public-use files (ICPSR 39466) use the 2019 variable names with
  # the year digit 4 in place of 9 (HH4_ for HH9_, CB4_ for CB9_, and so on).
  # read_nsece_file() renames 2024 columns to the 2019 spelling, and the
  # harmonize functions recode the few 2024 reserve codes that differ from
  # 2019, so the processing code serves both years unchanged.
  #
  # The low/high center price cut is no longer set here -- computed from the
  # data by get_center_price_cut() (Anna, 2026-11-24).
  #
  # Params:
  #   - nsece_year (int): Survey year, 2019 or 2024
  #
  # Returns: (list) folder, prefix_digit, files, harmonize
  #----------------------------------------------------------------------------

  settings <- list(
    '2019' = list(
      folder           = '2019',
      prefix_digit     = '9',
      files            = list(
        household = '37941-0009-Data.tsv',
        center    = '37941-0006-Data.tsv',
        home      = '37941-0007-Data.tsv',
        workforce = '37941-0005-Data.tsv'
      ),
      harmonize        = list()
    ),
    '2024' = list(
      folder           = '2024',
      prefix_digit     = '4',
      files            = list(
        household = '39466-0005-Data.tsv',
        center    = '39466-0002-Data.tsv',
        home      = '39466-0003-Data.tsv',
        workforce = '39466-0001-Data.tsv',
        calendar  = '39466-0004-Data.tsv'   # weekly child + adult calendars, 15-min blocks
      ),
      harmonize        = list(
        household = harmonize_nsece_2024_household,
        center    = harmonize_nsece_2024_centers,
        home      = harmonize_nsece_2024_home
      )
    )
  )

  key <- as.character(nsece_year)
  if (!key %in% names(settings)) {
    stop('get_nsece_year_settings: no settings for NSECE year ', nsece_year,
         '. Supported years: ', paste(names(settings), collapse = ', '), '.')
  }
  settings[[key]]
}



read_nsece_file <- function(nsece_root, nsece_settings, file_type) {

  #----------------------------------------------------------------------------
  # Reads one NSECE public-use data file, renames its variables to the 2019
  # spelling (year digit 9), and applies the year's code harmonization.
  #
  # Params:
  #   - nsece_root (chr): NSECE raw data folder (contains 2019/ and 2024/)
  #   - nsece_settings (list): Output of get_nsece_year_settings()
  #   - file_type (chr): 'household', 'center', 'home', or 'workforce'
  #
  # Returns: (tibble) The data file with 2019-style variable names and codes
  #----------------------------------------------------------------------------

  df <- nsece_root %>%
    file.path(nsece_settings$folder, nsece_settings$files[[file_type]]) %>%
    fread() %>%
    tibble()

  # HH4_, HHC4_, CB4_, HB4_, WF4_ -> HH9_, HHC9_, CB9_, HB9_, WF9_
  if (nsece_settings$prefix_digit != '9') {
    prefix_pattern <- paste0('^(HHC|HH|CB|HB|WF)', nsece_settings$prefix_digit, '_')
    df <- df %>%
      rename_with(~ str_replace(.x, prefix_pattern, '\\19_'))
  }

  harmonize <- nsece_settings$harmonize[[file_type]]
  if (!is.null(harmonize)) {
    df <- harmonize(df)
  }

  df
}



harmonize_nsece_2024_household <- function(nsece_hh) {

  #----------------------------------------------------------------------------
  # Recodes 2024 household-file items whose form changed from 2019.
  #
  # Respondent's sex: 2019 has one item (HH9_RGENDER: 1 = male, 2 = female,
  # 3 = don't know/refused). 2024 asks "select all that apply" and the public
  # file has two yes/no flags (HH4_RGENDER_1 male, HH4_RGENDER_2 female).
  # Build the 2019 item from them: male only -> 1, female only -> 2,
  # neither or both -> 3 (treated as unknown downstream).
  #
  # All other household variables the model uses keep their 2019 codes. The
  # 2024 file has up to 13 household members and 15 providers (2019: 9 and
  # 14); the processing code reads any number of each.
  #
  # Params:
  #   - nsece_hh (df): 2024 household file with 2019-style names
  #
  # Returns: (df) Same data with HH9_RGENDER added
  #----------------------------------------------------------------------------

  nsece_hh %>%
    mutate(
      HH9_RGENDER = case_when(
        HH9_RGENDER_1 == 1 & HH9_RGENDER_2 != 1 ~ 1L,
        HH9_RGENDER_2 == 1 & HH9_RGENDER_1 != 1 ~ 2L,
        TRUE                                    ~ 3L
      )
    )
}



harmonize_nsece_2024_centers <- function(nsece_cb) {

  #----------------------------------------------------------------------------
  # Recodes the 2024 center-based provider file to the 2019 conventions the
  # supply-side code expects.
  #
  # 1. Free programs. In 2019 the rate flag CB9_B1_3A_AGERATE_*_R = -8 meant
  #    "no families pay" (the same centers as CB9_B1_3_FAMPAY = 2 or 3). In
  #    2024, -8 instead marks administrative-data cases, and programs where
  #    no family pays carry -3 (valid skip). Free status is therefore taken
  #    from CB4_B1_3_FAMPAY = 2 and written back as -8. Other non-answers
  #    become 3 (don't know), which the code treats as a missing price.
  # 2. Posted rates. 2024 uses -8 for administrative cases; recode to -1
  #    (missing). The 2024 public file censors rates at the 5th and 95th
  #    percentiles within each time unit instead of coding them -2 as in
  #    2019; capped values left as is here (they can be detected as
  #    pile-ups, see crosswalk mismatch item 4).
  # 3. Administrative-data cases (CB4_METH_DATA_SOURCE = 2) are left as they
  #    are here (enrollment by age -8 -> 0 below); run_nsece_processing()
  #    sets them aside, adds free ones to Unpaid Center-Based, paying ones to
  #    Low/High, from total 0-5 enrollment and total staff count.
  # 4. Enrollment unknown at every age (all six -1, 55 interviewed centers):
  #    children 0-5 from regression, split across ages
  #    (fill_center_enrollment_nonresponse(); Anna, 2026-12-08). Enrollment
  #    unknown at some ages only (-1, 1-2% of centers per age): set to 0, so
  #    the center does not count at that age. Full-time share unknown (-4)
  #    at age w/ children: regression per age (fill_center_ft_share(); Anna,
  #    2026-12-08; was enrollment-weighted mean share for that age).
  #    Flags FILL_ENRL_CENTER, FILL_FT_<age> mark filled values -- kept out
  #    of admin full-time share forest's training (predict_admin_ft_share()).
  #
  # Params:
  #   - nsece_cb (df): 2024 center file with 2019-style names
  #
  # Returns: (df) Same data with 2019-style codes
  #----------------------------------------------------------------------------

  ages      <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
  rate_ages <- c('INF', '2YR', '3YR', '4YR')
  is_admin  <- nsece_cb$CB9_METH_DATA_SOURCE %in% 2

  # Whole-center enrollment nonresponse -- before -1 -> 0 below
  nsece_cb <- fill_center_enrollment_nonresponse(nsece_cb, ages)

  # Enrollment (-1 -> 0) and full-time share by age
  E  <- sapply(ages, function(age) {
    enrl <- as.numeric(nsece_cb[[paste0('CB9_ENRL_', age)]])
    if_else(enrl < 0, 0, enrl)
  })
  FT <- sapply(ages, function(age) as.numeric(nsece_cb[[paste0('CB9_ENRL_FT_', age)]]))
  ft_fill <- fill_center_ft_share(nsece_cb, E, FT, is_admin, nsece_cb$FILL_ENRL_CENTER)

  for (j in seq_along(ages)) {
    nsece_cb[[paste0('CB9_ENRL_', ages[j])]]    <- E[, j]
    nsece_cb[[paste0('CB9_ENRL_FT_', ages[j])]] <- ft_fill$ft[, j]
    nsece_cb[[paste0('FILL_FT_', ages[j])]]     <- ft_fill$filled[, j]
  }

  # Free status and posted rates
  for (age in rate_ages) {
    flag_col <- paste0('CB9_B1_3A_AGERATE_', age, '_R')
    rate_col <- paste0('CB9_STDRATE_WKLY_', age)

    nsece_cb[[flag_col]] <- case_when(
      nsece_cb$CB9_B1_3_FAMPAY == 2      ~ -8,
      nsece_cb[[flag_col]] %in% c(1, 2)  ~ as.numeric(nsece_cb[[flag_col]]),
      TRUE                               ~ 3
    )
    nsece_cb[[rate_col]] <- if_else(nsece_cb[[rate_col]] == -8, -1, as.numeric(nsece_cb[[rate_col]]))
  }

  nsece_cb
}



harmonize_nsece_2024_home <- function(nsece_hb) {

  #----------------------------------------------------------------------------
  # Recodes 2024 home-based provider reserve codes to their 2019 values.
  #
  # Number of helpers (HB9_H2_NUMHELP): 2024 uses -3 for "no outside help"
  # (2019: -2) and -1 for don't know/refused (2019: -4).
  # Percent of helpers with a BA (HB9_STAFF_EDUC_PRCNT_4YR): 2024 uses -3 for
  # "no other people help" (2019: -2), -1 for "number of helpers unknown"
  # (2019: -1 don't know), and a new -5 for "not enough information", which
  # is mapped to 2019's -3 so that, like -1, it is dropped.
  #
  # Params:
  #   - nsece_hb (df): 2024 home-based file with 2019-style names
  #
  # Returns: (df) Same data with 2019-style codes
  #----------------------------------------------------------------------------

  nsece_hb %>%
    mutate(
      HB9_H2_NUMHELP = case_when(
        HB9_H2_NUMHELP == -3 ~ -2,
        HB9_H2_NUMHELP == -1 ~ -4,
        TRUE                 ~ as.numeric(HB9_H2_NUMHELP)
      ),
      HB9_STAFF_EDUC_PRCNT_4YR = case_when(
        HB9_STAFF_EDUC_PRCNT_4YR == -3 ~ -2,
        HB9_STAFF_EDUC_PRCNT_4YR == -5 ~ -3,
        TRUE                           ~ as.numeric(HB9_STAFF_EDUC_PRCNT_4YR)
      )
    )
}



RATE_AGES <- c('INF', '2YR', '3YR', '4YR')



find_censored_rates <- function(nsece_cb, nsece_year) {

  #----------------------------------------------------------------------------
  # Censored posted weekly rates per center x rate age. 2019: NORC code -2.
  # 2024: rate equal to a cap. Caps not flagged, but show as pile-ups of one
  # exact value -- per age, most frequent value below 15th percentile, above
  # 85th percentile, separately for monthly amounts (rate x 4.34524 whole
  # dollar) and others -> four caps (low, high, low monthly, high monthly).
  # Cap value = the cell's cut, side known from which cap.
  #
  # Params:
  #   - nsece_cb (df): center file, 2019-style names, admin centers set aside
  #   - nsece_year (int): 2019 or 2024
  #
  # Returns: (tibble) row, age, side ('low' / 'high', NA in 2019), cut ($/wk, NA in 2019)
  #----------------------------------------------------------------------------

  bind_rows(lapply(RATE_AGES, function(a) {
    rate <- nsece_cb[[paste0('CB9_STDRATE_WKLY_', a)]]
    if (nsece_year == 2019) {
      i <- which(rate %in% -2)
      return(tibble(row = i, age = a, side = NA_character_, cut = NA_real_))
    }
    positive <- !is.na(rate) & rate > 0
    v     <- round(rate[positive], 2)
    q     <- quantile(v, c(0.15, 0.85))
    tab   <- table(v)
    vals  <- as.numeric(names(tab))
    month <- abs(vals * 4.34524 - round(vals * 4.34524)) < 0.05
    pick  <- function(sel) if (any(sel)) vals[sel][which.max(tab[sel])] else NA_real_
    caps  <- c(pick(vals < q[1] & !month), pick(vals > q[2] & !month),
               pick(vals < q[1] &  month), pick(vals > q[2] &  month))
    k <- match(round(rate, 2), caps)
    i <- which(positive & !is.na(k))
    tibble(row = i, age = a, side = if_else(k[i] %in% c(1, 3), 'low', 'high'), cut = rate[i])
  }))
}



censored_cell_features <- function(nsece_cb, cens) {

  #----------------------------------------------------------------------------
  # Center traits + own other-age rate position for each censored cell --
  # inputs to the tail-side model (which tail a censored rate is in).
  # Other-age position: mean over the center's uncensored rates at other ages
  # (positive, <= $2,000) of their rank among all uncensored rates at that age.
  #
  # Params:
  #   - nsece_cb (df): center file
  #   - cens (tibble): find_censored_rates() output
  #
  # Returns: (tibble) cens + profit, pubsch, hs, pk, subs, log_fte, region,
  #   density, other_pct (0.5 when none), no_other, w
  #----------------------------------------------------------------------------

  flag <- function(x) as.numeric(!is.na(x) & x == 1)
  ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
  enrl <- sapply(ages, function(a) pmax(nsece_cb[[paste0('CB9_ENRL_', a)]], 0, na.rm = TRUE))
  ft   <- sapply(ages, function(a) {
    f <- nsece_cb[[paste0('CB9_ENRL_FT_', a)]]
    if_else(!is.na(f) & f >= 0, f / 100, 0)
  })
  fte  <- rowSums(enrl * ft + 0.5 * enrl * (1 - ft))

  body <- lapply(setNames(RATE_AGES, RATE_AGES), function(a) {
    r <- nsece_cb[[paste0('CB9_STDRATE_WKLY_', a)]]
    ok <- !is.na(r) & r > 0 & r <= 2000
    ok[cens$row[cens$age == a]] <- FALSE
    list(ok = ok, sorted = sort(r[ok]), r = r)
  })
  other_pct <- mapply(function(i, a) {
    p <- sapply(setdiff(RATE_AGES, a), function(b) {
      x <- body[[b]]
      if (x$ok[i]) findInterval(x$r[i], x$sorted, left.open = TRUE) / length(x$sorted) else NA_real_
    })
    if (all(is.na(p))) NA_real_ else mean(p, na.rm = TRUE)
  }, cens$row, cens$age)

  d <- nsece_cb$CB9_COMM_URBAN_DENSITY
  cens %>%
    mutate(
      profit    = flag(nsece_cb$CB9_A8_PROFIT_R2[row]),
      pubsch    = flag(nsece_cb$CB9_METH_PUBSCHFLAG[row]),
      hs        = flag(nsece_cb$CB9_F15_CHILD_FUND_HS_IND[row]),
      pk        = flag(nsece_cb$CB9_F16_CHILD_FUND_PK_IND[row]),
      subs      = flag(nsece_cb$CB9_RVNU_SUBS_PAST_YR[row]),
      log_fte   = log(fte[row] + 1),
      region    = factor(nsece_cb$CB9_REGION[row], levels = 1:4),
      density   = factor(if_else(d[row] %in% 1:3, as.integer(d[row]), 0L), levels = 0:3),
      no_other  = as.numeric(is.na(other_pct)),
      other_pct = coalesce(other_pct, 0.5),
      w         = nsece_cb$CB9_METH_WEIGHT[row]
    )
}



fill_censored_rates <- function(nsece_cb, nsece_year, nsece_root) {

  #----------------------------------------------------------------------------
  # Replaces each NORC-censored posted weekly rate w/ the lognormal mean
  # beyond its cut, per rate age. Body = uncensored positive rates <= $2,000,
  # center weights (lognormal QQ R2 0.983-0.992 by age, both years; one mode).
  #
  # 2024: censored (Tobit) lognormal MLE w/ known caps; side + cut from cap.
  # 2019: censored share known (-2 count), side not. Lognormal from QQ fit of
  #   body w/ each tail's share = center-weighted sum of side-model
  #   probabilities; cuts = fitted quantiles at those shares. Side from logit
  #   fit on 2024 censored cells (traits, region, urban density, rate age,
  #   other-age position): w/out density, 88% of 2024
  #   sides right in 5-fold CV vs 70% always-low (scratch test 2026-11-06;
  #   crosswalk item 4); in-sample 87.9% w/ density.
  # Low-tail mean < every age-bin median, high-tail mean > it in both years,
  # so cell lands in Low- / High-priced by the usual median rule.
  #
  # Params:
  #   - nsece_cb (df): center file, 2019-style names, admin centers set aside
  #   - nsece_year (int): 2019 or 2024
  #   - nsece_root (chr): NSECE raw folder (2019 run reads 2024 center file)
  #
  # Returns: (df) nsece_cb w/ censored rates filled
  #----------------------------------------------------------------------------

  tail_mean <- function(mu, s, cut, side) {
    z <- (log(cut) - mu) / s
    m <- exp(mu + s^2 / 2)
    if_else(side == 'low', m * pnorm(z - s) / pnorm(z),
            m * pnorm(z - s, lower.tail = FALSE) / pnorm(z, lower.tail = FALSE))
  }
  wq <- function(x, w, p) {
    o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
    sapply(p, function(pp) x[which(cw >= pp)[1]])
  }

  cens <- find_censored_rates(nsece_cb, nsece_year)

  # 2019 side: logit on 2024 censored cells, sides known
  if (nsece_year == 2019) {
    cb24 <- read_nsece_file(nsece_root, get_nsece_year_settings(2024), 'center') %>%
      filter(!(CB9_METH_DATA_SOURCE %in% 2))
    # Rate age + other_pct x no_other (Anna, 2026-11-23): repeated 5-fold CV
    # on 2024 v2 cells -- accuracy 87.7% vs 87.5% w/o age, mean error in
    # high-tail share by age 0.6 vs 2.9 pts (archive gc1123 / nr1120 side_cv.R)
    tr <- censored_cell_features(cb24, find_censored_rates(cb24, 2024)) %>%
      mutate(high = as.numeric(side == 'high'), age = factor(age, levels = RATE_AGES))
    fit <- glm(high ~ profit + pubsch + hs + pk + subs + log_fte + region + density + other_pct * no_other + age,
               family = quasibinomial(), data = tr, weights = w / mean(w))
    ft <- censored_cell_features(nsece_cb, cens) %>%
      mutate(age = factor(age, levels = RATE_AGES))
    cens$p_high <- predict(fit, newdata = ft, type = 'response')
    cens$side   <- if_else(cens$p_high >= 0.5, 'high', 'low')
    cat('  Censored rates, side model on 2024 (', nrow(tr), ' cells): weighted in-sample accuracy ',
        round(100 * weighted.mean((fitted(fit) >= 0.5) == (tr$high == 1), tr$w), 1), '%\n', sep = '')
  }

  for (a in RATE_AGES) {
    col  <- paste0('CB9_STDRATE_WKLY_', a)
    r    <- nsece_cb[[col]]
    w    <- nsece_cb$CB9_METH_WEIGHT
    ca   <- cens %>% filter(age == a)
    ok   <- !is.na(r) & r > 0 & r <= 2000
    ok[ca$row] <- FALSE

    # 2019: rates 4+ SD from age mean (raw scale, unweighted) left out of fit
    # only -- 2024 NORC re-imputes time unit of such rates (2024 center user
    # guide, CB-508), 2019 file has no such step; w/ them in, 2019 fit misses
    # band inside high cut by 11-20%, w/out within ~3% as 2024 (scratch test
    # 2026-11-10). Rates themselves unchanged.
    if (nsece_year == 2019) {
      z  <- (r - mean(r[ok])) / sd(r[ok])
      out <- ok & abs(z) >= 4
      ok[out] <- FALSE
      cat('  Censored-rate fit, ', a, ': ', sum(out), ' rates 4+ SD from mean left out of fit\n', sep = '')
    }
    x    <- log(r[ok]); wx <- w[ok]

    if (nsece_year == 2024) {
      lo <- ca %>% filter(side == 'low'); hi <- ca %>% filter(side == 'high')
      nll <- function(p) {
        s <- exp(p[2])
        -(sum(wx * dnorm(x, p[1], s, log = TRUE)) +
            sum(w[lo$row] * pnorm(log(lo$cut), p[1], s, log.p = TRUE)) +
            sum(w[hi$row] * pnorm(log(hi$cut), p[1], s, lower.tail = FALSE, log.p = TRUE)))
      }
      est <- optim(c(weighted.mean(x, wx), log(sd(x))), nll)$par
      mu <- est[1]; s <- exp(est[2])
      cut <- ca$cut
    } else {
      # Weighted tail shares from side-model probabilities: center weights
      # put more censored mass in low tail (2019 7.3-8.4% low, 3.0-3.7% high;
      # 2024 observed 6.6-8.5% / 2.7-4.0%), not half each
      wc   <- w[ca$row]
      t_lo <- sum(wc * (1 - ca$p_high)) / (sum(wx) + sum(wc))
      t_hi <- sum(wc * ca$p_high) / (sum(wx) + sum(wc))
      p  <- seq(0.08, 0.92, by = 0.02)
      pb <- (p - t_lo) / (1 - t_lo - t_hi)
      keep <- pb > 0.005 & pb < 0.995
      qq <- lm(wq(x, wx, pb[keep]) ~ qnorm(p[keep]))
      mu <- unname(coef(qq)[1]); s <- unname(coef(qq)[2])
      cut <- if_else(ca$side == 'low', exp(mu + s * qnorm(t_lo)), exp(mu + s * qnorm(1 - t_hi)))
      cat('  Censored-rate tail shares, ', a, ': low ', round(100 * t_lo, 1), '%, high ',
          round(100 * t_hi, 1), '% (center weights)\n', sep = '')
    }
    fill <- tail_mean(mu, s, cut, ca$side)
    nsece_cb[[col]][ca$row] <- fill
    cat('  Censored rates filled, ', a, ': ', sum(ca$side == 'low'), ' low (mean $',
        round(mean(fill[ca$side == 'low']) / 40, 2), '/hr), ', sum(ca$side == 'high'), ' high (mean $',
        round(mean(fill[ca$side == 'high']) / 40, 2), '/hr); lognormal mu ', round(mu, 3),
        ' sigma ', round(s, 3), '\n', sep = '')
  }
  nsece_cb
}



fill_forest_predict <- function(x_train, y_train, x_new, seed, w_train = NULL, probability = FALSE, pmm = FALSE) {

  #----------------------------------------------------------------------------
  # Fits one NSECE fill forest (ranger; NSECE_FILL_RF_NUM_TREES trees, leaf
  # NSECE_FILL_RF_MIN_NODE_SIZE) and predicts rows to fill. Factor columns of
  # x_new take training levels; level unseen in training (or NA) -> most
  # common training level.
  #
  # Params:
  #   - x_train (df): training predictors
  #   - y_train (num): training outcome (0/1 when probability = TRUE)
  #   - x_new (df): predictors of rows to fill, same columns
  #   - seed (int): ranger seed
  #   - w_train (num): case weights, NULL for none
  #   - probability (lgl): probability forest -- returns P(y = 1)
  #   - pmm (lgl): predictive mean matching -- each row takes y_train of a
  #       random donor among 5 w/ closest out-of-bag predictions (seed)
  #
  # Returns: (num) prediction per row of x_new
  #----------------------------------------------------------------------------

  x_train <- as.data.frame(x_train)
  x_new   <- as.data.frame(x_new)[, names(x_train), drop = FALSE]
  for (v in names(x_train)) {
    if (is.factor(x_train[[v]])) {
      lv  <- levels(x_train[[v]])
      top <- names(which.max(table(x_train[[v]])))
      nv  <- as.character(x_new[[v]])
      nv[is.na(nv) | !(nv %in% lv)] <- top
      x_new[[v]] <- factor(nv, levels = lv)
    }
  }
  y   <- if (probability) factor(as.numeric(y_train), levels = c(0, 1)) else as.numeric(y_train)
  fit <- ranger(
    x = x_train, y = y, case.weights = w_train, probability = probability,
    num.trees = NSECE_FILL_RF_NUM_TREES, min.node.size = NSECE_FILL_RF_MIN_NODE_SIZE,
    seed = seed, num.threads = 1
  )
  pred <- predict(fit, x_new, num.threads = 1)$predictions
  if (pmm) {
    po <- fit$predictions
    return(withr::with_seed(seed, vapply(as.numeric(pred), function(v) {
      y[order(abs(po - v))[1:5][sample.int(5, 1)]]
    }, numeric(1))))
  }
  if (probability) as.numeric(pred[, '1']) else as.numeric(pred)
}



fill_reg_x <- function(d, cols, cat_cols = character(0)) {

  #----------------------------------------------------------------------------
  # Design matrix for NSECE fill regressions (fill1208 tests, lib.R reg_x).
  # cat_cols -> dummies, NA / negative -> 0, lowest level dropped. Other
  # columns numeric, NA / negative reserve codes -> 0 plus <col>_na flag.
  #
  # Params:
  #   - d (df): data, one row per record
  #   - cols (chr): predictor columns (absent ones skipped)
  #   - cat_cols (chr): subset of cols read as categories
  #
  # Returns: (df) numeric design columns, one row per row of d
  #----------------------------------------------------------------------------

  out <- list()
  for (cn in intersect(cols, names(d))) {
    v <- as.numeric(d[[cn]])
    if (cn %in% cat_cols) {
      v[is.na(v) | v < 0] <- 0
      for (lv in sort(unique(v))[-1]) out[[paste0(cn, '_', lv)]] <- as.numeric(v == lv)
      next
    }
    bad <- is.na(v) | v < 0
    if (any(bad)) {
      out[[paste0(cn, '_na')]] <- as.numeric(bad)
      v[bad] <- 0
    }
    out[[cn]] <- v
  }
  as.data.frame(out)
}



fill_reg_predict <- function(x_train, y_train, w_train, x_new) {

  #----------------------------------------------------------------------------
  # Weighted least squares fit + prediction for NSECE fills (fill1208 tests,
  # lib.R reg_fit_pred). Columns constant in training dropped; NA
  # (aliased) coefficients -> 0.
  #
  # Params:
  #   - x_train (df): fill_reg_x() design, training rows
  #   - y_train (num): outcome
  #   - w_train (num): weights
  #   - x_new (df): fill_reg_x() design, rows to fill, same columns
  #
  # Returns: (num) linear prediction per row of x_new, unclamped
  #----------------------------------------------------------------------------

  keep    <- vapply(x_train, function(v) length(unique(v)) > 1, logical(1))
  x_train <- x_train[, keep, drop = FALSE]
  x_new   <- x_new[, names(x_train), drop = FALSE]
  fit     <- lm(y ~ ., data = cbind(y = y_train, x_train), weights = w_train)
  b       <- coef(fit)
  b[is.na(b)] <- 0
  as.numeric(cbind(1, as.matrix(x_new)) %*% b)
}



nsece_center_cov <- function(cb) {

  #----------------------------------------------------------------------------
  # Center-level covariates admin records carry too (fill1208 tests, cov.R
  # center_cov): children 0-5 (total, else sum by age), funding items, community
  # poverty / urban density, region.
  #
  # Params:
  #   - cb (df): center file rows, 2019-style names
  #
  # Returns: (tibble) id, cw, kids, lk, region, fed, state, mix, pk, poverty,
  #   urban (factors), fampay, pub (numeric codes)
  #----------------------------------------------------------------------------

  col  <- function(x) if (x %in% names(cb)) as.numeric(cb[[x]]) else rep(NA_real_, nrow(cb))
  ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
  head_by_age <- Reduce(`+`, lapply(ages, function(g) {
    e <- col(paste0('CB9_ENRL_', g))
    if_else(!is.na(e) & e > 0, e, 0)
  }))
  total <- col('CB9_ENRL_0TO5')
  kids  <- if_else(!is.na(total) & total >= 0, total, head_by_age)
  # Missing -> own level; codes outside levels -> base level
  cat_f <- function(x) factor(if_else(is.na(x), -99, x))
  lvl   <- function(x, levels) factor(if_else(x %in% levels, x, levels[1]), levels = levels)
  tibble(
    id      = cb$CB9_METH_CASEID,
    cw      = as.numeric(cb$CB9_METH_WEIGHT),
    kids    = kids,
    lk      = log(pmax(kids, 1)),
    region  = cat_f(col('CB9_REGION')),
    fed     = lvl(col('CB9_RVNU_GOVT_FEDERAL'), c(2, 1)),
    state   = lvl(col('CB9_RVNU_GOVT_STATE'), c(2, 1)),
    mix     = lvl(col('CB9_RVNU_CENTER_FUND_COMBO'), c(2, 4, 6, 8, 7)),
    pk      = lvl(col('CB9_RVNU_PK_STATE_LOC'), c(3, 1, 2, -1)),
    poverty = cat_f(col('CB9_COMM_POVERTY_DENSITY')),
    urban   = cat_f(col('CB9_COMM_URBAN_DENSITY')),
    fampay  = col('CB9_B1_3_FAMPAY'),
    pub     = col('CB9_METH_PUBSCHFLAG')
  )
}



add_resp_partner <- function(links, nsece_hh) {

  #----------------------------------------------------------------------------
  # Adds respondent's co-resident spouse/partner as child's second parent where
  # respondent (member 1) is child's only flagged parent (HH9_PARCH) and the
  # partner (HH9_RSPOUSEPARTNER_LOOP) is a roster adult not flagged for that
  # child. NSECE flags only a child's own parents; ACS family links (IPUMS
  # MOMLOC/POPLOC, 1b) attach a parent's spouse or partner, so unflagged
  # partners left NSECE w/ more single-parent units than ACS (Harris,
  # 2026-12-18). Added partner has no per-child calendar record (WST_PARCH) --
  # missing-hours fill gives hours from D1a, own calendar, forest.
  #
  # Params:
  #   - links (df): hh_id, child_id, hhm_id -- flagged parent-child links
  #   - nsece_hh (df): NSECE household file
  #
  # Returns: (df) links + added rows; column `added` (lgl) marks added partners
  #----------------------------------------------------------------------------

  links <- links %>% mutate(added = FALSE)
  if (!'HH9_RSPOUSEPARTNER_LOOP' %in% names(nsece_hh)) {
    cat('  Respondent partner added as parent: skipped, no HH9_RSPOUSEPARTNER_LOOP\n')
    return(links)
  }

  # Partner in roster: HH9_HHM_AGE_<partner> present, > -9 (household_members rule)
  roster <- nsece_hh %>%
    select(hh_id = HH9_METH_CASEID, matches('^HH9_HHM_AGE_[0-9]+$')) %>%
    pivot_longer(-hh_id, names_to = 'hhm_id', names_prefix = 'HH9_HHM_AGE_',
                 names_transform = as.integer, values_to = 'age') %>%
    filter(suppressWarnings(as.numeric(age)) > -9) %>%
    select(hh_id, hhm_id)
  partner <- nsece_hh %>%
    transmute(hh_id = HH9_METH_CASEID, hhm_id = as.integer(HH9_RSPOUSEPARTNER_LOOP)) %>%
    filter(!is.na(hhm_id), hhm_id > 1) %>%
    semi_join(roster, by = c('hh_id', 'hhm_id'))

  # Children whose only flagged parent is respondent
  resp_only <- links %>%
    group_by(hh_id, child_id) %>%
    filter(n() == 1, hhm_id == 1) %>%
    ungroup() %>%
    select(hh_id, child_id)
  add <- resp_only %>%
    inner_join(partner, by = 'hh_id') %>%
    mutate(added = TRUE)

  # Added partners' raw D1a codes (1 yes, 2 no, 3 DK/ref, negative = skip /
  # not asked) -- missing D1a goes to own calendar, else stays missing
  tb <- if (any(grepl('^HH9_D1A_WORK_[0-9]+$', names(nsece_hh)))) {
    nsece_hh %>%
      select(hh_id = HH9_METH_CASEID, matches('^HH9_D1A_WORK_[0-9]+$')) %>%
      pivot_longer(-hh_id, names_to = 'hhm_id', names_prefix = 'HH9_D1A_WORK_', names_transform = as.integer,
                   values_to = 'd1a') %>%
      semi_join(distinct(add, hh_id, hhm_id), by = c('hh_id', 'hhm_id')) %>%
      pull(d1a) %>%
      table(useNA = 'ifany')
  } else table(character(0))
  cat('  Respondent partner added as parent:', nrow(add), 'children,', n_distinct(add$hh_id), 'households (of',
      nrow(resp_only), 'children w/ respondent only flagged parent) | partners\' D1a codes:',
      paste(names(tb), tb, sep = ':', collapse = ' '), '\n')
  bind_rows(links, add) %>% arrange(hh_id, child_id, hhm_id)
}



work_status_x <- function(hours_x, pu, worked_last_week) {

  #----------------------------------------------------------------------------
  # Work-status fill inputs per parent: hours-forest inputs w/o section D
  # (pay) or calendar (earner rank) items -- parents w/o D1a lack them -- plus
  # other parent's D1a, added-partner flag. Same columns as fill test
  # t_parent_worked.R.
  #
  # Params:
  #   - hours_x (df): hours-forest inputs (hh_id, hhm_id, w, inputs)
  #   - pu (df): parent units (hhm_id1, hhm_id2, partner_added)
  #   - worked_last_week (df): hh_id, hhm_id, worked (1 yes, 2 no)
  #
  # Returns: (df) hh_id, hhm_id, w + WORK_STATUS_VARS
  #----------------------------------------------------------------------------

  pairs <- pu %>%
    filter(!is.na(hhm_id2)) %>%
    distinct(hh_id, hhm_id1, hhm_id2, .keep_all = TRUE) %>%
    { bind_rows(transmute(., hh_id, hhm_id = hhm_id1, other = hhm_id2, added = 0),
                transmute(., hh_id, hhm_id = hhm_id2, other = hhm_id1,
                          added = as.numeric(coalesce(partner_added, FALSE)))) } %>%
    distinct(hh_id, hhm_id, .keep_all = TRUE) %>%
    left_join(worked_last_week %>% rename(other = hhm_id, o_wk = worked), by = c('hh_id', 'other')) %>%
    transmute(hh_id, hhm_id, added, o_wk = coalesce(as.numeric(o_wk), -9))
  hours_x %>%
    left_join(pairs, by = c('hh_id', 'hhm_id')) %>%
    mutate(o_wk = coalesce(o_wk, -9), added = coalesce(added, 0)) %>%
    select(hh_id, hhm_id, w, all_of(WORK_STATUS_VARS))
}
WORK_STATUS_VARS <- c('care_n', 'incq_n', 'linc', 'p_age', 'age_months', 'male', 'n_parents', 'pov', 'region',
                      'urban', 'o_wk', 'added')



fill_logit_predict <- function(x_train, y_train, w_train, x_new) {

  #----------------------------------------------------------------------------
  # Weighted logistic regression (quasibinomial, weights scaled to mean 1) on
  # WORK_STATUS_VARS -- region, urban, other parent's D1a as factors.
  # Unpredictable row -> weighted training mean.
  #
  # Params:
  #   - x_train, x_new (df): WORK_STATUS_VARS columns
  #   - y_train (num): 0/1
  #   - w_train (num): weights
  #
  # Returns: (num) P(y = 1) per row of x_new
  #----------------------------------------------------------------------------

  des <- function(x) x %>%
    transmute(across(all_of(setdiff(WORK_STATUS_VARS, c('region', 'urban', 'o_wk')))),
              region = factor(region, c(0, 1:4)), urban = factor(urban), o_wk = factor(o_wk, c(-9, 1, 2)))
  dd  <- des(x_train) %>% mutate(y = y_train)
  fit <- suppressWarnings(glm(y ~ ., data = dd, family = quasibinomial(), weights = w_train / mean(w_train)))
  nd  <- des(x_new)
  nd$urban <- factor(as.character(nd$urban), levels(dd$urban))
  p <- suppressWarnings(as.numeric(predict(fit, nd, type = 'response')))
  coalesce(p, weighted.mean(y_train, w_train))
}



parent_work_pay_raw <- function(nsece_hh) {

  #----------------------------------------------------------------------------
  # Per household member: reported calendar work hours (WST_HRS_TOT, first
  # child record, as parent_hours in run_nsece_processing()), D1a worked last
  # week (1 yes / 2 no), hourly pay (D3D wage / unit). Same rules as parent
  # labor-supply block -- built separately, parent-sex fill runs before it.
  #
  # Params:
  #   - nsece_hh (df): household file, 2019-style names
  #
  # Returns: (tibble) hh_id, hhm_id, h (NA = no record), wk (NA = not 1/2),
  #   pay ($/hr, NA = none)
  #----------------------------------------------------------------------------

  hi_cols     <- grep('^HH9_WST_PARCH_HI_[1-9]$',    names(nsece_hh), value = TRUE)
  lo_cols     <- grep('^HH9_WST_PARCH_LO_[1-9]$',    names(nsece_hh), value = TRUE)
  hrs_hi_cols <- grep('^HH9_WST_HRS_TOT_PHI_[1-9]$', names(nsece_hh), value = TRUE)
  hrs_lo_cols <- grep('^HH9_WST_HRS_TOT_PLO_[1-9]$', names(nsece_hh), value = TRUE)
  work_cols   <- grep('^HH9_D1A_WORK_[0-9]+$',       names(nsece_hh), value = TRUE)
  wage_cols   <- grep('^HH9_D3D_WAGE_TC_[0-9]+$',    names(nsece_hh), value = TRUE)
  unit_cols   <- grep('^HH9_D3D_UNIT_[0-9]+$',       names(nsece_hh), value = TRUE)

  hours <- nsece_hh %>%
    select(hh_id = HH9_METH_CASEID, all_of(hi_cols), all_of(lo_cols), all_of(hrs_hi_cols), all_of(hrs_lo_cols)) %>%
    pivot_longer(-hh_id) %>%
    mutate(
      variable = if_else(grepl('WST_HRS_TOT_P', name), 'hours', 'hhm_id'),
      earner   = if_else(grepl('HI', name), 'primary', 'secondary'),
      child_id = as.integer(str_sub(name, start = -1))
    ) %>%
    select(-name) %>%
    pivot_wider(names_from = variable) %>%
    filter(hhm_id > 0, hours >= 0) %>%
    group_by(hh_id, hhm_id) %>%
    summarise(h = first(hours), .groups = 'drop') %>%
    mutate(hhm_id = as.integer(hhm_id))

  worked <- nsece_hh %>%
    select(hh_id = HH9_METH_CASEID, all_of(work_cols)) %>%
    mutate(across(all_of(work_cols), as.integer)) %>%
    pivot_longer(-hh_id, names_to = 'hhm_id', names_prefix = 'HH9_D1A_WORK_', values_to = 'wk') %>%
    mutate(hhm_id = as.integer(hhm_id)) %>%
    filter(wk %in% c(1L, 2L))

  pay <- nsece_hh %>%
    select(hh_id = HH9_METH_CASEID, all_of(wage_cols), all_of(unit_cols)) %>%
    pivot_longer(-hh_id, names_to = c('name', 'hhm_id'), names_pattern = 'HH9_D3D_(WAGE_TC|UNIT)_([0-9]+)$') %>%
    mutate(hhm_id = as.integer(hhm_id)) %>%
    pivot_wider() %>%
    transmute(
      hh_id, hhm_id,
      pay      = if_else(is.na(WAGE_TC) | WAGE_TC < 0, NA, WAGE_TC),
      pay_unit = if_else(is.na(UNIT) | UNIT %in% c(7, 8), NA, UNIT)
    ) %>%
    mutate(pay = case_when(
      pay == 0      ~ NA,
      pay_unit == 1 ~ pay,
      pay_unit == 2 ~ pay / 8,
      pay_unit == 3 ~ pay / 40,
      pay_unit == 4 ~ pay / 80,
      pay_unit == 5 ~ pay / (2080 / 12),
      pay_unit == 6 ~ pay / 2080,
      TRUE          ~ NA
    )) %>%
    select(hh_id, hhm_id, pay)

  hours %>%
    full_join(worked, by = c('hh_id', 'hhm_id')) %>%
    full_join(pay, by = c('hh_id', 'hhm_id'))
}



couple_sex_x <- function(age1, age2, hi, h1, h2, wk1, wk2, pay1, pay2, income, region) {

  #----------------------------------------------------------------------------
  # Parent-sex forest inputs for one couple orientation (fill1208 t2_sex.R
  # fnum, 14 columns). NA -> -9; missing pay -> 0 log pay; income -> log1p,
  # NA 0.
  #
  # Params:
  #   - age1, age2 (dbl): parent ages (negative = missing)
  #   - hi (dbl): +1 parent 1 most work hours (WST_PARCH_HI), -1 parent 2, 0 unknown
  #   - h1, h2 (dbl): reported calendar work hours
  #   - wk1, wk2 (int): D1a worked last week (1 / 2)
  #   - pay1, pay2 (dbl): hourly pay
  #   - income (dbl): household annual income
  #   - region (int): census region
  #
  # Returns: (tibble) gap, hi, h1, h2, hdiff, wk1, wk2, lpay1, lpay2, ldiff,
  #   age1, age2, linc, region
  #----------------------------------------------------------------------------

  na9   <- function(v) if_else(is.na(v), -9, as.numeric(v))
  age1  <- if_else(!is.na(age1) & age1 >= 0, as.numeric(age1), NA_real_)
  age2  <- if_else(!is.na(age2) & age2 >= 0, as.numeric(age2), NA_real_)
  h1    <- na9(h1)
  h2    <- na9(h2)
  lpay1 <- if_else(is.na(pay1), 0, log(pmax(pay1, 1e-9)))
  lpay2 <- if_else(is.na(pay2), 0, log(pmax(pay2, 1e-9)))
  tibble(
    gap    = na9(age1 - age2),
    hi     = as.numeric(hi),
    h1     = h1,
    h2     = h2,
    hdiff  = h1 - h2,
    wk1    = na9(wk1),
    wk2    = na9(wk2),
    lpay1  = lpay1,
    lpay2  = lpay2,
    ldiff  = lpay1 - lpay2,
    age1   = na9(age1),
    age2   = na9(age2),
    linc   = coalesce(log1p(pmax(as.numeric(income), 0)), 0),
    region = na9(region)
  )
}



fill_hb_hours <- function(nsece_hb, hb_hours) {

  #----------------------------------------------------------------------------
  # Home-based owner, helper weekly hours unreported -> weighted least squares
  # prediction (fill1208 t_hb.R reg_full; Anna, 2026-12-08; replaces
  # weighted means of listed providers). Sample = listed providers w/ same
  # filters as home_inputs. 26 HB9_ predictors through fill_reg_x() (region,
  # urban density as dummies); helper model adds owner's own reported hours.
  # Owner weights = provider weight; helper = provider weight x helpers.
  # Predictions clamped to [0, 60].
  #
  # Params:
  #   - nsece_hb (df): home-based provider file
  #   - hb_hours (tibble): hb_id, own_hrs, helper_hrs (NA = not reported)
  #
  # Returns: (tibble) hb_hours w/ own_hrs, helper_hrs filled for listed
  #   sample (helper only where helpers > 0)
  #----------------------------------------------------------------------------

  x_cols <- c('HB9_ENRL_TOTAL', 'HB9_ENRL_PAID_NUMCH', 'HB9_ENRL_SAMEHH', 'HB9_ENRL_HOMELESS', 'HB9_PRGM_PAID',
              'HB9_PRGM_SPONSOR_L', 'HB9_REGION', 'HB9_COMM_URBAN_DENSITY', 'HB9_COMM_POVERTY_DENSITY', 'HB9_H2_NUMHELP',
              'HB9_STAFF_PRCNT_OUTSIDE', 'HB9_STAFF_PRCNT_PAID', 'HB9_STAFF_PRCNT_UNDER30YRS', 'HB9_STAFF_PRCNT_OVER60YRS',
              'HB9_STAFF_EDUC_PRCNT_4YR', 'HB9_CAREER_EDUC', 'HB9_TOTAL_EVENING_TC', 'HB9_TOTAL_NONSTD_TC',
              'HB9_TOTAL_OVERNIGHT_TC', 'HB9_TOTAL_WEEKEND_TC', 'HB9_RVNU_WEEKLY', 'HB9_RVNU_GOVT_NUMCH_CCSUBS',
              'HB9_CHAR_PAST_UNPAIDREL', 'HB9_CHAR_PAST_PAIDREL', 'HB9_CHAR_PAST_PAIDNOREL', 'HB9_CHAR_PAST_LICENSED')
  cat_cols <- c('HB9_REGION', 'HB9_COMM_URBAN_DENSITY')

  s <- nsece_hb %>%
    filter(HB9_METH_SAMPLE_SOURCE == 2, HB9_ENRL_TOTAL >= 0, HB9_CAREER_EDUC > 0, HB9_H2_NUMHELP > -4,
           HB9_STAFF_EDUC_PRCNT_4YR != -1, HB9_STAFF_EDUC_PRCNT_4YR != -3) %>%
    mutate(hb_id     = HB9_METH_CASEID,
           w         = as.numeric(HB9_METH_WEIGHT),
           n_helpers = if_else(HB9_H2_NUMHELP == -2, 0, as.numeric(HB9_H2_NUMHELP))) %>%
    inner_join(hb_hours, by = 'hb_id')

  # Owner
  own_fill <- s$own_hrs
  tr <- !is.na(s$own_hrs)
  te <- is.na(s$own_hrs)
  if (any(te)) {
    x <- fill_reg_x(s, x_cols, cat_cols)
    own_fill[te] <- pmin(pmax(fill_reg_predict(x[tr, , drop = FALSE], s$own_hrs[tr], s$w[tr], x[te, , drop = FALSE]), 0), 60)
  }

  # Helper -- adds owner's own reported hours (NA -> 0 + flag)
  helper_fill <- s$helper_hrs
  trh <- s$n_helpers > 0 & !is.na(s$helper_hrs)
  teh <- s$n_helpers > 0 & is.na(s$helper_hrs)
  if (any(teh)) {
    x <- fill_reg_x(s, c(x_cols, 'own_hrs'), cat_cols)
    helper_fill[teh] <- pmin(pmax(fill_reg_predict(x[trh, , drop = FALSE], s$helper_hrs[trh], (s$w * s$n_helpers)[trh],
                                                   x[teh, , drop = FALSE]), 0), 60)
  }

  cat('  Home-based hours fill (listed providers, regression): owner', sum(te), 'of', nrow(s),
      '(mean filled', round(mean(own_fill[te]), 1), 'h vs reported', round(weighted.mean(s$own_hrs[tr], s$w[tr]), 1),
      ') | helper', sum(teh), 'of', sum(s$n_helpers > 0), '(mean filled', round(mean(helper_fill[teh]), 1), 'h vs reported',
      round(weighted.mean(s$helper_hrs[trh], (s$w * s$n_helpers)[trh]), 1), ')\n')

  hb_hours %>%
    left_join(tibble(hb_id = s$hb_id, own_fill = own_fill, helper_fill = helper_fill), by = 'hb_id') %>%
    mutate(own_hrs    = coalesce(own_hrs, own_fill),
           helper_hrs = coalesce(helper_hrs, helper_fill)) %>%
    select(-own_fill, -helper_fill)
}



fill_center_enrollment_nonresponse <- function(nsece_cb, ages) {

  #----------------------------------------------------------------------------
  # 2024 interviewed centers w/ all six age enrollment items -1 (55 centers):
  # children 0-5 from weighted least squares of log(max(total 0-5, 1)) on
  # region, funding items, poverty / urban density, auspice, public-school
  # flag; Duan smearing (center weights). Fit on interviewed centers w/ known
  # total (fill1208 f6c.R regression_items; Anna, 2026-12-08). Total split
  # across six ages by center-weighted mean age shares of responding
  # interviewed centers, same auspice (all responding if < 30 in auspice).
  # Records w/ some ages -1 untouched (those ages -> 0 by caller).
  #
  # Params:
  #   - nsece_cb (df): 2024 center file, 2019-style names, raw enrollment codes
  #   - ages (chr): enrollment age suffixes (INF ... 5YR)
  #
  # Returns: (df) nsece_cb w/ CB9_ENRL_<age>, CB9_ENRL_0TO5 filled for those
  #   centers, FILL_ENRL_CENTER flag (lgl)
  #----------------------------------------------------------------------------

  col <- function(x) if (x %in% names(nsece_cb)) as.numeric(nsece_cb[[x]]) else rep(NA_real_, nrow(nsece_cb))
  E   <- sapply(ages, function(a) col(paste0('CB9_ENRL_', a)))
  ds1 <- nsece_cb$CB9_METH_DATA_SOURCE %in% 1
  all_neg <- ds1 & rowSums(E == -1, na.rm = TRUE) == length(ages)
  nsece_cb$FILL_ENRL_CENTER <- all_neg
  if (!any(all_neg)) return(nsece_cb)

  aus <- col('CB9_PRGM_AUSPICE_EXP')
  pub <- col('CB9_METH_PUBSCHFLAG')
  tot <- col('CB9_ENRL_0TO5')
  cv  <- nsece_center_cov(nsece_cb) %>%
    mutate(auspice = factor(if_else(is.na(aus) | aus < 0, -99, aus)),
           pubf    = factor(if_else(is.na(pub), -99, pub)),
           lt      = log(pmax(tot, 1)))
  fvars <- c('region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'auspice', 'pubf')

  train <- ds1 & !all_neg & !is.na(tot) & tot >= 0 & !is.na(cv$cw) & cv$cw > 0
  d_tr  <- droplevels(cv[train, ])
  fit   <- lm(lt ~ region + fed + state + mix + pk + poverty + urban + auspice + pubf, data = d_tr, weights = cw)
  smear <- weighted.mean(exp(residuals(fit)), weights(fit))

  # Level unseen in training -> base level
  d_new <- cv[all_neg, ]
  for (v in fvars) {
    lv <- levels(d_tr[[v]])
    nv <- as.character(d_new[[v]])
    d_new[[v]] <- factor(if_else(nv %in% lv, nv, lv[1]), levels = lv)
  }
  total_hat <- pmax(exp(suppressWarnings(predict(fit, newdata = d_new))) * smear, 0)

  # Age shares: responding interviewed centers (all six ages >= 0, some children)
  resp  <- ds1 & !all_neg & rowSums(!is.na(E) & E >= 0) == length(ages) & rowSums(pmax(E, 0), na.rm = TRUE) > 0 &
    !is.na(cv$cw)
  sh    <- E[resp, , drop = FALSE] / rowSums(E[resp, , drop = FALSE])
  ws    <- cv$cw[resp]
  aus_r <- as.character(cv$auspice[resp])
  overall <- colSums(sh * ws) / sum(ws)
  shares  <- t(vapply(as.character(cv$auspice[all_neg]), function(a) {
    k <- aus_r == a
    if (sum(k) >= 30) colSums(sh[k, , drop = FALSE] * ws[k]) / sum(ws[k]) else overall
  }, numeric(length(ages))))

  for (j in seq_along(ages)) {
    enrl_col <- paste0('CB9_ENRL_', ages[j])
    v <- as.numeric(nsece_cb[[enrl_col]])
    v[all_neg] <- total_hat * shares[, j]
    nsece_cb[[enrl_col]] <- v
  }
  v <- as.numeric(nsece_cb$CB9_ENRL_0TO5)
  v[all_neg] <- total_hat
  nsece_cb$CB9_ENRL_0TO5 <- v

  cat('  Center enrollment, whole-center nonresponse (all six ages -1): filled', sum(all_neg),
      'centers | mean children 0-5', round(mean(total_hat), 1), '(fit on', sum(train), 'centers, weighted mean',
      round(weighted.mean(tot[train], cv$cw[train]), 1), ')\n')
  nsece_cb
}



fill_center_ft_share <- function(nsece_cb, E, FT, is_admin, filled_center) {

  #----------------------------------------------------------------------------
  # 2024 center full-time share unknown (-4; also any negative share of
  # whole-center enrollment fills) where age has children: per age, weighted
  # least squares (fill1208 t_ft.R reg_traits_othft; Anna, 2026-12-08). Fit
  # on interviewed centers w/ children, known share at that age; weights =
  # center weight x enrollment. Inputs: public-school flag, for-profit, Head
  # Start / public pre-K funded children, region, urban density (dummies),
  # log(enrollment + 1), unweighted mean known share of center's other ages
  # (0 + flag if none). Clamped [0, 100]. Age w/ < 60 fit rows keeps
  # enrollment-weighted mean share (old rule). -4 w/o children -> -2.
  #
  # Params:
  #   - nsece_cb (df): 2024 center file, 2019-style names
  #   - E (mat): enrollment by age (rows = centers, cols = ages), >= 0
  #   - FT (mat): raw full-time share by age (percent; negative = code)
  #   - is_admin (lgl): administrative-data center
  #   - filled_center (lgl): whole-center enrollment fill
  #
  # Returns: (list) ft (mat, filled shares), filled (lgl mat, cells filled)
  #----------------------------------------------------------------------------

  ages   <- colnames(E)
  w_c    <- as.numeric(nsece_cb$CB9_METH_WEIGHT)
  x_cols <- intersect(c('CB9_METH_PUBSCHFLAG', 'CB9_A8_PROFIT_R2', 'CB9_REGION', 'CB9_COMM_URBAN_DENSITY',
                        'CB9_F15_CHILD_FUND_HS_IND', 'CB9_F16_CHILD_FUND_PK_IND'), names(nsece_cb))
  cat_cols <- c('CB9_REGION', 'CB9_COMM_URBAN_DENSITY')
  known  <- !is.na(FT) & FT >= 0 & !is.na(E) & E > 0
  ft_out <- FT
  filled <- matrix(FALSE, nrow(FT), ncol(FT), dimnames = dimnames(FT))
  n_reg  <- 0
  n_mean <- 0

  for (j in seq_along(ages)) {
    has_kids <- !is.na(E[, j]) & E[, j] > 0
    recip    <- which(has_kids & !is.na(FT[, j]) & (FT[, j] == -4 | (filled_center & FT[, j] < 0)))
    train    <- which(!is_admin & !filled_center & known[, j])
    w_j      <- w_c * E[, j]
    pred     <- rep(weighted.mean(FT[train, j], w_j[train]), length(recip))
    if (length(recip) > 0 && length(train) >= 60) {
      # Other ages' known shares, unweighted mean
      oth  <- FT[, -j, drop = FALSE]
      oth[!known[, -j, drop = FALSE]] <- NA
      othm <- rowMeans(oth, na.rm = TRUE)
      rows <- c(train, recip)
      d    <- as.data.frame(nsece_cb)[rows, x_cols, drop = FALSE]
      d$log_enr <- log(E[rows, j] + 1)
      x <- fill_reg_x(d, c(x_cols, 'log_enr'), cat_cols)
      x$othm    <- if_else(is.na(othm[rows]), 0, othm[rows])
      x$othm_na <- as.numeric(is.na(othm[rows]))
      itr  <- seq_along(train)
      ite  <- length(train) + seq_along(recip)
      pred <- pmin(pmax(fill_reg_predict(x[itr, , drop = FALSE], FT[train, j], w_j[train], x[ite, , drop = FALSE]), 0), 100)
      n_reg <- n_reg + length(recip)
    } else {
      n_mean <- n_mean + length(recip)
    }
    ft_out[recip, j] <- pred
    filled[recip, j] <- TRUE
    ft_out[!filled[, j] & FT[, j] %in% -4, j] <- -2
  }

  cat('  Center full-time share unknown, by age: filled', sum(filled), 'center-age cells (regression', n_reg,
      '| weighted mean, < 60 fit rows', n_mean, ') | mean filled share',
      if (any(filled)) round(mean(ft_out[filled]), 1) else NA, '%\n')
  list(ft = ft_out, filled = filled)
}



fill_unpriced_center_cells <- function(centers, nsece_cb, seed) {

  #----------------------------------------------------------------------------
  # Interviewed center age cells w/ children but no price (missing posted
  # rate; not free) -> split between Low-, High-Priced Center-Based by Low
  # share (fill1208 f5.R; Anna, 2026-12-08; old rule left them out of every
  # sector). Low share = FTE-weighted Low share of center's other priced
  # Low / High cells; none -> probability-style regression forest (Low = 1
  # vs High among priced paying cells, weights = center weight x FTE) on age
  # bin, log children, center_cov items, family-pay, public-school,
  # for-profit, auspice, chain codes. Clamped [0, 1]. Each filled cell
  # becomes two rows (Low, High), enrollment, FTE scaled by cell_share.
  #
  # Params:
  #   - centers (tibble): processed_centers -- id, center_weight, age_bin,
  #       ecec_choice, enrollment, enrollment_fte, price
  #   - nsece_cb (df): interviewed center file (covariates)
  #   - seed (int): forest seed
  #
  # Returns: (tibble) centers w/ filled cells split, cell_share column (1 for
  #   cells not split)
  #----------------------------------------------------------------------------

  low   <- 'Low-Priced Center-Based'
  high  <- 'High-Priced Center-Based'
  centers$cell_share <- 1
  recip <- !is.na(centers$enrollment) & centers$enrollment > 0 & is.na(centers$ecec_choice)
  if (!any(recip)) {
    cat('  Center cells w/ children, no price: none\n')
    return(centers)
  }

  priced <- centers %>%
    filter(ecec_choice %in% c(low, high)) %>%
    mutate(y = as.numeric(ecec_choice == low), w = center_weight * enrollment_fte)

  # Step 1: center's other priced Low / High cells
  other <- priced %>%
    group_by(id) %>%
    summarise(other_low = sum(w * y) / sum(w), .groups = 'drop') %>%
    filter(is.finite(other_low))

  # Step 2: forest
  col <- function(x) if (x %in% names(nsece_cb)) as.numeric(nsece_cb[[x]]) else rep(NA_real_, nrow(nsece_cb))
  cat_f <- function(x) factor(if_else(is.na(x), -99, x))
  cv <- nsece_center_cov(nsece_cb) %>%
    mutate(fampay_f = cat_f(fampay),
           pub_f    = cat_f(pub),
           profit   = cat_f(col('CB9_A8_PROFIT_R2')),
           auspice  = cat_f(col('CB9_PRGM_AUSPICE_EXP')),
           chain    = cat_f(col('CB9_A9_CHAIN_R'))) %>%
    select(-cw, -kids, -fampay, -pub)
  xs <- c('age', 'lk', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'region', 'fampay_f', 'pub_f', 'profit',
          'auspice', 'chain')
  tr <- priced %>%
    inner_join(cv, by = 'id') %>%
    filter(!is.na(w), w > 0) %>%
    mutate(age = factor(age_bin))
  xs <- xs[vapply(xs, function(v) length(unique(tr[[v]])) > 1, logical(1))]

  new <- centers[recip, ] %>%
    left_join(other, by = 'id') %>%
    left_join(cv, by = 'id') %>%
    mutate(age = factor(age_bin))
  low_share <- new$other_low
  use_rf    <- is.na(low_share)
  if (any(use_rf)) {
    low_share[use_rf] <- pmin(pmax(
      fill_forest_predict(tr[, xs], tr$y, new[use_rf, xs], seed = seed, w_train = tr$w), 0), 1)
  }

  filled <- centers[recip, ] %>% mutate(low_share = low_share)
  cat('  Center cells w/ children, no price: split Low / High for', sum(recip), 'cells (', sum(!use_rf),
      'from center\'s other priced cells,', sum(use_rf), 'forest ) | mean Low share', round(mean(low_share), 3),
      '| weighted children', round(sum(filled$center_weight * filled$enrollment)), '\n')

  bind_rows(
    centers[!recip, ],
    filled %>% mutate(ecec_choice = low,  cell_share = low_share),
    filled %>% mutate(ecec_choice = high, cell_share = 1 - low_share)
  ) %>%
    select(-low_share) %>%
    filter(cell_share > 0) %>%
    mutate(enrollment     = enrollment * cell_share,
           enrollment_fte = enrollment_fte * cell_share) %>%
    arrange(id, age_bin)
}



predict_admin_ft_share <- function(nsece_cb, nsece_cb_admin, seed) {

  #----------------------------------------------------------------------------
  # 2024 administrative-data centers: full-time share of children 0-5
  # (fill1208 f1.R forest; Anna, 2026-12-08; replaces 1 / 0 / 0.5 from
  # ADMIN_FULLTIME_CARE / PARTTIME_CARE alone). Regression forest of
  # child-weighted full-time share on offering (full only / part only /
  # both or other), log children, 7 center_cov items. Fit on interviewed
  # centers w/ children, known shares (no filled cells); weights = center
  # weight x children. Interviewed centers lack ADMIN_ items -- offering
  # from schedule: full day = mean open hours on open weekdays >= 6, part
  # day = drop-in care offered. Clamped [0, 1].
  #
  # Params:
  #   - nsece_cb (df): interviewed center file (harmonized, FILL_ flags)
  #   - nsece_cb_admin (df): administrative-data center file
  #   - seed (int): forest seed
  #
  # Returns: (num) full-time share per row of nsece_cb_admin
  #----------------------------------------------------------------------------

  ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
  col  <- function(d, x) if (x %in% names(d)) as.numeric(d[[x]]) else rep(NA_real_, nrow(d))
  cbi  <- nsece_cb %>% filter(CB9_METH_DATA_SOURCE %in% 1)

  # Child-weighted known full-time share
  E  <- sapply(ages, function(a) col(cbi, paste0('CB9_ENRL_', a)))
  FT <- sapply(ages, function(a) col(cbi, paste0('CB9_ENRL_FT_', a)))
  filled_ft <- sapply(ages, function(a) col(cbi, paste0('FILL_FT_', a)) %in% 1)
  ok <- !is.na(FT) & FT >= 0 & !is.na(E) & E > 0 & !filled_ft
  ok[col(cbi, 'FILL_ENRL_CENTER') %in% 1, ] <- FALSE
  e_ok <- ifelse(ok, E, 0)
  den  <- rowSums(e_ok)
  ft   <- if_else(den > 0, rowSums(e_ok * ifelse(ok, FT, 0)) / 100 / pmax(den, 1e-9), NA_real_)

  # Offering proxy, interviewed
  hrs <- sapply(c('MON', 'TUE', 'WED', 'THU', 'FRI'), function(d) col(cbi, paste0('CB9_SCHDL_TOTHRS_', d)))
  hrs[!is.na(hrs) & hrs <= 0] <- NA
  mh       <- rowMeans(hrs, na.rm = TRUE)
  full_day <- !is.na(mh) & mh >= 6
  dropin   <- col(cbi, 'CB9_A14_DROPIN') %in% 1
  off_i    <- case_when(full_day & !dropin  ~ 'full_only',
                        !full_day & !dropin ~ 'part_only',
                        TRUE                ~ 'both_or_else')

  # Offering, admin
  full  <- col(nsece_cb_admin, 'CB9_ADMIN_FULLTIME_CARE')
  part  <- col(nsece_cb_admin, 'CB9_ADMIN_PARTTIME_CARE')
  off_a <- case_when(full %in% 1 & part %in% 2 ~ 'full_only',
                     full %in% 2 & part %in% 1 ~ 'part_only',
                     TRUE                      ~ 'both_or_else')

  xs   <- c('off_f', 'lk', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'region')
  cv_i <- nsece_center_cov(cbi) %>% mutate(off_f = factor(off_i), y = ft)
  cv_a <- nsece_center_cov(nsece_cb_admin) %>% mutate(off_f = factor(off_a))
  tr   <- cv_i %>% filter(!is.na(y), kids > 0, !is.na(cw), cw > 0)

  s <- pmin(pmax(fill_forest_predict(tr[, xs], tr$y, cv_a[, xs], seed = seed, w_train = tr$cw * tr$kids), 0), 1)
  cat('  Administrative-data full-time share (forest): fit on', nrow(tr), 'interviewed centers (weighted mean',
      round(weighted.mean(tr$y, tr$cw * tr$kids), 3), ') | admin mean', round(mean(s), 3), 'by offering:',
      paste(names(tapply(s, off_a, mean)), round(tapply(s, off_a, mean), 3), sep = ' ', collapse = ', '), '\n')
  s
}



child_calendar_provider_hours <- function(nsece_root, nsece_settings) {

  #----------------------------------------------------------------------------
  # 2024 weekly hours each child spent w/ each rostered provider, from the
  # child calendar (HH4_CHCAL_R_X_Z: child X, 15-min block Z = 1..672; value
  # k = 1..6 -> non-parent provider k, same numbering as the provider roster
  # -- calendar top provider = roster top provider for 97.6% of children w/
  # counted care, archive npcg1123 pomatch.R). Typical-week households (-2)
  # give no rows.
  #
  # Params:
  #   - nsece_root (chr): NSECE raw folder
  #   - nsece_settings (list): get_nsece_year_settings(2024)
  #
  # Returns: (tibble) hh_id, child_id, provider_id, cal_hrs (> 0 only)
  #----------------------------------------------------------------------------

  path <- file.path(nsece_root, nsece_settings$folder, nsece_settings$files$calendar)
  hdr  <- names(fread(path, nrows = 0))
  chc  <- grep('^HH4_CHCAL_R_[0-9]+_[0-9]+$', hdr, value = TRUE)
  cal  <- fread(path, select = c('HH4_METH_CASEID', chc))

  bind_rows(lapply(1:9, function(x) {
    cols <- paste0('HH4_CHCAL_R_', x, '_', 1:672)
    if (!all(cols %in% chc)) return(NULL)
    m <- as.matrix(cal[, ..cols])
    bind_rows(lapply(1:6, function(k) {
      tibble(hh_id = cal$HH4_METH_CASEID, child_id = x, provider_id = k,
             cal_hrs = rowSums(m == k, na.rm = TRUE) / 4)
    }))
  })) %>%
    filter(cal_hrs > 0)
}



parent_calendar_hours <- function(nsece_root, nsece_settings) {

  #----------------------------------------------------------------------------
  # 2024 weekly work-related hours per parent from the adult calendar
  # (HH4_ADCAL_Y_Z: member Y, 15-min block Z = 1..672, Monday 12:00am first).
  # Codes 1 work, 2 school, 3 training count (as NORC's WST hours do); 0
  # none; 4 missing; -2 no calendar (typical-week version), 8 skipped
  # section D, 9 no member -> no calendar for that member. Missing block
  # takes member's own share of work-related blocks at same time of day on
  # observed days (masked test: abs error ~10 h vs ~15 h for any donor
  # rule). All 672 missing -> NA.
  #
  # Params:
  #   - nsece_root (chr): NSECE raw folder
  #   - nsece_settings (list): get_nsece_year_settings(2024)
  #
  # Returns: (tibble) hh_id, hhm_id, cal_hours, cal_missing_blocks
  #----------------------------------------------------------------------------

  path <- file.path(nsece_root, nsece_settings$folder, nsece_settings$files$calendar)
  hdr  <- names(fread(path, nrows = 0))
  ad   <- grep('^HH4_ADCAL_[0-9]+_[0-9]+$', hdr, value = TRUE)
  cal  <- fread(path, select = c('HH4_METH_CASEID', ad))
  t_of <- ((1:672) - 1) %% 96 + 1

  bind_rows(lapply(sort(unique(as.integer(sub('^HH4_ADCAL_([0-9]+)_.*', '\\1', ad)))), function(y) {
    cols <- paste0('HH4_ADCAL_', y, '_', 1:672)
    if (!all(cols %in% ad)) return(NULL)
    m     <- as.matrix(cal[, ..cols])
    valid <- rowSums(m >= 0 & m <= 4, na.rm = TRUE) == 672
    m     <- m[valid, , drop = FALSE]
    if (!nrow(m)) return(NULL)
    work  <- m >= 1 & m <= 3
    miss  <- m == 4
    fill  <- rep(0, nrow(m))
    for (t in 1:96) {
      idx   <- which(t_of == t)
      n_obs <- rowSums(!miss[, idx, drop = FALSE])
      share <- if_else(n_obs > 0, rowSums(work[, idx, drop = FALSE]) / n_obs, 0)
      fill  <- fill + rowSums(miss[, idx, drop = FALSE]) * share
    }
    n_miss <- rowSums(miss)
    tibble(hh_id = cal$HH4_METH_CASEID[valid], hhm_id = y,
           cal_hours = if_else(n_miss == 672, NA_real_, (rowSums(work) + fill) / 4),
           cal_missing_blocks = n_miss)
  }))
}



recode_2019_center_coding <- function(providers, children, households, seed = 76) {

  #----------------------------------------------------------------------------
  # Puts 2019 care-type coding on 2024 rules. 2024 item C17 (kind of single
  # activity a provider offers) moved some arrangements NORC would code 5
  # (other organizational) to 4 (center-based) or 6 (K-8). 2019 file has no
  # C17, so no record-level recode exists. OPRE raises its 2019 estimates of
  # any center use 7.2% under 3, 8.7% ages 3-5 (2024 household book of
  # tables, Appendix B). Those factors include 2024 Head Start / public pre-K
  # moves (13 of 103 moved arrangements); 2019 already codes every Head
  # Start / pre-K arrangement as center (361 arrangements of children <5,
  # 1.06 mil weighted; none type 5) -> factors scaled by 2024 non-Head-Start
  # share of C17 increase (implied 1.0600 / 1.0746 under 3, 1.0818 / 1.0870
  # at 3-5): 1.058, 1.082 (Anna, 2026-12-01).
  #
  # Eligible: children 0-5 w/ regular type-5 arrangement, no regular type-4
  # one. Calibrated selection (logit calibration, per age band): each
  # eligible child gets chance p = plogis(a + z'b), solved so expected moved
  # weight = (factor - 1) x weighted children w/ center use, and moved
  # children's weighted means of z = 2024 C17-moved children's (ex Head
  # Start / pre-K): type-5 weekly hours group (10-19, 20-34, 35+; <10 base),
  # paid (any regular type-5 arrangement w/ weekly payment > 0), household
  # income at or above 2024 moved children's median ($147,857, 2024 $), mean
  # log income (2024 $; 2019 x CPI-U 313.689 / 255.657). Draw: children in
  # order of -log(u) / p, taken until drawn weight reaches band total; child
  # crossing it kept w/ prob = remaining weight / own weight.
  #
  # Test, 500 draws (c17p1201/c17m3.R, factors 1.072 / 1.087): moved median
  # income $132k vs $88k under hours x payment cells (2024 moved $148k);
  # hours, paid shares as close; factor range across draws 1.068-1.076 /
  # 1.086-1.088 vs 1.062-1.081 / 1.083-1.091. Closing half or 3/4 of income
  # gap gave lower income, same draw spread. Overfitting check (c17m4.R,
  # scaled factors): Kish effective moved children 64 (3-moment version
  # 20+ hrs / paid / hi: 64; cells: 70), median $133k vs 3-moment $120k,
  # cells $87k; 2024 target itself effective n 45, bootstrap SE ~7 pts on
  # shares, median 90% band $119k-$154k. Drawn children's regular type-5
  # arrangements recoded 4, then priced and sorted into center sectors like
  # any center arrangement. Draws use own seed; global RNG state restored,
  # so later draws in 1a/1b unchanged.
  #
  # Params:
  #   - providers (df): child x provider rows w/ hh_id, child_id, regular,
  #       type_raw (raw codes, before status handling), hours (weekly),
  #       net_weekly_cost (raw)
  #   - children (df): hh_id, child_id, age_months, child_weight
  #   - households (df): hh_id, income (annual, 2019 $)
  #   - seed (int): seed for draws (default 76)
  #
  # Returns: (df) providers w/ type_raw recoded for drawn children
  #----------------------------------------------------------------------------

  factors <- c('under 3' = 1.058, '3 to 5' = 1.082)

  # 2024 children w/ a C17-moved arrangement (TOC 4/6, C17 = 5 or 10), Head
  # Start / pre-K arrangements excluded: child-weighted means (114 children,
  # 507k weighted; c17p1201/c17m3.R)
  target <- c(h1019 = 0.146800, h2034 = 0.319677, h35 = 0.356118,
              paid  = 0.636702, hi    = 0.503272, linc = 11.704735)
  inc_cut  <- 147857               # 2024 moved children's weighted median income, 2024 $
  cpi_2024 <- 313.689 / 255.657    # CPI-U annual average, 2024 / 2019

  kids <- providers %>%
    group_by(hh_id, child_id) %>%
    summarise(
      center = any(regular %in% 1 & type_raw %in% 4),
      other5 = any(regular %in% 1 & type_raw %in% 5),
      hours5 = sum(pmax(hours[regular %in% 1 & type_raw %in% 5], 0, na.rm = TRUE)),
      paid5  = any(regular %in% 1 & type_raw %in% 5 & net_weekly_cost > 0, na.rm = TRUE),
      .groups = 'drop'
    )
  kids <- children %>%
    filter(age_months < 72) %>%
    select(hh_id, child_id, age_months, child_weight) %>%
    left_join(kids, by = c('hh_id', 'child_id')) %>%
    left_join(households %>% select(hh_id, income), by = 'hh_id') %>%
    mutate(
      center = coalesce(center, F),
      other5 = coalesce(other5, F),
      hours5 = coalesce(hours5, 0),
      paid5  = coalesce(paid5, F),
      inc24  = if_else(is.na(income) | income < 0, NA_real_, income * cpi_2024),
      band   = if_else(age_months < 36, 'under 3', '3 to 5'),
      eligible = other5 & !center
    ) %>%
    arrange(hh_id, child_id)

  # Missing / negative income (about 1% of pool): below cut, log income at
  # pool's weighted median
  el  <- kids$eligible & !is.na(kids$inc24)
  o   <- order(kids$inc24[el])
  med <- kids$inc24[el][o][which(cumsum(kids$child_weight[el][o]) / sum(kids$child_weight[el]) >= 0.5)[1]]
  kids <- kids %>%
    mutate(
      hi   = !is.na(inc24) & inc24 >= inc_cut,
      linc = log1p(coalesce(inc24, med)),
      z_h1019 = as.numeric(hours5 >= 10 & hours5 < 20),
      z_h2034 = as.numeric(hours5 >= 20 & hours5 < 35),
      z_h35   = as.numeric(hours5 >= 35),
      z_paid  = as.numeric(paid5),
      z_hi    = as.numeric(hi),
      z_linc  = linc
    )

  # Own RNG stream; restore global state after
  old_seed <- if (exists('.Random.seed', envir = globalenv())) get('.Random.seed', envir = globalenv()) else NULL
  set.seed(seed)
  kids$u <- runif(nrow(kids))
  kids$v <- runif(nrow(kids))
  if (is.null(old_seed)) rm('.Random.seed', envir = globalenv()) else assign('.Random.seed', old_seed, envir = globalenv())

  kids$move <- FALSE
  kids$p    <- 0
  for (b in names(factors)) {
    i <- which(kids$band == b & kids$eligible)
    T <- (factors[[b]] - 1) * sum(kids$child_weight[kids$band == b & kids$center])
    z <- cbind(1, as.matrix(kids[i, paste0('z_', names(target))]))
    p <- calibrate_logit(z, kids$child_weight[i], c(T, T * target))
    kids$p[i]    <- p
    kids$move[i] <- priority_total_draw(kids$child_weight[i], p, kids$u[i], kids$v[i], T)
  }

  cat('  2019 care-type coding to 2024 rules (C17), calibrated: any center use, children 0-5\n')
  for (b in names(factors)) {
    k <- kids %>% filter(band == b)
    W <- sum(k$child_weight)
    m <- k %>% filter(move)
    cat('    ', b, ': ', round(100 * sum(k$child_weight * k$center) / W, 1), '% -> ',
        round(100 * sum(k$child_weight * (k$center | k$move)) / W, 1), '% (factor ',
        round(sum(k$child_weight * (k$center | k$move)) / sum(k$child_weight * k$center), 4),
        ', target ', factors[b], '; children recoded ', nrow(m), ' of ', sum(k$eligible), ' eligible; ',
        round(weighted.mean(m$hours5, m$child_weight), 1), ' h/week, ',
        round(100 * sum(m$child_weight * (m$hours5 >= 20)) / sum(m$child_weight), 1), '% at 20+, ',
        round(100 * sum(m$child_weight * m$paid5) / sum(m$child_weight), 1), '% paid, ',
        round(100 * sum(m$child_weight * m$hi) / sum(m$child_weight), 1), '% at/above $', inc_cut, ')\n', sep = '')
  }

  moved <- kids %>% filter(move) %>% select(hh_id, child_id) %>% mutate(.move = T)
  providers %>%
    left_join(moved, by = c('hh_id', 'child_id')) %>%
    mutate(type_raw = if_else(coalesce(.move, F) & regular %in% 1 & type_raw %in% 5, 4, type_raw)) %>%
    select(-.move)
}



calibrate_logit <- function(z, w, g) {

  #----------------------------------------------------------------------------
  # Logit calibration: finds b so p = plogis(z %*% b) satisfies
  # colSums(z * w * p) = g. Damped Newton from uniform rate g[1] / sum(w).
  # Stops if not solved to 1e-8 of g[1].
  #
  # Params:
  #   - z (matrix): design, first column 1 (total), rest moment variables
  #   - w (num): record weights
  #   - g (num): targets -- total, then total x target mean per column
  #
  # Returns: (num) chance p per record
  #----------------------------------------------------------------------------

  b <- c(qlogis(g[1] / sum(w)), rep(0, ncol(z) - 1))
  r <- colSums(z * (w * plogis(drop(z %*% b)))) - g
  for (it in 1:200) {
    if (max(abs(r)) / g[1] < 1e-8) break
    p  <- plogis(drop(z %*% b))
    J  <- crossprod(z, z * (w * p * (1 - p)))
    st <- solve(J + diag(1e-8 * max(diag(J)), ncol(J)), r)
    s  <- 1
    for (k in 1:30) {
      bn <- b - s * st
      rn <- colSums(z * (w * plogis(drop(z %*% bn)))) - g
      if (sum(rn^2) < sum(r^2)) break
      s <- s / 2
    }
    b <- bn
    r <- rn
  }
  if (max(abs(r)) / g[1] >= 1e-8) {
    stop('C17 recode calibration did not converge (max residual ', signif(max(abs(r)) / g[1], 3),
         ' of band total). The 2019 pool may not be able to reach the 2024 target means.')
  }
  plogis(drop(z %*% b))
}



priority_total_draw <- function(w, p, u, v, target) {

  #----------------------------------------------------------------------------
  # Draws records in order of -log(u) / p (larger chance, earlier) until
  # drawn weight reaches target. Record crossing target kept w/ prob
  # (target - weight taken) / own weight, via v. p = 0 never drawn. Total
  # weight <= target -> all w/ p > 0 drawn.
  #
  # Params:
  #   - w (num): record weights
  #   - p (num): chances from calibrate_logit()
  #   - u (num): uniform draws, set order
  #   - v (num): uniform draws, decide crossing record
  #   - target (num): drawn weight
  #
  # Returns: (lgl) drawn flag per record
  #----------------------------------------------------------------------------

  ok   <- which(p > 0)
  take <- logical(length(w))
  if (sum(w[ok]) <= target) { take[ok] <- TRUE; return(take) }
  o    <- ok[order(-log(u[ok]) / p[ok])]
  cw   <- cumsum(w[o])
  take[o[cw <= target]] <- TRUE
  i    <- o[which(cw > target)[1]]
  if (v[i] < (target - sum(w[take])) / w[i]) take[i] <- TRUE
  take
}



blend_center_labor_multipliers <- function(no_ba_total, ba_total, no_ba_pubsch, ba_pubsch,
                                           m = LABOR_COST_MULTIPLIERS) {

  #----------------------------------------------------------------------------
  # Computes staff-weighted center labor-cost multipliers per sector and
  # education group by blending private-center and public-school multipliers.
  #
  # Params:
  #   - no_ba_total (num): Total no-BA staff FTE by center sector
  #   - ba_total (num): Total BA staff FTE by center sector
  #   - no_ba_pubsch (num): Public-school no-BA staff FTE by center sector
  #   - ba_pubsch (num): Public-school BA staff FTE by center sector
  #   - m (num): Named vector containing center_private and center_public
  #
  # Returns: (tibble) Columns mult_no_ba, mult_ba
  #----------------------------------------------------------------------------

  pub_no_ba <- no_ba_pubsch / no_ba_total
  pub_ba    <- ba_pubsch / ba_total
  mult_no_ba <- (1 - pub_no_ba) * m[['center_private']] + pub_no_ba * m[['center_public']]
  mult_ba    <- (1 - pub_ba)    * m[['center_private']] + pub_ba    * m[['center_public']]

  lo <- min(m[['center_private']], m[['center_public']]) - 1e-9
  hi <- max(m[['center_private']], m[['center_public']]) + 1e-9
  vals <- c(mult_no_ba, mult_ba)
  if (any(!is.finite(vals)) || any(vals < lo | vals > hi)) {
    stop('Center labor-cost multiplier outside [private, public] range: ',
         paste(round(vals, 4), collapse = ', '))
  }

  tibble(mult_no_ba = mult_no_ba, mult_ba = mult_ba)
}



blend_home_labor_multipliers <- function(hb_mix, m = LABOR_COST_MULTIPLIERS) {

  #----------------------------------------------------------------------------
  # Computes hours-weighted home-based labor-cost multipliers per education
  # group by blending self-employed owner and paid helper multipliers.
  #
  # Params:
  #   - hb_mix (data.frame/list): Totals owner_no_ba, owner_ba, helper_no_ba,
  #       helper_ba (weighted weekly hours of listed providers)
  #   - m (num): Named vector containing hb_owner and hb_helper
  #
  # Returns: (num) Named vector c(no_ba = ..., ba = ...)
  #----------------------------------------------------------------------------

  # [[ ]] drops names -- m['x'] inside c(no_ba = ...) renames to 'no_ba.x'
  m_hb <- c(
    no_ba = (m[['hb_owner']] * hb_mix$owner_no_ba + m[['hb_helper']] * hb_mix$helper_no_ba) /
      (hb_mix$owner_no_ba + hb_mix$helper_no_ba),
    ba    = (m[['hb_owner']] * hb_mix$owner_ba + m[['hb_helper']] * hb_mix$helper_ba) /
      (hb_mix$owner_ba + hb_mix$helper_ba)
  )

  lo <- min(m[['hb_owner']], m[['hb_helper']]) - 1e-9
  hi <- max(m[['hb_owner']], m[['hb_helper']]) + 1e-9
  if (any(!is.finite(m_hb)) || any(m_hb < lo | m_hb > hi)) {
    stop('Home-based labor-cost multiplier outside [owner, helper] range: ',
         paste(round(m_hb, 4), collapse = ', '))
  }

  m_hb
}
