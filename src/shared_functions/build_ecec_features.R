#------------------------------------------------------------------------------
# build_ecec_features.R
#
# Child-level feature construction for the ECEC imputation chain, shared by
# NSECE (training) and ACS (prediction) so that every feature is defined
# identically on both sides.
#
# Universe: children under 5 who belong to a parent unit present in the
# parent unit table. Zero-parent children (no co-resident parent) are
# excluded pending a separate review of how they are handled.
#
# Features (pinned D1/D2, Nov 2026 change list):
#   age, male                  child age (years) and sex
#   income_pctile              household income percentile (1-100)
#   n_members                  household size
#   region                     Census region, unordered factor ('1'-'4')
#   has_partner                second parent present in the parent unit
#   p.age_pc                   primary caregiver's age
#   p.age_partner              partner's age; PLACEHOLDER_PARTNER_AGE for
#                              single parents
#   single_father              sole parent is male
#   employment_choice_pc       caregiver's work status (none/pt/ft)
#   partner_employment         partner's work status (no_partner/none/pt/ft)
#   n_under5                   under-5 children in the parent unit (1/2/3+)
#   sib_age_min, sib_age_max   youngest / oldest OTHER under-5 sibling in the
#                              real parent unit; PLACEHOLDER_SIB_AGE for only
#                              children (Stage A only, since Dec 19, 2026)
# Also computed for the harness's challengers (Dec 19, 2026; not production
# features unless the harness adopts them):
#   race_eth                   child's race and Hispanic origin: hispanic (any
#                              race), nh_white, nh_black, nh_asian_pi (Asian or
#                              Pacific Islander), nh_other (incl. AIAN, other,
#                              two or more), missing. NSECE HHC*_RACE_X; ACS
#                              child RACE / HISPAN
#   child_hispanic             no / yes / missing (from race_eth)
#   mom_educ                   education of the child's mother in the
#                              household: le8, some_hs, hs, some_college,
#                              associate, ba, graduate, no_mother, missing.
#                              NSECE HH*_MOMSCH_X; ACS EDUCD of the unit's
#                              female parent
# All factors are unordered (models use respect.unordered.factors).
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



# Placeholder values for features undefined for some families. Both sit
# below the real range so a tree can split the placeholder off at one end.
PLACEHOLDER_PARTNER_AGE <- 0
PLACEHOLDER_SIB_AGE     <- -1

# Fixed factor levels shared by NSECE and ACS
ECEC_REGION_LEVELS         <- c('1', '2', '3', '4')
ECEC_EMPLOYMENT_LEVELS     <- c('none', 'pt', 'ft')
ECEC_PARTNER_EMP_LEVELS    <- c('no_partner', 'none', 'pt', 'ft')
ECEC_N_UNDER5_LEVELS       <- c('1', '2', '3+')
ECEC_HOURS_OUTCOME_LEVELS  <- c('none', 'pt', 'ft')
ECEC_RACE_ETH_LEVELS       <- c('hispanic', 'nh_white', 'nh_black', 'nh_asian_pi', 'nh_other', 'missing')
ECEC_CHILD_HISPANIC_LEVELS <- c('no', 'yes', 'missing')
ECEC_MOM_EDUC_LEVELS       <- c('le8', 'some_hs', 'hs', 'some_college', 'associate', 'ba', 'graduate',
                                'no_mother', 'missing')



build_ecec_features <- function(children, parent_units, households,
                                household_members = NULL, enrollment = NULL,
                                income_pctiles, source_label, is_nsece = FALSE,
                                pt_line = 35, partner_pt_line = pt_line) {

  #----------------------------------------------------------------------------
  # Build one row per under-5 child in a parent unit with the imputation
  # features, a within-unit rank (1 = youngest, ties broken by child_id, the
  # same ordering 2a/3b use for pseudofamily child slots), and, for NSECE,
  # the observed care type and hours. Children with missing enrollment are
  # kept (they still count as siblings); callers filter for training.
  #
  # Params:
  #   - children (df): hh_id, child_id, parent_unit_id, child_weight, age, male
  #   - parent_units (df): hh_id, parent_unit_id, hhm_id1, hhm_id2, male1,
  #     male2, hours1, hours2 (+ age1, age2 for ACS; caregiver_unit when
  #     present: caregiver units are left out, 1b gives them the NSECE
  #     no-parent care distribution)
  #   - households (df): hh_id, income, n_members, region (+ gp, carried
  #     through for the harness, not a production feature)
  #   - household_members (df): hh_id, hhm_id, age (NSECE parent ages)
  #   - enrollment (df): hh_id, child_id, ecec_choice, ecec_hours_choice
  #     (NSECE only; NULL for ACS)
  #   - income_pctiles (num vec): income percentile cutpoints
  #   - source_label (chr): 'NSECE' or 'ACS' (messages only)
  #   - is_nsece (logical): whether the source is NSECE
  #   - pt_line (num): part-time/full-time line for caregiver and partner
  #     employment: 35 for the ACS, NSECE_WORK_LINE[[survey year]] for NSECE
  #   - partner_pt_line (num): line for the partner (default pt_line; the
  #     harness tests 35 for NSECE partners)
  #
  # Returns: (df) child-level feature table with columns hh_id,
  #   parent_unit_id, child_id, child_weight, family_id, m, child_rank,
  #   complete_features, the feature columns, and (NSECE) ecec_type,
  #   ecec_hours
  #----------------------------------------------------------------------------

  specs <- get_ecec_imputation_specs()

  # Under-5 children; drop zero-parent children. NSECE children carry
  # race_eth / mom_educ from 1a; ACS ones are built from household members
  # below
  u5 <- children %>%
    select(hh_id, child_id, parent_unit_id, child_weight, age, male, any_of(c('race_eth', 'mom_educ'))) %>%
    filter(age < 5)

  n_zero_parent <- sum(is.na(u5$parent_unit_id) | u5$parent_unit_id == '')
  u5 <- u5 %>%
    filter(!is.na(parent_unit_id), parent_unit_id != '')

  # Parent attributes (both sources end with p.age1 / p.age2)
  if (is_nsece) {
    member_ages <- household_members %>%
      filter(!is.na(hhm_id)) %>%
      distinct(hh_id, hhm_id, .keep_all = TRUE) %>%
      select(hh_id, hhm_id, age)

    pu <- parent_units %>%
      select(hh_id, parent_unit_id, hhm_id1, hhm_id2, male1, male2, hours1, hours2) %>%
      left_join(member_ages %>% rename(hhm_id1 = hhm_id, age1 = age), by = c('hh_id', 'hhm_id1')) %>%
      left_join(member_ages %>% rename(hhm_id2 = hhm_id, age2 = age), by = c('hh_id', 'hhm_id2'))
  } else {
    pu <- parent_units %>%
      select(hh_id, parent_unit_id, hhm_id1, hhm_id2, male1, male2, age1, age2, hours1, hours2)
  }
  pu <- pu %>%
    distinct(hh_id, parent_unit_id, .keep_all = TRUE)

  # Caregiver units (children with no parent in the household; v2-dev 1b)
  # are not imputed by the chain
  n_caregiver_unit <- 0L
  if ('caregiver_unit' %in% names(parent_units)) {
    cg_keys <- parent_units %>%
      filter(caregiver_unit %in% 1L) %>%
      distinct(hh_id, parent_unit_id)
    n_caregiver_unit <- sum(paste(u5$hh_id, u5$parent_unit_id) %in% paste(cg_keys$hh_id, cg_keys$parent_unit_id))
    pu <- pu %>% anti_join(cg_keys, by = c('hh_id', 'parent_unit_id'))
  }

  # Keep children whose parent unit survives parent-unit filters (and is not
  # a caregiver unit; calibration does the same join)
  n_before <- nrow(u5)
  u5 <- u5 %>%
    semi_join(pu, by = c('hh_id', 'parent_unit_id'))
  n_no_unit <- n_before - nrow(u5) - n_caregiver_unit

  # Family structure: count, within-unit rank, sibling ages (real family).
  # Rows are sorted by unit and age, so a family's children are consecutive:
  # positions within the family give the same values as a grouped mutate
  # (which took most of this function's time, one group per family)
  # (a tibble from here on, as the grouped mutate returned: the callers index
  # columns in ways a data.table input would not allow)
  u5 <- u5 %>%
    mutate(family_id = paste0(hh_id, '__', parent_unit_id)) %>%
    arrange(hh_id, parent_unit_id, age, child_id) %>%
    as_tibble()
  attr(u5, '.internal.selfref') <- NULL
  family_start <- which(!duplicated(u5$family_id))
  family_index <- cumsum(!duplicated(u5$family_id))
  if (nrow(u5) > 0 && any(u5$family_id != u5$family_id[family_start][family_index])) {
    stop('build_ecec_features: the children of a parent unit are not consecutive after sorting. ',
         'Check hh_id and parent_unit_id.')
  }
  family_size  <- diff(c(family_start, nrow(u5) + 1L))
  first_row    <- family_start[family_index]
  u5 <- u5 %>%
    mutate(
      m          = family_size[family_index],
      child_rank = seq_len(n()) - first_row + 1L,
      # Ages are sorted within the unit, so the youngest OTHER sibling is the
      # second entry for the youngest child and the first entry otherwise
      # (and symmetrically for the oldest other sibling)
      sib_age_min = case_when(
        m == 1          ~ PLACEHOLDER_SIB_AGE,
        child_rank == 1 ~ as.numeric(age[pmin(first_row + 1L, n())]),
        TRUE            ~ as.numeric(age[first_row])
      ),
      sib_age_max = case_when(
        m == 1          ~ PLACEHOLDER_SIB_AGE,
        child_rank == m ~ as.numeric(age[pmax(first_row + m - 2L, 1L)]),
        TRUE            ~ as.numeric(age[first_row + m - 1L])
      )
    ) %>%
    mutate(n_under5 = factor(if_else(m >= 3, '3+', as.character(m)), levels = ECEC_N_UNDER5_LEVELS))

  # Parent and household features
  feats <- u5 %>%
    left_join(pu, by = c('hh_id', 'parent_unit_id')) %>%
    left_join(households %>% select(hh_id, income, n_members, region, any_of('gp')), by = 'hh_id') %>%
    mutate(
      # Tied incomes take the middle percentile of the span they cover
      income_pctile = assign_income_pctile(income, income_pctiles),
      region = factor(as.character(region), levels = ECEC_REGION_LEVELS),

      has_partner       = as.integer(!is.na(hhm_id2)),
      primary_caregiver = get_primary_caregiver(hhm_id2, male1, male2, hours1, hours2),
      hours_pc          = if_else(primary_caregiver == 1L, hours1, hours2),
      hours_partner     = if_else(primary_caregiver == 1L, hours2, hours1),
      male_pc           = if_else(primary_caregiver == 1L, male1, male2),

      employment_choice_pc = factor(as.character(derive_employment_choice(hours_pc, pt_line)),
                                    levels = ECEC_EMPLOYMENT_LEVELS),
      partner_employment = factor(
        if_else(has_partner == 1L, as.character(derive_employment_choice(hours_partner, partner_pt_line)), 'no_partner'),
        levels = ECEC_PARTNER_EMP_LEVELS
      ),

      p.age_pc      = if_else(primary_caregiver == 1L, age1, age2),
      p.age_partner = case_when(
        has_partner == 0L      ~ PLACEHOLDER_PARTNER_AGE,
        primary_caregiver == 1L ~ as.numeric(age2),
        TRUE                   ~ as.numeric(age1)
      ),
      single_father = as.integer(has_partner == 0L & male_pc %in% 1L)
    )

  # Challenger features: child race/ethnicity and mother's education
  if (!is_nsece && !is.null(household_members)) {
    hm <- household_members %>% distinct(hh_id, hhm_id, child_id, .keep_all = TRUE)
    if (all(c('race', 'hispanic') %in% names(hm)) && !'race_eth' %in% names(feats)) {
      kid_race <- hm %>%
        filter(!is.na(child_id)) %>%
        distinct(hh_id, child_id, .keep_all = TRUE) %>%
        transmute(hh_id, child_id, race_eth = case_when(
          hispanic %in% 1L     ~ 'hispanic',
          race %in% 1L         ~ 'nh_white',
          race %in% 2L         ~ 'nh_black',
          race %in% 4:6        ~ 'nh_asian_pi',
          race %in% c(3L, 7:9) ~ 'nh_other',
          TRUE                 ~ 'missing'
        ))
      feats <- feats %>% left_join(kid_race, by = c('hh_id', 'child_id'))
    }
    if ('educd' %in% names(hm) && !'mom_educ' %in% names(feats)) {
      adult_ed <- hm %>% filter(!is.na(hhm_id)) %>% distinct(hh_id, hhm_id, .keep_all = TRUE) %>%
        select(hh_id, hhm_id, educd)
      mom_id <- if_else(feats$male1 %in% 0L, as.numeric(feats$hhm_id1),
                        if_else(feats$male2 %in% 0L, as.numeric(feats$hhm_id2), NA_real_))
      ed <- adult_ed$educd[match(paste(feats$hh_id, mom_id), paste(adult_ed$hh_id, adult_ed$hhm_id))]
      # EDUCD bands as in the 2024 feature audit (hre2/feature_audit/2024)
      feats$mom_educ <- case_when(
        is.na(mom_id)  ~ 'no_mother',
        is.na(ed)      ~ 'missing',
        ed <= 26       ~ 'le8',
        ed <= 61       ~ 'some_hs',
        ed <= 64       ~ 'hs',
        ed <= 71       ~ 'some_college',
        ed <= 83       ~ 'associate',
        ed == 101      ~ 'ba',
        ed >= 114      ~ 'graduate',
        TRUE           ~ 'missing'
      )
    }
  }
  if (!'race_eth' %in% names(feats)) feats$race_eth <- 'missing'
  if (!'mom_educ' %in% names(feats)) feats$mom_educ <- 'missing'
  feats <- feats %>%
    mutate(
      race_eth       = factor(coalesce(as.character(race_eth), 'missing'), levels = ECEC_RACE_ETH_LEVELS),
      mom_educ       = factor(coalesce(as.character(mom_educ), 'missing'), levels = ECEC_MOM_EDUC_LEVELS),
      child_hispanic = factor(case_when(race_eth == 'hispanic' ~ 'yes', race_eth == 'missing' ~ 'missing',
                                        TRUE ~ 'no'), levels = ECEC_CHILD_HISPANIC_LEVELS)
    )

  # Observed care (NSECE)
  if (is_nsece) {
    if (is.null(enrollment)) {
      stop('build_ecec_features: NSECE enrollment table is required for training data.')
    }
    feats <- feats %>%
      left_join(
        enrollment %>%
          select(hh_id, child_id, ecec_choice, ecec_hours_choice) %>%
          distinct(hh_id, child_id, .keep_all = TRUE),
        by = c('hh_id', 'child_id')
      ) %>%
      mutate(
        ecec_type  = factor(ecec_choice, levels = specs$types),
        ecec_hours = factor(ecec_hours_choice, levels = ECEC_HOURS_OUTCOME_LEVELS)
      )

    unknown <- feats %>%
      filter(!is.na(ecec_choice), is.na(ecec_type) | is.na(ecec_hours))
    if (nrow(unknown) > 0) {
      stop('build_ecec_features: NSECE care classes not in the choice catalog: ',
           paste(unique(paste(unknown$ecec_choice, unknown$ecec_hours_choice)), collapse = '; '),
           '. Update CHILD_CARE_CHOICES or the NSECE classification.')
    }
    feats <- feats %>%
      select(-ecec_choice, -ecec_hours_choice)
  }

  feature_cols <- specs$features$A
  feats <- feats %>%
    mutate(complete_features = complete.cases(across(all_of(feature_cols)))) %>%
    select(hh_id, parent_unit_id, child_id, child_weight, family_id, m, child_rank,
           complete_features, all_of(feature_cols), any_of(specs$sibling_age_features), any_of('gp'),
           any_of(specs$challenger_features),
           any_of(c('ecec_type', 'ecec_hours')))

  cat(sprintf('  %s ECEC features: %d under-5 children in %d parent units',
              source_label, nrow(feats), n_distinct(feats$family_id)),
      sprintf('(excluded: %d zero-parent, %d in caregiver units, %d without a valid parent unit; %d with incomplete features)\n',
              n_zero_parent, n_caregiver_unit, n_no_unit, sum(!feats$complete_features)))

  feats
}
