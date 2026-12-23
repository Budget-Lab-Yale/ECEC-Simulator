#------------------------------------------------------------------------------
# get_ecec_imputation_specs.R
#
# Structure and production model specifications for the ECEC enrollment
# imputation chain (NSECE-trained, applied to ACS). The chain factors the
# care choice of a child, or of a pair of under-5 siblings, into four stages:
#
#   Stage A  : P(type | X)                         child level, all under-5s
#   Stage C1 : P(ft | type, X)                      first role (only child or
#                                                   older child of a pair)
#   Stage B  : P(type_y | type_o, hours_o, X)       younger child of a pair,
#                                                   given the older child
#   Stage C2 : P(ft_y | type_y, type_o, hours_o, X) younger child's hours
#   Stage BR : P(type_o | type_y, hours_y, X)       reversed B: older child of
#                                                   a pair, given the younger
#   Stage C2R: P(ft_o | type_o, type_y, hours_y, X) reversed C2: older child's
#                                                   hours
#
# Only-child joint  = A x C1
# Pair joint (o, y) = 1/2 [A(o) C1(o) B(y | o) C2(y | o)
#                        + A(y) C1(y) BR(o | y) C2R(o | y)]
# (symmetric average of the older-first and younger-first chains, adopted
# Nov 12, 2026 after the harness's D3 challenger; see
# docs/ecec_imputation_2024_rerun_prompt.md. Kept Dec 23, 2026 on the locked
# 2024 tables: older-first was 0.42 household SE worse; the rule is now to
# revert only if older-first beats the average by more than 1 household SE).
# BR / C2R use the same feature
# names as B / C2 on a reversed pair table (reverse_ecec_pairs()): the Stage
# A vector and older_type / older_hours describe the conditioning child, and
# age_y / male_y / ecec_type_y / ecec_hours_y describe the predicted child.
#
# Feature definitions are in build_ecec_features() / build_ecec_pairs().
# Model families and the fit/predict interface are in fit_ecec_stage() and
# predict_ecec_stage(). Production specs below are the E5 winners of the
# cross-validation harness (tests/analyze_ecec_imputation_cv.R); rerun the
# harness and update them when features, data, or candidates change.
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



# Production xgboost stages are seed ensembles of this many members (each
# with its own household-grouped xgb.cv round choice; probabilities are
# averaged). The harness scores single-seed candidates (n_seeds unset = 1).
ECEC_XGB_N_SEEDS <- 5



get_ecec_imputation_specs <- function() {

  #----------------------------------------------------------------------------
  # Return the imputation chain structure: care classes (derived from the
  # choice catalog), per-stage feature lists, and per-stage production model
  # specifications.
  #
  # Params: none
  #
  # Returns: (list) With elements:
  #   - types (chr vec): all ECEC types (catalog order)
  #   - no_hours_types (chr vec): types whose only hours choice is 'none'
  #     (Parent Only)
  #   - hours_types (chr vec): types with pt/ft hours choices
  #   - hours_levels (chr vec): hours outcome levels for stages C1/C2
  #   - classes (df): ecec_type x hours_choice catalog classes
  #   - features (list): feature names by stage (A, C1, B, C2, BR, C2R)
  #   - challenger_features (chr vec): race/ethnicity and mother's education
  #       columns built for the harness's challengers
  #   - sibling_age_features (chr vec): sibling-age columns built by
  #     build_ecec_features() but not used as production features (dropped
  #     Nov 12, 2026; the harness tests adding them back)
  #   - specs (list): production model spec by stage (A, C1, B, C2, BR, C2R)
  #----------------------------------------------------------------------------

  # Care classes come from the choice catalog so that catalog changes (for
  # example merging care types) flow through without code changes here
  classes <- CHILD_CARE_CHOICES %>%
    select(ecec_type, hours_choice)

  types <- unique(classes$ecec_type)

  no_hours_types <- classes %>%
    group_by(ecec_type) %>%
    filter(all(hours_choice == 'none')) %>%
    pull(ecec_type) %>%
    unique()

  hours_types <- setdiff(types, no_hours_types)

  hours_levels <- classes %>%
    filter(ecec_type %in% hours_types) %>%
    pull(hours_choice) %>%
    unique() %>%
    sort()

  if (!setequal(hours_levels, c('ft', 'pt'))) {
    stop('get_ecec_imputation_specs: hours stages assume pt/ft hours choices; ',
         'catalog has: ', paste(hours_levels, collapse = ', '),
         '. Update stages C1/C2 before changing the hours choices.')
  }

  # Child-level features (D1 + D2), the base of every stage
  features_core <- c(
    'age', 'male', 'income_pctile', 'n_members', 'region',
    'has_partner', 'p.age_pc', 'p.age_partner', 'single_father',
    'employment_choice_pc', 'partner_employment',
    'n_under5'
  )

  # Stage A: core plus the other under-5 siblings' ages (sib_age_min /
  # sib_age_max). Dropped Nov 12, 2026 on 2019 data (+0.0008, household SE
  # 0.0008); restored Dec 19, 2026 after the 2024 harness challenger
  # (+0.0040 log-likelihood, 2.03 household SE and 1.05 NB SE: meets the
  # pre-committed rule). Tested for Stage A only, so the other stages keep
  # the core vector
  # Mother's education (mom_educ: NSECE MOMSCH, ACS EDUCD of the female
  # parent) added Dec 20, 2026 after the 2024 challenger-only harness run
  # (hre2/v2dev_review/imputation_cv_2024_challengers/): +0.0073 held-out
  # log-likelihood, 2.25 household SE and 1.49 NB SE (meets the rule). Child
  # race/ethnicity (+0.0015, 0.52 SE) and child Hispanic origin (+0.0001)
  # did not; race on top of education adds only +0.0018
  features_a <- c(features_core, 'sib_age_min', 'sib_age_max', 'mom_educ')

  # Stage C1: core plus own type
  features_c1 <- c(features_core, 'ecec_type')

  # Stage B: older child's core vector, younger child's own features, and
  # the older child's type and hours (D4)
  features_b <- c(features_core, 'age_y', 'male_y', 'older_type', 'older_hours')

  # Stage C2: Stage B vector plus the younger child's own type (D5)
  features_c2 <- c(features_b, 'ecec_type_y')

  list(
    types          = types,
    no_hours_types = no_hours_types,
    hours_types    = hours_types,
    hours_levels   = c('pt', 'ft'),
    classes        = classes,
    features       = list(A = features_a, C1 = features_c1, B = features_b, C2 = features_c2,
                          BR = features_b, C2R = features_c2),
    sibling_age_features = c('sib_age_min', 'sib_age_max'),
    # Built by build_ecec_features() for the harness's Dec 2026 challengers
    # (mom_educ adopted in Stage A Dec 20; race_eth, child_hispanic not)
    challenger_features = c('race_eth', 'child_hispanic', 'mom_educ'),
    specs          = get_ecec_production_specs()
  )
}



get_ecec_production_specs <- function() {

  #----------------------------------------------------------------------------
  # Production model specification for each imputation stage. Each spec is a
  # list with 'family' ('baseline', 'ranger', 'glmnet', 'xgboost',
  # 'xgboost_rf', 'rfsrc', 'grf' or 'ensemble'), family hyperparameters, and 'lambda' (shrinkage weight
  # toward the stage baseline: p = (1 - lambda) p_model + lambda p_baseline).
  # Values are the E5 winners from tests/analyze_ecec_imputation_cv.R.
  #
  # Params: none
  #
  # Returns: (list) Named list of specs (A, C1, B, C2, BR, C2R)
  #----------------------------------------------------------------------------

  # E5 winners, tests/analyze_ecec_imputation_cv.R full run on the 2024
  # NSECE (Dec 17, 2026; NSECE tables of interface 202612170226; 5 x 5
  # household-grouped folds; one-SE rule with the household-level paired SE;
  # rfsrc and xgboost-RF families included; hre2/v2dev_review/
  # imputation_cv_2024/). Held-out share of the marginal's entropy explained:
  # A 0.157, C1 0.072, B 0.504, C2 0.204, BR 0.394, C2R 0.162. Picks equal
  # the best candidate (A, C1, BR, C2R) or are within 1 household SE of it
  # (B: 0.01 SE; C2: 0.99 SE). Under the Nadeau-Bengio SE the picks agree;
  # the naive SE prefers ranger/rfsrc for C2 and xgboost-RF for BR and C2R.
  # Replaces the 2019 picks of Nov 13, 2026. glmnet C2 uses the harness's C2
  # interactions.
  specs <- list(
    A   = list(family = 'xgboost', max_depth = 2, eta = 0.05, min_child_weight = 20, lambda = 0),
    C1  = list(family = 'rfsrc', splitrule = 'gini', num.trees = 1000, min.node.size = 160, mtry = 4,
               lambda = 0),
    B   = list(family = 'xgboost_rf', num_parallel_tree = 500, max_depth = 6, min_child_weight = 1,
               colsample_bynode = 0.5, subsample = 0.632, nrounds = 3, lambda = 0.05),
    C2  = list(family = 'glmnet', alpha = 1, lambda = 0.1,
               interactions = list(c('ecec_type_y', 'older_hours'),
                                   c('ecec_type_y', 'older_type'),
                                   c('ecec_type_y', 'employment_choice_pc'))),
    BR  = list(family = 'xgboost', max_depth = 4, eta = 0.05, min_child_weight = 5,  lambda = 0.3),
    C2R = list(family = 'xgboost', max_depth = 4, eta = 0.05, min_child_weight = 5,  lambda = 0.1)
  )

  # Every xgboost stage is a seed ensemble (see ECEC_XGB_N_SEEDS)
  map(specs, function(sp) {
    if (identical(sp$family, 'xgboost')) sp$n_seeds <- ECEC_XGB_N_SEEDS
    sp
  })
}
