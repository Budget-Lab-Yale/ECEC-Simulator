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
#
# Only-child joint  = A x C1
# Pair joint (o, y) = A(o) x C1(o) x B(y | o) x C2(y | o)
#
# Feature definitions are in build_ecec_features() / build_ecec_pairs().
# Model families and the fit/predict interface are in fit_ecec_stage() and
# predict_ecec_stage(). Production specs below are the E5 winners of the
# cross-validation harness (tests/analyze_ecec_imputation_cv.R); rerun the
# harness and update them when features, data, or candidates change.
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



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
  #   - features (list): feature names by stage (A, C1, B, C2)
  #   - specs (list): production model spec by stage (A, C1, B, C2)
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

  # Stage A: child-level features (D1 + D2)
  features_a <- c(
    'age', 'male', 'income_pctile', 'n_members', 'region',
    'has_partner', 'p.age_pc', 'p.age_partner', 'single_father',
    'employment_choice_pc', 'partner_employment',
    'n_under5', 'sib_age_min', 'sib_age_max'
  )

  # Stage C1: Stage A vector plus own type
  features_c1 <- c(features_a, 'ecec_type')

  # Stage B: older child's Stage A vector, younger child's own features, and
  # the older child's type and hours (D4)
  features_b <- c(features_a, 'age_y', 'male_y', 'older_type', 'older_hours')

  # Stage C2: Stage B vector plus the younger child's own type (D5)
  features_c2 <- c(features_b, 'ecec_type_y')

  list(
    types          = types,
    no_hours_types = no_hours_types,
    hours_types    = hours_types,
    hours_levels   = c('pt', 'ft'),
    classes        = classes,
    features       = list(A = features_a, C1 = features_c1, B = features_b, C2 = features_c2),
    specs          = get_ecec_production_specs()
  )
}



get_ecec_production_specs <- function() {

  #----------------------------------------------------------------------------
  # Production model specification for each imputation stage. Each spec is a
  # list with 'family' ('baseline', 'ranger', 'glmnet', 'xgboost', or
  # 'ensemble'), family hyperparameters, and 'lambda' (shrinkage weight
  # toward the stage baseline: p = (1 - lambda) p_model + lambda p_baseline).
  # Values are the E5 winners from tests/analyze_ecec_imputation_cv.R.
  #
  # Params: none
  #
  # Returns: (list) Named list of specs (A, C1, B, C2)
  #----------------------------------------------------------------------------

  # E5 winners, tests/analyze_ecec_imputation_cv.R full run of 2026-11-10
  # (NSECE from interface 202611101418; 5 x 5 household-grouped folds;
  # one-SE rule with repeat-level SEs). Held-out share of the marginal's
  # entropy explained: A 0.155, C1 0.168, B 0.507, C2 0.459. Under the
  # Nadeau-Bengio SE the B pick would be glmnet (alpha = 1); other stages
  # are the same under every SE rule.
  list(
    A  = list(family = 'xgboost', max_depth = 2, eta = 0.05, min_child_weight = 20, lambda = 0),
    C1 = list(family = 'xgboost', max_depth = 2, eta = 0.05, min_child_weight = 5,  lambda = 0),
    B  = list(family = 'xgboost', max_depth = 2, eta = 0.05, min_child_weight = 5,  lambda = 0.2),
    C2 = list(family = 'ranger',  num.trees = 1000, min.node.size = 40, mtry = 19,  lambda = 0.05)
  )
}
