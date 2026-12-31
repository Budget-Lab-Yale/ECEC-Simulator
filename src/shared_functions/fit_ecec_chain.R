#------------------------------------------------------------------------------
# fit_ecec_chain.R
#
# Builds the per-stage NSECE training tables of the ECEC imputation chain and
# fits the six stages (A, C1, B, C2, BR, C2R) under given specs.
#
# Training rows and weights (pinned D2/D4/D5):
#   A   : all under-5 children in parent units with observed care; child weight
#   C1  : A rows in non-parental care (types with pt/ft hours); child weight
#   B   : all (older, younger) pairs with observed care for both; pair weight
#   C2  : B rows whose younger child is in non-parental care; pair weight
#   BR  : the B pairs reversed (reverse_ecec_pairs(): predict the older child
#         given the younger); pair weight
#   C2R : BR rows whose older (predicted) child is in non-parental care
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



prepare_ecec_training_data <- function(child_features, pair_features) {

  #----------------------------------------------------------------------------
  # Assemble the training table for each stage from NSECE feature tables.
  #
  # Params:
  #   - child_features (df): build_ecec_features(..., is_nsece = TRUE)
  #   - pair_features (df): build_ecec_pairs() on the same children
  #
  # Returns: (list) data frames A, C1, B, C2, BR, C2R (complete features,
  #   observed outcomes, factor levels set as the models expect)
  #----------------------------------------------------------------------------

  specs <- get_ecec_imputation_specs()

  hours_rows <- function(df) {
    df %>%
      filter(ecec_type_y %in% specs$hours_types) %>%
      mutate(
        ecec_type_y  = factor(as.character(ecec_type_y), levels = specs$hours_types),
        ecec_hours_y = factor(as.character(ecec_hours_y), levels = specs$hours_levels)
      )
  }

  a <- child_features %>%
    filter(complete_features, !is.na(ecec_type), !is.na(ecec_hours))

  c1 <- a %>%
    filter(ecec_type %in% specs$hours_types) %>%
    mutate(
      ecec_type  = factor(as.character(ecec_type), levels = specs$hours_types),
      ecec_hours = factor(as.character(ecec_hours), levels = specs$hours_levels)
    )

  b <- pair_features %>%
    filter(complete_features, !is.na(older_type), !is.na(older_hours),
           !is.na(ecec_type_y), !is.na(ecec_hours_y))

  c2 <- hours_rows(b)

  # Reversed pairs (sibling ages carried along for the harness challenger)
  br <- reverse_ecec_pairs(b, child_features, unique(c(specs$features$A, specs$sibling_age_features)))
  c2r <- hours_rows(br)

  if (anyNA(c1$ecec_hours) || anyNA(c2$ecec_hours_y) || anyNA(c2r$ecec_hours_y)) {
    stop('prepare_ecec_training_data: non-parental care rows with hours outside pt/ft. ',
         'Check the NSECE hours classification.')
  }

  list(A = a, C1 = c1, B = b, C2 = c2, BR = br, C2R = c2r)
}



fit_ecec_chain <- function(training, stage_specs, seed = 1) {

  #----------------------------------------------------------------------------
  # Fit stages A, C1, B, C2 and, when stage_specs has them, BR and C2R
  # (the symmetric pair joint needs all six).
  #
  # Params:
  #   - training (list): output of prepare_ecec_training_data()
  #   - stage_specs (list): model spec per stage (A, C1, B, C2[, BR, C2R])
  #   - seed (int): base RNG seed
  #
  # Returns: (list) fitted stages A, C1, B, C2[, BR, C2R]
  #----------------------------------------------------------------------------

  specs <- get_ecec_imputation_specs()
  f <- specs$features

  stages <- list(
    A  = fit_ecec_stage(training$A, 'ecec_type', f$A, 'child_weight', stage_specs$A,
                        outcome_levels = specs$types, seed = seed),
    C1 = fit_ecec_stage(training$C1, 'ecec_hours', f$C1, 'child_weight', stage_specs$C1,
                        outcome_levels = specs$hours_levels, baseline_by = 'ecec_type', seed = seed + 1),
    B  = fit_ecec_stage(training$B, 'ecec_type_y', f$B, 'pair_weight', stage_specs$B,
                        outcome_levels = specs$types, baseline_by = 'older_type', seed = seed + 2),
    C2 = fit_ecec_stage(training$C2, 'ecec_hours_y', f$C2, 'pair_weight', stage_specs$C2,
                        outcome_levels = specs$hours_levels, baseline_by = 'ecec_type_y', seed = seed + 3)
  )

  if (!is.null(stage_specs$BR) && !is.null(stage_specs$C2R)) {
    stages$BR <- fit_ecec_stage(training$BR, 'ecec_type_y', f$BR, 'pair_weight', stage_specs$BR,
                                outcome_levels = specs$types, baseline_by = 'older_type', seed = seed + 4)
    stages$C2R <- fit_ecec_stage(training$C2R, 'ecec_hours_y', f$C2R, 'pair_weight', stage_specs$C2R,
                                 outcome_levels = specs$hours_levels, baseline_by = 'ecec_type_y',
                                 seed = seed + 5)
  }

  stages
}
