#------------------------------------------------------------------------------
# build_ecec_pairs.R
#
# Enumerates all choose(m, 2) under-5 sibling pairs within each parent unit
# for Stage B / C2 of the ECEC imputation chain. These are the same pairs
# 2a/3b build as pseudofamilies (pseudofamily_split), so the sibling models
# train on the unit they predict for.
#
# Orientation: the chain conditions on the OLDER child (pinned D3). The older
# child is the one ranked later in the (age, child_id) ordering, so for a
# same-age pair the lower child_id is treated as the younger child. Storage
# (D6) is youngest-first: child_id_1 = younger = the slot 2a/3b call child 1.
#
# Pair weight (pinned D4): (w_o + w_y) / (m - 1), so each child's weight is
# counted once across its m - 1 pairs, matching pseudofamily_split.
#
# Called from: 1b (ECEC imputation), tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



build_ecec_pairs <- function(child_features) {

  #----------------------------------------------------------------------------
  # Build one row per ordered (older, younger) under-5 pair within each
  # parent unit. The row carries the older child's full Stage A feature
  # vector under its original names, the younger child's own features
  # (age_y, male_y), both children's IDs and weights, and, when present,
  # observed care for both children (older_type / older_hours and
  # ecec_type_y / ecec_hours_y).
  #
  # Params:
  #   - child_features (df): output of build_ecec_features()
  #
  # Returns: (df) pair table with hh_id, parent_unit_id, family_id, m,
  #   child_id_o, child_id_y, child_weight_o, child_weight_y, pair_weight,
  #   complete_features, Stage A features (older child), age_y, male_y, and
  #   any observed care columns
  #----------------------------------------------------------------------------

  has_outcomes <- all(c('ecec_type', 'ecec_hours') %in% names(child_features))

  multi <- child_features %>%
    filter(m >= 2)

  older <- multi %>%
    rename(
      child_id_o     = child_id,
      child_weight_o = child_weight,
      child_rank_o   = child_rank,
      complete_o     = complete_features
    )
  if (has_outcomes) {
    older <- older %>%
      rename(older_type = ecec_type, older_hours = ecec_hours)
  }

  younger <- multi %>%
    select(
      family_id,
      child_id_y     = child_id,
      child_weight_y = child_weight,
      child_rank_y   = child_rank,
      age_y          = age,
      male_y         = male,
      complete_y     = complete_features,
      any_of(c(ecec_type_y = 'ecec_type', ecec_hours_y = 'ecec_hours'))
    )

  pairs <- older %>%
    inner_join(younger, by = 'family_id', relationship = 'many-to-many') %>%
    filter(child_rank_o > child_rank_y) %>%
    mutate(
      pair_weight       = (child_weight_o + child_weight_y) / (m - 1),
      complete_features = complete_o & complete_y & !is.na(age_y) & !is.na(male_y)
    ) %>%
    select(-complete_o, -complete_y) %>%
    arrange(hh_id, parent_unit_id, child_rank_y, child_rank_o)

  # -- Assertion: choose(m, 2) pairs per unit ----
  n_check <- pairs %>%
    count(family_id, m) %>%
    filter(n != choose(m, 2))
  if (nrow(n_check) > 0) {
    stop('build_ecec_pairs: pair count differs from choose(m, 2) for ', nrow(n_check),
         ' parent units (e.g. ', n_check$family_id[1], '). Check child IDs for duplicates.')
  }

  pairs
}
