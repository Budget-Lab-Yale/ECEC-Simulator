#------------------------------------------------------------------------------
# reverse_ecec_pairs.R
#
# Builds the younger-first version of an (older, younger) pair table for the
# reversed sibling stages BR / C2R of the ECEC imputation chain (symmetric
# pair joint, adopted Nov 12, 2026).
#
# The reversed table keeps the B / C2 column names so the same feature lists
# and fit/predict code apply, but the roles swap:
#   Stage A vector (age, male, ...), older_type, older_hours
#       -> the CONDITIONING child, which is now the younger child
#   age_y, male_y, ecec_type_y, ecec_hours_y
#       -> the PREDICTED child, which is now the older child
# child_id_o / child_id_y keep their real meaning (older / younger child), so
# rows stay aligned with the input table and with the youngest-first storage.
#
# Called from: fit_ecec_chain.R, predict_ecec_chain.R,
#   tests/analyze_ecec_imputation_cv.R
#------------------------------------------------------------------------------



reverse_ecec_pairs <- function(pair_features, child_features, features) {

  #----------------------------------------------------------------------------
  # Swap the conditioning and predicted child of every pair row.
  #
  # Params:
  #   - pair_features (df): build_ecec_pairs() output (older-first); may
  #     carry observed care (older_type, older_hours, ecec_type_y,
  #     ecec_hours_y)
  #   - child_features (df): build_ecec_features() output the pairs were
  #     built from
  #   - features (chr vec): child-level feature columns to take from the
  #     younger child (the Stage A vector, optionally with sibling ages)
  #
  # Returns: (df) reversed pair table, same rows and row order as
  #   pair_features
  #----------------------------------------------------------------------------

  features <- intersect(features, names(child_features))

  # Younger child's feature vector (becomes the conditioning vector)
  younger_vec <- child_features %>%
    select(hh_id, parent_unit_id, child_id_y = child_id, all_of(features))

  # Older child's own features (become the predicted child's age / sex)
  older_own <- child_features %>%
    select(hh_id, parent_unit_id, child_id_o = child_id, .age_o = age, .male_o = male)

  keys <- c('hh_id', 'parent_unit_id')
  if (anyDuplicated(younger_vec[c(keys, 'child_id_y')]) > 0) {
    stop('reverse_ecec_pairs: duplicate child keys in child_features. ',
         'Build pairs and reversed pairs from the same build_ecec_features() output.')
  }

  out <- pair_features %>%
    select(-any_of(features)) %>%
    left_join(younger_vec, by = c(keys, 'child_id_y')) %>%
    left_join(older_own, by = c(keys, 'child_id_o')) %>%
    mutate(age_y = .age_o, male_y = .male_o) %>%
    select(-.age_o, -.male_o)

  if (nrow(out) != nrow(pair_features) || anyNA(out$age_y)) {
    stop('reverse_ecec_pairs: ', sum(is.na(out$age_y)), ' pairs reference children missing ',
         'from child_features. Build both tables from the same feature set.')
  }

  # Swap observed care when present (training tables)
  if (all(c('older_type', 'older_hours', 'ecec_type_y', 'ecec_hours_y') %in% names(out))) {
    out <- out %>%
      mutate(
        .type_o  = older_type,  .hours_o  = older_hours,
        older_type  = ecec_type_y, older_hours  = ecec_hours_y,
        ecec_type_y = .type_o,     ecec_hours_y = .hours_o
      ) %>%
      select(-.type_o, -.hours_o)
  }

  out
}
