#------------------------------------------------------------------------------
# test_ecec_chain.R
#
# Unit tests for the ECEC imputation chain: feature placeholders, pair
# enumeration and weights, reversed (younger-first) pair tables,
# older-first -> youngest-first storage transpose, probability normalization
# of marginals and pair joints, and the symmetric pair joint.
#------------------------------------------------------------------------------



make_synthetic_acs <- function() {

  #----------------------------------------------------------------------------
  # Small ACS-style input tables:
  #   hh 1: single mother, one under-5 (age 2)
  #   hh 2: two parents (father = parent 1), three under-5s (ages 0, 2, 2)
  #         plus a 7-year-old
  #   hh 3: single father, two under-5s (ages 1, 4)
  #
  # Returns: (list) children, parent_units, households
  #----------------------------------------------------------------------------

  children <- tibble(
    hh_id          = c(1, 2, 2, 2, 2, 3, 3),
    child_id       = c(2, 3, 4, 5, 6, 2, 3),
    parent_unit_id = c('1', '1_2', '1_2', '1_2', '1_2', '1', '1'),
    child_weight   = c(100, 50, 60, 70, 80, 90, 110),
    age            = c(2, 0, 2, 2, 7, 1, 4),
    male           = c(0, 1, 0, 1, 1, 0, 1)
  )
  parent_units <- tibble(
    hh_id = c(1, 2, 3), parent_unit_id = c('1', '1_2', '1'),
    hhm_id1 = c(1, 1, 1), hhm_id2 = c(NA, 2, NA),
    male1 = c(0, 1, 1), male2 = c(NA, 0, NA),
    age1 = c(30, 40, 35), age2 = c(NA, 38, NA),
    hours1 = c(40, 50, 0), hours2 = c(NA, 20, NA)
  )
  households <- tibble(hh_id = c(1, 2, 3), income = c(20000, 90000, 50000),
                       n_members = c(2, 6, 3), region = c(1, 3, 4))
  list(children = children, parent_units = parent_units, households = households)
}



test_that('family structure features equal a grouped computation (families of 1 to 5 under-5s)', {
  set.seed(8)
  n_fam <- 400
  fams <- tibble(hh_id = sample(1:250, n_fam, replace = TRUE)) %>%
    group_by(hh_id) %>% mutate(parent_unit_id = as.character(row_number())) %>% ungroup() %>%
    mutate(m = sample(1:5, n(), replace = TRUE, prob = c(0.5, 0.3, 0.12, 0.06, 0.02)))
  children <- fams[rep(seq_len(n_fam), fams$m), c('hh_id', 'parent_unit_id')] %>%
    group_by(hh_id) %>% mutate(child_id = row_number() + 2) %>% ungroup() %>%
    mutate(child_weight = 100, age = sample(0:4, n(), replace = TRUE), male = sample(0:1, n(), replace = TRUE))
  children <- children[sample(nrow(children)), ]
  parent_units <- fams %>%
    transmute(hh_id, parent_unit_id, hhm_id1 = 1, hhm_id2 = NA, male1 = 0, male2 = NA,
              age1 = 30, age2 = NA, hours1 = 40, hours2 = NA)
  households <- tibble(hh_id = unique(fams$hh_id), income = 50000, n_members = 4, region = 1)
  cf <- build_ecec_features(children, parent_units, households, income_pctiles = seq(1000, 99000, 1000),
                            source_label = 'test', is_nsece = FALSE)

  # The grouped computation this replaced, on the same rows
  ref <- cf %>%
    select(hh_id, parent_unit_id, child_id, age) %>%
    arrange(hh_id, parent_unit_id, age, child_id) %>%
    group_by(hh_id, parent_unit_id) %>%
    mutate(
      m = n(), child_rank = row_number(),
      sib_age_min = case_when(m == 1 ~ PLACEHOLDER_SIB_AGE, child_rank == 1 ~ as.numeric(nth(age, 2)),
                              TRUE ~ as.numeric(first(age))),
      sib_age_max = case_when(m == 1 ~ PLACEHOLDER_SIB_AGE, child_rank == m ~ as.numeric(nth(age, -2)),
                              TRUE ~ as.numeric(last(age)))
    ) %>%
    ungroup()
  got <- cf %>% arrange(hh_id, parent_unit_id, age, child_id)
  expect_equal(nrow(cf), nrow(children))
  for (col in c('m', 'child_rank', 'sib_age_min', 'sib_age_max')) expect_identical(got[[col]], ref[[col]])

  # data.table inputs (fread) give the same tibble
  cf_dt <- build_ecec_features(as.data.table(children), as.data.table(parent_units), as.data.table(households),
                               income_pctiles = seq(1000, 99000, 1000), source_label = 'test', is_nsece = FALSE)
  expect_s3_class(cf_dt, 'tbl_df')
  expect_identical(names(cf_dt), names(cf))
  expect_true(all(vapply(names(cf), function(col) isTRUE(all.equal(cf_dt[[col]], cf[[col]])), logical(1))))
  expect_no_error(build_ecec_pairs(cf_dt))
})



test_that('feature placeholders and caregiver features are set correctly', {
  d <- make_synthetic_acs()
  cf <- build_ecec_features(d$children, d$parent_units, d$households, income_pctiles = seq(1000, 99000, 1000),
                            source_label = 'test', is_nsece = FALSE)

  # Only under-5 children in parent units
  expect_equal(nrow(cf), 6)

  only <- cf %>% filter(hh_id == 1)
  expect_equal(only$sib_age_min, PLACEHOLDER_SIB_AGE)
  expect_equal(only$sib_age_max, PLACEHOLDER_SIB_AGE)
  expect_equal(only$p.age_partner, PLACEHOLDER_PARTNER_AGE)
  expect_equal(as.character(only$partner_employment), 'no_partner')
  expect_equal(as.character(only$n_under5), '1')
  expect_equal(only$single_father, 0L)

  # Two-parent unit: caregiver is the mother (parent 2)
  two <- cf %>% filter(hh_id == 2) %>% arrange(child_rank)
  expect_equal(unique(two$p.age_pc), 38)
  expect_equal(unique(two$p.age_partner), 40)
  expect_equal(as.character(unique(two$employment_choice_pc)), 'pt')
  expect_equal(as.character(unique(two$partner_employment)), 'ft')
  expect_equal(as.character(unique(two$n_under5)), '3+')
  # Ranks: youngest first, ties by child_id (ages 0, 2, 2 -> ids 3, 4, 5)
  expect_equal(two$child_id, c(3, 4, 5))
  # Sibling ages exclude the child itself; the 7-year-old is not a sibling
  expect_equal(two$sib_age_min, c(2, 0, 0))
  expect_equal(two$sib_age_max, c(2, 2, 2))

  # Single father
  sf <- cf %>% filter(hh_id == 3)
  expect_true(all(sf$single_father == 1L))
  expect_equal(as.character(unique(sf$employment_choice_pc)), 'none')

  # All factors unordered with fixed levels
  expect_false(is.ordered(cf$employment_choice_pc))
  expect_equal(levels(cf$partner_employment), ECEC_PARTNER_EMP_LEVELS)
  expect_equal(levels(cf$region), ECEC_REGION_LEVELS)
})



test_that('pairs enumerate choose(m, 2) per unit with (w_o + w_y) / (m - 1) weights', {
  d <- make_synthetic_acs()
  cf <- build_ecec_features(d$children, d$parent_units, d$households, income_pctiles = seq(1000, 99000, 1000),
                            source_label = 'test', is_nsece = FALSE)
  pf <- build_ecec_pairs(cf)

  # m = 3 -> 3 pairs; m = 2 -> 1 pair; m = 1 -> none
  expect_equal(nrow(pf %>% filter(hh_id == 2)), 3)
  expect_equal(nrow(pf %>% filter(hh_id == 3)), 1)
  expect_equal(nrow(pf %>% filter(hh_id == 1)), 0)

  # m = 2: weight is the plain sum
  p3 <- pf %>% filter(hh_id == 3)
  expect_equal(p3$pair_weight, 90 + 110)
  expect_equal(p3$child_id_o, 3)   # older (age 4)
  expect_equal(p3$child_id_y, 2)

  # m = 3: each pair (w_o + w_y) / 2, and totals reproduce child weights
  p2 <- pf %>% filter(hh_id == 2) %>% arrange(child_id_y, child_id_o)
  expect_equal(p2$pair_weight, c(50 + 60, 50 + 70, 60 + 70) / 2)
  expect_equal(sum(p2$pair_weight), 50 + 60 + 70)

  # Same-age pair (ids 4 and 5, both age 2): lower child_id is the younger
  tie <- p2 %>% filter(child_id_y == 4, child_id_o == 5)
  expect_equal(nrow(tie), 1)

  # Older child carries its own Stage A vector; younger contributes age_y
  expect_equal(p3$age, 4)
  expect_equal(p3$age_y, 1)
})



test_that('reversed pairs swap the conditioning and predicted child', {
  d <- make_synthetic_acs()
  cf <- build_ecec_features(d$children, d$parent_units, d$households, income_pctiles = seq(1000, 99000, 1000),
                            source_label = 'test', is_nsece = FALSE)
  pf <- build_ecec_pairs(cf)
  feats <- c(get_ecec_imputation_specs()$features$A, get_ecec_imputation_specs()$sibling_age_features)
  pr <- reverse_ecec_pairs(pf, cf, feats)

  # Same rows, same order, real IDs kept
  expect_equal(nrow(pr), nrow(pf))
  expect_equal(pr$child_id_o, pf$child_id_o)
  expect_equal(pr$child_id_y, pf$child_id_y)
  expect_equal(pr$pair_weight, pf$pair_weight)

  # hh 3: older age 4 (male), younger age 1 (female). Reversed: the Stage A
  # vector is the younger child's, age_y / male_y are the older child's
  r3 <- pr %>% filter(hh_id == 3)
  expect_equal(r3$age, 1)
  expect_equal(r3$male, 0)
  expect_equal(r3$age_y, 4)
  expect_equal(r3$male_y, 1)

  # Sibling ages follow the conditioning child
  y_sib <- cf %>% filter(hh_id == 3, child_id == 2) %>% pull(sib_age_min)
  expect_equal(r3$sib_age_min, y_sib)

  # Observed care swaps too, and reversing twice is the identity
  pf_obs <- pf %>% mutate(older_type = factor('a', levels = c('a', 'b')),
                          older_hours = factor('ft', levels = ECEC_HOURS_OUTCOME_LEVELS),
                          ecec_type_y = factor('b', levels = c('a', 'b')),
                          ecec_hours_y = factor('pt', levels = ECEC_HOURS_OUTCOME_LEVELS))
  pr_obs <- reverse_ecec_pairs(pf_obs, cf, feats)
  expect_true(all(pr_obs$older_type == 'b' & pr_obs$ecec_type_y == 'a'))
  expect_true(all(pr_obs$older_hours == 'pt' & pr_obs$ecec_hours_y == 'ft'))

  # Reversing twice needs the older child's vector back: rebuild from the
  # older child's features and compare with the input
  back <- pr_obs %>% select(-any_of(feats)) %>%
    left_join(cf %>% select(hh_id, parent_unit_id, child_id_o = child_id, all_of(feats)),
              by = c('hh_id', 'parent_unit_id', 'child_id_o'))
  expect_equal(back$older_type, factor(rep('b', nrow(pf)), levels = c('a', 'b')))
  expect_equal(back$age, pf$age)
})



test_that('older-first joint is transposed to youngest-first storage', {
  classes <- get_ecec_imputation_specs()$classes
  K <- nrow(classes)
  pf <- tibble(hh_id = c(10, 11), parent_unit_id = c('1', '1'), child_id_o = c(5, 8), child_id_y = c(4, 7))

  # Point mass: pair 1 older in class 2, younger in class 7; pair 2 older 11, younger 1
  J <- array(0, dim = c(2, K, K))
  J[1, 2, 7] <- 1
  J[2, 11, 1] <- 1
  out <- format_ecec_pair_joint(J, pf, classes)

  hit1 <- out %>% filter(hh_id == 10, p_joint == 1)
  expect_equal(nrow(hit1), 1)
  expect_equal(hit1$child_id_1, 4)   # younger in slot 1
  expect_equal(hit1$child_id_2, 5)
  expect_equal(hit1$ecec_choice_1, classes$ecec_type[7])
  expect_equal(hit1$ecec_hours_choice_1, classes$hours_choice[7])
  expect_equal(hit1$ecec_choice_2, classes$ecec_type[2])
  expect_equal(hit1$ecec_hours_choice_2, classes$hours_choice[2])

  hit2 <- out %>% filter(hh_id == 11, p_joint == 1)
  expect_equal(hit2$ecec_choice_1, classes$ecec_type[1])
  expect_equal(hit2$ecec_choice_2, classes$ecec_type[11])
  expect_equal(nrow(out), 2 * K * K)
})



test_that('chain marginals and pair joints sum to 1', {
  set.seed(3)
  specs <- get_ecec_imputation_specs()

  # Synthetic NSECE-like data: 150 parent units with 1-3 under-5 children
  n_pu <- 150
  m <- sample(1:3, n_pu, replace = TRUE, prob = c(0.6, 0.3, 0.1))
  children <- tibble(hh_id = rep(seq_len(n_pu), m)) %>%
    group_by(hh_id) %>%
    mutate(child_id = row_number() + 2L) %>%
    ungroup() %>%
    mutate(parent_unit_id = '1_2', child_weight = runif(n(), 50, 150),
           age = sample(0:4, n(), TRUE), male = rbinom(n(), 1, 0.5))
  two <- rbinom(n_pu, 1, 0.6) == 1
  parent_units <- tibble(
    hh_id = seq_len(n_pu), parent_unit_id = '1_2', hhm_id1 = 1L,
    hhm_id2 = if_else(two, 2L, NA_integer_), male1 = 0L, male2 = if_else(two, 1L, NA_integer_),
    hours1 = sample(c(0, 20, 40), n_pu, TRUE), hours2 = if_else(two, 40, NA_real_)
  )
  household_members <- bind_rows(
    tibble(hh_id = seq_len(n_pu), hhm_id = 1L, age = sample(20:45, n_pu, TRUE)),
    tibble(hh_id = seq_len(n_pu), hhm_id = 2L, age = sample(20:45, n_pu, TRUE))
  )
  households <- tibble(hh_id = seq_len(n_pu), income = runif(n_pu, 1e4, 2e5),
                       n_members = 4, region = sample(1:4, n_pu, TRUE))
  cls <- specs$classes[sample(nrow(specs$classes), nrow(children), TRUE), ]
  enrollment <- tibble(hh_id = children$hh_id, child_id = children$child_id,
                       ecec_choice = cls$ecec_type, ecec_hours_choice = cls$hours_choice)

  cf <- build_ecec_features(children, parent_units, households, household_members, enrollment,
                            income_pctiles = seq(2e3, 1.98e5, 2e3), source_label = 'test', is_nsece = TRUE)
  pf <- build_ecec_pairs(cf)
  tr <- prepare_ecec_training_data(cf, pf)

  for (sp in list(list(family = 'baseline', lambda = 0),
                  list(family = 'ranger', num.trees = 20, min.node.size = 5, mtry = 3, lambda = 0.1))) {
    stages <- fit_ecec_chain(tr, list(A = sp, C1 = sp, B = sp, C2 = sp))
    res <- predict_ecec_chain(stages, cf, pf, chunk_size = 17)
    expect_equal(unname(rowSums(res$marginal_matrix)), rep(1, nrow(cf)), tolerance = 1e-9)
    sums <- res$joint[, .(s = sum(p_joint)), by = .(hh_id, parent_unit_id, child_id_1, child_id_2)]
    expect_equal(nrow(sums), nrow(pf))
    expect_equal(sums$s, rep(1, nrow(sums)), tolerance = 1e-9)
    # Older slot of the joint reproduces the older child's own marginal
    key <- paste(cf$hh_id, cf$child_id)
    older_marg <- res$marginal_matrix[match(paste(pf$hh_id, pf$child_id_o), key), , drop = FALSE]
    implied_older <- res$joint[, .(p = sum(p_joint)), by = .(hh_id, child_id_1, child_id_2, ecec_choice_2, ecec_hours_choice_2)]
    first_pair <- implied_older[hh_id == pf$hh_id[1] & child_id_2 == pf$child_id_o[1] & child_id_1 == pf$child_id_y[1]]
    cls_idx <- match(paste(first_pair$ecec_choice_2, first_pair$ecec_hours_choice_2),
                     paste(specs$classes$ecec_type, specs$classes$hours_choice))
    expect_equal(first_pair$p, unname(older_marg[1, cls_idx]), tolerance = 1e-9)
  }
})



test_that('grf, xgboost_rf, and rfsrc families return aligned probability matrices', {
  set.seed(11)
  n <- 300
  df <- tibble(
    hh_id         = rep(seq_len(150), each = 2),
    income_pctile = runif(n, 1, 100),
    region        = factor(sample(1:4, n, TRUE)),
    w             = runif(n, 50, 150)
  )
  # Multiclass outcome with one level ('d') absent from training; signal in income
  lv <- c('a', 'b', 'c', 'd')
  df$y <- factor(ifelse(df$income_pctile > 60, 'a', sample(c('b', 'c'), n, TRUE)), levels = lv)
  # Binary outcome
  lv2 <- c('pt', 'ft')
  df$y2 <- factor(ifelse(runif(n) < plogis((df$income_pctile - 50) / 15), 'ft', 'pt'), levels = lv2)

  specs <- list(
    list(family = 'grf', num.trees = 200, min.node.size = 5, mtry = 'all', lambda = 0),
    list(family = 'xgboost_rf', num_parallel_tree = 100, max_depth = 4, min_child_weight = 1,
         colsample_bynode = 1, lambda = 0),
    list(family = 'rfsrc', splitrule = 'gini', num.trees = 100, min.node.size = 5, mtry = 2, lambda = 0),
    list(family = 'rfsrc', splitrule = 'entropy', num.trees = 100, min.node.size = 5, mtry = 2, lambda = 0)
  )
  for (sp in specs) {
    for (oc in list(list(y = 'y', lv = lv), list(y = 'y2', lv = lv2))) {
      st <- fit_ecec_stage(df, oc$y, c('income_pctile', 'region'), 'w', sp, oc$lv)
      p <- predict_ecec_stage(st, df)
      expect_equal(dim(p), c(n, length(oc$lv)))
      expect_equal(colnames(p), oc$lv)
      expect_equal(unname(rowSums(p)), rep(1, n), tolerance = 1e-6)
      expect_true(all(p >= 0))
      # Signal: the high-income class is predicted more often where it occurs
      hit <- df[[oc$y]] == oc$lv[1]
      expect_gt(mean(p[hit, oc$lv[1]]), mean(p[!hit, oc$lv[1]]))
    }
    # Level absent from training: no grf mass; shrinkage gives it baseline mass
    st <- fit_ecec_stage(df, 'y', c('income_pctile', 'region'), 'w', sp, lv)
    if (sp$family %in% c('grf', 'rfsrc')) {
      expect_true(all(predict_ecec_stage(st, df)[, 'd'] == 0))
    }
    expect_true(all(predict_ecec_stage(st, df, lambda = 0.1)[, 'd'] > 0))
  }
})



test_that('symmetric pair joint averages both conditioning orders', {
  set.seed(5)
  specs <- get_ecec_imputation_specs()

  n_pu <- 150
  m <- sample(1:3, n_pu, replace = TRUE, prob = c(0.5, 0.35, 0.15))
  children <- tibble(hh_id = rep(seq_len(n_pu), m)) %>%
    group_by(hh_id) %>%
    mutate(child_id = row_number() + 2L) %>%
    ungroup() %>%
    mutate(parent_unit_id = '1_2', child_weight = runif(n(), 50, 150),
           age = sample(0:4, n(), TRUE), male = rbinom(n(), 1, 0.5))
  two <- rbinom(n_pu, 1, 0.6) == 1
  parent_units <- tibble(
    hh_id = seq_len(n_pu), parent_unit_id = '1_2', hhm_id1 = 1L,
    hhm_id2 = if_else(two, 2L, NA_integer_), male1 = 0L, male2 = if_else(two, 1L, NA_integer_),
    hours1 = sample(c(0, 20, 40), n_pu, TRUE), hours2 = if_else(two, 40, NA_real_)
  )
  household_members <- bind_rows(
    tibble(hh_id = seq_len(n_pu), hhm_id = 1L, age = sample(20:45, n_pu, TRUE)),
    tibble(hh_id = seq_len(n_pu), hhm_id = 2L, age = sample(20:45, n_pu, TRUE))
  )
  households <- tibble(hh_id = seq_len(n_pu), income = runif(n_pu, 1e4, 2e5),
                       n_members = 4, region = sample(1:4, n_pu, TRUE))
  cls <- specs$classes[sample(nrow(specs$classes), nrow(children), TRUE), ]
  enrollment <- tibble(hh_id = children$hh_id, child_id = children$child_id,
                       ecec_choice = cls$ecec_type, ecec_hours_choice = cls$hours_choice)

  cf <- build_ecec_features(children, parent_units, households, household_members, enrollment,
                            income_pctiles = seq(2e3, 1.98e5, 2e3), source_label = 'test', is_nsece = TRUE)
  pf <- build_ecec_pairs(cf)
  tr <- prepare_ecec_training_data(cf, pf)
  expect_equal(nrow(tr$BR), nrow(tr$B))
  expect_true(all(c('BR', 'C2R') %in% names(tr)))

  sp <- list(family = 'ranger', num.trees = 20, min.node.size = 5, mtry = 3, lambda = 0.1)
  stages <- fit_ecec_chain(tr, list(A = sp, C1 = sp, B = sp, C2 = sp, BR = sp, C2R = sp))
  expect_true(all(c('BR', 'C2R') %in% names(stages)))
  res <- predict_ecec_chain(stages, cf, pf, chunk_size = 23)

  # Joints sum to 1 per pair
  sums <- res$joint[, .(s = sum(p_joint)), by = .(hh_id, parent_unit_id, child_id_1, child_id_2)]
  expect_equal(nrow(sums), nrow(pf))
  expect_equal(sums$s, rep(1, nrow(sums)), tolerance = 1e-9)

  # Equals 1/2 [older-first + transposed younger-first], computed directly
  key <- paste(cf$hh_id, cf$parent_unit_id, cf$child_id)
  m_o <- res$marginal_matrix[match(paste(pf$hh_id, pf$parent_unit_id, pf$child_id_o), key), , drop = FALSE]
  m_y <- res$marginal_matrix[match(paste(pf$hh_id, pf$parent_unit_id, pf$child_id_y), key), , drop = FALSE]
  J_old <- predict_ecec_pair_joint(stages, pf, m_o, specs)
  J_rev <- predict_ecec_pair_joint(list(B = stages$BR, C2 = stages$C2R),
                                   reverse_ecec_pairs(pf, cf, specs$features$A), m_y, specs)
  J_sym <- 0.5 * (J_old + aperm(J_rev, c(1, 3, 2)))
  # Chunked output orders rows chunk by chunk, so compare on sorted keys
  sort_joint <- function(j) {
    j <- data.table::as.data.table(j)
    data.table::setorder(j, hh_id, parent_unit_id, child_id_1, child_id_2, ecec_choice_1,
                         ecec_hours_choice_1, ecec_choice_2, ecec_hours_choice_2)
    j$p_joint
  }
  expect_equal(sort_joint(res$joint), sort_joint(format_ecec_pair_joint(J_sym, pf, specs$classes)),
               tolerance = 1e-12)

  # Relabeling: swapping the roles of the two orders (stages and pair
  # tables) gives the transpose of the same symmetric joint
  J_sym_swapped <- 0.5 * (J_rev + aperm(J_old, c(1, 3, 2)))
  expect_equal(J_sym_swapped, aperm(J_sym, c(1, 3, 2)), tolerance = 1e-12)

  # Implied per-child marginals are the joint's margins, and each child's
  # implied marginal averages its own A x C1 and the other order's prediction
  expect_equal(unname(res$implied_older), unname(apply(J_sym, c(1, 2), sum)), tolerance = 1e-12)
  expect_equal(unname(res$implied_younger), unname(apply(J_sym, c(1, 3), sum)), tolerance = 1e-12)
  expect_equal(unname(res$implied_older),
               unname(0.5 * (m_o + apply(J_rev, c(1, 3), sum))), tolerance = 1e-12)
  expect_equal(unname(rowSums(res$implied_younger)), rep(1, nrow(pf)), tolerance = 1e-9)

  # symmetric = FALSE reproduces the older-first chain
  res_old <- predict_ecec_chain(stages, cf, pf, symmetric = FALSE)
  expect_equal(sort_joint(res_old$joint), sort_joint(format_ecec_pair_joint(J_old, pf, specs$classes)),
               tolerance = 1e-12)
})



test_that('xgboost seed ensemble averages member probabilities', {
  set.seed(11)
  n <- 300
  df <- tibble(
    hh_id         = rep(seq_len(n / 2), each = 2),
    income_pctile = runif(n, 1, 100),
    region        = factor(sample(1:4, n, TRUE)),
    w             = runif(n, 50, 150)
  )
  lv <- c('a', 'b', 'c')
  df$y <- factor(ifelse(df$income_pctile > 60, 'a', sample(c('b', 'c'), n, TRUE)), levels = lv)
  sp <- list(family = 'xgboost', max_depth = 2, eta = 0.3, min_child_weight = 1,
             max_rounds = 200, early_stopping_rounds = 10, lambda = 0)

  # Members are the single-seed fits at the member seeds
  st3 <- fit_ecec_stage(df, 'y', c('income_pctile', 'region'), 'w',
                        modifyList(sp, list(n_seeds = 3)), lv, seed = 4)
  expect_length(st3$fit$models, 3)
  expect_length(st3$fit$n_rounds, 3)
  p3 <- predict_ecec_stage(st3, df)
  p_members <- map(st3$fit$member_seeds, function(s) {
    predict_ecec_stage(fit_ecec_stage(df, 'y', c('income_pctile', 'region'), 'w', sp, lv, seed = s), df)
  })
  expect_equal(p3, Reduce(`+`, p_members) / 3, tolerance = 1e-6)
  expect_equal(unname(rowSums(p3)), rep(1, n), tolerance = 1e-6)

  # Production specs put ECEC_XGB_N_SEEDS on every xgboost stage only
  prod <- get_ecec_production_specs()
  for (sp_p in prod) {
    if (sp_p$family == 'xgboost') expect_equal(sp_p$n_seeds, ECEC_XGB_N_SEEDS) else expect_null(sp_p$n_seeds)
  }
})



test_that('challenger features: ACS child race/ethnicity and mother\'s education', {
  d <- make_synthetic_acs()
  hm <- bind_rows(
    tibble(hh_id = c(1, 2, 2, 3), hhm_id = c(1, 1, 2, 1), child_id = NA_real_,
           race = 1, hispanic = 0, educd = c(101, 63, 116, 81)),
    tibble(hh_id = d$children$hh_id, hhm_id = NA_real_, child_id = d$children$child_id,
           race = c(2, 1, 1, 6, 1, 3, 8), hispanic = c(0, 1, 0, 0, 0, 0, 0), educd = 1)
  )
  cf <- build_ecec_features(d$children, d$parent_units, d$households, household_members = hm,
                            income_pctiles = seq(1000, 99000, 1000), source_label = 'test', is_nsece = FALSE)
  get <- function(h, c, v) as.character(cf[[v]][cf$hh_id == h & cf$child_id == c])
  # Race: Hispanic first, then non-Hispanic race; Asian/PI codes 4-6; AIAN and multiple -> nh_other
  expect_equal(get(1, 2, 'race_eth'), 'nh_black')
  expect_equal(get(2, 3, 'race_eth'), 'hispanic')
  expect_equal(get(2, 3, 'child_hispanic'), 'yes')
  expect_equal(get(2, 5, 'race_eth'), 'nh_asian_pi')
  expect_equal(get(3, 2, 'race_eth'), 'nh_other')
  expect_equal(get(3, 3, 'race_eth'), 'nh_other')
  # Mother's education: female parent's EDUCD; single father -> no_mother
  expect_equal(get(1, 2, 'mom_educ'), 'ba')
  expect_equal(unique(as.character(cf$mom_educ[cf$hh_id == 2])), 'graduate')
  expect_equal(unique(as.character(cf$mom_educ[cf$hh_id == 3])), 'no_mother')
  # Levels fixed across surveys
  expect_equal(levels(cf$race_eth), ECEC_RACE_ETH_LEVELS)
  expect_equal(levels(cf$mom_educ), ECEC_MOM_EDUC_LEVELS)
})



test_that('challenger features default to missing without inputs', {
  d <- make_synthetic_acs()
  cf <- build_ecec_features(d$children, d$parent_units, d$households, income_pctiles = seq(1000, 99000, 1000),
                            source_label = 'test', is_nsece = FALSE)
  expect_true(all(cf$race_eth == 'missing'))
  expect_true(all(cf$mom_educ == 'missing'))
  expect_true(all(cf$complete_features))
})



test_that('xgboost predictions do not depend on the number of prediction threads', {
  skip_if_not_installed('xgboost')
  set.seed(4)
  n <- 600
  x <- matrix(rnorm(n * 6), n, 6)
  y <- sample(0:3, n, replace = TRUE)
  model <- xgboost::xgb.train(list(objective = 'multi:softprob', num_class = 4, eta = 0.3, max_depth = 3, nthread = 1),
                              xgboost::xgb.DMatrix(x, label = y), nrounds = 20)
  dx <- xgboost::xgb.DMatrix(x)
  raw <- xgboost::xgb.save.raw(model)
  withr::local_options(ecec_num_threads = NULL, ecec_predict_threads = 1)
  one <- predict_xgb_booster(model, dx)
  withr::local_options(ecec_predict_threads = 4)
  expect_identical(ecec_predict_threads(), 4L)
  expect_identical(predict_xgb_booster(model, dx), one)
  expect_identical(one, predict(model, dx))
  # The stored booster is as it was
  expect_identical(xgboost::xgb.save.raw(model), raw)
  # The harness's setting (predictions inside forked workers) wins
  withr::local_options(ecec_num_threads = 1)
  expect_identical(ecec_predict_threads(), 1L)
})
