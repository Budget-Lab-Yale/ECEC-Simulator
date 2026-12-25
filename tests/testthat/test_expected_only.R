# Tests for --expected-only (src/3_simulation/3e_expected_only.R): outputs
# computed from choice probabilities equal the limit of the draw-based
# accounting in 3d. The limit is computed exactly by running the draw code on
# a probability-weighted expansion (every choice of every household, weight
# times its probability); a Monte Carlo check with Gumbel draws as in 3c
# confirms it.

suppressPackageStartupMessages(library(Hmisc))
source(test_path('..', '..', 'src', '3_simulation', '3d_accumulate_results.R'), local = TRUE)
source(test_path('..', '..', 'src', '3_simulation', '3e_expected_only.R'), local = TRUE)

# Policy supply subsidy for the mechanical effect (3d looks this up by file)
load_supply_policy <- function(policy_name) list(supply_subsidy = c(0, 1.5, 2, 0.5))

SUPPLY_SUBSIDY <- c(0, 1, 2, 3)



make_pc <- function(n, K, n_children, agi_const = FALSE, scale = 1) {

  # Budget matrices satisfying 3c's identities: C = gross - subsidy - cdctc,
  # NI = Y - C. With agi_const, AGI does not vary with the choice
  r <- function(lo, hi) matrix(runif(n * K, lo, hi) * scale, n, K)
  gross <- r(0, 2e4); subsidy <- gross * runif(n * K, 0, 0.5); cdctc <- r(0, 2e3)
  Y <- r(2e4, 9e4); C <- gross - subsidy - cdctc
  agi <- if (agi_const) matrix(runif(n, 1e4, 2e5), n, K) else r(1e4, 2e5)
  # The subsidy by child (the budget totals weight each child's own amount)
  share1 <- if (n_children == 2) matrix(runif(n * K), n, K) else matrix(1, n, K)
  list(base = list(agi_matrix = agi, gross_ecec_cost_matrix = gross),
       taxes_matrix = r(-5e3, 2e4), subsidy_matrix = subsidy, cdctc_matrix = cdctc,
       subsidy_child1_matrix = subsidy * share1,
       subsidy_child2_matrix = if (n_children == 2) subsidy - subsidy * share1 else NULL,
       ctc_matrix = r(0, 4e3), transfer_matrix = r(0, 3e3),
       net_income_matrix = Y - C, Y_matrix = Y, C_matrix = C)
}



make_probs <- function(n, K, support = NULL) {

  # Random choice probabilities; support = number of choices with p > 0
  p <- matrix(rexp(n * K), n, K)
  if (!is.null(support)) {
    for (i in seq_len(n)) p[i, -sample.int(K, support)] <- 0
  }
  p / rowSums(p)
}



make_households <- function(n, n_children, big = FALSE) {

  # Parent-unit rows with the columns the 3d accounting reads. big: rows
  # 1-3 are the pairs of one 3-child family (pair_factor 1.5)
  df <- tibble(
    hh_id = if (big) c(1, 1, 1, seq_len(n - 3) + 1) + 100 * n_children else seq_len(n) + 100 * n_children,
    parent_unit_id = 1L,
    pseudofamily_id = if (big) c(1L, 2L, 3L, rep(1L, n - 3)) else rep(1L, n),
    pair_factor = if (big) c(1.5, 1.5, 1.5, rep(1, n - 3)) else rep(1, n),
    per_weight1 = runif(n, 2e4, 9e4),
    per_weight2 = ifelse(seq_len(n) %% 3 == 0, NA_real_, runif(n, 2e4, 9e4)),
    child_weight.1 = runif(n, 2e4, 9e4),
    child_weight.2 = if (n_children == 2) runif(n, 2e4, 9e4) else NA_real_,
    child_age.1 = sample(0:4, n, replace = TRUE),
    child_age.2 = if (n_children == 2) sample(0:4, n, replace = TRUE) else NA_integer_,
    child_category = 'x',
    n_children_original = if (big) c(3L, 3L, 3L, rep(as.integer(n_children), n - 3)) else rep(as.integer(n_children), n),
    # A per-child credit declared by the tax policy (children's weights in the totals)
    policy_child_credit.1 = 700,
    policy_child_credit.2 = if (n_children == 2) 900 else 0,
    primary_caregiver = sample(1:2, n, replace = TRUE),
    male1 = 0L,
    male2 = ifelse(seq_len(n) %% 3 == 0, NA_integer_, 1L),
    hours_secondary = sample(c(0, 20, 40), n, replace = TRUE),
    pc_group = 'g',
    eitc.none = runif(n, 0, 3e3), eitc.pt = runif(n, 0, 3e3), eitc.ft = runif(n, 0, 3e3),
    employer_payroll_tax.none = 0,
    employer_payroll_tax.pt = runif(n, 500, 3e3),
    employer_payroll_tax.ft = runif(n, 2e3, 6e3)
  )
  # The records carry this column; the accounting must not mistake it for its n_children argument
  df$n_children <- as.integer(n_children)
  df
}



make_fixture <- function(seed = 1, support2 = NULL, agi_const = FALSE) {

  # One c1 and one c2plus parent unit type with probabilities and budgets
  set.seed(seed)
  K1 <- N_CHOICES_1_CHILD; K2 <- N_CHOICES_2_CHILD
  list(
    c1 = list(df = make_households(6, 1), p = make_probs(6, K1), pc = make_pc(6, K1, 1, agi_const), n_children = 1),
    c2plus = list(df = make_households(5, 2, big = TRUE), p = make_probs(5, K2, support2),
                  pc = make_pc(5, K2, 2, agi_const), n_children = 2)
  )
}



expected_result <- function(fx, scale_probs = NULL) {

  # Expected-only result as run_scenario() returns it
  res <- list(converged = TRUE, expected_only = TRUE, supply_subsidy = SUPPLY_SUBSIDY,
              employer_subsidy = c(1, 2), L_req = matrix((1:8) / 10, 4, 2),
              employer_subsidy_sectors = c(2, 3), parent_units = list(), choice_probs = list())
  for (pu in names(fx)) {
    res$parent_units[[pu]] <- collapse_to_expected_choices(fx[[pu]]$df, list(p = fx[[pu]]$p, pc = fx[[pu]]$pc),
                                                           fx[[pu]]$n_children)
    res$choice_probs[[pu]] <- fx[[pu]]$p
  }
  res
}



collapse_draws <- function(df, pc, n_children, unit_row, choices, epsilon_id, weight_factor) {

  # 3c's collapse to discrete choices: replicate rows, scale weights, look up
  # the chosen option's budget items and decode the choice
  catalog <- get_choice_catalog(n_children)
  out <- df[unit_row, ] %>% mutate(epsilon_id = epsilon_id, .after = parent_unit_id)
  for (w in intersect(c('child_weight.1', 'child_weight.2', 'per_weight1', 'per_weight2'), names(out))) {
    out[[w]] <- out[[w]] * weight_factor
  }
  emp <- catalog$employment_choice[choices]
  subsidy_2 <- if (n_children == 2) extract_matrix_at_choices(pc, 'subsidy_child2', unit_row, choices) else 0
  out <- out %>%
    mutate(
      choice = choices,
      agi = extract_matrix_at_choices(pc, 'agi', unit_row, choices),
      taxes = extract_matrix_at_choices(pc, 'taxes', unit_row, choices),
      gross_ecec_cost = extract_matrix_at_choices(pc, 'gross_ecec_cost', unit_row, choices),
      subsidy = extract_matrix_at_choices(pc, 'subsidy', unit_row, choices),
      subsidy.1 = extract_matrix_at_choices(pc, 'subsidy_child1', unit_row, choices),
      subsidy.2 = subsidy_2,
      cdctc = extract_matrix_at_choices(pc, 'cdctc', unit_row, choices),
      ctc = extract_matrix_at_choices(pc, 'ctc', unit_row, choices),
      eitc = case_when(emp == 'none' ~ eitc.none, emp == 'pt' ~ eitc.pt, emp == 'ft' ~ eitc.ft),
      transfer = extract_matrix_at_choices(pc, 'transfer', unit_row, choices),
      net_income = extract_matrix_at_choices(pc, 'net_income', unit_row, choices),
      employment_choice = emp,
      ecec_type.1 = catalog$child1_ecec_type[choices],
      ecec_hours.1 = catalog$child1_hours_choice[choices]
    )
  if (n_children == 2) {
    out <- out %>% mutate(ecec_type.2 = catalog$child2_ecec_type[choices],
                          ecec_hours.2 = catalog$child2_hours_choice[choices])
  }
  out
}



limit_result <- function(fx) {

  # Draw-based result in the limit of infinitely many draws: every choice of
  # every household as a "draw" weighted by its probability
  res <- expected_result(fx)
  res$expected_only <- NULL
  res$choice_probs <- NULL
  res$unit_maps <- list()
  for (pu in names(fx)) {
    n <- nrow(fx[[pu]]$df); K <- ncol(fx[[pu]]$p)
    unit_row <- rep(seq_len(n), each = K)
    choices <- rep(seq_len(K), times = n)
    res$parent_units[[pu]] <- collapse_draws(fx[[pu]]$df, fx[[pu]]$pc, fx[[pu]]$n_children, unit_row, choices,
                                             epsilon_id = choices, weight_factor = as.vector(t(fx[[pu]]$p)))
    res$unit_maps[[pu]] <- list(first_rows = which(choices == 1L), unit_idx = unit_row)
  }
  res
}



gumbel_draw_result <- function(fx, n_draws, seed) {

  # Draw-based result as 3c builds it: argmax of log p + Gumbel shocks,
  # streamed by choice column, weights divided by n_draws
  set.seed(seed)
  res <- expected_result(fx)
  res$expected_only <- NULL
  res$choice_probs <- NULL
  for (pu in names(fx)) {
    n <- nrow(fx[[pu]]$df); K <- ncol(fx[[pu]]$p)
    unit_row <- rep(seq_len(n), each = n_draws)
    V_log <- log(pmax(fx[[pu]]$p, LOG_PROB_FLOOR))
    best <- rep(-Inf, length(unit_row)); choices <- integer(length(unit_row))
    for (j in seq_len(K)) {
      u <- V_log[unit_row, j] - log(-log(runif(length(unit_row))))
      better <- which(u > best)
      best[better] <- u[better]; choices[better] <- j
    }
    res$parent_units[[pu]] <- collapse_draws(fx[[pu]]$df, fx[[pu]]$pc, fx[[pu]]$n_children, unit_row, choices,
                                             epsilon_id = rep(seq_len(n_draws), times = n),
                                             weight_factor = 1 / n_draws)
  }
  res
}



test_that('expected collapse: one row per household, weights unchanged, expectations of budget items', {
  fx <- make_fixture()
  res <- expected_result(fx)
  pu <- res$parent_units$c2plus
  expect_equal(nrow(pu), nrow(fx$c2plus$df))
  expect_equal(pu$per_weight1, fx$c2plus$df$per_weight1)
  expect_equal(pu$subsidy, rowSums(fx$c2plus$p * fx$c2plus$pc$subsidy_matrix))
  expect_equal(pu$net_income, rowSums(fx$c2plus$p * fx$c2plus$pc$net_income_matrix))
  expect_equal(pu$p_emp_choice.none + pu$p_emp_choice.pt + pu$p_emp_choice.ft, rep(1, nrow(pu)))
  expect_false(any(c('choice', 'employment_choice', 'ecec_type.1', 'epsilon_id') %in% names(pu)))
})



test_that('choice-probability marginals add up', {
  fx <- make_fixture()
  p <- fx$c2plus$p
  cells1 <- get_child_care_marginals(p, 2, 1)
  cells2 <- get_child_care_marginals(p, 2, 2)
  expect_equal(rowSums(cells1), rep(1, nrow(p)))
  expect_equal(rowSums(cells2), rep(1, nrow(p)))
  catalog <- get_choice_catalog(2)
  expect_equal(cells2[, 5], rowSums(p[, catalog$child2_choice_id == 5]))
  types <- sort(unique(CHILD_CARE_CHOICES$ecec_type))
  tm <- get_child_type_marginals(p, 2, 1, types)
  expect_equal(unname(tm[, 'Parent Only']), rowSums(p[, catalog$child1_ecec_type == 'Parent Only']))
  emp <- get_employment_marginals(p, 2)
  expect_equal(unname(emp[, 'pt']), rowSums(p[, catalog$employment_choice == 'pt']))
})



test_that('allocation, employment, budget and budget by age equal the limit of the draws', {
  fx <- make_fixture()
  ex <- expected_result(fx)
  lim <- limit_result(fx)

  expect_equal(aggregate_year_allocation(ex, 2026), aggregate_year_allocation(lim, 2026), tolerance = 1e-10)
  expect_equal(aggregate_year_employment(ex, 2026), aggregate_year_employment(lim, 2026), tolerance = 1e-10)

  # Budget totals: identical columns; values equal
  f_ex <- aggregate_year_fiscal_cost(ex, 2026)
  f_lim <- aggregate_year_fiscal_cost(lim, 2026)
  expect_equal(names(f_ex), names(f_lim))
  expect_equal(f_ex, f_lim, tolerance = 1e-10)
  expect_gt(f_ex$total_supply_subsidy, 0)
  expect_gt(f_ex$total_employer_subsidy, 0)

  expect_equal(aggregate_year_fiscal_cost_by_age(ex, 2026), aggregate_year_fiscal_cost_by_age(lim, 2026),
               tolerance = 1e-10)
})



test_that('mechanical effect equals the limit of the draws', {
  fx <- make_fixture()
  ex <- expected_result(fx)
  lim <- limit_result(fx)
  set.seed(9)
  # Policy rules at baseline prices: other budget matrices, same households
  policy_pc <- lapply(fx, function(f) make_pc(nrow(f$df), ncol(f$p), f$n_children))
  # Per-child credits the scenario's tax policy declares, one value per household (the baseline rows carry 700 / 900)
  policy_credit <- lapply(fx, function(f) list(rep(1500, nrow(f$df)), if (f$n_children == 2) rep(1100, nrow(f$df)) else NULL))
  mech_ex <- lapply(setNames(nm = names(fx)), function(pu) {
    list(pc = policy_pc[[pu]], unit_map = map_draws_to_households(ex$parent_units[[pu]]), child_credit = policy_credit[[pu]])
  })
  mech_lim <- lapply(setNames(nm = names(fx)), function(pu) list(pc = policy_pc[[pu]], unit_map = lim$unit_maps[[pu]],
                                                                 child_credit = policy_credit[[pu]]))
  rate <- c(0, 0.4, 0.7, 0)
  m_ex <- compute_mechanical_fiscal_effect(ex, mech_ex, 'any', 2026, rate)
  m_lim <- compute_mechanical_fiscal_effect(lim, mech_lim, 'any', 2026, rate)
  expect_equal(names(m_ex), names(m_lim))
  expect_equal(m_ex, m_lim, tolerance = 1e-10)
  expect_true(m_ex$mechanical_tax_change != 0)
})



test_that('expected totals match many Gumbel draws within Monte Carlo tolerance', {
  fx <- make_fixture(seed = 2)
  ex <- expected_result(fx)
  dr <- gumbel_draw_result(fx, n_draws = 4000, seed = 5)
  f_ex <- aggregate_year_fiscal_cost(ex, 2026)
  f_dr <- aggregate_year_fiscal_cost(dr, 2026)
  for (col in c('total_demand_subsidy', 'total_supply_subsidy', 'total_cdctc_cost',
                'total_tax_revenue', 'total_transfer_cost')) {
    expect_equal(f_dr[[col]], f_ex[[col]], tolerance = 0.03, label = col)
  }
  e_ex <- aggregate_year_employment(ex, 2026)
  e_dr <- aggregate_year_employment(dr, 2026)
  expect_equal(e_dr$emp_rate, e_ex$emp_rate, tolerance = 0.03)
})



test_that('real LATE matrices give additive scores', {
  late <- withr::with_dir(test_path('..', '..'), load_late_matrix_long())
  scores <- get_late_scores(late)
  expect_setequal(names(scores), c('<3yrs', '3-4yrs'))
  g <- scores[['3-4yrs']]
  pair <- late %>% filter(age_group == '3-4yrs', from.ecec_type == 'Parent Only',
                          to.ecec_type == 'High-Priced Center-Based')
  expect_equal(unname(g['High-Priced Center-Based'] - g['Parent Only']), pair$test_score.delta, tolerance = 1e-12)

  # A non-additive matrix is refused
  bad <- late %>% mutate(test_score.delta = if_else(row_number() == 2, test_score.delta + 0.1, test_score.delta))
  expect_error(get_late_scores(bad), 'not additive')
})



#------------------------------------------------------------------------------
# calculate_child_earnings() as it was at 9ca1db5 (every column of the
# record-level table carried through the reshape), verbatim
#------------------------------------------------------------------------------

old_calculate_child_earnings <- function(baseline_result, policy_result, year, tax_data_path, macro_projections) {

  #----------------------------------------------------------------------------
  # Calculates later-in-life child earnings effects based on ECEC type
  # switches between baseline and policy. Uses LATE matrices to map care
  # type transitions to test score deltas, then applies Chetty et al. (2011)
  # elasticity (1sd -> 13.1% earnings) to project earnings changes in
  # real 2025 dollars.
  #
  # Params:
  #   - baseline_result (list): Baseline simulation result with $parent_units
  #   - policy_result (list): Policy simulation result with $parent_units
  #   - year (int): Simulation year
  #   - tax_data_path (chr): Path to Tax-Data tax_units files for age-27
  #       earnings by parent rank
  #   - macro_projections (df): Macro projection data with year and cpiu columns
  #
  # Returns: (df) Microdata tibble (long in child) with baseline/policy ECEC
  #     types, test score deltas, and child earnings deltas, or empty tibble
  #----------------------------------------------------------------------------

  # Handle non-converged scenarios
  if (!baseline_result$converged || !policy_result$converged) {
    return(tibble())
  }

  # Expected-only results: expected effects under the additive LATEs
  if (isTRUE(baseline_result$expected_only) || isTRUE(policy_result$expected_only)) {
    return(calculate_child_earnings_expected(baseline_result, policy_result, year,
                                             tax_data_path, macro_projections))
  }
  
  if (is.null(baseline_result$parent_units) || is.null(policy_result$parent_units)) {
    return(tibble())
  }
  
  # Prep baseline microdata
  baseline = baseline_result$parent_units %>%
    # Append baseline parent unit files
    lapply(function(baseline_pu) {
      if (is.null(baseline_pu) || nrow(baseline_pu) == 0) return(NULL)
      
      baseline_pu %>%
        mutate(
          parent_unit_id = as.character(parent_unit_id),
          child_category = as.character(child_category),
          hh_weight      = (per_weight1 + coalesce(per_weight2, per_weight1)) / 2,
        )
    }) %>%
    bind_rows()
  
  # Prep policy microdata
  policy = policy_result$parent_units %>%
    # Append policy parent unit files
    lapply(function(policy_pu) {
      if (is.null(policy_pu) || nrow(policy_pu) == 0) return(NULL)
      
      policy_pu %>%
        select(hh_id, parent_unit_id, epsilon_id, pseudofamily_id, starts_with('ecec')) %>%
        mutate(
          parent_unit_id = as.character(parent_unit_id),
        )
    }) %>%
    bind_rows() %>%
    # Format data long in child
    pivot_longer(cols           = starts_with('ecec'),
                 names_to       = c('.value','child_index'),
                 names_pattern  = '(.*).(.)',
                 values_drop_na = T)
  
  
  # Project baseline child earnings based on parent rank
  # Compute percentile breaks (must be unique for cut())
  agi_breaks = c(-Inf,
                 unique(wtd.quantile(x = baseline$agi,
                                     weights = baseline$hh_weight,
                                     probs = 1:99/100)),
                 Inf)

  baseline = baseline %>%
    # Compute parent ranks
    mutate(
      parent_rank = cut(x = agi,
                        breaks = agi_breaks,
                        labels = F) # Ranks among parents of 0-4; Tax-Simulator uses all parents (0-18)
    ) %>%
    
    # Format data long in child
    pivot_longer(cols           = starts_with('child_age') |
                                  starts_with('child_weight') |
                                  starts_with('ecec'),
                 names_to       = c('.value','child_index'),
                 names_pattern  = '(.*).(.)',
                 values_drop_na = T) %>%
    
    # Merge average child earnings at age 27 by parent rank from tax data
    left_join(get_age27_earnings_by_rank(year, tax_data_path, macro_projections),
              by = c('child_age', 'parent_rank'))
  
  
  # Impute changes in child earnings via ECEC choice switches
  # Read in late matrix
  late_matrix = load_late_matrix_long()

  # Determine join keys based on what columns exist
  join_keys = c('hh_id', 'parent_unit_id', 'epsilon_id', 'child_index')
  if ('pseudofamily_id' %in% names(baseline) && 'pseudofamily_id' %in% names(policy)) {
    join_keys = c(join_keys, 'pseudofamily_id')
  }

  # Merge baseline and policy choices
  ecec_switches = baseline %>%
    rename_with(.cols = starts_with('ecec'),
                .fn = ~paste0('from.', .x)) %>%
    left_join(policy %>%
                rename_with(.cols = starts_with('ecec'),
                            .fn = ~paste0('to.', .x)),
              by = join_keys) %>%
    
    # Merge in treatment effects
    mutate(
      # Define age groups for treatment
      age_group = ifelse(child_age<3,
                         '<3yrs',
                         '3-4yrs')
    ) %>%
    left_join(late_matrix,
              by = c('from.ecec_type', 'to.ecec_type', 'age_group')) %>%

    # Every switch must find its effect: the join is by care-type name, so a
    # matrix built for another set of care types would give NA silently
    {
      missing_late <- !is.na(.$from.ecec_type) & !is.na(.$to.ecec_type) & is.na(.$test_score.delta)
      if (any(missing_late)) {
        stop('calculate_child_earnings: ', sum(missing_late), ' child switches have no LATE entry (e.g. ',
             .$from.ecec_type[missing_late][1], ' -> ', .$to.ecec_type[missing_late][1], '). ',
             'Rebuild resources/late_matrix_*.csv with src/misc/make_late_matrices.R for the current care types.')
      }
      .
    } %>%
    
    # Compute deltas in dollar amounts (in 2025$)
    mutate(
      child_earnings.delta  = child_earnings.baseline * child_earnings.pct_change,
      child_earnings.policy = child_earnings.baseline + child_earnings.delta
    ) %>%
    
    mutate(
      year    = year,
      .before = 1
    )
}



test_that('expected child earnings equal the limit of independent baseline and policy draws', {
  # AGI does not vary with the choice and age-27 earnings do not vary with
  # parent rank, so the paths agree whatever the rank labels (the draw path's
  # percentile breaks keep near-duplicates that differ in the last bits, so
  # its labels depend on how weight is split over rows). Sparse c2plus
  # probabilities keep the (baseline, policy) product small
  fx_b <- make_fixture(seed = 3, support2 = 4, agi_const = TRUE)
  set.seed(4)
  fx_p <- fx_b
  for (pu in names(fx_p)) {
    p <- fx_p[[pu]]$p
    fx_p[[pu]]$p <- make_probs(nrow(p), ncol(p), if (pu == 'c2plus') 4)
  }
  ex_b <- expected_result(fx_b); ex_p <- expected_result(fx_p)

  # Joint draws: every (baseline choice x, policy choice y) pair, weight
  # p_b(x) p_p(y)
  lim_b <- lim_p <- list(converged = TRUE, parent_units = list())
  for (pu in names(fx_b)) {
    n <- nrow(fx_b[[pu]]$df)
    rows <- bind_rows(lapply(seq_len(n), function(i) {
      xs <- which(fx_b[[pu]]$p[i, ] > 0); ys <- which(fx_p[[pu]]$p[i, ] > 0)
      g <- expand_grid(x = xs, y = ys)
      w <- fx_b[[pu]]$p[i, g$x] * fx_p[[pu]]$p[i, g$y]
      tibble(i = i, x = g$x, y = g$y, w = w)
    })) %>% group_by(i) %>% mutate(eps = row_number()) %>% ungroup()
    lim_b$parent_units[[pu]] <- collapse_draws(fx_b[[pu]]$df, fx_b[[pu]]$pc, fx_b[[pu]]$n_children,
                                               rows$i, rows$x, rows$eps, rows$w)
    lim_p$parent_units[[pu]] <- collapse_draws(fx_p[[pu]]$df, fx_p[[pu]]$pc, fx_p[[pu]]$n_children,
                                               rows$i, rows$y, rows$eps, rows$w)
  }

  # Synthetic tax data and prices for the age-27 earnings lookup
  tax_dir <- withr::local_tempdir()
  for (yr in 2026 + 27 - 0:4) {
    fwrite(tibble(parent_rank = rep(1:100, 2), weight = 1, age1 = 27, age2 = 0,
                  wages1 = 3e4 + yr, wages2 = 0),
           file.path(tax_dir, paste0('tax_units_', yr, '.csv')))
  }
  macro <- tibble(year = 2026 + 27 - 0:4, cpiu = 1.5)

  ce_ex <- withr::with_dir(test_path('..', '..'),
                           calculate_child_earnings(ex_b, ex_p, 2026, tax_dir, macro))
  ce_lim <- withr::with_dir(test_path('..', '..'),
                            calculate_child_earnings(lim_b, lim_p, 2026, tax_dir, macro))

  # The draw path keeps only the columns it and its readers use (runtime
  # audit 3). Against the replaced code, which carried every column of the
  # record-level table: same rows in the same order, the same values in every
  # column kept, and identical summaries
  ce_old <- withr::with_dir(test_path('..', '..'),
                            old_calculate_child_earnings(lim_b, lim_p, 2026, tax_dir, macro))
  expect_equal(nrow(ce_lim), nrow(ce_old))
  expect_lt(ncol(ce_lim), ncol(ce_old))
  expect_true(all(names(ce_lim) %in% names(ce_old)))
  for (col in names(ce_lim)) expect_identical(ce_lim[[col]], ce_old[[col]], label = col)
  expect_identical(aggregate_child_earnings(ce_lim), aggregate_child_earnings(ce_old))
  expect_true(all(is.na(ce_ex$from.ecec_type)))

  agg_ex <- aggregate_child_earnings(ce_ex)
  agg_lim <- aggregate_child_earnings(ce_lim)
  for (col in c('n_children', 'total_earnings_delta', 'avg_earnings_delta_all',
                'avg_pct_change_all', 'avg_baseline_earnings')) {
    expect_equal(agg_ex$overall[[col]], agg_lim$overall[[col]], tolerance = 1e-10, label = col)
  }
  # Child by child: the expected test score effect is the limit of the draws
  child_sum <- function(ce) {
    ce %>%
      group_by(hh_id, pseudofamily_id, child_index) %>%
      summarise(w = sum(child_weight), d = sum(child_weight * test_score.delta), .groups = 'drop') %>%
      arrange(hh_id, pseudofamily_id, child_index)
  }
  expect_equal(child_sum(ce_ex), child_sum(ce_lim), tolerance = 1e-10)
  expect_equal(agg_ex$by_age_group$total_earnings_delta, agg_lim$by_age_group$total_earnings_delta, tolerance = 1e-10)
  expect_true(abs(agg_ex$overall$total_earnings_delta) > 0)

  # Switch counts need the joint of draws: NA, and no transition table
  expect_true(is.na(agg_ex$overall$n_children_switched))
  expect_equal(nrow(agg_ex$by_transition), 0)
})



test_that('distributional and poverty accounting refuse expected-only results', {
  ex <- expected_result(make_fixture())
  expect_error(aggregate_year_distributional_impact(ex, ex, list(), 2026, NULL, NULL, NULL), 'expected-only')
  expect_error(aggregate_year_poverty_impact(ex, ex, NULL, 2026, NULL, NULL), 'expected-only')
})
