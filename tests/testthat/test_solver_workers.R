# Tests for the solver workers (solver_workers.R): splitting rows over
# workers, slicing the matched alpha, and putting the workers' rows back
# together. The worker functions are run in this process, one chunk at a time.

# The worker functions are global (as on a worker) and call 3c's functions, so
# 3c goes in the global environment here
source(test_path('..', '..', 'src', '3_simulation', '3c_run_scenario.R'), local = globalenv())



make_worker_fixture <- function(seed = 5) {
  set.seed(seed)
  catalog <- get_choice_catalog(2)
  K <- nrow(catalog)
  emp <- catalog$employment_choice
  # Two-child families and families with 3, 4 and 5 under-5 children (all pairs), shuffled
  fams <- tibble(hh_id = 1:40, parent_unit_id = 1, m = c(rep(2L, 30), rep(3L, 6), rep(4L, 3), 5L))
  units <- bind_rows(lapply(seq_len(nrow(fams)), function(i) {
    pairs <- combn(fams$m[i], 2)
    tibble(hh_id = fams$hh_id[i], parent_unit_id = fams$parent_unit_id[i],
           pseudofamily_id = seq_len(ncol(pairs)), m = fams$m[i],
           child_id.1 = pairs[1, ] + 100 * i, child_id.2 = pairs[2, ] + 100 * i)
  }))
  units <- units[sample(nrow(units)), ]
  n <- nrow(units)
  fam_key <- match(units$hh_id, fams$hh_id)
  big_rows <- which(units$m >= 3)
  p_ref <- matrix(runif(length(big_rows) * K), length(big_rows), K)
  for (e in c('none', 'pt', 'ft')) p_ref[, emp == e] <- p_ref[, emp == e] / rowSums(p_ref[, emp == e])
  a_fam <- cbind(none = 0, pt = rnorm(nrow(fams)), ft = rnorm(nrow(fams)))
  nested <- list(model = 'nested_logit', care_alpha = matrix(rnorm(n * K), n, K), a_emp = a_fam[fam_key, ],
                 row_ids = units, m = units$m, fixed_emp = rep(NA_character_, n),
                 big_rows = big_rows, p_care_ref = p_ref)
  type_params <- list(model = 'nested_logit', beta = 1e-4, rho = 0.1, lambda = 0.6, nested = nested,
                      row_ids = units)
  groups <- EMPLOYMENT_TARGETING_GROUPS[1:3]
  pu <- units %>%
    mutate(child_weight.1 = runif(n, 50, 150), child_weight.2 = runif(n, 50, 150),
           pc_group = groups[1 + fam_key %% 3])
  list(pu = pu, type_params = type_params, K = K, n = n, groups = groups)
}



test_that('solver_chunk_rows: a partition into ordered groups with 3+ child families whole', {
  fx <- make_worker_fixture()
  fam <- paste(fx$pu$hh_id, fx$pu$parent_unit_id)
  for (n_chunks in c(2, 3, 8)) {
    chunks <- solver_chunk_rows(fx$n, n_chunks, family_id = fam, m = fx$pu$m)
    expect_length(chunks, n_chunks)
    expect_identical(sort(unlist(chunks)), seq_len(fx$n))
    expect_true(all(vapply(chunks, function(r) !is.unsorted(r), logical(1))))
    chunk_of_row <- integer(fx$n)
    for (k in seq_along(chunks)) chunk_of_row[chunks[[k]]] <- k
    big <- fx$pu$m >= 3
    expect_true(all(tapply(chunk_of_row[big], fam[big], function(x) length(unique(x))) == 1))
    # 3+ child families are spread over the groups, and so are the other rows
    n_big_families <- vapply(chunks, function(r) length(unique(fam[r][big[r]])), integer(1))
    expect_lte(diff(range(n_big_families)), 1)
    expect_lte(diff(range(vapply(chunks, function(r) sum(!big[r]), integer(1)))), 1)
  }
  # No families given: consecutive rows, sizes within one of each other
  plain <- solver_chunk_rows(10, 3)
  expect_identical(unlist(plain), 1:10)
  expect_lte(diff(range(lengths(plain))), 1)
  # More groups than rows: empty groups, still a partition
  expect_identical(sort(unlist(solver_chunk_rows(2, 5))), 1:2)
})



test_that('solver_slice_alpha: same rows as matching the alpha to the subset of units', {
  fx <- make_worker_fixture()
  af <- match_alpha_to_parent_units(fx$pu, fx$type_params)
  fam <- paste(fx$pu$hh_id, fx$pu$parent_unit_id)
  chunks <- solver_chunk_rows(fx$n, 3, family_id = fam, m = fx$pu$m)
  for (rows in chunks) {
    expect_equal(solver_slice_alpha(af, rows), match_alpha_to_parent_units(fx$pu[rows, ], fx$type_params))
  }
  # Flat-logit alpha: a matrix
  alpha <- matrix(seq_len(12), 4, 3)
  expect_identical(solver_slice_alpha(alpha, c(2L, 4L)), alpha[c(2, 4), ])
})



test_that('workers return the rows of the serial demand evaluation', {
  fx <- make_worker_fixture()
  pu <- fx$pu
  af <- match_alpha_to_parent_units(pu, fx$type_params)
  V <- matrix(rnorm(fx$n * fx$K, sd = 0.3), fx$n, fx$K)
  shifts <- setNames(c(0.4, -0.7, 0), fx$groups)
  group_rows <- lapply(setNames(nm = EMPLOYMENT_TARGETING_GROUPS), function(g) which(pu$pc_group == g))

  # Serial: what build_emp0_cache() and get_total_demand() compute
  sector_hours <- get_sector_hours_matrices(2)
  p0 <- probs_from_base_utility(V, af, 2)
  emp0_serial <- rowSums(p0[, get_working_choice_mask(2), drop = FALSE])
  p <- probs_from_base_utility(V, af, 2, shifts, group_rows)
  child1_serial <- pu$child_weight.1 * (p %*% sector_hours$H1)
  child2_serial <- pu$child_weight.2 * (p %*% sector_hours$H2)

  # Workers, one chunk at a time in this process, with V already on the worker
  chunks <- solver_chunk_rows(fx$n, 4, family_id = af$family_id, m = af$m)
  run_on_chunks <- function(phase, employment_shifts = NULL) {
    lapply(chunks, function(rows) {
      .solver_worker$state <- list(types = list(c2plus = list(
        n_children = 2, pu = pu[rows, ], alpha_full = solver_slice_alpha(af, rows),
        group_rows = lapply(setNames(nm = EMPLOYMENT_TARGETING_GROUPS), function(g) which(pu$pc_group[rows] == g))
      )))
      .solver_worker$V <- list(c2plus = V[rows, , drop = FALSE])
      solver_worker_eval(c(0, 5, 9, 6), phase, employment_shifts, reuse_V = TRUE)
    })
  }
  local_mocked_bindings(
    clusterCall = function(cl, fun, P, phase, employment_shifts, reuse_V) run_on_chunks(phase, employment_shifts),
    .package = 'parallel'
  )
  rows_by_type <- list(c2plus = chunks)
  n_rows <- list(c2plus = fx$n)

  emp0 <- solver_parallel_eval(NULL, rows_by_type, n_rows, c(0, 5, 9, 6), phase = 'emp0', reuse_V = TRUE)
  expect_equal(emp0$c2plus, emp0_serial, tolerance = 1e-14)

  demand <- solver_parallel_eval(NULL, rows_by_type, n_rows, c(0, 5, 9, 6), phase = 'demand',
                                 employment_shifts = shifts, reuse_V = TRUE)
  expect_equal(demand$c2plus$child1, child1_serial, tolerance = 1e-14)
  expect_equal(demand$c2plus$child2, child2_serial, tolerance = 1e-14)
  expect_equal(colSums(demand$c2plus$child1) + colSums(demand$c2plus$child2),
               colSums(child1_serial) + colSums(child2_serial), tolerance = 1e-14)

  .solver_worker$state <- NULL
  .solver_worker$V <- list()
})



test_that('solver_default_workers: flag, then option, then SLURM allocation, then 1', {
  withr::local_envvar(SLURM_CPUS_PER_TASK = '6')
  withr::local_options(ecec_solver_workers = NULL)
  expect_identical(solver_default_workers(), 6L)
  withr::local_options(ecec_solver_workers = 3)
  expect_identical(solver_default_workers(), 3L)
  withr::local_envvar(SLURM_CPUS_PER_TASK = NA)
  withr::local_options(ecec_solver_workers = NULL)
  expect_identical(solver_default_workers(), 1L)
  expect_null(get_solver_cluster(1L))
})



test_that('starting (or failing to start) workers leaves the random number stream alone', {
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  # A cluster that cannot start: the pool falls back to NULL
  local_mocked_bindings(makePSOCKcluster = function(...) { runif(5); stop('no sockets here') }, .package = 'parallel')
  .solver_pool$failed <- NULL
  expect_output(cl <- get_solver_cluster(2L), 'could not be started')
  expect_null(cl)
  expect_identical(runif(3), expected)
  .solver_pool$failed <- NULL
})
