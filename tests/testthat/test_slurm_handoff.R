#------------------------------------------------------------------------------
# test_slurm_handoff.R
#
# Handoff between the jobs of a SLURM array run (src/3_simulation/slurm.R):
# the setup job writes a context and a run config to the scratch directory,
# the year jobs read both back, and the finalize job finds the year results.
# Small made-up tables; no simulation is run.
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', 'slurm.R'), local = TRUE)

# Globals of a setup job (the builders read them)
time_stamp         <- '202612290000'
output_root        <- file.path(tempdir(), 'handoff_run')
runscript_id       <- 'handoff_test'
runscript          <- tibble(id = c('baseline', 'reform'), years = '2026:2028')
default_paths      <- list(roots = list(output = tempdir()))
n_draws_per_record <- 1L
acs_base_year      <- 2024
nsece_year         <- 2024
random_seed_base   <- 76
seed_offset        <- 3
sim_sample         <- 10
fiscal_npv         <- TRUE
price_solver       <- 'newton'
expected_only      <- FALSE
disable_employment_targeting <- FALSE
baseline_interface <- NULL



make_handoff_sim_ctx <- function() {

  # What initialize_simulation() returns, as far as the handoff reads it
  list(
    baseline_id          = 'baseline',
    counterfactual_ids   = 'reform',
    baseline_info        = list(id = 'baseline', years = 2026:2028),
    counterfactual_infos = list(reform = list(id = 'reform', years = 2026:2028)),
    years_to_run         = 2026:2028,
    sim_base_hh          = list(parent_units = tibble(hh_id = 1:3, per_weight1 = c(100, 80, 60))),
    # L: the reference labor quantity of the wage equation (no BA, BA)
    base_supply_params   = list(L = c(1234567.25, 345678.5), w = c(15.5, 24.25), e = c(2, 2)),
    base_demand_params   = list(beta = 3e-4, rho = 0.06, lambda = 0.9, per_family_preferences = TRUE),
    macro_projections    = tibble(year = 2024:2028, cpi = seq(1, 1.08, by = 0.02)),
    cached_price_wedge   = tibble(hh_id = 1:3, price_wedge.home = c(0.9, 1, 1.1)),
    tax_shell_id         = 'test_shells',
    base_employment_rates = tibble(group = c('F_25_35', 'M_25_35'), rate = c(0.61, 0.93)),
    summary_accumulators = list(not_handed_over = TRUE)
  )
}



test_that('the context and run config the setup job writes are what the year job reads', {
  scratch <- tempfile('slurm_scratch_')
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  sim_ctx <- make_handoff_sim_ctx()

  parallel_ctx <- build_slurm_parallel_ctx(sim_ctx)
  run_config <- build_slurm_run_config(sim_ctx)
  write_slurm_handoff(scratch, parallel_ctx, run_config)
  expect_true(dir.exists(file.path(scratch, 'year_results')))

  # Year side
  ctx <- read_slurm_handoff(scratch, 'parallel_ctx')
  cfg <- read_slurm_handoff(scratch, 'run_config')
  expect_identical(ctx, parallel_ctx)
  expect_identical(cfg, run_config)

  # Every field the year code reads from the context is there
  year_code <- paste(c(deparse(run_year_standalone), deparse(run_counterfactual_standalone)), collapse = '\n')
  read_fields <- unique(sub('^ctx\\$', '', unlist(regmatches(year_code, gregexpr('ctx\\$[A-Za-z_]+', year_code)))))
  expect_gt(length(read_fields), 10)
  expect_identical(setdiff(read_fields, names(ctx)), character(0))

  # The reference labor quantity and the base employment rates arrive unchanged
  expect_identical(ctx$base_supply_params$L, c(1234567.25, 345678.5))
  expect_identical(ctx$base_supply_params, sim_ctx$base_supply_params)
  expect_identical(ctx$base_employment_rates, sim_ctx$base_employment_rates)
  expect_identical(ctx$base_demand_params, sim_ctx$base_demand_params)
  # Run settings come from the setup job's globals
  expect_identical(ctx$sim_sample, 10)
  expect_identical(ctx$seed_offset, 3)
  expect_identical(ctx$aging_base_year, 2024)
  expect_true(ctx$fiscal_npv)
  expect_false(ctx$expected_only)
  expect_true('baseline_interface' %in% names(ctx))
  expect_null(ctx$baseline_interface)
  # Accumulators are not part of the handoff
  expect_false('summary_accumulators' %in% names(ctx))

  # The array index of a year job picks its year from the run config
  expect_identical(cfg$years, 2026:2028)
  expect_identical(cfg$years[2], 2027L)
  expect_true(is.na(cfg$years[4]))
  expect_identical(cfg$price_solver, 'newton')
})



test_that('a year job restores the setup job\'s globals from the run config', {
  restored <- c('time_stamp', 'output_root', 'runscript_id', 'runscript', 'default_paths', 'random_seed_base',
                'seed_offset', 'acs_base_year', 'nsece_year', 'expected_only', 'price_solver')
  before <- mget(restored, envir = globalenv(), ifnotfound = list(NULL))
  had <- vapply(restored, exists, logical(1), envir = globalenv(), inherits = FALSE)
  on.exit({
    for (name in restored) {
      if (had[[name]]) assign(name, before[[name]], envir = globalenv())
      else if (exists(name, envir = globalenv(), inherits = FALSE)) rm(list = name, envir = globalenv())
    }
  }, add = TRUE)

  scratch <- tempfile('slurm_scratch_')
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  sim_ctx <- make_handoff_sim_ctx()
  write_slurm_handoff(scratch, build_slurm_parallel_ctx(sim_ctx), build_slurm_run_config(sim_ctx))

  restore_globals_from_config(read_slurm_handoff(scratch, 'run_config'))
  expect_identical(get('time_stamp', envir = globalenv()), '202612290000')
  expect_identical(get('runscript', envir = globalenv()), runscript)
  expect_identical(get('seed_offset', envir = globalenv()), 3)
  expect_identical(get('acs_base_year', envir = globalenv()), 2024)
  expect_identical(get('nsece_year', envir = globalenv()), 2024)
  expect_identical(get('price_solver', envir = globalenv()), 'newton')
  expect_false(get('expected_only', envir = globalenv()))
})



test_that('the finalize job finds the year results the year jobs wrote, and nothing else', {
  scratch <- tempfile('slurm_scratch_')
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  sim_ctx <- make_handoff_sim_ctx()
  write_slurm_handoff(scratch, build_slurm_parallel_ctx(sim_ctx), build_slurm_run_config(sim_ctx))
  expect_length(list_slurm_year_results(scratch), 0)

  # Year jobs finish in any order; one also left its baseline parent units behind
  for (year in c(2028L, 2026L, 2027L)) {
    saveRDS(list(year = year, baseline = list(prices = year / 1000)), get_slurm_year_result_path(scratch, year))
  }
  saveRDS(tibble(hh_id = 1), file.path(scratch, 'year_results', 'baseline_pu_2027.rds'))

  files <- list_slurm_year_results(scratch)
  expect_identical(basename(files), paste0('year_', 2026:2028, '.rds'))
  results <- lapply(files, readRDS)
  expect_identical(vapply(results, `[[`, integer(1), 'year'), read_slurm_handoff(scratch, 'run_config')$years)
  expect_identical(results[[2]]$baseline$prices, 2.027)
})
