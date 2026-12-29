#------------------------------------------------------------------------------
# test_run_metadata.R
#
# The run metadata file (src/shared_functions/run_metadata.R): what it holds
# at the start of a run, how it changes when the run ends, that updates are
# atomic and safe when several jobs write at once, and that nothing from the
# environment leaks into it.
#------------------------------------------------------------------------------

new_run_dir <- function() {
  dir <- tempfile('run_')
  dir.create(dir)
  dir
}

example_demand_params <- function() {
  list(
    year = 2024, tax_shells = 'R1_census_2024_abc', model = 'nested_logit',
    calib_method = 'inversion', per_family_preferences = TRUE,
    beta = 0.000167841847894685, rho = 0.038612646978955376, lambda = 0.99998369514859142,
    targets = list(center_participation = -1, employment_cost = -0.15, hours_income = -0.05),
    lambda_fixed = FALSE, targets_met = FALSE,
    achieved = list(center_participation = -1.0164697518742909, center_hours = -1.2380117963712625,
                    employment_cost = -0.14744461947121371, hours_income = -0.049998748125434922),
    employment_model = list(features = 'pc_male, pc_age, region', reused_from = 'fit in this run',
                            scale = 1.0052744094766985, max_depth = 4, n_rounds = 366)
  )
}

example_meta <- function(run_id = '202612280101') {
  list(
    run_id = run_id, run_type = 'simulation',
    code = collect_code_version('.'),
    run = list(
      runscript_id = 'test',
      scenarios = runscript_as_scenarios(data.frame(
        id = c('baseline', 'policy'), policy_demand = c('baseline', 'universal'),
        wage_floor = c('none', 'none'), years = c('2026:2027', '2026:2027'),
        phase_in_years = c(NA, 4), stringsAsFactors = FALSE
      )),
      settings = list(seed_offset = 0L, calib_sample_pct = 100L, sim_sample_pct = 1L,
                      draws_per_record = 2L, price_wedges = TRUE)
    ),
    calibration = summarise_calibration(example_demand_params(), '202612242200'),
    inputs = list(calibration_run_id = '202612242200', acs_interface = '202612242145',
                  nsece_interface = '202612242145',
                  tax_shells = list(id = 'R1_census_2024_abc', folder = '/shells/2024')),
    environment = collect_run_environment()
  )
}


test_that('the file written at the start says did not finish and holds every section', {
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  path <- run_metadata_path(run_dir)
  expect_true(file.exists(path))
  expect_equal(basename(path), 'run_metadata.yaml')

  meta <- read_run_metadata(run_dir)
  expect_equal(meta$status, 'did not finish')
  expect_equal(meta$run_id, '202612280101')
  expect_true(all(c('schema_version', 'run_id', 'run_type', 'execution', 'status', 'completion',
                    'code', 'run', 'calibration', 'inputs', 'environment') %in% names(meta)))
  expect_false(is.na(parse_metadata_time(meta$completion$started)))
  expect_null(meta$completion$ended)
  expect_true(all(c('ended', 'wall_time_seconds', 'error', 'equilibrium_solves', 'warnings',
                    'peak_memory_mb') %in% names(meta$completion)))
  expect_true(all(c('commit', 'branch', 'uncommitted_changes', 'modified_files', 'repository') %in% names(meta$code)))
  expect_true(all(c('node', 'cpus', 'memory_requested_mb', 'partition', 'slurm_job_id', 'r_version',
                    'packages') %in% names(meta$environment)))
  expect_true(all(c('data.table', 'dplyr', 'xgboost', 'ranger', 'randomForestSRC', 'glmnet',
                    'sampleSelection', 'yaml') %in% names(meta$environment$packages)))
  # The first lines say what the file is
  expect_match(readLines(path, n = 1), '^# ECEC-Simulator run metadata')
})


test_that('a run that completes records the end, the solver counts and the warnings', {
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  note_equilibrium_solve('baseline', 2026, converged = TRUE)
  note_equilibrium_solve('policy', 2026, converged = TRUE, fallback = TRUE)
  note_equilibrium_solve('same_as_baseline', 2026, converged = TRUE, solved = FALSE)
  note_equilibrium_solve('policy', 2027, converged = FALSE)
  for (i in 1:3) note_run_warning('first warning')
  note_run_warning('second\n   warning')
  finish_run_metadata('completed')

  meta <- read_run_metadata(run_dir)
  expect_equal(meta$status, 'completed')
  expect_null(meta$completion$error)
  expect_false(is.na(parse_metadata_time(meta$completion$ended)))
  expect_true(meta$completion$wall_time_seconds >= 0)
  expect_equal(meta$completion$equilibrium_solves$scenario_years, 4L)
  expect_equal(meta$completion$equilibrium_solves$solved, 3L)
  expect_equal(meta$completion$equilibrium_solves$converged, 3L)
  expect_equal(meta$completion$equilibrium_solves$not_converged, 1L)
  expect_equal(unlist(meta$completion$equilibrium_solves$not_converged_which), 'policy 2027')
  expect_equal(meta$completion$equilibrium_solves$solver_fallbacks, 1L)
  expect_equal(meta$completion$warnings$count, 4L)
  expect_equal(unlist(meta$completion$warnings$first_distinct), c('first warning', 'second warning'))

  # A second call (for example from an exit path after the end was recorded) changes nothing
  finish_run_metadata('failed', error = 'late')
  expect_equal(read_run_metadata(run_dir)$status, 'completed')
})


test_that('a run that fails records failed and the error message; a killed run keeps did not finish', {
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  finish_run_metadata('failed', error = 'Error in f(): calibration interface not found\n')
  meta <- read_run_metadata(run_dir)
  expect_equal(meta$status, 'failed')
  expect_equal(meta$completion$error, 'Error in f(): calibration interface not found')
  expect_false(is.null(meta$completion$ended))

  # A killed run never calls finish_run_metadata(): the file stays as written at the start
  killed_dir <- new_run_dir()
  start_run_metadata(killed_dir, example_meta())
  expect_equal(read_run_metadata(killed_dir)$status, 'did not finish')
  expect_null(read_run_metadata(killed_dir)$completion$ended)
})


test_that('only the first few distinct warnings are kept, each cut to a fixed length', {
  reset_run_counters()
  for (i in 1:20) note_run_warning(paste('warning', i, strrep('x', 1000)))
  w <- warning_counts_for_metadata()
  expect_equal(w$count, 20L)
  expect_length(w$first_distinct, 5)
  expect_true(all(nchar(unlist(w$first_distinct)) <= 300))
})


test_that('updates are atomic: no temporary or lock files remain, and a failed update leaves the file as it was', {
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  before <- readLines(run_metadata_path(run_dir))

  expect_error(update_run_metadata(run_dir, function(meta) stop('change failed')), 'change failed')
  expect_identical(readLines(run_metadata_path(run_dir)), before)
  expect_equal(list.files(file.path(run_dir, 'metadata'), all.files = TRUE, no.. = TRUE), 'run_metadata.yaml')

  update_run_metadata(run_dir, function(meta) {
    meta$status <- 'completed'
    meta
  })
  expect_equal(read_run_metadata(run_dir)$status, 'completed')
  expect_equal(list.files(file.path(run_dir, 'metadata'), all.files = TRUE, no.. = TRUE), 'run_metadata.yaml')

  # The in-run wrapper never stops the model
  expect_null(suppressMessages(try_update_run_metadata(tempfile('no_such_run_'), function(meta) meta)))
})


test_that('the lock makes waiting writers take turns and an abandoned lock is removed', {
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  path <- run_metadata_path(run_dir)

  # A held lock is not given to a second writer
  lock <- lock_run_metadata(path)
  expect_true(dir.exists(lock))
  expect_null(lock_run_metadata(path, wait_seconds = 0.3, stale_seconds = 60))
  unlink(lock, recursive = TRUE)

  # A lock left by a killed process (older than stale_seconds) is removed
  dir.create(paste0(path, '.lock'))
  Sys.setFileTime(paste0(path, '.lock'), Sys.time() - 600)
  lock <- lock_run_metadata(path, wait_seconds = 5, stale_seconds = 60)
  expect_false(is.null(lock))
  unlink(lock, recursive = TRUE)
})


test_that('jobs that write at the same time all get their records in', {
  skip_on_os('windows')
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta(), scope = 'setup')
  years <- 2026:2033
  record_array_plan(run_dir, years)

  # Eight processes, each rewriting its own year's record ten times
  done <- parallel::mclapply(years, function(year) {
    for (i in 1:10) {
      update_run_metadata(run_dir, function(meta) {
        meta$year_jobs[[as.character(year)]] <- list(status = 'completed', pass = i)
        meta
      })
    }
    TRUE
  }, mc.cores = 4)
  expect_true(all(unlist(done)))

  meta <- read_run_metadata(run_dir)
  expect_equal(names(meta$year_jobs), as.character(years))
  expect_true(all(vapply(meta$year_jobs, function(job) identical(job$pass, 10L), logical(1))))
  expect_equal(list.files(file.path(run_dir, 'metadata'), all.files = TRUE, no.. = TRUE), 'run_metadata.yaml')
})


test_that('a SLURM array run is completed only if every job completed', {
  run_array <- function(year_outcomes, finalize_status = 'completed') {
    run_dir <- new_run_dir()
    start_run_metadata(run_dir, example_meta(), scope = 'setup')
    record_array_plan(run_dir, as.integer(names(year_outcomes)))
    finish_run_metadata('completed')                       # setup job ends
    for (year in names(year_outcomes)) {
      outcome <- year_outcomes[[year]]
      if (outcome == 'not started') next
      start_array_job(run_dir, 'year', as.integer(year))
      note_equilibrium_solve('baseline', year, converged = TRUE)
      note_equilibrium_solve('policy', year, converged = TRUE)
      if (outcome == 'completed') finish_run_metadata('completed')
      if (outcome == 'failed') finish_run_metadata('failed', error = 'Error: boom')
    }
    if (!is.null(finalize_status)) {
      start_array_job(run_dir, 'finalize')
      finish_run_metadata(finalize_status)
    }
    read_run_metadata(run_dir)
  }

  # Setup ended, year jobs not yet run: the run is not finished
  waiting <- run_array(c('2026' = 'not started', '2027' = 'not started'), finalize_status = NULL)
  expect_equal(waiting$status, 'did not finish')
  expect_equal(waiting$setup_job$status, 'completed')
  expect_equal(waiting$year_jobs$`2026`$status, 'not started')
  expect_equal(waiting$finalize_job$status, 'not started')
  expect_match(waiting$execution, 'slurm array')

  good <- run_array(c('2026' = 'completed', '2027' = 'completed'))
  expect_equal(good$status, 'completed')
  expect_null(good$completion$error)
  expect_equal(good$completion$equilibrium_solves$scenario_years, 4L)
  expect_equal(good$completion$equilibrium_solves$converged, 4L)
  expect_equal(good$year_jobs$`2027`$status, 'completed')
  expect_equal(good$year_jobs$`2027`$equilibrium_solves$scenario_years, 2L)
  expect_equal(good$finalize_job$status, 'completed')

  # A year job that stopped on an error fails the run at once, before any finalize job
  failed_year <- run_array(c('2026' = 'completed', '2027' = 'failed'), finalize_status = NULL)
  expect_equal(failed_year$status, 'failed')
  expect_match(failed_year$completion$error, 'year 2027 job failed: Error: boom')
  expect_equal(failed_year$year_jobs$`2027`$error, 'Error: boom')
  expect_equal(failed_year$year_jobs$`2026`$status, 'completed')

  # A year job that was killed keeps did not finish; a finalize job run anyway reports it
  killed_year <- run_array(c('2026' = 'completed', '2027' = 'killed'), finalize_status = NULL)
  expect_equal(killed_year$status, 'did not finish')
  expect_equal(killed_year$year_jobs$`2027`$status, 'did not finish')
  finalized <- run_array(c('2026' = 'completed', '2027' = 'killed'))
  expect_equal(finalized$status, 'failed')
  expect_match(finalized$completion$error, 'year jobs not completed: 2027 \\(did not finish\\)')
})


test_that('the calibration summary is copied exactly, under descriptive names', {
  params <- example_demand_params()
  summary <- summarise_calibration(params, '202612242200')
  expect_equal(summary$run_id, '202612242200')
  expect_equal(summary$method, 'inversion')
  expect_equal(names(summary$targets), c('center_care_own_price', 'employment_care_cost', 'hours_income'))
  expect_equal(names(summary$achieved), c('center_care_own_price', 'center_care_own_price_hours_measure',
                                          'employment_care_cost', 'hours_income'))
  expect_false(summary$stopping_rule_met)
  expect_equal(summary$employment_model$n_features, 3L)

  # Through the file and back: every number identical to the calibration's
  run_dir <- new_run_dir()
  meta <- example_meta()
  start_run_metadata(run_dir, meta)
  calib <- read_run_metadata(run_dir)$calibration
  expect_identical(calib$beta, params$beta)
  expect_identical(calib$rho, params$rho)
  expect_identical(calib$lambda, params$lambda)
  expect_identical(calib$targets$center_care_own_price, -1)
  expect_identical(calib$targets$employment_care_cost, -0.15)
  expect_identical(calib$targets$hours_income, -0.05)
  expect_identical(calib$achieved$center_care_own_price, params$achieved$center_participation)
  expect_identical(calib$achieved$employment_care_cost, params$achieved$employment_cost)
  expect_identical(calib$achieved$hours_income, params$achieved$hours_income)
  expect_identical(calib$employment_model$scale, params$employment_model$scale)
  expect_equal(calib$employment_model$features, 'pc_male, pc_age, region')

  # From a demand parameter file in an estimation folder
  estimation_dir <- tempfile('estimation_')
  dir.create(estimation_dir)
  expect_null(read_calibration_summary(estimation_dir, 2024))
  yaml::write_yaml(params, file.path(estimation_dir, 'demand_params_2024.yaml'), precision = 15)
  expect_equal(read_calibration_summary(estimation_dir, 2024, 'X')$targets$employment_care_cost, -0.15)

  # A parameter file of the removed fitted-preference method (in older runs) has no method field
  params$calib_method <- NULL
  expect_equal(summarise_calibration(params)$method, 'redesign')
})


test_that('numbers and text survive the file unchanged', {
  values <- list(tiny = 1.5e-20, big = 123456789012, whole = 4, negative = -0.1, third = 1 / 3,
                 int = 7L, flag = TRUE, off = FALSE, missing = NULL,
                 id = '202612242200', hash = '9156144', text = 'a: b # c', word = 'yes')
  back <- yaml::yaml.load(run_metadata_as_yaml(values))
  expect_identical(back[names(values) != 'missing'], values[names(values) != 'missing'])
  expect_true('missing' %in% names(back))
  expect_null(back$missing)
  expect_match(run_metadata_as_yaml(values), 'missing: null')
})


test_that('uncommitted changes to tracked files are detected, by name only', {
  skip_if(Sys.which('git') == '', 'git not available')
  repo <- tempfile('repo_')
  dir.create(repo)
  git <- function(...) system2('git', c('-C', shQuote(repo), ...), stdout = FALSE, stderr = FALSE)
  git('init', '-q')
  writeLines('a <- 1', file.path(repo, 'tracked.R'))
  git('add', 'tracked.R')
  git('-c', 'user.name=test', '-c', 'user.email=test@example.org', 'commit', '-q', '-m', 'first')

  clean <- collect_code_version(repo)
  expect_match(clean$commit, '^[0-9a-f]{40}$')
  expect_false(clean$uncommitted_changes)
  expect_length(clean$modified_files, 0)

  # An untracked file does not make the tree dirty; a changed tracked file does
  writeLines('secret contents', file.path(repo, 'untracked.txt'))
  expect_false(collect_code_version(repo)$uncommitted_changes)
  writeLines('a <- 2  # changed line that must not be recorded', file.path(repo, 'tracked.R'))
  dirty <- collect_code_version(repo)
  expect_true(dirty$uncommitted_changes)
  expect_equal(unlist(dirty$modified_files), 'tracked.R')
  expect_equal(dirty$n_modified_files, 1L)
  expect_false(grepl('changed line', run_metadata_as_yaml(dirty)))

  # A folder that is not a git repository
  plain <- tempfile('plain_')
  dir.create(plain)
  expect_match(collect_code_version(plain)$commit, '^unknown')
})


test_that('no environment variable is dumped into the file', {
  Sys.setenv(ECEC_TEST_API_KEY = 'canary-key-8c1f4e7a92', ECEC_TEST_SECRET_TOKEN = 'canary-token-55d0b3')
  on.exit(Sys.unsetenv(c('ECEC_TEST_API_KEY', 'ECEC_TEST_SECRET_TOKEN')), add = TRUE)

  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  note_run_warning('a warning')
  finish_run_metadata('completed')
  text <- paste(readLines(run_metadata_path(run_dir)), collapse = '\n')

  expect_false(grepl('canary-key-8c1f4e7a92', text, fixed = TRUE))
  expect_false(grepl('canary-token-55d0b3', text, fixed = TRUE))

  # No variable whose name looks like a credential has its value in the file
  env <- Sys.getenv()
  sensitive <- env[grepl('KEY|TOKEN|SECRET|PASSWORD|PASSWD|CREDENTIAL', names(env), ignore.case = TRUE) & nchar(env) >= 8]
  for (value in sensitive) expect_false(grepl(value, text, fixed = TRUE))

  # The only variables read are SLURM's job description and the cluster name;
  # the environment section holds nothing else
  expect_setequal(names(collect_run_environment()),
                  c('slurm_job_id', 'slurm_array_job_id', 'slurm_array_task_id', 'node', 'cpus',
                    'memory_requested_mb', 'partition', 'cluster', 'r_version', 'platform', 'packages'))
  # No e-mail address anywhere
  expect_false(grepl('[A-Za-z0-9._-]+@[A-Za-z0-9-]+\\.[A-Za-z]{2,}', text))
})


test_that('runscript rows are recorded in full and read back with defaults', {
  scenarios <- example_meta()$run$scenarios
  expect_length(scenarios, 2)
  expect_equal(scenarios[[1]]$id, 'baseline')
  expect_false('phase_in_years' %in% names(scenarios[[1]]))   # blank cell left out
  expect_identical(scenarios[[2]]$phase_in_years, 4L)
  expect_equal(scenario_field(scenarios[[2]], 'policy_demand', 'baseline'), 'universal')
  expect_equal(scenario_field(scenarios[[1]], 'policy_cdctc', 'baseline'), 'baseline')
  expect_equal(scenario_field(scenarios[[1]], 'phase_in_years', ''), '')
})


test_that('read_run_record gives one shape for the new file and for the older three files', {
  # New file
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  finish_run_metadata('completed')
  record <- read_run_record(run_dir)
  expect_equal(record$format, 'run_metadata.yaml')
  expect_equal(record$status, 'completed')
  expect_equal(as.character(record$seed_offset), '0')
  expect_equal(as.character(record$calib_sample), '100')
  expect_equal(as.character(record$sim_sample), '1')
  expect_equal(as.character(record$n_draws_per_record), '2')
  expect_false(record$disable_price_wedge)
  expect_equal(record$tax_shell_id, 'R1_census_2024_abc')
  expect_equal(record$scenarios[[1]]$id, 'baseline')
  expect_equal(record$origin$acs, '202612242145')
  # A file without the wedge-by-hours setting (written before the option) is 'off'
  expect_equal(record$wedge_by_hours, 'off')
  meta_scaled <- example_meta()
  meta_scaled$run$settings$price_wedges_by_hours <- describe_wedge_by_hours('scaled')
  scaled_dir <- new_run_dir()
  start_run_metadata(scaled_dir, meta_scaled)
  expect_equal(read_run_record(scaled_dir)$wedge_by_hours, 'scaled')
  expect_equal(read_run_metadata(scaled_dir)$run$settings$price_wedges_by_hours$care_types,
               c('low-priced centers', 'high-priced centers', 'home-based', 'other paid'))
  expect_equal(read_run_metadata(scaled_dir)$run$settings$price_wedges_by_hours$full_time_from_weekly_hours, 20)

  # Older run: run_info.txt, runscript.csv, tax_shells.yaml
  old_dir <- new_run_dir()
  dir.create(file.path(old_dir, 'metadata'))
  writeLines(c(
    'ECEC Simulator Run Metadata', '', 'Command Line Arguments:', '------',
    '   runscript_id : report_runs', '   nsece_interface : NULL', '   acs_interface : NULL',
    '   calibration_interface : 202612242200', '   calib_sample : 100', '   sim_sample : 100',
    '   n_draws_per_record : 1', '   seed_offset : 0', '   disable_price_wedge : FALSE', '',
    'Raw Command Line (if non-interactive):', '------', '  -r report_runs -C 202612242200 -n 1'
  ), file.path(old_dir, 'metadata', 'run_info.txt'))
  writeLines(c('id,policy_demand,wage_floor,years,phase_in_years', 'baseline,baseline,none,2026:2027,'),
             file.path(old_dir, 'metadata', 'runscript.csv'))
  yaml::write_yaml(list(shell_id = 'R1_old', folder = '/x'), file.path(old_dir, 'metadata', 'tax_shells.yaml'))
  old <- read_run_record(old_dir)
  expect_equal(old$format, 'run_info.txt')
  expect_null(old$status)
  expect_equal(old$seed_offset, '0')
  expect_equal(old$n_draws_per_record, '1')
  expect_false(old$disable_price_wedge)
  expect_equal(old$tax_shell_id, 'R1_old')
  expect_equal(old$given$calibration, '202612242200')
  expect_equal(old$wedge_by_hours, 'off')
  expect_null(old$given$acs)
  expect_equal(scenario_field(old$scenarios[[1]], 'policy_demand', 'x'), 'baseline')
  expect_equal(scenario_field(old$scenarios[[1]], 'phase_in_years', 'none'), 'none')

  # A run before n_draws_per_record was a field: taken from its command line
  lines <- readLines(file.path(old_dir, 'metadata', 'run_info.txt'))
  writeLines(sub('-n 1$', '-n 7', lines[!grepl('n_draws_per_record', lines)]),
             file.path(old_dir, 'metadata', 'run_info.txt'))
  expect_equal(read_run_record(old_dir)$n_draws_per_record, '7')

  expect_equal(read_run_record(new_run_dir())$format, 'none')
})


test_that('the chain of inputs is followed back to the runs that made the data', {
  root <- tempfile('root_')
  dir.create(root)
  old_run <- function(id, nsece = 'NULL', acs = 'NULL', calibration = 'NULL') {
    dir.create(file.path(root, id, 'metadata'), recursive = TRUE)
    writeLines(c(paste('   nsece_interface :', nsece), paste('   acs_interface :', acs),
                 paste('   calibration_interface :', calibration)),
               file.path(root, id, 'metadata', 'run_info.txt'))
  }
  old_run('P1')                                  # processed NSECE and ACS itself
  old_run('C1', acs = 'P1')                      # calibrated on P1's data
  old_run('S1', calibration = 'C1')              # simulated with C1's calibration
  old_run('S2', calibration = 'S1')              # copied the calibration from S1

  expect_equal(trace_interface_origin('S2', 'calibration', root), 'C1')
  expect_equal(trace_interface_origin('S2', 'acs', root), 'P1')
  expect_equal(trace_interface_origin('S2', 'nsece', root), 'P1')
  expect_equal(trace_interface_origin('C1', 'calibration', root), 'C1')
  expect_equal(trace_interface_origin('P1', 'acs', root), 'P1')

  # A run with the new file states its origins
  dir.create(file.path(root, 'N1'))
  start_run_metadata(file.path(root, 'N1'), example_meta('N1'))
  expect_equal(trace_interface_origin('N1', 'calibration', root), '202612242200')
  expect_equal(trace_interface_origin('N1', 'acs', root), '202612242145')

  # A run folder that is gone: the last run reached, marked
  expect_match(trace_interface_origin('GONE', 'acs', root), '^GONE \\(origin not recorded\\)$')
  expect_equal(find_run_dir('P1', c(tempfile('other_root_'), root)), file.path(root, 'P1'))
  expect_null(find_run_dir('P1', tempfile('other_root_')))
})


test_that('the price-model fingerprint follows the model file', {
  estimation_dir <- tempfile('estimation_')
  dir.create(file.path(estimation_dir, 'models'), recursive = TRUE)
  empty <- fingerprint_price_models(estimation_dir, 2024)
  expect_null(empty$md5)
  saveRDS(list(a = 1), file.path(estimation_dir, 'models', 'price_qrf_models_2024.rds'))
  writeLines('model,n_obs', file.path(estimation_dir, 'models', 'price_summary.csv'))
  first <- fingerprint_price_models(estimation_dir, 2024)
  expect_equal(first$file, 'price_qrf_models_2024.rds')
  expect_match(first$md5, '^[0-9a-f]{32}$')
  expect_match(first$price_summary_md5, '^[0-9a-f]{32}$')
  saveRDS(list(a = 2), file.path(estimation_dir, 'models', 'price_qrf_models_2024.rds'))
  expect_false(identical(fingerprint_price_models(estimation_dir, 2024)$md5, first$md5))
})


test_that('recording metadata does not touch the random number stream', {
  set.seed(42)
  expected <- runif(3)
  set.seed(42)
  run_dir <- new_run_dir()
  start_run_metadata(run_dir, example_meta())
  note_equilibrium_solve('baseline', 2026, TRUE)
  update_run_metadata(run_dir, function(meta) meta)
  finish_run_metadata('completed')
  expect_identical(runif(3), expected)
})



test_that('the calibration summary carries the reference labor quantity and its rule', {
  est <- file.path(new_run_dir(), 'estimation')
  dir.create(est, recursive = TRUE)
  yaml::write_yaml(example_demand_params(), file.path(est, 'demand_params_2024.yaml'))
  expect_match(read_calibration_summary(est, 2024)$reference_labor, 'none: calibration made before')
  yaml::write_yaml(list(year = 2024L, rule = REFERENCE_LABOR_RULE, labor_demand = list(no_ba = 1.4e9, ba = 6e8),
                        provider_side_labor = list(no_ba = 2e9, ba = 9e8), care_hours_demanded = list(a = 1)),
                   get_reference_labor_path(est, 2024))
  ref <- read_calibration_summary(est, 2024, '202612290000')$reference_labor
  expect_equal(ref$rule, REFERENCE_LABOR_RULE)
  expect_equal(ref$labor_demand$no_ba, 1.4e9)
  expect_equal(ref$provider_side_labor$ba, 9e8)
  expect_null(ref$care_hours_demanded)
})
