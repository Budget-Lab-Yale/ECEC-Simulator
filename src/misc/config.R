#----------------------------------------------------------
# config.R
#
# Functions and operations to configure file paths and
# parse tax law
#----------------------------------------------------------


# Parse command line arguments
parse_args <- function() {

  #----------------------------------------------------------------------------
  # Parses command line arguments for the ECEC Simulator
  #
  # Params: none
  #
  # Returns: (list) Parsed command line arguments
  #----------------------------------------------------------------------------

  args <- commandArgs(trailingOnly = TRUE)

  # Default values
  runscript_id            <- NULL
  nsece_interface         <- NULL
  acs_interface           <- NULL
  calibration_interface   <- NULL
  baseline_interface      <- NULL  # If set, reuse converged baseline results from prior run
  output_root_dir         <- NULL  # If set, replaces roots$output in config/default_paths.yaml
  tax_shells_dir          <- NULL  # If set, replaces the Tax-Shells dependency in config/default_paths.yaml
  calib_sample            <- 100
  sim_sample              <- NULL
  n_draws_per_record      <- 10
  expected_only           <- FALSE # If TRUE, skip the choice draws; outputs linear in choice probabilities only
  seed_offset             <- 0
  solver_workers          <- NULL  # Worker processes for the equilibrium solver (NULL = CPUs of the SLURM allocation)
  price_solver            <- 'newton'  # Equilibrium price solver: 'newton' (default) or 'lbfgsb'
  setup_only              <- FALSE
  acs_only                <- FALSE # If TRUE, stop after NSECE + ACS processing (input to the tax-shell build)
  calib_data_only         <- FALSE # If TRUE, redesigned calibration saves its inner-loop data and stops
  calib_care_target       <- NULL  # Redesign target (a) value (NULL = DEFAULT_CARE_ELASTICITY_TARGET)
  calib_care_measure      <- 'participation'  # Redesign target (a) outcome: participation or hours
  calib_emp_target        <- NULL  # Redesign target (b) value (NULL = DEFAULT_CARE_COST_ELASTICITY_TARGET)
  calib_hours_target      <- NULL  # Redesign target (c) value (NULL = DEFAULT_INCOME_ELASTICITY_TARGET)
  calib_lambda            <- NULL  # Redesign: fix lambda (NULL = estimate)
  calib_start             <- NULL  # Redesign: reference point c(beta, rho, lambda) (NULL = CALIB_DEFAULT_START)
  calib_grid              <- FALSE # Redesign: pick the reference point from a coarse grid
  calib_max_evals         <- NULL  # Redesign: outer-loop evaluations (NULL = 60)
  calib_method            <- 'inversion' # 'inversion' (default): per-family inversion of preferences (care by work state in 1b, employment model fit once); 'redesign': the older fitted-preference calibration
  calib_emp_check         <- FALSE # Inversion: also run the employment-model check (other learners; challengers for features left out)
  calib_emp_features      <- NULL  # Inversion: employment-model feature set (plus, base, stored_wage) or list (NULL = plus)
  calib_emp_reuse         <- NULL  # Inversion: calibration_employment_fit_<year>.rds of an earlier run to reuse
  slurm_phase             <- NULL  # 'setup', 'year', or 'finalize'
  slurm_scratch_dir       <- NULL  # Path to scratch directory for inter-job communication
  slurm_year_index        <- NULL  # 1-based index into years vector
  fiscal_npv              <- FALSE # Requires Tax-Simulator-Full-MTR data
  disable_price_wedge     <- FALSE # If TRUE, set all price wedges to 1.0 (no heterogeneity)
  wedge_by_hours          <- 'scaled' # Price wedges by hours of care: 'scaled' (default) or 'off'
  disable_labor_cost_multipliers <- FALSE # If TRUE, drop employer labor-cost multipliers (LABOR_COST_MULTIPLIERS)
  disable_employment_targeting <- FALSE # If TRUE, skip employment targeting in equilibrium
  allow_old_tax_inputs    <- FALSE # If TRUE, warn (not stop) when tax inputs predate John Iselin's newest income run
  reference_interface     <- NULL  # If set, produce regression delta CSVs vs this prior run
  calib_target1_name      <- 'part_cost'  # First calibration target elasticity
  calib_target1_value     <- NULL         # Value (NULL = use default from constants.R)
  calib_target2_name      <- 'hours_income'  # Second calibration target elasticity
  calib_target2_value     <- NULL         # Value (NULL = use default -0.05)
  nsece_year              <- DEFAULT_NSECE_YEAR  # NSECE survey year; sets the paired ACS base year

  consume_arg <- function(flag_name) {

    #--------------------------------------------------------------------------
    # Consumes the next argument value and advances the index.
    #
    # Params:
    #   - flag_name (chr): Name of the flag (for error messages)
    #
    # Returns: (chr) The consumed argument value
    #--------------------------------------------------------------------------

    if (i + 1 > length(args)) {
      stop(paste('Error:', flag_name, 'requires a value'))
    }
    val <- args[i + 1]
    i <<- i + 2
    val
  }

  # Parse arguments
  i <- 1
  while (i <= length(args)) {
    arg <- args[i]

    if (arg == '--runscript' || arg == '-r') {
      runscript_id <- consume_arg('--runscript')
    } else if (arg == '--nsece-interface' || arg == '-N') {
      nsece_interface <- consume_arg('--nsece-interface')
    } else if (arg == '--acs-interface' || arg == '-A') {
      acs_interface <- consume_arg('--acs-interface')
    } else if (arg == '--calibration-interface' || arg == '-C') {
      calibration_interface <- consume_arg('--calibration-interface')
    } else if (arg == '--baseline-interface' || arg == '-b') {
      baseline_interface <- consume_arg('--baseline-interface')
    } else if (arg == '--base-year-interface' || arg == '-B') {
      consume_arg('--base-year-interface')  # Deprecated: consume and discard
      cat('Warning: --base-year-interface is deprecated and will be ignored.\n')
      cat('         Base year data is now read directly from estimation output.\n')
      cat('         Use --calibration-interface (-C) instead to reuse all estimation data.\n')
    } else if (arg %in% c('--use-cached-etrs', '-c', '--use-cached-donors', '-d')) {
      stop('Error: ', arg, ' was removed with the tax donor match. Taxes now come from the tax-shell folder ',
           '(Tax-Shells in config/default_paths.yaml, or --tax-shells-dir). Drop the flag and rerun.')
    } else if (arg == '--output-root') {
      output_root_dir <- consume_arg('--output-root')
    } else if (arg == '--tax-shells-dir') {
      tax_shells_dir <- consume_arg('--tax-shells-dir')
    } else if (arg == '--calib-sample' || arg == '-a') {
      calib_sample <- as.integer(consume_arg('--calib-sample'))
      if (is.na(calib_sample) || calib_sample < 1 || calib_sample > 100) {
        stop('Error: --calib-sample must be an integer between 1 and 100')
      }
    } else if (arg == '--sim-sample') {
      sim_sample <- as.integer(consume_arg('--sim-sample'))
      if (is.na(sim_sample) || sim_sample < 1 || sim_sample > 100) {
        stop('Error: --sim-sample must be an integer between 1 and 100')
      }
    } else if (arg == '--setup-only') {
      setup_only <- TRUE
      i <- i + 1
    } else if (arg == '--calib-care-target') {
      calib_care_target <- as.numeric(consume_arg('--calib-care-target'))
      if (is.na(calib_care_target) || calib_care_target == 0) stop('Error: --calib-care-target must be a nonzero number')
    } else if (arg == '--calib-care-measure') {
      calib_care_measure <- consume_arg('--calib-care-measure')
      if (!calib_care_measure %in% c('participation', 'hours')) stop('Error: --calib-care-measure must be participation or hours')
    } else if (arg == '--calib-emp-target') {
      calib_emp_target <- as.numeric(consume_arg('--calib-emp-target'))
      if (is.na(calib_emp_target) || calib_emp_target == 0) stop('Error: --calib-emp-target must be a nonzero number')
    } else if (arg == '--calib-hours-target') {
      calib_hours_target <- as.numeric(consume_arg('--calib-hours-target'))
      if (is.na(calib_hours_target) || calib_hours_target == 0) stop('Error: --calib-hours-target must be a nonzero number')
    } else if (arg == '--calib-lambda') {
      calib_lambda <- as.numeric(consume_arg('--calib-lambda'))
      if (is.na(calib_lambda) || calib_lambda <= 0 || calib_lambda > 1) stop('Error: --calib-lambda must be in (0, 1]')
    } else if (arg == '--calib-start') {
      calib_start <- as.numeric(strsplit(consume_arg('--calib-start'), ',')[[1]])
      if (length(calib_start) != 3 || anyNA(calib_start)) stop('Error: --calib-start must be beta,rho,lambda')
      names(calib_start) <- c('beta', 'rho', 'lambda')
    } else if (arg == '--calib-grid') {
      calib_grid <- TRUE
      i <- i + 1
    } else if (arg == '--calib-max-evals') {
      calib_max_evals <- as.integer(consume_arg('--calib-max-evals'))
      if (is.na(calib_max_evals) || calib_max_evals < 1) stop('Error: --calib-max-evals must be a positive integer')
    } else if (arg == '--calib-method') {
      calib_method <- consume_arg('--calib-method')
      if (!calib_method %in% c('redesign', 'inversion')) stop('Error: --calib-method must be redesign or inversion')
    } else if (arg == '--calib-emp-features') {
      calib_emp_features <- trimws(strsplit(consume_arg('--calib-emp-features'), ',')[[1]])
      if (length(calib_emp_features) == 0 || any(calib_emp_features == '')) stop('Error: --calib-emp-features needs a comma-separated list of feature names')
    } else if (arg == '--calib-emp-reuse') {
      calib_emp_reuse <- consume_arg('--calib-emp-reuse')
    } else if (arg == '--calib-emp-check') {
      calib_emp_check <- TRUE
      i <- i + 1
    } else if (arg == '--calib-data-only') {
      calib_data_only <- TRUE
      i <- i + 1
    } else if (arg == '--acs-only') {
      acs_only <- TRUE
      i <- i + 1
    } else if (arg == '--n-draws-per-record' || arg == '-n') {
      n_draws_per_record <- as.integer(consume_arg('--n-draws-per-record'))
      if (is.na(n_draws_per_record) || n_draws_per_record < 1) {
        stop('Error: --n-draws-per-record must be a positive integer')
      }
    } else if (arg == '--expected-only') {
      expected_only <- TRUE
      i <- i + 1
    } else if (arg == '--seed' || arg == '-s') {
      seed_offset <- as.integer(consume_arg('--seed'))
    } else if (arg == '--price-solver') {
      price_solver <- consume_arg('--price-solver')
      if (!price_solver %in% c('lbfgsb', 'newton')) {
        stop('Error: --price-solver must be newton (default) or lbfgsb')
      }
    } else if (arg == '--solver-workers') {
      solver_workers <- as.integer(consume_arg('--solver-workers'))
      if (is.na(solver_workers) || solver_workers < 1) {
        stop('Error: --solver-workers must be a positive integer (1 = solve in the main process)')
      }
      if (is.na(seed_offset)) {
        stop('Error: --seed must be an integer')
      }
    } else if (arg == '--slurm-phase') {
      slurm_phase <- consume_arg('--slurm-phase')
      valid_phases <- c('setup', 'year', 'finalize')
      if (!(slurm_phase %in% valid_phases)) {
        stop(paste('Error: --slurm-phase must be one of:', paste(valid_phases, collapse = ', ')))
      }
    } else if (arg == '--slurm-scratch') {
      slurm_scratch_dir <- consume_arg('--slurm-scratch')
    } else if (arg == '--slurm-year-index') {
      slurm_year_index <- as.integer(consume_arg('--slurm-year-index'))
      if (is.na(slurm_year_index) || slurm_year_index < 1) {
        stop('Error: --slurm-year-index must be a positive integer')
      }
    } else if (arg == '--fiscal-npv' || arg == '-f') {
      fiscal_npv <- TRUE
      i <- i + 1
    } else if (arg == '--per-type-calibration') {
      stop('--per-type-calibration has been removed. Calibration is pooled across parent unit types.')
    } else if (arg == '--calib-target1-name') {
      calib_target1_name <- consume_arg('--calib-target1-name')
      valid_names <- c('part_wage', 'part_cost', 'paid_cost', 'hours_income')
      if (!(calib_target1_name %in% valid_names)) {
        stop(paste('Error: --calib-target1-name must be one of:', paste(valid_names, collapse = ', ')))
      }
    } else if (arg == '--calib-target1-value') {
      calib_target1_value <- as.numeric(consume_arg('--calib-target1-value'))
      if (is.na(calib_target1_value)) {
        stop('Error: --calib-target1-value must be a number')
      }
    } else if (arg == '--calib-target2-name') {
      calib_target2_name <- consume_arg('--calib-target2-name')
      valid_names <- c('part_wage', 'part_cost', 'paid_cost', 'hours_income')
      if (!(calib_target2_name %in% valid_names)) {
        stop(paste('Error: --calib-target2-name must be one of:', paste(valid_names, collapse = ', ')))
      }
    } else if (arg == '--calib-target2-value') {
      calib_target2_value <- as.numeric(consume_arg('--calib-target2-value'))
      if (is.na(calib_target2_value)) {
        stop('Error: --calib-target2-value must be a number')
      }
    } else if (arg == '--nsece-year') {
      nsece_year <- as.integer(consume_arg('--nsece-year'))
      if (is.na(nsece_year) || !(as.character(nsece_year) %in% names(NSECE_ACS_YEAR_PAIRS))) {
        stop(paste('Error: --nsece-year must be one of:', paste(names(NSECE_ACS_YEAR_PAIRS), collapse = ', ')))
      }
    } else if (arg == '--nsece-2024-options') {
      # Removed 2026-12-07 (Anna): weights, supply options deleted; hours,
      # calendar_forest retired earlier
      stop('Error: --nsece-2024-options was removed on 2026-12-07. The 2024 NSECE runs with its survey ',
           'weights and workforce-file staffing. Drop the flag and rerun.')
    } else if (arg == '--reference' || arg == '-R') {
      reference_interface <- consume_arg('--reference')
    } else if (arg == '--no-price-wedge') {
      disable_price_wedge <- TRUE
      i <- i + 1
    } else if (arg == '--wedge-by-hours') {
      wedge_by_hours <- consume_arg('--wedge-by-hours')
      if (!wedge_by_hours %in% c('off', 'scaled')) {
        stop('Error: --wedge-by-hours must be scaled (default) or off')
      }
    } else if (arg %in% c('--no-labor-cost-multipliers', '--no-stanford-multipliers')) {
      disable_labor_cost_multipliers <- TRUE
      i <- i + 1
    } else if (arg == '--allow-old-tax-inputs') {
      allow_old_tax_inputs <- TRUE
      i <- i + 1
    } else if (arg == '--no-employment-targeting') {
      disable_employment_targeting <- TRUE
      i <- i + 1
    } else if (arg == '--help' || arg == '-h') {
      print_usage()
      quit(status = 0)
    } else {
      stop(paste('Error: Unknown argument:', arg))
    }
  }

  # Validate required arguments
  if (is.null(runscript_id)) {
    cat('Error: runscript_id is required\n')
    print_usage()
    quit(status = 1)
  }

  # Expected-only results hold choice probabilities, not draws, so they cannot
  # feed (or be fed by) a reused draw-based baseline
  if (expected_only && !is.null(baseline_interface)) {
    stop('Error: --expected-only cannot be combined with --baseline-interface (-b). ',
         'Drop -b to solve the baseline in expected-only mode, or drop --expected-only.')
  }

  # Simulate the whole calibration sample unless a smaller one was requested.
  if (is.null(sim_sample)) sim_sample <- calib_sample
  if (sim_sample > calib_sample) {
    stop(paste0('Error: --sim-sample (', sim_sample, ') must be <= --calib-sample (', calib_sample, ')'))
  }

  return(list(
    runscript_id            = runscript_id,
    nsece_interface         = nsece_interface,
    acs_interface           = acs_interface,
    calibration_interface   = calibration_interface,
    baseline_interface      = baseline_interface,
    output_root_dir         = output_root_dir,
    tax_shells_dir          = tax_shells_dir,
    calib_sample            = calib_sample,
    sim_sample              = sim_sample,
    n_draws_per_record      = n_draws_per_record,
    expected_only           = expected_only,
    seed_offset             = seed_offset,
    solver_workers          = solver_workers,
    price_solver            = price_solver,
    setup_only              = setup_only,
    acs_only                = acs_only,
    calib_data_only         = calib_data_only,
    calib_care_target       = calib_care_target,
    calib_care_measure      = calib_care_measure,
    calib_emp_target        = calib_emp_target,
    calib_hours_target      = calib_hours_target,
    calib_lambda            = calib_lambda,
    calib_start             = calib_start,
    calib_grid              = calib_grid,
    calib_max_evals         = calib_max_evals,
    calib_method            = calib_method,
    calib_emp_check         = calib_emp_check,
    calib_emp_features      = calib_emp_features,
    calib_emp_reuse         = calib_emp_reuse,
    slurm_phase             = slurm_phase,
    slurm_scratch_dir       = slurm_scratch_dir,
    slurm_year_index        = slurm_year_index,
    fiscal_npv              = fiscal_npv,
    disable_price_wedge     = disable_price_wedge,
    wedge_by_hours          = wedge_by_hours,
    disable_labor_cost_multipliers = disable_labor_cost_multipliers,
    disable_employment_targeting = disable_employment_targeting,
    allow_old_tax_inputs    = allow_old_tax_inputs,
    reference_interface     = reference_interface,
    calib_target1_name      = calib_target1_name,
    calib_target1_value     = calib_target1_value,
    calib_target2_name      = calib_target2_name,
    calib_target2_value     = calib_target2_value,
    nsece_year              = nsece_year
  ))
}



print_usage <- function() {

  #----------------------------------------------------------------------------
  # Prints usage information for the ECEC Simulator.
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  cat('Usage: Rscript src/main.R --runscript <runscript_id> [OPTIONS]\n')
  cat('\n')
  cat('Arguments:\n')
  cat('  --runscript, -r             ID of the runscript to use (e.g., test)\n')
  cat('  --nsece-interface, -N       Timestamp of NSECE estimation interface to reuse (optional)\n')
  cat('                              Reuses NSECE household data, supply params, and price models\n')
  cat('  --acs-interface, -A         Timestamp of ACS data interface to reuse (optional)\n')
  cat('                              Reuses ACS data only (households, enrollment, imputations)\n')
  cat('                              Calibration will run fresh. If -N not specified, loads NSECE too\n')
  cat('  --calibration-interface, -C Timestamp of calibration interface to reuse (optional)\n')
  cat('                              Reuses ACS data + calibration data + demand params\n')
  cat('                              Implies -A (no ACS processing). If -N not specified, loads NSECE too\n')
  cat('  --baseline-interface, -b    Timestamp of a prior run whose converged BASELINE results\n')
  cat('                              should be reused (skips the baseline equilibrium solve).\n')
  cat('                              Requires identical baseline policies, samples, seed, and\n')
  cat('                              draws per record; typically combined with -C <same run>.\n')
  cat('                              Prior run must cover all years in the current runscript\n')
  cat('  --base-year-interface, -B   [Deprecated] Now ignored - base year data read from estimation\n')
  cat('                              Use --calibration-interface (-C) instead\n')
  cat('  --output-root <path>        Folder for run outputs (default: roots$output in\n')
  cat('                              config/default_paths.yaml). -N, -A, -C, -b, -R look here too\n')
  cat('  --tax-shells-dir <path>     Folder of precalculated taxes, with 2019/ and 2024/ subfolders\n')
  cat('                              (default: Tax-Shells in config/default_paths.yaml)\n')
  cat('  --calib-sample, -a          Percentage of ACS sample for calibration (1-100, default: 100)\n')
  cat('                              Below 100, use earnings from the tax shells\' ACS interface\n')
  cat('  --sim-sample                Percentage of ACS sample for simulation (default: --calib-sample)\n')
  cat('                              Must be <= --calib-sample. Sub-samples from calibration data\n')
  cat('  --setup-only                Run processing + calibration only, skip simulation\n')
  cat('                              Useful for verifying setup before launching simulation jobs\n')
  cat('  --acs-only                  Run NSECE + ACS processing only (input to src/tax_shells/)\n')
  cat('  --calib-data-only           Calibration saves its inner-loop data and stops (diagnostics)\n')
  cat('  --calib-care-target <x>     Target (a), center own-price elasticity (default -1.0; both methods)\n')
  cat('  --calib-care-measure <m>    Target (a) outcome: participation (default) or hours\n')
  cat('  --calib-emp-target <x>      Redesign target (b), employment w.r.t. care cost (default -0.15)\n')
  cat('  --calib-hours-target <x>    Redesign target (c), hours w.r.t. income (default -0.05)\n')
  cat('  --calib-lambda <x>          Redesign: fix the nest parameter lambda in (0, 1]\n')
  cat('  --calib-start <b,r,l>       Redesign: reference point beta,rho,lambda (default: CALIB_DEFAULT_START)\n')
  cat('  --calib-grid                Redesign: pick the reference point from a coarse grid instead\n')
  cat('  --calib-max-evals <n>       Redesign: outer-loop evaluations (default 60)\n')
  cat('  --calib-method <m>          inversion (default) or redesign. inversion: ACS processing adds care\n')
  cat('                              probabilities with the caregiver in each work state; calibration fits an\n')
  cat('                              employment model once and inverts every family\'s preferences. redesign:\n')
  cat('                              the older fitted-preference calibration (kept until a later cleanup).\n')
  cat('                              Give the same value to the processing run and the calibration run\n')
  cat('  --calib-emp-features <f>    Inversion: employment-model features: a named set (plus, the default: 16\n')
  cat('                              features = base + region, household size, other household income; base:\n')
  cat('                              13 features with the predicted wage; stored_wage: the first build\'s list)\n')
  cat('                              or a comma-separated list of feature names\n')
  cat('  --calib-emp-reuse <file>    Inversion: read the employment model from an earlier run\'s\n')
  cat('                              calibration_employment_fit_<year>.rds instead of fitting it again (runs\n')
  cat('                              that differ only in the elasticity targets)\n')
  cat('  --calib-emp-check           Inversion: also compare the employment model with a multinomial logit\n')
  cat('                              and a random forest, and test adding any of region, household size,\n')
  cat('                              other household income that --calib-emp-features left out (none with\n')
  cat('                              the default 16 features); saved with the calibration diagnostics\n')
  cat('  --n-draws-per-record, -n    Number of Monte Carlo epsilon draws per record (default: 10)\n')
  cat('                              Higher values reduce simulation noise but increase runtime\n')
  cat('  --expected-only             Skip the Monte Carlo choice draws: outputs linear in choice\n')
  cat('                              probabilities (allocation, employment, budget effects, mechanical\n')
  cat('                              effect, expected child earnings) are computed exactly; poverty,\n')
  cat('                              distributional tables and switch counts are not produced\n')
  cat('                              (see README). Not combinable with -b. Ignores -n\n')
  cat('  --solver-workers <n>        Worker processes that evaluate demand for the equilibrium solver\n')
  cat('                              (default: the CPUs of the SLURM allocation; 1 = main process only).\n')
  cat('                              Results do not depend on it beyond floating-point rounding\n')
  cat('  --price-solver <name>       Equilibrium price solver: newton (default; Newton steps with\n')
  cat('                              Broyden updates on the three sector gaps) or lbfgsb (the earlier\n')
  cat('                              solver; several times more demand evaluations). Prices from the\n')
  cat('                              two agree to about 1e-4 $/hour\n')
  cat('  --seed, -s                  Seed offset for Gumbel epsilon draws (default: 0)\n')
  cat('                              Different values produce different random draws for variance testing\n')
  cat('  --slurm-phase <phase>       SLURM job array phase: setup, year, or finalize\n')
  cat('                              setup: processing + calibration + save context to scratch\n')
  cat('                              year: run one year (use with --slurm-year-index)\n')
  cat('                              finalize: combine year results and write output\n')
  cat('  --slurm-scratch <path>      Path to scratch directory for inter-job communication\n')
  cat('                              Required when --slurm-phase is specified\n')
  cat('  --slurm-year-index <N>      1-based index into years vector (maps to SLURM_ARRAY_TASK_ID)\n')
  cat('                              Required when --slurm-phase is year\n')
  cat('  --fiscal-npv, -f            Enable fiscal NPV and child earnings calculations\n')
  cat('                              Requires Tax-Simulator-Full-MTR data (tax_units files)\n')
  cat('  --calib-target1-name <name> First calibration target elasticity (default: part_cost)\n')
  cat('                              Valid: part_wage, part_cost, paid_cost, hours_income\n')
  cat('  --calib-target1-value <val> Value for first target (default: from constants.R)\n')
  cat('  --calib-target2-name <name> Second calibration target elasticity (default: hours_income)\n')
  cat('                              Valid: part_wage, part_cost, paid_cost, hours_income\n')
  cat('  --calib-target2-value <val> Value for second target (default: -0.05 for hours_income)\n')
  cat('  --nsece-year <year>         NSECE survey year to calibrate on (default: 2019)\n')
  cat('                              2019 pairs with the 2019 ACS; 2024 pairs with the 2024 ACS.\n')
  cat('                              The ACS year is the model base year (dollars, growth, taxes).\n')
  cat('                              Pass the same value when reusing a run with -N, -A, or -C\n')
  cat('  --reference, -R             Timestamp of a prior run to compare against (regression deltas)\n')
  cat('                              Produces regression.csv per common scenario in totals/\n')
  cat('  --no-price-wedge            Disable price wedge heterogeneity (set all wedges to 1.0)\n')
  cat('                              Useful for testing or isolating price heterogeneity effects\n')
  cat('  --wedge-by-hours <mode>     Price wedges for part-time (under 20 hours a week) and full-time\n')
  cat('                              care, per family and paid care type. scaled (default): the family\'s\n')
  cat('                              wedge times the care type\'s factor for the hours. off: one wedge at\n')
  cat('                              any hours. Calibration and simulation must use the same value\n')
  cat('  --no-labor-cost-multipliers Drop employer labor-cost multipliers (alias: --no-stanford-multipliers;\n')
  cat('                              on by default: 1.183 private centers, 1.471 public-school centers,\n')
  cat('                              1.096 home-based helpers, 0.80 home-based owner earnings discount)\n')
  cat('  --no-employment-targeting   Disable employment targeting in equilibrium solver\n')
  cat('                              Skips solving for employment-shift deltas\n')
  cat('  --allow-old-tax-inputs      Run with tax shells and crosswalks older than John Iselin\'s\n')
  cat('                              newest income run (warns instead of stopping)\n')
  cat('  --help, -h                  Show this help message\n')
  cat('\n')
  cat('Examples:\n')
  cat('  Rscript src/main.R --runscript test\n')
  cat('  Rscript src/main.R -r test -C 202509091920                  # Reuse all (NSECE + ACS + calibration)\n')
  cat('  Rscript src/main.R -r test -A 202509091920                  # Reuse ACS, run fresh calibration\n')
  cat('  Rscript src/main.R -r test -N 202509091920                  # Reuse NSECE only, run fresh ACS+calibration\n')
  cat('  Rscript src/main.R -r test -N 202509091920 -A 202509091920  # Reuse NSECE+ACS, run fresh calibration\n')
  cat('  Rscript src/main.R -r test -N 202509091920 -C 202509091920  # Reuse all with explicit NSECE\n')
  cat('  Rscript src/main.R -r test -C 202509091920 -b 202509091920  # Also reuse converged baseline\n')
  cat('  Rscript src/main.R -r test -A 202509091920 --sim-sample 1  # Quick test on a 100% ACS interface\n')
  cat('  Rscript src/main.R -r test --sim-sample 10  # 100% calibration, 10% simulation\n')
  cat('  Rscript src/main.R -r test --setup-only  # Run processing + calibration only\n')
  cat('  Rscript src/main.R -r test --slurm-phase setup --slurm-scratch slurm/scratch/test\n')
  cat('  Rscript src/main.R -r test --slurm-phase year --slurm-scratch slurm/scratch/test --slurm-year-index 1\n')
  cat('  Rscript src/main.R -r test --slurm-phase finalize --slurm-scratch slurm/scratch/test\n')
  cat('  Rscript src/main.R -r test -f  # Enable fiscal NPV calculations\n')
  cat('  Rscript src/main.R -r test -C 202509091920 --expected-only  # Expected values, no draws\n')
  cat('  Rscript src/main.R -r test --calib-target1-name part_cost --calib-target1-value -0.15\n')
  cat('  Rscript src/main.R -r test --calib-target1-name paid_cost --calib-target2-name hours_income\n')
}



resolve_interface_hierarchy <- function(nsece_interface, acs_interface, calibration_interface) {

  #----------------------------------------------------------------------------
  # Resolves the interface hierarchy to determine effective interfaces.
  #
  # Interface hierarchy (each level implies the previous):
  #   calibration_interface > acs_interface > nsece_interface
  #
  # This means:
  #   - If calibration_interface is set, it provides NSECE, ACS, and calibration data
  #   - If acs_interface is set, it provides NSECE and ACS data
  #   - If nsece_interface is set, it provides only NSECE data
  #
  # Params:
  #   - nsece_interface (chr): Explicit NSECE interface timestamp (or NULL)
  #   - acs_interface (chr): Explicit ACS interface timestamp (or NULL)
  #   - calibration_interface (chr): Explicit calibration interface timestamp (or NULL)
  #
  # Returns:
  #   list with:
  #     - nsece (chr or NULL): Effective NSECE interface
  #     - acs (chr or NULL): Effective ACS interface
  #     - calibration (chr or NULL): Effective calibration interface
  #----------------------------------------------------------------------------

  list(
    nsece = nsece_interface %||% calibration_interface %||% acs_interface,
    acs = calibration_interface %||% acs_interface,
    calibration = calibration_interface

)
}



get_dependency_paths <- function() {

  #----------------------------------------------------------------------------
  # Full path of every data dependency in config/default_paths.yaml. The
  # --tax-shells-dir override, if any, is stored in default_paths so that
  # SLURM year jobs (which restore default_paths) read the same folder.
  #
  # Params: none (uses default_paths)
  #
  # Returns: (list) Named list of paths
  #----------------------------------------------------------------------------

  paths <- default_paths$dependencies %>%
    map(.f = ~ file.path(default_paths$roots$input, .x))
  if (!is.null(default_paths$tax_shells_dir)) {
    paths$`Tax-Shells` <- default_paths$tax_shells_dir
  }
  paths
}



get_estimation_info <- function() {

  #----------------------------------------------------------------------------
  # Creates configuration info for estimation data preparation
  #
  # Params: none
  #
  # Returns: (list) Paths and options for estimation data preparation
  #----------------------------------------------------------------------------

  estimation_info <- list()

  # Create data dependency paths
  estimation_info$paths = get_dependency_paths()

  # Create estimation output paths
  estimation_info$paths$output = file.path(output_root, 'estimation')
  estimation_info$paths$data   = file.path(estimation_info$paths$output, 'data')
  estimation_info$paths$models = file.path(estimation_info$paths$output, 'models')
  estimation_info$paths$supply = file.path(estimation_info$paths$output, 'supply')

  dir.create(estimation_info$paths$output, recursive = T, showWarnings = F)
  dir.create(estimation_info$paths$data, showWarnings = F)
  dir.create(estimation_info$paths$models, showWarnings = F)
  dir.create(estimation_info$paths$supply, showWarnings = F)

  return(estimation_info)
}



get_scenario_info <- function(scenario_id) {

  #----------------------------------------------------------------------------
  # Parses runscript info for given scenario ID into list format.
  # All scenarios (including baseline) are now loaded from runscript.
  #
  # Params:
  #   - scenario_id (chr): Scenario ID from runscript
  #
  # Returns: (list) Runscript elements for specified scenario
  #----------------------------------------------------------------------------

  # Get scenario info from runscript
  scenario_info <- runscript %>%
    filter(id == scenario_id) %>%
    unlist() %>%
    as.list()

  # Parse years
  years <- scenario_info$years %>%
    str_split_1(':') %>%
    as.integer()
  scenario_info$years = years[1]:years[2]

  # Create data dependency paths
  scenario_info$paths = get_dependency_paths()

  # Create output paths (under simulation/ subdirectory)
  scenario_info$paths$output = file.path(output_root, 'simulation', scenario_id)
  dir.create(scenario_info$paths$output, recursive = T, showWarnings = F)
  dir.create(file.path(scenario_info$paths$output, 'data'), showWarnings = F)
  dir.create(file.path(scenario_info$paths$output, 'models'), showWarnings = F)
  dir.create(file.path(scenario_info$paths$output, 'supply'), showWarnings = F)
  dir.create(file.path(scenario_info$paths$output, 'totals'), showWarnings = F)
  dir.create(file.path(scenario_info$paths$output, 'totals', 'levels'), showWarnings = F)

  # Create deltas folder for non-baseline scenarios
  if (scenario_id != 'baseline') {
    dir.create(file.path(scenario_info$paths$output, 'totals', 'deltas'), showWarnings = F)
  }

  # Equilibrium solver functions
  scenario_info$equilibrium = list(
    policy_demand = scenario_info$policy_demand,
    policy_supply = scenario_info$policy_supply
  )

  # Tax credit policies (optional runscript columns; blank = current law)
  for (column in c('policy_ctc', 'policy_eitc', 'policy_cdctc', 'policy_tax')) {
    name <- scenario_info[[column]]
    if (is.null(name) || is.na(name) || name == '') scenario_info[[column]] <- 'baseline'
  }

  # Load wage floor configuration
  wage_floor_name <- scenario_info$wage_floor
  if (is.null(wage_floor_name) || is.na(wage_floor_name) || wage_floor_name == '') {
    stop('wage_floor is required in runscript. Use "none" for no wage floor policy.')
  }
  wf_config_path <- file.path('./config/wage_floor', paste0(wage_floor_name, '.yaml'))
  if (!file.exists(wf_config_path)) {
    stop(paste0('Wage floor config file not found: ', wf_config_path))
  }
  wf_config <- read_yaml(wf_config_path)
  if (!isTRUE(wf_config$enabled)) {
    scenario_info$wage_floor_config <- list(enabled = FALSE)
  } else {
    scenario_info$wage_floor_config <- list(
      enabled   = TRUE,
      floor     = c(wf_config$floor$no_ba, wf_config$floor$ba_plus),
      base_year = wf_config$base_year
    )
  }

  # Load employer subsidy configuration (defaults to 'none' if not specified)
  employer_subsidy_name <- scenario_info$employer_subsidy
  if (is.null(employer_subsidy_name) || is.na(employer_subsidy_name) ||
      employer_subsidy_name == '') {
    employer_subsidy_name <- 'none'
  }
  es_config_path <- file.path('./config/employer_subsidy', paste0(employer_subsidy_name, '.yaml'))
  if (!file.exists(es_config_path)) {
    stop(paste0('Employer subsidy config file not found: ', es_config_path))
  }
  es_config <- read_yaml(es_config_path)
  if (!isTRUE(es_config$enabled)) {
    scenario_info$employer_subsidy_config <- list(enabled = FALSE)
  } else {
    es_subsidy_type <- es_config$type %||% 'dollar'
    if (es_subsidy_type == 'percentage') {
      scenario_info$employer_subsidy_config <- list(
        enabled         = TRUE,
        type            = 'percentage',
        rate            = es_config$rate,
        covered_sectors = es_config$covered_sectors
      )
    } else {
      # Dollar subsidy must name its dollar year -- 3b, 3c, slurm.R grow it by
      # hourly wages from base_year to each simulation year. Old silent default
      # (2019) misreads a subsidy written in 2024 dollars on 2024 data
      # (Anna, 2026-12-08)
      if (is.null(es_config$base_year) || !is.numeric(es_config$base_year) ||
          length(es_config$base_year) != 1) {
        stop('Employer subsidy ', es_config_path, ' is a dollar subsidy with no base_year. ',
             'Add base_year: <year> (the year its dollar amounts are in), for example base_year: 2024.')
      }
      scenario_info$employer_subsidy_config <- list(
        enabled         = TRUE,
        type            = 'dollar',
        subsidy         = c(es_config$subsidy$no_ba, es_config$subsidy$ba_plus),
        base_year       = es_config$base_year,
        covered_sectors = es_config$covered_sectors
      )
    }
  }

  # Parse phase_in_years for transition/take-up modeling
  # If specified, linearly interpolate from baseline to full policy over N years
  # e.g., phase_in_years = 4 means 25%, 50%, 75%, 100% in years 1-4
  if (!is.null(scenario_info$phase_in_years) &&
      !is.na(scenario_info$phase_in_years) &&
      scenario_info$phase_in_years != '') {
    n_phase_in <- as.integer(scenario_info$phase_in_years)
    n_years <- length(scenario_info$years)

    # Build phase-in sequence: ramp up over n_phase_in years, then stay at 1
    phase_in_seq <- pmin(seq_len(n_years) / n_phase_in, 1)
    scenario_info$phase_in <- phase_in_seq
  } else {
    # Default: immediate full implementation (a_t = 1 for all years)
    scenario_info$phase_in <- rep(1, length(scenario_info$years))
  }

  return(scenario_info)
}


save_run_metadata <- function() {

  #----------------------------------------------------------------------------
  # Writes the run's metadata file, metadata/run_metadata.yaml, at the start
  # of the run: code version, what the run does, its settings, the chain of
  # inputs, where it runs, and status 'did not finish'. The end of the run
  # updates the status (finish_run_metadata()); main.R adds the calibration
  # summary and price-model fingerprint once the estimation folder is filled
  # (record_estimation_in_metadata()). See src/shared_functions/run_metadata.R.
  #
  # Params: none (uses global variables)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  global <- function(name, default = NULL) {
    #--------------------------------------------------------------------------
    # Value of a global variable, or a default when it is absent or NULL.
    #
    # Params:
    #   - name (chr): Variable name to look up
    #   - default (any): Default value
    #
    # Returns: (any) Variable value or default
    #--------------------------------------------------------------------------
    value <- get0(name, envir = globalenv(), ifnotfound = NULL)
    if (is.null(value)) default else value
  }

  roots <- unique(c(default_paths$roots$output, default_paths$shared_output))
  interfaces <- resolve_interface_hierarchy(nsece_interface, acs_interface, calibration_interface)
  acs_only_run   <- isTRUE(global('acs_only', FALSE))
  setup_only_run <- isTRUE(global('setup_only', FALSE))
  in_array <- !is.null(slurm_phase)

  # What each stage of the run does
  stage <- function(source, skipped = NULL) {
    if (!is.null(skipped)) return(skipped)
    if (is.null(source)) 'ran in this run' else paste('copied from run', source)
  }
  stages <- list(
    nsece_processing = stage(interfaces$nsece),
    acs_processing   = stage(interfaces$acs),
    calibration      = stage(interfaces$calibration, if (acs_only_run) 'not run (--acs-only)'),
    simulation       = if (acs_only_run) 'not run (--acs-only)' else if (setup_only_run) 'not run (--setup-only)'
                       else 'ran in this run'
  )
  run_type <- if (acs_only_run) 'processing' else if (setup_only_run) 'calibration' else 'simulation'

  # Calibration options apply where this run processes ACS data or calibrates
  # (the method also shapes ACS processing); a run that copies a calibration
  # carries that calibration's summary instead
  calibrates <- is.null(interfaces$calibration) && !acs_only_run
  calibration_options <- if (calibrates || is.null(interfaces$acs)) {
    targets <- build_calibration_targets(
      care_target  = global('calib_care_target'),
      care_measure = global('calib_care_measure', 'participation'),
      emp_target   = global('calib_emp_target'),
      hours_target = global('calib_hours_target')
    )
    features <- global('calib_emp_features')
    legacy_targets <- c(
      if (!identical(global('calib_target1_name', 'part_cost'), 'part_cost') || !is.null(global('calib_target1_value'))) {
        paste0(global('calib_target1_name', 'part_cost'), ' = ', global('calib_target1_value', 'default'))
      },
      if (!identical(global('calib_target2_name', 'hours_income'), 'hours_income') || !is.null(global('calib_target2_value'))) {
        paste0(global('calib_target2_name', 'hours_income'), ' = ', global('calib_target2_value', 'default'))
      }
    )
    c(
      list(
        method = get_calib_method(),
        targets = list(
          center_care_own_price = unname(targets[1]),
          center_care_measure   = global('calib_care_measure', 'participation'),
          employment_care_cost  = unname(targets[['employment_cost']]),
          hours_income          = unname(targets[['hours_income']])
        ),
        lambda_fixed_at          = global('calib_lambda'),
        start                    = if (is.null(global('calib_start'))) 'default' else as.list(global('calib_start')),
        start_from_grid          = isTRUE(global('calib_grid', FALSE)),
        max_evaluations          = global('calib_max_evals', 'default'),
        employment_model_features = if (is.null(features)) 'default (plus)' else paste(features, collapse = ', '),
        employment_model_reused_from = global('calib_emp_reuse'),
        employment_model_check   = isTRUE(global('calib_emp_check', FALSE)),
        data_only                = isTRUE(global('calib_data_only', FALSE))
      ),
      # Options of the pre-2026 two-target calibration: recorded only when given
      if (length(legacy_targets) > 0) list(legacy_two_target_options = as.list(legacy_targets))
    )
  } else {
    paste('not used: calibration copied from run', interfaces$calibration)
  }

  # Chain of inputs: the runs that made the data this run stands on
  origin <- function(type) {
    if (is.null(interfaces[[type]])) return(time_stamp)
    trace_interface_origin(interfaces[[type]], type, roots)
  }
  shell_dir <- tryCatch(get_tax_shell_dir(acs_base_year), error = function(e) NULL)
  shell_id <- tryCatch(suppressWarnings(read_shell_manifest(shell_dir)$shell_id), error = function(e) NULL)
  dependencies <- lapply(get_dependency_paths(), function(p) gsub('//+', '/', p))
  baseline_source <- global('baseline_interface')

  # Calibration summary of a copied calibration (a run that calibrates gets
  # its own once calibration has run)
  calibration <- if (!is.null(interfaces$calibration)) {
    source_dir <- find_run_dir(interfaces$calibration, roots)
    if (!is.null(source_dir)) {
      tryCatch(read_calibration_summary(file.path(source_dir, 'estimation'), acs_base_year, origin('calibration')),
               error = function(e) NULL)
    }
  }

  scenarios <- runscript_as_scenarios(runscript)
  baseline_years <- as.integer(strsplit(as.character(runscript$years[1]), ':')[[1]])
  workers <- global('solver_workers')

  meta <- list(
    run_id   = time_stamp,
    run_type = run_type,
    code     = collect_code_version('.'),
    run      = list(
      stages       = stages,
      runscript_id = runscript_id,
      scenarios    = scenarios,
      years        = if (run_type == 'simulation') {
        list(first = baseline_years[1], last = baseline_years[2],
             count = baseline_years[2] - baseline_years[1] + 1L)
      } else 'none simulated',
      settings = list(
        nsece_year             = as.integer(global('nsece_year', DEFAULT_NSECE_YEAR)),
        acs_base_year          = as.integer(acs_base_year),
        calib_sample_pct       = as.integer(calib_sample),
        sim_sample_pct         = as.integer(sim_sample),
        draws_per_record       = as.integer(global('n_draws_per_record', 10)),
        expected_only          = isTRUE(global('expected_only', FALSE)),
        seed_base              = as.integer(global('random_seed_base', 76)),
        seed_offset            = as.integer(global('seed_offset', 0)),
        price_solver           = global('price_solver', 'newton'),
        solver_workers         = if (in_array) 'set by each year job (see year_jobs)' else solver_default_workers(),
        solver_workers_set_by  = if (!is.null(workers) && !in_array) '--solver-workers'
                                 else 'default: CPUs of the SLURM allocation, else 1',
        price_wedges           = !isTRUE(global('disable_price_wedge', FALSE)),
        price_wedges_by_hours  = describe_wedge_by_hours(global('wedge_by_hours', 'off')),
        labor_cost_multipliers = !isTRUE(global('disable_labor_cost_multipliers', FALSE)),
        employment_targeting   = list(
          enabled   = !isTRUE(global('disable_employment_targeting', FALSE)),
          base_year = NULL
        ),
        weight_rule            = SIM_WEIGHT_RULE,
        reference_labor_rule   = REFERENCE_LABOR_RULE,
        fiscal_npv             = isTRUE(global('fiscal_npv', FALSE)),
        allow_old_tax_inputs   = isTRUE(global('allow_old_tax_inputs', FALSE)),
        reference_run          = global('reference_interface')
      ),
      calibration_options = calibration_options,
      command_line = paste(c('Rscript src/main.R', commandArgs(trailingOnly = TRUE)), collapse = ' ')
    ),
    calibration = calibration %||% if (acs_only_run) {
      'none (--acs-only)'
    } else if (calibrates) {
      'not yet run'
    } else {
      paste('not found at the start of the run: demand parameters of run', interfaces$calibration)
    },
    inputs = list(
      calibration_run_id    = if (acs_only_run) NULL else origin('calibration'),
      acs_interface         = origin('acs'),
      nsece_interface       = origin('nsece'),
      nsece_year            = as.integer(global('nsece_year', DEFAULT_NSECE_YEAR)),
      acs_base_year         = as.integer(acs_base_year),
      tax_shells            = list(id = shell_id, folder = if (is.null(shell_dir)) NULL else gsub('//+', '/', shell_dir),
                                   checked_against_run_data = FALSE),
      price_models          = 'not yet recorded',
      baseline_reuse_source = baseline_source,
      data_dependencies     = c(list(input_root = default_paths$roots$input,
                                     output_root = default_paths$roots$output),
                                dependencies)
    ),
    environment = collect_run_environment()
  )

  start_run_metadata(output_root, meta, scope = if (in_array) 'setup' else 'run')
  cat('Run metadata:', run_metadata_path(output_root), '\n')
}



record_estimation_in_metadata <- function() {

  #----------------------------------------------------------------------------
  # Adds to the run's metadata file what is known once its estimation folder
  # is filled (processing and calibration run or copied): the calibration
  # summary from the run's own demand parameters, the fingerprint of its
  # price models, and the base year of employment targeting.
  #
  # Params: none (uses global variables)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  estimation_dir <- file.path(output_root, 'estimation')
  price_models <- tryCatch(fingerprint_price_models(estimation_dir, nsece_year), error = function(e) NULL)
  try_update_run_metadata(output_root, function(meta) {
    summary <- tryCatch(
      read_calibration_summary(estimation_dir, acs_base_year, meta$inputs$calibration_run_id),
      error = function(e) NULL
    )
    if (!is.null(summary)) {
      meta$calibration <- summary
      meta$run$settings$employment_targeting$base_year <- summary$year
    }
    if (!is.null(price_models)) meta$inputs$price_models <- price_models
    meta
  })
  invisible(NULL)
}



#---------------
# Executed code
#---------------


# Source centralized constants (care hours, tax rates, optimizer settings)
source('./src/shared_functions/constants.R')

# Parse command line arguments if running from terminal
if (!interactive()) {
  args <- parse_args()
  list2env(args, envir = environment())
}

# ACS base year: the ACS year paired with the NSECE survey year (2019 -> 2019,
# 2024 -> 2024; see NSECE_ACS_YEAR_PAIRS in constants.R)
if (!exists('nsece_year') || is.null(nsece_year)) nsece_year <- DEFAULT_NSECE_YEAR
acs_base_year <- unname(NSECE_ACS_YEAR_PAIRS[as.character(nsece_year)])
if (is.na(acs_base_year)) {
  stop('No ACS year is paired with NSECE year ', nsece_year, '. Add it to NSECE_ACS_YEAR_PAIRS in constants.R.')
}

# Read runscript
runscript <- file.path('./config/runscripts/', paste0(runscript_id, '.csv')) %>%
  read_csv(show_col_types = F)

# Instantiate global file roots; command-line overrides go into default_paths so
# SLURM year and finalize jobs inherit them
default_paths <- read_yaml('./config/default_paths.yaml')
if (exists('output_root_dir') && !is.null(output_root_dir)) {
  # A scratch output directory may not contain the shared shell-build run.
  default_paths$shared_output <- default_paths$roots$output
  default_paths$roots$output <- normalizePath(output_root_dir, mustWork = TRUE)
}
if (exists('tax_shells_dir') && !is.null(tax_shells_dir)) {
  if (!dir.exists(tax_shells_dir)) {
    stop('--tax-shells-dir: no folder ', tax_shells_dir, '\n',
         '  Point it at a finished set of tax shells (folder with 2019/ and 2024/ subfolders), or build one: ',
         'src/tax_shells/README.md.')
  }
  default_paths$tax_shells_dir <- normalizePath(tax_shells_dir, mustWork = TRUE)
}

# Make seed_offset globally accessible for simulation
seed_offset <<- if (exists('seed_offset')) seed_offset else 0

# Create output root (append seed suffix for non-default seeds to avoid collisions)
time_stamp <- format(Sys.time(), '%Y%m%d%H%M')
if (seed_offset != 0) {
  time_stamp <- paste0(time_stamp, '_seed', seed_offset)
}
output_root <- file.path(default_paths$roots$output, time_stamp)

# Create the run folder. main.R then writes its metadata file
# (save_run_metadata()). SLURM year and finalize jobs write into the setup
# job's folder (restore_globals_from_config()), so they create none of their own
if (is.null(slurm_phase) || slurm_phase == 'setup') {
  # Two runs started in the same minute: the second takes the next free name.
  # dir.create() reports whether it made the folder, so only one run gets each
  base_stamp <- time_stamp
  run_number <- 1
  dir.create(default_paths$roots$output, recursive = TRUE, showWarnings = FALSE)
  while (!dir.create(output_root, showWarnings = FALSE)) {
    run_number <- run_number + 1
    if (run_number > 50) {
      stop('Cannot create an output folder like ', output_root, '. Check that roots$output in ',
           'config/default_paths.yaml (or --output-root) is writable.')
    }
    time_stamp  <- paste0(base_stamp, '_', run_number)
    output_root <- file.path(default_paths$roots$output, time_stamp)
  }
}
