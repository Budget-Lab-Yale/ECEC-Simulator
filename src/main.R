#==============================================================================
# ECEC SIMULATOR - MAIN ENTRY POINT
#==============================================================================
#
# This is the main entry point for the Early Childhood Education and Care
# (ECEC) Simulator. The simulator models household childcare choices and
# labor supply decisions under various policy scenarios.
#
# The complete model flow is linear and can be traced through numbered scripts:
#
#   Phase 0: Configuration (this file)
#   Phase 1: Input Processing
#     1a. NSECE Processing  (src/1_processing/1a_nsece_processing.R)
#     1b. ACS Processing    (src/1_processing/1b_acs_processing.R)
#   Phase 2: Calibration
#     2a. Demand Estimation (src/2_calibration/2a_calibration.R)
#   Phase 3: Simulation
#     3a. Initialize        (src/3_simulation/3a_initialize_simulation.R)
#     3b. Year Loop         (src/3_simulation/3b_run_simulation_year.R)
#     3c.   Scenario Solver (src/3_simulation/3c_run_scenario.R)
#     3d.   Accumulate      (src/3_simulation/3d_accumulate_results.R)
#   Phase 4: Output
#     4a. Finalize          (src/4_output/4a_finalize_output.R)
#
# Shared utilities are in src/shared_functions/ (one function per file)
#
#==============================================================================

#------------------------------------------------------------------------------
# SECTION 0: CONFIGURATION
#------------------------------------------------------------------------------
# - Interactive parameters (for RStudio users)
# - Random seed for reproducibility
# - Library loading
# - Source all project files
#------------------------------------------------------------------------------

#----------------
# Set parameters
#----------------

# Interactive users: specify runscript name and other command line args here
if (interactive()) {
  runscript_id             <- 'single_year_2026'
  nsece_interface          <- NULL
  acs_interface            <- NULL
  calibration_interface    <- NULL
  baseline_interface       <- NULL  # Set to reuse converged baseline results from prior run
  output_root_dir          <- NULL  # Set to write outputs outside the production folder
  tax_shells_dir           <- NULL  # Set to read precalculated taxes from another folder
  calib_sample             <- 100
  sim_sample               <- 100
  nsece_year               <- 2019  # NSECE survey year; the paired ACS year is set in config.R
  n_draws_per_record       <- 1
  expected_only            <- F  # Skip choice draws; probability-linear outputs only
  seed_offset              <- 0
  solver_workers           <- NULL  # Worker processes for the equilibrium solver (NULL = SLURM CPUs, else 1)
  price_solver             <- 'newton'  # Equilibrium price solver: 'newton' (default) or 'lbfgsb'
  setup_only               <- F
  acs_only                 <- F  # Set to TRUE to stop after ACS processing (tax-shell build input)
  calib_data_only          <- F  # Set to TRUE to save the calibration inner-loop data and stop
  calib_care_target        <- NULL  # Redesign target (a) (NULL = default)
  calib_care_measure       <- 'participation'  # Target (a) outcome: participation or hours
  calib_emp_target         <- NULL  # Redesign target (b) (NULL = default)
  calib_hours_target       <- NULL  # Redesign target (c) (NULL = default)
  calib_lambda             <- NULL  # Fix lambda (NULL = estimate)
  calib_start              <- NULL  # Reference point c(beta = , rho = , lambda = ) (NULL = CALIB_DEFAULT_START)
  calib_grid               <- F     # Pick the reference point from a coarse grid instead
  calib_max_evals          <- NULL  # Outer-loop evaluations (NULL = 60)
  calib_method             <- 'inversion' # 'inversion' (default): per-family inversion of preferences; 'redesign': the older method
  calib_emp_check          <- F     # Inversion: also run the employment-model check
  calib_emp_features       <- NULL  # Inversion: employment-model feature set or list (NULL = plus, 16 features)
  calib_emp_reuse          <- NULL  # Inversion: employment fit of an earlier run to reuse
  slurm_phase              <- NULL  # 'setup', 'year', or 'finalize'
  slurm_scratch_dir        <- NULL  # Path to scratch directory
  slurm_year_index         <- NULL  # 1-based index into years vector
  fiscal_npv               <- F  # Requires Tax-Simulator-Full-MTR data
  allow_old_tax_inputs     <- F  # TRUE: run even if John Iselin promoted newer income run
  disable_price_wedge      <- F  # Set to TRUE to disable price heterogeneity
  wedge_by_hours           <- 'scaled'  # Price wedges by hours of care: 'scaled' (default) or 'off'
  disable_labor_cost_multipliers <- F  # Set to TRUE to drop employer labor-cost multipliers
  disable_employment_targeting <- F  # Set to TRUE to skip employment targeting
  calib_target1_name       <- 'part_cost'  # First calibration target elasticity
  calib_target1_value      <- NULL         # Value (NULL = use default)
  calib_target2_name       <- 'hours_income'  # Second calibration target elasticity
  calib_target2_value      <- NULL         # Value (NULL = use default)
}


#-----------
# Configure
#-----------

# Base seed for reproducibility - referenced by processing functions
random_seed_base <<- 76
set.seed(random_seed_base)

# Load required libraries
library(tidyverse)
library(data.table)
library(yaml)
library(Hmisc)
# sampleSelection is only needed for the Heckman earnings imputation in ACS
# processing (1b). Runs that reuse estimation data via -C skip processing, so
# load it softly to avoid a hard dependency when the package is unavailable.
if (requireNamespace('sampleSelection', quietly = TRUE)) library(sampleSelection)
library(ranger)
library(openxlsx)
library(arrow, exclude = 'duration')  # parquet tax shells
# Row maxima in the choice probabilities and the child care credit; called as
# matrixStats:: and not attached, so it masks nothing
if (!requireNamespace('matrixStats', quietly = TRUE)) {
  stop('Package matrixStats is not installed. Install it with install.packages(\'matrixStats\') and rerun.')
}

# Parse command line arguments and source all functions
source('./src/misc/config.R')
walk(
  .x = list.files('./src', pattern = '\\.R$', recursive = T),
  .f = ~ if (!.x %in% c('main.R', 'misc/config.R', '4_output/report_figures.R',
                        '4_output/report_figures_child_ubi.R',
                        '4_output/report_figures_thresh85.R',
                        # Standalone scripts -- top-level code runs on source
                        '4_output/report_chart_data.R',
                        'misc/make_late_matrices.R',
                        'misc/make_labor_cost_multipliers.R',
                        # Rebuilds and checks the F_K table by FFT (about 15 s);
                        # runs read resources/gumbel_mean_cdf.csv instead
                        'misc/make_gumbel_mean_cdf.R') &&
             !startsWith(.x, 'fill_tests/')) source(file.path('./src/', .x))  # fill tests: standalone
)

# Run metadata (metadata/run_metadata.yaml): written now with status 'did not
# finish', updated when the run ends. SLURM year and finalize jobs add their
# own records to the setup job's file (slurm.R). Batch runs also count R
# warnings and record an R error that stops the run
if (is.null(slurm_phase) || slurm_phase == 'setup') save_run_metadata()
if (!interactive()) install_run_metadata_handlers()

# Tax shells, crosswalks must come from John Iselin's newest production income
# run -- stop if he promoted a newer one. Once per run (not per SLURM year job).
# Full --acs-only runs build the interface before the shells exist.
if ((is.null(slurm_phase) || slurm_phase == 'setup') && (!isTRUE(acs_only) || calib_sample < 100)) {
  # A missing shell folder stops here, not after an hour of processing
  read_shell_manifest(get_tax_shell_dir(acs_base_year))
  check_tax_inputs_current(
    shell_dir = get_tax_shell_dir(acs_base_year),
    allow_old = isTRUE(allow_old_tax_inputs)
  )
}


#------------------------------------------------------------------------------
# SLURM PHASE ROUTING
#------------------------------------------------------------------------------
# If --slurm-phase is set, route to the appropriate SLURM handler.
# 'year' and 'finalize' phases skip processing/calibration entirely.
# 'setup' falls through to normal processing + calibration, then saves context.
#------------------------------------------------------------------------------

if (!is.null(slurm_phase)) {
  if (slurm_phase == 'year') {
    slurm_run_year(slurm_scratch_dir, slurm_year_index)
    finish_run_metadata()
    quit(status = 0)
  } else if (slurm_phase == 'finalize') {
    slurm_finalize(slurm_scratch_dir)
    finish_run_metadata()
    quit(status = 0)
  }
  # slurm_phase == 'setup' falls through to normal processing + calibration
}


#------------------------------------------------------------------------------
# SECTION 1: INPUT PROCESSING
#------------------------------------------------------------------------------
#
# 1a. NSECE Processing
#     - 2019 NSECE household data
#     - 2019 NSECE supply parameters (wages, labor requirements)
#     - Price heterogeneity models (QRF)
#
# 1b. ACS Processing (demand-side data)
#     - 2019 ACS hierarchical processing
#     - Earnings imputation (Heckman)
#     - ECEC enrollment imputation (NSECE-trained chain: actual care given
#       observed employment; marginals per child, joints for every pair)
#     - Net cost imputation
#     - SPM unit processing
#
#------------------------------------------------------------------------------

#------------------------------------------------------------------------------
# INTERFACE COPY FUNCTIONS
#------------------------------------------------------------------------------

copy_interface_files <- function(source_path, target_path, folders = NULL,
                                 file_patterns = NULL, count_pattern = NULL) {
  
  #----------------------------------------------------------------------------
  # Core helper for copying interface files between directories.
  #
  # Params:
  #   - source_path (chr): Full path to source folder
  #   - target_path (chr): Full path to target folder
  #   - folders (chr vec): Subfolder names to copy recursively
  #   - file_patterns (list): Named list of patterns to copy from subfolders
  #   - count_pattern (chr): Optional regex to filter file count (for logging)
  #
  # Returns: (int) Number of files copied/in target
  #----------------------------------------------------------------------------
  
  dir.create(target_path, recursive = TRUE, showWarnings = FALSE)
  
  if (!is.null(folders)) {
    for (folder in folders) {
      source_folder <- file.path(source_path, folder)
      if (dir.exists(source_folder)) {
        file.copy(source_folder, target_path, recursive = TRUE, overwrite = TRUE)
      }
    }
  }
  
  if (!is.null(file_patterns)) {
    for (subfolder in names(file_patterns)) {
      if (subfolder == '.') {
        source_subfolder <- source_path
        target_subfolder <- target_path
      } else {
        source_subfolder <- file.path(source_path, subfolder)
        target_subfolder <- file.path(target_path, subfolder)
      }
      
      if (dir.exists(source_subfolder)) {
        dir.create(target_subfolder, recursive = TRUE, showWarnings = FALSE)
        for (pattern in file_patterns[[subfolder]]) {
          matching_files <- list.files(source_subfolder, pattern = pattern, full.names = TRUE)
          for (f in matching_files) {
            file.copy(f, file.path(target_subfolder, basename(f)), overwrite = TRUE)
          }
        }
      }
    }
  }
  
  if (!is.null(count_pattern)) {
    n_files <- length(list.files(target_path, recursive = TRUE, pattern = count_pattern))
  } else {
    n_files <- length(list.files(target_path, recursive = TRUE))
  }
  
  return(n_files)
}



copy_interface <- function(type, source_interface, target_interface) {
  
  #----------------------------------------------------------------------------
  # Data-driven interface copy dispatcher for nsece, acs, or calibration.
  #
  # Params:
  #   - type (chr): Interface type ('nsece', 'acs', or 'calibration')
  #   - source_interface (chr): Timestamp of source interface
  #   - target_interface (chr): Timestamp of target interface
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------
  
  configs <- list(
    nsece = list(
      folders = c('models', 'supply'),
      file_patterns = list(data = c('^nsece_.*\\.csv$')),
      count_pattern = NULL,
      label = 'NSECE estimation'
    ),
    acs = list(
      folders = NULL,
      file_patterns = list(data = c('^acs_.*\\.csv(\\.gz)?$')),
      count_pattern = 'acs_',
      label = 'ACS data'
    ),
    calibration = list(
      folders = NULL,
      file_patterns = list(
        data = c('^acs_.*\\.csv(\\.gz)?$', '^calibration_.*\\.csv$'),
        '.'  = c('^demand_params.*\\.yaml$', '^alpha_.*\\.rds$', '^calibration_details\\.yaml$',
                 '^reference_labor_.*\\.yaml$')
      ),
      count_pattern = '(acs_|calibration_|demand_params|alpha_|reference_labor_)',
      label = 'calibration'
    )
  )
  
  cfg <- configs[[type]]
  source_path <- file.path(default_paths$roots$output, source_interface, 'estimation')
  target_path <- file.path(default_paths$roots$output, target_interface, 'estimation')
  
  if (!dir.exists(source_path)) {
    stop('Source ', cfg$label, ' interface not found: ', source_path)
  }
  
  n_files <- copy_interface_files(source_path, target_path,
                                  folders = cfg$folders,
                                  file_patterns = cfg$file_patterns,
                                  count_pattern = cfg$count_pattern)
  cat('Copied', n_files, cfg$label, 'files from interface', source_interface, 'to', target_interface, '\n')
}

# Resolve interface hierarchy: calibration > acs > nsece
interfaces <- resolve_interface_hierarchy(nsece_interface, acs_interface, calibration_interface)

#-------------------------------------------
# 1a. NSECE Processing
#-------------------------------------------

if (is.null(interfaces$nsece)) {
  cat('No NSECE interface specified. Generating NSECE estimation data with interface', time_stamp, '\n')
  run_nsece_processing(nsece_year, use_labor_cost_multipliers = !disable_labor_cost_multipliers)
} else {
  cat('Copying NSECE data from interface', interfaces$nsece, '\n')
  copy_interface('nsece', interfaces$nsece, time_stamp)
}

#-------------------------------------------
# 1b. ACS Processing (demand-side)
#-------------------------------------------

if (is.null(interfaces$acs)) {
  cat('No ACS interface specified. Generating ACS data with interface', time_stamp, '\n')
  run_acs_processing(nsece_year)
  gc()
} else {
  cat('Copying ACS data from interface', interfaces$acs, '\n')
  copy_interface('acs', interfaces$acs, time_stamp)
}


# Exit early if --acs-only flag was passed
if (acs_only) {
  cat('\n--acs-only flag set. NSECE and ACS processing complete.\n')
  cat('Output:', output_root, '\n')
  if (calib_sample == 100) {
    cat('Next: build tax shells on this interface (src/tax_shells/README.md)\n')
  } else {
    cat('Reuse this sample for calibration with -A', time_stamp, '-a', calib_sample, '\n')
  }
  record_estimation_in_metadata()
  finish_run_metadata(whole_run = TRUE)
  quit(status = 0)
}


#------------------------------------------------------------------------------
# SECTION 2: CALIBRATION
#------------------------------------------------------------------------------
#
# - Build calibration data (wide format with net_income, choice probabilities)
# - Run demand estimation (CRRA utility model calibration)
# - Write alpha matrices and demand parameters
#
# Method and elasticity targets: --calib-method, --calib-care-target,
# --calib-emp-target, --calib-hours-target (defaults in constants.R)
#
#------------------------------------------------------------------------------

if (is.null(interfaces$calibration)) {
  cat('No calibration interface specified. Running calibration with interface', time_stamp, '\n')
  run_calibration(nsece_year)
  gc()
  # Reference labor quantity of the supply side: the calibrated model's own
  # labor demand at base prices in the data year (the simulation reads it)
  if (!isTRUE(calib_data_only)) {
    compute_reference_labor()
    gc()
  }
} else {
  cat('Copying calibration data from interface', interfaces$calibration, '\n')
  copy_interface('calibration', interfaces$calibration, time_stamp)
}

# The estimation folder is complete: record the calibration summary and the
# price-model fingerprint in the run's metadata file
record_estimation_in_metadata()

# Exit early if --setup-only flag was passed
if (setup_only) {
  cat('\n--setup-only flag set. Processing and calibration complete.\n')
  cat('Output:', output_root, '\n')
  cat('ECEC Simulator setup completed successfully!\n')
  finish_run_metadata(whole_run = TRUE)
  quit(status = 0)
}


#------------------------------------------------------------------------------
# SECTION 3: SIMULATION
#------------------------------------------------------------------------------
#
# 3a. Initialize simulation context (load scenarios, microdata, parameters)
# 3b. Year-outer loop: age data, prepare parent units, run scenarios
#     3c. Per-scenario: solve equilibrium, expand with Gumbel shocks, discrete choices
#     3d. Per-scenario: accumulate results (allocation, fiscal, distributional, etc.)
#
#------------------------------------------------------------------------------

cat('\nECEC Simulator starting...\n')
cat('Runscript ID:', runscript_id, '\n')
cat('Interface:', time_stamp, '\n')
cat('Base Year:', acs_base_year, '(NSECE', nsece_year, ')\n')
cat('\n')

# Run simulation or save SLURM setup context
if (!is.null(slurm_phase) && slurm_phase == 'setup') {
  slurm_setup_simulation(slurm_scratch_dir)
} else {
  cat('=== ECEC Simulator ===\n')
  cat('Interface:', time_stamp, '\n\n')

  # 3a. Initialize simulation context
  sim_ctx <- initialize_simulation()

  # 3b-3d. Year-outer, scenario-inner loop
  for (year in sim_ctx$years_to_run) {
    sim_ctx <- run_simulation_year(sim_ctx, year)
  }

  # The equilibrium solver's worker processes are not needed past the solves
  stop_solver_cluster()

  # 4a. Write summary files, deltas, and Excel reports
  finalize_simulation(sim_ctx)

  cat('\nSimulation complete!\n')
}

cat('ECEC Simulator completed successfully!\n')

# Record the end of the run (of the setup job, in a SLURM array) in its metadata file
finish_run_metadata()
