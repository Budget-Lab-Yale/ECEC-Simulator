#------------------------------------------------------------------------------
# run_metadata.R
#
# One metadata file per run: <run folder>/metadata/run_metadata.yaml. It says
# what code, what inputs and what settings produced the run folder, where the
# run ran, and how it ended.
#
# Life of the file:
#   - start of the run: written with status 'did not finish'
#   - during the run:   sections filled in as they become known (calibration
#                       summary, price-model fingerprint, tax shells)
#   - end of the run:   status 'completed' or 'failed' (with the error
#                       message), end time, solver counts, warnings, memory
# A run that is killed (time limit, out of memory, scancel) never reaches the
# last step, so its file keeps 'did not finish'.
#
# Every change to the file is read - modify - write to a temporary file -
# rename, inside a lock (a folder next to the file; creating a folder is
# atomic, also on NFS). The rename is atomic, so a crash cannot leave a
# half-written file, and the lock keeps SLURM year jobs that finish at the
# same moment from overwriting each other's records.
#
# Nothing here reads R's random number stream, and nothing here stops a run:
# a failure to write metadata prints a note and the run goes on.
#
# Called from: config.R (start), main.R (estimation record, end), slurm.R
# (array jobs), 3a (tax shells), 3c (solver counts), load_baseline_year_result.R
# (-b checks)
#------------------------------------------------------------------------------



RUN_METADATA_FILE   <- 'run_metadata.yaml'
RUN_METADATA_SCHEMA <- 1L

# Statuses a run or a job record can have
RUN_STATUS_UNFINISHED <- 'did not finish'
RUN_STATUS_COMPLETED  <- 'completed'
RUN_STATUS_FAILED     <- 'failed'
RUN_STATUS_NOT_STARTED <- 'not started'

# Packages whose versions are recorded: the ones that fit models, draw
# numbers, or carry the solver's arithmetic. The solver itself is base R
# (stats::optim) plus matrixStats and parallel. Rcpp stays in the list so the
# recorded fields do not change (the calibration's compiled kernels, removed
# Dec 29, 2026, used it)
RUN_METADATA_PACKAGES <- c('data.table', 'dplyr', 'xgboost', 'ranger', 'randomForestSRC',
                           'glmnet', 'sampleSelection', 'yaml', 'matrixStats', 'Rcpp', 'arrow', 'RhpcBLASctl')

# What this R session knows about its own run (file location, counters).
# Kept when the file is sourced again
if (!exists('.run_meta')) .run_meta <- new.env()



run_metadata_path <- function(run_dir) {

  #----------------------------------------------------------------------------
  # Path of a run's metadata file.
  #
  # Params:
  #   - run_dir (chr): the run folder (<output root>/<run id>)
  #
  # Returns: (chr) path
  #----------------------------------------------------------------------------

  file.path(run_dir, 'metadata', RUN_METADATA_FILE)
}



metadata_time <- function(t = Sys.time()) {

  #----------------------------------------------------------------------------
  # A time as text with its UTC offset, for example 2026-12-28T10:15:02-0500.
  #
  # Params:
  #   - t (POSIXct): time
  #
  # Returns: (chr) time
  #----------------------------------------------------------------------------

  format(t, '%Y-%m-%dT%H:%M:%S%z')
}



parse_metadata_time <- function(x) {

  #----------------------------------------------------------------------------
  # Reads back a time written by metadata_time().
  #
  # Params:
  #   - x (chr): time text
  #
  # Returns: (POSIXct) time, NA when x is missing or not a time
  #----------------------------------------------------------------------------

  if (is.null(x) || length(x) != 1 || is.na(x)) return(as.POSIXct(NA))
  as.POSIXct(strptime(as.character(x), '%Y-%m-%dT%H:%M:%S%z', tz = 'UTC'))
}



run_metadata_as_yaml <- function(meta) {

  #----------------------------------------------------------------------------
  # Text of the metadata file: a fixed header and the fields as YAML. Numbers
  # are written with the fewest digits that read back as the same number,
  # logical values as true / false, missing values as null.
  #
  # Params:
  #   - meta (list): metadata
  #
  # Returns: (chr) file text
  #----------------------------------------------------------------------------

  verbatim <- function(x) {
    class(x) <- 'verbatim'
    x
  }
  write_number <- function(x) {
    if (is.integer(x)) return(x)
    out <- sprintf('%.15g', x)
    inexact <- suppressWarnings(as.numeric(out)) != x
    inexact[is.na(inexact)] <- FALSE
    out[inexact] <- sprintf('%.17g', x[inexact])
    # YAML reads a number without a decimal point as an integer (or, with an
    # exponent, as text): give every float a decimal point
    special <- grepl('Inf|NaN|NA', out)
    out[is.na(x)] <- '.nan'
    out[special & !is.na(x)] <- ifelse(x[special & !is.na(x)] > 0, '.inf', '-.inf')
    no_point <- !grepl('.', out, fixed = TRUE) & !special & !is.na(x)
    out[no_point] <- sub('^(-?[0-9]+)', '\\1.0', out[no_point])
    verbatim(out)
  }
  write_logical <- function(x) verbatim(ifelse(is.na(x), 'null', ifelse(x, 'true', 'false')))

  body <- yaml::as.yaml(meta, indent.mapping.sequence = TRUE,
                        handlers = list(numeric = write_number, logical = write_logical))
  body <- gsub('(^|\n)([^\n#]*): ~(?=\n|$)', '\\1\\2: null', body, perl = TRUE)

  header <- c(
    '# ECEC-Simulator run metadata: the code, inputs and settings behind this run folder,',
    '# where the run ran and how it ended. Written when the run starts and updated when it ends.',
    '# status: \'did not finish\' = still running, or killed before it could record an end',
    '# (time limit, out of memory, cancelled); \'completed\'; \'failed\' = stopped on an R error.',
    '# Written by src/shared_functions/run_metadata.R; do not edit by hand.'
  )
  paste0(paste(header, collapse = '\n'), '\n', body)
}



write_run_metadata_atomic <- function(meta, path) {

  #----------------------------------------------------------------------------
  # Writes the metadata file so that readers see either the old file or the
  # new one, never part of one: the text goes to a temporary file in the same
  # folder, which is then renamed onto the file.
  #
  # Params:
  #   - meta (list): metadata
  #   - path (chr): metadata file
  #
  # Returns: (chr) path (invisible)
  #----------------------------------------------------------------------------

  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tmp <- paste0(path, '.tmp.', Sys.info()[['nodename']], '.', Sys.getpid())
  writeLines(run_metadata_as_yaml(meta), tmp, sep = '')
  if (!file.rename(tmp, path)) {
    unlink(tmp)
    stop('could not rename ', tmp, ' to ', path)
  }
  invisible(path)
}



read_run_metadata <- function(run_dir) {

  #----------------------------------------------------------------------------
  # Reads a run's metadata file.
  #
  # Params:
  #   - run_dir (chr): the run folder
  #
  # Returns: (list) metadata, or NULL when the run has no run_metadata.yaml
  #   (a run made before the file existed)
  #----------------------------------------------------------------------------

  path <- run_metadata_path(run_dir)
  if (!file.exists(path)) return(NULL)
  yaml::read_yaml(path)
}



lock_run_metadata <- function(path, wait_seconds = 120, stale_seconds = 60) {

  #----------------------------------------------------------------------------
  # Takes the lock of a metadata file: a folder <file>.lock, which only one
  # process can create. Waits while another process holds it. A lock older
  # than stale_seconds belongs to a process that was killed while holding it
  # (an update takes a fraction of a second) and is removed.
  #
  # Params:
  #   - path (chr): metadata file
  #   - wait_seconds (num): longest wait
  #   - stale_seconds (num): age at which a lock is taken to be abandoned
  #
  # Returns: (chr) the lock folder, or NULL when the lock was not obtained
  #----------------------------------------------------------------------------

  lock <- paste0(path, '.lock')
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  deadline <- Sys.time() + wait_seconds
  # The pause differs by process so that waiting jobs do not retry in step;
  # it is not random (the model's random number stream must not be touched)
  pause <- 0.05 + (Sys.getpid() %% 20) / 100
  repeat {
    if (dir.create(lock, showWarnings = FALSE)) return(lock)
    age <- as.numeric(difftime(Sys.time(), file.info(lock)$mtime, units = 'secs'))
    if (is.finite(age) && age > stale_seconds) {
      unlink(lock, recursive = TRUE)
      next
    }
    if (Sys.time() > deadline) return(NULL)
    Sys.sleep(pause)
  }
}



update_run_metadata <- function(run_dir, change, create = FALSE, ...) {

  #----------------------------------------------------------------------------
  # Changes a run's metadata file: takes the lock, reads the file, applies
  # `change` to the list, writes it back atomically, releases the lock.
  #
  # Params:
  #   - run_dir (chr): the run folder
  #   - change (function): takes the metadata list, returns the changed list
  #   - create (lgl): start from an empty list when there is no file yet
  #   - ...: passed to lock_run_metadata() (waiting times)
  #
  # Returns: (list) the metadata written (invisible)
  #----------------------------------------------------------------------------

  path <- run_metadata_path(run_dir)
  if (!create && !file.exists(path)) stop('no metadata file to update: ', path)
  lock <- lock_run_metadata(path, ...)
  if (is.null(lock)) {
    cat('  Note: run metadata lock not obtained (', path, '.lock); updating without it\n', sep = '')
  } else {
    on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  }
  meta <- if (file.exists(path)) yaml::read_yaml(path) else NULL
  if (is.null(meta)) {
    if (!create) stop('no metadata file to update: ', path)
    meta <- list()
  }
  meta <- change(meta)
  write_run_metadata_atomic(meta, path)
  invisible(meta)
}



try_update_run_metadata <- function(run_dir, change, create = FALSE) {

  #----------------------------------------------------------------------------
  # update_run_metadata() for use inside a run: a failure prints a note and
  # returns NULL, so that metadata can never stop the model.
  #
  # Params: as update_run_metadata()
  #
  # Returns: (list) the metadata written, or NULL on failure (invisible)
  #----------------------------------------------------------------------------

  invisible(tryCatch(
    update_run_metadata(run_dir, change, create = create),
    error = function(e) {
      cat('  Note: run metadata not updated (', conditionMessage(e), ')\n', sep = '')
      NULL
    }
  ))
}



collect_code_version <- function(repo_dir = '.') {

  #----------------------------------------------------------------------------
  # Version of the code in a folder: git commit, branch, and whether tracked
  # files differ from the commit (file names only, never their contents).
  #
  # Params:
  #   - repo_dir (chr): the code folder
  #
  # Returns: (list) commit, branch, uncommitted_changes, modified_files (at
  #   most 50), n_modified_files, repository
  #----------------------------------------------------------------------------

  git <- function(...) {
    out <- tryCatch(
      suppressWarnings(system2('git', c('-C', shQuote(repo_dir), ...), stdout = TRUE, stderr = FALSE)),
      error = function(e) NULL
    )
    if (is.null(out) || !is.null(attr(out, 'status'))) return(NULL)
    out
  }
  repository <- tryCatch(normalizePath(repo_dir), error = function(e) repo_dir)
  commit <- git('rev-parse', 'HEAD')
  if (is.null(commit) || length(commit) != 1) {
    return(list(commit = 'unknown (not a git folder, or git not available)', branch = NULL,
                uncommitted_changes = NULL, n_modified_files = NULL, modified_files = list(),
                repository = repository))
  }
  branch <- git('rev-parse', '--abbrev-ref', 'HEAD')
  # Tracked files only: staged, unstaged, deleted, renamed
  changed <- git('status', '--porcelain', '--untracked-files=no')
  files <- if (is.null(changed)) character(0) else sub('^.* -> ', '', substring(changed, 4))
  list(
    commit              = commit,
    branch              = if (is.null(branch) || identical(branch, 'HEAD')) 'none (detached HEAD)' else branch,
    uncommitted_changes = if (is.null(changed)) NULL else length(files) > 0,
    n_modified_files    = length(files),
    modified_files      = as.list(head(files, 50)),
    repository          = repository
  )
}



collect_slurm_job <- function() {

  #----------------------------------------------------------------------------
  # Where this R process runs: SLURM job, node, CPUs, memory, partition. Reads
  # a fixed list of SLURM variables and nothing else from the environment.
  #
  # Params: none
  #
  # Returns: (list) slurm_job_id, slurm_array_job_id, slurm_array_task_id,
  #   node, cpus, memory_requested_mb, partition (NULL where not under SLURM)
  #----------------------------------------------------------------------------

  env_text <- function(name) {
    value <- Sys.getenv(name, unset = NA)
    if (is.na(value) || value == '') NULL else value
  }
  env_int <- function(name) {
    value <- suppressWarnings(as.integer(Sys.getenv(name, unset = NA)))
    if (is.na(value)) NULL else value
  }
  cpus <- env_int('SLURM_CPUS_PER_TASK') %||% env_int('SLURM_CPUS_ON_NODE')
  memory <- env_int('SLURM_MEM_PER_NODE')
  if (is.null(memory) && !is.null(env_int('SLURM_MEM_PER_CPU')) && !is.null(cpus)) {
    memory <- env_int('SLURM_MEM_PER_CPU') * cpus
  }
  list(
    slurm_job_id        = env_text('SLURM_JOB_ID'),
    slurm_array_job_id  = env_text('SLURM_ARRAY_JOB_ID'),
    slurm_array_task_id = env_int('SLURM_ARRAY_TASK_ID'),
    node                = Sys.info()[['nodename']],
    cpus                = cpus,
    memory_requested_mb = memory,
    partition           = env_text('SLURM_JOB_PARTITION')
  )
}



collect_run_environment <- function(packages = RUN_METADATA_PACKAGES) {

  #----------------------------------------------------------------------------
  # Where the run runs and with what software: SLURM job, cluster, R version,
  # versions of the packages that matter for results.
  #
  # Params:
  #   - packages (chr vec): packages to record
  #
  # Returns: (list) environment section of the metadata
  #----------------------------------------------------------------------------

  versions <- lapply(setNames(packages, packages), function(p) {
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) 'not installed')
  })
  cluster <- Sys.getenv('SLURM_CLUSTER_NAME', unset = Sys.getenv('CLUSTER', unset = ''))
  c(
    collect_slurm_job(),
    list(
      cluster    = if (cluster == '') NULL else cluster,
      r_version  = paste(R.version$major, R.version$minor, sep = '.'),
      platform   = R.version$platform,
      packages   = versions
    )
  )
}



get_peak_memory_mb <- function() {

  #----------------------------------------------------------------------------
  # Largest memory this R process has held (peak resident set, from
  # /proc/self/status; Linux only). Does not include solver worker processes.
  #
  # Params: none
  #
  # Returns: (int) megabytes, or NULL when not available
  #----------------------------------------------------------------------------

  tryCatch({
    lines <- readLines('/proc/self/status', warn = FALSE)
    kb <- as.numeric(sub('^VmHWM:\\s*([0-9]+)\\s*kB.*$', '\\1', grep('^VmHWM:', lines, value = TRUE)[1]))
    if (is.na(kb)) NULL else as.integer(round(kb / 1024))
  }, error = function(e) NULL, warning = function(w) NULL)
}



summarise_calibration <- function(demand_params, calibration_run_id = NULL) {

  #----------------------------------------------------------------------------
  # Calibration summary for the metadata file, from a calibration's
  # demand_params_<year>.yaml: method, the three elasticity targets and the
  # values reached, beta, rho, lambda, whether the stopping rule was met, and
  # the employment model. The three targets are named by what they are:
  #   center_care_own_price  own-price elasticity of center care
  #   employment_care_cost   elasticity of caregiver employment to care cost
  #   hours_income           income elasticity of caregiver hours
  #
  # Params:
  #   - demand_params (list): read_yaml() of demand_params_<year>.yaml
  #   - calibration_run_id (chr): run that calibrated (NULL: not known)
  #
  # Returns: (list) calibration section of the metadata
  #----------------------------------------------------------------------------

  rename <- c(center_participation = 'center_care_own_price',
              center_hours         = 'center_care_own_price_hours_measure',
              employment_cost      = 'employment_care_cost',
              hours_income         = 'hours_income')
  relabel <- function(x) {
    if (is.null(x)) return(NULL)
    known <- names(x) %in% names(rename)
    names(x)[known] <- rename[names(x)[known]]
    as.list(x)
  }
  emp <- demand_params$employment_model
  if (!is.null(emp$features)) {
    features <- trimws(strsplit(paste(emp$features, collapse = ', '), ',')[[1]])
    emp$features <- paste(features, collapse = ', ')
    emp <- c(list(n_features = length(features)), emp)
  }
  list(
    run_id                 = calibration_run_id,
    year                   = if (is.null(demand_params$year)) NULL else as.integer(demand_params$year),
    method                 = demand_params$calib_method %||%
      (if (!is.null(demand_params$targets)) 'redesign' else 'legacy (no method recorded)'),
    model                  = demand_params$model,
    per_family_preferences = isTRUE(demand_params$per_family_preferences),
    targets                = relabel(demand_params$targets),
    achieved               = relabel(demand_params$achieved),
    stopping_rule_met      = demand_params$targets_met,
    beta                   = demand_params$beta,
    rho                    = demand_params$rho,
    lambda                 = demand_params$lambda,
    lambda_fixed           = demand_params$lambda_fixed,
    tax_shells             = demand_params$tax_shells,
    employment_model       = emp
  )
}



read_calibration_summary <- function(estimation_dir, year, calibration_run_id = NULL) {

  #----------------------------------------------------------------------------
  # summarise_calibration() of the demand parameters in an estimation folder,
  # with the calibration's reference labor quantity (rule and values).
  #
  # Params:
  #   - estimation_dir (chr): <run>/estimation
  #   - year (int): calibration (ACS base) year
  #   - calibration_run_id (chr): run that calibrated
  #
  # Returns: (list) calibration section, or NULL when the folder has no
  #   demand parameters
  #----------------------------------------------------------------------------

  path <- file.path(estimation_dir, paste0('demand_params_', year, '.yaml'))
  if (!file.exists(path)) return(NULL)
  summary <- summarise_calibration(yaml::read_yaml(path), calibration_run_id)

  # Reference labor quantity L_0 of the wage equation (compute_reference_labor())
  ref_path <- get_reference_labor_path(estimation_dir, year)
  summary$reference_labor <- if (file.exists(ref_path)) {
    ref <- yaml::read_yaml(ref_path)
    ref[intersect(c('rule', 'description', 'labor_demand', 'provider_side_labor', 'ratio_to_provider_side',
                    'base_prices', 'survey_wages', 'employment_targeting', 'sample_pct'), names(ref))]
  } else {
    'none: calibration made before L_0 was the model\'s own labor demand (cannot be simulated with this code)'
  }
  summary
}



fingerprint_price_models <- function(estimation_dir, nsece_year) {

  #----------------------------------------------------------------------------
  # Fingerprint of the price models a run uses: MD5 checksum of the model file
  # in its estimation folder and of the summary 1a wrote from the models
  # (price_summary.csv). Runs that copy an interface copy both files, so equal
  # fingerprints mean the same models.
  #
  # Params:
  #   - estimation_dir (chr): <run>/estimation
  #   - nsece_year (int): NSECE survey year
  #
  # Returns: (list) file, md5, price_summary_md5 (NULL where a file is absent)
  #----------------------------------------------------------------------------

  md5 <- function(path) if (file.exists(path)) unname(tools::md5sum(path)) else NULL
  model_file <- file.path(estimation_dir, 'models', paste0('price_qrf_models_', nsece_year, '.rds'))
  list(
    file              = if (file.exists(model_file)) basename(model_file) else 'none in this run folder',
    md5               = md5(model_file),
    price_summary_md5 = md5(file.path(estimation_dir, 'models', 'price_summary.csv'))
  )
}



read_legacy_run_info <- function(run_dir) {

  #----------------------------------------------------------------------------
  # Reads the metadata of a run made before run_metadata.yaml existed:
  # metadata/run_info.txt (fields '   name : value'), tax_shells.yaml and
  # runscript.csv.
  #
  # Params:
  #   - run_dir (chr): the run folder
  #
  # Returns: (list) fields (named chr list), raw_command_line, tax_shell_id,
  #   runscript (df); NULL when the run has no run_info.txt
  #----------------------------------------------------------------------------

  info_path <- file.path(run_dir, 'metadata', 'run_info.txt')
  if (!file.exists(info_path)) return(NULL)
  lines <- readLines(info_path, warn = FALSE)

  pattern <- '^\\s+([A-Za-z0-9_]+)\\s+:\\s*(.*)$'
  field_lines <- grep(pattern, lines, value = TRUE)
  fields <- as.list(setNames(trimws(sub(pattern, '\\2', field_lines)), sub(pattern, '\\1', field_lines)))
  fields <- fields[!duplicated(names(fields))]

  raw_idx <- grep('^Raw Command Line', lines)
  raw <- if (length(raw_idx) > 0 && raw_idx[1] + 2 <= length(lines)) trimws(lines[raw_idx[1] + 2]) else NULL

  shells_path <- file.path(run_dir, 'metadata', 'tax_shells.yaml')
  runscript_path <- file.path(run_dir, 'metadata', 'runscript.csv')
  list(
    fields           = fields,
    raw_command_line = raw,
    tax_shell_id     = if (file.exists(shells_path)) yaml::read_yaml(shells_path)$shell_id else NULL,
    runscript        = if (file.exists(runscript_path)) {
      as.data.frame(data.table::fread(runscript_path, colClasses = 'character', na.strings = c('', 'NA')))
    } else NULL
  )
}



read_run_record <- function(run_dir) {

  #----------------------------------------------------------------------------
  # What a run recorded about itself, in one shape for runs with
  # run_metadata.yaml and for older runs (run_info.txt, tax_shells.yaml,
  # runscript.csv). Used by the -b checks and to follow the chain of inputs.
  #
  # Params:
  #   - run_dir (chr): the run folder
  #
  # Returns: (list) format ('run_metadata.yaml', 'run_info.txt' or 'none'),
  #   status, seed_offset, calib_sample, sim_sample, n_draws_per_record,
  #   disable_price_wedge, wedge_by_hours ('off' for runs made before the
  #   option), tax_shell_id, scenarios (list of named lists, one
  #   per runscript row), given (the -N, -A, -C interfaces as given), origin
  #   (the runs that made the NSECE data, ACS data and calibration; only in
  #   run_metadata.yaml). Fields a run did not record are NULL
  #----------------------------------------------------------------------------

  meta <- read_run_metadata(run_dir)
  if (!is.null(meta)) {
    settings <- meta$run$settings
    return(list(
      format              = RUN_METADATA_FILE,
      status              = meta$status,
      seed_offset         = settings$seed_offset,
      calib_sample        = settings$calib_sample_pct,
      sim_sample          = settings$sim_sample_pct,
      n_draws_per_record  = settings$draws_per_record,
      disable_price_wedge = if (is.null(settings$price_wedges)) NULL else !isTRUE(settings$price_wedges),
      wedge_by_hours      = settings$price_wedges_by_hours$setting %||% 'off',
      tax_shell_id        = meta$inputs$tax_shells$id,
      scenarios           = meta$run$scenarios,
      given               = NULL,
      origin              = list(nsece       = meta$inputs$nsece_interface,
                                 acs         = meta$inputs$acs_interface,
                                 calibration = meta$inputs$calibration_run_id)
    ))
  }

  legacy <- read_legacy_run_info(run_dir)
  if (is.null(legacy)) return(list(format = 'none'))
  field <- function(name) {
    value <- legacy$fields[[name]]
    if (is.null(value) || value %in% c('NULL', '')) NULL else value
  }
  # Runs before n_draws_per_record was a field have it only on the command
  # line (-n <val>); the default was 10
  n_draws <- field('n_draws_per_record')
  if (is.null(n_draws)) {
    n_draws <- '10'
    tokens <- strsplit(legacy$raw_command_line %||% '', '\\s+')[[1]]
    flag <- which(tokens %in% c('-n', '--n-draws-per-record'))
    if (length(flag) > 0 && flag[1] + 1 <= length(tokens)) n_draws <- tokens[flag[1] + 1]
  }
  scenarios <- if (is.null(legacy$runscript)) NULL else {
    lapply(seq_len(nrow(legacy$runscript)), function(i) {
      row <- as.list(legacy$runscript[i, , drop = FALSE])
      row[!vapply(row, is.na, logical(1))]
    })
  }
  list(
    format              = 'run_info.txt',
    status              = NULL,
    seed_offset         = field('seed_offset'),
    calib_sample        = field('calib_sample'),
    sim_sample          = field('sim_sample'),
    n_draws_per_record  = n_draws,
    disable_price_wedge = if (is.null(field('disable_price_wedge'))) NULL else identical(field('disable_price_wedge'), 'TRUE'),
    wedge_by_hours      = field('wedge_by_hours') %||% 'off',
    tax_shell_id        = legacy$tax_shell_id,
    scenarios           = scenarios,
    given               = list(nsece = field('nsece_interface'), acs = field('acs_interface'),
                               calibration = field('calibration_interface')),
    origin              = NULL
  )
}



find_run_dir <- function(run_id, roots) {

  #----------------------------------------------------------------------------
  # Folder of a run, looked up under each output root in turn.
  #
  # Params:
  #   - run_id (chr): run id (folder name)
  #   - roots (chr vec): output roots (--output-root first, then the shared one)
  #
  # Returns: (chr) the run folder, or NULL when no root holds it
  #----------------------------------------------------------------------------

  dirs <- file.path(unique(roots), run_id)
  dirs <- dirs[dir.exists(dirs)]
  if (length(dirs) == 0) NULL else dirs[1]
}



trace_interface_origin <- function(run_id, type, roots, max_depth = 20) {

  #----------------------------------------------------------------------------
  # The run that made the data another run holds: follows -N / -A / -C copies
  # back to the run that processed the NSECE or ACS data, or ran the
  # calibration. A run with run_metadata.yaml states the answer; older runs
  # are followed through their run_info.txt.
  #
  # Params:
  #   - run_id (chr): run whose estimation folder holds the data
  #   - type (chr): 'nsece', 'acs' or 'calibration'
  #   - roots (chr vec): output roots to look for run folders in
  #   - max_depth (int): longest chain followed
  #
  # Returns: (chr) id of the run that made the data. When the chain cannot be
  #   followed to its end (a run folder is gone or holds no metadata), the
  #   last run reached, marked ' (origin not recorded)'
  #----------------------------------------------------------------------------

  current <- as.character(run_id)
  for (step in seq_len(max_depth)) {
    run_dir <- find_run_dir(current, roots)
    record <- if (is.null(run_dir)) list(format = 'none') else read_run_record(run_dir)
    if (record$format == 'none') return(paste0(current, ' (origin not recorded)'))
    if (!is.null(record$origin)) return(record$origin[[type]] %||% paste0(current, ' (origin not recorded)'))
    given <- record$given
    # Interface hierarchy (resolve_interface_hierarchy(), config.R)
    source <- switch(type,
      nsece       = given$nsece %||% given$calibration %||% given$acs,
      acs         = given$calibration %||% given$acs,
      calibration = given$calibration
    )
    if (is.null(source) || identical(source, current)) return(current)
    current <- source
  }
  paste0(current, ' (origin not recorded)')
}



scenario_field <- function(scenario, column, default) {

  #----------------------------------------------------------------------------
  # One runscript column of a scenario recorded in metadata, with a default
  # when the column is absent or blank.
  #
  # Params:
  #   - scenario (list): one entry of run$scenarios (a runscript row)
  #   - column (chr): column name
  #   - default (chr): value when absent or blank
  #
  # Returns: (chr) value
  #----------------------------------------------------------------------------

  value <- scenario[[column]]
  if (is.null(value) || length(value) == 0 || is.na(value) || as.character(value) == '') {
    return(as.character(default))
  }
  as.character(value)
}



runscript_as_scenarios <- function(runscript) {

  #----------------------------------------------------------------------------
  # A runscript as a list of scenarios for the metadata file: every column of
  # every row (id, policies, years, phase-in), blank cells left out.
  #
  # Params:
  #   - runscript (df): the runscript
  #
  # Returns: (list) one named list per scenario
  #----------------------------------------------------------------------------

  runscript <- as.data.frame(runscript, stringsAsFactors = FALSE)
  lapply(seq_len(nrow(runscript)), function(i) {
    row <- lapply(runscript[i, , drop = FALSE], function(value) {
      if (is.na(value) || (is.character(value) && value == '')) return(NULL)
      if (is.numeric(value) && value == round(value) && abs(value) < 1e9) return(as.integer(value))
      if (is.factor(value)) return(as.character(value))
      value
    })
    row[!vapply(row, is.null, logical(1))]
  })
}



#------------------------------------------------------------------------------
# Counters of the running R process
#------------------------------------------------------------------------------

reset_run_counters <- function() {

  #----------------------------------------------------------------------------
  # Sets the session's solver and warning counters to zero.
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  .run_meta$solves <- list(scenario_years = 0L, solved = 0L, converged = 0L,
                           solver_fallbacks = 0L, not_converged = character(0))
  .run_meta$warnings <- list(count = 0L, distinct = character(0))
  invisible(NULL)
}



note_equilibrium_solve <- function(scenario_id, year, converged, solved = TRUE, fallback = FALSE) {

  #----------------------------------------------------------------------------
  # Counts one equilibrium of the run (one scenario in one year) for the
  # completion record.
  #
  # Params:
  #   - scenario_id (chr): scenario
  #   - year (int): simulation year
  #   - converged (lgl): equilibrium found
  #   - solved (lgl): FALSE when no solve was needed (same policies as the
  #       baseline: baseline prices used)
  #   - fallback (lgl): the Newton solver gave up and L-BFGS-B took over
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  if (is.null(.run_meta$solves)) reset_run_counters()
  s <- .run_meta$solves
  s$scenario_years <- s$scenario_years + 1L
  if (isTRUE(solved)) s$solved <- s$solved + 1L
  if (isTRUE(converged)) {
    s$converged <- s$converged + 1L
  } else {
    s$not_converged <- c(s$not_converged, paste(scenario_id %||% 'scenario', year))
  }
  if (isTRUE(fallback)) s$solver_fallbacks <- s$solver_fallbacks + 1L
  .run_meta$solves <- s
  invisible(NULL)
}



note_run_warning <- function(message, max_distinct = 5, max_chars = 300) {

  #----------------------------------------------------------------------------
  # Counts one R warning for the completion record and keeps the first few
  # distinct messages.
  #
  # Params:
  #   - message (chr): warning message
  #   - max_distinct (int): distinct messages kept
  #   - max_chars (int): characters kept of each message
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  if (is.null(.run_meta$warnings)) reset_run_counters()
  w <- .run_meta$warnings
  w$count <- w$count + 1L
  text <- substr(gsub('\\s+', ' ', paste(message, collapse = ' ')), 1, max_chars)
  if (!text %in% w$distinct && length(w$distinct) < max_distinct) w$distinct <- c(w$distinct, text)
  .run_meta$warnings <- w
  invisible(NULL)
}



solve_counts_for_metadata <- function(solves = .run_meta$solves) {

  #----------------------------------------------------------------------------
  # The solver counters as they are written to the file.
  #
  # Params:
  #   - solves (list): counters (reset_run_counters())
  #
  # Returns: (list) scenario_years (equilibria of the run), solved (of which
  #   needed a solve), converged, not_converged (count and the first 10),
  #   solver_fallbacks
  #----------------------------------------------------------------------------

  if (is.null(solves)) return(NULL)
  list(
    scenario_years      = as.integer(solves$scenario_years),
    solved              = as.integer(solves$solved),
    converged           = as.integer(solves$converged),
    not_converged       = length(solves$not_converged),
    not_converged_which = as.list(head(solves$not_converged, 10)),
    solver_fallbacks    = as.integer(solves$solver_fallbacks)
  )
}



warning_counts_for_metadata <- function(warnings = .run_meta$warnings) {

  #----------------------------------------------------------------------------
  # The warning counter as it is written to the file.
  #
  # Params:
  #   - warnings (list): counter (reset_run_counters())
  #
  # Returns: (list) count, first_distinct
  #----------------------------------------------------------------------------

  if (is.null(warnings)) return(list(count = 0L, first_distinct = list()))
  list(count = as.integer(warnings$count), first_distinct = as.list(warnings$distinct))
}



#------------------------------------------------------------------------------
# A run's own record: start, jobs of a SLURM array, end
#------------------------------------------------------------------------------

start_run_metadata <- function(run_dir, meta, scope = 'run') {

  #----------------------------------------------------------------------------
  # Writes a run's metadata file at the start of the run, with status
  # 'did not finish', and remembers the file for finish_run_metadata().
  #
  # Params:
  #   - run_dir (chr): the run folder
  #   - meta (list): metadata sections gathered by the caller (code, run,
  #       calibration, inputs, environment), with run_id and run_type
  #   - scope (chr): 'run' (a single-process run) or 'setup' (the setup job
  #       of a SLURM array, which does not end the run)
  #
  # Returns: (list) the metadata written (invisible)
  #----------------------------------------------------------------------------

  reset_run_counters()
  started <- Sys.time()
  .run_meta$run_dir <- run_dir
  .run_meta$scope   <- scope
  .run_meta$started <- started
  .run_meta$year    <- NULL
  .run_meta$ended   <- FALSE

  head_fields <- list(
    schema_version = RUN_METADATA_SCHEMA,
    run_id         = meta$run_id,
    run_type       = meta$run_type,
    execution      = if (scope == 'setup') 'slurm array (setup job, one job per year, finalize job)' else 'single process',
    status         = RUN_STATUS_UNFINISHED,
    completion     = list(
      started            = metadata_time(started),
      ended              = NULL,
      wall_time_seconds  = NULL,
      error              = NULL,
      equilibrium_solves = NULL,
      warnings           = NULL,
      peak_memory_mb     = NULL
    )
  )
  meta <- c(head_fields, meta[setdiff(names(meta), names(head_fields))])
  if (scope == 'setup') {
    meta$setup_job    <- start_job_record(started)
    meta$year_jobs    <- list()
    meta$finalize_job <- list(status = RUN_STATUS_NOT_STARTED)
  }
  try_update_run_metadata(run_dir, function(old) meta, create = TRUE)
}



start_job_record <- function(started = Sys.time()) {

  #----------------------------------------------------------------------------
  # Record of one job of a SLURM array as it starts.
  #
  # Params:
  #   - started (POSIXct): start time
  #
  # Returns: (list) job record with status 'did not finish'
  #----------------------------------------------------------------------------

  code <- collect_code_version('.')
  c(
    list(status = RUN_STATUS_UNFINISHED, started = metadata_time(started), ended = NULL,
         wall_time_seconds = NULL, error = NULL),
    collect_slurm_job(),
    list(code_commit = code$commit, code_uncommitted_changes = code$uncommitted_changes)
  )
}



finish_job_record <- function(record, status, error = NULL, with_solves = TRUE) {

  #----------------------------------------------------------------------------
  # Completes a job record at the end of the job.
  #
  # Params:
  #   - record (list): the job's record (start_job_record())
  #   - status (chr): 'completed' or 'failed'
  #   - error (chr): error message of a failed job
  #   - with_solves (lgl): the job solved equilibria (year jobs)
  #
  # Returns: (list) job record
  #----------------------------------------------------------------------------

  ended <- Sys.time()
  started <- .run_meta$started %||% parse_metadata_time(record$started)
  record$status <- status
  record$ended <- metadata_time(ended)
  record$wall_time_seconds <- as.integer(round(as.numeric(difftime(ended, started, units = 'secs'))))
  record['error'] <- list(error)
  if (with_solves) record$equilibrium_solves <- solve_counts_for_metadata()
  record$warnings <- warning_counts_for_metadata()
  record['peak_memory_mb'] <- list(get_peak_memory_mb())
  record
}



record_array_plan <- function(run_dir, years) {

  #----------------------------------------------------------------------------
  # SLURM setup job: lists the year jobs the array will run, each 'not
  # started', so that a year whose job never ran is visible in the file.
  #
  # Params:
  #   - run_dir (chr): the run folder
  #   - years (int vec): simulation years (one job each)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  try_update_run_metadata(run_dir, function(meta) {
    meta$year_jobs <- lapply(setNames(as.character(years), as.character(years)), function(y) {
      list(status = RUN_STATUS_NOT_STARTED)
    })
    meta
  })
  invisible(NULL)
}



start_array_job <- function(run_dir, scope, year = NULL) {

  #----------------------------------------------------------------------------
  # SLURM year or finalize job: writes the job's own record into the run's
  # metadata file with status 'did not finish' and remembers it for
  # finish_run_metadata(). Many year jobs do this at once; each changes only
  # its own entry of year_jobs, inside the file's lock.
  #
  # Params:
  #   - run_dir (chr): the run folder (made by the setup job)
  #   - scope (chr): 'year' or 'finalize'
  #   - year (int): simulation year of a year job
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  reset_run_counters()
  started <- Sys.time()
  .run_meta$run_dir <- run_dir
  .run_meta$scope   <- scope
  .run_meta$started <- started
  .run_meta$year    <- year
  .run_meta$ended   <- FALSE

  record <- start_job_record(started)
  try_update_run_metadata(run_dir, function(meta) {
    if (scope == 'year') {
      if (is.null(meta$year_jobs)) meta$year_jobs <- list()
      # Year jobs size the solver's worker pool from their own allocation
      record$solver_workers <- solver_default_workers()
      meta$year_jobs[[as.character(year)]] <- record
    } else {
      meta$finalize_job <- record
    }
    meta
  }, create = TRUE)
  invisible(NULL)
}



summarise_array_run <- function(meta, ended = Sys.time()) {

  #----------------------------------------------------------------------------
  # Overall record of a SLURM array run, set by the finalize job from the job
  # records: completed only if the setup job, every year job and the finalize
  # job completed. Solver counts are summed over the year jobs, warnings over
  # all jobs; peak memory is the largest of any job.
  #
  # Params:
  #   - meta (list): metadata with setup_job, year_jobs, finalize_job
  #   - ended (POSIXct): end time of the run
  #
  # Returns: (list) metadata with status and completion set
  #----------------------------------------------------------------------------

  job_status <- function(job) job$status %||% RUN_STATUS_NOT_STARTED
  year_status <- vapply(meta$year_jobs, job_status, character(1))
  not_done <- names(year_status)[year_status != RUN_STATUS_COMPLETED]
  problems <- c(
    if (!is.null(meta$setup_job) && job_status(meta$setup_job) != RUN_STATUS_COMPLETED) {
      paste0('setup job: ', job_status(meta$setup_job))
    },
    if (length(year_status) == 0) 'no year job recorded',
    if (length(not_done) > 0) {
      paste0('year jobs not completed: ', paste0(not_done, ' (', year_status[not_done], ')', collapse = ', '))
    },
    if (job_status(meta$finalize_job) != RUN_STATUS_COMPLETED) {
      paste0('finalize job: ', job_status(meta$finalize_job),
             if (!is.null(meta$finalize_job$error)) paste0(' (', meta$finalize_job$error, ')'))
    }
  )

  jobs <- c(list(meta$setup_job), unname(meta$year_jobs), list(meta$finalize_job))
  total <- function(records, field) {
    values <- unlist(lapply(records, function(r) r$equilibrium_solves[[field]]))
    if (is.null(values)) 0L else as.integer(sum(values))
  }
  distinct <- unique(unlist(lapply(jobs, function(r) r$warnings$first_distinct)))
  memory <- unlist(lapply(jobs, function(r) r$peak_memory_mb))
  started <- parse_metadata_time(meta$completion$started)

  meta$status <- if (length(problems) == 0) RUN_STATUS_COMPLETED else RUN_STATUS_FAILED
  meta$completion$ended <- metadata_time(ended)
  meta$completion['wall_time_seconds'] <- list(
    if (is.na(started)) NULL else as.integer(round(as.numeric(difftime(ended, started, units = 'secs'))))
  )
  meta$completion['error'] <- list(if (length(problems) == 0) NULL else paste(problems, collapse = '; '))
  meta$completion$equilibrium_solves <- list(
    scenario_years      = total(meta$year_jobs, 'scenario_years'),
    solved              = total(meta$year_jobs, 'solved'),
    converged           = total(meta$year_jobs, 'converged'),
    not_converged       = total(meta$year_jobs, 'not_converged'),
    not_converged_which = as.list(head(unlist(lapply(meta$year_jobs, function(r) r$equilibrium_solves$not_converged_which)), 10)),
    solver_fallbacks    = total(meta$year_jobs, 'solver_fallbacks')
  )
  meta$completion$warnings <- list(
    count          = as.integer(sum(unlist(lapply(jobs, function(r) r$warnings$count)))),
    first_distinct = as.list(head(distinct, 5))
  )
  meta$completion['peak_memory_mb'] <- list(if (is.null(memory)) NULL else as.integer(max(memory)))
  meta
}



finish_run_metadata <- function(status = RUN_STATUS_COMPLETED, error = NULL, whole_run = FALSE) {

  #----------------------------------------------------------------------------
  # Records how this R process ended, in the metadata file it started
  # (start_run_metadata() or start_array_job()). What is written depends on
  # what the process is:
  #   - a single-process run: the run's status and completion record
  #   - the setup job of a SLURM array: its job record; the run stays
  #     'did not finish' (a failed setup job fails the run)
  #   - a year job: its entry of year_jobs (a failed year job fails the run)
  #   - the finalize job: its job record and the status of the whole run
  # Does nothing when no file was started or the end was already recorded.
  #
  # Params:
  #   - status (chr): 'completed' or 'failed'
  #   - error (chr): error message of a failed run
  #   - whole_run (lgl): the process ends the whole run although it is a
  #       setup job (--setup-only or --acs-only under --slurm-phase setup)
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  run_dir <- .run_meta$run_dir
  if (is.null(run_dir) || isTRUE(.run_meta$ended)) return(invisible(NULL))
  .run_meta$ended <- TRUE
  scope <- .run_meta$scope
  year  <- .run_meta$year
  ended <- Sys.time()
  failed <- !identical(status, RUN_STATUS_COMPLETED)
  error_text <- if (is.null(error)) NULL else substr(trimws(gsub('\\s+', ' ', paste(error, collapse = ' '))), 1, 2000)

  try_update_run_metadata(run_dir, function(meta) {
    fail_run <- function(meta, what) {
      meta$status <- RUN_STATUS_FAILED
      meta$completion$ended <- metadata_time(ended)
      meta$completion['error'] <- list(paste0(what, error_text %||% 'no message'))
      meta
    }
    if (scope == 'setup') {
      meta$setup_job <- finish_job_record(meta$setup_job, status, error_text, with_solves = FALSE)
      if (failed) meta <- fail_run(meta, 'setup job failed: ')
    }
    if (scope == 'year') {
      key <- as.character(year)
      meta$year_jobs[[key]] <- finish_job_record(meta$year_jobs[[key]], status, error_text)
      if (failed) meta <- fail_run(meta, paste0('year ', key, ' job failed: '))
    }
    if (scope == 'finalize') {
      meta$finalize_job <- finish_job_record(meta$finalize_job, status, error_text, with_solves = FALSE)
      meta <- summarise_array_run(meta, ended)
    }
    if (scope == 'run' || (scope == 'setup' && whole_run && !failed)) {
      started <- .run_meta$started %||% parse_metadata_time(meta$completion$started)
      meta$status <- status
      meta$completion$ended <- metadata_time(ended)
      meta$completion$wall_time_seconds <- as.integer(round(as.numeric(difftime(ended, started, units = 'secs'))))
      meta$completion['error'] <- list(error_text)
      meta$completion$equilibrium_solves <- solve_counts_for_metadata()
      meta$completion$warnings <- warning_counts_for_metadata()
      meta$completion['peak_memory_mb'] <- list(get_peak_memory_mb())
    }
    meta
  })
  invisible(NULL)
}



install_run_metadata_handlers <- function() {

  #----------------------------------------------------------------------------
  # Makes the R session report to the metadata file: every R warning is
  # counted (and still printed as before), and an R error that stops the run
  # records status 'failed' with the error message before R exits with
  # status 1, as it does without the handler. Batch runs only.
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  globalCallingHandlers(warning = function(w) note_run_warning(conditionMessage(w)))
  options(error = function() {
    try(finish_run_metadata(RUN_STATUS_FAILED, error = geterrmessage()), silent = TRUE)
    cat('Execution halted\n', file = stderr())
    quit(save = 'no', status = 1, runLast = FALSE)
  })
  invisible(NULL)
}
