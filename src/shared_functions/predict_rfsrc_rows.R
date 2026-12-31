#------------------------------------------------------------------------------
# predict_rfsrc_rows.R
#
# Predictions of the care chain's rfsrc forest (stage C1), one core per
# forest evaluation, optionally over several worker processes.
#
# Why one core: with several threads rfsrc adds the trees' class frequencies
# in the order its threads finish, and the probabilities differ in the last
# digit from run to run (hre2/v2dev_review/repro_enrollment). That is about
# the trees of one row. Rows are independent of each other: a row's
# prediction is its own path down each tree, averaged over the trees in tree
# order. So the rows can be split over worker processes, each predicting its
# share on one core, and every row gets the bits it gets in one process.
#
# Workers are used only when option ecec_rfsrc_workers is set above 1 (1b
# sets it around the per-state predictions of the inversion calibration,
# which are most of the forest's work there). Without it the forest predicts
# in this process, as before. One difference the caller must allow for: an
# in-process predict() draws a seed from R's random number stream and the
# worker path does not, so the stream is not advanced. 1b puts the stream
# back after the per-state block either way.
#
# Called from: predict_ecec_model() (predict_ecec_stage.R)
#------------------------------------------------------------------------------

# Worker pool of the forest predictions and the forest the workers hold
.rfsrc_pool <- new.env(parent = emptyenv())

# Rows below which a call is not worth sending to workers
RFSRC_WORKER_MIN_ROWS <- 20000L



rfsrc_predict_workers <- function() {

  #----------------------------------------------------------------------------
  # Worker processes for forest predictions: option ecec_rfsrc_workers, else 1
  # (predict in this process). Always 1 when ecec_num_threads is 1 (the
  # model-selection harness predicts inside forked workers).
  #
  # Params: none
  #
  # Returns: (int) workers
  #----------------------------------------------------------------------------

  if (identical(as.integer(getOption('ecec_num_threads', NA)), 1L)) return(1L)
  w <- suppressWarnings(as.integer(getOption('ecec_rfsrc_workers', 1L)))
  if (is.na(w) || w < 1) w <- 1L
  w
}



get_rfsrc_cluster <- function(n_workers) {

  #----------------------------------------------------------------------------
  # The pool of forest-prediction workers, started on first use. NULL when
  # they cannot be started (the forest then predicts in this process).
  #
  # Params:
  #   - n_workers (int): worker processes
  #
  # Returns: (cluster or NULL)
  #----------------------------------------------------------------------------

  if (n_workers < 2 || isTRUE(.rfsrc_pool$failed)) return(NULL)
  if (!is.null(.rfsrc_pool$cl) && identical(.rfsrc_pool$n_workers, n_workers)) return(.rfsrc_pool$cl)
  stop_rfsrc_cluster()

  # Starting a cluster draws a random port number: put the stream back
  had_seed <- exists('.Random.seed', envir = globalenv())
  old_seed <- if (had_seed) get('.Random.seed', envir = globalenv())
  on.exit({
    if (had_seed) {
      assign('.Random.seed', old_seed, envir = globalenv())
    } else if (exists('.Random.seed', envir = globalenv())) {
      rm('.Random.seed', envir = globalenv())
    }
  }, add = TRUE)

  cl <- tryCatch({
    old_env <- Sys.getenv(c('OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS', 'RF_CORES'), unset = NA)
    Sys.setenv(OMP_NUM_THREADS = '1', OPENBLAS_NUM_THREADS = '1', RF_CORES = '1')
    on.exit({
      for (nm in names(old_env)) {
        if (is.na(old_env[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, as.list(old_env[nm]))
      }
    }, add = TRUE)
    cl <- parallel::makePSOCKcluster(n_workers)
    parallel::clusterEvalQ(cl, {
      suppressPackageStartupMessages(library(randomForestSRC))
      options(rf.cores = 1L)
      NULL
    })
    cl
  }, error = function(e) {
    cat('  Note: forest prediction workers could not be started (', conditionMessage(e),
        '); predicting in this process.\n', sep = '')
    NULL
  })

  if (is.null(cl)) {
    .rfsrc_pool$failed <- TRUE
    return(NULL)
  }
  .rfsrc_pool$cl <- cl
  .rfsrc_pool$n_workers <- n_workers
  .rfsrc_pool$model <- NULL
  cl
}



stop_rfsrc_cluster <- function() {

  #----------------------------------------------------------------------------
  # Stops the forest-prediction workers, if any.
  #
  # Params: none
  #
  # Returns: nothing (side effects only)
  #----------------------------------------------------------------------------

  if (!is.null(.rfsrc_pool$cl)) {
    try(parallel::stopCluster(.rfsrc_pool$cl), silent = TRUE)
  }
  .rfsrc_pool$cl <- NULL
  .rfsrc_pool$n_workers <- NULL
  .rfsrc_pool$model <- NULL
}



predict_rfsrc_rows <- function(model, newdata,
                               min_rows = getOption('ecec_rfsrc_min_rows', RFSRC_WORKER_MIN_ROWS)) {

  #----------------------------------------------------------------------------
  # predict(model, newdata)$predicted of an rfsrc forest on one core per
  # forest evaluation: in this process, or with rfsrc_predict_workers() > 1
  # and at least min_rows rows, split in row order over worker processes.
  # Same values either way (rows are predicted independently).
  #
  # Params:
  #   - model (rfsrc): fitted forest
  #   - newdata (df): rows to predict, factors already built
  #   - min_rows (int): fewest rows sent to workers (option
  #       ecec_rfsrc_min_rows, else RFSRC_WORKER_MIN_ROWS)
  #
  # Returns: (matrix) predicted class probabilities, rows as newdata
  #----------------------------------------------------------------------------

  n <- nrow(newdata)
  n_workers <- rfsrc_predict_workers()
  cl <- if (n_workers > 1 && n >= min_rows) get_rfsrc_cluster(n_workers)

  if (is.null(cl)) {
    # Always one core; the option is put back on exit
    old_opt <- options(rf.cores = 1L)
    on.exit(options(old_opt), add = TRUE)
    return(predict(model, newdata = newdata)$predicted)
  }

  # The workers keep the forest between calls
  if (is.null(.rfsrc_pool$model) || !identical(.rfsrc_pool$model, model)) {
    parallel::clusterCall(cl, function(m) {
      assign('.rfsrc_worker_model', m, envir = globalenv())
      NULL
    }, model)
    .rfsrc_pool$model <- model
  }

  # Contiguous row blocks, in order. Factor columns keep all their levels in
  # every block
  chunks <- parallel::splitIndices(n, n_workers)
  chunks <- chunks[lengths(chunks) > 0]
  worker_fn <- function(block) {
    options(rf.cores = 1L)
    predict(get('.rfsrc_worker_model', envir = globalenv()), newdata = block)$predicted
  }
  environment(worker_fn) <- globalenv()
  parts <- parallel::clusterApply(cl, lapply(chunks, function(rows) newdata[rows, , drop = FALSE]), worker_fn)
  do.call(rbind, parts)
}
