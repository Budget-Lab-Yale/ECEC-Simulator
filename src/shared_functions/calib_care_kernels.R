#------------------------------------------------------------------------------
# calib_care_kernels.R
#
# Loader of the compiled kernels of the calibration inner loop
# (src/shared_functions/cpp/calib_care_kernels.cpp): the care gradients
# (only children and pairs), tree traversal (leaf ids), tree margins, the
# block moments of the constants solver, and the leaf values of the
# frozen-structure replays. The kernels are compiled with Rcpp::sourceCpp()
# the first time they are needed in an R session
# (~10-20 s); if compilation fails (no compiler, Rcpp missing) the inner loop
# falls back to its R code, which gives the same results up to
# floating-point rounding but is several times slower.
#
# Called from: fit_calibration_care.R, fit_calibration_employment.R,
#   fit_calibration_inner.R, fit_calibration_trees.R
#------------------------------------------------------------------------------



calib_kernel_cache <- new.env()



calib_care_kernels <- function(cpp_file = getOption('ecec_calib_kernel_file', NULL)) {

  #----------------------------------------------------------------------------
  # Compiled kernels, compiled once per session.
  #
  # Params:
  #   - cpp_file (chr): kernel source; NULL = option ecec_calib_kernel_file,
  #       else src/shared_functions/cpp/calib_care_kernels.cpp found from the
  #       working directory or up to three levels above it (tests run in
  #       tests/testthat)
  #
  # Returns: (list) pair_gradients, child_gradients, tree_leaves,
  #   tree_margin, logit_block, round_leaf_values (functions
  #   calib_pair_gradients_cpp(), calib_child_gradients_cpp(),
  #   calib_tree_leaves_cpp(), calib_tree_margin_cpp(),
  #   calib_logit_block_cpp(), calib_round_leaf_values_cpp()), or NULL when
  #   the kernels are unavailable (R fallback)
  #----------------------------------------------------------------------------

  if (exists('kernels', envir = calib_kernel_cache, inherits = FALSE)) {
    return(get('kernels', envir = calib_kernel_cache))
  }
  kernels <- NULL
  if (is.null(cpp_file)) {
    rel <- file.path('src', 'shared_functions', 'cpp', 'calib_care_kernels.cpp')
    cand <- file.path(c('.', '..', file.path('..', '..'), file.path('..', '..', '..')), rel)
    cpp_file <- c(cand[file.exists(cand)], rel)[1]
  }
  if (!file.exists(cpp_file)) {
    warning('calib_care_kernels: ', cpp_file, ' not found (run from the repo root); ',
            'using the slower R code.')
  } else if (!requireNamespace('Rcpp', quietly = TRUE)) {
    warning('calib_care_kernels: package Rcpp not installed; using the slower R code.')
  } else {
    cat('  Compiling calibration kernels (', cpp_file, ')\n', sep = '')
    env <- new.env()
    ok <- tryCatch({
      Rcpp::sourceCpp(cpp_file, env = env, rebuild = FALSE)
      TRUE
    }, error = function(e) {
      warning('calib_care_kernels: compilation failed (', conditionMessage(e),
              '); using the slower R code.')
      FALSE
    })
    if (ok) {
      kernels <- list(pair_gradients = env$calib_pair_gradients_cpp,
                      child_gradients = env$calib_child_gradients_cpp,
                      tree_leaves = env$calib_tree_leaves_cpp,
                      tree_margin = env$calib_tree_margin_cpp,
                      logit_block = env$calib_logit_block_cpp,
                      round_leaf_values = env$calib_round_leaf_values_cpp)
    }
  }
  assign('kernels', kernels, envir = calib_kernel_cache)
  kernels
}



calib_kernels_for <- function(control) {

  #----------------------------------------------------------------------------
  # Compiled kernels if the inner-loop control asks for them, with the
  # thread count of the row-wise kernels (results do not depend on it).
  #
  # Params:
  #   - control (list): inner-loop control (compiled_kernels, kernel_threads)
  #
  # Returns: (list) calib_care_kernels() plus element threads (int), or
  #   NULL (R code)
  #----------------------------------------------------------------------------

  if (isFALSE(control$compiled_kernels)) return(NULL)
  kernels <- calib_care_kernels()
  if (!is.null(kernels)) kernels$threads <- max(1L, as.integer(control$kernel_threads %||% 1L))
  kernels
}
