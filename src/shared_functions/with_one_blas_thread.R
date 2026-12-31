with_one_blas_thread <- function(expr) {

  #----------------------------------------------------------------------------
  # Evaluates an expression with the linear-algebra library on one thread,
  # then puts the thread count back. The library (OpenBLAS through FlexiBLAS,
  # threaded with OpenMP) splits its sums across threads, so the last digits
  # of a least-squares fit depend on the number of CPUs of the job. Run on
  # one thread, the result is the same on any allocation.
  #
  # Params:
  #   - expr (expression): code to evaluate (lazily, inside the one-thread
  #       setting)
  #
  # Returns: the value of expr
  #----------------------------------------------------------------------------

  if (!requireNamespace('RhpcBLASctl', quietly = TRUE)) {
    stop('Package RhpcBLASctl is not installed. It pins the regressions of processing to one thread so that ',
         'their results do not depend on the CPU count.\n',
         '  Next step: install.packages(\'RhpcBLASctl\') and rerun.')
  }
  old_threads <- RhpcBLASctl::omp_get_max_threads()
  RhpcBLASctl::omp_set_num_threads(1)
  on.exit(RhpcBLASctl::omp_set_num_threads(old_threads), add = TRUE)
  force(expr)
}
