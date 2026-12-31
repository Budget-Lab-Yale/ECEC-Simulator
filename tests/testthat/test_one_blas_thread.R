#------------------------------------------------------------------------------
# test_one_blas_thread.R
#
# with_one_blas_thread(): the regressions of processing run on one
# linear-algebra thread, so the tax-state table does not depend on the CPU
# count of the job; the thread setting is put back afterwards.
#------------------------------------------------------------------------------

test_that('the expression runs on one thread, its value is returned, and the setting is put back', {
  skip_if_not_installed('RhpcBLASctl')
  before <- RhpcBLASctl::omp_get_max_threads()
  inside <- NULL
  value <- with_one_blas_thread({
    inside <- RhpcBLASctl::omp_get_max_threads()
    21 * 2
  })
  expect_equal(value, 42)
  expect_equal(inside, 1)
  expect_equal(RhpcBLASctl::omp_get_max_threads(), before)
  # Put back after an error too
  expect_error(with_one_blas_thread(stop('boom')), 'boom')
  expect_equal(RhpcBLASctl::omp_get_max_threads(), before)
})



test_that('the regressions whose last digits moved with the CPU count are the ones pinned', {
  src <- function(...) paste(readLines(test_path('..', '..', 'src', ...)), collapse = '\n')
  flat <- function(x) gsub('\\s+', ' ', x)
  expect_match(flat(src('1_processing', '1a_nsece_processing.R')), 'with_one_blas_thread({ fit <- lm(', fixed = TRUE)
  expect_match(flat(src('1_processing', '1b_acs_processing.R')), 'with_one_blas_thread({ model <- selection(', fixed = TRUE)
})
