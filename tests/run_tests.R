#------------------------------------------------------------------------------
# run_tests.R
#
# Runs the testthat suite in tests/testthat. Sources src/shared_functions so
# tests exercise the same code the model uses.
#
# Usage (from the repo root):  Rscript tests/run_tests.R
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
  library(testthat)
})

for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) {
  source(f)
}

results <- test_dir('tests/testthat', reporter = 'summary', stop_on_failure = FALSE)
df <- as.data.frame(results)
n_fail <- sum(df$failed) + sum(df$error)
cat(sprintf('\nTests: %d expectations passed, %d failed/errored, %d skipped\n',
            sum(df$nb) - n_fail, n_fail, sum(df$skipped)))
if (n_fail > 0) quit(status = 1)
