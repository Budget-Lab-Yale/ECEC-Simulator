#------------------------------------------------------------------------------
# analyze_calib_speed.R
#
# Runtime profile of the redesigned calibration's inner loop on real data:
# a reference fit (tree-structure selection) and/or one frozen-structure
# outer evaluation (fit + calib_elasticities()), each under Rprof. Saves the
# reference fit (for later frozen runs), the frozen fit's elasticities and
# key quantities (for before/after comparisons), and Rprof summaries.
#
# Usage (compute node / sbatch):
#   Rscript tests/analyze_calib_speed.R <calibration_inner_data_<year>.rds> <out_dir> \
#     <mode: ref | frozen | both | const> <tag> [nthread] [ref_fit.rds | none] [workers]
# (const: one constants-only fit of the reference-point grid, beta 1e-3,
# rho 0.05, lambda 0.5)
# (mode ref saves the reference fit as <out_dir>/ref_fit_<tag>.rds)
# The reference point is beta 1.39e-4, rho 0.108, lambda 0.83; the frozen
# evaluation is at beta 1.5e-4, rho 0.10, lambda 0.80.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
data_path <- args[1]
out_dir <- args[2]
mode <- args[3]
tag <- args[4]
nthread <- if (length(args) >= 5) as.integer(args[5]) else 1L
ref_path <- if (length(args) >= 6 && args[6] != 'none') args[6] else file.path(out_dir, 'ref_fit.rds')
# Optional: worker processes / kernel threads (default: SLURM CPUs)
if (length(args) >= 7) options(ecec_calib_workers = as.integer(args[7]))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
options(ecec_num_threads = nthread)

ref_pt <- c(beta = 1.39e-4, rho = 0.108, lambda = 0.83)
ev_pt <- c(beta = 1.5e-4, rho = 0.10, lambda = 0.80)

data <- readRDS(data_path)
cat('Data loaded:', paste(names(data), sapply(data, function(d) nrow(d$NI)), collapse = ', '), '\n')



profile_block <- function(label, expr_fn) {

  #----------------------------------------------------------------------------
  # Runs expr_fn() under Rprof and writes the self / total summaries.
  #
  # Params:
  #   - label (chr): file label
  #   - expr_fn (function): code to run
  #
  # Returns: the value of expr_fn(), with attribute 'elapsed' (seconds)
  #----------------------------------------------------------------------------

  prof <- file.path(out_dir, paste0('rprof_', tag, '_', label, '.out'))
  Rprof(prof, interval = 0.05, memory.profiling = FALSE)
  t0 <- Sys.time()
  val <- expr_fn()
  el <- as.numeric(difftime(Sys.time(), t0, units = 'secs'))
  Rprof(NULL)
  s <- summaryRprof(prof)
  sink(file.path(out_dir, paste0('profile_', tag, '_', label, '.txt')))
  cat(label, ': elapsed', round(el, 1), 's\n\n== by.self (top 40) ==\n')
  print(head(s$by.self, 40))
  cat('\n== by.total (top 60) ==\n')
  print(head(s$by.total, 60))
  sink()
  cat(sprintf('[%s] %s: %.1f s\n', tag, label, el))
  attr(val, 'elapsed') <- el
  val
}



if (mode %in% c('ref', 'both')) {
  ref <- profile_block('ref_fit', function() {
    fit_calibration_inner(data, ref_pt[['beta']], ref_pt[['rho']], ref_pt[['lambda']])
  })
  print(ref$timing)
  el_ref <- profile_block('ref_elasticities', function() calib_elasticities(ref, data, margins = ref$margins))
  saveRDS(ref, file.path(out_dir, paste0('ref_fit_', tag, '.rds')))
  saveRDS(el_ref[c('center_participation', 'center_hours', 'employment_cost', 'hours_income', 'levels')],
          file.path(out_dir, paste0('ref_elasticities_', tag, '.rds')))
  ref_path <- file.path(out_dir, paste0('ref_fit_', tag, '.rds'))
}

if (mode == 'const') {
  # Constants-only fit as in the reference-point grid of
  # run_calibration_redesign() (care rounds 0, full employment CV)
  cf <- profile_block('const_fit', function() {
    fit_calibration_inner(data, 1e-3, 0.05, 0.5, control = list(max_rounds = 0))
  })
  print(cf$timing)
  print(cf$emp$cv)
}

if (mode %in% c('frozen', 'both')) {
  if (!exists('ref')) ref <- readRDS(ref_path)
  fz <- profile_block('frozen_fit', function() {
    fit_calibration_inner(data, ev_pt[['beta']], ev_pt[['rho']], ev_pt[['lambda']], structure = ref)
  })
  print(fz$timing)
  el <- profile_block('frozen_elasticities', function() calib_elasticities(fz, data, margins = fz$margins))
  out <- list(
    elasticities = el[c('center_participation', 'center_hours', 'employment_cost', 'hours_income', 'levels')],
    constants = fz$constants, delta_emp = fz$delta_emp, care_leafval = fz$care$leafval,
    emp_leafval = fz$emp$leafval, tv = fz$care$tv, ll = fz$care$ll, exactness = fz$exactness,
    timing = fz$timing, elapsed_fit = attr(fz, 'elapsed'), elapsed_el = attr(el, 'elapsed')
  )
  saveRDS(out, file.path(out_dir, paste0('frozen_result_', tag, '.rds')))
  print(unlist(out$elasticities[1:4]))
}
cat('Done.\n')
