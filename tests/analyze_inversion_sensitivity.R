#------------------------------------------------------------------------------
# analyze_inversion_sensitivity.R
#
# Sensitivity of the inversion calibration to the employment model's feature
# list, on a finished calibration's saved files: the employment model is fit
# again without the named features (same CV, out-of-fold scores, scale,
# group constants, bins by the same rule), the preferences are inverted on
# the saved care targets, and (beta, rho, lambda) are searched again. Nothing
# is exported; the calibration's own files are not touched.
#
# Usage (sbatch, from the repo root):
#   Rscript tests/analyze_inversion_sensitivity.R <estimation data dir> <year> <out rds> <feature to drop>[,<feature>...]
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- args[1]; year <- args[2]; out_path <- args[3]
drop <- strsplit(args[4], ',')[[1]]
features <- setdiff(CALIB_INVERSION_EMP_FEATURES, drop)
stopifnot(length(features) == length(CALIB_INVERSION_EMP_FEATURES) - length(drop))
cat('Employment features:', paste(features, collapse = ', '), '\n')

data <- readRDS(file.path(data_dir, paste0('calibration_inner_data_', year, '.rds')))
inv_targets <- readRDS(file.path(data_dir, paste0('calibration_inversion_targets_', year, '.rds')))
base <- readRDS(file.path(data_dir, paste0('calibration_inversion_', year, '.rds')))
targets <- base$targets

fam <- calib_inversion_family_table(data, features)
groups <- sort(unique(fam$group))
t0 <- Sys.time()
emp <- fit_inversion_employment(fam$Z, fam$y, fam$w, fam$hh, features)
sc <- calib_fit_employment_scale(emp$F, fam$y, fam$w, fam$group, groups)
cat(sprintf('boosted trees: depth %d, min child weight %g, %d rounds | held-out LL %.5f | s %.4f | LL after scale %.5f | %.1f min\n',
            emp$params$max_depth, emp$params$min_child_weight, emp$params$n_rounds, sc$loglik_raw, sc$s, sc$loglik,
            as.numeric(difftime(Sys.time(), t0, units = 'mins'))))
print(emp$cv)
dec <- calib_emp_calibration_table(sc$P, fam$y, fam$w, fam$hh, calib_weighted_bins(sc$P[, 2] + sc$P[, 3], fam$w, 10),
                                   'after scale | decile of predicted work')
print(dec, digits = 4)
bins_needed <- any(abs(dec$z) > 2)
bins <- calib_fit_employment_bins(emp$F, sc$s, fam$y, fam$w, fam$group, groups, sc$P[, 2] + sc$P[, 3])
cat('bins by the rule:', bins_needed, '\n')

run <- function(P, label) {
  tg <- inv_targets
  for (type in names(data)) {
    idx <- match(calib_inversion_rows(data[[type]], type)$family, fam$family)
    p <- P[idx, , drop = FALSE]
    p[is.na(idx), ] <- 1 / 3
    tg[[type]]$p_emp <- unname(p)
  }
  cat('Search:', label, '\n')
  res <- calibrate_outer_inversion(data, tg, targets, CALIB_DEFAULT_START, tol = CALIB_OUTER_STOP_TOL)
  got <- unlist(res$elasticities[names(targets)])
  s <- calib_inversion_summary(predict_calibration_inner(res$fit, data), data)
  two <- list()
  if (res$err >= CALIB_OUTER_STOP_TOL) {
    for (free in names(targets)[2:1]) {
      r2 <- calibrate_outer_inversion(data, tg, targets[setdiff(names(targets), free)], res$par, tol = 1e-10, fixed_lambda = 1)
      two[[paste('free', free)]] <- c(r2$par, unlist(r2$elasticities[names(targets)]))
    }
  }
  cat(sprintf('%s: beta %.6g rho %.5f lambda %.5f | (a) %.4f (b) %.4f (c) %.4f | err %.3g | binding: %s | uncertainty %.4f | cost gap %.0f\n',
              label, res$par[['beta']], res$par[['rho']], res$par[['lambda']], got[1], got[2], got[3], res$err,
              paste(res$binding, collapse = ', '), s$uncertainty, s$cost_gap[['all']]))
  print(two)
  print(as.data.frame(s$by_income), digits = 4)
  list(label = label, par = res$par, elasticities = got, err = res$err, binding = res$binding, summary = s,
       two_target_solutions = two)
}
out <- list(dropped = drop, features = features, cv = emp$cv, params = emp$params, s = sc$s,
            loglik_heldout_raw = sc$loglik_raw, loglik = sc$loglik, deciles = dec, bins_needed = bins_needed,
            by_rule = run(if (bins_needed) bins$P else sc$P, if (bins_needed) 'with bins (rule)' else 'scale and group constants (rule)'),
            other = run(if (bins_needed) sc$P else bins$P, if (bins_needed) 'without bins' else 'with bins'))
saveRDS(out, out_path)
