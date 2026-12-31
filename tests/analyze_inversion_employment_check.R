#------------------------------------------------------------------------------
# analyze_inversion_employment_check.R
#
# Model check of the inversion calibration's employment model
# (calib_employment_model_check()), run on a finished calibration's saved
# files instead of inside the calibration (--calib-emp-check does the same
# there; on the full ACS it takes hours of CPU, so it is better run apart,
# with more CPUs): other learners and feature challengers against the
# calibration's boosted trees on the same household-grouped folds.
#
# Usage (sbatch, from the repo root):
#   Rscript tests/analyze_inversion_employment_check.R <estimation data dir> <year> <out rds> [repeats] [settings rds]
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- args[1]; year <- args[2]; out_path <- args[3]
repeats <- if (length(args) >= 4) as.integer(args[4]) else 3L

data <- readRDS(file.path(data_dir, paste0('calibration_inner_data_', year, '.rds')))
saved <- readRDS(file.path(data_dir, paste0('calibration_inversion_', year, '.rds')))$employment
fam <- calib_inversion_family_table(data, intersect(CALIB_INVERSION_EMP_KNOWN_FEATURES, names(data[[1]]$Z)))
rm(data)
if (!identical(fam$family, saved$family$family) || !isTRUE(all.equal(fam$w, saved$family$w))) {
  stop('The saved employment model is not on the families of the saved inner-loop data.')
}

# The calibration's model, rebuilt from what it saved: design, folds, settings
control <- calib_inner_control(list())
emp <- list(
  x = calib_build_design(fam$Z, saved$features)$x, features = saved$features, fold = saved$family$fold,
  params = saved$params,
  base_params = list(objective = 'multi:softprob', num_class = 3, eval_metric = 'mlogloss',
                     eta = control$emp_eta, subsample = control$emp_subsample,
                     colsample_bytree = control$emp_colsample, lambda = control$emp_reg_lambda,
                     nthread = control$nthread)
)
if (!identical(emp$fold, calib_grouped_folds(fam$hh, control$emp_folds, control$seed))) {
  stop('The saved folds are not the folds of the default control settings.')
}
scale_fit <- list(P = as.matrix(saved$family[, c('P.none', 'P.pt', 'P.ft')]))

# Optional 5th argument: an rds with settings already chosen for the feature
# sets (named list; each max_depth, min_child_weight, n_rounds), which skips
# their re-tuning
retuned <- if (length(args) >= 5) readRDS(args[5]) else NULL

cat('Employment-model check:', length(fam$y), 'families,', repeats, 'repeats,', control$emp_cv_workers, 'workers\n')
t0 <- Sys.time()
# Challengers: the sets of CALIB_INVERSION_EMP_CHALLENGERS not already in the
# model. Besides them: the model without its wage feature (how much the wage
# adds), and, when the cross-validation stopped at its cap on boosting
# rounds, the model at twice the cap
challengers <- purrr::keep(lapply(CALIB_INVERSION_EMP_CHALLENGERS, setdiff, saved$features), ~ length(.x) > 0)
wage_feature <- intersect(c('pc_hourly_earnings_pred', 'pc_hourly_earnings'), saved$features)
check <- calib_employment_model_check(
  fam, emp, scale_fit, repeats = repeats, challengers = challengers,
  removals = if (length(wage_feature) > 0) list(without_wage = wage_feature) else list(),
  more_rounds = if (saved$params$n_rounds >= control$emp_max_rounds) 2L * control$emp_max_rounds else NULL,
  retuned_settings = retuned
)
check$minutes <- as.numeric(difftime(Sys.time(), t0, units = 'mins'))
saveRDS(check, out_path)
options(width = 220)
print(check$learners, digits = 5)
print(check$challengers, digits = 5)
print(check$more_rounds, digits = 5)
cat(sprintf('Done in %.1f minutes\n', check$minutes))
