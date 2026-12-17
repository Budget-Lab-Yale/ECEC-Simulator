#------------------------------------------------------------------------------
# debug_calib_emp_income.R
#
# Does target (b) stay small because the employment preferences alpha^E(Z)
# cannot absorb income? The old calibration inverted one alpha per family and
# choice, so baseline employment probabilities equal the data's whatever beta
# is, and (b) grows with beta. Here alpha^E is a function of Z (no income), so
# income enters employment only through beta u(NI); a larger beta makes the
# predicted employment probabilities more extreme (smaller p(1 - p)) and (b)
# stops growing. Test: refit with the family's own income when not working
# and its income gain from full-time work added to Z, at several beta.
#
# Usage: Rscript tests/debug_calib_emp_income.R <calibration_inner_data.rds> <out_dir>
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(tidyverse); library(data.table)})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)
args <- commandArgs(trailingOnly = TRUE)
data <- readRDS(args[1]); out_dir <- args[2]

# Income features: Y = NI + C + B by employment nest (first column of each nest)
add_income <- function(data) {
  for (type in names(data)) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    Y <- d$NI + d$C + B
    y_none <- Y[, which(catalog$employment_choice == 'none')[1]]
    y_ft   <- Y[, which(catalog$employment_choice == 'ft')[1]]
    d$Z$y_none_k <- y_none / 1000
    d$Z$gain_ft_k <- (y_ft - y_none) / 1000
    data[[type]] <- d
  }
  data
}

spread <- function(fit, data) {
  pred <- predict_calibration_inner(fit, data, margins = fit$margins)
  s <- 0; w <- 0
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]; keep <- !d$caregiver
    P <- pred[[type]]$probs$p_emp; pw <- P[, 'pt'] + P[, 'ft']
    s <- s + sum((d$w_emp * pw * (1 - pw))[keep]); w <- w + sum(d$w_emp[keep])
  }
  s / w
}

runs <- tribble(
  ~label,                 ~income, ~beta,     ~rho,   ~lambda,
  'income, old params',   TRUE,    2.232e-4,  0.0444, 1,
  'income, beta 1e-3',    TRUE,    1e-3,      0.0444, 1,
  'no income, beta 1e-3', FALSE,   1e-3,      0.0444, 1
)
res <- list()
data_inc <- add_income(data)
for (i in seq_len(nrow(runs))) {
  r <- runs[i, ]
  dd <- if (r$income) data_inc else data
  cat('\n===', r$label, '===\n')
  fit <- fit_calibration_inner(dd, r$beta, r$rho, r$lambda)
  el <- calib_elasticities(fit, dd, margins = fit$margins)
  res[[i]] <- tibble(label = r$label, beta = r$beta, rho = r$rho, lambda = r$lambda,
                     a = el$center_participation, b = el$employment_cost, c = el$hours_income,
                     spread = spread(fit, dd))
  print(bind_rows(res), width = 200)
  saveRDS(bind_rows(res), file.path(out_dir, 'debug_calib_emp_income.rds'))
}
cat('\nReference (debug_calib_target_b): no income, old params -> (a) -1.002 (b) -0.060 (c) -0.013, spread 0.109\n')
