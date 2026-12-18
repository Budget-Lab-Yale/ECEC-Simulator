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
# Usage: Rscript tests/debug_calib_emp_income.R <calibration_inner_data.rds> <out_dir> [income | wage <acs_parent_units.csv> | earnings <acs_parent_units.csv>]
#------------------------------------------------------------------------------

suppressPackageStartupMessages({library(tidyverse); library(data.table)})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)
args <- commandArgs(trailingOnly = TRUE)
data <- readRDS(args[1]); out_dir <- args[2]

# Caregiver's potential hourly wage (observed, or Heckman for parents without
# past-year earnings; 1b hourly_earnings1/2), from the interface's parent units
add_wage <- function(data, pu_path) {
  pu <- fread(pu_path, select = c('hh_id', 'parent_unit_id', 'primary_caregiver',
                                  'hourly_earnings1', 'hourly_earnings2'))
  pu <- unique(pu, by = c('hh_id', 'parent_unit_id'))
  pu[, wage_pc := fifelse(primary_caregiver == 1, hourly_earnings1, hourly_earnings2)]
  for (type in names(data)) {
    d <- data[[type]]
    k <- match(paste(d$units$hh_id, d$units$parent_unit_id), paste(pu$hh_id, pu$parent_unit_id))
    w <- pu$wage_pc[k]
    cat(type, ': wage missing for', sum(is.na(w)), 'rows (', sum(is.na(w) & !d$caregiver), 'non-caregiver-unit)\n')
    w[is.na(w)] <- median(w, na.rm = TRUE)
    d$Z$log_wage_pc <- log(pmax(w, 1))
    data[[type]] <- d
  }
  data
}

# Caregiver's potential pre-tax earnings in full-time and part-time work
# (1b earnings1/2 by employment_choice: own wage x own past hours and weeks,
# or the Heckman wage for parents without past-year earnings)
add_earnings <- function(data, pu_path) {
  pu <- fread(pu_path, select = c('hh_id', 'parent_unit_id', 'primary_caregiver',
                                  'employment_choice', 'earnings1', 'earnings2'))
  pu[, e_pc := fifelse(primary_caregiver == 1, earnings1, earnings2)]
  wide <- dcast(pu, hh_id + parent_unit_id ~ employment_choice, value.var = 'e_pc', fun.aggregate = function(x) x[1])
  for (type in names(data)) {
    d <- data[[type]]
    k <- match(paste(d$units$hh_id, d$units$parent_unit_id), paste(wide$hh_id, wide$parent_unit_id))
    ft <- wide$ft[k]; pt <- wide$pt[k]
    cat(type, ': earnings missing for', sum(is.na(ft)), 'rows\n')
    ft[is.na(ft)] <- median(ft, na.rm = TRUE); pt[is.na(pt)] <- median(pt, na.rm = TRUE)
    d$Z$earn_ft_k <- ft / 1000
    d$Z$earn_pt_k <- pt / 1000
    data[[type]] <- d
  }
  data
}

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

# Third argument 'wage' (with fourth = parent units csv): potential-wage runs
mode <- if (length(args) >= 3) args[3] else 'income'
if (mode == 'earnings') {
  runs <- tribble(
    ~label,                   ~income, ~beta,     ~rho,   ~lambda,
    'earnings, old params',   TRUE,    2.232e-4,  0.0444, 1,
    'earnings, beta 1e-3',    TRUE,    1e-3,      0.0444, 1
  )
  data_inc <- add_earnings(data, args[4])
} else if (mode == 'wage') {
  runs <- tribble(
    ~label,               ~income, ~beta,     ~rho,   ~lambda,
    'wage, old params',   TRUE,    2.232e-4,  0.0444, 1,
    'wage, beta 1e-3',    TRUE,    1e-3,      0.0444, 1
  )
  data_inc <- add_wage(data, args[4])
} else {
  runs <- tribble(
    ~label,                 ~income, ~beta,     ~rho,   ~lambda,
    'income, old params',   TRUE,    2.232e-4,  0.0444, 1,
    'income, beta 1e-3',    TRUE,    1e-3,      0.0444, 1,
    'no income, beta 1e-3', FALSE,   1e-3,      0.0444, 1
  )
  data_inc <- add_income(data)
}
res <- list()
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
  saveRDS(bind_rows(res), file.path(out_dir, paste0('debug_calib_emp_', mode, '.rds')))
}
cat('\nReference (debug_calib_target_b): no income, old params -> (a) -1.002 (b) -0.060 (c) -0.013, spread 0.109\n')
