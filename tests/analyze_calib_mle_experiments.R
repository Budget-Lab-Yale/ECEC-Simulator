#------------------------------------------------------------------------------
# analyze_calib_mle_experiments.R
#
# Calibration experiments: what happens to the target elasticities and the
# fit when the machine-learned preference terms of the nested-logit demand
# model (boosted trees for care and for employment) are replaced by simple
# intercepts fit by maximum likelihood?
#
#   Experiment 1 (pooled): one care intercept per nest and care option, and
#     employment constants by the 8 targeting groups only (no trees).
#   Experiment 2 (by cell): care intercepts by nest x care option x the
#     child's cell; employment constants additive in the family's cell and
#     the targeting group. 24 cells = primary caregiver Hispanic (2) x
#     primary caregiver has a BA or more (2) x single parent (2) x child age
#     bin (0-1, 2, 3-4; employment: the family's youngest under-5 child).
#   Concordance and caregiver-unit constants as in production in both.
#
# Each with (beta, rho, lambda) either calibrated to the three elasticity
# targets (calibrate_outer()) or estimated by maximum likelihood
# (calibrate_mle()). 'ml' summarizes the saved production model the same
# way; 'report' collects the summaries.
#
# Usage (compute node / sbatch, from the repo root):
#   Rscript tests/analyze_calib_mle_experiments.R <stage> <out_dir> \
#     <calibration_inner_data_<year>.rds> <acs_parent_units_<year>.csv> \
#     [<calibration_model_<year>.rds>]
#   stage: ml | exp1_point | exp2_point | exp1_beta0 | exp2_beta0 |
#          exp1_cal | exp1_mle | exp2_cal | exp2_mle | <stage>_resum (summary of a finished stage recomputed
#          at its parameters)
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

# Stage-1 production solution (start of every search) and the cell rule
STAGE1_PAR <- c(beta = 3.057e-4, rho = 0.0681, lambda = 0.955)
CELL_MIN_N <- 30
CELL_PSEUDO_N <- 10



cell_labels <- function() {

  #----------------------------------------------------------------------------
  # The 24 cells in index order.
  #
  # Params: none
  #
  # Returns: (df) cell (int), hispanic, ba, single (0/1), age_bin (chr),
  #   label (chr)
  #----------------------------------------------------------------------------

  g <- expand.grid(age_bin = c('0-1', '2', '3-4'), single = 0:1, ba = 0:1, hispanic = 0:1,
                   stringsAsFactors = FALSE)
  g$cell <- seq_len(nrow(g))
  g$label <- paste0(ifelse(g$hispanic == 1, 'Hispanic', 'Not Hispanic'), ', ',
                    ifelse(g$ba == 1, 'BA+', 'no BA'), ', ',
                    ifelse(g$single == 1, 'single parent', 'two parents'), ', age ', g$age_bin)
  g[, c('cell', 'hispanic', 'ba', 'single', 'age_bin', 'label')]
}



add_cells <- function(data, pu_path) {

  #----------------------------------------------------------------------------
  # Attach the cells of Experiment 2 to the inner-loop data. Family
  # attributes from the ACS parent units: the primary caregiver (the mother
  # when present; primary_caregiver = 1 -> parent 1, else parent 2) is
  # Hispanic, has a BA or more (EDUCD >= 101); single parent = no second
  # parent in the unit (hhm_id2 missing). Child age bin 0-1 / 2 / 3-4: each
  # child's own age for care (care_cell), the family's youngest under-5
  # child for employment (emp_cell). Caregiver units get cell 1 (not used:
  # their treatment is unchanged).
  #
  # Params:
  #   - data (list): inner-loop data by type
  #   - pu_path (chr): acs_parent_units csv
  #
  # Returns: (list) data with care_cell, emp_cell and fam_attr (df:
  #   hispanic, ba, single) per type
  #----------------------------------------------------------------------------

  pu <- fread(pu_path, select = c('hh_id', 'parent_unit_id', 'primary_caregiver', 'hhm_id2',
                                  'hispanic1', 'hispanic2', 'educd1', 'educd2'))
  pu <- unique(pu, by = c('hh_id', 'parent_unit_id'))
  pu[, hispanic := as.integer(fifelse(primary_caregiver == 1, hispanic1, hispanic2) > 0)]
  pu[, ba := as.integer(fifelse(primary_caregiver == 1, educd1, educd2) >= 101)]
  pu[, single := as.integer(is.na(hhm_id2))]
  bin <- function(age) ifelse(age <= 1, 1L, ifelse(age == 2, 2L, 3L))
  for (type in names(data)) {
    d <- data[[type]]
    k <- match(paste(d$units$hh_id, d$units$parent_unit_id), paste(pu$hh_id, pu$parent_unit_id))
    a <- as.data.frame(pu[k, .(hispanic, ba, single)])
    bad <- !complete.cases(a) & !d$caregiver
    if (any(bad)) stop('add_cells: ', sum(bad), ' ', type, ' rows without parent attributes.')
    a[is.na(a)] <- 0L
    base <- 12L * a$hispanic + 6L * a$ba + 3L * a$single
    if (is.null(d$oop2)) {
      ages <- cbind(d$X$age)
    } else {
      ages <- cbind(d$X1$age, d$X2$age)
    }
    # Youngest under-5 child of the real family (all of its pair rows)
    fam <- as.character(d$family_id)
    youngest <- tapply(matrixStats::rowMins(ages), fam, min)[fam]
    d$care_cell <- matrix(base + bin(ages), nrow(ages))
    d$emp_cell <- as.integer(base + bin(youngest))
    d$care_cell[d$caregiver, ] <- 1L
    d$emp_cell[d$caregiver] <- 1L
    d$fam_attr <- a
    data[[type]] <- d
    cat(sprintf('  %s: Hispanic %.3f, BA+ %.3f, single parent %.3f (family-weighted, non-caregiver)\n',
                type, weighted.mean(a$hispanic[!d$caregiver], d$w_emp[!d$caregiver]),
                weighted.mean(a$ba[!d$caregiver], d$w_emp[!d$caregiver]),
                weighted.mean(a$single[!d$caregiver], d$w_emp[!d$caregiver])))
  }
  data
}



income_quintiles <- function(data) {

  #----------------------------------------------------------------------------
  # Income quintile of every row: family income net of taxes and transfers
  # if the primary caregiver did not work and before any care cost (NI + C +
  # budget term in the 'none' nest), quintiles over non-caregiver real
  # families (family weights), all types together.
  #
  # Params:
  #   - data (list): inner-loop data
  #
  # Returns: (list) by type: integer quintile 1..5 per row; attributes
  #   'breaks', 'income' (the income measure by type) and 'share_below_1000'
  #   (family-weighted share with less than $1,000)
  #----------------------------------------------------------------------------

  y <- lapply(data, function(d) {
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    col <- which(catalog$employment_choice == 'none')[1]
    (d$NI + d$C + B)[, col]
  })
  yy <- unlist(lapply(names(data), function(t) y[[t]][!data[[t]]$caregiver]))
  ww <- unlist(lapply(names(data), function(t) data[[t]]$w_emp[!data[[t]]$caregiver]))
  o <- order(yy)
  cw <- cumsum(ww[o]) / sum(ww)
  breaks <- sapply(c(0.2, 0.4, 0.6, 0.8), function(q) yy[o][which(cw >= q)[1]])
  out <- lapply(y, function(v) findInterval(v, breaks, left.open = TRUE) + 1L)
  attr(out, 'breaks') <- breaks
  attr(out, 'income') <- y
  attr(out, 'share_below_1000') <- sum(ww[yy < 1000]) / sum(ww)
  out
}



summarize_model <- function(fit, data, targets, label) {

  #----------------------------------------------------------------------------
  # Everything the report needs from one fitted model (small objects only).
  #
  # Params:
  #   - fit (calib_inner_fit): fitted inner loop
  #   - data (list): inner-loop data (with cells when the model uses them)
  #   - targets (num vec): the three targets
  #   - label (chr): model label
  #
  # Returns: (list) label, par, elasticities, err (outer-loop error: sum of
  #   squared relative target misses), uncertainty (family-weighted mean of
  #   p(1 - p), p = P(caregiver works)), employment (rate), cost_gap
  #   (family-weighted mean expected out-of-pocket cost in the ft nest minus
  #   the none nest: all, c1, c2plus), care_tv, loglik (means per unit of
  #   weight and sums), n_par (intercept counts), by_income (df), exactness,
  #   cells, timing
  #----------------------------------------------------------------------------

  t0 <- Sys.time()
  margins <- fit$margins
  el <- calib_elasticities(fit, data, margins = margins)
  t_el <- as.numeric(difftime(Sys.time(), t0, units = 'secs'))
  pred <- predict_calibration_inner(fit, data, margins = el$margins)
  got <- unlist(el[names(targets)])
  ll <- calib_loglik(fit, data, pred)
  maps <- calib_cell_maps()
  q <- income_quintiles(data)
  types7 <- maps$types[maps$class_type]
  care_groups <- list(center_paid = types7 %in% c('High-Priced Center-Based', 'Low-Priced Center-Based'),
                      other_paid = types7 == 'Other Paid', parent_only = types7 == 'Parent Only')
  states <- c('none', 'pt', 'ft')

  fam_rows <- list(); child_rows <- list()
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    pr <- pred[[type]]$probs
    pair <- !is.null(d$oop2)
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    keep <- !d$caregiver
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    cost <- d$C + B
    nest_cost <- sapply(states, function(e) {
      cols <- catalog$employment_choice == e
      rowSums(pr$p_care_given_emp[, cols, drop = FALSE] * cost[, cols, drop = FALSE])
    })
    pw <- pr$p_emp[, 'pt'] + pr$p_emp[, 'ft']
    p_obs <- pr$p_emp[cbind(seq_len(nrow(pr$p_emp)), match(d$e_obs, states))]
    fam_rows[[type]] <- tibble(type = type, quintile = q[[type]], w = d$w_emp, work_obs = d$e_obs != 'none',
                               pw = pw, gap = nest_cost[, 'ft'] - nest_cost[, 'none'],
                               p_obs = p_obs, single = d$fam_attr$single)[keep, ]

    # Children: labels and the model within the observed nest, and the model
    # mixed over its own employment probabilities
    e <- match(d$e_obs, states)
    P_obs <- matrix(0, nrow(pr$p), if (pair) 169 else 13); P_mix <- P_obs
    for (k in 1:3) {
      cols <- catalog$employment_choice == states[k]
      P_obs[e == k, ] <- pr$p_care_given_emp[e == k, cols, drop = FALSE]
      P_mix <- P_mix + pr$p[, cols, drop = FALSE]
    }
    Ms <- if (pair) list(maps$M1, maps$M2) else list(diag(13))
    wc <- cbind(d$w_child)
    for (j in seq_along(Ms)) {
      lab <- d$labels %*% Ms[[j]]; mo <- P_obs %*% Ms[[j]]; mx <- P_mix %*% Ms[[j]]
      tb <- tibble(quintile = q[[type]], w = wc[, j])
      for (g in names(care_groups)) {
        tb[[paste0('data_', g)]] <- rowSums(lab[, care_groups[[g]], drop = FALSE])
        tb[[paste0('model_', g)]] <- rowSums(mo[, care_groups[[g]], drop = FALSE])
        tb[[paste0('mixed_', g)]] <- rowSums(mx[, care_groups[[g]], drop = FALSE])
      }
      child_rows[[paste(type, j)]] <- tb[keep, ]
    }
  }
  fam <- bind_rows(fam_rows); kids <- bind_rows(child_rows)
  by_income <- fam %>%
    group_by(quintile) %>%
    summarise(families = sum(w), single_parent = weighted.mean(single, w),
              emp_data = weighted.mean(work_obs, w), emp_model = weighted.mean(pw, w),
              uncertainty = weighted.mean(pw * (1 - pw), w),
              p_obs_below_0.01 = weighted.mean(p_obs < 0.01, w),
              emp_ll = weighted.mean(log(pmax(p_obs, 1e-300)), w), .groups = 'drop') %>%
    left_join(kids %>% group_by(quintile) %>%
                summarise(across(-w, ~ weighted.mean(.x, w)), .groups = 'drop'), by = 'quintile')

  # Intercept parameters (free constants; Parent Only and 'none' are
  # normalized to 0 and not counted)
  k <- fit$constants
  n_care <- if (is.null(k$delta_cell)) 3 * 12 else {
    sum(!fit$cells$care$empty) * 12
  }
  n_par <- c(care = n_care, concordance = 3 * 8, caregiver = 2 * 12 + 2,
             employment_group = 2 * nrow(fit$delta_emp),
             employment_cell = if (is.null(fit$emp$delta_cell)) 0 else
               2 * sum(!fit$cells$emp$empty & !fit$cells$emp$reference))

  list(label = label, par = c(beta = fit$beta, rho = fit$rho, lambda = fit$lambda),
       elasticities = got, center_hours = el$center_hours, targets = targets,
       err = sum(((got - targets) / targets)^2),
       uncertainty = weighted.mean(fam$pw * (1 - fam$pw), fam$w),
       employment = weighted.mean(fam$pw, fam$w),
       cost_gap = c(all = weighted.mean(fam$gap, fam$w),
                    c1 = with(fam[fam$type == 'c1', ], weighted.mean(gap, w)),
                    c2plus = with(fam[fam$type == 'c2plus', ], weighted.mean(gap, w))),
       care_tv = fit$care$tv,
       # Probability the model gives to the observed employment state:
       # family-weighted shares below 1% and below 1 in a million, and the
       # share of the employment log-likelihood from the families below 1%
       p_obs = c(below_0.01 = weighted.mean(fam$p_obs < 0.01, fam$w),
                 below_1e6 = weighted.mean(fam$p_obs < 1e-6, fam$w),
                 ll_share_below_0.01 = sum((fam$w * log(pmax(fam$p_obs, 1e-300)))[fam$p_obs < 0.01]) /
                   sum(fam$w * log(pmax(fam$p_obs, 1e-300)))),
       loglik = c(care_mean = ll$care / ll$w_care, employment_mean = ll$employment / ll$w_emp,
                  care = ll$care, care_caregiver = ll$care_caregiver, employment = ll$employment,
                  total = ll$total),
       n_par = n_par, trees = c(care_rounds = fit$care$n_rounds %||% 0, emp_rounds = fit$emp$n_rounds %||% 0),
       by_income = by_income, income_breaks = attr(q, 'breaks'),
       income_below_1000 = attr(q, 'share_below_1000'), exactness = fit$exactness,
       cells = fit$cells, care_solver = fit$care$solver,
       timing = c(fit = unname(fit$timing['total']), elasticities = t_el))
}



#--- Run one stage
args <- commandArgs(trailingOnly = TRUE)
stage <- args[1]; out_dir <- args[2]
targets <- build_calibration_targets()
cat('Stage', stage, '| targets', paste(names(targets), targets, collapse = ', '), '\n')
data <- readRDS(args[3])
data <- add_cells(data, args[4])

ctl <- list(max_rounds = 0, emp_max_rounds = 0, verbose = FALSE)
if (grepl('^exp2', stage)) {
  ctl <- c(ctl, list(care_cells = TRUE, emp_cells = TRUE, cell_min_n = CELL_MIN_N,
                     cell_pseudo_n = CELL_PSEUDO_N))
}
t_start <- Sys.time()
extra <- list()

if (stage == 'ml') {
  # The saved production model (boosted trees), predictions recomputed
  fit <- readRDS(args[5])
  fit$margins <- NULL
  fit$timing <- c(total = NA)
} else if (grepl('_resum$', stage)) {
  # Recompute the summary of a finished stage at its parameters
  stage <- sub('_resum$', '', stage)
  old <- readRDS(file.path(out_dir, paste0(stage, '.rds')))
  fit <- fit_calibration_inner(data, old$par[['beta']], old$par[['rho']], old$par[['lambda']], control = ctl)
  extra <- old[intersect(names(old), c('trace', 'stop', 'binding', 'optim'))]
} else if (grepl('_beta0$', stage)) {
  # Preferences only: no income term (beta ~ 0), a reference for the
  # log-likelihoods
  fit <- fit_calibration_inner(data, 1e-12, STAGE1_PAR[['rho']], STAGE1_PAR[['lambda']], control = ctl)
} else if (grepl('_point$', stage)) {
  # Intercept-only fit at the stage-1 parameters (no search)
  fit <- fit_calibration_inner(data, STAGE1_PAR[['beta']], STAGE1_PAR[['rho']], STAGE1_PAR[['lambda']],
                               control = modifyList(ctl, list(verbose = TRUE)))
} else if (grepl('_cal$', stage)) {
  res <- calibrate_outer(data, targets, STAGE1_PAR, control = ctl, max_evals = 60)
  fit <- res$fit
  extra <- list(trace = res$trace, stop = res$optim$message)
} else if (grepl('_mle$', stage)) {
  res <- calibrate_mle(data, STAGE1_PAR, control = ctl, max_evals = 300)
  fit <- res$fit
  extra <- list(trace = res$trace, binding = res$binding, optim = res$optim[c('value', 'counts', 'convergence', 'message')])
  cat('MLE: bounds binding:', if (length(res$binding) == 0) 'none' else res$binding, '\n')
} else {
  stop('Unknown stage ', stage, '. See the file header for the stages.')
}

s <- summarize_model(fit, data, targets, stage)
s$minutes <- as.numeric(difftime(Sys.time(), t_start, units = 'mins'))
# A re-summary keeps the run time of the original search
if (exists('old')) s$minutes <- old$minutes
s <- c(s, extra)
if (!is.null(s$cells)) s$cell_labels <- cell_labels()
fit$margins <- NULL
s$constants <- fit$constants
s$delta_emp <- fit$delta_emp
s$delta_emp_cell <- fit$emp$delta_cell
saveRDS(s, file.path(out_dir, paste0(stage, '.rds')))
cat(sprintf('%s: beta %.4g rho %.4f lambda %.4f | (a) %.3f (b) %.3f (c) %.3f | err %.3g | uncertainty %.3f | TV %.3f | %.1f min\n',
            stage, s$par[['beta']], s$par[['rho']], s$par[['lambda']], s$elasticities[1],
            s$elasticities[2], s$elasticities[3], s$err, s$uncertainty, s$care_tv, s$minutes))
print(s$timing)
