#------------------------------------------------------------------------------
# analyze_calib_alpha_inversion.R
#
# Experiment 3: per-family alpha inversion for the nested-logit demand model
# (src/shared_functions/invert_calibration_alphas.R). Every family's
# preference terms are solved so that the model reproduces target
# probabilities exactly at baseline; (beta, rho, lambda) are then searched
# for the three elasticity targets with nothing refit inside the loop.
#
# Target probabilities:
#   care, observed work state   the imputed labels
#   care, other work states     the care model fit with the money term off
#                               (beta ~ 0; production trees by work state)
#   employment                  the employment model of that fit (trees on Z
#                               plus the targeting-group constants):
#                                 variant A  current features
#                                 variant B  plus income when not working
#                                            and the net gain from full-time
#                                            work (add_income())
#                                 variant G  no predictor: the employment
#                                            shares of the family's
#                                            targeting group (8 groups), the
#                                            softest targets that keep the
#                                            group shares; care as variant A
#   caregiver units             pinned, as in the model
#
# Usage (sbatch, from the repo root):
#   Rscript tests/analyze_calib_alpha_inversion.R <stage> <out_dir> \
#     <calibration_inner_data_<year>.rds> [<export_dir>]
#   stage: targets_A | targets_B   fit the money-off model, save it
#          inv_A | inv_B | inv_G   inversion, outer loop, summary
#                                  (with export_dir: also write the per-row
#                                  demand inputs and demand_params yaml)
#          all_A | all_B           both steps
#          lambda_A | lambda_B | lambda_G
#                                  after inv_<variant>: the elasticities at
#                                  its beta and rho for lambda below 1
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

# Production solution on the locked inputs (start of the search, and the
# point of the like-for-like comparison)
PROD_PAR <- c(beta = 3.057e-4, rho = 0.0681, lambda = 0.979426483846679)
STATES <- c('none', 'pt', 'ft')



add_income <- function(data) {

  #----------------------------------------------------------------------------
  # Income features for the employment predictor of variant B (as in
  # tests/debug_calib_emp_income.R): family income net of taxes before any
  # care cost if the caregiver does not work, and the gain from full-time
  # work, $1,000s.
  #
  # Params:
  #   - data (list): inner-loop data
  #
  # Returns: (list) data with Z$y_none_k and Z$gain_ft_k (constant within a
  #   real family)
  #----------------------------------------------------------------------------

  for (type in names(data)) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    Y <- d$NI + d$C + B
    y_none <- Y[, which(catalog$employment_choice == 'none')[1]]
    y_ft   <- Y[, which(catalog$employment_choice == 'ft')[1]]
    # Employment features are family-level: pair rows of a 3+ child family
    # take the values of the family's first row (the row the employment fit
    # uses)
    first <- match(d$family_id, d$family_id)
    cat(sprintf('  %s: income features differ from the family\'s first row on %d rows (max $%.2f)\n',
                type, sum(abs(y_none - y_none[first]) > 0.005 | abs(y_ft - y_ft[first]) > 0.005),
                max(abs(y_none - y_none[first]), abs(y_ft - y_ft[first]))))
    y_none <- y_none[first]; y_ft <- y_ft[first]
    d$Z$y_none_k <- y_none / 1000
    d$Z$gain_ft_k <- (y_ft - y_none) / 1000
    data[[type]] <- d
  }
  data
}



income_quintiles <- function(data) {

  #----------------------------------------------------------------------------
  # Income quintile of every row, as in analyze_calib_mle_experiments.R:
  # family income net of taxes if the caregiver does not work, before care
  # costs; quintiles over non-caregiver families (family weights).
  #
  # Params:
  #   - data (list): inner-loop data
  #
  # Returns: (list) by type: quintile 1..5 per row
  #----------------------------------------------------------------------------

  y <- lapply(data, function(d) {
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    (d$NI + d$C + B)[, which(catalog$employment_choice == 'none')[1]]
  })
  yy <- unlist(lapply(names(data), function(t) y[[t]][!data[[t]]$caregiver]))
  ww <- unlist(lapply(names(data), function(t) data[[t]]$w_emp[!data[[t]]$caregiver]))
  o <- order(yy)
  cw <- cumsum(ww[o]) / sum(ww)
  breaks <- sapply(c(0.2, 0.4, 0.6, 0.8), function(q) yy[o][which(cw >= q)[1]])
  lapply(y, function(v) findInterval(v, breaks, left.open = TRUE) + 1L)
}



summarize_probs <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Fit measures of a set of model probabilities, defined as in
  # analyze_calib_mle_experiments.R (non-caregiver families, family
  # weights).
  #
  # Params:
  #   - pred (list): predict_calibration_inner() output
  #   - data (list): inner-loop data
  #
  # Returns: (list) uncertainty (mean p(1 - p), p = P(caregiver works)),
  #   employment (rate), cost_gap (expected out-of-pocket cost incl. budget
  #   term, full-time nest minus none nest: all, c1, c2plus), emp_ll (mean
  #   log probability of the observed state), p_obs_below_0.01, care_tv
  #   (child weights: mean total-variation distance between model and label
  #   child probabilities within the observed nest), care_ll (per unit, as
  #   calib_loglik()), by_income (df)
  #----------------------------------------------------------------------------

  maps <- calib_cell_maps()
  q5 <- income_quintiles(data)
  fam <- list(); tv_num <- 0; tv_den <- 0
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    pr <- pred[[type]]$probs
    pair <- !is.null(d$oop2)
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    keep <- !d$caregiver
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    cost <- d$C + B
    nest_cost <- sapply(STATES, function(e) {
      cols <- catalog$employment_choice == e
      rowSums(pr$p_care_given_emp[, cols, drop = FALSE] * cost[, cols, drop = FALSE])
    })
    e <- match(d$e_obs, STATES)
    pw <- pr$p_emp[, 'pt'] + pr$p_emp[, 'ft']
    fam[[type]] <- tibble(type = type, quintile = q5[[type]], w = d$w_emp, work_obs = d$e_obs != 'none',
                          pw = pw, gap = nest_cost[, 'ft'] - nest_cost[, 'none'],
                          p_obs = pr$p_emp[cbind(seq_along(e), e)])[keep, ]
    P_obs <- matrix(0, nrow(pr$p), if (pair) 169 else 13)
    for (k in 1:3) P_obs[e == k, ] <- pr$p_care_given_emp[e == k, catalog$employment_choice == STATES[k], drop = FALSE]
    Ms <- if (pair) list(maps$M1, maps$M2) else list(diag(13))
    wc <- cbind(d$w_child)
    for (j in seq_along(Ms)) {
      tv <- 0.5 * rowSums(abs(P_obs %*% Ms[[j]] - d$labels %*% Ms[[j]]))
      tv_num <- tv_num + sum((wc[, j] * tv)[keep]); tv_den <- tv_den + sum(wc[keep, j])
    }
  }
  fam <- bind_rows(fam)
  ll <- calib_loglik(NULL, data, pred)
  list(uncertainty = weighted.mean(fam$pw * (1 - fam$pw), fam$w),
       employment = weighted.mean(fam$pw, fam$w),
       cost_gap = c(all = weighted.mean(fam$gap, fam$w),
                    c1 = with(fam[fam$type == 'c1', ], weighted.mean(gap, w)),
                    c2plus = with(fam[fam$type == 'c2plus', ], weighted.mean(gap, w))),
       emp_ll = weighted.mean(log(pmax(fam$p_obs, 1e-300)), fam$w),
       p_obs_below_0.01 = weighted.mean(fam$p_obs < 0.01, fam$w),
       care_tv = tv_num / tv_den, care_ll = ll$care / ll$w_care,
       by_income = fam %>% group_by(quintile) %>%
         summarise(families = sum(w), emp_data = weighted.mean(work_obs, w),
                   emp_model = weighted.mean(pw, w), uncertainty = weighted.mean(pw * (1 - pw), w),
                   cost_gap = weighted.mean(gap, w), .groups = 'drop'))
}



first_order_b <- function(pred, data, fit, pert = 0.01) {

  #----------------------------------------------------------------------------
  # First-order employment-cost elasticity (as tests/debug_calib_target_b.R):
  # each family's employment response to the change in its nest values,
  # dP(e) = P(e) (dU_e - sum_e' P(e') dU_e'), dU_e = E_q[dV | e].
  #
  # Params:
  #   - pred (list): predict_calibration_inner() at baseline
  #   - data (list): inner-loop data
  #   - fit (list): model with beta, rho
  #   - pert (dbl): proportional cost change
  #
  # Returns: (dbl) elasticity
  #----------------------------------------------------------------------------

  num <- 0; den <- 0
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    dU <- calib_crra_V(d$NI - pert * (d$C + B), fit$beta, fit$rho) - calib_crra_V(d$NI, fit$beta, fit$rho)
    q <- pred[[type]]$probs$p_care_given_emp
    dUbar <- sapply(STATES, function(e) rowSums((q * dU)[, catalog$employment_choice == e, drop = FALSE]))
    P <- pred[[type]]$probs$p_emp
    keep <- !d$caregiver
    dP <- P * (dUbar - rowSums(P * dUbar))
    num <- num + sum((d$w_emp * (dP[, 'pt'] + dP[, 'ft']))[keep])
    den <- den + sum((d$w_emp * (P[, 'pt'] + P[, 'ft']))[keep])
  }
  num / den / pert
}



group_share_targets <- function(inv_targets, data) {

  #----------------------------------------------------------------------------
  # Variant G: every non-caregiver family's employment target is the
  # weighted employment distribution of its targeting group.
  #
  # Params:
  #   - inv_targets (list): targets by type (q, p_emp)
  #   - data (list): inner-loop data
  #
  # Returns: (list) inv_targets with p_emp replaced
  #----------------------------------------------------------------------------

  rows <- bind_rows(lapply(names(data), function(type) {
    d <- data[[type]]
    tibble(group = d$group, e = match(d$e_obs, STATES), w = d$w_emp)[!d$caregiver, ]
  }))
  sh <- sapply(1:3, function(k) tapply(rows$w * (rows$e == k), rows$group, sum)) /
    as.vector(tapply(rows$w, rows$group, sum))
  print(round(sh, 4))
  for (type in names(data)) {
    d <- data[[type]]
    keep <- !d$caregiver
    inv_targets[[type]]$p_emp[keep, ] <- sh[d$group[keep], ]
  }
  inv_targets
}



el3 <- function(fit, data, targets) {
  el <- calib_elasticities(fit, data)
  c(unlist(el[names(targets)]), center_hours = el$center_hours)
}



#--- Run one stage
args <- commandArgs(trailingOnly = TRUE)
stage <- args[1]; out_dir <- args[2]
variant <- sub('.*_', '', stage)
if (!grepl('^(targets|inv|all)_(A|B)$|^(inv|lambda)_G$|^lambda_(A|B)$', stage)) {
  stop('Unknown stage ', stage, '. See the file header for the stages.')
}
targets <- build_calibration_targets()
cat('Stage', stage, '| targets', paste(names(targets), targets, collapse = ', '), '\n')
data <- readRDS(args[3])
if (variant == 'B') data <- add_income(data)
fit_path <- file.path(out_dir, paste0('target_fit_', if (variant == 'G') 'A' else variant, '.rds'))

#--- Target model: production inner loop with the money term off
if (grepl('^(targets|all)', stage)) {
  t0 <- Sys.time()
  fit0 <- fit_calibration_inner(data, 1e-12, PROD_PAR[['rho']], 1)
  cat(sprintf('Money-off fit: %.1f min; care rounds %d (%s), care TV %.4f; employment rounds %d\n',
              as.numeric(difftime(Sys.time(), t0, units = 'mins')), fit0$care$n_rounds,
              fit0$care$stop_reason, fit0$care$tv, fit0$emp$n_rounds))
  print(fit0$emp$cv)
  fit0$margins <- NULL
  saveRDS(fit0, fit_path)
}

#--- Elasticities against lambda at a finished inversion's beta and rho
if (grepl('^lambda', stage)) {
  fit0 <- readRDS(fit_path)
  inv_targets <- calib_inversion_targets(fit0, data)
  if (variant == 'G') inv_targets <- group_share_targets(inv_targets, data)
  Q <- lapply(inv_targets, `[[`, 'q')
  data <- apply_budget_term(data, budget_term_B(data, expected_child_oop(data, Q)))
  rm(Q)
  p <- readRDS(file.path(out_dir, paste0('inv_', variant, '.rds')))$par

  # Baseline levels of the inverted model on the calibration data: the
  # outer loop's aggregates, and care shares mixed over the employment
  # probabilities against the labels (all children)
  f <- invert_calibration_alphas(data, inv_targets, p[['beta']], p[['rho']], p[['lambda']])
  levels <- calib_elasticities(f, data)$levels
  mixed <- calib_inner_diagnostics(predict_calibration_inner(f, data), data)$care_mixed
  print(levels)
  print(mixed, digits = 4)
  saveRDS(list(levels = levels, care_mixed = mixed), file.path(out_dir, paste0('baseline_levels_', variant, '.rds')))
  rm(f)
  grid <- bind_rows(lapply(c(1, 0.95, 0.9, 0.8, 0.65, 0.5), function(lam) {
    f <- invert_calibration_alphas(data, inv_targets, p[['beta']], p[['rho']], lam)
    e <- el3(f, data, targets)
    cat(sprintf('  beta %.5g rho %.5f lambda %.2f | (a) %.4f (b) %.4f (c) %.4f\n', p[['beta']], p[['rho']],
                lam, e[1], e[2], e[3]))
    tibble(beta = p[['beta']], rho = p[['rho']], lambda = lam, !!!as.list(e))
  }))
  grid$b_over_a <- grid$employment_cost / grid$center_participation
  saveRDS(grid, file.path(out_dir, paste0('lambda_grid_', variant, '.rds')))
  print(as.data.frame(grid), digits = 4)
}

if (grepl('^(inv|all)', stage)) {
  fit0 <- readRDS(fit_path)
  inv_targets <- calib_inversion_targets(fit0, data)
  if (variant == 'G') inv_targets <- group_share_targets(inv_targets, data)

  # The money-off model itself (targets before the labels replace the
  # observed nest): how soft its employment probabilities are, and its fit
  s0 <- summarize_probs(predict_calibration_inner(fit0, data), data)
  cat(sprintf('Money-off model: uncertainty %.4f | employment LL %.4f | care TV %.4f | care LL %.4f\n',
              s0$uncertainty, s0$emp_ll, s0$care_tv, s0$care_ll))

  # Budget term of 3+ child families from the target care probabilities
  # (the inverted model's own care probabilities at baseline)
  Q <- lapply(inv_targets, `[[`, 'q')
  data <- apply_budget_term(data, budget_term_B(data, expected_child_oop(data, Q)))
  rm(Q)

  # Like-for-like point: the production parameters, inverted preferences
  f_prod <- invert_calibration_alphas(data, inv_targets, PROD_PAR[['beta']], PROD_PAR[['rho']],
                                      PROD_PAR[['lambda']])
  at_prod <- el3(f_prod, data, targets)
  cat(sprintf('At the production parameters: (a) %.4f (b) %.4f (c) %.4f\n', at_prod[1], at_prod[2], at_prod[3]))
  floored <- f_prod$floored
  print(floored)
  rm(f_prod)

  # Outer loop
  t0 <- Sys.time()
  res <- calibrate_outer_inversion(data, inv_targets, targets, PROD_PAR)
  minutes <- as.numeric(difftime(Sys.time(), t0, units = 'mins'))
  fit <- res$fit
  pred <- predict_calibration_inner(fit, data)
  s <- summarize_probs(pred, data)
  got <- unlist(res$elasticities[names(targets)])
  cat(sprintf('%s: beta %.5g rho %.5f lambda %.4f | (a) %.4f (b) %.4f (c) %.4f | err %.3g | %s | binding: %s\n',
              stage, res$par[['beta']], res$par[['rho']], res$par[['lambda']], got[1], got[2], got[3],
              res$err, res$method, if (length(res$binding) == 0) 'none' else paste(res$binding, collapse = ', ')))
  fo_b <- first_order_b(pred, data, fit)

  # When the three targets are not jointly reachable (a bound binds): the
  # exact two-target solutions at the solution's lambda, to show what the
  # third target is then
  pairs <- list()
  if (res$err > 1e-6) {
    for (drop in c('employment_cost', 'center_participation')) {
      r2 <- calibrate_outer_inversion(data, inv_targets, targets[setdiff(names(targets), drop)], res$par,
                                      fixed_lambda = res$par[['lambda']])
      e2 <- c(unlist(r2$elasticities[names(targets)]))
      pairs[[paste('free', drop)]] <- c(r2$par, e2, err_two = r2$err)
      cat(sprintf('  two targets exact (%s free): beta %.5g rho %.5f lambda %.4f | (a) %.4f (b) %.4f (c) %.4f\n',
                  drop, r2$par[['beta']], r2$par[['rho']], r2$par[['lambda']], e2[1], e2[2], e2[3]))
      rm(r2)
    }
  }

  # (a), (b), (c) against beta at the solution's rho and lambda, and at
  # lambda = 1
  p <- res$par
  grid <- expand.grid(mult = c(0.25, 0.5, 0.75, 1, 1.5, 2, 3), lambda = unique(c(p[['lambda']], 1)))
  grid <- bind_cols(grid, bind_rows(lapply(seq_len(nrow(grid)), function(i) {
    f <- invert_calibration_alphas(data, inv_targets, grid$mult[i] * p[['beta']], p[['rho']], grid$lambda[i])
    e <- el3(f, data, targets)
    cat(sprintf('  grid: beta %.4g lambda %.3f | (a) %.4f (b) %.4f (c) %.4f\n',
                grid$mult[i] * p[['beta']], grid$lambda[i], e[1], e[2], e[3]))
    as_tibble(as.list(e))
  })))
  grid$beta <- grid$mult * p[['beta']]
  grid$rho <- p[['rho']]
  grid$b_over_a <- grid$employment_cost / grid$center_participation

  out <- c(list(label = stage, variant = variant, par = res$par, elasticities = got,
                center_hours = res$elasticities$center_hours, targets = targets, err = res$err,
                rel_miss = (got - targets) / targets, binding = res$binding, method = res$method,
                trace = res$trace, minutes = minutes, at_production_par = at_prod,
                first_order_b = fo_b, two_target_solutions = pairs, beta_grid = grid, floored = floored,
                exactness = fit$exactness, floor = fit$floor,
                money_off_model = s0[c('uncertainty', 'employment', 'cost_gap', 'emp_ll',
                                       'p_obs_below_0.01', 'care_tv', 'care_ll', 'by_income')],
                emp_cv = fit0$emp$cv, emp_params = fit0$emp$params, emp_rounds = fit0$emp$n_rounds,
                care_rounds = fit0$care$n_rounds),
           s)
  saveRDS(out, file.path(out_dir, paste0('inv_', variant, '.rds')))
  cat(sprintf('  uncertainty %.4f | cost gap %.0f (c1 %.0f, c2plus %.0f) | employment LL %.4f | first-order (b) %.4f | %.1f min\n',
              s$uncertainty, s$cost_gap[['all']], s$cost_gap[['c1']], s$cost_gap[['c2plus']], s$emp_ll,
              fo_b, minutes))
  print(as.data.frame(grid), digits = 4)
  print(as.data.frame(s$by_income), digits = 4)

  # Per-row demand inputs for the simulation, as run_calibration_redesign()
  # writes them
  if (length(args) >= 4) {
    export_dir <- args[4]
    rows <- export_nested_demand(fit, data)
    for (type in names(rows)) {
      saveRDS(rows[[type]], file.path(export_dir, paste0('alpha_', type, '_2024.rds')))
    }
    old <- yaml::read_yaml(file.path(export_dir, 'demand_params_2024.yaml'))
    old$beta <- unname(res$par[['beta']]); old$rho <- unname(res$par[['rho']])
    old$lambda <- unname(res$par[['lambda']])
    old$achieved <- list(center_participation = got[[1]], center_hours = res$elasticities$center_hours,
                         employment_cost = got[[2]], hours_income = got[[3]])
    yaml::write_yaml(old, file.path(export_dir, 'demand_params_2024.yaml'), precision = 15)
    cat('Per-row demand inputs written to', export_dir, '\n')
  }
}
