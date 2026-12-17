#------------------------------------------------------------------------------
# debug_calib_target_b.R
#
# Why does the redesigned calibration's employment-cost elasticity (target b)
# stay near -0.05 when the old per-unit calibration reaches -0.15 at similar
# beta and rho? Fits the inner loop at given (beta, rho, lambda) and splits
# target (b) into its parts:
#   1. the model's (b) (calib_elasticities) and a first-order version of it
#   2. the same first-order (b) with each family's care distribution in its
#      OBSERVED nest replaced by the imputed labels (the old calibration
#      reproduced the labels exactly; the ML care fit does not). Working
#      families get their labels in both working nests
#   3. cost exposure: expected out-of-pocket cost (incl. budget term) in the
#      observed nest, model vs labels, by observed employment
#   4. the employment probability spread, sum w p(1 - p)
#
# Usage (compute node, after a --calib-data-only run):
#   Rscript tests/debug_calib_target_b.R <calibration_inner_data_<year>.rds> \
#     <out_dir> beta,rho,lambda [beta,rho,lambda ...]
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})
for (f in list.files('src/shared_functions', pattern = '\\.R$', full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
data <- readRDS(args[1])
out_dir <- args[2]
points <- lapply(args[-(1:2)], function(x) setNames(as.numeric(strsplit(x, ',')[[1]]), c('beta', 'rho', 'lambda')))
pert <- 0.01



first_order_b <- function(pred, data, fit, use_labels) {

  #----------------------------------------------------------------------------
  # First-order employment-cost elasticity from nest-level utility changes.
  #
  # Params:
  #   - pred (list): predict_calibration_inner() at baseline
  #   - data (list): inner-loop data
  #   - fit (calib_inner_fit): fitted inner loop
  #   - use_labels (logical): care distribution in the observed nest(s) from
  #       the imputed labels instead of the model
  #
  # Returns: (list) elasticity, employment rate, spread sum w p(1-p) / sum w
  #----------------------------------------------------------------------------

  num <- 0; den <- 0; spread <- 0; wtot <- 0
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    dU <- calib_crra_V(d$NI - pert * (d$C + B), fit$beta, fit$rho) - calib_crra_V(d$NI, fit$beta, fit$rho)
    q <- pred[[type]]$probs$p_care_given_emp
    if (use_labels) {
      working <- d$e_obs %in% c('pt', 'ft')
      for (e in c('none', 'pt', 'ft')) {
        rows <- if (e == 'none') which(!working) else which(working)
        q[rows, catalog$employment_choice == e] <- d$labels[rows, ]
      }
    }
    dUbar <- sapply(c('none', 'pt', 'ft'), function(e) rowSums((q * dU)[, catalog$employment_choice == e, drop = FALSE]))
    P <- pred[[type]]$probs$p_emp
    keep <- !d$caregiver
    dP <- P * (dUbar - rowSums(P * dUbar))
    w <- d$w_emp
    num <- num + sum((w * (dP[, 'pt'] + dP[, 'ft']))[keep])
    den <- den + sum((w * (P[, 'pt'] + P[, 'ft']))[keep])
    pw <- P[, 'pt'] + P[, 'ft']
    spread <- spread + sum((w * pw * (1 - pw))[keep])
    wtot <- wtot + sum(w[keep])
  }
  list(elasticity = num / den / pert, employment = den / wtot, spread = spread / wtot)
}



exposure <- function(pred, data) {

  #----------------------------------------------------------------------------
  # Weighted mean expected out-of-pocket cost (C + B) in the observed nest,
  # model vs labels, by observed employment; plus the model's gap between
  # the working (ft) and none nests for every family.
  #----------------------------------------------------------------------------

  rows <- list()
  for (type in setdiff(names(pred), 'margins')) {
    d <- data[[type]]
    catalog <- get_choice_catalog(if (is.null(d$oop2)) 1 else 2)
    B <- if (is.null(d$NI_raw)) 0 else d$NI_raw - d$NI
    cost <- d$C + B
    q <- pred[[type]]$probs$p_care_given_emp
    nest_cost <- sapply(c('none', 'pt', 'ft'), function(e) {
      cols <- catalog$employment_choice == e
      rowSums(q[, cols, drop = FALSE] * cost[, cols, drop = FALSE])
    })
    obs <- match(d$e_obs, c('none', 'pt', 'ft'))
    model_obs <- nest_cost[cbind(seq_along(obs), obs)]
    label_obs <- sapply(seq_along(obs), function(i) {
      cols <- which(catalog$employment_choice == d$e_obs[i])
      sum(d$labels[i, ] * cost[i, cols])
    })
    rows[[type]] <- tibble(type = type, e_obs = d$e_obs, w = d$w_emp, caregiver = d$caregiver,
                           model_obs = model_obs, label_obs = label_obs,
                           gap_ft_none = nest_cost[, 'ft'] - nest_cost[, 'none'])
  }
  bind_rows(rows) %>%
    filter(!caregiver) %>%
    group_by(type, e_obs) %>%
    summarise(families = sum(w), cost_model = weighted.mean(model_obs, w),
              cost_labels = weighted.mean(label_obs, w),
              gap_ft_minus_none_model = weighted.mean(gap_ft_none, w), .groups = 'drop')
}



results <- list()
for (pt in points) {
  cat(sprintf('\n=== beta %.4g rho %.4f lambda %.3f ===\n', pt['beta'], pt['rho'], pt['lambda']))
  t0 <- Sys.time()
  fit <- fit_calibration_inner(data, pt['beta'], pt['rho'], pt['lambda'])
  cat('  fit in', round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1), 'min\n')
  el <- calib_elasticities(fit, data, pert = pert, margins = fit$margins)
  pred <- predict_calibration_inner(fit, data, margins = fit$margins)
  fo_model <- first_order_b(pred, data, fit, FALSE)
  fo_label <- first_order_b(pred, data, fit, TRUE)
  ex <- exposure(pred, data)
  cat(sprintf('  model (a) %.3f (b) %.3f (c) %.3f | care TV %.3f\n', el$center_participation,
              el$employment_cost, el$hours_income, fit$care$tv))
  cat(sprintf('  first-order (b): model care %.3f | labels in observed nest %.3f\n',
              fo_model$elasticity, fo_label$elasticity))
  cat(sprintf('  employment rate %.3f, spread sum w p(1-p) / sum w %.3f\n', fo_model$employment, fo_model$spread))
  print(ex, width = 200)
  results[[length(results) + 1]] <- list(point = pt, elasticities = el[1:3], fo_model = fo_model,
                                         fo_label = fo_label, exposure = ex, care_tv = fit$care$tv)
  saveRDS(results, file.path(out_dir, 'debug_calib_target_b.rds'))
}
