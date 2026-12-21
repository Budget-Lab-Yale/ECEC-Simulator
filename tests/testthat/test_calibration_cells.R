#------------------------------------------------------------------------------
# test_calibration_cells.R
#
# Intercept-only calibration models fit by maximum likelihood (the MLE
# experiments): pooled intercepts without trees, intercepts by cell
# (control care_cells / emp_cells), and the likelihood outer loop
# (calibrate_mle()). Synthetic population of helper_calibration_sim.R.
#------------------------------------------------------------------------------

# sim_calibration_population(), add_outer_extras(), add_sim_cells():
# helper_calibration_sim.R

sim_c <- sim_calibration_population(seed = 31, n1 = 900, n_m2 = 350, n_m3 = 40, n_m4 = 10)
data_c <- add_sim_cells(add_outer_extras(sim_c$data))
ctl_pooled <- list(max_rounds = 0, emp_max_rounds = 0, verbose = FALSE)
# cell_min_n = 1: no cell is shrunk (the shrinkage rule has its own test)
ctl_cells <- c(ctl_pooled, list(care_cells = TRUE, emp_cells = TRUE, cell_min_n = 1))
fit_p <- fit_calibration_inner(data_c, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl_pooled)
fit_k <- fit_calibration_inner(data_c, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl_cells)



cell_share_gaps <- function(fit, data) {

  #----------------------------------------------------------------------------
  # Largest gaps between model and data shares, computed from the model's
  # predictions: child care shares by observed nest and the child's cell
  # (child weights), employment shares by family cell and by targeting group
  # (family weights). Caregiver units excluded.
  #
  # Params:
  #   - fit (calib_inner_fit): fitted inner loop
  #   - data (list): inner-loop input with care_cell and emp_cell
  #
  # Returns: (list) care (df: nest, cell, gap), emp_cell (named dbl by cell),
  #   emp_group (named dbl by group)
  #----------------------------------------------------------------------------

  maps <- calib_cell_maps()
  states <- c('none', 'pt', 'ft')
  pred <- predict_calibration_inner(fit, data)
  care <- list(); emp <- list()
  for (type in c('c1', 'c2plus')) {
    d <- data[[type]]
    pr <- pred[[type]]$probs
    pair <- type != 'c1'
    catalog <- get_choice_catalog(if (pair) 2 else 1)
    e <- match(d$e_obs, states)
    P <- matrix(0, nrow(pr$p), if (pair) 169 else 13)
    for (k in 1:3) P[e == k, ] <- pr$p_care_given_emp[e == k, catalog$employment_choice == states[k]]
    nc <- !d$caregiver
    Ms <- if (pair) list(maps$M1, maps$M2) else list(diag(13))
    wc <- cbind(d$w_child)
    for (k in seq_along(Ms)) {
      care[[paste(type, k)]] <- data.frame(nest = e[nc], cell = d$care_cell[nc, k], w = wc[nc, k],
                                           diff = (P %*% Ms[[k]] - d$labels %*% Ms[[k]])[nc, ])
    }
    Y <- matrix(0, length(e), 3); Y[cbind(seq_along(e), e)] <- 1
    emp[[type]] <- data.frame(cell = d$emp_cell[nc], group = d$group[nc], w = d$w_emp[nc],
                              diff = (pr$p_emp - Y)[nc, ])
  }
  care <- do.call(rbind, care); emp <- do.call(rbind, emp)
  dcols <- grep('^diff', names(care))
  key <- paste(care$nest, care$cell)
  gap <- rowsum(care$w * as.matrix(care[, dcols]), key) / rowsum(care$w, key)[, 1]
  care_tab <- data.frame(nest = as.integer(sub(' .*', '', rownames(gap))),
                         cell = as.integer(sub('.* ', '', rownames(gap))),
                         gap = apply(abs(gap), 1, max))
  by <- function(k) {
    g <- rowsum(emp$w * as.matrix(emp[, grep('^diff', names(emp))]), k) / rowsum(emp$w, k)[, 1]
    apply(abs(g), 1, max)
  }
  list(care = care_tab, emp_cell = by(emp$cell), emp_group = by(emp$group))
}



test_that('pooled intercepts without trees reproduce the pooled shares', {
  expect_null(fit_p$care$structure)
  expect_null(fit_p$emp$structure)
  expect_null(fit_p$emp$delta_cell)
  expect_null(fit_p$constants$delta_cell)
  expect_lt(fit_p$exactness$care_share, 1e-6)
  expect_lt(fit_p$exactness$concordance, 1e-6)
  expect_lt(fit_p$exactness$caregiver, 1e-6)
  expect_lt(fit_p$exactness$employment, 1e-6)
  expect_true(all(fit_p$delta_emp[, 'none'] == 0))
})



test_that('cell intercepts reproduce care shares by nest and cell, employment by cell and group', {
  expect_false(any(fit_k$cells$care$thin))
  expect_false(any(fit_k$cells$emp$thin))
  gaps <- cell_share_gaps(fit_k, data_c)
  expect_lt(max(gaps$care$gap), 1e-6)
  expect_lt(max(gaps$emp_cell), 1e-6)
  expect_lt(max(gaps$emp_group), 1e-6)
  # Pooled shares, concordance (pooled constants) and caregiver units too
  expect_lt(fit_k$exactness$care_share, 1e-6)
  expect_lt(fit_k$exactness$concordance, 1e-6)
  expect_lt(fit_k$exactness$caregiver, 1e-6)
  expect_lt(fit_k$exactness$employment, 1e-6)
  expect_lt(fit_k$cells$care_max_resid, 1e-8)
  expect_lt(fit_k$cells$emp_max_resid, 1e-8)
  # One reference cell (all groups and cells are linked), none = 0
  expect_equal(sum(fit_k$cells$emp$reference), 1)
  expect_true(all(fit_k$emp$delta_cell[fit_k$cells$emp$reference, ] == 0))
  expect_true(all(fit_k$emp$delta_cell[, 'none'] == 0))
  # The pooled model does not match the cells; the cell model fits better
  expect_gt(max(cell_share_gaps(fit_p, data_c)$care$gap), 1e-3)
  expect_gt(fit_k$care$ll, fit_p$care$ll)
  expect_gt(calib_loglik(fit_k, data_c)$employment, calib_loglik(fit_p, data_c)$employment)
})



test_that('a single cell gives the pooled model (block-local solver = pooled solver)', {
  one <- data_c
  for (type in names(one)) {
    one[[type]]$care_cell[] <- 1L
    one[[type]]$emp_cell[] <- 1L
  }
  fit_1 <- fit_calibration_inner(one, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl_cells)
  expect_equal(fit_1$constants$delta_cell[, 1, ], unclass(fit_p$constants$delta),
               tolerance = 1e-7, ignore_attr = TRUE)
  expect_equal(fit_1$constants$theta, fit_p$constants$theta, tolerance = 1e-7)
  expect_equal(fit_1$delta_emp, fit_p$delta_emp, tolerance = 1e-7)
  p1 <- predict_calibration_inner(fit_1, one)
  pp <- predict_calibration_inner(fit_p, data_c)
  expect_equal(p1$c2plus$probs$p, pp$c2plus$probs$p, tolerance = 1e-8)
  expect_equal(p1$c1$probs$p, pp$c1$probs$p, tolerance = 1e-8)
})



test_that('thin cells are shrunk toward the pooled shares and stay finite', {
  # A cell with a handful of families and no label mass on one care option
  thin <- data_c
  rows <- which(thin$c1$care_cell[, 1] == 1L & !thin$c1$caregiver)[1:8]
  thin$c1$care_cell[rows, 1] <- 7L
  thin$c1$emp_cell[rows] <- 7L
  thin$c1$labels[rows, 1] <- 0
  thin$c1$labels[rows, ] <- thin$c1$labels[rows, ] / rowSums(thin$c1$labels[rows, ])
  fit_t <- fit_calibration_inner(thin, sim_c$beta, sim_c$rho, sim_c$lambda,
                                 control = modifyList(ctl_cells, list(cell_min_n = 30)))
  ct <- fit_t$cells$care[fit_t$cells$care$cell == 7, ]
  expect_true(all(ct$thin[ct$n_fam > 0]))
  expect_true(all(ct$n_floor == 0))
  expect_true(all(is.finite(fit_t$constants$delta_cell)))
  expect_true(all(abs(fit_t$constants$delta_cell[, 7, ]) < 20))
  expect_true(fit_t$cells$emp$thin[7])
  expect_true(all(is.finite(fit_t$emp$delta_cell)))

  # Care shares of the thin cell equal the documented blend
  # (n s_cell + pseudo_n s_pooled) / (n + pseudo_n), nest by nest
  maps <- calib_cell_maps()
  pred <- predict_calibration_inner(fit_t, thin)
  d <- thin$c1
  for (e in c('none', 'pt', 'ft')) {
    r <- rows[d$e_obs[rows] == e]
    if (length(r) == 0) next
    w <- d$w_child[r]
    model <- colSums(w * pred$c1$probs$p_care_given_emp[r, get_choice_catalog(1)$employment_choice == e,
                                                        drop = FALSE]) / sum(w)
    own <- colSums(w * d$labels[r, , drop = FALSE]) / sum(w)
    # Pooled label shares of the nest: all children outside caregiver units
    num <- 0; den <- 0
    for (type in names(thin)) {
      dd <- thin[[type]]
      k <- which(dd$e_obs == e & !dd$caregiver)
      wc <- cbind(dd$w_child)
      Ms <- if (type == 'c1') list(diag(13)) else list(maps$M1, maps$M2)
      for (j in seq_along(Ms)) {
        num <- num + colSums(wc[k, j] * (dd$labels[k, , drop = FALSE] %*% Ms[[j]]))
        den <- den + sum(wc[k, j])
      }
    }
    n <- length(r)
    expect_equal(model, (n * own + 10 * num / den) / (n + 10), tolerance = 1e-6)
  }
  # Employment stays exact by targeting group; unshrunk, non-reference cells too
  gaps <- cell_share_gaps(fit_t, thin)
  expect_lt(max(gaps$emp_group), 1e-6)
  solved <- !fit_t$cells$emp$thin & !fit_t$cells$emp$reference & !fit_t$cells$emp$empty
  expect_lt(max(gaps$emp_cell[as.character(which(solved))]), 1e-6)
})



test_that('default path unchanged: cell fields are ignored unless switched on', {
  ctl0 <- list(max_rounds = 20, care_subsample = 1, care_colsample = 1, emp_max_rounds = 30,
               emp_early_stopping = 10, emp_cv_workers = 1, verbose = FALSE)
  stripped <- lapply(data_c, function(d) { d$care_cell <- NULL; d$emp_cell <- NULL; d })
  f_a <- fit_calibration_inner(data_c, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl0)
  f_b <- fit_calibration_inner(stripped, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl0)
  expect_identical(f_a$constants, f_b$constants)
  expect_identical(f_a$delta_emp, f_b$delta_emp)
  expect_identical(f_a$care$leafval, f_b$care$leafval)
  expect_null(f_a$cells)
  expect_null(f_a$constants$delta_cell)
  expect_false(calib_inner_control()$care_cells)
  expect_false(calib_inner_control()$emp_cells)
  expect_error(fit_calibration_inner(stripped, sim_c$beta, sim_c$rho, sim_c$lambda, control = ctl_cells),
               'care_cell')
})



test_that('cell models work with the elasticities, the outer loop, the export and the MLE', {
  el <- calib_elasticities(fit_k, data_c, margins = fit_k$margins)
  expect_lt(el$center_participation, 0)
  expect_lt(el$employment_cost, 0)
  expect_true(is.finite(el$hours_income))

  # Frozen-structure refit of a model without trees = a fresh fit
  refit <- fit_calibration_inner(data_c, sim_c$beta, sim_c$rho, sim_c$lambda, structure = fit_k)
  expect_equal(refit$constants$delta_cell, fit_k$constants$delta_cell, tolerance = 1e-10)
  expect_equal(refit$emp$delta_cell, fit_k$emp$delta_cell, tolerance = 1e-10)

  tg <- c(center_participation = el$center_participation * 1.2,
          employment_cost = el$employment_cost, hours_income = el$hours_income)
  start <- c(beta = sim_c$beta, rho = sim_c$rho, lambda = sim_c$lambda)
  out <- calibrate_outer(data_c, tg, start, control = ctl_cells, max_evals = 5)
  expect_true(all(is.finite(out$trace$err)))
  expect_false(is.null(out$fit$constants$delta_cell))

  ex <- export_nested_demand(fit_k, data_c)
  expect_true(all(is.finite(ex$c2plus$care_alpha)))
  expect_equal(dim(ex$c1$a_emp), c(nrow(data_c$c1$NI), 3))

  # Likelihood: sums over rows, and the MLE does not end below its start
  ll0 <- calib_loglik(fit_k, data_c)
  expect_equal(ll0$care / ll0$w_care, fit_k$care$ll, tolerance = 1e-10)
  expect_equal(ll0$total, ll0$care + ll0$care_caregiver + ll0$employment)
  mle <- calibrate_mle(data_c, start, control = ctl_cells, max_evals = 12)
  expect_gte(mle$loglik$total, ll0$total)
  expect_lte(nrow(mle$trace), 12)
  expect_true(mle$par[['lambda']] <= 1 && mle$par[['lambda']] >= 0.05)
  expect_true(mle$par[['rho']] > 0 && mle$par[['rho']] < 0.5)
})
