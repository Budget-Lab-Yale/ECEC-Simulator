#------------------------------------------------------------------------------
# fill_test_scoring.R -- fill-test scorer (fill-tests skill). Rule: SKILL.md.
# Version 2026-12-17. Project copies keep this line -- diff against the skill copy.
#
# Every method scored on ONE eligible sample (truth, weights, deployment
# mask). Paired cluster bootstrap: one draw matrix for all methods, units
# iid, optional circular year blocks. Decision contrasts one-sided at
# 1 - alpha / 2k (2 routes x k alternatives, Bonferroni) -- upper end of
# two-sided percentile interval at level 1 - alpha / k. Predictions treated as fixed -- see SKILL.md "Inference scope".
#------------------------------------------------------------------------------

FILL_BOOT_SEED    <- 20261203L
FILL_FOLD_SEED    <- 76L
FILL_ALPHA        <- 0.05    # family-wise false-switch rate
FILL_CUT          <- 0.05    # route (a): evidence of >= 5% loss cut
FILL_TOL          <- 0.02    # route (b): loss may rise <= 2%
FILL_MIN_DRAWS    <- 2000L
FILL_TAIL_DRAWS   <- 25L     # draws expected beyond each adjusted tail
FILL_MIN_UNITS    <- 10L     # fewer: inconclusive
FILL_MIN_TIMES    <- 5L      # fewer years in block mode: inconclusive
FILL_FEW_CLUSTERS <- 30L     # fewer: intervals flagged approximate
FILL_CAL_TRIALS   <- 200L    # min calibration histories per null scenario
FILL_CAL_SCENARIOS <- c('cut', 'bias', 'tolerance')    # all required for calibrated = TRUE



with_seed <- function(seed, expr) {

  #----------------------------------------------------------------------------
  # Evaluates expr under seed, restores caller's RNG state.
  #----------------------------------------------------------------------------

  old <- if (exists('.Random.seed', envir = globalenv())) get('.Random.seed', envir = globalenv())
  on.exit(if (is.null(old)) rm('.Random.seed', envir = globalenv()) else
            assign('.Random.seed', old, envir = globalenv()))
  set.seed(seed)
  expr
}



fill_errors <- function(truth, pred, loss) {

  #----------------------------------------------------------------------------
  # Signed error: 'level' pred - truth; 'log' log ratio; 'pct' pred/truth - 1
  # (zero pred = -100%, scored).
  #----------------------------------------------------------------------------

  switch(loss, level = pred - truth, log = log(pred) - log(truth), pct = pred / truth - 1)
}



boot_weights <- function(unit, time, draws, block_len) {

  #----------------------------------------------------------------------------
  # Draw multiplicities (rows x draws), shared by all methods. Units iid;
  # time (optional) by circular blocks (Politis-Romano 1992) -- every year,
  # endpoints included, expected weight 1. Two-way = product (Owen 2007).
  #----------------------------------------------------------------------------

  resample <- function(g, seed, one_draw) {
    lv <- sort(unique(g))
    m <- matrix(with_seed(seed, replicate(draws, one_draw(length(lv)))), nrow = length(lv))
    m[match(g, lv), , drop = FALSE]
  }
  m <- resample(unit, FILL_BOOT_SEED, function(n) tabulate(sample.int(n, replace = TRUE), n))
  if (!is.null(time)) {
    m <- m * resample(time, FILL_BOOT_SEED + 1L, function(n) {
      starts <- sample.int(n, ceiling(n / block_len), replace = TRUE)
      tabulate(((rep(starts, each = block_len) + seq_len(block_len) - 2L) %% n + 1L)[seq_len(n)], n)
    })
  }
  m
}



interval <- function(theta, draws, level) {

  #----------------------------------------------------------------------------
  # Percentile interval + Monte Carlo checks: tail_draws (draws beyond each
  # tail), mc_gap (endpoint change between halves of draws).
  #
  # Returns: (num) lo, hi, tail_draws, mc_gap
  #----------------------------------------------------------------------------

  a <- (1 - level) / 2
  q <- function(x) unname(stats::quantile(x, c(a, 1 - a), type = 6))
  h <- seq_len(length(draws) %/% 2)
  ci <- q(draws)
  c(lo = ci[1], hi = ci[2], tail_draws = floor(a * length(draws)),
    mc_gap = max(abs(q(draws[h]) - q(draws[-h]))))
}



compare_fills <- function(fill, truth, preds, weight, unit, current,
                          eligible = NULL,
                          loss = c('level', 'log', 'pct'),
                          select_by = c('mae', 'mse'),
                          mse_mode = c('observed', 'latent', 'margin'),
                          noise_var = NULL, noise_cov = NULL, mse_margin = NULL,
                          truth_independent = NULL,
                          time = NULL, time_inference = c('block', 'conditional'),
                          block_len = NULL, time_calibration = NULL,
                          level = 0.95) {

  #----------------------------------------------------------------------------
  # Scores current rule + alternatives, applies decision rule (SKILL.md
  # step 6). Loss per row: MAE |e|; MSE e^2, latent e^2 - noise_var +
  # 2 noise_cov[[m]]. Alternative switches in only if it predicts every
  # eligible row and
  #   (a) upper bound of L_alt - 0.95 L_cur < 0 (margin: L_alt - L_cur +
  #       margin < 0), or
  #   (b) current bias interval excludes 0, upper bound of bias_alt^2 -
  #       bias_cur^2 < 0, upper bound of L_alt - 1.02 L_cur < 0 (margin:
  #       L_alt - L_cur < 0).
  # One-sided bounds at 1 - FILL_ALPHA / 2k. Ratio routes need L_cur lower bound > 0.
  # Lowest-L qualifier leads; earliest-listed qualifier the data cannot rank
  # below it wins. Block time inference switches only w/ time_calibration.
  #
  # Params:
  #   - fill (chr); truth (num); preds (named list, current + alternatives,
  #     simplest first); weight (num, say what it counts); unit (vec)
  #     cluster; current (chr)
  #   - eligible (lgl or NULL): deployment mask
  #   - loss: 'log' ratios/prices, 'pct', 'level' shares/rates
  #   - select_by: 'mse' for noisy survey truth, w/ mse_mode:
  #       'observed' -- 5% rule on MSE vs observed truth (stricter as noise
  #         grows); 'latent' -- needs noise_var (per-row truth variance >= 0)
  #         and truth_independent; FALSE needs noise_cov (named list, per-row
  #         cov of each method's prediction w/ truth noise); 'margin' --
  #         needs mse_margin (absolute cut >= 0), truth_independent, and
  #         noise_cov when FALSE (noise_var then optional)
  #   - time (whole contiguous years or NULL); time_inference: 'block'
  #     (circular blocks, future-year question, switch needs
  #     time_calibration from calibrate_time_test()) or 'conditional' (unit
  #     bootstrap, result holds for observed years only)
  #   - block_len (whole number or NULL: ceiling(T^(1/3)))
  #   - level (dbl): per-method intervals
  #
  # Returns: (df) one row per method; attr 'design'
  #----------------------------------------------------------------------------

  loss <- match.arg(loss); select_by <- match.arg(select_by)
  mse_mode <- match.arg(mse_mode); time_inference <- match.arg(time_inference)
  stopifnot(current %in% names(preds))
  n <- length(truth)
  need <- function(ok, ...) if (!isTRUE(ok)) stop(fill, ': ', ..., call. = FALSE)
  lens <- c(weight = length(weight), unit = length(unit), eligible = length(eligible %||% truth),
            vapply(preds, length, integer(1)))
  need(all(lens == n), 'one value per row needed -- wrong length: ', paste(names(lens)[lens != n], collapse = ', '))
  need(!anyNA(unit), 'unit has missing values')

  # MSE mode inputs -- one mode, its inputs, nothing else
  is_mse <- select_by == 'mse'
  need(is_mse || (is.null(noise_var) && is.null(noise_cov) && is.null(mse_margin)),
       "noise_var, noise_cov, mse_margin apply only to select_by = 'mse'")
  if (is_mse) {
    need(mse_mode != 'observed' || (is.null(noise_var) && is.null(noise_cov) && is.null(mse_margin)),
         "mse_mode = 'observed' takes no noise_var, noise_cov, mse_margin")
    need(mse_mode != 'latent' || !is.null(noise_var), "mse_mode = 'latent' needs noise_var")
    need(mse_mode != 'margin' || (length(mse_margin) == 1 && is.finite(mse_margin) && mse_margin >= 0),
         "mse_mode = 'margin' needs mse_margin, one finite number >= 0")
    need(mse_mode == 'margin' || is.null(mse_margin), "mse_margin needs mse_mode = 'margin'")
    if (mse_mode != 'observed') {
      need(is.logical(truth_independent) && length(truth_independent) == 1,
           'set truth_independent: TRUE if no prediction reuses the survey that measured truth, ',
           'else FALSE w/ noise_cov per method')
      need(truth_independent || all(names(preds) %in% names(noise_cov)),
           'truth_independent = FALSE needs noise_cov for every method')
      need(!truth_independent || is.null(noise_cov), 'truth_independent = TRUE takes no noise_cov')
      need(loss == 'level', "mse_mode = '", mse_mode, "' needs loss = 'level' -- noise enters log/pct nonlinearly")
    }
  }

  # Eligible sample: truth, weights, mask -- never which methods predict
  elig <- (eligible %||% TRUE) & is.finite(truth) & is.finite(weight) & weight > 0
  if (loss != 'level') elig <- elig & truth > 0
  elig[is.na(elig)] <- FALSE
  need(any(elig), 'no eligible rows')
  row_ok <- function(v, nm, test = is.finite) {
    need(length(v) == n && all(test(v[elig])), nm, ' must be complete',
         if (nm == 'noise_var') ' and >= 0', ' on eligible rows')
  }
  if (!is.null(noise_var)) row_ok(noise_var, 'noise_var', function(v) is.finite(v) & v >= 0)
  for (m in names(noise_cov)) row_ok(noise_cov[[m]], paste0('noise_cov$', m))
  if (!is.null(time)) {
    row_ok(time, 'time')
    tv <- sort(unique(time[elig]))
    need(all(tv == round(tv)) && all(diff(tv) == 1), 'time must be whole contiguous years')
    need(is.null(block_len) || (length(block_len) == 1 && is.finite(block_len) &&
                                  block_len == round(block_len) && block_len >= 1),
         'block_len must be one whole number >= 1')
  }
  keep <- function(v) if (is.null(v)) NULL else v[elig]
  truth <- truth[elig]; weight <- weight[elig]; unit <- unit[elig]
  time <- keep(time); nv <- keep(noise_var) %||% 0
  preds <- lapply(preds, keep)

  # Completeness: any empty eligible row -> cannot win
  valid <- function(p) is.finite(p) & (loss != 'log' | p > 0)
  cover <- vapply(preds, function(p) sum(weight[valid(p)]) / sum(weight), numeric(1))
  full <- names(preds)[vapply(preds, function(p) all(valid(p)), logical(1))]
  need(current %in% full, 'current rule leaves eligible rows empty -- pass its production fallback')

  # Row-level loss L and error e per method -> n x 2m matrix
  by_method <- function(f) matrix(vapply(full, f, numeric(length(truth))), ncol = length(full),
                                  dimnames = list(NULL, full))    # keeps dims for 1 row
  E <- by_method(function(m) fill_errors(truth, preds[[m]], loss))
  Lr <- by_method(function(m) {
    e <- E[, m]
    if (!is_mse) abs(e) else e^2 - nv + 2 * (if (is.null(noise_cov)) 0 else noise_cov[[m]][elig])
  })
  wmean <- function(X, w) colSums(w * X) / sum(w)
  pL <- wmean(Lr, weight); pB <- wmean(E, weight)

  # Design checks
  n_units <- length(unique(unit))
  n_times <- length(unique(time))
  if (!is.null(time) && time_inference == 'conditional') time <- NULL
  block_len <- if (is.null(time)) NA_integer_ else as.integer(block_len %||% ceiling(n_times^(1 / 3)))
  why <- c(if (n_units < FILL_MIN_UNITS) paste(n_units, 'units'),
           if (!is.null(time) && n_times < FILL_MIN_TIMES) paste(n_times, 'years'),
           if (!is.null(time) && n_times < 2 * block_len) paste('block', block_len, 'leaves < 2 blocks'))

  # Bootstrap -- one draw matrix, all methods (paired)
  k <- max(1L, length(full) - 1L)
  adj <- 1 - FILL_ALPHA / k    # two-sided level -> one-sided 1 - alpha / 2k per end
  B <- as.integer(max(FILL_MIN_DRAWS, ceiling((FILL_TAIL_DRAWS + 1) / ((1 - adj) / 2))))
  margin <- is_mse && mse_mode == 'margin'
  res <- data.frame(fill = fill, method = names(preds), coverage = cover,
                    eligible_to_win = names(preds) %in% full,
                    decision_loss = pL[names(preds)], bias = pB[names(preds)],
                    loss_kind = if (!is_mse) 'mae' else paste0(mse_mode, '_mse'), row.names = NULL)
  res$qualifies <- FALSE
  base_ok <- NA
  if (!length(why)) {
    W <- boot_weights(unit, time, B, block_len) * weight
    sw <- colSums(W)
    keep_d <- sw > 0    # empty draw possible in sparse unbalanced panels
    draws <- c(attempted = B, dropped = sum(!keep_d), usable = sum(keep_d))
    if (!all(keep_d)) { W <- W[, keep_d, drop = FALSE]; sw <- sw[keep_d]
      cat(fill, ': ', sum(!keep_d), ' empty draws dropped\n', sep = '') }
    if (floor((1 - adj) / 2 * ncol(W)) < FILL_TAIL_DRAWS)
      why <- c(why, paste('only', ncol(W), 'usable draws -- too few for deciding tail'))
    bL <- crossprod(W, Lr) / sw; bB <- crossprod(W, E) / sw
    ci <- function(th, d, lev = adj) interval(th, d, lev)
    c0 <- current
    base <- ci(pL[c0], bL[, c0])
    base_ok <- margin || base['lo'] > 0
    bias_cur <- ci(pB[c0], bB[, c0], level)
    for (m in setdiff(full, c0)) {
      i <- res$method == m
      cut <- if (margin) ci(pL[m] - pL[c0] + mse_margin, bL[, m] - bL[, c0] + mse_margin) else
        ci(pL[m] - (1 - FILL_CUT) * pL[c0], bL[, m] - (1 - FILL_CUT) * bL[, c0])
      tol <- if (margin) ci(pL[m] - pL[c0], bL[, m] - bL[, c0]) else
        ci(pL[m] - (1 + FILL_TOL) * pL[c0], bL[, m] - (1 + FILL_TOL) * bL[, c0])
      b2 <- ci(pB[m]^2 - pB[c0]^2, bB[, m]^2 - bB[, c0]^2)
      res[i, c('cut_hi', 'tol_hi', 'bias2_hi')] <- c(cut['hi'], tol['hi'], b2['hi'])
      res[i, 'tail_draws'] <- min(cut['tail_draws'], tol['tail_draws'], b2['tail_draws'])
      res[i, 'mc_gap'] <- max(cut['mc_gap'], tol['mc_gap'], b2['mc_gap'])
      res[i, 'qualifies'] <- base_ok && (cut['hi'] < 0 ||
        ((bias_cur['lo'] > 0 || bias_cur['hi'] < 0) && b2['hi'] < 0 && tol['hi'] < 0))
    }
    if (!base_ok) why <- c(why, 'current-rule loss not clearly > 0 -- use mse_mode = \'margin\'')
    if (length(why)) res$qualifies <- FALSE
  }
  evaluable <- !length(why)

  # Winner: lowest L; earliest-listed qualifier not ranked below it
  q <- res$method[res$qualifies]
  raw <- current
  if (length(q)) {
    lead <- q[which.min(pL[q])]
    tied <- Filter(function(m) {
      r <- interval(pL[m] - pL[lead], bL[, m] - bL[, lead], adj)
      m == lead || (r['lo'] <= 0 && r['hi'] >= 0)
    }, q)
    raw <- names(preds)[names(preds) %in% tied][1]
  }
  block <- !is.null(time) && !length(why)
  # Design signature -- everything that shapes draws or gates; binds calibration
  cell <- if (is.null(time)) unit else paste(unit, time, sep = '|')
  cw <- tapply(weight, cell, sum)
  sig <- list(rows = length(truth), block_len = block_len, level = level,
              methods = names(preds), covered = full, current = current, loss = loss,
              loss_kind = res$loss_kind[1], mse_margin = mse_margin,
              layout = paste(names(cw), signif(cw / sum(weight), 6)))    # unit x year cells + weights
  if (block && !is.null(time_calibration))
    need(identical(time_calibration$design, sig), 'time_calibration was run for another design -- ',
         'rerun calibrate_time_test() w/ this one')
  tc <- time_calibration$scenarios
  calibrated <- !block || (isTRUE(time_calibration$calibrated) &&
                             all(FILL_CAL_SCENARIOS %in% tc$scenario) &&
                             min(tc$trials) >= FILL_CAL_TRIALS && max(tc$upper) <= FILL_ALPHA)
  if (raw != current && !calibrated) why <- c(why, 'block test not calibrated -- switch withheld')
  res$raw_chosen <- res$method == raw
  res$chosen <- res$method == (if (calibrated) raw else current)
  res$loss_change <- if (pL[current] > 0) res$decision_loss / pL[current] - 1 else NA_real_
  res$inconclusive <- length(why) > 0

  if (length(why)) cat(fill, ': ', paste(why, collapse = '; '), ' -- current rule kept\n', sep = '')
  few <- n_units < FILL_FEW_CLUSTERS || (block && n_times < FILL_FEW_CLUSTERS)
  ys <- if (block) tapply(weight, time, sum) / sum(weight) else NA
  attr(res, 'design') <- list(rows = length(truth), units = n_units, years = n_times,
                              time_inference = if (n_times) time_inference else NA,
                              block_len = block_len, draws = if (exists('draws', inherits = FALSE)) draws else NA,
                              max_year_share = max(ys), effective_years = 1 / sum(ys^2),
                              adj_level = adj, baseline_ok = base_ok, calibrated = calibrated,
                              few_clusters = few, reasons = why, evaluable = evaluable, signature = sig)
  res
}



calibrate_time_test <- function(sim_null, model, scenarios = FILL_CAL_SCENARIOS,
                                trials_per = FILL_CAL_TRIALS) {

  #----------------------------------------------------------------------------
  # False-switch rate of the block test for one back-test design under
  # caller's plausible dependence model, per null scenario.
  # sim_null(seed, scenario) -> compare_fills() args for one synthetic
  # history w/ the real design (unit x year layout, weights, alternatives,
  # loss mode, block length, level) where NO route justifies a switch, so
  # every raw switch is false. Planned scenarios (all required): 'cut' best
  # alternative at 5% cut (or margin), bias route closed; 'bias' bias^2
  # equal to current's, current bias clearly nonzero, loss cut below 5%
  # (margin mode: 0 < cut < mse_margin; margin 0: equal loss); 'tolerance'
  # bias removed, loss at +2% (margin mode: +0).
  # Each scenario runs trials_per
  # histories; each must be evaluable and share one design signature.
  # Gate: largest per-scenario Clopper-Pearson upper bound, simultaneous
  # (one-sided 1 - 0.05 / S each, Bonferroni) <= FILL_ALPHA -- a hard
  # scenario can't hide in a pool of easy ones.
  #
  # Returns: (list) calibrated, false_switch_upper (max over scenarios),
  #   scenarios (trials, switches, rate, upper each), model, design ->
  #   compare_fills(time_calibration =). Holds only for model + scenarios
  #   simulated.
  #----------------------------------------------------------------------------

  stopifnot(length(scenarios) >= 1, !anyDuplicated(scenarios), trials_per >= FILL_CAL_TRIALS)
  S <- length(scenarios)
  sigs <- list()
  tab <- do.call(rbind, lapply(seq_along(scenarios), function(j) {
    sw <- vapply(seq_len(trials_per), function(i) {
      a <- sim_null(FILL_BOOT_SEED + j * 100000L + i, scenarios[j])
      a <- utils::modifyList(a, list(time_inference = 'block', time_calibration = NULL))
      invisible(utils::capture.output(o <- do.call(compare_fills, a)))
      d <- attr(o, 'design')
      if (!isTRUE(d$evaluable)) stop('calibrate_time_test: scenario ', scenarios[j], ' trial ', i,
                                     ' inconclusive (', paste(d$reasons, collapse = '; '),
                                     ') -- design cannot be calibrated', call. = FALSE)
      sigs[[length(sigs) + 1L]] <<- d$signature
      any(o$raw_chosen & o$method != a$current)
    }, logical(1))
    k <- sum(sw)
    data.frame(scenario = scenarios[j], trials = trials_per, switches = k, rate = k / trials_per,
               upper = stats::qbeta(1 - 0.05 / S, k + 1, trials_per - k))
  }))
  if (length(unique(sigs)) > 1) stop('calibrate_time_test: sim_null must keep one design across trials', call. = FALSE)
  up <- max(tab$upper)
  ok <- up <= FILL_ALPHA && all(FILL_CAL_SCENARIOS %in% scenarios)    # subset = diagnostics only
  cat('calibrate_time_test under ', model, ':\n', sep = '')
  print(tab, row.names = FALSE)
  if (!all(FILL_CAL_SCENARIOS %in% scenarios)) cat('missing planned scenarios -- diagnostics only\n')
  cat('largest simultaneous upper bound ', round(100 * up, 1), '%', if (ok) ' -- calibrated\n' else ' -- NOT calibrated\n', sep = '')
  list(calibrated = ok, false_switch_upper = up, scenarios = tab, model = model, design = sigs[[1]])
}



similarity_weights <- function(x_masked, x_missing, clip = c(0.1, 10)) {

  #----------------------------------------------------------------------------
  # Sensitivity-check weights: odds that a masked unit resembles truly
  # missing ones (logistic, Sugiyama et al. 2007), mean 1, clipped (repeat
  # clip + renormalize until inside bounds). Valid only w/ covariate overlap
  # and same expected loss given covariates.
  #
  # Returns: (num) weights; attr 'diagnostics': converged, warnings,
  #   overlap, ess, ess_share, max_weight, share_clipped, balance
  #----------------------------------------------------------------------------

  d <- rbind(cbind(x_masked, .miss = 0), cbind(x_missing, .miss = 1))
  warn <- character(0)
  fit <- withCallingHandlers(stats::glm(.miss ~ ., data = d, family = stats::binomial()),
                             warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart('muffleWarning') })
  p_m <- stats::predict(fit, x_masked, type = 'response')
  p_x <- stats::predict(fit, x_missing, type = 'response')
  w <- p_m / (1 - p_m)
  inside <- function(w) all(w >= clip[1] - 1e-9 & w <= clip[2] + 1e-9)
  for (i in 1:100) {
    w <- w / mean(w)
    if (inside(w)) break
    w <- pmin(pmax(w, clip[1]), clip[2])
  }
  if (!inside(w)) warn <- c(warn, 'clip did not converge in 100 passes -- weights outside clip')
  num <- names(x_masked)[vapply(x_masked, is.numeric, logical(1))]
  attr(w, 'diagnostics') <- list(
    converged = fit$converged, warnings = unique(warn),
    overlap = mean(p_x >= min(p_m) & p_x <= max(p_m)),
    ess = sum(w)^2 / sum(w^2), ess_share = sum(w)^2 / sum(w^2) / length(w),
    max_weight = max(w), share_clipped = mean(abs(w - clip[1]) < 1e-9 | abs(w - clip[2]) < 1e-9),
    balance = vapply(num, function(v) (mean(x_missing[[v]]) - stats::weighted.mean(x_masked[[v]], w)) /
                       stats::sd(c(x_masked[[v]], x_missing[[v]])), numeric(1)))
  if (length(warn)) cat('similarity_weights:', paste(unique(warn), collapse = '; '), '\n')
  w
}



make_block_folds <- function(block, k = 5L, repeats = 3L) {

  #----------------------------------------------------------------------------
  # Fold ids keeping whole blocks (state, region) together -- no neighbour
  # leakage (Roberts et al. 2017). Returns: (matrix rows x repeats)
  #----------------------------------------------------------------------------

  lv <- unique(block)
  k <- min(k, length(lv))
  with_seed(FILL_FOLD_SEED, sapply(seq_len(repeats), function(r) sample(rep_len(seq_len(k), length(lv)))[match(block, lv)]))
}



fill_effect_on_outputs <- function(out_current, out_new, weight = NULL) {

  #----------------------------------------------------------------------------
  # Output change from a rule switch: absolute, relative (nonzero current
  # only), zero <-> nonzero counts. Returns: (list)
  #----------------------------------------------------------------------------

  w <- weight %||% rep(1, length(out_current))
  ok <- is.finite(out_current) & is.finite(out_new) & is.finite(w)
  a <- out_current[ok]; b <- out_new[ok]; w <- w[ok]; nz <- a != 0
  rel <- abs(b[nz] / a[nz] - 1)
  list(mean_abs_change = sum(w * abs(b - a)) / sum(w), max_abs_change = max(abs(b - a)),
       mean_abs_rel = if (any(nz)) sum(w[nz] * rel) / sum(w[nz]) else NA_real_,
       max_abs_rel = if (any(nz)) max(rel) else NA_real_,
       n_zero_to_nonzero = sum(a == 0 & b != 0), n_nonzero_to_zero = sum(a != 0 & b == 0),
       n_rows = length(a))
}



`%||%` <- function(x, y) if (is.null(x)) y else x
