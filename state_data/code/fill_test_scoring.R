#------------------------------------------------------------------------------
# fill_test_scoring.R -- shared fill-test scorer (fill-tests skill), project copy.
#
# Scores current fill rule + alternatives on ONE eligible sample, fixed by
# truth, weights, deployment mask -- never by which candidates predict.
# Paired bootstrap (one set of draws for all methods), unit clusters,
# optional moving-block time clusters, selection-adjusted (Bonferroni over k)
# intervals on paired contrasts that encode the decision rule. Rule:
# SKILL.md. Copy into project; caller supplies weights (say what they count).
#
# Inference here treats predictions as fixed (fitted rules). It does not
# carry variance from refitting, tuning, or estimated similarity weights --
# see SKILL.md "Inference scope".
#
# Refs: Diebold-Mariano 1995, White 2000, Hansen-Lunde-Nason 2011,
# Schenker-Gentleman 2001, Efron 1987, Cameron-Gelbach-Miller 2008, Owen
# 2007 (pigeonhole bootstrap), Kunsch 1989 (moving blocks), Bates-Hastie-
# Tibshirani 2023, Sugiyama et al. 2007.
#------------------------------------------------------------------------------

FILL_BOOT_SEED     <- 20261203L
FILL_FOLD_SEED     <- 76L
FILL_MIN_DRAWS     <- 2000L   # floor on bootstrap draws
FILL_TAIL_DRAWS    <- 25L     # min draws expected beyond each adjusted tail
FILL_MAE_CUT       <- 0.05    # switch needs evidence of >= 5% loss cut
FILL_LOSS_TOL      <- 0.02    # bias route: loss may not rise > 2% (tested)
FILL_ALPHA         <- 0.05    # family-wise level over k alternatives
FILL_FEW_CLUSTERS  <- 30L     # below: intervals flagged approximate
FILL_MIN_UNITS     <- 10L     # below: comparison inconclusive, no switch
FILL_MIN_TIMES     <- 5L      # time clusters below: inconclusive, no switch



with_seed <- function(seed, expr) {

  #----------------------------------------------------------------------------
  # Evaluates expr under seed, restores caller's RNG state after.
  #
  # Returns: value of expr
  #----------------------------------------------------------------------------

  old <- if (exists('.Random.seed', envir = globalenv())) get('.Random.seed', envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm('.Random.seed', envir = globalenv()) else
            assign('.Random.seed', old, envir = globalenv()))
  set.seed(seed)
  expr
}



fill_errors <- function(truth, pred, loss = c('level', 'log', 'pct')) {

  #----------------------------------------------------------------------------
  # Signed error on loss scale. 'log' -- positive multiplicative quantities;
  # 'pct' -- pred / truth - 1 (zero pred = -100%, kept); 'level' -- pred -
  # truth.
  #
  # Returns: (num vec) signed errors
  #----------------------------------------------------------------------------

  loss <- match.arg(loss)
  switch(loss,
         level = pred - truth,
         log   = log(pred) - log(truth),
         pct   = pred / truth - 1)
}



pred_valid <- function(pred, loss) {

  #----------------------------------------------------------------------------
  # Prediction usable on loss scale: finite; 'log' also needs > 0. 'pct'
  # accepts 0 and negatives (scored, not dropped).
  #
  # Returns: (lgl vec)
  #----------------------------------------------------------------------------

  ok <- is.finite(pred)
  if (loss == 'log') ok <- ok & pred > 0
  ok
}



n_boot_draws <- function(k, alpha = FILL_ALPHA) {

  #----------------------------------------------------------------------------
  # Draws so each adjusted tail (alpha / 2k) expects >= FILL_TAIL_DRAWS
  # draws. k = 6: 6,000.
  #
  # Returns: (int)
  #----------------------------------------------------------------------------

  as.integer(max(FILL_MIN_DRAWS, ceiling(FILL_TAIL_DRAWS / (alpha / (2 * max(1, k))))))
}



boot_weights <- function(unit, time = NULL, draws, seed = FILL_BOOT_SEED,
                         block_len = NULL) {

  #----------------------------------------------------------------------------
  # One set of draws as per-row multiplicities, shared by every method
  # (paired). Units: iid cluster resample. Time (optional): moving-block
  # resample of contiguous sorted time values (Kunsch 1989) -- keeps
  # dependence between adjacent origins, shared target years. Two-way row
  # weight = unit count x time count (Owen 2007 pigeonhole).
  #
  # Params:
  #   - unit (vec); time (num vec or NULL); draws (int); block_len (int or
  #     NULL: ceiling(T^(1/3)))
  #
  # Returns: (matrix rows x draws) multiplicities
  #----------------------------------------------------------------------------

  lv <- unique(unit)
  m <- with_seed(seed, replicate(draws, tabulate(sample.int(length(lv), replace = TRUE), length(lv))))
  m <- m[match(unit, lv), , drop = FALSE]
  if (!is.null(time)) {
    tv <- sort(unique(time))
    nt <- length(tv)
    L <- if (is.null(block_len)) ceiling(nt^(1 / 3)) else block_len
    L <- max(1L, min(L, nt))
    starts <- seq_len(nt - L + 1L)
    tm <- with_seed(seed + 1L, replicate(draws, {
      idx <- unlist(lapply(sample(starts, ceiling(nt / L), replace = TRUE),
                           function(s) s:(s + L - 1L)))[seq_len(nt)]
      tabulate(idx, nt)
    }))
    m <- m * tm[match(time, tv), , drop = FALSE]
  }
  m
}



weighted_stats <- function(e, w) {

  #----------------------------------------------------------------------------
  # MAE, MSE, bias of errors e under weights w (vector or matrix -> one row
  # per column). Draws with zero total weight -> NA.
  #
  # Returns: (matrix ncol(w) x 3)
  #----------------------------------------------------------------------------

  w <- as.matrix(w)
  sw <- colSums(w)
  sw[sw == 0] <- NA
  cbind(mae  = colSums(w * abs(e)) / sw,
        mse  = colSums(w * e^2) / sw,
        bias = colSums(w * e) / sw)
}



boot_interval <- function(theta_hat, boot, jack, level) {

  #----------------------------------------------------------------------------
  # BCa interval (Efron 1987) when jack given (one-way designs); else
  # percentile. Also Monte Carlo check: same interval from each half of
  # draws.
  #
  # Params:
  #   - theta_hat (dbl); boot (num vec); jack (num vec or NULL); level (dbl)
  #
  # Returns: (list) lo, hi, method ('bca' | 'percentile'), n_valid, mc_gap
  #   (max |endpoint difference| between half-sample intervals)
  #----------------------------------------------------------------------------

  boot <- boot[is.finite(boot)]
  a2 <- (1 - level) / 2
  probs <- c(a2, 1 - a2)
  method <- 'percentile'
  if (!is.null(jack) && length(jack) >= 3) {
    p0 <- mean(boot < theta_hat)
    if (p0 > 0 && p0 < 1) {
      z0 <- stats::qnorm(p0)
      d <- mean(jack) - jack
      den <- 6 * sum(d^2)^1.5
      acc <- if (den > 0) sum(d^3) / den else 0
      z <- stats::qnorm(probs)
      adj <- stats::pnorm(z0 + (z0 + z) / (1 - acc * (z0 + z)))
      if (all(is.finite(adj))) { probs <- adj; method <- 'bca' }
    }
  }
  q <- function(x) unname(stats::quantile(x, probs, type = 6))
  ci <- q(boot)
  h <- seq_len(floor(length(boot) / 2))
  gap <- max(abs(q(boot[h]) - q(boot[-h])))
  list(lo = ci[1], hi = ci[2], method = method, n_valid = length(boot), mc_gap = gap)
}



compare_fills <- function(fill, truth, preds, weight, unit, current,
                          time = NULL, eligible = NULL,
                          loss = c('level', 'log', 'pct'),
                          select_by = c('mae', 'mse'),
                          block_len = NULL, level = 0.95) {

  #----------------------------------------------------------------------------
  # Scores current rule + alternatives on ONE eligible sample, applies
  # decision rule (SKILL.md). L = MAE or MSE (select_by). Switch only if an
  # alternative covers every eligible row and
  #   (a) upper adjusted bound of L_alt - (1 - FILL_MAE_CUT) L_cur < 0
  #       (evidence of >= 5% cut), or
  #   (b) current bias interval excludes 0, upper adjusted bound of
  #       bias_alt^2 - bias_cur^2 < 0 (smooth at 0, unlike |bias|), AND
  #       upper adjusted bound of L_alt - (1 + FILL_LOSS_TOL) L_cur < 0.
  # Adjusted = level 1 - FILL_ALPHA / k (Bonferroni over k alternatives).
  # Lowest L among qualifiers wins. Tie rule: qualifiers whose paired L
  # contrast with the winner has adjusted interval covering 0 are tied --
  # earliest in preds wins (list simplest first). No switch when
  # inconclusive (units < FILL_MIN_UNITS, or time clusters < FILL_MIN_TIMES).
  #
  # Params:
  #   - fill (chr); truth (num vec); preds (named list of num vecs, current
  #     + alternatives, simplest first); weight (num vec, say what it
  #     counts); unit (vec) cluster; current (chr) name in preds
  #   - time (num vec or NULL): anchor/target year -- moving-block clusters
  #   - eligible (lgl vec or NULL): deployment mask -- rows the fill would
  #     really fill
  #   - loss: 'log' ratios/prices, 'pct', 'level' shares/rates
  #   - select_by: 'mse' for noisy survey truth (SKILL.md step 7)
  #   - block_len (int or NULL); level (dbl) per-method intervals
  #
  # Returns: (df) one row per method; attr 'design' (list: rows, units,
  #   times, draws, adj_level, inconclusive, interval_method)
  #----------------------------------------------------------------------------

  loss <- match.arg(loss); select_by <- match.arg(select_by)
  stopifnot(current %in% names(preds))
  n <- length(truth)
  if (is.null(eligible)) eligible <- rep(TRUE, n)

  # Eligible sample: truth, weights, mask only
  elig <- eligible & is.finite(truth) & is.finite(weight) & weight > 0
  if (loss %in% c('log', 'pct')) elig <- elig & truth > 0
  elig[is.na(elig)] <- FALSE
  if (!any(elig)) stop(fill, ': no eligible rows')
  truth <- truth[elig]; weight <- weight[elig]; unit <- unit[elig]
  if (!is.null(time)) time <- time[elig]
  preds <- lapply(preds, function(p) p[elig])
  wsum <- sum(weight)

  # Coverage: method must predict every eligible row (its production fallback
  # included) to be chosen
  cover <- vapply(preds, function(p) sum(weight[pred_valid(p, loss)]) / wsum, numeric(1))
  if (cover[[current]] < 1) {
    stop(fill, ': current rule covers ', round(100 * cover[[current]], 2),
         '% of eligible weight -- pass its production fallback in preds')
  }
  full <- names(preds)[cover >= 1]
  for (m in setdiff(names(preds), full)) {
    cat(fill, ': ', m, ' covers ', round(100 * cover[[m]], 2),
        '% of eligible weight -- not eligible to win\n', sep = '')
  }

  units <- unique(unit)
  n_times <- if (is.null(time)) NA_integer_ else length(unique(time))
  if (!is.null(time) && n_times < 2) {
    cat(fill, ': one time value -- time clustering dropped\n')
    time <- NULL
  }
  k <- max(1L, length(full) - 1L)
  adj <- 1 - FILL_ALPHA / k
  B <- n_boot_draws(k)
  inconclusive <- length(units) < FILL_MIN_UNITS ||
    (!is.na(n_times) && n_times < FILL_MIN_TIMES)
  few <- length(units) < FILL_FEW_CLUSTERS || (!is.na(n_times) && n_times < FILL_FEW_CLUSTERS)

  W <- boot_weights(unit, time, B, block_len = block_len) * weight
  E <- vapply(full, function(m) fill_errors(truth, preds[[m]], loss), numeric(length(truth)))
  if (is.null(dim(E))) E <- matrix(E, nrow = 1, dimnames = list(NULL, full))
  pt <- lapply(full, function(m) weighted_stats(E[, m], weight)[1, ])
  bt <- lapply(full, function(m) weighted_stats(E[, m], W))
  use_jack <- is.null(time)
  jk <- lapply(full, function(m) if (use_jack) t(vapply(units, function(u) {
    keep <- unit != u
    weighted_stats(E[keep, m], weight[keep])[1, ]
  }, numeric(3))) else NULL)
  names(pt) <- names(bt) <- names(jk) <- full

  # Contrast c1 * stat(m) - c0 * stat(current), paired
  contrast <- function(m, f_m, f_c, lev) {
    th <- f_m(pt[[m]]) - f_c(pt[[current]])
    bs <- f_m(bt[[m]]) - f_c(bt[[current]])
    jj <- if (use_jack) f_m(jk[[m]]) - f_c(jk[[current]]) else NULL
    boot_interval(th, bs, jj, lev)
  }
  L <- function(x) if (is.matrix(x)) x[, select_by] else x[[select_by]]
  B2 <- function(x) if (is.matrix(x)) x[, 'bias']^2 else x[['bias']]^2
  one <- function(m, s) boot_interval(if (is.matrix(pt[[m]])) NA else pt[[m]][[s]],
                                      bt[[m]][, s], if (use_jack) jk[[m]][, s] else NULL, level)

  rows <- lapply(names(preds), function(m) {
    base <- data.frame(fill = fill, method = m, loss = loss, select_by = select_by,
                       coverage = cover[[m]], eligible_to_win = m %in% full)
    if (!m %in% full) return(base)
    mi <- one(m, 'mae'); bi <- one(m, 'bias')
    if (m == current) {
      a <- list(lo = 0, hi = 0, method = NA, mc_gap = 0); b <- a; tl <- a
    } else {
      a  <- contrast(m, L, function(x) (1 - FILL_MAE_CUT) * L(x), adj)
      b  <- contrast(m, B2, B2, adj)
      tl <- contrast(m, L, function(x) (1 + FILL_LOSS_TOL) * L(x), adj)
    }
    cbind(base, data.frame(
      mae = pt[[m]][['mae']], mae_lo = mi$lo, mae_hi = mi$hi,
      rmse = sqrt(pt[[m]][['mse']]),
      bias = pt[[m]][['bias']], bias_lo = bi$lo, bias_hi = bi$hi,
      loss_change = L(pt[[m]]) / L(pt[[current]]) - 1,
      cut_contrast_hi = a$hi, bias2_contrast_hi = b$hi, tol_contrast_hi = tl$hi,
      interval_method = mi$method, mc_gap_cut = a$mc_gap))
  })
  out <- do.call(rbind, lapply(rows, function(r) {
    miss <- setdiff(names(rows[[which(names(preds) == current)]]), names(r))
    r[miss] <- NA
    r
  }))

  cur <- out[out$method == current, ]
  cur_bias_real <- cur$bias_lo > 0 || cur$bias_hi < 0
  alt <- out$method != current & out$eligible_to_win
  out$qualifies <- !inconclusive & alt & (
    out$cut_contrast_hi < 0 |
      (cur_bias_real & out$bias2_contrast_hi < 0 & out$tol_contrast_hi < 0))
  out$qualifies[is.na(out$qualifies)] <- FALSE

  best <- current; tied <- character(0)
  if (any(out$qualifies)) {
    q <- out$method[out$qualifies]
    lead <- q[which.min(vapply(q, function(m) L(pt[[m]]), numeric(1)))]
    tied <- Filter(function(m) {
      if (m == lead) return(TRUE)
      ci <- boot_interval(L(pt[[m]]) - L(pt[[lead]]), L(bt[[m]]) - L(bt[[lead]]),
                          if (use_jack) L(jk[[m]]) - L(jk[[lead]]) else NULL, adj)
      ci$lo <= 0 && ci$hi >= 0
    }, q)
    best <- names(preds)[names(preds) %in% tied][1]
  }
  out$tied_with_winner <- out$method %in% setdiff(tied, best)
  out$chosen <- out$method == best
  out$inconclusive <- inconclusive
  out$few_clusters <- few
  if (few) cat(fill, ':', length(units), 'units', if (!is.na(n_times)) paste(',', n_times, 'times'),
               '-- intervals approximate\n')
  if (inconclusive) cat(fill, ': too few clusters -- inconclusive, current rule kept\n')
  attr(out, 'design') <- list(rows = length(truth), units = length(units), times = n_times,
                              draws = B, adj_level = adj, inconclusive = inconclusive,
                              interval_method = if (use_jack) 'bca' else 'percentile (two-way)')
  rownames(out) <- NULL
  out
}



`%||%` <- function(x, y) if (is.null(x)) y else x



similarity_weights <- function(x_masked, x_missing, clip = c(0.1, 10)) {

  #----------------------------------------------------------------------------
  # Importance weights for masked units -- resemblance to truly missing
  # units (covariate shift; Sugiyama et al. 2007). SENSITIVITY CHECK ONLY:
  # valid if covariate ranges overlap AND expected loss given covariates
  # same for masked, missing units -- fails when missingness depends on
  # value itself (suppression by count). Logistic classifier missing vs
  # masked; weight = odds, mean 1, clipped.
  #
  # Params:
  #   - x_masked, x_missing (df): same covariates
  #   - clip (num 2): weight bounds
  #
  # Returns: (num vec) weights; attr 'diagnostics' (list: converged,
  #   separation, overlap (share of missing units inside masked propensity
  #   range), ess (Kish effective sample size), ess_share, max_weight,
  #   share_clipped, balance (standardized mean difference per covariate,
  #   missing vs weighted masked), ess_unclipped)
  #----------------------------------------------------------------------------

  d <- rbind(cbind(x_masked, .miss = 0), cbind(x_missing, .miss = 1))
  warn <- character(0)
  fit <- withCallingHandlers(stats::glm(.miss ~ ., data = d, family = stats::binomial()),
                             warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart('muffleWarning') })
  p_m <- stats::predict(fit, newdata = x_masked, type = 'response')
  p_x <- stats::predict(fit, newdata = x_missing, type = 'response')
  raw <- p_m / (1 - p_m)
  raw <- raw / mean(raw)
  w <- pmin(pmax(raw, clip[1]), clip[2])
  w <- w / mean(w)
  ess <- function(v) sum(v)^2 / sum(v^2)
  num <- vapply(x_masked, is.numeric, logical(1))
  bal <- vapply(names(x_masked)[num], function(v) {
    s <- stats::sd(c(x_masked[[v]], x_missing[[v]]))
    (mean(x_missing[[v]]) - stats::weighted.mean(x_masked[[v]], w)) / s
  }, numeric(1))
  attr(w, 'diagnostics') <- list(
    converged = fit$converged, warnings = warn,
    separation = any(grepl('fitted probabilities numerically 0 or 1', warn)),
    overlap = mean(p_x >= min(p_m) & p_x <= max(p_m)),
    ess = ess(w), ess_share = ess(w) / length(w), ess_unclipped = ess(raw),
    max_weight = max(w), share_clipped = mean(raw < clip[1] | raw > clip[2]),
    balance = bal)
  if (length(warn)) cat('similarity_weights:', paste(unique(warn), collapse = '; '), '\n')
  w
}



make_block_folds <- function(block, k = 5L, repeats = 3L, seed = FILL_FOLD_SEED) {

  #----------------------------------------------------------------------------
  # Fold ids keeping whole blocks together (state for counties, region for
  # states) -- no neighbour leakage (Roberts et al. 2017). Tune free settings
  # inside training folds only.
  #
  # Returns: (matrix rows x repeats) fold id 1..k
  #----------------------------------------------------------------------------

  lv <- unique(block)
  k <- min(k, length(lv))
  with_seed(seed, sapply(seq_len(repeats), function(r) {
    f <- sample(rep_len(seq_len(k), length(lv)))
    f[match(block, lv)]
  }))
}



fill_effect_on_outputs <- function(out_current, out_new, weight = NULL) {

  #----------------------------------------------------------------------------
  # Change in built outputs from rule switch: absolute and relative, plus
  # zero <-> nonzero transitions (relative change undefined there, counted
  # separately -- never dropped).
  #
  # Params:
  #   - out_current, out_new (num vec): same outputs, both rules
  #   - weight (num vec or NULL)
  #
  # Returns: (list) mean_abs_change, max_abs_change, mean_abs_rel,
  #   max_abs_rel (over rows w/ nonzero current), n_zero_to_nonzero,
  #   n_nonzero_to_zero, n_rows
  #----------------------------------------------------------------------------

  w <- if (is.null(weight)) rep(1, length(out_current)) else weight
  ok <- is.finite(out_current) & is.finite(out_new) & is.finite(w)
  a <- out_current[ok]; b <- out_new[ok]; w <- w[ok]
  dabs <- abs(b - a)
  nz <- a != 0
  rel <- abs(b[nz] / a[nz] - 1)
  list(mean_abs_change = sum(w * dabs) / sum(w), max_abs_change = max(dabs),
       mean_abs_rel = if (any(nz)) sum(w[nz] * rel) / sum(w[nz]) else NA_real_,
       max_abs_rel = if (any(nz)) max(rel) else NA_real_,
       n_zero_to_nonzero = sum(a == 0 & b != 0), n_nonzero_to_zero = sum(a != 0 & b == 0),
       n_rows = length(a))
}



# Project weights -- children 0-4 by state (raw Census PEP county counts summed)
child_weights_by_state <- function() {

  #----------------------------------------------------------------------------
  # Children 0-4 by state, Census PEP 2019 county file summed.
  #
  # Returns: (df) statefip (int), children (dbl)
  #----------------------------------------------------------------------------

  f <- file.path('resources', 'census_population',
                 'US_PEP__population_children_age_0_4_by_county__2019.csv')
  d <- utils::read.csv(f)
  names(d) <- tolower(names(d))
  st_col  <- intersect(c('statefip', 'state', 'stfips', 'state_fips'), names(d))[1]
  pop_col <- intersect(c('tot_pop', 'pop_0_4', 'children_0_4', 'population'), names(d))[1]
  if (is.na(st_col) || is.na(pop_col)) {
    stop('child_weights_by_state: ', f, ' lacks a state or population column. Columns: ',
         paste(names(d), collapse = ', '))
  }
  stats::aggregate(list(children = d[[pop_col]]), list(statefip = as.integer(d[[st_col]])), sum)
}
