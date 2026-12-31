#------------------------------------------------------------------------------
# fill_test_lib.R -- shared helpers for out-of-sample fill tests (fill-tests
# skill, rule of 2026-12-17). Not sourced by main.R (src/fill_tests/ skipped).
#
# Each test script t_<fill>.R:
#   1. source('src/fill_tests/fill_test_lib.R') from repo root
#   2. ft_setup(year) -- reads capture folder (FILL_CAPTURE_ROOT/cap<yy>),
#      sets result folder (FILL_RESULT_DIR)
#   3. loads its fill's inputs w/ load_cap(), builds truth rows
#   4. cv_predict() w/ fitters (simplest first, current rule named)
#   5. ft_compare() -> scorer, CSV in result folder
#
# Captures come from a 1a/1b run w/ src/zz_capture.R (not in repo): one RDS
# per call of each traced fill function (args + caller's locals in .caller),
# 1a locals at exit (run_nsece_exit), ranger calls w/ seed 1117 (base + 1213
# until 2026-12-19; t_cf_hours_weeks.R now reads a processed interface).
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)    # read_nsece_file() calls fread() -- load order as main.R
  library(ranger)
})
source('src/fill_tests/fill_test_scoring.R')
source('src/shared_functions/constants.R')
source('src/1_processing/1a_nsece_processing.R')    # fill_reg_x(), fill_reg_predict(), fill_forest_predict()
random_seed_base <- 76

FT_TUNE_GRID <- c(5L, 10L, 25L)    # min.node.size grid, tuned inside training folds



ft_setup <- function(year) {

  #----------------------------------------------------------------------------
  # Sets capture, result folders for one survey year.
  #
  # Params:
  #   - year (int): 2019 or 2024
  #
  # Returns: (list) year, cap (folder), out (folder)
  #----------------------------------------------------------------------------

  root <- Sys.getenv('FILL_CAPTURE_ROOT')
  out  <- Sys.getenv('FILL_RESULT_DIR')
  if (!nzchar(root) || !nzchar(out)) stop('Set FILL_CAPTURE_ROOT, FILL_RESULT_DIR (see fill_test_lib.R header).')
  cap <- file.path(root, paste0('cap', substr(year, 3, 4)))
  if (!dir.exists(cap)) stop('No capture folder ', cap, ' -- run capture for ', year, ' first.')
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  cat('Fill tests', year, '| capture', cap, '| results', out, '\n')
  list(year = year, cap = cap, out = out)
}



load_cap <- function(ft, tag, seed = NULL, which = 'last') {

  #----------------------------------------------------------------------------
  # Reads captured call(s) of one traced function.
  #
  # Params:
  #   - ft (list): ft_setup() result
  #   - tag (chr): function name (file suffix), e.g. 'fill_hb_hours'
  #   - seed (int): keep only calls w/ this seed arg (fill_forest_predict)
  #   - which (chr): 'last', 'first', or 'all'
  #
  # Returns: (list) captured args (+ .caller), or list of them for 'all'
  #----------------------------------------------------------------------------

  f <- sort(list.files(ft$cap, pattern = paste0('^[0-9]{3}_', tag, '\\.rds$'), full.names = TRUE))
  if (!length(f)) stop('No capture for ', tag, ' in ', ft$cap)
  x <- lapply(f, readRDS)
  if (!is.null(seed)) {
    x <- Filter(function(e) isTRUE(as.numeric(e$seed) == seed), x)
    if (!length(x)) stop('No capture of ', tag, ' w/ seed ', seed)
  }
  switch(which, last = x[[length(x)]], first = x[[1]], all = x)
}



ft_folds <- function(unit, k = 5L, repeats = 3L) {

  #----------------------------------------------------------------------------
  # Fold ids by unit (household, center, provider): whole unit in one fold.
  # Seed 76 (FILL_FOLD_SEED). Returns: (int matrix rows x repeats)
  #----------------------------------------------------------------------------

  make_block_folds(unit, k = k, repeats = repeats)
}



cv_predict <- function(d, folds, fitters, cap = NULL) {

  #----------------------------------------------------------------------------
  # Out-of-fold predictions for every method, repeats stacked as rows.
  # Fitter: function(train, test) -> numeric prediction per test row; every
  # aggregate it uses comes from train only (no leakage).
  #
  # Params:
  #   - d (df): truth rows (any columns fitters need)
  #   - folds (int matrix): ft_folds() result
  #   - fitters (named list): methods, simplest first
  #   - cap (num length 2): optional clamp of predictions
  #
  # Returns: (df) d rows x repeats, columns .row, .rep, .fold + one per method
  #----------------------------------------------------------------------------

  out <- vector('list', ncol(folds))
  for (r in seq_len(ncol(folds))) {
    P <- matrix(NA_real_, nrow(d), length(fitters), dimnames = list(NULL, names(fitters)))
    for (f in sort(unique(folds[, r]))) {
      te <- folds[, r] == f
      for (m in names(fitters)) {
        p <- fitters[[m]](d[!te, , drop = FALSE], d[te, , drop = FALSE])
        if (!is.null(cap)) p <- pmin(pmax(p, cap[1]), cap[2])
        P[te, m] <- p
      }
    }
    out[[r]] <- bind_cols(d, as_tibble(P), tibble(.row = seq_len(nrow(d)), .rep = r, .fold = folds[, r]))
    cat('  repeat', r, 'done\n')
  }
  bind_rows(out)
}



ft_wmean <- function(y, w = 'w') {

  # Fitter: weighted mean of training truth
  function(tr, te) rep(weighted.mean(tr[[y]], tr[[w]]), nrow(te))
}



ft_cellmean <- function(y, cells, w = 'w', min_n = 5L) {

  # Fitter: weighted cell mean; cell w/ < min_n training rows -> overall mean
  function(tr, te) {
    all <- weighted.mean(tr[[y]], tr[[w]])
    cm <- tr %>% group_by(across(all_of(cells))) %>%
      summarise(.m = weighted.mean(.data[[y]], .data[[w]]), .n = n(), .groups = 'drop') %>%
      filter(.n >= min_n)
    p <- te %>% left_join(cm, by = cells) %>% pull(.m)
    coalesce(p, all)
  }
}



ft_wls <- function(y, cols, cat_cols = character(0), w = 'w') {

  # Fitter: weighted least squares through 1a fill_reg_x() / fill_reg_predict()
  function(tr, te) {
    x <- fill_reg_x(bind_rows(tr, te), cols, cat_cols)
    i <- seq_len(nrow(tr))
    fill_reg_predict(x[i, , drop = FALSE], tr[[y]], tr[[w]], x[-i, , drop = FALSE])
  }
}



ft_forest <- function(y, cols, w = 'w', unit = NULL, tune = TRUE, num.trees = NSECE_FILL_RF_NUM_TREES,
                      min.node.size = NSECE_FILL_RF_MIN_NODE_SIZE, mtry = NULL, probability = FALSE,
                      seed = FILL_FOLD_SEED, pmm = FALSE) {

  #----------------------------------------------------------------------------
  # Fitter: weighted regression forest. tune = TRUE picks min.node.size from
  # FT_TUNE_GRID by inner 3-fold CV (by unit) on the training rows only
  # (nested CV); FALSE uses the given settings (production rule). pmm = TRUE:
  # predictive mean matching (fill_forest_predict(pmm = TRUE)).
  #----------------------------------------------------------------------------

  fit_pred <- function(tr, te, mns) {
    fill_forest_like(tr[, cols, drop = FALSE], tr[[y]], te[, cols, drop = FALSE], tr[[w]], num.trees, mns, mtry,
                     probability, seed, pmm)
  }
  function(tr, te) {
    mns <- min.node.size
    if (tune) {
      g  <- if (is.null(unit)) seq_len(nrow(tr)) else tr[[unit]]
      fi <- with_seed(seed, sample(rep_len(1:3, length(unique(g)))))[match(g, unique(g))]
      err <- vapply(FT_TUNE_GRID, function(s) {
        e <- 0
        for (k in 1:3) {
          p <- fit_pred(tr[fi != k, , drop = FALSE], tr[fi == k, , drop = FALSE], s)
          e <- e + sum(tr[[w]][fi == k] * abs(p - tr[[y]][fi == k]))
        }
        e
      }, numeric(1))
      mns <- FT_TUNE_GRID[which.min(err)]
    }
    fit_pred(tr, te, mns)
  }
}



fill_forest_like <- function(x_train, y_train, x_new, w_train, num.trees, min.node.size, mtry = NULL,
                             probability = FALSE, seed = FILL_FOLD_SEED, pmm = FALSE) {

  #----------------------------------------------------------------------------
  # fill_forest_predict() w/ settings as arguments (same factor handling,
  # same PMM: random donor among 5 w/ closest out-of-bag predictions).
  #----------------------------------------------------------------------------

  x_train <- as.data.frame(x_train)
  x_new   <- as.data.frame(x_new)[, names(x_train), drop = FALSE]
  for (v in names(x_train)) {
    if (is.factor(x_train[[v]]) || is.character(x_train[[v]])) {
      x_train[[v]] <- factor(x_train[[v]])
      lv  <- levels(x_train[[v]])
      top <- names(which.max(table(x_train[[v]])))
      nv  <- as.character(x_new[[v]])
      nv[is.na(nv) | !(nv %in% lv)] <- top
      x_new[[v]] <- factor(nv, levels = lv)
    }
  }
  yy  <- if (probability) factor(as.numeric(y_train), levels = c(0, 1)) else as.numeric(y_train)
  fit <- ranger(x = x_train, y = yy, case.weights = w_train, probability = probability, num.trees = num.trees,
                min.node.size = min.node.size, mtry = mtry, seed = seed, num.threads = as.integer(Sys.getenv('FT_THREADS', '1')))
  p <- predict(fit, x_new, num.threads = as.integer(Sys.getenv('FT_THREADS', '1')))$predictions
  if (pmm) {
    po <- fit$predictions
    return(with_seed(seed, vapply(as.numeric(p), function(v) yy[order(abs(po - v))[1:5][sample.int(5, 1)]], numeric(1))))
  }
  if (probability) as.numeric(p[, '1']) else as.numeric(p)
}



ft_reweight <- function(ft, fill, cvd, methods, cell, w_rec, thr = NULL, by = character(0), weight = 'w') {

  #----------------------------------------------------------------------------
  # Out-of-sample errors reweighted to the recipients' mix (leak review,
  # 2026-12-20). Scored donor row weight = weight x (recipient share of its
  # cell / donor share of its cell). Prints cell shares, MAE donor- vs
  # recipient-weighted, per-cell MAE (cells w/ >= 30 donors). thr: share at
  # or above thr, error per repeat x fold on reweighted rows -- signed mean,
  # mean absolute, SD, overall and by `by` columns. Writes
  # <fill>_reweight_<year>.csv (+ _share<thr>).
  #
  # Params:
  #   - ft (list): ft_setup(); fill (chr); cvd (df): cv_predict() output
  #   - methods (chr): prediction columns; cell (chr): donor cell column
  #   - w_rec (num, named by cell): recipient weight per cell
  #   - thr (num or NULL): threshold for share check; by (chr): group columns
  #
  # Returns: (df) MAE table
  #----------------------------------------------------------------------------

  cvd <- cvd %>% mutate(.grp = as.character(.data[[cell]]), .w = .data[[weight]])
  dsh <- cvd %>% group_by(.grp) %>% summarise(dw = sum(.w), n = n_distinct(.row), .groups = 'drop') %>%
    mutate(dsh = dw / sum(dw))
  rsh <- tibble(.grp = names(w_rec), rw = as.numeric(w_rec)) %>% mutate(rsh = rw / sum(rw))
  sh  <- dsh %>% full_join(rsh, by = '.grp') %>%
    mutate(across(c(dsh, rsh), ~ coalesce(.x, 0)), ratio = if_else(dsh > 0, rsh / dsh, 0))
  cat(sprintf('\n== %s %s: cell shares (donor rows scored vs recipients)\n', fill, ft$year))
  print(sh %>% select(cell = .grp, donors = n, donor_share = dsh, recip_share = rsh, ratio) %>%
          arrange(desc(recip_share)), n = 30, digits = 3)
  cat(sprintf('   recipient weight in cells w/ no donors: %.3f\n', sum(sh$rsh[sh$dsh == 0])))
  cvd <- cvd %>% left_join(sh %>% select(.grp, ratio), by = '.grp') %>% mutate(w_rw = .w * ratio)
  res <- map_dfr(methods, function(m) {
    e <- abs(cvd[[m]] - cvd$y)
    tibble(method = m, mae_donor_w = sum(cvd$.w * e) / sum(cvd$.w), mae_recip_w = sum(cvd$w_rw * e) / sum(cvd$w_rw),
           bias_recip_w = sum(cvd$w_rw * (cvd[[m]] - cvd$y)) / sum(cvd$w_rw))
  })
  cat('   MAE, donor-weighted vs recipient-weighted:\n'); print(res, digits = 3)
  bycell <- cvd %>% group_by(.grp) %>%
    summarise(donors = n_distinct(.row), across(all_of(methods), ~ sum(.w * abs(.x - y)) / sum(.w)), .groups = 'drop') %>%
    left_join(sh %>% select(.grp, recip_share = rsh), by = '.grp') %>% filter(donors >= 30) %>% arrange(desc(recip_share))
  cat('   MAE by cell (cells w/ >= 30 donors):\n'); print(bycell, n = 30, digits = 3, width = 200)
  write_csv(res %>% mutate(year = ft$year), file.path(ft$out, sprintf('%s_reweight_%d.csv', fill, ft$year)))
  if (!is.null(thr)) {
    r <- map_dfr(methods, function(m) {
      cvd %>% group_by(across(all_of(c('.rep', '.fold', by)))) %>%
        summarise(err = sum(w_rw * (.data[[m]] >= thr)) / sum(w_rw) - sum(w_rw * (y >= thr)) / sum(w_rw),
                  truth = sum(w_rw * (y >= thr)) / sum(w_rw), .groups = 'drop') %>%
        group_by(across(all_of(by))) %>%
        summarise(truth_share = mean(truth), signed = mean(err), mean_abs = mean(abs(err)), sd = sd(err),
                  n_folds = n(), .groups = 'drop') %>%
        mutate(method = m, .before = 1)
    })
    cat(sprintf('   %s+ share error, recipient-reweighted (signed mean, mean |fold error|):\n', thr))
    print(r, n = 60, digits = 3, width = 200)
    write_csv(r %>% mutate(year = ft$year), file.path(ft$out, sprintf('%s_reweight_share%s_%d.csv', fill, thr, ft$year)))
  }
  invisible(res)
}



ft_avg <- function(...) {

  # Fitter: equal-weight average of other fitters
  fs <- list(...)
  function(tr, te) Reduce(`+`, lapply(fs, function(f) f(tr, te))) / length(fs)
}



ft_compare <- function(ft, fill, cvd, truth, methods, current, weight = 'w', unit = 'unit', loss = 'level',
                       select_by = 'mae', eligible = NULL, aggregate = TRUE, note = '') {

  #----------------------------------------------------------------------------
  # Runs compare_fills() on stacked out-of-fold predictions, writes
  # <fill>_<year>.csv (method table) + _design.txt, prints summary. Optional
  # aggregate check (step 9): per repeat x fold, weighted total of
  # predictions vs truth, mean absolute relative error + mean relative bias.
  #
  # Params:
  #   - ft (list): ft_setup(); fill (chr); cvd (df): cv_predict() output
  #   - truth (chr): truth column; methods (chr): columns, simplest first
  #   - current (chr): current rule; weight, unit (chr): columns
  #   - loss, select_by: compare_fills(); eligible (lgl or NULL)
  #   - aggregate (lgl): compute aggregate check
  #   - note (chr): text for design file (weight meaning, design)
  #
  # Returns: (df) scorer result (+ agg columns)
  #----------------------------------------------------------------------------

  w <- cvd[[weight]] / max(cvd$.rep)
  res <- compare_fills(fill = paste(fill, ft$year), truth = cvd[[truth]], preds = as.list(cvd[methods]),
                       weight = w, unit = cvd[[unit]], current = current, eligible = eligible, loss = loss,
                       select_by = select_by)
  if (aggregate) {
    agg <- cvd %>%
      mutate(.w = .data[[weight]]) %>%
      group_by(.rep, .fold) %>%
      summarise(across(all_of(methods), ~ sum(.w * .x) / sum(.w * .data[[truth]]) - 1), .groups = 'drop')
    res$agg_mean_abs_rel <- vapply(res$method, function(m) mean(abs(agg[[m]])), numeric(1))
    res$agg_mean_rel_bias <- vapply(res$method, function(m) mean(agg[[m]]), numeric(1))
  }
  d <- attr(res, 'design')
  res$year <- ft$year
  res$rows <- d$rows; res$units <- d$units
  print(res %>% select(method, decision_loss, bias, coverage, cut_hi = any_of('cut_hi'), qualifies, chosen,
                       loss_change, any_of(c('agg_mean_abs_rel', 'agg_mean_rel_bias'))), digits = 3)
  cat('  design: rows', d$rows, '| units', d$units, '| adj level', round(d$adj_level, 4), '| few clusters',
      d$few_clusters, '| inconclusive', any(res$inconclusive), if (length(d$reasons)) paste('|', d$reasons), '\n')
  f <- file.path(ft$out, paste0(fill, '_', ft$year))
  write_csv(res, paste0(f, '.csv'))
  writeLines(c(paste('fill:', fill, ft$year), paste('note:', note), paste('loss:', loss, select_by),
               capture.output(str(d[setdiff(names(d), 'signature')]))), paste0(f, '_design.txt'))
  invisible(res)
}



ft_similarity <- function(ft, fill, cvd, truth, methods, current, x_masked, x_missing, weight = 'w',
                          unit = 'unit', loss = 'level', select_by = 'mae', clips = list(c(0.1, 10), c(0.2, 5))) {

  #----------------------------------------------------------------------------
  # Step 7 sensitivity check: masked rows reweighted to resemble rows the
  # fill really fills (similarity_weights()), per clip. x_masked: one row per
  # row of d (truth rows, before stacking); x_missing: recipients.
  # Writes <fill>_<year>_similarity.csv. Returns: (df)
  #----------------------------------------------------------------------------

  out <- map_dfr(clips, function(cl) {
    sw  <- similarity_weights(x_masked, x_missing, clip = cl)
    dg  <- attr(sw, 'diagnostics')
    cv2 <- cvd %>% mutate(.sw = .data[[weight]] * sw[.row])
    r <- compare_fills(fill = paste(fill, ft$year, 'resembles-missing'), truth = cv2[[truth]],
                       preds = as.list(cv2[methods]), weight = cv2$.sw / max(cv2$.rep), unit = cv2[[unit]],
                       current = current, loss = loss, select_by = select_by)
    r %>% transmute(method, decision_loss, bias, qualifies, chosen, loss_change,
                    clip = paste(cl, collapse = '-'), overlap = dg$overlap, ess_share = dg$ess_share,
                    max_weight = dg$max_weight, share_clipped = dg$share_clipped,
                    max_abs_balance = max(abs(dg$balance)), warnings = paste(dg$warnings, collapse = '; '))
  })
  print(out, digits = 3)
  write_csv(out, file.path(ft$out, paste0(fill, '_', ft$year, '_similarity.csv')))
  invisible(out)
}
