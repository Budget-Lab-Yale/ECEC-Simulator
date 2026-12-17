#------------------------------------------------------------------------------
# analyze_price_wedge_cv.R
#
# Model selection for the price-wedge models (1a, train_price_wedge_model; specs in PRICE_WEDGE_SPECS): each
# ACS family draws one percentile 1..99 and takes that quantile of its
# predicted wedge distribution in every sector, so the criterion is the
# survey-weighted pinball loss averaged over the 99 quantiles (a discrete
# CRPS), on held-out households.
#
# Candidates, per wedge type (center_low, center_high, home, other_paid):
#   - prod: the production forest (50,000-row weighted resample, mtry 4,
#     leaves of ~20 original records)
#   - qrf_n<k>_m<j>: quantile forest on a 50,000-row survey-weighted
#     resample of the training fold (as in production), leaves of about k
#     ORIGINAL records (min.node.size = k x 50000 / n), mtry j. Survey weights
#     must enter through the resample: ranger's quantile predictions use the
#     records in each leaf unweighted, so case.weights would only change which
#     records enter each tree, and predicted quantiles would ignore the weights
#   - uncond: weighted quantiles of all training records
#   - region, income3: weighted quantiles within Census region / income
#     tercile (cells with < 20 records fall back to uncond)
#   - rq: linear quantile regression (quantreg) on the four features
# The resampled forest's out-of-bag error is not used: the resample
# duplicates records, so OOB rows are not out of sample.
#
# Folds: household-grouped K-fold x repeats. Selection: lowest mean loss;
# among candidates within one household-paired SE of it, the simplest
# (uncond < cells < rq < forests with larger leaves, fewer split variables).
#
# Usage:
#   Rscript tests/analyze_price_wedge_cv.R <price_qrf_..._training_data.rds> <out_dir>
#     [--folds 5] [--repeats 4] [--cores 8]
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(ranger)
  library(quantreg)
  library(parallel)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop('Usage: Rscript tests/analyze_price_wedge_cv.R <training_data.rds> <out_dir> [--folds K] [--repeats R] [--cores C]')
data_path <- args[1]
out_dir   <- args[2]
get_opt <- function(name, default) {
  i <- match(name, args)
  if (is.na(i)) default else as.integer(args[i + 1])
}
n_folds   <- get_opt('--folds', 5L)
n_repeats <- get_opt('--repeats', 4L)
n_cores   <- get_opt('--cores', 8L)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

qs    <- seq(0.01, 0.99, 0.01)
keys  <- c('center_low_price', 'center_high_price', 'home_price', 'other_paid_price')
lower <- c(center_low_price = 0.1, center_high_price = 0.1, home_price = 0, other_paid_price = 0.1)
feats <- c('income_pctile', 'region', 'n_parents', 'child_age')

qrf_data <- readRDS(data_path)



wtd_quantiles <- function(y, w) {

  #----------------------------------------------------------------------------
  # Weighted quantiles at qs (inverse of the weighted empirical CDF).
  #
  # Params:
  #   - y (num vec): values
  #   - w (num vec): weights
  #
  # Returns: (num vec) length(qs) quantiles
  #----------------------------------------------------------------------------

  o <- order(y)
  y <- y[o]; cw <- cumsum(w[o]) / sum(w)
  y[pmin(findInterval(qs, cw, left.open = TRUE) + 1, length(y))]
}



pinball <- function(qm, y) {

  #----------------------------------------------------------------------------
  # Mean pinball loss over qs for each row.
  #
  # Params:
  #   - qm (matrix): rows x length(qs) predicted quantiles
  #   - y (num vec): outcomes
  #
  # Returns: (num vec) loss per row
  #----------------------------------------------------------------------------

  u <- y - qm
  rowMeans(sweep(u, 2, qs, `*`) - pmin(u, 0))
}



cell_quantiles <- function(tr, te, cell_tr, cell_te) {

  #----------------------------------------------------------------------------
  # Weighted quantiles within cells; cells with < 20 records use all records.
  #----------------------------------------------------------------------------

  all_q <- wtd_quantiles(tr$price_wedge, tr$weight)
  out <- matrix(all_q, nrow(te), length(qs), byrow = TRUE)
  for (cl in unique(cell_te)) {
    idx <- cell_tr == cl
    if (sum(idx) >= 20) {
      out[cell_te == cl, ] <- matrix(wtd_quantiles(tr$price_wedge[idx], tr$weight[idx]),
                                     sum(cell_te == cl), length(qs), byrow = TRUE)
    }
  }
  out
}



candidates <- c(
  list(
    uncond  = list(type = 'uncond',  complexity = 0),
    region  = list(type = 'region',  complexity = 1),
    income3 = list(type = 'income3', complexity = 1),
    rq      = list(type = 'rq',      complexity = 2),
    prod    = list(type = 'prod',    complexity = 9)
  ),
  unlist(lapply(c(320, 160, 80, 40, 20, 10), function(k) {
    lapply(setNames(c(1, 2, 4), paste0('qrf_n', k, '_m', c(1, 2, 4))), function(j) {
      # Larger leaves and fewer split variables are simpler
      list(type = 'qrf', node = k, mtry = j, complexity = 3 + (320 / k) / 100 + j / 1000)
    })
  }), recursive = FALSE)
)



predict_candidate <- function(cand, tr, te, key, seed) {

  #----------------------------------------------------------------------------
  # Fits one candidate on tr and returns clipped quantiles for te.
  #----------------------------------------------------------------------------

  qm <- switch(cand$type,
    uncond = matrix(wtd_quantiles(tr$price_wedge, tr$weight), nrow(te), length(qs), byrow = TRUE),
    region = cell_quantiles(tr, te, as.character(tr$region), as.character(te$region)),
    income3 = cell_quantiles(tr, te, cut(tr$income_pctile, c(0, 33, 66, 100)), cut(te$income_pctile, c(0, 33, 66, 100))),
    rq = {
      f <- suppressWarnings(rq(price_wedge ~ income_pctile + region + n_parents + child_age,
                               tau = qs, data = tr, weights = tr$weight, method = 'fn'))
      p <- predict(f, newdata = te)
      t(apply(p, 1, sort))  # no quantile crossing
    },
    prod = {
      set.seed(seed)
      node <- ceiling(20 * 50000 / nrow(tr))
      rs <- tr %>% slice_sample(n = 50000, weight_by = weight, replace = TRUE)
      f <- ranger(price_wedge ~ income_pctile + region + n_parents + child_age, data = rs,
                  num.trees = 500, mtry = 4, min.node.size = node, quantreg = TRUE,
                  seed = seed, num.threads = 1)
      predict(f, data = te, type = 'quantiles', quantiles = qs)$predictions
    },
    qrf = {
      set.seed(seed)
      rs <- tr %>% slice_sample(n = 50000, weight_by = weight, replace = TRUE)
      f <- ranger(price_wedge ~ income_pctile + region + n_parents + child_age, data = rs,
                  num.trees = 500, mtry = cand$mtry, min.node.size = ceiling(cand$node * 50000 / nrow(tr)),
                  quantreg = TRUE, seed = seed, num.threads = 1)
      predict(f, data = te, type = 'quantiles', quantiles = qs)$predictions
    }
  )
  qm <- matrix(pmax(lower[[key]], pmin(5, qm)), nrow(te))
  qm
}



results <- list(); summaries <- list()
for (key in keys) {
  df <- qrf_data[[key]] %>%
    filter(if_all(all_of(c(feats, 'price_wedge', 'weight')), ~ !is.na(.x)), weight > 0) %>%
    mutate(region = factor(region))
  hh <- unique(df$hh_id)
  cat(sprintf('%s: %d records, %d households\n', key, nrow(df), length(hh)))

  jobs <- expand.grid(rep = seq_len(n_repeats), fold = seq_len(n_folds))
  fold_out <- mclapply(seq_len(nrow(jobs)), function(i) {
    r <- jobs$rep[i]; k <- jobs$fold[i]
    set.seed(1000 * r + 17)
    fold_of <- setNames(sample(rep(seq_len(n_folds), length.out = length(hh))), hh)
    te_idx <- fold_of[as.character(df$hh_id)] == k
    tr <- df[!te_idx, ]; te <- df[te_idx, ]
    map_dfr(names(candidates), function(nm) {
      qm <- predict_candidate(candidates[[nm]], tr, te, key, seed = 100 * r + k)
      tibble(candidate = nm, rep = r, hh_id = te$hh_id, weight = te$weight,
             loss = pinball(qm, te$price_wedge))
    })
  }, mc.cores = n_cores)
  losses <- bind_rows(fold_out)

  # Mean loss per candidate (weighted, averaged over repeats); household-paired SE vs best
  by_hh <- losses %>%
    group_by(candidate, rep, hh_id) %>%
    summarise(wl = sum(weight * loss), w = sum(weight), .groups = 'drop') %>%
    group_by(candidate, hh_id) %>%
    summarise(wl = mean(wl), w = mean(w), .groups = 'drop')
  tot_w <- by_hh %>% filter(candidate == 'uncond') %>% pull(w) %>% sum()
  summ <- by_hh %>% group_by(candidate) %>% summarise(loss = sum(wl) / tot_w, .groups = 'drop')
  best <- summ$candidate[which.min(summ$loss)]
  wide <- by_hh %>% select(candidate, hh_id, wl) %>% pivot_wider(names_from = candidate, values_from = wl)
  n_h <- nrow(wide)
  summ <- summ %>%
    rowwise() %>%
    mutate(
      diff_vs_best = loss - summ$loss[summ$candidate == best],
      se_vs_best   = if (candidate == best) 0 else sqrt(n_h) * sd((wide[[candidate]] - wide[[best]]) / tot_w),
      complexity   = candidates[[candidate]]$complexity
    ) %>%
    ungroup() %>%
    mutate(within_1se = diff_vs_best <= se_vs_best,
           pct_vs_prod = 100 * (loss / loss[candidate == 'prod'] - 1),
           pct_vs_uncond = 100 * (loss / loss[candidate == 'uncond'] - 1)) %>%
    arrange(loss)
  pick <- summ %>% filter(within_1se) %>% arrange(complexity) %>% slice(1) %>% pull(candidate)

  # Full-sample implied mean wedge (expectation under the uniform percentile draw)
  implied <- map_dfr(unique(c(pick, best, 'prod', 'uncond')), function(nm) {
    qm <- predict_candidate(candidates[[nm]], df, df, key, seed = 1)
    tibble(candidate = nm, implied_mean_wedge = weighted.mean(rowMeans(qm), df$weight),
           data_mean_wedge = weighted.mean(pmax(lower[[key]], pmin(5, df$price_wedge)), df$weight),
           implied_zero_share = weighted.mean(rowMeans(qm == 0), df$weight))
  })

  summ <- summ %>% mutate(type = key, best = best, pick = pick, n_records = nrow(df), n_households = length(hh)) %>%
    left_join(implied, by = 'candidate')
  results[[key]] <- summ
  cat(sprintf('  best %s | 1-SE pick %s | prod is %+.1f%% vs best\n', best, pick,
              100 * (summ$loss[summ$candidate == 'prod'] / min(summ$loss) - 1)))
}

out <- bind_rows(results)
write_csv(out, file.path(out_dir, 'price_wedge_cv.csv'))
writeLines(capture.output(print(out %>% select(type, candidate, loss, diff_vs_best, se_vs_best, within_1se,
                                               pct_vs_prod, pct_vs_uncond, pick, implied_mean_wedge, data_mean_wedge) %>%
                                  group_by(type) %>% slice_min(loss, n = 8) %>% ungroup(), n = 100, width = 200)),
           file.path(out_dir, 'price_wedge_cv_summary.txt'))
cat('Wrote', file.path(out_dir, 'price_wedge_cv.csv'), '\n')
