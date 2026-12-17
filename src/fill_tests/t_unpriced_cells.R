#------------------------------------------------------------------------------
# t_unpriced_cells.R -- fill test: enrolled center cells with no price (1a,
# both years). Truth: priced Low / High cells (1 = Low). Two designs, centers
# in 5 folds x 3, seed 76:
#   (i)  one cell masked, the center's other priced cells available
#   (ii) whole center masked, other-cells rule unavailable -> falls back
# Loss: squared error of the Low share (select_by 'mse'). Weight: center
# weight x FTE. Unit: center id. Total check: weighted Low FTE. Current:
# center's other cells, else forest (fill_forest_predict, production seed).
# Similarity: recipients = the real unpriced cells.
# Results: unpriced_cells_cell_<yr>*, unpriced_cells_center_<yr>*.
#
# Run from repo root: Rscript src/fill_tests/t_unpriced_cells.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
yr <- as.integer(commandArgs(TRUE)[1])
ft <- ft_setup(yr)

cap     <- load_cap(ft, 'fill_unpriced_center_cells')
centers <- cap$centers
cb      <- cap$nsece_cb
seed    <- cap$seed
low     <- 'Low-Priced Center-Based'
high    <- 'High-Priced Center-Based'

# Covariates as production
col   <- function(x) if (x %in% names(cb)) as.numeric(cb[[x]]) else rep(NA_real_, nrow(cb))
cat_f <- function(x) factor(if_else(is.na(x), -99, x))
cv <- nsece_center_cov(cb) %>%
  mutate(fampay_f = cat_f(fampay), pub_f = cat_f(pub), profit = cat_f(col('CB9_A8_PROFIT_R2')),
         auspice = cat_f(col('CB9_PRGM_AUSPICE_EXP')), chain = cat_f(col('CB9_A9_CHAIN_R'))) %>%
  select(-cw, -kids, -fampay, -pub)
xs0 <- c('age', 'lk', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'region', 'fampay_f', 'pub_f', 'profit',
         'auspice', 'chain')

# Truth rows: priced Low / High cells
d <- centers %>%
  filter(ecec_choice %in% c(low, high)) %>%
  mutate(y = as.numeric(ecec_choice == low), w = center_weight * enrollment_fte) %>%
  inner_join(cv, by = 'id') %>%
  filter(!is.na(w), w > 0) %>%
  mutate(age = factor(age_bin), unit = id) %>%
  group_by(unit) %>%
  mutate(n_c = n(), sw_oth = sum(w) - w,
         other = if_else(n_c > 1 & sw_oth > 1e-9 * sum(w), (sum(w * y) - w * y) / sw_oth, NA_real_)) %>%
  ungroup()
xs <- xs0[vapply(xs0, function(v) length(unique(d[[v]])) > 1, logical(1))]
cat('Truth cells', nrow(d), '| centers', n_distinct(d$unit), '| Low share', round(weighted.mean(d$y, d$w), 3),
    '| cells w/ other priced cells', sum(!is.na(d$other)), '| seed', seed, '\n')

# Recipients: real unpriced cells
rc <- centers %>%
  filter(!is.na(enrollment), enrollment > 0, is.na(ecec_choice)) %>%
  left_join(cv, by = 'id') %>%
  mutate(age = factor(age_bin, levels = levels(d$age)))
cat('Recipients', nrow(rc), '\n')


mk_fitter <- function(kind, design) {

  #----------------------------------------------------------------------------
  # Fitter. 'other_*' kinds use the center's other priced cells (te$other) in
  # design 'i', never in 'ii'. Predictions clamped [0, 1] by cv_predict().
  #----------------------------------------------------------------------------

  function(tr, te) {
    base_all <- weighted.mean(tr$y, tr$w)
    other <- if (design == 'ii') rep(NA_real_, nrow(te)) else te$other
    agebin <- function() {
      m <- tr %>% group_by(age_bin) %>% summarise(m = weighted.mean(y, w), .groups = 'drop')
      coalesce(m$m[match(te$age_bin, m$age_bin)], base_all)
    }
    rf <- function() fill_forest_predict(tr[, xs], tr$y, te[, xs], seed = seed, w_train = tr$w)
    switch(kind,
      wlow   = rep(base_all, nrow(te)),
      agebin = agebin(),
      other_agebin = ifelse(is.na(other), agebin(), other),
      other_forest = {
        p <- other
        need <- is.na(other)
        if (any(need)) p[need] <- pmin(pmax(rf()[need], 0), 1)
        p
      },
      logit = {
        x  <- model.matrix(~ ., data = bind_rows(tr[, xs], te[, xs]))[, -1, drop = FALSE]
        i  <- seq_len(nrow(tr))
        fit <- suppressWarnings(glm.fit(cbind(1, x[i, , drop = FALSE]), tr$y, weights = tr$w, family = quasibinomial()))
        b <- fit$coefficients
        b[is.na(b)] <- 0
        plogis(as.numeric(cbind(1, x[-i, , drop = FALSE]) %*% b))
      },
      forest_tun = ft_forest('y', xs, 'w', 'unit', tune = TRUE)(tr, te))
  }
}


# Similarity covariates: dummies of the forest items, constant columns dropped
sim_cov <- function(dm, dr) {
  a <- bind_rows(dm[, xs], dr[, xs])
  x <- model.matrix(~ ., data = a)[, -1, drop = FALSE]
  x <- as.data.frame(x[, apply(x, 2, function(v) length(unique(v)) > 1), drop = FALSE])
  list(m = x[seq_len(nrow(dm)), , drop = FALSE], r = x[-seq_len(nrow(dm)), , drop = FALSE])
}
sx <- sim_cov(d, rc)

folds <- ft_folds(d$unit)
meth  <- c('wlow', 'agebin', 'other_agebin', 'other_forest', 'logit', 'forest_tun')
for (des in c('i', 'ii')) {
  cat('Design', des, '\n')
  fitters <- setNames(lapply(meth, mk_fitter, design = des), meth)
  cvd <- cv_predict(d, folds, fitters, cap = c(0, 1))
  nm  <- if (des == 'i') 'unpriced_cells_cell' else 'unpriced_cells_center'
  saveRDS(cvd, file.path(ft$out, paste0(nm, '_', yr, '_cv.rds')))
  ft_compare(ft, nm, cvd, 'y', meth, 'other_forest', loss = 'level', select_by = 'mse',
             note = paste('weight = center weight x FTE; unit = center; total = weighted Low FTE; design', des,
                          if (des == 'i') '(one cell masked)' else '(whole center masked)'))
  ft_similarity(ft, nm, cvd, 'y', meth, 'other_forest', x_masked = sx$m, x_missing = sx$r, select_by = 'mse')
}
