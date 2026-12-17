#------------------------------------------------------------------------------
# t_center_ft_share.R -- fill test: center full-time share, unknown (1a,
# 2024 only: fill_center_ft_share() runs on the 2024 center file). Truth:
# known full-time share (percent) at one age of non-admin centers, not
# whole-center enrollment fills, with children at that age (train-eligible
# cells of production). Two masking designs, both scored (a switch must win
# in both), centers in 5 folds x 3, seed 76:
#   (i)  one cell masked, the center's other ages stay known (othm feature)
#   (ii) all ages of a held-out center masked together (othm = 0, othm_na = 1)
# Per-age fits like production (< 60 training rows -> enrollment-weighted
# mean share). Loss: percentage points, MAE. Weight: center weight x
# enrollment at that age. Unit: center. Current: regression w/ other ages.
# Results: center_ft_share_cell_<yr>*, center_ft_share_center_<yr>*.
#
# Run from repo root: Rscript src/fill_tests/t_center_ft_share.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
yr <- as.integer(commandArgs(TRUE)[1])
ft <- ft_setup(yr)

# No capture (fill runs on 2024 file only) -> note, stop
if (!length(list.files(ft$cap, pattern = '^[0-9]{3}_fill_center_ft_share\\.rds$'))) {
  msg <- paste('No fill_center_ft_share capture for', yr, '-- fill not run in that year.')
  cat(msg, '\n')
  writeLines(msg, file.path(ft$out, paste0('center_ft_share_', yr, '_NOCAPTURE.txt')))
  quit(save = 'no', status = 0)
}

cap  <- load_cap(ft, 'fill_center_ft_share')
cb   <- as.data.frame(cap$nsece_cb)
E    <- cap$E
FT   <- cap$FT
ages <- colnames(E)
w_c  <- as.numeric(cb$CB9_METH_WEIGHT)
id_c <- if ('CB9_METH_CASEID' %in% names(cb)) cb$CB9_METH_CASEID else seq_len(nrow(cb))
x_cols   <- intersect(c('CB9_METH_PUBSCHFLAG', 'CB9_A8_PROFIT_R2', 'CB9_REGION', 'CB9_COMM_URBAN_DENSITY',
                        'CB9_F15_CHILD_FUND_HS_IND', 'CB9_F16_CHILD_FUND_PK_IND'), names(cb))
cat_cols <- c('CB9_REGION', 'CB9_COMM_URBAN_DENSITY')
xc       <- c(x_cols, 'log_enr')
known    <- !is.na(FT) & FT >= 0 & !is.na(E) & E > 0

# Cell covariates (plain numeric) for rows of age j
cell_x <- function(rows, j) {
  d <- as.data.frame(lapply(cb[rows, x_cols, drop = FALSE], as.numeric))
  d$log_enr <- log(E[rows, j] + 1)
  d
}

# Truth rows: train-eligible cells (production's train set), all ages
rows_j <- lapply(seq_along(ages), function(j) {
  oth <- FT[, -j, drop = FALSE]
  oth[!known[, -j, drop = FALSE]] <- NA
  othm <- rowMeans(oth, na.rm = TRUE)
  i <- which(!cap$is_admin & !cap$filled_center & known[, j] & !is.na(w_c) & w_c * E[, j] > 0)
  yj <- FT[i, j]; wj <- w_c[i] * E[i, j]; oj <- ifelse(is.nan(othm[i]), NA_real_, othm[i])
  bind_cols(tibble(i = i, j = rep(j, length(i)), unit = id_c[i], y = yj, w = wj, o = oj), cell_x(i, j))
})
d <- bind_rows(rows_j)
cat('Truth cells', nrow(d), '| centers', n_distinct(d$unit), '| by age', paste(table(d$j), collapse = ' '), '\n')

# Real recipients (production rule)
rec_j <- lapply(seq_along(ages), function(j) {
  has_kids <- !is.na(E[, j]) & E[, j] > 0
  i <- which(has_kids & !is.na(FT[, j]) & (FT[, j] == -4 | (cap$filled_center & FT[, j] < 0)))
  if (!length(i)) return(NULL)
  bind_cols(tibble(i = i, j = rep(j, length(i))), cell_x(i, j))
})
rec <- bind_rows(rec_j)
cat('Recipients', nrow(rec), '\n')


mk_x <- function(a, b, ob, with_o) {

  # Design matrix, training + test rows of one age (fill_reg_x as production)
  x <- fill_reg_x(bind_rows(a[, xc], b[, xc]), xc, cat_cols)
  if (with_o) {
    o <- c(a$o, ob)
    x$othm    <- if_else(is.na(o), 0, o)
    x$othm_na <- as.numeric(is.na(o))
  }
  x
}


mk_fitter <- function(kind, design) {

  #----------------------------------------------------------------------------
  # Fitter for one method, per age. Training rows keep their other-age mean;
  # test rows lose it in design 'ii' (whole center masked).
  #----------------------------------------------------------------------------

  one_age <- function(a, b, ob, kind) {
    base <- weighted.mean(a$y, a$w)
    if (kind == 'wmean') return(rep(base, nrow(b)))
    if (kind == 'other') return(ifelse(is.na(ob), base, ob))
    if (nrow(a) < 60) return(rep(base, nrow(b)))            # production: < 60 fit rows -> weighted mean
    with_o <- kind != 'wls_no'
    x   <- mk_x(a, b, ob, with_o)
    itr <- seq_len(nrow(a))
    p_wls <- if (kind != 'forest') pmin(pmax(fill_reg_predict(x[itr, , drop = FALSE], a$y, a$w, x[-itr, , drop = FALSE]), 0), 100)
    if (kind %in% c('wls_no', 'wls')) return(p_wls)
    tr_df <- cbind(x[itr, , drop = FALSE], y = a$y, w = a$w, unit = a$unit)
    te_df <- x[-itr, , drop = FALSE]
    p_rf  <- ft_forest('y', names(x), 'w', 'unit', tune = TRUE)(tr_df, te_df)
    if (kind == 'forest') return(p_rf)
    (p_wls + pmin(pmax(p_rf, 0), 100)) / 2                  # avg
  }
  function(tr, te) {
    ote  <- if (design == 'ii') rep(NA_real_, nrow(te)) else te$o
    pred <- numeric(nrow(te))
    for (j in sort(unique(te$j))) {
      k <- te$j == j
      pred[k] <- one_age(tr[tr$j == j, , drop = FALSE], te[k, , drop = FALSE], ote[k], kind)
    }
    pred
  }
}


# Similarity covariates: cell items + age dummies (one matrix, same columns)
sim_cov <- function(dm, dr) {
  a <- bind_rows(dm[, c('j', xc)], dr[, c('j', xc)])
  x <- fill_reg_x(a, xc, cat_cols)
  for (j in sort(unique(a$j))[-1]) x[[paste0('age', j)]] <- as.numeric(a$j == j)
  x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  list(m = x[seq_len(nrow(dm)), , drop = FALSE], r = x[-seq_len(nrow(dm)), , drop = FALSE])
}
sx <- sim_cov(d, rec)

folds <- ft_folds(d$unit)
meth  <- c('wmean', 'other', 'wls_no', 'wls', 'forest', 'avg')
for (des in c('i', 'ii')) {
  cat('Design', des, '\n')
  fitters <- setNames(lapply(meth, mk_fitter, design = des), meth)
  cvd <- cv_predict(d, folds, fitters, cap = c(0, 100))
  nm  <- if (des == 'i') 'center_ft_share_cell' else 'center_ft_share_center'
  saveRDS(cvd, file.path(ft$out, paste0(nm, '_', yr, '_cv.rds')))
  ft_compare(ft, nm, cvd, 'y', meth, 'wls',
             note = paste('weight = center weight x enrollment at the age; unit = center; design', des,
                          if (des == 'i') '(one cell masked, other ages known)' else '(all ages of center masked, othm_na = 1)'))
  ft_similarity(ft, nm, cvd, 'y', meth, 'wls', x_masked = sx$m, x_missing = sx$r)
}
