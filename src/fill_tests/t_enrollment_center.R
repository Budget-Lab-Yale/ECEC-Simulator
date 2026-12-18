#------------------------------------------------------------------------------
# t_enrollment_center.R -- fill tests: 2024 enrollment, whole center unknown
# (1a, 2024 only; 2019 has no whole-center nonresponse). Two compare calls,
# centers in 5 folds x 3, seed 76, unit = center.
#   (a) total: truth = CB9_ENRL_0TO5 of training-eligible interviewed centers
#       (production's fit set). Loss: children, MAE. Weight: center weight.
#       Total check: weighted children. Current: WLS of log(max(total, 1))
#       w/ Duan smearing (fill_center_enrollment_nonresponse()).
#   (b) age split: truth rows = responding centers x 6 ages, truth = age share
#       (percentage points). Loss: share points, MAE. Weight: center weight.
#       Current: auspice mean shares (cells w/ >= 30 centers, else overall).
# Similarity: recipients = the real whole-center nonresponse centers.
# Results: enrollment_total_<yr>*, enrollment_split_<yr>*.
#
# Run from repo root: Rscript src/fill_tests/t_enrollment_center.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
yr <- as.integer(commandArgs(TRUE)[1])
ft <- ft_setup(yr)

if (!length(list.files(ft$cap, pattern = '^[0-9]{3}_fill_center_enrollment_nonresponse\\.rds$'))) {
  msg <- paste('No fill_center_enrollment_nonresponse capture for', yr, '-- fill not run in that year.')
  cat(msg, '\n')
  writeLines(msg, file.path(ft$out, paste0('enrollment_center_', yr, '_NOCAPTURE.txt')))
  quit(save = 'no', status = 0)
}

cap  <- load_cap(ft, 'fill_center_enrollment_nonresponse')
cb   <- cap$nsece_cb
ages <- cap$ages
col  <- function(x) if (x %in% names(cb)) as.numeric(cb[[x]]) else rep(NA_real_, nrow(cb))
E    <- sapply(ages, function(a) col(paste0('CB9_ENRL_', a)))
ds1  <- cb$CB9_METH_DATA_SOURCE %in% 1
all_neg <- ds1 & rowSums(E == -1, na.rm = TRUE) == length(ages)
cat('Whole-center nonresponse centers in capture:', sum(all_neg), '\n')

aus <- col('CB9_PRGM_AUSPICE_EXP')
pub <- col('CB9_METH_PUBSCHFLAG')
tot <- col('CB9_ENRL_0TO5')
cv  <- nsece_center_cov(cb) %>%
  mutate(auspice = factor(if_else(is.na(aus) | aus < 0, -99, aus)),
         pubf    = factor(if_else(is.na(pub), -99, pub)),
         lt      = log(pmax(tot, 1)))
fvars <- c('region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'auspice', 'pubf')
cv_chr <- cv %>% mutate(across(all_of(fvars), as.character))

# Similarity covariates: dummies of the factor items (no kids: unknown for recipients)
sim_cov <- function(a_masked, a_missing) {
  a <- bind_rows(a_masked[, fvars], a_missing[, fvars])
  x <- model.matrix(~ ., data = a)[, -1, drop = FALSE]
  x <- as.data.frame(x[, apply(x, 2, function(v) length(unique(v)) > 1), drop = FALSE])
  list(m = x[seq_len(nrow(a_masked)), , drop = FALSE], r = x[-seq_len(nrow(a_masked)), , drop = FALSE])
}
rec <- cv_chr[all_neg, ]


#---- (a) total children 0-5 --------------------------------------------------
train <- ds1 & !all_neg & !is.na(tot) & tot >= 0 & !is.na(cv$cw) & cv$cw > 0
d <- cv_chr[train, ] %>% mutate(unit = id, w = cw, y = tot[train])
cat('Total: training centers', nrow(d), '| weighted mean', round(weighted.mean(d$y, d$w), 1), '\n')


fit_log <- function(smear_on) {

  # WLS of log(max(total, 1)) on factor items; level unseen in training -> base level
  function(tr, te) {
    fv <- fvars[vapply(fvars, function(v) length(unique(tr[[v]])) > 1, logical(1))]
    trf <- tr; tef <- te
    for (v in fv) {
      lv <- levels(factor(tr[[v]]))
      trf[[v]] <- factor(tr[[v]], levels = lv)
      nv <- as.character(te[[v]])
      tef[[v]] <- factor(if_else(nv %in% lv, nv, lv[1]), levels = lv)
    }
    fit <- lm(reformulate(fv, 'lt'), data = trf, weights = w)
    sm  <- if (smear_on) weighted.mean(exp(residuals(fit)), weights(fit)) else 1
    pmax(exp(suppressWarnings(predict(fit, newdata = tef))) * sm, 0)
  }
}

wmedian <- function(y, w) { o <- order(y); y <- y[o]; cw <- cumsum(w[o]) / sum(w); y[which(cw >= 0.5)[1]] }

fit_total <- list(
  wmean      = ft_wmean('y'),
  median     = function(tr, te) rep(wmedian(tr$y, tr$w), nrow(te)),
  cell_aus   = ft_cellmean('y', 'auspice'),
  log_nosm   = fit_log(FALSE),
  log_smear  = fit_log(TRUE),
  forest_tun = ft_forest('y', fvars, 'w', 'unit', tune = TRUE)
)
d$lt <- log(pmax(d$y, 1))
cvt <- cv_predict(d, ft_folds(d$unit), fit_total, cap = c(0, Inf))
saveRDS(cvt, file.path(ft$out, paste0('enrollment_total_', yr, '_cv.rds')))
mt <- names(fit_total)
ft_compare(ft, 'enrollment_total', cvt, 'y', mt, 'log_smear',
           note = 'weight = center weight (weighted children for the total check); unit = center; truth = children 0-5 of interviewed centers with known total')
if (any(all_neg)) {
  sx <- sim_cov(d, rec)
  ft_similarity(ft, 'enrollment_total', cvt, 'y', mt, 'log_smear', x_masked = sx$m, x_missing = sx$r)
}


#---- (b) age split ----------------------------------------------------------
resp <- ds1 & !all_neg & rowSums(!is.na(E) & E >= 0) == length(ages) & rowSums(pmax(E, 0), na.rm = TRUE) > 0 & !is.na(cv$cw)
sh   <- E[resp, , drop = FALSE] / rowSums(E[resp, , drop = FALSE])
base <- cv_chr[resp, ] %>% mutate(unit = id, w = cw)
d2   <- bind_rows(lapply(seq_along(ages), function(j) { yj <- 100 * sh[, j]; base %>% mutate(j = j, y = yj) }))
cat('Split: responding centers', nrow(base), '| rows', nrow(d2), '\n')

by_age <- function(f) function(tr, te) {
  p <- numeric(nrow(te))
  for (j in sort(unique(te$j))) p[te$j == j] <- f(tr[tr$j == j, , drop = FALSE], te[te$j == j, , drop = FALSE])
  p
}
overall <- by_age(function(a, b) rep(weighted.mean(a$y, a$w), nrow(b)))
auspice <- by_age(function(a, b) {
  ov <- weighted.mean(a$y, a$w)
  m  <- a %>% group_by(auspice) %>% summarise(m = weighted.mean(y, w), n = n(), .groups = 'drop') %>% filter(n >= 30)
  coalesce(m$m[match(b$auspice, m$auspice)], ov)               # cell of >= 30 centers, else overall
})
forest_age <- by_age(function(a, b) ft_forest('y', fvars, 'w', 'unit', tune = TRUE)(a, b))
fit_split <- list(overall = overall, aus_share = auspice, forest_tun = forest_age)
cvs <- cv_predict(d2, ft_folds(d2$unit), fit_split, cap = c(0, 100))
saveRDS(cvs, file.path(ft$out, paste0('enrollment_split_', yr, '_cv.rds')))
ms <- names(fit_split)
ft_compare(ft, 'enrollment_split', cvs, 'y', ms, 'aus_share', aggregate = FALSE,
           note = 'weight = center weight; unit = center; truth = age share (points) of responding centers, 6 age rows per center; no total check (shares sum to 100)')
if (any(all_neg)) {
  sx2 <- sim_cov(base, rec)
  ft_similarity(ft, 'enrollment_split', cvs, 'y', ms, 'aus_share', x_masked = sx2$m[match(d2$unit, base$unit), , drop = FALSE],
                x_missing = sx2$r)
}
