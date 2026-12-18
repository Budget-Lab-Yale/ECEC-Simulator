#------------------------------------------------------------------------------
# t_admin_staff.R -- fill test: admin-data centers' staff counts refit where
# NORC imputed them (admin_supply block of run_nsece_processing(), 1a, 2024
# only -- 2019 file has no imputation flag). Truth: staff per child of centers
# with counts from records (imp == 0, staff > 0, kids > 0, weight > 0 -- the
# forest's training rows). Masked by center, 5 folds x 3, seed 76. Loss: log
# staff per child. Weight: center weight. Current: ranger forest (500 trees,
# mtry half, min node 5, seed 1117) on log ratio, retransformed w/ weighted
# OOB smearing, refit inside each training fold. Regressions retransform w/
# weighted in-sample Duan smearing. Total check: weighted total staff
# (w x kids x ratio) per fold. Sensitivity: recipients = NORC-imputed rows.
#
# Run from repo root: Rscript src/fill_tests/t_admin_staff.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
year <- as.integer(commandArgs(TRUE)[1])
if (year != 2024) stop('Admin staff refit runs in 2024 only -- no test for ', year)
ft <- ft_setup(year)

cap <- load_cap(ft, 'ranger_seed1117')
cl  <- cap$.caller
fr  <- cl$fit_rows
fcols <- names(cl$fit_df)
refit <- cl$imp %in% 1 & !is.na(cl$kids) & cl$kids > 0    # same formula as 1a (defined after the forest fit)

d <- as_tibble(cl$fit_df[fr, ]) %>%
  mutate(unit = if (!is.null(cl$nsece_cb_admin)) cl$nsece_cb_admin$CB9_METH_CASEID[fr] else which(fr),
         w = cl$w[fr], kids = cl$kids[fr], staff = cl$staff[fr], y = staff / kids)
stopifnot(all(is.finite(d$y)), all(d$y > 0), n_distinct(d$unit) == nrow(d))
cat('Truth rows', nrow(d), '| centers', n_distinct(d$unit), '| NORC-imputed recipients', sum(refit), '\n')

# Production forest (settings from constants.R) w/ weighted OOB smearing, fit on training fold only
forest <- function(tr, te) {
  yl  <- log(tr$y)
  fit <- ranger(y = yl, x = as.data.frame(tr[, fcols]), case.weights = tr$w, num.trees = ADMIN_STAFF_RF_NUM_TREES,
                min.node.size = ADMIN_STAFF_RF_MIN_NODE_SIZE, mtry = ceiling(length(fcols) / 2), seed = 1117, num.threads = 1)
  oob <- !is.na(fit$predictions)
  sm  <- weighted.mean(exp(yl[oob] - fit$predictions[oob]), tr$w[oob])
  exp(predict(fit, data = as.data.frame(te[, fcols]), num.threads = 1)$predictions) * sm
}

# Log regression, weighted Duan smearing from training residuals
reg_log <- function(cols, cats) function(tr, te) {
  x  <- fill_reg_x(bind_rows(tr, te), cols, cats)
  i  <- seq_len(nrow(tr))
  yl <- log(tr$y)
  p  <- fill_reg_predict(x[i, , drop = FALSE], yl, tr$w, x)
  exp(p[-i]) * weighted.mean(exp(yl - p[i]), tr$w)
}

reg_all <- reg_log(fcols, setdiff(fcols, 'lk'))
fitters <- list(
  wmean   = ft_wmean('y'),
  reg_lk  = reg_log('lk', character(0)),
  reg_all = reg_all,
  forest  = forest,
  avg     = ft_avg(reg_all, forest)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters)
saveRDS(cvd, file.path(ft$out, paste0('admin_staff_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'admin_staff', cvd, 'y', m, 'forest', weight = 'w', loss = 'log', aggregate = FALSE,
           note = 'truth = staff per child; weight = center weight (weighted centers); unit = center; total check in _checks.csv')

# Step 9: weighted total staff, per repeat x fold
chk <- map_dfr(m, function(mm) {
  cvd %>% group_by(.rep, .fold) %>%
    summarise(rel = sum(w * kids * .data[[mm]]) / sum(w * kids * y) - 1, .groups = 'drop') %>%
    summarise(method = mm, total_mean_abs_rel = mean(abs(rel)), total_mean_rel_bias = mean(rel), n_folds = n())
})
print(chk, digits = 3)
write_csv(chk %>% mutate(year = ft$year), file.path(ft$out, paste0('admin_staff_', ft$year, '_checks.csv')))

# Sensitivity: recipients = NORC-imputed rows
x <- fill_reg_x(bind_rows(cl$fit_df[fr, ], cl$fit_df[refit, ]), fcols, setdiff(fcols, 'lk'))
x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
i <- seq_len(nrow(d))
tryCatch(ft_similarity(ft, 'admin_staff', cvd, 'y', m, 'forest', weight = 'w', loss = 'log',
                       x_masked = x[i, , drop = FALSE], x_missing = x[-i, , drop = FALSE]),
         error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
