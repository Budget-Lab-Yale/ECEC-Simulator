#------------------------------------------------------------------------------
# t_admin_ba_share.R -- fill test: BA share of admin-data centers' staff
# (group_totals() in the admin_supply block of run_nsece_processing(), 1a,
# both years; no admin source for education). Truth: college (0/1) of workers
# (role 1:2, college and full-time status known) of interviewed public-school
# centers (FAMPAY 1 paying, 2 free). Masked by center, 5 folds x 3, seed 76.
# Loss: share, MAE (plan: MAE). Weight: ft x worker weight (weighted FTE
# workers). Training uses ALL interviewed centers' workers in the training
# folds (the "all centers" alternative needs them); scored rows are the
# public-school truth rows only. Current: share among training public-school
# workers w/ the same FAMPAY. Alternatives: all centers; current; center
# size-band cells (children 0-5: <20, 20-49, 50-99, 100+, unknown); WLS.
# Sensitivity: recipients = admin centers.
#
# Run from repo root: Rscript src/fill_tests/t_admin_ba_share.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap <- load_cap(ft, 'run_nsece_exit')
cov <- nsece_center_cov(cap$nsece_cb) %>%
  mutate(band = as.character(cut(kids, c(-Inf, 19, 49, 99, Inf), labels = c('<20', '20-49', '50-99', '100+'))),
         band = coalesce(band, 'unknown')) %>%
  select(-cw)
stopifnot(!anyDuplicated(cov$id))

d <- cap$processed_wf %>%
  filter(role %in% 1:2, !is.na(college), !is.na(ft)) %>%
  inner_join(cov, by = 'id') %>%
  mutate(unit = id, y = college, w = ft * worker_weight, is_truth = pub %in% 1 & fampay %in% c(1, 2)) %>%
  filter(!is.na(w), w > 0)
cat('Workers', nrow(d), '| centers', n_distinct(d$unit), '| truth workers', sum(d$is_truth), '| truth centers',
    n_distinct(d$unit[d$is_truth]), '\n')

xs   <- c('lk', 'region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'fampay', 'pub', 'role')
cats <- setdiff(xs, 'lk')
fitters <- list(
  all_centers = ft_wmean('y'),
  pub_pay     = function(tr, te) {
    pub <- tr[tr$pub %in% 1, ]
    sh  <- tapply(seq_len(nrow(pub)), pub$fampay, function(k) weighted.mean(pub$y[k], pub$w[k]))
    p   <- unname(sh[as.character(te$fampay)])
    coalesce(p, weighted.mean(pub$y, pub$w))
  },
  size_band   = ft_cellmean('y', 'band'),
  wls         = ft_wls('y', xs, cats)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
saveRDS(cvd, file.path(ft$out, paste0('admin_ba_share_', ft$year, '_cv.rds')))

# Score truth rows only; .row re-indexed to truth rows for the similarity step
tru <- which(d$is_truth)
ct  <- cvd %>% filter(is_truth) %>% mutate(.row = match(.row, tru))
m   <- names(fitters)
ft_compare(ft, 'admin_ba_share', ct, 'y', m, 'pub_pay',
           note = 'weight = ft x worker weight (weighted FTE workers); unit = center; scored = public-school workers, training = all interviewed workers')

# Sensitivity: recipients = admin centers, center-level items only
if (!is.null(cap$nsece_cb_admin)) {
  items <- c('lk', 'region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban')
  adm   <- nsece_center_cov(cap$nsece_cb_admin)
  dt    <- d[tru, ]
  x <- fill_reg_x(bind_rows(dt[, items], adm[, items]), items, setdiff(items, 'lk'))
  x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  i <- seq_len(nrow(dt))
  tryCatch(ft_similarity(ft, 'admin_ba_share', ct, 'y', m, 'pub_pay', x_masked = x[i, , drop = FALSE], x_missing = x[-i, , drop = FALSE]),
           error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
} else cat('No nsece_cb_admin in capture -- similarity skipped\n')
