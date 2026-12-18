#------------------------------------------------------------------------------
# t_admin_ba_share.R -- fill test: BA share of admin-data centers' staff
# (group_totals() in the admin_supply block of run_nsece_processing(), 1a,
# both years; no admin source for education). Truth: each interviewed
# public-school center's (FAMPAY 1 paying, 2 free) BA share -- weighted mean
# of college (0/1) over its workers (role 1:2, college and full-time status
# known), weight ft x worker weight. Masked by center, 5 folds x 3, seed 76.
# Methods predict workers (training uses ALL interviewed centers' workers in
# the training folds -- "all centers" alternative needs them); a center's
# prediction = same weighted mean of its workers' predictions. Loss: share,
# MSE (2026-12-18; was MAE on worker 0/1 -- MAE on 0/1 rewards predictions
# pushed toward 0 or 1, not the share). Weight: center's weighted FTE
# workers. Primary: observed MSE (5% rule vs observed center shares --
# stricter as sampling noise grows). Sensitivity: latent MSE, noise_var =
# center's sampling variance of its share (sum w^2 (y - share)^2 / (sum w)^2
# x n / (n - 1); 0 for one-worker centers, so noise understated). Current:
# share among training public-school workers w/ same FAMPAY. Alternatives:
# all centers; current; center size-band cells (children 0-5: <20, 20-49,
# 50-99, 100+, unknown); WLS. Sensitivity: recipients = admin centers.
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

# Center level: truth = center's weighted BA share, prediction = weighted mean
# of its workers' predictions, weight = center's weighted FTE workers. Whole
# center sits in one fold, so one row per center per repeat. .row indexes
# truth centers for the similarity step.
m   <- names(fitters)
ids <- sort(unique(d$unit[d$is_truth]))
ct  <- cvd %>%
  filter(is_truth) %>%
  group_by(.rep, .fold, unit) %>%
  summarise(across(all_of(m), ~ sum(w * .x) / sum(w)),
            noise     = sum(w^2 * (y - sum(w * y) / sum(w))^2) / sum(w)^2 * n() / max(n() - 1, 1),
            n_workers = n(),
            y         = sum(w * y) / sum(w),
            w         = sum(w),
            .groups = 'drop') %>%
  mutate(.row = match(unit, ids))
stopifnot(!anyNA(ct$.row), !anyDuplicated(ct[, c('.rep', 'unit')]))
cat('Center rows', nrow(ct), '| centers', n_distinct(ct$unit), '| median workers per center',
    median(ct$n_workers[ct$.rep == 1]), '| one-worker centers', sum(ct$n_workers[ct$.rep == 1] == 1), '\n')

ft_compare(ft, 'admin_ba_share', ct, 'y', m, 'pub_pay', select_by = 'mse',
           note = paste('truth = center BA share (weighted mean of worker college 0/1); prediction = weighted mean of',
                        'worker predictions; weight = center weighted FTE workers (ft x worker weight); unit = center;',
                        'scored = public-school centers, training = all interviewed workers; observed MSE'))

# Sensitivity: latent MSE -- center share's sampling variance subtracted.
# Predictions come from other folds' centers only, so independent of a
# held-out center's sampling noise (truth_independent).
lat <- compare_fills(fill = paste('admin_ba_share', ft$year, 'latent'), truth = ct$y, preds = as.list(ct[m]),
                     weight = ct$w / max(ct$.rep), unit = ct$unit, current = 'pub_pay', loss = 'level',
                     select_by = 'mse', mse_mode = 'latent', noise_var = ct$noise, truth_independent = TRUE)
print(lat %>% select(method, decision_loss, bias, qualifies, chosen, loss_change, inconclusive), digits = 3)
write_csv(lat %>% mutate(year = ft$year), file.path(ft$out, paste0('admin_ba_share_', ft$year, '_latent.csv')))

# Sensitivity: recipients = admin centers, center-level items only
if (!is.null(cap$nsece_cb_admin)) {
  items <- c('lk', 'region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban')
  adm   <- nsece_center_cov(cap$nsece_cb_admin)
  dt    <- cov[match(ids, cov$id), ]
  x <- fill_reg_x(bind_rows(dt[, items], adm[, items]), items, setdiff(items, 'lk'))
  x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  i <- seq_len(nrow(dt))
  tryCatch(ft_similarity(ft, 'admin_ba_share', ct, 'y', m, 'pub_pay', x_masked = x[i, , drop = FALSE],
                         x_missing = x[-i, , drop = FALSE], select_by = 'mse'),
           error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
} else cat('No nsece_cb_admin in capture -- similarity skipped\n')
