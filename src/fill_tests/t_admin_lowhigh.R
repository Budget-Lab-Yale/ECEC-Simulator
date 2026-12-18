#------------------------------------------------------------------------------
# t_admin_lowhigh.R -- fill test: Low / High split of paying admin-data
# programs (low_share in the admin_supply block of run_nsece_processing(),
# 1a, both years). Truth: 1 if Low, 0 if High, for priced Low / High cells of
# interviewed paying (FAMPAY 1) public-school centers. Masked by center,
# 5 folds x 3, seed 76. Loss: squared error, select_by 'mse' (shares split
# across sectors). Weight: enrollment FTE x center weight (weighted FTE
# children). Training uses ALL interviewed paying centers' priced cells in the
# training folds ("all paying centers" alternative); scored rows are the
# public-school cells only. Current: training public-school cells' FTE-weighted
# Low share. Alternatives: all paying centers; current; logistic regression;
# tuned forest (both on all paying cells, w/ public-school flag as an item).
# Low-total check: weighted Low FTE per fold. Few centers expected -- scorer
# marks < 10 units inconclusive.
#
# Run from repo root: Rscript src/fill_tests/t_admin_lowhigh.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap <- load_cap(ft, 'run_nsece_exit')
low <- 'Low-Priced Center-Based'
cov <- nsece_center_cov(cap$nsece_cb) %>% mutate(lk = coalesce(lk, 0)) %>% select(-cw, -kids)
stopifnot(!anyDuplicated(cov$id))

pc <- cap$processed_centers
if ('cell_share' %in% names(pc)) pc <- pc %>% filter(cell_share == 1)    # priced cells only, not forest-split ones
d <- pc %>%
  filter(!is.na(price), ecec_choice %in% c(low, 'High-Priced Center-Based'), !is.na(enrollment_fte), enrollment_fte > 0,
         !is.na(center_weight), center_weight > 0) %>%
  inner_join(cov, by = 'id') %>%
  filter(fampay %in% 1) %>%
  mutate(unit = id, y = as.numeric(ecec_choice == low), w = enrollment_fte * center_weight, is_truth = pub %in% 1)
cat('Paying priced cells', nrow(d), '| centers', n_distinct(d$unit), '| truth cells', sum(d$is_truth), '| truth centers',
    n_distinct(d$unit[d$is_truth]), '\n')

xs   <- c('pub', 'lk', 'region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'age_bin')
cats <- setdiff(xs, c('lk', 'pub'))
d$age_bin <- factor(as.character(d$age_bin))

logit <- function(tr, te) {
  x <- fill_reg_x(bind_rows(tr, te), xs, cats)
  x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  i <- seq_len(nrow(tr))
  fit <- suppressWarnings(glm(y ~ ., data = cbind(y = tr$y, x[i, , drop = FALSE]), family = quasibinomial(), weights = tr$w))
  b <- coef(fit); b[is.na(b)] <- 0
  as.numeric(plogis(cbind(1, as.matrix(x[-i, , drop = FALSE])) %*% b))
}
fitters <- list(
  all_paying = ft_wmean('y'),
  pub_pay    = function(tr, te) {
    pub <- tr[tr$pub %in% 1, ]
    rep(if (nrow(pub) && sum(pub$w) > 0) weighted.mean(pub$y, pub$w) else weighted.mean(tr$y, tr$w), nrow(te))
  },
  logit      = logit,
  forest_tun = ft_forest('y', xs, unit = 'unit', tune = TRUE, probability = TRUE)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
saveRDS(cvd, file.path(ft$out, paste0('admin_lowhigh_', ft$year, '_cv.rds')))

# Score public-school cells only; .row re-indexed to truth rows
tru <- which(d$is_truth)
ct  <- cvd %>% filter(is_truth) %>% mutate(.row = match(.row, tru))
m   <- names(fitters)
ft_compare(ft, 'admin_lowhigh', ct, 'y', m, 'pub_pay', loss = 'level', select_by = 'mse', aggregate = FALSE,
           note = 'truth = 1 if Low; weight = enrollment FTE x center weight (weighted FTE children); unit = center; scored = public-school cells')

# Step 9: weighted Low FTE per repeat x fold (folds w/ no Low truth skipped)
chk <- map_dfr(m, function(mm) {
  ct %>% group_by(.rep, .fold) %>%
    summarise(rel = sum(w * .data[[mm]]) / sum(w * y) - 1, .groups = 'drop') %>%
    filter(is.finite(rel)) %>%
    summarise(method = mm, total_mean_abs_rel = mean(abs(rel)), total_mean_rel_bias = mean(rel), n_folds = n())
})
print(chk, digits = 3)
write_csv(chk %>% mutate(year = ft$year), file.path(ft$out, paste0('admin_lowhigh_', ft$year, '_checks.csv')))

# Sensitivity: recipients = paying admin centers' cells are not built here (no cell file); use admin centers' items
if (!is.null(cap$nsece_cb_admin)) {
  items <- c('lk', 'region', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban')
  adm   <- nsece_center_cov(cap$nsece_cb_admin) %>% mutate(lk = coalesce(lk, 0))
  dt    <- d[tru, ]
  x <- fill_reg_x(bind_rows(dt[, items], adm[, items]), items, setdiff(items, 'lk'))
  x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  i <- seq_len(nrow(dt))
  tryCatch(ft_similarity(ft, 'admin_lowhigh', ct, 'y', m, 'pub_pay', select_by = 'mse', x_masked = x[i, , drop = FALSE],
                         x_missing = x[-i, , drop = FALSE]),
           error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
} else cat('No nsece_cb_admin in capture -- similarity skipped\n')
