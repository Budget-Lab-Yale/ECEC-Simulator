#------------------------------------------------------------------------------
# t_parent_hours.R -- fill test: parent work hours, missing (1a, both years).
# Truth: reported weekly hours of parents who worked last week (donors of
# production fill). Masked by household, 5 folds x 3, seed 76. Loss: hours,
# MAE. Weight: household weight (weighted parents). Current: PMM on forest
# (fill_forest_predict(pmm = TRUE), seed base + 1210, production settings).
# Decision rests on the share at NSECE_WORK_LINE (26 / 28 hours), not MAE:
# the model reads filled hours through that line (primary caregiver's
# employment_choice_pc, cg_works) and the forest mean puts nearly every
# parent above it (leak review 2026-12-20).
# Leak check: earner_n (calendar HI / LO slot = parent w/ more hours) was an
# input until 2026-12-20. forest_earner keeps it, to show the leak.
# Checks: share at 35+ and at the work line, donor-weighted and reweighted
# to recipients (n_parents x sex cells), by sex; recipients' fill by group.
#
# Run from repo root: Rscript src/fill_tests/t_parent_hours.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap  <- load_cap(ft, 'fill_forest_predict', seed = random_seed_base + 1210)
hv   <- names(cap$x_train)
dn   <- cap$.caller$donors
need <- cap$.caller$need
stopifnot(nrow(dn) == length(cap$y_train), all(dn$hours == cap$y_train), !('earner_n' %in% hv))
d <- dn %>% mutate(unit = hh_id, y = hours, np_sex = paste0('np', n_parents, '_m', male),
                   sex = if_else(male == 1, 'male', 'female'))
line <- NSECE_WORK_LINE[[as.character(ft$year)]]
cat('Donors', nrow(d), '| households', n_distinct(d$unit), '| recipients', nrow(need), '| inputs:',
    paste(hv, collapse = ' '), '| work line', line, '\n')

# Leak check: earner_n alone vs all inputs (weighted linear R2)
r2 <- function(f) { m <- lm(f, data = d, weights = w)
  1 - sum(d$w * resid(m)^2) / sum(d$w * (d$y - weighted.mean(d$y, d$w))^2) }
cat(sprintf('Leak check: weighted R2 earner_n alone %.3f | all inputs %.3f | all inputs + earner_n %.3f\n',
            r2(y ~ earner_n), r2(reformulate(hv, 'y')), r2(reformulate(c(hv, 'earner_n'), 'y'))))

cat_cols <- c('region', 'urban')
sd_ <- random_seed_base + 1210
fitters <- list(
  wmean         = ft_wmean('y'),
  cell          = ft_cellmean('y', c('male', 'band_n')),
  wls           = ft_wls('y', hv, cat_cols),
  forest        = ft_forest('y', hv, tune = FALSE, seed = sd_),
  forest_tun    = ft_forest('y', hv, unit = 'unit', tune = TRUE),
  avg           = ft_avg(ft_wls('y', hv, cat_cols), ft_forest('y', hv, tune = FALSE, seed = sd_)),
  pmm           = ft_forest('y', hv, tune = FALSE, seed = sd_, pmm = TRUE),
  forest_earner = ft_forest('y', c(hv, 'earner_n'), tune = FALSE, seed = sd_)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, Inf))
saveRDS(cvd, file.path(ft$out, paste0('parent_hours_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'parent_hours', cvd, 'y', m, 'pmm',
           note = paste('weight = household weight (weighted parents); unit = household;',
                        'decision on share at work line (reweight_share), not MAE; forest_earner = leak check'))

# Share checks, donor-weighted, per repeat x fold
chk <- map_dfr(c(35, line), function(thr) map_dfr(m, function(mm) {
  cvd %>% group_by(.rep, .fold) %>%
    summarise(err = sum(w * (.data[[mm]] >= thr)) / sum(w) - sum(w * (y >= thr)) / sum(w), .groups = 'drop') %>%
    summarise(signed = mean(err), mean_abs = mean(abs(err)), sd = sd(err)) %>%
    mutate(method = mm, thr = thr, .before = 1)
}))
cat('Share at threshold, donor-weighted (signed mean, mean |fold error|):\n'); print(chk, n = 40, width = 150, digits = 3)
write_csv(chk %>% mutate(year = ft$year), file.path(ft$out, paste0('parent_hours_', ft$year, '_share.csv')))

# Reweighted to recipients: n_parents x sex cells, household weights
hx <- cap$.caller$hours_x
need <- need %>% mutate(np_sex = paste0('np', n_parents, '_m', male)) %>%
  left_join(hx %>% select(hh_id, hhm_id, w_hh = w), by = c('hh_id', 'hhm_id')) %>% mutate(w_hh = coalesce(w_hh, 0))
w_rec <- tapply(need$w_hh, need$np_sex, sum)
for (thr in c(35, line)) {
  ft_reweight(ft, 'parent_hours', cvd, m, 'np_sex', w_rec, thr = thr)
  ft_reweight(ft, 'parent_hours_by_sex', cvd, m, 'np_sex', w_rec, thr = thr, by = 'sex')
}

# Recipients' fill: calendar record w/ 0 hours vs no record, by sex
ph  <- cap$.caller$parent_hours
grp <- if (!is.null(ph)) if_else(paste(need$hh_id, need$hhm_id) %in% paste(ph$hh_id, ph$hhm_id), 'record_0h', 'no_record') else rep('all', nrow(need))
wm  <- function(x, w) if (sum(w) > 0) weighted.mean(x, w) else NA_real_
cat('Recipients, fill under each method, by group and sex (household-weighted):\n')
for (mm in c('forest', 'pmm', 'forest_earner')) {
  p <- fitters[[mm]](d, need)
  for (g in c('all', unique(grp))) for (s in c(-1, 0, 1)) {
    k <- (if (g == 'all') rep(TRUE, nrow(need)) else grp == g) & (if (s < 0) TRUE else need$male == s)
    if (!any(k)) next
    cat(sprintf('    %-14s %-10s %-6s n %5d | mean %.1f h | share 35+ %.3f | share %d+ %.3f | median %.1f\n',
                mm, g, c('all', 'female', 'male')[s + 2], sum(k), wm(p[k], need$w_hh[k]), wm(p[k] >= 35, need$w_hh[k]),
                line, wm(p[k] >= line, need$w_hh[k]), median(p[k])))
  }
}

ft_similarity(ft, 'parent_hours', cvd, 'y', m, 'pmm', x_masked = as.data.frame(d[, hv]),
              x_missing = as.data.frame(need[, hv]))
