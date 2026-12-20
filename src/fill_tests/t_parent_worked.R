#------------------------------------------------------------------------------
# t_parent_worked.R -- fill test: parent work status, missing (1a, both
# years). Recipients: parents w/ no hours record, no D1a answer, no own adult
# calendar (mostly respondents' partners added as second parent,
# add_resp_partner(); 2026-12-18). Rule at test time ('zero'): hours NA -> 1b
# reads 0, so P(worked) = 0. Result 2026-12-18: logit chosen both years, now
# production (1a fill_logit_predict(), seeded draw).
# Truth: D1a "worked for pay last week" (1 = yes, 0 = no) of parents other
# than respondent who answered D1a (recipients are never respondent).
# Masked by household, 5 folds x 3, seed 76. Loss: squared error on
# probability (Brier), level; production draws worked ~ Bernoulli(p), seeded,
# so the probability is what the fill sets. Weight: household weight
# (weighted parents). Inputs: only items recipients have -- no section D
# (pay, D1a) or calendar (earner rank) items: focal child care band, income
# quintile, log income, age, focal child age, sex, parents in unit, poverty,
# region, urban, other parent's D1a, added-partner flag.
#
# Run from repo root: Rscript src/fill_tests/t_parent_worked.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap <- load_cap(ft, 'fill_forest_predict', seed = random_seed_base + 1210)
cl  <- cap$.caller
for (o in c('hours_x', 'no_record', 'worked_last_week', 'pu')) if (is.null(cl[[o]])) stop('capture lacks ', o)

# Inputs as production (1a work_status_x(): other parent's D1a, 1 yes / 2 no
# / -9 none, added-partner flag)
xv   <- WORK_STATUS_VARS
feat <- work_status_x(cl$hours_x, cl$pu, cl$worked_last_week)

d <- feat %>%
  filter(hhm_id != 1) %>%
  inner_join(cl$worked_last_week, by = c('hh_id', 'hhm_id')) %>%
  filter(!is.na(w), w > 0) %>%
  mutate(unit = hh_id, y = as.numeric(worked == 1L))
# Recipients: worked_filled (1a since fill), else D1a + calendar missing
rec <- cl$no_record %>%
  { if ('worked_filled' %in% names(.)) filter(., worked_filled) else filter(., is.na(worked), is.na(cal_hours)) } %>%
  select(hh_id, hhm_id) %>%
  inner_join(feat, by = c('hh_id', 'hhm_id'))
cat('Truth parents', nrow(d), '| households', n_distinct(d$unit), '| worked share (weighted)',
    round(weighted.mean(d$y, d$w), 3), '| added partners in truth', sum(d$added == 1),
    '| recipients', nrow(rec), '(added partners', sum(rec$added == 1), ')\n')

# Weighted logistic regression -- production fill (1a fill_logit_predict())
logit <- function(tr, te) fill_logit_predict(tr, tr$y, tr$w, te)

FSEED <- random_seed_base + 1214
fitters <- list(
  zero       = function(tr, te) rep(0, nrow(te)),
  wmean      = ft_wmean('y'),
  cell       = ft_cellmean('y', c('male', 'o_wk')),
  logit      = logit,
  forest     = ft_forest('y', xv, tune = FALSE, seed = FSEED),
  forest_tun = ft_forest('y', xv, unit = 'unit', tune = TRUE, seed = FSEED),
  avg        = ft_avg(ft_cellmean('y', c('male', 'o_wk')), ft_forest('y', xv, tune = FALSE, seed = FSEED))
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
saveRDS(cvd, file.path(ft$out, paste0('parent_worked_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'parent_worked', cvd, 'y', m, 'zero', select_by = 'mse',
           note = 'weight = household weight (weighted parents); unit = household; Brier (squared error on P(worked))')
if (nrow(rec) >= 10) {
  ft_similarity(ft, 'parent_worked', cvd, 'y', m, 'zero', select_by = 'mse',
                x_masked = as.data.frame(d[, xv]), x_missing = as.data.frame(rec[, xv]))
} else cat('Similarity check skipped: ', nrow(rec), ' recipients\n')
