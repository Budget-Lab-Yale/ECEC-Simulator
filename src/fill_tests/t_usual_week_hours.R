#------------------------------------------------------------------------------
# t_usual_week_hours.R -- fill test: usual-week hours for regular
# arrangements w/ 0 reported hours (impute_usual_week_hours(), 1a, both
# years). Truth: reported weekly hours of regular arrangements, typical-week
# households (production predicts recipients as typical week, so scored rows
# match that). Training: all donors. Masked by household, 5 folds x 3, seed
# 76. Loss: hours, MAE. Weight: child weight (weighted children).
# Current: PMM on forest (5 nearest OOB predictions, random donor).
# Leak check: weekly cost (HH9_WEEKLY_PAYMENT_TC = rate x calendar hours)
# and the paid / free code built from it were inputs until 2026-12-20.
# pmm_cost keeps them, to show the leak. Recipients are 88% free (0 hours
# -> payment 0), donors 77-80%.
# Checks (step 9): share of arrangements at 20+ hours, donor-weighted and
# reweighted to recipients (care type cells); for paid center arrangements,
# side of Low/High cut and log hourly price error; for paid home-based,
# ratio-of-totals price (D14 question: are filled hours good enough for
# prices).
#
# Run from repo root: Rscript src/fill_tests/t_usual_week_hours.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap <- load_cap(ft, 'impute_usual_week_hours')
providers <- cap$providers; nsece_hh <- cap$nsece_hh; children <- cap$children; parent_units <- cap$parent_units

# Same data prep as impute_usual_week_hours() (1a)
hhv <- nsece_hh %>%
  transmute(
    hh_id   = HH9_METH_CASEID,
    typical = (if ('HH9_METH_QUEXVERSION' %in% names(nsece_hh)) HH9_METH_QUEXVERSION %in% c(2, 3) else FALSE) |
              (if ('HH9_SUMMERQUEX' %in% names(nsece_hh)) HH9_SUMMERQUEX %in% 1 else FALSE),
    pov     = case_when(is.na(HH9_POV_RATIO_TC) | HH9_POV_RATIO_TC < 0 ~ 'na', HH9_POV_RATIO_TC < 1 ~ '<1',
                        HH9_POV_RATIO_TC < 2 ~ '1-2', HH9_POV_RATIO_TC < 4 ~ '2-4', TRUE ~ '4+'),
    region  = as.character(HH9_REGION)
  )
pc <- parent_units %>%
  mutate(
    h1 = coalesce(as.numeric(hours1), 0), h2 = coalesce(as.numeric(hours2), 0),
    two = !is.na(hhm_id2), same = two & (male1 == male2) %in% TRUE,
    pc_h  = case_when(!two ~ h1, same ~ pmin(h1, h2), male1 %in% 0L ~ h1, male2 %in% 0L ~ h2, TRUE ~ h1),
    oth_h = case_when(!two ~ -1, same ~ pmax(h1, h2), male1 %in% 0L ~ h2, male2 %in% 0L ~ h1, TRUE ~ h2)
  ) %>%
  select(hh_id, parent_unit_id, two, pc_h, oth_h)
kid <- children %>% select(hh_id, child_id, parent_unit_id, age_months, child_weight) %>%
  left_join(pc, by = c('hh_id', 'parent_unit_id'))
p <- providers %>% mutate(row_id = row_number()) %>% left_join(hhv, by = 'hh_id') %>%
  left_join(kid %>% select(-parent_unit_id), by = c('hh_id', 'child_id'))
reg <- p %>% filter(regular %in% 1)
tot <- reg %>% group_by(hh_id, child_id) %>%
  summarise(n_reg = n(), tot_h = sum(pmax(hours, 0, na.rm = TRUE)), .groups = 'drop')
reg <- reg %>% left_join(tot, by = c('hh_id', 'child_id')) %>%
  mutate(
    type = factor(as.character(type_raw)),
    # Leak inputs (dropped from production 2026-12-20), kept for pmm_cost
    pay  = factor(case_when(is.na(net_weekly_cost) ~ 'unknown', net_weekly_cost > 0 ~ 'paid', TRUE ~ 'free')),
    cost = coalesce(pmax(net_weekly_cost, 0), -1), age_m = coalesce(as.numeric(age_months), -1),
    pc_h = coalesce(pc_h, -1), oth_h = coalesce(oth_h, -1), two = as.numeric(coalesce(two, FALSE)),
    careloc = factor(as.character(coalesce(careloc, -9))), headstart = coalesce(as.numeric(headstart), 0),
    pubprek = coalesce(as.numeric(pubprek), 0), priorrel = coalesce(as.numeric(priorrel), -9),
    subs = as.numeric(coalesce(subsidy_weekly, 0) > 0), n_reg = coalesce(n_reg, 1L),
    other_h = pmax(coalesce(tot_h, 0) - pmax(coalesce(hours, 0), 0), 0),
    pov = factor(coalesce(pov, 'na')), region = factor(coalesce(region, 'na')),
    typical = as.numeric(typical %in% TRUE), w = coalesce(child_weight, 0)
  )
feats <- c('type', 'age_m', 'pc_h', 'oth_h', 'two', 'careloc', 'headstart', 'pubprek',
           'priorrel', 'subs', 'n_reg', 'other_h', 'pov', 'region', 'typical')
feats_leak <- c(feats, 'pay', 'cost')
need   <- reg %>% filter(hours %in% 0)
donors <- reg %>% filter(hours > 0, w > 0) %>% mutate(unit = hh_id, y = hours)
cat('Donors', nrow(donors), '(typical week', sum(donors$typical == 1), ') | recipients', nrow(need),
    '(typical week', sum(need$typical == 1), ')\n')
cat(sprintf('Leak check: pay = free, donors %.2f, recipients %.2f | type 3 share, donors %.2f, recipients %.2f\n',
            mean(donors$pay == 'free'), mean(need$pay == 'free'), mean(donors$type == '3'), mean(need$type == '3')))

# Production forest settings (impute_usual_week_hours: 500 trees, leaf 10)
NT <- as.integer(Sys.getenv('FT_THREADS', '1'))
rf_fit <- function(tr, fx = feats) ranger(x = as.data.frame(tr[, fx]), y = tr$y, case.weights = tr$w, num.trees = 500,
                                         min.node.size = 10, seed = 1124, num.threads = NT)
as_typ <- function(te, fx = feats) { x <- as.data.frame(te[, fx]); x$typical <- 1; x }
pmm_of <- function(fx) function(tr, te) {
  fit <- rf_fit(tr, fx)
  pn  <- predict(fit, as_typ(te, fx), num.threads = NT)$predictions
  po  <- fit$predictions
  with_seed(1124, vapply(pn, function(v) tr$y[order(abs(po - v))[1:5][sample.int(5, 1)]], numeric(1)))
}
fitters <- list(
  cell = ft_cellmean('y', 'type'),
  donor = function(tr, te) {
    # Old rule, w/o the payment code: random donor in type cell (else any donor)
    with_seed(76, vapply(seq_len(nrow(te)), function(i) {
      pool <- which(tr$type == te$type[i])
      if (!length(pool)) pool <- seq_len(nrow(tr))
      tr$y[pool[sample.int(length(pool), 1, prob = tr$w[pool])]]
    }, numeric(1)))
  },
  wls = ft_wls('y', feats, c('type', 'careloc', 'pov', 'region')),
  forest_mean = function(tr, te) predict(rf_fit(tr), as_typ(te), num.threads = NT)$predictions,
  pmm = pmm_of(feats),
  avg = function(tr, te) {
    (ft_wls('y', feats, c('type', 'careloc', 'pov', 'region'))(tr, te) +
       predict(rf_fit(tr), as_typ(te), num.threads = NT)$predictions) / 2
  },
  pmm_cost = pmm_of(feats_leak)
)
cvd <- cv_predict(donors, ft_folds(donors$unit), fitters, cap = c(0, 168))
saveRDS(cvd, file.path(ft$out, paste0('usual_week_hours_', ft$year, '_cv.rds')))
m <- names(fitters)
elig <- cvd$typical == 1
ft_compare(ft, 'usual_week_hours', cvd, 'y', m, 'pmm', eligible = elig,
           note = paste('weight = child weight (weighted children); unit = household; scored rows typical-week donors;',
                        'pmm_cost = leak check (cost, pay inputs)'))

# Step 9 + D14 checks, per repeat x fold, scored rows only
ce <- cvd[elig, ]
cut <- get_center_price_cut(providers, children)
chk <- map_dfr(m, function(mm) {
  ce %>% group_by(.rep, .fold) %>%
    summarise(
      share20_err = sum(w * (.data[[mm]] >= 20)) / sum(w) - sum(w * (y >= 20)) / sum(w),
      side20_agree = sum(w * ((.data[[mm]] >= 20) == (y >= 20))) / sum(w),
      ctr_side_agree = {
        k <- type_raw == 4 & net_weekly_cost > 0 & net_weekly_cost_status == 'OK'
        sum((w * ((net_weekly_cost / .data[[mm]] < cut) == (net_weekly_cost / y < cut)))[k]) / sum(w[k])
      },
      ctr_log_price_mae = {
        k <- type_raw == 4 & net_weekly_cost > 0 & net_weekly_cost_status == 'OK'
        sum((w * abs(log(y) - log(pmax(.data[[mm]], 0.25))))[k]) / sum(w[k])
      },
      hb_ratio_err = {
        k <- type_raw %in% 1:3 & !(careloc %in% '1') & !(priorrel %in% 1) & net_weekly_cost > 0 &
          net_weekly_cost_status == 'OK'
        (sum((w * net_weekly_cost)[k]) / sum((w * .data[[mm]])[k])) / (sum((w * net_weekly_cost)[k]) / sum((w * y)[k])) - 1
      },
      .groups = 'drop') %>%
    summarise(across(-c(.rep, .fold), list(mean = mean, sd = sd)), n_folds = n()) %>%
    mutate(method = mm, .before = 1)
})
cat('Center price cut used: $', round(cut, 2), '/hr\n', sep = '')
print(chk, width = 200, digits = 3)
write_csv(chk %>% mutate(year = ft$year, price_cut = cut), file.path(ft$out, paste0('usual_week_hours_', ft$year, '_checks.csv')))

# Reweighted to recipients' care type mix (child weights); 20+ share
w_rec <- tapply(need$w, as.character(need$type), sum)
ft_reweight(ft, 'usual_week_hours', ce, m, 'type', w_rec, thr = 20)

# Recipients' fill (child-weighted), all and by the payment code the leak saw
wm <- function(x, w) if (sum(w) > 0) weighted.mean(x, w) else NA_real_
cat('Recipients, fill under each method (child-weighted):\n')
for (mm in c('pmm', 'forest_mean', 'pmm_cost')) {
  p <- fitters[[mm]](donors, need)
  for (g in c('all', 'paid', 'free', 'unknown')) {
    k <- if (g == 'all') rep(TRUE, nrow(need)) else need$pay == g
    if (!any(k)) next
    cat(sprintf('    %-12s %-8s n %5d | mean %.1f h | share 20+ %.3f | median %.1f\n',
                mm, g, sum(k), wm(p[k], need$w[k]), wm(p[k] >= 20, need$w[k]), median(p[k])))
  }
}

ft_similarity(ft, 'usual_week_hours', cvd, 'y', m, 'pmm',
              x_masked = as.data.frame(donors[, setdiff(feats, 'typical')]),
              x_missing = as.data.frame(need[, setdiff(feats, 'typical')]))
