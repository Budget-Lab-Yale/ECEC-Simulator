#------------------------------------------------------------------------------
# t_hb_hours.R -- fill test: home-based owner, helper weekly hours unreported
# (fill_hb_hours(), 1a, both years). Truth: reported owner hours (listed
# providers, same filters as production); reported helper hours (providers w/
# helpers). Masked by provider (hb_id), 5 folds x 3, seed 76. Loss: hours,
# MAE. Weight: provider weight (owner); provider weight x helpers (helper).
# Predictions clamped [0, 60] like production. Total check: weighted hours
# per fold. Current: WLS on 26 HB9_ items (helper: + owner's own hours).
# Alternatives: weighted mean; WLS on 5 core items; current; tuned forest;
# average of WLS + tuned forest.
#
# Run from repo root: Rscript src/fill_tests/t_hb_hours.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap      <- load_cap(ft, 'fill_hb_hours')
nsece_hb <- cap$nsece_hb
hb_hours <- cap$hb_hours

# Items, filters as fill_hb_hours()
x_cols <- c('HB9_ENRL_TOTAL', 'HB9_ENRL_PAID_NUMCH', 'HB9_ENRL_SAMEHH', 'HB9_ENRL_HOMELESS', 'HB9_PRGM_PAID',
            'HB9_PRGM_SPONSOR_L', 'HB9_REGION', 'HB9_COMM_URBAN_DENSITY', 'HB9_COMM_POVERTY_DENSITY', 'HB9_H2_NUMHELP',
            'HB9_STAFF_PRCNT_OUTSIDE', 'HB9_STAFF_PRCNT_PAID', 'HB9_STAFF_PRCNT_UNDER30YRS', 'HB9_STAFF_PRCNT_OVER60YRS',
            'HB9_STAFF_EDUC_PRCNT_4YR', 'HB9_CAREER_EDUC', 'HB9_TOTAL_EVENING_TC', 'HB9_TOTAL_NONSTD_TC',
            'HB9_TOTAL_OVERNIGHT_TC', 'HB9_TOTAL_WEEKEND_TC', 'HB9_RVNU_WEEKLY', 'HB9_RVNU_GOVT_NUMCH_CCSUBS',
            'HB9_CHAR_PAST_UNPAIDREL', 'HB9_CHAR_PAST_PAIDREL', 'HB9_CHAR_PAST_PAIDNOREL', 'HB9_CHAR_PAST_LICENSED')
core5    <- c('HB9_ENRL_TOTAL', 'HB9_PRGM_PAID', 'HB9_REGION', 'HB9_COMM_URBAN_DENSITY', 'HB9_H2_NUMHELP')
cat_cols <- c('HB9_REGION', 'HB9_COMM_URBAN_DENSITY')

s <- nsece_hb %>%
  filter(HB9_METH_SAMPLE_SOURCE == 2, HB9_ENRL_TOTAL >= 0, HB9_CAREER_EDUC > 0, HB9_H2_NUMHELP > -4,
         HB9_STAFF_EDUC_PRCNT_4YR != -1, HB9_STAFF_EDUC_PRCNT_4YR != -3) %>%
  mutate(hb_id     = HB9_METH_CASEID,
         w         = as.numeric(HB9_METH_WEIGHT),
         n_helpers = if_else(HB9_H2_NUMHELP == -2, 0, as.numeric(HB9_H2_NUMHELP))) %>%
  inner_join(hb_hours, by = 'hb_id')

# Forest inputs: raw items, NA -> -9 (ranger takes no NA)
f_cols <- function(cols) paste0('f_', cols)
for (cn in c(x_cols, 'own_hrs')) s[[paste0('f_', cn)]] <- coalesce(as.numeric(s[[cn]]), -9)

# Sim design: dummies + numeric, constant columns dropped, split masked / missing
sim_x <- function(masked, missing, cols, cats) {
  x    <- fill_reg_x(bind_rows(masked, missing), cols, cats)
  x    <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
  i    <- seq_len(nrow(masked))
  list(m = x[i, , drop = FALSE], n = x[-i, , drop = FALSE])
}

run_one <- function(fill, d, recipients, cols26, cols5) {
  cat('\n==', fill, ft$year, '| truth rows', nrow(d), '| providers', n_distinct(d$unit), '| recipients', nrow(recipients), '\n')
  reg26 <- ft_wls('y', cols26, cat_cols)
  fitters <- list(
    wmean      = ft_wmean('y'),
    reg5       = ft_wls('y', cols5, cat_cols),
    reg26      = reg26,
    forest_tun = ft_forest('y', f_cols(cols26), unit = 'unit', tune = TRUE),
    avg        = ft_avg(reg26, ft_forest('y', f_cols(cols26), unit = 'unit', tune = TRUE))
  )
  cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 60))
  saveRDS(cvd, file.path(ft$out, paste0(fill, '_', ft$year, '_cv.rds')))
  m <- names(fitters)
  ft_compare(ft, fill, cvd, 'y', m, 'reg26',
             note = paste('weight =', if (fill == 'hb_owner_hours') 'provider weight (weighted providers)' else
                            'provider weight x helpers (weighted helpers)', '; unit = provider; aggregate = weighted hours'))
  if (nrow(recipients) > 0) {
    sx <- sim_x(d, recipients, cols26, cat_cols)
    tryCatch(ft_similarity(ft, fill, cvd, 'y', m, 'reg26', x_masked = sx$m, x_missing = sx$n),
             error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
  } else cat('No recipients -- similarity skipped\n')
}

# Owner hours
own <- s %>% filter(!is.na(own_hrs)) %>% mutate(unit = hb_id, y = own_hrs)
run_one('hb_owner_hours', own, s %>% filter(is.na(own_hrs)), x_cols, core5)

# Helper hours: providers w/ helpers, owner's own hours added, weight = w x helpers
hlp <- s %>% filter(n_helpers > 0, !is.na(helper_hrs)) %>% mutate(unit = hb_id, y = helper_hrs, w = w * n_helpers)
run_one('hb_helper_hours', hlp, s %>% filter(n_helpers > 0, is.na(helper_hrs)) %>% mutate(w = w * n_helpers),
        c(x_cols, 'own_hrs'), c(core5, 'own_hrs'))
