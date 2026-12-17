#------------------------------------------------------------------------------
# t_c17_recode.R -- fill test: 2019 C17 recode (recode_2019_center_coding()).
# Runs on 2024 data only (2019 has no C17): Rscript src/fill_tests/t_c17_recode.R 2024
#
# Truth: 2024 children 0-5 w/ an arrangement C17 moved (regular arrangement,
# type 4 or 6, C17 = 5 or 10), Head Start / pre-K arrangements excluded as in
# the production target. Pool = 2024 eligible children: would have a regular
# type-5 arrangement w/o C17 (type 5, or moved) and no regular type-4 one
# that C17 did not move. Children w/ a moved Head Start / pre-K arrangement
# are left out of the pool (2019 codes those as center already).
# Covariates (as production): type-5 weekly hours group (<10, 10-19, 20-34,
# 35+), paid (any such arrangement w/ weekly payment > 0), household income
# (>= $147,857, mean log income; 2024 dollars).
# Masked by household, 5 folds x 3, seed 76. Loss: squared error of P(moved)
# vs 0/1, MSE. Weight: child weight. Unit: household. Aggregate check:
# moved weight in the fold vs predicted.
#   cells       hours group x paid cell share (cell < 5 training children ->
#               overall share)
#   calibrated  production rule: logit calibration per age band on the
#               held-out fold's eligible pool. Targets from training folds:
#               moved weight = training moved share x pool weight (band),
#               means of z among training moved children. Pool that cannot
#               reach the targets (calibrate_logit stops) -> cell share for
#               that band (counted, printed)
#   logit       quasibinomial logit on the 6 production covariates
#   forest_tun  tuned probability forest (min.node.size 5, 10, 25 inside
#               training folds) on the same covariates
# Similarity: recipients = 2019 eligible children (cap19 recode capture), same
# covariates.
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
yr <- as.integer(commandArgs(TRUE)[1])
if (yr != 2024) stop('C17 test scores 2024 data (2019 has no C17 item). Run with 2024.')
ft <- ft_setup(yr)

INC_CUT <- 147857                    # production: 2024 moved children's median income, 2024 $
CPI_24  <- 313.689 / 255.657         # 2019 -> 2024 $ (production)
ZC <- c('z_h1019', 'z_h2034', 'z_h35', 'z_paid', 'z_hi', 'z_linc')


#--- child x provider table from the household file ------------------------------

build_providers <- function(hh) {
  xy <- function(p) grep(paste0('^HH9_', p, '_[1-9]_[0-9]+$'), names(hh), value = TRUE)
  cols <- c(xy('CHILDREN'), xy('REGCARE'), xy('TYPEOFCARE_AGG'), xy('HEADSTART'), xy('PUBPREK'),
            xy('HRS_WEEK_PROV'), xy('WEEKLY_PAYMENT_TC'))
  c17 <- hh %>%
    select(hh_id = HH9_METH_CASEID, matches('^HH9_C17_TYPEACTIV_R_[0-9]+$')) %>%
    pivot_longer(-hh_id, names_to = 'provider_id', names_pattern = 'HH9_C17_TYPEACTIV_R_([0-9]+)$', values_to = 'c17') %>%
    mutate(provider_id = as.integer(provider_id))
  hh %>%
    select(hh_id = HH9_METH_CASEID, all_of(cols)) %>%
    pivot_longer(-hh_id, names_to = c('name', 'child_id', 'provider_id'),
                 names_pattern = '(HH9_[A-Z0-9_]+)_([1-9])_([0-9]+)$', values_to = 'value') %>%
    mutate(child_id = as.integer(child_id), provider_id = as.integer(provider_id)) %>%
    pivot_wider() %>%
    filter(HH9_CHILDREN == 1) %>%
    left_join(c17, by = c('hh_id', 'provider_id')) %>%
    transmute(hh_id, child_id, provider_id, regular = HH9_REGCARE, type_raw = HH9_TYPEOFCARE_AGG,
              headstart = HH9_HEADSTART, pubprek = HH9_PUBPREK, hours = HH9_HRS_WEEK_PROV,
              net_weekly_cost = HH9_WEEKLY_PAYMENT_TC, c17)
}


#--- children: covariates as recode_2019_center_coding() builds them -------------

build_kids <- function(providers, children, households, inc_scale) {
  if (!('c17' %in% names(providers))) providers$c17 <- NA_real_          # 2019: no C17
  arr <- providers %>%
    mutate(reg    = regular %in% 1,
           moved  = reg & type_raw %in% c(4, 6) & c17 %in% c(5, 10),
           hs     = headstart %in% 1 | pubprek %in% 1,
           is5    = reg & (type_raw %in% 5 | moved),
           is4    = reg & type_raw %in% 4 & !moved)
  kids <- arr %>%
    group_by(hh_id, child_id) %>%
    summarise(center = any(is4), other5 = any(is5),
              hours5 = sum(pmax(hours[is5], 0, na.rm = TRUE)),
              paid5  = any(is5 & net_weekly_cost > 0, na.rm = TRUE),
              moved  = any(moved & !hs), moved_hs = any(moved & hs), .groups = 'drop')
  kids <- children %>%
    filter(age_months < 72) %>%
    select(hh_id, child_id, age_months, child_weight) %>%
    left_join(kids, by = c('hh_id', 'child_id')) %>%
    left_join(households %>% select(hh_id, income), by = 'hh_id') %>%
    mutate(across(c(center, other5, paid5, moved, moved_hs), ~ coalesce(.x, FALSE)),
           hours5 = coalesce(hours5, 0),
           inc24  = if_else(is.na(income) | income < 0, NA_real_, income * inc_scale),
           band   = if_else(age_months < 36, 'under 3', '3 to 5'),
           eligible = other5 & !center & !moved_hs) %>%
    arrange(hh_id, child_id)
  el  <- kids$eligible & !is.na(kids$inc24)
  o   <- order(kids$inc24[el])
  med <- kids$inc24[el][o][which(cumsum(kids$child_weight[el][o]) / sum(kids$child_weight[el]) >= 0.5)[1]]
  kids %>%
    mutate(hi = !is.na(inc24) & inc24 >= INC_CUT, linc = log1p(coalesce(inc24, med)),
           z_h1019 = as.numeric(hours5 >= 10 & hours5 < 20), z_h2034 = as.numeric(hours5 >= 20 & hours5 < 35),
           z_h35 = as.numeric(hours5 >= 35), z_paid = as.numeric(paid5), z_hi = as.numeric(hi), z_linc = linc,
           hgrp = case_when(hours5 >= 35 ~ 3L, hours5 >= 20 ~ 2L, hours5 >= 10 ~ 1L, TRUE ~ 0L))
}


#--- 2024 pool ---------------------------------------------------------------------

ex  <- load_cap(ft, 'run_nsece_exit')
stopifnot(all(c('nsece_hh', 'children', 'households') %in% names(ex)))
prov24 <- build_providers(ex$nsece_hh)
cat('2024 provider rows', nrow(prov24), '| moved arrangements (regular, type 4/6, C17 5 or 10):',
    sum(prov24$regular %in% 1 & prov24$type_raw %in% c(4, 6) & prov24$c17 %in% c(5, 10)),
    '| of which Head Start / pre-K:',
    sum(prov24$regular %in% 1 & prov24$type_raw %in% c(4, 6) & prov24$c17 %in% c(5, 10) &
          (prov24$headstart %in% 1 | prov24$pubprek %in% 1)), '(documented: 103 and 13)\n')
kids24 <- build_kids(prov24, ex$children, ex$households, 1)
rm(ex); invisible(gc())
cat('2024 children 0-5', nrow(kids24), '| moved (ex Head Start / pre-K)', sum(kids24$moved), 'children,',
    round(sum(kids24$child_weight[kids24$moved])), 'weighted (documented target: 114, 507k) | of which in pool',
    sum(kids24$moved & kids24$eligible), '\n')

d <- kids24 %>% filter(eligible) %>%
  mutate(unit = hh_id, w = child_weight, y = as.numeric(moved), paid = z_paid) %>%
  select(unit, w, y, band, hgrp, paid, all_of(ZC)) %>% as.data.frame()
cat('Pool: eligible children', nrow(d), '| households', n_distinct(d$unit), '| moved', sum(d$y), 'children, weighted share',
    round(weighted.mean(d$y, d$w), 4), '| weighted pool', round(sum(d$w)), '\n')


#--- rules -------------------------------------------------------------------------

FALLBACKS <- new.env(); FALLBACKS$n <- 0L; FALLBACKS$calls <- 0L
cells <- ft_cellmean('y', c('hgrp', 'paid'))

calibrated <- function(tr, te) {
  p <- cells(tr, te)                                            # fallback
  mv <- tr[tr$y == 1, ]
  if (nrow(mv) < 5) return(p)
  target <- colSums(mv[, ZC] * mv$w) / sum(mv$w)
  for (b in unique(te$band)) {
    i  <- which(te$band == b)
    sh <- weighted.mean(tr$y[tr$band == b], tr$w[tr$band == b])
    TT <- sh * sum(te$w[i])
    FALLBACKS$calls <- FALLBACKS$calls + 1L
    if (!is.finite(TT) || TT <= 0) { FALLBACKS$n <- FALLBACKS$n + 1L; next }
    z  <- cbind(1, as.matrix(te[i, ZC]))
    q  <- tryCatch(calibrate_logit(z, te$w[i], c(TT, TT * target)), error = function(e) NULL)
    if (is.null(q)) FALLBACKS$n <- FALLBACKS$n + 1L else p[i] <- q
  }
  p
}

plain_logit <- function(tr, te) {
  fit <- suppressWarnings(glm(y ~ z_h1019 + z_h2034 + z_h35 + z_paid + z_hi + z_linc, family = quasibinomial(),
                              data = tr, weights = w / mean(w)))
  as.numeric(suppressWarnings(predict(fit, te, type = 'response')))
}

fitters <- list(
  cells      = cells,
  calibrated = calibrated,
  logit      = plain_logit,
  forest_tun = ft_forest('y', ZC, w = 'w', unit = 'unit', tune = TRUE, probability = TRUE)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
cat('Calibrated logit: band pools that fell back to cell shares', FALLBACKS$n, 'of', FALLBACKS$calls, '\n')
saveRDS(cvd, file.path(ft$out, paste0('c17_recode_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'c17_recode', cvd, 'y', m, 'calibrated', loss = 'level', select_by = 'mse',
           note = paste('weight = child weight (weighted children); unit = household; truth = 2024 C17-moved child in 2024 eligible pool;',
                        'MSE of P(moved); calibrated logit band pools falling back to cells:', FALLBACKS$n, 'of', FALLBACKS$calls))


#--- similarity: recipients = 2019 eligible children ---------------------------------

ft19 <- list(cap = file.path(Sys.getenv('FILL_CAPTURE_ROOT'), 'cap19'), year = 2019, out = ft$out)
if (dir.exists(ft19$cap)) {
  r19 <- tryCatch(load_cap(ft19, 'recode_2019_center_coding'), error = function(e) NULL)
  if (!is.null(r19)) {
    k19 <- build_kids(r19$providers, r19$children, r19$households, CPI_24) %>% filter(eligible)
    cat('2019 eligible children (recipients)', nrow(k19), '\n')
    ft_similarity(ft, 'c17_recode', cvd, 'y', m, 'calibrated', x_masked = d[, ZC], x_missing = as.data.frame(k19[, ZC]),
                  select_by = 'mse')
  }
}
