#------------------------------------------------------------------------------
# t_admin_ft_share.R -- fill test: admin-data centers' full-time share of
# children 0-5 (predict_admin_ft_share(), 1a, 2024 only; 2019 uses the
# offering rule 1 / 0 / 0.5, no forest, no test). Truth: child-weighted known
# full-time share of interviewed centers (the forest's training rows). Masked
# by center, 5 folds x 3, seed 76. Loss: share, MAE. Weight: center weight x
# children (weighted children). Predictions clamped [0, 1]. Current: forest
# (fill_forest_predict, seed base + 1212, production settings). Alternatives:
# weighted mean; offering rule 1 / 0 / 0.5; offering cell means; WLS; current;
# average of WLS + forest. Sensitivity: recipients = admin centers.
#
# Run from repo root: Rscript src/fill_tests/t_admin_ft_share.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
year <- as.integer(commandArgs(TRUE)[1])
if (year != 2024) stop('Admin full-time share forest runs in 2024 only (2019 uses the offering rule) -- no test for ', year)
ft <- ft_setup(year)

cap            <- load_cap(ft, 'predict_admin_ft_share')
nsece_cb       <- cap$nsece_cb
nsece_cb_admin <- cap$nsece_cb_admin

# Training rows, offering proxy, covariates -- same prep as predict_admin_ft_share()
ages <- c('INF', '1YR', '2YR', '3YR', '4YR', '5YR')
col  <- function(d, x) if (x %in% names(d)) as.numeric(d[[x]]) else rep(NA_real_, nrow(d))
cbi  <- nsece_cb %>% filter(CB9_METH_DATA_SOURCE %in% 1)

E  <- sapply(ages, function(a) col(cbi, paste0('CB9_ENRL_', a)))
FT <- sapply(ages, function(a) col(cbi, paste0('CB9_ENRL_FT_', a)))
filled_ft <- sapply(ages, function(a) col(cbi, paste0('FILL_FT_', a)) %in% 1)
ok <- !is.na(FT) & FT >= 0 & !is.na(E) & E > 0 & !filled_ft
ok[col(cbi, 'FILL_ENRL_CENTER') %in% 1, ] <- FALSE
e_ok <- ifelse(ok, E, 0)
den  <- rowSums(e_ok)
ft_s <- if_else(den > 0, rowSums(e_ok * ifelse(ok, FT, 0)) / 100 / pmax(den, 1e-9), NA_real_)

hrs <- sapply(c('MON', 'TUE', 'WED', 'THU', 'FRI'), function(d) col(cbi, paste0('CB9_SCHDL_TOTHRS_', d)))
hrs[!is.na(hrs) & hrs <= 0] <- NA
mh       <- rowMeans(hrs, na.rm = TRUE)
full_day <- !is.na(mh) & mh >= 6
dropin   <- col(cbi, 'CB9_A14_DROPIN') %in% 1
off_i    <- case_when(full_day & !dropin ~ 'full_only', !full_day & !dropin ~ 'part_only', TRUE ~ 'both_or_else')

full  <- col(nsece_cb_admin, 'CB9_ADMIN_FULLTIME_CARE')
part  <- col(nsece_cb_admin, 'CB9_ADMIN_PARTTIME_CARE')
off_a <- case_when(full %in% 1 & part %in% 2 ~ 'full_only', full %in% 2 & part %in% 1 ~ 'part_only', TRUE ~ 'both_or_else')

xs   <- c('off_f', 'lk', 'fed', 'state', 'mix', 'pk', 'poverty', 'urban', 'region')
cv_i <- nsece_center_cov(cbi) %>% mutate(off_f = factor(off_i), y = ft_s)
cv_a <- nsece_center_cov(nsece_cb_admin) %>% mutate(off_f = factor(off_a))
d    <- cv_i %>% filter(!is.na(y), kids > 0, !is.na(cw), cw > 0) %>% mutate(unit = id, w = cw * kids)
cat('Training rows', nrow(d), '| centers', n_distinct(d$unit), '| admin recipients', nrow(cv_a), '| seed', cap$seed, '\n')

cats  <- setdiff(xs, 'lk')
forest <- ft_forest('y', xs, tune = FALSE, seed = cap$seed)
wls    <- ft_wls('y', xs, cats)
fitters <- list(
  wmean    = ft_wmean('y'),
  offering = function(tr, te) unname(c(full_only = 1, part_only = 0, both_or_else = 0.5)[as.character(te$off_f)]),
  cell     = ft_cellmean('y', 'off_f'),
  wls      = wls,
  forest   = forest,
  avg      = ft_avg(wls, forest)
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
saveRDS(cvd, file.path(ft$out, paste0('admin_ft_share_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'admin_ft_share', cvd, 'y', m, 'forest',
           note = 'weight = center weight x children 0-5 (weighted children); unit = center; aggregate = weighted full-time children')

# Sensitivity: recipients = all admin centers (dummy design, constant columns dropped)
x <- fill_reg_x(bind_rows(d[, xs], cv_a[, xs]), xs, cats)
x <- x[, vapply(x, function(v) length(unique(v)) > 1, logical(1)), drop = FALSE]
i <- seq_len(nrow(d))
tryCatch(ft_similarity(ft, 'admin_ft_share', cvd, 'y', m, 'forest', x_masked = x[i, , drop = FALSE], x_missing = x[-i, , drop = FALSE]),
         error = function(e) cat('similarity failed:', conditionMessage(e), '\n'))
