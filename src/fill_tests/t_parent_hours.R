#------------------------------------------------------------------------------
# t_parent_hours.R -- fill test: parent work hours, missing (1a, both years).
# Truth: reported weekly hours of parents who worked last week (donors of
# production fill). Masked by household, 5 folds x 3, seed 76. Loss: hours,
# MAE. Weight: household weight (weighted parents). Current: forest mean
# (fill_forest_predict, seed base + 1210, production settings).
#
# Run from repo root: Rscript src/fill_tests/t_parent_hours.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap  <- load_cap(ft, 'fill_forest_predict', seed = random_seed_base + 1210)
hv   <- names(cap$x_train)
dn   <- cap$.caller$donors
need <- cap$.caller$need
stopifnot(nrow(dn) == length(cap$y_train), all(dn$hours == cap$y_train))
d <- dn %>% mutate(unit = hh_id, y = hours)
cat('Donors', nrow(d), '| households', n_distinct(d$unit), '| recipients', nrow(need), '\n')

cat_cols <- c('region', 'urban')
fitters <- list(
  wmean      = ft_wmean('y'),
  cell       = ft_cellmean('y', c('earner_n', 'band_n')),
  wls        = ft_wls('y', hv, cat_cols),
  forest     = ft_forest('y', hv, tune = FALSE, seed = random_seed_base + 1210),
  forest_tun = ft_forest('y', hv, unit = 'unit', tune = TRUE),
  avg        = ft_avg(ft_wls('y', hv, cat_cols), ft_forest('y', hv, tune = FALSE, seed = random_seed_base + 1210))
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, Inf))
saveRDS(cvd, file.path(ft$out, paste0('parent_hours_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'parent_hours', cvd, 'y', m, 'forest', note = 'weight = household weight (weighted parents); unit = household')
ft_similarity(ft, 'parent_hours', cvd, 'y', m, 'forest', x_masked = as.data.frame(d[, hv]),
              x_missing = as.data.frame(need[, hv]))
