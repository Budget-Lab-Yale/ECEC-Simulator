#------------------------------------------------------------------------------
# t_no_parent_care.R -- fill test: care mix of children w/o parent in
# household (no_parent_care_dist, 1b, both years). Truth: NSECE no-parent
# children under 5 w/ a care category (ecec_choice x ecec_hours_choice), one
# row per child x category, y = 1 for the child's own category. Prediction =
# rule's share for that category from training children. Masked by household,
# 5 folds x 3, seed 76. Loss: squared error of shares (Brier), select_by mse.
# Weight: child weight (weighted children). Current: shares by caregiver work
# (cg_works), cell w/ < 5 records -> pooled. Same < 5 rule on every cell
# alternative.
#
# Data: processed NSECE tables of capture run, <root>/out<yy>/**/nsece_children_
# <year>.csv + nsece_enrollment_<year>.csv (else run_nsece_exit capture).
# Step 7 (similarity) not built: recipients are ACS caregiver units, which
# carry no caregiver-work item (cg_works is NSECE only), so no shared covariate
# set beyond age.
#
# Run from repo root: Rscript src/fill_tests/t_no_parent_care.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))
yy <- substr(ft$year, 3, 4)


# Processed NSECE children, enrollment (as 1b reads them)
read_tab <- function(name) {
  root <- file.path(Sys.getenv('FILL_CAPTURE_ROOT'), paste0('out', yy))
  f <- list.files(root, pattern = paste0('^nsece_', name, '_', ft$year, '\\.csv$'), recursive = TRUE, full.names = TRUE)
  if (length(f)) return(as_tibble(data.table::fread(f[1])))
  ex <- sort(list.files(ft$cap, pattern = '_run_nsece_exit\\.rds$', full.names = TRUE))
  if (!length(ex)) stop('No nsece_', name, ' csv under ', root, ' and no run_nsece_exit capture.')
  e <- readRDS(ex[length(ex)])
  as_tibble(e$processed_nsece_hh[[name]])
}

is_np <- function(x) is.na(x) | as.character(x) %in% c('', 'NA')
np <- read_tab('children') %>%
  filter(age < 5, is_np(parent_unit_id)) %>%
  inner_join(read_tab('enrollment') %>% select(hh_id, child_id, ecec_choice, ecec_hours_choice), by = c('hh_id', 'child_id')) %>%
  filter(!is.na(ecec_choice), ecec_choice != '', !is.na(ecec_hours_choice), ecec_hours_choice != '') %>%
  transmute(hh_id, child_id, w = child_weight, age = as.integer(age), cg_works = coalesce(as.integer(cg_works), 0L),
            cat = paste(ecec_choice, ecec_hours_choice, sep = ' | '))
cats <- sort(unique(np$cat))
cat('No-parent children', nrow(np), '| households', n_distinct(np$hh_id), '| categories', length(cats),
    '| caregiver works', sum(np$cg_works == 1L), '\n')

# One row per child x category
d <- np %>%
  tidyr::crossing(k = cats) %>%
  arrange(hh_id, child_id, k) %>%
  mutate(y = as.numeric(cat == k), unit = hh_id)


share_fit <- function(cells, min_n = 5L) {

  # Fitter: weighted category shares of training children by cell; cell w/ <
  # min_n children (or unseen) -> pooled shares
  function(tr, te) {
    kids <- tr %>% filter(y == 1)
    pooled <- kids %>% count(k = cat, wt = w, name = 'pool') %>% mutate(pool = pool / sum(pool))
    out <- te %>% left_join(pooled, by = 'k') %>% mutate(pool = coalesce(pool, 0))
    if (!length(cells)) return(out$pool)
    n_cell <- kids %>% count(across(all_of(cells)), name = 'n_kids')
    sh <- kids %>%
      count(across(all_of(cells)), k = cat, wt = w, name = 'cell_w') %>%
      group_by(across(all_of(cells))) %>% mutate(cell = cell_w / sum(cell_w)) %>% ungroup() %>%
      select(-cell_w) %>%
      inner_join(n_cell %>% filter(n_kids >= min_n), by = cells) %>% select(-n_kids)
    ok <- n_cell %>% filter(n_kids >= min_n) %>% mutate(.ok = TRUE)
    out <- out %>% left_join(ok %>% select(-n_kids), by = cells) %>% left_join(sh, by = c(cells, 'k'))
    # eligible cell, category not seen in cell -> 0, else pooled
    ifelse(!is.na(out$.ok), coalesce(out$cell, 0), out$pool)
  }
}

fitters <- list(
  pooled   = share_fit(character(0)),
  by_age   = share_fit('age'),
  work     = share_fit('cg_works'),
  work_age = share_fit(c('cg_works', 'age'))
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters, cap = c(0, 1))
saveRDS(cvd %>% select(.row, .rep, .fold, unit, w, y, k, all_of(names(fitters))),
        file.path(ft$out, paste0('no_parent_care_', ft$year, '_cv.rds')))

m <- names(fitters)
res <- ft_compare(ft, 'no_parent_care', cvd, 'y', m, 'work', select_by = 'mse', aggregate = FALSE,
                  note = 'weight = child weight (weighted children); unit = household; one row per child x category, Brier')

# Check (step 9): care-mix error of the total. Per repeat x fold, sum over categories of |predicted - actual
# weighted children| as share of weighted children, mean over folds; signed share of weight moved is 0 by
# construction (shares sum to 1), so only the absolute mix error is reported.
chk <- cvd %>%
  group_by(.rep, .fold, k) %>%
  summarise(across(all_of(m), ~ sum(w * .x) - sum(w * y)), act = sum(w * y), .groups = 'drop') %>%
  group_by(.rep, .fold) %>%
  summarise(across(all_of(m), ~ sum(abs(.x)) / sum(act)), .groups = 'drop') %>%
  summarise(across(all_of(m), mean)) %>%
  tidyr::pivot_longer(everything(), names_to = 'method', values_to = 'mix_abs_error_share')
print(chk, digits = 3)
write_csv(chk, file.path(ft$out, paste0('no_parent_care_', ft$year, '_checks.csv')))
