#------------------------------------------------------------------------------
# t_acs_caregiver.R -- fill test: ACS caregiver of children 12 and under w/
# no parent in household (caregiver_links, 1b, both years). Truth: households
# where an adult (18+) reports GCRESPON = 2 and a child 12 or under has no
# parent link (MOMLOC, POPLOC, MOMLOC2, POPLOC2 all 0) -- caregiver = that
# grandparent (householder if among them, else lowest PERNUM), as 1b picks.
# GCRESPON masked: each method scores every adult 18+ in the household and
# picks the highest score (ties -> lowest PERNUM). Hit = pick equals truth.
# Loss: error rate (level, truth 1 vs hit 0/1). Masked by household, 5 folds
# x 3, seed 76. Weight: household weight HHWT (weighted households). Current:
# householder. Alternatives: cell rate (RELATE x age band), logistic
# regression, tuned forest (min.node.size by inner 3-fold on training
# households). Step 7: recipients = households w/ a no-parent child and no
# grandparent reporting GCRESPON = 2 (where 1b falls back to householder),
# household covariates.
#
# Data: raw ACS ipums_usa.csv (columns needed only) + grandparent_caregivers_
# <year>.csv from the dependency folders of config/default_paths.yaml (ACS-<y>
# if listed, else ACS), as 1b reads them. FILL_ACS_DIR overrides the folder.
#
# Run from repo root: Rscript src/fill_tests/t_acs_caregiver.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))


# ACS folder as 1b picks it
acs_dir <- Sys.getenv('FILL_ACS_DIR')
if (!nzchar(acs_dir)) {
  y <- readLines('config/default_paths.yaml')
  root <- sub("^\\s*input:\\s*'([^']+)'.*", '\\1', grep("^\\s*input:", y, value = TRUE)[1])
  dep  <- function(k) {
    l <- grep(paste0("^\\s+", k, ":\\s*'"), y, value = TRUE)
    if (length(l)) sub(paste0("^\\s+", k, ":\\s*'([^']+)'.*"), '\\1', l[1]) else NA_character_
  }
  acs_dir <- paste0(root, dep(if (!is.na(dep(paste0('ACS-', ft$year)))) paste0('ACS-', ft$year) else 'ACS'))
}
cat('ACS folder', acs_dir, '\n')

cols <- c('YEAR', 'SERIAL', 'GQ', 'PERNUM', 'HHWT', 'AGE', 'SEX', 'MARST', 'RELATE', 'SPLOC', 'MOMLOC', 'POPLOC',
          'MOMLOC2', 'POPLOC2', 'EDUC', 'EMPSTATD')
gc <- data.table::fread(file.path(acs_dir, paste0('grandparent_caregivers_', ft$year, '.csv')),
                        select = c('SERIAL', 'PERNUM', 'GCRESPON')) %>% as_tibble()
acs <- data.table::fread(file.path(acs_dir, 'ipums_usa.csv'), select = cols) %>% as_tibble() %>%
  filter(YEAR == ft$year, GQ %in% 1:2) %>%
  left_join(gc, by = c('SERIAL', 'PERNUM')) %>%
  rename(hh = SERIAL)
cat('ACS persons', nrow(acs), '| households', n_distinct(acs$hh), '\n')

# Child 12 and under w/ no parent link (inferred mothers only apply where no GCRESPON grandparent -> not truth rows)
acs <- acs %>% mutate(par_link = (MOMLOC > 0 | POPLOC > 0 | MOMLOC2 > 0 | POPLOC2 > 0) %in% TRUE)
np_kid <- acs %>% filter(AGE <= 12, !par_link) %>%
  group_by(hh) %>% summarise(n_np_kids = n(), np_age_min = min(AGE), .groups = 'drop')
is_parent <- acs %>% select(hh, MOMLOC, POPLOC, MOMLOC2, POPLOC2) %>%
  tidyr::pivot_longer(-c(hh), values_to = 'p') %>% filter(p > 0) %>% distinct(hh, PERNUM = p) %>% mutate(has_child_hh = 1L)

hh <- acs %>% group_by(hh) %>%
  summarise(w = first(HHWT), n_members = n(), n_adults = sum(AGE >= 18), head_age = first(AGE[PERNUM == 1]),
            head_male = first(as.numeric(SEX[PERNUM == 1] == 1)), any55 = as.numeric(any(AGE >= 55)),
            gp_pernum = { r <- AGE >= 18 & GCRESPON %in% 2L
                          if (!any(r)) NA_integer_ else if (any(PERNUM[r] == 1)) 1L else as.integer(min(PERNUM[r])) },
            .groups = 'drop') %>%
  inner_join(np_kid, by = 'hh')
truth <- hh %>% filter(!is.na(gp_pernum))
recip <- hh %>% filter(is.na(gp_pernum))
cat('Households w/ no-parent child:', nrow(hh), '| w/ GCRESPON = 2 grandparent (truth):', nrow(truth),
    '| fallback (recipients):', nrow(recip), '| unweighted\n')
cat('Householder is caregiver (unweighted):', round(mean(truth$gp_pernum == 1), 4), '\n')

lv_rel <- c(1, 2, 3, 5, 6, 7, 9, 99)
cand <- acs %>% filter(AGE >= 18) %>%
  semi_join(truth, by = 'hh') %>%
  left_join(is_parent, by = c('hh', 'PERNUM')) %>%
  left_join(truth %>% select(hh, gp_pernum, n_members, n_adults, n_np_kids, np_age_min), by = 'hh') %>%
  transmute(hh, PERNUM, hit = as.numeric(PERNUM == gp_pernum),
            relate_g = factor(if_else(RELATE %in% lv_rel, as.numeric(RELATE), 99), levels = lv_rel),
            age_band = cut(AGE, c(17, 44, 54, 64, 74, Inf), labels = FALSE),
            age = AGE, age2 = AGE^2, male = as.numeric(SEX == 1), married = as.numeric(MARST %in% 1:2),
            has_spouse = as.numeric(SPLOC > 0), employed = as.numeric(EMPSTATD %in% c(10, 14)), educ = EDUC,
            has_child_hh = coalesce(has_child_hh, 0L), age_gap = AGE - np_age_min, n_adults, n_np_kids, n_members)
stopifnot(all(tapply(cand$hit, cand$hh, sum) == 1))
cat('Candidates', nrow(cand), '| per household', round(nrow(cand) / nrow(truth), 2), '\n')
fx <- c('relate_g', 'age', 'age2', 'male', 'married', 'has_spouse', 'employed', 'educ', 'has_child_hh', 'age_gap',
        'n_adults', 'n_np_kids', 'n_members')
cand_by_hh <- split(cand, cand$hh)

d <- truth %>% transmute(unit = hh, hh, w, y = 1, gp_pernum)


pick_hit <- function(te, score_by_cand) {

  # Hit (0/1) per test household: highest score, ties -> lowest PERNUM
  s <- score_by_cand %>% group_by(hh) %>% arrange(desc(score), PERNUM, .by_group = TRUE) %>% slice(1) %>% ungroup()
  as.numeric(s$hit[match(te$hh, s$hh)])
}

cand_of <- function(df) bind_rows(cand_by_hh[as.character(df$hh)])


fit_householder <- function(tr, te) as.numeric(te$gp_pernum == 1)


fit_cell <- function(min_n = 5L) {

  # Fitter: caregiver rate by RELATE group x age band among training candidates (cell < min_n -> overall rate)
  function(tr, te) {
    ct <- cand_of(tr); cv <- cand_of(te)
    all <- mean(ct$hit)
    cm <- ct %>% group_by(relate_g, age_band) %>% summarise(.m = mean(hit), .n = n(), .groups = 'drop') %>% filter(.n >= min_n)
    cv$score <- coalesce(cv %>% left_join(cm, by = c('relate_g', 'age_band')) %>% pull(.m), all)
    pick_hit(te, cv)
  }
}


fit_logit <- function(tr, te) {
  ct <- cand_of(tr); cv <- cand_of(te)
  f <- glm(reformulate(fx, 'hit'), data = ct, family = binomial())
  cv$score <- predict(f, cv, type = 'response')
  pick_hit(te, cv)
}


fit_forest <- function(tune = TRUE, num.trees = 500L) {

  # Fitter: probability forest on candidates; min.node.size by inner 3-fold (by household) on training
  # households, hit rate, grid FT_TUNE_GRID (seed 76)
  fp <- function(ct, cv, mns) {
    ct$yy <- factor(ct$hit, levels = c(0, 1))
    f <- ranger(reformulate(fx, 'yy'), data = as.data.frame(ct[, c(fx, 'yy')]), probability = TRUE, num.trees = num.trees,
                min.node.size = mns, seed = FILL_FOLD_SEED, num.threads = 1)
    predict(f, as.data.frame(cv[, fx]), num.threads = 1)$predictions[, '1']
  }
  function(tr, te) {
    ct <- cand_of(tr); cv <- cand_of(te)
    mns <- 5L
    if (tune) {
      hh_u <- unique(tr$hh)
      fi <- with_seed(FILL_FOLD_SEED, sample(rep_len(1:3, length(hh_u))))[match(ct$hh, hh_u)]
      err <- vapply(FT_TUNE_GRID, function(s) {
        e <- 0
        for (k in 1:3) {
          a <- ct[fi != k, ]; b <- ct[fi == k, ]
          b$score <- fp(a, b, s)
          bh <- tr[tr$hh %in% b$hh, ]
          e <- e + sum(bh$w * (1 - pick_hit(bh, b)))
        }
        e
      }, numeric(1))
      mns <- FT_TUNE_GRID[which.min(err)]
    }
    cv$score <- fp(ct, cv, mns)
    pick_hit(te, cv)
  }
}


fitters <- list(
  householder = fit_householder,
  cell        = fit_cell(),
  logit       = fit_logit,
  forest_tun  = fit_forest()
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters)
saveRDS(cvd %>% select(.row, .rep, .fold, unit, w, y, all_of(names(fitters))),
        file.path(ft$out, paste0('acs_caregiver_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'acs_caregiver', cvd, 'y', m, 'householder', aggregate = FALSE,
           note = 'weight = household weight HHWT (weighted households); unit = household; level loss on hit 0/1 = error rate; aggregate not applicable')

# Step 7: recipients = fallback households, household covariates
hx <- c('n_members', 'n_adults', 'head_age', 'head_male', 'any55', 'n_np_kids', 'np_age_min')
ft_similarity(ft, 'acs_caregiver', cvd, 'y', m, 'householder', x_masked = as.data.frame(truth[, hx]),
              x_missing = as.data.frame(recip[, hx]))
