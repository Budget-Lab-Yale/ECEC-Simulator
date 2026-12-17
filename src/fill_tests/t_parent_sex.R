#------------------------------------------------------------------------------
# t_parent_sex.R -- fill test: parent sex, unknown (1a, both years).
# Truth: parent 1's sex in known couples (one parent is the respondent), one
# row per couple in its actual orientation (1 = parent 1 is the mother).
# Production trains on both orientations of every known couple. Masked by
# household, 5 folds x 3, seed 76: training = both orientations of training
# couples only. Fill output is hard 0/1 (p > 0.5, coin flip at p = 0.5 w/
# seed base + 1209), so level MAE = error rate. Weight: household weight
# (weighted households w/ a known couple). Current: probability forest on 14
# couple columns (fill_forest_predict, seed base + 1208, production settings,
# unweighted). Hours rule: parent w/ fewer work hours is mother; if either
# parent's hours missing, WST_PARCH_HI (who works most) decides; else coin.
# Age rule: younger parent is mother; age missing or tie -> coin.
#
# Run from repo root: Rscript src/fill_tests/t_parent_sex.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

SEX_SEED <- random_seed_base + 1208
COIN_SEED <- random_seed_base + 1209

cap   <- load_cap(ft, 'fill_forest_predict', seed = SEX_SEED)
known <- cap$.caller$known
n     <- nrow(known)
stopifnot(nrow(cap$x_train) == 2 * n, length(cap$y_train) == 2 * n, all(is.finite(known$sx_w)))
X1 <- as.data.frame(cap$x_train[seq_len(n), ])
X2 <- as.data.frame(cap$x_train[n + seq_len(n), ])
y1 <- cap$y_train[seq_len(n)]
stopifnot(all(cap$y_train[n + seq_len(n)] == 1 - y1))
d <- tibble(i = seq_len(n), unit = known$hh_id, w = known$sx_w, y = y1)
cat('Known couples', n, '| households', n_distinct(d$unit), '| mother is parent 1', round(weighted.mean(d$y, d$w), 3),
    '| recipients', nrow(cap$x_new), '\n')

hv <- names(X1)

coin <- function(m) withr::with_seed(COIN_SEED, runif(m)) < 0.5       # coin flip, same draws as production


#--- rules (hard 0/1) ----------------------------------------------------------

hours_rule <- function(tr, te) {
  x   <- X1[te$i, ]
  gap <- x$h1 - x$h2
  both <- x$h1 > -9 & x$h2 > -9                      # -9 = missing (couple_sex_x)
  m   <- ifelse(both & gap != 0, as.numeric(gap < 0),
         ifelse(!both & x$hi != 0, as.numeric(x$hi == -1), as.numeric(coin(nrow(x)))))
  m
}

age_rule <- function(tr, te) {
  x <- X1[te$i, ]
  ok <- x$age1 > -9 & x$age2 > -9 & x$age1 != x$age2
  ifelse(ok, as.numeric(x$age1 < x$age2), as.numeric(coin(nrow(x))))
}


#--- logistic regression on both orientations ----------------------------------

lr_design <- function(x) {
  na0 <- function(v) ifelse(v <= -9, 0, v)
  tibble(
    age1 = na0(x$age1), age2 = na0(x$age2), age_na = as.numeric(x$age1 <= -9 | x$age2 <= -9),
    gap = ifelse(x$age1 <= -9 | x$age2 <= -9, 0, x$age1 - x$age2),
    hi = x$hi,
    h1 = na0(x$h1), h2 = na0(x$h2), h_na = as.numeric(x$h1 <= -9 | x$h2 <= -9),
    hdiff = ifelse(x$h1 <= -9 | x$h2 <= -9, 0, x$h1 - x$h2),
    wk1 = factor(x$wk1, levels = c(-9, 1, 2)), wk2 = factor(x$wk2, levels = c(-9, 1, 2)),
    lpay1 = x$lpay1, lpay2 = x$lpay2, ldiff = x$ldiff, linc = x$linc,
    region = factor(x$region, levels = c(-9, 1:4))
  )
}

logit_prob <- function(tr, te) {
  xs <- bind_rows(X1[tr$i, ], X2[tr$i, ])
  ys <- c(tr$y, 1 - tr$y)
  dd <- lr_design(xs) %>% mutate(y = ys)
  fit <- suppressWarnings(glm(y ~ ., data = dd, family = binomial()))
  suppressWarnings(as.numeric(predict(fit, lr_design(X1[te$i, ]), type = 'response')))
}

hard <- function(p) {
  p <- ifelse(is.na(p), 0.5, p)
  ifelse(p > 0.5, 1, ifelse(p < 0.5, 0, as.numeric(coin(length(p)))))
}


#--- forests ------------------------------------------------------------------

forest_current <- function(tr, te) {
  xs <- bind_rows(X1[tr$i, ], X2[tr$i, ])
  p <- fill_forest_predict(xs, c(tr$y, 1 - tr$y), X1[te$i, ], seed = SEX_SEED, probability = TRUE)
  hard(p)
}

forest_tuned <- function(tr, te) {
  xs <- bind_rows(X1[tr$i, ], X2[tr$i, ])
  ys <- c(tr$y, 1 - tr$y)
  nt <- nrow(tr)
  # nested: min.node.size by inner 3-fold CV (by household) on training couples, weighted error rate
  g  <- unique(tr$unit)
  fi <- withr::with_seed(FILL_FOLD_SEED, sample(rep_len(1:3, length(g))))[match(tr$unit, g)]
  err <- vapply(FT_TUNE_GRID, function(s) {
    e <- 0
    for (k in 1:3) {
      a <- which(fi != k); b <- which(fi == k)
      p <- fill_forest_like(bind_rows(X1[tr$i[a], ], X2[tr$i[a], ]), c(tr$y[a], 1 - tr$y[a]), X1[tr$i[b], ],
                            NULL, NSECE_FILL_RF_NUM_TREES, s, NULL, TRUE, SEX_SEED)
      e <- e + sum(tr$w[b] * abs(as.numeric(p > 0.5) - tr$y[b]))
    }
    e
  }, numeric(1))
  mns <- FT_TUNE_GRID[which.min(err)]
  hard(fill_forest_like(xs, ys, X1[te$i, ], NULL, NSECE_FILL_RF_NUM_TREES, mns, NULL, TRUE, SEX_SEED))
}

majority <- function(tr, te) as.numeric(hours_rule(tr, te) + age_rule(tr, te) + hard(logit_prob(tr, te)) >= 2)


fitters <- list(
  hours_rule   = hours_rule,
  age_rule     = age_rule,
  logit        = function(tr, te) hard(logit_prob(tr, te)),
  forest       = forest_current,
  forest_tun   = forest_tuned,
  majority     = majority
)
cvd <- cv_predict(d, ft_folds(d$unit), fitters)
saveRDS(cvd, file.path(ft$out, paste0('parent_sex_', ft$year, '_cv.rds')))

m <- names(fitters)
ft_compare(ft, 'parent_sex', cvd, 'y', m, 'forest',
           note = 'weight = household weight (weighted households); unit = household; level MAE = error rate; hard 0/1 fills')
ft_similarity(ft, 'parent_sex', cvd, 'y', m, 'forest', x_masked = X1, x_missing = as.data.frame(cap$x_new)[, hv])
