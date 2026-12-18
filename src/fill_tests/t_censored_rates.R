#------------------------------------------------------------------------------
# t_censored_rates.R -- fill tests: censored posted rates (1a, both years) and
# 2019 censored-rate side (2024 cells, run in the 2024 job only).
#
# RATES. Truth: uncensored body rates (positive, <= $2,000, not censored),
# one row per center x rate age. Artificial censoring copies the real pattern
# per age: low and high censored weight shares of the real file (2024: from
# the caps, 2019: from the 2024 side model, as production), cut = weighted
# body quantile at that share, body rates beyond the cut masked. Masked rows
# are scored. Folds by center (5 x 3, seed 76): a fold's masked cells are
# filled by rules fit on the other folds only -- their body inside the cuts
# plus their cells beyond the cuts as censored cells w/ known cut (as the
# real data has them). Held-out centers' rates never enter a fit. Real
# censored cells are not in the test data. Loss: log ratio, MAE. Weight:
# center weight. Unit: center.
#   cap        fill = the cut
#   lognormal  production: 2024 Tobit lognormal w/ known caps; 2019 QQ fit of
#              body w/ tail shares from true sides (production uses side-model
#              shares, here sides are true), 4+ SD rates left out of fit,
#              cut = fitted quantile at the share (production)
#   empirical  weighted mean of outermost 5% of training body on the side
#              (not available in production -- all values beyond a cut are
#              censored -- used here as an inside-the-body proxy)
#   gamma      censored-likelihood weighted ML gamma w/ known cuts and sides
#              (both years, incl. 2019 -- gets cuts that 2019 production lacks),
#              tail mean beyond the cut
#
# SIDE (2024 only, sides known). Truth: high side of censored cells (0/1).
# Hard 0/1 fills, level MAE = error rate. Weight: center weight. Unit:
# center. Current: quasibinomial logit of fill_censored_rates (p >= 0.5).
#   always_low, logit, tuned probability forest (p >= 0.5).
#
# Run from repo root: Rscript src/fill_tests/t_censored_rates.R <year>
#------------------------------------------------------------------------------

source('src/fill_tests/fill_test_lib.R')
ft <- ft_setup(as.integer(commandArgs(TRUE)[1]))

cap <- load_cap(ft, 'fill_censored_rates')
cb  <- cap$nsece_cb
stopifnot(cap$nsece_year == ft$year)
wc_all <- cb$CB9_METH_WEIGHT


wq <- function(x, w, p) {
  o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  sapply(p, function(pp) x[which(cw >= pp)[1]])
}

tail_mean <- function(mu, s, cut, side) {
  z <- (log(cut) - mu) / s
  m <- exp(mu + s^2 / 2)
  ifelse(side == 'low', m * pnorm(z - s) / pnorm(z),
         m * pnorm(z - s, lower.tail = FALSE) / pnorm(z, lower.tail = FALSE))
}


#--- real censoring pattern: shares per age --------------------------------------

cens <- find_censored_rates(cb, ft$year)
if (ft$year == 2019) {
  # side model of production (logit on 2024 censored cells) -> tail shares
  cb24 <- read_nsece_file(cap$nsece_root, get_nsece_year_settings(2024), 'center') %>%
    filter(!(CB9_METH_DATA_SOURCE %in% 2))
  tr24 <- censored_cell_features(cb24, find_censored_rates(cb24, 2024)) %>%
    mutate(high = as.numeric(side == 'high'), age = factor(age, levels = RATE_AGES))
  fit24 <- glm(high ~ profit + pubsch + hs + pk + subs + log_fte + region + density + other_pct * no_other + age,
               family = quasibinomial(), data = tr24, weights = w / mean(w))
  cens$p_high <- predict(fit24, newdata = censored_cell_features(cb, cens) %>% mutate(age = factor(age, levels = RATE_AGES)),
                         type = 'response')
  cens$side <- if_else(cens$p_high >= 0.5, 'high', 'low')       # only used for 2019's real-cell diagnostics
}

D <- bind_rows(lapply(RATE_AGES, function(a) {
  r  <- cb[[paste0('CB9_STDRATE_WKLY_', a)]]
  ca <- cens %>% filter(age == a)
  ok <- !is.na(r) & r > 0 & r <= 2000
  ok[ca$row] <- FALSE
  wc <- wc_all[ca$row]
  if (ft$year == 2024) {
    s_lo <- sum(wc[ca$side == 'low']) / (sum(wc_all[ok]) + sum(wc))
    s_hi <- sum(wc[ca$side == 'high']) / (sum(wc_all[ok]) + sum(wc))
  } else {
    okf  <- ok & abs((r - mean(r[ok])) / sd(r[ok])) < 4              # production fit body (4+ SD out)
    s_lo <- sum(wc * (1 - ca$p_high)) / (sum(wc_all[okf]) + sum(wc))
    s_hi <- sum(wc * ca$p_high) / (sum(wc_all[okf]) + sum(wc))
  }
  cut_lo <- wq(r[ok], wc_all[ok], s_lo)
  cut_hi <- wq(r[ok], wc_all[ok], 1 - s_hi)
  cat('  ', a, ': body', sum(ok), '| real censored', nrow(ca), '| share low', round(s_lo, 4), 'high', round(s_hi, 4),
      '| cuts $', round(cut_lo, 1), '/', round(cut_hi, 1), '\n')
  tibble(unit = which(ok), age = a, x = r[ok], w = wc_all[ok]) %>%
    mutate(side = case_when(x < cut_lo ~ 'low', x > cut_hi ~ 'high', TRUE ~ NA_character_),
           cut  = case_when(side == 'low' ~ cut_lo, side == 'high' ~ cut_hi, TRUE ~ NA_real_),
           masked = !is.na(side))
}))
cat('Body cells', nrow(D), '| centers', n_distinct(D$unit), '| masked cells', sum(D$masked), '(low', sum(D$side %in% 'low'),
    'high', sum(D$side %in% 'high'), ')\n')


#--- rules ------------------------------------------------------------------------

pred_lognormal <- function(body, cen, te) {
  if (ft$year == 2024) {
    x <- log(body$x); wx <- body$w
    lo <- cen[cen$side == 'low', ]; hi <- cen[cen$side == 'high', ]
    nll <- function(p) {
      s <- exp(p[2])
      -(sum(wx * dnorm(x, p[1], s, log = TRUE)) +
          sum(lo$w * pnorm(log(lo$cut), p[1], s, log.p = TRUE)) +
          sum(hi$w * pnorm(log(hi$cut), p[1], s, lower.tail = FALSE, log.p = TRUE)))
    }
    est <- optim(c(weighted.mean(x, wx), log(sd(x))), nll)$par
    tail_mean(est[1], exp(est[2]), te$cut, te$side)
  } else {
    keep <- abs((body$x - mean(body$x)) / sd(body$x)) < 4
    x  <- log(body$x[keep]); wx <- body$w[keep]
    wc <- cen$w
    t_lo <- sum(wc[cen$side == 'low']) / (sum(wx) + sum(wc))
    t_hi <- sum(wc[cen$side == 'high']) / (sum(wx) + sum(wc))
    p  <- seq(0.08, 0.92, by = 0.02)
    pb <- (p - t_lo) / (1 - t_lo - t_hi)
    kp <- pb > 0.005 & pb < 0.995
    qq <- lm(wq(x, wx, pb[kp]) ~ qnorm(p[kp]))
    mu <- unname(coef(qq)[1]); s <- unname(coef(qq)[2])
    cut <- ifelse(te$side == 'low', exp(mu + s * qnorm(t_lo)), exp(mu + s * qnorm(1 - t_hi)))
    tail_mean(mu, s, cut, te$side)
  }
}

pred_empirical <- function(body, cen, te) {
  lo <- body$x <= wq(body$x, body$w, 0.05)
  hi <- body$x >= wq(body$x, body$w, 0.95)
  ifelse(te$side == 'low', weighted.mean(body$x[lo], body$w[lo]), weighted.mean(body$x[hi], body$w[hi]))
}

pred_gamma <- function(body, cen, te) {
  lo <- cen[cen$side == 'low', ]; hi <- cen[cen$side == 'high', ]
  m0 <- weighted.mean(body$x, body$w); v0 <- weighted.mean((body$x - m0)^2, body$w)
  nll <- function(p) {
    k <- exp(p[1]); th <- exp(p[2])
    -(sum(body$w * dgamma(body$x, shape = k, scale = th, log = TRUE)) +
        sum(lo$w * pgamma(lo$cut, shape = k, scale = th, log.p = TRUE)) +
        sum(hi$w * pgamma(hi$cut, shape = k, scale = th, lower.tail = FALSE, log.p = TRUE)))
  }
  est <- optim(c(log(m0^2 / v0), log(v0 / m0)), nll)$par
  k <- exp(est[1]); th <- exp(est[2])
  ifelse(te$side == 'low',
         k * th * pgamma(te$cut, shape = k + 1, scale = th) / pgamma(te$cut, shape = k, scale = th),
         k * th * pgamma(te$cut, shape = k + 1, scale = th, lower.tail = FALSE) /
           pgamma(te$cut, shape = k, scale = th, lower.tail = FALSE))
}

rate_fitter <- function(kind) {
  function(tr, te) {
    p <- te$x                                                   # unmasked rows are not scored
    for (a in RATE_AGES) {
      ie <- which(te$age == a & te$masked)
      if (!length(ie)) next
      ta <- tr[tr$age == a, ]
      body <- ta[!ta$masked, ]; cen <- ta[ta$masked, ]
      p[ie] <- switch(kind,
        cap       = te$cut[ie],
        lognormal = pred_lognormal(body, cen, te[ie, ]),
        empirical = pred_empirical(body, cen, te[ie, ]),
        gamma     = pred_gamma(body, cen, te[ie, ]))
    }
    p
  }
}

fitters <- list(cap = rate_fitter('cap'), lognormal = rate_fitter('lognormal'),
                empirical = rate_fitter('empirical'), gamma = rate_fitter('gamma'))
cvd <- cv_predict(D, ft_folds(D$unit), fitters) %>% filter(masked)
saveRDS(cvd, file.path(ft$out, paste0('censored_rates_', ft$year, '_cv.rds')))
ft_compare(ft, 'censored_rates', cvd, 'x', names(fitters), 'lognormal', loss = 'log',
           note = paste('weight = center weight; unit = center; masked cells beyond artificial cuts copying the real censored',
                        'shares per age; true sides', if (ft$year == 2019) '(2019 production uses side-model shares)' else ''))


#--- side test, 2024 cells ---------------------------------------------------------

if (ft$year == 2024) {
  sd_ <- censored_cell_features(cb, cens) %>%
    mutate(y = as.numeric(side == 'high'), age = factor(age, levels = RATE_AGES), unit = row) %>%
    filter(!is.na(w), w > 0)
  cat('Side test cells', nrow(sd_), '| centers', n_distinct(sd_$unit), '| high share', round(weighted.mean(sd_$y, sd_$w), 3), '\n')
  cols <- c('profit', 'pubsch', 'hs', 'pk', 'subs', 'log_fte', 'region', 'density', 'other_pct', 'no_other', 'age')
  logit_p <- function(tr, te) {
    fit <- suppressWarnings(glm(y ~ profit + pubsch + hs + pk + subs + log_fte + region + density + other_pct * no_other + age,
                                family = quasibinomial(), data = tr, weights = w / mean(w)))
    suppressWarnings(as.numeric(predict(fit, newdata = te, type = 'response')))
  }
  hard01 <- function(p) as.numeric(ifelse(is.na(p), 0, p) >= 0.5)
  rf <- ft_forest('y', cols, w = 'w', unit = 'unit', tune = TRUE, probability = TRUE)
  sfit <- list(always_low = function(tr, te) rep(0, nrow(te)),
               logit      = function(tr, te) hard01(logit_p(tr, te)),
               forest_tun = function(tr, te) hard01(rf(tr, te)))
  cvs <- cv_predict(sd_, ft_folds(sd_$unit), sfit)
  saveRDS(cvs, file.path(ft$out, paste0('censored_side_', ft$year, '_cv.rds')))
  ft_compare(ft, 'censored_side', cvs, 'y', names(sfit), 'logit', note = 'truth = high side of 2024 censored cells (caps known); weight = center weight; unit = center; level MAE = error rate; hard 0/1')
}
