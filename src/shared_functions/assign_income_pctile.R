#------------------------------------------------------------------------------
# assign_income_pctile.R
#
# Income percentile from cutpoints, ties at mid-rank. Used by care forest
# (NSECE training, ACS prediction), price forest (NSECE training), price
# wedge cache (ACS). assign_income_pctile_grouped() applies it within groups
# (state machinery: income_rank_inputs(), income_rank.R).
#------------------------------------------------------------------------------


assign_income_pctile <- function(income, income_pctiles) {

  #----------------------------------------------------------------------------
  # Income percentile (1-100) from 99 cutpoints, w/ ties at mid-rank.
  # Cutpoints come from income plus U(0,1) jitter, so a heaped income value
  # (e.g. NSECE $25,000) spans several cutpoints; cut() on unjittered income
  # put every tie in lowest percentile of its span (Harris's input audit: 19%
  # of 2024 NSECE children under 5 in ties spanning 2+ percentiles). Tie gets
  # middle of span instead, both surveys (Anna, 2026-11-12). Untied incomes
  # keep their percentile.
  #
  # Params:
  #   - income (num vec): Income (<= lowest cutpoint -> percentile 1)
  #   - income_pctiles (num vec): 99 cutpoints (weighted quantiles of income
  #       plus U(0,1) jitter, probs 0.01-0.99)
  #
  # Returns: (int vec) Percentile 1-100, NA where income NA
  #----------------------------------------------------------------------------

  lo <- 1L + findInterval(income, income_pctiles, left.open = TRUE)
  hi <- pmin(100L, 1L + findInterval(income + 1, income_pctiles, left.open = TRUE))

  # Midpoint, halves rounded down: single income at a cutpoint has own
  # jittered cutpoint inside its span (hi = lo + 1) -> keeps lo, as cut()
  as.integer((lo + hi) %/% 2L)
}



assign_income_pctile_grouped <- function(income, group, cutpoints) {

  #----------------------------------------------------------------------------
  # assign_income_pctile() within each group, against group's own cutpoints.
  # Current callers pass one national group (0, from income_rank_inputs(),
  # income_rank.R); function still takes several groups.
  #
  # Called from: 1b (care-choice forest, NSECE + ACS), compute_price_wedge_cache.R
  # (price_wedge_income_pctiles())
  #
  # Params:
  #   - income (num vec): income of each record
  #   - group (vec): group of each record (current callers: 0, national), same
  #     length
  #   - cutpoints (list): named by group, each a sorted num vec of 99
  #     cutpoints (weighted quantiles 0.01-0.99)
  #
  # Returns: (int vec) percentile bin 1-100, NA where income or group NA
  #----------------------------------------------------------------------------

  if (length(income) != length(group)) {
    stop('assign_income_pctile_grouped: income has ', length(income), ' values, group ',
         length(group), '. Pass one group per income.')
  }

  # Every non-NA group needs cutpoints -- else its records silently get NA
  key <- as.character(group)
  no_cuts <- setdiff(unique(key[!is.na(key)]), names(cutpoints))
  if (length(no_cuts) > 0) {
    stop('assign_income_pctile_grouped: no income cutpoints for group(s) ',
         paste(head(no_cuts, 10), collapse = ', '),
         '. Check that every group has records with positive income.')
  }

  pctile <- rep(NA_integer_, length(income))
  for (g in names(cutpoints)) {
    i <- which(key == g)
    pctile[i] <- assign_income_pctile(income[i], cutpoints[[g]])
  }
  pctile
}
