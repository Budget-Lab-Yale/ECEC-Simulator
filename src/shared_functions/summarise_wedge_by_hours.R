summarise_wedge_by_hours <- function(df, hours_cut = WEDGE_HOURS_CUT) {

  #----------------------------------------------------------------------------
  # Mean price wedge of a care type's training arrangements by hours of care,
  # and the factors that turn a family's pooled wedge into a part-time and a
  # full-time wedge (--wedge-by-hours scaled):
  #   factor_pt = weighted mean wedge under hours_cut hours / pooled mean
  #   factor_ft = weighted mean wedge at hours_cut or more  / pooled mean
  # A wedge of 0 (unpaid Home-Based care) counts in the means and stays 0
  # when multiplied by a factor. An hours group without arrangements, or a
  # pooled mean of 0, gives a factor of 1.
  #
  # Params:
  #   - df (df): price_wedge, weight, hours (weekly hours of the arrangement)
  #   - hours_cut (dbl): weekly hours at which full-time starts
  #
  # Returns: (list) hours_cut; n, n_pt, n_ft (arrangements); ess_pt, ess_ft
  #   (effective sample sizes); weight_share_pt; mean, mean_pt, mean_ft;
  #   zero_share_pt, zero_share_ft; factor_pt, factor_ft
  #----------------------------------------------------------------------------

  if (any(is.na(df$hours)) || any(is.na(df$price_wedge)) || any(is.na(df$weight))) {
    stop('summarise_wedge_by_hours: missing hours, wedge or weight in the training arrangements')
  }

  is_pt <- df$hours < hours_cut
  wmean <- function(x, w) if (length(x) == 0) NA_real_ else sum(x * w) / sum(w)
  ess   <- function(w) if (length(w) == 0) 0 else sum(w)^2 / sum(w^2)

  mean_all <- wmean(df$price_wedge, df$weight)
  mean_pt  <- wmean(df$price_wedge[is_pt], df$weight[is_pt])
  mean_ft  <- wmean(df$price_wedge[!is_pt], df$weight[!is_pt])
  factor_of <- function(m) if (is.na(m) || !isTRUE(mean_all > 0)) 1 else m / mean_all

  list(
    hours_cut       = hours_cut,
    n               = nrow(df),
    n_pt            = sum(is_pt),
    n_ft            = sum(!is_pt),
    ess_pt          = ess(df$weight[is_pt]),
    ess_ft          = ess(df$weight[!is_pt]),
    weight_share_pt = sum(df$weight[is_pt]) / sum(df$weight),
    mean            = mean_all,
    mean_pt         = mean_pt,
    mean_ft         = mean_ft,
    zero_share_pt   = wmean(as.numeric(df$price_wedge[is_pt] == 0), df$weight[is_pt]),
    zero_share_ft   = wmean(as.numeric(df$price_wedge[!is_pt] == 0), df$weight[!is_pt]),
    factor_pt       = factor_of(mean_pt),
    factor_ft       = factor_of(mean_ft)
  )
}
