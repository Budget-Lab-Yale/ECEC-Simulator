#------------------------------------------------------------------------------
# gumbel_mean_to_gumbel.R
#
# Maps the mean of K iid standard Gumbel variables back to a standard Gumbel:
# z = -log(-log(F_K(x))), with F_K the CDF of the mean, tabulated in
# resources/gumbel_mean_cdf.csv (rebuilt by src/misc/make_gumbel_mean_cdf.R).
# Used by draw_nested_choices() for the average-over-pairs rule of families
# with m >= 3 under-5 children (K = choose(m, 2) pairs).
#
# z is monotone and smooth in x, so it is interpolated linearly (monotone by
# construction) and extrapolated linearly from the end slopes beyond the
# table, which covers F_K in [1e-10, 1 - 1e-10] (slope near 1 in the lower
# tail and near K in the upper tail, matching the asymptotics).
#
# Called from: draw_nested_choices()
#------------------------------------------------------------------------------

GUMBEL_MEAN_CDF_PATH <- 'resources/gumbel_mean_cdf.csv'
.gumbel_mean_cache <- new.env(parent = emptyenv())



load_gumbel_mean_table <- function(path = GUMBEL_MEAN_CDF_PATH) {

  #----------------------------------------------------------------------------
  # Reads the F_K table once per session and splits it by K.
  #
  # Params:
  #   - path (chr): CSV with columns K, x, cdf, z
  #
  # Returns: (list) named by K, each a list with x and z (dbl vecs, x sorted)
  #----------------------------------------------------------------------------

  if (!is.null(.gumbel_mean_cache[[path]])) return(.gumbel_mean_cache[[path]])
  cache_key <- path
  # Relative paths are from the repo root; also look in parent directories
  # (testthat runs from tests/testthat)
  if (!file.exists(path) && !grepl('^/', path)) {
    up <- file.path(c('..', '../..'), path)
    if (any(file.exists(up))) path <- up[file.exists(up)][1]
  }
  if (!file.exists(path)) {
    stop('Missing ', path, '. Rebuild it from the repo root with ',
         'Rscript src/misc/make_gumbel_mean_cdf.R --write')
  }
  tb <- read.csv(path)
  stopifnot(all(c('K', 'x', 'z') %in% names(tb)))
  tb <- tb[order(tb$K, tb$x), ]
  out <- lapply(split(tb, tb$K), function(d) list(x = d$x, z = d$z))
  .gumbel_mean_cache[[cache_key]] <- out
  out
}



gumbel_mean_to_gumbel <- function(x, K, path = GUMBEL_MEAN_CDF_PATH) {

  #----------------------------------------------------------------------------
  # Standard Gumbel quantile of F_K(x), for x the mean of K iid standard
  # Gumbel variables.
  #
  # Params:
  #   - x (dbl vec): means of K standard Gumbels
  #   - K (int vec): number of terms in each mean (recycled to length(x))
  #   - path (chr): F_K table
  #
  # Returns: (dbl vec) -log(-log(F_K(x))), standard Gumbel if x is such a mean
  #----------------------------------------------------------------------------

  K <- rep_len(as.integer(K), length(x))
  out <- rep(NA_real_, length(x))
  if (length(x) == 0) return(out)
  tabs <- load_gumbel_mean_table(path)
  missing_K <- setdiff(unique(K[K > 1]), as.integer(names(tabs)))
  if (length(missing_K) > 0) {
    stop('F_K table has no K = ', paste(sort(missing_K), collapse = ', '),
         ' (tabulated: ', paste(names(tabs), collapse = ', '), '). Raise M_MAX in ',
         'src/misc/make_gumbel_mean_cdf.R and rerun it with --write.')
  }

  # K = 1: the mean is itself standard Gumbel
  out[K == 1] <- x[K == 1]

  for (k in setdiff(unique(K), 1L)) {
    rows <- which(K == k)
    tb <- tabs[[as.character(k)]]
    n <- length(tb$x)
    # Interval index, clamped so the ends extrapolate with the end slopes
    i <- pmin(pmax(findInterval(x[rows], tb$x), 1L), n - 1L)
    slope <- (tb$z[i + 1] - tb$z[i]) / (tb$x[i + 1] - tb$x[i])
    out[rows] <- tb$z[i] + slope * (x[rows] - tb$x[i])
  }
  out
}
