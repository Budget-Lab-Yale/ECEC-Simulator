#------------------------------------------------------------------------------
# make_gumbel_mean_cdf.R
#
# Rebuilds resources/gumbel_mean_cdf.csv: the CDF F_K of the mean of K iid
# standard Gumbel variables, for K = choose(m, 2), m = 3..M_MAX under-5
# children. draw_nested_choices() uses it for the average-over-pairs rule of
# families with m >= 3 (docs/calibration_redesign_memo.md, section 4.4):
# G_f = -log(-log F_K(mean_p G_p)) is again standard Gumbel.
#
# Method: numerical convolution by FFT. A standard Gumbel is discretized on a
# grid of step H on [-4, 40] as cell probabilities F(x + H/2) - F(x - H/2)
# (mass outside the grid is below 1e-17); the K-fold convolution is the
# inverse FFT of the K-th power of its FFT, on a grid wide enough
# ([-4K, 40K]) that nothing wraps around. The CDF of the sum at s + H/2 is
# the cumulative sum up to grid point s (upper tail from the reverse
# cumulative sum, so 1 - F keeps its precision); the mean's CDF at x is the
# sum's CDF at K x. Discretization error is second order in H (checked
# below against H / 2, the exact K = 1 CDF and a quadrature K = 2 CDF).
#
# Output: one row per (K, x) on a uniform x grid of step OUT_STEP covering
# F_K in [P_MIN, 1 - P_MIN]; columns K, x, cdf, z = -log(-log(cdf)) (the
# standard Gumbel quantile of cdf, computed from the upper tail where cdf is
# near 1). The loader (src/shared_functions/gumbel_mean_to_gumbel.R)
# interpolates z linearly in x and extrapolates linearly beyond the grid.
#
# Usage (from the repo root):
#   Rscript src/misc/make_gumbel_mean_cdf.R            # checks only
#   Rscript src/misc/make_gumbel_mean_cdf.R --write    # also writes the CSV
#------------------------------------------------------------------------------

suppressPackageStartupMessages(library(tidyverse))

M_MAX    <- 12       # largest under-5 family tabulated (K up to choose(12, 2) = 66)
H        <- 0.002    # grid step of the sum
OUT_STEP <- 0.005    # grid step of the mean in the output table
P_MIN    <- 1e-10    # table covers F_K in [P_MIN, 1 - P_MIN]
OUT_PATH <- 'resources/gumbel_mean_cdf.csv'



gumbel_sum_cdf <- function(K, h) {

  #----------------------------------------------------------------------------
  # CDF of the sum of K iid standard Gumbel variables by FFT convolution.
  #
  # Params:
  #   - K (int): number of summands
  #   - h (dbl): grid step
  #
  # Returns: (list) s (grid points + h / 2, where the CDF is evaluated),
  #   cdf (P(S <= s)), surv (P(S > s))
  #----------------------------------------------------------------------------

  x <- seq(-4, 40, by = h)
  p <- exp(-exp(-(x + h / 2))) - exp(-exp(-(x - h / 2)))
  n_sum <- K * (length(x) - 1) + 1
  n_fft <- 2^ceiling(log2(n_sum))
  pmf <- Re(fft(fft(c(p, rep(0, n_fft - length(p))))^K, inverse = TRUE)) / n_fft
  pmf <- pmax(pmf[seq_len(n_sum)], 0)
  s <- -4 * K + (seq_len(n_sum) - 1) * h + h / 2
  cdf <- cumsum(pmf)
  surv <- rev(cumsum(rev(pmf)))
  surv <- c(surv[-1], 0)
  list(s = s, cdf = cdf, surv = surv)
}



gumbel_z <- function(cdf, surv) {

  #----------------------------------------------------------------------------
  # Standard Gumbel quantile -log(-log(F)), from the upper tail when F > 1/2
  # so values near F = 1 keep their precision.
  #
  # Params:
  #   - cdf (dbl vec): F
  #   - surv (dbl vec): 1 - F, computed separately
  #
  # Returns: (dbl vec) Gumbel quantile of F
  #----------------------------------------------------------------------------

  ifelse(cdf <= 0.5, -log(-log(cdf)), -log(-log1p(-surv)))
}



tabulate_K <- function(K, h) {

  #----------------------------------------------------------------------------
  # F_K and its Gumbel quantile on the mean scale, on the output grid.
  #
  # Params:
  #   - K (int): number of pairs
  #   - h (dbl): grid step of the sum
  #
  # Returns: (tibble) K, x, cdf, z
  #----------------------------------------------------------------------------

  sc <- gumbel_sum_cdf(K, h)
  keep <- sc$cdf >= P_MIN / 10 & sc$surv >= P_MIN / 10
  xm <- sc$s[keep] / K
  z <- gumbel_z(sc$cdf[keep], sc$surv[keep])
  x_lo <- ceiling(min(xm[z >= -log(-log(P_MIN))]) / OUT_STEP) * OUT_STEP
  x_hi <- floor(max(xm[z <= -log(-log1p(-P_MIN))]) / OUT_STEP) * OUT_STEP
  x_out <- round(seq(x_lo, x_hi, by = OUT_STEP), 6)
  z_out <- approx(xm, z, xout = x_out)$y
  tibble(K = K, x = x_out, cdf = exp(-exp(-z_out)), z = z_out)
}



#------------------------------------------------------------------------------
# Accuracy checks
#------------------------------------------------------------------------------

cat('Checking discretization accuracy...\n')

# K = 1 against the exact Gumbel CDF
sc1 <- gumbel_sum_cdf(1, H)
err1 <- max(abs(sc1$cdf - exp(-exp(-sc1$s))))
cat(sprintf('  K = 1: max |F - exact| = %.2e\n', err1))

# K = 2 against quadrature of P(G1 + G2 <= s) = int f(x) F(s - x) dx
sc2 <- gumbel_sum_cdf(2, H)
s_chk <- seq(-2, 12, by = 0.25)
f2 <- sapply(s_chk, function(s) {
  integrate(function(x) exp(-(x + exp(-x))) * exp(-exp(-(s - x))), -Inf, Inf,
            rel.tol = 1e-12, abs.tol = 1e-14)$value
})
err2 <- max(abs(approx(sc2$s, sc2$cdf, xout = s_chk)$y - f2))
cat(sprintf('  K = 2: max |F - quadrature| = %.2e\n', err2))

# Every tabulated K: step H against step H / 2, on the output grid
K_vals <- choose(3:M_MAX, 2)
conv_err <- sapply(K_vals, function(K) {
  a <- tabulate_K(K, H); b <- tabulate_K(K, H / 2)
  ab <- inner_join(a, b, by = c('K', 'x'))
  max(abs(ab$cdf.x - ab$cdf.y))
})
cat(sprintf('  K = %d: max |F(H) - F(H/2)| = %.2e\n', K_vals, conv_err), sep = '')

# Interpolation error of the stored grid: interpolate z from every other
# point and compare the CDF at the left-out points (twice the real spacing)
interp_err <- sapply(K_vals, function(K) {
  tb <- tabulate_K(K, H)
  odd <- seq(1, nrow(tb), by = 2); even <- seq(2, nrow(tb) - 1, by = 2)
  z_hat <- approx(tb$x[odd], tb$z[odd], xout = tb$x[even])$y
  max(abs(exp(-exp(-z_hat)) - tb$cdf[even]))
})
cat(sprintf('  K = %d: max CDF interpolation error at 2 x OUT_STEP = %.2e\n', K_vals, interp_err), sep = '')

stopifnot(err1 < 1e-6, err2 < 1e-6, all(conv_err < 1e-6), all(interp_err < 1e-4))



#------------------------------------------------------------------------------
# Table
#------------------------------------------------------------------------------

table_out <- bind_rows(lapply(K_vals, tabulate_K, h = H))
stopifnot(all(table_out %>% group_by(K) %>% summarise(ok = all(diff(z) > 0)) %>% pull(ok)))
cat(sprintf('Table: %d rows, K in {%s}\n', nrow(table_out), paste(K_vals, collapse = ', ')))

if ('--write' %in% commandArgs(trailingOnly = TRUE)) {
  write_csv(table_out %>% mutate(cdf = signif(cdf, 15), z = signif(z, 15)), OUT_PATH)
  cat('Wrote ', OUT_PATH, '\n', sep = '')
} else {
  cat('Checks only; rerun with --write to overwrite ', OUT_PATH, '\n', sep = '')
}
