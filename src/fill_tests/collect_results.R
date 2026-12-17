#------------------------------------------------------------------------------
# collect_results.R -- one summary table from fill-test result CSVs.
# Per fill x year: current rule's loss + bias, best other method, its loss
# change, deciding upper bound, chosen method, inconclusive reasons,
# similarity check (choice under reweighting, overlap, ESS share).
#
# Run from repo root: Rscript src/fill_tests/collect_results.R <result dir>
# Writes <result dir>/summary.csv
#------------------------------------------------------------------------------

suppressPackageStartupMessages(library(tidyverse))
dir <- commandArgs(TRUE)[1]

main <- list.files(dir, pattern = '^[a-z0-9_]+_(2019|2024)\\.csv$', full.names = TRUE)
res  <- map_dfr(main, ~ read_csv(.x, show_col_types = FALSE) %>% mutate(file = basename(.x)))

sim <- list.files(dir, pattern = '_similarity\\.csv$', full.names = TRUE) %>%
  map_dfr(~ read_csv(.x, show_col_types = FALSE) %>% mutate(file = sub('_similarity', '', basename(.x)))) %>%
  group_by(file, clip) %>%
  summarise(sim_chosen = method[chosen][1], overlap = first(overlap), ess_share = first(ess_share), .groups = 'drop') %>%
  group_by(file) %>%
  summarise(sim_chosen = paste(unique(sim_chosen), collapse = '/'), overlap = min(overlap), ess_share = min(ess_share),
            .groups = 'drop')

out <- res %>%
  group_by(file) %>%
  group_modify(function(d, k) {
    cur  <- d$method[abs(d$loss_change) < 1e-12][1]
    oth  <- d %>% filter(method != cur, eligible_to_win)
    best <- oth %>% slice_min(decision_loss, n = 1, with_ties = FALSE)
    tibble(
      fill = sub('_(2019|2024)\\.csv$', '', k$file), year = d$year[1], rows = d$rows[1], units = d$units[1],
      loss_kind = d$loss_kind[1], current = cur,
      current_loss = d$decision_loss[d$method == cur], current_bias = d$bias[d$method == cur],
      best_other = best$method, best_change = best$loss_change,
      best_cut_hi = best$cut_hi, best_coverage = best$coverage,
      chosen = d$method[d$chosen][1], raw_chosen = d$method[d$raw_chosen][1], inconclusive = any(d$inconclusive),
      agg_current = if ('agg_mean_abs_rel' %in% names(d)) d$agg_mean_abs_rel[d$method == cur] else NA_real_,
      agg_best = if ('agg_mean_abs_rel' %in% names(d)) best$agg_mean_abs_rel else NA_real_
    )
  }) %>%
  ungroup() %>%
  left_join(sim, by = 'file') %>%
  select(-file) %>%
  arrange(fill, year)

print(out, n = Inf, width = 250)
write_csv(out, file.path(dir, 'summary.csv'))
