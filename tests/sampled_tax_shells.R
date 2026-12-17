# Rscript tests/sampled_tax_shells.R from the project root. Synthetic ACS only.
suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
  library(yaml)
})
source('src/shared_functions/load_tax_shells.R')

root <- tempfile('shells-')
default_paths <- list(roots = list(output = file.path(root, 'runs')), shared_output = root)
get_dependency_paths <- function() list('Tax-Shells' = root)
shell_dir <- get_tax_shell_dir(2024)
source_dir <- file.path(root, 'build', 'estimation', 'data')
sample_dir <- file.path(root, 'runs', 'sample')
for (path in c(shell_dir, source_dir, sample_dir)) dir.create(path, recursive = TRUE)

# Two units in one household and the same parent identifier in another.
parents <- expand_grid(
  tibble(hh_id = c(10, 10, 11), parent_unit_id = c('1', '2_3', '1'),
         primary_caregiver = c(1, 2, 1)),
  employment_choice = c('none', 'pt', 'ft')
) %>%
  mutate(
    tax_unit_id1 = hh_id, tax_unit_id2 = if_else(primary_caregiver == 2, hh_id, NA_real_),
    per_weight1 = 45, per_weight2 = if_else(primary_caregiver == 2, 51, NA_real_),
    employment_observed = 'pt', hours1 = c(0, 20, 40)[match(employment_choice, c('none', 'pt', 'ft'))],
    weeks1 = 50, hours2 = if_else(primary_caregiver == 2, hours1, NA_real_),
    weeks2 = if_else(primary_caregiver == 2, 52, NA_real_),
    hourly_earnings1 = 23.1234567890123, hourly_earnings2 = 17,
    imputed_earnings1 = 1, imputed_earnings2 = 0, baseline_earnings1 = 12500, baseline_earnings2 = 22100,
    earnings1 = hours1 * weeks1 * hourly_earnings1, earnings2 = hours2 * weeks2 * hourly_earnings2
  )
base <- parents %>%
  transmute(hh_id, parent_unit_id, primary_caregiver, employment_observed,
            emp_state = employment_choice, earnings_pc = if_else(primary_caregiver == 1, earnings1, earnings2))
states <- bind_rows(base, filter(base, emp_state != 'none') %>%
                      mutate(emp_state = paste0(emp_state, '_101'), earnings_pc = 1.01 * earnings_pc)) %>%
  mutate(box1_state = earnings_pc * 1.0236177063905028)
state_file <- 'acs_tax_states_2024.csv'
parent_file <- 'acs_parent_units_2024.csv'
fwrite(parents, file.path(source_dir, parent_file), na = 'NA')
fwrite(states, file.path(source_dir, state_file), na = 'NA')
manifest <- list(shell_id = 'test', interface = list(run = 'build', file = state_file,
                 md5 = unname(tools::md5sum(file.path(source_dir, state_file)))))
jsonlite::write_json(manifest, file.path(shell_dir, 'manifest.json'), auto_unbox = TRUE)

expect_error <- function(expr, pattern) {
  msg <- tryCatch({ force(expr); '' }, error = conditionMessage)
  if (!grepl(pattern, msg, fixed = TRUE)) stop('Expected ', pattern, ', got ', msg)
}

sampled <- read_shell_sample(manifest, 2024, filter(parents, hh_id == 10))
stopifnot(nrow(sampled$parents) == 6, nrow(sampled$states) == 10)
state_path <- file.path(sample_dir, state_file)
parent_path <- file.path(sample_dir, parent_file)
check <- function(...) validate_tax_shells(sample_dir, 2024, sample_pct = 1, ...)
rev_rows <- sampled$parents[6:1, ] %>% mutate(across(c(per_weight1, per_weight2), ~ .x * 100))
fwrite(rev_rows, parent_path, na = 'NA')
fwrite(sampled$states[10:1, ], state_path, na = 'NA')
stopifnot(check() == 'test', validate_tax_shells(source_dir, 2024) == 'test')
expect_error(validate_tax_shells(sample_dir, 2024), 'fingerprint')
expect_error(validate_tax_shells(sample_dir, 2024, sample_pct = 2), 'Sample weights')
params <- file.path(sample_dir, 'params.yaml')
write_yaml(list(tax_shells = 'stale'), params)
expect_error(check(demand_params_path = params), 'other taxes')

bad <- sampled$states
bad$box1_state[bad$emp_state == 'pt_101'] <- '0'
fwrite(bad, state_path, na = 'NA')
expect_error(check(), 'box1_state')
fwrite(sampled$states[-1, ], state_path, na = 'NA')
expect_error(check(), 'Missing')
fwrite(sampled$states[c(1, 1, 3:10), ], state_path, na = 'NA')
expect_error(check(), 'duplicate')
fwrite(sampled$states, state_path, na = 'NA')
fwrite(mutate(rev_rows, earnings1 = earnings1 + 1), parent_path, na = 'NA')
expect_error(check(), 'earnings1')
fwrite(rev_rows, parent_path, na = 'NA')
fwrite(states[-1, ], file.path(source_dir, state_file), na = 'NA')
expect_error(check(), 'checksum')
cat('Sampled tax shell checks passed.\n')
