#------------------------------------------------------------------------------
# test_fiscal_npv_inputs.R
#
# The Tax-Data / Tax-Simulator tables of the child-earnings and fiscal-NPV
# accounting (--fiscal-npv): built once per R process and from the needed
# columns only. Each is held identical to the code it replaced, which read
# every column of every file again for every counterfactual.
#------------------------------------------------------------------------------

source(test_path('..', '..', 'src', '3_simulation', '3d_accumulate_results.R'), local = TRUE)



make_fiscal_npv_files <- function(dir, years, n = 400, seed = 11) {

  #----------------------------------------------------------------------------
  # Small Tax-Data (tax_units_<year>.csv) and Tax-Simulator
  # (static/detail/<year>.csv) files with the columns the accounting reads and
  # some it does not.
  #
  # Params:
  #   - dir (chr): folder to write into
  #   - years (int vec): file years
  #   - n (int): tax units per file
  #   - seed (int): random seed
  #
  # Returns: (list) tax_data_path, tax_sim_path
  #----------------------------------------------------------------------------

  set.seed(seed)
  tax_data_path <- file.path(dir, 'tax_data')
  tax_sim_path <- file.path(dir, 'tax_sim')
  dir.create(tax_data_path)
  dir.create(file.path(tax_sim_path, 'static', 'detail'), recursive = TRUE)
  for (yr in years) {
    age1 <- sample(25:66, n, TRUE)
    age2 <- ifelse(runif(n) < 0.5, sample(25:66, n, TRUE), NA_integer_)
    units <- data.table(
      id = seq_len(n), weight = runif(n, 50, 400), filer = 1L, age1 = age1, age2 = age2,
      # Some units have no parent rank, as in the real files
      parent_rank = ifelse(runif(n) < 0.05, NA_integer_, sample(1:100, n, TRUE)),
      n_dep = sample(0:3, n, TRUE), wages = 0,
      wages1 = round(rlnorm(n, 10.5, 0.8), 2) * (runif(n) < 0.85),
      wages2 = ifelse(is.na(age2), 0, round(rlnorm(n, 10.2, 0.8), 2)),
      txbl_int = runif(n, 0, 500), note = sample(c('a', 'b'), n, TRUE)
    )
    units[, wages := wages1 + wages2]
    fwrite(units, file.path(tax_data_path, paste0('tax_units_', yr, '.csv')))
    detail <- data.table(
      id = seq_len(n), weight = units$weight, age1 = age1, age2 = age2, agi = runif(n, 0, 2e5),
      mtr_wages1 = runif(n, 0.05, 0.5), mtr_wages2 = runif(n, 0.05, 0.5), liab_iit = runif(n, 0, 3e4)
    )
    # Not in the Tax-Data file's row order: the two are joined by id
    fwrite(detail[sample(n)], file.path(tax_sim_path, 'static', 'detail', paste0(yr, '.csv')))
  }
  list(tax_data_path = tax_data_path, tax_sim_path = tax_sim_path)
}



#------------------------------------------------------------------------------
# The replaced code, verbatim (9ca1db5)
#------------------------------------------------------------------------------

old_get_age27_earnings_by_rank <- function(year, tax_data_path, macro_projections) {
  lapply(0:4, function(child_age) {
    year_age27 = year + 27 - child_age
    cpiu_future = macro_projections %>%
      filter(year == year_age27) %>%
      pull(cpiu)
    if (length(cpiu_future) == 0) {
      warning(sprintf('CPI-U projection missing for year %d. Defaulting to 1.0 (no inflation adjustment).', year_age27))
      cpiu_future = 1.0
    }
    tax_data <- fread(file.path(tax_data_path,
                                paste0('tax_units_', year_age27, '.csv')))
    bind_rows(
      tax_data %>%
        filter(age1 == 27) %>%
        select(parent_rank, weight, individual_wages = wages1),
      tax_data %>%
        filter(age2 == 27) %>%
        select(parent_rank, weight, individual_wages = wages2)
    ) %>%
      group_by(parent_rank) %>%
      summarise(
        child_earnings.baseline = weighted.mean(individual_wages, weight) / cpiu_future
      ) %>%
      mutate(
        year_age27 = year + 27 - child_age,
        child_age  = child_age
      )
  }) %>%
    bind_rows()
}



old_get_mtr_by_parent_rank <- function(simulation_year, child_age, tax_sim_full_mtr_path, tax_data_path,
                                       start_work_age = START_WORK_AGE, end_work_age = END_WORK_AGE) {
  mtr_list <- list()
  for (work_age in start_work_age:end_work_age) {
    target_year <- simulation_year + (work_age - child_age)
    tax_sim_file <- file.path(tax_sim_full_mtr_path, 'static', 'detail', paste0(target_year, '.csv'))
    tax_data_file <- file.path(tax_data_path, paste0('tax_units_', target_year, '.csv'))
    tax_sim <- fread(tax_sim_file, select = c('id', 'weight', 'age1', 'age2', 'mtr_wages1', 'mtr_wages2'))
    tax_data <- fread(tax_data_file, select = c('id', 'parent_rank', 'wages1', 'wages2'))
    joined <- tax_sim %>%
      left_join(tax_data, by = 'id')
    mtr_at_age <- bind_rows(
      joined %>%
        filter(age1 == work_age) %>%
        select(parent_rank, weight, mtr_wages = mtr_wages1, wages = wages1),
      joined %>%
        filter(age2 == work_age) %>%
        select(parent_rank, weight, mtr_wages = mtr_wages2, wages = wages2)
    ) %>%
      filter(!is.na(parent_rank)) %>%
      mutate(
        earnings_weight = weight * wages
      ) %>%
      group_by(parent_rank) %>%
      summarise(
        mtr_wages = weighted.mean(mtr_wages, earnings_weight),
        .groups = 'drop'
      ) %>%
      mutate(age = work_age)
    mtr_list[[as.character(work_age)]] <- mtr_at_age
  }
  bind_rows(mtr_list)
}



old_get_earnings_path_by_parent_rank <- function(simulation_year, child_age, tax_data_path, macro_projections,
                                                 start_work_age = START_WORK_AGE, end_work_age = END_WORK_AGE) {
  earnings_list <- list()
  for (work_age in start_work_age:end_work_age) {
    target_year <- simulation_year + (work_age - child_age)
    tax_file <- file.path(tax_data_path, paste0('tax_units_', target_year, '.csv'))
    if (!file.exists(tax_file)) {
      next
    }
    tax_data <- fread(tax_file)
    cpiu <- macro_projections %>%
      filter(year == target_year) %>%
      pull(cpiu)
    if (length(cpiu) == 0) cpiu <- 1.0
    earnings_at_age <- bind_rows(
      tax_data %>%
        filter(age1 == work_age) %>%
        select(parent_rank, weight, wages = wages1),
      tax_data %>%
        filter(age2 == work_age) %>%
        select(parent_rank, weight, wages = wages2)
    ) %>%
      group_by(parent_rank) %>%
      summarise(
        earnings_real_2025 = weighted.mean(wages, weight) / cpiu,
        .groups = 'drop'
      ) %>%
      mutate(age = work_age)
    earnings_list[[as.character(work_age)]] <- earnings_at_age
  }
  bind_rows(earnings_list)
}



test_that('fiscal NPV input tables equal the replaced code and are built once', {
  dir <- tempfile('fiscal_npv_')
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  year <- 2026L
  # Working ages 27 to 31 of the age-4 cohort and age 27 of ages 0 to 4
  years <- (year + 23L):(year + 27L)
  paths <- make_fiscal_npv_files(dir, years)
  macro <- tibble(year = 2020:2060, cpiu = 1.02^(2020:2060 - 2025))
  rm(list = ls(fiscal_npv_input_cache), envir = fiscal_npv_input_cache)

  old_27 <- old_get_age27_earnings_by_rank(year, paths$tax_data_path, macro)
  old_mtr <- old_get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 31)
  old_path <- old_get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro, 27, 31)
  expect_gt(nrow(old_27), 50)
  expect_gt(nrow(old_mtr), 50)
  expect_true(anyNA(old_path$parent_rank))

  expect_identical(get_age27_earnings_by_rank(year, paths$tax_data_path, macro), old_27)
  expect_identical(get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 31), old_mtr)
  expect_identical(get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro, 27, 31), old_path)
  # Three tables and the five files they were read from, each read once
  expect_length(ls(fiscal_npv_input_cache), 8)
  clear_tax_units_for_npv()
  expect_length(ls(fiscal_npv_input_cache), 3)

  # Second call: the stored tables, without reading (the files are gone)
  unlink(file.path(dir, 'tax_data'), recursive = TRUE)
  unlink(file.path(dir, 'tax_sim'), recursive = TRUE)
  expect_identical(get_age27_earnings_by_rank(year, paths$tax_data_path, macro), old_27)
  expect_identical(get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 31), old_mtr)
  expect_identical(get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro, 27, 31), old_path)
})



test_that('fiscal NPV input tables are rebuilt when an input changes', {
  dir <- tempfile('fiscal_npv_')
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  year <- 2026L
  paths <- make_fiscal_npv_files(dir, (year + 23L):(year + 28L))
  macro <- tibble(year = 2020:2060, cpiu = 1.02^(2020:2060 - 2025))
  rm(list = ls(fiscal_npv_input_cache), envir = fiscal_npv_input_cache)

  first <- get_age27_earnings_by_rank(year, paths$tax_data_path, macro)

  # Another price index: deflated values change
  macro_2 <- macro %>% mutate(cpiu = cpiu * if_else(year == 2053, 1.5, 1))
  expect_identical(get_age27_earnings_by_rank(year, paths$tax_data_path, macro_2),
                   old_get_age27_earnings_by_rank(year, paths$tax_data_path, macro_2))
  expect_false(identical(get_age27_earnings_by_rank(year, paths$tax_data_path, macro_2), first))
  expect_identical(get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro_2, 27, 31),
                   old_get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro_2, 27, 31))
  expect_false(identical(get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro, 27, 31),
                         get_earnings_path_by_parent_rank(year, 4, paths$tax_data_path, macro_2, 27, 31)))

  # Another year, another folder, other working ages
  expect_identical(get_age27_earnings_by_rank(year + 1L, paths$tax_data_path, macro),
                   old_get_age27_earnings_by_rank(year + 1L, paths$tax_data_path, macro))
  dir_2 <- tempfile('fiscal_npv_')
  dir.create(dir_2)
  on.exit(unlink(dir_2, recursive = TRUE), add = TRUE)
  paths_2 <- make_fiscal_npv_files(dir_2, (year + 23L):(year + 28L), seed = 12)
  expect_identical(get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 31),
                   old_get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 31))
  expect_identical(get_mtr_by_parent_rank(year, 4, paths_2$tax_sim_path, paths_2$tax_data_path, 27, 31),
                   old_get_mtr_by_parent_rank(year, 4, paths_2$tax_sim_path, paths_2$tax_data_path, 27, 31))
  expect_identical(get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 30),
                   old_get_mtr_by_parent_rank(year, 4, paths$tax_sim_path, paths$tax_data_path, 27, 30))

  # A missing path is an error on every call, never a stored value
  expect_error(get_mtr_by_parent_rank(year, 4, NULL, paths$tax_data_path, 27, 31), 'Tax-Simulator-Full-MTR path')
  expect_error(get_mtr_by_parent_rank(year, 4, NULL, paths$tax_data_path, 27, 31), 'Tax-Simulator-Full-MTR path')
})
