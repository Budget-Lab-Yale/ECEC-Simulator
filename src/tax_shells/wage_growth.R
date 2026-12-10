#------------------------------------------------------------------------------
# wage_growth.R
#
# Writes the hourly wage growth the model applies to earnings, by year, for
# the tax-shell build -- same function and macro file as the simulation, so
# shell wages and simulation earnings grow alike.
#
# Usage: Rscript src/tax_shells/wage_growth.R <base_year> <last_year> <out.csv>
#------------------------------------------------------------------------------

# main.R sources every file under src/; run only when called directly
if (sys.nframe() == 0) {

  suppressPackageStartupMessages(library(tidyverse))
  source('src/shared_functions/get_hourly_wage_growth_factor.R')

  args      <- commandArgs(trailingOnly = TRUE)
  base_year <- as.integer(args[1])
  last_year <- as.integer(args[2])

  paths <- yaml::read_yaml('config/default_paths.yaml')
  macro_dir <- paste0(paths$roots$input, paths$dependencies$`Macro-Projections`)
  macro_projections <- bind_rows(
    read_csv(file.path(macro_dir, 'historical.csv'),  show_col_types = FALSE),
    read_csv(file.path(macro_dir, 'projections.csv'), show_col_types = FALSE)
  )

  tibble(year = base_year:last_year) %>%
    mutate(wage_growth = map_dbl(year, ~ get_hourly_wage_growth_factor(macro_projections, base_year, .x))) %>%
    write_csv(args[3])
}
