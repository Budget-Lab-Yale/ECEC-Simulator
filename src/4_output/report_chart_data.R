#------------------------------------------------------------------------------
# report_chart_data.R
#
# Writes chart-engine input data (one data.csv per report figure/table) from
# report_data/ CSVs that report_figures.R writes. Folder names keep report's
# figure/table numbers:
#   ecec-subsidies/  (publication 1476): fig01-fig09, fig09b, tab01-tab04, tabA1
#   ecec-model/      (publication 1477): tabA1-test-score-studies
# Specs (chart.yaml, table.yaml) not written -- chart engine supplies those.
#
# Usage:
#   Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir]
#   e.g., Rscript src/4_output/report_chart_data.R /path/to/<run>/figures/report_data
# out_dir defaults to <report_data dir>/../charts.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(tibble)
})

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) {
  stop('Usage: Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir]')
}
DATA_DIR <- args[1]
OUT_DIR  <- if (length(args) >= 2) args[2] else file.path(dirname(DATA_DIR), 'charts')
if (!dir.exists(DATA_DIR)) {
  stop('report_data folder not found: ', DATA_DIR,
       '\n  Run src/4_output/report_figures.R <timestamp> first.')
}

SCENARIOS <- c('Baseline', 'Universal Subsidy', 'Income-Limited Subsidy', 'Expanded Care Credit',
               'Provider Tax Credit', 'Child Allowance')
POLICIES  <- SCENARIOS[-1]



read_sheet <- function(sheet) {

  #----------------------------------------------------------------------------
  # Reads one report_data sheet, column names as written.
  #
  # Params:
  #   - sheet (chr): sheet name, e.g. 'F1'
  #
  # Returns: (df) sheet data
  #----------------------------------------------------------------------------

  path <- file.path(DATA_DIR, paste0(sheet, '.csv'))
  if (!file.exists(path)) stop('Missing ', path, ' -- rerun report_figures.R.')
  read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = '', encoding = 'UTF-8')
}



write_data <- function(dir, data) {

  #----------------------------------------------------------------------------
  # Writes <OUT_DIR>/<dir>/data.csv.
  #
  # Params:
  #   - dir (chr): chart folder under OUT_DIR
  #   - data (df): tidy data
  #
  # Returns: nothing
  #----------------------------------------------------------------------------

  path <- file.path(OUT_DIR, dir)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  write.csv(data, file.path(path, 'data.csv'), row.names = FALSE, na = '', fileEncoding = 'UTF-8')
  cat('  ', dir, ':', nrow(data), 'rows\n')
}



break2 <- function(x, min_chars = 26) {

  #----------------------------------------------------------------------------
  # Splits long row titles at space nearest middle with engine break token
  # ' \\ ' -- two-line stub labels.
  #
  # Params:
  #   - x (chr): labels
  #   - min_chars (int): labels shorter than this stay one line
  #
  # Returns: (chr) labels
  #----------------------------------------------------------------------------

  vapply(x, function(s) {
    if (is.na(s) || nchar(s) < min_chars || grepl('\\', s, fixed = TRUE)) return(s)
    sp <- gregexpr(' ', s)[[1]]
    if (sp[1] < 0) return(s)
    cut <- sp[which.min(abs(sp - nchar(s) / 2))]
    paste0(substr(s, 1, cut - 1), ' \\\\ ', substr(s, cut + 1, nchar(s)))
  }, character(1), USE.NAMES = FALSE)
}



cat('Writing chart data to', OUT_DIR, '\n')


# ---- Publication 1476: figures ----------------------------------------------

# Figure 1 -- subsidy by AGI, hypothetical family ($k)
f1 <- read_sheet('F1') %>%
  pivot_longer(-`Adjusted Gross Income`, names_to = 'policy', values_to = 'subsidy') %>%
  transmute(agi_thousands = `Adjusted Gross Income` / 1000, policy, subsidy = subsidy / 1000)
write_data('ecec-subsidies/fig01-subsidy-by-agi', f1)

# Figure 2 -- subsidy by cost of care, one facet per AGI level ($k)
f2 <- read_sheet('F2') %>%
  pivot_longer(-c(`Annual Cost of Care`, AGI), names_to = 'policy', values_to = 'subsidy') %>%
  transmute(cost_thousands = `Annual Cost of Care` / 1000, agi = paste0('agi_', AGI / 1000, 'k'), policy,
            subsidy = subsidy / 1000)
write_data('ecec-subsidies/fig02-subsidy-by-cost', f2)

# Figure 3 -- enrollment shares by care type, stacked
care_order <- c('Center-Based', 'Home-Based', 'Other', 'Parent Only')
f3 <- read_sheet('F3') %>%
  transmute(scenario = Scenario, care_type = `Care Type`, share = `Share (pp)`,
            change_pp = `Change from Baseline (pp)`) %>%
  mutate(care_type = factor(care_type, care_order), scenario = factor(scenario, SCENARIOS)) %>%
  arrange(scenario, care_type) %>%
  mutate(across(c(scenario, care_type), as.character))
write_data('ecec-subsidies/fig03-enrollment', f3)

# Figure 4 -- maternal employment, full-time + part-time stacked
f4 <- read_sheet('F4') %>%
  transmute(scenario = Scenario, `Full-Time` = `Full-Time Rate (%)`, `Part-Time` = `Part-Time Rate (%)`) %>%
  pivot_longer(-scenario, names_to = 'hours', values_to = 'rate')
write_data('ecec-subsidies/fig04-maternal-employment', f4)

# Figures 5-7 -- one pane per education group / care type; value column
# matched by prefix -- dollar year in name follows run
paned <- function(sheet, dir, xcol, vprefix, scale = 1) {
  d <- read_sheet(sheet)
  vcol <- grep(paste0('^', vprefix), names(d), value = TRUE)[1]
  d %>%
    transmute(scenario = Scenario, group = .data[[xcol]], value = .data[[vcol]] * scale,
              pct_change = `% Change from Baseline`) %>%
    write_data(dir, .)
}
paned('F5', 'ecec-subsidies/fig05-worker-wages', 'Education', 'Hourly Wage')
paned('F6', 'ecec-subsidies/fig06-worker-employment', 'Education', 'FTE Workers', scale = 1 / 1000)
paned('F7', 'ecec-subsidies/fig07-care-prices', 'Care Type', 'Annual Cost', scale = 1 / 1000)

# Figure 8 -- child earnings at 27 by parent quintile (needs child earnings run)
if (file.exists(file.path(DATA_DIR, 'F8.csv'))) {
  q_labels <- c('1' = '1st', '2' = '2nd', '3' = '3rd', '4' = '4th', '5' = '5th')
  f8 <- read_sheet('F8') %>%
    transmute(quintile = q_labels[as.character(`Parent Quintile`)], scenario = Scenario,
              earnings_change = `Avg Earnings Change ($)`, pct_change = `Avg % Change`)
  write_data('ecec-subsidies/fig08-child-earnings', f8)
} else {
  cat('   fig08 skipped: no F8.csv\n')
}

# Figure 9 -- economic value by income group ($k), plus % of AGI variant (no Q1)
f9 <- read_sheet('F9') %>%
  transmute(group = `Income Group`, scenario = Scenario, value = `Avg Welfare Income Change ($)` / 1000,
            pct_of_agi = `% of AGI`)
write_data('ecec-subsidies/fig09-economic-value', f9 %>% select(-pct_of_agi))
write_data('ecec-subsidies/fig09b-economic-value-pct', f9 %>% filter(group != 'Q1') %>% select(-value))


# ---- Publication 1476: tables -----------------------------------------------

# Table 1 -- summary; wage row split into No BA, BA+ rows; pp unit on pp rows
t1 <- read_sheet('T1') %>%
  pivot_longer(-Metric, names_to = 'policy', values_to = 'value') %>%
  mutate(value = if_else(grepl('\\(pp\\)$', Metric) & !is.na(value), paste(value, 'pp'), value)) %>%
  separate_rows(value, sep = ' / ') %>%
  mutate(Metric = case_when(Metric == 'Change in Care Worker Wages' & grepl('No BA', value) ~ 'Change in Care Worker Wages \\\\ (No BA)',
                            Metric == 'Change in Care Worker Wages' ~ 'Change in Care Worker Wages \\\\ (BA+)',
                            TRUE ~ Metric),
         value = trimws(sub('\\((No BA|BA\\+)\\)', '', value))) %>%
  mutate(Metric = factor(Metric, unique(Metric))) %>%
  arrange(Metric) %>%
  mutate(Metric = break2(as.character(Metric)))
write_data('ecec-subsidies/tab01-summary', t1)

# Table 2 -- policy designs (text, from publication)
t2 <- tribble(
  ~policy, ~dimension, ~value,
  'Universal Subsidy', 'Income Targeting', 'More generous at low incomes, but all families qualify for some relief',
  'Universal Subsidy', 'Fiscal Cost Control Mechanisms', 'None: subsidies grow with cost of providing care',
  'Universal Subsidy', 'ECEC Type Eligibility', 'Formal paid arrangements',
  'Universal Subsidy', 'Delivery Mechanism', 'Family-specific copay caps',
  'Income-Limited Subsidy', 'Income Targeting', 'More generous at low incomes, with high-income families ineligible',
  'Income-Limited Subsidy', 'Fiscal Cost Control Mechanisms', 'None: subsidies grow with cost of providing care',
  'Income-Limited Subsidy', 'ECEC Type Eligibility', 'Formal paid arrangements',
  'Income-Limited Subsidy', 'Delivery Mechanism', 'Family-specific copay caps',
  'Expanded Care Credit', 'Income Targeting', 'More generous at low incomes',
  'Expanded Care Credit', 'Fiscal Cost Control Mechanisms', 'Eligible expenses capped at $8,000 per child',
  'Expanded Care Credit', 'ECEC Type Eligibility', 'All paid arrangements',
  'Expanded Care Credit', 'Delivery Mechanism', 'Income tax credit',
  'Provider Tax Credit', 'Income Targeting', 'None',
  'Provider Tax Credit', 'Fiscal Cost Control Mechanisms', 'None: subsidies grow with care worker wages',
  'Provider Tax Credit', 'ECEC Type Eligibility', 'Formal paid arrangements',
  'Provider Tax Credit', 'Delivery Mechanism', 'Tax credit for providers',
  'Child Allowance', 'Income Targeting', 'None (though $1,000 represents a larger fraction of income at low income than high incomes)',
  'Child Allowance', 'Fiscal Cost Control Mechanisms', 'Not tied to ECEC spending',
  'Child Allowance', 'ECEC Type Eligibility', 'Not conditioned on ECEC use',
  'Child Allowance', 'Delivery Mechanism', 'Cash transfer'
)
write_data('ecec-subsidies/tab02-policy-designs', t2)

# Table 3 -- budget cost by decade: net, direct, tax effect ($B), net share of GDP
# Period labels from run's budget window (meta.csv)
bw0     <- read_sheet('meta')$budget_window_start
PERIODS <- sprintf('%s (FY%d-%d)', c('Budget Window', 'Second Decade', 'Third Decade'), bw0 + c(0, 10, 20), bw0 + c(9, 19, 29))
t3 <- read_sheet('T3') %>%
  pivot_longer(-Scenario, names_to = 'col', values_to = 'v') %>%
  mutate(
    period = case_when(grepl('Budget Window', col) ~ PERIODS[1],
                       grepl('Second Decade', col) ~ PERIODS[2],
                       TRUE                        ~ PERIODS[3]),
    part   = case_when(grepl('^Net', col) ~ 'Net', grepl('^Direct', col) ~ 'Direct Subsidy Costs',
                       grepl('^Tax', col) ~ 'Effects on Tax Revenue', TRUE ~ 'gdp')
  ) %>%
  select(-col)
gdp <- t3 %>% filter(part == 'gdp') %>% select(Scenario, period, gdp = v)
t3  <- t3 %>% filter(part != 'gdp') %>%
  mutate(measure = 'Nominal ($B)') %>%
  bind_rows(t3 %>% filter(part == 'Net') %>% left_join(gdp, by = c('Scenario', 'period')) %>%
              transmute(Scenario, period, part, v = gdp, measure = 'GDP%')) %>%
  mutate(row = if_else(part == 'Net', 'Net Budget Effect', part)) %>%
  select(Scenario, row, period, measure, value = v)
write_data('ecec-subsidies/tab03-budget-costs', t3)

# Table 4 -- fiscal NPV at 3%
t4 <- read_sheet('T4') %>%
  pivot_longer(-Scenario, names_to = 'measure', values_to = 'value')
write_data('ecec-subsidies/tab04-fiscal-npv', t4)

# Table A1 -- Expanded Care Credit parameters (text, from publication). Current-law
# 50% threshold corrected: publication says $15,000 / $30,000 (single/joint),
# law (IRC 21(a)(2) as amended by OBBBA), tax shells' credit_params use $15,000 for all filers
ta1 <- tribble(
  ~parameter, ~law, ~value,
  'Maximum credit rate', 'Current Law (post-OBBBA)', '50%',
  'Maximum credit rate', 'Expanded Care Credit', '50%',
  '50% rate applies up to AGI of...', 'Current Law (post-OBBBA)', '$15,000 (all filers)',
  '50% rate applies up to AGI of...', 'Expanded Care Credit', '$125,000',
  'Expense cap per child', 'Current Law (post-OBBBA)', '$3,000',
  'Expense cap per child', 'Expanded Care Credit', '$8,000',
  'Refundability', 'Current Law (post-OBBBA)', 'Nonrefundable',
  'Refundability', 'Expanded Care Credit', 'Fully refundable',
  'Credit rate floor', 'Current Law (post-OBBBA)', '20% (never phases out fully)',
  'Credit rate floor', 'Expanded Care Credit', '0% (phases out starting at $400,000)',
  'Inflation indexing', 'Current Law (post-OBBBA)', 'No',
  'Inflation indexing', 'Expanded Care Credit', 'Yes'
)
write_data('ecec-subsidies/tabA1-care-credit', ta1)


# ---- Publication 1477: appendix table ----------------------------------------

# Table A1 -- test-score studies. Design, treatment, counterfactual, ages,
# cohorts typed from publication; estimates read from
# resources/late_study_estimates.csv (same file LATE matrix script reads),
# rows in same order
studies <- tribble(
  ~study, ~design, ~treatment, ~counterfactual, ~age, ~cohorts,
  'Kline and Walters (2016)', 'Lottery', 'Head Start', 'Non-center', '3-4', '2002-2004, entry',
  'Kline and Walters (2016)', 'Lottery', 'Head Start', 'Other center', '3-4', '2002-2004, entry',
  'Feller et al. (2016)', 'Lottery', 'Head Start', 'Non-center', '3-4', '2002-2004, entry',
  'Feller et al. (2016)', 'Lottery', 'Head Start', 'Other center', '3-4', '2002-2004, entry',
  'Cascio (2023)', 'DD/IV', 'UPK¹', 'Mix', '3-4', '2001, birth',
  'Cascio (2023)', 'DD/IV', 'TPK²', 'Mix', '3-4', '2001, birth',
  'Lipsey et al. (2018)³', 'Lottery', 'TPK² (TN)', 'Mix', '3-4', '2009-2011, entry',
  'Humphries et al. (2025)', 'Lottery', 'UPK¹ (New Haven, CT)', 'Mix', '3-4', '2003-2022',
  'Herbst (2013)', 'IV', 'Center-based', 'Parental', '<3', '2001, birth',
  'Herbst (2013)', 'IV', 'Center-based', 'Home-based', '<3', '2001, birth',
  'Herbst (2013)', 'IV', 'Center-based', 'Other', '<3', '2001, birth',
  'Bernal and Keane (2011)', 'IV', 'Center-based', 'Parental', '<3', '1990-2000, birth',
  'Bernal and Keane (2011)', 'IV', 'Center-based', 'Home-based', '<3', '1990-2000, birth',
  'Bernal and Keane (2011)', 'IV', 'Center-based', 'Other', '<3', '1990-2000, birth',
  'Herbst (2025)', 'Lottery', 'Center-based', 'Mix', '<3', '1990-1996, entry'
)
est_path <- 'resources/late_study_estimates.csv'
est <- read_csv(est_path, show_col_types = FALSE)
if (nrow(est) != nrow(studies)) {
  stop(est_path, ' has ', nrow(est), ' rows, table has ', nrow(studies),
       ' -- update study rows in report_chart_data.R to match.')
}
ta <- studies %>%
  mutate(est = as.character(est$est), row = sprintf('r%02d', row_number())) %>%
  pivot_longer(c(design, treatment, counterfactual, age, cohorts, est), names_to = 'col', values_to = 'value')
write_data('ecec-model/tabA1-test-score-studies', ta)

cat('Done\n')
