#------------------------------------------------------------------------------
# report_chart_data.R
#
# Writes chart-engine input (one folder per report figure/table: chart.yaml or
# table.yaml spec + data.csv) from report_data/ CSVs that report_figures.R
# writes. Folder names keep report's figure/table numbers:
#   ecec-subsidies/  (publication 1476): fig01-fig09, tab01-tab04, tabA1
#   ecec-model/      (publication 1477): tabA1-test-score-studies
# Specs follow Budget Lab chart engine v1.23.0, plus grouped-bar callouts
# (engine branch feat/grouped-bar-callouts) -- engine itself not in repo.
# Years in titles, notes (dollar year, snapshot year) come from run's meta.csv.
#
# Usage:
#   Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir] [--engine=<path>]
#   e.g., Rscript src/4_output/report_chart_data.R /path/to/<run>/figures/report_data
# out_dir defaults to <report_data dir>/../charts. --engine: chart engine CLI
# (<engine>/dist/cli/index.js) -- validates each spec, renders index.html next to it.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(tibble)
})

args   <- commandArgs(trailingOnly = TRUE)
ENGINE <- sub('^--engine=', '', grep('^--engine=', args, value = TRUE)[1])
args   <- grep('^--engine=', args, value = TRUE, invert = TRUE)
if (length(args) < 1) {
  stop('Usage: Rscript src/4_output/report_chart_data.R <report_data dir> [out_dir] [--engine=<path>]')
}
DATA_DIR <- args[1]
OUT_DIR  <- if (length(args) >= 2) args[2] else file.path(dirname(DATA_DIR), 'charts')
if (!dir.exists(DATA_DIR)) {
  stop('report_data folder not found: ', DATA_DIR,
       '\n  Run src/4_output/report_figures.R <timestamp> first.')
}
if (!is.na(ENGINE) && !file.exists(ENGINE)) {
  stop('Chart engine not found: ', ENGINE, '\n  Pass --engine=<engine>/dist/cli/index.js, or omit it.')
}

# Report's scenarios, in report order. Run's own set (SCENARIOS, POLICIES) set
# below from report data -- missing ones dropped, new ones appended
SCENARIO_ORDER <- c('Baseline', 'Universal Subsidy', 'Income-Limited Subsidy', 'Expanded Care Credit',
                    'Provider Tax Credit', 'Child Allowance')
SRC            <- 'The Budget Lab analysis.'

# Scenario colors -- chart engine palette hues in palette order, baseline grey;
# fixed across figures, each policy keeps one color. New scenarios take spare
# hues in order (engine palette: rose, russet, then light tiers)
SCENARIO_COLORS <- c(
  'Baseline'               = 'grey',
  'Universal Subsidy'      = 'blue',
  'Income-Limited Subsidy' = 'amber',
  'Expanded Care Credit'   = 'violet',
  'Provider Tax Credit'    = 'green',
  'Child Allowance'        = 'red'
)
SPARE_COLORS <- c('rose', 'russet', 'blue-light', 'amber-light', 'violet-light', 'green-light', 'red-light')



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



write_fig <- function(dir, spec, data, kind = 'chart') {

  #----------------------------------------------------------------------------
  # Writes <OUT_DIR>/<dir>/chart.yaml (or table.yaml) + data.csv.
  #
  # Params:
  #   - dir (chr): chart folder under OUT_DIR
  #   - spec (chr): spec lines
  #   - data (df): tidy data
  #   - kind (chr): 'chart' | 'table'
  #
  # Returns: nothing
  #----------------------------------------------------------------------------

  path <- file.path(OUT_DIR, dir)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  con <- file(file.path(path, paste0(kind, '.yaml')), open = 'w', encoding = 'UTF-8')
  writeLines(spec, con)
  close(con)
  write.csv(data, file.path(path, 'data.csv'), row.names = FALSE, na = '', fileEncoding = 'UTF-8')
  cat('  ', dir, ':', nrow(data), 'rows\n')
}



colors_yaml <- function(keys) {

  #----------------------------------------------------------------------------
  # series_colors block for scenario keys.
  #
  # Params:
  #   - keys (chr): scenario names present
  #
  # Returns: (chr) yaml lines
  #----------------------------------------------------------------------------

  c('series_colors:', sprintf('  "%s": %s', keys, SCENARIO_COLORS[keys]))
}



order_yaml <- function(field, keys, indent = '') {

  #----------------------------------------------------------------------------
  # One-line YAML list field.
  #
  # Params:
  #   - field (chr): field name
  #   - keys (chr): values
  #   - indent (chr): leading spaces
  #
  # Returns: (chr) yaml line
  #----------------------------------------------------------------------------

  sprintf('%s%s: [%s]', indent, field, paste0('"', keys, '"', collapse = ', '))
}



in_data <- function(keys, x) {

  #----------------------------------------------------------------------------
  # Keys found in one sheet's values, key order kept -- specs name only
  # series, rows present (engine rejects order/color keys w/o data).
  #
  # Params:
  #   - keys (chr): ordered keys, e.g. SCENARIOS
  #   - x (chr): values in sheet
  #
  # Returns: (chr) keys present
  #----------------------------------------------------------------------------

  keys[keys %in% x]
}



sq <- function(x) {

  #----------------------------------------------------------------------------
  # Single-quoted YAML scalar -- keeps engine break token ' \\ ' as written,
  # doubles apostrophes.
  #
  # Params:
  #   - x (chr): text
  #
  # Returns: (chr) quoted text
  #----------------------------------------------------------------------------

  paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
}



callout_yaml <- function(x, y, label, facet = NA, dy = NA, series = NA, extra = '') {

  #----------------------------------------------------------------------------
  # annotations.points lines -- one callout per row.
  #
  # Params:
  #   - x (chr): category
  #   - y (dbl): data value of anchor
  #   - label (chr): text
  #   - facet (chr): pane, NA = all panes
  #   - dy (dbl): px offset, + = up, NA = engine default
  #   - series (chr): series -- on grouped bars, places label over that bar
  #     (engine >= feat/grouped-bar-callouts); NA = none
  #   - extra (chr): more yaml keys per callout, leading comma ('' = none)
  #
  # Returns: (chr) yaml lines (no header)
  #----------------------------------------------------------------------------

  sprintf('    - { x: "%s", y: %s, label: "%s"%s%s%s%s }', x, format(y, digits = 10), label,
          ifelse(is.na(facet), '', sprintf(', facet: "%s"', facet)),
          ifelse(is.na(dy), '', sprintf(', dy: %s', dy)),
          ifelse(is.na(series), '', sprintf(', series: "%s"', series)), extra)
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



render_specs <- function() {

  #----------------------------------------------------------------------------
  # Validates, renders every spec under OUT_DIR w/ chart engine at ENGINE.
  # Standalone page widened 760 -> 900 px -- Figure 2's three panes need
  # ~800 px for one row.
  #
  # Returns: nothing
  #----------------------------------------------------------------------------

  specs <- list.files(OUT_DIR, pattern = '^(chart|table)\\.yaml$', recursive = TRUE, full.names = TRUE)
  n_bad <- 0
  for (s in specs) {
    out <- file.path(dirname(s), 'index.html')
    if (system2('node', c(shQuote(ENGINE), 'validate', shQuote(s)), stdout = FALSE) != 0) {
      cat('   INVALID', s, '\n')
      n_bad <- n_bad + 1
      next
    }
    if (system2('node', c(shQuote(ENGINE), 'render', shQuote(s), '-o', shQuote(out)), stdout = FALSE) != 0) {
      cat('   RENDER FAILED', s, '\n')
      n_bad <- n_bad + 1
      next
    }
    html <- readLines(out, warn = FALSE, encoding = 'UTF-8')
    writeLines(sub('id="chart" style="max-width:760px;', 'id="chart" style="max-width:900px;', html, fixed = TRUE),
               out, useBytes = TRUE)
  }
  cat('Rendered', length(specs) - n_bad, 'of', length(specs), 'specs\n')
  if (n_bad > 0) stop(n_bad, ' spec(s) failed -- see lines above.')
}



# Run's years -- dollar year, snapshot year of 2030-style figures, first
# budget-window year
meta        <- read_sheet('meta')
DOLLAR_YEAR <- meta$dollar_year
SNAP_YEAR   <- meta$snapshot_year
BW0         <- meta$budget_window_start

# Run's scenarios -- every scenario in F3 (has baseline) or T3 (policies).
# Report order first, then new ones in data order w/ spare colors. Warns on
# both -- fixed text (notes, Table 2, Table A1) covers only report's scenarios
present  <- unique(c(read_sheet('F3')$Scenario, read_sheet('T3')$Scenario))
if (!'Baseline' %in% present) stop('No Baseline scenario in F3.csv -- figures 3-7 compare against it.')
new_sc   <- setdiff(present, SCENARIO_ORDER)
gone_sc  <- setdiff(SCENARIO_ORDER, present)
if (length(gone_sc) > 0) warning('Scenarios not in this run, left out of every chart: ',
                                 paste(gone_sc, collapse = '; '), call. = FALSE)
if (length(new_sc) > 0) {
  if (length(new_sc) > length(SPARE_COLORS)) {
    stop(length(new_sc), ' new scenarios, only ', length(SPARE_COLORS), ' spare colors -- add to SPARE_COLORS.')
  }
  warning('Scenarios new to report (spare colors, no Table 2 text): ', paste(new_sc, collapse = '; '),
          '\n  Add to SCENARIO_ORDER, SCENARIO_COLORS, Table 2 to place them for good.', call. = FALSE)
  SCENARIO_COLORS <- c(SCENARIO_COLORS, setNames(SPARE_COLORS[seq_along(new_sc)], new_sc))
}
SCENARIOS <- c(in_data(SCENARIO_ORDER, present), new_sc)
POLICIES  <- SCENARIOS[-1]

cat('Writing chart specs and data to', OUT_DIR, '\n')
cat('  Scenarios:', paste(SCENARIOS, collapse = ', '), '\n')


# ---- Publication 1476: figures ----------------------------------------------

# Figure 1 -- subsidy by AGI, hypothetical family; both axes in thousands of
# dollars ('$20K', as published -- value_suffix 'K' also reaches hover, so
# data in thousands), lines named at their ends. Income-Limited dashed: same
# line as Universal below its income limit, engine draws it over Universal --
# dash keeps both visible (published drew Universal on top). Provider Tax
# Credit not shown -- reaches families only through prices
f1 <- read_sheet('F1') %>%
  pivot_longer(-`Adjusted Gross Income`, names_to = 'policy', values_to = 'subsidy') %>%
  transmute(agi_thousands = `Adjusted Gross Income` / 1000, policy, subsidy = subsidy / 1000)
f1_policies <- in_data(POLICIES[POLICIES != 'Provider Tax Credit'], f1$policy)
F1_DASH     <- if ('Income-Limited Subsidy' %in% f1_policies) 'series_styles: { "Income-Limited Subsidy": { dashed: true } }'
F1_NOTE     <- if ('Provider Tax Credit' %in% POLICIES) {
  'note: "The figure does not show the Provider Tax Credit, which reaches families only through market prices."'
}
write_fig('ecec-subsidies/fig01-subsidy-by-agi', c(
  'chartType: line',
  'title: "Figure 1. Subsidy by household adjusted gross income (AGI)"',
  'subtitle: "Dollars a year, relative to current law, for a married couple with one child in full-time center-based care that costs $20,000 a year"',
  'xAxisType: numeric',
  'columns: { x: agi_thousands, value: subsidy, series: policy }',
  order_yaml('series_order', f1_policies),
  F1_DASH,
  colors_yaml(f1_policies),
  'value_prefix: "$"',
  'value_suffix: "K"',
  'tooltip_decimals: 1',
  'end_labels: true',
  'x_value_prefix: "$"',
  'x_value_suffix: "K"',
  'xAxisPolicy: { anchorAtZero: true }',
  'yAxisPolicy: { includeZero: true, tickCount: 9 }',
  'x_axis_title: "Adjusted gross income"',
  F1_NOTE,
  sprintf('source: "%s"', SRC),
  'data: data.csv'
), f1)

# Figure 2 -- subsidy by cost of care, one pane per AGI level; units as Figure 1.
# Legend, not end labels -- end-label gutter squeezed each of three panes
f2 <- read_sheet('F2') %>%
  pivot_longer(-c(`Annual Cost of Care`, AGI), names_to = 'policy', values_to = 'subsidy') %>%
  transmute(cost_thousands = `Annual Cost of Care` / 1000, agi = paste0('agi_', AGI / 1000, 'k'), policy,
            subsidy = subsidy / 1000)
write_fig('ecec-subsidies/fig02-subsidy-by-cost', c(
  'chartType: line',
  'title: "Figure 2. Subsidy by annual cost of care"',
  'subtitle: "Dollars a year, relative to current law, for a married couple with one child in full-time center-based care"',
  'xAxisType: numeric',
  'columns: { x: cost_thousands, value: subsidy, series: policy, facet: agi }',
  order_yaml('series_order', f1_policies),
  F1_DASH,
  colors_yaml(f1_policies),
  'value_prefix: "$"',
  'value_suffix: "K"',
  'tooltip_decimals: 1',
  'x_value_prefix: "$"',
  'x_value_suffix: "K"',
  'yAxisPolicy: { includeZero: true }',
  'x_axis_title: "Annual cost of care"',
  'small_multiples:',
  '  columns: 3',
  '  mode: shared',
  order_yaml('pane_order', c('agi_50k', 'agi_100k', 'agi_200k'), '  '),
  '  pane_titles: { agi_50k: "AGI of $50K", agi_100k: "AGI of $100K", agi_200k: "AGI of $200K" }',
  F1_NOTE,
  sprintf('source: "%s"', SRC),
  'data: data.csv'
), f2)

# Figure 3 -- enrollment shares by care type, stacked. Label in each segment,
# as published: share, change from baseline in parentheses (pp) -- two lines,
# one line in thin segments (share < 10). Pinned callouts (dy 0) at segment
# midpoints, no halo (engine >= feat/grouped-bar-callouts); white on colour,
# heading colour on grey Parent Only. Baseline: share only
care_order <- c('Center-Based', 'Home-Based', 'Other', 'Parent Only')
f3 <- read_sheet('F3') %>%
  transmute(scenario = Scenario, care_type = `Care Type`, share = `Share (pp)`,
            change_pp = `Change from Baseline (pp)`) %>%
  mutate(care_type = factor(care_type, care_order), scenario = factor(scenario, SCENARIOS)) %>%
  arrange(scenario, care_type) %>%
  mutate(across(c(scenario, care_type), as.character))
f3_lab <- f3 %>%
  group_by(scenario) %>%
  mutate(mid = cumsum(share) - share / 2) %>%
  ungroup() %>%
  mutate(chg   = round(change_pp, 1) + 0,
         chg_s = if_else(is.na(chg), '', sprintf('(%s%.1f)', if_else(chg > 0, '+', ''), chg)),
         label = if_else(chg_s == '', sprintf('%.1f%%', share),
                         sprintf(if_else(share < 10, '%.1f%% %s', '%.1f%%\\n%s'), share, chg_s)),
         style = sprintf(', dy: 0, halo: false, fontSize: 10, color: "%s"',
                         if_else(care_type == 'Parent Only', '#1A1A2E', '#FFFFFF')))
write_fig('ecec-subsidies/fig03-enrollment', c(
  'chartType: stacked',
  sprintf('title: "Figure 3. Childcare enrollment by type of care, %d"', SNAP_YEAR),
  'subtitle: "Percentage of children ages 0 to 4, by primary care arrangement"',
  'xAxisType: categorical',
  'columns: { x: scenario, value: share, series: care_type }',
  order_yaml('x_order', in_data(SCENARIOS, f3$scenario)),
  order_yaml('series_order', care_order),
  'series_colors: { "Center-Based": blue, "Home-Based": amber, "Other": violet, "Parent Only": grey-300 }',
  'barStack:',
  order_yaml('stackOrder', care_order, '  '),
  '  netDisplay: none',
  '  hover: tooltip',
  'valueLabels: { show: false }',
  'value_suffix: "%"',
  'tooltip_decimals: 1',
  'yAxisPolicy: { min: 0, max: 100 }',
  'annotations:',
  '  points:',
  callout_yaml(f3_lab$scenario, f3_lab$mid, f3_lab$label, extra = f3_lab$style),
  'note: "We count each child once, in their primary care arrangement. Change from the baseline in parentheses, in percentage points."',
  sprintf('source: "%s"', SRC),
  'data: data.csv'
), f3)

# Figure 4 -- maternal employment, full-time + part-time stacked, total above bar
f4 <- read_sheet('F4') %>%
  transmute(scenario = Scenario, `Full-Time` = `Full-Time Rate (%)`, `Part-Time` = `Part-Time Rate (%)`) %>%
  pivot_longer(-scenario, names_to = 'hours', values_to = 'rate')
write_fig('ecec-subsidies/fig04-maternal-employment', c(
  'chartType: stacked',
  sprintf('title: "Figure 4. Maternal employment rate, %d"', SNAP_YEAR),
  'subtitle: "Percentage of mothers of children ages 0 to 4 who work, by hours"',
  'xAxisType: categorical',
  'columns: { x: scenario, value: rate, series: hours }',
  order_yaml('x_order', in_data(SCENARIOS, f4$scenario)),
  order_yaml('series_order', c('Part-Time', 'Full-Time')),
  'series_colors: { "Full-Time": blue, "Part-Time": blue-light }',
  'barStack:',
  order_yaml('stackOrder', c('Part-Time', 'Full-Time'), '  '),
  '  netDisplay: text',
  'valueLabels: { show: false, decimals: 1 }',
  'value_suffix: "%"',
  'tooltip_decimals: 1',
  'yAxisPolicy: { min: 0, max: 100 }',
  'note: "The number above each bar is the total employment rate."',
  sprintf('source: "%s"', SRC),
  'data: data.csv'
), f4)

# Figures 5-7 -- grouped bars, one group per education level / care type, one
# bar per scenario, scenarios named in legend (as published). `in_thousands`:
# data in thousands, axis, labels, hover end in 'K' ('$21K', as published).
# Two callouts per bar (engine >= feat/grouped-bar-callouts), as published:
# value 6px above bar end; pct change from baseline in parentheses, white,
# inside bar top (position below, no halo, 7px -- needs engine callout
# `halo`/`fontSize`). Values in heading colour. Baseline bar: value only. Hover
# pills name scenario
grouped <- function(sheet, dir, title, subtitle, xcol, vprefix, xorder, prefix, label_decimals,
                    tip_decimals, note = NA, in_thousands = FALSE) {
  d    <- read_sheet(sheet)
  vcol <- grep(paste0('^', vprefix), names(d), value = TRUE)[1]
  sfx  <- if (in_thousands) 'K' else ''
  d <- d %>%
    # Pre-merge report data (runs before 2026-12-17) label Home-Based 'Paid Home-Based'
    transmute(scenario = Scenario, group = sub('^Paid Home-Based$', 'Home-Based', .data[[xcol]]),
              value = .data[[vcol]] / if (in_thousands) 1000 else 1,
              pct_change = `% Change from Baseline`)
  lab <- paste0(prefix, formatC(d$value, format = 'f', digits = label_decimals, big.mark = ','), sfx)
  p   <- d %>% filter(!is.na(pct_change))
  pc  <- round(p$pct_change, 1) + 0  # + 0: -0.0 -> 0.0
  pct <- sprintf('(%s%.1f%%)', ifelse(pc > 0, '+', ''), pc)
  write_fig(dir, c(
    'chartType: bar',
    sprintf('title: "%s"', title),
    sprintf('subtitle: "%s"', subtitle),
    'xAxisType: categorical',
    'columns: { x: group, value: value, series: scenario }',
    order_yaml('x_order', xorder),
    order_yaml('series_order', in_data(SCENARIOS, d$scenario)),
    colors_yaml(in_data(SCENARIOS, d$scenario)),
    if (prefix != '') sprintf('value_prefix: "%s"', prefix),
    if (in_thousands) 'value_suffix: "K"',
    'thousands_separator: true',
    sprintf('tooltip_decimals: %d', tip_decimals),
    'tooltip_pill_names: true',
    'annotations:',
    '  points:',
    callout_yaml(d$group, d$value, lab, series = d$scenario, extra = VALUE_STYLE),
    callout_yaml(p$group, p$value, pct, series = p$scenario, extra = PCT_STYLE),
    if (!is.na(note)) sprintf('note: "%s"', note),
    sprintf('source: "%s"', SRC),
    'data: data.csv'
  ), d)
}
PCT_STYLE   <- ', position: below, color: "#FFFFFF", halo: false, fontSize: 7'
VALUE_STYLE <- ', color: "#1A1A2E", fontSize: 8'  # heading colour, as published (black); 8px so labels fit bar width at ~600px -- layout sizes them at 8px
PCT_NOTE  <- 'Percentage change from the baseline in parentheses.'
EDU_NOTE  <- paste(PCT_NOTE, "BA+ means a bachelor's degree or more. No BA means less than a bachelor's degree.")
grouped('F5', 'ecec-subsidies/fig05-worker-wages', sprintf('Figure 5. Care worker hourly wages, %d', SNAP_YEAR),
        sprintf('Equilibrium hourly wage by worker education, %d dollars', DOLLAR_YEAR), 'Education', 'Hourly Wage',
        c('BA+', 'No BA'), '$', 2, 2, note = EDU_NOTE)
grouped('F6', 'ecec-subsidies/fig06-worker-employment', sprintf('Figure 6. Care worker employment, %d', SNAP_YEAR),
        'Full-time-equivalent workers (2,000 hours a year), by worker education', 'Education', 'FTE Workers',
        c('BA+', 'No BA'), '', 0, 0, note = EDU_NOTE, in_thousands = TRUE)
grouped('F7', 'ecec-subsidies/fig07-care-prices', sprintf('Figure 7. Annual price of full-time care, %d', SNAP_YEAR),
        sprintf('Equilibrium market price for 2,000 hours of care a year, %d dollars', DOLLAR_YEAR),
        'Care Type', 'Annual Cost', c('High-Priced Center-Based', 'Low-Priced Center-Based', 'Home-Based'),
        '$', 0, 1, note = PCT_NOTE, in_thousands = TRUE)

# Figure 8 -- child earnings at 27 by parent quintile (needs child earnings run);
# grouped bars, one group per quintile, policies in legend (as published)
if (file.exists(file.path(DATA_DIR, 'F8.csv'))) {
  q_labels <- c('1' = '1st', '2' = '2nd', '3' = '3rd', '4' = '4th', '5' = '5th')
  f8 <- read_sheet('F8') %>%
    transmute(quintile = q_labels[as.character(`Parent Quintile`)], scenario = Scenario,
              earnings_change = `Avg Earnings Change ($)`, pct_change = `Avg % Change`)
  write_fig('ecec-subsidies/fig08-child-earnings', c(
    'chartType: bar',
    'title: "Figure 8. Change in child earnings at age 27, by parent income quintile"',
    sprintf('subtitle: "Average change per child, %d dollars"', DOLLAR_YEAR),
    'xAxisType: categorical',
    'columns: { x: quintile, value: earnings_change, series: scenario }',
    order_yaml('x_order', unname(q_labels)),
    'x_axis_title: "Parent income quintile"',
    order_yaml('series_order', in_data(POLICIES, f8$scenario)),
    colors_yaml(in_data(POLICIES, f8$scenario)),
    'value_prefix: "$"',
    'thousands_separator: true',
    'tooltip_decimals: 0',
    'tooltip_pill_names: true',
    'annotations:',
    '  points:',
    # Value beyond each bar end (below if negative), laid out by engine, in
    # dollars ('$132', '-$31', as published) -- engine >= feat/grouped-bar-callouts
    callout_yaml(f8$quintile, f8$earnings_change,
                 sub('^\\$-', '-$', paste0('$', formatC(round(f8$earnings_change) + 0, format = 'd', big.mark = ','))),
                 series = f8$scenario, extra = VALUE_STYLE),
    'note: "Averages include every child in the quintile, including children whose care arrangement does not change."',
    sprintf('source: "%s"', SRC),
    'data: data.csv'
  ), f8)
} else {
  cat('   fig08 skipped: no F8.csv\n')
}

# Figure 9 -- economic value by income group, as published: one row per
# policy, two panes per row -- dollars (left), % of baseline AGI (right).
# Panes `per-pane` (two units); invisible y-lines per pane give every pane in
# a column the same y range. Blank spacer category between Q5 and top groups
# holds dashed divider, labelled 'By quintile' / 'Within top quintile'. Q1
# blank in % panes (baseline AGI near zero), marked '*'. Labels carry units
# ('$2,850', '6.2%') -- engine has no per-pane prefix/suffix, so hover off
groups  <- c('Q1', 'Q2', 'Q3', 'Q4', 'Q5', 'Top 10%', 'Top 5%', 'Top 1%')
SPACER  <- '\u200b'  # zero-width space -- engine rejects blank category labels
x9      <- c(groups[1:5], SPACER, groups[6:8])
MEAS9   <- c(dollars = 'dollars', pct = 'percentage of baseline AGI')
f9 <- read_sheet('F9') %>%
  transmute(group = `Income Group`, scenario = Scenario, dollars = `Avg Welfare Income Change ($)`,
            pct = `% of AGI`) %>%
  mutate(pct = if_else(group == 'Q1', NA_real_, pct)) %>%
  pivot_longer(c(dollars, pct), names_to = 'measure', values_to = 'value') %>%
  mutate(pane = paste(scenario, measure, sep = '_'))
pol9 <- in_data(POLICIES, f9$scenario)
f9 <- bind_rows(f9, f9 %>% distinct(scenario, measure, pane) %>% mutate(group = SPACER, value = NA_real_)) %>%
  mutate(o1 = match(scenario, pol9), o2 = match(group, x9)) %>%
  arrange(o1, measure, o2) %>%
  select(group, scenario, measure, pane, value)
fmt9 <- function(v, measure) {
  # dollars -> nearest $50 w/ separator ('-$700'); pct -> one decimal; no '-0'
  d <- round(v / 50) * 50 + 0
  p <- round(v, 1) + 0
  s <- if_else(measure == 'dollars',
               paste0('$', formatC(abs(d), format = 'd', big.mark = ',')),
               sprintf('%.1f%%', abs(p)))
  if_else((measure == 'dollars' & d < 0) | (measure == 'pct' & p < 0), paste0('-', s), s)
}
lab9  <- f9 %>% filter(!is.na(value)) %>% mutate(label = fmt9(value, measure))
star9 <- f9 %>% filter(group == 'Q1', measure == 'pct')
# Column range, padded 15% under lowest bar for its label, widened to nice
# ticks -- every pane in column gets same axis
rng9  <- f9 %>% filter(!is.na(value)) %>% group_by(measure) %>%
  summarise(lo = min(pretty(c(min(value) - 0.15 * diff(range(value)), max(value)))),
            hi = max(pretty(c(min(value) - 0.15 * diff(range(value)), max(value)))), .groups = 'drop')
ylines9 <- f9 %>% distinct(pane, measure) %>% left_join(rng9, by = 'measure') %>%
  pivot_longer(c(lo, hi), values_to = 'y')
panes   <- as.vector(t(outer(pol9, names(MEAS9), paste, sep = '_')))
titles  <- sprintf('"%s": "%s, %s"', panes, rep(pol9, each = 2), MEAS9[sub('.*_', '', panes)])
write_fig('ecec-subsidies/fig09-economic-value', c(
  'chartType: bar',
  'title: "Figure 9. Economic value of each policy, by parent income group"',
  'subtitle: "Average economic value per family, in dollars and as a percentage of baseline adjusted gross income (AGI)"',
  'xAxisType: categorical',
  'columns: { x: group, value: value, series: scenario, facet: pane }',
  order_yaml('x_order', x9),
  colors_yaml(pol9),
  'legend: false',
  'thousands_separator: true',
  'chrome: { tooltip: false }',
  'small_multiples:',
  '  columns: 2',
  '  mode: per-pane',
  order_yaml('pane_order', panes, '  '),
  sprintf('  pane_titles: { %s }', paste(titles, collapse = ', ')),
  'annotations:',
  '  xAxis:',
  sprintf('    - { x: "%s", label: "By quintile", labelSide: left, color: "#808080" }', SPACER),
  sprintf('    - { x: "%s", label: "Within top quintile", labelSide: right, color: "#808080" }', SPACER),
  '  yAxis:',
  sprintf('    - { y: %s, facet: "%s", color: "transparent", strokeWidth: 0 }',
          format(ylines9$y, digits = 10), ylines9$pane),
  '  points:',
  callout_yaml(lab9$group, lab9$value, lab9$label, facet = lab9$pane, extra = VALUE_STYLE),
  callout_yaml(star9$group, 0, '*', facet = star9$pane, extra = VALUE_STYLE),
  sprintf('note: "%s"', paste(
    'Q1 to Q5 are quintiles of parent AGI. Top 10%, top 5%, and top 1% are groups within Q5.',
    '* We do not show Q1 as a percentage of AGI because its average baseline AGI is close to zero, which makes the percentage unstable.')),
  sprintf('source: "%s"', SRC),
  'data: data.csv'
), f9)


# ---- Publication 1476: tables -----------------------------------------------
# Every table: data columns, headers centered (same rule in all tables)

# Table 1 -- summary; wage row split into No BA, BA+ rows; units in row titles,
# not cells; row titles up to two lines; changes keep sign, as published ('+5.9',
# '+15%') -- engine reads '+14.6' as number, so numeric change rows get `showPlus`
# format (engine >= feat/grouped-bar-callouts); '+15%' stays text.
# Labels from report_figures.R (or published download: non-breaking spaces, footnote mark 'a') mapped to TBL wording
t1_labels <- c(
  'Avg. Economic Value for Bottom-Quintile Families'    = 'Average economic value, bottom-quintile families',
  'Avg. Economic Value for Top-Quintile Families'       = 'Average economic value, top-quintile families',
  'Change in Home- and Center-Based Enrollment (pp)'    = 'Change in home- and center-based enrollment (percentage points)',
  'Change in Maternal Employment (pp)'                  = 'Change in maternal employment rate (percentage points)',
  'Change in Care Worker Wages (No BA)'                 = 'Change in care worker wages, no BA',
  'Change in Care Worker Wages (BA+)'                   = 'Change in care worker wages, BA+',
  'Change in Federal Deficit'                           = sprintf('Net budget effect, FY%d–%d (billions of nominal dollars)', BW0, BW0 + 9),
  'Long-Run Annual Earnings Gain for Children of Bottom-Quintile Parents' =
    'Change in earnings at age 27, children of bottom-quintile parents',
  'Federal Tax Revenue Recovery Ratio'                  = 'Federal tax revenue recovery ratio'
)
t1 <- read_sheet('T1') %>%
  mutate(Metric = trimws(gsub('\\h+', ' ', Metric, perl = TRUE)),
         Metric = sub('Ratioa$', 'Ratio', Metric),
         Metric = sub('^Change in Federal Deficit.*', 'Change in Federal Deficit', Metric)) %>%
  pivot_longer(-Metric, names_to = 'policy', values_to = 'value') %>%
  separate_rows(value, sep = ' / ') %>%
  mutate(Metric = if_else(Metric == 'Change in Care Worker Wages',
                          if_else(grepl('No BA', value), 'Change in Care Worker Wages (No BA)', 'Change in Care Worker Wages (BA+)'),
                          Metric),
         value  = trimws(sub('\\((No BA|BA\\+)\\)', '', value)),
         value  = if_else(Metric == 'Change in Federal Deficit', sub('B$', '', value), value))
# New metric (report_figures.R row w/o TBL label) keeps its own name, warns --
# table still builds, row needs a label before publication
miss <- setdiff(unique(t1$Metric), names(t1_labels))
if (length(miss) > 0) {
  warning('Table 1 rows without TBL label, shown as written: ', paste(miss, collapse = '; '),
          '\n  Add them to t1_labels in report_chart_data.R.', call. = FALSE)
  t1_labels <- c(t1_labels, setNames(miss, miss))
}
pol1 <- in_data(POLICIES, t1$policy)
t1 <- t1 %>%
  mutate(Metric = factor(t1_labels[Metric], unique(t1_labels[Metric]))) %>%
  arrange(Metric) %>%
  mutate(Metric = break2(as.character(Metric)))
write_fig('ecec-subsidies/tab01-summary', c(
  'title: "Table 1. Summary of results"',
  'data: data.csv',
  'stub: [Metric]',
  'header: [policy]',
  'value: value',
  'stub_header: "Measure"',
  order_yaml('column_order', pol1),
  'column_align: center',
  'stub_nowrap: true',
  # Numeric change rows: one decimal, '+' on gains
  'format:',
  '  rows:',
  sprintf('    %s: { decimals: 1, showPlus: true }',
          sq(in_data(break2(t1_labels[c('Change in Home- and Center-Based Enrollment (pp)', 'Change in Maternal Employment (pp)')]),
                     t1$Metric))),
  sprintf('column_labels: { %s }', paste(sprintf('"%s": \'%s\'', pol1, break2(pol1, min_chars = 1)), collapse = ', ')),
  'header_max_lines: 2',
  # 88 px a column, Income-Limited 108 ('Income-Limited' one header line)
  sprintf('column_width: { %s }', paste(sprintf('"%s": %d', pol1, if_else(pol1 == 'Income-Limited Subsidy', 108L, 88L)),
                                        collapse = ', ')),
  paste('notes:', sq(paste(
    sprintf('All values are for %d, in %d dollars, unless the row says otherwise.', SNAP_YEAR, DOLLAR_YEAR),
    'A negative budget effect increases the deficit.',
    "BA+ means a bachelor's degree or more. No BA means less than a bachelor's degree."))),
  # Recovery ratio defined in footnote a on its row, as published
  if (any(t1$Metric == break2(t1_labels[['Federal Tax Revenue Recovery Ratio']]))) c(
  sprintf('row_footnotes: { %s: a }', sq(break2(t1_labels[['Federal Tax Revenue Recovery Ratio']]))),
  paste('footnotes: { a:', sq(paste(
    'The federal tax revenue recovery ratio is the share of upfront federal costs (program costs net of the change in tax revenue from changes in maternal employment) that higher federal tax revenue from children\'s future earnings recovers.',
    'It does not include other possible federal savings, such as lower use of public assistance programs (for example, Medicaid and SNAP) or less involvement with the criminal justice system.',
    'It also does not include productivity gains beyond the children the policy directly affects, or effects on state and local spending and revenue.')), '}')),
  sprintf('source: "%s"', SRC)
), t1, 'table')

# Table 2 -- policy designs (text, from publication, TBL edit)
t2_all <- tribble(
  ~policy, ~dimension, ~value,
  'Universal Subsidy', 'Income targeting', 'More generous at low incomes, but all families qualify for some help',
  'Universal Subsidy', 'Cost control', 'None: subsidies grow with the cost of providing care',
  'Universal Subsidy', 'Eligible care', 'Formal paid arrangements',
  'Universal Subsidy', 'Delivery', 'Family-specific copay caps',
  'Income-Limited Subsidy', 'Income targeting', 'More generous at low incomes, and high-income families are not eligible',
  'Income-Limited Subsidy', 'Cost control', 'None: subsidies grow with the cost of providing care',
  'Income-Limited Subsidy', 'Eligible care', 'Formal paid arrangements',
  'Income-Limited Subsidy', 'Delivery', 'Family-specific copay caps',
  'Expanded Care Credit', 'Income targeting', 'More generous at low incomes',
  'Expanded Care Credit', 'Cost control', 'Eligible expenses capped at $8,000 per child',
  'Expanded Care Credit', 'Eligible care', 'All paid arrangements',
  'Expanded Care Credit', 'Delivery', 'Income tax credit',
  'Provider Tax Credit', 'Income targeting', 'None',
  'Provider Tax Credit', 'Cost control', 'None: subsidies grow with care worker wages',
  'Provider Tax Credit', 'Eligible care', 'Formal paid arrangements',
  'Provider Tax Credit', 'Delivery', 'Tax credit for providers',
  'Child Allowance', 'Income targeting', 'None, though $1,000 is a larger share of income for low-income families',
  'Child Allowance', 'Cost control', 'Not tied to spending on care',
  'Child Allowance', 'Eligible care', 'Not conditioned on use of care',
  'Child Allowance', 'Delivery', 'Cash transfer'
)
# Run's policies only; one w/o design text gets 'Not described' cells + warning
no_t2 <- setdiff(POLICIES, t2_all$policy)
if (length(no_t2) > 0) warning('Table 2 has no design text for: ', paste(no_t2, collapse = '; '),
                               ' -- cells read "Not described". Add rows to t2_all.', call. = FALSE)
t2 <- bind_rows(t2_all %>% filter(policy %in% POLICIES),
                expand_grid(policy = no_t2, dimension = unique(t2_all$dimension), value = 'Not described'))
write_fig('ecec-subsidies/tab02-policy-designs', c(
  'title: "Table 2. Comparison of policy designs"',
  'data: data.csv',
  'stub: [policy]',
  'header: [dimension]',
  'value: value',
  'stub_header: "Policy"',
  order_yaml('row_order', POLICIES),
  order_yaml('column_order', c('Income targeting', 'Cost control', 'Eligible care', 'Delivery')),
  'column_align: center',
  'column_wrap: true',
  'column_width: 150',
  'header_max_lines: 2',
  sprintf('source: "%s"', SRC)
), t2, 'table')

# Table 3 -- budget effect by decade: net, direct, tax effect ($B) and share of GDP
# (as published, every row). T3 holds GDP share of net only -- other rows' shares
# use same GDP (net / net share)
# Period labels from run's budget window (meta.csv)
PERIODS <- sprintf('%s, FY%d–%d', c('Budget window', 'Second decade', 'Third decade'), BW0 + c(0, 10, 20), BW0 + c(9, 19, 29))
t3 <- read_sheet('T3') %>%
  pivot_longer(-Scenario, names_to = 'col', values_to = 'v') %>%
  mutate(
    period = case_when(grepl('Budget Window', col) ~ PERIODS[1],
                       grepl('Second Decade', col) ~ PERIODS[2],
                       TRUE                        ~ PERIODS[3]),
    part   = case_when(grepl('^Net', col) ~ 'Net', grepl('^Direct', col) ~ 'Direct subsidy costs',
                       grepl('^Tax', col) ~ 'Effect on tax revenue', TRUE ~ 'gdp')
  ) %>%
  select(-col)
gdp <- t3 %>% filter(part == 'gdp') %>% select(Scenario, period, gdp = v)
t3  <- t3 %>% filter(part != 'gdp') %>%
  mutate(measure = 'Billions of dollars') %>%
  bind_rows(t3 %>% filter(part != 'gdp') %>% left_join(t3 %>% filter(part == 'Net') %>% left_join(gdp, by = c('Scenario', 'period')) %>%
                                transmute(Scenario, period, gdp_level = v / gdp), by = c('Scenario', 'period')) %>%
              transmute(Scenario, period, part, v = v / gdp_level, measure = 'Percentage of GDP')) %>%
  mutate(row = if_else(part == 'Net', 'Net budget effect', part)) %>%
  select(Scenario, row, period, measure, value = v)
# Row tree (stub_depth): policy heading (depth 0, empty cells), net budget
# effect (depth 1, parent), direct costs + tax effect under it (depth 2)
t3_rows <- c('Net budget effect', 'Direct subsidy costs', 'Effect on tax revenue')
t3 <- bind_rows(
  t3 %>% distinct(Scenario, period, measure) %>% mutate(row = Scenario, value = NA_real_, depth = 0L, role = 'heading'),
  t3 %>% mutate(depth = if_else(row == 'Net budget effect', 1L, 2L), role = '')
) %>%
  mutate(o1 = match(Scenario, POLICIES), o2 = if_else(role == 'heading', 0L, match(row, t3_rows))) %>%
  arrange(o1, o2) %>%
  select(Scenario, row, depth, role, period, measure, value)
write_fig('ecec-subsidies/tab03-budget-costs', c(
  'title: "Table 3. Estimated budget effects by decade"',
  'subtitle: "Net budget effect, with direct subsidy costs and the effect on tax revenue, in billions of nominal dollars and as a percentage of GDP"',
  'data: data.csv',
  'stub: [Scenario, row]',
  'stub_depth: depth',
  'stub_role: role',
  'header: [period, measure]',
  'value: value',
  'stub_header: "Policy"',
  'column_align: center',
  'header_max_lines: 2',
  'format:',
  '  default: { type: currency, decimals: 0, prefix: "$", thousands: true }',
  '  columns:',
  '    "Percentage of GDP": { type: percent, decimals: 2, prefix: "" }',
  'notes: "A negative value increases the deficit."',
  sprintf('source: "%s"', SRC)
), t3, 'table')

# Table 4 -- fiscal NPV at 3%; dollar columns '$91' (billions, as subtitle says),
# wide columns so headers take at most two lines
t4 <- read_sheet('T4') %>%
  pivot_longer(-Scenario, names_to = 'measure', values_to = 'value')
write_fig('ecec-subsidies/tab04-fiscal-npv', c(
  'title: "Table 4. Fiscal net present value at a 3% discount rate"',
  'subtitle: "Upfront net cost and long-run returns in billions of dollars, and the federal tax revenue recovery ratio"',
  'data: data.csv',
  'stub: [Scenario]',
  'header: [measure]',
  'value: value',
  'stub_header: "Policy"',
  order_yaml('row_order', in_data(POLICIES, t4$Scenario)),
  'column_labels: { "Upfront Net Cost ($B)": "Upfront net cost", "Long-Run Returns ($B)": "Long-run returns", "Fiscal Recovery Ratio": "Federal tax revenue recovery ratio" }',
  'column_align: center',
  'column_width: 170',
  'header_max_lines: 2',
  'format:',
  '  default: { decimals: 0 }',
  '  columns:',
  '    "Upfront Net Cost ($B)": { prefix: "$" }',
  '    "Long-Run Returns ($B)": { prefix: "$" }',
  '    "Fiscal Recovery Ratio": { type: percent, decimals: 1 }',
  'notes: "Upfront net cost is the net present value of net federal spending on the policy. Long-run returns are the net present value of lifetime federal tax revenue from higher child earnings."',
  sprintf('source: "%s"', SRC)
), t4, 'table')

# Table A1 -- Expanded Care Credit parameters (text, from publication). Current-law
# 50% threshold corrected: publication says $15,000 / $30,000 (single/joint),
# law (IRC 21(a)(2) as amended by OBBBA), tax shells' credit_params use $15,000 for all filers
ta1 <- tribble(
  ~parameter, ~law, ~value,
  'Maximum credit rate', 'Current law (post-OBBBA)', '50%',
  'Maximum credit rate', 'Expanded Care Credit', '50%',
  'AGI limit for the 50% rate', 'Current law (post-OBBBA)', '$15,000 (all filers)',
  'AGI limit for the 50% rate', 'Expanded Care Credit', '$125,000',
  'Expense cap', 'Current law (post-OBBBA)', '$3,000 for one child, $6,000 for two or more',
  'Expense cap', 'Expanded Care Credit', '$8,000 per child',
  'Refundability', 'Current law (post-OBBBA)', 'Nonrefundable',
  'Refundability', 'Expanded Care Credit', 'Fully refundable',
  'Minimum credit rate', 'Current law (post-OBBBA)', '20% (never phases out fully)',
  'Minimum credit rate', 'Expanded Care Credit', '0% (phases out starting at $400,000)',
  'Inflation indexing', 'Current law (post-OBBBA)', 'No',
  'Inflation indexing', 'Expanded Care Credit', 'Yes'
)
# Fixed text vs scenario configs -- warns where a policy file no longer holds
# value text states (whitespace ignored). Report runscript: arpa_cdctc ->
# config/cdctc/arpa.R, child_ubi_1k -> config/policy_tax/child_ubi_1k.R
check_config_text <- function(path, patterns, what) {
  if (!file.exists(path)) {
    warning(what, ': ', path, ' not found -- text not checked.', call. = FALSE)
    return(invisible())
  }
  src  <- gsub('\\s+', '', paste(readLines(path, warn = FALSE), collapse = ''))
  miss <- patterns[!vapply(gsub('\\s+', '', patterns), grepl, logical(1), x = src, fixed = TRUE)]
  if (length(miss) > 0) warning(what, ' may not match ', path, ' -- not found: ',
                                paste(miss, collapse = '; '), call. = FALSE)
}
check_config_text('config/cdctc/arpa.R',
                  c('round(8000 *', 'round(125000 *', 'round(400000 *', 'young_rate1 <- set(0.20)',
                    'young_rate2 <- set(0.30)', 'refundable <- set(1)', 'params$inflation_2026'),
                  'Table 2 / Table A1 Expanded Care Credit text')
check_config_text('config/policy_tax/child_ubi_1k.R', 'credit_per_child_2026 <- 1000',
                  'Table 2 Child Allowance text ($1,000)')
if (!'Expanded Care Credit' %in% POLICIES) {
  cat('   tabA1-care-credit skipped: no Expanded Care Credit in run\n')
} else write_fig('ecec-subsidies/tabA1-care-credit', c(
  'title: "Table A1. Expanded Care Credit compared with current law"',
  order_yaml('column_order', c('Current law (post-OBBBA)', 'Expanded Care Credit')),
  'data: data.csv',
  'stub: [parameter]',
  'header: [law]',
  'value: value',
  'stub_header: "Parameter"',
  'column_align: center',
  'notes: "Current law is the Child and Dependent Care Tax Credit as amended by the One Big Beautiful Bill Act (OBBBA, Public Law 119-21)."',
  sprintf('source: "%s"', SRC)
), ta1, 'table')


# ---- Publication 1477: appendix table ----------------------------------------

# Table A1 -- test-score studies. Design, treatment, comparison, age, sample
# years: same wording as Appendix Table 1 of January 2027 methods draft
# (Tennessee spelled out); estimates read from
# resources/late_study_estimates.csv (same file LATE matrix script reads),
# rows in same order. Table notes a-f on study rows (row_footnotes) = draft's
# footnotes 11-16
studies <- tribble(
  ~study, ~fn, ~design, ~treatment, ~comparison, ~age, ~years,
  'Kline and Walters (2016)', '', 'Randomized offer, structural model', 'Head Start', 'Non-center care', '3–4 years', '2002–03 entry',
  'Kline and Walters (2016)', '', 'Randomized offer, structural model', 'Head Start', 'Other center', '3–4 years', '2002–03 entry',
  'Feller et al. (2016)', 'a', 'Randomized offer, principal stratification', 'Head Start', 'Non-center care', '3–4 years', '2002–03 entry',
  'Feller et al. (2016)', 'a', 'Randomized offer, principal stratification', 'Head Start', 'Other center', '3–4 years', '2002–03 entry',
  'Cascio (2023)', 'b', 'DD/IV (age eligibility)', 'Universal pre-K', 'Mix', '4 years', 'Born 2001',
  'Cascio (2023)', 'b', 'DD/IV (age eligibility)', 'Targeted pre-K', 'Mix', '4 years', 'Born 2001',
  'Watts et al. (2019)', 'c', 'Randomized offer', 'Targeted pre-K (Tennessee)', 'Mix', '4 years', '2009–11 entry',
  'Humphries et al. (2024)', '', 'Randomized offer', 'Universal pre-K (New Haven)', 'Mix', '3–4 years', '2003–2022 lotteries',
  'Herbst (2013)', 'd', 'IV (season)', 'Center care', 'Parental care', '9 and 24 months', 'Born 2001',
  'Herbst (2013)', 'd', 'IV (season)', 'Non-relative care', 'Parental care', '9 and 24 months', 'Born 2001',
  'Herbst (2013)', 'd', 'IV (season)', 'Relative care', 'Parental care', '9 and 24 months', 'Born 2001',
  'Bernal and Keane (2011)', 'e', 'IV (welfare rules)', 'Formal care', 'Maternal care', 'Birth to test', 'Born by 2000, most before 1990',
  'Bernal and Keane (2011)', 'e', 'IV (welfare rules)', 'Non-relative care', 'Maternal care', 'Birth to test', 'Born by 2000, most before 1990',
  'Bernal and Keane (2011)', 'e', 'IV (welfare rules)', 'Relative care', 'Maternal care', 'Birth to test', 'Born by 2000, most before 1990',
  'Herbst (2026)', 'f', 'Randomized offer (IV)', '12 more months of center care', 'Mix', '0–36 months', 'Recruited in 1990'
)
est_path <- 'resources/late_study_estimates.csv'
est <- read_csv(est_path, show_col_types = FALSE)
if (nrow(est) != nrow(studies)) {
  stop(est_path, ' has ', nrow(est), ' rows, table has ', nrow(studies),
       ' -- update study rows in report_chart_data.R to match.')
}
studies <- studies %>% mutate(row = sprintf('r%02d', row_number()))
fn_rows <- studies %>% filter(fn != '')
ta <- studies %>%
  mutate(est = as.character(est$est)) %>%
  select(-fn) %>%
  pivot_longer(c(design, treatment, comparison, age, years, est), names_to = 'col', values_to = 'value')
write_fig('ecec-model/tabA1-test-score-studies', c(
  'title: "Appendix Table 1. Estimated effects of childcare on early test scores"',
  'data: data.csv',
  'stub: [row]',
  'header: [col]',
  'value: value',
  sprintf('row_footnotes: { %s }', paste(sprintf('%s: "%s"', fn_rows$row, fn_rows$fn), collapse = ', ')),
  sprintf('row_labels: { %s }', paste(sprintf('%s: "%s"', studies$row, studies$study), collapse = ', ')),
  'stub_header: "Study"',
  order_yaml('column_order', c('design', 'treatment', 'comparison', 'age', 'years', 'est')),
  'column_labels: { design: "Design", treatment: "Treatment", comparison: "Comparison", age: "Age", years: "Sample years", est: "Estimate" }',
  'column_align: center',
  'format: { default: { decimals: 3 } }',
  paste0('notes: "IV means instrumental variables and DD/IV means difference-in-differences instrumental variables. ',
         'A comparison of Mix means the study compares the program with the mix of care that children would otherwise use."'),
  paste0('footnotes: { ',
    '"a": "The estimates are posterior medians (Table 9). The standard errors approximate posterior standard deviations. The width of each 95 percent credible interval divided by 3.92 gives 0.038 and 0.069, which we round to 0.040 and 0.070.", ',
    '"b": "The estimates are pooled DD/IV estimates from Table 2, column 4. The substitution shares come from Table 6, Panel C, which covers low-income children. Cascio\'s cost-benefit analysis uses −0.082 (standard error 0.450), the estimate for low-income children in targeted programs (Table 3). Using it instead would change our pooled effect for children ages 3 and 4 who would otherwise be in non-center care by less than 0.001 standard deviations.", ',
    '"c": "Watts et al. (2019) reanalyze the Tennessee trial in Lipsey et al. (2018), who report 0.236 for assignment and 0.395 for participation. Later estimates in Watts et al. are near zero or negative.", ',
    '"d": "The estimates come from Table 10, column 3, Panel B, whose care groups do not overlap. We divide the log-score coefficients and standard errors by 0.29, an approximate divisor. Herbst reports that the baseline estimate, an 8.4 percent lower score, corresponds to about 0.29 standard deviations. The paper calls the arrangement-specific estimates suggestive.", ',
    '"e": "The estimates are the limited-information maximum likelihood (LIML) estimates in Table 13, column 5. We multiply the effects of each quarter of cumulative care on log scores by 4 and divide by 0.1861, the standard deviation of the log score (Table 4). Bernal and Keane impute care in years 4 and 5.", ',
    '"f": "Table 4 of the 2024 working paper (Herbst 2024) reports about 0.025 standard deviations per month of center care. We multiply the estimate and its standard error by 12, a linear extrapolation. The paper reports the standard error in Peabody Picture Vocabulary Test points (0.1861 per month), and we convert it to standard deviations with the same ratio as the estimate. Because the offer was for a program that provided several services, attributing the effect of the program to center care requires the IV exclusion restriction. The effect fades by 48 months." }'),
  'source: "The Budget Lab review of the literature."'
), ta, 'table')

if (!is.na(ENGINE)) render_specs()

cat('Done\n')
