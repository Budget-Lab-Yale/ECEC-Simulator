#------------------------------------------------------------------------------
# make_late_matrices.R
#
# Rebuilds test-score treatment-effect matrices 3d reads for child earnings
# (resources/late_matrix_0-3yr.csv, late_matrix_3-4yr.csv; 7 x 7, row = care
# option child moves from, column = option moved to, SD of test scores).
# Method from The Budget Lab's published ECEC report (2026), "Projecting
# Test Score Effects", steps 1-3:
#
#   1. Sub-LATEs by counterfactual care. LATE_c = sum_d s_dc LATE_dc,
#      d in {h, o, p}. Under 3: IVW of LATE_hc, LATE_oc from studies that
#      decompose by alternative care (rows = each arrangement vs parental,
#      differenced: LATE_hc = LATE_pc - LATE_ph). LATE_pc = IVW over direct
#      center-vs-parental estimates and LATE_pc implied by each remaining
#      study, (LATE_c - s_h LATE_hc - s_o LATE_oc) / s_p. SEs of implied
#      values by parametric bootstrap (10,000 normal draws, complier shares
#      drawn multinomial, size chosen so mean share SE matches reported SEs).
#      Ages 3-4: same, with other-center (cc) and non-center (nc) compliers
#      -- LATE_cc taken as given (IVW), LATE_nc = IVW of direct, implied
#      values, used as LATE_p,uc.
#   2. Additivity: LATE_xy = LATE_py - LATE_px -- skew-symmetric matrix.
#   3. Quality by price: bottom row (parent -> x) scaled by quality index
#      from 2019 NSECE (mean of five min-max normalized items: curriculum,
#      BA, staff per child, 1 - staff departure rate (centers only), meals).
#      LATE_p,x = (q_x / q_ref) LATE_p,ref. Under 3 centers:
#      adjusted values average to unadjusted LATE. Home-Based (one option since
#      Paid/Unpaid merge, 2026-12-17): LATE_ph, not adjusted. Ages 3-4 centers:
#      LATE_p,uc = LATE_nc, high/low scaled from it. Other care not adjusted.
#      Ages 3-4 home-based, other: under-3 values (report: no 3-4 studies).
#
# Inputs:
#   resources/late_study_estimates.csv -- one row per study estimate
#     (age_group u3 | 34; arm: under 3 c/h/o = center / non-relative /
#     relative care vs parental -- h stands in for Home-Based, o for Other.
#     Approximate: Herbst non-relative includes nannies, model puts them in
#     Other, w/ organizational care. Herbst (2013) rows all from Table 10 Panel B, mutually exclusive categories -- Panel A
#     "informal" overlaps Panel B non-relative. Cascio TPK: pooled Table 2
#     col 4, same as UPK -- Cascio's -0.082 (0.450) moves LATE_nc 0.2746 ->
#     0.2749. Ages 3-4 nc/cc = sub-LATE from non-center / other-center
#     compliers, mix = pooled LATE over all compliers; est, se in SD; source)
#   resources/late_complier_shares.csv -- complier moves for mix rows
#     (origin p/h/o under 3, nc/cc ages 3-4; move = control minus treatment
#     share in origin; move_se; source)
#   2019 NSECE workforce, center, home-based files (quality index), or
#   cached index (--quality-csv).
#
# Outputs (--out-dir, default local/late_matrices/):
#   late_matrix_0-3yr.csv, late_matrix_3-4yr.csv, late_quality_index.csv,
#   late_steps.csv (every intermediate sub-LATE, SE), plus comparison with
#   resources/ matrices printed to console. --write also overwrites
#   resources/late_matrix_*.csv. Current resources/ matrices: this script,
#   Dec 15 2026 inputs, 2019 NSECE quality index (replaced Dec 2025
#   published matrices -- ages 3-4 parent -> center 0.30-0.33 -> 0.22-0.27).
#   Rebuilt Dec 17 2026 w/ Home-Based merged: Home-Based = LATE_ph,
#   mean of old Paid/Unpaid Home-Based values, other cells unchanged.
#
# Usage (repo root):
#   Rscript src/misc/make_late_matrices.R [--nsece-root <dir>]
#     [--quality-csv <file>] [--out-dir <dir>] [--write]
#   --nsece-root: folder w/ 37941-000[567]-Data.tsv (default
#     <roots$input><dependencies$NSECE>/2019 from config/default_paths.yaml
#     -- Bouchet)
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(data.table)
  library(yaml)
})

CARE_OPTIONS <- c(
  'High-Priced Center-Based', 'Low-Priced Center-Based', 'Unpaid Center-Based',
  'Home-Based', 'Other Paid', 'Other Unpaid', 'Parent Only'
)
QUALITY_ITEMS <- c('curriculum', 'ba', 'staff_per_child', 'stay', 'meals')
N_BOOT        <- 10000
BOOT_SEED     <- 1477



parse_args <- function(args) {

  #----------------------------------------------------------------------------
  # Parses command-line flags.
  #
  # Params:
  #   - args (chr): commandArgs(trailingOnly = TRUE)
  #
  # Returns: (list) nsece_root, quality_csv, out_dir, write
  #----------------------------------------------------------------------------

  get_flag <- function(name, default = NULL) {
    i <- which(args == name)
    if (length(i) == 0) return(default)
    if (i == length(args)) stop('Flag ', name, ' needs a value.')
    args[i + 1]
  }

  paths <- read_yaml('config/default_paths.yaml')
  list(
    nsece_root  = get_flag('--nsece-root',
                           file.path(paste0(paths$roots$input, paths$dependencies$NSECE), '2019')),
    quality_csv = get_flag('--quality-csv'),
    out_dir     = get_flag('--out-dir', 'local/late_matrices'),
    write       = '--write' %in% args
  )
}



ivw <- function(est, se) {

  #----------------------------------------------------------------------------
  # Inverse-variance weighted mean.
  #
  # Params:
  #   - est (dbl): estimates
  #   - se (dbl): standard errors
  #
  # Returns: (dbl) c(est, se)
  #----------------------------------------------------------------------------

  w <- 1 / se^2
  c(est = sum(w * est) / sum(w), se = sqrt(1 / sum(w)))
}



draw_shares <- function(move, move_se, n_draws) {

  #----------------------------------------------------------------------------
  # Complier shares, point value and multinomial draws. Shares = move /
  # sum(move). Multinomial size n set so mean binomial SE sqrt(s(1-s)/n)
  # equals mean reported share SE (move_se / sum(move)) -- report footnote.
  #
  # Params:
  #   - move (dbl): named, complier moves out of each origin (> 0)
  #   - move_se (dbl): SEs of moves
  #   - n_draws (int): number of draws
  #
  # Returns: (list) s = point shares, draws = n_draws x origins matrix
  #----------------------------------------------------------------------------

  if (any(move <= 0)) stop('Complier moves must be positive: ', paste(names(move), move, collapse = ', '))
  s        <- move / sum(move)
  target   <- mean(move_se / sum(move))
  gap      <- function(n) mean(sqrt(s * (1 - s) / n)) - target
  n        <- max(1, round(uniroot(gap, c(1e-3, 1e8))$root))
  draws    <- t(rmultinom(n_draws, n, s)) / n
  colnames(draws) <- names(s)
  list(s = s, n = n, draws = draws)
}



implied_late <- function(row, shares, given, target_origin, n_draws) {

  #----------------------------------------------------------------------------
  # Sub-LATE for target origin implied by a pooled (mix) LATE, other
  # origins' sub-LATEs taken as given:
  #   LATE_target = (LATE_mix - sum_{d != target} s_d LATE_d) / s_target
  # SE by parametric bootstrap: LATE_mix, given sub-LATEs ~ normal, shares ~
  # multinomial (draw_shares()). Draws w/ s_target = 0 dropped.
  #
  # Params:
  #   - row (df): one mix row (est, se)
  #   - shares (df): complier moves for row's study (origin, move, move_se)
  #   - given (list): named c(est, se) per non-target origin
  #   - target_origin (chr): origin solved for
  #   - n_draws (int): bootstrap draws
  #
  # Returns: (dbl) c(est, se)
  #----------------------------------------------------------------------------

  move    <- setNames(shares$move, shares$origin)
  sh      <- draw_shares(move, setNames(shares$move_se, shares$origin), n_draws)
  others  <- setdiff(names(move), target_origin)
  missing <- setdiff(others, names(given))
  if (length(missing) > 0) stop('No given sub-LATE for origin(s) ', paste(missing, collapse = ', '))

  # Point value from point inputs
  point <- (row$est - sum(sh$s[others] * sapply(given[others], `[`, 'est'))) / sh$s[target_origin]

  # Bootstrap
  mix_b  <- rnorm(n_draws, row$est, row$se)
  num_b  <- mix_b
  for (d in others) num_b <- num_b - sh$draws[, d] * rnorm(n_draws, given[[d]]['est'], given[[d]]['se'])
  den_b  <- sh$draws[, target_origin]
  keep   <- den_b > 0
  c(est = unname(point), se = sd(num_b[keep] / den_b[keep]))
}



pool_sub_lates <- function(est, shares, age_group, n_draws) {

  #----------------------------------------------------------------------------
  # Step 1 for one age group.
  #   Under 3: LATE_hc = IVW_s (c_s - h_s), LATE_oc = IVW_s (c_s - o_s),
  #     SE sqrt(se_c^2 + se_x^2) -- zero covariance between a study's c, x
  #     estimates assumed (neither study reports it; same regression, so
  #     true covariance likely positive, SE of difference overstated). At
  #     correlation 0.5: LATE_hc unchanged, LATE_oc 0.164 -> 0.145 (Dec 2026
  #     inputs). LATE_pc = IVW of direct c rows + implied (target p, given
  #     h = LATE_hc, o = LATE_oc).
  #   Ages 3-4: LATE_cc = IVW of cc rows; LATE_nc = IVW of direct nc rows +
  #     implied (target nc, given cc).
  #
  # Params:
  #   - est (df): study estimates for age group
  #   - shares (df): complier moves
  #   - age_group (chr): 'u3' | '34'
  #   - n_draws (int): bootstrap draws
  #
  # Returns: (list) named c(est, se) per sub-LATE, plus steps (df) of inputs
  #----------------------------------------------------------------------------

  steps <- list()
  add   <- function(name, study, v) steps[[length(steps) + 1]] <<- data.frame(
    age_group = age_group, quantity = name, study = study, est = v[['est']], se = v[['se']])

  mix <- est %>% filter(arm == 'mix')

  if (age_group == 'u3') {

    decomp <- est %>% filter(arm %in% c('c', 'h', 'o'))
    diffs  <- lapply(c(h = 'h', o = 'o'), function(x) {
      d <- decomp %>% filter(arm %in% c('c', x)) %>% group_by(study) %>%
        summarise(est = est[arm == 'c'] - est[arm == x],
                  se  = sqrt(se[arm == 'c']^2 + se[arm == x]^2), .groups = 'drop')
      for (i in seq_len(nrow(d))) add(paste0('LATE_', x, 'c'), d$study[i], c(est = d$est[i], se = d$se[i]))
      ivw(d$est, d$se)
    })
    add('LATE_hc', 'pooled', diffs$h)
    add('LATE_oc', 'pooled', diffs$o)

    # LATE_pc: direct rows, implied rows
    direct <- decomp %>% filter(arm == 'c')
    vals   <- lapply(seq_len(nrow(direct)), function(i) c(est = direct$est[i], se = direct$se[i]))
    labs   <- direct$study
    for (i in seq_len(nrow(mix))) {
      v <- implied_late(mix[i, ], shares %>% filter(study == mix$study[i]),
                        list(h = diffs$h, o = diffs$o), 'p', n_draws)
      vals <- c(vals, list(v)); labs <- c(labs, mix$study[i])
    }
    for (i in seq_along(vals)) add('LATE_pc', labs[i], vals[[i]])
    pc <- ivw(sapply(vals, `[`, 'est'), sapply(vals, `[`, 'se'))
    add('LATE_pc', 'pooled', pc)

    out <- list(pc = pc, ph = pc - c(diffs$h['est'], 0), po = pc - c(diffs$o['est'], 0))
    out$ph['se'] <- NA; out$po['se'] <- NA

  } else {

    cc_rows <- est %>% filter(arm == 'cc')
    cc      <- ivw(cc_rows$est, cc_rows$se)
    for (i in seq_len(nrow(cc_rows))) add('LATE_cc', cc_rows$study[i], c(est = cc_rows$est[i], se = cc_rows$se[i]))
    add('LATE_cc', 'pooled', cc)

    direct <- est %>% filter(arm == 'nc')
    vals   <- lapply(seq_len(nrow(direct)), function(i) c(est = direct$est[i], se = direct$se[i]))
    labs   <- direct$study
    for (i in seq_len(nrow(mix))) {
      v <- implied_late(mix[i, ], shares %>% filter(study == mix$study[i]), list(cc = cc), 'nc', n_draws)
      vals <- c(vals, list(v)); labs <- c(labs, mix$study[i])
    }
    for (i in seq_along(vals)) add('LATE_nc', labs[i], vals[[i]])
    nc <- ivw(sapply(vals, `[`, 'est'), sapply(vals, `[`, 'se'))
    add('LATE_nc', 'pooled', nc)

    out <- list(cc = cc, nc = nc)
  }

  out$steps <- bind_rows(steps)
  out
}



read_tsv_cols <- function(path, cols) {

  #----------------------------------------------------------------------------
  # Reads selected columns of an NSECE tab-delimited file as numeric.
  #
  # Params:
  #   - path (chr): file
  #   - cols (chr): columns
  #
  # Returns: (data.table)
  #----------------------------------------------------------------------------

  if (!file.exists(path)) stop('NSECE file not found: ', path, ' -- pass --nsece-root or --quality-csv.')
  fread(path, select = cols, colClasses = 'character')[, lapply(.SD, as.numeric)]
}



build_quality_index <- function(nsece_root) {

  #----------------------------------------------------------------------------
  # Quality index by age group, care option from 2019 NSECE.
  # Items (1 = higher quality; negative codes -> NA):
  #   curriculum -- uses curriculum (WF9_WORK_CRCLM, HB9_WORK_CRCLM = 1)
  #   ba -- BA or more (WF9_CHAR_EDUC 7-8, HB9_CAREER_EDUC 6-7)
  #   staff_per_child -- classroom staff / children (WF9_CL1_NUM_STAFF /
  #     WF9_CL5_NUM_CHCLASS); home: (1 + helpers HB9_H2_NUMHELP, valid
  #     skip -> 0) / HB9_ENRL_TOTAL
  #   stay -- 1 - center staff departure rate (CB9_STAFF_DEPART_0TO5);
  #     home-based: not asked, NA
  #   meals -- serves meals (CB9_D17_PROVIDE_FOOD_2_R, HB9_G_FOOD_MEALS = 1)
  # Each item min-max normalized over pooled records (centers + home);
  # index = mean of non-missing normalized items per record.
  # Centers: one record per workforce respondent (classroom), joined to
  #   center. Age group from classroom (WF9_CLASSRM_UNDER3, _3TO5; may be
  #   both). Price = center weekly rate / 40 for classroom ages (under 3:
  #   mean of INF, 2YR rates; 3-4: 3YR, 4YR); rate flag -8 = free (Unpaid);
  #   rate < 0 or > $2,000 missing. High/Low at weighted median of paying
  #   classrooms' prices by age group (as 1a).
  # Home: listed providers (HB9_METH_SAMPLE_SOURCE = 1) -> Home-Based (paid,
  #   unpaid merged); unlisted -> Other Paid/Unpaid by HB9_PRGM_PAID. Age group
  #   from HB9_REGSERVE_0TO3YRS, _3TO5YRS.
  # Group quality = weighted mean index (WF9_METH_WEIGHT, HB9_METH_WEIGHT).
  #
  # Params:
  #   - nsece_root (chr): folder w/ 2019 data files
  #
  # Returns: (df) age_group, care_option, quality, n (unweighted records)
  #----------------------------------------------------------------------------

  pos <- function(x) if_else(x >= 0, x, NA_real_)

  wf <- read_tsv_cols(file.path(nsece_root, '37941-0005-Data.tsv'), c(
    'CB9_METH_CASEID', 'WF9_METH_WEIGHT', 'WF9_WORK_CRCLM', 'WF9_CHAR_EDUC', 'WF9_CL1_NUM_STAFF',
    'WF9_CL5_NUM_CHCLASS', 'WF9_CLASSRM_UNDER3', 'WF9_CLASSRM_3TO5'))
  rate_ages <- c('INF', '2YR', '3YR', '4YR')
  cb <- read_tsv_cols(file.path(nsece_root, '37941-0006-Data.tsv'), c(
    'CB9_METH_CASEID', 'CB9_STAFF_DEPART_0TO5', 'CB9_D17_PROVIDE_FOOD_2_R',
    paste0('CB9_B1_3A_AGERATE_', rate_ages, '_R'), paste0('CB9_STDRATE_WKLY_', rate_ages)))
  hb <- read_tsv_cols(file.path(nsece_root, '37941-0007-Data.tsv'), c(
    'HB9_METH_WEIGHT', 'HB9_WORK_CRCLM', 'HB9_CAREER_EDUC', 'HB9_H2_NUMHELP', 'HB9_ENRL_TOTAL',
    'HB9_G_FOOD_MEALS', 'HB9_METH_SAMPLE_SOURCE', 'HB9_PRGM_PAID', 'HB9_REGSERVE_0TO3YRS',
    'HB9_REGSERVE_3TO5YRS'))

  # Center hourly price by age; NA = missing, 0 = free
  for (a in rate_ages) {
    flag <- cb[[paste0('CB9_B1_3A_AGERATE_', a, '_R')]]
    rate <- cb[[paste0('CB9_STDRATE_WKLY_', a)]]
    cb[[paste0('price_', a)]] <- case_when(
      flag == -8                   ~ 0,
      rate < 0 | rate > 2000       ~ NA_real_,
      TRUE                         ~ rate / 40
    )
  }

  centers <- wf %>%
    filter(WF9_METH_WEIGHT > 0) %>%
    inner_join(cb, by = 'CB9_METH_CASEID') %>%
    transmute(
      weight          = WF9_METH_WEIGHT,
      under3          = WF9_CLASSRM_UNDER3 %in% 1,
      age34           = WF9_CLASSRM_3TO5 %in% 1,
      curriculum      = case_when(WF9_WORK_CRCLM == 1 ~ 1, WF9_WORK_CRCLM > 1 ~ 0),
      ba              = if_else(pos(WF9_CHAR_EDUC) %in% 7:8, 1, if_else(is.na(pos(WF9_CHAR_EDUC)), NA_real_, 0)),
      staff_per_child = if_else(pos(WF9_CL5_NUM_CHCLASS) > 0, pos(WF9_CL1_NUM_STAFF) / WF9_CL5_NUM_CHCLASS, NA_real_),
      stay            = 1 - pos(CB9_STAFF_DEPART_0TO5),
      meals           = case_when(CB9_D17_PROVIDE_FOOD_2_R == 1 ~ 1, CB9_D17_PROVIDE_FOOD_2_R == 0 ~ 0),
      price_u3        = rowMeans(cbind(price_INF, price_2YR), na.rm = TRUE),
      price_34        = rowMeans(cbind(price_3YR, price_4YR), na.rm = TRUE)
    ) %>%
    mutate(across(c(price_u3, price_34), ~ if_else(is.nan(.x), NA_real_, .x)))

  centers <- bind_rows(
    centers %>% filter(under3) %>% mutate(age_group = 'u3', price = price_u3),
    centers %>% filter(age34)  %>% mutate(age_group = '34', price = price_34)
  ) %>%
    filter(!is.na(price)) %>%
    group_by(age_group) %>%
    mutate(median = Hmisc::wtd.quantile(price[price > 0], weight[price > 0], probs = 0.5)) %>%
    ungroup() %>%
    mutate(care_option = case_when(
      price == 0      ~ 'Unpaid Center-Based',
      price < median  ~ 'Low-Priced Center-Based',
      TRUE            ~ 'High-Priced Center-Based'
    ))

  homes <- hb %>%
    filter(HB9_METH_WEIGHT > 0, HB9_PRGM_PAID %in% 0:1) %>%
    transmute(
      weight          = HB9_METH_WEIGHT,
      under3          = HB9_REGSERVE_0TO3YRS %in% 1,
      age34           = HB9_REGSERVE_3TO5YRS %in% 1,
      curriculum      = case_when(HB9_WORK_CRCLM == 1 ~ 1, HB9_WORK_CRCLM == 2 ~ 0),
      ba              = if_else(pos(HB9_CAREER_EDUC) %in% 6:7, 1, if_else(is.na(pos(HB9_CAREER_EDUC)), NA_real_, 0)),
      staff_per_child = if_else(pos(HB9_ENRL_TOTAL) > 0,
                                (1 + if_else(HB9_H2_NUMHELP == -2, 0, pos(HB9_H2_NUMHELP))) / HB9_ENRL_TOTAL,
                                NA_real_),
      stay            = NA_real_,
      meals           = case_when(HB9_G_FOOD_MEALS == 1 ~ 1, HB9_G_FOOD_MEALS == 2 ~ 0),
      care_option     = case_when(
        HB9_METH_SAMPLE_SOURCE == 1                      ~ 'Home-Based',
        HB9_PRGM_PAID == 1                               ~ 'Other Paid',
        TRUE                                             ~ 'Other Unpaid'
      )
    )
  homes <- bind_rows(
    homes %>% filter(under3) %>% mutate(age_group = 'u3'),
    homes %>% filter(age34)  %>% mutate(age_group = '34')
  )

  # Normalize over pooled records, average items
  records <- bind_rows(centers, homes)
  for (v in QUALITY_ITEMS) {
    x <- records[[v]]
    records[[v]] <- (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
  }
  records$index <- rowMeans(as.matrix(records[QUALITY_ITEMS]), na.rm = TRUE)

  records %>%
    filter(!is.nan(index)) %>%
    group_by(age_group, care_option) %>%
    summarise(quality = weighted.mean(index, weight), n = n(), .groups = 'drop') %>%
    as.data.frame()
}



bottom_row <- function(sub, q, age_group, u3_row = NULL) {

  #----------------------------------------------------------------------------
  # Step 3: parent -> x row of 7 x 7 matrix.
  #   Under 3: centers q-scaled, mean = LATE_pc; Home-Based = LATE_ph, other
  #     = LATE_po (not adjusted).
  #   Ages 3-4: LATE_p,uc = LATE_nc, high/low = (q_x / q_uc) LATE_nc; home,
  #     other copied from under-3 row.
  #
  # Params:
  #   - sub (list): output of pool_sub_lates()
  #   - q (df): quality index (age_group, care_option, quality)
  #   - age_group (chr): 'u3' | '34'
  #   - u3_row (dbl): under-3 bottom row (ages 3-4 only)
  #
  # Returns: (dbl) named by CARE_OPTIONS
  #----------------------------------------------------------------------------

  qa <- setNames(q$quality[q$age_group == age_group], q$care_option[q$age_group == age_group])
  centers <- CARE_OPTIONS[1:3]
  homes   <- 'Home-Based'
  if (any(is.na(qa[centers]))) stop('Quality index missing for a center group, age group ', age_group)

  row <- setNames(rep(NA_real_, length(CARE_OPTIONS)), CARE_OPTIONS)
  row['Parent Only'] <- 0

  if (age_group == 'u3') {
    r <- qa[centers] / qa['Unpaid Center-Based']
    row[centers] <- sub$pc['est'] * r / mean(r)
    row[homes]   <- sub$ph['est']
    row[c('Other Paid', 'Other Unpaid')] <- sub$po['est']
  } else {
    row[centers] <- sub$nc['est'] * qa[centers] / qa['Unpaid Center-Based']
    row[c(homes, 'Other Paid', 'Other Unpaid')] <- u3_row[c(homes, 'Other Paid', 'Other Unpaid')]
  }
  row
}



fill_matrix <- function(row) {

  #----------------------------------------------------------------------------
  # Step 2 (additivity): cell (from x, to y) = LATE_py - LATE_px.
  #
  # Params:
  #   - row (dbl): parent -> x row, named by CARE_OPTIONS
  #
  # Returns: (df) from + one column per option, 3d's layout
  #----------------------------------------------------------------------------

  m <- outer(row, row, function(from, to) to - from)
  data.frame(from = CARE_OPTIONS, m[CARE_OPTIONS, CARE_OPTIONS], check.names = FALSE)
}



compare_matrices <- function(new, path) {

  #----------------------------------------------------------------------------
  # Prints parent -> x rows of new, existing matrix, max abs cell gap.
  #
  # Params:
  #   - new (df): rebuilt matrix
  #   - path (chr): existing matrix csv
  #
  # Returns: (dbl) max abs gap, invisibly
  #----------------------------------------------------------------------------

  # Options in both (existing matrix may predate Home-Based merge)
  old <- fread(path) %>% as.data.frame()
  opt <- intersect(CARE_OPTIONS, old$from)
  a   <- as.matrix(new[match(opt, new$from), opt]); b <- as.matrix(old[match(opt, old$from), opt])
  rownames(a) <- rownames(b) <- opt
  cat('  ', basename(path), ': parent -> x, rebuilt vs existing (options in both: ', length(opt), ')\n', sep = '')
  print(round(rbind(rebuilt = a['Parent Only', ], existing = b['Parent Only', ]), 4))
  gap <- max(abs(a - b))
  cat('  max |cell gap|:', signif(gap, 3), '\n\n')
  invisible(gap)
}



#---------------------------------------------------------------------------
# Main
#---------------------------------------------------------------------------

opts   <- parse_args(commandArgs(trailingOnly = TRUE))
est    <- fread('resources/late_study_estimates.csv') %>% as.data.frame()
shares <- fread('resources/late_complier_shares.csv') %>% as.data.frame()
dir.create(opts$out_dir, recursive = TRUE, showWarnings = FALSE)

# Quality index
if (!is.null(opts$quality_csv)) {
  cat('Reading quality index from', opts$quality_csv, '\n')
  q <- fread(opts$quality_csv) %>% as.data.frame()
} else {
  cat('Building quality index from 2019 NSECE in', opts$nsece_root, '\n')
  q <- build_quality_index(opts$nsece_root)
}
fwrite(q, file.path(opts$out_dir, 'late_quality_index.csv'))
print(q)

# Steps 1-3 by age group (under 3 first -- ages 3-4 reuse its home, other)
set.seed(BOOT_SEED)
sub_u3 <- pool_sub_lates(est %>% filter(age_group == 'u3'), shares, 'u3', N_BOOT)
sub_34 <- pool_sub_lates(est %>% filter(age_group == '34'), shares, '34', N_BOOT)
row_u3 <- bottom_row(sub_u3, q, 'u3')
row_34 <- bottom_row(sub_34, q, '34', u3_row = row_u3)
fwrite(bind_rows(sub_u3$steps, sub_34$steps), file.path(opts$out_dir, 'late_steps.csv'))
cat('\nSub-LATEs (pooled):\n')
print(bind_rows(sub_u3$steps, sub_34$steps) %>% filter(study == 'pooled'))

out <- list('0-3yr' = fill_matrix(row_u3), '3-4yr' = fill_matrix(row_34))
cat('\nComparison with resources/:\n')
for (k in names(out)) {
  f <- paste0('late_matrix_', k, '.csv')
  fwrite(out[[k]], file.path(opts$out_dir, f))
  compare_matrices(out[[k]], file.path('resources', f))
  if (opts$write) {
    fwrite(out[[k]], file.path('resources', f))
    cat('  Overwrote resources/', f, '\n', sep = '')
  }
}
cat('Wrote', opts$out_dir, '\n')
