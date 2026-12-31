#------------------------------------------------------------------------------
# analyze_ecec_imputation_cv.R
#
# Cross-validation harness for the ECEC imputation chain (Nov 2026 change
# list, RF item 2, decisions E1-E7). Uses the SAME feature construction and
# fit/predict functions as 1b (src/shared_functions/), so results apply
# directly to the production chain.
#
# E1  Folds grouped by household (hh_id); 5-fold x 5 repeats; identical folds
#     for every stage and candidate (paired comparisons); survey weights in
#     training and in held-out scoring.
# E2  Primary metric: weighted mean held-out log-likelihood per outcome,
#     also reported as the share of the marginal's entropy explained.
#     Secondary: Brier score; reliability tables for the winners.
# E3  Candidates per stage: marginal, stage baseline, ranger grid, glmnet,
#     xgboost, honest grf probability forest, xgboost random-forest mode,
#     ensemble (best ranger + best glmnet).
# E4  Shrinkage p = (1 - lambda) p_model + lambda p_baseline, lambda tuned on
#     the same folds for every candidate.
# E5  One-SE rule (household-level paired SE by default, see --se-rule) with
#     simplicity order marginal < baseline < glmnet < xgboost < ranger <
#     ensemble. Candidates whose tuned lambda hits the top of the grid are
#     flagged (lambda_at_boundary).
# Stages: A, C1, B, C2 and the reversed sibling stages BR, C2R (predict the
#     older child given the younger), each selected on its own. The default
#     pair joint (since Nov 12, 2026) is the symmetric average of the
#     older-first (A C1 B C2) and younger-first (A C1 BR C2R) chains.
# E6  Structural challengers (with each stage's winning spec): split vs
#     pooled parent counts (A, B); split vs pooled family sizes (A); add
#     sibling-age features back (A); older-first only and younger-first only
#     vs the symmetric average (whole pair log-likelihood); stacked
#     role-flag hours model and stacked predictions (C1 -> C2, A -> B) with
#     out-of-fold inputs.
# E7  In-sample vs held-out entropy and reliability for the winners, and a
#     nested-CV estimate of the winning chain (candidate selection and lambda
#     tuning repeated inside each outer training fold; one outer repeat).
#
# Usage (compute node; heavy):
#   module load R
#   srun --mem=64G --cpus-per-task=32 --time=06:00:00 \
#     Rscript tests/analyze_ecec_imputation_cv.R --interface <timestamp> \
#       --out <output dir> [--cores 32] [--repeats 5] [--folds 5] [--quick] [--resume]
#       [--se-rule household|nb|repeat|naive] [--skip-nested] [--exclude-families rfsrc]
#       [--families grf,xgboost_rf --compare-dir <prior full-run output dir>]
#
# --interface: an output timestamp whose estimation/data holds NSECE tables
#   (nsece_*_<year>.csv), or a full path to such a data directory.
# --nsece-year: NSECE survey year of those tables (default 2024).
# --quick: reduced grid and 2 x 3 folds for a fast end-to-end check.
# --resume: reuse cv_main_phase.rds in --out (skip the candidate comparison).
# --winners-from <specs.rds>: skip the candidate comparison; refit these
#   per-stage specs (e.g. a prior run's cv_winner_specs.rds) on the current
#   tables for the baseline OOF and run only the structural challengers (no
#   in-sample/reliability block, no nested CV). Use after the NSECE tables
#   change, where --resume would score challengers against stale rows.
# --se-rule: SE used by the one-SE rule (default 'household'):
#   household : household-level paired SE (elpd_diff style), treating
#               households as iid clusters. For candidate c vs best b, per
#               household h: D_h = (1/R) sum_r sum_{i in h} w_i (ll_b,i,r -
#               ll_c,i,r) and W_h = sum_{i in h} w_i; the estimand is the
#               pooled weighted mean difference Delta = sum D_h / sum W_h,
#               with linearized ratio SE
#               sqrt(n_h / (n_h - 1) sum_h (D_h - Delta W_h)^2) / sum_h W_h.
#               This is the sampling SE of the difference; fold-level SEs
#               are not (repeats reuse the same households).
#   nb        : Nadeau-Bengio corrected resampled t on fold-level
#               differences, sqrt((1 / (R K) + 1 / (K - 1)) var(d)).
#   repeat    : sd of repeat-level mean differences / sqrt(R). Reflects
#               only fold-assignment randomness; understated. Reported
#               for transparency only.
#   naive     : sd of fold-level differences / sqrt(R K). Understated.
#   Picks under household and NB are reported in cv_winners.csv; all four
#   SE columns are in cv_candidates.csv.
# --skip-nested: skip the nested-CV estimate for the winning chain (E7).
# --exclude-families: comma-separated candidate families to leave out of the
#   selection (main phase and nested CV), e.g. rfsrc: its entropy arm is
#   invalid in randomForestSRC 3.2.3 and its Gini arm matches ranger.
# --families: run ONLY the listed candidate families (comma-separated,
#   e.g. grf,xgboost_rf) on the same folds and seeds, then compare them with
#   the saved per-row out-of-fold log-likelihoods of a prior full run in
#   --compare-dir (its stage winners and best ranger), and report in-sample
#   shares for the best candidate of each listed family. The comparison
#   checks that rows and folds match (by recomputing the marginal
#   candidate); if they do not, the prior winner and best ranger are refit
#   on the current folds. Outputs: cv_family_candidates.csv,
#   cv_family_insample.csv, cv_family_row_ll.csv.gz, cv_family_summary.txt.
#   Skips the selection, challengers, and nested CV. With rfsrc in
#   --families, also writes cv_family_rfsrc_split_compare.csv (paired
#   entropy - gini differences by config and at each arm's best, and gini
#   vs the prior ranger at the same config); --rfsrc-top N restricts rfsrc
#   to the prior run's N best ranger configs per stage.
#
# Outputs (in --out): cv_candidates.csv, cv_candidate_fold_scores.csv,
#   cv_candidate_row_ll.csv.gz and cv_challenger_row_ll.csv.gz (per-row
#   out-of-fold log-likelihood by repeat, with hh_id and row weight),
#   cv_winners.csv, cv_winner_specs.rds, cv_main_phase.rds,
#   cv_challengers.csv, cv_insample_vs_cv.csv, cv_nested.csv,
#   cv_reliability_bins.csv, cv_reliability_cells.csv, cv_summary.txt
#------------------------------------------------------------------------------

# Single-threaded native code everywhere: the harness parallelizes over folds
# with forked workers, and OpenMP runtimes initialized in the parent before a
# fork can deadlock the children
Sys.setenv(OMP_NUM_THREADS = '1', OMP_THREAD_LIMIT = '1')

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
  library(parallel)
})

# Repo root: from the script path under Rscript, else the working directory
# (e.g. Rscript -e "source('tests/analyze_ecec_imputation_cv.R')" --args ...,
# which parses the whole file up front so it can be edited while running)
script_arg <- grep('--file=', commandArgs(FALSE), value = TRUE)
repo_root <- if (length(script_arg) > 0) {
  normalizePath(file.path(dirname(sub('--file=', '', script_arg[1])), '..'))
} else {
  normalizePath('.')
}
for (f in list.files(file.path(repo_root, 'src', 'shared_functions'), pattern = '\\.R$', full.names = TRUE)) {
  source(f)
}



#------------------------------------------------------------------------------
# Arguments
#------------------------------------------------------------------------------

parse_cv_args <- function(args) {

  #----------------------------------------------------------------------------
  # Parse command-line flags.
  #
  # Params:
  #   - args (chr vec): trailing command-line arguments
  #
  # Returns: (list) interface, out, cores, repeats, folds, quick
  #----------------------------------------------------------------------------

  get <- function(flag, default = NULL) {
    i <- which(args == flag)
    if (length(i) == 0) return(default)
    args[i + 1]
  }
  out <- list(
    interface = get('--interface'),
    out       = get('--out'),
    cores     = as.integer(get('--cores', detectCores())),
    repeats   = as.integer(get('--repeats', 5)),
    folds     = as.integer(get('--folds', 5)),
    quick     = '--quick' %in% args,
    resume    = '--resume' %in% args,
    se_rule   = get('--se-rule', 'household'),
    nested    = !('--skip-nested' %in% args),
    families  = get('--families'),
    exclude_families = strsplit(get('--exclude-families', ''), ',')[[1]],
    rfsrc_top = as.integer(get('--rfsrc-top', NA)),
    compare_dir = get('--compare-dir'),
    nsece_year = as.integer(get('--nsece-year', 2024)),
    winners_from = get('--winners-from')
  )
  if (!is.null(out$families) && is.null(out$compare_dir)) {
    stop('analyze_ecec_imputation_cv: --families requires --compare-dir (a prior full-run output dir).')
  }
  if (!out$se_rule %in% c('household', 'repeat', 'nb', 'naive')) {
    stop('analyze_ecec_imputation_cv: --se-rule must be household, repeat, nb, or naive.')
  }
  if (is.null(out$interface) || is.null(out$out)) {
    stop('analyze_ecec_imputation_cv: --interface and --out are required.')
  }
  if (!is.null(out$winners_from)) {
    if (!file.exists(out$winners_from)) stop('analyze_ecec_imputation_cv: --winners-from file not found: ', out$winners_from)
    out$nested <- FALSE
    out$resume <- FALSE
  }
  if (out$quick) {
    out$repeats <- 2L
    out$folds   <- 3L
  }
  out
}



args <- parse_cv_args(commandArgs(trailingOnly = TRUE))
dir.create(args$out, recursive = TRUE, showWarnings = FALSE)
options(ecec_num_threads = 1)
data.table::setDTthreads(1)
RNGkind('L\'Ecuyer-CMRG')
set.seed(20261110)

data_dir <- if (dir.exists(args$interface)) {
  args$interface
} else {
  file.path(yaml::read_yaml(file.path(repo_root, 'config', 'default_paths.yaml'))$roots$output,
            args$interface, 'estimation', 'data')
}
cat('NSECE data:', data_dir, '\n')
cat('Folds:', args$folds, 'x', args$repeats, 'repeats | cores:', args$cores, '| quick:', args$quick, '\n')



#------------------------------------------------------------------------------
# Data
#------------------------------------------------------------------------------

read_nsece <- function(table) tibble(fread(file.path(data_dir, paste0('nsece_', table, '_', args$nsece_year, '.csv'))))
nsece_pt_line <- NSECE_WORK_LINE[[as.character(args$nsece_year)]]
cat('NSECE survey year:', args$nsece_year, '| part-time line:', nsece_pt_line, 'hours\n')

nsece <- map(set_names(c('children', 'parent_units', 'households', 'household_members', 'enrollment')), read_nsece)
income_pctiles <- compute_income_pctiles(nsece$children, nsece$households)
child_features <- build_ecec_features(nsece$children, nsece$parent_units, nsece$households,
                                      nsece$household_members, nsece$enrollment,
                                      income_pctiles, 'NSECE', is_nsece = TRUE, pt_line = nsece_pt_line)
pair_features <- build_ecec_pairs(child_features)
training <- prepare_ecec_training_data(child_features, pair_features)

specs <- get_ecec_imputation_specs()
feats <- specs$features
cat(sprintf('Training rows: A %d | C1 %d | B %d | C2 %d | BR %d | C2R %d\n',
            nrow(training$A), nrow(training$C1), nrow(training$B), nrow(training$C2),
            nrow(training$BR), nrow(training$C2R)))

stage_defs <- list(
  A  = list(df = training$A,  outcome = 'ecec_type',    features = feats$A,  weight = 'child_weight',
            levels = specs$types,        baseline_by = NULL),
  C1 = list(df = training$C1, outcome = 'ecec_hours',   features = feats$C1, weight = 'child_weight',
            levels = specs$hours_levels, baseline_by = 'ecec_type'),
  B  = list(df = training$B,  outcome = 'ecec_type_y',  features = feats$B,  weight = 'pair_weight',
            levels = specs$types,        baseline_by = 'older_type'),
  C2 = list(df = training$C2, outcome = 'ecec_hours_y', features = feats$C2, weight = 'pair_weight',
            levels = specs$hours_levels, baseline_by = 'ecec_type_y'),
  # Reversed sibling stages (symmetric pair joint): same columns as B / C2 on
  # the reverse_ecec_pairs() table, which predicts the older child given the
  # younger. child_id_o / child_id_y keep their real meaning
  BR  = list(df = training$BR,  outcome = 'ecec_type_y',  features = feats$BR,  weight = 'pair_weight',
             levels = specs$types,        baseline_by = 'older_type'),
  C2R = list(df = training$C2R, outcome = 'ecec_hours_y', features = feats$C2R, weight = 'pair_weight',
             levels = specs$hours_levels, baseline_by = 'ecec_type_y')
)

# E1: household-grouped folds, shared by all stages and candidates
all_hh <- sort(unique(child_features$hh_id))
fold_map <- map(seq_len(args$repeats), function(r) {
  set.seed(1000 + r)
  setNames(sample(rep_len(seq_len(args$folds), length(all_hh))), all_hh)
})
fold_of <- function(df, r) unname(fold_map[[r]][as.character(df$hh_id)])

lambda_grid <- c(0, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.5)



#------------------------------------------------------------------------------
# Candidates (E3)
#------------------------------------------------------------------------------

glmnet_interactions <- list(
  A  = list(c('employment_choice_pc', 'age'), c('employment_choice_pc', 'income_pctile'),
            c('employment_choice_pc', 'has_partner'), c('age', 'n_under5')),
  C1 = list(c('ecec_type', 'employment_choice_pc'), c('ecec_type', 'age'), c('ecec_type', 'income_pctile')),
  B  = list(c('older_type', 'age_y'), c('older_type', 'employment_choice_pc'),
            c('older_type', 'older_hours'), c('employment_choice_pc', 'age_y')),
  C2 = list(c('ecec_type_y', 'older_hours'), c('ecec_type_y', 'older_type'),
            c('ecec_type_y', 'employment_choice_pc'))
)
glmnet_interactions$BR  <- glmnet_interactions$B
glmnet_interactions$C2R <- glmnet_interactions$C2

SIMPLICITY <- c(marginal = 0, baseline = 1, glmnet = 2, xgboost = 3, ranger = 4, grf = 4,
                xgboost_rf = 4, rfsrc = 4, ensemble = 5)

make_candidates <- function(stage_name, n_features, quick) {

  #----------------------------------------------------------------------------
  # Candidate specs for one stage.
  #
  # Params:
  #   - stage_name (chr): A, C1, B, or C2
  #   - n_features (int): number of features (for mtry = all)
  #   - quick (logical): reduced grid
  #
  # Returns: (list) named list of specs (each with an 'id')
  #----------------------------------------------------------------------------

  cands <- list(
    list(id = 'marginal', family = 'baseline', marginal_only = TRUE),
    list(id = 'baseline', family = 'baseline')
  )
  nodes <- if (quick) c(10, 40) else c(5, 10, 20, 40, 80, 160)
  mtrys <- if (quick) c(4, n_features) else unique(pmin(c(2, 4, 6, n_features), n_features))
  for (ns in nodes) for (mt in mtrys) {
    cands[[length(cands) + 1]] <- list(id = sprintf('ranger_n%d_m%d', ns, mt), family = 'ranger',
                                        num.trees = if (quick) 300 else 1000, min.node.size = ns, mtry = mt)
  }
  for (al in if (quick) 0.5 else c(0, 0.5, 1)) {
    cands[[length(cands) + 1]] <- list(id = sprintf('glmnet_a%.1f', al), family = 'glmnet', alpha = al,
                                        interactions = glmnet_interactions[[stage_name]])
  }
  for (md in if (quick) 3 else c(2, 3, 4)) for (mcw in if (quick) 5 else c(1, 5, 20)) {
    cands[[length(cands) + 1]] <- list(id = sprintf('xgboost_d%d_w%d', md, mcw), family = 'xgboost',
                                        max_depth = md, eta = 0.05, min_child_weight = mcw)
  }
  # randomForestSRC forests on the ranger grid, Gini vs entropy splits (the
  # only difference between the two arms)
  for (sr in c('gini', 'entropy')) for (ns in nodes) for (mt in mtrys) {
    cands[[length(cands) + 1]] <- list(id = sprintf('rfsrc_%s_n%d_m%d', sr, ns, mt), family = 'rfsrc',
                                        splitrule = sr, num.trees = if (quick) 300 else 1000,
                                        min.node.size = ns, mtry = mt)
  }
  # Honest probability forest (grf): mtry over one-hot design columns
  for (ns in if (quick) 20 else c(5, 20, 80)) for (mt in c('sqrt', 'all')) {
    cands[[length(cands) + 1]] <- list(id = sprintf('grf_n%d_m%s', ns, mt), family = 'grf',
                                        num.trees = if (quick) 500 else 2000, min.node.size = ns, mtry = mt)
  }
  # xgboost random-forest mode (log-likelihood split gain); nrounds > 1 adds
  # Newton steps (each forest's leaves are one Newton step from the margin)
  for (md in if (quick) 6 else c(6, 12)) for (mcw in if (quick) 1 else c(1, 5)) {
    for (cs in if (quick) 0.5 else c(0.5, 1)) for (nr in if (quick) c(1, 3) else c(1, 3)) {
      cands[[length(cands) + 1]] <- list(
        id = sprintf('xgbrf_d%d_w%d_c%.1f_r%d', md, mcw, cs, nr), family = 'xgboost_rf',
        num_parallel_tree = if (quick) 100 else 500, max_depth = md, min_child_weight = mcw,
        colsample_bynode = cs, subsample = 0.632, nrounds = nr
      )
    }
  }
  set_names(cands, map_chr(cands, 'id'))
}



#------------------------------------------------------------------------------
# CV machinery
#------------------------------------------------------------------------------

fit_stage_def <- function(sd, df, spec, seed, features = sd$features, baseline_by = sd$baseline_by) {

  #----------------------------------------------------------------------------
  # Fit a stage definition on a data subset.
  #
  # Params:
  #   - sd (list): stage definition
  #   - df (df): training rows
  #   - spec (list): model spec
  #   - seed (int): RNG seed
  #   - features (chr vec): feature override
  #   - baseline_by (chr): baseline grouping override
  #
  # Returns: (list) fitted stage
  #----------------------------------------------------------------------------

  if (isTRUE(spec$marginal_only)) baseline_by <- NULL
  fit_ecec_stage(df, sd$outcome, features, sd$weight, spec, sd$levels,
                 baseline_by = baseline_by, seed = seed)
}



make_folds <- function(df, repeats = seq_len(args$repeats)) {

  #----------------------------------------------------------------------------
  # Shared household folds for a set of rows, one vector per repeat.
  #
  # Params:
  #   - df (df): rows with hh_id
  #   - repeats (int vec): repeat indices into fold_map
  #
  # Returns: (list) integer fold vectors aligned to df rows
  #----------------------------------------------------------------------------

  map(repeats, ~ fold_of(df, .x))
}



run_oof <- function(sd, spec, fit_fun = NULL, cores = args$cores, df = sd$df,
                    folds = make_folds(df)) {

  #----------------------------------------------------------------------------
  # Out-of-fold raw predictions (model and baseline components) for every
  # repeat of a fold scheme (default: the shared household folds).
  #
  # Params:
  #   - sd (list): stage definition
  #   - spec (list): model spec
  #   - fit_fun (function): optional function(train_df, test_df, seed)
  #     returning list(model = , baseline = ) matrices for test rows
  #     (structural challengers); NULL = standard fit
  #   - cores (int): parallel workers
  #   - df (df): rows (default sd$df)
  #   - folds (list): fold vectors per repeat, aligned to df
  #
  # Returns: (list) by repeat: list(model = matrix, baseline = matrix)
  #----------------------------------------------------------------------------

  tasks <- map_dfr(seq_along(folds), ~ tibble(r = .x, k = sort(unique(folds[[.x]]))))
  res <- mclapply(seq_len(nrow(tasks)), function(t) {
    r <- tasks$r[t]; k <- tasks$k[t]
    fo <- folds[[r]]
    tr <- df[fo != k, , drop = FALSE]
    te <- df[fo == k, , drop = FALSE]
    seed <- 100 * r + k
    out <- tryCatch({
      if (is.null(fit_fun)) {
        st <- fit_stage_def(sd, tr, spec, seed)
        predict_ecec_stage(st, te, raw = TRUE)
      } else {
        fit_fun(tr, te, seed)
      }
    }, error = function(e) e)
    list(r = r, idx = which(fo == k), out = out)
  }, mc.cores = cores, mc.preschedule = FALSE)

  errs <- keep(res, ~ inherits(.x$out, 'error'))
  if (length(errs) > 0) {
    stop('run_oof: ', length(errs), ' fold fits failed for spec ', spec$id %||% spec$family,
         ': ', conditionMessage(errs[[1]]$out))
  }

  K <- length(sd$levels)
  oof <- map(seq_along(folds), function(r) {
    list(model = matrix(NA_real_, nrow(df), K, dimnames = list(NULL, sd$levels)),
         baseline = matrix(NA_real_, nrow(df), K, dimnames = list(NULL, sd$levels)))
  })
  for (x in res) {
    oof[[x$r]]$model[x$idx, ] <- x$out$model
    oof[[x$r]]$baseline[x$idx, ] <- x$out$baseline
  }
  oof
}



fold_scores <- function(sd, oof, lambda, df = sd$df, folds = make_folds(df),
                        y = df[[sd$outcome]], w = df[[sd$weight]]) {

  #----------------------------------------------------------------------------
  # Per-fold weighted mean log-likelihood and Brier score at a given lambda.
  #
  # Params:
  #   - sd (list): stage definition
  #   - oof (list): run_oof() output
  #   - lambda (num): shrinkage weight
  #   - df, folds, y, w: rows, fold vectors, outcomes, weights
  #
  # Returns: (df) one row per repeat x fold: r, k, ll, brier
  #----------------------------------------------------------------------------

  yi <- match(as.character(y), sd$levels)
  map_dfr(seq_along(oof), function(r) {
    p <- (1 - lambda) * oof[[r]]$model + lambda * oof[[r]]$baseline
    p <- p / rowSums(p)
    py <- p[cbind(seq_len(nrow(p)), yi)]
    ll <- log(pmax(py, 1e-12))
    onehot <- matrix(0, nrow(p), ncol(p)); onehot[cbind(seq_len(nrow(p)), yi)] <- 1
    br <- rowSums((p - onehot)^2)
    tibble(r = r, k = folds[[r]], ll = ll, br = br, w = w) %>%
      group_by(r, k) %>%
      summarise(ll = sum(w * ll) / sum(w), brier = sum(w * br) / sum(w), .groups = 'drop')
  })
}



tune_lambda <- function(sd, oof, grid = lambda_grid, df = sd$df, folds = make_folds(df)) {

  #----------------------------------------------------------------------------
  # Choose lambda maximizing mean CV log-likelihood (E4).
  #
  # Params:
  #   - sd (list): stage definition
  #   - oof (list): run_oof() output
  #   - grid (num vec): lambda grid
  #   - df, folds: rows and fold vectors
  #
  # Returns: (list) lambda, scores (fold-level df at the chosen lambda)
  #----------------------------------------------------------------------------

  all <- map(grid, ~ fold_scores(sd, oof, .x, df = df, folds = folds))
  means <- map_dbl(all, ~ mean(.x$ll))
  best <- which.max(means)
  list(lambda = grid[best], scores = all[[best]])
}



paired_se <- function(d_scores, rule, n_folds) {

  #----------------------------------------------------------------------------
  # Standard error of a mean paired difference in fold scores.
  #
  # Params:
  #   - d_scores (df): r, k, d (difference best - candidate per fold)
  #   - rule (chr): 'repeat', 'nb', or 'naive' (see --se-rule)
  #   - n_folds (int): folds per repeat (K)
  #
  # Returns: (num) standard error
  #----------------------------------------------------------------------------

  d <- d_scores$d
  J <- length(d)
  R <- n_distinct(d_scores$r)
  if (rule == 'naive') return(sd(d) / sqrt(J))
  if (rule == 'repeat' && R >= 2) {
    d_r <- d_scores %>% group_by(r) %>% summarise(d = mean(d), .groups = 'drop') %>% pull(d)
    return(sd(d_r) / sqrt(R))
  }
  # Nadeau-Bengio corrected resampled t (also the fallback with one repeat)
  sqrt((1 / J + 1 / (n_folds - 1)) * var(d))
}



row_ll <- function(sd, oof, lambda, df = sd$df, y = df[[sd$outcome]]) {

  #----------------------------------------------------------------------------
  # Per-row out-of-fold log-likelihood of the observed outcome at a given
  # lambda, one column per repeat.
  #
  # Params:
  #   - sd (list): stage definition
  #   - oof (list): run_oof() output
  #   - lambda (num): shrinkage weight
  #   - df, y: rows and outcomes
  #
  # Returns: (matrix) n_rows x n_repeats
  #----------------------------------------------------------------------------

  yi <- match(as.character(y), sd$levels)
  sapply(oof, function(o) {
    p <- (1 - lambda) * o$model + lambda * o$baseline
    p <- p / rowSums(p)
    log(pmax(p[cbind(seq_len(nrow(p)), yi)], 1e-12))
  }, simplify = 'matrix') %>%
    matrix(nrow = nrow(df))
}



household_diff <- function(ll_a, ll_b, hh, w) {

  #----------------------------------------------------------------------------
  # Pooled weighted mean difference (a - b) and its household-level paired
  # SE (see --se-rule household).
  #
  # Params:
  #   - ll_a, ll_b (matrix): per-row log-likelihoods, rows x repeats
  #   - hh (vector): household id per row
  #   - w (num vec): row weights
  #
  # Returns: (list) delta, se, n_households
  #----------------------------------------------------------------------------

  d_row <- w * rowMeans(ll_a - ll_b)
  D <- as.numeric(rowsum(d_row, hh))
  W <- as.numeric(rowsum(w, hh))
  n_h <- length(D)
  delta <- sum(D) / sum(W)
  se <- sqrt(n_h / (n_h - 1) * sum((D - delta * W)^2)) / sum(W)
  list(delta = delta, se = se, n_households = n_h)
}



fold_means <- function(ll_mat, folds, w) {

  #----------------------------------------------------------------------------
  # Weighted mean log-likelihood per repeat x fold from per-row values.
  #
  # Params:
  #   - ll_mat (matrix): rows x repeats
  #   - folds (list): fold vectors per repeat
  #   - w (num vec): row weights
  #
  # Returns: (df) r, k, ll
  #----------------------------------------------------------------------------

  map_dfr(seq_along(folds), function(rr) {
    # Index with a local name: inside tibble(), 'r' would refer to the
    # (recycled) column and ll_mat[, r] would return a matrix
    tibble(r = rr, k = folds[[rr]], ll = ll_mat[, rr], w = w) %>%
      group_by(r, k) %>%
      summarise(ll = sum(w * ll) / sum(w), .groups = 'drop')
  })
}



rows_long <- function(ll_mat, hh, w, ...) {

  #----------------------------------------------------------------------------
  # Long table of per-row log-likelihoods for saving.
  #
  # Params:
  #   - ll_mat (matrix): rows x repeats
  #   - hh (vector): household ids
  #   - w (num vec): row weights
  #   - ...: constant label columns (e.g. stage, candidate)
  #
  # Returns: (df) labels, r, row, hh_id, w, ll
  #----------------------------------------------------------------------------

  n <- nrow(ll_mat)
  tibble(..., r = rep(seq_len(ncol(ll_mat)), each = n), row = rep(seq_len(n), ncol(ll_mat)),
         hh_id = rep(hh, ncol(ll_mat)), w = rep(w, ncol(ll_mat)), ll = as.vector(ll_mat))
}



select_stage <- function(stage_name, sd, df = sd$df, folds = make_folds(df),
                         se_rule = args$se_rule, verbose = TRUE) {

  #----------------------------------------------------------------------------
  # Run the full candidate comparison for one stage on a set of rows and
  # folds: out-of-fold fits for every candidate, lambda tuning, the ensemble
  # of the best ranger and best glmnet, and one-SE selection under all three
  # SE rules (the pick under se_rule is returned as the winner).
  #
  # Params:
  #   - stage_name (chr): A, C1, B, or C2
  #   - sd (list): stage definition
  #   - df (df): rows (default sd$df)
  #   - folds (list): fold vectors per repeat, aligned to df
  #   - se_rule (chr): SE rule for the returned winner
  #   - verbose (logical): print per-candidate scores
  #
  # Returns: (list) tab (candidate table), winner (spec with lambda),
  #   winner_id, oof (winner OOF), scores (winner fold scores),
  #   fold_scores (all candidates, long), picks (winner id by rule)
  #----------------------------------------------------------------------------

  cands <- make_candidates(stage_name, length(sd$features), args$quick) %>%
    keep(~ !.x$family %in% args$exclude_families)
  n_folds <- length(unique(folds[[1]]))

  oofs <- list(); tuned <- list()
  for (cid in names(cands)) {
    t0 <- Sys.time()
    oofs[[cid]] <- run_oof(sd, cands[[cid]], df = df, folds = folds)
    tuned[[cid]] <- if (cands[[cid]]$family == 'baseline') {
      list(lambda = 0, scores = fold_scores(sd, oofs[[cid]], 0, df = df, folds = folds))
    } else {
      tune_lambda(sd, oofs[[cid]], df = df, folds = folds)
    }
    if (verbose) {
      cat(sprintf('  %-22s mean LL %.4f (lambda %.3f) [%.0fs]\n', cid, mean(tuned[[cid]]$scores$ll),
                  tuned[[cid]]$lambda, as.numeric(difftime(Sys.time(), t0, units = 'secs'))))
    }
  }

  # Ensemble of the best ranger and best glmnet (raw model components averaged)
  best_of <- function(fam) {
    ids <- names(cands)[map_chr(cands, 'family') == fam]
    ids[which.max(map_dbl(ids, ~ mean(tuned[[.x]]$scores$ll)))]
  }
  rf_id <- best_of('ranger'); gl_id <- best_of('glmnet')
  ens_id <- paste0('ensemble[', rf_id, '+', gl_id, ']')
  cands[[ens_id]] <- list(id = ens_id, family = 'ensemble',
                          components = list(cands[[rf_id]], cands[[gl_id]]))
  oofs[[ens_id]] <- map(seq_along(folds), function(r) {
    list(model = (oofs[[rf_id]][[r]]$model + oofs[[gl_id]][[r]]$model) / 2,
         baseline = oofs[[rf_id]][[r]]$baseline)
  })
  tuned[[ens_id]] <- tune_lambda(sd, oofs[[ens_id]], df = df, folds = folds)
  if (verbose) {
    cat(sprintf('  %-22s mean LL %.4f (lambda %.3f)\n', ens_id, mean(tuned[[ens_id]]$scores$ll), tuned[[ens_id]]$lambda))
  }

  # Paired differences vs the best candidate
  sc <- map(tuned, ~ .x$scores %>% arrange(r, k))
  means <- map_dbl(sc, ~ mean(.x$ll))
  best_id <- names(which.max(means))
  marg_ll <- means[['marginal']]
  diffs <- map(names(cands), ~ tibble(r = sc[[best_id]]$r, k = sc[[best_id]]$k,
                                      d = sc[[best_id]]$ll - sc[[.x]]$ll))
  names(diffs) <- names(cands)

  # Per-row OOF log-likelihood at each candidate's tuned lambda, and
  # household-level paired differences vs the best candidate
  hh <- df$hh_id
  w <- df[[sd$weight]]
  rows <- imap(tuned, ~ row_ll(sd, oofs[[.y]], .x$lambda, df = df))
  hdiff <- map(names(cands), ~ household_diff(rows[[best_id]], rows[[.x]], hh, w))
  names(hdiff) <- names(cands)

  tab <- tibble(
    stage      = stage_name,
    candidate  = names(cands),
    family     = map_chr(cands, ~ if (isTRUE(.x$marginal_only)) 'marginal' else .x$family),
    lambda     = map_dbl(tuned, 'lambda'),
    mean_ll    = means,
    share_entropy_explained = 1 - means / marg_ll,
    brier      = map_dbl(tuned, ~ mean(.x$scores$brier)),
    pooled_ll       = map_dbl(rows, ~ sum(w * rowMeans(.x)) / sum(w)),
    diff_vs_best    = map_dbl(diffs, ~ mean(.x$d)),
    pooled_diff_vs_best = map_dbl(hdiff, 'delta'),
    se_household    = map_dbl(hdiff, 'se'),
    se_naive        = map_dbl(diffs, ~ paired_se(.x, 'naive', n_folds)),
    se_repeat       = map_dbl(diffs, ~ paired_se(.x, 'repeat', n_folds)),
    se_nb           = map_dbl(diffs, ~ paired_se(.x, 'nb', n_folds))
  ) %>%
    mutate(
      simplicity = SIMPLICITY[family],
      lambda_at_boundary = !family %in% c('baseline', 'marginal') & lambda >= max(lambda_grid),
      within_1se_household = pooled_diff_vs_best <= se_household + 1e-12,
      within_1se_naive  = diff_vs_best <= se_naive + 1e-12,
      within_1se_repeat = diff_vs_best <= se_repeat + 1e-12,
      within_1se_nb     = diff_vs_best <= se_nb + 1e-12
    )

  pick_by <- function(col) {
    tab %>% filter(.data[[col]]) %>% arrange(simplicity, desc(mean_ll)) %>% slice(1) %>% pull(candidate)
  }
  picks <- c(household = pick_by('within_1se_household'), nb = pick_by('within_1se_nb'),
             naive = pick_by('within_1se_naive'), `repeat` = pick_by('within_1se_repeat'))
  win_id <- picks[[se_rule]]

  tab <- tab %>%
    mutate(
      best = candidate == best_id,
      selected_household = candidate == picks[['household']],
      selected_naive = candidate == picks[['naive']],
      selected_repeat = candidate == picks[['repeat']],
      selected_nb = candidate == picks[['nb']],
      selected = candidate == win_id
    )

  win_spec <- cands[[win_id]]
  win_spec$lambda <- tab$lambda[tab$candidate == win_id]

  # Gap from the winner to the runner-up (best other candidate by mean LL);
  # positive = winner better
  runner_id <- names(sort(means[names(means) != win_id], decreasing = TRUE))[1]
  g <- household_diff(rows[[win_id]], rows[[runner_id]], hh, w)
  gd <- tibble(r = sc[[win_id]]$r, k = sc[[win_id]]$k, d = sc[[win_id]]$ll - sc[[runner_id]]$ll)
  gap <- tibble(stage = stage_name, winner = win_id, runner_up = runner_id,
                gap_pooled = g$delta, gap_se_household = g$se,
                gap_fold_mean = mean(gd$d), gap_se_nb = paired_se(gd, 'nb', n_folds),
                n_households = g$n_households)

  list(
    tab = tab, winner = win_spec, winner_id = win_id, picks = picks, gap = gap,
    oof = oofs[[win_id]], scores = tuned[[win_id]]$scores, rows = rows,
    fold_scores = imap_dfr(sc, ~ .x %>% mutate(stage = stage_name, candidate = .y))
  )
}



#------------------------------------------------------------------------------
# --families: listed families only, compared with a prior full run
#------------------------------------------------------------------------------

run_family_variants <- function(families, compare_dir) {

  #----------------------------------------------------------------------------
  # Out-of-fold scores for the listed candidate families on the shared folds,
  # compared with the prior run's stage winner and best ranger (household
  # and NB paired SEs), plus in-sample shares for the best candidate of each
  # listed family. Writes cv_family_* outputs to args$out.
  #
  # Params:
  #   - families (chr vec): candidate families to run (e.g. grf, xgboost_rf)
  #   - compare_dir (chr): prior full-run output directory (cv_candidates.csv,
  #     cv_winners.csv, cv_winner_specs.rds, cv_candidate_row_ll.csv.gz)
  #
  # Returns: nothing (writes files)
  #----------------------------------------------------------------------------

  prior_cands <- read_csv(file.path(compare_dir, 'cv_candidates.csv'), show_col_types = FALSE)
  prior_win   <- read_csv(file.path(compare_dir, 'cv_winners.csv'), show_col_types = FALSE)
  prior_specs <- readRDS(file.path(compare_dir, 'cv_winner_specs.rds'))
  cat('Loading prior per-row log-likelihoods from', compare_dir, '\n')
  prior_rows <- fread(file.path(compare_dir, 'cv_candidate_row_ll.csv.gz'))

  results <- list(); insample <- list(); row_out <- list(); checks <- list(); rfsrc_cmp <- list()

  for (stage_name in names(stage_defs)) {
    sd <- stage_defs[[stage_name]]
    df <- sd$df
    folds <- make_folds(df)
    n_folds <- length(unique(folds[[1]]))
    hh <- df$hh_id
    w <- df[[sd$weight]]
    cat(sprintf('\n=== Stage %s: %d rows ===\n', stage_name, nrow(df)))

    all_cands <- make_candidates(stage_name, length(sd$features), args$quick)
    cands <- keep(all_cands, ~ .x$family %in% families)
    # --rfsrc-top N: rfsrc only at the prior run's N best ranger configs
    if (!is.na(args$rfsrc_top)) {
      top_cfg <- prior_cands %>% filter(stage == stage_name, family == 'ranger') %>%
        slice_max(mean_ll, n = args$rfsrc_top) %>% pull(candidate) %>% sub('ranger_', '', .)
      cands <- keep(cands, ~ .x$family != 'rfsrc' || sub('rfsrc_(gini|entropy)_', '', .x$id) %in% top_cfg)
      cat('  rfsrc configs (top', args$rfsrc_top, 'prior ranger):', paste(top_cfg, collapse = ', '), '\n')
    }

    # Reference candidates from the prior run (older runs have no BR / C2R)
    if (!stage_name %in% prior_win$stage) {
      cat('  Stage', stage_name, 'not in the prior run; skipped\n')
      next
    }
    win_id <- prior_win$candidate[prior_win$stage == stage_name]
    rf_row <- prior_cands %>% filter(stage == stage_name, family == 'ranger') %>% slice_max(mean_ll, n = 1)
    ref_ids <- c(winner = win_id, best_ranger = rf_row$candidate)

    prior_mat <- function(cid) {
      x <- prior_rows[stage == stage_name & candidate == cid]
      if (nrow(x) == 0) return(NULL)
      x <- x[order(r, row)]
      list(ll = matrix(x$ll, nrow = max(x$row)), hh = x[r == 1]$hh_id, w = x[r == 1]$w)
    }

    # Check rows and folds: recompute the marginal candidate and compare
    marg_oof <- run_oof(sd, all_cands$marginal, df = df, folds = folds)
    marg_rows <- row_ll(sd, marg_oof, 0, df = df)
    pm <- prior_mat('marginal')
    match_ok <- !is.null(pm) && nrow(pm$ll) == nrow(df) && ncol(pm$ll) == length(folds) &&
      all(pm$hh == hh) && isTRUE(all.equal(pm$w, w)) && max(abs(pm$ll - marg_rows)) < 1e-8
    checks[[stage_name]] <- tibble(stage = stage_name, rows_and_folds_match = match_ok)
    cat(sprintf('  Prior rows/folds match: %s\n', match_ok))

    ref_rows <- if (match_ok) {
      map(ref_ids, ~ prior_mat(.x)$ll)
    } else {
      cat('  Refitting prior winner and best ranger on the current folds\n')
      # Prior specs come from the full grid (the prior run's ids may not be in a --quick grid)
      full_cands <- make_candidates(stage_name, length(sd$features), FALSE)
      ref_specs <- list(winner = prior_specs[[stage_name]], best_ranger = full_cands[[rf_row$candidate]])
      ref_lambda <- c(winner = unname(prior_specs[[stage_name]]$lambda), best_ranger = rf_row$lambda)
      imap(ref_specs, ~ row_ll(sd, run_oof(sd, .x, df = df, folds = folds), ref_lambda[[.y]], df = df))
    }
    marg_ll <- mean(fold_means(marg_rows, folds, w)$ll)
    ref_fm <- map(ref_rows, ~ fold_means(.x, folds, w))

    # New candidates
    stage_rows <- list(); stage_lambda <- c()
    for (cid in names(cands)) {
      t0 <- Sys.time()
      oof <- run_oof(sd, cands[[cid]], df = df, folds = folds)
      tl <- tune_lambda(sd, oof, df = df, folds = folds)
      stage_rows[[cid]] <- row_ll(sd, oof, tl$lambda, df = df)
      stage_lambda[[cid]] <- tl$lambda
      fm <- fold_means(stage_rows[[cid]], folds, w)
      cmp <- imap(ref_rows, function(ref, nm) {
        hd <- household_diff(stage_rows[[cid]], ref, hh, w)
        d <- tibble(r = fm$r, k = fm$k, d = fm$ll - ref_fm[[nm]]$ll)
        list(diff = hd$delta, se_household = hd$se, se_nb = paired_se(d, 'nb', n_folds))
      })
      results[[paste(stage_name, cid)]] <- tibble(
        stage = stage_name, candidate = cid, family = cands[[cid]]$family,
        arm = paste0(cands[[cid]]$family, if (is.null(cands[[cid]]$splitrule)) '' else paste0('_', cands[[cid]]$splitrule)),
        lambda = tl$lambda,
        lambda_at_boundary = tl$lambda >= max(lambda_grid),
        mean_ll = mean(tl$scores$ll), share_entropy_explained = 1 - mean(tl$scores$ll) / marg_ll,
        brier = mean(tl$scores$brier),
        prior_winner = ref_ids[['winner']],
        diff_vs_winner = cmp$winner$diff, se_household_vs_winner = cmp$winner$se_household,
        se_nb_vs_winner = cmp$winner$se_nb,
        prior_best_ranger = ref_ids[['best_ranger']],
        diff_vs_best_ranger = cmp$best_ranger$diff, se_household_vs_best_ranger = cmp$best_ranger$se_household,
        se_nb_vs_best_ranger = cmp$best_ranger$se_nb
      )
      cat(sprintf('  %-26s share %.4f (lambda %.3f) | vs winner %+.4f (hh SE %.4f) | vs best ranger %+.4f (hh SE %.4f) [%.0fs]\n',
                  cid, 1 - mean(tl$scores$ll) / marg_ll, tl$lambda, cmp$winner$diff, cmp$winner$se_household,
                  cmp$best_ranger$diff, cmp$best_ranger$se_household,
                  as.numeric(difftime(Sys.time(), t0, units = 'secs'))))
      row_out[[paste(stage_name, cid)]] <- rows_long(stage_rows[[cid]], hh, w, stage = stage_name, candidate = cid)
    }

    # In-sample shares for the best candidate of each listed family (forked
    # workers; see OpenMP note at top)
    stage_tab <- bind_rows(results[startsWith(names(results), paste0(stage_name, ' '))])
    best_ids <- stage_tab %>% group_by(arm) %>% slice_max(mean_ll, n = 1) %>% pull(candidate)
    ins <- mclapply(best_ids, function(cid) {
      sp <- cands[[cid]]; sp$lambda <- stage_lambda[[cid]]
      st <- fit_stage_def(sd, df, sp, seed = 7)
      yi <- match(as.character(df[[sd$outcome]]), sd$levels)
      ll <- function(p) sum(w * log(pmax(p[cbind(seq_len(nrow(p)), yi)], 1e-12))) / sum(w)
      c(tuned = ll(predict_ecec_stage(st, df)), raw = ll(predict_ecec_stage(st, df, lambda = 0)))
    }, mc.cores = max(1, min(length(best_ids), args$cores)))
    # rfsrc: paired entropy - gini difference at every grid point and at
    # each arm's best, and gini vs the prior run's ranger at the same config
    # (package equivalence check)
    rf_ids <- names(cands)[map_chr(cands, 'family') == 'rfsrc']
    if (length(rf_ids) > 0) {
      fm_of <- function(m) fold_means(m, folds, w)
      pair_diff <- function(a, b) {
        hd <- household_diff(a, b, hh, w)
        d <- tibble(r = fm_of(a)$r, k = fm_of(a)$k, d = fm_of(a)$ll - fm_of(b)$ll)
        tibble(diff = hd$delta, se_household = hd$se, se_nb = paired_se(d, 'nb', n_folds))
      }
      gini_ids <- rf_ids[startsWith(rf_ids, 'rfsrc_gini_')]
      grid_cmp <- map_dfr(gini_ids, function(gid) {
        cfg <- sub('rfsrc_gini_', '', gid)
        eid <- paste0('rfsrc_entropy_', cfg)
        rid <- paste0('ranger_', cfg)
        ent <- if (eid %in% names(stage_rows)) pair_diff(stage_rows[[eid]], stage_rows[[gid]]) else NULL
        pr <- if (match_ok) prior_mat(rid) else NULL
        rng <- if (!is.null(pr)) pair_diff(stage_rows[[gid]], pr$ll) else NULL
        tibble(stage = stage_name, config = cfg,
               entropy_minus_gini = ent$diff %||% NA_real_,
               se_household = ent$se_household %||% NA_real_, se_nb = ent$se_nb %||% NA_real_,
               gini_minus_ranger = rng$diff %||% NA_real_,
               se_household_vs_ranger = rng$se_household %||% NA_real_)
      })
      best_g <- stage_tab %>% filter(arm == 'rfsrc_gini') %>% slice_max(mean_ll, n = 1) %>% pull(candidate)
      best_e <- stage_tab %>% filter(arm == 'rfsrc_entropy') %>% slice_max(mean_ll, n = 1) %>% pull(candidate)
      if (length(best_g) == 1 && length(best_e) == 1) {
        b <- pair_diff(stage_rows[[best_e]], stage_rows[[best_g]])
        grid_cmp <- bind_rows(grid_cmp, tibble(
          stage = stage_name, config = paste0('best: ', best_e, ' - ', best_g),
          entropy_minus_gini = b$diff, se_household = b$se_household, se_nb = b$se_nb))
      }
      rfsrc_cmp[[stage_name]] <- grid_cmp
      cat('  rfsrc entropy - gini (household SE):\n')
      for (i in seq_len(nrow(grid_cmp))) {
        cat(sprintf('    %-45s %+.4f (%.4f) | gini - ranger %+.4f (%.4f)\n', grid_cmp$config[i],
                    grid_cmp$entropy_minus_gini[i], grid_cmp$se_household[i],
                    grid_cmp$gini_minus_ranger[i], grid_cmp$se_household_vs_ranger[i]))
      }
    }

    insample[[stage_name]] <- tibble(
      stage = stage_name, candidate = best_ids, lambda = unlist(stage_lambda[best_ids]),
      insample_ll = map_dbl(ins, 'tuned'), insample_ll_lambda0 = map_dbl(ins, 'raw'),
      marginal_cv_ll = marg_ll,
      insample_share_entropy_explained = 1 - insample_ll / marg_ll,
      insample_share_lambda0 = 1 - insample_ll_lambda0 / marg_ll,
      cv_share_entropy_explained = stage_tab$share_entropy_explained[match(best_ids, stage_tab$candidate)]
    )
  }

  results <- bind_rows(results)
  insample <- bind_rows(insample)
  checks <- bind_rows(checks)
  write_csv(results, file.path(args$out, 'cv_family_candidates.csv'))
  write_csv(insample, file.path(args$out, 'cv_family_insample.csv'))
  write_csv(bind_rows(row_out), file.path(args$out, 'cv_family_row_ll.csv.gz'))
  if (length(rfsrc_cmp) > 0) {
    write_csv(bind_rows(rfsrc_cmp), file.path(args$out, 'cv_family_rfsrc_split_compare.csv'))
  }
  writeLines(c(
    paste('Families:', paste(families, collapse = ', '), '| compared with:', compare_dir),
    capture.output(print(as.data.frame(checks))), '',
    capture.output(print(as.data.frame(results %>% select(stage, candidate, lambda, lambda_at_boundary,
                                                          share_entropy_explained, diff_vs_winner,
                                                          se_household_vs_winner, diff_vs_best_ranger,
                                                          se_household_vs_best_ranger)), digits = 4)), '',
    capture.output(print(as.data.frame(insample), digits = 4)), '',
    if (length(rfsrc_cmp) > 0) capture.output(print(as.data.frame(bind_rows(rfsrc_cmp)), digits = 4)) else character(0)
  ), file.path(args$out, 'cv_family_summary.txt'))
  cat('\nFamily comparison complete. Outputs in', args$out, '\n')
}



if (!is.null(args$families)) {
  run_family_variants(strsplit(args$families, ',')[[1]], args$compare_dir)
  quit(save = 'no')
}



#------------------------------------------------------------------------------
# Main candidate comparison per stage (E3-E5)
#------------------------------------------------------------------------------

candidate_rows <- list()
winners <- list()
winner_oof <- list()
stage_fold_scores <- list()

main_phase_path <- file.path(args$out, 'cv_main_phase.rds')
resume <- args$resume && file.exists(main_phase_path)
if (resume) {
  cat('Resuming: loading main-phase results from', main_phase_path, '\n')
  mp <- readRDS(main_phase_path)
  winners <- mp$winners; winner_oof <- mp$winner_oof; stage_fold_scores <- mp$stage_fold_scores
  candidate_rows <- split(mp$candidates, mp$candidates$stage)
}

all_fold_scores <- list()
picks_by_rule <- list()
winner_rows <- list()
gaps <- list()
candidate_row_ll <- list()
if (resume) {
  all_fold_scores <- list(mp$all_fold_scores)
  picks_by_rule <- mp$picks_by_rule %||% list()
  winner_rows <- mp$winner_rows
  gaps <- list(mp$gaps)
}

if (!is.null(args$winners_from)) {
  cat('Fixed winners from', args$winners_from, '(no candidate comparison)\n')
  winners <- readRDS(args$winners_from)
  for (stage_name in names(stage_defs)) {
    sd <- stage_defs[[stage_name]]
    cat(sprintf('\n=== Stage %s: %d rows, fixed spec %s ===\n', stage_name, nrow(sd$df),
                winners[[stage_name]]$id %||% winners[[stage_name]]$family))
    oof <- run_oof(sd, winners[[stage_name]])
    winner_oof[[stage_name]] <- oof
    winner_rows[[stage_name]] <- row_ll(sd, oof, winners[[stage_name]]$lambda)
  }
}

for (stage_name in if (resume || !is.null(args$winners_from)) character(0) else names(stage_defs)) {

  sd <- stage_defs[[stage_name]]
  cat(sprintf('\n=== Stage %s: %d rows ===\n', stage_name, nrow(sd$df)))
  sel <- select_stage(stage_name, sd)

  winners[[stage_name]] <- sel$winner
  winner_oof[[stage_name]] <- sel$oof
  stage_fold_scores[[stage_name]] <- sel$scores
  candidate_rows[[stage_name]] <- sel$tab
  all_fold_scores[[stage_name]] <- sel$fold_scores
  picks_by_rule[[stage_name]] <- sel$picks
  winner_rows[[stage_name]] <- sel$rows[[sel$winner_id]]
  gaps[[stage_name]] <- sel$gap
  candidate_row_ll[[stage_name]] <- imap_dfr(sel$rows, ~ rows_long(.x, sd$df$hh_id, sd$df[[sd$weight]],
                                                                   stage = stage_name, candidate = .y))

  best <- sel$tab %>% filter(best)
  cat(sprintf('  -> best %s (LL %.4f); one-SE picks: household %s | NB %s | naive %s | repeat %s; winner (%s rule) %s, lambda %.3f\n',
              best$candidate, best$mean_ll, sel$picks[['household']], sel$picks[['nb']], sel$picks[['naive']],
              sel$picks[['repeat']], args$se_rule, sel$winner_id, sel$winner$lambda))
  cat(sprintf('     gap to runner-up %s: %+.4f (household SE %.4f, NB SE %.4f)\n',
              sel$gap$runner_up, sel$gap$gap_pooled, sel$gap$gap_se_household, sel$gap$gap_se_nb))
  bnd <- sel$tab %>% filter(lambda_at_boundary)
  if (nrow(bnd) > 0) {
    cat('  NOTE: tuned lambda at the grid boundary (', max(lambda_grid), ') for: ',
        paste(bnd$candidate, collapse = ', '), '\n', sep = '')
  }
}

candidates <- bind_rows(candidate_rows)
all_fold_scores <- bind_rows(all_fold_scores)
gaps <- bind_rows(gaps)
write_csv(candidates, file.path(args$out, 'cv_candidates.csv'))
write_csv(all_fold_scores, file.path(args$out, 'cv_candidate_fold_scores.csv'))
write_csv(gaps, file.path(args$out, 'cv_winner_gaps.csv'))
if (length(candidate_row_ll) > 0) {
  write_csv(bind_rows(candidate_row_ll), file.path(args$out, 'cv_candidate_row_ll.csv.gz'))
}
saveRDS(winners, file.path(args$out, 'cv_winner_specs.rds'))
saveRDS(list(candidates = candidates, winners = winners, winner_oof = winner_oof,
             stage_fold_scores = stage_fold_scores, all_fold_scores = all_fold_scores,
             picks_by_rule = picks_by_rule, winner_rows = winner_rows, gaps = gaps),
        file.path(args$out, 'cv_main_phase.rds'))



#------------------------------------------------------------------------------
# E7: in-sample vs held-out, reliability
#------------------------------------------------------------------------------

if (is.null(args$winners_from)) {
cat('\n=== Winners: in-sample vs held-out, reliability ===\n')

# Fits run in forked workers (never in the parent; see OpenMP note at top)
insample_p <- mclapply(names(stage_defs), function(stage_name) {
  sd <- stage_defs[[stage_name]]
  st <- fit_stage_def(sd, sd$df, winners[[stage_name]], seed = 7)
  predict_ecec_stage(st, sd$df)
}, mc.cores = max(2, min(4, args$cores)))
names(insample_p) <- names(stage_defs)

insample <- map_dfr(names(stage_defs), function(stage_name) {
  sd <- stage_defs[[stage_name]]
  spec <- winners[[stage_name]]
  p <- insample_p[[stage_name]]
  if (inherits(p, 'try-error')) stop('in-sample fit failed for stage ', stage_name, ': ', p)
  yi <- match(as.character(sd$df[[sd$outcome]]), sd$levels)
  w <- sd$df[[sd$weight]]
  ll_in <- sum(w * log(pmax(p[cbind(seq_len(nrow(p)), yi)], 1e-12))) / sum(w)
  marg <- candidates %>% filter(stage == stage_name, family == 'marginal') %>% pull(mean_ll)
  cv <- mean(stage_fold_scores[[stage_name]]$ll)
  tibble(stage = stage_name, winner = spec$id, lambda = spec$lambda,
         insample_ll = ll_in, cv_ll = cv, marginal_cv_ll = marg,
         insample_share_entropy_explained = 1 - ll_in / marg,
         cv_share_entropy_explained = 1 - cv / marg)
})
write_csv(insample, file.path(args$out, 'cv_insample_vs_cv.csv'))

reliability <- map(names(stage_defs), function(stage_name) {
  sd <- stage_defs[[stage_name]]
  lam <- winners[[stage_name]]$lambda
  o <- winner_oof[[stage_name]][[1]]
  p <- (1 - lam) * o$model + lam * o$baseline
  p <- p / rowSums(p)
  y <- as.character(sd$df[[sd$outcome]])
  w <- sd$df[[sd$weight]]
  long <- map_dfr(sd$levels, function(lv) {
    tibble(level = lv, p = p[, lv], obs = as.numeric(y == lv), w = w,
           inc_q = ceiling(sd$df$income_pctile / 20),
           emp = as.character(sd$df$employment_choice_pc),
           has_partner = sd$df$has_partner)
  })
  bins <- long %>%
    group_by(level) %>%
    mutate(bin = pmin(floor(p * 10) + 1, 10)) %>%
    group_by(stage = stage_name, level, bin) %>%
    summarise(n = n(), weight = sum(w), mean_pred = sum(w * p) / sum(w), obs_rate = sum(w * obs) / sum(w),
              .groups = 'drop')
  cells <- long %>%
    group_by(stage = stage_name, level, inc_q, emp, has_partner) %>%
    summarise(n = n(), weight = sum(w), mean_pred = sum(w * p) / sum(w), obs_rate = sum(w * obs) / sum(w),
              .groups = 'drop')
  list(bins = bins, cells = cells)
})
write_csv(map_dfr(reliability, 'bins'), file.path(args$out, 'cv_reliability_bins.csv'))
write_csv(map_dfr(reliability, 'cells'), file.path(args$out, 'cv_reliability_cells.csv'))
}



#------------------------------------------------------------------------------
# E7: nested CV for the winning chain
#
# For each outer fold of repeat 1, the whole selection (all candidates,
# lambda tuning, ensemble, one-SE rule) is rerun on the outer training rows
# with one repeat of inner household-grouped folds; the selected spec is
# refit on the outer training rows and scored on the outer test fold. One
# outer repeat only (compute). The gap between this score and the winner's
# main-phase CV score on the same outer folds is the optimism of selecting
# on the CV estimate itself.
#------------------------------------------------------------------------------

nested <- NULL
if (args$nested) {
  cat('\n=== Nested CV (outer: repeat 1,', args$folds, 'folds; inner: 1 repeat,', args$folds, 'folds) ===\n')
  nested <- map_dfr(names(stage_defs), function(stage_name) {
    sd <- stage_defs[[stage_name]]
    outer <- fold_of(sd$df, 1)
    yi <- match(as.character(sd$df[[sd$outcome]]), sd$levels)
    w <- sd$df[[sd$weight]]
    res <- map_dfr(sort(unique(outer)), function(k) {
      t0 <- Sys.time()
      tr <- sd$df[outer != k, , drop = FALSE]
      te_idx <- which(outer == k)
      tr_hh <- sort(unique(tr$hh_id))
      set.seed(5000 + k)
      inner_map <- setNames(sample(rep_len(seq_len(args$folds), length(tr_hh))), tr_hh)
      inner_folds <- list(unname(inner_map[as.character(tr$hh_id)]))
      sel <- select_stage(stage_name, sd, df = tr, folds = inner_folds, verbose = FALSE)
      # Refit in a forked child: mclapply with mc.cores = 1 would run in the
      # parent and initialize OpenMP there (see note at top)
      job <- mcparallel({
        st <- fit_stage_def(sd, tr, sel$winner, seed = 900 + k)
        predict_ecec_stage(st, sd$df[te_idx, , drop = FALSE])
      })
      p <- mccollect(job)[[1]]
      if (inherits(p, 'try-error') || !is.matrix(p)) {
        stop('nested refit failed (stage ', stage_name, ', fold ', k, '): ', as.character(p))
      }
      ll <- log(pmax(p[cbind(seq_along(te_idx), yi[te_idx])], 1e-12))
      cat(sprintf('  %s outer fold %d: selected %s (lambda %.3f), held-out LL %.4f [%.0fs]\n',
                  stage_name, k, sel$winner_id, sel$winner$lambda,
                  sum(w[te_idx] * ll) / sum(w[te_idx]),
                  as.numeric(difftime(Sys.time(), t0, units = 'secs'))))
      tibble(stage = stage_name, k = k, selected = sel$winner_id, lambda = sel$winner$lambda,
             nested_ll = sum(w[te_idx] * ll) / sum(w[te_idx]), weight = sum(w[te_idx]))
    })
    main_r1 <- stage_fold_scores[[stage_name]] %>% filter(r == 1)
    marg_r1 <- all_fold_scores %>% filter(stage == stage_name, candidate == 'marginal', r == 1)
    res %>%
      left_join(main_r1 %>% select(k, main_cv_ll = ll), by = 'k') %>%
      left_join(marg_r1 %>% select(k, marginal_ll = ll), by = 'k')
  })
  write_csv(nested, file.path(args$out, 'cv_nested.csv'))
  nested_summary <- nested %>%
    group_by(stage) %>%
    summarise(
      nested_ll   = mean(nested_ll),
      main_cv_ll  = mean(main_cv_ll),
      optimism    = main_cv_ll - nested_ll,
      nested_share_entropy_explained = 1 - nested_ll / mean(marginal_ll),
      selections  = paste(unique(selected), collapse = '; '),
      .groups = 'drop'
    )
  print(as.data.frame(nested_summary), digits = 4)
}



#------------------------------------------------------------------------------
# E6: structural challengers (winning specs, same folds)
#------------------------------------------------------------------------------

cat('\n=== Structural challengers ===\n')

challenger_rows <- list()

challenger_row_ll <- list()

compare_variant <- function(label, stage_name, v_rows, d_rows, hh, w, folds) {

  #----------------------------------------------------------------------------
  # Paired comparison of a variant against the default from per-row
  # out-of-fold log-likelihoods: pooled weighted mean difference with the
  # household-level paired SE (verdict), plus the Nadeau-Bengio, naive and
  # repeat-level SEs on fold means. Per-row values are kept for saving.
  #
  # Params:
  #   - label (chr): comparison label
  #   - stage_name (chr): stage or 'pair'
  #   - v_rows, d_rows (matrix): per-row log-likelihoods, rows x repeats
  #   - hh (vector): household id per row
  #   - w (num vec): row weights
  #   - folds (list): fold vectors per repeat
  #
  # Returns: (df) one-row summary (positive diff = variant better)
  #----------------------------------------------------------------------------

  h <- household_diff(v_rows, d_rows, hh, w)
  v <- fold_means(v_rows, folds, w) %>% arrange(r, k)
  d <- fold_means(d_rows, folds, w) %>% arrange(r, k)
  dd <- tibble(r = d$r, k = d$k, d = v$ll - d$ll)
  row <- tibble(
    comparison = label, stage = stage_name,
    default_ll = sum(w * rowMeans(d_rows)) / sum(w), variant_ll = sum(w * rowMeans(v_rows)) / sum(w),
    diff = h$delta, se_household = h$se, se_nb = paired_se(dd, 'nb', length(unique(folds[[1]]))),
    se_naive = paired_se(dd, 'naive', length(unique(folds[[1]]))),
    se_repeat = paired_se(dd, 'repeat', length(unique(folds[[1]]))),
    n_households = h$n_households,
    verdict = case_when(h$delta > h$se  ~ 'variant better (> 1 household SE)',
                        -h$delta > h$se ~ 'default better (> 1 household SE)',
                        TRUE            ~ 'within 1 household SE')
  )
  challenger_row_ll[[length(challenger_row_ll) + 1]] <<- bind_rows(
    rows_long(v_rows, hh, w, comparison = label, stage = stage_name, arm = 'variant'),
    rows_long(d_rows, hh, w, comparison = label, stage = stage_name, arm = 'default')
  )
  cat(sprintf('  %-50s diff %+.4f (household SE %.4f, NB SE %.4f) %s\n',
              label, row$diff, row$se_household, row$se_nb, row$verdict))
  row
}

compare_stage_variant <- function(label, stage_name, sd, oof, lambda) {

  #----------------------------------------------------------------------------
  # compare_variant() for a stage-level variant against the stage winner.
  #
  # Params:
  #   - label (chr), stage_name (chr): comparison and stage
  #   - sd (list): stage definition (rows aligned with the winner's)
  #   - oof (list): variant run_oof() output
  #   - lambda (num): shrinkage applied to the variant
  #
  # Returns: (df) one-row summary
  #----------------------------------------------------------------------------

  compare_variant(label, stage_name, row_ll(sd, oof, lambda), winner_rows[[stage_name]],
                  sd$df$hh_id, sd$df[[sd$weight]], make_folds(sd$df))
}

# Split fits by a grouping variable (each subset gets its own model)
split_fit_fun <- function(sd, spec, split_var) {
  function(tr, te, seed) {
    out_m <- matrix(NA_real_, nrow(te), length(sd$levels), dimnames = list(NULL, sd$levels))
    out_b <- out_m
    for (g in unique(te[[split_var]])) {
      trg <- tr[tr[[split_var]] == g, , drop = FALSE]
      sel <- te[[split_var]] == g
      st <- fit_stage_def(sd, trg, spec, seed)
      pr <- predict_ecec_stage(st, te[sel, , drop = FALSE], raw = TRUE)
      out_m[sel, ] <- pr$model
      out_b[sel, ] <- pr$baseline
    }
    list(model = out_m, baseline = out_b)
  }
}

# D1: split vs pooled parent counts (A, B)
for (stage_name in c('A', 'B')) {
  sd <- stage_defs[[stage_name]]
  spec <- winners[[stage_name]]
  oof <- run_oof(sd, spec, fit_fun = split_fit_fun(sd, spec, 'has_partner'))
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D1 split by parent count (vs pooled)', stage_name, sd, oof, spec$lambda)
}

# D2: split vs pooled family sizes (A)
{
  sd <- stage_defs$A
  sd$df <- sd$df %>% mutate(.multi = as.integer(m >= 2))
  spec <- winners$A
  oof <- run_oof(sd, spec, fit_fun = split_fit_fun(sd, spec, '.multi'))
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D2 split only-children vs siblings (vs pooled)', 'A', sd, oof, spec$lambda)
}

# D2: add the sibling-age features back (A; dropped from production Nov 12,
# 2026). build_ecec_features() still computes them
{
  sd <- stage_defs$A
  add <- setdiff(specs$sibling_age_features, sd$features)
  if (length(add) > 0) {
    sd_add <- sd; sd_add$features <- c(sd$features, add)
    spec <- winners$A
    oof <- run_oof(sd_add, spec)
    challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
      'D2 add sib_age_min / sib_age_max', 'A', sd, oof, spec$lambda)
  } else {
    cat('  (sibling ages already in Stage A; challenger skipped)\n')
  }
}

# D2 (Dec 19, 2026): child race/ethnicity, child Hispanic origin, mother's
# education, and race + education together, added to Stage A
for (ch in list(list(label = 'D2 add race_eth (child race x Hispanic origin)', add = 'race_eth'),
                list(label = 'D2 add child_hispanic', add = 'child_hispanic'),
                list(label = 'D2 add mom_educ (mother\'s education)', add = 'mom_educ'),
                list(label = 'D2 add race_eth + mom_educ', add = c('race_eth', 'mom_educ')))) {
  sd <- stage_defs$A
  if (!all(ch$add %in% names(sd$df))) {
    cat('  (', ch$label, ': feature columns missing; skipped)\n')
    next
  }
  sd_add <- sd; sd_add$features <- c(sd$features, ch$add)
  spec <- winners$A
  oof <- run_oof(sd_add, spec)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(ch$label, 'A', sd, oof, spec$lambda)
}

# D2: add the grandparent-in-household flag (gp; v2-dev's care forests used
# it, the chain does not)
if ('gp' %in% names(stage_defs$A$df)) {
  sd <- stage_defs$A
  sd_add <- sd; sd_add$features <- c(sd$features, 'gp')
  sd_add$df <- sd_add$df %>% mutate(gp = factor(as.character(gp)))
  spec <- winners$A
  oof <- run_oof(sd_add, spec)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D2 add gp (grandparent in household)', 'A', sd, oof, spec$lambda)
}

# D2: NSECE partner employment at the ACS 35-hour line instead of the
# per-survey caregiver line (A)
{
  alt <- build_ecec_features(nsece$children, nsece$parent_units, nsece$households,
                             nsece$household_members, nsece$enrollment,
                             income_pctiles, 'NSECE (partner line 35)', is_nsece = TRUE,
                             pt_line = nsece_pt_line, partner_pt_line = 35)
  sd <- stage_defs$A
  sd_alt <- sd
  k_sd  <- paste(sd$df$hh_id, sd$df$parent_unit_id, sd$df$child_id)
  k_alt <- paste(alt$hh_id, alt$parent_unit_id, alt$child_id)
  sd_alt$df$partner_employment <- alt$partner_employment[match(k_sd, k_alt)]
  spec <- winners$A
  oof <- run_oof(sd_alt, spec)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D2 NSECE partner line 35 (vs per-survey line)', 'A', sd, oof, spec$lambda)
}

#--------------------------------------------------------------------------
# D3: ordering, scored on the whole-pair log-likelihood of held-out pairs
#--------------------------------------------------------------------------

# Child-level OOF log-probabilities of observed type and hours (winners)
child_ll <- function(r) {
  sdA <- stage_defs$A; sdC <- stage_defs$C1
  pa <- with(winner_oof$A[[r]], (1 - winners$A$lambda) * model + winners$A$lambda * baseline)
  pa <- pa / rowSums(pa)
  la <- log(pmax(pa[cbind(seq_len(nrow(pa)), match(as.character(sdA$df$ecec_type), sdA$levels))], 1e-12))
  pc <- with(winner_oof$C1[[r]], (1 - winners$C1$lambda) * model + winners$C1$lambda * baseline)
  pc <- pc / rowSums(pc)
  lc <- log(pmax(pc[cbind(seq_len(nrow(pc)), match(as.character(sdC$df$ecec_hours), sdC$levels))], 1e-12))
  keyA <- paste(sdA$df$hh_id, sdA$df$parent_unit_id, sdA$df$child_id)
  keyC <- paste(sdC$df$hh_id, sdC$df$parent_unit_id, sdC$df$child_id)
  out <- setNames(la, keyA)
  out[keyC] <- out[keyC] + lc
  out
}

# Whole-pair OOF log-likelihood of one conditioning order, keyed by pair
# (hh, unit, older id, younger id). Older-first: A(o) C1(o) B C2; younger-
# first: A(y) C1(y) BR C2R. Both stage tables keep child_id_o / child_id_y as
# the real older / younger child
order_ll <- function(r, b_name, c2_name, cond_id) {
  cl <- child_ll(r)
  sdB <- stage_defs[[b_name]]; sdC2 <- stage_defs[[c2_name]]
  wB <- winners[[b_name]]; wC2 <- winners[[c2_name]]
  pb <- with(winner_oof[[b_name]][[r]], (1 - wB$lambda) * model + wB$lambda * baseline); pb <- pb / rowSums(pb)
  lb <- log(pmax(pb[cbind(seq_len(nrow(pb)), match(as.character(sdB$df$ecec_type_y), sdB$levels))], 1e-12))
  pc2 <- with(winner_oof[[c2_name]][[r]], (1 - wC2$lambda) * model + wC2$lambda * baseline); pc2 <- pc2 / rowSums(pc2)
  lc2 <- log(pmax(pc2[cbind(seq_len(nrow(pc2)), match(as.character(sdC2$df$ecec_hours_y), sdC2$levels))], 1e-12))
  keyB <- paste(sdB$df$hh_id, sdB$df$parent_unit_id, sdB$df$child_id_o, sdB$df$child_id_y)
  keyC2 <- paste(sdC2$df$hh_id, sdC2$df$parent_unit_id, sdC2$df$child_id_o, sdC2$df$child_id_y)
  out <- setNames(lb + cl[paste(sdB$df$hh_id, sdB$df$parent_unit_id, sdB$df[[cond_id]])], keyB)
  out[keyC2] <- out[keyC2] + lc2
  out
}

# Default (since Nov 12, 2026): symmetric average of the two orders.
# Challengers: each order alone
{
  sdB <- stage_defs$B
  key_pair <- paste(sdB$df$hh_id, sdB$df$parent_unit_id, sdB$df$child_id_o, sdB$df$child_id_y)
  w_pair <- sdB$df$pair_weight

  pair_scores <- map(seq_len(args$repeats), function(r) {
    ll_old <- order_ll(r, 'B', 'C2', 'child_id_o')[key_pair]
    ll_young <- order_ll(r, 'BR', 'C2R', 'child_id_y')[key_pair]
    ll_sym <- log(0.5 * exp(ll_old) + 0.5 * exp(ll_young))
    list(old = unname(ll_old), young = unname(ll_young), sym = unname(ll_sym))
  })
  # Per-pair whole-pair log-likelihood (A + C1 + B + C2), pairs x repeats
  old_m <- sapply(pair_scores, `[[`, 'old'); young_m <- sapply(pair_scores, `[[`, 'young')
  sym_m <- sapply(pair_scores, `[[`, 'sym')
  if (anyNA(old_m) || anyNA(young_m)) {
    stop('D3: missing pair log-likelihoods; B / BR rows are not aligned.')
  }
  pair_folds <- make_folds(sdB$df)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_variant(
    'D3 older-first only (vs symmetric average), whole pair', 'pair', old_m, sym_m, sdB$df$hh_id, w_pair, pair_folds)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_variant(
    'D3 younger-first only (vs symmetric average), whole pair', 'pair', young_m, sym_m, sdB$df$hh_id, w_pair, pair_folds)
}

#--------------------------------------------------------------------------
# D5: stacked role-flag hours model (scored on C2 rows)
#--------------------------------------------------------------------------

{
  sdC1 <- stage_defs$C1; sdC2 <- stage_defs$C2
  first_rows <- sdC1$df %>%
    transmute(hh_id, parent_unit_id, across(all_of(feats$A)),
              age_y = PLACEHOLDER_SIB_AGE, male_y = -1L,
              older_type = factor('no_sibling', levels = c(specs$types, 'no_sibling')),
              older_hours = factor('no_sibling', levels = c(ECEC_HOURS_OUTCOME_LEVELS, 'no_sibling')),
              own_type = ecec_type, hours = ecec_hours, w = child_weight, role = 0L, .row = NA_integer_)
  second_rows <- sdC2$df %>%
    mutate(.row = row_number()) %>%
    transmute(hh_id, parent_unit_id, across(all_of(feats$A)), age_y, male_y,
              older_type = factor(as.character(older_type), levels = c(specs$types, 'no_sibling')),
              older_hours = factor(as.character(older_hours), levels = c(ECEC_HOURS_OUTCOME_LEVELS, 'no_sibling')),
              own_type = ecec_type_y, hours = ecec_hours_y, w = pair_weight, role = 1L, .row)
  stacked <- bind_rows(first_rows, second_rows)
  sd_stack <- list(df = stacked, outcome = 'hours',
                   features = c(feats$A, 'age_y', 'male_y', 'older_type', 'older_hours', 'own_type', 'role'),
                   weight = 'w', levels = specs$hours_levels, baseline_by = 'own_type')
  stack_fit <- function(tr, te, seed) {
    # Train on stacked rows, predict only the held-out second-role rows
    st <- fit_stage_def(sd_stack, tr, winners$C2, seed)
    te2 <- te
    predict_ecec_stage(st, te2, raw = TRUE)
  }
  oof_stack <- run_oof(sd_stack, winners$C2, fit_fun = stack_fit)
  # Keep second-role rows, aligned to C2 order
  sel <- which(stacked$role == 1L)
  ord <- stacked$.row[sel]
  oof_stack_c2 <- map(oof_stack, ~ list(model = .x$model[sel, , drop = FALSE][order(ord), , drop = FALSE],
                                        baseline = .x$baseline[sel, , drop = FALSE][order(ord), , drop = FALSE]))
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D5 stacked role-flag hours model (vs separate C2)', 'C2', sdC2, oof_stack_c2, winners$C2$lambda)
}

#--------------------------------------------------------------------------
# D5: stacked predictions (C1 -> C2 and A -> B), out-of-fold inputs
#--------------------------------------------------------------------------

stacked_pred_fit <- function(sd_target, sd_source, spec_target, spec_source, make_inputs, input_names) {

  #----------------------------------------------------------------------------
  # Build a fit_fun where the target stage gets the source stage's predicted
  # probabilities as extra features. Training rows get inner out-of-fold
  # source predictions (5 inner household folds within the outer training
  # set); test rows get source predictions from a fit on the full outer
  # training set.
  #
  # Params:
  #   - sd_target, sd_source (list): stage definitions
  #   - spec_target, spec_source (list): winning specs
  #   - make_inputs (function(source_stage, target_rows)): returns a matrix
  #     of source predictions for target rows
  #   - input_names (chr vec): names of the added feature columns
  #
  # Returns: (function) fit_fun(tr, te, seed) for run_oof()
  #----------------------------------------------------------------------------

  function(tr, te, seed) {
    src_df <- sd_source$df
    tr_hh <- unique(tr$hh_id)
    src_tr <- src_df[src_df$hh_id %in% tr_hh, , drop = FALSE]

    # Inner OOF source predictions for target training rows
    set.seed(seed)
    inner <- setNames(sample(rep_len(1:5, length(tr_hh))), tr_hh)
    tr_inputs <- matrix(NA_real_, nrow(tr), length(input_names))
    for (j in 1:5) {
      st_j <- fit_stage_def(sd_source, src_tr[inner[as.character(src_tr$hh_id)] != j, , drop = FALSE], spec_source, seed + j)
      sel <- inner[as.character(tr$hh_id)] == j
      if (any(sel)) tr_inputs[sel, ] <- make_inputs(st_j, tr[sel, , drop = FALSE])
    }
    st_full <- fit_stage_def(sd_source, src_tr, spec_source, seed)
    te_inputs <- make_inputs(st_full, te)

    tr2 <- tr; te2 <- te
    for (j in seq_along(input_names)) {
      tr2[[input_names[j]]] <- tr_inputs[, j]
      te2[[input_names[j]]] <- te_inputs[, j]
    }
    st <- fit_stage_def(sd_target, tr2, spec_target, seed, features = c(sd_target$features, input_names))
    predict_ecec_stage(st, te2, raw = TRUE)
  }
}

{
  # C1 -> C2: C1's first-role P(ft) for the younger child at its own type
  younger_child_rows <- function(rows) {
    rows %>%
      select(hh_id, parent_unit_id, child_id = child_id_y, ecec_type = ecec_type_y) %>%
      left_join(child_features %>% select(hh_id, parent_unit_id, child_id, all_of(feats$A)),
                by = c('hh_id', 'parent_unit_id', 'child_id')) %>%
      mutate(ecec_type = factor(as.character(ecec_type), levels = specs$hours_types))
  }
  mk_c1 <- function(st, rows) {
    p <- predict_ecec_stage(st, younger_child_rows(rows))
    matrix(p[, 'ft'], ncol = 1)
  }
  ff <- stacked_pred_fit(stage_defs$C2, stage_defs$C1, winners$C2, winners$C1, mk_c1, 'c1_pred_ft')
  oof <- run_oof(stage_defs$C2, winners$C2, fit_fun = ff)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D5 stacked prediction C1 -> C2 (vs separate C2)', 'C2', stage_defs$C2, oof, winners$C2$lambda)

  # A -> B: Stage A's type distribution for the younger child
  a_names <- paste0('a_pred_', make.names(specs$types))
  mk_a <- function(st, rows) {
    yr <- rows %>%
      select(hh_id, parent_unit_id, child_id = child_id_y) %>%
      left_join(child_features %>% select(hh_id, parent_unit_id, child_id, all_of(feats$A)),
                by = c('hh_id', 'parent_unit_id', 'child_id'))
    predict_ecec_stage(st, yr)
  }
  ff <- stacked_pred_fit(stage_defs$B, stage_defs$A, winners$B, winners$A, mk_a, a_names)
  oof <- run_oof(stage_defs$B, winners$B, fit_fun = ff)
  challenger_rows[[length(challenger_rows) + 1]] <- compare_stage_variant(
    'D5 stacked prediction A -> B (vs separate B)', 'B', stage_defs$B, oof, winners$B$lambda)
}

challengers <- bind_rows(challenger_rows)
write_csv(challengers, file.path(args$out, 'cv_challengers.csv'))
write_csv(bind_rows(challenger_row_ll), file.path(args$out, 'cv_challenger_row_ll.csv.gz'))



#------------------------------------------------------------------------------
# Summary
#------------------------------------------------------------------------------

# --winners-from runs have no candidate tables: write the challengers and stop
if (!is.null(args$winners_from)) {
  writeLines(c('ECEC imputation challenger-only run (--winners-from)',
               paste('Generated:', Sys.time()), paste('NSECE data:', data_dir),
               paste('Fixed specs:', args$winners_from), '', 'Structural challengers:',
               capture.output(print(as.data.frame(challengers), digits = 4))),
             file.path(args$out, 'cv_summary.txt'))
  cat('\nChallenger-only run complete:', args$out, '\n')
  quit(save = 'no')
}

picks_tab <- imap_dfr(picks_by_rule, ~ tibble(stage = .y, pick_household = .x[['household']] %||% NA_character_,
                                              pick_nb = .x[['nb']], pick_naive = .x[['naive']],
                                              pick_repeat = .x[['repeat']]))

winners_tab <- candidates %>%
  filter(selected) %>%
  select(stage, candidate, family, lambda, mean_ll, share_entropy_explained, brier) %>%
  left_join(candidates %>% filter(best) %>% select(stage, best_candidate = candidate, best_ll = mean_ll), by = 'stage') %>%
  left_join(candidates %>% filter(family == 'marginal') %>% select(stage, marginal_ll = mean_ll), by = 'stage') %>%
  left_join(candidates %>% filter(family == 'baseline') %>% select(stage, baseline_ll = mean_ll), by = 'stage') %>%
  left_join(picks_tab, by = 'stage') %>%
  left_join(gaps %>% select(stage, runner_up, gap_pooled, gap_se_household, gap_se_nb), by = 'stage') %>%
  mutate(se_rule = args$se_rule)
write_csv(winners_tab, file.path(args$out, 'cv_winners.csv'))

boundary_tab <- candidates %>% filter(lambda_at_boundary) %>% select(stage, candidate, lambda, mean_ll)

summary_lines <- c(
  'ECEC imputation CV harness summary',
  paste('Generated:', format(Sys.time())),
  paste('NSECE data:', data_dir),
  sprintf('Folds: %d x %d repeats (household-grouped); quick = %s', args$folds, args$repeats, args$quick),
  sprintf('Training rows: A %d | C1 %d | B %d | C2 %d',
          nrow(training$A), nrow(training$C1), nrow(training$B), nrow(training$C2)),
  '',
  'Winners (one-SE rule):',
  capture.output(print(as.data.frame(winners_tab), digits = 4)),
  '',
  paste('One-SE picks by SE rule (winner uses', args$se_rule, '):'),
  capture.output(print(as.data.frame(picks_tab))),
  '',
  'Gap from each winner to the runner-up (positive = winner better):',
  capture.output(print(as.data.frame(gaps), digits = 4)),
  '',
  'Candidates with tuned lambda at the grid boundary:',
  if (nrow(boundary_tab) > 0) capture.output(print(as.data.frame(boundary_tab), digits = 4)) else '  (none)',
  '',
  'In-sample vs held-out:',
  capture.output(print(as.data.frame(insample), digits = 4)),
  '',
  'Nested CV (winning chain, one outer repeat):',
  if (!is.null(nested)) capture.output(print(as.data.frame(nested_summary), digits = 4)) else '  (skipped)',
  '',
  'Structural challengers (positive diff = variant better):',
  capture.output(print(as.data.frame(challengers), digits = 4))
)
writeLines(summary_lines, file.path(args$out, 'cv_summary.txt'))
cat('\n', paste(summary_lines, collapse = '\n'), '\n')
cat('\nHarness complete. Outputs in', args$out, '\n')
