# ECEC care-choice imputation: process memo and rerun prompt (2024 NSECE + ACS)

*Written Nov 12, 2026, at the end of the imputation-model review on branch `rf_calib_revisions`; updated Nov 20, 2026 with the v4 harness on the merged Home-Based data (1.3a), seed-ensemble boosting and the price-wedge forest change (1.6). The second half is a prompt to give Claude when the model moves to the 2024 data. Everything below describes the 2019 work unless it says otherwise.*

---

## Part 1. What the imputation step does and how it was settled

### Purpose

1b imputes **actual** care choices for every ACS child under five, given observed characteristics and **observed** employment. The models are trained on the NSECE household survey. The outputs are:
- per-child marginal probabilities over 13 classes (Parent Only plus 6 care types × part-time/full-time; since Nov 2026 Paid and Unpaid Home-Based are one 'Home-Based' type, merged from branch `home_based_merge`);
- a joint distribution over 169 cells for every pair of under-5 siblings in a parent unit.

Calibration (2a) inverts these probabilities into utility parameters.

The ACS employment model and counterfactual-employment imputation were dropped (team decision, Nov 2026) because of selection on unobservables. Calibration must therefore be redesigned (see Part 1.9). The branch's 2a stops with an explicit error until then.

### 1.1 The chain (pinned decisions D1–D6)

A family's care is factored into four stages. Each is fit separately on NSECE, and the chain's log-likelihood is the sum of the stage log-likelihoods.

| Stage | Models | Training rows | Weight |
|---|---|---|---|
| A | P(type of child) | every under-5 child in a parent unit | child weight |
| C1 | P(full-time vs part-time \| own type), first role | Stage A rows in non-parental care | child weight |
| B | P(younger child's type \| older child's type and hours) | every pair of under-5 siblings in the parent unit, ordered older to younger | (w_i + w_j)/(m − 1) |
| C2 | P(younger child full-time vs part-time \| younger type, older type and hours) | Stage B pairs with the younger child in non-parental care | pair weight |

- **Pair joint:** A(older) · C1(older) · B · C2. It is written youngest-first (`child_id_1` = younger) to match 3b's `arrange(age, child_id)`. A unit test covers the transpose.
- **D1. One pooled model across 1- and 2-parent units.** Zero-parent children are excluded, pending a separate follow-up.
- **Features (Stage A):** age, male, `income_pctile`, `n_members`, region, `has_partner`, `p.age_pc`, `p.age_partner` (placeholder for single parents), `single_father`, `employment_choice_pc` (none/pt/ft), `partner_employment` (no_partner/none/pt/ft), `n_under5` (1/2/3+). The sibling-age features (`sib_age_min`/`sib_age_max` over the **real** family's other under-5s, with placeholder −1 for only children) were dropped on Nov 12, 2026 (see 1.6).
- **All factors are unordered** (ranger `respect.unordered.factors = 'partition'`; one-hot elsewhere). This was a deliberate uniformity choice.
- **D2. Stage A is a single child-level model** over all under-5s, with no censoring to the two youngest.
- **D3. Older-first conditioning,** replaced on Nov 12, 2026 by the symmetric average of the older-first and younger-first chains (see 1.6). Ties in age are broken by `child_id`.
- **D4. Stage B trains on all pairs** `choose(m, 2)`. Its features are the older child's full Stage A vector, the younger child's age and sex, `older_type`, and `older_hours`.
- **D5. Hours are two binary models (C1, C2),** each pooled over the 6 non-parental types with own type as a feature.
- **D6. Storage:**
  - long pair-keyed joint file covering every under-5 pair per ACS parent unit;
  - a single `p_joint` column;
  - the 2a fallback to independent marginals is now a hard `stop()`.

Code lives in `src/shared_functions/`:
- features, pairs and design: `build_ecec_features.R`, `build_ecec_pairs.R`, `build_ecec_design.R`
- fitting and prediction: `fit_ecec_stage.R`, `predict_ecec_stage.R`, `fit_ecec_chain.R`, `predict_ecec_chain.R`
- specs: `get_ecec_imputation_specs.R`, `get_ecec_production_specs()`

1b calls the chain. The tests are in `tests/testthat/test_ecec_chain.R`.

### 1.2 Model selection harness (RF item 2, E1–E8)

The harness is `tests/analyze_ecec_imputation_cv.R`; its usage is in the header and the README.

- **Folds:** grouped by `hh_id`, 5 folds × 5 repeats, identical across stages and candidates so comparisons are paired. Survey weights are used in training and in held-out scoring.
- **Metric:** weighted held-out log-likelihood, reported as **share of entropy explained**, 1 − LL_model / LL_marginal. It can be negative out of sample; negative means overconfidence. Brier score and reliability tables are secondary.
- **Candidates per stage:**
  - marginal and a baseline (cross-tab);
  - ranger: `min.node.size` 5–160 × `mtry` 2/4/6/all, 1,000 trees, weighted bootstrap with replacement via `case.weights`;
  - glmnet: alpha 0/0.5/1 with splines and interactions;
  - xgboost: depth 2/3/4, eta 0.05, `min_child_weight` 1/5/20, rounds by early stopping (since Nov 12, 2026: household-grouped 5-fold `xgb.cv` inside each training fold);
  - an ensemble of the best forest and the best glmnet.
- **Shrinkage:** p = (1 − λ)·p_model + λ·p_baseline, with λ tuned in CV on the grid {0, .005, .01, .02, .05, .1, .2, .3, .5}. Check the boundary flag.
- **Selection:** the best mean score, then the one-SE rule with simplicity order marginal < baseline < glmnet < xgboost < ranger < ensemble.
- **The SE used by the one-SE rule (default) is the household-level paired SE.** It is a linearized ratio over households: D_h = (1/R) Σ_r Σ_{i∈h} w_i (ℓ_b − ℓ_c), and SE = √(n_h/(n_h − 1) · Σ(D_h − ΔW_h)²) / ΣW_h.
  - Nadeau–Bengio is reported alongside.
  - Repeat-level and naive fold SEs are wrong: they understate the SE by about 10–25×, because repeats reuse the same households. An earlier round used them, and that inflated every "N SE" claim.
  - Known limitation: the household SE ignores NSECE PSU clustering.
- **Structural challengers** (D1–D5 alternatives) run on the same folds.
- **Nested CV** for the winning chain.
- **Per-row out-of-fold log-likelihoods are saved**, so later comparisons can be paired without refitting (`--families … --compare-dir`).

### 1.3 Results on 2019 data (v3, household SE)

Shares are held-out share of entropy explained; in-sample shares are in parentheses.

| Stage | Winner (production) | Winner share | Runner-up | Best ranger |
|---|---|---|---|---|
| A | xgboost d2 mcw20, λ 0 | 0.154 (0.225) | xgb d2 mcw5: 0.153 (0.231) | n160 m4: 0.148 (0.294), −0.011 (SE 0.004) |
| C1 | xgboost d2 mcw5, λ 0 | 0.168 (0.250) | ensemble: 0.169 (0.309), not selected (simplicity) | n80 m4 λ .005: 0.167 (0.383) |
| B | xgboost d2 mcw5, λ 0.2 | 0.507 (0.674) | xgb d3: 0.506 (0.714) | n5 m6 λ 0.5: 0.484 (0.773; 0.885 at λ 0), −0.028 (SE 0.010) |
| C2 | ranger n40 m19, λ 0.05 | 0.459 (0.668) | ranger n80: 0.453 (0.628) | itself |

- **Every winner is within about 1.7 SE of its runner-up.** Under the Nadeau–Bengio SE rule, B picks the glmnet lasso.
- **Nested-CV optimism** is about 0 for A and C1 and 0.02–0.03 for B and C2.
- **Boosting split structure:**
  - A: caregiver employment (none vs. working) carries 39% of gain, then income and child age.
  - C1: caregiver × partner employment.
  - B: `older_type` carries 59% of gain, with employment × `older_type` the top interaction.

**Structural challengers** (variant − default; positive means the variant is better; household SE):

| Comparison | Difference (household SE) |
|---|---|
| D1 split by parent count, Stage A | −0.008 (0.003) |
| D1 split by parent count, Stage B | −0.015 (0.006) |
| D2 split only children vs. siblings | −0.012 (0.005) |
| D2 drop sibling-age features | +0.0008 (0.0008), no evidence either way |
| D3 younger-first | +0.005 (0.017) |
| **D3 symmetric average** ½[A(o)B(y\|o) + A(y)B(o\|y)] | **+0.026 (0.009), about 2.8 SE** |
| D5 stacked role-flag hours | −0.047 |
| D5 stacked prediction C1 → C2 | −0.003 |
| D5 stacked prediction A → B | −0.008 |

### 1.3a Results on 2019 data after the Home-Based merge (v4, Nov 13, 2026)

Run: `~/claude_scratch/rfcv/cv_full_v4/` on the rebuilt NSECE (merged Home-Based, 13 classes; tables identical to interface `202611122217`). Household-SE one-SE rule, 5×5 folds, grf and xgboost_rf in the main grid, rfsrc excluded (`--exclude-families rfsrc`; see 1.4). BR and C2R are selected as stages of their own for the first time. Shares are held-out (in-sample in parentheses).

| Stage | v4 pick (production) | Share | Best candidate (gap, household SE) | Best ranger | NB pick | v3 pick (share) |
|---|---|---|---|---|---|---|
| A | xgboost d2 mcw20, λ 0 | 0.156 (0.225) | itself | n160 m4: 0.151 | same | xgboost d2 mcw20 (0.154) |
| C1 | xgboost d3 mcw1, λ 0.02 | 0.175 (0.292) | itself | n160 m4: 0.171 | same | xgboost d2 mcw5 (0.168) |
| B | glmnet lasso + interactions, λ 0.2 | 0.503 (0.567) | xgboost d3 mcw5: 0.510 (0.0085, SE 0.0088) | n5 m6 λ 0.5 (boundary): 0.490 | same | xgboost d2 mcw5 (0.507) |
| C2 | xgboost d2 mcw1, λ 0 | 0.447 (0.627) | ranger n40 m17: 0.458 (0.0065, SE 0.0107) | n40 m17 | **ranger n40 m17** | ranger n40 m19 (0.459) |
| BR | xgboost d2 mcw5, λ 0.3 | 0.408 (0.496) | itself | n5 m6 λ 0.5 (boundary): 0.395 | same | (copied B) |
| C2R | ranger n20 m17, λ 0.05 | 0.396 (0.724) | itself | itself | **xgboost d4 mcw1** | (copied C2) |

- **The NB rule disagrees on C2 and C2R.** The household rule is the pre-committed default and was followed.
- **Every pick is within about 1 household SE of the stage's best candidate.** B and C2 go to the simpler family under the one-SE rule. The selection is not well determined, but the downstream shares barely move (below).
- **Nested-CV optimism** is 0.005–0.011 for A, C1, B, BR and C2, and 0.031 for C2R. The C2R ranger also has the largest in-sample gap (0.72 vs 0.40).
- **B and BR ranger candidates all sit at λ = 0.5**, the grid boundary, as in v3.

**Structural challengers (v4; variant − default, household SE):**

| Comparison | Difference (SE) | Decision |
|---|---|---|
| D1 split by parent count, A / B | −0.008 (0.003) / −0.005 (0.007) | keep pooled |
| D2 split only children vs. siblings | −0.008 (0.005) | keep pooled |
| D2 add sibling-age features | −0.0003 (0.0007) | stay dropped |
| D3 older-first only vs. symmetric | −0.032 (0.010), 3.2 SE | **keep symmetric average** |
| D3 younger-first only vs. symmetric | −0.020 (0.009) | keep symmetric |
| D5 stacked role-flag hours | +0.009 (0.012) | no |
| D5 stacked prediction C1 → C2 | +0.008 (0.006, NB 0.013) | +1.27 household SE but < 1 NB SE: fails the 2-SE rule; not adopted |
| D5 stacked prediction A → B | −0.001 (0.004) | no |

**Downstream (imputed full ACS, interface `202611201556` vs. the previous `202611101934`, old Paid/Unpaid merged; NSECE observed alongside):**

- **Aggregate type shares are unchanged** to within 0.2pp: Parent Only 47.5 vs. 47.5 (NSECE 52.2); Home-Based 5.1 vs. 5.2 (NSECE 4.3).
  - By child age, every cell moves by at most 0.3pp. Parent Only by age 0–4 is 58.0/52.1/49.7/43.3/36.3 (NSECE 67.7/58.3/53.0/47.0/38.3). The under-prediction of Parent Only for infants is unchanged.
  - Type shares come from Stage A alone, whose spec did not change, so they are identical between the merged run with old specs (`202611122217`) and with v4 specs.
- **The employment gradient is unchanged.** Parent Only is 25.7 / 37.4 / 76.8 for full-time / part-time / not-working caregivers (previous 25.6 / 37.8 / 76.8; NSECE 24.4 / 36.6 / 78.2).
- **Sibling concordance rose.** Same type 73.9% vs. 73.0% previously (73.5% with the merged code and old specs; NSECE 78.0%). Same type and hours: 71.2% vs. 70.3% (NSECE 77.1%). The full-time-caregiver gap is still the largest: 69.0% vs. 67.3%.
- **Seed noise** (5-seed ensembles; see 1.6): per-child TV between independent ensembles is 0.009–0.012 and per-pair TV 0.011–0.013. Single-seed fits on the same data give 0.021–0.027 / 0.022–0.032.

### 1.4 Forest variants tested (none adopted)

| Variant | Result |
|---|---|
| **Honest forest** (`grf::probability_forest`; weights in estimation, clustered by `hh_id`) | Worse than ranger in every stage: A −0.012, C1 −0.009, B −0.018, C2 −0.023. B still needs λ at the 0.5 cap. |
| **xgboost RF mode, 1 round** (500 parallel trees, log-loss splits) | Worse than ranger everywhere. Leaf values are one damped Newton step from the marginal, not frequencies. |
| **xgboost RF mode, 3 rounds** (= boosted forests) | Matches ranger in A and C1; beats it in B (+0.022, SE 0.011), about tying boosting there. So in B the gain comes from sequential correction, not from the split criterion. |
| **randomForestSRC, Gini vs. entropy** | **No valid comparison.** In version 3.2.3 the entropy rule ignores `nodesize` when a continuous feature is present (median leaf of 1 observation), so the entropy forests' losses are invalid. Gini matches ranger within ±0.004. |
| **ranger B with λ grid extended to 0.9** | Optimum stays at 0.5, now inside the grid. |

A clean Gini-vs-entropy test would need a hand-rolled forest. The plan: `scikit-learn` `DecisionTreeClassifier` with `criterion='gini'` vs `'log_loss'`, our own weighted bootstrap per tree, and `max_features` and `min_samples_leaf` matched. This was judged academic and skipped.

### 1.5 Downstream check: winners vs. ranger everywhere, imputed ACS only

- **Aggregate shares agree** within about 0.5pp. Parent Only is 47.4 vs. 47.9, against 52.2 in NSECE.
- **Ranger flattens the employment gradient.** Parent Only among full-time caregivers is 28.8 under ranger vs. 25.2 for the winners and 24.4 in NSECE.
- **Ranger understates sibling concordance.** Same type: 71.8 vs. 73.6, against 78.0 in NSECE. For market types, it is 5–11pp lower.
- **Per-child probabilities move far beyond noise.** Total-variation distance between versions averages 0.093 per child and 0.135 per pair. That is about 3× the winners' seed-to-seed noise.
  - **The choice of family therefore matters for calibration,** because calibration inverts per-family probabilities.
- **The winners' seed noise comes from xgboost early stopping** on a single random 20% split; the selected rounds vary with the seed.
  - Fixed Nov 12, 2026: rounds are now chosen by household-grouped 5-fold `xgb.cv` (see 1.6).

### 1.6 Decisions as of Nov 12, 2026

- **Interim model family:** keep the harness winners (boosting in A, C1, B; ranger in C2). Superseded Nov 20, 2026 by the v4 picks (below).
- **D3 symmetric average: ADOPTED and implemented** (+0.026, about 2.8 household SE). The pair joint is ½[A(o)C1(o)B(y|o)C2(y|·) + A(y)C1(y)BR(o|y)C2R(o|·)]. The reversed stages are called **BR** and **C2R** in the code (`reverse_ecec_pairs()`, `fit_ecec_chain()`, `predict_ecec_chain()`); their production specs copied B and C2 until the v4 run (1.3a), which selects BR and C2R as stages of their own, and its D3 challengers are older-first only and younger-first only vs. the symmetric default. Re-check on the 2024 data.
- **D2 sibling-age features: DROPPED** (no gain: +0.0008, SE 0.0008), per the D2 pin's rule. `build_ecec_features()` still computes them, and the harness challenger tests adding them back. Re-check on the 2024 data.
- **xgboost rounds by household-grouped K-fold CV** (`xgb.cv`, 5 folds by `hh_id`, early stopping on mean held-out log-loss, then refit on all rows), replacing early stopping on one random 20% split, which made the selected rounds and per-child probabilities move with the seed. Applies to production fits and to every harness training fold.
- **Pair joint file is gzipped:** `acs_enrollment_joint_2019.csv.gz`. 2a, 3a and the interface-copy patterns in `main.R` read `.csv.gz`.
- **Feature-audit fixes and the employment-definition issue:** deferred to the 2024 update (see 1.7 and 1.8).
- **Race and caregiver education as features:** on hold pending a colleague discussion. Caregiver education is not on the NSECE public-use file.

**Added Nov 20, 2026:**
- **Paid and Unpaid Home-Based are merged** into one Home-Based market sector (13 / 39 / 507 choices). The chain's classes follow the catalog automatically.
  - LATE matrices: Home-Based gets the unadjusted literature effect, the simple mean of the old tiers (−0.0215 at 0–3 and 3–4).
- **Production specs are the v4 picks** (1.3a): xgboost for A, C1, C2 and BR; glmnet lasso for B; ranger for C2R.
- **Boosted stages are 5-seed ensembles** (`ECEC_XGB_N_SEEDS`, spec field `n_seeds`). Each member draws its own `xgb.cv` folds, picks its own rounds and is refit with its own subsampling; probabilities are averaged.
  - CV runs per member, not once: after K-fold CV the remaining seed noise is mostly in the round count, which a shared count would not average out.
  - This halves the seed noise (1.3a). Harness candidates stay single-seed, so harness scores slightly understate the production ensembles.
- **Price-wedge quantile forests (1a)** for every paid type now use leaves of about 20 original providers: `min.node.size = ceiling(20 × 50,000 / n)` on the 50,000-row weighted resample, as the Home-Based forest already did. The old size of 10 resampled rows meant leaves of under one provider (n = 230–600 per type).
  - In household-grouped 5×4 CV, the held-out pinball loss averaged over 99 quantiles fell by 23–38% for every type:

    | Type | Before | After | SE |
    |---|---|---|---|
    | Low-priced center | 0.155 | 0.107 | 0.005 |
    | High-priced center | 0.327 | 0.203 | 0.053 |
    | Home-Based | 0.292 | 0.228 | 0.017 |
    | Other Paid | 0.354 | 0.275 | 0.015 |

  - Implied mean wedges barely move: 0.814→0.811, 1.113→1.104, 0.872→0.860, 0.988→0.979. The Home-Based zero share is 0.108→0.111 (raw 0.108).
  - Ranger OOB is not usable here because the resample duplicates providers.

### 1.7 Open feature-audit issues (2019 findings; recheck on 2024)

Full write-up: `/nfs/roberts/project/pi_nrs36/hre2/feature_audit/feature_audit.md`.

1. **Second-parent definition.**
   - In NSECE, a second parent counts only if flagged in `HH9_PARCH`, so the respondent's coresident partner is often missed: 28.5% of NSECE single-parent children (8.6% of all under-5s).
   - ACS links appear to count the householder's unmarried partner.
   - Single-parent share: 30.2% in NSECE vs. 24.2% in ACS.
   - Fix: add the respondent's partner as parent 2, and pull `MOMRULE`/`POPRULE` into the ACS extract to confirm the ACS rule.
2. **Part-time/full-time hours concept.**
   - ACS uses usual hours (49.6% report exactly 40); NSECE uses last-week calendar hours.
   - Part-time share among working caregivers: 34.9% NSECE vs. 25.6% ACS.
   - Fix: quantile-match the NSECE cutoff (about 28 hours for caregivers), separately by role and partner status.
3. **Caregiver work rate.** See 1.8.
4. **Small fixes:**
   - income-percentile ties → weighted mid-rank in both surveys;
   - ACS `EMPSTATD` 14 (armed forces at work) → working;
   - infer NSECE parent sex from household mother/father counts (unknown for 11.9% of single-parent units);
   - NSECE `n_members` −1 → NA;
   - apply the under-18 parent filter consistently in both surveys.

### 1.8 Open employment-definition issue (CPS benchmark)

Memo: `/nfs/roberts/project/pi_nrs36/hre2/cps_benchmark/cps_benchmark.md` (IPUMS CPS extract 108, 2019 basic monthly).

- **Definitions.**
  - Model: working = at work in the reference week (ACS `EMPSTATD == 10`; NSECE D1A "did any work for pay last week").
  - NSECE has **no** "job but absent" item, so "at work" must stay the model definition to keep training and application consistent.
- **Rates** (child-weighted primary caregivers of under-5s):
  - NSECE 53.0%, CPS Jan–Jul 56.2%, ACS 61.2%.
  - NSECE is low mostly among single mothers (52 vs. CPS 61).
  - ACS is high mostly among mothers of infants (54.8 vs. CPS 47.1), consistent with leave-takers self-reporting as at work.
  - On "employed incl. absent," ACS and CPS agree within about 3pp in every group.
- **Options for the calibration redesign:** CPS employment targets by youngest child's age, or reclassify a CPS-calibrated share of ACS mothers of infants from at work to not working.

### 1.9 Downstream work this forces (not part of the imputation step)

- **2a stops** with a pending-redesign error; it needs `p_enrollment.<emp>`, `p_joint.<emp>` and `p_employment.<emp>`.
- **3b (lines ~133, ~910, ~1585–1597) and 3d (~383–404)** read `p_employment.pt/ft`.
- **Next design topic:** nested logit with employment nests, plus the calibration redesign.
- **The persistent taste draw (change-list item 1)** must be revisited after the redesign.

### 1.10 Lessons and pitfalls

- **Ranger uses survey weights only in bootstrap sampling.** Use `replace = TRUE`; without replacement, the inclusion cap compresses about 20% of the weighted mass. Do not resample to a large n, which disables the node-size floor and invalidates OOB.
- **Never use OOB or in-sample fit for selection.** Siblings are near-duplicates. Use household-grouped CV only.
- **Gaps between in-sample and held-out share are the memorization signature.** Ranger B's 0.885 in-sample vs. 0.484 held-out is the example.
- **Check every λ for the grid boundary.**
- **glmnet drops classes with fewer than 10 observations** in a fold.
- **Run heavy jobs via srun/sbatch.** The login node has no compute; `/tmp` is not shared, `$HOME` is.
- **Run the harness via `source()`.** It reads `default_paths.yaml` relative to the repo root.
- **Interface timestamps can collide** when two runs start in the same minute; check `run_info.txt`.
- **randomForestSRC 3.2.3 entropy splitting is broken** (see 1.4).
- **Saved winner λ values carry names;** strip them before reuse.
- **rfsrc is in the default candidate grid.** Pass `--exclude-families rfsrc` unless the entropy rule has been fixed (1.4); it otherwise adds 48 candidates per stage to the main grid and to nested CV.

---

## Part 2. Prompt for Claude when the 2024 data is in

> We have updated ECEC-Simulator to the 2024 NSECE and 2024 ACS. Rerun the care-choice imputation model selection we did on 2019 data and tell me what changed. Read `docs/ecec_imputation_2024_rerun_prompt.md` (this memo) first, then the README section "ECEC Enrollment Imputation", `tests/analyze_ecec_imputation_cv.R` (header), and `src/shared_functions/get_ecec_imputation_specs.R`. Do not change the pinned chain structure (D1–D6) unless the evidence below calls for it, and ask me before adopting any change.
>
> **Step 0. Data and features.**
> - Confirm that the 2024 NSECE household file still provides every item the features use: D1A (or its successor), the calendar hours, `HH9_PARCH`/household roster equivalents, `HH9_HHCOMP_NUMMOTHER`/`NUMFATHER`, weights, PSU/strata, the care-type and payment items behind the 7 types, and income.
> - Confirm the same for the ACS: `EMPSTATD`, `UHRSWORK`, `MOMLOC`/`POPLOC`(2), and `MOMRULE`/`POPRULE` if we added them.
> - List every renamed, recoded or dropped variable and how you mapped it.
> - Re-run the NSECE-vs-ACS feature-construction audit (`/nfs/roberts/project/pi_nrs36/hre2/feature_audit/`, scripts `audit_features.R`, `audit_followup.R`). Report every feature's distribution side by side, and specifically re-check open issues 1.7 (1)–(4).
> - Re-run the CPS benchmark (`/nfs/roberts/project/pi_nrs36/hre2/cps_benchmark/`) for the 2024 NSECE field months. The IPUMS key is in `/nfs/roberts/project/pi_nrs36/hre2/api_keys.csv`; read it in code only, never print it.
> - Before changing anything, present the audit findings and ask me which fixes to adopt. Colleagues weigh in on these.
>
> **Step 1. Apply the agreed feature fixes,** then rebuild the 2024 NSECE interface and run the unit tests (`Rscript tests/run_tests.R`).
>
> **Step 2. Full harness run** (household SE default, 5×5 folds) with the full candidate set, including both forest variants: `--families grf,xgboost_rf`, or fold them into the main grid.
> - Show, per stage:
>   - winner, runner-up and best ranger, with held-out and in-sample share and gaps (household and NB SE);
>   - λ and boundary flags;
>   - nested-CV optimism.
> - Show all structural challengers. Explicitly re-check the two Nov 2026 changes against their alternatives: **D3 symmetric average vs. older-first only**, and **without vs. with sibling-age features**. Both were adopted on 2019 evidence and should be reversed if the 2024 data says so.
> - **Pre-committed decision rules (set Nov 2026):**
>   - The production spec per stage is the harness pick under the household-SE one-SE rule and the simplicity order. Flag any stage where the NB rule disagrees.
>   - Adopt a structural challenger only if it beats the default by more than 2 household SEs **and** more than 1 NB SE. Present it to me before adopting.
>   - Sibling-age features: add them back only if they beat the default by the same margin.
>   - Symmetric average: revert to older-first only if older-first is better or the gain falls below 1 household SE.
>     - *Amended Dec 23, 2026 (Harris):* revert to older-first only if older-first beats the symmetric average by more than 1 household SE. On the locked 2024 tables older-first minus symmetric was -0.0070 (0.42 household SE; -1.73 and -0.27 SE on the Dec 17 and Dec 19 tables): symmetric was never worse, so it stays. The average also keeps a pair's joint from depending on which child is modeled first.
> - Boosting already chooses its rounds by household-grouped K-fold CV (Nov 12, 2026), and production boosted stages are 5-seed ensembles (Nov 20, 2026). If boosting wins any stage, still report seed-to-seed noise between independent ensembles in the downstream check (Step 3); the 2019 value was 0.009–0.012 per child.
> - Compare against the v4 results (memo 1.3a), the latest 2019 baseline.
>
> **Step 3. Downstream check** (`~/claude_scratch/rfcv/downstream/downstream_check.R` as a template).
> - Compare the new winners with the 2019 production chain refit on 2024 data, and with ranger everywhere.
> - Report:
>   - aggregate shares by employment, partner status, income quintile, family size and child age, with NSECE alongside;
>   - sibling concordance;
>   - per-child and per-pair total-variation distance against seed noise.
>
> **Step 4. Write up** what changed vs. 2019 (Part 1.3–1.5 of the memo), recommended production specs, and anything that affects calibration (employment rates, ACS-vs-CPS gaps). Update `get_ecec_production_specs()` and the README only after I approve.
>
> Practicalities: heavy work via srun/sbatch (the login node has no compute; `module load R`). Save per-row out-of-fold log-likelihoods. Don't push or commit without asking. Keep scratch outputs in `~/claude_scratch/rfcv/` under a `2024_` prefix.

---

## Part 3. File index (2019 round)

- **Branch:** `rf_calib_revisions`, worktree `../ECEC-Simulator-rf_calib_revisions`. Commits `c4a4b7f` … `3562286` (not pushed as of Nov 12, 2026); `90abf4f` symmetric joint + sibling ages dropped, `fbff418` xgboost rounds by K-fold CV, `3562286` gzipped joint file. Nov 20, 2026: `a3aa608` merge of `home_based_merge`, `2cc2193` LATE simple mean, `3349b95` wedge-forest leaves, `fd4aa2a` seed ensembles, `7760705` `--exclude-families`, `ce1e648` v4 production specs.
- **Harness outputs:** `~/claude_scratch/rfcv/`
  - `cv_full_v3/`: main run, household SE (pre-merge, 15 classes)
  - `cv_full_v4/`: main run after the Home-Based merge, BR/C2R tuned (1.3a)
  - `v4/`: v4 scripts and logs: `seednoise/` (single vs. 5-seed TV), `wedge_qrf_eval.R` / `.csv`, `compare_runs.R` with `compare_old/` and `compare_specs/`
  - `cv_forest_variants/`: grf, xgboost RF mode
  - `cv_rfsrc/`
  - `insample_rf/`: in-sample fits and boosting split importance
  - `downstream/`
  - `logs/`
- **Interfaces (post-merge, Nov 2026):**
  - `202611122217`: NSECE + full ACS on the merged branch, pre-v4 specs (stops at 2a by design);
  - `202611201556`: NSECE copied from `202611122217`, full ACS re-imputed with the v4 production specs (current);
  - the 1% smoke interface `202611122139` (whose NSECE the v4 harness read, byte-identical to `202611122217`'s) has been deleted.
- **Interfaces (pre-merge):**
  - NSECE `202611101418`;
  - full-sample ACS `202611101934`. Its `run_info.txt` was relabeled after a timestamp collision; the original is saved in `~/claude_scratch/rfcv/`.
- **Feature audit:** `/nfs/roberts/project/pi_nrs36/hre2/feature_audit/feature_audit.md`
- **CPS benchmark:** `/nfs/roberts/project/pi_nrs36/hre2/cps_benchmark/cps_benchmark.md`
