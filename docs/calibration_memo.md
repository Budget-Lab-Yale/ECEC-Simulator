# Demand calibration by inversion: method memo

*Dec 24, 2026. Describes the code at the head of `v2-dev-rf-calib-revisions` (981b810: inversion is the default calibration method; employment targeting uses the data year's base rates). Production data year: 2024 (NSECE 2024 + ACS 2024). It replaces the Dec 17 design memo for the "redesign" (preference terms fitted by machine learning inside the calibration). That version is in git: `git show 198af46:docs/calibration_redesign_memo.md`. The redesign code was removed from the repository on Dec 29, 2026, when this file was renamed from `calibration_redesign_memo.md`. Part, §2.5, §2.7 and §4.4 numbers are kept so that the other code references still land.*

*Every figure below names its source. "Full-sample report" is `hre2/v2dev_review/inversion_full_sample.md`; the other reports are listed in Part 9. Figures marked "(saved fit)" were read from `estimation/data/calibration_inversion_2024.rds` and `estimation/demand_params_2024.yaml` of calibration `v2verify/2024/202612231345`.*

**Status of the method in the code.** The inversion calibration is the method the project has settled on and, since Dec 24, 2026 (c997064), the code's default. Since Dec 29, 2026 it is the only method in the code: the older method and the `--calib-method` switch were removed.

**Status of the targets.** All three targets are decided: (a) (center-care own-price elasticity) -1.0, (b) (care-cost elasticity of employment) -0.15, and (c) (income-effect elasticity) -0.05. The value for (a) was chosen on Dec 25, 2026 by Harris Eppsteiner, John Ricco and Anna Rachwalski after five values, -1.0 to -1.4, had been calibrated and simulated at full sample (§5.4); it is the code default (`DEFAULT_CARE_ELASTICITY_TARGET <- -1.0`). On 2024 data the best fit at these targets has lambda at its upper bound with (a) at -1.016 and (b) at -0.147, just short of the stopping rule; that point is used as it is.

---

## Part 1. Summary

The demand model is a nested logit over the primary caregiver's work state (the nests) and each child's care option. Utility is a preference term plus a money term, $\beta\,u_\rho(\text{net income})$.

1. **Care preference terms** are solved family by family, in closed form, so that the model reproduces the imputation chain's care probabilities for that family in each of the three work states. In the observed state these are the chain's ordinary output; in the two other states the chain is predicted again with the caregiver's work status switched and household income moved by her earnings change (Part 3.1).
2. **Employment preference terms** are the log odds of an employment model fit once, before the parameter search, without the money term: boosted trees on 16 features, held-out predictions, one scale, and constants that make employment shares exact in 8 targeting groups and 5 income quintiles (Part 3.2).
3. Each family's baseline money term is absorbed into its preference terms, so the baseline reproduces those care and employment probabilities for any $(\beta,\rho,\lambda)$ (Part 3.3). Nothing is refit when the parameters change.
4. **$(\beta,\rho,\lambda)$** are then chosen to match three elasticities (Part 5).
5. The calibration exports each family's terms; the simulation adds the money term at simulated prices and policies (Part 4).

---

## Part 2. Model

### 2.1 Notation

| Symbol | Meaning |
|---|---|
| $f$ | a real family (ACS parent unit) |
| $m_f$ | number of children under 5 in $f$ |
| $p$ | a row of the calibration and simulation data: the family itself if $m_f\le2$, otherwise one unordered pair of its children ("pair row"). $K_f=\binom{m_f}{2}$ pair rows if $m_f\ge3$, else 1 |
| $e\in\{\text{none},\text{pt},\text{ft}\}$ | work state of the primary caregiver, and the nest. $e^{\text{obs}}_f$ is the observed one (`employment_observed`) |
| $c$ | one child's care option, one of 13: Parent Only, or part time / full time in High-Priced Center-Based, Low-Priced Center-Based, Unpaid Center-Based, Home-Based, Other Paid, Other Unpaid (`CHILD_CARE_CHOICES`) |
| $\mathbf c$ | the care options of the row's children: $c$ for one child (13 cells per state, 39 choices), $(c_1,c_2)$ for two (169 cells per state, 507 choices) |
| $Y_{p,e,\mathbf c}$ | income before care costs: MAGI in state $e$ less taxes (after all credits except the child care credit, CDCTC) plus transfers (`compute_policy_components()$Y_matrix`). Earnings in unobserved states are imputed in processing (hourly earnings times predicted hours and weeks); taxes in every state come from the tax shells |
| $C_{p,e,\mathbf c}$ | out-of-pocket care cost of the row's children: gross cost (sector price × the family's price wedge × annual hours, plus Other Paid) less demand subsidy less CDCTC (`C_matrix`) |
| $NI_{p,e,\mathbf c}$ | $Y-C$ (`net_income_matrix`) |
| $B_{p,e}$ | for pair rows, the expected out-of-pocket cost of the family's other $m_f-2$ children in state $e$ (§2.5); 0 otherwise |
| $\pi$ | CPI factor from the ACS base year to the simulated year; 1 in calibration |
| $u_\rho(x)$ | $x^{1-\rho}/(1-\rho)$ with $x$ floored at 1 (`calib_crra_V()`, `compute_V_crra()`) |
| $\beta,\rho,\lambda$ | utility scale of money; curvature; nest (dissimilarity) parameter, $0<\lambda\le1$, one value for all families |
| $q_p(\mathbf c\mid e)$ | the row's care probabilities with the caregiver in state $e$, from the imputation chain (Part 3.1) |
| $P^0_f(e)$ | the family's baseline employment probabilities from the employment model (Part 3.2) |
| $W_f$ | family weight: the primary caregiver's person weight |

### 2.2 Utility and choice probabilities

For row $p$ of family $f$, work state $e$ and care cells $\mathbf c$:
$$
U_{p,e,\mathbf c} = a_f(e) + w_{p,e,\mathbf c} + \varepsilon_{p,e,\mathbf c},\qquad
w_{p,e,\mathbf c} = \alpha^C_p(e,\mathbf c) + V_{p,e,\mathbf c},\qquad
V_{p,e,\mathbf c} = \beta\,u_\rho\!\left(\frac{NI_{p,e,\mathbf c}-B_{p,e}}{\pi}\right).
$$
- $\alpha^C_p(e,\mathbf c)$ is the row's care preference term for cell $\mathbf c$ in state $e$ (exported as `care_alpha`). For two children it is one number per pair of options, so it also carries any tendency of siblings to share an arrangement; there is no separate sibling term.
- $a_f(e)$ is the family's employment preference term (exported as `a_emp`), with $a_f(\text{none})=0$.
- $\varepsilon$ are nested-logit (GEV) shocks with nests $e$ and parameter $\lambda$ (§4.3).

With the inclusive value $I_{p,e}=\log\sum_{\mathbf c}\exp(w_{p,e,\mathbf c}/\lambda)$,
$$
P_p(\mathbf c\mid e)=\exp\!\left(w_{p,e,\mathbf c}/\lambda-I_{p,e}\right),\qquad
P_f(e)=\frac{\exp\!\left(a_f(e)+\lambda I_{f,e}\right)}{\sum_{e'}\exp\!\left(a_f(e')+\lambda I_{f,e'}\right)},
$$
where $I_{f,e}=I_{p,e}$ if $m_f\le2$ (§2.5 otherwise). Shocks within a nest have correlation $1-\lambda^2$; $\lambda=1$ is a flat logit. Code: `compute_nested_probs()`, used by calibration and simulation.

### 2.3 Work states and data definitions

- A caregiver works if at work in the ACS reference week; part time is under 35 usual hours a week, full time 35 or more. The primary caregiver is the mother in two-parent families and, in same-sex couples, the parent with fewer hours (`get_primary_caregiver()`).
- The model base year is the ACS year paired with the NSECE year (`--nsece-year`, default 2024). Utility is measured in its dollars.

### 2.4 Parameters

Three parameters are calibrated: $\beta$, $\rho$, $\lambda$ (Part 5). Everything else in the demand model is a per-family term computed before the search (Part 3).

### 2.5 Families with three or more children under 5

Such a family is represented by all its $K_f$ pair rows (`pseudofamily_split()`).

1. **One employment choice per family.** The family's inclusive value is
   $$I_{f,e}=\frac{1}{m_f-1}\sum_{p\in f}I_{p,e}.$$
   This is exact if care utility is additive across children (each child is in $m_f-1$ pairs); the money term is not additive, so it is an approximation.
2. **Care per pair row given the family's $e$**, from $P_p(\mathbf c\mid e)$.
3. **Budget term.** Each pair row's budget also carries the expected cost of the family's other children:
   $$\bar C_{i,e}=\frac{1}{m_f-1}\sum_{r\ni i}\ \sum_{\mathbf c}q_r(\mathbf c\mid e)\,C^{\text{child}}_{i\mid r,e,\mathbf c},\qquad B_{p,e}=\sum_{i\in f\setminus p}\bar C_{i,e},$$
   with $C^{\text{child}}$ the per-child cost of §2.7 and the sum over $r$ running over the pair rows that contain child $i$.
   - Calibration: computed once at baseline prices from the chain's $q$ (`expected_child_oop()`, `budget_term_B()`, `apply_budget_term()`).
   - Simulation: recomputed at every solver evaluation with the costs at current prices and policies and the care probabilities held at the calibrated $q$ (`nested_budget_term()`, exported `p_care_ref`). The other children's care does not respond inside $B$.
   - $B$ enters $V$ only; it is not part of the accounting cost $C$.
4. Each pair's CDCTC is computed on that pair's expenses alone, so 3+ child families' credits are overstated. This is true everywhere in the model, not only here.

### 2.6 Weights

| Weight | Column on rows | Value | Used for |
|---|---|---|---|
| family | `per_weight_pc` | $W_f/K_f$ (sums to $W_f$ over a family's rows) | employment model, employment shares, the targets (b) (care-cost elasticity of employment) and (c) (income-effect elasticity), employment targeting |
| pair | `per_weight_pair` | $W_f/(m_f-1)$ | child-additive dollar items in simulation output |
| child | `child_weight.1`, `.2` | child's person weight $/(m_f-1)$ | child counts; the target (a) (center-care own-price elasticity) |

For $m_f\le2$ all reduce to the unadjusted weights.

### 2.7 Per-child out-of-pocket cost

`child_oop_matrices()` splits a row's cost $C$ between its two children. With $G_k$ child $k$'s gross cost, $S_k$ its demand subsidy and $n_k=\max(G_k-S_k,0)$:
$$C^{\text{child}}_k=\frac{n_k}{n_1+n_2}\,C = G_k-S_k-\frac{n_k}{n_1+n_2}\,\text{CDCTC}$$
(the second equality when no child's subsidy exceeds its cost). In calibration subsidies are zero, so the split is by gross-cost share. Used by $B$ (§2.5) and by the center-care own-price elasticity (§5.1).

### 2.8 Caregiver units

Children with no parent in the household are attached to a responsible adult (`caregiver_unit = 1`; 3,277 one-child rows and 866 pair rows in the 2024 calibration, `inversion_build.md`).

- **Employment** is pinned at the observed state: $P_f(e)=\mathbf 1[e=e^{\text{obs}}_f]$ (`fixed_emp`). They are not in the employment model, the care-cost elasticity of employment, the income-effect elasticity, or employment targeting.
- **Care** probabilities are the same in all three states (the NSECE no-parent distribution written by processing). Their care terms are inverted like everyone else's, so they respond to prices within their state. They are in the center-care own-price elasticity.

---

## Part 3. Preference terms

### 3.1 Care terms by inversion

**Care probabilities by work state** (processing, `predict_ecec_chain_by_state.R`):

- **Observed state.** The chain's ordinary output, unchanged (`p_enrollment`, `p_joint`). The per-state column for the observed state is a copy of it; processing stops if a re-prediction there differs by more than 1e-12.
- **Each unobserved state.** The whole fitted chain (six stages; child marginals and pair joints) is predicted again with two features changed and everything else held at observed values (who the caregiver is, the partner's work status, demographics):
  - the caregiver's work-status feature (`employment_choice_pc`) is set to the state;
  - the household income percentile is re-assigned, against the same 99 ACS cutpoints, from
    $$\text{adjusted income}=\text{household income}-\text{caregiver's observed annual earnings}+\text{her earnings in the state},$$
    where household income is ACS `HHINCOME` and her earnings in the state are those the budgets and tax shells use (`earnings_choice`). Adjusted incomes at or below the lowest cutpoint, zero and negative included, are percentile 1 (6,610 of 228,400 unobserved unit-states have adjusted income at or below zero; the percentile moves in 93% of them; `inversion_build.md`).
- In a household with several parent units, only the unit's own caregiver's earnings move.
- At the observed state income is left as reported, also for caregivers not at work who earned in the past year (26% of non-working caregivers, `inversion_build.md`).
- Output: columns `p_enrollment.none/.pt/.ft` and `p_joint.none/.pt/.ft` in the enrollment tables. Prediction uses no random draws. Processing always uses the full ACS sample.

**Inversion** (`calib_inversion_care_targets()`, `invert_calibration_alphas()`). With $V^0$ the money term at baseline prices and policies:
$$\alpha^C_p(e,\mathbf c)=\lambda\log q_p(\mathbf c\mid e)-V^0_{p,e,\mathbf c}.$$
At baseline $w^0_{p,e,\mathbf c}/\lambda=\log q_p(\mathbf c\mid e)$, so $P_p(\mathbf c\mid e)=q_p(\mathbf c\mid e)$ and $I^0_{p,e}=\log\sum_{\mathbf c}q_p(\mathbf c\mid e)=0$ in every state, for any $(\beta,\rho,\lambda)$.

**Zero probabilities.** A zero would need an infinite term. Probabilities below $10^{-12}$ are raised to $10^{-12}$ and the state's distribution renormalized (`CALIB_INVERSION_FLOOR`). In the 2024 calibration this touched 50,082 one-child cells and 274,320 pair cells, all of them in caregiver units; the largest probability mass moved in a row was 1.2e-10, and no employment probability was floored (saved fit; `inversion_build.md`). Such options stay effectively unavailable to those rows under any policy.

### 3.2 Employment model

Fit once per interface, before the search, with no money term (`fit_inversion_employment.R`). It does not depend on the elasticity targets, so calibrations that differ only in targets can share it (`--calib-emp-reuse`).

**Data.** One row per real family with a free employment choice (114,200 families; caregiver units excluded), outcome $e^{\text{obs}}_f$, weight $W_f$.

**Features (16; `CALIB_INVERSION_EMP_FEATURE_SETS$plus`).**
- Caregiver: sex, age, education, race, Hispanic origin, married, predicted hourly earnings.
- Partner: present, annual earnings, weekly hours.
- Children: number under 5, age of the youngest, age of the oldest.
- Household: region, household size, other household income (ACS household income less the caregiver's observed earnings less the partner's earnings; not floored).

**Why the predicted wage and not the stored one.** The stored hourly earnings (`hourly_earnings1/2`) are reported for workers and imputed (prediction plus a random draw) for non-workers: 74% of non-working caregivers have an imputed value, and 99.85% of caregivers with an imputed value do not work. Boosted trees can tell the two kinds of value apart, so the feature reveals the outcome. With it, held-out log-likelihood was -0.780 against -0.946 without, cross-validation ran to its 2,000-round cap, and the three targets could not be met ((a) (center-care own-price elasticity) -1.138 against -1.0, (b) (care-cost elasticity of employment) -0.121 against -0.15; all `inversion_build.md`). The model instead uses the wage model's prediction without the draw, saved for every parent by processing (`hourly_earnings_pred1/2`). It is a function of features the model already has and adds nothing to the fit (held-out log-likelihood -0.9362 with it, -0.9358 without; `inversion_targets_grid.md`).

**Learner.** Boosted trees (xgboost, three classes; learning rate 0.05, row and column subsampling 0.8). Depth (2, 3, 4), minimum child weight (5, 20) and the number of rounds (early stopping, cap 2,000) are chosen by 5-fold cross-validation with households kept whole. 2024 choice: depth 4, minimum child weight 20, 366 rounds; no grid point reached the cap (saved fit).

**Held-out scores.** Each family's scores $F_f(e)$, with $F_f(\text{none})=0$, are predicted by the model fit on the four folds that do not contain its household, at the chosen settings. The model fit on all rows is used only to report how much sharper same-family scores would be (log-likelihood -0.9127 against -0.9362 held out; `inversion_targets_grid.md`).

**Scale and constants.**
$$P^0_f(e)=\frac{\exp\!\big(s\,F_f(e)+\delta_{g(f),e}+\gamma_{k(f),e}\big)}{\sum_{e'}\exp\!\big(s\,F_f(e')+\delta_{g(f),e'}+\gamma_{k(f),e'}\big)},$$
- $s$: one scale on the scores;
- $\delta_{g,e}$: a part-time and a full-time constant for each of the 8 employment-targeting groups $g$ (caregiver sex × age under 25, 25–34, 35–44, 45 and over; `EMPLOYMENT_TARGETING_GROUPS`);
- $\gamma_{k,e}$: a part-time and a full-time constant for each income quintile $k$;
- all constants are 0 for $e=\text{none}$.

They are estimated jointly by weighted maximum likelihood on the held-out scores (`calib_fit_employment_scale_cells()`). For a given $s$ the likelihood equations of the constants are "model share = observed share" for part time and full time in every group and every quintile; these are solved exactly, and $s$ maximizes the resulting profile likelihood on $[0.02, 5]$. One quintile is the reference with $\gamma=0$ (the one with the largest weight; in the 2024 fit, the first), because group totals and quintile totals add to the same overall shares.

**Income quintiles** (`calib_income_quintiles()`): the family's $Y$ with the caregiver not working (income after taxes and transfers, before care costs; the first care column of that state), cutpoints at the 20th to 80th weighted percentiles over families with a free employment choice. The measure does not depend on the caregiver's own work state.

**2024 results** (saved fit): $s=1.0053$; log-likelihood -0.9359; largest gap between model and observed shares 4e-17. Shares below are the observed ones, which the model reproduces.

| Targeting group | Families | Not working | Part time | Full time | $\delta_{\text{pt}}$ | $\delta_{\text{ft}}$ |
|---|---|---|---|---|---|---|
| Women under 25 | 8,139 | 0.4808 | 0.1973 | 0.3220 | 0.048 | -0.003 |
| Women 25–34 | 55,625 | 0.3670 | 0.1624 | 0.4707 | 0.029 | 0.011 |
| Women 35–44 | 43,535 | 0.3183 | 0.1573 | 0.5244 | 0.047 | 0.028 |
| Women 45 and over | 2,729 | 0.3729 | 0.1352 | 0.4919 | 0.029 | 0.021 |
| Men under 25 | 578 | 0.3086 | 0.2285 | 0.4629 | 0.139 | 0.048 |
| Men 25–34 | 1,788 | 0.1933 | 0.0940 | 0.7127 | 0.034 | 0.101 |
| Men 35–44 | 1,266 | 0.1940 | 0.0673 | 0.7386 | -0.211 | -0.065 |
| Men 45 and over | 540 | 0.3304 | 0.0914 | 0.5782 | 0.116 | -0.151 |

| Income quintile (caregiver not working) | Families | Not working | Part time | Full time | $\gamma_{\text{pt}}$ | $\gamma_{\text{ft}}$ |
|---|---|---|---|---|---|---|
| 1 (lowest; reference) | 18,914 | 0.3130 | 0.1728 | 0.5142 | 0 | 0 |
| 2 | 20,938 | 0.3864 | 0.1631 | 0.4505 | -0.019 | 0.033 |
| 3 | 24,049 | 0.3659 | 0.1521 | 0.4820 | -0.083 | -0.035 |
| 4 | 25,159 | 0.3297 | 0.1604 | 0.5099 | 0.008 | 0.011 |
| 5 | 25,140 | 0.3717 | 0.1541 | 0.4742 | -0.056 | -0.096 |

All families: 0.3533 not working, 0.1605 part time, 0.4862 full time. **Employment uncertainty**, the family-weighted mean of $p(1-p)$ with $p$ the baseline probability of working, is 0.202; it would be 0.228 if every family had the average rate.

**Checks that were run, and their rules.** All rules were fixed before the results were seen. `--calib-emp-check` reruns the comparisons (`calib_employment_model_check()`); they change nothing in the calibration. Scores are weighted held-out log-likelihoods on three repeats of the five household-grouped folds, with a household-clustered standard error (SE) and a Nadeau–Bengio SE on the fold-level differences.

- *Learner comparison.* Rule: boosted trees stay unless another learner beats them by more than one household SE. On the 16 features: multinomial logit -0.9497 and random forest -0.9521 against -0.9362, behind by about 20 SE (`inversion_targets_grid.md`). Neither alternative was tuned.
- *Feature challengers.* Rule: a feature is adopted only if its gain exceeds 2 household SE and 1 Nadeau–Bengio SE. Added to the 13 features without them: region +0.0026, household size +0.0044, other household income +0.0038, all three +0.0101 (19.5 household SE, 16.9 Nadeau–Bengio SE), at a cost of 0.003 in employment uncertainty (`inversion_targets_grid.md`). All three were adopted (Dec 23). The partner's work status did not meet the rule (`inversion_build.md`).
- *Calibration tables.* Predicted against actual share working by decile of predicted probability, by targeting group and by quintile, with household-clustered SEs. With the final model the groups and quintiles are exact; nine deciles are within 1.6 SE, and the top decile is under-predicted by 1.1 points (0.884 predicted, 0.895 actual, 2.9 SE) (full-sample report).
- *Correction by bins, tried and dropped.* The first builds added constants for 10 bins of predicted employment whenever some decile was off by more than two SE. The rule fired on thin evidence (largest gap 2.0 and 2.9 SE in the two feature sets; a well-calibrated model trips it about a third of the time) and moved $\lambda$ by 0.002 to 0.004 (`inversion_targets_grid.md`). It was dropped on Dec 23 in favor of the quintile constants; before them the model overstated top-quintile employment by 1.2 points. The function that fitted them was removed on Dec 29, 2026.

### 3.3 Employment terms and the normalization

Because $I^0_{f,e}=0$ in every state (§3.1; for pair rows the family average of zeros),
$$a_f(e)=\log P^0_f(e)-\log P^0_f(\text{none}),$$
and the baseline reproduces $P^0_f$. Each family's baseline money term has been absorbed into its care terms, as v1 and v2-dev absorbed it into their per-family intercepts.

After a change in budgets, with $\Delta V=V-V^0$, the model is
$$P_p(\mathbf c\mid e)\propto q_p(\mathbf c\mid e)\,e^{\Delta V_{p,e,\mathbf c}/\lambda},\qquad
I_{p,e}=\log\sum_{\mathbf c}q_p(\mathbf c\mid e)\,e^{\Delta V_{p,e,\mathbf c}/\lambda},\qquad
P_f(e)\propto P^0_f(e)\,e^{\lambda I_{f,e}}.$$
So every response is a re-weighting of the family's baseline probabilities by its own change in the money term.

What the normalization assumes:

- **The baseline probabilities are taken as each family's true choice probabilities** at baseline budgets, whatever $(\beta,\rho,\lambda)$ are. The cross-section therefore says nothing about the parameters: they are identified by the three elasticity targets alone.
- **Differences in net income across families and across work states at baseline carry no separate information.** A family's return to work affects baseline employment only as far as the employment model's features capture it.
- **Everything the baseline probabilities leave unexplained is a transitory taste shock** with the nested-logit distribution, drawn independently of budgets.
- Per-family terms are fixed over simulated years and policies.

**Exactness** (saved fit): the baseline reproduces the care probabilities to 9e-14 and the employment probabilities to 5e-14.

---

## Part 4. Exports and use in the simulation

### 4.1 What the calibration writes

Under `<run>/estimation/`:

| File | Content |
|---|---|
| `demand_params_<year>.yaml` | $\beta$, $\rho$, $\lambda$; `model: nested_logit`, `calib_method: inversion`, `per_family_preferences: yes`; targets, achieved elasticities, `targets_met`; tax-shell id; employment-model settings |
| `alpha_c1_<year>.rds`, `alpha_c2plus_<year>.rds` | per row, keyed on (`hh_id`, `parent_unit_id`, `pseudofamily_id`): `care_alpha` (rows × 39 or 507), `a_emp` (rows × 3), `m`, `fixed_emp`, and for pair rows of 3+ child families `p_care_ref` (`export_nested_demand()`). 88,360 one-child rows and 36,783 two-or-more rows in 2024 (saved fit) |
| `data/calibration_inversion_<year>.rds` | employment model results, check tables, search, summary measures |
| `data/calibration_employment_fit_<year>.rds` | the employment fit, reusable with `--calib-emp-reuse` |
| `data/calibration_inner_data_<year>.rds`, `data/calibration_inversion_targets_<year>.rds`, `data/calibration_outer_trace_<year>.csv` | budgets and features; $q$ and $P^0$; the search trace. The first two are not rewritten by a run that reuses an employment fit |

**Parameter precision.** The file is written with 17 significant digits (`write_demand_params_full_precision()`), enough to read a double back exactly. The care terms contain $V^0$ at the exact $\beta$ and $\rho$, so a rounded parameter file would not reproduce the baseline. A file written with 15 digits, as `yaml::write_yaml()` does at most, does not round-trip (unit test).

### 4.2 How the simulation uses the terms

`3c` matches rows by key (`match_alpha_to_parent_units()`), computes $V$ at the current prices and policies with net income deflated by $\pi$ and $B$ subtracted on pair rows (`compute_base_utility_matrix()`), forms $w=\alpha^C+V$, and gets probabilities from `compute_nested_probs()` (`probs_from_base_utility()`). The simulation reads the export files only.

### 4.3 Shocks

Discrete choices are drawn with Cardell's construction (`draw_nested_choices()`):
$$\varepsilon_{p,e,\mathbf c}=\eta_{f,e}+\lambda\,\nu_{p,e,\mathbf c},\qquad \nu\ \text{iid standard Gumbel},\qquad \eta_{f,e}=\lambda\log S_{f,e},$$
with $S$ positive $\lambda$-stable ($\mathbb E[e^{-tS}]=e^{-t^\lambda}$), drawn by Kanter's formula. Conditional on $S$, $\Pr(\varepsilon_j\le x_j\ \forall j)=\prod_e\exp(-S_e\sum_{j\in e}e^{-x_j/\lambda})$; taking the expectation gives $\exp(-\sum_e(\sum_{j\in e}e^{-x_j/\lambda})^\lambda)$, the nested-logit GEV distribution. The same primitive draws are used in every scenario of a year, so differences between scenarios are not draw noise. At $\lambda=1$, $\eta=0$.

### 4.4 Shocks for families with three or more children under 5

For each pair row and nest the realized excess $G_{p,e}=\max_{\mathbf c}(w_{p,e,\mathbf c}/\lambda+\nu_{p,e,\mathbf c})-I_{p,e}$ is standard Gumbel and independent of which cell wins. The family term is $G_{f,e}=-\log(-\log F_K(\bar G_{f,e}))$, with $\bar G_{f,e}$ the mean of the family's $K$ values and $F_K$ the tabulated distribution of the mean of $K$ standard Gumbels (`resources/gumbel_mean_cdf.csv`). It is again standard Gumbel, so employment, chosen as $\arg\max_e\,a_f(e)+\lambda I_{f,e}+\eta_{f,e}+\lambda G_{f,e}$, has exactly the probabilities of §2.2, and each pair row then takes its best cell in that nest.

### 4.5 Price wedges, sub-samples and price models

- **Price wedge.** A family's hourly price is its wedge times the sector price. The wedge is the household's payment per hour used divided by the sector's posted full-time rate per hour, drawn once per family from per-care-type models and held fixed (`compute_price_wedge_cache()`, `PRICE_WEDGE_SPECS`; `price_wedge_investigation.md`).
- **Part-time and full-time wedges (since Dec 29, 2026; `--wedge-by-hours scaled`, the default).** Households pay more per hour for part-time care relative to the posted full-time rate. Each family carries, for each of the four paid care types, a part-time and a full-time wedge: its drawn wedge times a factor for the care type and hours, clipped to the same bounds (a home-based wedge of 0 stays 0). A survey arrangement under 20 hours a week is part-time. The factor is the weighted mean wedge of the hours group over the weighted mean of all arrangements of the type, on the arrangements the wedge models train on (`summarise_wedge_by_hours()`). 2024 factors, part-time / full-time: low-priced centers 1.03 / 0.99, high-priced centers 1.28 / 0.90, home-based 1.92 / 0.66, Other Paid 1.15 / 0.95. Every cost in calibration and simulation uses the wedge for the hours of that child's care. `--wedge-by-hours off` gives one wedge at any hours; calibration and simulation must agree. (`ftpt_wedges.md`.)
- **Wedges are kept from calibration in sub-sampled runs.** Each family's care terms contain $V^0$ at its own calibration wedge. Wedges are random draws over the rows of the tables passed in, so a sub-sample would give every family a new draw. When the parameter file has `per_family_preferences` and `--sim-sample` is below the calibration sample, `3a` draws the wedges on the full tables, as calibration did, and then cuts them to the sample.
- **Price models are stored in the interface** (`estimation/models/price_qrf_models_<survey year>.rds`), and `-N`, `-A`, `-C` copy them, so a calibration and every simulation built on it use the same models. For an interface built before this (the five candidate calibrations of §5.4), the code folder's cache is accepted only if it reproduces the interface's `price_summary.csv` and carries the current specifications; otherwise the run stops (`integration_report.md`).

### 4.6 Employment targeting in simulated years


- **Shift.** In the baseline of each simulated year the solver adds one constant per targeting group to $a_f(\text{pt})$ and $a_f(\text{ft})$, once per real family, so that the group's employment rate equals its target (`solve_employment_shifts()`; the part-time/full-time odds are unchanged). Counterfactual scenarios keep the baseline's shifts. Caregiver units are not targeted. `--no-employment-targeting` skips it.
- **Target.** $\text{target}_g(t)=\min\{\text{base rate}_g\times\text{projected growth of the group's employment rate from the data year to }t,\ 0.999999\}$ (`get_employment_targets()`; growth from `get_employment_rate_growth_factor()`).
- **Base rate.** The group's employment rate in the calibration (data) year on that year's weights: the $W_f$-weighted share of primary caregivers at work among parent units with a child under 5, caregiver units excluded (`compute_base_employment_rates()`). It is computed once per run in `initialize_simulation()`, on the base tables before they are aged, and used unchanged in every year by single-process runs and by SLURM year jobs (the setup phase stores it in the handoff). With `--sim-sample` below 100 it is the rate of the simulated sample. On the full sample these are the observed group shares that the employment model's group constants reproduce (§3.2).
- `-b` refuses a baseline whose recorded targets differ from the current run's.
- **Before Dec 24, 2026** base rates were computed on aged weights (a single-process run on its first simulated year's; a SLURM year job, until 62f5656, on its own year's), which counted population reweighting on top of the projected growth. All runs cited in §5.4 predate the change.

---

### 4.7 Reference labor quantity of the supply side

Care wages in the simulation are $w = w_0 \times \text{wage growth} \times (L/L_0)^{1/e}$: $w_0$ the survey wage, $L$ the worker hours that simulated care needs, $e$ the labor supply elasticity (4 without and 2 with a bachelor's degree). Since Dec 29, 2026, $L_0$ is the worker hours the calibrated model itself demands at base prices in the data year (`compute_reference_labor()`, run at the end of the calibration stage; `estimation/reference_labor_<year>.yaml`).

- **Why.** The demand side is calibrated at base prices: sector labor cost at survey wages plus the non-labor residual. Those prices are an equilibrium of the simulation only if wages equal survey wages, which needs $L=L_0$. Before, $L_0$ was the workforce providers report (NSECE enrollment, which has about 45% more center child-hours than the household side), so every baseline solved with $L/L_0$ near 0.7, wages 9% to 18% below survey wages, prices 6% to 15% below base prices, and more children in paid centers than the imputation (`baseline_labor_gap.md`).
- **How.** The simulation's own code on the simulation's own data-year tables: initialization and year preparation for the data year, then the demand function the price solver uses (child weights, annual hours, per-family terms, baseline employment targeting), evaluated once at the base prices with baseline policies and the full sample. $L_0$ is the labor this demand needs, by worker type.
- **Check.** A full-sample baseline for the data year solves at survey wages and base prices to the printed precision ($L/L_0=1.0000$; 2024 data).
- **Over time.** $L_0$ is fixed. As the number of children under 5 falls, $L$ falls below it and baseline care wages drift below survey wages grown by the wage factor: by about 2% (no bachelor's degree) and 4% (bachelor's degree) in 2035 on 2024 data. This is a decision (Dec 28): a shrinking demand for care labor lowers its relative wage.
- **2024 data.** $L_0$ = 1.32 and 0.57 billion worker hours, 65% and 62% of the provider-side figures, which stay in the supply file for reference.
- A simulation stops on a calibration without the file or made under another rule.

## Part 5. Parameters and targets

### 5.1 The three targets

All three are computed by `calib_elasticities()` from the model's probabilities at baseline budgets and at perturbed budgets, with the per-family terms fixed. Perturbations change net income only; taxes, subsidies and credits are not recomputed.

| | Perturbation (1%) | Outcome | Measure | Who, weights |
|---|---|---|---|---|
| (a) (center-care own-price elasticity) | each child's out-of-pocket cost (§2.7) of High- and Low-Priced Center-Based care up 1% | number of children in those two options (part or full time) | $\Delta\log(\text{outcome})/\log(1.01)$ | children of families with a free employment choice (caregiver units excluded, as in the other two rows); child weights |
| (b) (care-cost elasticity of employment) | all out-of-pocket care costs up 1%, including $B$ | share of caregivers working (part or full time) | $\Delta\log(\text{outcome})/\log(1.01)$ | families with a free employment choice; $W_f$ |
| (c) (income-effect elasticity) | a lump sum equal to 1% of the family's expected $Y$ at baseline, added to every choice | expected annual work hours of the caregiver | percent change $/\,1\%$ | same as the row above |

- The center-care own-price elasticity has an hours version (outcome: children's annual hours in those options; `--calib-care-measure hours`). It is reported, not targeted.
- **Where the values come from.** For the center-care own-price elasticity, the audit (`hre2/elasticity_audit/elasticity_audit_summary.md`) found the earlier -0.468 to be a spreadsheet artifact and could not reproduce the Stanford team's -1.3 from its cited papers. The five estimates of center use among all families, working or not, are -0.24 (Blau & Hagy), -0.62 (Chaplin et al.), -0.97 (Heeb & Kilburn), about -1.0 (Michalopoulos & Robins) and -1.40 (Powell), with a median of about -0.97. The care-cost elasticity of employment (-0.15) and the income-effect elasticity (-0.05) are the targets v1 and v2-dev already used; the reports give no further derivation for them.
- **Not a target:** the wage elasticity of caregiver employment, reported by `calib_wage_elasticity()` (caregiver earnings up 1% in the two working states, taxes and credits from the tax shells' `pt_101` / `ft_101` rows).

### 5.2 The search

`calibrate_outer_inversion()` solves three equations in three unknowns. Each evaluation re-inverts the care terms at the candidate $(\beta,\rho,\lambda)$ and computes the three elasticities; nothing is fit, so the elasticities are smooth in the parameters and an evaluation takes seconds.

- Unknowns on an unconstrained scale: $\log\beta$; $\rho\in(0,0.5)$ and $\lambda\in(0.05,1)$ through logistic transforms. $\lambda=1$ is approached, not attained (a "bound" result in the reports is, for example, $\lambda=0.99998$ in the saved fit); a parameter within 0.001 of a bound is reported as binding.
- Damped Gauss–Newton (Levenberg–Marquardt) steps with a finite-difference Jacobian, from `CALIB_DEFAULT_START` ($\beta$ = 3e-4, $\rho$ = 0.06, $\lambda$ = 0.9).
- **Stopping rule:** the sum of squared relative misses of the three targets below 3e-4 (`CALIB_OUTER_STOP_TOL`; each target within about 1%). `targets_met` in the parameter file records it. The search also stops after 150 evaluations, or at a least-squares point when a bound binds.
- If the rule is not met, the run also reports the two solutions that hit two targets exactly at $\lambda=1$.
- `run_calibration_inversion(fixed_lambda = )` fixes $\lambda$ and searches the other two (no command-line flag).
- 2024 timing on 8 CPUs: 25 minutes with the employment fit (15 for the fit, 5 for the search), 4 minutes when the fit is reused (saved fit; full-sample report).

### 5.3 What each parameter does, and the ceiling at $\lambda=1$

To first order in a small change $\Delta V$ (derived here from the formulas of §3.3, not taken from a report):

- within a state, $\Delta\log P_p(\mathbf c\mid e)=\big(\Delta V_{p,e,\mathbf c}-\mathbb E_q[\Delta V_{p,e,\cdot}]\big)/\lambda$: substitution between care options scales with $1/\lambda$;
- between states, $\lambda\,\Delta I_{p,e}=\mathbb E_q[\Delta V_{p,e,\cdot}]$, the baseline-probability-weighted mean of $\Delta V$ in the state: $\lambda$ drops out.

Consequences:

- $\beta$ scales both the care-cost elasticity of employment and the center-care own-price elasticity.
- $\lambda$ below 1 raises the size of the center-care own-price elasticity (through substitution within a work state) and leaves the care-cost elasticity of employment unchanged.
- $\rho$ sets the income-effect elasticity: a lump sum changes choices only through the curvature of $u_\rho$.
- So the ratio of the care-cost elasticity of employment to the center-care own-price elasticity at $\lambda=1$ is, to a close approximation, a property of the baseline probabilities and budgets, and it is the largest ratio the model can produce. A pair of targets with a higher ratio cannot be met; a lower ratio is met by lowering $\lambda$.

Numerical evidence (Experiment 3, an earlier set of baseline probabilities; `alpha_inversion.md`): over a twelvefold range of $\beta$ the ratio moved from 0.1411 to 0.1401; lowering $\lambda$ from 1 to 0.5 moved the center-care own-price elasticity from -1.031 to -1.970 and the care-cost elasticity of employment from -0.145 to -0.144. The $\beta$ grid was not rerun on the current model.

Since the ceiling depends on the baseline probabilities, it depends on how sharp the employment model is: a model that is more certain about each family responds less to costs. With the current model the ratio at $\lambda=1$ is 0.1451 (saved fit).

### 5.4 The grid of targets for (a) (center-care own-price elasticity), -1.0 to -1.4

**-1.0 was chosen on Dec 25, 2026.** The other four values are kept here as the record of what was compared. The five calibrations below use the current employment model on interface `202612231025`, with the other two targets at -0.15 and -0.05. Source: full-sample report.

| Target for the center-care own-price elasticity | -1.0 | -1.1 | -1.2 | -1.3 | -1.4 |
|---|---|---|---|---|---|
| Ratio of targets, care-cost elasticity of employment to center-care own-price elasticity | 0.150 | 0.136 | 0.125 | 0.115 | 0.107 |
| $\beta$ | 1.6784e-4 | 1.7016e-4 | 1.7019e-4 | 1.7022e-4 | 1.7025e-4 |
| $\rho$ | 0.03861 | 0.03827 | 0.03821 | 0.03816 | 0.03810 |
| $\lambda$ | 1.000 (bound) | 0.935 | 0.852 | 0.782 | 0.722 |
| Achieved center-care own-price elasticity | -1.0165 | -1.0999 | -1.1999 | -1.2999 | -1.4020 |
| Achieved care-cost elasticity of employment | -0.1474 | -0.1500 | -0.1500 | -0.1500 | -0.1500 |
| Achieved income-effect elasticity | -0.0500 | -0.0500 | -0.0500 | -0.0500 | -0.0500 |
| Sum of squared relative misses | 5.6e-4 | 7.6e-8 | 7.5e-8 | 7.9e-8 | 2.2e-6 |
| Stopping rule met | no | yes | yes | yes | yes |
| Center-care elasticity in hours (not targeted) | -1.238 | -1.340 | -1.462 | -1.584 | -1.708 |
| Wage elasticity of caregiver employment (not targeted) | 1.413 | 1.437 | 1.439 | 1.440 | 1.441 |
| Calibration folder (`v2verify/2024/`) | `202612231345` | `202612231413_3` | `202612231413_2` | `202612231413_4` | `202612231412` |

- **At -1.0** the target ratio (0.150) is above the model's ceiling (0.1451), so $\lambda$ goes to its bound and the search ends at a least-squares point that narrowly misses the stopping rule: the center-care own-price elasticity and the care-cost elasticity of employment are each off by about 1.7%. With two targets exact at $\lambda=1$: the center-care own-price and income-effect elasticities exact gives a care-cost elasticity of employment of -0.145; the care-cost elasticity of employment and the income-effect elasticity exact gives a center-care own-price elasticity of -1.034. All three are met exactly at $\lambda=1$ for a center-care target of -1.034.
- **At -1.1 to -1.4** all three targets are met and only $\lambda$ changes materially.
- Employment uncertainty (0.202) and the baseline probabilities are the same in all five.
- The -1.4 search stopped at -1.402 because the rule was already met.

Full-sample simulations on these calibrations (six report scenarios, 2026–2035, one draw per record, single process, L-BFGS-B solver, base rates on the first simulated year; full-sample report):

| Target | -1.0 | -1.1 | -1.2 | -1.3 | -1.4 |
|---|---|---|---|---|---|
| Universal subsidy, ten-year net budget effect ($B) | -1,103.8 | -1,203.9 | -1,318.4 | -1,429.6 | -1,539.8 |
| Mothers employed in 2030: baseline (%) | 63.8 | 63.7 | 63.7 | 63.6 | 63.7 |
| ... change under the universal subsidy (points) | +7.9 | +8.3 | +8.9 | +9.6 | +10.1 |

The other scenarios and the comparison with v1 and v2-dev are in the full-sample report and `note_for_john_anna_inversion.md`.

---

## Part 6. Known limitations

1. **Wage elasticity of caregiver employment.** The model implies about 1.4 (1.41 to 1.44 across the five targets, §5.4). It is not targeted. The team has accepted this as a known limitation (Dec 22).
2. **Baseline employment differs within a targeting group × income quintile only through the model's features.** Two families in the same group and quintile have different baseline employment probabilities only as far as the 16 features and the trees separate them. All remaining variation is treated as transitory taste shocks. The care-cost elasticity of employment the model can reach depends on this: a sharper employment model lowers the ceiling of §5.3 (with the stored wage, employment uncertainty was 0.154 and the targets were out of reach; `inversion_build.md`).
3. **Care probabilities in unobserved work states rest on the cross-section.** They are the chain's prediction for the same family with work status and income percentile changed, so they assume that a caregiver who changed her work state would use care like observably similar families seen in that state. Selection on unobservables into work is not addressed. For families observed not working, the predicted paid-care share if the caregiver worked full time is 0.418 (0.479 among families observed full time; `inversion_build.md`).
4. **The baseline probabilities are imputed, smoothed predictions**, treated as each family's true probabilities (§3.3). A family with a probability near 0 or 1 for an option responds little to any policy. The parameters are not identified by the cross-section.
5. **Price wedges by hours rest on thin data for home-based care.** The household price divides the weekly payment by hours used; the sector price divides the posted full-time rate by 40. Part-time users therefore have higher wedges (in 2024, center users under 20 hours a week have a mean wedge of 1.76 and those at 20 or more 1.23). Since Dec 29, 2026 the model applies a part-time and a full-time factor by care type (§4.5). The home-based factors come from 43 part-time and 102 full-time survey arrangements (effective sample sizes 20 and 39), and the high-priced part-time factor from 94 (effective 45); no standard errors are computed. The factor is one number per care type and hours group: it shifts every family's wedge in proportion and does not change the shape of the distribution within the group. The 20-hour cut is applied to survey hours, while model care is 10 or 40 hours a week.
6. **One draw per record in full-sample runs.** Draw noise in the full-sample results is not measured. The earlier 1% runs with 10 draws gave 88% to 91% of the full-sample ten-year cost of the two subsidy scenarios; sample and draws were not separated (full-sample report).
7. **Top decile of predicted employment** is under-predicted by 1.1 points (2.9 SE) since the bins were dropped (§3.2).
8. **Tuning and scoring share folds.** The booster's settings are chosen on the same folds the held-out scores come from; a nested check was not run. The model check was not rerun after the quintile constants were added (they do not enter it).
9. **Income adjustment details.** Units of the same household are each predicted with only their own caregiver's earnings moved; the observed state keeps past-year earnings of caregivers not now at work (§3.1).
10. **Families with three or more children under 5:** the pair-average inclusive value is an approximation, $B$ holds the other children's care at calibration, and credits are computed per pair (§2.5).
11. **Mechanical cost.** Because each family's imputed care probabilities are reproduced, who uses paid care at baseline differs by family; the ten-year mechanical part of the universal demand subsidy was $196B against $140B for the fitted (redesign) model, both in 1% runs (`inversion_targets_grid.md`).
12. **Scope of what has run.** Processing under the switch needs the full ACS sample. All results here are 2024 data; the 2019 survey year had not been run under inversion when this was written. No full-sample run beyond 2035, with fiscal NPV, or through the SLURM array had been reported on the inversion model (full-sample report, `integration_report.md`); the 1% versions of those paths ran.
13. **Old interfaces and price models.** For an interface without stored price models, the check cannot tell apart two model files trained on the same rows with the same specifications by different code or package versions (`integration_report.md`).
14. **The mix of family types is frozen under the weight-aging rule.** Families with a child under 5 are aged with their children's population growth factors, so the number of families is right to about 1%, but the mix of married and single parents stays that of the data year. Aging 2019 data to 2024 gives 5.4% too few married parents and 13.5% too many single-parent units against 2024 data. This matters for anything that differs by marital status: taxes, the child care credit, subsidy eligibility. No correction is applied (decided Dec 28; `weight_aging_fix.md`).
15. **Child care credit for families with three or more children under 5.** These families are represented by pairs of children, and each pair gets the credit's full expense cap, so the family's creditable expenses can exceed the statutory cap. The effect is at most about $0.05B a year. Left as is (decided Dec 28).
16. **Budget term for those families.** For a pair of children in a family with three or more under 5, the cost of the other children's care enters the budget at the care they use at calibration ($B$, §2.5), in the calibration and in every simulated scenario. It does not respond to a policy. Left as is (decided Dec 28).
17. **Two definitions of a family's weight.** The calibration, the elasticity targets and employment use the primary caregiver's person weight ($W_f$). Family-level dollars in the simulation's totals (taxes, transfers) use the average of the two parents' person weights. Child-level dollars (subsidies, care costs) use each child's own weight. The definitions are kept as they are (decided Dec 28; §2.6).
18. **The child care credit is summed on family weights**, not on children's weights like the subsidy it interacts with. Kept (decided Dec 28).
19. **The reference labor quantity is fixed over the projection** (§4.7), which lowers baseline care wages relative to survey wages as the child population falls. Under a sub-sample the data-year baseline matches survey wages only up to sampling error.

---

## Part 7. History

What was tried before, and why it was set aside. Each result gives three numbers, in this order: (a) (center-care own-price elasticity), (b) (care-cost elasticity of employment), (c) (income-effect elasticity), against the targets of the time, -1.0, -0.15, -0.05.

- **Fitted preference terms with the money term on (the redesign, Dec 16–20).** Care and employment terms were boosted trees fit inside the calibration, refit at each candidate $(\beta,\rho,\lambda)$. Result: -1.026, -0.053, -0.049; the care-cost elasticity of employment stayed near -0.05 in every run. At the calibrated $\beta$ the money term made the model nearly certain about each family's employment (employment uncertainty 0.110) and gave 10.6% of families less than a 1% chance of their observed state. An evaluation took about 20 minutes. (`checkpoint_stage1.md`, `mle_experiments.md`, `alpha_inversion.md`.)
- **Intercept-only variants (Experiments 1 and 2, Dec 20).** Trees replaced by intercepts, pooled or by 24 cells. Calibrated to targets, the care-cost elasticity of employment reached only -0.068 and -0.056. With $(\beta,\rho,\lambda)$ estimated by maximum likelihood the estimates ran to the bounds ($\rho$ 0.5, $\lambda$ 0.05) and the elasticities nearly vanished: the cross-section does not support a money gradient of the calibrated size. (`mle_experiments.md`.)
- **Per-family inversion, first version (Experiment 3, Dec 21).** Care in unobserved states from a care model fit with the money term off; employment from trees fit on the same families. Result: -1.031, -0.145, -0.050 with $\lambda$ at its bound. It showed that under inversion the ratio of the care-cost elasticity of employment to the center-care own-price elasticity is fixed by the baseline probabilities (§5.3). (`alpha_inversion.md`.)
- **A scale on the family-specific baseline money term (Experiment 4, Dec 21–22).** Scales $\tau_E$, $\tau_C$ between the fitted models (1) and full absorption (0). The likelihood put both at 0; the best run reached -1.095, -0.132, -0.050. Less was gained than by inversion. (`tau_experiments.md`.)
- **The v2-dev-style fallback (Dec 22).** Flat logit, per-family inversion, employment probabilities from v1's forest, which includes the stored hourly wage; two targets only. It hit -0.150 and -0.050 with the center-care own-price elasticity untargeted at -1.47. It surfaced two defects that the inversion build fixed: the parameter file's precision and the redrawing of price wedges in sub-samples (§4.1, §4.5). (`legacy_fallback.md`.)
- **Inversion build (Dec 22–23).** First with 13 features including the stored wage: the leak of §3.2, targets not reachable. Then the predicted wage, the three added features, the grid of five targets with bins, and finally quintile constants in place of bins. (`inversion_build.md`, `inversion_targets_grid.md`, full-sample report; decisions in `PROGRESS.md`, Dec 23.)
- **Model changes of Dec 28–29.** Three changes after the review with John and Anna: the reference labor quantity $L_0$ became the model's own labor demand at base prices (§4.7; before, the provider-reported workforce); price wedges got part-time and full-time factors (§4.5; a variant with separate wedge models by hours was tried and dropped, as only three of eight type-by-hours groups had enough arrangements); and caregiver units left the target for (a) (center-care own-price elasticity) (§5.1). On 2024 data and the targets -1.0, -0.15, -0.05, the universal subsidy's ten-year direct cost went from $1,207B to $970B with the wedge factors alone and to $1,098B with all three (final run `202612290652`, on tax shells rebuilt Dec 29; on 2019 data the same code gives $1,211B, run `202612290651`). Leaving caregiver units out of the target moves the measured elasticity by 0.004 (-1.032 without them, -1.028 with them; their own is -0.66). The older calibration methods (the redesign of Dec 16–20 and the pre-chain calibration) were removed from the code in the same cleanup.

---

## Part 8. Reproduction

On Bouchet: `module load R/4.4.1-foss-2022b; export R_LIBS_USER=~/R/libs`. Output goes to `<output root>/<timestamp>/`; the root is `roots: output` in `config/default_paths.yaml` unless `--output-root` is given (interfaces named by `-A`, `-C`, `-b` are read from the same root).

**1. Processing** (8 CPUs; full sample required):
```bash
Rscript src/main.R -r policy_bc_smoke --nsece-year 2024 --acs-only
```
Writes `estimation/data/` (ACS and NSECE tables; the enrollment tables carry the per-state columns and the parent units `hourly_earnings_pred1/2`) and `estimation/models/` (`price_qrf_models_2024.rds`, `ecec_state_income_adjustment_2024.csv`).

**2. Calibration** (8 CPUs, 24 GB):
```bash
Rscript src/main.R -r policy_bc_smoke -A <processing run> --nsece-year 2024 --setup-only \
  --calib-care-target <center-care target>
```
- `--calib-emp-target`, `--calib-hours-target` set the other two targets (defaults -0.15, -0.05).
- `--calib-emp-reuse <run>/estimation/data/calibration_employment_fit_2024.rds` reads the employment model of an earlier calibration on the same interface (use it for runs that differ only in targets).
- `--calib-emp-check` adds the model check (§3.2); `--calib-emp-features` selects another feature set (`plus` is the default; `base` is the first 13 features).
- Outputs: §4.1. The log's summary line gives the parameters, the achieved elasticities and the exactness.

**3. Report run** (six scenarios; `config/runscripts/report_runs.csv` is kept on the cluster and is not in git):
```bash
Rscript src/main.R -r report_runs -C <calibration run> --nsece-year 2024 --sim-sample 100 -n 1 [-f]
```
- `-n 1`: one draw per record; `-f`: fiscal NPV and child-earnings tables; `--sim-sample 1` for a quick check.
- The standard horizon is 2026–2055 (set in the runscript). The five runs of §5.4 used a copy of the runscript cut to 2026–2035, which is not committed.
- The Newton price solver is the default since db960e6; the runs of §5.4 used L-BFGS-B, then the default (`--price-solver lbfgsb`). At full sample the two differ by at most 5.4e-5 $/hour in prices and 2e-6 $B in ten-year budget effects (`integration_report.md`).
- SLURM array: `./slurm/launch_array.sh -r report_runs -n 1 -C <calibration run> ...` (see the README).
- Outputs: `simulation/<scenario>/totals/{levels,deltas}/`, one workbook per scenario; figures with `Rscript src/4_output/report_figures.R <run>`.

**Unit tests:** `Rscript tests/run_tests.R`. The inversion's tests are `tests/testthat/test_inversion_calibration.R` and `test_alpha_inversion.R`; the model's are `test_nested_logit.R`, `test_nested_demand_sim.R`, `test_avg_over_pairs.R`.

---

## Part 9. Sources

Code (`src/shared_functions/` unless noted): `run_calibration_inversion.R`, `invert_calibration_alphas.R`, `fit_inversion_employment.R`, `calib_solve_employment_constants.R` and `calib_solve_constants.R` (the constants solvers and the cross-validation point), `calib_prepare_inner_data.R`, `predict_ecec_chain_by_state.R`, `calib_elasticities.R`, `build_calibration_inner_data.R`, `export_nested_demand.R`, `compute_nested_probs.R`, `draw_nested_choices.R`, `compute_policy_components.R`, `constants.R`, `src/2_calibration/2a_calibration.R`, `src/1_processing/1b_acs_processing.R`, `src/3_simulation/3a_initialize_simulation.R`, `src/3_simulation/3c_run_scenario.R`; on `integration-inversion`, `compute_base_employment_rates.R` and `get_employment_targets.R`.

Reports, in `/nfs/roberts/project/pi_nrs36/hre2/v2dev_review/`: `inversion_full_sample.md` (current employment model, five calibrations, five full-sample runs), `inversion_targets_grid.md` (predicted wage, feature sets, model checks), `inversion_build.md` (first build, the stored-wage leak, the income adjustment), `integration_report.md` (run paths, price models, solver), `alpha_inversion.md`, `mle_experiments.md`, `tau_experiments.md`, `legacy_fallback.md`, `checkpoint_stage1.md` (history), `price_wedge_investigation.md`, `note_for_john_anna_inversion.md`, `PROGRESS.md` (decisions with dates). Targets: `/nfs/roberts/project/pi_nrs36/hre2/elasticity_audit/elasticity_audit_summary.md`.
