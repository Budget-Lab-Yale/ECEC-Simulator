# Demand calibration redesign: design memo

*Revised Dec 17, 2026 on branch `v2-dev-rf-calib-revisions` (worktree `ECEC-Simulator-v2-rf`; the merge of `rf_calib_revisions` into the colleagues' `v2-dev`). Production data year: **2024** (NSECE 2024 + ACS 2024); 2019 is run for comparison only. First written Dec 16, 2026 on `rf_calib_revisions`. This memo describes the design to be implemented and does not describe existing behavior unless it says so. Implementation will be done on this branch, in stages, with a check-in after the inner loop works on the 2024 calibration data (§6). Line references are to this worktree at `c44567a` unless marked otherwise. Items marked **[verify]** are details that are not yet settled or could not be confirmed from the code.*

---

## Changes from the Dec 16 version

The Dec 16 version was written against `rf_calib_revisions`. The design (nested logit, soft-label care fit, ML employment fit, constants contraction, Cardell shocks, three-target outer loop) is unchanged. What changed, and why:

1. **Code base and data year.** Now built on v2-dev (tax shells, MAGI budgets, caregiver units, configurable survey year). Production is 2024. All line references were updated to the current code (2a, 3b, 3c, 3d, `prepare_parent_units.R`, `compute_policy_components.R`, 1b, `constants.R`).
2. **Budget notation (§2.1, §2.2).** $Y$ is v2-dev's MAGI-based income after taxes and credits (except the CDCTC) plus transfers; $C$ is gross cost net of subsidy **and CDCTC**. Because the CDCTC can crowd out the CTC, $Y$ can vary across care choices within a nest, so income is now indexed $Y_{p,e,\mathbf c}$ and the budget is written $NI_{p,e,\mathbf c}$. $V$ is built from `compute_policy_components()` only.
3. **Per-child out-of-pocket cost (new §2.7).** Subsidy and CDCTC are computed per pair, not per child. A single rule attributes them to children by expense share. It is used by the 3+ child budget term $B_{p,e}$ (§2.5) and by target (a) (§5.1).
4. **Caregiver units (new §2.8).** Children with no parent in the household (v2-dev's `caregiver_unit`): employment pinned at the observed nest; care from a constants-only fit to the NSECE no-parent labels; out of the employment fit, employment exactness and targets (b), (c); included in target (a).
5. **Weights (§2.6).** Three weights, stated explicitly: existing $W/\binom m2$ for family-level quantities on pair rows (unchanged), a new pair weight $W/(m-1)$ for child-additive items and the care fit, and $W$ per real family for the employment fit. Employment exactness uses the same weight concept as 3b's `compute_baseline_employment_rates()`, so base-year targeting shifts are zero.
6. **Employment targeting (§3 Step 4, §4.6).** The projection-year shift moves from $V$ onto $\alpha^E$: one scalar per targeting group on both working nests, applied once per real family. Caregiver units are excluded.
7. **Pre-existing 3d bugs for 3+ child families (§2.6).** Child-additive fiscal items counted at $2/m$ and poverty summing family deltas $\binom m2$ times are fixed inside the redesign.
8. **Shocks (§4.3, §4.4).** Implemented on v2-dev's column-streamed draw loop in 3c. At $\lambda=1$ it must reproduce today's draws for 1- and 2-child families (regression test).
9. **Targets (§5.1).** (a) perturbs parents' out-of-pocket cost of High- and Low-Priced Center-Based only, by the expense-share rule; (b) perturbs $C$ (net of subsidy and CDCTC), as v2-dev's helper does; (c) unchanged. All perturbations are built from `compute_policy_components()` outputs.
10. **Reference point and testing (§5.2, Part 6).** Reference $(\beta,\rho)$ comes from v2-dev's own (old-method) calibration on the 2024 shell interface. A 1% calibration sample cannot run against the tax shells, so the inner loop is developed on subsampled calibration data and the smoke test uses `-A <shell interface> --sim-sample 1`. Comparisons are against v2-dev's own calibration on the same interface.
11. **Known limitation (§2.1, Part 9).** Units whose income does not change with employment in the tax shells are left as is for now.
12. **Updated definitions behind the features (§2.3).** NSECE part-time line, same-sex caregiver rule, mid-rank income percentiles.
13. **Files to touch (Part 8)** extended to cover v2-dev's structure.

---

## Part 1. What is being replaced and why

### 1.1 The current calibration (v2-dev 2a)

`src/2_calibration/2a_calibration.R` fits a **flat multinomial logit** over the full choice set. Each choice is one employment state of the primary caregiver plus a care option for each child: 39 choices for one-child units and 507 for two-child units, where 13 care options per child × 3 employment states gives $13 \times 3$ and $13^2 \times 3$. (v2-dev's own code had 45/675; the merge brought in the 13-option catalog with merged Home-Based.) The steps are:

1. **Budgets.** For each parent unit type, `build_calibration_type_data()` (2a:222) builds the budget with a local `budget()` (2a:255–270): `apply_tax_policies()` then `compute_policy_components()`, which returns `Y_matrix`, `C_matrix` and `net_income_matrix` for every choice. A wage-perturbed budget uses the tax shells' `pt_101` / `ft_101` states (`raise_wages()`, 2a:201). Units come from `prepare_parent_units()` (called at 2a:1641), which also performs the pseudofamily split.
2. **Probabilities.** For each parent unit (pseudofamily, if the unit has 3+ under-5 children), build a probability vector over all choices (2a:272–330):
   $$\hat p_{f,(e,c)} = \hat\pi_f(e)\,\hat p_f(c \mid e),$$
   where $\hat\pi_f(e)$ is an imputed employment probability (v2-dev 1b's employment random forest, `p_employment.<e>`) and $\hat p_f(c\mid e)$ is the imputed care probability **at every employment state $e$** (`p_enrollment.<e>`, `p_joint.<e>`), including states the caregiver was not observed in.
3. **Inversion.** For candidate $(\beta,\rho)$, compute $V_{f,j} = \beta\,u_\rho(NI_{f,j})$ and **invert family by family** (`compute_alpha_matrix()`, 2a:401):
   $$\alpha_{f,j} = \log \hat p_{f,j} - V_{f,j}, \qquad \text{normalized so } \alpha_{f,1}=0.$$
   By construction, $\mathrm{softmax}(\alpha_f + V_f) = \hat p_f$ exactly, for every family.
4. **Targets.** Choose $(\beta,\rho)$ by grid search (2a:892–893) plus Nelder–Mead (objective at 2a:840) to hit two elasticities: default care-cost participation elasticity $-0.15$ (`part_cost`) and hours-income elasticity $-0.05$ (`hours_income`); `calib_targets`, 2a:1684–1730. The elasticity helpers are `compute_pooled_elasticity()` (2a:663) and `compute_pooled_{cost,wage,paid_care,income}_elasticity_crra()` (2a:711–835). The by-AGI-quintile reporting block is at 2a:1013–1262. Elasticity weights are $(\texttt{per\_weight1}+\texttt{per\_weight2})/2$, with caregiver units at weight 0 (2a:482–489).
5. **Outputs.** `alpha_<type>_<year>.rds` (2a:1351) and `demand_params_<year>.yaml` with a `tax_shells` stamp (2a:1359–1370).
6. **Simulation.** `match_alpha_to_parent_units()` (3c:311) matches alphas by keys; `compute_base_utility_matrix()` (3c:367) builds $V$ from the same `compute_policy_components()`; `probs_from_base_utility()` (3c:434) adds the group employment shift to $V$ in the working columns and calls `compute_probs_from_alpha()`. At the equilibrium the type's log-probabilities are stored (`V_log`, 3c:1518–1538). Each pseudofamily row then gets iid standard Gumbel shocks over all 39/507 options, streamed column by column with a running argmax (3c:1762–1821), seeded by `year_seed + i` per type and reused across the scenarios of a year.

### 1.2 Why it has to change

- **Every source of variation not in $V$ goes into a family-specific intercept.** Each family gets its own $\alpha_f$ with no smoothing across families. Families whose imputed probability is near one stay near one under any policy, because a logit's response is $\partial P/\partial V = P(1-P)$.
- **It needs inputs that the merged branch no longer produces.** After merging our 1b, ACS processing imputes care given **observed** employment only. The employment random forest and the counterfactual-employment care columns (`p_enrollment.<e>`, `p_joint.<e>`) are removed because of selection on unobservables; `p_employment.<e>` is now the observed-state 0/1 indicator. v2-dev's own 1b still produces these inputs, so v2-dev's 2a runs there, but on this branch `run_calibration()` stops with an explicit error (2a:1505–1521). No side path keeping v2-dev's employment RF was adopted (merge plan, decision 11), so this branch cannot calibrate until the redesign is built.
- **It treats imputed probabilities as structural.** They are smoothed predictions from an NSECE model, not each family's true choice probabilities.

### 1.3 The new approach in one paragraph

The imputed ACS care probabilities $\hat p$ are treated as **smoothed choice data** (soft labels). The care preference functions $\alpha^C$ are fit by **maximum likelihood** across families. They are functions of observed child and family characteristics, so they are shared by all families with the same characteristics, and they use no family-specific intercepts. The model is a **nested logit** with nests equal to the caregiver's employment state. Employment preferences $\alpha^E$ are fit by ML on **observed** employment, which is real 0/1 data. An outer loop sets $(\beta,\rho,\lambda)$ to match three elasticities. The simulation uses an exact GEV shock construction (Cardell) that keeps shocks persistent across scenarios. Caregiver units get a pinned nest and a constants-only care model (§2.8).

---

## Part 2. Model

### 2.1 Notation

| Symbol | Meaning |
|---|---|
| $f$ | a real family (ACS parent unit) |
| $W_f$ | family weight of $f$: the primary caregiver's person weight. On pair rows it is carried as `per_weight_pc` $=W_f/K_f$, so $\sum_{p\in f}$ `per_weight_pc` $=W_f$ (§2.6) |
| $m_f$ | number of under-5 children in $f$ |
| $p$ | a pseudofamily (an unordered pair of $f$'s under-5 children); for $m_f\le 2$ the family is its own single pseudofamily |
| $K_f = \binom{m_f}{2}$ | number of pseudofamilies of $f$ (1 if $m_f \le 2$) |
| $e \in \mathcal E = \{\text{none},\text{pt},\text{ft}\}$ | primary caregiver's employment state; also the nest index |
| $e^{\text{obs}}_f$ | observed (ACS at-work) employment state of $f$'s caregiver (`employment_observed`) |
| $c \in \mathcal C$ | one child's care option: one of 13 (type × hours) classes, e.g. High-Priced Center-Based ft; Parent Only has no hours |
| $t(c) \in \mathcal T$ | the care *type* of option $c$ (7 types including Parent Only) |
| $\mathcal C^{\text{ctr}}\subset\mathcal C$ | the High- and Low-Priced Center-Based options (4 options) |
| $\mathbf c = (c_1,c_2)$ | the care options of the two children of a pseudofamily (169 cells); for only children, $\mathbf c = c_1$ |
| $X_{i}$ | care-preference features of child $i$ (§2.3) |
| $Z_f$ | employment-preference features of family $f$ (§2.3) |
| $Y_{p,e,\mathbf c}$ | income before care costs: `compute_policy_components()$Y_matrix` $=$ MAGI at $e$ $-$ taxes $+$ transfers, where taxes are federal income tax after all credits except the CDCTC (so net of EITC and CTC), plus payroll tax and any `policy_tax` adjustment (`compute_policy_components.R:104`). Earnings at unobserved $e$ come from v2-dev's counterfactual hours and weeks forests and are taxed in the tax shells. $Y$ depends on $\mathbf c$ only where the nonrefundable CDCTC crowds out the CTC; otherwise it is constant within a nest |
| $C_{p,e,\mathbf c}$ | out-of-pocket care cost of pseudofamily $p$'s two children: `C_matrix` $=$ gross cost (price × price wedge × hours, plus Other Paid) $-$ demand subsidy $-$ CDCTC (`compute_policy_components.R:105`). The CDCTC is computed per tax return on the pair's expenses (§2.7) |
| $NI_{p,e,\mathbf c}$ | $Y_{p,e,\mathbf c}-C_{p,e,\mathbf c}$ (`net_income_matrix`) |
| $B_{p,e}$ | expected out-of-pocket cost of $f$'s *other* $m_f-2$ under-5 children in nest $e$ (0 if $m_f \le 2$; §2.5) |
| $\pi^{\text{cpi}}$ | CPI factor from the ACS base year to the simulation year (`cpi_factor_2019`, a legacy name; it is computed from `acs_base_year`, `prepare_year_context.R:73`). It is 1 in calibration |
| $u_\rho(x)$ | CRRA utility, $x^{1-\rho}/(1-\rho)$, with $x$ floored at 1 (`crra_utility()`, 2a:31 and 3c:271) |
| $\beta$ | marginal-utility scale on net income |
| $\rho$ | CRRA curvature |
| $\lambda \in (0,1]$ | nest (dissimilarity) parameter, one value for all families |
| $\hat p_i(c)$, $\hat p_p(\mathbf c)$ | imputed child marginal and pair joint care probabilities at the observed employment state (merged 1b output: `p_enrollment`, `p_joint`) |

For an only child the subscript $p$ is the family $f$ and $\mathbf c=c$, so the budget terms are $Y_{f,e,c}$, $C_{f,e,c}$, $NI_{f,e,c}$.

**Known limitation: units whose income does not change with employment.** In the tax shells, a caregiver who is a dependent on another return (e.g. a young mother claimed by her parent, so $Y$ is the claimant's whole return) or a non-filer has the same MAGI in every work state. In 2019 this was 5,492 of 123,443 units (4.4% unweighted). For them $V$ carries no income return to work, so all of their employment variation goes to $\alpha^E$, and they contribute no $V$-driven response to targets (b) and (c). They are left as they are for now (to be discussed with John Ricco). The inner loop reports their weighted share in 2024 [verify: 2024 count and weighted share not yet computed].

### 2.2 Utility

For a pseudofamily $p$ with two children $i_1, i_2$, choosing employment $e$ and care cells $\mathbf c=(c_1,c_2)$:
$$
U_{p,e,\mathbf c} \;=\; \alpha^E_e(Z_f) \;+\; \underbrace{\alpha^C_{e,c_1}(X_{i_1}) + \alpha^C_{e,c_2}(X_{i_2}) + \kappa_e(c_1,c_2) + V_{p,e,\mathbf c}}_{\equiv\, w_{p,e,\mathbf c}} \;+\; \varepsilon_{p,e,\mathbf c},
$$
$$
V_{p,e,\mathbf c} = \beta\, u_\rho\!\left(\frac{NI_{p,e,\mathbf c} - B_{p,e}}{\pi^{\text{cpi}}}\right) = \beta\, u_\rho\!\left(\frac{Y_{p,e,\mathbf c} - C_{p,e,\mathbf c} - B_{p,e}}{\pi^{\text{cpi}}}\right).
$$
For an only child, drop the second-child term, $\kappa$ and $B$: $w_{f,e,c} = \alpha^C_{e,c}(X_i) + \beta u_\rho(NI_{f,e,c}/\pi^{\text{cpi}})$.

- $NI$ is taken from `compute_policy_components()` (2a's `budget()`; 3c's `compute_base_utility_matrix()`). The redesign does no budget arithmetic of its own: every perturbation and the $B$ term are defined as operations on that function's outputs (§2.7, §5.1).
- $B_{p,e}$ enters $V$ only. It is not part of $C$, so the accounting budgets in 3d (`mech_pc_list`, `baseline_pc_list`) do not change.
- $\alpha^E_e(Z_f)$: employment preference (the utility of nest $e$ that does not depend on care). Normalization: $\alpha^E_{\text{none}} \equiv 0$.
- $\alpha^C_{e,c}(X)$: care preference for option $c$ of a child with features $X$ when the caregiver is in state $e$. **The same function applies to only children and to each sibling of a pair** (symmetric: no "older/younger" roles). Normalization: $\alpha^C_{e,\text{Parent Only}} \equiv 0$ for every $e$.
- $\kappa_e(c_1,c_2)$: sibling concordance, **constants only**:
  $$\kappa_e(c_1,c_2) = \sum_{t\in\mathcal T} \theta_{e,t}\,\mathbf 1[t(c_1)=t(c_2)=t] \;+\; \phi_e\,\mathbf 1[c_1=c_2].$$
  $\theta_{e,t}$ is the bonus for both children having the same type $t$, and $\phi_e$ is the extra bonus for also having the same hours. That gives $3\times(7+1)=24$ parameters.
- Income enters **only** through $V$. Neither $\alpha^C$ nor $\alpha^E$ uses income as a feature.
- $\varepsilon$: GEV nested-logit shocks with nests $\mathcal E$ and dissimilarity $\lambda$ (Part 4).

**Choice probabilities.** Define the within-nest inclusive value
$$I_{p,e} = \log \sum_{\mathbf c} \exp\!\left(w_{p,e,\mathbf c}/\lambda\right).$$
Then
$$
P_p(\mathbf c \mid e) = \exp\!\left(w_{p,e,\mathbf c}/\lambda - I_{p,e}\right), \qquad
P_f(e) = \frac{\exp\!\left(\alpha^E_e(Z_f) + \lambda I_{f,e}\right)}{\sum_{e'} \exp\!\left(\alpha^E_{e'}(Z_f) + \lambda I_{f,e'}\right)},
$$
with $I_{f,e} = I_{p,e}$ when $K_f=1$ (for $K_f>1$, see §2.5). The within-nest correlation of the shocks is $1-\lambda^2$. At $\lambda = 1$ the model reduces to a flat logit.

The nested model has three reference zeros ($\alpha^C_{e,\text{Parent Only}}=0$ for each $e$) plus $\alpha^E_{\text{none}}=0$, so it must **not** be routed through `compute_probs_from_alpha()`, which detects a single reference column by the column count. A new `compute_nested_probs()` returns $P_p(\mathbf c\mid e)$, $I_{p,e}$, $I_{f,e}$ and $P_f(e)$.

### 2.3 Features (pinned Dec 16; all revisited after the 2024 update)

Here $X_{\text{imp}}$ is the Stage A imputation feature vector (`get_ecec_imputation_specs()`): `age`, `male`, `income_pctile`, `n_members`, `region`, `has_partner`, `p.age_pc`, `p.age_partner`, `single_father`, `employment_choice_pc`, `partner_employment`, `n_under5`.

- **$\alpha^C$ features $X$:** $X_{\text{imp}}$ minus `income_pctile`. The caregiver's employment `employment_choice_pc` becomes the nest $e$. It still enters the booster as an input, so $\alpha^C_{e,c}(X)$ can be evaluated at any $e$, including counterfactual nests. Partner employment stays a feature.
- **$\alpha^E$ features $Z$:** caregiver sex and age, partner presence and partner employment, `single_father`, `n_under5`, child ages, household size, and region. **Excluded:** income in any form and the caregiver's potential wage. Wage effects run only through $Y$ in $V$.
  - Source: `prepare_parent_units()` exposes `pc_male`, `pc_age`, `n_parents`, `region`, `child_age.1/2`, `hours_secondary` and `secondary_works`. It does not expose `n_members` or `single_father`; join them from the chain's ACS features (`build_ecec_features()` output in 1b, 1b:1187) by `hh_id`, `parent_unit_id`.
  - Partner employment in $Z$ uses the same definition as the chain's ACS feature `partner_employment`, not `secondary_works` (which counts job-absent partners as working, for the demand-policy work test).
  - $Z$ is family-level. For 3+ families, the pair rows carry only the pair's ages, so child ages in $Z$ are family summaries (youngest and oldest under-5 age) plus `n_under5` [verify: exact age summaries].
- **Definitions inherited from the merge** (they change the nests and the features, not the design):
  - The NSECE part-time line is `NSECE_WORK_LINE` = 26 hours (2019) / 28 hours (2024) (`constants.R:121`), for both caregivers and partners, on the NSECE training side. It was set by rank to match the ACS share below 35 hours. On the ACS side the nests $e$ still use the 35-hour line.
  - The primary caregiver rule is the shared `get_primary_caregiver()`: the mother in two-parent families; in same-sex couples, the parent with fewer hours (ties to person 1).
  - `income_pctile` (used by the imputation, not by $\alpha^C$ or $\alpha^E$) is assigned by `assign_income_pctile()` with mid-rank ties.
- Education, race, nativity, disability, older children, and the treatment of non-caregiver income are deferred to the post-2024 list (Part 9).

### 2.4 Elasticity-relevant parameters

The outer loop sets $\theta^{\text{out}} = (\beta,\rho,\lambda)$ (Part 5). Everything else ($\alpha^C$, $\kappa$, $\alpha^E$, the caregiver-unit constants, and the calibration constants) is set by the inner loop given $\theta^{\text{out}}$ (Part 3).

### 2.5 Families with 3+ under-5 children

These families are represented, as now, by all $K_f=\binom{m_f}{2}$ pseudofamilies (`pseudofamily_split()`, `src/shared_functions/prepare_parent_units.R:301`, called from `prepare_parent_units()` at :91 and shared by 2a and simulation). Changes:

1. **One employment choice per real family.** The family inclusive value is the pair average rescaled by $m_f-1$:
   $$I_{f,e} = \frac{1}{m_f-1}\sum_{p\in f} I_{p,e}.$$
   This is exact if care utility is additive across children. In that case $I_{p,e} = \iota_{i,e}+\iota_{j,e}$ for child-level inclusive values $\iota$. Each child appears in $m_f-1$ pairs, so $\sum_p I_{p,e} = (m_f-1)\sum_i \iota_{i,e}$, which is $(m_f-1)$ times the family's true inclusive value. Concordance and the non-separable CRRA term make this an approximation. Computing it needs a family index within `c2plus` (all $m\ge3$ families are there; `c1` is unaffected).
2. **Care drawn per pseudofamily given the shared $e$**, from $P_p(\mathbf c\mid e)$.
3. **Budget term.** Without $B$, each pair's $V$ ignores the cost of the family's other children, so it overstates disposable income. Using the per-child out-of-pocket cost $C^{\text{child}}_{i\mid q,e,\mathbf c}$ of §2.7 (child $i$'s share of pair $q$'s cost, net of demand subsidy and of its expense share of the pair's CDCTC), define child $i$'s expected out-of-pocket cost in nest $e$, averaged over the $m_f-1$ pairs it appears in:
   $$\bar C_{i,e} = \frac{1}{m_f-1}\sum_{q\ni i}\ \sum_{\mathbf c} \pi_q(\mathbf c\mid e)\, C^{\text{child}}_{i\mid q,e,\mathbf c},$$
   and
   $$B_{p,e} = \sum_{i \in f\setminus p} \bar C_{i,e},$$
   where $\pi_q(\mathbf c\mid e)$ is the probability of cell $\mathbf c$ for pair $q$ in nest $e$:
   - **Calibration:** start from the imputation, then replace it with the fitted model's $P_q(\mathbf c\mid e)$ and refit, for 1–2 rounds. The start needs care probabilities at **all** $e$ for children in 3+ families. **The merged 1b must save counterfactual-$e$ child marginals for 3+ families**; it currently saves only the observed state (single `p_enrollment` column). The chain takes `employment_choice_pc` as a feature, so these marginals are a prediction step only. For the start, $\pi_q(\mathbf c\mid e)\approx\hat p_{i}(c_1\mid e)\,\hat p_{j}(c_2\mid e)$ (product of marginals) [verify: acceptable for the first round only; it is replaced by model joints].
   - **Simulation:** recompute $B$ inside the equilibrium loop, because $C$ depends on equilibrium prices. $L$-BFGS-B uses finite-difference gradients, so $B$ must be a deterministic function of $P$: use a fixed number of fixed-point passes (e.g. 2) from a fixed start (the calibration-time $\pi$) at every objective evaluation, not a value carried over from the previous evaluation. $\pi$ does not depend on $\alpha^E$ or the employment shifts, so $B$ and $I$ are computed before the shift solve.
   - **Caveat (pre-existing).** Each pair's CDCTC is computed on that pair's expenses alone, so each pair can use the full 2-child expense cap. For 3+ families the per-pair CDCTC, and so the per-child CDCTC shares in $\bar C_{i,e}$, are overstated. The redesign does not try to recompute a family-level CDCTC.

### 2.6 Weights (pinned Dec 16; restated Dec 17)

Three weights, plus the existing child weights:

| Weight | Column (pair rows) | Value | Use |
|---|---|---|---|
| family-level | `per_weight1`, `per_weight2`, `per_weight_pc` (**unchanged**) | $W/\binom{m}{2}$ | family-level quantities on pair rows: taxes, EITC/CTC, employment counts, distributional and mechanical tax change, employment targeting base rates and shift solve, child-earnings rank cutpoints |
| pair | **new** `per_weight_pair` | $W_f/(m_f-1)$ $\big(=\tfrac{m_f}{2}\cdot\texttt{per\_weight\_pc}\big)$ | child-additive items on pair rows (demand subsidy, CDCTC, transfers, supply and employer subsidies) and the care ML fit (§3 Step 1) |
| employment | one row per real family | $W_f$ $\big(=\sum_{p\in f}\texttt{per\_weight\_pc}\big)$ | employment ML fit (§3 Step 3); employment exactness (§3 Step 4); targets (b), (c) |
| child | `child_weight.1`, `child_weight.2` (unchanged; already $\div(m-1)$ by the split) | child person weight $/(m-1)$ | child-level aggregates (care shares, center participation, allocation, $Q_d$, child earnings); care exactness; target (a) |

- For $m_f \le 2$, all of these reduce to the unadjusted weights.
- With $W_f/(m_f-1)$ per pair, each child's total weight across its $m_f-1$ pairs is $W_f$. `pseudofamily_split()` (`prepare_parent_units.R:426–446`) divides family weights by $\binom m2$, which is correct for family-level totals and stays as it is. Changing `per_weight1/2` to $W/(m-1)$ would overstate every family-level total by $m/2$, so the pair weight is a **new column** added after the split.
- **Employment weight = 3b's weight.** 3b's `compute_baseline_employment_rates()` (3b:767–823) takes the `per_weight_pc`-weighted mean of `p_employment.pt + p_employment.ft` over pair rows, by `pc_group`. Since $\sum_{p\in f}\texttt{per\_weight\_pc}=W_f$ and all pairs of a family share $P_f(e)$, the employment fit, the exactness constants, and the base-year targeting all use the same weight. In the merged branch `p_employment.<e>` is the observed indicator, so 3b's base rates are the observed group rates and the exact $\delta^E$ constants (§3 Step 4) make the base-year shift zero [verify: exactly zero only at calibration prices on the full sample; the base-year equilibrium prices and `--sim-sample` < 100 leave small shifts].
- v2-dev's 2a weights the elasticities by $(\texttt{per\_weight1}+\texttt{per\_weight2})/2$ (2a:482–483). The redesign replaces this with $W_f$ for (b), (c) and child weights for (a).

**Existing bugs (fix in the rebuild).**
- `compute_pooled_paid_care_elasticity_crra()` (2a:762) weights each pseudofamily by $(\texttt{per\_weight1}+\texttt{per\_weight2})/2$ after the $\binom m2$ split, then sums **both** children's paid hours. Each child appears in $m-1$ pairs, so a child in a 3+ family gets weight $(m-1)/\binom m2 = 2/m$ of its family weight instead of 1. Target (a) replaces this helper.
- **3d, child-additive fiscal items at $2/m$.** `aggregate_year_fiscal_cost_by_age()` (3d:924; weights at 3d:962–985), `aggregate_fiscal_cost()` (3d:1020; 3d:1049, 1098–1107) and `compute_mechanical_fiscal_effect()` (3d:1117; 3d:1170–1194) weight each pair row's subsidy, CDCTC, transfer and supply/employer subsidies by `parent_unit_weight` $=W/\binom m2$. Summed over pairs, each child's item counts $(m-1)/\binom m2 = 2/m$ times. Fix: weight child-additive items by `per_weight_pair`; keep `parent_unit_weight` for taxes, EITC and CTC.
- **3d, poverty sums family deltas $\binom m2$ times.** `aggregate_year_poverty_impact()` (3d:1767) sums pair rows within (`hh_id`, `spm_unit_id`, `epsilon_id`) without weights (≈3d:1910–1925), so family-level tax, transfer and earnings deltas count $K$ times and child cost deltas $m-1$ times. Fix: weight each pair row's family-level deltas by $1/K_f$ and child-level deltas by $1/(m_f-1)$ before the SPM sum.
- These fixes go in with the redesign (decided Dec 17), as a separate commit so their effect on outputs can be isolated.
- Transfers: `policy_transfer` files return a pair-level matrix. Whether a given transfer is per child (pair weight) or per family (family weight) depends on the policy [verify: per policy file].

### 2.7 Per-child out-of-pocket cost (new)

`compute_policy_components()` returns the subsidy and the CDCTC per pair (n × K), not per child. Its per-return CDCTC already splits a pair's expenses between children by gross-cost share (`compute_policy_components.R:384–392`, using `base$child1_cost_matrix`, `base$child2_cost_matrix`). The redesign uses the same rule. For pair $q$ with children $k=1,2$ at $(e,\mathbf c)$:
$$
s_{k\mid q,e,\mathbf c} = \frac{G_{k\mid q,e,\mathbf c}}{G_{1\mid q,e,\mathbf c}+G_{2\mid q,e,\mathbf c}}, \qquad
C^{\text{child}}_{k\mid q,e,\mathbf c} = s_{k\mid q,e,\mathbf c}\; C_{q,e,\mathbf c},
$$
where $G_{k\mid q,e,\mathbf c}$ is child $k$'s gross cost (`child<k>_cost_matrix`) and $C_{q,e,\mathbf c}$ is the pair's out-of-pocket cost (`C_matrix`). So $\sum_k C^{\text{child}}_k = C$ exactly: the pair's subsidy and CDCTC are attributed to children in proportion to gross expenses. When both gross costs are 0, $s=\tfrac12$ (and $C$ is 0 unless a subsidy or credit is nonzero at zero cost) [verify: zero-gross convention]. For an only child, $C^{\text{child}}=C$.

- Used by: $B_{p,e}$ (§2.5) and target (a) (§5.1).
- Implemented as a helper next to `compute_policy_components()` in `compute_policy_components.R`, taking its output list (`base`, `C_matrix`) as input, so no budget arithmetic is repeated elsewhere [verify: placement, e.g. a `child_oop_matrices()` helper].
- This is an **implementation choice to confirm at check-in**: the expense share treats subsidies and the credit as proportional to gross cost within a pair, which is not exact for subsidies that differ by child (e.g. by age or sector).

### 2.8 Caregiver units (new)

Caregiver units (`caregiver_unit = 1`; children with no parent in the household, attached to a responsible grandparent or the householder in 1b) are about 3.6% of under-5 children (2019) [verify: 2024 share]. In v2-dev their work is held at observed, their care labels come from the NSECE no-parent distribution, and `pc_group = 'caregiver'` (`prepare_parent_units.R:142`), which is outside employment targeting.

- **Employment:** pinned at the observed nest: $P_f(e)=\mathbf 1[e=e^{\text{obs}}_f]$ (equivalently $\alpha^E_e=-\infty$ for $e\ne e^{\text{obs}}_f$). They are excluded from the employment ML fit, from employment exactness, and from targets (b) and (c). In simulation they draw care within their pinned nest only and are skipped by the employment shift solve (already true through `pc_group`).
- **Care labels:** the NSECE no-parent distribution by whether the caregiver works (`no_parent_care_dist`, 1b:1072), written in the chain's output format (child marginals; pair joints for all $\binom m2$ pairs with the NSECE sibling tie rate `sibling_tie_rate`, 1b:1123, applied to every pair; 1b:1244–1305).
- **Care preferences:** a constants-only model, not the boosted $\alpha^C$:
  $$\alpha^{C,\text{cg}}_{e,c} = \delta^{\text{cg}}_{w(e),c}, \qquad w(e)=\mathbf 1[e\ne\text{none}],$$
  with 12 free constants per value of $w$ (Parent Only fixed at 0). The constants solve the score equations for their child-level care shares by $w$ exactly (the same contraction as §3 Step 4), with $V$ as the offset. For pairs, the labels' sibling tie is matched by a separate same-cell constant $\phi^{\text{cg}}_{w}$ [verify: proposed; the shared $\kappa$ would not reproduce the label tie rate].
- **Prices:** they respond to prices through $V$ within their nest.
- **Target (a):** included, with child weights. This is stated here for confirmation at check-in [verify].

---

## Part 3. Inner loop: fitting $\alpha^C$, $\kappa$, $\alpha^E$ given $(\beta,\rho,\lambda)$

Inputs: the calibration data for each type (one row per pseudofamily): the `prepare_parent_units()` columns, $Y$, $C$ and the per-child cost shares by cell from `compute_policy_components()` at the calibration supply prices, the labels $\hat p$ at the observed nest, and the features $X$, $Z$. Prices are fixed during calibration, so $NI$ is computed once; only $V$ changes with $(\beta,\rho)$ and with $B$. Caregiver units enter Step 1 only through their constants (§2.8).

### Step 1. Care: ML on soft labels within each family's observed nest

**Objective.** For each pseudofamily $p$ of a non-caregiver unit, use only its observed nest $e^{\text{obs}}_f$, the nest where the imputed care probabilities apply. The weighted soft-label log-likelihood is
$$
\mathcal L^C = \sum_{p} \frac{W_f}{m_f-1} \sum_{\mathbf c} \hat p_p(\mathbf c)\,\log P_p(\mathbf c \mid e^{\text{obs}}_f).
$$
For only children, the sum runs over $c$ with labels $\hat p_i(c)$.

**Estimator.** The functions are fit with xgboost on the $\lambda$-scaled margin. Write $a_{e,c}(X) \equiv \alpha^C_{e,c}(X)/\lambda$ and $\tilde\kappa \equiv \kappa/\lambda$:
- **Booster rows and labels.** One row per child-in-pseudofamily. The inputs are $X_i$ with $e$ as a feature. There are 13 output classes, with the Parent Only class fixed at 0 (zero gradient and hessian).
- **Offset.** The offset is $V/\lambda$, where $V$ comes from $NI$ and $B$ as in §2.2. For only children it enters as xgboost `base_margin`. For pairs, $V_{p,e,\mathbf c}$ is not separable across children, because the CRRA term is applied to the pair's whole budget and $Y$ may itself vary with $\mathbf c$. A **custom objective** therefore evaluates the 169-cell softmax with the full $V_{p,e,\cdot}$ as offset and returns per-child gradients:
  $$\frac{\partial \mathcal L^C}{\partial a_{e,c}(X_{i})} = \hat p_{i}(c) - P_{i}(c\mid e), \qquad \frac{\partial^2 \mathcal L^C}{\partial a_{e,c}(X_{i})^2} = -P_{i}(c\mid e)\big(1-P_{i}(c\mid e)\big),$$
  where $P_i(c\mid e)$ is the model's marginal for child $i$ in the pair. The gradient is the label marginal minus the model marginal. The diagonal hessian is exact.
- **Concordance.** Alternate between boosting rounds for $a$ (with $\tilde\kappa$ held fixed) and a plain Newton ML step for the 24 constants $\tilde\kappa$ (with $a$ held fixed).

**Complexity: matched to imputation, not cross-validated.**
- **Trees:** Stage A settings: depth 2, `min_child_weight` 20, `eta` 0.05 (to be reset if the harness rerun on 2024 labels changes them; Part 9).
- **Rounds:** grow until the weighted mean per-child total-variation distance between the model marginal $P_i(\cdot\mid e^{\text{obs}})$ and $\hat p_i(\cdot)$ falls to the imputation's own seed noise. On the pre-v2 2019 interface this was 0.009–0.012 (TV between independently seeded 5-seed imputation ensembles, Nov 20). **It must be recomputed on the merged 2024 interface** before it is used. **Proposed implementation default:** income is excluded from $X$, so some income gradient in $\hat p$ may not be reproducible through $V$ alone. Stop when the TV reaches the threshold or when it plateaus, and report the TV reached.

**Why cross-validation is invalid here.**
- The labels are a deterministic function of $X_{\text{imp}}$: $\hat p = g(X_{\text{imp}})$. They carry no sampling noise.
- A held-out fold's labels therefore come from the same $g$ as the training labels. As complexity grows, held-out loss keeps falling toward the fit of $g$ itself, and CV never sees an overfitting turn.
- The split between signal and noise was already made once, by the imputation harness's household-grouped CV on **real** NSECE outcomes (including its shrinkage toward the baseline).
- So the right complexity for $\alpha^C$ is "reproduce $g$ to within its own estimation noise, using the same tree complexity." It is not "whatever minimizes held-out loss on $g$'s outputs."

**Why this is not the old inversion.**
1. **Cell-level, not family-level.** $\alpha^C$ is a function of $X$ (without income) with Stage A complexity. Families with the same $X$ share the same $\alpha^C$. The old $\alpha_f$ was a free intercept per family and choice.
2. **$V$ varies within $X$-cells.** Income, taxes, credits, price wedges, and subsidies differ across families with the same $X$. The fit is therefore a compromise across those families. Within a cell, the model's probabilities move only through $V$, and the data do not determine that variation family by family.
3. **The labels are already smooth.** On the pre-v2 2019 interface 202611201556, the median child's largest $\hat p$ was 0.40. Only 1.4% of children had a maximum above 0.9, none above 0.95, and 20% above 0.8 (almost all Parent Only). For pairs, the joint maximum exceeded 0.8 for 5%. Near-certain families were rare in the labels, so near-certain fitted probabilities would be rare too. These statistics are to be recomputed on the merged 2024 interface (v2-dev data: Census-crosswalk tax units, NSECE v2, caregiver units, new part-time line and income percentiles).
4. **Income is excluded from the features.** The income gradient of $\hat p$ has to be explained by $\beta u_\rho(\cdot)$. It cannot be absorbed into intercepts.
5. **Counterfactual nests come from the model.** $P_p(\cdot\mid e')$ for $e' \ne e^{\text{obs}}$ is $\alpha^C$ evaluated at $e'$ with $V$ at $e'$, not an imputed counterfactual.

### Step 2. Inclusive values for all nests

For every pseudofamily and every $e\in\mathcal E$, including counterfactual nests, compute $I_{p,e}$ from $\alpha^C_{e,\cdot}$, $\kappa_e$, and $V_{p,e,\cdot}$. Then form $I_{f,e}$ (§2.5). Caregiver units need $I$ only in their observed nest.

### Step 3. Employment: ML on observed outcomes

$$
\mathcal L^E = \sum_{f\,:\,\text{not caregiver unit}} W_f \log P_f\!\left(e^{\text{obs}}_f\right), \qquad \text{margin}_{f,e} = \alpha^E_e(Z_f) + \underbrace{\lambda I_{f,e}}_{\text{offset}}.
$$
- **Rows:** one per **real** family, weight $W_f$ (§2.6). Caregiver units are excluded.
- **Labels:** observed 0/1 employment (`employment_observed`).
- **Booster:** a 3-class xgboost with $\lambda I_{f,e}$ as `base_margin` and the `none` class fixed at 0.
- **Tuning:** depth, `min_child_weight`, and rounds are chosen by household-grouped CV. This is valid here because the outcome is real data with real noise. (Accepted default: CV boosting rather than a single tree.)
- Units whose $Y$ does not vary with $e$ (§2.1) stay in the fit; their employment is explained by $\alpha^E$ alone.

Steps 1–3 are standard two-step nested-logit estimation: lower level, then inclusive values, then upper level.

### Step 4. Final unregularized constants contraction

Boosting is shrunken and stopped early, so its fitted aggregates are close to the targets but not exact. A final step adds unpenalized constants and solves the ML score equations exactly. For a logit with an unpenalized constant on option $k$ over a set of rows $R$, the first-order condition is
$$\sum_{r\in R} w_r\big(y_{r,k} - P_{r}(k)\big)=0,$$
so weighted predicted shares equal weighted label shares. Soft labels $\hat p$ can replace $y$. The constants and their targets are:

| Constant | Added to | Score equation (exactness target) |
|---|---|---|
| $\delta^C_{e,c}$, 12 free per $e$ | $\alpha^C_{e,c}$ for all $X$ | child-level care shares among non-caregiver children with $e^{\text{obs}}=e$: $\sum_i \tilde w_i\,\mathbf 1[e^{\text{obs}}=e]\,\big(\hat p_i(c) - P_i(c\mid e)\big)=0$ |
| $\theta_{e,t}$, $\phi_e$ | $\kappa_e$ | sibling same-type (and same-cell) concordance within observed nest $e$ |
| $\delta^E_{g,e}$, $g \in$ 8 `EMPLOYMENT_TARGETING_GROUPS` (`constants.R:216`), $e\ne$ none | $\alpha^E_e$ | employment shares by caregiver sex × age group (and so overall), caregiver units excluded: $\sum_{f\in g} W_f\big(\mathbf 1[e^{\text{obs}}_f=e]-P_f(e)\big)=0$ |
| $\delta^{\text{cg}}_{w,c}$, $\phi^{\text{cg}}_w$ | caregiver units' care (§2.8) | caregiver-unit child care shares by $w$, and their same-cell tie rate |

Here $\tilde w_i$ is the child weight from §2.6 and $W_f$ is the employment weight. The group $g$ of a family is its `pc_group` from `prepare_parent_units()` (`prepare_parent_units.R:139–142`).

These are solved by a BLP-style contraction, $\delta \leftarrow \delta + \log S^{\text{target}} - \log S^{\text{model}}$, in this order:
1. care constants and concordance, including the caregiver-unit constants (they do not depend on $\alpha^E$);
2. recompute $I$;
3. employment constants.

One pass is enough because the employment constants do not affect care within a nest. The 8 targeting groups are the same groups that simulation-year employment targeting adjusts later (§4.6).

### Exactness rule (pinned Dec 16)

- **Exact:**
  - care shares within each observed nest;
  - employment overall and by the 8 sex × age groups (caregiver units excluded);
  - sibling same-type concordance (via $\theta$);
  - caregiver-unit care shares by whether the caregiver works.
- **Diagnostics only:**
  - fit by income quintile, using **non-caregiver** income so the grouping is not mechanically tied to $e$;
  - fit by child age group;
  - fit by family type.
- **Contingent:** add income-group constants only if a diagnostic misfit exceeds about 2 pp after the first full run.
- **Additional diagnostic (not pinned):** in the baseline simulation, care shares are $\sum_f \tilde w\, \sum_e P_f(e)P(c\mid e)$, which mixes over the model's employment distribution rather than observed employment. These are not exact by construction. Their gap from the imputed shares shows how well the counterfactual-nest care model and the employment model reproduce the joint distribution.

---

## Part 4. Simulation shocks (Cardell construction)

### 4.1 Construction

For family $f$, draw index $r$ (`epsilon_id`), nest $e$, and pseudofamily $p$:
$$
\varepsilon_{p,e,\mathbf c} = \eta_{f,e} + \lambda\,\nu_{p,e,\mathbf c}, \qquad \nu \stackrel{iid}{\sim} \text{Gumbel}(0,1), \qquad \eta_{f,e} = \lambda \log S_{f,e},
$$
where the $S_{f,e}$ are iid **positive $\lambda$-stable** variables with Laplace transform $\mathbb E[e^{-tS}] = e^{-t^\lambda}$. They are drawn by **Kanter's formula**:
$$
S = \frac{\sin(\lambda U)}{(\sin U)^{1/\lambda}}\left[\frac{\sin\big((1-\lambda)U\big)}{E}\right]^{(1-\lambda)/\lambda}, \qquad U\sim \text{Unif}(0,\pi),\ E\sim\text{Exp}(1)\ \text{independent}.
$$
At $\lambda=1$, $S\equiv1$ and $\eta\equiv0$, which gives a flat logit.

### 4.2 Proof that this gives the nested-logit GEV distribution

Let $B_k$ be the options in nest $k$. Conditional on $S_k$, $\varepsilon_j\le x_j$ is equivalent to $\nu_j \le x_j/\lambda - \log S_k$. So
$$
\Pr(\varepsilon_j \le x_j\ \forall j)
= \mathbb E\!\left[\prod_k \prod_{j\in B_k} \exp\!\big(-S_k\, e^{-x_j/\lambda}\big)\right]
= \prod_k \mathbb E\!\left[\exp\!\Big(-S_k \sum_{j\in B_k} e^{-x_j/\lambda}\Big)\right]
= \exp\!\left(-\sum_k \Big(\sum_{j\in B_k} e^{-x_j/\lambda}\Big)^{\lambda}\right).
$$
The last step uses the stable Laplace transform with $t=\sum_{j\in B_k} e^{-x_j/\lambda}$. The result is the GEV CDF that generates the nested-logit probabilities in §2.2.

- **Marginals:** taking a single $j$ gives $\exp(-e^{-x_j})$, a standard Gumbel.
- **Within-nest correlation:** $\operatorname{Var}\varepsilon = \pi^2/6$ and $\operatorname{Var}(\lambda\nu)=\lambda^2\pi^2/6$, so $\operatorname{Cov}(\varepsilon_j,\varepsilon_{j'}) = \operatorname{Var}\eta = (1-\lambda^2)\pi^2/6$ and the correlation is $1-\lambda^2$.
- **Corollary used below:** if $G$ is a standard Gumbel independent of $S$, then $\eta + \lambda G$ is a standard Gumbel. The proof is the same calculation with a single option.

### 4.3 Implementation on v2-dev's draw loop; persistence across scenarios

**Today (3c:1762–1821).** Each type's rows are expanded `n_draws_per_record` times (`unit_row`, `epsilon_id`). With `set.seed(year_seed + i)` per type (3c:1771, 1787), the loop draws one column of standard Gumbels at a time (`-log(-log(runif(n_total)))`, in catalog order), adds `V_log[unit_row, j]` (the stored $\log p$, 3c:1518–1538), and keeps a running argmax with strict `>`. Draws are common random numbers across the scenarios of a year because row order, $K$ and the seed are the same.

**Redesign, on the same loop.**
- **$\nu$:** keep the same column-streamed Gumbel stream (same seed, same RNG order). Add $w_{p,e,j}/\lambda$ instead of `V_log`, and keep **three running maxima and argmaxes per row, one per nest** (nest = the catalog's `employment_choice` of column $j$). After the loop, $G_{p,e} = \max_e - I_{p,e}$ (§4.4).
- **$\eta$:** drawn from a **separate** seeded stream (e.g. `set.seed(year_seed + 100 + i)`) [verify: offset], per (family, `epsilon_id`, $e$) in a fixed family order, so the $\nu$ stream stays aligned with today's draws.
- **Stored quantities.** `final_choice_matrices[[type]]` stores $w/\lambda$ (n × K), $I_{p,e}$ (n × 3), $\alpha^E$ (n × 3, already shifted) and $\lambda$ instead of `V_log`. Memory is similar.
- **Collapse.** Unchanged: `extract_matrix_at_choices()` and all 3d lookups need only the chosen column index.
- **Persistence.** The **primitive** draws $(U_{f,e,r}, E_{f,e,r}, \nu_{p,e,\mathbf c,r})$ are fixed per family (and pair) × `epsilon_id` and reused in every scenario of a year. **Derived** quantities change with $V$: the argmax, $I$, and the realized excess $G$ below. The memo's earlier aim of hash-keyed primitives is replaced by the cheaper compliant approach: sort each type's rows by (`hh_id`, `parent_unit_id`, `pseudofamily_id`) before drawing, so the stream is a function of the IDs present [verify: whether `prepare_parent_units()` output is already in this order; if not, sorting changes today's draws and the regression test below must sort both].
- **Regression test.** At $\lambda=1$ ($S\equiv1$, $\eta\equiv0$, flat logit), 1- and 2-child families must reproduce today's draws (same seed, same $\nu$ stream; $\max_e(\alpha^E_e+I_{p,e}+G_{p,e})$ is the joint argmax of §4.1). 3+ families differ by design (one employment draw per real family, §4.4).

### 4.4 Families with 3+ children: one employment draw, coupled to the pairs' care draws

For each pseudofamily and nest, define the **realized excess**
$$
G_{p,e} = \max_{\mathbf c}\big(w_{p,e,\mathbf c}/\lambda + \nu_{p,e,\mathbf c}\big) - I_{p,e}.
$$
By the standard Gumbel max property, $G_{p,e}$ is a standard Gumbel **independent of the argmax** $\mathbf c^*_{p,e}$. The $G_{p,e}$ are iid across pairs (distinct $\nu$), and the maximum of $K$ iid standard Gumbels is a Gumbel with location $\log K$. So
$$
G_{f,e} = \max_{p\in f} G_{p,e} - \log K_f \ \sim\ \text{Gumbel}(0,1).
$$
The maximum is a grouped max over the family's pair rows with the same `epsilon_id` (`hh_id`, `parent_unit_id`, `epsilon_id`). Then:
- **employment:** $e^*_f = \arg\max_e\ \alpha^E_e(Z_f) + \lambda I_{f,e} + \eta_{f,e} + \lambda G_{f,e}$, broadcast to the family's pair rows;
- **care:** each pair takes its own argmax $\mathbf c^*_{p,e^*_f}$ within the chosen nest.
- **Caregiver units:** $e^*_f=e^{\text{obs}}_f$; care is the argmax within that nest.

**Exactness.**
- By the corollary in §4.2, $\eta_{f,e} + \lambda G_{f,e}$ is iid standard Gumbel across $e$. So $\Pr(e^*_f=e)$ is exactly the upper-level logit in $\alpha^E + \lambda I_{f,e}$.
- The employment draw depends on the $\nu$'s only through the $G$'s, which are independent of the within-nest argmaxes. So each pair's care given $e^*_f$ is exactly $P_p(\cdot\mid e^*_f)$.
- **Reduction to Cardell for $K_f=1$:** $G_f = G_p$, and
  $$\alpha^E_e + \lambda I + \eta + \lambda G = \max_{\mathbf c}\big(\alpha^E_e + w_{e,\mathbf c} + \eta_e + \lambda\nu_{e,\mathbf c}\big),$$
  so the rule is the joint argmax of §4.1.
- **Average over pairs (adopted Dec 19, 2026; replaces the max above as the default).** $G_{f,e} = -\log\big(-\log F_K(\bar G_{f,e})\big)$ with $\bar G_{f,e} = K^{-1}\sum_{p\in f} G_{p,e}$ and $F_K$ the CDF of the mean of $K$ iid standard Gumbels (no closed form; tabulated by FFT convolution in `resources/gumbel_mean_cdf.csv`, `src/misc/make_gumbel_mean_cdf.R`). $G_{f,e}$ is again exactly standard Gumbel and a function of the $G_{p,e}$ only, so both exactness arguments above hold unchanged; the family's employment shock now reflects all pairs equally instead of the luckiest pair. The max rule stays available (`draw_nested_choices(pair_rule = 'max')`) for comparison.

### 4.5 Effect on child-earnings outputs (LATE)

The LATE matrices are exact potential differences: $L[x,y]=g(y)-g(x)$ with $g(k)=L[\text{Parent Only},k]$. v2-dev regenerated them (`src/misc/make_late_matrices.R`); the merged branch builds the 7-type matrices (merged Home-Based) from that script, and additivity was re-verified at about $5\times10^{-16}$. Each child's **expected** earnings effect therefore depends only on the baseline and policy marginals, $\sum_y P^{\text{pol}}(y)g(y) - \sum_x P^{\text{base}}(x)g(x)$. It does not depend on how shocks are coupled across scenarios.

The coupling in §4.3–4.4 affects only transition outputs (switch counts, from→to tables) and Monte Carlo noise. Proof and example: `/nfs/roberts/project/pi_nrs36/hre2/repositories/late_additivity_note.tex` (its numerical examples use the pre-v2 matrix values; the argument is unchanged).

### 4.6 Employment targeting in projection years

Today `probs_from_base_utility()` (3c:434–470) adds one scalar $\delta_g$ per targeting group to $V$ in every working column. Under the nested model that is wrong for 3+ families: adding $\delta$ to every pair's $w$ raises each $I_{p,e}$ by $\delta/\lambda$, so $\lambda I_{f,e}$ rises by $K_f\delta/(m_f-1)=(m_f/2)\delta$.

- **Change:** the shift moves onto $\alpha^E$: $\alpha^E_{\text{pt}}+\delta_g$ and $\alpha^E_{\text{ft}}+\delta_g$, a single scalar per group on both working nests, applied once per real family. The pt/ft mix within working is unchanged, as today.
- The closed form `emp_prob_with_shift()` (3c:854) stays exact, because the working odds scale by $e^{\delta}$. `build_emp0_cache()` (3c:908), `solve_employment_shifts()` (3c:955) and `solve_group_employment_shift()` (3c:983) are reused with $\text{emp0}_f=P_f(\text{pt})+P_f(\text{ft})$ shared by all pairs of a family and weights `per_weight_pc` over pair rows (sum $W_f$). Only $\alpha^E+\lambda I_f$ is needed for the shift solve, not the full probability matrix.
- Caregiver units are excluded (`pc_group = 'caregiver'`), as today.
- Base rates: 3b's `compute_baseline_employment_rates()` (§2.6); targets are base rate × CBO growth from the calibration year, unchanged.

---

## Part 5. Outer loop: $(\beta,\rho,\lambda)$ to three elasticities

### 5.1 Targets

Each elasticity is computed from the fully refit model's probabilities, with employment and care both free to respond. (a) and (b) are arc elasticities $\Delta\log(\text{outcome})/\log(1.01)$ from a 1% perturbation; (c) keeps v2-dev's percent-change ratio (`pct_mode`, 2a:663, 2a:789). All perturbations are operations on `compute_policy_components()` outputs at the calibration prices; none re-derives taxes, subsidies or credits. $Y$ is held fixed in (a) and (b), as in v2-dev's helper (so the CDCTC's crowd-out of the CTC is not re-evaluated). For 3+ families, $B$ is rebuilt from the perturbed per-child costs, so the other children's costs move with the pair's.

| | Elasticity | Target | Perturbation | Outcome | Units and weights |
|---|---|---|---|---|---|
| (a) | Own-price, paid center-based care, **participation** | `DEFAULT_CARE_ELASTICITY_TARGET` $=-0.468$ (`constants.R:182`) | parents' **out-of-pocket** cost of High- and Low-Priced Center-Based only: $C^{(a)}_{p,e,\mathbf c} = C_{p,e,\mathbf c} + 0.01\sum_{k}\mathbf 1[c_k\in\mathcal C^{\text{ctr}}]\,C^{\text{child}}_{k\mid p,e,\mathbf c}$ (§2.7) | expected number of children in High- or Low-Priced Center-Based (either hours) | all children, **including caregiver units**; `child_weight.k` on pair rows |
| (b) | Caregiver employment w.r.t. care cost | `DEFAULT_CARE_COST_ELASTICITY_TARGET` $=-0.15$ | all out-of-pocket care costs × 1.01: $C\times1.01$ ($C$ net of subsidy and CDCTC), as `compute_pooled_cost_elasticity_crra()` (2a:711) does | caregiver employment share (pt + ft) | real families, caregiver units excluded; $W_f$ |
| (c) | Caregiver work hours w.r.t. non-labor income | $-0.05$ (now a literal at 2a:373 and 2a:1727; add `DEFAULT_INCOME_ELASTICITY_TARGET`) | untaxed lump sum added to $Y$, proportional to expected $Y$ (as in `compute_pooled_income_elasticity_crra()`, 2a:789) | expected caregiver work hours | real families, caregiver units excluded; $W_f$ |

- **Target (a):**
  - $-0.468$ is the median of the Budget Lab's own literature review, **not** Herbst. The `constants.R` comment is corrected on this branch (37d5ab1). Confirmed on Dec 16 as a participation elasticity.
  - **Option:** an hours version, where the outcome is expected annual hours in those two options.
  - The perturbation uses the expense-share attribution of §2.7, because subsidy and CDCTC are not split by child in v2-dev. **Flagged as the implementation choice to confirm at check-in.**
  - Zero-price options are excluded: Unpaid Center-Based has a price fixed at 0, and Home-Based includes unpaid users with a zero wedge. A proportional cost shock cannot move them.
  - Caregiver units are included (their care responds to $V$; §2.8). **Flagged for confirmation.**
  - (a) is a **new** function. The current `compute_pooled_paid_care_elasticity_crra()` (2a:762) perturbs **all** costs, measures **all** paid hours (including Home-Based and Other Paid; `paid_care_types` at 2a:522), is dollar-weighted, and has the weighting bug in §2.6.
- **Target (b):** the pair (b), (c) was pinned on Nov 20. "Care cost" is out-of-pocket cost net of subsidies and the CDCTC (confirmed Dec 17: this is the cost the employment elasticity w.r.t. childcare prices is defined on).
- **Wage elasticity:** **not** a target ($0.35$, `DEFAULT_WAGE_ELASTICITY_TARGET`). It is reported from the refit model using the shells' `pt_101` / `ft_101` states (`Y_perturbed`), which exist for the calibration year only. Keep `Y_perturbed` in the calibration data.
- **CLI.** The target plumbing knows two targets (`calib_target{1,2}-{name,value}`; config.R:45–48, 141–160; `valid_names` at 2a:1694). Extend it for three targets, a center-target name (participation or hours), and $\lambda$ options.
- Units whose $Y$ does not vary with $e$ (§2.1) stay in (b) and (c) and contribute only through the cost side of $V$.

### 5.2 Procedure

- **Reference point:** $(\beta,\rho)$ from v2-dev's own (old-method) calibration on the 2024 shell interface 202612141823 (SLURM job 37453946, `-A 202612141823 --nsece-year 2024 --setup-only`, run from a clean v2-dev checkout), with $\lambda=0.5$ [verify: values not yet available; v2-dev writes one pooled $(\beta,\rho)$ per type in `demand_params_2024.yaml`]. Pre-v2 production values are not comparable (MAGI budgets, credits inside $Y$ and $C$, shells, Stanford-multiplier prices). Run the full inner loop there and **freeze the tree structures** (splits) of $\alpha^C$ and $\alpha^E$.
- **For each candidate $(\beta,\rho,\lambda)$:**
  1. recompute $V$ (from the stored $NI$ and the current $B$);
  2. **refit leaf values** of the frozen trees by Newton steps on the same objectives;
  3. refit $\kappa$;
  4. recompute inclusive values;
  5. refit the $\alpha^E$ leaves;
  6. run the constants contraction (Step 4), including the caregiver-unit constants;
  7. evaluate (a)–(c).
- **Solve:** three equations in three unknowns, with $\lambda\in(0,1]$ and $\rho$ in its current admissible range ($0<\rho<0.15$, the v2-dev grid; 2a:893). Freezing the structure makes the elasticities smooth in $\theta^{\text{out}}$.
- **At the solution:** re-select the tree structure (run the full inner loop again), re-solve once, and confirm all three elasticities are within tolerance.
- **Outputs.** The new demand file must keep the `tax_shells: <id>` stamp that `validate_tax_shells()` (`load_tax_shells.R:39`, called at 3a:51) checks.

---

## Part 6. Testing plan

A 1% calibration sample (`-a 1`) cannot run against the tax shells today: the shells hold taxes for one 100% ACS interface, and `validate_tax_shells()` compares whole-file md5s of `acs_tax_states_<year>.csv`. A fix is proposed (sampled runs borrow each sampled unit's earnings and tax-state rows from the shell-build interface; on the colleague discussion list, item 6, to be discussed with John). Until it lands:

1. **Data step first.** Rewrite 2a's data step (keep `budget()`; replace the probability matrix with our labels at the observed nest; save per-child cost shares; remove the stop guard at 2a:1505–1521) and write `calibration_<type>_2024.csv` (or an `.rds`) on the full 2024 interface [verify: file format for the K-column matrices]. The calibration interface is the merged branch's 2024 ACS interface whose `acs_tax_states_2024.csv` matches the shell manifest (merge verification, step 5).
2. **Inner loop, staged, with a check-in.**
   - Build the inner loop (Steps 1–4) first. Develop it standalone on subsampled rows of `calibration_<type>_2024.csv`, sampled by household so all pairs of a family stay together.
   - Then run it on the full 2024 calibration data and report: fit-to-$\hat p$ TV, the exactness residuals, the diagnostics, the caregiver-unit fit, and the weighted share of units whose $Y$ does not vary with $e$.
   - Check in before building the outer loop and the simulation changes.
3. **Smoke test of the full pipeline:** `Rscript src/main.R -r policy_bc_smoke -A <shell interface> --nsece-year 2024 --sim-sample 1` (calibration runs on the full interface; simulation on 1%), and `-C <calibration interface> --nsece-year 2024 --sim-sample 1` for simulation-only checks. On Bouchet, through `slurm/launch_array.sh --nsece-year 2024`. 2019 runs are for comparison.
4. **Full run**, then compare with **v2-dev's own calibration on the same shell interface** (job 37453946), so that only the calibration method differs. Compare on:
   - baseline fit: care shares, employment by group, concordance, and the diagnostic cells;
   - the three elasticities, plus the old reporting set by AGI quintile;
   - `policy_bc_smoke` results: costs, take-up, employment, and child-earnings effects.
   The 3d weighting fixes (§2.6) are a separate commit, so their effect on outputs can be reported separately.
5. **Smoother-$\alpha$ sensitivity.** Refit with half the rounds, or with depth 1, and recalibrate the outer loop. Compare **distributional** results (responses by income, family type, and child age) against the baseline design. This shows how much policy responses depend on the chosen $\alpha^C$ complexity, which the cross-section cannot identify.
6. **Unit tests** (`tests/`, `Rscript tests/run_tests.R`):
   - Kanter draws: Laplace transform and within-nest correlation $1-\lambda^2$;
   - §4.4 coupling: simulated $\Pr(e)$ and $\Pr(\mathbf c\mid e)$ match the closed form for $K=1,3,6$;
   - §4.3 regression: at $\lambda=1$, 1- and 2-child draws equal today's;
   - custom-objective gradients by finite differences;
   - score-equation exactness after the contraction;
   - base-year employment shift is zero on the calibration data;
   - weight identities in §2.6 ($\sum_{p\in f}$ `per_weight_pair` $=\tfrac{m_f}{2}W_f$, $\sum_{p\in f}$ `per_weight_pc` $=W_f$);
   - per-child cost shares sum to the pair's $C$ (§2.7).

---

## Part 7. Considered and dropped

- **Shrinkage parameter** ($\alpha = s\,\alpha^{\text{fine}} + (1-s)\,\alpha^{\text{group}}$). Dropped because there is no target for heterogeneous responsiveness to set $s$. The smoother-$\alpha$ sensitivity run covers the question.
- **Sequential shock draw for 3+ families** (employment first, then care drawn conditionally). Rejected in favor of §4.4, which couples the employment draw to the pairs' own care draws and is exact.
- **CV for $\alpha^C$ complexity.** Invalid on deterministic labels (§3 Step 1).
- **Income as a feature** in $\alpha^C$ or $\alpha^E$. Excluded; income effects come only through $V$.
- **Potential wage in $Z$.** Excluded; wage effects come only through $Y$.
- **Finer exact-match cells** (e.g. income × nest). Not adopted, because each added exact cell moves the fit toward the old inversion. Income-group constants are contingent (Part 3).
- **Employment shift on $V$** (today's placement). Dropped: with the averaged family inclusive value it gives 3+ families an $m/2$ times larger shift (§4.6).
- **Changing `per_weight1/2` to $W/(m-1)$.** Dropped: it would overstate every family-level total by $m/2$ (§2.6).
- **Target (a) as a price perturbation through `compute_policy_components()`** (raise center prices 1% and recompute subsidy and CDCTC). Not adopted: the target is defined on parents' out-of-pocket cost (§5.1).
- **Boosted $\alpha^C$ or per-unit inversion for caregiver units.** Not adopted: their labels are a few constant distributions, so a constants-only fit reproduces them (§2.8).
- **A temporary side path keeping v2-dev's employment RF** so the old 2a could run on this branch. Not adopted (merge plan, decision 11).

---

## Part 8. Code touched (planned)

| File | Change |
|---|---|
| `src/1_processing/1b_acs_processing.R` | save counterfactual-$e$ child care marginals for children in 3+ families (budget-term start; prediction from the chain, ≈1b:1187–1240). Caregiver-unit labels are already in the chain's format (1b:1244–1305) |
| `src/2_calibration/2a_calibration.R` | data step: keep `budget()` (2a:255–270) and `raise_wages()`; labels from the merged 1b at the observed nest; per-child cost shares; remove the stop guard (2a:1505–1521). Replace `compute_alpha_matrix()` (2a:401) and the 2-target search (2a:840–1005) with the inner loop (Steps 1–4) and 3-target outer loop; new center own-price elasticity (participation and hours); weights per §2.6 (replaces 2a:482–489); caregiver-unit constants; `calibration_details.yaml` header (stale "Paid care elasticity (−0.5)" text) |
| `src/shared_functions/prepare_parent_units.R` | new `per_weight_pair` $=W/(m-1)$ after `pseudofamily_split()` (leave `per_weight1/2`, `per_weight_pc` unchanged); family index and $m_f$, $K_f$ on pair rows; $Z$ features (`n_members`, `single_father`, partner employment, family-level child ages) |
| `src/shared_functions/compute_policy_components.R` | per-child out-of-pocket helper (§2.7) for $B$ and target (a), operating on this function's outputs; $B$ stays out of `C_matrix` |
| new shared functions (one per file) | `compute_nested_probs()`, care custom objective, inclusive values ($I_{p,e}$, $I_{f,e}$), budget term $B_{p,e}$, constants contraction, Kanter draws |
| `src/shared_functions/compute_probs_from_alpha.R` | unchanged; the nested model does not use it (three reference zeros) |
| `src/3_simulation/3a_initialize_simulation.R` | load the new model objects ($\alpha^C$, $\kappa$, $\alpha^E$, caregiver constants, $\lambda$, row and family IDs) instead of `alpha_<type>_<year>.rds` (3a:297–319); keep the `validate_tax_shells()` stamp check (3a:51–56) |
| `src/3_simulation/3b_run_simulation_year.R` | `compute_baseline_employment_rates()` (3b:767–823): keep `per_weight_pc`; update the comments at 3b:126–135 (`p_employment` is now the observed indicator, not RF probabilities) |
| `src/3_simulation/3c_run_scenario.R` | `match_alpha_to_parent_units()` (3c:311) → match the new objects by the same keys; `compute_base_utility_matrix()` (3c:367) and `compute_base_utility_list()` (3c:874): add $B$ before $u_\rho$; `probs_from_base_utility()` (3c:434): nested probabilities, shift on $\alpha^E$; `build_emp0_cache()` / shift solve (3c:908–1060): family-level $P_f$; `get_total_demand()` (3c:1067): family index; `alpha_full_list` (3c:1248–1261); final budgets and `final_choice_matrices` (3c:1486–1538): store $w/\lambda$, $I$, $\alpha^E$, $\lambda$; draw loop (3c:1762–1821): Cardell shocks, per-nest running maxima, §4.4 coupling, caregiver units pinned |
| `src/3_simulation/3d_accumulate_results.R` | child-additive fiscal items at `per_weight_pair` (3d:962–985, 3d:1049–1107, 3d:1170–1194); poverty family deltas at $1/K$ and child deltas at $1/(m-1)$ (3d:1767, ≈1910–1925); `aggregate_year_employment()` baseline probability (3d:566–591) from the model's $P_f(e)$ instead of `p_employment` [verify: or keep observed and rename]; one employment outcome per real family |
| `src/3_simulation/slurm.R` | same changes as 3b where it recomputes base rates (slurm.R ≈316) and calls the draw/collapse code |
| `src/main.R` | `copy_interface` patterns for the new calibration outputs (main.R:257–259; today `^alpha_.*\\.rds$`) |
| `src/shared_functions/load_tax_shells.R` | none expected; the new demand file must carry `tax_shells` so `validate_tax_shells()` (:39) passes |
| `src/misc/config.R`, `slurm/launch_array.sh` | three targets, center-target name (participation or hours), $\lambda$ options; pass-through flags |
| `src/shared_functions/constants.R` | add $\lambda$ default, boosting settings, `DEFAULT_INCOME_ELASTICITY_TARGET` ($-0.05$). `DEFAULT_CARE_ELASTICITY_TARGET` comment already corrected (37d5ab1). `DEFAULT_NSECE_YEAR` is still 2019 (`constants.R:109`); production runs pass `--nsece-year 2024` [verify: whether to change the default] |
| `tests/` | unit tests of Part 6 item 6 |
| `README.md`, `CLAUDE.md` | document the new calibration, outputs, options and testing recipe |

---

## Part 9. Open items / deferred

**Before or during implementation**
- Record the reference $(\beta,\rho)$ from job 37453946 used to freeze tree structure.
- Recompute the imputation seed-noise TV and the label-smoothness statistics on the merged 2024 interface (stopping threshold).
- Confirm at check-in: the expense-share attribution of subsidy and CDCTC to children (§2.7; used by target (a) and $B$); caregiver units in target (a); the caregiver-unit concordance constant.
- Units whose $Y$ does not vary with employment (§2.1): left as is; Harris to discuss with John (move dependents' earnings on the claimant's return, or exclude or down-weight them). Report their 2024 weighted share.
- 1% calibration samples against the tax shells (colleague discussion list, item 6).
- Income-group constants: decide after the first full run (add only if diagnostic misfit > ~2 pp).
- Answered: 3d child-level outputs use child weights in allocation, $Q_d$ and child earnings, but not in fiscal items or poverty; fixed here (§2.6).

**Post-2024** (consolidated list: `/nfs/roberts/project/pi_nrs36/hre2/post_2024_issues.md`)
- §4.1: revisit all $\alpha^C$ and $\alpha^E$ features (income treatment including non-caregiver income; education, race, nativity, disability, older children; consistency between care and employment features).
- §4.2 and §6.1: employment definition (ACS at-work vs. alternatives) and employment targets.
- §5.1: average-over-pairs shock coupling for 3+ families.
- §5.2: optional toggle that skips Monte Carlo draws and computes expected child earnings (and other per-scenario expectations) from probabilities when transition outputs are not needed. The audit is done: every 3d aggregator except prices, $Q_d$ and targeting uses draws.
- A family-level CDCTC for 3+ families (removes the per-pair cap overstatement in §2.5).
- §2.6: the imputation harness rerun on v2-dev labels (2024 first) is running in parallel with the redesign. It may reset the $\alpha^C$ complexity match (Stage A settings and seed-noise TV).
