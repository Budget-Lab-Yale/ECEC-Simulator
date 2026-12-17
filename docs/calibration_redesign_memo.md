# Demand calibration redesign: design memo

*Written Dec 16, 2026 on branch `rf_calib_revisions`, after the design decisions of Dec 1 and Dec 16, 2026 were pinned. This memo describes the design to be implemented and does not describe existing behavior unless it says so. Implementation will be done on a new branch off `rf_calib_revisions`, in stages, with a check-in after the inner loop works on the 1% sample. Items marked **[verify]** are places where the decision log and the brief for this memo disagree, or where a detail is not yet settled.*

---

## Part 1. What is being replaced and why

### 1.1 The current calibration (2a, as of `e09e5bf`)

`src/2_calibration/2a_calibration.R` fits a **flat multinomial logit** over the full choice set. Each choice is one employment state of the primary caregiver plus a care option for each child: 39 choices for one-child units and 507 for two-child units, where 13 care options per child × 3 employment states gives $13 \times 3$ and $13^2 \times 3$. The steps are:

1. For each parent unit (pseudofamily, if the unit has 3+ under-5 children), build a probability vector over all choices:
   $$\hat p_{f,(e,c)} = \hat\pi_f(e)\,\hat p_f(c \mid e),$$
   where $\hat\pi_f(e)$ is an imputed employment probability (from an ACS employment random forest) and $\hat p_f(c\mid e)$ is the imputed care probability **at every employment state $e$**, including states the caregiver was not observed in.
2. For candidate $(\beta,\rho)$, compute $V_{f,j} = \beta\,u_\rho(Y_{f,j}-C_{f,j})$ and **invert family by family** (`compute_alpha_matrix()`, ~line 579):
   $$\alpha_{f,j} = \log \hat p_{f,j} - V_{f,j}, \qquad \text{normalized so } \alpha_{f,1}=0.$$
   By construction, $\mathrm{softmax}(\alpha_f + V_f) = \hat p_f$ exactly, for every family.
3. Choose $(\beta,\rho)$ by grid search plus optimization to hit two elasticities (default: care-cost participation elasticity $-0.15$ and an hours-income elasticity $-0.05$; `calib_targets`, ~line 2036). The elasticity helpers are `compute_pooled_*_elasticity_crra()` (~lines 869–1000), and the by-AGI-group reporting block is at ~lines 1300–1500.
4. In simulation (`3c_run_scenario.R`, ~line 1865), compute the choice probabilities from $\alpha_f + V_f$. Each pseudofamily row then gets iid standard Gumbel shocks over all 39/507 options, seeded by `year_seed + i` and reused across scenarios, and takes the argmax.

### 1.2 Why it has to change

- **Every source of variation not in $V$ goes into a family-specific intercept.** Each family gets its own $\alpha_f$ with no smoothing across families. Families whose imputed probability is near one stay near one under any policy, because a logit's response is $\partial P/\partial V = P(1-P)$.
- **It needs inputs that no longer exist.** Since November 2026, 1b imputes care given **observed** employment only. The employment random forest and the counterfactual-employment care columns (`p_enrollment.<e>`, `p_joint.<e>`) have been removed because of selection on unobservables. `run_calibration()` now stops with an explicit error (~line 1731).
- **It treats imputed probabilities as structural.** They are smoothed predictions from an NSECE model, not each family's true choice probabilities.

### 1.3 The new approach in one paragraph

The imputed ACS care probabilities $\hat p$ are treated as **smoothed choice data** (soft labels). The care preference functions $\alpha^C$ are fit by **maximum likelihood** across families. They are functions of observed child and family characteristics, so they are shared by all families with the same characteristics, and they use no family-specific intercepts. The model is a **nested logit** with nests equal to the caregiver's employment state. Employment preferences $\alpha^E$ are fit by ML on **observed** employment, which is real 0/1 data. An outer loop sets $(\beta,\rho,\lambda)$ to match three elasticities. The simulation uses an exact GEV shock construction (Cardell) that keeps shocks persistent across scenarios.

---

## Part 2. Model

### 2.1 Notation

| Symbol | Meaning |
|---|---|
| $f$ | a real family (ACS parent unit) |
| $W_f$ | parent-unit survey weight of $f$ |
| $m_f$ | number of under-5 children in $f$ |
| $p$ | a pseudofamily (an unordered pair of $f$'s under-5 children); for $m_f\le 2$ the family is its own single pseudofamily |
| $K_f = \binom{m_f}{2}$ | number of pseudofamilies of $f$ (1 if $m_f \le 2$) |
| $e \in \mathcal E = \{\text{none},\text{pt},\text{ft}\}$ | primary caregiver's employment state; also the nest index |
| $e^{\text{obs}}_f$ | observed (ACS at-work) employment state of $f$'s caregiver |
| $c \in \mathcal C$ | one child's care option: one of 13 (type × hours) classes, e.g. High-Priced Center-Based ft; Parent Only has no hours |
| $t(c) \in \mathcal T$ | the care *type* of option $c$ (7 types including Parent Only) |
| $\mathbf c = (c_1,c_2)$ | the care options of the two children of a pseudofamily (169 cells); for only children, $\mathbf c = c_1$ |
| $X_{i}$ | care-preference features of child $i$ (§2.3) |
| $Z_f$ | employment-preference features of family $f$ (§2.3) |
| $Y_{f,e}$ | family net income before care costs in employment state $e$ (taxes, transfers, potential earnings at $e$) |
| $C_{p,e,\mathbf c}$ | out-of-pocket care cost of pseudofamily $p$'s two children at $(e,\mathbf c)$ (price × price wedge × hours, net of demand subsidies) |
| $B_{p,e}$ | expected out-of-pocket cost of $f$'s *other* $m_f-2$ under-5 children in nest $e$ (0 if $m_f \le 2$; §2.5) |
| $u_\rho(x)$ | CRRA utility, $x^{1-\rho}/(1-\rho)$, with $x$ floored at 1 (current `crra_utility()`) |
| $\beta$ | marginal-utility scale on net income |
| $\rho$ | CRRA curvature |
| $\lambda \in (0,1]$ | nest (dissimilarity) parameter, one value for all families |
| $\hat p_i(c)$, $\hat p_p(\mathbf c)$ | imputed child marginal and pair joint care probabilities at the observed employment state (1b output) |

### 2.2 Utility

For a pseudofamily $p$ with two children $i_1, i_2$, choosing employment $e$ and care cells $\mathbf c=(c_1,c_2)$:
$$
U_{p,e,\mathbf c} \;=\; \alpha^E_e(Z_f) \;+\; \underbrace{\alpha^C_{e,c_1}(X_{i_1}) + \alpha^C_{e,c_2}(X_{i_2}) + \kappa_e(c_1,c_2) + V_{p,e,\mathbf c}}_{\equiv\, w_{p,e,\mathbf c}} \;+\; \varepsilon_{p,e,\mathbf c},
$$
$$
V_{p,e,\mathbf c} = \beta\, u_\rho\!\left(Y_{f,e} - C_{p,e,\mathbf c} - B_{p,e}\right).
$$
For an only child, drop the second-child term and $\kappa$: $w_{f,e,c} = \alpha^C_{e,c}(X_i) + \beta u_\rho(Y_{f,e} - C_{f,e,c})$.

- $\alpha^E_e(Z_f)$: employment preference (the utility of nest $e$ that does not depend on care). Normalization: $\alpha^E_{\text{none}} \equiv 0$.
- $\alpha^C_{e,c}(X)$: care preference for option $c$ of a child with features $X$ when the caregiver is in state $e$. **The same function applies to only children and to each sibling of a pair** (symmetric: no "older/younger" roles). Normalization: $\alpha^C_{e,\text{Parent Only}} \equiv 0$ for every $e$.
- $\kappa_e(c_1,c_2)$: sibling concordance, **constants only**:
  $$\kappa_e(c_1,c_2) = \sum_{t\in\mathcal T} \theta_{e,t}\,\mathbf 1[t(c_1)=t(c_2)=t] \;+\; \phi_e\,\mathbf 1[c_1=c_2].$$
  $\theta_{e,t}$ is the bonus for both children having the same type $t$, and $\phi_e$ is the extra bonus for also having the same hours. That gives $3\times(7+1)=24$ parameters. (An earlier rough count of "~22" was an undercount.)
- Income enters **only** through $V$. Neither $\alpha^C$ nor $\alpha^E$ uses income as a feature.
- $\varepsilon$: GEV nested-logit shocks with nests $\mathcal E$ and dissimilarity $\lambda$ (§4).

**Choice probabilities.** Define the within-nest inclusive value
$$I_{p,e} = \log \sum_{\mathbf c} \exp\!\left(w_{p,e,\mathbf c}/\lambda\right).$$
Then
$$
P_p(\mathbf c \mid e) = \exp\!\left(w_{p,e,\mathbf c}/\lambda - I_{p,e}\right), \qquad
P_f(e) = \frac{\exp\!\left(\alpha^E_e(Z_f) + \lambda I_{f,e}\right)}{\sum_{e'} \exp\!\left(\alpha^E_{e'}(Z_f) + \lambda I_{f,e'}\right)},
$$
with $I_{f,e} = I_{p,e}$ when $K_f=1$ (for $K_f>1$, see §2.5). The within-nest correlation of the shocks is $1-\lambda^2$. At $\lambda = 1$ the model reduces to a flat logit.

### 2.3 Features (pinned Dec 16; all revisited after the 2024 update)

Here $X_{\text{imp}}$ is the Stage A imputation feature vector (`get_ecec_imputation_specs()`): `age`, `male`, `income_pctile`, `n_members`, `region`, `has_partner`, `p.age_pc`, `p.age_partner`, `single_father`, `employment_choice_pc`, `partner_employment`, `n_under5`.

- **$\alpha^C$ features $X$:** $X_{\text{imp}}$ minus `income_pctile`. The caregiver's employment `employment_choice_pc` becomes the nest $e$. It still enters the booster as an input, so $\alpha^C_{e,c}(X)$ can be evaluated at any $e$, including counterfactual nests. Partner employment stays a feature.
- **$\alpha^E$ features $Z$:** caregiver sex and age, partner presence and partner employment, `single_father`, `n_under5`, child ages, household size, and region. **Excluded:** income in any form and the caregiver's potential wage. Wage effects run only through $Y_{f,e}$ in $V$.
- Education, race, nativity, disability, older children, and the treatment of non-caregiver income are deferred to the post-2024 list (§9).

### 2.4 Elasticity-relevant parameters

The outer loop sets $\theta^{\text{out}} = (\beta,\rho,\lambda)$ (§5). Everything else ($\alpha^C$, $\kappa$, $\alpha^E$, and the calibration constants) is set by the inner loop given $\theta^{\text{out}}$ (§3).

### 2.5 Families with 3+ under-5 children

These families are represented, as now, by all $K_f=\binom{m_f}{2}$ pseudofamilies (`pseudofamily_split()`, `3b_run_simulation_year.R` ~line 1401). Changes:

1. **One employment choice per real family.** The family inclusive value is the pair average rescaled by $m_f-1$:
   $$I_{f,e} = \frac{1}{m_f-1}\sum_{p\in f} I_{p,e}.$$
   This is exact if care utility is additive across children. In that case $I_{p,e} = \iota_{i,e}+\iota_{j,e}$ for child-level inclusive values $\iota$. Each child appears in $m_f-1$ pairs, so $\sum_p I_{p,e} = (m_f-1)\sum_i \iota_{i,e}$, which is $(m_f-1)$ times the family's true inclusive value. Concordance and the non-separable CRRA term make this an approximation.
2. **Care drawn per pseudofamily given the shared $e$**, from $P_p(\mathbf c\mid e)$.
3. **Budget term.** Without $B$, each pair's $V$ ignores the cost of the family's other children, so it overstates disposable income. Define
   $$B_{p,e} = \sum_{i \in f\setminus p}\ \sum_{c} \pi_i(c\mid e)\, C_{i,e,c},$$
   where $C_{i,e,c}$ is child $i$'s own out-of-pocket cost at $(e,c)$ and $\pi_i(c\mid e)$ is the probability that child $i$ is in option $c$ in nest $e$:
   - **Calibration:** start from the imputation's $\hat p_i(c\mid e)$ at **all** $e$, then replace it with the fitted model's child marginals in nest $e$ (averaged over the child's $m_f-1$ pairs) and refit, for 1–2 rounds. **1b must save counterfactual-$e$ child marginals for 3+ families.** It currently saves only the observed state. The chain takes `employment_choice_pc` as a feature, so these marginals are a prediction step only.
   - **Simulation:** recompute $B$ inside the equilibrium loop, because $C$ depends on equilibrium prices.

### 2.6 Weights (pinned Dec 16)

| Use | Unit | Weight |
|---|---|---|
| Care ML fit (§3 step 1) | pseudofamily | $W_f/(m_f-1)$ |
| Employment ML fit (§3 step 3) | real family | $W_f$ |
| Employment elasticities (§5) | real family | $W_f$ |
| Child-level aggregates (care shares, center participation, earnings) | child within pseudofamily | `child_weight`$/(m_f-1)$ |

For $m_f \le 2$, all of these reduce to the unadjusted weights. With $W_f/(m_f-1)$ per pair, each child's total weight across its $m_f-1$ pairs is $W_f$. The current split divides family weights by $\binom{m}{2}$ instead, which is still correct for **family-level** totals.

**Existing bug (fix in the rebuild).** `compute_pooled_paid_care_elasticity_crra()` weights each pseudofamily by `(per_weight1 + per_weight2)/2` after the $\binom m2$ split, then sums **both** children's paid hours. Each child appears in $m-1$ pairs, so a child in a 3+ family gets weight $(m-1)/\binom m2 = 2/m$ of its family weight instead of 1. Children in large families are therefore underweighted in the old paid-care elasticity.

---

## Part 3. Inner loop: fitting $\alpha^C$, $\kappa$, $\alpha^E$ given $(\beta,\rho,\lambda)$

### Step 1. Care: ML on soft labels within each family's observed nest

**Objective.** For each pseudofamily $p$, use only its observed nest $e^{\text{obs}}_f$, the nest where the imputed care probabilities apply. The weighted soft-label log-likelihood is
$$
\mathcal L^C = \sum_{p} \frac{W_f}{m_f-1} \sum_{\mathbf c} \hat p_p(\mathbf c)\,\log P_p(\mathbf c \mid e^{\text{obs}}_f).
$$
For only children, the sum runs over $c$ with labels $\hat p_i(c)$.

**Estimator.** The functions are fit with xgboost on the $\lambda$-scaled margin. Write $a_{e,c}(X) \equiv \alpha^C_{e,c}(X)/\lambda$ and $\tilde\kappa \equiv \kappa/\lambda$:
- **Booster rows and labels.** One row per child-in-pseudofamily. The inputs are $X_i$ with $e$ as a feature. There are 13 output classes, with the Parent Only class fixed at 0 (zero gradient and hessian).
- **Offset.** The offset is $V/\lambda$. For only children it enters as xgboost `base_margin`. For pairs, $V_{p,e,\mathbf c}$ is not separable across children because the CRRA term is applied to the sum of costs. A **custom objective** therefore evaluates the 169-cell softmax with the offset and returns per-child gradients:
  $$\frac{\partial \mathcal L^C}{\partial a_{e,c}(X_{i})} = \hat p_{i}(c) - P_{i}(c\mid e), \qquad \frac{\partial^2 \mathcal L^C}{\partial a_{e,c}(X_{i})^2} = -P_{i}(c\mid e)\big(1-P_{i}(c\mid e)\big),$$
  where $P_i(c\mid e)$ is the model's marginal for child $i$ in the pair. The gradient is the label marginal minus the model marginal. The diagonal hessian is exact.
- **Concordance.** Alternate between boosting rounds for $a$ (with $\tilde\kappa$ held fixed) and a plain Newton ML step for the 24 constants $\tilde\kappa$ (with $a$ held fixed).

**Complexity: matched to imputation, not cross-validated.**
- **Trees:** Stage A settings: depth 2, `min_child_weight` 20, `eta` 0.05.
- **Rounds:** grow until the weighted mean per-child total-variation distance between the model marginal $P_i(\cdot\mid e^{\text{obs}})$ and $\hat p_i(\cdot)$ falls to the imputation's own seed noise, about 0.01. This is the TV between independently seeded 5-seed imputation ensembles, 0.009–0.012 (Nov 20). Recompute it on the current interface. **Proposed implementation default:** income is excluded from $X$, so some income gradient in $\hat p$ may not be reproducible through $V$ alone. Stop when the TV reaches the threshold or when it plateaus, and report the TV reached.

**Why cross-validation is invalid here.**
- The labels are a deterministic function of $X_{\text{imp}}$: $\hat p = g(X_{\text{imp}})$. They carry no sampling noise.
- A held-out fold's labels therefore come from the same $g$ as the training labels. As complexity grows, held-out loss keeps falling toward the fit of $g$ itself, and CV never sees an overfitting turn.
- The split between signal and noise was already made once, by the imputation harness's household-grouped CV on **real** NSECE outcomes (including its shrinkage $\lambda$ toward the baseline).
- So the right complexity for $\alpha^C$ is "reproduce $g$ to within its own estimation noise, using the same tree complexity." It is not "whatever minimizes held-out loss on $g$'s outputs."

**Why this is not the old inversion.**
1. **Cell-level, not family-level.** $\alpha^C$ is a function of $X$ (without income) with Stage A complexity. Families with the same $X$ share the same $\alpha^C$. The old $\alpha_f$ was a free intercept per family and choice.
2. **$V$ varies within $X$-cells.** Income, taxes, price wedges, and subsidies differ across families with the same $X$. The fit is therefore a compromise across those families. Within a cell, the model's probabilities move only through $V$, and the data do not determine that variation family by family.
3. **The labels are already smooth.** On interface 202611201556, the median child's largest $\hat p$ is 0.40. Only 1.4% of children have a maximum above 0.9, none above 0.95, and 20% above 0.8 (almost all Parent Only). For pairs, the joint maximum exceeds 0.8 for 5%. Near-certain families are rare in the labels, so near-certain fitted probabilities would be rare too.
4. **Income is excluded from the features.** The income gradient of $\hat p$ has to be explained by $\beta u_\rho(\cdot)$. It cannot be absorbed into intercepts.
5. **Counterfactual nests come from the model.** $P_p(\cdot\mid e')$ for $e' \ne e^{\text{obs}}$ is $\alpha^C$ evaluated at $e'$ with $V$ at $e'$, not an imputed counterfactual.

### Step 2. Inclusive values for all nests

For every pseudofamily and every $e\in\mathcal E$, including counterfactual nests, compute $I_{p,e}$ from $\alpha^C_{e,\cdot}$, $\kappa_e$, and $V_{p,e,\cdot}$. Then form $I_{f,e}$ (§2.5).

### Step 3. Employment: ML on observed outcomes

$$
\mathcal L^E = \sum_{f} W_f \log P_f\!\left(e^{\text{obs}}_f\right), \qquad \text{margin}_{f,e} = \alpha^E_e(Z_f) + \underbrace{\lambda I_{f,e}}_{\text{offset}}.
$$
- **Rows:** one per **real** family.
- **Labels:** observed 0/1 employment.
- **Booster:** a 3-class xgboost with $\lambda I_{f,e}$ as `base_margin` and the `none` class fixed at 0.
- **Tuning:** depth, `min_child_weight`, and rounds are chosen by household-grouped CV. This is valid here because the outcome is real data with real noise. (Accepted default: CV boosting rather than a single tree.)

Steps 1–3 are standard two-step nested-logit estimation: lower level, then inclusive values, then upper level.

### Step 4. Final unregularized constants contraction

Boosting is shrunken and stopped early, so its fitted aggregates are close to the targets but not exact. A final step adds unpenalized constants and solves the ML score equations exactly. For a logit with an unpenalized constant on option $k$ over a set of rows $R$, the first-order condition is
$$\sum_{r\in R} w_r\big(y_{r,k} - P_{r}(k)\big)=0,$$
so weighted predicted shares equal weighted label shares. Soft labels $\hat p$ can replace $y$. The constants and their targets are:

| Constant | Added to | Score equation (exactness target) |
|---|---|---|
| $\delta^C_{e,c}$, 12 free per $e$ | $\alpha^C_{e,c}$ for all $X$ | child-level care shares among families with $e^{\text{obs}}=e$: $\sum_i \tilde w_i\,\mathbf 1[e^{\text{obs}}=e]\,\big(\hat p_i(c) - P_i(c\mid e)\big)=0$ |
| $\theta_{e,t}$, $\phi_e$ | $\kappa_e$ | sibling same-type (and same-cell) concordance within observed nest $e$ |
| $\delta^E_{g,e}$, $g \in$ 8 `EMPLOYMENT_TARGETING_GROUPS`, $e\ne$ none | $\alpha^E_e$ | employment shares by caregiver sex × age group (and so overall): $\sum_{f\in g} W_f\big(\mathbf 1[e^{\text{obs}}_f=e]-P_f(e)\big)=0$ |

Here $\tilde w_i$ is the child weight from §2.6.

These are solved by a BLP-style contraction, $\delta \leftarrow \delta + \log S^{\text{target}} - \log S^{\text{model}}$, in this order:
1. care constants and concordance (they do not depend on $\alpha^E$);
2. recompute $I$;
3. employment constants.

One pass is enough because the employment constants do not affect care within a nest. The 8 targeting groups are the same groups that simulation-year employment targeting adjusts later (CBO projections act on $\alpha^E$ through $\delta^E_{g,e}$).

### Exactness rule (pinned Dec 16)

- **Exact:**
  - care shares within each observed nest;
  - employment overall and by the 8 sex × age groups;
  - sibling same-type concordance (via $\theta$).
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

### 4.3 Persistence across scenarios

The **primitive** draws $(U_{f,e,r}, E_{f,e,r}, \nu_{p,e,\mathbf c,r})$ are fixed per family (and pair) × `epsilon_id` and reused in every scenario of a year. They should be keyed by IDs, not by row order, so they do not depend on row order or filtering. **Derived** quantities change with $V$: the argmax, $I$, and the realized excess $G$ below. This replaces the current `set.seed(year_seed + i)` iid-Gumbel draw over the flat choice set. In that draw, each pseudofamily of a 3+ family draws its own employment.

### 4.4 Families with 3+ children: one employment draw, coupled to the pairs' care draws

For each pseudofamily and nest, define the **realized excess**
$$
G_{p,e} = \max_{\mathbf c}\big(w_{p,e,\mathbf c}/\lambda + \nu_{p,e,\mathbf c}\big) - I_{p,e}.
$$
By the standard Gumbel max property, $G_{p,e}$ is a standard Gumbel **independent of the argmax** $\mathbf c^*_{p,e}$. The $G_{p,e}$ are iid across pairs (distinct $\nu$), and the maximum of $K$ iid standard Gumbels is a Gumbel with location $\log K$. So
$$
G_{f,e} = \max_{p\in f} G_{p,e} - \log K_f \ \sim\ \text{Gumbel}(0,1).
$$
Then:
- **employment:** $e^*_f = \arg\max_e\ \alpha^E_e(Z_f) + \lambda I_{f,e} + \eta_{f,e} + \lambda G_{f,e}$;
- **care:** each pair takes its own argmax $\mathbf c^*_{p,e^*_f}$ within the chosen nest.

**Exactness.**
- By the corollary in §4.2, $\eta_{f,e} + \lambda G_{f,e}$ is iid standard Gumbel across $e$. So $\Pr(e^*_f=e)$ is exactly the upper-level logit in $\alpha^E + \lambda I_{f,e}$.
- The employment draw depends on the $\nu$'s only through the $G$'s, which are independent of the within-nest argmaxes. So each pair's care given $e^*_f$ is exactly $P_p(\cdot\mid e^*_f)$.
- **Reduction to Cardell for $K_f=1$:** $G_f = G_p$, and
  $$\alpha^E_e + \lambda I + \eta + \lambda G = \max_{\mathbf c}\big(\alpha^E_e + w_{e,\mathbf c} + \eta_e + \lambda\nu_{e,\mathbf c}\big),$$
  so the rule is the joint argmax of §4.1.
- **Deferred to post-2024:** an average-over-pairs variant (map $\bar G = K^{-1}\sum_p G_{p,e}$ to a Gumbel through its tabulated CDF $F_K$). Conceptually it is preferable and computationally cheap.

### 4.5 Effect on child-earnings outputs (LATE)

The LATE matrices are exact potential differences: $L[x,y]=g(y)-g(x)$ with $g(k)=L[\text{Parent Only},k]$, verified to about $10^{-16}$. Each child's **expected** earnings effect therefore depends only on the baseline and policy marginals, $\sum_y P^{\text{pol}}(y)g(y) - \sum_x P^{\text{base}}(x)g(x)$. It does not depend on how shocks are coupled across scenarios.

The coupling in §4.3–4.4 affects only transition outputs (switch counts, from→to tables) and Monte Carlo noise. Proof and example: `/nfs/roberts/project/pi_nrs36/hre2/repositories/late_additivity_note.tex`.

---

## Part 5. Outer loop: $(\beta,\rho,\lambda)$ to three elasticities

### 5.1 Targets

Each elasticity is an arc elasticity $\Delta\log(\text{outcome})/\log(1.01)$ from a 1% perturbation. It is computed from the fully refit model's probabilities, with employment and care both free to respond.

| | Elasticity | Target | Perturbation | Outcome | Weights |
|---|---|---|---|---|---|
| (a) | Own-price, paid center-based care, **participation** | `DEFAULT_CARE_ELASTICITY_TARGET` $=-0.468$ | out-of-pocket cost of **High- and Low-Priced Center-Based** options only, × 1.01 | expected number of children in High- or Low-Priced Center-Based (either hours) | child, `child_weight`$/(m-1)$ |
| (b) | Employment w.r.t. care cost | `DEFAULT_CARE_COST_ELASTICITY_TARGET` $=-0.15$ | all out-of-pocket care costs × 1.01 | caregiver employment share (pt + ft) | $W_f$ |
| (c) | Caregiver work hours w.r.t. non-labor income | `income_elasticity_target` $=-0.05$ (2a default) | lump-sum transfer proportional to expected income (as in `compute_pooled_income_elasticity_crra()`) | expected caregiver work hours | $W_f$ |

- **Target (a):**
  - $-0.468$ is the median of the Budget Lab's own literature review, **not** Herbst. The old constant comment was wrong; it is corrected in the uncommitted `constants.R`. The user confirmed on Dec 16 that it is a participation elasticity.
  - **Option:** an hours version, where the outcome is expected annual hours in those two options.
  - Zero-price options are excluded: Unpaid Center-Based has a price fixed at 0, and Home-Based includes unpaid users with a zero wedge. A proportional price shock cannot move them.
  - (a) is a **new** function. The current `compute_pooled_paid_care_elasticity_crra()` perturbs **all** costs, measures **all** paid hours (including Home-Based and Other Paid), is dollar-weighted, and has the weighting bug in §2.6.
- **Targets (b) and (c)** are the pair pinned on Nov 20: employment w.r.t. care cost ($-0.15$) and the hours-income elasticity ($-0.05$). The wage elasticity ($0.35$, `DEFAULT_WAGE_ELASTICITY_TARGET`) is **not** a target; it remains available as an alternative.

### 5.2 Procedure

- **Reference point:** current production $(\beta,\rho)$ with $\lambda=0.5$. Run the full inner loop there and **freeze the tree structures** (splits) of $\alpha^C$ and $\alpha^E$.
- **For each candidate $(\beta,\rho,\lambda)$:**
  1. recompute $V$;
  2. **refit leaf values** of the frozen trees by Newton steps on the same objectives;
  3. refit $\kappa$;
  4. recompute inclusive values;
  5. refit the $\alpha^E$ leaves;
  6. run the constants contraction (Step 4);
  7. evaluate (a)–(c).
- **Solve:** three equations in three unknowns, with $\lambda\in(0,1]$ and $\rho$ in its current admissible range. Freezing the structure makes the elasticities smooth in $\theta^{\text{out}}$.
- **At the solution:** re-select the tree structure (run the full inner loop again), re-solve once, and confirm all three elasticities are within tolerance.

---

## Part 6. Testing plan

1. **Staged build with a check-in.**
   - Build the inner loop (Steps 1–4) first.
   - Run it at the 1% sample and report fit-to-$\hat p$ TV, the exactness residuals, and the diagnostics.
   - Check in before building the outer loop and the simulation changes.
2. **1% smoke test of the full pipeline:** `Rscript src/main.R -r policy_bc_smoke -a 1 --sim-sample 1`, always rebuilding fresh (**never** `-d` or `-c`).
3. **Full run**, then compare with the old calibration (last pre-change interface) on:
   - baseline fit: care shares, employment by group, concordance, and the diagnostic cells;
   - the three elasticities, plus the old reporting set by AGI group;
   - `policy_bc_smoke` results: costs, take-up, employment, and child-earnings effects.
4. **Smoother-$\alpha$ sensitivity.** Refit with half the rounds, or with depth 1, and recalibrate the outer loop. Compare **distributional** results (responses by income, family type, and child age) against the baseline design. This shows how much policy responses depend on the chosen $\alpha^C$ complexity, which the cross-section cannot identify.
5. **Unit tests:**
   - Kanter draws: Laplace transform and within-nest correlation $1-\lambda^2$;
   - §4.4 coupling: simulated $\Pr(e)$ and $\Pr(\mathbf c\mid e)$ match the closed form for $K=1,3,6$;
   - custom-objective gradients by finite differences;
   - score-equation exactness after the contraction;
   - weight identities in §2.6.

---

## Part 7. Considered and dropped

- **Shrinkage parameter** ($\alpha = s\,\alpha^{\text{fine}} + (1-s)\,\alpha^{\text{group}}$). Dropped because there is no target for heterogeneous responsiveness to set $s$. The smoother-$\alpha$ sensitivity run covers the question.
- **Sequential shock draw for 3+ families** (employment first, then care drawn conditionally). Rejected in favor of §4.4, which couples the employment draw to the pairs' own care draws and is exact.
- **CV for $\alpha^C$ complexity.** Invalid on deterministic labels (§3 Step 1).
- **Income as a feature** in $\alpha^C$ or $\alpha^E$. Excluded; income effects come only through $V$.
- **Potential wage in $Z$.** Excluded; wage effects come only through $Y$.
- **Finer exact-match cells** (e.g. income × nest). Not adopted, because each added exact cell moves the fit toward the old inversion. Income-group constants are contingent (Part 3).

---

## Part 8. Code touched (planned)

| File | Change |
|---|---|
| `src/1_processing/1b_acs_processing.R` | save counterfactual-$e$ child care marginals for 3+ families (budget term init) |
| `src/2_calibration/2a_calibration.R` | replace inversion and 2-target $(\beta,\rho)$ search with inner loop (Steps 1–4) and 3-target outer loop; new center own-price elasticity (participation and hours); fix weighting bug |
| new shared functions | care custom objective, inclusive values, constants contraction, Kanter draws (one function per file) |
| `src/3_simulation/3b_run_simulation_year.R` | pseudofamily weights $W/(m-1)$; family-level IV aggregation |
| `src/3_simulation/3c_run_scenario.R` | nested-logit probabilities; $B_{p,e}$ inside equilibrium loop; Cardell shocks with ID-keyed persistent primitives; §4.4 coupling |
| `src/3_simulation/3d_accumulate_results.R` | child-level aggregates at `child_weight`$/(m-1)$; one employment outcome per real family |
| `src/shared_functions/constants.R` | update the `DEFAULT_CARE_ELASTICITY_TARGET` comment (participation confirmed); add $\lambda$ and boosting settings |
| `README.md` | document the new calibration, outputs, and options |

---

## Part 9. Open items / deferred

**Before or during implementation**
- Verify that 3d's child-level outputs use child weights (open TODO from Dec 16).
- Record the reference production $(\beta,\rho)$ used to freeze tree structure.
- Recompute the imputation seed-noise TV on the current interface (stopping threshold).
- Income-group constants: decide after the first full run (add only if diagnostic misfit > ~2 pp).

**Post-2024** (consolidated list: `/nfs/roberts/project/pi_nrs36/hre2/post_2024_issues.md`, being compiled separately)
- §4.1: revisit all $\alpha^C$ and $\alpha^E$ features (income treatment including non-caregiver income; education, race, nativity, disability, older children; consistency between care and employment features).
- §4.2 and §6.1: employment definition (ACS at-work vs. alternatives) and employment targets.
- §5.1: average-over-pairs shock coupling for 3+ families.
- §5.2: optional toggle that skips Monte Carlo draws and computes expected child earnings (and other per-scenario expectations) from probabilities when transition outputs are not needed; first audit which outputs need discrete draws.
- §2.6: rerun the imputation harness on 2024 data. This resets the $\alpha^C$ complexity match (Stage A settings and seed-noise TV).
