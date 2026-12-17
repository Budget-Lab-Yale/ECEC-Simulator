# State-Level Analysis: Design

*Status: agreed design. Author: HE + Claude. Updated 19 October 2026: 50
states, DC, and NYC, with built demand, supply, and employment files.*

This document specifies the design for running the ECEC Simulator at the
state level rather than (only) the national level. It records the decisions
made in design discussion and the mechanics the implementation follows.

## 1. Motivation and constraints

We want to analyze state-specific childcare policies (e.g. a New York
program) on state-representative data. Two constraints shape the design:

- **NSECE is nationally representative, not state-representative.** Supply
  parameters derived from it cannot simply be filtered to a state.
- **ACS imputed choice probabilities are calibrated nationally.** Filtering
  households to a state keeps national *preferences*; the state's actual
  care mix will generally differ.

The design therefore runs processing and calibration **unchanged at the
national level**, then restricts and re-anchors the data per state at
simulation time, using optional state-specific input files where we have
them.

## 2. Runscript interface

A new optional runscript column: `state`.

| Value | Behavior |
|---|---|
| column absent, blank, or `all` | National run — exact current behavior, bit-identical output |
| `NY` | Single-state run for New York |
| `NY;CA;TX` | Multiple states — independent per-state runs (see §6) |
| `NYC` | New York City — the five boroughs, a sub-state geography |

- Format: **USPS postal abbreviations**, semicolon-separated (CSV-safe).
  Crosswalked in code to FIPS codes (IPUMS `STATEFIP` is numeric FIPS) via a
  51-entry table (50 states + DC) in `constants.R`.
- **Sub-state geographies.** `SUBSTATE_GEOGRAPHIES` in `constants.R` names
  each one with its state FIPS and IPUMS county codes. It reads them from
  `config/substate_geographies.csv`, which the ACS Python scripts also read. NYC is STATEFIP 36 with
  COUNTYFIP 005 (Bronx), 047 (Kings), 061 (New York), 081 (Queens), and 085
  (Richmond). Every NYC PUMA nests in one borough, so IPUMS identifies all
  five. `select_geo_hh_ids()` applies the county filter. A sub-state
  geography runs as its own independent market, like a state, and can run
  beside its state (`NY;NYC`).
- The value must be identical on every row of the runscript (it is a
  run-level setting, validated at parse time).
- Unknown abbreviation, or a state with zero households after filtering,
  fails loudly at initialization.

## 3. Data requirements

- **`STATEFIP` must be present in the raw ACS pull** and is threaded through
  ACS processing into the simulation base tables (`households` gains a
  `statefip` column). Interfaces built before this feature do not contain
  it, so **state runs require a freshly generated interface** (`-N/-A/-C`
  interfaces predating this feature cannot be used for state runs; national
  runs remain compatible with old interfaces).
- A sub-state run also needs `COUNTYFIP` in the raw ACS pull, which ACS
  processing carries into `households` as `countyfip`. A NYC run on an
  interface without it stops at initialization; it never falls back to the
  whole state.
- **Calibration additionally stores the base-year choice-probability
  matrices (`p0`)** alongside the alpha matrices (same `.rds`, same
  `row_ids` keys). The state demand adjustment (§5) needs `p0`; recomputing
  it at simulation time would require rebuilding base-year systematic
  utility, which we avoid.
- A sub-state geography has its own alpha files
  (`alpha_<type>_2019_NYC.rds`, from `acs_enrollment[_joint]_2019_NYC.csv`)
  under the `national_rpp` income-rank scheme (§5, "Sub-state
  income ranks"). An interface without them runs NYC on the national alphas.

## 4. Architecture

```
processing (national)  →  calibration (national)
        →  simulation init: build one context per state
              - filter households to state (cascade to all tables)
              - recompute alphas to hit state demand targets   (§5)
              - override supply params if state yaml present    (§7)
              - resolve state epop file if present              (§8)
              - take the state's rows of the price wedge cache
                (each care type's price forest, a quantile regression
                forest on income percentile, region, parents, and child
                age, at one random percentile per parent unit as in
                main (set.seed + sample); the NYC
                run takes its own NYC-rank alphas and NYC-rank wedge
                rows, §5)
        →  each simulation year: loop over states               (§6)
              - per-state equilibrium (baseline + counterfactuals)
              - per-state warm-start prices
              - summaries stamped with a state column
        →  finalize: per-state summaries and deltas
```

The base year is **2019** (ACS 2019, NSECE 2019). All state target files are
expressed in base-year terms.

## 5. Demand-side adjustment: recomputing alphas

### Why alphas

Calibration defines, per household `i` and choice `j`:

```
alpha_ij = log(p0_ij) − V_ij        (normalized within row)
```

so that simulated base-year probabilities `softmax(V + alpha)` reproduce
`p0` exactly. Alpha is the model's base-year anchor and is carried into
**every simulation year and both baseline and counterfactual**. Adjusting
alpha (rather than post-hoc probabilities) makes the state adjustment
structural: baseline and counterfactual move together and deltas stay
meaningful. Because alpha is pinned at base-year prices, the adjustment
also decouples cleanly from the simulation-year price equilibrium.

### Target file

`config/state/demand/<ST>_<year>.csv`, base-year (2019) **annual hours** by TARGET
GROUP, for the state:

```csv
ecec_type,annual_hours
Center-Based,123456789
Paid Home-Based,...
Unpaid Center-Based,...
Unpaid Home-Based,...
Other Paid,...
Other Unpaid,...
```

- A target names a GROUP, not a care type. `STATE_TARGET_GROUPS` maps the 6
  groups onto the 7 non-parental `ecec_type` values from `CHILD_CARE_CHOICES`;
  **`Parent Only` is the numeraire** (its delta is 0, and its "hours" are
  residual by construction).
- Every group is a singleton except `Center-Based`, which covers both
  `Low-Priced Center-Based` and `High-Priced Center-Based`. The tiers fall
  below or at/above a density-adjusted tier line for the Census region,
  community urban density, and age band (`1a_nsece_processing.R`, rule 6
  below); the public-use NSECE files do not
  identify state, and no state source counts the tiers. The pair shares ONE
  delta: it calibrates total paid-center hours with no tier-share target. A
  common shift keeps each family's odds between the tiers, but the aggregate
  split can still move as families reweight, so the model determines it.
- All 6 rows are required. A file naming `Low-Priced Center-Based` or
  `High-Priced Center-Based` is REJECTED because it invents a split.
- **If the file is absent**: no adjustment — the state run uses filtered
  households with national alphas.

### Mechanics

We solve for one constant `δ_t` per care type `t`, common to all
households in the state, such that aggregate base-year annual hours by care
type match the CSV. For a choice `j` that places child `c` in care type
`t_c(j)`:

```
p_ij(δ) ∝ p0_ij · exp( Σ_c δ_{t_c(j)} )          δ_ParentOnly ≡ 0
H_t(δ)  = Σ_i Σ_j p_ij(δ) · Σ_c w_ic · h_c(j) · 1{t_c(j) = t}
```

where `w_ic` are child weights and `h_c(j)` annual hours (`HOURS_ANNUAL`).
Note the per-child additivity: a 2-child choice contributes both children's
deltas to the utility shift and both children's hours to the aggregates.

Solved by the standard contraction:

```
δ_t ← δ_t + log( H_t^target / H_t(δ) )
```

iterated to convergence (`max |log(H_target/H_model)| < tol`, with
`tol = 1e-8` and at most 5,000 rounds). With one
delta per targeted type and one target per type, the system is exactly
identified.

Caregiver employment is solved in the same contraction. Care and work go
together in `p0`, so raising care to the targets alone also raises base-year
employment above the forest rate (1.0 to 2.5 points on average by caregiver
group in run 202610151655, `state_data/out/baseline_employment_state.csv`).
The yearly employment targets grow from the forest rate, so the yearly
shifts would then pull employment down and cut care (8.6% of non-parental
hours on average at fixed 2026 prices, `baseline_care_shift_state.csv`). So
3a passes the state's caregivers (`caregiver_groups_for_state()`: sex x
age band of the primary caregiver, caregiver weight, same rule as 3b) and
the contraction adds one shift `s_g` per targeting group `g` on working
choices:

```
p_ij ∝ p0_ij · exp( Σ_c δ_{t_c(j)} + s_{g(i)} · working_j )
s_g ← s_g + logit(e_g^target) − logit(e_g)
```

`e_g^target` is the group's base-year forest rate: `p0`'s working-choice mass
(the employment forest's `p_employment.pt + .ft`), weighted by caregiver
weight split over the unit's pseudofamily rows. Both sets converge to `1e-8`.
The yearly targeting shifts then carry only the change since 2019.
`base_employment_shifts` in the run metadata records `s_g`.

The stored (reference-normalized) alpha matrix is then updated as

```
alpha_j += d_j − d_1 + s_{g(i)} · (working_j − working_1)     where d_j = Σ_c δ_{t_c(j)}
```

(the reference-choice shift keeps the stored normalization; choice
probabilities are invariant to it).

### Failure modes — fail loudly

- A care type with **zero base support** in the state (`H_t(0) = 0`) but a
  positive target: no finite delta can reach it. Stop with a clear error
  (this almost always means the imputation or the CSV is wrong).
- A **zero target** for a type with positive support: also an error (would
  require `δ → −∞`; set a small positive target instead if intended).
- Non-convergence after the iteration cap: error with the worst offending
  type and its log-gap.

### NSECE care labels and forest features

The care-choice forest that gives `p0` trains on NSECE children, and every run
follows main on the labels and features: a regular provider counts with
positive reference-week hours, a type 8 row counts as Other, 1a makes one label
draw, the caregiver is the respondent parent in NSECE and the mother in a
two-parent unit (else the parent) in ACS, and the employment band comes from
weekly hours with a 35-hour cutoff. State setup changes only the tier line
(item 6) and the income-rank scheme.

6. **The paid-center tier line moves with urban density (state runs).**
   This item applies only when `ECEC_URBAN_DENSITY=1`, which state runs
   set; the switch turns on all state machinery (density tier line and
   RPP-adjusted income ranks). With `0` (the default, national runs), the
   tier line is the national age band median posted price
   (`compute_tier_thresholds_age_bin()`), and incomes are ranked nominally
   (`national` scheme). 1a, 1b, the
   price forest file, and the alpha files record the setting. 1b, 2a, 3a,
   and `load_substate_alpha()` stop when the run's setting differs from the
   interface's. A file with no record counts as `0` (v2-dev and main
   build files without the switch). With `1`, the line reflects that one dollar does
   not buy the same care in a rural market and in a dense city. I set the
   line for region `r`, density `d`, and age band `a` to
   `m(r, a | d = 1) x M(d, a) / M(1, a)`: `m` is the regional median posted
   price among high-density centers, and `M` is the national median for the
   density level. All medians weight centers by survey weight times FTE
   enrollment, over positive prices (`compute_tier_thresholds()`,
   `urban_density.R`). I use the national ratio, not the cell median,
   because a region x rural x age cell holds only 5-35 centers. A center
   uses its own `CB9_COMM_URBAN_DENSITY`; a family uses its
   `HH9_COMM_URBAN_DENSITY`. The price multipliers use observed hourly
   payments only.

### Sub-state income ranks (NYC ranked twice)

Income enters two models through the income percentile. The first is the
care-choice forest that gives `p0` (`1b_acs_processing.R`). It ranks
household income (HHINCOME) against cutpoints weighted by children under 5.
The second is the price wedge (`compute_price_wedge_cache.R`). Every run
uses the price forest: one quantile
regression forest per care type on income percentile, region, number of
parents, and the mean age of the children under 5 (500 trees, `mtry` 4,
minimum node size 10, 50,000-row weighted sample). As in main, one random
percentile per unit (`set.seed(random_seed_base + 2)`, then
`sample(1:99, n, replace = TRUE)`, shared by the care types) picks the
quantile level; there is no keyed price draw, so the global RNG moves and
the wedge depends on unit order. The forest predicts the 99-level grid once
for each distinct feature row; 1a trains it with no own seed, as main.
`price_wedge_income_pctiles()` ranks ACS parent units for the wedge by
baseline AGI (`baseline_agi1 + baseline_agi2`, weighted by the mean parent
weight), as the original simulator did, with the same RPP adjustment as the
scheme and national cutpoints. The care-choice forest keeps household
income. AGI of 0 or less gets percentile 1; an unknown AGI gets no wedge.
Ties get a keyed
jitter in place of `runif()`, so the global RNG does not move. The scheme
comes from
`ECEC_INCOME_RANK` (`income_rank.R`); unset, it follows the urban-density
switch. Both schemes rank nationally:
`national_rpp` (default with `ECEC_URBAN_DENSITY=1`) divides income by the
state RPP (NSECE: the Census region RPP), and `national` (default with the
switch off, as main) uses nominal income. NYC households get two versions
of their ranks:

1. **The NY run and every national use** divide NYC income by the NY state
   RPP. These are the national `alpha_<type>_2019.rds`, unchanged.
2. **The NYC run** uses NYC rank inputs (`substate_rank_inputs()`):
   - `national_rpp` (default with the switch on): NYC income is divided by the NYC metro RPP
     (`msa_35620`, 114.899) in place of the NY state RPP (109.426). The
     cutpoints stay the national ones, built with the NY value for NYC.
   - `national`: the two versions are identical. The code skips the second
     version and logs it.

How the NYC version is built:

1. **ACS processing** runs the trained forests a second time on the NYC
   households with the NYC rank inputs. It writes
   `acs_enrollment_2019_NYC.csv` and `acs_enrollment_joint_2019_NYC.csv`.
   The extra step has its own seed and restores the RNG state, so the
   national outputs do not change.
2. **Calibration** first estimates beta and rho nationally, as before. Then
   `compute_substate_alphas()` (`compute_substate_alpha.R`) rebuilds the
   NYC rows of the calibration data with the NYC `p0` and NYC price wedge
   rows. The NYC wedge rows take the income percentile from the NYC rank
   inputs (`price_wedge_income_pctiles(..., geo = 'NYC')`), so the
   wedges can differ from the national rows. The NYC cache draws its own
   percentiles (`set.seed(random_seed_base + 2)`, then `sample(1:99)` over
   the NYC units, as main), so a NYC unit's drawn percentile can differ from
   its national one. Each cache call sets the seed and so moves the global
   RNG stream. It writes
   `alpha = log p0_NYC - V_NYC` as `alpha_<type>_2019_NYC.rds` (same fields
   as the national file, plus `geo`, `income_rank_scheme`, and
   `urban_density`). It stops if
   the NYC rows or child weights do not match the NYC rows of the national
   file.
3. **Simulation init** gives the NYC context the NYC alpha file
   (`load_substate_alpha()`) and NYC price wedge rows built the same way as
   in calibration. The re-anchoring to
   `config/state/demand/NYC.csv` then starts from the NYC alphas. An
   interface without the NYC files runs NYC on the national alphas and logs
   it. An NYC file built under a different scheme than the run stops. An
   NYC file with no scheme label, or built under `state` or `region`, also
   stops, and the interface must be recalibrated.
4. **The demand build** (`state_data/cluster/acs_p0_shares.R`,
   `acs_p0_shares_by_age.R`) reads the NYC `p0` for the NYC rows when the
   NYC files exist, and the national `p0` otherwise (logged).

The rule is generic over `SUBSTATE_GEOGRAPHIES`; NYC is the only entry.

### Interaction with employment targeting

Choices bundle care and employment, so re-anchoring the care mix shifts
implied base-year employment. This is handled naturally because
`baseline_rates_2019` for employment targeting are computed **from the
state-filtered parent-unit data with the adjusted alphas' RF-implied
probabilities** — i.e., the state's own base rates, not national ones. The
two targeting layers then operate at different levels (care mix: base-year
anchor; employment: simulation-year growth path) and do not fight.

## 6. Multiple states: independent runs via a within-year loop

Each state is its own childcare market: own equilibrium prices, own labor
market. States are therefore simulated **independently** — never pooled
into one equilibrium.

Implementation: simulation initialization builds a **list of per-state
contexts**; each simulation year loops over states and runs the full
existing per-year body (baseline equilibrium, counterfactuals,
accumulation) per state. This keeps the SLURM three-phase chain intact
(years remain the parallel dimension; each year job loops states
internally).

Consequences threaded through the code:

- **Warm-start prices** are keyed by state (each state carries its own
  previous-year baseline and counterfactual price vectors).
- **Employment-targeting base-rate cache** is keyed by state.
- **Accumulated summary tibbles** gain a `state` column (stamped at
  accumulation). National runs add no column and produce bit-identical
  output to the current code.
- **Finalize** groups by state where the column is present; per-state
  results are written under per-state totals.

## 7. Supply side

`config/state/supply/<ST>_<year>.yaml` replaces the NSECE-derived national supply
parameters for the state. Same schema as
`<output_root>/estimation/supply/supply_2019.yaml`, which calibration writes
(committed copy: `resources/supply/US_NSECE__national_supply_parameters__2019.yaml`):
`labor_requirements`, `wages`, `labor_supply`, `elasticities`,
`per_unit_residual`. The override is **all-or-nothing**, so the simulator reads
every block from the state file. The one exception is `labor_supply`: the state
file does not hold it, and the simulator sets it from the state's base-year
hours (below).

A state with a demand file needs its supply file, and the files are built
rather than hand-written. `resources/supply/state_supply_params.R` writes one
per state from the committed national parameters and the state's demand
targets.

The reason is `labor_supply`. The equilibrium solves

```
w_market = w_0 * nominal_wage_factor * (L / L_0)^(1/e)
```

with `L = colSums(L_req * Qd)`. In a state run `Qd` is state-sized, because the
household filter leaves ACS weights alone. `L_0` comes from this parameter set,
so without a state file it is the **national** figure, and the curve is
evaluated at the state's *share* of national labour rather than at 1. A run of
KY, NJ, NY and VA on 2026-09-24 showed the consequence. The ratio was
0.021 to 0.084, Kentucky's no-BA wage solved at $6.40 against a base of $12.06,
and the BA wage solved *below* the no-BA wage in every state, because its
elasticity is 2 rather than 4 and the same ratio has twice the effect.

So a state run re-bases `L_0` to the state. The simulator computes it; the
supply file does not hold it. At state initialisation
(`3a_initialize_simulation.R`), `adjust_alpha_for_state()` returns the model's
own base-year hours by supply sector at the solved deltas, and the simulator
sets

```
L_0 = colSums(L_req * sector_hours)
```

This is the definition `1a_nsece_processing.R` uses nationally, applied to the
state's own base-year hours. The two center bands differ sharply in BA
labour per hour (0.035 against 0.076), so `L_0` must use the same band hours
the contraction reaches. From the model's own hours, `L / L_0 = 1` in the
base year by construction.

This is the only state definition of `L_0`, so a state supply file needs a
demand file. A state run with `config/state/supply/<ST>_<year>.yaml` but no
`config/state/demand/<ST>_<year>.csv` stops with an error that names the missing file
and `state_data/code/00_build_demand_targets.R`. A state with neither file runs
on the national parameters.

`wages` come from BLS OES May 2019 childcare occupations.
`resources/supply/oes_childcare_wage_ratios_2019.R` reads the OES state,
national, and MSA files (extract in
`resources/bls_oews/US_BLS_OEWS__childcare_occupation_wages__2019.csv`). OES is an
employer survey with SOC-coded occupations, so its samples are larger and its
occupation codes cleaner than the ACS self-reports. OES has no education, so
each education group mixes the occupation wages at national ACS weights:

```
ratio(g, s) = sum_o w(o, g) h(o, s) / sum_o w(o, g) h(o, US)
```

`h` is the OES hourly median and `w(o, g)` the national share of group `g`'s
childcare workers in occupation `o` (ACS 2015-2019 five-year, all five years,
person weights; `resources/supply/acs_childcare_occupation_weights_2019.py`,
output `resources/acs/childcare_occupation_weights_by_education_acs_2019.csv`;
same worker definition as the former ACS wage ratios):

| SOC | Occupation | no-BA | BA |
|---|---|---|---|
| 39-9011 | Childcare workers | 0.726 | 0.426 |
| 25-2011 | Preschool teachers, except special education | 0.241 | 0.454 |
| 25-2051 | Special education teachers, preschool | 0.000 | 0.004 |
| 11-9031 | Education and childcare administrators, preschool and daycare | 0.032 | 0.116 |

OES publishes no hourly median for 25-2051 (annual pay only), so its weight
folds into 25-2011. The weights stay national, so a state's ratio moves with
its OES wages only, not with small state education samples. An occupation
with a suppressed state wage drops from both sums for that state, and the
other weights renormalize: DC has no 11-9031 wage. A group with no occupation
left would take the state's all-occupations median ratio; none does. Ratios
run 0.764 (AL) to 1.298 (DC) for no-BA and 0.746 (AL) to 1.278 (DC) for BA.
OES 2019 has no metropolitan divisions, so NYC takes the New
York-Newark-Jersey City MSA (35620), suburbs included.

Regional check (3 November 2026): NSECE center teacher wages by region and
education with design SEs (`state_data/cluster/nsece_wage_region.R`), model
wages averaged by ACS center staff hours, and ACS 2015–2019 hourly earnings of
center care workers (`state_data/code/analyze_regional_wages.R` →
`state_data/out/regional_wage_comparison.csv`), each relative to its national
mean. Three model cells differ from NSECE by more than 2 SE (Northeast both
groups, West no-BA); in all three the ACS sides with OEWS, so the regional
pattern stays on OEWS.

`labor_requirements` scale by a state **observed** staffing index
(`observed_indices()`, since 3 November 2026). NSECE 2019 gives observed staff
per child in each Census region × community urban density cell
(`state_data/cluster/nsece_staffing_region_density.R` writes
`resources/supply/US_NSECE__staffing_region_density__2019.csv`). Centre cells use
the classroom module, age-standardised to national staff per child at each
classroom's youngest-child age; home cells use listed providers (respondent plus
helpers per enrolled child). Cells carry design standard errors and the same
reliability rule and fallback as the price cells; all 24 cells pass. A geography
takes its region's cells at its 2010 mix of children under 5 by density
(`density_mix()`), relative to the PEP-weighted mean over the 50 states and DC.
The home index blends toward 1 by the licensed share, as below. Centre indices run
0.937 (ID) to 1.134 (ND); home indices 0.965 (ND) to 1.024 (DE).

I replaced the legal-ratio index because observed staffing follows legal ratios
weakly. In NSECE, the log slope of observed on legal children per staff across
regions within an age is 0.21 (SE 0.13). In the ACS 2015–2019 (care workers by
place of work over state care-hour targets), the slope across states within a
region is 0.10–0.23 (SE about 0.15). Legal levels are also about twice observed
staffing. `state_data/code/analyze_observed_staffing.R` writes the comparison to
`state_data/out/observed_staffing_summary.txt`. The legal index below
(`licensing_indices()`) remains a diagnostic.

The legal-ratio index, kept as a diagnostic: for centres, required staff per
child (1 ÷ licensed children per staff by year of age 0–4, ordinary bands
month-weighted), averaged with the NSECE 2019 centre enrolment mix and divided by
the PEP-weighted mean over the 50 states and DC. For homes, 1 ÷ the maximum
number of preschool children one adult may care for when an infant may be
present, blended toward 1 by the licensed share 0.257. The rules are those in
force on October 1, 2019, frozen in `resources/supply/licensing_ratios_reviewed_2019.csv`.
The builder, the source register, the rule documents, and the legal home-capacity
and home-price diagnostics were removed on 4 November 2026; commit f96978c holds
them. NDCP family child care prices are compared with model home prices in
`state_data/code/17_historical_price_validation.R`, and NDCP prices set the local
non-labour residual (below).

`per_unit_residual` is local. The equilibrium solves
`P_supply = unit_cost + delta_0 * cpi_factor`, so `delta_0` is a per-unit
residual in **dollars** covering everything that is not labour, such as rent, food,
insurance, administration, and margin. Nationally, 1a sets it to the NSECE price
minus the national labour cost, with labour cost multipliers M of 1.25 for
centres and 0.87 (no BA) and 0.85 (BA) for paid home care (2019 calibration of
interface 202612141753: −0.4011926 low-price centre, 3.1246574 high-price
centre, 2.7716861 paid home; unpaid centre stays unset). I set each geography's
residual the same way: local 2019 price minus local labour cost
(`(L_req * M) %*% w` at the state wages and staffing).

1. **Local price.** `resources/supply/ndcp_local_prices_2019.R` writes
   `resources/supply/US_DOL_NDCP__local_care_prices__2019.csv`. It takes the NDCP
   2019 county median full-time weekly price (centre and family child care;
   infant, toddler, and preschool) and weights counties by Census PEP 2019
   children 0-4. I build the local price the same way as the state wage: the
   NSECE national price times the NDCP ratio of the geography to the US. Both
   NDCP prices use the national p0 age mix of children in the setting, and the
   US price is the child-weighted mean over all counties. The NSECE centre price
   uses the national low/high tier mix (low tier 0.548 of p0 centre children,
   50 states and DC). So the ratio moves with local prices only, not with a
   geography's age or tier mix. I keep the NSECE national level, because β and
   ρ are calibrated at NSECE prices: $4.90 per child-hour for centres and $4.92
   for paid home care. NDCP ratios run from 0.51 (MS) to 1.89 (DC) for centres
   and from 0.42 (MS) to 2.06 (DC) for home care. Before 2026-11-06, the NDCP
   price used each geography's own age mix and one national level factor per
   setting. The change moves local centre prices by −0.8% to +2.5% (median
   +1.1%) and home prices by −1.1% to +1.3%.
2. **Fallbacks.** Each fallback won its fill test (section 14).
   - **County with no price.** The county takes the child-weighted mean price of
     its state's priced counties, times a factor from its own traits. The factor
     comes from a regression, for each year and age group, of each priced
     county's log price relative to its state mean on its log median household
     income, log population, women's labor force participation, family poverty
     rate, and management-occupation share, each relative to the state, weighted
     by population. The rule is the Affordability Index county fill (its D173).
     A county with no covariates takes the state mean. Counties with no 2019
     price hold 1.1% of children 0-4 for centres and 2.0% for home care.
   - **Geography with no 2019 price.** I interpolate each age group's price
     linearly between the geography's nearest NDCP years before and after 2019
     (2008-2022): CO 2015 and 2022, DC 2012 and 2022, NV 2016 and 2022. With no
     year on one side, the geography takes the nearest year in 2016-2022, scaled
     by the national change in each age group's price (MS home 2018).
   - **No NDCP price in any year (IN, NM).** For each age group and setting, I
     regress the log 2019 price of every priced county in the country on the log
     of its median household income, the logs of its state's OEWS childcare wage
     ratios (no BA, BA) and BEA 2019 RPP, and its women's labor force
     participation, family poverty rate, and management-occupation share,
     weighted by population. This is the Affordability Index model (its D173),
     with our two wage ratios in place of its one wage. Each IN and NM county
     takes its predicted price, and the state price is their child-weighted mean.
     Ratios: IN 0.799 (centre) and 0.827 (home), NM 0.710 and 0.746.

   The price then follows the formula above.
3. **Centre.** One dollar shift is added to both national centre residuals, so
   the p0 tier mix of local low and high prices equals the local centre price.
   The national low-tier residual is negative, so a factor on the residuals
   has no meaning. Shift range −$1.83 (SD) to +$3.24 (DC), median −$0.08 per
   child-hour. The lowest local low-tier price is $1.16 (MS).
4. **Home.** Home residual = local home price minus local home labour cost.
   Factor on the national home residual 0.092 (MS) to 2.628 (DC), median 0.901.
5. **Guard.** The build stops if a local tier price or a home residual is 0 or
   less.

The 2019 model centre price therefore matches NDCP (at the NSECE level) by
construction, except in IN and NM, whose ratio is predicted. `state_data/code/16_ndcp_model_prices.R`
(definitions in its header, results in
`state_data/out/ndcp_model_prices_summary.csv`) compares the local and national
residuals on the same states and weights: 46 states with an NDCP 2019 price in
all three centre age groups. Local: Pearson correlation 0.996, model mean /
NDCP mean 0.830 (child-weighted 0.836; the NSECE level over the NDCP level, at
the national age mix). National: Pearson correlation 0.86, ratio 0.853 (child-
weighted 0.824). `state_supply_params.R --national-residual` restores the national value.

`elasticities` stay national (no-BA 4, BA 2). The national values are
assumptions (Borowsky et al. 2022, NBER w30140, section 4.4); no state
estimate exists, and two candidate proxies (labour-market slack, outside-option
wage ratio) disagreed on the direction of most states' deviation.

## 8. Employment-rate growth (CBO epop)

Simulation-year employment targets are
`base_rate_g(2019) × growth_g(2019→year)`:

- **Base rates**: computed from the state-filtered parent-unit data
  (automatic once filtering is in place; no file needed).
- **Growth factors**: from `config/state/employment/<ST>.csv`, which keeps
  the `year` column and the 20 cells of `resources/epop/epop_projections.csv`
  that the simulator reads (`epop_m_16_17`, …, `epop_f_55_59`), if present;
  otherwise the national epop file. The file also carries `pop_<bin>`
  columns, the geography's ACS population per fine bin (both sexes); the
  aggregation (fine bins → 8 targeting groups) weights by the base-year row
  of those columns. The national file has none and keeps the
  `macro_projections` population weights.

The employment files are built, not hand-written.
`resources/epop/state_epop_projections.R` writes one per state, DC, and NYC
from each geography's own ACS employment rates and the national cell rates:

1. **Local rate.** For each sex × age cell (12 groups, 16+), the geography's
   ACS employment rate, pooled over two years (y−1 and y) to halve sampling
   noise (`resources/epop/US_ACS__epop_by_state_sex_age__2006-2024.csv`,
   `acs_epop.py`; NYC rows select the five boroughs by `COUNTYFIP`).
2. **Relative rate.** Local rate ÷ the national ACS rate in the same cell and
   years (sum over the 50 states and DC). ACS-CPS level differences cancel.
3. **Path.** Cell rate(t) = national cell rate(t) × relative rate(t), with t
   held at 2024 after 2024 (and at 2007 before 2007).

Only the change since 2019 reaches the simulator: growth = national growth ×
relative rate(2024) ÷ relative rate(2019). The state files leave out the
60–64, 65+, and 16+ cells, which the simulator does not read.
Base-year employment *levels* always come from the state-filtered data; only
the growth path is taken from the file. The level is the mean of the model's
2019 employment probabilities, weighted by each primary caregiver's weight
aged to the run year, as in main.

## 9. Sampling

- `calib_sample` is untouched (calibration is national).
- `sim_sample` applies **after** the state filter (filter, then subsample),
  so the requested percentage refers to the state's households.
- Small states at low `sim_sample` can produce very thin cells; v1 does not
  guard against this beyond reporting the post-filter household count.

## 10. Metadata

Run metadata records, per state: the state list, whether the demand
adjustment was applied (and the solved deltas), the supply-parameter source
(`nsece` vs `state yaml`), and the epop source (`national` vs `state csv`).
A sub-state geography that runs on its own alphas also records
`income_ranks: own (<scheme>)`. `state_analysis.yaml` also records
`alpha_price` (`state` or `national`, §13) and `base_year_labor`, the
base-year labour `L_0` by education group (`no_ba`, `ba`).

## 11. v1 limitations (accepted, documented)

1. **No state income taxes** — federal-only tax logic (no state EITC/CDCTC
   supplements). Significant for state-level affordability results; to be
   revisited.
2. **Partial supply anchoring.** Each state supply yaml re-bases labour
   supply to the state's base-year hours and takes state wages and staffing
   (§7). The non-labour residual is the local price minus the local labour
   cost (§7); the elasticities stay national. Base-year
   *quantities* match; price *responses* use national elasticities. The demand and
   supply files are not forced to jointly reproduce an observed state
   equilibrium.
3. **National growth factors** for wages/CPI (`macro_projections`).
4. **Small-state precision** — no minimum-N guard yet.
5. **`Other Paid` price** remains the national calibrated base price.

## 12. File contract summary

```
config/state/
├── demand/<ST>_<year>.csv       # 2019 annual hours by target group (6 rows); state_data/code/00_build_demand_targets.R
├── demand_counts/<ST>_<year>.csv # children, part_time by target group (6 rows); same script; read by state_data/cluster/baseline_consistency.R
├── supply/<ST>_<year>.yaml      # supply params, schema = supply_2019.yaml; resources/supply/state_supply_params.R
└── employment/<ST>.csv   # epop projections, year + 16-59 cells of epop_projections.csv; resources/epop/state_epop_projections.R
```

Each falls back to the national input when absent. Demand and employment are
optional; a state with a demand file also needs its supply file, and a supply
file without a demand file stops the run (§7). All
three are built, for the 50 states, DC, and NYC, by the scripts named above.
`<ST>` is the USPS postal abbreviation, uppercase, or a sub-state code
(`NYC`). NYC's supply file takes the OES New York MSA wage ratio; its
employment file takes New York's age-sex composition,
which has no city figure. How the demand targets are built is
in `state_data/README.md`.

## 13. State-price alpha: `ECEC_STATE_ALPHA_PRICE=state`

Calibration builds `alpha = log p0 - V` at the national supply prices. A
state run prices care at the state's own wages and staffing. The §5
contraction shifts the stored alpha with `p0` only, so a state's base year sits
at national prices while its supply sits at state prices. The first simulated
year then changes by the gap. The default (`state`) rebuilds alpha at state prices first. `ECEC_STATE_ALPHA_PRICE=national` is the §5 contraction
on the stored alpha, unchanged. Adopted 15 October 2026. Evidence runs: 52 geographies, interface 202610151431, run 202610151654 (`national`) and 202610151655 (`state`). 2019-to-2026 change in the paid-center share of children 0-4 (expected probabilities; same numerator, denominator, and child weights both years; 50 states + DC, equal weight), `state_data/cluster/alpha_drift.R`, outputs and provenance in `state_data/out/alpha_drift_*`: `national` mean absolute change 3.13 points, range -9.79 (DC) to +5.42 (NC); `state` 0.34 points, range -0.86 (DC) to +0.89 (WV). Population-weighted mean absolute change 3.45 vs 0.31 points. Rebuilt 2026 sector hours match the solver within 3.4e-7 relative in every geography. Drift only, not accuracy against observed 2026 care.

1. **Rebuild.** `reprice_alpha_to_supply()` (`reprice_alpha_to_state_supply.R`)
   sets `alpha_state = log p0 - V_state`, where `V_state` uses the state's base-year
   supply prices: state `L_req %*% wages` plus the local residual (§7), with
   sector 1 at zero. Only the cost of sectors 2--4 changes (cost = wedge x
   price x hours). The Other Paid base price stays national. The stored alpha
   has choice 1 as reference, so
   `alpha_state[, j] = alpha[, j] + dV[, j] - dV[, 1]` with
   `dV = V_nat - V_state`. `Y` comes from
   `estimation/data/calibration_<type>_2019.csv`. Re-anchoring to the hours
   targets then runs on this alpha, as in §5.
2. **Checks at simulation start.** Each stops the run on a gap.
   - Net income rebuilt at national prices (`Y - C_nat`) equals the
     calibration's `net_income` (skipped for sub-state geographies, which use
     their own wedges).
   - Identity: `softmax(alpha_state + V_state)` reproduces `p0`.
   - Frozen base year (`check_state_base_year()`): after re-anchoring, sector
     hours at `V_state` equal the demand adjustment's sector hours, which set
     base-year labor.
3. **Metadata.** `alpha_price` in `state_analysis.yaml` is `state` or
   `national` for each geography.
4. **Needs.** The state supply file and demand target file for the geography,
   the price wedge (not `--no-price-wedge`), and the calibration data of the
   interface.

### How to compare the two settings on Bouchet

Use a runscript with the `state` column (`config/runscripts/state_targets_smoke.csv`
or `state_targets_all.csv`). Set the switch in the launch shell; the SLURM jobs
inherit it:

```bash
ECEC_STATE_ALPHA_PRICE=national ./slurm/launch_array.sh -r state_targets_smoke -C <interface>
```

Run the same runscript with the default as the reference. Start the runs at
least one minute apart, because the output folder name is the minute timestamp.

## 14. Fill tests

Every state-input fill follows the fill rule of the national inputs
(`docs/nsece_2019_to_2024_crosswalk.md`, "Fill rule"; Affordability Index
D180). I set the criterion of each test here before I run it.

1. **Scoring.** I mask values that are observed and predict them with the
   current rule and with each alternative. A geography's value is masked as a
   whole (leave one geography out), or a year is masked for a back-test. The
   measures are mean absolute error, bias, and root mean squared error,
   weighted by children 0-4 (Census PEP 2019). Intervals come from at least
   2,000 paired bootstrap draws over the masked geographies (one set of
   draws for every rule), seed 20261203. A back-test also resamples its
   anchor years in moving blocks. Forests and folds use seed 76.
2. **Choice.** An alternative replaces the current rule only if its error
   is at least 5 percent lower and the interval on that gap lies wholly
   below 0, or it removes a bias larger than the noise without raising the
   error by more than 2 percent. The intervals are bias-corrected (BCa) and
   adjusted for the number of alternatives (Bonferroni, level 1 − 0.05/k).
   A fill with fewer than 10 masked geographies or 5 anchor years is
   inconclusive and keeps its rule. A tie or noisy evidence keeps the
   current rule. Each fill keeps one rule.
3. **Tests.** `state_data/code/18a_fill_tests_programs.R`,
   `18b_fill_tests_wages_prices.R`, `18c_fill_tests_employment_staffing.R`,
   `18d_fill_tests_ndcp.R`, `18e_fill_tests_nsch_rate.R`, and
   `18f_fill_tests_ndcp_projection.R` run the tests with local data, score
   them with `fill_test_scoring.R`, and write
   `state_data/out/fill_tests_<group>.csv`. Tests that need the NDCP county
   file or NSECE microdata run on Bouchet.

| Fill | Current rule | Masked truth | Alternatives |
|---|---|---|---|
| Head Start and pre-K overlap share (`pooled_overlap_share()`) | Slot-weighted mean of the 10 NIEER-branch geographies (9 states and DC) | Each of the 18 states with an observed share, left out | Unweighted mean, median, regression on the pre-K to Head Start slot ratio |
| Occupation suppressed in OEWS (`group_ratio()`, `annual_wage_ratios.R`) | Drop the occupation, renormalize the weights | Each reported state-occupation cell, masked | State's other occupations times the national occupation ratio, region ratio for the occupation |
| Wage ratio after the last OEWS year (`get_state_supply_year_factors()`) | Carry the last year forward | Ratios 1 to 4 years after anchor years 2019 to 2023 | Partial reversion to 1, region mean change |
| State employment rate relative to the nation after the last ACS year (`state_epop_projections.R`) | Hold the last year's gap | Gaps 1 to 5 years after anchor years 2008 to 2019 | Partial reversion, linear trend |
| Small state-sex-age employment cells (`state_epop_projections.R`) | Two-year pool, no shrinkage | Next two years' cell rates | Shrinkage toward the region cell |
| State staffing per child (`observed_indices()`) | NSECE region and density cells at the state's density mix | ACS staff hours per child by state, left out | Region mean of the other states, regression on density and legal ratios |
| NDCP ratio for states with no price (IN, NM) | Regression on OEWS wage ratios and RPP | Each of the 49 priced states, left out, both settings | Region mean, five nearest states on the same covariates, forest, Affordability Index national county model |
| NDCP year when 2019 is missing | Nearest year, scaled by the national change | 2019 price of states that have one, masked under three gap patterns (2019 only, 2016-2021, 2017-2021), pooled | Linear interpolation, the state's own trend, no scaling, scaling by the CPI for day care and preschool (Affordability Index) |
| NDCP counties with no price | Child-weighted mean of priced counties | Counties with a price not from NDCP's statewide regression, 20% masked per fold (5 folds, 3 repeats) | NDCP's own imputed values (none exist for an observed county), density-cell mean, Affordability Index county-covariate fill |
| State NSCH rate in a base year with no NSCH wave (2024) | 2016-19 pool, scaled to the base year's national level | 2020, 2021, and 2022 waves, 1 and 2 years after the last wave used, each rule scaled to the held-out national mean | Latest wave, latest 2 waves, all waves, latest wave shrunk toward the pool, region mean, national |
| NDCP ratio after the last NDCP year (2022) | Carry the last year forward | Ratios 2 years after anchor years 2010 to 2020 | 3-year mean, reversion toward 1 (two speeds), 5-year trend, damped trend, region mean change |
| NSECE universe ratio (Bouchet) | One national ratio (1.098) | Region ratios | Region ratio |
| Paid-center price tier line in thin density cells (Bouchet) | Regional high-density median times national density ratio | Held-out centers by cell | Cell median, region median |

Fills with no true value to score keep their rule: NYC takes New York's NSCH
rate and NIEER overlap share, Head Start and Early Head Start conversion
constants, NYC Head Start counts from the city's 2026 slot share, a missing
NYC price wedge of 1.0, the national licensed share of home care (0.257),
tract urban share for the NSECE 2-mile circle, national supply elasticities,
and 2024 population weights after 2024. Fallbacks that never fire today
(missing NDCP age groups, all-occupation wage fallback, sub-state wage ratio,
thin NSECE staffing cells) are not tested.

4. **Results.** The table gives each fill's child-weighted mean absolute error
   for the current rule and the best alternative, with 95 percent bootstrap
   intervals, from the CSV files in `state_data/out/`. Errors are in the
   fill's own units: a share, a ratio, percentage points, or percent.
   Three fills change rule. The NSECE universe ratio and tier-line tests need
   the NSECE microdata on Bouchet and have not run.

| Fill | Masked units | Current rule, MAE | Best alternative, MAE | Change | Choice |
|---|---|---|---|---|---|
| Head Start and pre-K overlap share | 18 states | 0.095 (0.061-0.139) | Same mean over all 18 observed states, 0.094 | −0.8% | Keep |
| Occupation suppressed in OEWS | 50 states | 0.024 (0.018-0.028) | State's other occupations, 0.024 | +2.2% | Keep |
| Wage ratio after the last OEWS year | 51 states | 0.039 (0.035-0.042) | Partial reversion to 1, 0.039 | +0.2% | Keep |
| Employment rate gap after the last ACS year | 51 states | 0.0100 (0.0080-0.0116) | Partial reversion, 0.0101 | +1.2% | Keep |
| Small employment cells, rate in points | 51 states | 1.835 (1.37-2.20) | Shrinkage toward region cell, 1.825 | −0.6% | Keep |
| State staffing per child, all centre hours | 51 states | 0.115 (0.092-0.147) | Region mean of other states, 0.104 | −9.2% | Keep (see below) |
| NDCP ratio, IN and NM, both settings | 49 states | 0.110 (0.095-0.130) | Index county model, 0.081 (0.065-0.103) | −27% | **Change** |
| NDCP year when 2019 is missing, percent | 46 states | 3.08 (2.56-3.69) | Linear interpolation, 2.24 (1.66-2.89) | −27% | **Change** |
| NDCP counties with no price, percent | 35 states | 1.57 (1.29-1.92) | Index county-covariate fill, 0.98 (0.80-1.25) | −38% | **Change** |
| State NSCH rate, no wave in base year, rate | 51 states, 5 target sets | 0.0415 (0.034-0.051) | Latest wave shrunk toward the pool, 0.0411 | −1.1% | Keep |
| NDCP ratio after the last NDCP year, percent | 47 states, 11 anchor years | 3.84 (3.01-4.90) | Damped 5-year trend, 4.21 | +9.6% | Keep |

   - **Staffing.** The region mean has the lowest error when the truth is ACS
     staff hours per child in all centre care, but the adjusted interval on
     the gap includes 0. It loses (+7.5%) when the truth is staff hours
     per child in paid centre care, where the current rule has the lowest error
     (0.100). The choice depends on the truth definition, so the evidence is
     noisy, and the current rule stays.
   - **Small employment cells.** Over cells with fewer than 500 records (16
     states), shrinkage cuts the error by 4.3% and removes the raw pool's bias
     (+0.46 points, interval 0.27 to 0.70). Over all cells, shrinkage adds a
     bias (−0.06 points, interval −0.10 to −0.01). One rule covers all cells,
     so the raw pool stays.
   - **NDCP ratio.** The Index county model has the lowest error in both
     settings (−32% centres, −20% home care) and no bias (−0.001, interval
     −0.032 to 0.029). The next best, five nearest states, cuts the error by
     6.3% pooled and loses for home care. The two settings use one rule.
   - **NDCP year.** Interpolation wins pooled over the three gap patterns. By
     pattern, it cuts the error by 67% where 2019 alone is missing and by 26%
     where only 2022 is left in the window. It ties (−1.5%) where 2016 and
     2022 bracket the gap. Scaling by the CPI in place of the national NDCP
     change cuts the pooled error by 12%, less than interpolation.
   - **NDCP counties.** Only 4 states have counties with prices NDCP did not
     model at all. I score instead on counties whose price is not from NDCP's
     statewide regression (91% of priced-county children). The current rule's
     bias (−0.17%, interval −0.26% to −0.11%) excludes 0. The Index fill
     removes it (−0.03%, interval −0.16% to 0.14%). A density-cell mean cuts
     the error by 18% and keeps a bias. On the 4 states with unmodelled
     counties alone the test is inconclusive (too few states).
   - **NSCH rate.** NSCH dropped the participation question (k6q20) after
     2022, so a 2024 base year has no wave. The 2016-19 pool ties with
     shrinking the latest wave toward it and beats every rule that leans on
     the latest waves (+17% to +36%). With 3 held-out waves the test is
     inconclusive, and the pool stays. The 2024 level comes from NSECE: the
     share of children 0-4 in 10 or more hours of regular care rose from
     0.452 (2019) to 0.519 (2024), a factor of 1.148. NSCH shows the rate
     falling from 2019 to 2022, so the two surveys disagree on direction.
   - **NDCP projection.** A 2024 base year needs NDCP ratios 2 years past
     the last NDCP year (2022). Carrying 2022 forward has the lowest error.
     Every trend and reversion rule adds error.
