# NSECE 2019 → 2024 crosswalk for `1a_nsece_processing.R`

Notes on moving the ECEC-Simulator from the 2019 to the 2024 NSECE. Raw data: `/nfs/roberts/project/pi_nrs36/shared/raw_data/NSECE/v1/{2019,2024}` (2024: ICPSR 39466 v1, released 2026-06-11). The checks behind the numbers are in [`src/misc/nsece_2024_checks/`](../src/misc/nsece_2024_checks/). `02`–`06` re-implement parts of `1a` in Python. `docs/nsece_2024_methods.tex` describes the current methods, and `docs/nsece_2024/decisions.md` gives the status of each decision.

## Supply-side terms

Sectors. The supply side has four sectors: Unpaid Center-Based (families pay nothing), Low-Priced Center-Based, High-Priced Center-Based, and Home-Based. Home-Based holds paid and unpaid home-based care. Families that pay nothing have a price wedge of 0, and the sector price comes from paying families (merged 2026-12-17, as on Harris Eppsteiner's branch `rf_calib_revisions`, YAML key `home_based`). Low and High split at the median posted price of the age group, weighted by FTE enrollment. Each sector has a price, a staff count per child-hour, and a non-labor residual (price minus labor cost). Parent care, other paid care, and other unpaid care are not sectors.

`L_0`. `L_0` is the base-year care workforce by staff type (no BA, BA), built from the provider side (Open item 1):
- `L_0[type]` is the sum over the four sectors of `L_req[sector, type]` times `child-hours[sector]`.
- `L_req[sector, type]` is staff of that type per child-hour. For centers it is the workforce survey's classroom staff divided by the sector's FTE enrollment. For Home-Based it is the provider plus helpers of listed providers, divided by their enrollment.
- `child-hours[sector]` is FTE enrollment times 40 hours a week times 50 weeks.

The simulation sets care wages from `w = w_0 × wage growth × (L / L_0)^(1/e)`, where `L` is the labor that simulated care choices need (`3c_run_scenario.R`) and `e` is 4 for no BA and 2 for BA. A policy that raises demand above `L_0` raises wages.

## The main choices

- `L_0` (Open item 1, decided 2026-11-19) stays on the provider side, as in the original model. Labor demanded at survey prices is below it, so the base-year wage solves below the survey wage.
- Sector wages (Open item 2, decided 2026-11-16). The model keeps one wage pair for every sector, as the original model does, and accepts the negative 2024 Low-priced residual (*Negative non-labor cost for low-priced centers in 2024*).
- Reweighting (decided 2026-12-07: none). Both years use the NSECE weights as given. The NSECE is off from the CPS in opposite directions: 53.6% of mothers working in 2019 against 57.1%, and 64.3% in 2024 against 59.6%.
- Censored rates (mismatch item 4, decided 2026-11-06). Each censored rate gets the lognormal mean beyond its cut in both years, so the cell keeps its sector.
- Administrative-data centers (decided 2026-11-12). Free admin centers join Unpaid and paying ones join Low and High, each with its own staff count (*Administrative-data centers*). The 2024 staff counts NORC imputed are refit with a random forest (mismatch item 7). Paying programs split between Low and High by a fixed share (mismatch item 5).
- Center staffing comes from the workforce file in both years, as in the original model.

## Files

| Survey | 2019 (ICPSR 37941) | 2024 (ICPSR 39466) | 2024 rows × vars |
|---|---|---|---|
| Household | `37941-0009-Data.tsv` | `39466-0005-Data.tsv` | 6,403 × 6,516 |
| Household calendar | (in household file) | `39466-0004-Data.tsv` | 6,403 × 16,129 (parent calendar hours only, mismatch item 3) |
| Center-based | `37941-0006-Data.tsv` | `39466-0002-Data.tsv` | 7,283 × 342 |
| Home-based | `37941-0007-Data.tsv` | `39466-0003-Data.tsv` | 4,845 × 269 |
| Workforce | `37941-0005-Data.tsv` | `39466-0001-Data.tsv` | 7,511 × 173 |

Restricted-use files (DS0006–0009) are documentation only on Bouchet. Every prefix swaps `9` → `4` (`HH9_`→`HH4_`, `HHC9_`→`HHC4_`, `CB9_`→`CB4_`, `HB9_`→`HB4_`, `WF9_`→`WF4_`). Every stem the code uses exists in 2024 except `HH9_RGENDER`.

## Changes that require code edits

All of these are in `1a` and the `harmonize_nsece_2024_*()` functions.

### Loop sizes
| Loop | 2019 | 2024 | Old code (fixed: regex `[0-9]+`) |
|---|---|---|---|
| Household members (`HHM_AGE_X`, `D1A_WORK_X`, `D3D_*_X`, `PARCH_X_Y` member index) | 1–9 | 1–13 | regex `[1-9]` and `str_sub(-1)` dropped or mis-indexed members 10–13 |
| Providers (`*_X_Y` arrangement vars, `PRIORREL_Y`, `HRS_WEEK_PROVY_X`) | 1–14 | 1–15 | regex `(?:[1-9]\|1[0-4])` dropped provider 15 |
| Children | 1–9 | 1–9 | no change |

### Respondent gender
2019 `HH9_RGENDER`: 1 male, 2 female, 3 DK/Ref, −4 valid skip. 2024 has dummies `HH4_RGENDER_1` (male) and `HH4_RGENDER_2` (female). Other and DK are restricted-use only. Rule: `resp_male = 1 if RGENDER_1==1, 0 if RGENDER_2==1, NA otherwise` (`harmonize_nsece_2024_household()`).

### Child age reference date
`HHC9_AGE_AT_SEP1_18_X` → `HHC4_AGE_AT_SEP1_23_X` (months on Sept 1, 2023). −3 (not born yet) is set to NA.

### Center-based price status
| Code | 2019 `B1_3A_AGERATE_X_R` | 2024 `B1_3A_AGERATE_X_R` |
|---|---|---|
| −8 | No families pay (code labels FREE) | CB admin case |
| −3 | — | Valid skip |
| −1 | — | DK/Ref |
| 1 / 2 | Yes / No rate | Yes / No rate |
| 3 | DK/Ref | — |

2024 crosstab against `CB4_B1_3_FAMPAY`: −3 with FAMPAY 2 → 1,407 (free), −3 with FAMPAY −1 → 103 (missing), −8 → 1,141 admin centers. 2024 FREE rule: `AGERATE == -3 & B1_3_FAMPAY == 2`. Admin cases are set aside before the price step.

### Center-based enrollment and staffing
- `ENRL_*` carries −8 (admin, 1,141) and −1 (DK). `harmonize_nsece_2024_centers()` sets both to 0 before the sum. The 55 centers with no enrollment at any age get a total from a log regression with Duan smearing, split across ages in the shares of responding centers with the same sponsor (`fill_center_enrollment_nonresponse()`).
- `ENRL_FT_X`: −2 doesn't serve age, −4 not enough info (new), −8 admin. A missing full-time share comes from a weighted regression that includes the center's shares at other ages (`fill_center_ft_share()`).
- `STDRATE_WKLY_X`: −9 no rate or families don't pay, −8 admin, −1 not enough info (maps to MISS). The 2019 MISS code −2 no longer exists.
- `F3_*_TC`, `F3_YOUNGMONTHS_R`: −8 admin, −1 DK, as in 2019.
- `F15_CHILD_FUND_HS_IND` / `F16_CHILD_FUND_PK_IND`: new codes −3 valid skip and −5/−6/−7 ("DK but ≥75% / >50% / <50%"). Valid 0/1: 774 HS and 630 PK, against 1,024 and 873 in 2019.

### Home-based helpers
| | 2019 | 2024 |
|---|---|---|
| `H2_NUMHELP` no helpers | −2 (code sets to 0) | −3 valid skip |
| `STAFF_EDUC_PRCNT_4YR` no helpers | −2 | −3 |
| `STAFF_EDUC_PRCNT_4YR` not enough info | — | −5 (new) |

`harmonize_nsece_2024_home()` maps NUMHELP −3 to −2 and −1 to −4, and PRCNT −3 to −2 and −5 to −3. Without it, `n_workers = 1 + (−3)` would be wrong for every no-helper provider. Missing owner and helper hours come from a weighted regression (`fill_hb_hours()`).

### Workforce wage
New codes −3 (not paid, 16) and −5 (not enough info, 34) fall through to `ADMIN`, which `recode_missing_admin_to_na()` sets to NA, so these 50 workers leave the wage averages. No change is needed. −8 (admin-spawned, 1,141) is unchanged.

Definitions (2024 workforce questionnaire, section B, user guide pp. WF-95 to WF-109). 2019 has the same construction:

| Variable | Item | Construction | Leaves out |
|---|---|---|---|
| `WORK_WAGE` | B4_M: pay before taxes and deductions, and its unit. 2024 adds the B4a confirmation | Hourly via B1 hours per week, days open per week, and weeks open per year. Imputed when rate or unit is missing (`WORK_WAGE_IMP`). Top-coded to the median of the top-coded pool above the lowest cutoff of the worker's urbanicity, auspice, and education cells | Benefits, employer payroll tax, extra payments |
| `B12_OTHPAY` (2024) | Other ECE payments in the past 12 months (bonus, special pay, awards, training incentives) | Yes 2,366, no 3,859 (unweighted) | Source not limited to the center |
| `B13_OTHPAY_AMT` (2024) | 12-month total of those payments, $0–$250,000 | Median $1,000, mean $1,948 (unweighted, n 2,083) | Not hourly |
| `B11_WORK_MONTH_ECE` | Months of the last 12 worked at this or another ECE program | Mean 10.2 | Not limited to this center |
| `WORK_HRS_CAT`, `WORK_FT` | B1 usual hours at this program | Six ranges (exact hours restricted). FT is 35+ | |
| `WORK_ROLE` | Role reported by the center respondent | 1 aide or assistant, 2 teacher or lead teacher, 3 other | `1a` keeps 1 and 2 |
| `CHAR_EDUC` | Highest level completed | 1 less than high school, 3 GED, 4 high school, 5 some college, 6 associate, 7 BA, 8 graduate | `1a`: BA = 7, 8 |

The wage pair is the worker-weighted mean of `WORK_WAGE` for roles 1–2 by BA. Open points (2026-11-09):
- The mean is per worker, not per hour, so a part-time aide counts as much as a full-time teacher. Labor cost per child-hour argues for hours weights (worker weight × the staffing FT factor).
- Extra pay can include public workforce money paid to the worker (state wage supplements, retention bonuses). It belongs in worker compensation more clearly than in provider labor cost, and the survey cannot split the two.
- Top-coding lowers the BA mean most.

### Household labor
- `D1A_WORK_X`: DK is 3 in 2019 and −1 in 2024. −3 valid skip and −33 invalid skip are new. The code keeps 1/2.
- `D3D_UNIT_X`: 2019 blanks are −3 / −1 in 2024, mapped to NA. 7 (other) stays excluded.
- `WST_PARCH_HI/LO_X`, `WST_HRS_TOT_*`: −10 (a parent has a missing calendar block) rose from 11 / 1 / 5 child loops (HRS_TOT_PHI / HRS_TOT_PLO / PARCH_HI) in 2019 to 412 / 417 / 363 in 2024. Mismatch item 3 fills these parents' hours.

## Unchanged (verified codes match)
`METH_CASEID`, `METH_WEIGHT`, `HHCOMP_MEMBERS`, `HHCOMP_NUMMOTHER/NUMFATHER`, `REGION` (1–4), `RSPOUSEPARTNER_LOOP` (−1 / −2 / HHM index), `HHC_GENDER` (1/2/−1), `PARCH` (adds −2 not asked, code keeps ==1), `TYPEOFCARE_AGG` (1–8), `CARELOC`, `REGCARE`, `HEADSTART`, `PUBPREK`, `CHILDREN`, `PRIORREL` (2019 code 2 gone), `SUBSIDY`, `WEEKLY_PAYMENT_TC` (0 = free), `HRS_WEEK_PROVY_X`, `HB` `METH_SAMPLE_SOURCE` (1 unlisted / 2 listed), `PRGM_PAID`, `CAREER_EDUC`, `ENRL_TOTAL`, `WF` `WORK_FT`, `WORK_ROLE`, `CHAR_EDUC`, `WORK_WAGE_IMP`, `CB` `WEIGHT_CLSM`.

## Care types

The household classification uses only `TYPEOFCARE_AGG` (1–3 individual, 4 center/HS/pre-K, 5 other organization, 6 K-8, 7 irregular, 8 unknown), `CARELOC`, `PRIORREL`, `REGCARE`, `WEEKLY_PAYMENT_TC`, and `HRS_WEEK_PROV`. All six keep their categories and reserve codes in 2024. Since 2026-12-17 paid and unpaid home-based care are one type, so the model has 7 care types and 13 options with hours.

Primary care of children under 5, child weights, from the `1a` of 2026-10-29, before the Home-Based merge (cutoff $4.75 in 2019 and $6.86 in 2024):

| Primary care | 2019 | 2024 |
|---|---|---|
| High-priced center | 7.01% | 9.03% |
| Low-priced center | 6.56% | 9.22% |
| Unpaid center | 5.64% | 5.45% |
| Paid home-based | 3.31% | 3.02% |
| Other paid | 7.81% | 8.34% |
| Unpaid home-based | 0.38% | 0.44% |
| Other unpaid | 12.08% | 15.32% |
| Parent only | 50.91% | 45.31% |
| No category | 6.31% | 3.87% |

- The supply side splits by age-bin medians (2024: $7.00 / $5.94 / $5.25 for 0–1 / 2–3 / 4–5, 2019: $5.00 / $4.44 / $4.00), while the household side uses one cutoff. This predates 2024.
- K-8 is 0% of under-5s in both years.
- `TYPEOFCARE_AGG` = 8 rose from 0.5% to 2.2% of regular arrangements and lands in Other. Type 5 fell from 8.7% to 5.5%.
- Thin 2024 cells (before the merge): unpaid home-based PT n=10, FT n=24, paid home-based PT n=26. The 2024 sample has 35% fewer children.

### 2019 care-type recode (C17)

A new 2024 item (C17) let NORC code some arrangements as center care (type 4) or K-8 (type 6) that 2019 would have coded as type 5. 2019 has no C17. OPRE raises its 2019 center-use estimates by 7.2% under age 3 and 8.7% at 3 to 5 (2024 household book of tables, Appendix B).

Rule (2026-12-01, `recode_2019_center_coding()`, `calibrate_logit()`, and `priority_total_draw()` in `1a`):
- Factors. 13 of the 103 arrangements C17 moved are Head Start or public pre-K, which 2019 already codes as center care (361 arrangements, 1.06 million children weighted). In 2024 the C17 moves raise center use by 1.075 under 3 and 1.087 at 3 to 5, and by 1.060 and 1.082 without the Head Start and pre-K moves. The recode scales OPRE's increases by that share, to 1.058 and 1.082.
- Target. 2024 children with a C17-moved arrangement, without Head Start and pre-K (114 children, 507,000 weighted): shares at 10–19, 20–34, and 35+ weekly hours, the paid share, the share with income at or above $147,857 (2024 dollars), and mean log income. 2019 incomes use CPI-U (313.689 / 255.657).
- Draw. Eligible children have a regular type-5 arrangement and no regular type-4 arrangement. Logit calibration gives each a chance of being moved, so the expected moved weight hits the factor and the moved children match the target. Children are taken in order of −log(u) / chance until the drawn weight reaches the factor, and their regular type-5 arrangements become type 4. Seed 76, global random state unchanged.
- Results (500 draws). The moved children's median income is $132,806, against $147,857 in 2024. The under-3 factor runs from 1.054 to 1.061. The 2024 target is worth about 45 independent children (standard error about 7 points on its shares, 90% band of $118,868 to $154,286 on its median income).

## Stanford Childcare Model

Brown, Gibbs, Mahoney, and Ninan (October 2026) estimate their model on the 2024 NSECE. Our model uses their employer-cost multipliers by default in both years (`STANFORD_WAGE_MULTIPLIERS`, `--no-stanford-multipliers`): 1.25 times the wage at centers, 1.1 for home-based helpers, and 0.8 for home-based owners. They enter cost only, as in their price equation, while staffing, labor demand, and the payroll subsidy stay in worker-hours and wages (README, Equilibrium). In the 1% test on the November 18 code, base-year prices did not change, parental employment changes moved 0.07 points or less, and budget effects 0.7% or less. Their model also excludes informal arrangements with DK cost and keeps $0 as a real price, as ours does.

## Base year → 2024: ACS

The model pairs the 2024 NSECE with the 2024 ACS. `NSECE_ACS_YEAR_PAIRS` maps 2024 to 2024, so the dollar factors are 1 (`get_nsece_dollar_conversion.R` stays for reuse). The person file is `raw_data/ACS/v1/2024/ipums_usa.csv` on Bouchet (IPUMS extract 36, `us2024a`, 3,422,888 person records), key `ACS-2024` in `config/default_paths.yaml`. `1b` reads `ACS-<year>` when that key exists, else `ACS`.
- The 2024 IPUMS ACS has every person variable `1b` uses except `TAXID`, `ADJGINC`, and the SPM variables (`SPMFAMUNIT`, `SPMTHRESH`, `SPMTOTRES`, `SPMCHXPNS`, `SPMWKXPNS`, `SPMCAPXPNS`).
- Tax units and AGI come from the Affordability-Index crosswalk in both years (Open item 3). `1b` stops if the crosswalk is missing.
- `1b` skips the SPM poverty output when the SPM variables are absent. Census has no 2024 ACS SPM research file as of 2026-10-27 ([Census ACS SPM research files](https://www.census.gov/data/datasets/time-series/demo/supplemental-poverty-measure/acs-research-files.html), [IPUMS forum](https://forum.ipums.org/t/spm-variables-in-2024-acs/6898)).

## Decisions and findings

### ACS employment: armed forces at work

Decided 2026-11-09. `1b` counts a parent as working if at work in the reference week, civilian or armed forces (`EMPSTATD` 10 or 14). `main` counts 14 as not working. Armed forces at work are 1.0% of parents of children under 5 (weighted). Counting them raises the share at work from 74.5% to 75.5% in 2019 and from 75.7% to 76.8% in 2024. D1a tells respondents to include military work. Parents with a job but not at work (12, 2.2%–2.3%, and 15, under 0.01%) stay not working, as in D1a, which counts only paid work last week (1.6% of NSECE parents in 2019 and 0.8% in 2024 have a job but did no paid work last week). Check `11_acs_mother_at_work.R` still uses `EMPSTATD == 10`.

### Don't-know cost → missing, for every care type except Home-Based

`is_paid` is `paid_calc == 1`, so a don't-know cost (−1, status MISS, price NA) stays NA. The arrangement gets no category, and the child is classified by its other arrangements or is NA. On `main`, NA becomes "unpaid". Home-Based is the exception (decision D7, 2026-12-17): a home-based arrangement with DK cost stays Home-Based (about 21 to 22 arrangements per year, about 0.1 million children weighted, about 10% of home-based arrangements) but stays out of the Home-Based price and the price wedge forest.

Effect, measured 2026-10-28 before the merge (children under 5, child weights): no category rises from 4.03% to 6.31% in 2019 and from 1.18% to 3.87% in 2024. Unpaid Center-Based falls from 7.10% to 5.64% and from 6.78% to 5.45%. Children with no category leave the care forest's training data. Regular center arrangements, children under 5:

| | 2019 DK | 2019 free | 2019 paid | 2024 DK | 2024 free | 2024 paid |
|---|---|---|---|---|---|---|
| n (weighted) | 83 (0.30M) | 399 (1.17M) | 664 (2.73M) | 56 (0.25M) | 296 (1.10M) | 616 (3.46M) |
| Head Start or public pre-K | 7% | 56% | 12% | 1% | 32% | 7% |
| Median HH income | $62.5k | $42k | $100k | $103k | $48k | $150k |
| Subsidy item also DK | 50% | 1% | 0% | 37% | 0% | 1% |

The DK group has higher income and little public pre-K, unlike the free group, so "unpaid" is the wrong label.

### Low/high center price cutoff

`get_center_price_cut()` sets the cutoff to each year's weighted median of paid regular center care for children under 5, after all processing: $4.98 in 2019 and $6.86 in 2024. `main` types in $4.75 for 2019 (Borowsky et al. 2022, NBER w30140). `05_price_cutoff.py` reproduces $4.73 on 2019.

### Posted-rate codes

`1a` sets any negative posted rate to MISS, so a −9 cannot read as −$0.23 per hour. `06_supply_checks.py` finds no such center in either year, so the guard changes no result.

### Home-based labor totals

Home-based enrollment and workers use the provider weight `hb_weight` in both years. `main` reads it but never multiplies by it, which put home-based care under 1% of `L_0`, against 7–16% weighted. Staff are FTEs (hours / 40). On the 2019 file (3,855 listed providers), weighting raises total enrollment from 32,097 to 710,414. Staff per child moves from 0.160 to 0.163 without a BA and from 0.0381 to 0.0334 with a BA.

### Care-choice forest

Superseded (Dec 2026): the care forests are replaced by the NSECE-trained care-choice chain (README, *ECEC Enrollment Imputation*), chosen by household-grouped cross-validation. The chain keeps this branch's rules for its training records: the caregiver rule (same-sex couples by hours), caregiver-first parent ages, the per-survey part-time line (now also for partners), and mid-rank income percentiles. Caregiver units take the no-parent care distribution, as before. The text below described the forests at the time.

`1b` trained each care forest on 50,000 records drawn with replacement in proportion to the child weight, with the published settings: 500 trees, every feature tried at each split, and a minimum node size of 10 (*Forest settings*). The caregiver-first parent ages and the caregiver rule for NSECE training records align the training records with the ACS records.

### Administrative-data centers

Rule (decided 2026-10-27, extended to paying centers 2026-11-12), both years:
1. `1a` sets the admin centers aside before the price medians, the classroom file, and the workforce ratios. They have no data for those.
2. Free admin centers (rate flag −8) go to Unpaid. Paying ones (a posted-rate flag, or family pay = 1) go to Low and High. DK-payment centers stay out of every sector, as interviewed ones do.
3. FTE enrollment under 6: in 2019 from enrollment and full-time share by age. In 2024 from total enrollment under 6 and a full-time share from a forest fit on interviewed centers (`predict_admin_ft_share()`) on offering (`CB9_ADMIN_FULLTIME_CARE`, `CB9_ADMIN_PARTTIME_CARE`), log enrollment, and funding and location items.
4. Staff per FTE child from `CB9_STAFF_TYPE_TOTAL_NUM`, with the 2024 imputed counts refit (mismatch item 7). Centers without a valid count take their payment group's average.
5. Headcount converts to FTE and splits by BA with the shares of interviewed public-school centers of the same payment status (free: 68.5% BA in 2019, 69.6% in 2024, paying: 47.4% and 51.9%).
6. Free centers' staff and FTE enrollment join Unpaid. Paying centers' join Low and High by the FTE shares of interviewed paying public-school programs (71.9% Low in 2024, 85.1% in 2019), because the 2024 file withholds their price (mismatch item 5). They add enrollment and staff, not price.

This changes 2019 results. Children in admin programs still enter the household side through their parents' reports. On `main`, free admin centers sit in Unpaid enrollment with no staff, which gives Unpaid 0.0517 (no BA) and 0.0565 (BA) staff per FTE child in 2019.

Facts:
- Admin centers (`CB9_METH_DATA_SOURCE = 2`) are public-school programs built from administrative records: 483 in 2019 and 1,141 in 2024. Their workforce records have no wage or education, and they have no classroom data. The center file carries a staff count for most of them.
- 2019 gives enrollment by age. 2024 gives total enrollment under 6 and full-time or part-time.
- NORC's guides say the interviewed centers alone are not a valid population (2024 center user's guide, PDF p. 11, cited in `docs/nsece_2024/survey_design_changes.md`).

Admin centers by family-pay item, weighted enrollment under 6:

| | Families pay | No family pays | Don't know |
|---|---|---|---|
| 2019 | 13 centers, 12,700 | 469 centers, 166,215 | 1 center, 43 |
| 2024 | 179 centers, 134,898 | 930 centers, 337,032 | 32 centers, 5,164 |

Staff counts (`08_admin_staffing.py`, staff per FTE child under 6, center weights, "used" is unweighted records):

| Group | 2019 used | 2019 | 2024 used | 2024 |
|---|---|---|---|---|
| Admin, total staff count | 412 | 0.113 | 1,141 | 0.120 |
| Admin, 0 to 5 classroom staff FTE | 178 | 0.137 | 0 | none |
| Interviewed public-school, 0 to 5 classroom staff FTE | 685 | 0.202 | 550 | 0.200 |
| Interviewed not public-school, no family pays | 708 | 0.169 | 772 | 0.230 |
| Interviewed, families pay | 3,662 | 0.202 | 3,506 | 0.215 |

- For the 178 2019 records with all four director staff items, the total count equals the 0 to 5 classroom staff (ratio 0.999). 2024 admin records have none of those items.
- The admin total is a headcount, so an upper bound on FTE. Admin centers staff at about 55% to 80% of the interviewed rate.

Admin centers add 13,340 FTE staff in 2019 (Unpaid 12,842, Low 424, High 74) and 43,479 in 2024 (Unpaid 31,133, Low 8,876, High 3,470).

### Negative non-labor cost for low-priced centers in 2024

Decided 2026-11-16 (`docs/nsece_2024/decisions.md` decision 7): one wage pair for all centers, and the negative residual stays. Wage differences between sectors pass through to prices one for one.

The 2024 Low-priced residual is −$0.45 per child-hour, because labor cost uses the all-center pair ($16.80 no BA, $24.22 BA) while Low-priced centers pay $14.25 and $20.40. At their own pair it is +$0.27. In 2019 it is +$0.18 at the all-center pair and +$0.61 at its own. It is the only negative residual. The workforce survey has no home-based wages, so Home-Based uses the same pair. With a negative residual, Low-priced labor cost exceeds its price (111%), so a 10% wage change moves that price 11% (`3c_run_scenario.R`: `P_supply − c(Qd) = delta_0 × cpi_factor`).

Sector wage cells (teachers and assistants, admin centers dropped, unweighted workers, weighted mean hourly wages):

| | 2019 no BA | 2019 BA | 2024 no BA | 2024 BA |
|---|---|---|---|---|
| Unpaid | 418, $13.82 | 390, $26.23 | 642, $20.73 | 544, $30.37 |
| Low | 892, $10.35 | 280, $14.91 | 1,279, $14.25 | 418, $20.40 |
| High | 894, $12.90 | 365, $15.47 | 1,314, $17.62 | 639, $22.06 |

About 1,000 workers a year have a wage but no sector. They enter the all-center wage.

### Calendar cases coded −10

Without a fill, parents with a −10 calendar block count as not working, which understates 2024 parent employment by about 3.5 to 5 points. Mismatch item 3 fills them. 73% of 2024 households did the calendar, against 94% in 2019, and from June 2024 most got a typical-week question, which alone lowers parent-only care by about 3.4 points. The 2024 NSECE puts 64.3% of young children with a working mother, against 59.6% in the March 2024 CPS and 62.9% in the 2024 ACS (check `11`). `impute_usual_week_hours()` puts calendar and typical-week households on the same week. See `docs/nsece_2024/calendar_and_work_hours.md` and `employment_and_reweighting.md`.

### Other findings

- Respondent's partner (2026-12-18, Harris Eppsteiner's review). The respondent's co-resident spouse or partner (`RSPOUSEPARTNER_LOOP`) becomes a child's second parent when the respondent is the child's only flagged parent (`PARCH`) (`add_resp_partner()`). The ACS family links attach a parent's spouse or partner, and the NSECE flags only a child's own parents. Children under 5, child-weighted: 8.4% in 2019 (541 households) and 4.4% in 2024 (185 households). The single-parent share falls from 29.4% to 21.1% (2019) and from 25.7% to 21.3% (2024). An added partner takes the sex opposite the respondent's and stays out of the parent-sex forest's training couples. Added partners have no per-child calendar record, so the missing-hours fill gives them hours. 147 (2019) and 36 (2024) did not answer D1a. These take their own 2024 adult calendar where one exists, and the rest get work status from the work-status fill. `HHMPROV` is a 0/1 flag, not a member number, so the file cannot show whether the partner is the child's provider. The price wedge forest uses the number of parents, so its inputs change too.
- Same-sex couples (2026-12-18, Harris Eppsteiner's feature audit). The sex rule made same-sex couples for 1.8% of 2024 two-parent children under 5, against 0.8% in the 2024 ACS. A mother respondent in a household with no fathers got a second mother even where `NUMMOTHER = 1`, and `MOMSCH = 9` made the second parent a father even where `NUMFATHER = 1`. The second parent now takes the other sex when the household count of that sex is 1. A count of 2 or more keeps the pair, because the counts cover any child in the household: they can rule a same-sex pair out but not confirm one. After the check, same-sex couples are 1.24% (2019) and 1.11% (2024) of two-parent children under 5. Almost all remaining pairs are in households that count two mothers and no father, or the reverse. Most are within 10 years of age of each other, the grandparent flag is no more common than for opposite-sex couples, and no pair is one member counted twice. Flipping every pair 15 or more years apart would give 1.15% and 0.95%. The public file cannot tell the rest apart, so they stay.
- John Ricco's option studies in `docs/nsece_2024/` record his study runs ($5.76 cutoff, 2023 ACS). Each opens with a status note that points here.

### Mismatches between the two years

Measured 2026-10-28 on `7b12f29` (`09_definition_checks.py`, and `1a` per variant). "Cells" are center-age cells with enrollment, unweighted.

1. Don't-know payment counted as free in 2019 supply, but not in 2024.
   - In 2019, NORC sets the rate flag to −8 ("No families pay") for every age of a center with `B1_3_FAMPAY` 2 (none pay) or 3 (DK). In 2024, `harmonize_nsece_2024_centers()` sets free status from FAMPAY = 2 only.
   - Fix (2026-10-28): in 2019, −8 cells of FAMPAY = 3 centers (66 centers) are a missing price. Since 2026-12-18 the fix runs before the admin centers are set aside, so it covers them too.
   - The rules agree on 99.3% of 2019 interviewed FTE enrollment. The rest is 142 cells and 43,688 weighted FTE children, 3.0% of interviewed Unpaid FTE enrollment.
   - The 66 DK centers look like paying centers (`10_fix_evidence.py` section E, unweighted): 76.8% report tuition revenue (93.3% of paying, 9.4% of free), 26.0% are for profit (46.1% and 6.5%), 13.9% are public schools (10.7% and 49.6%). The 2024 DK centers (103) are alike: 70.3% report tuition, 48.4% for profit.
   - Against `main`: 2019 Unpaid staff per FTE child-hour goes from 0.0550 to 0.0544 (no BA) and 0.0611 to 0.0624 (BA). `L_0` falls 0.4% and 0.2%.
2. Posted rates above $50 per hour.
   - Fix (2026-10-28): weekly rates above $2,000 are missing in both years (own code −20, so 2019 −2 means only NORC's censoring).
   - Cells above $2,000 a week: 38 in 2019 (largest $146,000) and 8 in 2024. All 38 are paying centers. Most read as a month or a year entered as a week (`10_fix_evidence.py` section F). The public file has no raw amount or unit, so they cannot be converted back.
   - Against `main`, the 2019 High residual falls from $4.72 to $3.32 per child-hour. The 2024 High residual falls from $4.60 to $4.56. Low residuals move less than $0.01, `L_0` 0.3% or less.
3. 2024 parent work hours missing for calendar code −10.
   - Rule (both years): zero calendar hours with D1a yes → forest. No hours record: D1a no → 0, D1a yes → own calendar hours where positive (2024 calendar households, `parent_calendar_hours()`), else forest. No D1a answer: own calendar hours where present, else work status from the work-status fill (logistic regression, seed base + 1214), and parents drawn as working get forest hours.
   - The forest (`fill_forest_predict()`, seed base + 1210) is a weighted regression forest fit on working parents with hours, on care hours, income quintile, earner rank, wage band, log pay, log income, parent age, child age, sex, parent count, poverty ratio, region, and urban density.
   - 2024 adult calendar (`39466-0004`, 15-minute blocks coded 1 work, 2 school, 3 training, 4 missing): blocks × 0.25 reproduce NORC's hours for all 3,857 complete calendars. A missing block takes the parent's own work share at the same time of day on other days.
   - Parents with positive calendar hours who say they did not work are set to zero (328 in 2019, 271 in 2024), because the calendar also counts school, training, and commuting.
   - Monthly pay converts to hourly at 2080/12 hours a month.
   - Without a fill, 58.85% of 2024 children under 5 have a working mother. 263 of 5,598 parents of children under 5 (4.7%, unweighted) have no hours record.
4. 2019 deletes the censored rates, 2024 keeps them at the cap.
   - Each reported time unit is censored at the 5th and 95th percentiles of weekly rates in that unit, by age. 2019 deletes them (code −2): 9.0% to 9.5% of positive rates per age. 2024 sets each to its unit's cap, unflagged (center user's guide p. CB-508). The four largest 2024 caps per age (weekly and monthly) hold 9.2% to 10.3% of positive rates. Age 3: $130 (115 rates) and $390 (106) per week, $69.04 (63) and $540.82 (62).
   - Rule (Anna, 2026-11-06, `fill_censored_rates()`): uncensored rates (positive, $2,000 a week or less) fit a lognormal (quantile-fit R² 0.983 to 0.992 by age, 0.91 to 0.95 for a normal).
     - 2024: a censored (Tobit) lognormal fit on the known caps. Each censored rate gets the mean beyond its cap: $2.10 to $2.99 per hour below the low cap, $14.48 to $17.29 above the high cap.
     - 2019: a quantile fit of the body puts the censored share in the two tails (low 7.3% to 8.5%, high 3.0% to 3.7%, against 2024's 6.6% to 8.5% and 2.7% to 4.0%). Rates 4 or more standard deviations above the age mean (28 to 39 per age, $675 to $1,850 a week) stay in the data but out of the fit. Fit sigma 0.42 to 0.51 (2024: 0.49 to 0.53).
     - Each 2019 censored rate's side comes from a logit fit on the 1,268 censored 2024 rates (center traits, region, urban density, age group, the center's rates at other ages). In 5-fold cross-validation it gets the side right for 88% of rates, against 70% for always low. Filled values: $1.46 to $2.24 per hour (low), $11.43 to $12.84 (high).
     - Every low-tail mean is below its age-bin median and every high-tail mean above it.
   - Effect (2026-11-06, admin centers dropped):

     | | 2019 before → filled | 2024 before → filled |
     |---|---|---|
     | Low residual ($ per child-hour) | 0.47 → 0.17 | −0.47 → −0.56 |
     | High residual | 3.32 → 3.68 | 4.56 → 4.83 |
     | Low no-BA / BA staff per FTE child-hour | 0.1786 / 0.0350 → 0.1784 / 0.0375 | unchanged |
     | High no-BA / BA | 0.1559 / 0.0758 → 0.1518 / 0.0760 | unchanged |
     | `L_0` no BA / BA, billion staff-hours | 1.481 / 0.588 → 1.600 / 0.642 (+8.0% / +9.1%) | unchanged |

   - Enrolled cells with no price (Anna, 2026-12-08, `fill_unpriced_center_cells()`): an interviewed cell with children and no price (not free) splits between Low and High by the FTE-weighted Low share of the center's other priced cells, else by a weighted forest (age bin, log children, family pay, public school, for profit, auspice, chain). Its price stays missing, and its FTE children and staff join the sectors. `main` leaves these cells out (15.0% of enrolled children in 2019, 12.7% in 2024).
5. Admin centers where families pay were outside every sector.
   - Rule (2026-11-12): they join Low and High by the fixed Low share of interviewed paying public-school programs (*Administrative-data centers*, step 6). The holdout test of 2026-11-19 and the fill test keep it.
   - 2024: 179 centers, 114,999 weighted FTE children (3.0% of interviewed Low plus High), plus 32 DK centers with 3,366. 2019: 13 centers, 6,762 (0.2%).
   - 2019 admin centers with a posted rate are 86.2% Low (6,413 FTE, mean $3.66 per child-hour). Paying public-school programs are 77.9% Low in 2019 ($6.40 mean, 193,793 FTE) and 72.1% in 2024 ($4.79, 138,960 FTE) (`10_fix_evidence.py` section G).
   - Staffing: 0.1165 staff per FTE child in 2024 (all 179 valid), against 0.1079 for free admin centers, 0.2594 for interviewed Low, and 0.2311 for High. 2019's 13 centers (9 with a count) take the free admin rate, 0.0991.
6. Free status is center-wide in both years. No fix needed.
7. NORC imputed most 2024 admin staff counts.
   - Rule (Anna, 2026-11-17, settings 2026-12-09): `1a` replaces each count with `CB9_ADMIN_STAFF_IMP = 1` by a random forest (`ranger`, 500 trees, half the predictors per split, minimum node size 5, center weights, seed 1117) of log(staff per child 0 to 5) on log enrollment 0 to 5, four funding items, community poverty density, and urban density, fit on centers with reported counts, with out-of-bag smearing. Region is left out: 18 of 518 reported counts are in the Northeast, against 178 of 623 imputed. 2019 counts are used as reported (no imputation flag, and the 2019 guide, section 4.2, describes none).
   - NORC imputed 578 of the 930 free 2024 admin centers (623 of 1,141) as total enrollment 0–5 times the district ratio, or 0.11 where no district center reported (center user's guide p. CB-156). 92.0% of imputed counts are not whole numbers, and 75.6% sit at exactly 0.110 (`10_fix_evidence.py` section J).
   - Reported staff per FTE child falls with size, from 0.186 in the smallest quarter to 0.088 in the largest. NORC's imputed counts are nearly flat (0.138 to 0.112), so in the largest quarter (234 of 578 imputed centers) NORC is 28% high. Every imputed center lies inside the reported size range (0.8 to 192.5 FTE children).
   - The refit total is 9.2% below NORC's.
   - Admin centers serve only children 3 to 5. In every size band they report 0.08–0.20 staff per FTE child, 36%–84% of the 0.18–0.45 classroom headcount at interviewed public-school centers that serve only 3 to 5 (2026-11-09). The data cannot tell whether admin programs staff more leanly or their counts leave out staff.

### Fill rule

Every fill follows the fill-test rule of 2026-12-17 (fill-tests skill, which tightens Affordability-Index rule D180). Scripts are in `src/fill_tests/`: `fill_test_scoring.R` is the scorer, `fill_test_lib.R` holds folds and fitters, and `t_<fill>.R` is one test.

1. Each fill compares its current rule with 4 to 6 alternatives, simplest first.
2. Scores are out of sample: 5 folds repeated 3 times, seed 76, whole households, centers, or providers per fold. Aggregates are recomputed without the held-out records. Unpublished forest settings are tuned inside the training folds (minimum node size 5, 10, or 25, by 3 inner folds).
3. Every method is scored on the same eligible rows. A method that leaves one empty cannot win.
4. Intervals come from one paired cluster bootstrap (seed 20261203), with at least 25 draws in each adjusted tail.
5. An alternative replaces the current rule only if (a) the upper bound of its loss minus 0.95 times the current loss is below 0, or (b) the current rule's bias interval excludes 0, the alternative's squared bias is lower, and its loss is at most 2% higher. Bounds are one-sided at 1 − 0.05/(2k), with k alternatives. Among qualifiers, the simplest wins unless the data rank it below the leader. Noisy or inconclusive evidence keeps the current rule.
6. Where filled values feed a total, each fold reports the total's error (`agg_mean_abs_rel`, `agg_mean_rel_bias`). No decision rests on it.
7. A sensitivity check reweights held-out records to resemble the records filled, and reports overlap and effective sample size.
8. Each fill keeps one rule.
9. No input is built from the target (2026-12-20, after Harris Eppsteiner found that the `1b` hours-and-weeks forest read the caregiver's wage and household income, both products of hours × weeks). Each test names any input that a ratio, product, total, rank, or agency-built variable ties to the target, checks that recipients get the input the same way donors do, and scores the fill without it.

Plan (written before scores, 2026-12-17). The current rule is in bold. Loss is mean absolute error unless stated.

| Fill | Masked truth | Loss and weight | Alternatives, simplest first |
|---|---|---|---|
| Parent work hours, missing | Reported hours of parents who worked | Hours, household weight, and the share at the work line (26 / 28 hours) reweighted to recipients, which decides | Weighted mean, sex × pay-band cell mean, weighted regression, forest mean, tuned forest, average of regression and forest, **PMM on forest** (since 2026-12-20, was forest mean), forest with earner rank (leak check) |
| Parent sex, unknown | Parent 1's sex in couples with the respondent | Error rate, household weight | Fewer-hours parent is the mother, younger parent is the mother, logistic regression, **forest**, tuned forest, majority of hours rule, age rule, and logistic regression |
| Parent work status, no D1a and no calendar (2026-12-18) | D1a of non-respondent parents who answered it | Squared error on the probability, household weight, work-share total check, reweighted to the parents filled | **None (hours missing, read as 0)**, weighted mean, sex × other parent's D1a cell mean, weighted logistic regression, forest, tuned forest, average of cell mean and forest. No section D or calendar inputs, which the filled parents lack |
| Home-based owner hours | Reported owner hours, listed providers | Hours, provider weight, total check | Weighted mean, regression on 5 core items, **regression on 26 items**, tuned forest, average of regression and forest |
| Home-based helper hours | Reported helper hours | Hours, provider weight × helpers, total check | Same as owner hours, plus the owner's hours |
| Center full-time share (2024) | Known share at one age, and whole center masked | Percentage points, center weight × enrollment | Enrollment-weighted mean, center's other ages else mean, regression without other ages, **regression with other ages**, tuned forest, average |
| Enrolled cells with no price | Sector of priced paying cells, one cell and whole center masked | Squared error, center weight × FTE, Low-total check | Weighted Low share, Low share by age bin, other cells else age bin, **other cells else forest**, logistic regression, tuned forest |
| 2024 enrollment, whole center | Total children 0–5 | Children, center weight, total check | Weighted mean, median, auspice cell mean, log regression without smearing, **log regression with Duan smearing**, tuned forest |
| 2024 enrollment age split | Age shares of responding centers | Share points, center weight | Overall mean shares, **auspice mean shares**, tuned forest by age |
| Admin full-time share (2024) | Child-weighted full-time share of interviewed centers | Share, center weight × children | Weighted mean, offering rule 1 / 0 / 0.5, offering cell means, weighted regression, **forest**, average |
| Admin Low/High split | Low share of interviewed paying public-school centers | Squared error, center weight × FTE | All paying centers' share, **paying public-school share**, logistic regression, tuned forest |
| Admin staff counts (2024) | Staff per child of admin centers with reported counts | Log staff per child, center weight, total check, reweighted to NORC-imputed centers | Weighted mean ratio, log-size regression, weighted regression on all items, **forest (500 trees, half the items, node 5)**, average |
| Admin staff BA share | Each interviewed public-school center's BA share | Squared error, center's weighted FTE workers, latent squared error as a check (changed 2026-12-18 from absolute error on each worker's 0/1 flag) | All interviewed centers, **public-school centers with the same payment status**, size-band cells, weighted regression |
| Usual-week hours, 0-hour regular arrangements | Reported hours of regular arrangements | Hours, child weight, checks of the 20+ hours share (also reweighted to recipients' care types) and the hourly price | Type cell mean, type donor draw, weighted regression, forest mean, **PMM on forest**, average, PMM with weekly cost and payment status (leak check, the inputs until 2026-12-20) |
| Censored posted rates | Uncensored rates censored by the real pattern | Log price, center weight | Cap value, **lognormal tail mean**, empirical tail of the body, gamma tail |
| 2019 censored-rate side | Side of 2024 censored cells | Error rate, center weight | Always low, **logistic regression**, tuned forest |
| 2019 C17 recode | 2024 C17-moved children among eligible children | Squared error, child weight, moved-share check | Hours × payment cells, **calibrated logit**, plain logit, tuned forest |
| Care mix, children with no parent | Care type and hours group | Share error, child weight | Pooled shares, shares by age, **shares by caregiver work**, shares by caregiver work and age |
| ACS caregiver, children with no parent | Grandparent who reports being caregiver (GCRESPON) | Error rate, person weight | **Householder**, cell average, logistic regression, tuned forest |
| Hours and weeks in choices not made (`1b`) | Hours and weeks of units observed in each work state | Hours, weeks, person weight, reweighted to units not in that state | State weighted mean, sex × youngest-child cell mean, **weighted regression**, forest (1,000 trees; 4, 8 or all items; node 5 or 25), average. Since 2026-12-19 every method leaves out the caregiver's own wage and uses household income minus own earnings |

Fills with no true value keep their simple rule: the price wedge for units with no child age (1.0, Harris Eppsteiner's area), caregiver units' own work held at the observed choice, John Iselin's reference-period scalars, the Tax-Data lookup for donors missing from his pool (exact), and the 2019 FAMPAY = 3 free flag (a definition). Other fills not in the plan: weekly rates over $2,000 stay missing, the NSECE caregiver picker is the respondent, and an income percentile for tied incomes is the middle of the tie's span. Wages for non-working parents (Heckman with noise) stay open: a holdout of working parents cannot test selection.

### Fill methods

Results (2026-12-17, Bouchet scratch `20261217-filltest/results/`, one CSV per test). Values are 2019 / 2024. Scored units are unweighted counts of bootstrap clusters. The best alternative's change is selected, so it is optimistic. A negative change is a cut in loss.

| Fill | Current rule | Scored units | Current loss | Best alternative, change | Result |
|---|---|---|---|---|---|
| Parent work hours, missing | Forest mean | 6,342 / 5,125 households | MAE 9.8 / 10.2 hours | Average of regression and forest, −0.6% / −1.2% | Kept on 2026-12-17. Changed to PMM on 2026-12-20 (leak review below) |
| Parent sex, unknown | Forest | 4,640 / 4,065 households | Error rate 0.166 / 0.178 | Tuned forest, −1.1% / −0.9% | Kept |
| Parent work status, no D1a and no calendar (2026-12-18) | None (read as 0) | 5,770 / 4,711 households | Squared error 0.831 / 0.844 | Logistic regression, −86% / −86% (0.118 / 0.115) | Changed to logistic regression. The forest scores about the same (0.117 / 0.116) and is listed later |
| Usual-week hours, 0-hour regular arrangements | PMM on a forest | 310 / 1,296 households | MAE 12.7 / 11.9 hours | Forest mean, −28% / −26% | Kept: fails the 20+ hours share check. Weekly cost and payment status dropped as inputs on 2026-12-20 (leak review below) |
| Home-based owner hours | Regression on 26 items | 3,767 / 3,368 providers | MAE 7.6 / 7.4 hours | Tuned forest −5.9% / average −2.1% | Kept |
| Home-based helper hours | Regression on 26 items | 1,575 / 1,633 providers | MAE 9.0 / 9.9 hours | Average, −4.1% / −0.4% | Kept |
| Center full-time share (2024) | Regression with other ages | 5,987 centers | MAE 9.6 points (one age), 23.5 (whole center) | Other ages −12% (one age only), regression without other ages −7.7% (whole center only) | Kept: no alternative qualifies in both designs |
| Enrolled cells with no price | Other cells, else forest | 4,106 / 4,004 centers | MSE 0.073 / 0.085 (one cell), 0.182 / 0.189 (whole center) | Other cells else age bin, +6.1% / +3.1% | Kept |
| 2024 enrollment, whole center | Log regression, Duan smearing | 6,087 centers | MAE 33.5 children | Without smearing, −4.7% | Kept |
| 2024 enrollment age split | Auspice mean shares | 5,891 centers | MAE 10.2 points | Tuned forest, −6.2% | Kept |
| Admin full-time share (2024) | Forest | 5,987 centers | MAE 0.188 | Average, −0.8% | Kept |
| Admin Low/High split | Paying public-school share | 138 / 108 centers | MSE 0.126 / 0.245 | Tuned forest, +8.6% / −5.4% | Kept |
| Admin staff counts (2024) | Forest | 518 centers | MAE 0.418 log points | Average of forest and regression, −0.7% | Kept |
| Admin staff BA share | Public-school centers, same payment status | 442 / 364 centers | MSE 0.243 / 0.163 (latent 0.233 / 0.091) | Weighted regression, −17% / −13% (latent −17% / −23%) | Kept |
| Censored posted rates | Lognormal tail mean | 610 / 652 centers | MAE 0.323 / 0.217 log points | Gamma tail, −6.1% / +5.8% | Kept: gamma qualifies in 2019 only |
| 2019 censored-rate side, on 2024 cells | Logistic regression | 569 centers | Error rate 0.118 | Tuned forest, −3.0% | Kept |
| 2019 C17 recode, on 2024 | Calibrated logit | 255 households | MSE 0.276 | Tuned forest, −6.3% | Kept |
| Care mix, children with no parent | Shares by caregiver work | 198 / 65 households | MSE 0.055 / 0.080 | Pooled shares, +1.3% / −2.7% | Kept |
| ACS caregiver, children with no parent | Householder | 5,389 / 4,412 households | Wrong pick 7.1% / 9.9% | Logistic regression −2.7% (2019), tuned forest −11% (2024) | Kept: winner differs by year, sensitivity check picks other rules |
| Hours and weeks in choices not made (`1b`, rerun 2026-12-19 without the leaking inputs) | Forest by state (all items) | 42,926 / 41,116 (part-time), 130,754 / 133,994 (full-time) households | Part-time 6.8 / 6.9 hours, 11.6 / 11.1 weeks. Full-time 4.3 / 4.0 hours, 4.1 / 3.7 weeks | Weighted regression: part-time −1.8% / −1.8% hours, −4.5% / −3.8% weeks; full-time −3.9% / −4.6% hours, −10.7% / −10.5% weeks | Changed to weighted regression: it wins all eight tests |

"Kept" with no reason means no alternative qualifies.

Leak review (2026-12-20, Bouchet scratch `20261220-leak/results/`, 3 × 5 folds, seed 76; combined `1a` reruns of both fixes in `20261220-leak/compare/`). Rule 9 found two inputs built from their targets. Both are confirmed from the NSECE codebooks.

- Parent work hours. Earner rank came from the household calendar's HI / LO parent slot, which the 2024 household user's guide defines as the parent with more hours of work-related activities. In every child loop with both parents' calendar hours, the HI parent has at least the LO parent's hours. Alone, it explains as much of hours as the other 13 inputs together (weighted R² 0.136 / 0.093 against 0.114 / 0.091). Recipients get it from a 0-hour calendar record or from a sex rule, so they do not carry the donors' meaning. Without it, the forest mean's MAE rises from 9.8 / 10.2 to 10.4 / 10.6 hours. The forest mean also puts nearly every held-out parent above the work line (26 / 28 hours): reweighted to recipients, its share error is +0.100 / +0.142 at the line (+0.109 / +0.075 at 35 hours), and every man lands above the line. PMM on the same forest holds the share within 0.01 at both lines, in both sexes (women +0.012 / +0.008 at the line). Its MAE is higher, 15.4 / 15.8 hours, because each parent takes one donor's hours. The model reads filled hours through the work line (the primary caregiver's employment choice and `cg_works`) and through the care forests, so the share decides. The fill is PMM without earner rank. The `t_parent_hours.R` test keeps the forest with earner rank as a leak check.
- Usual-week care hours. Weekly cost is `HH9_WEEKLY_PAYMENT_TC`, which NORC builds from the rate and the calendar hours (2019 household user's guide, p. 264), so an arrangement with 0 calendar hours has a payment of 0 and the code `free`. Among paid donors, cost alone explains hours with a weighted R² of 0.170 / 0.125 (10th / 7th of 17 inputs by permutation importance). Recipients are 87% / 88% free against 77% / 80% of donors, and 61% / 65% relatives (type 3) against 25% / 23%. Without cost and the payment code, PMM's MAE moves from 13.9 to 12.9 hours (2019) and 12.3 to 12.6 (2024). The 20+ hours share stays within 0.02 on held-out donors under every PMM variant. Reweighted to recipients' care types, the signed share error is +0.09 / +0.06 (was +0.05 / +0.05), with a mean absolute fold error of 0.06 to 0.10. The filled recipients move from 26.5 to 26.8 hours (2019) and 24.8 to 23.6 (2024), and their 20+ share from 0.60 to 0.62 and 0.57 to 0.53. The fill keeps PMM without cost or the payment code.
- Other fills. The predictor review covered every model-based fill on `v2-dev`: couple sex, work status, home-based hours, center full-time share, center enrollment, unpriced cells, admin staff, censored rates, Heckman wages, and the `1b` hours-and-weeks forest (Harris Eppsteiner's fix, on his branch). None of the others has an input built from its target.
- Combined rerun (`1a` on both years with both fixes, against the build before them, household and child weights). Parent hours change for 4% / 4% of first parents and 11% / 6% of second parents. No primary caregiver assignment changes. The share of primary caregivers at or above the work line moves from 0.502 to 0.497 (2019) and 0.529 to 0.522 (2024), their share at 35+ hours from 0.415 to 0.419 and 0.452 to 0.459, and their mean hours from 23.4 to 23.6 and 25.4 to 25.5. `cg_works` is unchanged (0.445 / 0.415). Hours change for 21% / 16% of regular arrangements. The 20+ hours share of all regular arrangements moves from 0.711 to 0.709 and 0.702 to 0.704, and of filled arrangements from 0.607 to 0.596 and 0.550 to 0.563. With the forest mean instead of PMM for parent hours, the work-line share would move up, to 0.504 and 0.538.

Notes:
- Usual-week hours. The forest mean puts 13.4 / 13.1 points too many arrangements at 20+ hours (PMM: +0.5 / −0.6). With PMM hours, paid center arrangements land on the right side of the cut 69% / 71% of the time, and their hourly price is off by 0.51 / 0.56 log points. So filled rows (`hours_imputed`) stay out of every price statistic: the cut, the Home-Based price, the Other Paid base price, and the price wedge forests (D14).
- Center full-time share. The 2019 build reads the 2024 center file for its censored-side model, so the 2019 test equals the 2024 test. The same holds for the two enrollment fills.
- ACS caregiver. Every masked truth is 1, so the bias route repeats the loss. The 2019 logit qualified only by that route (7.13% to 6.94%). The sensitivity check picks the cell rule (2019) and the logit (2024).
- Parent work status. Scored: 5,996 / 4,913 parents (741 / 348 added partners), weighted share working 0.831 / 0.844. Filled: 299 / 88 parents (290 / 78 added partners). Every alternative qualifies by the cut route (upper bounds −0.62 to −0.66). The reweighting check keeps the switch in all four variants (cuts of 77% to 85%). It picks logistic regression except in 2024 at the 0.1–10 clip, which picks the weighted mean (0.178 against 0.158). Effective sample size is 0.14 at that clip and 0.31 / 0.44 at the 0.2–5 clip. The scores disagree only between two alternatives, and the current rule is worst in every variant, so the fill uses logistic regression.
- Censored posted rates. In 2019 the gamma tail qualifies by the bias route only (lognormal 0.100 log points low, gamma 0.078, cut-contrast bound 0.0013). It also gets the cut values the 2019 production fill lacks, so the test favors it.
- Admin staff counts. Every method overstates staff per child on held-out centers (+0.13 to +0.17 log points). Rebuilt over each fold, the forest's total is 5.9% high, against 0.4% low for both regressions. This is a finding, not a switch.
- Admin staff BA share. The regression's cut-contrast bound stays above 0 (0.0023 / 0.015). The latent check is approximate (a one-worker center adds no sampling variance). All-centers and size-band rules understate the share by 0.27 to 0.31. The 2019 sensitivity check picks the regression, but its diagnostics are poor (overlap 0.69, effective sample share 0.27).
- Hours and weeks. Fixed 2026-12-19 (open issue of the 2026-12-18 code review). The forest's inputs included the caregiver's hourly wage and household income. For 99.9% of the workers it trained on, annual earnings equal wage × hours × weeks, and household income contains those earnings, so the forest could rebuild the hours × weeks it predicted. That flattered it: with those inputs it scored 4.7 / 4.7 hours and 8.1 / 7.9 weeks (part-time) and 3.2 / 3.0 hours and 2.0 / 1.8 weeks (full-time), and won all eight tests. All methods now leave out the wage and use household income minus the caregiver's own earnings (wages plus self-employment). On those inputs no forest helps: the all-items forest is biased (part-time −0.3 hours and −1.0 to −1.2 weeks, full-time +0.4 hours and −0.5 to −0.6 weeks) and loses to the state mean on weeks. Fewer items per split (4 or 8) or a node size of 25 cuts the forest's loss by 1% to 7%, but no setting beats the regression. The regression qualifies by the bias route for part-time hours and weeks and full-time hours, and by the cut route for full-time weeks. The sensitivity check (overlap 0.996 / 1.000, effective sample share 0.90 to 0.92 part-time, 0.56 full-time) picks the regression in six tests and the state mean in the two full-time weeks tests. As a check, with the best forest (4 items, node 5) as the current rule, the regression still wins the four weeks tests, and the average of regression and forest wins the four hours tests by 0.2% to 0.8% (the regression alone has 0.5% to 0.8% less loss than that forest in part-time hours and 0.1% to 0.5% more in full-time hours, and wins none of the four); the regression is used for all four fills. The test inputs are rebuilt from the processed interface (`t_cf_hours_weeks.R`), since 1b no longer calls ranger here. The fix changes earnings in the choices not made: in 2024, caregivers not at work now get $67,800 instead of $30,700 in full-time work (weeks 49.7 instead of 28.5) and $31,000 instead of $16,400 in part-time work, and part-time workers get $84,100 instead of $43,200 in full-time work. The tax states change, so the tax shells must be rebuilt (Harris Eppsteiner, `v2dev_review/cf_hours_leak_fix.md`).
- Parent sex. The forest trains on couples with the respondent and predicts for couples without (124 in 2019, 128 in 2024). These are younger, work less, and earn less (classifier AUC 0.92 and 0.71). Weighted to look like them, the masked error rate is 0.161 / 0.176, against 0.164 / 0.181. A forest trained with those weights is not more accurate (+0.010 / +0.005, intervals include 0). The check covers the forest's inputs only.

### Forest settings

Published forests (care, employment, price wedge) keep the published settings (Anna, 2026-12-09). Fill forests use settings chosen by the fill rule on seed 76 and confirmed on seeds 77 to 80 in both years.

| Forest | Trees | Predictors per split | Minimum node size |
|---|---|---|---|
| Care forests (`1b`, 50,000-row weighted resample) | replaced by the care-choice chain (Dec 2026) | | |
| Employment (`1b`) | removed (Dec 2026; calibration redesign) | | |
| Usual-week hours (`1a`) | 500 | ranger default | 10 |
| Admin staff counts (`1a`, seed 1117) | 500 | half | 5 |
| Hours and weeks in choices not made (`1b`) | replaced by weighted regression (Dec 2026) | | |
| Other fill forests (`1a`, seeds base + 1208 to 1212) | 500 | ranger default | 10 |
| Price wedge (Harris Eppsteiner's). One model per care type, chosen by household-grouped cross-validation on the 2024 NSECE (`PRICE_WEDGE_SPECS`, Dec 2026). Training rows exclude filled usual-week hours (`hours_imputed`, D14). Home-Based keeps unpaid users at a wedge of 0 | 500 | Low-Priced Center 1, Home-Based 2, Other Paid 2 (High-Priced Center: weighted quantiles within income terciles, no forest) | about 20 (Low-Priced Center), 40 (Home-Based), 160 (Other Paid) original price records per leaf: `ceiling(k * 50000 / n)` resampled rows |

The settings test favored larger nodes for the care forests (square-root predictors, node size 8,000, 4,000 for one child with two parents) and the employment forest (all 11 predictors, node size 100). Those spread care probabilities more evenly and made families respond more to large price cuts, so they were not adopted. The price wedge result (pinball loss down 25% to 45% at square-root predictors and node size 8,000 to 16,000) went to Harris.

### Aging backtest

The processed 2019 ACS aged to 2024 with the model's functions (`age_demographics`, `age_economics`, `age_spm_units`, employment-rate targets) against the processed 2024 ACS (2026-12-08, full sample). Since the tax shells (2026-12-10), each return's wages and self-employment income grow with hourly wages and its other amounts with Tax-Data's growth per return, so the AGI rules below no longer apply. Household income is not aged (Harris Eppsteiner, 2026-12-10).
- Realized 2019 to 2024 growth: median hourly earnings of working parents 1.300 (assumed 1.294), median parent-unit AGI 1.368 (assumed GDP per capita 1.317), median tax-unit AGI 1.301, median household income 1.255 (CPI 1.227).
- Aged against real 2024 weighted counts: children under 5 −0.3% (−1.3% to +0.8%), parent units with a child under 5 +8.2%, married parents +1.3%. Real parent units with a child under 5 fell 4.9%, while aged weights grow them 2.9%.
- Employment rates (8 sex-by-age groups): mean absolute difference 0.0059 (0.0038 to 0.0103).

Open: aged weights overstate parent units by 8.2%. GDP per capita for parent earnings and observed rates times the employment factor are 5% better at the point estimate, but their intervals include 0. SPM is not tested (no 2024 SPM variables). The 2019 and 2024 tax crosswalks come from different John Iselin runs.

### Policy median check

Demand-policy income tests divide AGI by the model's median AGI of four-person filers over all returns in that year's tax file, including married filing separately, as in the published model (Harris Eppsteiner, 2026-12-10). On the tax donors of 2026-12-10 (`2026120911_acs_puf_v10`), it is $79,415 in 2019, $105,658 in 2024, and $114,274 in 2026. Dropping separate returns raises each by about 1 percent.

| Year | Published median | Model gap |
|---|---|---|
| 2019 | HHS FFY2020, US, $86,363 | −8.0% |
| 2019 | Census B19119, 2019, $99,048 | −19.8% |
| 2024 | HHS FFY2024, US, $104,888 | +0.7% |
| 2024 | HHS FFY2025, US, $114,425 | −7.7% |
| 2024 | Census B19119, 2024, $125,454 | −15.8% |
| 2026 | HHS FFY2026, US, $119,584 | −4.4% |
| 2026 | Census B19119, 2025, $131,352 | −13.0% |

HHS FFY2024 uses 2017–2021 ACS income in 2021 dollars, so it lags. Census B19119 is money income, which includes income AGI leaves out. HHS has no US figure for FFY2019.

### NSECE and ACS overlap check

A classifier forest that tells NSECE from ACS records (out-of-sample AUC, 5 folds, seed 76) measures how far ACS families fall outside the NSECE training data. Above 0.6 means the forests extrapolate for part of the ACS. Data (2026-12-08): care forest, children under 5 (5,745 NSECE and 154,944 ACS in 2019, 3,933 and 147,718 in 2024). Price forests, NSECE paid-price records (1,576 and 1,159) and ACS parent units (123,443 and 118,039).

| Forest | AUC 2019 | AUC 2024 |
|---|---|---|
| Care, all groups | 0.600 (0.587 to 0.613) | 0.601 (0.584 to 0.615) |
| Care, one child, one parent | 0.708 | 0.686 |
| Care, two or more children, one parent | 0.677 | 0.606 |
| Care, two-parent groups | 0.53 to 0.57 | 0.51 to 0.60 |
| Price, all four forests | 0.708 (0.685 to 0.726) | 0.727 (0.703 to 0.751) |
| Price, high-priced center | 0.810 | 0.828 |
| Price, low-priced center | 0.676 | 0.688 |
| Price, home-based | 0.628 | 0.725 |
| Price, other paid | 0.612 | 0.656 |

Open:
1. One-parent care groups exceed 0.6. In one-child, one-parent units a grandparent lives with 40% of ACS children and 21% (2019) or 23% (2024) of NSECE children. Mean caregiver age is 33.5 against 31.1 (2019) and 35.1 against 31.9 (2024). The likely cause is that 1b puts children with no parent into one-parent units, usually with a grandparent. Not separated from a definition difference.
2. Price forests exceed 0.6. Income percentile drives 66% to 68% of the classifier (standardized difference +0.56 / +0.60, +1.14 / +1.26 for high-priced centers, NSECE mean percentile 78 to 81 against ACS 49). In both years 13% of ACS weight falls below the NSECE 1st percentile of propensity, and 93% / 97% falls in cells with fewer than 30 NSECE price records.
3. In 2019, caregiver age (−0.110) and caregiver employment "none" (47.0% against 38.6%) pass the line. The employment gap does not affect results, because the model sets that column to each choice. Nothing passes in 2024.

### Open items

1. What `L_0` is anchored to. Decided 2026-11-19 (Anna): the provider-side NSECE workforce. `2a` fits demand at survey wages and never reads `L_0`. In the 2019 base year, labor demanded was 80.7% (no BA) and 72.8% (BA) of `L_0`, so the solved wage is 5.2% and 14.7% below the survey wage, and solved prices 3.6% to 7.2% below calibration prices. Policy wage ratios, (L_policy / L_baseline)^(1/e), do not involve `L_0`, but `L_0` sets the baseline wage, prices, and labor share, so results depend on it.
2. Sector-specific wages. Closed: one wage pair (*Negative non-labor cost for low-priced centers in 2024*).
3. Tax units, AGI, and SPM. IPUMS has no 2024 `TAXID`, `ADJGINC`, or SPM variables, so `1b` needs a tax-unit crosswalk beside the ACS file.
   - Both years use the Affordability-Index units and AGI (`Budget-Lab-Yale/Affordability-Index`, Anna, 2026-11-09 for 2024 and 2026-11-20 for 2019), so both rank families on one AGI measure. The crosswalks and tax shells come from John Iselin's `R1_census` files, implicate 1 (his D192, promoted 2026-12-12). `R1_census` is `V10_census` (his D191, Tax-Simulator `41ab251`) with retirement-income donors limited to units with a pension or IRA distribution. Units use the `household_tax` claim rule.
   - `src/misc/make_tax_unit_crosswalk.R` writes the crosswalk. It adds both returns of a couple filing separately before building unit AGI and writes the filing status (`mars`), which 1b uses (ACS marital status for units with no return). A separate-filing couple gets no CDCTC. A married couple filing two unmarried returns (his D67, about 6 percent of these couples) is written as joint (`mars` 2), because 1b keeps the couple in one unit. The tax shells compute the two returns apart for both kinds of couple (README, *Tax shells*). Separate returns in `V10_census` (weighted): 5.25 million in 2019 and 5.94 million in 2024, of which 1.35 million and 1.46 million have dependents.
   - `check_tax_inputs_current()` stops a run when John's files are newer than the crosswalks and shells (`--allow-old-tax-inputs` warns instead). Rebuild both when he updates.
   - 2019 against the Census crosswalk and `ADJGINC` (weighted unless noted):

     | | Affordability-Index units, ACS AGI | Affordability-Index units and AGI |
     |---|---|---|
     | Persons in the same unit (unweighted) | 89.3% | 89.3% |
     | Parents of a child under 5 in the same unit | 88.9% | 88.9% |
     | Parents: AGI in the same decile | 98.6% | 69.1% |
     | Parents: AGI within $1,000 | 99.4% | 21.7% |

     The Affordability-Index AGI averages 14% above `ADJGINC`. It comes from IRS donor returns aligned to IRS state totals, and `ADJGINC` is a Census model on ACS income, so the gap is a difference of measure.
   - Provenance (2026-11-09): the federal files ran on the Tax-Simulator commit in `config/income/tax_simulator_pin.csv`, under baseline law, and rerunning `tax_units` on GitHub `main` gives the same unit and role for every person.
4. 1% smoke test on 2024. Done: passed on the Affordability-Index crosswalk (job 32703540).
5. Revenue per added child apart from the residual. Closed 2026-11-20: no source for public revenue per enrolled child, so the residual keeps it as a fixed amount per child-hour.
6. Restricted-use household roster for the sex of non-respondent parents. Closed 2026-11-20: the team has no access.
