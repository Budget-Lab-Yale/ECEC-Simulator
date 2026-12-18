# NSECE 2019 → 2024 crosswalk for `1a_nsece_processing.R`

Working notes for moving the ECEC-Simulator from the 2019 to the 2024 NSECE. The work sits on John Ricco's branch `feat/nsece-2024`, with no branch of its own.
Everything here was checked on Bouchet against the raw public-use files and the 2024 User's Guides
(ICPSR 39466 v1, released 2026-06-11). Raw data: `/nfs/roberts/project/pi_nrs36/shared/raw_data/NSECE/v1/{2019,2024}`.
The checks that produced the numbers are in [`src/misc/nsece_2024_checks/`](../src/misc/nsece_2024_checks/).
`02`–`06` re-implement parts of `1a` in Python, so the R pipeline should reproduce them.

## Status (2026-12-09)

- `1a` reads both survey years, selected by `--nsece-year`. The primary-caregiver and point-in-time employment rules apply in both years.
- `1b` needs a tax-unit crosswalk beside the ACS file in both years. Both years use the Affordability-Index tax units and AGI from John Iselin's files (Open item 3).
- Decided: sector wages (Open item 2, one wage pair), the tax units and AGI (Open item 3), censored rates (mismatch item 4), administrative-data centers (fixed Low/High split), the refit of NORC's imputed staff counts (mismatch item 7), `L_0` on the provider side (Open item 1), and no reweighting of the NSECE.
- Every fill follows the fill rule in *Fill rule*. The methods in use are in *Fill methods*, and the forest settings in *Forest settings*.

## Supply-side terms

Sectors. The supply side has four sectors, which are kinds of provider the model prices on their own: Unpaid Center-Based (families pay nothing), Low-Priced Center-Based, High-Priced Center-Based, and Home-Based. Home-Based holds paid and unpaid home-based care: families that pay nothing have a price wedge of 0, and the sector price comes from paying families (merged 2026-12-17, as on Harris Eppsteiner's branch `rf_calib_revisions`, YAML key `home_based`). Low and High split at the median posted price of the age group, weighted by FTE enrollment. Each sector has a price, a staff count per child-hour, and a non-labor residual, which is price minus labor cost. Parent care, other paid care, and other unpaid care are not supply-side sectors.

`L_0`. `L_0` is the care workforce at the base year, by staff type (no BA, BA). `1a` builds it from the provider side (Open item 1):
- `L_0[type]` is the sum over the four sectors of `L_req[sector, type]` times `child-hours[sector]`.
- `L_req[sector, type]` is staff of that type per child-hour. For centers it is the workforce survey's classroom staff, divided by the sector's FTE enrollment. For the home-based sector it is the provider plus helpers of listed providers in the home-based file, divided by their enrollment.
- `child-hours[sector]` is the sector's FTE enrollment times 40 hours a week times 50 weeks.

The simulation sets care wages from `w = w_0 × wage growth × (L / L_0)^(1/e)`, where `L` is the labor that simulated care choices need (`3c_run_scenario.R`) and `e` is 4 for no BA and 2 for BA. A policy that raises demand above `L_0` raises wages.

## The main choices

Each paragraph says what the original model (2019, as on `main`) does, what the code does now, and where the detail is.

`L_0` (Open item 1, decided 2026-11-19). `L_0` stays on the provider side, as in the original model. Labor demanded at survey prices is below it, so the base-year wage solves below the survey wage.

Sector wages (Open item 2, decided 2026-11-16). The original model uses one wage pair for every sector, from the workforce survey. Low-priced centers pay less than the average, so in 2024 their residual is negative (−$0.45 per child-hour, +$0.27 at their own pair). The model keeps one wage pair and accepts the negative residual (*Negative non-labor cost for low-priced centers in 2024*).

Reweighting (decided 2026-12-07: no reweighting). The original model uses the NSECE weights as given, and so does this branch. The NSECE is off from the CPS in opposite directions in the two years: 53.6% of mothers working in 2019 against 57.1%, and 64.3% in 2024 against 59.6%. Reweighting only 2024 would treat the years differently.

Censored rates (mismatch item 4, decided 2026-11-06). NORC censors extreme posted rates. The 2019 file deletes them, and the 2024 file sets them to the cap. `1a` fills each censored rate in both years with the lognormal mean beyond its cut, so the cell keeps its sector.

Administrative-data centers (decided 2026-11-12). `1a` keeps the free admin centers in the Unpaid sector and the paying ones in the Low- and High-priced sectors, each with its own staff count (*Administrative-data centers*). The 2024 staff counts that NORC imputed are refit with a random forest (mismatch item 7). Paying programs are split between Low and High by a fixed share (mismatch item 5).

Center staffing comes from the workforce file in both years, as in the original model.

## Files

| Survey | 2019 (ICPSR 37941) | 2024 (ICPSR 39466) | 2024 rows × vars |
|---|---|---|---|
| Household | `37941-0009-Data.tsv` | `39466-0005-Data.tsv` | 6,403 × 6,516 |
| Household calendar | (in household file) | `39466-0004-Data.tsv` | 6,403 × 16,129 (read only for the parent calendar hours, see mismatch item 3) |
| Center-based | `37941-0006-Data.tsv` | `39466-0002-Data.tsv` | 7,283 × 342 |
| Home-based | `37941-0007-Data.tsv` | `39466-0003-Data.tsv` | 4,845 × 269 |
| Workforce | `37941-0005-Data.tsv` | `39466-0001-Data.tsv` | 7,511 × 173 |

Restricted-use files (DS0006–0009) are documentation only on Bouchet.

## Naming

Every prefix swaps `9` → `4`: `HH9_`→`HH4_`, `HHC9_`→`HHC4_`, `CB9_`→`CB4_`, `HB9_`→`HB4_`, `WF9_`→`WF4_`.
All variable stems the code uses exist in 2024 except `HH9_RGENDER` (see below).

## Changes that require code edits

All changes in this section are made in `1a` and the `harmonize_nsece_2024_*()` functions. The text records what each one fixes.

### Loop sizes (silent drops if not fixed)
| Loop | 2019 | 2024 | Old code (fixed in `1a`: regex `[0-9]+`) |
|---|---|---|---|
| Household members (`HHM_AGE_X`, `D1A_WORK_X`, `D3D_*_X`, `PARCH_X_Y` member index) | 1–9 | 1–13 | regex `[1-9]` and `str_sub(-1)` → members 10–13 dropped or mis-indexed |
| Providers (`*_X_Y` arrangement vars, `PRIORREL_Y`, `HRS_WEEK_PROVY_X`) | 1–14 | 1–15 | regex `(?:[1-9]\|1[0-4])` → provider 15 dropped |
| Children | 1–9 | 1–9 | no change |

### Respondent gender
2019 `HH9_RGENDER`: 1=Male, 2=Female, 3=DK/Ref, −4=valid skip.
2024 splits into dummies `HH4_RGENDER_1` (Male, 0/1) and `HH4_RGENDER_2` (Female, 0/1). Other and DK are restricted-use only.
Rule: `resp_male = 1 if RGENDER_1==1; 0 if RGENDER_2==1; NA otherwise` (the 2024 dummies are converted in `harmonize_nsece_2024_household()`).

### Child age reference date
`HHC9_AGE_AT_SEP1_18_X` → `HHC4_AGE_AT_SEP1_23_X` (age in months on Sept 1, 2023). The regex already generalizes. −3 = child not born yet, already set to NA.

### Center-based price status (most consequential)
| Code | 2019 `B1_3A_AGERATE_X_R` | 2024 `B1_3A_AGERATE_X_R` |
|---|---|---|
| −8 | No families pay (→ code labels FREE) | CB admin case |
| −3 | — | Valid skip |
| −1 | — | DK/Ref |
| 1 / 2 | Yes / No rate | Yes / No rate |
| 3 | DK/Ref | — |

Crosstab against `CB4_B1_3_FAMPAY` (2YR shown): −3 & FAMPAY=2 → 1,407 (= free), −3 & FAMPAY=−1 → 103 (missing), −8 → 1,141 admin centers.
New FREE rule: `AGERATE == -3 & B1_3_FAMPAY == 2`. `1a` sets admin cases aside before the price step (see *Administrative-data centers*).

### Center-based enrollment and staffing
- `ENRL_*` now carries −8 (admin, 1,141) and −1 (DK). Summed directly, these give negative enrollment. `harmonize_nsece_2024_centers()` sets enrollment by age to 0 for both codes before the sum. The 55 centers with no enrollment at any age get a total from a log regression with Duan smearing, split across ages in the shares of responding centers with the same sponsor (`fill_center_enrollment_nonresponse()`).
- `ENRL_FT_X`: −2 = doesn't serve age, −4 = not enough info (new), −8 = admin. A missing full-time share comes from a weighted regression that includes the center's full-time shares at other ages (`fill_center_ft_share()`).
- `STDRATE_WKLY_X`: −9 = no rate or families don't pay, −8 = admin, −1 = not enough info. −2 (the 2019 MISS code) no longer exists, and −1 still maps to MISS.
- `F3_*_TC`, `F3_YOUNGMONTHS_R`: −8 admin, −1 DK. Same pattern as 2019.
- `F15_CHILD_FUND_HS_IND` / `F16_CHILD_FUND_PK_IND`: new codes −3 valid skip, −5/−6/−7 "DK but ≥75% / >50% / <50%". Only 774 HS and 630 PK valid 0/1 vs 1,024 / 873 in 2019.

### Home-based helpers
| | 2019 | 2024 |
|---|---|---|
| `H2_NUMHELP` no helpers | −2 (code sets to 0) | −3 valid skip |
| `STAFF_EDUC_PRCNT_4YR` no helpers | −2 | −3 |
| `STAFF_EDUC_PRCNT_4YR` not enough info | — | −5 (new) |

Without a recode, `n_workers = 1 + (−3)` would be wrong for every no-helper provider, and the percent filter would drop them. `harmonize_nsece_2024_home()` maps NUMHELP −3 to the 2019 no-helper code (−2, which `1a` sets to 0) and −1 to the 2019 don't-know code (−4). It maps PRCNT −3 to −2 and −5 to the dropped code −3. Missing owner and helper hours come from a weighted regression (`fill_hb_hours()`).

### Workforce wage
New codes −3 (not paid: volunteer/owner, 16) and −5 (not enough info, 34). They fall through to `ADMIN`. `recode_missing_admin_to_na()` sets both `ADMIN` and `MISS` to NA, and no later step reads `wage_status`, so these 50 workers leave the wage averages either way. No change is needed. −8 = admin-spawned (1,141) is unchanged in meaning.

Definitions (2024 workforce questionnaire, section B, and user guide pp. WF-95 to WF-109). The 2019 wage has the same construction:

| Variable | Item | Construction | What it leaves out |
|---|---|---|---|
| `WORK_WAGE` | B4_M: pay "before taxes and deductions" and its unit (hour, day, week, 2 weeks, month, year, other). 2024 adds the B4a confirmation | Converted to hourly with B1 hours per week, the center's days open per week, and its weeks open per year. Imputed when rate or unit is missing (`WORK_WAGE_IMP`). Top-coded: above the lowest cutoff of the worker's urbanicity, auspice, and education cells, set to the median of the top-coded pool | Benefits, employer payroll tax, extra payments |
| `B12_OTHPAY` (2024 only) | "In addition to the regular payments you earn from this center, have you received any other payments for early care and education workers in the past 12 months?" Bonus, special service pay, performance award, training incentives, other money outside regular pay | Yes 2,366, no 3,859 (unweighted) | Source of the money: not limited to the center |
| `B13_OTHPAY_AMT` (2024 only) | Total of those payments in the last 12 months, $0--$250,000 | Median $1,000, mean $1,948 (unweighted, n 2,083) | A 12-month total, not hourly |
| `B11_WORK_MONTH_ECE` | Months of the last 12 worked "at this or another" ECE program | Mean 10.2 | Not limited to this center |
| `WORK_HRS_CAT`, `WORK_FT` | B1 usual hours per week at this program | Six ranges in the public file (exact hours restricted). FT is 35 hours or more | |
| `WORK_ROLE` | Role reported by the center respondent, not the worker | 1 aide or assistant, 2 teacher or lead teacher, 3 other | `1a` keeps 1 and 2 |
| `CHAR_EDUC` | Highest level completed | 1 less than high school, 3 GED, 4 high school, 5 some college, 6 associate, 7 BA, 8 graduate (no code 2) | `1a`: BA = 7, 8 |

`1a` sets the wage pair to the worker-weighted mean of `WORK_WAGE` for roles 1--2 by BA. Points still to settle (2026-11-09):
- The mean is per worker, not per hour worked, so a part-time aide counts as much as a full-time teacher. Labor cost per child-hour argues for weighting by hours (worker weight × the FT factor used for staffing).
- Extra pay can include public workforce money paid to the worker directly (state wage supplements, retention bonuses), which is not a provider cost. It belongs in worker compensation (labor supply) more clearly than in provider labor cost (the residual), and the survey cannot split the two.
- Top-coding replaces the highest wages with a pool median, which lowers the BA mean most.

### Household labor
- `D1A_WORK_X`: 3=DK in 2019 → −1 in 2024. −3 valid skip and −33 invalid skip are new. The code keeps only 1/2, so no change is needed beyond the loop size.
- `D3D_UNIT_X`: 2019 blanks → 2024 −3 / −1. Already mapped to NA. 7=Other already excluded.
- `WST_PARCH_HI/LO_X` and `WST_HRS_TOT_*`: −10 (a parent has a missing calendar block) rose from 11 / 1 / 5 child loops (HRS_TOT_PHI / HRS_TOT_PLO / PARCH_HI) in 2019 to 412 / 417 / 363 in 2024. The code fills these parents' hours (mismatch item 3), and the comment there gives these counts.

## Unchanged (verified codes match)
`METH_CASEID`, `METH_WEIGHT`, `HHCOMP_MEMBERS`, `HHCOMP_NUMMOTHER/NUMFATHER`, `REGION` (1–4), `RSPOUSEPARTNER_LOOP` (−1 / −2 / HHM index), `HHC_GENDER` (1/2/−1), `PARCH` (adds −2 not-asked, code keeps ==1), `TYPEOFCARE_AGG` (1–8), `CARELOC`, `REGCARE`, `HEADSTART`, `PUBPREK`, `CHILDREN`, `PRIORREL` (2019 code 2 gone), `SUBSIDY`, `WEEKLY_PAYMENT_TC` (0 = free), `HRS_WEEK_PROVY_X` (same provider-then-child order), `HB` `METH_SAMPLE_SOURCE` (1 unlisted / 2 listed), `PRGM_PAID`, `CAREER_EDUC`, `ENRL_TOTAL`, `WF` `WORK_FT`, `WORK_ROLE`, `CHAR_EDUC`, `WORK_WAGE_IMP`, `CB` `WEIGHT_CLSM`.

## Care types (the 13 options)

The household classification (`1a`, provider-level `ecec_choice`, then primary care per child) uses only
`TYPEOFCARE_AGG` (1–3 individual, 4 center/HS/pre-K, 5 other org., 6 K-8, 7 irregular, 8 unknown),
`CARELOC`, `PRIORREL`, `REGCARE`, `WEEKLY_PAYMENT_TC`, and `HRS_WEEK_PROV`. All six have the same
categories and reserve codes in 2024, so the type logic carries over unchanged once loop sizes are fixed.

Paid and unpaid home-based care are one type, Home-Based, since 2026-12-17, so the model has 7 care types and 13 options with hours. The table below predates the merge: its two home-based rows now add to one.

Primary care of children under 5 in each year, from the `1a` of 2026-10-29 (child weights, the low/high cutoff is $4.75 in 2019 and $6.86 in 2024, runs `19_new` and `24_new`):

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
| No category (unclassifiable, or only don't-know arrangements) | 6.31% | 3.87% |

Findings:
- The supply side splits by age-bin medians (2024: $7.00 / $5.94 / $5.25 for 0–1 / 2–3 / 4–5 vs 2019 $5.00 / $4.44 / $4.00), while the household side uses one cutoff. That inconsistency predates 2024.
- K-8 is 0% of under-5s in both years, so transitional kindergarten does not fall into the K-8 type.
- `TYPEOFCARE_AGG` = 8 (setting unknown) rose from 0.5% to 2.2% of regular arrangements. These land in Other. Type 5 (other organizational ECE) fell from 8.7% to 5.5%.
- A center arrangement with DK payment (−1) is missing, not unpaid (see *Don't-know cost → missing*). Those children get no category, the last row of the table.
- Thin cells in 2024: Unpaid home-based PT n=10, FT n=24, Paid home-based PT n=26. The ACS imputation forest and the two-child joint outcome (225 cells) will be sparser than in 2019 with 35% fewer children.

### 2019 care-type recode (C17)

Part of the fall in type 5 is a coding change. A new 2024 item (C17) asks what kind of single activity a provider offers, and NORC used it to code some arrangements as center care (type 4) or K-8 school (type 6) that the 2019 survey would have coded as type 5. The 2019 file has no C17, so no 2019 record can be recoded exactly. OPRE raises its 2019 estimates of any center use by 7.2% for children under 3 and 8.7% for children 3 to 5 (2024 household book of tables, Appendix B).

Rule (2026-12-01, `recode_2019_center_coding()`, `calibrate_logit()`, and `priority_total_draw()` in `1a`):
- Factors. 13 of the 103 arrangements C17 moved in 2024 are Head Start or public pre-K. The 2019 file already codes every Head Start or public pre-K arrangement of a child under 5 as center care (361 arrangements, 1.06 mil children weighted), so none sit among the 2019 type-5 arrangements. In the 2024 file, the C17 moves raise center use by 1.075 under 3 and 1.087 at 3 to 5, but by 1.060 and 1.082 without the Head Start and pre-K moves. The recode scales OPRE's increases by that share, to 1.058 and 1.082 (Anna).
- Target. The 2024 children with a C17-moved arrangement, without Head Start and pre-K (114 children, 507k weighted): shares at 10 to 19, 20 to 34, and 35 or more weekly hours, the paid share, the share with household income at or above $147,857 (2024 dollars), and mean log income. 2019 incomes are put in 2024 dollars with CPI-U (313.689 / 255.657).
- Draw. In each age band, eligible children have a regular type-5 arrangement and no regular type-4 arrangement. Logit calibration gives each eligible child a chance of being moved, so that the expected moved weight hits the factor and the moved children match the target. Children are then taken in order of -log(u) / chance until the drawn weight reaches the factor, and their regular type-5 arrangements become type 4. The draws use their own seed (76) and leave the global random-number state unchanged.
- Results, 500 draws (`nsece_evidence/c17p1201/c17m4.R`). The moved children's median household income is $132,806, against $147,857 for the 2024 moved children. The factor under 3 runs from 1.054 to 1.061 across draws.
- Sample size. The 2024 target is worth about 45 independent children, so its shares carry a standard error of about 7 points, and its median income has a 90% band of $118,868 to $154,286. The moved children are worth about 64 independent children.

## Related work: the Stanford Childcare Model (white paper, October 2026)

Brown, Gibbs, Mahoney and Ninan's model is already estimated on the 2024 NSECE. Choices relevant here:
- ACS. Household income comes from the 2023 ACS (in 2024 dollars, CPI-U), and child poverty uses SPM thresholds from the 2023 ACS SPM research file. They meet the same 2024 ACS and SPM gap by using 2023.
- DK costs. Informal-care arrangements with DK/refused cost are excluded, and $0 is kept as a real price. Same as our decision.
- Sample. It drops households whose mother's work hours can't be determined (133) or with more than two resident parents (88), and keeps the two youngest children 0–4 (or 5, not yet in kindergarten).
- Classification. Six types (public center, private center, home-based, informal relative, informal non-relative, maternal care), and the primary arrangement is the one with the most hours, not Borowsky's paid-first priority. No low/high price split. School, irregular, and unknown arrangements are not regular care.
- Supply. Listed home-based providers only (the 2024 home-based guide advises against pooling listed and unlisted). Center staffing ratios come from the sampled classroom, FTE-adjusted.
- Demographics (white paper section 2, footnote 5). A nested logit with preference shifters for Hispanic ethnicity, mother's college education, single parent, and child age, on the employment nest, care type, and care intensity. Household income comes from ACS cell means by mother's age, ethnicity, partner status, and education. No other race groups, and none on the worker side.
- Labor cost (white paper section 2.2). Employer cost is 1.25 times the wage at centers, 1.1 times for home-based helpers, and 0.8 times for home-based owners. Our model uses these multipliers by default, in both survey years (`STANFORD_WAGE_MULTIPLIERS`, `--no-stanford-multipliers`). They enter cost only, as in the white paper's price equation: staffing, labor demand, and the payroll subsidy stay in worker-hours and wages. The README's Equilibrium section describes the method. In the 1% test on the November 18 code, base-year prices did not change. Changes in the parental employment rate moved by 0.07 points or less, and budget effects by 0.7% or less.

## Base year → 2024: ACS

- The 2024 IPUMS ACS has every person variable `1b` uses except `TAXID`, `ADJGINC`, and the SPM variables (`SPMFAMUNIT`, `SPMTHRESH`, `SPMTOTRES`, `SPMCHXPNS`, `SPMWKXPNS`, `SPMCAPXPNS`).
- Tax units and AGI come from the Affordability-Index crosswalk in both years (`tax_unit_crosswalk_v10_<year>.csv`, Open item 3), so `1b` needs no `TAXID` or `ADJGINC`. `Budget-Lab-Yale/Affordability-Index` builds the units from the IPUMS household pointers (`SPLOC`, `MOMLOC`, `POPLOC`) with qualifying-child and qualifying-relative rules (`R/02_income/02_tax_units.R`). `1b` stops if the crosswalk is missing.
- The SPM variables feed only the SPM poverty-impact output, and `1b` skips that output when they are absent. IPUMS takes them from Census's ACS SPM research file, which has no 2024 file as of 2026-10-27. ([Census ACS SPM research files](https://www.census.gov/data/datasets/time-series/demo/supplemental-poverty-measure/acs-research-files.html), [IPUMS forum](https://forum.ipums.org/t/spm-variables-in-2024-acs/6898))

## Decisions and findings

Evidence comes from the checks `03` to `10` in `src/misc/nsece_2024_checks/`, run on Bouchet against both survey years, and from John's memos in `docs/nsece_2024/`.

### Base year: 2024 ACS

The model pairs the 2024 NSECE with the 2024 ACS. `NSECE_ACS_YEAR_PAIRS` maps 2024 to 2024, so the dollar conversion factors are 1 (the conversion code in `get_nsece_dollar_conversion.R` stays for reuse). The 2024 ACS person file is on Bouchet at `raw_data/ACS/v1/2024/ipums_usa.csv` (IPUMS extract 36, `us2024a`, 3,422,888 person records, unweighted), named `ACS-2024` in `config/default_paths.yaml`. `1b` reads `ACS-<year>` when that key exists, else `ACS`. The file has no `TAXID` or `ADJGINC` (Open item 3).

### ACS employment: armed forces at work

Decided by Anna on 2026-11-09. `1b` counts a parent as working if at work in the reference week, civilian or armed forces (`EMPSTATD` 10 or 14). `main` counts armed forces at work (14) as not working. They are 1.0% of parents of children under 5 in the 2019, 2023, and 2024 ACS (weighted). The share of these parents at work goes from 74.5% to 75.5% in 2019 and from 75.7% to 76.8% in 2024 (2026-11-09, `newitems1109/af.R` on Bouchet). The NSECE work item, D1a, tells respondents to include work in the military. Parents with a job but not at work (12, 2.2%–2.3%, 15, under 0.01%) stay not working, as in the NSECE, where D1a counts only paid work last week (1.6% of NSECE parents in 2019 and 0.8% in 2024 did no paid work last week but have a job). Students have no ACS employment status: a student with a job is at work, and a parent who only attends school or training gets zero NSECE work hours. The check `11_acs_mother_at_work.R` still uses `EMPSTATD == 10`.

### Don't-know cost → missing, for every care type except Home-Based

`is_paid` is `paid_calc == 1`, so a don't-know cost (−1, which the status helper labels MISS and prices NA) stays NA: the arrangement gets no category, and the child is classified by its other arrangements or is NA. The rule applies to both years. On `main`, the `is_paid` test turns NA into "unpaid", so a don't-know provider of any type lands in an unpaid category.

Home-Based is the exception (decision D7, 2026-12-17). Since paid and unpaid home-based care merged into one Home-Based type, a home-based arrangement with a don't-know cost stays Home-Based (about 21 to 22 arrangements per survey year, about 0.1 million children weighted, about 10% of home-based arrangements). Its cost status is not OK, so it stays out of the Home-Based supply price and the price-wedge forest. The counts below were measured before the merge, when these arrangements had no category.

Measured on 2026-10-28 (`1a` with the `main` rule and this rule, children under 5, child weights): the change moves 2.3 points of 2019 children into no category (4.03% to 6.31%) and 2.7 points of 2024 children (1.18% to 3.87%). Unpaid Center-Based falls from 7.10% to 5.64% in 2019 and from 6.78% to 5.45% in 2024. Other Unpaid falls 0.9 and 1.1 points, and Unpaid Home-Based 0.4 and 0.3 points. Children with no category are left out of the care-choice forest's training data. Among children with a category, Unpaid Center-Based falls 1.4 points in 2019 (7.40% to 6.02%) and 1.2 points in 2024 (6.86% to 5.67%), and Parent Only rises 1.7 and 1.2 points. Regular center arrangements, children under 5:

| | 2019 DK | 2019 free | 2019 paid | 2024 DK | 2024 free | 2024 paid |
|---|---|---|---|---|---|---|
| n (weighted) | 83 (0.30M) | 399 (1.17M) | 664 (2.73M) | 56 (0.25M) | 296 (1.10M) | 616 (3.46M) |
| Head Start or public pre-K | 7% | 56% | 12% | 1% | 32% | 7% |
| Median HH income | $62.5k | $42k | $100k | $103k | $48k | $150k |
| Subsidy item also DK | 50% | 1% | 0% | 37% | 0% | 1% |

The don't-know group looks unlike the free group (higher income, little public pre-K), so "unpaid" is the wrong label for it.

### Low/high center price cutoff

`get_center_price_cut()` computes the cutoff in the model as each year's weighted median of paid regular center care for children under 5, after all processing: $4.98 in 2019 and $6.86 in 2024. `main` types in $4.75 for 2019. Borowsky et al. (2022, NBER w30140) define the cutoff as the median hourly expenditure on the youngest child in the 2019 NSECE (fees over hours, paid providers only). `05_price_cutoff.py` reproduces it on 2019 with paid center care, youngest child under 5, child-weighted, positive fees: $4.73, against the published $4.75.

### Posted-rate codes

`1a` sets any negative posted rate to MISS. A rate of −9 ("no rate or families don't pay") would otherwise read as a price of −$0.23 per hour if a center with that code were not already flagged free or no-rate. `06_supply_checks.py` finds no such center in the 2019 or 2024 public files, so the guard changes no current result.

### Home-based labor totals

The home-based sums of enrollment and workers use the provider weight `hb_weight`, in both years. This changes 2019 results too. `main` reads the provider weight (`hb_weight = HB9_METH_WEIGHT`) but never multiplies by it, and the code has been that way since the initial commit, so the history gives no reason. Unweighted, home-based care came to under 1% of `L_0`, against 7–16% when weighted. Staff are counted in full-time equivalents (hours / 40).

Measured on the 2019 home-based file (listed providers, 3,855 used): weighting multiplies total enrollment, the base for care hours, from 32,097 to 710,414 (22 times). Staff per child moves +1.8% for staff without a BA (0.160 to 0.163) and −12.4% for staff with a BA (0.0381 to 0.0334). The center sectors already used center weights, so home-based was the only sector affected.

### Care-choice forest

Superseded (Dec 2026): the care forests are replaced by the NSECE-trained care-choice chain (README, *ECEC Enrollment Imputation*), chosen by household-grouped cross-validation. The chain keeps this branch's rules for its training records: the caregiver rule (same-sex couples by hours), caregiver-first parent ages, the per-survey part-time line (now also for partners), and mid-rank income percentiles. Caregiver units take the no-parent care distribution, as before. The text below described the forests at the time.

`1b` trained each care forest on 50,000 records drawn with replacement in proportion to the child weight, with the published settings: 500 trees, every feature tried at each split, and a minimum node size of 10 (*Forest settings*). The caregiver-first parent ages and the caregiver rule for NSECE training records align the training records with the ACS records.

### Administrative-data centers

Rule (decided 2026-10-27, extended to paying centers 2026-11-12): include the admin centers in supply with their own staff count, in both years. `1a` does this as follows:
1. It sets the admin centers aside before the price medians, the classroom file, and the workforce ratios. They have no data for any of those.
2. It keeps the admin centers where no family pays (rate flag of −8, the rule for interviewed centers) for the Unpaid sector, and the ones where families pay (a posted-rate flag, or family pay = 1) for the Low and High sectors. Centers whose payment is don't know stay out of every sector, as interviewed ones do.
3. It computes their FTE enrollment under age 6. In 2019 it uses enrollment by age and the full-time share by age. In 2024 it uses total enrollment under 6 and a full-time share from a forest fit on interviewed centers (`predict_admin_ft_share()`): offering (full day only, part day only, or both, from `CB9_ADMIN_FULLTIME_CARE` and `CB9_ADMIN_PARTTIME_CARE`), log enrollment, and funding and location items.
4. It computes staff per FTE child from `CB9_STAFF_TYPE_TOTAL_NUM`, with the 2024 imputed counts refit by a random forest (mismatch item 7). Centers without a valid count get the average of the others in their payment group.
5. It converts the headcount to FTE, and splits it by BA, with the shares of teachers and assistants in interviewed public-school centers with the same payment status (free: 68.5% BA in 2019, 69.6% in 2024, paying: 47.4% and 51.9%). Free admin programs resemble free public-school centers more than any other group.
6. It adds the free centers' staff and FTE enrollment to the Unpaid row, and the paying centers' to the Low and High rows. Paying programs are split by the FTE shares of interviewed paying public-school programs (71.9% Low in 2024, 85.1% in 2019), because the 2024 file withholds their price (mismatch item 5). The paying centers add enrollment and staff, not price. The ratios become the pooled ratios, the Low and High residuals are recomputed, and `hours_by_sector` and `L_0` include the admin centers.

This changes 2019 results. The children in admin programs still enter the household side through their parents' reports.

In the original model, free admin centers (2019 rate flag −8, which `main` reads as free) already sit in the Unpaid sector's enrollment, but with no staff, because they have no workforce records. That makes Unpaid staff per FTE child too low: 0.0517 for staff without a BA in 2019, against 0.0556 with admin centers dropped.

Facts:
- Administrative-data centers (`CB9_METH_DATA_SOURCE = 2`) are public-school programs built from administrative records: 483 in 2019 and 1,141 in 2024.
- Their workforce records carry no wage or education data, and they have no classroom data. The center file does carry a staff count for most of them (*Staff counts in the administrative records* below).
- In 2019 the public file gives their enrollment by age. In 2024 it gives only total enrollment under age 6 and whether the program runs full-time or part-time.
- 75% or more report that no family pays, so they do not move the price medians.
- NORC's user guides say the interviewed centers alone are not a valid population. They advise restricting to centers not at a public school (`METH_PUBSCHFLAG = 0`) or imputing the administrative cases (2024 center user's guide, PDF p. 11, as cited in `docs/nsece_2024/survey_design_changes.md`).

Size of the admin centers (`04`, `06`, and `07`, Python re-implementation of `1a`, weighted FTE enrollment, measured before the admin centers had their own staff):

| | 2019 Unpaid | 2019 Low | 2019 High | 2024 Unpaid | 2024 Low | 2024 High |
|---|---|---|---|---|---|---|
| Interviewed centers | 1,452,303 | 1,613,967 | 1,670,810 | 1,287,070 | 1,878,676 | 1,929,731 |
| Admin centers | 126,283 | 5,528 | 885 | 298,430 | 0 | 0 |
| Admin share of sector | 8.0% | 0.3% | 0.1% | 18.8% | 0% | 0% |

- Admin centers by family-pay item, weighted enrollment under age 6 (headcount):

| | Families pay | No family pays | Don't know |
|---|---|---|---|
| 2019 | 13 centers, 12,700 | 469 centers, 166,215 | 1 center, 43 |
| 2024 | 179 centers, 134,898 | 930 centers, 337,032 | 32 centers, 5,164 |

- `main`'s own `1a` on 2019 (run `19_main`, checked 2026-10-29) puts free admin centers in the Unpaid enrollment with no workers, which gives Unpaid 0.0517 (no BA) and 0.0565 (BA) staff per FTE child.

Staff counts in the administrative records (`08_admin_staffing.py`, staff per child enrolled under age 6, weighted by `CB9_METH_WEIGHT`, "used" is the unweighted count of records with valid items):
- 2019: 178 of 483 admin records have all four director staff items for ages 0 to 5 (teacher and aide counts, percent full time). For those 178, the total staff count (`CB9_STAFF_TYPE_TOTAL_NUM`) equals the 0 to 5 classroom staff (ratio 0.999). For interviewed centers the 0 to 5 classroom staff are 53% to 72% of the total.
- 2024: no admin record has the four 0 to 5 items (all −8). All 1,141 have `CB9_STAFF_TYPE_TOTAL_NUM`, and NORC imputed most of them (`CB4_ADMIN_STAFF_IMP = 1`, mismatch item 7).

| Group | 2019 used | 2019 staff per FTE child | 2024 used | 2024 staff per FTE child |
|---|---|---|---|---|
| Admin, total staff count | 412 | 0.113 | 1,141 | 0.120 |
| Admin, 0 to 5 classroom staff FTE | 178 | 0.137 | 0 | none |
| Interviewed public-school, 0 to 5 classroom staff FTE | 685 | 0.202 | 550 | 0.200 |
| Interviewed not public-school, no family pays, 0 to 5 classroom staff FTE | 708 | 0.169 | 772 | 0.230 |
| Interviewed, families pay, 0 to 5 classroom staff FTE | 3,662 | 0.202 | 3,506 | 0.215 |

- Classroom staff FTE counts full-time staff as 1 and part-time staff as 0.5. The admin total count is a headcount, so it is an upper bound on their staff FTE.
- Admin centers report about 0.12 to 0.14 staff per FTE child. Interviewed centers report 0.17 to 0.23. So admin centers staff at about 55% to 80% of the interviewed rate.
- The admin staff count is measured, not implied, so including the admin centers adds their own staff to `L_0` and their own enrollment to `hours_by_sector`. It does not assume that public-school programs staff like interviewed centers.
- The admin records give no BA split. The interviewed public-school BA share is the nearest substitute.

Weighted staff (runs of 2026-11-18): admin centers add 13,340 FTE staff in 2019 (Unpaid 12,842, Low 424, High 74) and 43,479 in 2024 (Unpaid 31,133, Low 8,876, High 3,470).

### Negative non-labor cost for low-priced centers in 2024

Decided on 2026-11-16 (`docs/nsece_2024/decisions.md` decision 7) and agreed at the 2026-11-18 meeting: the model keeps one wage pair for all centers and accepts the negative residual. Wage differences between sectors pass through to prices one for one.

The 2024 Low-priced residual is −$0.45 per child-hour (runs of 2026-11-18) because labor cost uses one wage pair for all centers ($16.80 no-BA, $24.22 BA), while Low-priced centers pay less ($14.25 and $20.40). At their own pair the residual is +$0.27. In 2019 it is +$0.18 at the all-center pair and +$0.61 at its own pair. It is the only negative residual.
- The wage pair is the weighted mean wage of workforce-survey teachers and assistants. The workforce survey covers classroom staff of interviewed centers only, so it has no home-based wages. Home-Based uses the same pair.
- The simulation sets the supplier price as labor cost plus the residual (`P_supply − c(Qd) = delta_0 × cpi_factor`, `3c_run_scenario.R`). With a negative residual, Low-priced labor cost exceeds its price (111% in the 2026-10-29 runs). A 10% wage change then moves that price by 11%.

Sector wage cells (teachers and assistants with known education and a wage, admin centers dropped, unweighted counts of workers, weighted mean hourly wages):

| | 2019 no BA | 2019 BA | 2024 no BA | 2024 BA |
|---|---|---|---|---|
| Unpaid | 418, $13.82 | 390, $26.23 | 642, $20.73 | 544, $30.37 |
| Low | 892, $10.35 | 280, $14.91 | 1,279, $14.25 | 418, $20.40 |
| High | 894, $12.90 | 365, $15.47 | 1,314, $17.62 | 639, $22.06 |

Every cell has at least 280 workers. About 1,000 workers per year have a wage but no sector (no classroom age bin or no usable center price). They enter the all-center wage but would leave the sector wages.

### Calendar cases coded −10

Without a fill, parents with a −10 calendar block count as not working, which understates 2024 parent employment by about 3.5 to 5 points. The missing-hours fill fixes it (mismatch item 3). Only 73% of 2024 households did the weekly calendar, against 94% in 2019, and from June 2024 most got a typical-week question. The wording change alone lowers parent-only care by about 3.4 points. The 2024 survey also puts 64.3% of young children with a working mother, against 59.6% in the March 2024 CPS and 62.9% in the 2024 ACS (check `11`). See `docs/nsece_2024/calendar_and_work_hours.md` and `employment_and_reweighting.md`. The usual-week concept (`impute_usual_week_hours()`) puts calendar and typical-week households on the same week, so typical-week children keep the care they reported, as in 2019.

### Other findings

- John's option studies in `docs/nsece_2024/` quote $5.76 and the 2023 ACS as the setting of his study runs. They are a record of those runs. Each opens with a status note that points here, and `decisions.md` gives the status of each decision.
- Fixed on 2026-11-17: the finalize step printed "There were 50 or more warnings" on `main` and on this branch. All 148 were one message: `4a_finalize_output.R` wrote column 18 of the Excel distribution sheet from `avg_welfare_ecec_burden_level`, which `3d` never creates, so that column was always blank (in `main` since its first commit, no effect on the 2024 work or any model result). The model has no welfare burden level (the welfare effect is a money measure with no cost-based counterpart), so the ECEC burden block now has three columns (baseline, mechanical, total), and the employment columns move from 20–22 to 19–21.

### Mismatches between the two years

Measured on 2026-10-28 on the code of `7b12f29`: `09_definition_checks.py` on the raw files, and `1a` re-run on Bouchet per variant. Weighted figures use the survey weights. "Cells" are center-age cells with enrollment, unweighted.

1. Don't-know payment counted as free in 2019 supply, but not in 2024.
   - Fix (2026-10-28): in 2019, `1a` treats −8 cells of FAMPAY = 3 centers (66 centers) as a missing price. 2024 already follows this rule, and the household side already treats don't know as missing (*Don't-know cost → missing*).
   - In 2019, NORC sets the rate flag `CB9_B1_3A_AGERATE_*_R` to −8 ("No families pay") for every age of a center that answered `B1_3_FAMPAY` = 2 (none pay) or 3 (don't know). `1a` reads −8 as free. In 2024, −8 marks admin cases, so `harmonize_nsece_2024_centers()` sets free status from FAMPAY = 2 only, and don't know becomes a missing price.
   - The two rules agree on 99.3% of 2019 interviewed-center FTE enrollment. The rest is 142 cells and 43,688 weighted FTE children with FAMPAY = 3: 3.0% of interviewed Unpaid Center-Based FTE enrollment.
   - The 66 don't-know centers look like paying centers, not free ones (`10_fix_evidence.py` section E, unweighted shares of centers). 76.8% report tuition revenue (93.3% of paying centers, 9.4% of free centers). 26.0% are for profit (46.1% and 6.5%). 13.9% are public schools (10.7% and 49.6%). In 2024 the 103 don't-know centers are alike: 70.3% report tuition, 48.4% are for profit. They have no posted rate, so a missing price is the only choice that does not invent one.
   - Against `main`: the 2019 Unpaid staff per FTE child-hour goes from 0.0550 to 0.0544 (no BA) and from 0.0611 to 0.0624 (BA), and `L_0` falls 0.4% (no BA) and 0.2% (BA). No other supply parameter changes.
2. Posted rates above $50 per hour.
   - Fix (2026-10-28): weekly rates above $2,000 are missing in both years. They carry their own missing code (−20), so 2019 −2 means only NORC's censoring.
   - The NORC censoring (item 4) works within each time unit, so it leaves outliers in the weekly rate. Cells with a weekly rate above $2,000 ($50 per hour at 40 hours): 38 in 2019 (6 at age 2, 15 at age 3, 17 at age 4, the largest $146,000 per week) and 8 in 2024.
   - They are unit errors, not real rates (`10_fix_evidence.py` section F). All 38 are paying centers (FAMPAY = 1). Most are $2,800 to $3,990 per week, which is $604 to $918 per week if read as a month, and often the same center has the error at several ages. Others read as a year: $48,960 is $942 per week, and $146,000 is $2,808. Some sit next to normal rates of $144 to $230 per week at the other ages of the same center.
   - The public file has only the converted weekly rate, with no reported time unit or raw amount, so the rates cannot be converted back.
   - Against `main`, which uses them: the 2019 High-priced residual falls from $4.72 to $3.32 per child-hour, so the outliers lift it by $1.40 (42%). The 2024 High-priced residual falls from $4.60 to $4.56. The Low-priced residuals move by less than $0.01, and `L_0` by 0.3% or less.
3. 2024 parent work hours missing for calendar code −10.
   - Rule (both years, `1a`): zero calendar hours with D1a yes → forest. No hours record: D1a no → 0, D1a yes → own calendar hours where positive (2024 calendar households, `parent_calendar_hours()`), else forest. The forest is a weighted regression forest (`fill_forest_predict()`, seed base + 1210) fit on working parents with hours, on care hours, income quintile, earner rank, wage band, log pay, log income, parent age, child age, sex, parent count, poverty ratio, region, and urban density.
   - 2024 adult calendar file (`39466-0004`, codes 1 work, 2 school, 3 training, 4 missing per 15-minute block): blocks × 0.25 reproduce NORC's hours for all 3,857 complete calendars. A missing block takes the parent's own work share at the same time of day on other days.
   - The zero is the parent's own answer, not an imputation: a parent with no hours record who answers D1a "no" did no paid work last week. The 2019 pipeline applies the same rule when calendar hours conflict with D1a: parents with positive calendar hours who say they did not work are set to zero (328 parents in 2019, 271 in 2024), because the calendar also counts school, training, and commuting.
   - Monthly pay converts to hourly pay at 2080/12 hours a month, as for the yearly unit (2080 hours).
   - Size of the gap. Without a fill, the share of children under 5 whose mother works (child weights, hours above 0) is 58.85% in 2024. Of 5,598 parents of children under 5 in 2024 (unweighted), 263 have no hours record (4.7%). 11 stay missing, because they have no usable D1a answer.
4. 2019 deletes the censored rates, 2024 keeps them at the cap.
   - Both years use one rule: each reported time unit (hourly, half-day, full-day, weekly, monthly, term, and so on) is censored at the 5th and 95th percentiles of the weekly rates in that unit, for each age. NORC does this "to limit disclosure". 2019 deletes the censored rates (code −2, "Trimmed Value"): 9.0% to 9.5% of positive rates per age. 2024 gives each one the exact cap value of its unit, with no flag (2024 center user's guide p. CB-508).
   - The 2024 caps are therefore visible as pile-ups of one value. Per age, the four largest are the weekly and the monthly caps. Age 3: $130 (115 rates) and $390 (106) per week, $69.04 (63) and $540.82 (62), which are $300 and $2,350 per month. These four hold 9.2% to 10.3% of 2024 positive rates per age, close to the 2019 share. Smaller pile-ups (for example $775 at age 3, 12 rates) are the caps of rarer units.
   - Rule (Anna, 2026-11-06, `fill_censored_rates()` in `1a`, both years): fill each censored rate.
     - The uncensored rates (positive, $2,000 a week or less) have one peak and fit a lognormal closely: quantile-fit R² 0.983 to 0.992 by age, against 0.91 to 0.95 for a normal in dollars.
     - 2024: the caps are known, so a censored (Tobit) lognormal fit uses them. Each censored rate gets the lognormal mean beyond its own cap: below the low cap $2.10 to $2.99 per hour by age, above the high cap $14.48 to $17.29.
     - 2019: only the count of censored rates is known. A quantile fit of the body puts that share in the two tails, and the cuts are the fitted quantiles. Each tail's share is the center-weighted sum of the side model's probabilities below, by age (low 7.3% to 8.5%, high 3.0% to 3.7%, against 2024's observed 6.6% to 8.5% and 2.7% to 4.0%). 2019 rates 4 or more standard deviations above their age's mean (28 to 39 rates per age, $675 to $1,850 a week) are left out of the fit only. The rates stay in the data. The 2024 file re-imputes the time unit of such rates (2024 center user's guide p. CB-508), and 2019 has no such step. Without them, the fit predicts the rates just inside the 2019 high cut within about 3%, as in 2024. Fit sigma 0.42 to 0.51 (2024: 0.49 to 0.53).
     - The tail of each 2019 censored rate comes from a logit fit on the 1,268 censored 2024 rates, where the tail is known: center traits (for profit, public school, Head Start, public pre-K, subsidy revenue, log FTE size), region, urban density, the rate's age group, and the center's own rates at other ages. In 5-fold cross-validation on 2024 (without urban density) it gets the tail right for 88% of rates, against 70% by always guessing low. Filled values: low tail $1.46 to $2.24 per hour, high tail $11.43 to $12.84.
     - Every low-tail mean is below its age-bin median and every high-tail mean above it, so a filled cell lands in Low- or High-priced.
   - Measured 2026-11-06 (`1a` only, runs `19_tail` and `24_tail` against `19_noadm` and `24_noadm`, admin centers dropped in all four):

     | | 2019 before → filled | 2024 before → filled |
     |---|---|---|
     | Low residual ($ per child-hour) | 0.47 → 0.17 | −0.47 → −0.56 |
     | High residual | 3.32 → 3.68 | 4.56 → 4.83 |
     | Low no-BA / BA staff per FTE child-hour | 0.1786 / 0.0350 → 0.1784 / 0.0375 | unchanged |
     | High no-BA / BA | 0.1559 / 0.0758 → 0.1518 / 0.0760 | unchanged |
     | `L_0` no BA / BA, billion staff-hours | 1.481 / 0.588 → 1.600 / 0.642 (+8.0% / +9.1%) | unchanged |

     In 2024 the capped cells already had a sector, so only prices move. No care share changes in either year. In 2024 the fill makes the Low residual more negative, because low-tail centers are cheaper than the cap.
   - Enrolled cells with no price (Anna, 2026-12-08, `fill_unpriced_center_cells()`): an interviewed center-age cell with children and no price (not free) is split between Low and High by the FTE-weighted Low share of the center's other priced cells. A center with no priced cell takes its Low share from a weighted forest on age bin, log children, center traits, family pay, public school, for profit, auspice, and chain. The cell's price stays missing, and its FTE children and staff join the sectors. Sector prices still change: the sector price is an average of age-bin prices weighted by all FTE children in each bin, priced or not, so the filled cells shift weight toward their age bins. `main` leaves these cells out of every sector (15.0% of enrolled children in 2019 and 12.7% in 2024).
5. Admin centers where families pay were outside every sector.
   - Rule (2026-11-12): paying admin centers join Low and High by the fixed Low share of interviewed paying public-school programs (*Administrative-data centers*, step 6). The holdout test of 2026-11-19 and the fill test of 2026-12-08 both keep the fixed share.
   - 2024: 179 centers, 114,999 weighted FTE children (3.0% of interviewed Low- plus High-priced FTE enrollment), plus 32 don't-know centers with 3,366. 2019: 13 centers, 6,762 (0.2%).
   - The 2024 file withholds their price, so the code cannot place them by price. In 2019 most carry a posted rate (6,413 of the 6,762 FTE children), but `1a` uses the same split there. The 2019 admin centers with a posted rate are 86.2% Low-priced (6,413 FTE, mean $3.66 per child-hour). Paying public-school programs, the nearest interviewed match, are 77.9% Low-priced in 2019 ($6.40 mean, 193,793 FTE) and 72.1% in 2024 ($4.79 mean, 138,960 FTE) (`10_fix_evidence.py` section G).
   - Their staffing: 0.1165 staff per FTE child in 2024 (own counts, all 179 valid, headcount × the public-school FTE factor), against 0.1079 for free admin centers. Interviewed Low-priced centers have 0.2594 (no BA plus BA) and High-priced 0.2311. 2019 has 13 centers, 9 with a count, and they take the free admin rate, 0.0991.
6. Free status is center-wide in both years, not by age.
   - The 2019 −8 flag is set for every age of a center, as FAMPAY is. 2024 has no by-age flag. The two years match, so no fix is needed.
7. NORC imputed most 2024 admin staff counts.
   - Rule (Anna, 2026-11-17, settings 2026-12-09): `1a` replaces each 2024 count with `CB9_ADMIN_STAFF_IMP = 1` by a random forest (`ranger`, 500 trees, half the predictors tried at each split, minimum node size 5, center weights, seed 1117) of log(staff per child 0 to 5) on log enrollment 0 to 5, four funding items (federal funds, state funds, the mix of funding sources, and the state or local source of pre-K money), community poverty density, and urban density, fit on the admin centers whose count comes from the records, with out-of-bag smearing. The refit leaves out region: 18 of the 518 reported counts are in the Northeast, compared with 178 of the 623 imputed counts. The 2019 counts are used as reported.
   - 2019 counts look reported. In 2019, 403 of the 469 free admin centers have a valid staff count, and for the 178 records that also carry director items, the count equals the reported classroom staff. The 2019 center file has no imputation flag for the staff count (the 2024 file has `CB4_ADMIN_STAFF_IMP`), and the 2019 user's guide says the administrative data came from district, state, and federal sources, with no imputation of staff counts (checked 2026-10-29 by searching the guide for imputation and reading section 4.2).
   - NORC imputed `CB9_STAFF_TYPE_TOTAL_NUM` for 578 of the 930 free 2024 admin centers (623 of all 1,141). Those 578 report 0.1138 staff per FTE child against 0.1228 for the 352 reported ones. NORC's method: total enrollment 0–5 times the district's staff:student ratio, or 0.11 where no center in the district reported (2024 center user's guide p. CB-156). For large centers that is too high. The imputed counts are not whole numbers, and 437 of the 578 sit at exactly 0.110 staff per enrolled child.
   - Evidence in `10_fix_evidence.py` section J (weighted by center weights):
     - The reported counts are whole numbers, and 92.0% of the imputed counts are not. 75.6% of the imputed centers sit at exactly 0.110 staff per enrolled child (NORC's default ratio), and the other 24.4% got a district ratio.
     - The imputed centers are larger (mean 45.2 FTE children against 30.7) and more often full time (full-time share 0.91 against 0.62). Their region mix also differs: region 3 is 16.7% of imputed and 66.5% of reported centers.
     - Reported staff per FTE child falls with size, from 0.186 in the smallest quarter to 0.088 in the largest. NORC's imputed counts are almost flat: 0.138 to 0.112. In the largest quarter, which holds 234 of the 578 imputed centers, NORC is 28% above the reported centers of the same size.
     - Every imputed center lies inside the reported centers' size range (0.8 to 192.5 FTE children), so the size-based estimates do not extrapolate.
   - In the model run (seed 1117), the refit total is 9.2% below NORC's. NORC's 0.11 applied to the reported programs overstates their total by 10.6%.
   - Size and age, checked on 2026-11-09 (scratch `admin_size_1109.py` and `admin_age_1109.py`, `nsece_evidence/admin1109` on Bouchet, staff per FTE child 0–5, center weights, counts are unweighted centers). Admin centers serve only children 3 to 5 (no 2019 admin record has enrollment under 3). Neither size nor age mix explains their low ratio. In every size band, admin centers report 0.08–0.20 staff per FTE child, 36%–84% of the 0.18–0.45 classroom staff headcount at interviewed public-school centers that also serve only children 3 to 5:

     | Enrolled 0–5 | 2019 admin, total count | 2019 interviewed public school, 3–5 only, classroom headcount | 2024 admin, reported count | 2024 interviewed public school, 3–5 only, classroom headcount |
     |---|---|---|---|---|
     | 0–19 | 0.161 (42) | 0.447 (117) | 0.199 (56) | 0.326 (102) |
     | 20–39 | 0.135 (178) | 0.271 (186) | 0.147 (208) | 0.176 (126) |
     | 40–79 | 0.099 (151) | 0.203 (211) | 0.109 (199) | 0.246 (133) |
     | 80–159 | 0.083 (40) | 0.180 (79) | 0.115 (49) | 0.213 (83) |

     The admin total count is comparable with interviewed classroom headcount, not with interviewed total staff (0.38–0.41, which includes staff outside the 0–5 classrooms): in 2019 the admin total equals the 0–5 classroom count. The data cannot tell whether admin programs staff more leanly or whether their counts leave out staff.

### Fill rule

Every fill follows the fill-test rule of 2026-12-17 (fill-tests skill, which tightens the Affordability-Index rule D180). The scripts are in `src/fill_tests/`: `fill_test_scoring.R` is the shared scorer, `fill_test_lib.R` holds the folds and fitters, and `t_<fill>.R` is one test.

1. Each fill compares its current rule with 4 to 6 alternatives, listed from simplest to most complex.
2. The scores are out of sample. The tests use 5 folds repeated 3 times with seed 76, and each fold holds whole households, centers, or providers. Every aggregate that a rule uses is computed again without the held-out records. Forest settings that are not published are tuned inside the training folds only (minimum node size 5, 10, or 25, by 3 inner folds).
3. Every method is scored on the same eligible rows. A method that leaves an eligible row empty cannot win.
4. The intervals come from one paired bootstrap of the held-out records by household, center, or provider (seed 20261203). The number of draws gives at least 25 draws in each adjusted tail.
5. An alternative replaces the current rule only if (a) the upper bound of its loss minus 0.95 times the current loss is below 0, or (b) the current rule's bias interval excludes 0, the alternative's squared bias is lower, and its loss is not more than 2% higher. Each bound is one-sided at 1 − 0.05/(2k), where k is the number of alternatives. Among the alternatives that qualify, the simplest one wins if the data cannot rank it below the leader. Noisy or inconclusive evidence keeps the current rule.
6. Where the filled values feed a total, each fold also rebuilds that total and reports its error (`agg_mean_abs_rel`, `agg_mean_rel_bias`). The scorer reports this error after it picks a rule and does not use it to block a switch. No fill switched, so no decision rests on it.
7. A sensitivity check reweights the held-out records to resemble the records that the fill really fills, and reports the overlap and the effective sample size.
8. Each fill keeps one rule, with no switches or variants.

Tests planned on 2026-12-17, before any scores. Each test runs on both survey years where the fill runs in both. The current rule is in bold. The loss is the mean absolute error unless the table says otherwise.

| Fill | Masked truth | Loss and weight | Alternatives, simplest first |
|---|---|---|---|
| Parent work hours, missing | Reported weekly hours of parents who worked last week | Hours; household weight | Weighted mean; earner x pay-band cell mean; weighted regression; **forest mean**; tuned forest; average of regression and forest |
| Parent sex, unknown | Parent 1's sex in couples where one parent is the respondent | Error rate; household weight | Parent with fewer work hours is the mother; younger parent is the mother; logistic regression; **forest**; tuned forest; majority of the hours rule, the age rule, and the logistic regression |
| Home-based owner hours | Reported owner hours, listed providers | Hours; provider weight; total check | Weighted mean; regression on 5 core items; **regression on 26 items**; tuned forest; average of regression and forest |
| Home-based helper hours | Reported helper hours, listed providers with helpers | Hours; provider weight x helpers; total check | Same as owner hours, with the owner's hours added |
| Center full-time share, unknown (2024) | Known share at one age, and all ages of a center masked together | Percentage points; center weight x enrollment | Enrollment-weighted mean; center's other ages, else mean; regression without other ages; **regression with other ages**; tuned forest; average |
| Enrolled cells with no price | Low or High sector of priced paying cells, one cell masked and whole center masked | Squared error (shares); center weight x FTE; Low-total check | Weighted Low share; Low share by age bin; center's other cells, else age-bin share; **center's other cells, else forest**; logistic regression; tuned forest |
| 2024 enrollment, whole center unknown | Total children 0-5 of interviewed centers | Children; center weight; total check | Weighted mean; median; auspice cell mean; log regression without smearing; **log regression with Duan smearing**; tuned forest |
| 2024 enrollment age split | Age shares of responding centers | Share points; center weight | Overall mean shares; **auspice mean shares**; tuned forest by age |
| Admin center full-time share (2024) | Child-weighted full-time share of interviewed centers | Share; center weight x children | Weighted mean; offering rule 1 / 0 / 0.5; offering cell means; weighted regression; **forest**; average |
| Admin center Low/High split | Low share of interviewed paying public-school centers | Squared error (shares); center weight x FTE | All paying centers' Low share; **paying public-school share**; logistic regression; tuned forest |
| Admin center staff counts (2024) | Staff per child of admin centers with counts from records | Log staff per child; center weight; total check; reweighted to look like NORC-imputed centers | Weighted mean ratio; log-size regression; weighted regression on all items; **forest (500 trees, half the items, node 5)**; average |
| Admin center staff BA share | BA share of each interviewed public-school center (weighted mean of its workers' degree flags); a center's prediction is the same weighted mean of its workers' predictions | Squared error (shares); center's weighted FTE workers. Latent squared error, minus each center's sampling variance, as a check. Changed 2026-12-18 from absolute error on each worker's 0/1 flag, which rewards predictions pushed toward 0 or 1 | All interviewed centers; **public-school centers with the same payment status**; size-band cells; weighted regression |
| Usual-week hours, 0-hour regular arrangements | Reported hours of regular arrangements | Hours; child weight; checks of the share at 20+ hours and of the hourly price | Type x payment cell mean; type x payment donor draw; weighted regression; forest mean; **PMM on forest**; average |
| Censored posted rates | Uncensored rates censored by the real pattern | Log price; center weight | Cap value; **lognormal tail mean**; empirical tail of the body beyond the cut; gamma tail |
| 2019 censored-rate side | Low or high side of 2024 censored cells | Error rate; center weight | Always low; **logistic regression**; tuned forest |
| 2019 C17 recode | 2024 C17-moved children among eligible children | Squared error; child weight; moved-share check | Hours x payment cells; **calibrated logit**; plain logit; tuned forest |
| Care mix, children with no parent | Care type and hours group of held-out no-parent children | Share error; child weight | Pooled shares; shares by age; **shares by caregiver work**; shares by caregiver work and age |
| ACS caregiver, children with no parent | Grandparent who reports being caregiver (GCRESPON) | Error rate; person weight | **Householder**; cell average; logistic regression; tuned forest |
| Hours and weeks in choices not made (`1b`) | Hours and weeks of units observed in each work state | Hours, weeks; person weight; reweighted to look like units not in that state | State weighted mean; sex x youngest-child cell mean; weighted regression; **forest (1,000 trees, all items, node 5)**; average |

Fills with no true value to score against keep their simple rule: the price wedge for units with no child age (1.0, Harris Eppsteiner's area), caregiver units' own work held at the observed choice, John Iselin's reference-period scalars (his method), the Tax-Data lookup for donors missing from his pool (exact), and the free flag on 2019 FAMPAY = 3 (a definition).

### Fill methods

Results of the tests planned above, run on 2026-12-17 under the fill rule (Bouchet scratch `20261217-filltest/results/`, one CSV per test). Values are 2019 / 2024. Scored units are unweighted counts of the clusters the bootstrap resamples. Losses are weighted as the plan table says. The best alternative is the one with the lowest loss, so its change is selected and optimistic. A negative change is a cut in loss.

| Fill | Current rule | Scored units | Current loss | Best alternative, change | Result |
|---|---|---|---|---|---|
| Parent work hours, missing | Forest mean | 6,342 / 5,125 households | MAE 9.8 / 10.2 hours | Average of regression and forest, −0.6% / −1.2% | Kept: no alternative qualifies |
| Parent sex, unknown | Forest | 4,640 / 4,065 households | Error rate 0.166 / 0.178 | Tuned forest, −1.1% / −0.9% | Kept: no alternative qualifies |
| Usual-week hours, 0-hour regular arrangements | PMM on a forest | 310 / 1,296 households | MAE 12.7 / 11.9 hours | Forest mean, −28% / −26% | Kept: fails the 20+ hours share check |
| Home-based owner hours | Regression on 26 items | 3,767 / 3,368 providers | MAE 7.6 / 7.4 hours | Tuned forest −5.9% / average −2.1% | Kept: no alternative qualifies |
| Home-based helper hours | Regression on 26 items | 1,575 / 1,633 providers | MAE 9.0 / 9.9 hours | Average, −4.1% / −0.4% | Kept: no alternative qualifies |
| Center full-time share, unknown (2024) | Regression with the center's other ages | 5,987 centers | MAE 9.6 points (one age masked), 23.5 points (whole center masked) | Center's other ages −12% (one age only); regression without other ages −7.7% (whole center only) | Kept: no alternative qualifies in both designs |
| Enrolled cells with no price | Center's other cells, else forest | 4,106 / 4,004 centers | MSE 0.073 / 0.085 (one cell), 0.182 / 0.189 (whole center) | Other cells else age bin, +6.1% / +3.1% (one cell) | Kept: no alternative qualifies |
| 2024 enrollment, whole center unknown | Log regression, Duan smearing | 6,087 centers | MAE 33.5 children | Log regression without smearing, −4.7% | Kept: no alternative qualifies |
| 2024 enrollment age split | Auspice mean shares | 5,891 centers | MAE 10.2 points | Tuned forest, −6.2% | Kept: no alternative qualifies |
| Admin center full-time share (2024) | Forest | 5,987 centers | MAE 0.188 | Average, −0.8% | Kept: no alternative qualifies |
| Admin center Low/High split | Paying public-school share | 138 / 108 centers | MSE 0.126 / 0.245 | Tuned forest, +8.6% / −5.4% | Kept: no alternative qualifies |
| Admin center staff counts (2024) | Forest | 518 centers | MAE 0.418 log points of staff per child | Average of forest and regression, −0.7% | Kept: no alternative qualifies |
| Admin center staff BA share | Public-school centers, same payment status | 442 / 364 centers | MSE 0.243 / 0.163 (latent 0.233 / 0.091) | Weighted regression, −17% / −13% (latent −17% / −23%) | Kept: no alternative qualifies |
| Censored posted rates | Lognormal tail mean | 610 / 652 centers | MAE 0.323 / 0.217 log points | Gamma tail, −6.1% / +5.8% | Kept: gamma qualifies in 2019 only |
| 2019 censored-rate side, scored on 2024 cells | Logistic regression | 569 centers | Error rate 0.118 | Tuned forest, −3.0% | Kept: no alternative qualifies |
| 2019 C17 recode, scored on 2024 | Calibrated logit | 255 households | MSE 0.276 | Tuned forest, −6.3% | Kept: no alternative qualifies |
| Care mix, children with no parent | Shares by caregiver work | 198 / 65 households | MSE 0.055 / 0.080 | Pooled shares, +1.3% / −2.7% | Kept: no alternative qualifies |
| ACS caregiver, children with no parent | Householder | 5,389 / 4,412 households | Wrong pick 7.1% / 9.9% | Logistic regression −2.7% (2019), tuned forest −11% (2024) | Kept: winner differs by year, and the sensitivity check picks other rules |
| Hours and weeks in choices not made (`1b`) | Forest by state | 42,926 / 41,116 households (part-time), 130,754 / 133,994 (full-time) | MAE, part-time: 4.7 / 4.7 hours, 8.1 / 7.9 weeks. Full-time: 3.2 / 3.0 hours, 2.0 / 1.8 weeks | Average of regression and forest: +14% / +15% (part-time hours), +14% / +15% (part-time weeks), +10% / +9% (full-time hours), +40% / +43% (full-time weeks) | Kept: the forest wins all eight tests, and no alternative qualifies |

Notes on the results:
- Usual-week hours. The plan sets the share of arrangements at 20+ hours as a required check. That share is weighted by child weight and covers regular arrangements of typical-week households with reported hours. The forest mean puts 13.4 / 13.1 percentage points too many of them at 20+ hours, against +0.5 / −0.6 points for PMM. The forest mean predicts near the middle of the hours, so it has a lower MAE but the wrong share above 20 hours. The same test answers D14: with PMM hours, paid center arrangements land on the right side of the Low/High cut 69% / 71% of the time (child-weighted), and their hourly price is off by 0.51 / 0.56 log points (MAE). The Home-Based ratio-of-totals price is 4.7% too low in 2024. So filled rows (`hours_imputed`) stay out of every price statistic: the cut, the Home-Based supply price, the Other Paid base price, and the price-wedge forests.
- Center full-time share. The rule needs an alternative to qualify under every masking design. Only the center's other ages qualifies with one age masked, and only the regression without other ages qualifies with the whole center masked. The 2019 build reads and harmonizes the 2024 center file to fit its censored-side model, so the 2019 test is the 2024 test: rows, folds, predictions, and weights are identical. The same holds for the two enrollment fills.
- ACS caregiver. Each method picks one adult per household, so each hit is 0 or 1, and the loss is the share of households with a known caregiver where the method picks the wrong adult. A wrong pick is both a missed caregiver and a wrong person named. Every masked truth is 1, so the bias equals minus the loss, and the bias route tests the same measure a second time. The 2019 logit qualified only by that route (7.13% to 6.94%, a cut of 0.2 percentage points or 2.7%). The fill has one rule for both years, and no alternative wins in both. The sensitivity check, weighted to resemble households with no caregiver report, picks the cell rule (2019) and the logit (2024), not the forest.
- Censored posted rates. In 2019 the gamma tail qualifies by the bias route only: the lognormal tail mean is 0.100 log points too low, the gamma tail 0.078 too low, and the upper bound of the 5% cut contrast is just above 0 (0.0013). In 2024 the gamma tail has a 5.8% higher loss and does not qualify. The fill has one rule for both years, so the lognormal tail mean stays. The 2019 test masks cells beyond artificial cuts that copy the real censored share at each age, and it uses the true side of each cell. The gamma tail also gets those cut values as known censoring points, which the 2019 production fill does not have, so the 2019 test favors it.
- Admin center staff counts. No alternative qualifies, but every method, the forest included, overstates staff per child on held-out centers (mean error +0.13 to +0.17 log points). Rebuilt over each fold, the forest's total staff is 5.9% too high, against 0.4% too low for both regressions. This is a finding about the current rule, not a reason to switch under the fill rule.
- Admin center staff BA share. The test scores each interviewed public-school center's BA share, not each worker's 0/1 degree flag (2026-12-18, Bouchet scratch `20261218-bashare/`). The weighted regression has the lowest squared error in both years, but the upper bound of its 5% cut contrast stays above 0 (0.0023 / 0.015), so it does not qualify. The latent check gives the same result. It is only approximate: a center with one interviewed worker adds no sampling variance, so the latent squared errors are too high. All-centers and size-band rules understate the share by 0.27 to 0.31. The sensitivity check picks the regression in 2019 and the current rule in 2024. Its 2019 diagnostics are poor (overlap 0.69, effective sample share 0.27), so the current rule stays.
- Hours and weeks in choices not made. The forest has the lowest loss in all eight tests, 9 to 43 percent below the next method, so no alternative qualifies. The sensitivity check reweights the held-out units to resemble the units not observed in each work state (overlap 0.9996, effective sample share 0.43) and picks the forest too. The full-time tests ran with 16 threads (Bouchet scratch `20261217-filltest/results_mt/`), with the same seeds as the 1-thread runs. Open issue (2026-12-18 code review, not fixed): two of the forest's predictors may leak the answer. The caregiver's hourly wage is earnings divided by hours times weeks, and household income includes the caregiver's earnings. With partner earnings also a predictor, the forest can rebuild a caregiver's own hours times weeks. This flatters the forest in the test, since a held-out unit's wage carries its own hours. It may also pull each prediction toward the caregiver's observed hours: a part-time worker's full-time hours toward the low end, a full-time worker's part-time hours toward the high end. A fix (drop the wage, use household income minus own earnings) changes the tax states and needs a tax-shell rebuild. We have not measured the effect.

Other fills, not in the plan: weekly rates over $2,000 stay missing, the NSECE caregiver picker is the respondent, and an income percentile for tied incomes is the middle of the tie's span. Wages for non-working parents (Heckman with noise) stay open: a holdout of working parents cannot test selection.

Parent sex: the forest trains on couples in which one parent is the respondent and predicts for couples in which neither is (124 couples in 2019, 128 in 2024). Check of 2026-12-09 (Bouchet scratch `sexshift1209/`, 5 folds, seed 76, 500 bootstrap draws):
- The target couples are younger, work less, and have lower incomes. In 2019 no target couple has a reported wage. A classifier tells the two groups apart with an out-of-sample AUC of 0.92 (2019) and 0.71 (2024).
- Weighted to look like the target couples, the forest's masked error rate is 0.161 (2019) and 0.176 (2024), against 0.164 and 0.181 with survey weights.
- A forest trained with those weights is not more accurate (+0.010 and +0.005, intervals include 0) and changes the mother for 9 and 6 target couples.
- The forest keeps its training. The check covers differences in the forest's inputs only. No data show whether sex relates to those inputs differently when neither parent answered.

### Forest settings

Forests that are in the published model (care, employment, and price wedge) keep the published settings (Anna, 2026-12-09). The fill forests added on this branch use settings chosen by the fill rule with the out-of-sample folds of seed 76 and confirmed on seeds 77 to 80 in both survey years (2026-12-09, Bouchet scratch `fill1208/FS1/` and `FS2/`).

| Forest | Trees | Predictors tried per split | Minimum node size |
|---|---|---|---|
| Care forests (`1b`, 50,000-row weighted resample) | replaced by the care-choice chain (Dec 2026) | | |
| Employment (`1b`) | removed (Dec 2026; calibration redesign) | | |
| Usual-week hours (`1a`) | 500 | ranger default | 10 |
| Admin staff counts (`1a`, seed 1117) | 500 | half | 5 |
| Hours and weeks in choices not made (`1b`, seed base + 1213) | 1,000 | all | 5 |
| Other fill forests (`1a`, seeds base + 1208 to 1212) | 500 | ranger default | 10 |
| Price wedge (Harris Eppsteiner's). One model per care type, chosen by household-grouped cross-validation on the 2024 NSECE (`PRICE_WEDGE_SPECS`, Dec 2026). Training rows exclude filled usual-week hours (`hours_imputed`, D14). Home-Based keeps unpaid users at a wedge of 0 | 500 | Low-Priced Center 1, Home-Based 2, Other Paid 2 (High-Priced Center: weighted quantiles within income terciles, no forest) | about 20 (Low-Priced Center), 40 (Home-Based), 160 (Other Paid) original price records per leaf: `ceiling(k * 50000 / n)` resampled rows |

The settings test favored larger nodes for the care forests (square-root predictors, minimum node size 8,000, 4,000 for one child with two parents) and the employment forest (all 11 predictors, minimum node size 100). Those settings spread the care forests' probabilities more evenly across choices, which made families respond more to large price cuts, so they were not adopted. The price wedge forests' result (pinball loss down 25% to 45% at square-root predictors and a minimum node size of 8,000 to 16,000) went to Harris.

### Aging backtest

The model ages its base-year ACS to each projection year. Aging the processed 2019 ACS to 2024 with the model's own functions (`age_demographics`, `age_economics`, `age_spm_units`, and the employment-rate targets) and comparing it with the processed 2024 ACS (2026-12-08, full ACS sample, Bouchet scratch `fill1208/AG/`):

- Since the tax shells replaced the tax donors (2026-12-10), each return's wages and self-employment income grow with hourly wages and its other amounts with Tax-Data's growth per return, so the AGI and MAGI rules in this check no longer apply.
- Growth factors at the time of the check: parent earnings and hourly earnings, and the work-choice changes in AGI and MAGI, grow with hourly wages. Parent-unit AGI and MAGI grow with GDP per capita. Tax-unit AGI and MAGI grow with hourly wages. Household income is not aged (Harris Eppsteiner, 2026-12-10), because no step after aging uses it. The backtest below compared it with the CPI.
- Realized 2019 to 2024 growth: median hourly earnings of working parents 1.300 (assumed 1.294). Median parent-unit AGI 1.368 (assumed GDP per capita 1.317). Median tax-unit AGI 1.301. Median household income 1.255 (assumed CPI 1.227).
- Weighted counts, aged 2019 against real 2024: children under 5 −0.3% (−1.3% to +0.8%), parent units with a child under 5 +8.2%, married parents +1.3%. Real parent units with a child under 5 fell 4.9% from 2019 to 2024, while the aged weights grow them 2.9%.
- Employment rates (8 sex-by-age groups): mean absolute rate difference 0.0059 (0.0038 to 0.0103).

Open items:
1. Parent-unit weights grow while real parent units fell. Aged weights overstate parent units by 8.2%.
2. GDP per capita for parent earnings, and observed 2019 rates times the employment factor for employment rates, are 5% better at the point estimate, but their difference intervals include 0.
3. Not tested: SPM resources, thresholds, and the poverty rate. The 2024 ACS has no SPM variables, so 1b writes no 2024 SPM units.

The 2019 and 2024 tax crosswalks come from different John Iselin runs, and the 2024 ACS takes all its AGI from the crosswalk.

### Policy median check

The demand-policy income tests divide a family's AGI by the model's median income for a family of four, scaled by family size. The median is the weighted median AGI of four-person filers over all returns in that year's tax file, including married-filing-separately returns, as in the published model (Harris Eppsteiner, 2026-12-10: the policies the model represents test AGI, a legal concept).

The check compares the median with the published figures that the programs use (2026-12-10, the tax donors of that date, `2026120911_acs_puf_v10`, Bouchet scratch `md1210/med.out`). The weighted median AGI of four-person filers is $79,415 in 2019, $105,658 in 2024, and $114,274 in 2026. The 2026 value matches the log of the 1% test runs. Dropping married-filing-separately returns would raise each median by about 1 percent ($80,495, $107,026, and $115,449).

| Year | Published median | Model gap |
|---|---|---|
| 2019 | HHS FFY2020, US, $86,363 | -8.0% |
| 2019 | Census B19119, 2019, $99,048 | -19.8% |
| 2024 | HHS FFY2024, US, $104,888 | +0.7% |
| 2024 | HHS FFY2025, US, $114,425 | -7.7% |
| 2024 | Census B19119, 2024, $125,454 | -15.8% |
| 2026 | HHS FFY2026, US, $119,584 | -4.4% |
| 2026 | Census B19119, 2025, $131,352 | -13.0% |

The AGI median is below every published figure except HHS FFY2024, which uses 2017-2021 ACS income in 2021 dollars and so lags 2024 income. Census B19119 is the money income of four-person families, which includes income that AGI leaves out. HHS publishes no US figure for FFY2019, so the 2019 HHS comparison uses FFY2020.

### NSECE and ACS overlap check

The care-choice and price forests learn from NSECE families, and the model applies them to ACS families. A classifier forest that tells NSECE from ACS records, scored by out-of-sample AUC (5 folds, seed 76), measures how far the ACS families fall outside the NSECE training data. An AUC above 0.6 means the forests extrapolate for part of the ACS. A standardized mean difference above 0.1 or a category gap above 5 percentage points becomes an open item.

Result (2026-12-08, full ACS sample, weighted, Bouchet scratch `fill1208/OV/`). The care forest's data are children under 5, one row per child: 5,745 NSECE and 154,944 ACS rows in 2019, and 3,933 and 147,718 in 2024. The price forests' data are NSECE paid-price child-provider records (1,576 in 2019, 1,159 in 2024) and ACS parent units (123,443 and 118,039).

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

The open items are:

1. The care forest's one-parent groups are above 0.6 in both years. In one-child, one-parent units, a grandparent lives in the household for 40% of ACS children and for 21% (2019) or 23% (2024) of NSECE children. The mean caregiver age is 33.5 in the ACS and 31.1 in the NSECE in 2019, and 35.1 and 31.9 in 2024. The likely cause is that 1b puts ACS children with no parent into one-parent units, usually with a grandparent as caregiver. The check did not separate that rule from a definition difference.
2. The price forests are above 0.6 in both years. Income percentile drives 66% to 68% of the classifier. Its standardized mean difference is +0.56 in 2019 and +0.60 in 2024, and +1.14 and +1.26 for high-priced centers (NSECE mean percentile 78 to 81, ACS 49). NSECE price records come from paid-care users, who have higher incomes and more often two parents. The ACS side is all parent units. In both years, 13% of ACS weight falls below the NSECE 1st percentile of propensity, and 93% (2019) and 97% (2024) of ACS weight falls in cells with fewer than 30 NSECE price records.
3. In 2019, caregiver age (standardized mean difference -0.110) and caregiver employment "none" (47.0% NSECE, 38.6% ACS) pass the line. The employment gap does not affect results, because the model sets that column to each employment choice. Nothing passes the line in 2024.

### Open items

1. What `L_0` is anchored to. Decided on 2026-11-19 (Anna): `L_0` stays the provider-side NSECE workforce.
   - The gap. `2a` fits demand at the survey wages and never reads `L_0`, and nothing rescales it. In the 2019 base year (2026-11-17, cluster `nsece_evidence/l0_1117`, job 33684093), labor demanded was 80.7% of the NSECE `L_0` without a BA and 72.8% with a BA, so the solved wage is 5.2% and 14.7% below the survey wage, and solved prices 3.6% to 7.2% below the calibration prices.
   - The wage relative to baseline under a policy is (L_policy / L_baseline)^(1/e), which does not involve `L_0` directly. But `L_0` sets the baseline wage and prices, and with them the labor share of each price and the prices families face, so policy results depend on it.
2. Sector-specific wages for the center labor cost. Closed: the model keeps one wage pair (*Negative non-labor cost for low-priced centers in 2024*).
3. Tax units, AGI, and SPM (*Base year → 2024: ACS* has the background). `1b` reads `raw_data/ACS/v1/2024/ipums_usa.csv` (extract 36, config key `ACS-2024`) and needs a tax-unit crosswalk beside it, because IPUMS has not released `TAXID`, `ADJGINC`, or the six SPM variables for 2024.
   - Both years use the Affordability-Index units and AGI (`Budget-Lab-Yale/Affordability-Index`), so both years rank families on one AGI measure (Anna, 2026-11-09 for 2024, 2026-11-20 for 2019). The team agreed that John Iselin's ACS processing for the affordability project (tax units, dependent-claiming rules, income adjustments) supplies the model's tax units. The crosswalks and tax shells come from his `R1_census` files, implicate 1 (his decision D192, promoted 2026-12-12). `R1_census` is `V10_census` (his decision D191, on Tax-Simulator `41ab251`) with one change: a unit that reports retirement income draws only donors with a pension or an IRA distribution. Units use the `household_tax` claim rule (children go to the unit that lowers the household's federal income tax most). `src/misc/make_tax_unit_crosswalk.R` writes the 1b crosswalk. The converter adds the two rows of a married couple filing separately before it builds the unit AGI, and it writes the return's filing status (`mars`). 1b uses that status for each unit (previously ACS marital status, still used for units with no return). A couple filing separately gets no CDCTC. A married couple living together may also file two unmarried returns, single and single or head of household (his decision D67, about 6 percent of these couples). The converter adds those two returns as well and writes the unit as joint (`mars` 2), because 1b keeps the couple in one unit. The tax shells compute taxes on the two returns apart, for both kinds of couple (README, *Tax shells*). Separate returns in `V10_census` (weighted): 5.25 million in 2019 and 5.94 million in 2024, of which 1.35 million and 1.46 million have dependents (Bouchet scratch `mfs1209/mfs.out`).
   - `check_tax_inputs_current()` stops a run when any of John's files is newer than the crosswalks and tax shells (`--allow-old-tax-inputs` turns the stop into a warning). Rebuild the crosswalks and tax shells when John updates his files.
   - 2019 check against the Census crosswalk and IPUMS `ADJGINC` (weighted unless unweighted):

     | | Affordability-Index units, ACS AGI | Affordability-Index units and AGI |
     |---|---|---|
     | Persons in the same unit (unweighted) | 89.3% | 89.3% |
     | Parents of a child under 5 in the same unit | 88.9% | 88.9% |
     | Parents: AGI in the same decile | 98.6% | 69.1% |
     | Parents: AGI within $1,000 | 99.4% | 21.7% |

     The Affordability-Index AGI averages 14% above `ADJGINC` (parents and all persons). It is built from IRS donor returns aligned to IRS state totals, and `ADJGINC` is a Census model on ACS income, so the gap is a difference of measure, not an error in either.
   - Provenance check, 2026-11-09 (`ai1109/prov.R`, `same.R`): the federal files ran on the Tax-Simulator commit in `config/income/tax_simulator_pin.csv`, under baseline law. The units are reproducible: the `tax_units` stage rerun on GitHub `main` gives the same unit and the same role for every person in both years. Pipeline changes and reruns belong to the Affordability-Index repo.
4. Run a 1% smoke test on 2024 (no `-d` or `-c`). Done: it passed on the Affordability-Index crosswalk (job 32703540).
5. Revenue per added child, counted apart from the residual. Closed on 2026-11-20 (Anna): no source for public revenue per enrolled child, so the residual keeps that revenue as a fixed amount per child-hour.
6. Restricted-use household roster, to set the sex of parents who are not the respondent. Closed on 2026-11-20: the team has no access to it.
