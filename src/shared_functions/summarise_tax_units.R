#------------------------------------------------------------------------------
# summarise_tax_units.R
#
# One row per tax unit from the person-level ACS records: weight, filing
# status, dependents, filer flag, and the unit-level crosswalk values.
#
# Called from: 1b (run_acs_processing)
#------------------------------------------------------------------------------



summarise_tax_units <- function(acs) {

  #----------------------------------------------------------------------------
  # Tax-unit summary of the ACS person records, one row per (hh_id,
  # tax_unit_id), sorted by them.
  #
  # Filing status: the unit's return status from the crosswalk (mars 1-4;
  # married couple living together may file separately -> 3, no CDCTC; two
  # unmarried returns -> 2 (converter); spouse elsewhere may file jointly ->
  # 2). With no return or another crosswalk: ACS marital status, then head of
  # household with anyone under 18, else single. premium_tier is per return on
  # two-return units, so the filers' tiers are added up for the unit.
  #
  # Same values as the grouped summarise() it replaces (unit tests hold the
  # two identical), which evaluated case_when(), if_else() and coalesce() once
  # per tax unit: 1.7 million groups, about 18 minutes, 60 percent of ACS
  # processing. Here the per-person pieces are computed once for all rows and
  # added up by unit with data.table. The two statistics whose last digit
  # could depend on how they are accumulated (the mean weight and the sum of
  # premium tiers) are still computed with mean() and sum() unit by unit, for
  # units with more than one person.
  #
  # Params:
  #   - acs (df): Person records with hh_id, tax_unit_id, PERWT, mars, MARST,
  #       AGE, is_primary_or_spouse, magi, agi_wages, acs_wages_box1,
  #       n_returns, premium_tier
  #
  # Returns: (tibble) hh_id, tax_unit_id, tax_unit_weight, filing_status,
  #   n_dep_u13, n_u18, filer, magi, agi_wages, acs_wages_box1, n_returns,
  #   premium_tier
  #----------------------------------------------------------------------------

  # Units and their order as group_by() defines them
  grouped <- acs %>%
    select(hh_id, tax_unit_id) %>%
    group_by(hh_id, tax_unit_id)
  keys <- group_keys(grouped)

  # Per-person pieces
  has_return <- acs$mars %in% 1:4
  is_filer   <- coalesce(acs$is_primary_or_spouse, 0L) == 1L
  persons <- data.table(
    unit           = group_indices(grouped),
    PERWT          = acs$PERWT,
    has_return     = has_return,
    return_status  = if_else(has_return, as.numeric(acs$mars), -Inf),
    married        = acs$MARST %in% 1,
    under_18       = acs$AGE < 18,
    under_13       = acs$AGE <= 12,
    is_filer       = is_filer,
    magi           = acs$magi,
    agi_wages      = acs$agi_wages,
    acs_wages_box1 = acs$acs_wages_box1,
    n_returns      = acs$n_returns,
    premium_tier   = acs$premium_tier,
    filer_premium  = if_else(is_filer, acs$premium_tier, 0)
  )

  units <- persons[, .(
    n_persons      = .N,
    weight_first   = PERWT[1L],
    any_return     = max(has_return),
    return_status  = max(return_status),
    any_married    = max(married),
    n_u18          = sum(under_18),
    n_u13          = sum(under_13),
    any_filer      = max(is_filer),
    magi           = magi[1L],
    agi_wages      = agi_wages[1L],
    acs_wages_box1 = acs_wages_box1[1L],
    n_returns      = n_returns[1L],
    premium_first  = premium_tier[1L],
    premium_filers = filer_premium[1L]
  ), keyby = unit]
  stopifnot(identical(units$unit, seq_len(nrow(keys))))

  # Mean weight and filers' premium tiers of units with several persons, with
  # mean() and sum() on each unit's values (a one-person unit's are its own)
  unit_mean <- function(x) mean(x)
  unit_sum  <- function(x) sum(x)
  several <- units$unit[units$n_persons > 1L]
  if (length(several) > 0) {
    exact <- persons[unit %in% several,
                     .(weight = unit_mean(PERWT), premium = unit_sum(filer_premium)),
                     keyby = unit]
    stopifnot(identical(exact$unit, several))
    units[several, `:=`(weight_first = exact$weight, premium_filers = exact$premium)]
  }

  tibble(
    hh_id           = keys$hh_id,
    tax_unit_id     = keys$tax_unit_id,
    tax_unit_weight = units$weight_first,
    filing_status   = case_when(
      units$any_return == 1L  ~ units$return_status,
      units$any_married == 1L ~ 2,
      units$n_u18 > 0         ~ 4,
      TRUE                    ~ 1
    ),
    n_dep_u13      = pmin(3, units$n_u13),
    # The legacy tax-unit field "filer" indicates the presence of a primary or spouse.
    n_u18          = units$n_u18,
    filer          = as.integer(units$any_filer == 1L),
    # MAGI, wage parts of crosswalk AGI (unit-level)
    magi           = units$magi,
    agi_wages      = units$agi_wages,
    acs_wages_box1 = units$acs_wages_box1,
    n_returns      = units$n_returns,
    premium_tier   = if_else(coalesce(units$n_returns, 0L) > 1L, units$premium_filers, units$premium_first)
  )
}
