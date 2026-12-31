#------------------------------------------------------------------------------
# smooth_phaseout.R
#
# Demand-side policy: cliff-free variant of the Murray-Kaine universal
# subsidy (see universal.R). Free care at or below 75% of median income;
# above the threshold, the family copay is a constant rate applied to income
# ABOVE the threshold rather than tiered rates applied to total income:
#
#   copay(income) = COPAY_PHASEOUT_RATE * max(0, income - 0.75 * median_income)
#
# Properties (vs universal.R):
#   - Copay is exactly $0 at the free-care threshold, so out-of-pocket cost
#     is CONTINUOUS in income (universal.R jumps at 75%/100%/125% of median
#     because each tier rate applies to total income)
#   - The subsidy phases out smoothly to zero on its own once the copay
#     exceeds the cost of care -- no upper eligibility limit or cliff
#   - Same work requirement and paid-sector coverage as universal.R, so
#     differences isolate the copay schedule
#
# COPAY_PHASEOUT_RATE is calibrated so the policy's FY2026-2035 net budget
# effect matches the universal policy's ten-year score under the same data
# vintages (full ACS sample, n=1 draws, phase_in_years=5, 2026:2035):
#   universal:              -$818.5B  (run 202607162316)
#   smooth_phaseout 0.1157: -$819.5B  (run 202607170035; 0.12% from target)
# Verified full-sample bracket puts the exact crossing at X ~= 0.116.
# Calibrated 2026-07-17 via secant search at 1% sample (--baseline-interface
# iterations) with full-sample verification.
#
# Per-child subsidies: the copay is a family amount. It is allocated between
# a pair's two children by their shares of subsidizable (paid market) cost,
# so each child's subsidy is the family subsidy times that share.
#------------------------------------------------------------------------------



do_demand_policy <- function(parent_units_df, catalog, P, n_children,
                             agi_matrix, taxes_matrix, gross_ecec_cost_matrix,
                             child1_cost_matrix = NULL, child2_cost_matrix = NULL) {

  #----------------------------------------------------------------------------
  # Computes demand-side subsidies under the smooth-phaseout policy.
  #
  # The policy provides:
  #   - Free care for families at or below 75% of median income
  #   - Above the threshold, copay = COPAY_PHASEOUT_RATE * (income - threshold),
  #     a continuous schedule with no cliffs and no upper eligibility limit
  #   - Work requirement: all parents must be employed (pt or ft)
  #
  # Parameters:
  #   - parent_units_df (tibble): Parent unit data with median_income column
  #   - catalog (tibble): Choice catalog from get_choice_catalog()
  #   - P (dbl[4]): Price vector for 4 market sectors
  #   - n_children (int): Number of children (1 or 2)
  #   - agi_matrix (matrix): n_units x n_choices AGI values
  #   - taxes_matrix (matrix): n_units x n_choices pre-care tax liability values
  #   - gross_ecec_cost_matrix (matrix): n_units x n_choices care costs
  #   - child1_cost_matrix (matrix): n_units x n_choices child 1 care costs
  #   - child2_cost_matrix (matrix): n_units x n_choices child 2 care costs
  #
  # Returns:
  #   list(child1, child2): n_units x n_choices subsidy amounts by child
  #   (child2 NULL for one-child units); see the end of the function for how
  #   the family copay is allocated between the children
  #----------------------------------------------------------------------------

  # Free-care threshold shared with universal.R (Murray-Kaine)
  FREE_CARE_THRESHOLD <- 0.75   # <= 75% of median income = free care

  # Copay rate on income ABOVE the threshold. Calibrated so the ten-year
  # fiscal cost matches the universal policy's score.
  COPAY_PHASEOUT_RATE <- 0.1157

  # Median income (by family size, stored in parent_units_df)
  median_income <- parent_units_df$median_income

  n_units <- nrow(parent_units_df)
  n_choices <- nrow(catalog)

  # Secondary parent work requirement (for two-parent families)
  # TRUE if single parent, at work last week, or has job but absent from it
  # (built in prepare_parent_units())
  secondary_works <- parent_units_df$secondary_works

  # Paid care sectors eligible for subsidy (sectors 2, 3, 4)
  is_paid_care <- function(sector_id) {
    !is.na(sector_id) & sector_id %in% c(2, 3, 4)
  }

  employment_choices <- catalog$employment_choice

  # Precompute eligibility and copay caps for working states ('none' is ineligible)
  precomputed <- list()
  for (emp in c('pt', 'ft')) {
    choice_indices <- which(employment_choices == emp)
    if (length(choice_indices) == 0) next

    agi <- agi_matrix[, choice_indices[1]]

    # Smooth phaseout: copay applies only to income above the free-care
    # threshold, so the schedule is continuous at the threshold (copay = 0)
    income_above_threshold <- pmax(0, agi - FREE_CARE_THRESHOLD * median_income)

    precomputed[[emp]] <- list(
      agi = agi,
      is_eligible = secondary_works,
      max_family_contribution = COPAY_PHASEOUT_RATE * income_above_threshold
    )
  }

  # Subsidizable care cost by child (n_units x n_choices). Only paid market
  # care (sectors 2-4) counts; unpaid and Other Paid stay 0.
  sub_cost1 <- matrix(0, nrow = n_units, ncol = n_choices)
  c1_paid <- is_paid_care(catalog$child1_market_sector_id)
  sub_cost1[, c1_paid] <- child1_cost_matrix[, c1_paid]
  sub_cost <- sub_cost1
  if (n_children == 2) {
    sub_cost2 <- matrix(0, nrow = n_units, ncol = n_choices)
    c2_paid <- is_paid_care(catalog$child2_market_sector_id)
    sub_cost2[, c2_paid] <- child2_cost_matrix[, c2_paid]
    sub_cost <- sub_cost1 + sub_cost2
  }

  # Fill in subsidies for eligible working families ('pt' and 'ft' only;
  # 'none' fails the work requirement so those columns stay 0).
  # Subsidy = max(0, cost - min(cost, copay cap)).
  subsidy_matrix <- matrix(0, nrow = n_units, ncol = n_choices)
  for (emp in c('pt', 'ft')) {
    cols <- which(employment_choices == emp)
    elig <- which(precomputed[[emp]]$is_eligible)
    if (length(cols) == 0 || length(elig) == 0) next

    cost <- sub_cost[elig, cols, drop = FALSE]
    cap <- precomputed[[emp]]$max_family_contribution[elig]
    subsidy_matrix[elig, cols] <- pmax(0, cost - pmin(cost, cap))
  }

  # Subsidy by child. The copay cap is a family amount; the family's copay
  # min(cost, cap) is allocated between the children by their shares of
  # subsidizable cost, so each child's subsidy is the family subsidy times
  # its share (a child in unpaid or Other Paid care gets none). The two
  # children's subsidies add up to the family subsidy exactly.
  if (n_children == 1) {
    return(list(child1 = subsidy_matrix, child2 = NULL))
  }
  split_subsidy_by_cost(subsidy_matrix, sub_cost1, sub_cost2)
}
