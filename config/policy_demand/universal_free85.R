#------------------------------------------------------------------------------
# universal_free85.R
#
# Demand-side policy implementing the Child Care for Working Families Act
# ("Murray-Kaine"), the flagship progressive-Democrat childcare proposal.
#
# Key policy parameters:
#   - Universal eligibility: NO income cap (unlike BBBA/CCDBG)
#   - Free care threshold: 85% of State Median Income (SMI); variant of universal.R, which uses 75%
#   - Graduated copay structure:
#     * 85-100% SMI: 2% of AGI
#     * 100-125% SMI: 4% of AGI
#     * 125-150% SMI: 7% of AGI
#     * Above 150% SMI: 7% of AGI (capped maximum)
#   - Work requirement: All parents must be employed (primary caregiver working,
#     and in two-parent families, secondary parent must also be working)
#
# Simplifications for this model:
#   - The income test is on AGI. "SMI" here is a national median: median AGI
#     of 4-person filers (all returns, from the tax shells), scaled by family
#     size (prepare_year_context()). The model has no state-level variation
#   - Universal pre-K component not explicitly modeled (captured implicitly
#     through sector composition)
#   - "True cost of quality" provider payments handled separately via
#     supply-side policy if desired
#
# Reference: S.1354 / H.R.2976 (118th Congress)
#            Child Care for Working Families Act of 2023
#            Lead sponsors: Sen. Murray (D-WA), Sen. Kaine (D-VA)
#
# Per-child subsidies: the copay is a family amount. It is allocated between
# a pair's two children by their shares of subsidizable (paid market) cost,
# so each child's subsidy is the family subsidy times that share.
#------------------------------------------------------------------------------



do_demand_policy <- function(parent_units_df, catalog, P, n_children,
                             agi_matrix, taxes_matrix, gross_ecec_cost_matrix,
                             child1_cost_matrix = NULL, child2_cost_matrix = NULL) {

  #----------------------------------------------------------------------------
  # Computes demand-side subsidies under Murray-Kaine policy.
  #
  # The policy provides:
  #   - Free care for families at or below 85% of median income
  #   - Graduated copay structure for families above 85%:
  #     * 85-100% SMI: 2% of AGI
  #     * 100-125% SMI: 4% of AGI
  #     * 125-150% SMI: 7% of AGI
  #     * Above 150% SMI: 7% of AGI
  #   - NO upper income eligibility limit (universal affordability guarantee)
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

  # Policy parameters from Murray-Kaine bill (S.1354, 118th Congress)
  # Graduated copay structure:
  FREE_CARE_THRESHOLD <- 0.85  # <= 85% SMI = free care (variant; universal.R uses 75%)
  TIER_1_THRESHOLD    <- 1.00  # 85-100% SMI = 2% copay
  TIER_2_THRESHOLD    <- 1.25  # 100-125% SMI = 4% copay
  TIER_3_THRESHOLD    <- 1.50  # 125-150% SMI = 7% copay
  # Above 150% SMI = 7% copay (capped maximum)

  COPAY_RATE_TIER_1   <- 0.02  # 2% for 85-100% SMI
  COPAY_RATE_TIER_2   <- 0.04  # 4% for 100-125% SMI
  COPAY_RATE_TIER_3   <- 0.07  # 7% for 125-150% SMI
  COPAY_RATE_MAX      <- 0.07  # 7% for >150% SMI

  # Median AGI by family size (stored in parent_units_df)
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
    income_ratio <- agi / median_income

    # Murray-Kaine graduated copay structure (NO upper eligibility limit)
    copay_rate <- ifelse(
      income_ratio <= FREE_CARE_THRESHOLD, 0,
      ifelse(income_ratio <= TIER_1_THRESHOLD, COPAY_RATE_TIER_1,
      ifelse(income_ratio <= TIER_2_THRESHOLD, COPAY_RATE_TIER_2,
      ifelse(income_ratio <= TIER_3_THRESHOLD, COPAY_RATE_TIER_3,
      COPAY_RATE_MAX))))

    precomputed[[emp]] <- list(
      agi = agi,
      is_eligible = secondary_works,
      max_family_contribution = copay_rate * pmax(0, agi)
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
