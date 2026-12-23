#------------------------------------------------------------------------------
# test_assign_primary_care.R
#
# assign_primary_care() (each NSECE child's primary care arrangement, all
# children at once) against the per-child block it replaced in 1a, on data
# that reaches every branch of the rules.
#------------------------------------------------------------------------------



old_assign_primary_care <- function(children, providers, category_priority) {

  #----------------------------------------------------------------------------
  # The block of 1a at 9ca1db5 (one pipeline per child through
  # group_modify()), verbatim.
  #
  # Params: as assign_primary_care()
  #
  # Returns: (tibble) hh_id, child_id, ecec_choice, hours
  #----------------------------------------------------------------------------

  children %>%

    # Bring in provider rows (if any) for each child
    left_join(
      providers %>% mutate(has_provider_info = 1L),
      by = c('hh_id', 'child_id')
    ) %>%
    group_by(hh_id, child_id) %>%
    group_modify(~{
      df   <- .x
      prov <- df %>% filter(has_provider_info == 1L)

      # Hours by category from usable rows only
      category_hours <- prov %>%
        filter(
          regular == 1,
          !is.na(ecec_choice),
          hours > 0
        ) %>%
        group_by(ecec_choice) %>%
        summarise(hours = sum(hours), .groups = 'drop')

      # No regular arrangement -> non-regular rostered provider w/ 5+
      # child-calendar hours counts, at its calendar hours (Anna,
      # 2026-11-23). 2024 calendar Parent Only children under 5 w/ a
      # working primary caregiver: 22-27% of hours w/ all parents away
      # are w/ a rostered provider; half of those not regular, nearly all
      # Other Unpaid (archive npcg1123 pocal.R, poprov.R)
      if (nrow(category_hours) == 0 && 'cal_hrs' %in% names(prov)) {
        category_hours <- prov %>%
          filter(
            regular == 0,
            !is.na(ecec_choice),
            cal_hrs >= 5
          ) %>%
          group_by(ecec_choice) %>%
          summarise(hours = sum(cal_hrs), .groups = 'drop')
      }

      if (nrow(category_hours) > 0) {

        # Borowsky method: privilege paid over unpaid (priority first), then hours as tie-break
        return(
          category_hours %>%
            mutate(priority = match(ecec_choice, category_priority)) %>%
            arrange(priority, desc(hours)) %>%
            slice(1) %>%
            select(ecec_choice, hours)
        )
      } else {

        # No usable rows; decide NA vs Parent Only
        if (nrow(prov) == 0) {
          return(tibble(ecec_choice = 'Parent Only', hours = 0))
        }

        # Provider rows exist, but are all NA in key fields -> NA bucket
        all_na_keys <- all(is.na(prov$regular) | is.na(prov$ecec_choice))
        if (all_na_keys) {
          return(tibble(ecec_choice = NA, hours = NA))
        }

        # Otherwise: there were defined rows, just not regular>0/hours>0 -> Parent Only
        return(tibble(ecec_choice = 'Parent Only', hours = 0))
      }
    }) %>%
    ungroup()
}



make_care_rows <- function(n_children = 600, seed = 21, integer_hours = FALSE, with_calendar = TRUE) {

  #----------------------------------------------------------------------------
  # Children and provider rows covering: no provider, one or several regular
  # arrangements (several rows in one category, several categories), zero
  # and missing hours, missing regular flag, missing category, non-regular
  # providers with and without calendar hours, and a category outside the
  # priority list.
  #
  # Params:
  #   - n_children (int): children
  #   - seed (int): random seed
  #   - integer_hours (logical): hours as integers
  #   - with_calendar (logical): include the cal_hrs column
  #
  # Returns: (list) children, providers
  #----------------------------------------------------------------------------

  set.seed(seed)
  categories <- c('K-8', 'High-Priced Center-Based', 'Low-Priced Center-Based', 'Unpaid Center-Based',
                  'Home-Based', 'Other Paid', 'Other Unpaid')
  children <- tibble(hh_id = rep(seq_len(n_children / 2) * 1000 + 0.5, each = 2), child_id = rep(3:4, n_children / 2),
                     child_weight = runif(n_children, 50, 150))[sample(n_children), ]
  n_prov <- sample(0:4, n_children, TRUE, prob = c(0.25, 0.3, 0.25, 0.15, 0.05))
  providers <- tibble(
    hh_id = rep(children$hh_id, n_prov), child_id = rep(children$child_id, n_prov)
  ) %>%
    group_by(hh_id, child_id) %>%
    mutate(provider_id = row_number()) %>%
    ungroup()
  m <- nrow(providers)
  providers <- providers %>%
    mutate(
      regular     = sample(c(1, 0, NA), m, TRUE, prob = c(0.6, 0.3, 0.1)),
      ecec_choice = sample(c(categories, 'Summer Camp', NA), m, TRUE, prob = c(rep(0.12, 7), 0.04, 0.12)),
      hours       = sample(c(0, 2.5, 7.25, 10, 19.9, 20, 31.5, 40, NA), m, TRUE),
      cal_hrs     = sample(c(0, 4.9, 5, 12.5, 30, NA), m, TRUE)
    )
  if (integer_hours) providers$hours <- as.integer(round(providers$hours))
  if (!with_calendar) providers$cal_hrs <- NULL
  list(children = children, providers = providers[sample(m), ], categories = categories)
}



test_that('primary care arrangement equals the per-child code it replaced', {
  for (case in list(list(), list(integer_hours = TRUE), list(with_calendar = FALSE), list(seed = 22, n_children = 200))) {
    d <- do.call(make_care_rows, case)
    old <- old_assign_primary_care(d$children, d$providers, d$categories)
    new <- assign_primary_care(d$children, d$providers, d$categories)
    expect_identical(new, old)

    # Every branch is reached
    expect_true(any(is.na(old$ecec_choice)))
    expect_true(any(old$ecec_choice == 'Parent Only', na.rm = TRUE))
    expect_gt(length(unique(old$ecec_choice)), 6)
  }

  # A category outside the priority list wins only when it is the child's only one
  d <- make_care_rows()
  out <- assign_primary_care(d$children, d$providers, d$categories)
  camp <- out %>% filter(ecec_choice == 'Summer Camp')
  expect_gt(nrow(camp), 0)
  usable <- d$providers %>%
    semi_join(camp, by = c('hh_id', 'child_id')) %>%
    filter(regular == 1, !is.na(ecec_choice), hours > 0)
  if (nrow(usable) > 0) expect_true(all(usable$ecec_choice == 'Summer Camp'))
})



test_that('primary care arrangement: hand-checked cases', {
  categories <- c('K-8', 'High-Priced Center-Based', 'Low-Priced Center-Based', 'Unpaid Center-Based',
                  'Home-Based', 'Other Paid', 'Other Unpaid')
  children <- tibble(hh_id = c(2, 1, 1, 3, 3, 4), child_id = c(1L, 2L, 1L, 1L, 2L, 1L))
  providers <- tibble(
    hh_id    = c(1, 1, 1,   1,   3, 3,   3,   4),
    child_id = c(1L, 1L, 1L, 2L, 1L, 1L, 2L,  1L),
    regular  = c(1, 1, 1,   0,   NA, 1,  0,   1),
    ecec_choice = c('Home-Based', 'Home-Based', 'Unpaid Center-Based', 'Other Unpaid', 'Home-Based', NA,
                    'Other Unpaid', 'Other Paid'),
    hours    = c(10, 15.5, 4, 30, 20, 20, 0, 0),
    cal_hrs  = c(NA, NA, NA, 6, NA, NA, 4, NA)
  )
  out <- assign_primary_care(children, providers, categories)
  expect_identical(out, old_assign_primary_care(children, providers, categories))
  expect_identical(out$hh_id, c(1, 1, 2, 3, 3, 4))
  expect_identical(out$child_id, c(1L, 2L, 1L, 1L, 2L, 1L))
  # (1,1): center outranks home care with more hours; (1,2): non-regular
  # provider with 6 calendar hours; (2,1): no provider; (3,1): no row has
  # both the regular flag and a category; (3,2): non-regular with 4 calendar
  # hours does not count; (4,1): regular with zero hours
  expect_identical(out$ecec_choice, c('Unpaid Center-Based', 'Other Unpaid', 'Parent Only', NA, 'Parent Only',
                                      'Parent Only'))
  expect_identical(out$hours, c(4, 6, 0, NA, 0, 0))
})
