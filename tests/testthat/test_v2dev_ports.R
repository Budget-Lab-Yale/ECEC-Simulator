#------------------------------------------------------------------------------
# test_v2dev_ports.R
#
# Rules carried from v2-dev into the shared imputation helpers: the same-sex
# caregiver rule, the per-survey NSECE part-time line, and the LATE matrices'
# coverage of the choice catalog's care types.
#------------------------------------------------------------------------------



test_that('same-sex couples: caregiver is the parent with fewer hours', {
  # Mother first in different-sex couples, whatever the hours
  expect_equal(get_primary_caregiver(2, 1, 0, 10, 40), 2L)
  expect_equal(get_primary_caregiver(2, 0, 1, 40, 10), 1L)
  # Same sex: fewer hours; tie or missing hours -> parent 1
  expect_equal(get_primary_caregiver(2, 0, 0, 40, 10), 2L)
  expect_equal(get_primary_caregiver(2, 1, 1, 10, 40), 1L)
  expect_equal(get_primary_caregiver(2, 0, 0, 20, 20), 1L)
  expect_equal(get_primary_caregiver(2, 0, 0, NA, NA), 1L)
  # Single parent -> parent 1; old three-argument calls still work
  expect_equal(get_primary_caregiver(NA, 1, NA, 40, NA), 1L)
  expect_equal(get_primary_caregiver(2, 1, 0), 2L)
})



test_that('part-time line: 35 by default, per-survey line for the NSECE', {
  h <- c(0, NA, 25, 27, 30, 35)
  expect_equal(as.character(derive_employment_choice(h)), c('none', 'none', 'pt', 'pt', 'pt', 'ft'))
  expect_equal(as.character(derive_employment_choice(h, 26)), c('none', 'none', 'pt', 'ft', 'ft', 'ft'))
  expect_equal(as.character(derive_employment_choice(h, NSECE_WORK_LINE[['2024']])),
               c('none', 'none', 'pt', 'pt', 'ft', 'ft'))
})



test_that('LATE matrices cover exactly the catalog care types and are additive', {
  for (f in c('late_matrix_0-3yr.csv', 'late_matrix_3-4yr.csv')) {
    m <- read.csv(test_path('..', '..', 'resources', f), check.names = FALSE)
    expect_setequal(m$from, unique(CHILD_CARE_CHOICES$ecec_type))
    expect_setequal(setdiff(names(m), 'from'), unique(CHILD_CARE_CHOICES$ecec_type))
    L <- as.matrix(m[, m$from]); rownames(L) <- m$from
    g <- L['Parent Only', ]
    expect_lt(max(abs(L - outer(g, g, function(a, b) b - a))), 1e-12)
  }
})



test_that('child_oop_matrices splits out-of-pocket cost by gross-cost share', {
  # Flat 50% subsidy, 20% CDCTC on $7,500 capped at $6,000 (memo 2.7 example a)
  pc <- list(
    C_matrix = matrix(c(6300, 0), 2, 1),
    base = list(child1_cost_matrix = matrix(c(10000, 0), 2, 1),
                child2_cost_matrix = matrix(c(5000, 0), 2, 1))
  )
  out <- child_oop_matrices(pc, 2)
  expect_equal(out$child1[1, 1], 4200)
  expect_equal(out$child2[1, 1], 2100)
  expect_equal(out$child1 + out$child2, pc$C_matrix)
  # No gross cost: split evenly
  expect_equal(out$child1[2, 1], 0)
  one <- child_oop_matrices(pc, 1)
  expect_equal(one$child1, pc$C_matrix)
  expect_null(one$child2)
})
