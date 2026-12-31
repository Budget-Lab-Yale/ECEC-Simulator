# The 3+ child distributional scaling (3d): averaging pair rows with family
# weights must give the family's change in income less ALL children's care costs

source(test_path('..', '..', 'src', '3_simulation', '3d_accumulate_results.R'), local = TRUE)



test_that('pair-row changes average to the family change for m = 3 and m = 4', {
  for (m in 3:4) {
    set.seed(m)
    d_cost_child <- runif(m, -4000, 500)       # change in each child's net care cost
    d_y <- 250                                 # family-level income change
    pairs <- t(combn(m, 2))
    d_c_pair <- d_cost_child[pairs[, 1]] + d_cost_child[pairs[, 2]]
    d_ni_pair <- d_y - d_c_pair
    g <- m / 2 - 1
    adj <- pair_adjusted_change(d_ni_pair, d_c_pair, g)
    # Family weights: each pair row carries 1 / choose(m, 2) of the family
    expect_equal(mean(adj), d_y - sum(d_cost_child))
    # Without the scaling only 2/m of the cost change is counted
    expect_equal(mean(d_ni_pair), d_y - (2 / m) * sum(d_cost_child))
  }
})



test_that('rows of families with at most two children are unchanged', {
  expect_equal(pair_adjusted_change(c(100, -50), c(-300, 20), 0), c(100, -50))
})
