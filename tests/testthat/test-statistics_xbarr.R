# The statistics of the Xbar(R) and R charts, against The Health Care Data
# Guide, Figure 7.3


test_that("the Xbar(R) centre line and rbar are unweighted means", {
  stats <- get_xbar_r_statistics(
    y = c(10, 12, 14, 16),
    n = rep(5L, 4),
    r = c(2, 4, 6, 8)
  )

  expect_identical(stats$cl, rep(13, 4))
  expect_identical(stats$rbar, rep(5, 4))
})


test_that("the Xbar(R) limits are the centre line plus or minus A2 rbar", {
  stats <- get_xbar_r_statistics(
    y = c(10, 12, 14, 16),
    n = rep(5L, 4),
    r = c(2, 4, 6, 8)
  )

  three_standard_errors <- 3 * stats$sd_estimate / sqrt(5)

  expect_equal(three_standard_errors, rep(aa2_constant(5) * 5, 4))
  expect_equal(stats$sd_estimate, rep(5 / d2_constant(5), 4))
})


test_that("excluded subgroups are left out of the centre line and rbar", {
  stats <- get_xbar_r_statistics(
    y = c(10, 12, 14, 16),
    n = rep(5L, 4),
    r = c(2, 4, 6, 8),
    exclusion_points = 4L
  )

  expect_identical(stats$cl, rep(12, 4))
  expect_identical(stats$rbar, rep(4, 4))

  r_stats <- get_r_statistics(
    r = c(2, 4, 6, 8),
    n = rep(5L, 4),
    exclusion_points = 4L
  )

  expect_identical(r_stats$cl, rep(4, 4))
})


test_that("the R chart's limits are D4 rbar and 2 - D4 times rbar", {
  stats <- get_r_statistics(r = c(2, 4, 6, 8), n = rep(8L, 4))

  expect_identical(stats$cl, rep(5, 4))
  expect_equal(stats$cl + 3 * stats$sd_estimate, rep(dd4_constant(8) * 5, 4))

  # D3 for a subgroup of eight, 0.14 in Figure 7.3
  expect_equal(
    stats$cl - 3 * stats$sd_estimate,
    rep((2 - dd4_constant(8)) * 5, 4)
  )
  expect_equal(round(2 - dd4_constant(8), 2), 0.14)
})


test_that("the R chart's sd estimate is rbar d3 / d2", {
  stats <- get_r_statistics(r = c(2, 4, 6, 8), n = rep(5L, 4))

  d2 <- range_mean(5)
  d3 <- sqrt(range_mean_square(5) - d2^2)

  expect_equal(stats$sd_estimate, rep(5 * d3 / d2, 4))
})


test_that("the limits match Figure 7.4 to within the table's rounding", {
  # Subgroups of five, centre line 12784, rbar 8644. The book's limits come
  # from A2 and D4 to two places, so they can differ from the exact ones by up
  # to 0.005 times rbar, and by 1 more for its rounding of the limits
  y <- c(12784 - 100, 12784 + 100)
  r <- c(8644 - 50, 8644 + 50)
  n <- rep(5L, 2)
  tolerance <- 0.005 * 8644 + 1

  xbar <- get_xbar_r_statistics(y = y, n = n, r = r)
  half_width <- 3 * xbar$sd_estimate[1] / sqrt(5)

  expect_lte(abs(xbar$cl[1] + half_width - 17797), tolerance)
  expect_lte(abs(xbar$cl[1] - half_width - 7770), tolerance)

  range <- get_r_statistics(r = r, n = n)

  expect_lte(abs(range$cl[1] + 3 * range$sd_estimate[1] - 18239), tolerance)
})
