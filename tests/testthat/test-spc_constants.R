# The SPC constants, and the option that chooses between the exact values and
# the published rounded ones.


test_that("the exact constants are used unless the option says otherwise", {
  expect_equal(d2_constant(), 2 / sqrt(pi))
  expect_equal(dd4_constant(), 1 + 3 * sqrt(2 * (1 - 2 / pi)) / (2 / sqrt(pi)))
})


test_that("the option selects the published rounded constants", {
  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  expect_identical(d2_constant(), 1.128)

  # the published D4, not one worked out from the rounded d2 and d3
  expect_identical(dd4_constant(), 3.267)
})


test_that("a value other than TRUE leaves the exact constants in use", {
  previous <- options(autospc.rounded_constants = "banana")
  on.exit(options(previous))

  expect_equal(d2_constant(), 2 / sqrt(pi))
})


test_that("the rounded constants give slightly wider X chart limits", {
  exact <- autospc(example_series_1,
    chart_type = "X", period_min = 21L, plot_chart = FALSE,
    max_exclusions = 3L
  )

  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  rounded <- autospc(example_series_1,
    chart_type = "X", period_min = 21L, plot_chart = FALSE,
    max_exclusions = 3L
  )

  # sigma is the mean moving range over d2, so a smaller d2 widens the limits
  # by the ratio of the two values
  expect_equal(
    (rounded$ucl - rounded$cl) / (exact$ucl - exact$cl),
    rep((2 / sqrt(pi)) / 1.128, nrow(exact))
  )
})


test_that("the rounded constants give a slightly higher MR upper limit", {
  exact <- autospc(example_series_1,
    chart_type = "MR", period_min = 21L, plot_chart = FALSE,
    max_exclusions = 3L
  )

  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  rounded <- autospc(example_series_1,
    chart_type = "MR", period_min = 21L, plot_chart = FALSE,
    max_exclusions = 3L
  )

  expect_equal(
    rounded$ucl / exact$ucl,
    rep(3.267 / (1 + 3 * sqrt(2 * (1 - 2 / pi)) / (2 / sqrt(pi))), nrow(exact))
  )
})


test_that("c4 has its closed form for subgroups of two and three", {
  expect_equal(c4_constant(2), sqrt(2 / pi))
  expect_equal(c4_constant(3), sqrt(pi) / 2)
})


test_that("c4 agrees with the published table to four decimal places", {
  n <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 15, 20, 25)
  published <- c(
    0.7979, 0.8862, 0.9213, 0.9400, 0.9515, 0.9594, 0.9650, 0.9693, 0.9727,
    0.9823, 0.9869, 0.9896
  )

  expect_equal(round(c4_constant(n), 4), published)
})


test_that("c4 is finite for subgroups too large for gamma()", {
  # c4 is 1 - 1 / (4 * n) to within about 2e-7 at n = 1000
  expect_equal(c4_constant(1000), 1 - 1 / 4000, tolerance = 1e-6)
})


test_that("c4 is NA for a subgroup size that is missing or less than 2", {
  expect_no_warning(c4 <- c4_constant(c(NA, -1, 0, 1, 2)))

  expect_identical(is.na(c4), c(TRUE, TRUE, TRUE, TRUE, FALSE))
})


test_that("c4 is the exact value whatever the rounded constants option says", {
  exact <- c4_constant(2:25)

  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  expect_identical(c4_constant(2:25), exact)
})


published_n <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 15, 20, 25)

published_a3 <- c(
  2.659, 1.954, 1.628, 1.427, 1.287, 1.182, 1.099, 1.032, 0.975, 0.789, 0.680,
  0.606
)

published_b4 <- c(
  3.267, 2.568, 2.266, 2.089, 1.970, 1.882, 1.815, 1.761, 1.716, 1.572, 1.490,
  1.435
)


test_that("A3 and B4 agree with the published tables to three decimal places", {
  expect_equal(round(aa3_constant(published_n), 3), published_a3)
  expect_equal(round(bb4_constant(published_n), 3), published_b4)
})


test_that("A3 and B4 have their closed forms at the exact setting", {
  c4 <- c4_constant(published_n)

  expect_equal(aa3_constant(published_n), 3 / (c4 * sqrt(published_n)))
  expect_equal(
    bb4_constant(published_n),
    1 + 3 * sqrt(1 - c4^2) / c4
  )
})


test_that("the option selects the published A3 and B4", {
  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  expect_identical(aa3_constant(published_n), published_a3)
  expect_identical(bb4_constant(published_n), published_b4)
})


test_that("B4 for a subgroup of two is the moving range chart's D4", {
  # the sample standard deviation of two observations is their range over
  # sqrt(2), so the two charts' upper limits are the same multiple of the mean
  expect_equal(bb4_constant(2), dd4_constant())
})


test_that("A3 and B4 are NA for a subgroup size that is missing or below 2", {
  expect_no_warning(a3 <- aa3_constant(c(NA, -1, 0, 1, 2)))
  expect_no_warning(b4 <- bb4_constant(c(NA, -1, 0, 1, 2)))

  expect_identical(is.na(a3), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(is.na(b4), c(TRUE, TRUE, TRUE, TRUE, FALSE))
})


range_n <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 15, 20, 25)


test_that("d2 and D4 for a subgroup of two keep their closed forms", {
  expect_identical(d2_constant(2), 2 / sqrt(pi))
  expect_identical(
    dd4_constant(2),
    1 + 3 * sqrt(2 * (1 - 2 / pi)) / (2 / sqrt(pi))
  )
})


test_that("d2 agrees with qcc's table, which gives it to three places", {
  # qcc 2.7, qcc.options("exp.R.unscaled")
  qcc_d2 <- c(
    1.128, 1.693, 2.059, 2.326, 2.534, 2.704, 2.847, 2.970, 3.078, 3.472,
    3.735, 3.931
  )

  expect_equal(round(d2_constant(range_n), 3), qcc_d2)
})


test_that("d3 agrees with qcc's table to within 2e-5", {
  # qcc 2.7, qcc.options("se.R.unscaled"). d3 is not used on its own, so it is
  # read back from D4 and d2
  qcc_d3 <- c(
    0.8525033, 0.8883697, 0.8798108, 0.8640855, 0.8480442, 0.8332108,
    0.8198378, 0.8078413, 0.7970584, 0.7562217, 0.7286980, 0.7084528
  )

  d3 <- (dd4_constant(range_n) - 1) * d2_constant(range_n) / 3

  expect_equal(d3, qcc_d3, tolerance = 2e-5)
})


test_that("A2, D3 and D4 agree with Provost and Murray to two places", {
  # The Health Care Data Guide, Figure 7.3, for subgroups of 2 to 10. D3 is
  # blank there for subgroups up to 6, where 2 - D4 is below zero
  n <- 2:10
  published_a2 <- c(1.88, 1.02, 0.73, 0.58, 0.48, 0.42, 0.37, 0.34, 0.31)
  published_d4 <- c(3.27, 2.57, 2.28, 2.11, 2.00, 1.92, 1.86, 1.82, 1.78)
  published_d3 <- c(0.08, 0.14, 0.18, 0.22)

  d4 <- dd4_constant(n)

  expect_equal(round(aa2_constant(n), 2), published_a2)
  expect_equal(round(d4, 2), published_d4)
  expect_equal(round(2 - d4[n >= 7], 2), published_d3)
  expect_true(all(2 - d4[n <= 6] < 0))
})


test_that("the mean square range of two observations is 2 by integration", {
  # The range of two observations is half-normal with mean square 2, which
  # checks the numerical integration on the one size with a closed form
  expect_equal(range_mean_square(2), 2, tolerance = 1e-9)
  expect_equal(range_mean(2), 2 / sqrt(pi), tolerance = 1e-9)
})


test_that("the mean square range agrees with nested integrate() calls", {
  # The same probability integrated over y < x directly, as an integral over y
  # of an integral over x, without the turn through 45 degrees or Simpson's
  # rule
  nested <- function(n) {
    inner <- function(y) {
      vapply(y, function(y_value) {
        stats::integrate(function(x) {
          1 - stats::pnorm(x)^n -
            stats::pnorm(y_value, lower.tail = FALSE)^n +
            (stats::pnorm(x) - stats::pnorm(y_value))^n
        }, lower = y_value, upper = Inf, rel.tol = 1e-11)$value
      }, numeric(1))
    }

    2 * stats::integrate(inner, -Inf, Inf, rel.tol = 1e-10)$value
  }

  for (n in c(10, 50, 1000)) {
    expect_equal(range_mean_square(n), nested(n), tolerance = 1e-9, info = n)
  }
})


test_that("the option rounds d2, A2 and D4 to three places", {
  exact_d2 <- d2_constant(range_n)
  exact_a2 <- aa2_constant(range_n)
  exact_d4 <- dd4_constant(range_n)

  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  expect_identical(d2_constant(range_n), round(exact_d2, 3))
  expect_identical(aa2_constant(range_n), round(exact_a2, 3))
  expect_identical(dd4_constant(range_n), round(exact_d4, 3))
})


test_that("each subgroup size in a vector gets its own constants", {
  n <- c(5, 3, 5, 25, 3)

  expect_identical(d2_constant(n), d2_constant(c(5, 3, 5, 25, 3)))
  expect_identical(aa2_constant(n)[c(1, 3)], rep(aa2_constant(5), 2))
  expect_identical(dd4_constant(n)[c(2, 5)], rep(dd4_constant(3), 2))
})


test_that("range constants are NA for a size that is missing or below 2", {
  n <- c(NA, -1, 0, 1, 2, 5)

  expect_no_warning(d2 <- d2_constant(n))
  expect_no_warning(a2 <- aa2_constant(n))
  expect_no_warning(d4 <- dd4_constant(n))

  expected <- c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
  expect_identical(is.na(d2), expected)
  expect_identical(is.na(a2), expected)
  expect_identical(is.na(d4), expected)

  expect_identical(d2_constant(c(NA, 1)), c(NA_real_, NA_real_))
})
