# The Xbar(R) chart, and the XbarR pair it forms with the R chart, checked
# against Provost and Murray's formulae, Figure 7.3, worked out in the test from
# the measurements, and against the qcc package.

xbar_r_data <- function(size = 5L, subgroups = 31L, seed = 11) {
  set.seed(seed)

  data.frame(
    x = rep(seq_len(subgroups), each = size),
    y = stats::rnorm(size * subgroups, 50, 5)
  )
}

# The first 21 subgroups make the baseline
analysed_xbar_r <- function(data = xbar_r_data(), ...) {
  chart <- autospc_chart_xbar_r(
    data = data, x = "x", y = "y",
    period_min = 21L, baseline_only = TRUE, ...
  )

  return(analyse_charts(list(chart))[[1]]$result$table)
}

subgroup_means <- function(data) {
  as.numeric(tapply(data$y, data$x, mean))
}

subgroup_ranges <- function(data) {
  as.numeric(tapply(data$y, data$x, function(y) max(y) - min(y)))
}


test_that("autospc_chart_xbar_r returns an object of the expected class", {
  chart <- autospc_chart_xbar_r(data = xbar_r_data(), x = "x", y = "y")

  expect_identical(class(chart), c("autospc_chart_xbar_r", "autospc_chart"))
  expect_true(all(c(autospc_chart_elements(), "n", "r") %in% names(chart)))
})


test_that("the Xbar(R) chart analyses the subgroup means", {
  table <- analysed_xbar_r()

  expect_equal(table$series, subgroup_means(xbar_r_data()))
  expect_equal(table$r, subgroup_ranges(xbar_r_data()))
  expect_identical(table$n, rep(5L, 31))
})


test_that("the limits are the mean of the means plus or minus A2 rbar", {
  table <- analysed_xbar_r()

  centre_line <- mean(subgroup_means(xbar_r_data())[1:21])
  rbar <- mean(subgroup_ranges(xbar_r_data())[1:21])

  expect_equal(table$cl, rep(centre_line, 31))
  expect_equal(table$ucl, rep(centre_line + aa2_constant(5) * rbar, 31))
  expect_equal(table$lcl, rep(centre_line - aa2_constant(5) * rbar, 31))
})


test_that("an excluded subgroup is left out of the centre line and rbar", {
  # subgroup 5's mean is far from the others, so it is outside the limits
  data <- xbar_r_data()
  data$y[data$x == 5] <- data$y[data$x == 5] + 30

  table <- analysed_xbar_r(data, max_exclusions = 3L)

  counted <- setdiff(1:21, 5)
  centre_line <- mean(subgroup_means(data)[counted])
  rbar <- mean(subgroup_ranges(data)[counted])

  expect_true(table$excluded[5])
  expect_equal(table$cl[1], centre_line)
  expect_equal(table$ucl[1], centre_line + aa2_constant(5) * rbar)
})


test_that("the extension's limits are those of the final period", {
  chart <- autospc_chart_xbar_r(
    data = xbar_r_data(), x = "x", y = "y",
    period_min = 21L, baseline_only = TRUE, extend_limits_to = 40L
  )
  table <- analyse_charts(list(chart))[[1]]$result$table

  extension <- table[table$limit_extension, ]

  expect_gt(nrow(extension), 0L)
  expect_equal(extension$ucl, rep(table$ucl[1], nrow(extension)))
  expect_equal(extension$lcl, rep(table$lcl[1], nrow(extension)))
})


test_that("the Xbar(R) and Xbar charts share a centre line, not limits", {
  data <- xbar_r_data()

  from_ranges <- analysed_xbar_r(data)

  chart <- autospc_chart_xbar(
    data = data, x = "x", y = "y", period_min = 21L, baseline_only = TRUE
  )
  from_standard_deviations <- analyse_charts(list(chart))[[1]]$result$table

  expect_equal(from_ranges$cl, from_standard_deviations$cl)
  expect_false(isTRUE(all.equal(from_ranges$ucl, from_standard_deviations$ucl)))
})


test_that("the same data as measurements or one row per subgroup agrees", {
  data <- xbar_r_data()
  summaries <- data.frame(
    x = 1:31,
    mean_y = subgroup_means(data),
    size = 5L,
    range_y = subgroup_ranges(data)
  )

  chart <- autospc_chart_xbar_r(
    data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y",
    period_min = 21L, baseline_only = TRUE
  )
  from_summaries <- analyse_charts(list(chart))[[1]]$result$table

  expect_equal(from_summaries, analysed_xbar_r(data))
})


test_that("the Xbar(R) chart checks its columns as the R chart does", {
  summaries <- data.frame(x = c(1, 1, 2), y = 1:3, n = 4L, r = 2)

  expect_error(
    autospc_chart_xbar_r(data = summaries, x = "x", y = "y"),
    "x must be unique"
  )

  expect_error(
    analysed_xbar_r(xbar_r_data(size = 1L)),
    "use chart_type \"XMR\""
  )
})


test_that("the XbarR pair is an Xbar(R) chart above an R chart", {
  plot <- autospc(xbar_r_data(), chart_type = "XbarR", period_min = 21L)

  expect_identical(
    vapply(plot$charts, function(chart) class(chart)[1], character(1)),
    c(location = "autospc_chart_xbar_r", dispersion = "autospc_chart_r")
  )
  expect_identical(pair_type(plot$charts), "XbarR")
})


test_that("the XbarR table carries the R chart's columns, prefixed r_", {
  table <- autospc(xbar_r_data(),
    chart_type = "XbarR", period_min = 21L, plot_chart = FALSE
  )

  expect_true(all(c(
    "subgroup_r", "r_cl", "r_ucl", "r_lcl", "r_rule1", "r_rule2",
    "r_highlight"
  ) %in% names(table)))

  expect_equal(table$subgroup_r, subgroup_ranges(xbar_r_data()))
  expect_equal(table$r_ucl, dd4_constant(5) * table$r_cl)
  expect_equal(table$ucl - table$cl, aa2_constant(5) * table$r_cl)
})


test_that("the R chart of a pair gets the location chart's rules", {
  table <- autospc(xbar_r_data(),
    chart_type = "XbarR", period_min = 21L, rules = "western_electric",
    plot_chart = FALSE
  )

  expect_true(all(paste0("r_rule", 1:4) %in% names(table)))
})


test_that("the captions of the two charts on their own name them", {
  location <- autospc(xbar_r_data(), chart_type = "Xbar(R)", period_min = 21L)
  dispersion <- autospc(xbar_r_data(), chart_type = "R", period_min = 21L)

  expect_match(location$labels$caption, "^Xbar\\(R\\) Shewhart Chart\\.")
  expect_match(dispersion$labels$caption, "^R Shewhart Chart\\.")
})


test_that("the XbarR limits agree with qcc's", {
  # qcc 2.7, qcc(type = "xbar", std.dev = "UWAVE-R") and qcc(type = "R") on
  # these data. qcc takes d2 from a table to three decimal places, so its
  # limits differ from the exact ones by less than 1 part in 10,000
  set.seed(2026)
  data <- data.frame(
    x = rep(1:25, each = 4),
    y = round(stats::rnorm(100, 20, 3), 1)
  )
  qcc_limits <- c(
    cl = 19.7010000000, lcl = 15.1988144730, ucl = 24.2031855270,
    r_cl = 6.1800000000, r_lcl = 0, r_ucl = 14.1021429004
  )

  table <- autospc(data,
    chart_type = "XbarR", period_min = 25L, plot_chart = FALSE
  )

  limits <- unlist(table[1, names(qcc_limits)])

  expect_equal(limits, qcc_limits, tolerance = 1e-4)
})


test_that("the Xbar(R) chart names and titles itself", {
  chart <- autospc_chart_xbar_r(data = xbar_r_data(), x = "x", y = "y")

  expect_identical(chart_type_label(chart), "Xbar(R)")
  expect_identical(y_axis_title(chart), "Xbar")
  expect_identical(label_accuracy(chart, ylimhigh = 123.4), 0.1)
  expect_identical(label_accuracy(chart, ylimhigh = -123.4), 0.1)
})


test_that("the Xbar(R) axis runs a tenth beyond the points and limits", {
  chart <- autospc_chart_xbar_r(data = xbar_r_data(), x = "x", y = "y")
  data <- data.frame(series = c(12, 15), lcl = c(10, 10), ucl = c(20, 20))

  expect_equal(y_axis_range(chart, data), list(low = 9, high = 22))
})


test_that("subgroup sizes that are not whole numbers are rounded with a warning", {
  summaries <- data.frame(x = 1:3, y = c(5, 6, 7), n = 4.2, r = c(2, 3, 2))

  expect_warning(
    autospc_chart_xbar_r(data = summaries, x = "x", y = "y"),
    "XbarR, Xbar\\(R\\) and R charts require n to be a subgroup size"
  )
})


test_that("the R chart has a value where a subgroup has a mean and a range", {
  chart <- autospc_chart_xbar_r(data = xbar_r_data(), x = "x", y = "y")
  data <- data.frame(series = c(5, 6, NA, 7), r = c(2, NA, 3, 1))

  expect_identical(
    dispersion_observed_rows(chart, data),
    c(TRUE, FALSE, FALSE, TRUE)
  )
  expect_identical(
    dispersion_point_counts(chart, available = c(TRUE, FALSE, TRUE)),
    c(1L, 1L, 2L)
  )
})


test_that("the Xbar(R) chart has a value on an R series where y has one", {
  chart <- autospc_chart_r(data = xbar_r_data(), x = "x", y = "y")
  data <- data.frame(y = c(5, NA, 7), series = c(NA, 2, 3))

  expect_identical(
    observed_rows(chart, data, location = TRUE),
    c(TRUE, FALSE, TRUE)
  )
  expect_identical(observed_rows(chart, data), c(FALSE, TRUE, TRUE))
})


test_that("list_with_and() joins the last two values with and", {
  expect_identical(list_with_and(5), "5")
  expect_identical(list_with_and(c(4, 5)), "4 and 5")
  expect_identical(list_with_and(c("a", "b", "c")), "a, b and c")
})
