# The R chart on its own, checked against Provost and Murray's formulae,
# Figure 7.3, worked out in the test from the measurements.

r_data <- function(size = 5L, subgroups = 31L, seed = 11) {
  set.seed(seed)

  data.frame(
    x = rep(seq_len(subgroups), each = size),
    y = stats::rnorm(size * subgroups, 50, 5)
  )
}

r_summaries <- function(data = r_data()) {
  data %>%
    dplyr::group_by(x) %>%
    dplyr::summarise(
      mean_y = mean(y),
      size = dplyr::n(),
      range_y = max(y) - min(y)
    )
}

# The first 21 subgroups make the baseline
analysed_r <- function(data = r_data(), ...) {
  chart <- autospc_chart_r(
    data = data, x = "x", y = "y",
    period_min = 21L, baseline_only = TRUE, ...
  )

  return(analyse_charts(list(chart))[[1]]$result$table)
}

subgroup_ranges <- function(data) {
  as.numeric(tapply(data$y, data$x, function(y) max(y) - min(y)))
}


test_that("autospc_chart_r returns an object of the expected class", {
  chart <- autospc_chart_r(data = r_data(), x = "x", y = "y")

  expect_identical(class(chart), c("autospc_chart_r", "autospc_chart"))
  expect_true(all(c(autospc_chart_elements(), "n", "r") %in% names(chart)))
})


test_that("the R chart analyses the subgroup ranges", {
  table <- analysed_r()

  expect_equal(table$series, subgroup_ranges(r_data()))
  expect_equal(table$y, as.numeric(tapply(r_data()$y, r_data()$x, mean)))
  expect_identical(table$n, rep(5L, 31))
})


test_that("the centre line is rbar and the upper limit D4 times it", {
  table <- analysed_r()

  counted <- setdiff(1:21, which(table$excluded))
  rbar <- mean(subgroup_ranges(r_data())[counted])

  expect_equal(table$cl, rep(rbar, 31))
  expect_equal(table$ucl, rep(dd4_constant(5) * rbar, 31))
})


test_that("a subgroup outside the limits is left out of rbar", {
  # subgroup 5's measurements are spread far apart, so its range is above the
  # upper limit and it is excluded from the baseline
  data <- r_data()
  data$y[data$x == 5] <- data$y[data$x == 5] + c(-40, 0, 0, 0, 40)

  table <- analysed_r(data, max_exclusions = 3L)

  expect_true(table$excluded[5])
  expect_equal(table$cl[1], mean(subgroup_ranges(data)[setdiff(1:21, 5)]))
})


test_that("the lower limit is zero below seven", {
  table <- analysed_r()

  expect_identical(table$lcl, rep(0, 31))
})


test_that("the lower limit is 2 - D4, which is D3, times rbar from seven", {
  data <- r_data(size = 8L)
  table <- analysed_r(data)

  counted <- setdiff(1:21, which(table$excluded))
  rbar <- mean(subgroup_ranges(data)[counted])

  expect_equal(table$lcl, rep((2 - dd4_constant(8)) * rbar, 31))
  expect_true(all(table$lcl > 0))
})


test_that("the lower limit is zero below seven even with limits unconstrained", {
  previous <- options(autospc.constrain_limits = FALSE)
  on.exit(options(previous))

  table <- analysed_r()

  expect_identical(table$lcl, rep(0, 31))
})


test_that("the extension's limits are those of the final period", {
  chart <- autospc_chart_r(
    data = r_data(), x = "x", y = "y",
    period_min = 21L, baseline_only = TRUE, extend_limits_to = 40L
  )
  table <- analyse_charts(list(chart))[[1]]$result$table

  extension <- table[table$limit_extension, ]

  expect_gt(nrow(extension), 0L)
  expect_equal(
    extension$ucl,
    rep(dd4_constant(5) * table$cl[1], nrow(extension))
  )
  expect_identical(extension$lcl, rep(0, nrow(extension)))
})


test_that("a missing measurement makes its subgroup a gap with limits", {
  data <- r_data()
  data$y[data$x == 24][2] <- NA

  table <- analysed_r(data)

  expect_true(is.na(table$series[24]))
  expect_true(is.na(table$y[24]))
  expect_equal(table$ucl[24], dd4_constant(5) * table$cl[24])
})


test_that("leaving out a missing measurement leaves a subgroup too small", {
  data <- r_data()
  data$y[data$x == 24][2] <- NA

  expect_error(
    analysed_r(data, aggregation_na_rm = TRUE),
    "The subgroups here have 4 and 5 measurements"
  )
})


test_that("a subgroup with no measurements left is a gap, not a size", {
  data <- r_data()
  data$y[data$x == 24] <- NA

  table <- analysed_r(data, aggregation_na_rm = TRUE)

  expect_true(is.na(table$series[24]))
  expect_true(is.na(table$n[24]))
})


test_that("the same data as measurements or one row per subgroup agrees", {
  from_measurements <- analysed_r()

  chart <- autospc_chart_r(
    data = r_summaries(), x = "x", y = "mean_y", n = "size", r = "range_y",
    period_min = 21L, baseline_only = TRUE
  )
  from_summaries <- analyse_charts(list(chart))[[1]]$result$table

  expect_equal(from_summaries, from_measurements)
})


test_that("one row per subgroup needs both n and r", {
  summaries <- dplyr::rename(r_summaries(), y = mean_y, n = size)

  expect_error(
    autospc_chart_r(data = summaries, x = "x", y = "y"),
    "n and r must both be specified"
  )
})


test_that("one row per subgroup needs each x once", {
  summaries <- r_summaries()
  summaries <- dplyr::bind_rows(summaries, summaries[c(3, 7), ])

  expect_error(
    autospc_chart_r(
      data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y"
    ),
    paste(
      "cannot be worked out from their summaries.*Repeated x: 3, 7\\."
    )
  )
})


test_that("a negative subgroup size or range is refused", {
  summaries <- r_summaries()
  summaries$range_y[4] <- -1

  expect_error(
    autospc_chart_r(
      data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y"
    ),
    "n and r cannot be negative"
  )
})


test_that("y, n and r must be numeric", {
  expect_error(
    autospc_chart_r(
      data = data.frame(x = 1:3, y = c("a", "b", "c")), x = "x", y = "y"
    ),
    "For XbarR, Xbar\\(R\\) and R charts, y must be of type integer or double"
  )

  summaries <- r_summaries()
  summaries$range_y <- as.character(summaries$range_y)

  expect_error(
    autospc_chart_r(
      data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y"
    ),
    "r must be of type integer or double"
  )
})


test_that("subgroup sizes that are not whole numbers are rounded", {
  summaries <- r_summaries()
  summaries$size <- 5.2

  expect_warning(
    chart <- autospc_chart_r(
      data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y"
    ),
    "XbarR, Xbar\\(R\\) and R charts require n to be a subgroup size"
  )
  expect_identical(chart$data$n, rep(5, 31))
})


test_that("subgroups of different sizes are an error naming the sizes", {
  data <- r_data()
  data <- data[-c(1, 2, 7), ]

  expect_error(
    analysed_r(data),
    paste0(
      "every subgroup must have the same number of measurements\\. The ",
      "subgroups here have 3, 4 and 5 measurements\\. For subgroups of ",
      "different sizes, use chart_type \"XbarS\", \"Xbar\" or \"S\"\\."
    )
  )
})


test_that("a subgroup with no value is left out of the size check", {
  summaries <- r_summaries()
  summaries$mean_y[9] <- NA
  summaries$size[9] <- 3L

  chart <- autospc_chart_r(
    data = summaries, x = "x", y = "mean_y", n = "size", r = "range_y",
    period_min = 21L, baseline_only = TRUE
  )

  expect_no_error(analyse_charts(list(chart)))
})


test_that("subgroups of one measurement are an error pointing to XMR", {
  expect_error(
    analysed_r(r_data(size = 1L)),
    "at least two measurements. For individual measurements, use chart_type \"XMR\""
  )
})


test_that("subgroups of more than ten get a warning, and ten do not", {
  expect_warning(
    analysed_r(r_data(size = 11L)),
    "most useful for subgroups of up to 10 measurements, and these subgroups have 11"
  )

  expect_no_warning(
    analysed_r(r_data(size = 10L)),
    message = "most useful for subgroups"
  )
})


test_that("the rounded D4 is used where the option asks for it", {
  previous <- options(autospc.rounded_constants = TRUE)
  on.exit(options(previous))

  table <- analysed_r()

  expect_equal(table$ucl, 2.114 * table$cl)
})


test_that("the R chart names and titles itself", {
  chart <- autospc_chart_r(data = r_data(), x = "x", y = "y")

  expect_identical(chart_type_label(chart), "R")
  expect_identical(y_axis_title(chart), "R")
  expect_true(labels_stay_above(chart))
  expect_identical(limit_bounds(chart), list(low = 0, high = Inf))
})


test_that("autospc() passes r under another column name to the R chart", {
  summaries <- r_summaries()

  result <- autospc(summaries,
    chart_type = "R", x = x, y = mean_y, n = size, r = range_y,
    period_min = 21L, plot_chart = FALSE
  )

  expect_equal(result$series, summaries$range_y)
})


test_that("facet_stages() passes r under another column name to the R chart", {
  summaries <- r_summaries()

  plot <- suppressWarnings(facet_stages(summaries,
    split_at = c(21L, 31L),
    chart_type = "R", x = x, y = mean_y, n = size, r = range_y,
    period_min = 21L
  ))
  table <- as.data.frame(plot)

  expect_equal(
    table$series[table$stage == table$stage[nrow(table)]],
    summaries$range_y
  )
})
