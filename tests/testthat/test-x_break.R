test_that("Integer x breaks are as specified by x_break", {
  plot_10 <- autospc(example_series_1,
    chart_type = "X",
    max_exclusions = 3L,
    x_break = 10
  )

  plot_20 <- autospc(example_series_1,
    chart_type = "X",
    max_exclusions = 3L,
    x_break = 20
  )

  plot_5 <- autospc(example_series_1,
    chart_type = "X",
    max_exclusions = 3L,
    x_break = 5
  )

  n_x_breaks_10 <- length(as.numeric(na.omit(
    ggplot2::layer_scales(plot_10)$x$break_positions()
  )))

  n_x_breaks_20 <- length(as.numeric(na.omit(
    ggplot2::layer_scales(plot_20)$x$break_positions()
  )))

  n_x_breaks_5 <- length(as.numeric(na.omit(
    ggplot2::layer_scales(plot_5)$x$break_positions()
  )))

  expect_equal(
    n_x_breaks_10,
    13L
  )

  expect_equal(
    n_x_breaks_20,
    7L
  )

  expect_equal(
    n_x_breaks_5,
    25L
  )
})


x_break_positions <- function(plot) {
  breaks <- ggplot2::layer_scales(plot)$x$break_positions()

  return(breaks[!is.na(breaks)])
}


test_that("a date axis takes x_break as text and keeps to the calendar", {
  plot <- autospc(ed_attendances_monthly,
    chart_type = "C",
    x = month_start,
    y = over_4h,
    x_break = "3 months"
  )

  # The data start on 2015-06-01. A number of days, such as 91, would drift
  # off the first of the month
  expected <- seq(
    as.Date("2015-06-01"),
    max(ed_attendances_monthly$month_start),
    by = "3 months"
  )

  expect_identical(as.Date(x_break_positions(plot)), expected)
  expect_true(all(format(expected, "%d") == "01"))
})


test_that("x_break as \"year\" puts a break on the same date each year", {
  plot <- autospc(ed_attendances_monthly,
    chart_type = "C",
    x = month_start,
    y = over_4h,
    x_break = "year"
  )

  breaks <- as.Date(x_break_positions(plot))

  expect_length(breaks, 10L)
  expect_true(all(format(breaks, "%m-%d") == "06-01"))
})


test_that("x_break as a number of days is unchanged on a date axis", {
  plot <- autospc(ed_attendances_monthly,
    chart_type = "C",
    x = month_start,
    y = over_4h,
    x_break = 365
  )

  expect_identical(
    as.Date(x_break_positions(plot))[1:2],
    as.Date(c("2015-06-01", "2016-05-31"))
  )
})


test_that("x_break as text is an error when x holds integers", {
  expect_error(
    autospc(example_series_1, chart_type = "X", x_break = "2 months"),
    "only when x holds dates or date-times"
  )
})
