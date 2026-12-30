# period_start holds the x of the first point of each row's period, and
# plot_period names each period by its type and number.

# The rows where a period starts: the first row, and each row whose period
# differs from the row before
period_first_rows <- function(table) {
  in_period <- which(!is.na(table$plot_period))
  changes <- in_period[c(
    TRUE,
    table$plot_period[in_period[-1L]] !=
      table$plot_period[in_period[-length(in_period)]]
  )]

  return(changes)
}


test_that("period_start is the x of the first point of each period", {
  table <- autospc(example_series_1,
    x = x,
    y = y,
    chart_type = "X",
    plot_chart = FALSE
  )

  starts <- period_first_rows(table)

  expect_identical(table$period_start[starts], table$x[starts])
  expect_identical(
    table$x[which(table$break_point)],
    unique(table$period_start[table$period_type %in% "calculation"])[-1L]
  )
})


test_that("period_start is an x value, not a position, after missing values", {
  data <- example_series_1
  data$y[c(40, 41)] <- NA

  table <- autospc(data, x = x, y = y, chart_type = "X", plot_chart = FALSE)

  # the re-establishment after the missing values starts at x = 53, which is
  # the 51st point with a value
  expect_true(53L %in% table$period_start)
  expect_false(51L %in% table$period_start)
  expect_identical(table$period_start[table$x == 53L], 53L)
})


test_that("period_start continues across a restart", {
  table <- autospc(example_series_1,
    x = x,
    y = y,
    chart_type = "X",
    force_restart_at = 60,
    plot_chart = FALSE
  )

  expect_identical(table$period_start[table$x == 60L], 60L)
  expect_identical(table$period_start[table$x == 80L], 60L)
})


test_that("period_start has the type of x", {
  dated <- autospc(ed_attendances_monthly,
    x = month_start,
    y = att_all,
    chart_type = "C",
    plot_chart = FALSE
  )
  expect_s3_class(dated$period_start, "Date")
  expect_identical(dated$period_start[[1L]], dated$x[[1L]])

  timed <- data.frame(
    x = as.POSIXct("2026-01-01 00:00", tz = "UTC") + 3600 * (0:39),
    y = rep(c(10, 14, 11, 16, 12), 8)
  )
  timed_table <- autospc(timed,
    x = x, y = y, chart_type = "C",
    plot_chart = FALSE
  )
  expect_s3_class(timed_table$period_start, "POSIXct")

  # a series too short for any period has no period_start, of the type of x
  short <- suppressWarnings(autospc(ed_attendances_monthly[1:10, ],
    x = month_start,
    y = att_all,
    chart_type = "C",
    plot_chart = FALSE
  ))
  expect_s3_class(short$period_start, "Date")
  expect_true(all(is.na(short$period_start)))
})


test_that("plot_period numbers the periods of each type in x order", {
  table <- autospc(example_series_1,
    x = x,
    y = y,
    chart_type = "X",
    plot_chart = FALSE
  )

  periods <- unique(table$plot_period[!is.na(table$plot_period)])

  # the fourth calculation period starts straight after the third, with no
  # display period between them
  expect_identical(
    periods,
    c(
      "calculation1", "display1", "calculation2", "display2",
      "calculation3", "calculation4", "display3"
    )
  )

  # one plot_period for each period, and one period for each plot_period
  pairs <- unique(table[!is.na(table$plot_period), c(
    "period_type", "period_start", "plot_period"
  )])
  expect_false(anyDuplicated(pairs$plot_period) > 0L)
  expect_false(anyDuplicated(pairs[, c("period_type", "period_start")]) > 0L)
})


test_that("plot_period numbering runs across the segments of a restart", {
  table <- autospc(example_series_1,
    x = x,
    y = y,
    chart_type = "X",
    force_restart_at = 60,
    plot_chart = FALSE
  )

  expect_identical(table$plot_period[table$x == 60L], "calculation3")
  expect_false(anyDuplicated(unique(table[
    !is.na(table$plot_period),
    c("period_start", "plot_period")
  ])$plot_period) > 0L)
})
