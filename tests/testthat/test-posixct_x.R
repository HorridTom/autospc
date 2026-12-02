POSIXct_x_data <- readRDS(file.path(
  "testdata",
  "test_POSIXct_x.rds"
))

test_that("Chart is created without error when x-axis is POSIXct", {
  expect_no_error(
    autospc(POSIXct_x_data,
      chart_type = "C'",
      x = Month,
      y = Total
    ),
    message = "the condition has length"
  )
})


test_that("x_break argument accepts difftime when x-axis is POSIXct", {
  expect_no_error(
    autospc(POSIXct_x_data,
      chart_type = "C'",
      x = Month,
      y = Total,
      x_break = as.difftime(6, units = "weeks")
    ),
    message = "the condition has length"
  )
})


test_that("Error thrown when x_break not difftime and x-axis is POSIXct", {
  expect_error(
    autospc(POSIXct_x_data,
      chart_type = "C'",
      x = Month,
      y = Total,
      x_break = 6
    ),
    regexp = "x_break as a difftime"
  )
})


test_that("x_break accepts text naming an interval when x-axis is POSIXct", {
  plot <- autospc(POSIXct_x_data,
    chart_type = "C'",
    x = Month,
    y = Total,
    x_break = "2 months"
  )

  breaks <- ggplot2::layer_scales(plot)$x$break_positions()
  breaks <- as.POSIXct(breaks[!is.na(breaks)], tz = "UTC")

  expect_identical(
    breaks,
    seq(min(POSIXct_x_data$Month), max(POSIXct_x_data$Month), by = "2 months")
  )
})
