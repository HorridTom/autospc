# The axis scales in visualisation.R handle x columns of type Date, POSIXct,
# numeric and integer, and those types put the rows in the right order. Any
# other type is an error.

x_type_message <- "x must be a Date, POSIXct, numeric or integer column"

x_type_data <- function(x) {
  data.frame(
    x = x,
    y = rep(c(10L, 12L, 11L, 13L, 9L, 14L), 5L)
  )
}


test_that("a character x column is an error naming the type", {
  expect_error(
    autospc(x_type_data(as.character(1:30)),
      chart_type = "C",
      period_min = 21L, plot_chart = FALSE
    ),
    paste0(x_type_message, ", not character\\.")
  )
})


test_that("a factor or logical x column is an error", {
  expect_error(
    autospc(x_type_data(factor(1:30)), chart_type = "C", period_min = 21L),
    paste0(x_type_message, ", not factor\\.")
  )

  expect_error(
    autospc(x_type_data(rep(c(TRUE, FALSE), 15L)),
      chart_type = "C", period_min = 21L
    ),
    paste0(x_type_message, ", not logical\\.")
  )
})


test_that("facet_stages() stops on a character x column too", {
  expect_error(
    facet_stages(x_type_data(as.character(1:30)),
      split_at = c(10L, 20L, 30L), chart_type = "C",
      period_min = 21L, plot_chart = FALSE
    ),
    x_type_message
  )
})


test_that("an integer or numeric x column is accepted", {
  expect_no_error(
    autospc(x_type_data(1:30),
      chart_type = "C", period_min = 21L,
      plot_chart = FALSE
    )
  )

  expect_no_error(
    autospc(x_type_data(as.numeric(1:30) / 2),
      chart_type = "C", period_min = 21L,
      plot_chart = FALSE
    )
  )
})


test_that("a Date x column is accepted", {
  dates <- as.Date("2020-01-01") + seq(0, by = 30, length.out = 30)

  expect_no_error(
    autospc(x_type_data(dates),
      chart_type = "C", period_min = 21L,
      plot_chart = FALSE
    )
  )
})


test_that("a POSIXct x column is accepted", {
  times <- as.POSIXct("2020-01-01", tz = "UTC") +
    seq(0, by = 86400, length.out = 30)

  expect_no_error(
    autospc(x_type_data(times),
      chart_type = "C", period_min = 21L,
      plot_chart = FALSE
    )
  )
})


test_that("a column named as x that the data does not hold is left to the validator", {
  # check_x_type() has nothing to check, and the missing column is reported by
  # the class validator rather than here
  missing_column <- data.frame(
    month = 1:30,
    y = rep(c(10L, 12L, 11L, 13L, 9L, 14L), 5L)
  )

  error <- tryCatch(
    autospc(missing_column,
      chart_type = "C", x = not_a_column, y = y,
      period_min = 21L, plot_chart = FALSE
    ),
    error = function(e) conditionMessage(e)
  )

  expect_false(grepl(x_type_message, error, fixed = TRUE))
})
