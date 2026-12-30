# split_at takes values on the horizontal axis: each stage holds every point
# with an x at or before its value.

stage_sizes <- function(data, split_at, ...) {
  table <- facet_stages(
    data,
    split_at = split_at,
    chart_type = "C",
    plot_chart = FALSE,
    ...
  )

  return(as.integer(table(table$stage)))
}


test_that("A stage holds the points at or before its value of split_at", {
  expect_identical(
    stage_sizes(ed_attendances_monthly,
      split_at = as.Date(c("2018-05-01", "2021-05-01")),
      x = month_start, y = att_all
    ),
    c(36L, 72L, 109L)
  )
})


test_that("A value between two points ends the stage at the earlier point", {
  expect_identical(
    stage_sizes(ed_attendances_monthly,
      split_at = as.Date("2018-05-20"),
      x = month_start, y = att_all
    ),
    c(36L, 109L)
  )
})


test_that("Values that give the same stage are kept once", {
  expect_identical(
    stage_sizes(ed_attendances_monthly,
      split_at = as.Date(c("2018-05-01", "2018-05-20")),
      x = month_start, y = att_all
    ),
    c(36L, 109L)
  )
})


test_that("Stages are drawn in x order, whatever the order of split_at", {
  table <- facet_stages(ed_attendances_monthly,
    split_at = as.Date(c(later = "2021-05-01", earlier = "2018-05-01")),
    x = month_start,
    y = att_all,
    chart_type = "C",
    plot_chart = FALSE
  )

  expect_identical(levels(table$stage), c("earlier", "later", "3"))
  expect_identical(as.integer(table(table$stage)), c(36L, 72L, 109L))
})


test_that("A numeric x is split at its values, not at positions", {
  spaced <- data.frame(
    x = seq(10, 400, by = 10),
    y = rep(c(10, 14, 11, 16, 12), 8)
  )

  expect_identical(
    stage_sizes(spaced, split_at = 250, x = x, y = y),
    c(25L, 40L)
  )
})


test_that("A date-time x is split at date-times", {
  timed <- data.frame(
    x = as.POSIXct("2026-01-01 00:00", tz = "UTC") + 3600 * (0:39),
    y = rep(c(10, 14, 11, 16, 12), 8)
  )

  expect_identical(
    stage_sizes(timed,
      split_at = as.POSIXct("2026-01-01 23:30", tz = "UTC"),
      x = x, y = y
    ),
    c(24L, 40L)
  )
})


test_that("A value before the first point is an error", {
  expect_error(
    facet_stages(ed_attendances_monthly,
      split_at = as.Date(c("2015-01-01", "2018-05-01")),
      x = month_start, y = att_all, chart_type = "C", plot_chart = FALSE
    ),
    "before the first point of the series \\(2015-01-01\\)"
  )
})


test_that("A value after the last point warns and gives the whole series", {
  expect_warning(
    sizes <- stage_sizes(ed_attendances_monthly,
      split_at = as.Date(c("2018-05-01", "2030-01-01")),
      x = month_start, y = att_all
    ),
    "after the last point of the series \\(2030-01-01\\)"
  )

  expect_identical(sizes, c(36L, 109L))
})


test_that("split_at must have the type of x", {
  expect_error(
    facet_stages(ed_attendances_monthly,
      split_at = c(36L, 72L),
      x = month_start, y = att_all, chart_type = "C", plot_chart = FALSE
    ),
    "`split_at` must be of the same type as `x`, which is Date, not integer"
  )
})


test_that("split_at must be values with none missing", {
  for (value in list(
    "2018-05-01",
    as.Date(c("2018-05-01", NA)),
    as.Date(character(0)),
    list(as.Date("2018-05-01"))
  )) {
    expect_error(
      facet_stages(ed_attendances_monthly,
        split_at = value,
        x = month_start, y = att_all, chart_type = "C", plot_chart = FALSE
      ),
      "`split_at` must be one or more values on the horizontal axis"
    )
  }
})


test_that("A pair is split at values of x", {
  table <- facet_stages(ed_attendances_monthly,
    split_at = as.Date("2018-05-01"),
    x = month_start,
    y = att_all,
    chart_type = "XMR",
    dispersion_chart_establishment = "shared",
    plot_chart = FALSE
  )

  expect_identical(as.integer(table(table$stage)), c(36L, 109L))
})
