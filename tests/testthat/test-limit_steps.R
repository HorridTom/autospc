# The centre line and limits are drawn as steps: flat over each point,
# changing halfway between points, one line for each period.

steps_data <- function() {
  set.seed(2)
  data <- data.frame(x = 1:40, n = sample(20:120, 40, replace = TRUE))
  data$y <- stats::rbinom(40, data$n, c(rep(0.3, 22), rep(0.45, 18)))
  return(data)
}

# The limits layer as drawn: one row per vertex, with the line it belongs to
# and its x on the data's scale
drawn_limits <- function(plot) {
  pdf(NULL)
  on.exit(dev.off())

  grob <- ggplot2::layer_grob(plot, 1L)[[1]]
  x_range <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x.range

  return(data.frame(
    group = grob$id,
    x = x_range[1] + as.numeric(grob$x) * diff(x_range),
    y = as.numeric(grob$y)
  ))
}


test_that("the centre line and limits are drawn by geom_step, changing midway", {
  plot <- autospc(steps_data(), chart_type = "P", basic_annotations = TRUE)

  expect_s3_class(plot$layers[[1]]$geom, "GeomStep")
  expect_identical(plot$layers[[1]]$geom_params$direction, "mid")
})


test_that("a varying limit is flat over each point and steps halfway between", {
  plot <- autospc(steps_data(), chart_type = "P", basic_annotations = TRUE)

  drawn <- drawn_limits(plot)
  data <- ggplot2::layer_data(plot, 1L)

  for (group in unique(data$group)) {
    points <- sort(data$x[data$group == group])
    vertices <- drawn[drawn$group == group, ]
    n <- length(points)

    # two vertices for each point: the line runs flat from halfway after the
    # previous point to halfway before the next
    expect_identical(nrow(vertices), 2L * n)

    flat_start <- seq(1L, 2L * n, by = 2L)
    expect_equal(vertices$y[flat_start], vertices$y[flat_start + 1L])

    midpoints <- (points[-n] + points[-1L]) / 2
    expect_equal(vertices$x[seq(2L, 2L * n - 2L, by = 2L)], midpoints)
    expect_equal(vertices$x[seq(3L, 2L * n - 1L, by = 2L)], midpoints)
  }

  # the limits of a P chart vary, so some steps have height
  steps <- abs(diff(drawn$y))[diff(drawn$x) == 0 & diff(drawn$group) == 0]
  expect_true(any(steps > 0))
})


test_that("the display limits continue from the calculation limits", {
  plot <- autospc(steps_data(), chart_type = "P", basic_annotations = TRUE)

  drawn <- drawn_limits(plot)
  first <- drawn[!duplicated(drawn$group), ]
  last <- drawn[!duplicated(drawn$group, fromLast = TRUE), ]

  # each of the three display lines starts where a calculation line ends
  display_groups <- 4:6
  calculation_groups <- 1:3

  for (group in display_groups) {
    start <- first[first$group == group, ]
    ends <- last[last$group %in% calculation_groups, ]

    expect_true(any(
      abs(ends$x - start$x) < 1e-8 & abs(ends$y - start$y) < 1e-8
    ))
  }
})


test_that("each line stays within its period, so a re-establishment is a gap", {
  plot <- autospc(ed_attendances_monthly,
    chart_type = "C'", x = month_start, y = att_all,
    basic_annotations = TRUE
  )

  drawn <- drawn_limits(plot)
  data <- ggplot2::layer_data(plot, 1L)

  expect_gt(length(unique(data$group)), 6L)

  for (group in unique(data$group)) {
    expect_equal(
      range(drawn$x[drawn$group == group]),
      range(as.numeric(data$x[data$group == group]))
    )
  }
})


test_that("extended limits end at extend_limits_to", {
  data <- data.frame(
    x = seq(as.Date("2024-01-01"), by = "month", length.out = 30)
  )
  set.seed(5)
  data$n <- sample(20:120, 30, replace = TRUE)
  data$y <- stats::rbinom(30, data$n, 0.3)

  plot <- autospc(data,
    chart_type = "P", x = x, y = y, n = n,
    extend_limits_to = as.Date("2026-12-01"),
    basic_annotations = TRUE
  )

  expect_equal(
    max(drawn_limits(plot)$x),
    as.numeric(as.Date("2026-12-01"))
  )
})
