# Tests for facet_stages

test_that("facet_stages produces correct data output", {
  faceted_results <- facet_stages(
    ed_attendances_monthly,
    split_at = ed_attendances_monthly$month_start[c(30L, 60L, 90L)],
    chart_type = "C'",
    x = month_start,
    y = att_all,
    max_exclusions = 3L,
    plot_chart = FALSE
  )

  stage2 <- autospc(
    ed_attendances_monthly %>%
      dplyr::filter(dplyr::row_number() <= 60L),
    chart_type = "C'",
    x = month_start,
    y = att_all,
    max_exclusions = 3L,
    plot_chart = FALSE
  )

  expect_equal(
    faceted_results %>%
      dplyr::group_by(stage) %>%
      dplyr::summarise(nr = dplyr::n()) %>%
      dplyr::pull(nr),
    c(
      30L,
      60L,
      90L,
      nrow(ed_attendances_monthly)
    )
  )

  expect_equal(
    faceted_results %>%
      dplyr::filter(stage == 2) %>%
      dplyr::select(
        x,
        y,
        ucl,
        lcl,
        cl,
        period_type,
        excluded,
        log,
        break_point,
        rule1,
        rule2,
        above_or_below_cl,
        highlight,
        limit_change,
        cl_change,
        period_start,
        plot_period
      ),
    stage2 %>%
      dplyr::select(
        x,
        y,
        ucl,
        lcl,
        cl,
        period_type,
        excluded,
        log,
        break_point,
        rule1,
        rule2,
        above_or_below_cl,
        highlight,
        limit_change,
        cl_change,
        period_start,
        plot_period
      )
  )
})


test_that("", {
  faceted_plot <- facet_stages(
    ed_attendances_monthly,
    split_at = ed_attendances_monthly$month_start[c(30L, 60L, 90L)],
    chart_type = "C'",
    x = month_start,
    y = att_all,
    max_exclusions = 3L,
    plot_chart = TRUE
  )

  faceted_build <- ggplot2::ggplot_build(faceted_plot)

  expect_equal(
    length(levels(faceted_build$data[[1]]$PANEL)),
    4L
  )
})


test_that("facet_stages works when relying on x,y columns in data", {
  set.seed(1234L)

  result <- facet_stages(
    tibble::tibble(
      x = 1L:100L,
      y = rnorm(n = 100L)
    ),
    split_at = c(30L, 60L),
    chart_type = "XMR",
    max_exclusions = 3L,
    plot_chart = FALSE
  )

  result_lengths <- result %>%
    dplyr::group_by(stage) %>%
    dplyr::summarise(stage_length = dplyr::n()) %>%
    dplyr::pull(stage_length)

  expect_equal(
    result_lengths,
    c(30L, 60L, 100L)
  )
})


test_that("an XMR request is faceted as its X chart", {
  plot <- suppressWarnings(
    facet_stages(
      data.frame(
        x = 1L:60L,
        y = rep(c(10, 12, 11, 13, 9, 14), 10L)
      ),
      split_at = c(30L, 60L),
      chart_type = "XMR"
    )
  )

  y_range <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y.range

  # chart_type = "XMR" is rewritten to "X", so one chart is drawn and the axis
  # comes from the chart object built for it.
  # y_axis_range.autospc_chart_mr() always starts the axis at zero; the X one
  # starts below the lowest of lcl and y, which for this series is above zero.
  expect_gt(y_range[1], 0)
})


# chart_type given as a variable or an expression rather than written in the
# call, #302

chart_type_data <- data.frame(
  x = rep(1L:40L, each = 3L),
  y = rep(c(10, 12, 11, 13, 9, 14, 12, 11), 15L)
)

faceted_table <- function(chart_type) {
  suppressWarnings(
    facet_stages(chart_type_data,
      split_at = c(20L, 40L),
      chart_type = chart_type,
      plot_chart = FALSE
    )
  )
}


test_that("a pair's chart type held in a variable is faceted", {
  from_literal <- suppressWarnings(
    facet_stages(chart_type_data,
      split_at = c(20L, 40L),
      chart_type = "XbarS",
      plot_chart = FALSE
    )
  )

  pair <- "XbarS"
  from_variable <- suppressWarnings(
    facet_stages(chart_type_data,
      split_at = c(20L, 40L),
      chart_type = pair,
      plot_chart = FALSE
    )
  )

  expect_identical(from_variable, from_literal)
})


test_that("a chart type passed through a function argument is evaluated", {
  expect_identical(
    faceted_table("XbarS"),
    faceted_table("Xbar")
  )
})


test_that("an XMR chart type made by an expression is faceted as X", {
  one_row_each <- data.frame(x = 1L:40L, y = rep(c(10, 12, 11, 13), 10L))

  from_expression <- suppressWarnings(
    facet_stages(one_row_each,
      split_at = c(20L, 40L),
      chart_type = paste0("X", "MR"),
      plot_chart = FALSE
    )
  )

  from_x <- suppressWarnings(
    facet_stages(one_row_each,
      split_at = c(20L, 40L),
      chart_type = "X",
      plot_chart = FALSE
    )
  )

  expect_identical(from_expression, from_x)
})


test_that("a single chart type in a variable still works", {
  single <- "C"

  expect_no_error(suppressWarnings(
    facet_stages(chart_type_data,
      split_at = c(20L, 40L),
      chart_type = single,
      plot_chart = FALSE
    )
  ))
})


# the arguments reach every facet


facet_arg_data <- data.frame(
  x = 1:90,
  y = rep(c(50, 48, 49, 51, 52, 47), 15L)
)

faceted_plot <- function(...) {
  facet_stages(facet_arg_data,
    split_at = c(30L, 60L, 90L),
    chart_type = "C",
    period_min = 21L,
    ...
  )
}


faceted_arg <- function(...) {
  facet_stages(facet_arg_data,
    split_at = c(30L, 60L, 90L),
    chart_type = "C",
    plot_chart = FALSE,
    ...
  )
}


test_that("the chart parameters reach the analysis of each facet", {
  # period_min is a chart parameter, so it has to travel from facet_stages()
  # through to every chart it builds
  expect_false(isTRUE(all.equal(
    faceted_arg(period_min = 15L)$cl,
    faceted_arg(period_min = 30L)$cl
  )))
})


test_that("the last facet is the whole series, analysed as autospc would", {
  faceted <- faceted_arg(period_min = 15L)

  last <- faceted[faceted$stage == "3", ]

  whole <- autospc(facet_arg_data,
    chart_type = "C",
    period_min = 15L,
    plot_chart = FALSE
  )

  expect_equal(last$cl, whole$cl)

  expect_equal(last$ucl, whole$ucl)

  expect_equal(last$lcl, whole$lcl)
})


test_that("an argument the caller did not give takes autospc's default", {
  expect_equal(
    faceted_arg()$cl,
    faceted_arg(period_min = formals(autospc)$period_min)$cl
  )
})


# autospc_argument_values()


test_that("a default written as an expression comes back as a value", {
  values <- autospc_argument_values(list())

  # autospc() defaults basic_annotations to getRversion() < "4.3.0", so
  # formals() hands it over as an unevaluated call
  expect_type(values$basic_annotations, "logical")

  expect_identical(values$basic_annotations, getRversion() < "4.3.0")
})


test_that("a value the caller gave wins over the default", {
  values <- autospc_argument_values(list(point_size = 7))

  expect_identical(values$point_size, 7)

  expect_identical(values$line_width_sf, formals(autospc)$line_width_sf)
})


test_that("the annotation positioning autospc would choose is what is drawn", {
  # tautological on R 4.3 and later, where both defaults are FALSE. It is the
  # earlier versions this pins: autospc() defaults basic_annotations to
  # getRversion() < "4.3.0" and create_spc_plot() defaults it to FALSE, so a
  # faceted chart used to lose the basic positioning that autospc() gives.
  drawn_default <- ggplot2::ggplot_build(faceted_plot())$data

  drawn_explicit <- ggplot2::ggplot_build(
    faceted_plot(basic_annotations = getRversion() < "4.3.0")
  )$data

  expect_equal(drawn_default, drawn_explicit)
})


# the axes and the caption describe every facet


test_that("the axes hold every facet, not just the first", {
  plot <- faceted_plot()

  panel <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]

  drawn <- faceted_plot(plot_chart = FALSE)

  expect_gte(panel$x.range[2], max(drawn$x))

  expect_gte(panel$y.range[2], max(drawn$ucl, drawn$y, na.rm = TRUE))

  expect_lte(panel$y.range[1], min(drawn$lcl, drawn$y, na.rm = TRUE))
})


test_that("the caption names the chart type that was asked for", {
  plot <- facet_stages(facet_arg_data,
    split_at = c(30L, 60L, 90L),
    chart_type = "C'",
    period_min = 21L
  )

  expect_match(plot$labels$caption, "C' Shewhart Chart", fixed = TRUE)
})


test_that("x_break reaches the drawing", {
  breaks <- function(...) {
    ggplot2::ggplot_build(faceted_plot(...))$layout$panel_params[[1]]$x$breaks
  }

  expect_false(isTRUE(all.equal(breaks(x_break = 10), breaks(x_break = 30))))
})


# what facet_stages() returns


test_that("facet_stages returns an autospc_plot that is still a ggplot", {
  plot <- faceted_plot()

  expect_s3_class(plot, "autospc_plot")

  expect_identical(class(plot)[1], "autospc_plot")

  expect_s3_class(plot, "gg")

  expect_s3_class(plot, "ggplot")
})


test_that("it carries one analysed chart per facet, in stage order", {
  charts <- autospc_plot_charts(faceted_plot())

  expect_length(charts, 3L)

  expect_true(all(vapply(
    charts,
    function(chart) inherits(chart, "autospc_chart_c"),
    logical(1)
  )))

  # the facets are cumulative stages, so each chart analyses more of the series
  # than the one before
  expect_identical(
    vapply(
      charts,
      function(chart) nrow(chart$result$table),
      integer(1)
    ),
    c("1" = 30L, "2" = 60L, "3" = 90L)
  )
})


test_that("named split_at name the charts", {
  charts <- autospc_plot_charts(
    facet_stages(facet_arg_data,
      split_at = c(early = 30L, mid = 60L, all = 90L),
      chart_type = "C",
      period_min = 21L
    )
  )

  expect_identical(names(charts), c("early", "mid", "all"))
})


test_that("it records the axis extents it was drawn with", {
  plot <- faceted_plot()

  expect_setequal(
    names(autospc_plot_axis_extents(plot)),
    c("start_x", "x_max", "end_x", "window", "ylimlow", "ylimhigh")
  )

  # what is recorded is what the coord was given, before ggplot expands it
  limits <- ggplot2::ggplot_build(plot)$layout$coord$limits$y

  expect_identical(limits, c(
    autospc_plot_axis_extents(plot, value = "ylimlow"),
    autospc_plot_axis_extents(plot,
      value = "ylimhigh"
    )
  ))

  drawn <- faceted_plot(plot_chart = FALSE)

  expect_identical(
    autospc_plot_axis_extents(plot, value = "start_x"),
    min(drawn$x)
  )

  expect_identical(
    autospc_plot_axis_extents(plot, value = "x_max"),
    max(drawn$x)
  )

  expect_identical(
    autospc_plot_axis_extents(plot, value = "end_x"),
    max(drawn$x)
  )
})


test_that("plot_chart = FALSE still returns a plain data frame", {
  result <- faceted_plot(plot_chart = FALSE)

  expect_s3_class(result, "data.frame")

  expect_false(inherits(result, "autospc_plot"))
})


test_that("as.data.frame names the facets the way the frame does", {
  faceted <- as.data.frame(faceted_plot())

  drawn <- faceted_plot(plot_chart = FALSE)

  expect_true("stage" %in% colnames(faceted))

  expect_setequal(unique(faceted$stage), unique(drawn$stage))
})


# the titles reach the drawing


test_that("a faceted chart takes its y axis label from the chart type", {
  plot <- faceted_plot()

  expect_identical(plot$labels$y, "Number")
})


test_that("a faceted chart has no x axis label unless one is given", {
  expect_null(faceted_plot()$labels$x)

  expect_identical(
    faceted_plot(override_x_title = "Month")$labels$x,
    "Month"
  )
})


test_that("an axis title the caller gave wins over the resolved one", {
  plot <- faceted_plot(override_y_title = "Attendances")

  expect_identical(plot$labels$y, "Attendances")
})


test_that("a title in the data reaches the faceted chart", {
  titled <- facet_arg_data
  titled$title <- "From the data"
  titled$subtitle <- "Also from the data"

  plot <- facet_stages(titled,
    split_at = c(30L, 60L, 90L),
    chart_type = "C",
    period_min = 21L
  )

  expect_identical(plot$labels$title, "From the data")

  expect_identical(plot$labels$subtitle, "Also from the data")
})


test_that("the plot object records the titles it was drawn with", {
  plot <- faceted_plot()

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "override_x_title"),
    plot$labels$x
  )

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "override_y_title"),
    plot$labels$y
  )
})


test_that("the plot object records the annotation scale factors it was drawn with", {
  # the caller passes NULL and the chart type answers; what is recorded is the
  # answer
  plot <- faceted_plot()

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "upper_annotation_sf"),
    upper_annotation_sf_default(autospc_plot_charts(plot)[[1]])
  )

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "lower_annotation_sf"),
    2 - autospc_plot_visualisation_params(plot,
      parameter = "upper_annotation_sf"
    )
  )
})


# too few points for limits


short_facet_data <- data.frame(
  x = 1:40,
  y = rep(c(50, 48, 49, 51, 52, 47, 50, 49), 5L)
)

facet_warnings <- function(...) {
  warnings_given <- character()

  withCallingHandlers(
    facet_stages(short_facet_data,
      chart_type = "C", period_min = 21L,
      plot_chart = FALSE, ...
    ),
    warning = function(w) {
      warnings_given <<- c(warnings_given, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  return(warnings_given)
}


test_that("one warning names the stage that is short of points", {
  # 10 points in the first stage, 40 in the second
  given <- facet_warnings(split_at = c(10L, 40L))

  expect_length(given, 1L)

  expect_match(given, "Stage 1 has fewer than the minimum number of points")
})


test_that("one warning names every stage that is short of points", {
  given <- facet_warnings(split_at = c(5L, 10L, 40L))

  expect_length(given, 1L)

  expect_match(
    given,
    "Stages 1, 2 have fewer than the minimum number of points"
  )
})


test_that("the warning names the stages the way split_at does", {
  given <- facet_warnings(split_at = c(early = 10L, late = 40L))

  expect_match(given, "Stage early has")
})


test_that("no stage short of points gives no warning", {
  expect_length(facet_warnings(split_at = c(30L, 40L)), 0L)
})


geoms_of <- function(plot) {
  # ggplot2 4 names the layer list, so the names are dropped here rather than
  # written into every expectation
  return(vapply(plot$layers,
    function(layer) class(layer$geom)[1],
    character(1L),
    USE.NAMES = FALSE
  ))
}


point_colours_of <- function(plot) {
  points <- dplyr::bind_rows(
    ggplot2::ggplot_build(plot)$data[geoms_of(plot) == "GeomPoint"]
  )

  return(unique(points$colour))
}


test_that("a faceted chart with no limits draws a plain time series", {
  short <- data.frame(x = 1:10, y = rep(c(10L, 12L), 5L))

  plot <- suppressWarnings(facet_stages(short,
    split_at = c(5L, 10L),
    chart_type = "C", period_min = 21L
  ))

  expect_identical(geoms_of(plot), c("GeomLine", "GeomPoint"))

  expect_s3_class(plot$facet, "FacetWrap")

  expect_length(levels(ggplot2::ggplot_build(plot)$data[[1]]$PANEL), 2L)
})


test_that("a faceted chart drawn without limits draws a plain time series", {
  plot <- facet_stages(short_facet_data,
    split_at = c(20L, 40L), chart_type = "C", period_min = 5L,
    show_limits = FALSE
  )

  expect_identical(geoms_of(plot), c("GeomLine", "GeomPoint"))

  expect_s3_class(plot$facet, "FacetWrap")
})


test_that("the points of a stage without limits are drawn black", {
  # grey is the colour of a point excluded from the limits calculation, so a
  # stage without limits must not take it
  plot <- suppressWarnings(facet_stages(short_facet_data,
    split_at = c(10L, 40L), chart_type = "C", period_min = 21L
  ))

  expect_identical(point_colours_of(plot), "black")
})


test_that("leaving out chart_type says so, rather than failing on a length", {
  # facet_stages() used to test dots_exprs$chart_type == "XMR", which is
  # logical(0) when no chart type was given, so the call died before
  # validate_chart_type() could say what was wrong
  message <- tryCatch(
    facet_stages(facet_arg_data, split_at = c(30L, 60L, 90L)),
    error = conditionMessage
  )

  expect_match(message, "chart_type")

  expect_no_match(message, "argument is of length zero", fixed = TRUE)
})


test_that("a rounding warning is given once for the call, not once per facet", {
  fractional <- data.frame(
    x = 1:90,
    y = rep(c(10.4, 12.6, 11.5, 13.4, 9.6, 14.4), 15L)
  )

  warnings_given <- character()

  withCallingHandlers(
    facet_stages(fractional,
      split_at = c(30L, 60L, 90L), chart_type = "C",
      period_min = 21L, plot_chart = FALSE
    ),
    warning = function(w) {
      warnings_given <<- c(warnings_given, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  rounding <- grepl(
    "Rounding to the nearest whole", warnings_given,
    fixed = TRUE
  )

  expect_identical(sum(rounding), 1L)
})


test_that("the facets are analysed from the rounded counts", {
  fractional <- data.frame(
    x = 1:90,
    y = rep(c(10.4, 12.6, 11.5, 13.4, 9.6, 14.4), 15L)
  )

  result <- suppressWarnings(
    facet_stages(fractional,
      split_at = c(30L, 60L, 90L), chart_type = "C",
      period_min = 21L, plot_chart = FALSE
    )
  )

  expect_identical(result$y[result$stage == "3"], round(fractional$y))
})


# normalise_split_at()


test_that("a split point at the end of the analysed series gives one stage", {
  expect_identical(normalise_split_at(split_at = 43L, n_points = 43L), 43L)
})


test_that("the end of the analysed series is added where it is not asked for", {
  expect_identical(
    normalise_split_at(split_at = c(20L, 30L), n_points = 43L),
    c(20L, 30L, 43L)
  )
})


test_that("split_at values after the last point become its last point", {
  expect_identical(
    suppressWarnings(split_at_positions(split_at = c(20, 44), x = 1:43)),
    c(20L, 43L)
  )

  expect_identical(
    suppressWarnings(split_at_positions(split_at = c(44, 45), x = 1:43)),
    c(43L, 43L)
  )
})


test_that("a split_at value after the last point warns", {
  expect_warning(
    split_at_positions(split_at = c(44, 45), x = 1:43),
    "after the last point of the series \\(44, 45\\)"
  )

  expect_no_warning(
    split_at_positions(split_at = c(20, 43), x = 1:43),
    message = "after the last point of the series"
  )
})


test_that("split_at_positions keeps the facet names", {
  expect_identical(
    suppressWarnings(
      split_at_positions(split_at = c(early = 20, late = 44), x = 1:43)
    ),
    c(early = 20L, late = 43L)
  )
})


# one stage


test_that("a faceted chart of one stage draws one facet", {
  plot <- facet_stages(short_facet_data,
    split_at = 40L, chart_type = "C", period_min = 21L
  )

  expect_s3_class(plot$facet, "FacetWrap")

  expect_length(levels(ggplot2::ggplot_build(plot)$data[[1]]$PANEL), 1L)
})


test_that("the table of a faceted chart of one stage names the stage", {
  table <- facet_stages(short_facet_data,
    split_at = 40L, chart_type = "C", period_min = 21L,
    plot_chart = FALSE
  )

  expect_identical(levels(table$stage), "1")
  expect_identical(as.character(unique(table$stage)), "1")
})


test_that("an unfaceted chart's table has no stage column", {
  table <- autospc(short_facet_data,
    chart_type = "C", period_min = 21L, plot_chart = FALSE
  )

  expect_false("stage" %in% colnames(table))
})


test_that("a stage's display limits are joined only to that stage's limits", {
  # point 74 starts a display period in stage 2 and a calculation period in
  # stage 3, after a re-establishment
  plot <- facet_stages(example_series_1,
    split_at = c(40L, 80L, 125L),
    chart_type = "X",
    basic_annotations = TRUE
  )

  lines <- plot$data %>%
    dplyr::filter(plotted_line %in% c("cl", "ucl", "lcl"))

  first_x <- function(stage, type, start) {
    return(min(lines$x[lines$stage == stage &
      lines$period_type == type &
      lines$period_start == start]))
  }

  # the display period continues from the point before it in its own stage
  expect_identical(first_x("2", "display", 74L), 73L)

  # and the calculation period of the next stage starts at its own first
  # point, leaving a gap at the re-establishment
  expect_identical(first_x("3", "calculation", 74L), 74L)

  # no stage's calculation lines start before the period's first point
  starts <- lines %>%
    dplyr::filter(period_type == "calculation") %>%
    dplyr::group_by(stage, plot_period) %>%
    dplyr::summarise(
      first = min(x),
      period_start = dplyr::first(period_start),
      .groups = "drop"
    )

  expect_identical(starts$first, starts$period_start)
})
