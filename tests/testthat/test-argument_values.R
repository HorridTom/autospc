# The checks on arguments that accept a fixed set of values: floating_median,
# dispersion_chart_establishment, the Boolean arguments, and verbosity. Both
# entry points run them, and the chart object holds the matched value whatever
# built it.

values_data <- data.frame(
  x = 1:30,
  y = rep(c(10L, 12L, 11L, 13L, 9L, 14L), 5L)
)

analyse <- function(...) {
  autospc(values_data,
    chart_type = "C\'",
    x = "x",
    y = "y",
    plot_chart = FALSE,
    ...
  )
}

# the same call, leaving plot_chart to the caller
analyse_plotting <- function(...) {
  autospc(values_data,
    chart_type = "C\'",
    x = "x",
    y = "y",
    ...
  )
}


# floating_median


test_that("floating_median takes each of the values it accepts", {
  # the median column is always returned, so what the value decides is whether
  # a median is drawn into it. This series has no shift rule break in the
  # window, so "auto" draws none.
  expect_true(all(is.na(analyse(floating_median = "no")$median)))
  expect_false(all(is.na(analyse(floating_median = "yes")$median)))
  expect_true(all(is.na(analyse(floating_median = "auto")$median)))
})


test_that("floating_median defaults to no when it is not given", {
  expect_true(all(is.na(analyse()$median)))
})


test_that("a floating_median value in the wrong case is an error", {
  expect_error(
    analyse(floating_median = "Yes"),
    "must be one of"
  )
})


test_that("the floating_median error names the argument and the value", {
  expect_error(
    analyse(floating_median = "banana"),
    "`floating_median`.*\"banana\""
  )
})


test_that("floating_median does not accept an abbreviation", {
  expect_error(
    analyse(floating_median = "a"),
    "must be one of"
  )
})


test_that("floating_median does not accept a value that is not a string", {
  expect_error(analyse(floating_median = TRUE), "character")
  expect_error(analyse(floating_median = NULL), "character")
})


test_that("the chart holds one floating_median value however it was built", {
  chart <- autospc_chart(
    chart_type = "C\'",
    data = values_data,
    x = "x",
    y = "y"
  )

  expect_identical(chart$floating_median, "no")
})


# dispersion_chart_establishment

# three observations at each x, so that an XbarS chart has subgroups of three
pair_data <- data.frame(
  x = rep(1:30, each = 3L),
  y = rep(c(10, 12, 11, 13, 9, 14), 15L)
)

# data each chart type accepts: the X, MR and XMR charts refuse a repeated x,
# and the P and U charts need a denominator
data_for <- function(chart_type) {
  if (chart_type %in% c("XMR", "X", "MR")) {
    return(values_data)
  }

  if (chart_type %in% c("P", "P\'", "U", "U\'")) {
    return(dplyr::mutate(pair_data, n = 100))
  }

  return(pair_data)
}

analyse_type <- function(chart_type, ...) {
  autospc(data_for(chart_type),
    chart_type = chart_type,
    x = "x",
    y = "y",
    plot_chart = FALSE,
    ...
  )
}

# the chart objects a call builds, for reading the values they hold
charts_of <- function(chart_type, ...) {
  plot <- autospc(data_for(chart_type),
    chart_type = chart_type,
    x = x,
    y = y,
    ...
  )

  return(autospc_plot_charts(plot))
}


test_that("dispersion_chart_establishment takes each of the values it accepts", {
  for (value in c("independent", "forced", "shared")) {
    for (chart_type in names(autospc_pair_types())) {
      charts <- charts_of(chart_type, dispersion_chart_establishment = value)

      expect_identical(
        charts$location$dispersion_chart_establishment,
        value,
        info = paste(chart_type, value)
      )
      expect_identical(
        charts$dispersion$dispersion_chart_establishment,
        value,
        info = paste(chart_type, value)
      )
    }
  }
})


test_that("dispersion_chart_establishment defaults to forced", {
  for (chart_type in names(autospc_pair_types())) {
    charts <- charts_of(chart_type)

    expect_identical(
      charts$location$dispersion_chart_establishment,
      "forced",
      info = chart_type
    )
    expect_identical(
      charts$dispersion$dispersion_chart_establishment,
      "forced",
      info = chart_type
    )
  }
})


test_that("the dispersion_chart_establishment error names the argument and the value", {
  expect_error(
    analyse_type("XMR", dispersion_chart_establishment = "banana"),
    "`dispersion_chart_establishment`.*\"banana\""
  )
})


test_that("the dispersion_chart_establishment error names the function the caller called", {
  caught <- tryCatch(
    analyse_type("XMR", dispersion_chart_establishment = "banana"),
    error = function(e) e
  )

  expect_identical(as.character(conditionCall(caught)[[1L]]), "autospc")
})


test_that("dispersion_chart_establishment does not accept a different case or an abbreviation", {
  expect_error(
    analyse_type("XMR", dispersion_chart_establishment = "Forced"),
    "must be one of"
  )
  expect_error(
    analyse_type("XMR", dispersion_chart_establishment = "f"),
    "must be one of"
  )
})


test_that("dispersion_chart_establishment set for a pair gives no warning", {
  for (chart_type in names(autospc_pair_types())) {
    expect_no_warning(
      analyse_type(chart_type, dispersion_chart_establishment = "forced"),
      class = "autospc_dispersion_chart_establishment_ignored_warning"
    )
  }
})


test_that("dispersion_chart_establishment set for a chart type that is not a pair warns", {
  pairs <- names(autospc_pair_types())

  for (chart_type in setdiff(autospc_chart_types(), pairs)) {
    expect_warning(
      analyse_type(chart_type, dispersion_chart_establishment = "forced"),
      paste0(
        "`dispersion_chart_establishment` applies only to the pairs \"XMR\", ",
        "\"XbarS\" and \"XbarR\", so it is ignored for chart_type = \"",
        chart_type, "\"."
      ),
      fixed = TRUE,
      class = "autospc_dispersion_chart_establishment_ignored_warning",
      info = chart_type
    )
  }
})


test_that("dispersion_chart_establishment set to its default for a chart type that is not a pair warns", {
  expect_warning(
    analyse_type("C", dispersion_chart_establishment = "independent"),
    class = "autospc_dispersion_chart_establishment_ignored_warning"
  )
})


test_that("dispersion_chart_establishment left unset for a chart type that is not a pair gives no warning", {
  expect_no_warning(
    analyse_type("C"),
    class = "autospc_dispersion_chart_establishment_ignored_warning"
  )
})


test_that("facet_stages warns where dispersion_chart_establishment is set for a chart type that is not a pair", {
  facets <- function(chart_type, ...) {
    facet_stages(data_for(chart_type),
      split_at = 20,
      chart_type = chart_type,
      x = "x",
      y = "y",
      period_min = 10L,
      plot_chart = FALSE,
      ...
    )
  }

  expect_warning(
    facets("C", dispersion_chart_establishment = "forced"),
    class = "autospc_dispersion_chart_establishment_ignored_warning"
  )
  expect_no_warning(
    facets("XMR", dispersion_chart_establishment = "forced"),
    class = "autospc_dispersion_chart_establishment_ignored_warning"
  )
  expect_no_warning(
    facets("C"),
    class = "autospc_dispersion_chart_establishment_ignored_warning"
  )
})


test_that("facet_stages checks the dispersion_chart_establishment value", {
  expect_error(
    facet_stages(values_data,
      split_at = 20,
      chart_type = "XMR",
      x = "x",
      y = "y",
      dispersion_chart_establishment = "banana"
    ),
    "must be one of"
  )
})


test_that("a chart built without dispersion_chart_establishment holds forced", {
  chart <- autospc_chart(
    chart_type = "C\'",
    data = values_data,
    x = "x",
    y = "y"
  )

  expect_identical(chart$dispersion_chart_establishment, "forced")
})


# the Boolean arguments


test_that("the Boolean arguments are the ones autospc defaults to TRUE or FALSE", {
  expect_setequal(
    autospc_flag_arguments(),
    c(
      "aggregation_na_rm",
      "baseline_only",
      "establish_every_shift",
      "no_regrets",
      "overhanging_reversions",
      "na_ends_pattern",
      "highlight_exclusions",
      "plot_chart",
      "show_limits",
      "keep_candidate_tables",
      "use_caption",
      "include_annotations",
      "basic_annotations",
      "align_labels",
      "flip_labels",
      "annotation_arrows"
    )
  )
})


# plot_chart is one of the arguments under test, so the call is built here
# rather than through analyse(), which sets plot_chart itself.
call_with <- function(name,
                      value) {
  given <- list(values_data, chart_type = "C\'", x = "x", y = "y")
  given[[name]] <- value

  return(given)
}


test_that("every Boolean argument rejects a string", {
  for (name in autospc_flag_arguments()) {
    expect_error(
      do.call(autospc, call_with(name, "banana")),
      paste0("`", name, "` must be TRUE or FALSE"),
      info = name
    )
  }
})


test_that("every Boolean argument rejects NA", {
  for (name in autospc_flag_arguments()) {
    expect_error(
      do.call(autospc, call_with(name, NA)),
      paste0("`", name, "` must be TRUE or FALSE"),
      info = name
    )
  }
})


test_that("a Boolean argument accepts 1 and 0", {
  expect_identical(
    match_flag(1, "use_caption"),
    TRUE
  )
  expect_identical(
    match_flag(0L, "use_caption"),
    FALSE
  )
})


test_that("1 and 0 reach the argument they were given for", {
  # plot_chart decides what autospc() returns, so the coerced value shows in
  # the result rather than only in the object
  expect_s3_class(
    suppressWarnings(analyse_plotting(plot_chart = 1)),
    "autospc_plot"
  )
  expect_s3_class(analyse_plotting(plot_chart = 0), "data.frame")
})


test_that("a Boolean argument rejects a number that is not 1 or 0", {
  expect_error(
    match_flag(2, "align_labels"),
    "`align_labels` must be TRUE or FALSE, not 2"
  )
})


# verbosity


test_that("verbosity above the range is taken as the top of it", {
  expect_identical(match_range(5, "verbosity", range = c(0L, 2L)), 2L)
})


test_that("verbosity below the range is taken as the bottom of it", {
  expect_identical(match_range(-1, "verbosity", range = c(0L, 2L)), 0L)
})


test_that("verbosity between two whole numbers is the next one up", {
  expect_identical(match_range(0.4, "verbosity", range = c(0L, 2L)), 1L)
  expect_identical(match_range(1.5, "verbosity", range = c(0L, 2L)), 2L)
})


# capture.output() prints the value of the expression as well, so the result is
# assigned rather than returned
log_of <- function(...) {
  return(capture.output({
    result <- analyse(...)
  }))
}


test_that("a verbosity above the range logs as much as the top of it", {
  top <- log_of(verbosity = 2)

  expect_gt(length(top), 0L)
  expect_identical(log_of(verbosity = 5), top)
})


test_that("a verbosity below the range logs nothing", {
  expect_length(log_of(verbosity = -1), 0L)
})


test_that("a fractional verbosity logs as much as the next whole number up", {
  expect_identical(log_of(verbosity = 0.4), log_of(verbosity = 1))
  expect_identical(log_of(verbosity = 1.6), log_of(verbosity = 2))
})


test_that("verbosity rejects a value that is not a number", {
  expect_error(
    analyse(verbosity = "two"),
    "`verbosity` must be a number from 0 to 2"
  )
})


# facet_stages runs the same checks


test_that("facet_stages checks the values it is given", {
  expect_error(
    facet_stages(values_data,
      split_at = 20,
      chart_type = "C\'",
      x = "x",
      y = "y",
      floating_median = "Yes"
    ),
    "must be one of"
  )

  expect_error(
    facet_stages(values_data,
      split_at = 20,
      chart_type = "C\'",
      x = "x",
      y = "y",
      use_caption = "banana"
    ),
    "`use_caption` must be TRUE or FALSE"
  )
})


test_that("facet_stages checks its own plot_chart argument", {
  expect_error(
    facet_stages(values_data,
      split_at = 20,
      chart_type = "C\'",
      x = "x",
      y = "y",
      plot_chart = "banana"
    ),
    "`plot_chart` must be TRUE or FALSE"
  )
})


# the numeric arguments


test_that("every numeric argument is checked", {
  # the kinds cannot be read off the signature, so this is the list that is
  # expected
  expect_setequal(
    names(autospc_numeric_arguments()),
    c(
      "period_min",
      "baseline_length",
      "shift_rule_threshold",
      "floating_median_n",
      "max_exclusions",
      "mr_screen_max_loops",
      "centre_line_tolerance",
      "point_size",
      "line_width_sf",
      "annotation_size",
      "annotation_arrow_curve",
      "upper_annotation_sf",
      "lower_annotation_sf",
      "override_y_lim",
      "x_break",
      "x_pad_end",
      "extend_limits_to",
      "display_window",
      "force_restart_at",
      "prevent_establishment_in",
      "restart_after_gap"
    )
  )
})


test_that("every numeric argument rejects a string", {
  for (name in names(autospc_numeric_arguments())) {
    expect_error(
      do.call(autospc, call_with(name, "banana")),
      paste0("`", name, "` must be"),
      info = name
    )
  }
})


test_that("a count argument rejects zero, a negative and a fraction", {
  expect_error(match_number(0, "period_min", "count"), "one or more")
  expect_error(match_number(-5, "period_min", "count"), "one or more")
  expect_error(match_number(21.5, "period_min", "count"), "one or more")

  expect_identical(match_number(21L, "period_min", "count"), 21L)
})


test_that("max_exclusions accepts zero, which excludes nothing", {
  expect_identical(match_number(0, "max_exclusions", "count_from_zero"), 0)

  result <- analyse(max_exclusions = 0)

  expect_false(any(result$excluded, na.rm = TRUE))
})


test_that("max_exclusions rejects Inf, which would not terminate", {
  # find_extremes() loops max_exclusions times with no other way out
  expect_error(
    match_number(Inf, "max_exclusions", "count_from_zero"),
    "whole number of zero or more"
  )
})


test_that("mr_screen_max_loops accepts zero and Inf", {
  expect_identical(match_number(0, "mr_screen_max_loops", "loops"), 0)
  expect_identical(match_number(Inf, "mr_screen_max_loops", "loops"), Inf)
})


test_that("centre_line_tolerance takes a fraction but not a negative", {
  expect_identical(
    match_number(0.5, "centre_line_tolerance", "non_negative"),
    0.5
  )
  expect_error(
    match_number(-1, "centre_line_tolerance", "non_negative"),
    "zero or more"
  )
})


test_that("a size argument rejects zero and a negative", {
  expect_error(match_number(0, "point_size", "positive"), "above zero")
  expect_error(match_number(-1, "point_size", "positive"), "above zero")

  expect_identical(match_number(1.5, "point_size", "positive"), 1.5)
})


test_that("an axis value is not restricted to a number", {
  # x_break is a difftime where the horizontal axis holds dates, and the axis
  # is not meant to be limited to the types it holds today
  expect_identical(
    match_axis_value(as.difftime(2, units = "days"), "x_break"),
    as.difftime(2, units = "days")
  )
  expect_identical(
    match_axis_value(as.Date("2020-01-01"), "extend_limits_to"),
    as.Date("2020-01-01")
  )
  expect_identical(match_axis_value(40, "extend_limits_to"), 40)
})


test_that("an axis value rejects more than one value and NA", {
  expect_error(match_axis_value(c(1, 2), "x_break"), "a single value")
  expect_error(match_axis_value(NA, "x_break"), "a single value")
})


test_that("x_break accepts text naming an interval that seq() accepts", {
  for (interval in c("month", "months", "3 months", "quarter", "1 year")) {
    expect_identical(match_axis_step(interval, "x_break"), interval)
  }

  expect_identical(match_axis_step(30, "x_break"), 30)
})


test_that("x_break that is not text is checked as an axis value", {
  expect_error(match_axis_step(c(1, 2), "x_break"), "a single value")
  expect_error(match_axis_step(NA, "x_break"), "a single value")
})


test_that("x_break rejects other text", {
  for (bad in c("banana", "0 months", "-1 month", "3  months", "monthly", "hour")) {
    expect_error(
      match_axis_step(bad, "x_break"),
      "text naming an interval",
      info = bad
    )
  }

  expect_error(
    match_axis_step(c("1 month", "2 months"), "x_break"),
    "text naming an interval"
  )
  expect_error(match_axis_step(NA_character_, "x_break"), "naming an interval")
})


test_that("an argument autospc declares as NULL accepts NULL", {
  for (name in names(autospc_numeric_arguments())) {
    if (!is.null(autospc_default(name))) {
      next
    }

    # given[[name]] <- NULL would remove the element rather than set it
    given <- call_with(name, 1)
    given[name] <- list(NULL)
    given$plot_chart <- FALSE

    expect_s3_class(do.call(autospc, given), "data.frame")
  }
})


# extend_limits_to against the data, which is the one check that cannot be
# made from an argument's value alone


test_that("limits are only extended beyond the end of the data", {
  # values_data runs x = 1 to 30, so 30 is the end of it and not beyond it
  expect_error(analyse(extend_limits_to = 30), "beyond the end of the data")

  expect_error(analyse(extend_limits_to = 25), "beyond the end of the data")

  expect_s3_class(analyse(extend_limits_to = 40), "data.frame")
})


test_that("the error names the function the caller called", {
  # validate_arguments_against_data() is internal, so the error is reported
  # against autospc() rather than against itself
  caught <- tryCatch(analyse(extend_limits_to = 30), error = function(e) e)

  expect_identical(as.character(conditionCall(caught)[[1L]]), "autospc")
})


test_that("facet_stages checks against the whole series", {
  # every stage but the last is a prefix of the series, so a point inside the
  # series is beyond some stages and not others. The last stage is always the
  # whole series, so the whole series decides
  expect_error(
    facet_stages(values_data,
      split_at = c(10L, 20L, 30L),
      chart_type = "C", period_min = 5L,
      extend_limits_to = 25, plot_chart = FALSE
    ),
    "beyond the end of the data"
  )

  expect_s3_class(
    facet_stages(values_data,
      split_at = c(10L, 20L, 30L),
      chart_type = "C", period_min = 5L,
      extend_limits_to = 40, plot_chart = FALSE
    ),
    "data.frame"
  )
})


test_that("the check steps aside where there is no x to compare against", {
  # a column that is not in the data, so there is nothing to take a maximum
  # of. The column itself is reported by the code that looks for it
  caught <- character()

  withCallingHandlers(
    try(
      autospc(values_data,
        chart_type = "C", x = nosuch, y = y,
        period_min = 5L, extend_limits_to = 40, plot_chart = FALSE
      ),
      silent = TRUE
    ),
    warning = function(w) {
      caught <<- c(caught, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(caught, 0L)

  # every x missing, which warns about the rows it drops but not about taking
  # a maximum of nothing
  no_x <- data.frame(x = rep(NA_integer_, 30L), y = values_data$y)

  caught <- character()

  withCallingHandlers(
    autospc(no_x,
      chart_type = "C", period_min = 5L,
      extend_limits_to = 40, plot_chart = FALSE
    ),
    warning = function(w) {
      caught <<- c(caught, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_false(any(grepl("maximum", caught, fixed = TRUE)))
})


# the arguments that take a single string


test_that("a string argument takes a single string, and NULL where it may", {
  # the value each one is given where it is accepted: log_file_path is written
  # to, so it is given a path rather than a word
  accepted <- list(
    title = "Something",
    subtitle = "Something",
    override_x_title = "Something",
    override_y_title = "Something",
    log_file_path = file.path(tempdir(), "argument_values_log.csv")
  )

  expect_setequal(names(accepted), autospc_string_arguments())

  for (name in autospc_string_arguments()) {
    expect_s3_class(
      do.call(analyse, stats::setNames(accepted[name], name)),
      "data.frame"
    )

    expect_error(
      do.call(analyse, stats::setNames(list(42), name)),
      "must be a single string",
      info = name
    )

    expect_error(
      do.call(analyse, stats::setNames(list(c("a", "b")), name)),
      "must be a single string",
      info = name
    )

    # every one of them defaults to NULL, so NULL is left alone
    expect_s3_class(
      do.call(analyse, stats::setNames(list(NULL), name)),
      "data.frame"
    )
  }

  unlink(accepted$log_file_path)
})


# the arguments that take a colour


test_that("chart_palette takes colours named by a rule's id or excluded", {
  for (palette in list(
    c(rule1 = "red"),
    c(rule2 = "#ff0000", excluded = "grey40"),
    c(rule12 = "navy")
  )) {
    expect_s3_class(analyse(chart_palette = palette), "data.frame")
  }
})


test_that("chart_palette refuses what is not a named vector of colours", {
  expect_error(
    analyse(chart_palette = 3),
    "must be a named character vector of colours"
  )
  expect_error(
    analyse(chart_palette = "red"),
    "must be named `rule` followed by a rule's id"
  )
  expect_error(
    analyse(chart_palette = c(rule0 = "red")),
    "must be named `rule` followed by a rule's id"
  )
  expect_error(
    analyse(chart_palette = c(outside = "red")),
    "must be named `rule` followed by a rule's id"
  )
  expect_error(
    analyse(chart_palette = c(rule1 = "red", rule1 = "blue")),
    "names `rule1` more than once"
  )
  expect_error(
    analyse(chart_palette = c(rule1 = "notacolour")),
    "`chart_palette[\"rule1\"]` must be a colour",
    fixed = TRUE
  )
})


test_that("a bad colour is refused whether or not the chart would use it", {
  # values_data has no rule 9, so the colour would never be drawn. It is
  # still checked, because another rule set would use it
  expect_error(
    analyse(chart_palette = c(rule9 = "notacolour")),
    "must be a colour"
  )
})


# display_window


test_that("display_window takes two points on the horizontal axis, NA at either end", {
  for (window in list(c(5, 20), c(NA, 20), c(5, NA), c(5L, 40L))) {
    expect_s3_class(analyse(display_window = window), "data.frame")
  }
})


test_that("display_window takes dates for a horizontal axis of dates", {
  expect_s3_class(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      display_window = as.Date(c("2021-01-01", "2024-07-01")),
      max_exclusions = 3L,
      plot_chart = FALSE
    ),
    "data.frame"
  )
})


test_that("display_window must be two values", {
  for (window in list(5, c(1, 2, 3), "banana")) {
    expect_error(
      analyse(display_window = window),
      "`display_window` must be",
      info = deparse(window)
    )
  }
})


test_that("display_window must start before it ends", {
  expect_error(analyse(display_window = c(20, 5)), "`display_window`")
})


test_that("display_window must be of the same type as x", {
  expect_error(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      display_window = c(5, 20),
      plot_chart = FALSE
    ),
    "`display_window` must be of the same type as `x`",
    fixed = TRUE
  )
})


test_that("display_window must overlap the data", {
  # values_data runs from 1 to 30
  expect_error(analyse(display_window = c(40, 50)), "overlap")
})


# force_restart_at and prevent_establishment_in


test_that("force_restart_at takes one or more points on the horizontal axis", {
  # a period_min short enough for every segment to have limits, since a segment
  # without them is warned about
  for (restarts in list(15, c(10, 20), 15L)) {
    expect_s3_class(
      analyse(force_restart_at = restarts, period_min = 5L),
      "data.frame"
    )
  }
})


test_that("force_restart_at takes dates for a horizontal axis of dates", {
  expect_s3_class(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      force_restart_at = as.Date(c("2015-01-01", "2020-04-01")),
      max_exclusions = 3L,
      plot_chart = FALSE
    ),
    "data.frame"
  )
})


test_that("force_restart_at rejects NA, text and a list", {
  for (restarts in list(NA, c(10, NA), "banana", list(10, 20))) {
    expect_error(
      analyse(force_restart_at = restarts),
      "`force_restart_at` must be one or more values",
      info = deparse(restarts)
    )
  }
})


test_that("force_restart_at must be of the same type as x", {
  expect_error(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      force_restart_at = 20,
      plot_chart = FALSE
    ),
    "`force_restart_at` must be of the same type as `x`",
    fixed = TRUE
  )
})


test_that("force_restart_at accepts points outside the data", {
  # values_data runs from 1 to 30
  expect_s3_class(analyse(force_restart_at = c(-5, 40)), "data.frame")
})


test_that("prevent_establishment_in takes a range or a list of ranges", {
  for (ranges in list(
    c(5, 10),
    c(NA, 10),
    c(5, NA),
    c(NA, NA),
    c(5, 5),
    list(c(5, 10)),
    list(c(5, 10), c(20, NA))
  )) {
    expect_s3_class(
      analyse(prevent_establishment_in = ranges),
      "data.frame"
    )
  }
})


test_that("prevent_establishment_in takes dates for a horizontal axis of dates", {
  expect_s3_class(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      prevent_establishment_in = list(
        as.Date(c("2015-01-01", "2016-01-01")),
        as.Date(c("2020-04-01", NA))
      ),
      max_exclusions = 3L,
      plot_chart = FALSE
    ),
    "data.frame"
  )
})


test_that("one range given to prevent_establishment_in is held on the chart as a list containing it", {
  from_pair <- autospc_plot_charts(
    analyse_plotting(prevent_establishment_in = c(5, 10))
  )[[1]]
  from_list <- autospc_plot_charts(
    analyse_plotting(prevent_establishment_in = list(c(5, 10)))
  )[[1]]

  expect_identical(from_pair$prevent_establishment_in, list(c(5, 10)))
  expect_identical(from_list$prevent_establishment_in, list(c(5, 10)))
})


test_that("prevent_establishment_in rejects anything that is not ranges", {
  for (ranges in list(
    5,
    c(1, 2, 3),
    "banana",
    c(10, 5),
    list(),
    list(c(5, 10), c(20, 15)),
    list(c(5, 10), 20)
  )) {
    expect_error(
      analyse(prevent_establishment_in = ranges),
      "`prevent_establishment_in` must be a range",
      info = deparse(ranges)
    )
  }
})


test_that("prevent_establishment_in must be of the same type as x", {
  expect_error(
    autospc(ed_attendances_monthly,
      x = month_start, y = att_all, chart_type = "C",
      prevent_establishment_in = list(c(5, 20)),
      plot_chart = FALSE
    ),
    "`prevent_establishment_in` must be of the same type as `x`",
    fixed = TRUE
  )
})


test_that("prevent_establishment_in accepts ranges outside the data", {
  # values_data runs from 1 to 30
  expect_s3_class(
    analyse(prevent_establishment_in = list(c(-10, -5), c(40, 50))),
    "data.frame"
  )
})


# restart_after_gap


test_that("restart_after_gap takes a whole number of one or more, or Inf", {
  for (gap in list(1L, 5, Inf)) {
    expect_s3_class(
      analyse(restart_after_gap = gap),
      "data.frame"
    )
  }
})


test_that("restart_after_gap rejects anything but a whole number or Inf", {
  for (gap in list(0L, -1, 2.5, NA, -Inf, c(3, 4), "banana")) {
    expect_error(
      analyse(restart_after_gap = gap),
      "`restart_after_gap` must be a whole number of one or more, or Inf",
      info = deparse(gap)
    )
  }
})


test_that("restart_after_gap is period_min unless the caller sets it", {
  chart_with <- function(...) {
    plot <- autospc(values_data, chart_type = "C'", x = x, y = y, ...)

    return(autospc_plot_charts(plot)[[1]])
  }

  expect_identical(chart_with()$restart_after_gap, 21L)
  expect_identical(chart_with(period_min = 25L)$restart_after_gap, 25L)
  expect_identical(chart_with(baseline_length = 10L)$restart_after_gap, 21L)
  expect_identical(
    chart_with(period_min = 25L, restart_after_gap = 4L)$restart_after_gap,
    4L
  )
})


test_that("facet_stages checks restart_after_gap", {
  expect_error(
    facet_stages(values_data,
      split_at = 20L, chart_type = "C'", x = x, y = y,
      restart_after_gap = 0L
    ),
    "`restart_after_gap` must be a whole number of one or more, or Inf"
  )
})


test_that("facet_stages checks force_restart_at and prevent_establishment_in", {
  expect_error(
    facet_stages(values_data,
      split_at = 20L, chart_type = "C'", x = x, y = y,
      force_restart_at = "banana"
    ),
    "`force_restart_at` must be one or more values"
  )
  expect_error(
    facet_stages(values_data,
      split_at = 20L, chart_type = "C'", x = x, y = y,
      prevent_establishment_in = c(10, 5)
    ),
    "`prevent_establishment_in` must be a range"
  )
})


# floating_median_style


test_that("floating_median_style takes a list of colour, linetype and linewidth", {
  styles <- list(
    list(colour = "navy", linetype = "dashed", linewidth = 1),
    list(colour = "#ff0000"),
    list(linetype = "13"),
    list(linetype = 2L),
    list(linewidth = 0.2),
    list()
  )

  for (style in styles) {
    expect_s3_class(
      analyse(floating_median_style = style),
      "data.frame"
    )
  }
})


test_that("floating_median_style must be a list with named elements", {
  expect_error(
    analyse(floating_median_style = "red"),
    "`floating_median_style` must be a list"
  )

  expect_error(
    analyse(floating_median_style = list("red")),
    "`floating_median_style` must be a list"
  )
})


test_that("an element floating_median_style does not use is an error", {
  expect_error(
    analyse(floating_median_style = list(color = "navy")),
    "`color`"
  )
})


test_that("the colour in floating_median_style is checked as a colour", {
  for (value in list("notacolour", c("red", "blue"), NA)) {
    expect_error(
      analyse(floating_median_style = list(colour = value)),
      "`floating_median_style$colour` must be a colour",
      fixed = TRUE
    )
  }
})


test_that("the linetype in floating_median_style is checked as a line type", {
  for (value in list("banana", "123", "1G", "10", c("13", "42"), NA, -1L)) {
    expect_error(
      analyse(floating_median_style = list(linetype = value)),
      "`floating_median_style$linetype` must be a line type",
      fixed = TRUE
    )
  }
})


test_that("the linewidth in floating_median_style is a positive number", {
  for (value in list(0, -1, "thick", c(1, 2), NA)) {
    expect_error(
      analyse(floating_median_style = list(linewidth = value)),
      "`floating_median_style$linewidth` must be",
      fixed = TRUE
    )
  }
})


test_that("a bad floating_median_style is refused whether or not a median is drawn", {
  # analyse() leaves floating_median at "no". The style is still checked,
  # because a later call with a median would use it
  expect_error(
    analyse(floating_median_style = list(colour = "notacolour")),
    "must be a colour"
  )
})


# x_date_format


test_that("x_date_format holds at least one % code", {
  expect_s3_class(analyse(x_date_format = "%b %Y"), "data.frame")

  expect_error(analyse(x_date_format = 42), "must be a single string")

  # a format with no % code formats every date as itself, so every label on
  # the axis would read the same
  expect_error(analyse(x_date_format = "nonsense"), "at least one % code")
})
