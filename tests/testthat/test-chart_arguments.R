# autospc() selects chart_args and visualisation_params from the arguments of
# the call, by the names in autospc_chart_parameters() and
# visualisation_param_names(). These tests check that every parameter named in
# those two functions arrives where it is meant to.

argument_data <- data.frame(
  x = 1:30,
  y = rep(c(10L, 12L, 11L, 13L, 9L, 14L), 5L)
)

# One value per chart parameter, different from that parameter's default. The
# values only need to be valid: no assertion below is about what the analysis
# does with them.
chart_argument_alternatives <- list(
  aggregation_na_rm = TRUE,
  period_min = 25,
  baseline_length = 25L,
  shift_rule_threshold = 7L,
  baseline_only = TRUE,
  establish_every_shift = TRUE,
  no_regrets = FALSE,
  overhanging_reversions = FALSE,
  force_restart_at = 15,
  # given as a list of ranges, because one range given on its own is held on
  # the chart as a list containing it
  prevent_establishment_in = list(c(5, 10)),
  restart_after_gap = 3L,
  dispersion_chart_establishment = "shared",
  na_ends_pattern = FALSE,
  max_exclusions = 1,
  mr_screen_max_loops = 2L,
  centre_line_tolerance = 0.5,
  rules = rule_set("nelson"),
  floating_median = "yes",
  floating_median_n = 8L,
  # limits can only be extended to a point beyond the end of the data
  extend_limits_to = 40,
  keep_candidate_tables = TRUE
)


test_that("the deprecated arguments are the ones autospc declares as deprecated", {
  # the deprecated arguments are found by their default rather than named, and
  # this is the list that is expected
  expect_identical(
    autospc_deprecated_arguments(),
    c("na_ends_run", "r1_col", "r2_col")
  )
})


test_that("show_mr and write_table are no longer arguments of autospc", {
  expect_false(any(c("show_mr", "write_table") %in% names(formals(autospc))))
  expect_error(
    autospc(data.frame(x = 1:30, y = 1:30), chart_type = "X", show_mr = FALSE),
    "unused argument"
  )
})


test_that("the alternatives cover every chart parameter", {
  # a chart parameter added later has to be given a value here before the test
  # below can cover it, so this check fails until it is
  expect_setequal(
    names(chart_argument_alternatives),
    autospc_chart_parameters()
  )
})


test_that("every chart parameter autospc takes reaches the chart", {
  for (parameter in autospc_chart_parameters()) {
    given <- chart_argument_alternatives[parameter]

    # overhanging_reversions = FALSE is an error with no_regrets = TRUE, the
    # default, so it is given with no_regrets = FALSE
    if (identical(parameter, "overhanging_reversions")) {
      given <- c(given, no_regrets = FALSE)
    }

    from_autospc <- suppressWarnings(
      rlang::exec(autospc,
        argument_data,
        chart_type = "C",
        !!!given
      )
    )

    expected <- given[[parameter]]

    # a C chart is not half of a pair, so records "independent" whatever it
    # is given; test-argument_values.R tests the value on both charts of a pair
    if (identical(parameter, "dispersion_chart_establishment")) {
      expected <- "independent"
    }

    expect_identical(autospc_plot_charts(from_autospc)[[1]][[parameter]],
      expected,
      info = parameter
    )
  }
})


test_that("every visualisation parameter reaches the plot object", {
  # These six are not compared: where the caller passes NULL, autospc() replaces
  # it with a value taken from the data or the chart type, so the value recorded
  # on the plot object is not the value passed in.
  resolved <- c(
    "title", "subtitle",
    "override_x_title", "override_y_title",
    "upper_annotation_sf", "lower_annotation_sf"
  )

  plot <- suppressWarnings(
    autospc(argument_data, chart_type = "C", period_min = 21L)
  )

  expect_setequal(
    names(autospc_plot_visualisation_params(plot)),
    visualisation_param_names()
  )

  for (parameter in setdiff(visualisation_param_names(), resolved)) {
    given <- list(1.5)
    names(given) <- parameter

    # 1.5 is a valid value for the numeric parameters; the logical and character
    # parameters need a value of their own type
    if (is.logical(autospc_default(parameter))) {
      given[[parameter]] <- !autospc_default(parameter)
    }

    if (is.list(autospc_default(parameter))) {
      # a list parameter takes a list; every element is given, so the value
      # recorded is the value given
      given[[parameter]] <- list(
        colour = "navy",
        linetype = "dashed",
        linewidth = 1.5
      )
    }

    if (identical(parameter, "display_window")) {
      # two points on the horizontal axis, which runs from 1 to 30
      given[[parameter]] <- c(5, 20)
    }

    if (identical(parameter, "chart_palette")) {
      # a named vector of colours, whose default is NULL
      given[[parameter]] <- c(rule1 = "red")
    }

    if (identical(parameter, "override_y_lim")) {
      # a numeric parameter that is checked against the series needs a value
      # that passes that check too
      given[[parameter]] <- 20
    }

    if (is.character(autospc_default(parameter))) {
      # a character parameter that is checked for more than being a string
      # needs a value that passes that check too
      given[[parameter]] <- switch(parameter,
        x_date_format = "%b %Y",
        floating_median_labels = "all",
        "given"
      )
    }

    drawn_with <- suppressWarnings(
      rlang::exec(autospc,
        argument_data,
        chart_type = "C",
        period_min = 21L,
        !!!given
      )
    )

    expect_identical(
      autospc_plot_visualisation_params(drawn_with,
        parameter = parameter
      ),
      given[[parameter]],
      info = parameter
    )
  }
})
