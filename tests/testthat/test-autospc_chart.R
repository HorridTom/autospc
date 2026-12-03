# autospc_chart() and build_charts() each list the chart types
# separately, so this mapping is written out once and used by both sets of
# tests below
factory_classes <- c(
  "C" = "autospc_chart_c",
  "C'" = "autospc_chart_cp",
  "P" = "autospc_chart_p",
  "P'" = "autospc_chart_pp",
  "U" = "autospc_chart_u",
  "U'" = "autospc_chart_up",
  "X" = "autospc_chart_x",
  "MR" = "autospc_chart_mr",
  "Xbar" = "autospc_chart_xbar",
  "S" = "autospc_chart_s",
  "Xbar(R)" = "autospc_chart_xbar_r",
  "R" = "autospc_chart_r"
)

test_that("the class mapping covers every chart type that is not a pair", {
  expect_setequal(
    names(factory_classes),
    setdiff(autospc_chart_types(), names(autospc_pair_types()))
  )
})

# n is the denominator for P, P', U and U', n and s the subgroup size and
# standard deviation for Xbar and S, and n and r the subgroup size and range for
# R. The other types select only x and y.
factory_data <- data.frame(
  x = 1:5,
  y = c(3, 4, 2, 5, 3),
  n = rep(20L, 5),
  s = c(1.2, 0.8, 1.5, 1.1, 0.9),
  r = c(4.1, 3.2, 5.0, 3.8, 3.1)
)


test_that("new_autospc_chart rejects an object that is not a list", {
  expect_error(new_autospc_chart("not a list"), "is\\.list")
})


test_that("validate_autospc_chart rejects a list that is not a chart", {
  bare_list <- assemble_chart_list(data = test_data, x = "x", y = "y")

  expect_error(
    validate_autospc_chart(bare_list),
    "Not an autospc_chart object"
  )
})


test_that("y_axis_title has no method for a bare autospc_chart", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_error(y_axis_title(bare_chart), "no applicable method")
})


test_that("aggregate_data returns a bare autospc_chart unchanged", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_identical(aggregate_data(bare_chart), bare_chart)
})


test_that("chart_type_label has no method for a bare autospc_chart", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_error(chart_type_label(bare_chart), "no applicable method")
})


test_that("calculate_limits has no method for a bare autospc_chart", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_error(
    calculate_limits(bare_chart, period = test_data, exclusion_points = NULL),
    "no applicable method"
  )
})


# Catch deviations between autospc_chart_elements() (validation) and
# assemble_chart_list() (creation via helper)

test_that("assemble_chart_list assembles exactly the chart elements", {
  bare_list <- assemble_chart_list(data = test_data, x = "x", y = "y")

  expect_setequal(names(bare_list), autospc_chart_elements())
})


test_that("every assemble_chart_list argument is a chart element", {
  expect_identical(
    setdiff(names(formals(assemble_chart_list)), autospc_chart_elements()),
    character(0)
  )
})


# autospc_chart()

test_that("autospc_chart returns the right class for every type it handles", {
  for (chart_type in names(factory_classes)) {
    chart <- autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y",
      n = "n",
      s = "s",
      r = "r"
    )

    expect_identical(class(chart),
      c(factory_classes[[chart_type]], "autospc_chart"),
      info = chart_type
    )
  }
})


test_that("n, s and r are not required by the types that do not use them", {
  # only the P, P', U, U', Xbar, S and R branches use n, only the Xbar and S
  # branches use s, and only the R branch uses r. R does not evaluate an
  # argument that nothing looks at, so the other four must build with none of
  # them supplied
  for (chart_type in c("C", "C'", "X", "MR")) {
    expect_no_error(autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y"
    ))
  }
})


test_that("n is required by the charts with a denominator", {
  for (chart_type in c("P", "P'", "U", "U'")) {
    expect_error(
      autospc_chart(
        chart_type = chart_type,
        data = factory_data,
        x = "x",
        y = "y"
      ),
      "argument \"n\" is missing"
    )
  }
})


test_that("an unknown chart type errors rather than returning NULL", {
  # a switch() with no matching branch and no default returns NULL without
  # printing anything, so a mistyped chart type would produce a NULL chart that
  # went on to fail somewhere else entirely
  expect_error(
    autospc_chart(
      chart_type = "Q",
      data = factory_data,
      x = "x",
      y = "y"
    ),
    "No autospc_chart class for chart_type"
  )
})


test_that("XMR is an accepted chart type but autospc_chart cannot build it", {
  # XMR asks for a pair of charts - an X and an MR - so no single object serves
  # it, and there is no autospc_chart_xmr class waiting to be written. Unlike
  # X, this does not change when the chart types are widened.

  expect_true("XMR" %in% autospc_chart_types())

  expect_error(
    autospc_chart(
      chart_type = "XMR",
      data = factory_data,
      x = "x",
      y = "y"
    ),
    "No autospc_chart class for chart_type"
  )
})


test_that("arguments passed through ... reach the object", {
  chart <- autospc_chart(
    chart_type = "C",
    data = factory_data,
    x = "x",
    y = "y",
    period_min = 30L,
    no_regrets = FALSE
  )

  expect_identical(chart$period_min, 30L)
  expect_identical(chart$no_regrets, FALSE)
})


test_that("autospc_chart keeps data_original as passed", {
  chart <- autospc_chart(
    chart_type = "C",
    data = factory_data,
    x = "x",
    y = "y"
  )

  expect_identical(chart$data_original, factory_data)
})


# prepare_data()

test_that("prepare_data takes the series from y by default", {
  for (chart_type in c("C", "C'", "X")) {
    chart <- autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y"
    )

    prepared <- prepare_data(chart)

    expect_identical(prepared$data$series, chart$data$y, info = chart_type)

    # nothing else about the chart changes
    prepared$data$series <- NULL

    expect_identical(prepared, chart, info = chart_type)
  }
})


# n_effective_points()

test_that("n_effective_points counts the non-missing values of series", {
  chart <- autospc_chart(
    chart_type = "C",
    data = factory_data,
    x = "x",
    y = "y"
  )

  expect_identical(
    n_effective_points(chart,
      data = data.frame(series = c(1, NA, 3, 4))
    ),
    3L
  )
})


test_that("the classes other than MR count the rows as they are", {
  counted <- data.frame(series = c(1, NA, 3, 4))

  for (chart_type in c("C", "C'", "X")) {
    chart <- autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y"
    )

    expect_identical(n_effective_points(chart,
      data = counted
    ), 3L, info = chart_type)
  }
})


# limits_table_columns()

test_that("limits_table_columns is y by default", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_identical(limits_table_columns(bare_chart), "y")
})


test_that("the classes with no override keep y and nothing else", {
  # only P and P' calculate their limits from a column other than the series
  # they plot, so only they keep the denominator as well
  for (chart_type in c("C", "C'", "X", "MR")) {
    chart <- autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y"
    )

    expect_identical(limits_table_columns(chart), "y", info = chart_type)
  }
})


# build_charts()

test_that("every chart type except the pairs asks for one chart of its type", {
  single_types <- setdiff(autospc_chart_types(), names(autospc_pair_types()))

  for (chart_type in single_types) {
    charts <- build_charts(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y",
      n = "n",
      s = "s",
      r = "r"
    )

    expect_length(charts, 1L)

    expect_s3_class(charts[[1]], factory_classes[[chart_type]])
  }
})


test_that("XMR asks for two charts, X then MR", {
  charts <- build_charts(
    chart_type = "XMR",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n"
  )

  expect_named(charts, c("location", "dispersion"))

  expect_s3_class(charts$location, "autospc_chart_x")

  expect_s3_class(charts$dispersion, "autospc_chart_mr")
})


test_that("XbarS asks for two charts, Xbar then S", {
  charts <- build_charts(
    chart_type = "XbarS",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n",
    s = "s",
    r = "r"
  )

  expect_named(charts, c("location", "dispersion"))

  expect_s3_class(charts$location, "autospc_chart_xbar")

  expect_s3_class(charts$dispersion, "autospc_chart_s")
})


test_that("both charts of a pair carry the same specification", {
  charts <- build_charts(
    chart_type = "XMR",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n",
    period_min = 17L,
    shift_rule_threshold = 6L
  )

  expect_identical(charts[[1]]$period_min, 17L)

  expect_identical(charts[[2]]$period_min, 17L)

  expect_identical(
    charts[[1]]$shift_rule_threshold,
    charts[[2]]$shift_rule_threshold
  )
})


test_that("X is a chart type a user can pass", {
  expect_true("X" %in% autospc_chart_types())
})


test_that("every chart type a user can pass can be built", {
  # build_charts() takes its list from autospc_chart_types(), while
  # autospc_chart() names each chart type in a separate branch. Nothing else
  # checks that the two agree.
  for (chart_type in autospc_chart_types()) {
    expect_no_error(build_charts(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y",
      n = "n",
      s = "s",
      r = "r"
    ))
  }
})


# upper_annotation_sf_default()

test_that("centre line labels sit a tenth above the upper limit by default", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_identical(upper_annotation_sf_default(chart), 1.1)
})


# first_label_row(), label_accuracy(), y_axis_range()

test_that("the first centre line label goes on the first row with a centre line by default", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_identical(first_label_row(chart, cl = c(5, 5, 5)), 1L)
  expect_identical(first_label_row(chart, cl = c(NA, NA, 5)), 3L)
  expect_identical(first_label_row(chart, cl = c(NA, NA)), NA_integer_)
})


test_that("centre line labels are rounded to whole numbers by default", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_identical(label_accuracy(chart, ylimhigh = 1000), 1)
})


test_that("the default y axis range is a percentage scale", {
  bare_chart <- new_autospc_chart(assemble_chart_list(
    data = test_data,
    x = "x",
    y = "y"
  ))

  expect_identical(
    y_axis_range(bare_chart, data = limits_data),
    list(low = 0, high = 110)
  )
})


# the analysis slots


test_that("a new chart has empty result and history slots", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_true(all(c("result", "history") %in% autospc_chart_elements()))
  expect_identical(chart$result, list())
  expect_identical(chart$history, list())
})


test_that("validate_autospc_chart requires the analysis slots", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")
  chart$result <- NULL

  expect_error(
    validate_autospc_chart(chart),
    "element\\(s\\) not present: result"
  )
})


# chart_type_label() is the inverse of autospc_chart()


test_that("every chart type survives the round trip to its class and back", {
  # the caption reads the chart type off the class, so the two have to agree
  for (chart_type in names(factory_classes)) {
    chart <- autospc_chart(
      chart_type = chart_type,
      data = factory_data,
      x = "x",
      y = "y",
      n = "n",
      s = "s",
      r = "r"
    )

    expect_identical(chart_type_label(chart), chart_type, info = chart_type)
  }
})


test_that("the default centre line label separates thousands", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_identical(
    centre_line_label(chart, cl = 12217, ylimhigh = 20000),
    "12,217"
  )
})


test_that("labels may flip below the line by default", {
  chart <- autospc_chart(chart_type = "C", data = test_data, x = "x", y = "y")

  expect_false(labels_stay_above(chart))
})


# the pair lookup and the functions that read it

xmr_pair <- function() {
  build_charts(
    chart_type = "XMR",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n"
  )
}


test_that("every pair's halves are chart types, named location and dispersion", {
  for (pair in names(autospc_pair_types())) {
    halves <- autospc_pair_types()[[pair]]

    expect_named(halves, c("location", "dispersion"))
    expect_true(all(halves %in% autospc_chart_types()), info = pair)
  }
})


test_that("each pair is followed by its halves, then the other chart types", {
  expect_identical(
    autospc_chart_types(),
    c(
      "XMR", "X", "MR", "XbarS", "Xbar", "S", "XbarR", "Xbar(R)", "R", "C",
      "C'", "P", "P'", "U", "U'"
    )
  )
})


test_that("a pair built for XMR is recognised as XMR", {
  expect_identical(pair_type(xmr_pair()), "XMR")
  expect_true(is_chart_pair(xmr_pair()))
})


test_that("a pair built for XbarS is recognised as XbarS", {
  pair <- build_charts(
    chart_type = "XbarS",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n",
    s = "s",
    r = "r"
  )

  expect_identical(pair_type(pair), "XbarS")
  expect_true(is_chart_pair(pair))
})


test_that("the halves of a pair are recognised by name, not by position", {
  pair <- xmr_pair()

  # the right classes in the right order, without the names
  expect_false(is_chart_pair(unname(pair)))

  # the names attached to the wrong halves
  swapped <- list(location = pair$dispersion, dispersion = pair$location)
  expect_false(is_chart_pair(swapped))
})


test_that("two charts that are not a registered pair are not a pair", {
  pair <- xmr_pair()
  c_chart <- build_charts(
    chart_type = "C",
    data = factory_data,
    x = "x",
    y = "y",
    n = "n"
  )[[1L]]

  expect_null(pair_type(list(location = pair$location, dispersion = c_chart)))
  expect_false(is_chart_pair(list(location = pair$location)))
})


test_that("a pair's chart type gives its location chart's type", {
  expect_identical(location_chart_type("XMR"), "X")
  expect_identical(location_chart_type("XbarS"), "Xbar")
  expect_identical(location_chart_type("C"), "C")
  expect_null(location_chart_type(NULL))
})


test_that("location_component takes a pair's location half or a list's one element", {
  pair <- xmr_pair()

  expect_identical(location_component(pair), pair$location)
  expect_identical(location_component(list(pair$location)), pair$location)
  expect_error(location_component(unname(pair)), "location and dispersion")
})
