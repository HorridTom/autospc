# 30 points of a C chart with one calculation period: 20 points going up and
# down in turn between 9 and 11, a rise from 8 to 13 over rows 21 to 26, and
# four more points. Every point is within one standard error of the centre
# line, so none is outside the limits and there is no shift
rules_data <- data.frame(
  x = 1:30,
  y = c(rep(c(9, 11), 10), 8, 9, 10, 11, 12, 13, 10, 10, 9, 11)
)

# Provost and Murray's set unless rules is given
analysed_with <- function(rules = "provost_murray", ...) {
  return(autospc(rules_data,
    chart_type = "C",
    period_min = 21L,
    plot_chart = FALSE,
    rules = rules,
    ...
  ))
}


# the table


test_that("by default the table has columns for rule 1 and the shift rule only", {
  table <- analysed_with(rules = NULL)

  expect_identical(
    grep("^rule[0-9]+$", names(table), value = TRUE),
    c("rule1", "rule2")
  )
})


test_that("the table has a column for each rule of the set, in order of id, before highlight", {
  table <- analysed_with()
  columns <- names(table)

  expect_identical(
    columns[match("above_or_below_cl", columns) + 0:6],
    c(
      "above_or_below_cl", "rule1", "rule2", "rule3", "rule4", "rule5",
      "highlight"
    )
  )
})


test_that("highlight holds the id of the first rule each point breaks", {
  table <- analysed_with()

  expect_type(table$highlight, "integer")
  expect_identical(which(table$rule3), 21:26)
  expect_true(all(table$rule5))
  expect_identical(table$highlight, c(rep(5L, 20), rep(3L, 6), rep(5L, 4)))
})


test_that("a point breaking no rule has no highlight", {
  table <- analysed_with(rules = NULL)

  expect_identical(table$highlight, rep(NA_integer_, 30))
})


test_that("a point outside the limits that is part of a shift is highlighted as rule 1", {
  shifted <- data.frame(
    x = 1:40,
    y = c(rep(c(9, 11), 10), rep(20, 7), 40, rep(20, 12))
  )

  table <- autospc(shifted,
    chart_type = "C",
    period_min = 21L,
    plot_chart = FALSE,
    baseline_only = TRUE
  )

  expect_true(table$rule1[28] && table$rule2[28])
  expect_identical(table$highlight[28], 1L)
})


test_that("the columns follow the rule set's numbering", {
  nelson <- analysed_with(rules = "nelson")
  western_electric <- analysed_with(rules = "western_electric")

  expect_true(all(paste0("rule", 1:8) %in% names(nelson)))
  expect_false("rule9" %in% names(nelson))
  expect_true(all(paste0("rule", 1:4) %in% names(western_electric)))
  expect_false("rule5" %in% names(western_electric))

  # Nelson's test 4: fourteen points in a row alternating up and down
  expect_identical(which(nelson$rule4), 1:22)
})


test_that("a rule set of your own gives a column for each of its rules", {
  table <- analysed_with(
    rules = rule_set(
      trend_rule(k = 6, id = 7, label = "Rise"),
      shift_id = 3,
      shift_length = 8
    )
  )

  expect_identical(
    grep("^rule[0-9]+$", names(table), value = TRUE),
    c("rule1", "rule3", "rule7")
  )
  expect_identical(which(table$rule7), 21:26)
  expect_identical(table$highlight, c(rep(NA, 20), rep(7L, 6), rep(NA, 4)))
})


test_that("the shift rule's column holds the shift the algorithm found, at the set's id", {
  # from row 21 every point is between two and three standard errors above the
  # centre line, and row 20 is above it too
  shifted <- data.frame(x = 1:40, y = c(rep(c(9, 11), 10), rep(18, 20)))

  western_electric <- autospc(shifted,
    chart_type = "C",
    period_min = 21L,
    baseline_only = TRUE,
    plot_chart = FALSE,
    rules = "western_electric"
  )

  # the shift is Western Electric's test 4, a run of eight, and test 2, two of
  # three beyond two standard errors, comes first in the order of ids
  expect_identical(which(western_electric$rule4), 20:40)
  expect_identical(which(western_electric$rule2), 21:40)
  expect_identical(western_electric$highlight[20:40], c(4L, rep(2L, 20)))
})


test_that("the trend rule is not applied to a P chart", {
  proportions <- data.frame(
    x = 1:30,
    y = c(rep(c(9, 11), 10), 8, 9, 10, 11, 12, 13, 10, 10, 9, 11),
    n = 100
  )

  table <- autospc(proportions,
    chart_type = "P",
    period_min = 21L,
    plot_chart = FALSE,
    rules = "provost_murray"
  )

  expect_identical(table$rule3, rep(NA, 30))
  expect_false(anyNA(table$rule4))
})


test_that("the trend rule is looked for in a series too short for limits", {
  short <- data.frame(x = 1:10, y = c(10, 9, 10, 11, 12, 13, 14, 15, 10, 11))

  expect_warning(
    table <- autospc(short,
      chart_type = "C", period_min = 21L, plot_chart = FALSE,
      rules = "provost_murray"
    ),
    "fewer than the minimum number of points"
  )

  expect_identical(which(table$rule3), 2:8)
  expect_identical(table$rule1, rep(NA, 10))
  expect_identical(table$rule5, rep(NA, 10))
  expect_identical(table$highlight, c(NA, rep(3L, 7), NA, NA))
})


test_that("the dispersion chart of a pair has rule 1 and the shift rule only", {
  pair <- autospc_plot_charts(
    autospc(rules_data,
      chart_type = "XMR", period_min = 21L, rules = "provost_murray",
      basic_annotations = TRUE
    )
  )

  expect_identical(
    grep("^rule[0-9]+$", names(pair$dispersion$result$table), value = TRUE),
    c("rule1", "rule2")
  )
  expect_true("rule5" %in% names(pair$location$result$table))
})


# the shift rule threshold


test_that("with no rule set, the shift rule is rule 2, of length shift_rule_threshold", {
  default <- autospc_plot_charts(autospc(rules_data,
    chart_type = "C", period_min = 21L, basic_annotations = TRUE
  ))[[1]]
  given <- autospc_plot_charts(
    expect_no_warning(
      autospc(rules_data,
        chart_type = "C", period_min = 21L, shift_rule_threshold = 7L,
        basic_annotations = TRUE
      ),
      class = "autospc_shift_rule_mismatch_warning"
    )
  )[[1]]

  expect_identical(default$shift_rule_threshold, 8L)
  expect_identical(default$rules, rule_set(shift_id = 2, shift_length = 8))
  expect_identical(given$shift_rule_threshold, 7L)
  expect_identical(given$rules, rule_set(shift_id = 2, shift_length = 7))
})


test_that("shift_rule_threshold is the rule set's shift length unless it is given", {
  default <- autospc_plot_charts(autospc(rules_data,
    chart_type = "C", period_min = 21L, basic_annotations = TRUE
  ))[[1]]
  nelson <- autospc_plot_charts(autospc(rules_data,
    chart_type = "C", period_min = 21L, rules = "nelson",
    basic_annotations = TRUE
  ))[[1]]

  expect_identical(default$shift_rule_threshold, 8L)
  expect_identical(nelson$shift_rule_threshold, 9L)
})


test_that("a shift_rule_threshold other than the set's shift length warns once", {
  expect_warning(
    analysed_with(shift_rule_threshold = 7L),
    "shift rule of the rule set \\(Provost and Murray\\) is a run of 8",
    class = "autospc_shift_rule_mismatch_warning"
  )

  warnings <- 0L
  withCallingHandlers(
    facet_stages(rules_data,
      split_at = c(25L, 30L),
      chart_type = "C",
      period_min = 21L,
      plot_chart = FALSE,
      rules = "nelson",
      shift_rule_threshold = 8L
    ),
    autospc_shift_rule_mismatch_warning = function(warning) {
      warnings <<- warnings + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(warnings, 1L)
})


test_that("a shift_rule_threshold equal to the set's shift length does not warn", {
  expect_no_warning(
    analysed_with(shift_rule_threshold = 9L, rules = "nelson"),
    class = "autospc_shift_rule_mismatch_warning"
  )
  expect_no_warning(
    analysed_with(rules = "western_electric"),
    class = "autospc_shift_rule_mismatch_warning"
  )
})


test_that("rules must be NULL, the name of a set or a rule set", {
  expect_error(analysed_with(rules = "nelsen"), "not the name of a rule set")
  expect_error(
    analysed_with(rules = trend_rule(k = 6)),
    "`rules` must be NULL, the name of a rule set, or a rule set made by"
  )
})


# the floating median


test_that("floating_median = \"auto\" looks for the shift in the shift rule's column", {
  segment <- data.frame(
    x = 1:12,
    series = 1:12,
    rule2 = FALSE,
    rule4 = c(rep(FALSE, 6), rep(TRUE, 6))
  )

  median_with <- function(shift_column) {
    return(segment_floating_median(segment,
      floating_median = "auto",
      floating_median_n = 12L,
      warn = FALSE,
      restarted = FALSE,
      shift_column = shift_column
    ))
  }

  expect_identical(median_with("rule4"), rep(6.5, 12))
  expect_identical(median_with("rule2"), rep(NA_real_, 12))
})
