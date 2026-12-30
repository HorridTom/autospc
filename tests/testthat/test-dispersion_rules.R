# The rules of the dispersion chart of a pair: the default for each chart and
# mode, dispersion_rules, the wide table's columns, the caption and the legend.

pair_data <- ed_attendances_monthly

analyse_pair <- function(...) {
  return(autospc(pair_data,
    chart_type = "XMR",
    x = month_start,
    y = att_all,
    plot_chart = FALSE,
    ...
  ))
}

draw_pair <- function(...) {
  return(autospc(pair_data,
    chart_type = "XMR",
    x = month_start,
    y = att_all,
    basic_annotations = TRUE,
    ...
  ))
}

xbars_data <- function() {
  set.seed(3)
  return(data.frame(
    x = rep(1:40, each = 5),
    y = round(stats::rnorm(200, 50, 5))
  ))
}

# A rule set adding a rule with an id Provost and Murray's set does not use
extra_rule_set <- function() {
  return(rule_set(
    zone_rule(
      k = 1, m = 1, beyond = 1, side = "same",
      id = 6, label = "One beyond 1 SD"
    ),
    shift_id = 2,
    shift_length = 8
  ))
}

# Every piece of text drawn in a plot
plot_texts <- function(plot) {
  pdf(NULL)
  on.exit(dev.off())

  texts <- function(g) {
    found <- if (is.null(g$label)) character(0) else as.character(g$label)
    return(c(found, unlist(lapply(c(g$grobs, g$children), texts))))
  }

  return(texts(ggplot2::ggplotGrob(plot)))
}


test_that("the MR chart has rule 1 and no shift under the default 'forced'", {
  table <- analyse_pair()

  expect_identical(
    grep("^mr_rule", names(table), value = TRUE),
    c("mr_rule1", "mr_rule2")
  )
  expect_true(all(is.na(table$mr_rule2)))
  expect_true(any(table$mr_rule1, na.rm = TRUE))
  expect_true(all(table$mr_highlight %in% c(1L, NA)))
})


test_that("the MR chart has no shift under 'shared'", {
  table <- analyse_pair(dispersion_chart_establishment = "shared")

  expect_true(all(is.na(table$mr_rule2)))
})


test_that("the MR chart has the shift under 'independent'", {
  table <- analyse_pair(dispersion_chart_establishment = "independent")

  expect_true(any(table$mr_rule2, na.rm = TRUE))
  expect_true(2L %in% table$mr_highlight)
})


test_that("the MR chart gets no other rule of the set by default", {
  table <- analyse_pair(rules = "provost_murray")

  expect_identical(
    grep("^mr_rule", names(table), value = TRUE),
    c("mr_rule1", "mr_rule2")
  )
})


test_that("the S chart gets every rule of the set by default, the shift too", {
  table <- autospc(xbars_data(),
    chart_type = "XbarS",
    rules = "provost_murray",
    plot_chart = FALSE
  )

  expect_identical(
    grep("^s_rule", names(table), value = TRUE),
    paste0("s_rule", 1:5)
  )
  expect_false(all(is.na(table$s_rule2)))
})


test_that("dispersion_rules gives the MR chart the set's other rules", {
  table <- analyse_pair(
    rules = "provost_murray",
    dispersion_rules = "provost_murray"
  )

  expect_identical(
    grep("^mr_rule", names(table), value = TRUE),
    paste0("mr_rule", 1:5)
  )

  # the shift is still applied only under "independent"
  expect_true(all(is.na(table$mr_rule2)))
  expect_false(all(is.na(table$mr_rule3)))
})


test_that("dispersion_rules keeps the shift under 'independent'", {
  table <- analyse_pair(
    rules = "provost_murray",
    dispersion_rules = "provost_murray",
    dispersion_chart_establishment = "independent"
  )

  expect_true(any(table$mr_rule2, na.rm = TRUE))
})


test_that("a rule of dispersion_rules may have an id rules does not use", {
  table <- analyse_pair(
    rules = "provost_murray",
    dispersion_rules = extra_rule_set()
  )

  expect_identical(
    grep("^mr_rule", names(table), value = TRUE),
    c("mr_rule1", "mr_rule2", "mr_rule6")
  )
})


test_that("a rule of dispersion_rules may not have the shift rule's id", {
  # Western Electric's rule 2 is two of three; the default set's shift is 2
  expect_error(
    analyse_pair(dispersion_rules = "western_electric"),
    paste(
      "Rule 2 of `dispersion_rules` (Two of three near a limit) has the id",
      "of the shift rule in `rules`"
    ),
    fixed = TRUE
  )
})


test_that("a rule of dispersion_rules may not have the id of a different rule", {
  # Nelson's rule 4 alternates; Provost and Murray's is two of three
  expect_error(
    analyse_pair(rules = "provost_murray", dispersion_rules = "nelson"),
    paste(
      "Rule 4 of `dispersion_rules` (Alternating) has the id of a different",
      "rule in `rules` (Two of three near a limit)"
    ),
    fixed = TRUE
  )
})


test_that("the same rule under the same id in both sets is allowed", {
  # Nelson's rule 3, six increasing or decreasing, is Provost and Murray's
  # rule 3 too, so a set holding only it does not clash
  trend_only <- rule_set(
    trend_rule(k = 6, id = 3),
    shift_id = 2,
    shift_length = 9
  )

  expect_no_error(
    analyse_pair(rules = "provost_murray", dispersion_rules = trend_only)
  )
})


test_that("dispersion_rules must be a rule set or its name", {
  expect_error(
    analyse_pair(dispersion_rules = 3),
    "`dispersion_rules` must be NULL, the name of a rule set, or a rule set"
  )
})


test_that("dispersion_rules is ignored, with a warning, for a chart that is not a pair", {
  expect_warning(
    autospc(pair_data,
      chart_type = "C", x = month_start, y = att_all,
      dispersion_rules = "provost_murray", plot_chart = FALSE
    ),
    class = "autospc_dispersion_rules_ignored_warning"
  )

  expect_warning(
    facet_stages(pair_data,
      split_at = pair_data$month_start[c(40L, 80L)], chart_type = "C",
      x = month_start, y = att_all,
      dispersion_rules = "provost_murray", plot_chart = FALSE
    ),
    class = "autospc_dispersion_rules_ignored_warning"
  )
})


test_that("the MR chart's rule columns come after the X chart's columns", {
  table <- analyse_pair()

  expect_identical(
    utils::tail(names(table), 3L),
    c("mr_rule1", "mr_rule2", "mr_highlight")
  )
  expect_identical(names(table)[7:10], c("mr", "amr", "url", "lrl"))
})


test_that("the caption says which rules the MR chart did not apply", {
  # the caption of a pair is drawn under the dispersion panel, so it is read
  # from the drawn plot
  texts <- plot_texts(draw_pair())

  expect_true(any(grepl(
    "\nMR chart: Rule 2 (Shift) not applied",
    texts,
    fixed = TRUE
  )))
})


test_that("the caption names several rules the MR chart did not apply", {
  texts <- plot_texts(draw_pair(rules = "provost_murray"))

  expect_true(any(grepl(
    paste(
      "MR chart: Rules 2 (Shift), 3 (Trend), 4 (Two of three near a limit),",
      "5 (Fifteen near the centre line) not applied"
    ),
    texts,
    fixed = TRUE
  )))
})


test_that("the caption has no MR line where the MR chart applied every rule", {
  texts <- plot_texts(draw_pair(dispersion_chart_establishment = "independent"))

  expect_false(any(grepl("MR chart:", texts, fixed = TRUE)))
})


test_that("the legend shows a rule applied on the dispersion chart alone", {
  texts <- plot_texts(draw_pair(
    rules = "provost_murray",
    dispersion_rules = extra_rule_set()
  ))

  expect_true("One beyond 1 SD" %in% texts)
  expect_true("Fifteen near the centre line" %in% texts)
  expect_identical(sum(texts == "Outside limits"), 1L)
})
