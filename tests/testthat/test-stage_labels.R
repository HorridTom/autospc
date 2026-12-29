# The label and order of the stages of a faceted chart. The stages are drawn
# in split_at order, whatever their labels, and a stage without a name is
# labelled with its position.

# The month_start of each of the given points of ed_attendances_monthly, with
# the same names, so that the stages can be given by position
months_at <- function(points) {
  months <- ed_attendances_monthly$month_start[points]
  names(months) <- names(points)

  return(months)
}

facet_table <- function(points) {
  facet_stages(
    ed_attendances_monthly,
    split_at = months_at(points),
    x = month_start,
    y = att_all,
    chart_type = "C",
    plot_chart = FALSE
  )
}

# The stage of each facet panel, in the order the panels are drawn
panel_stages <- function(plot) {
  layout <- ggplot2::ggplot_build(plot)$layout$layout

  return(as.character(layout$stage[order(layout$PANEL)]))
}


test_that("Named stages keep split_at order in the table", {
  table <- facet_table(c(
    "To May 2018" = 36L,
    "To May 2021" = 72L,
    "To June 2024" = 109L
  ))

  expect_s3_class(table$stage, "factor")
  expect_identical(
    levels(table$stage),
    c("To May 2018", "To May 2021", "To June 2024")
  )
  expect_identical(
    as.character(unique(table$stage)),
    c("To May 2018", "To May 2021", "To June 2024")
  )
})


test_that("Named stages are drawn in split_at order", {
  plot <- facet_stages(
    ed_attendances_monthly,
    split_at = months_at(c(
      "To May 2018" = 36L,
      "To May 2021" = 72L,
      "To June 2024" = 109L
    )),
    x = month_start,
    y = att_all,
    chart_type = "C",
    basic_annotations = TRUE
  )

  expect_identical(
    panel_stages(plot),
    c("To May 2018", "To May 2021", "To June 2024")
  )
})


test_that("Ten or more unnamed stages are drawn in numeric order", {
  plot <- suppressWarnings(facet_stages(
    ed_attendances_monthly,
    split_at = months_at(1:12 * 9L),
    x = month_start,
    y = att_all,
    chart_type = "C",
    basic_annotations = TRUE
  ))

  expect_identical(panel_stages(plot), as.character(1:13))
})


test_that("A stage without a name is labelled with its position", {
  table <- facet_table(c("Baseline" = 36L, 72L))

  expect_identical(levels(table$stage), c("Baseline", "2", "3"))
})


test_that("The added last stage does not take the other stages' names away", {
  table <- facet_table(c("Baseline" = 36L, "Later" = 72L))

  expect_identical(levels(table$stage), c("Baseline", "Later", "3"))
})


test_that("Two stages with the same label are an error", {
  expect_error(
    facet_table(c("Stage" = 36L, "Stage" = 72L, "End" = 109L)),
    "more than one stage is labelled \"Stage\""
  )

  # a name can also repeat an unnamed stage's position
  expect_error(
    facet_table(c("2" = 36L, 72L, "End" = 109L)),
    "more than one stage is labelled \"2\""
  )
})
