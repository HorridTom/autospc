# How the rules are drawn: the colour of each rule's points, the legend, the
# caption, the outline round an excluded point, and the deprecated colour
# arguments.

drawing_data <- ed_attendances_monthly

draw <- function(...) {
  return(autospc(drawing_data,
    chart_type = "C'",
    x = month_start,
    y = att_all,
    basic_annotations = TRUE,
    ...
  ))
}

# The points layers coloured by the first rule each point breaks: every
# point not excluded, then the excluded points drawn inside their outline
rule_layers <- function(plot) {
  is_rule_layer <- vapply(
    plot$layers,
    function(layer) {
      return(
        inherits(layer$geom, "GeomPoint") &&
          identical(rlang::as_label(layer$mapping$colour), "highlight")
      )
    },
    logical(1L)
  )

  return(ggplot2::ggplot_build(plot)$data[is_rule_layer])
}

# Every point coloured by the first rule it breaks, whichever layer drew it
rule_points <- function(plot) {
  return(dplyr::bind_rows(rule_layers(plot)))
}

# The points layer drawn as the outline round the excluded points
outline_points <- function(plot) {
  is_outline_layer <- vapply(
    plot$layers,
    function(layer) {
      return(
        inherits(layer$geom, "GeomPoint") &&
          identical(rlang::as_label(layer$mapping[[1L]]), "\"excluded\"")
      )
    },
    logical(1L)
  )

  if (!any(is_outline_layer)) {
    return(NULL)
  }

  return(ggplot2::ggplot_build(plot)$data[[which(is_outline_layer)]])
}

# The legend of the rules: one row per key, with its colour and label
rule_legend <- function(plot) {
  return(ggplot2::get_guide_data(plot, "colour"))
}

# The legends of a drawn plot, top to bottom, as gtables
#
# ggplotGrob() needs a graphics device, so a null one is opened
legend_grobs <- function(plot) {
  pdf(NULL)
  on.exit(dev.off())

  grob <- ggplot2::ggplotGrob(plot)
  box <- grob$grobs[[which(grob$layout$name == "guide-box-right")]]

  return(box$grobs[vapply(box$grobs, inherits, logical(1L), "gtable")])
}

# Every piece of text in a legend, in one string
legend_text <- function(g) {
  if (!is.null(g$grobs)) {
    return(paste(unlist(lapply(g$grobs, legend_text)), collapse = " "))
  }
  if (!is.null(g$children)) {
    return(paste(unlist(lapply(g$children, legend_text)), collapse = " "))
  }
  if (!is.null(g$label)) {
    return(as.character(g$label))
  }
  return("")
}

# The classes of a grob and of every grob inside it
grob_classes <- function(g) {
  return(c(
    class(g)[1L],
    if (inherits(g, "gTree")) unlist(lapply(g$children, grob_classes))
  ))
}

# For each key of a legend, the classes of the grobs drawn in it. The grobs of
# one key are named key-<row>-..., however ggplot2 lays them out
key_glyphs <- function(legend) {
  names <- legend$layout$name
  rows <- unique(sub("^key-([0-9]+)-.*$", "\\1", names[grepl("^key-", names)]))

  return(lapply(rows, function(row) {
    grobs <- legend$grobs[grepl(paste0("^key-", row, "-"), names)]
    return(unique(unlist(lapply(grobs, grob_classes))))
  }))
}

# The colour drawn for each point, keyed by the point's highlight
colours_by_highlight <- function(plot) {
  drawn <- plot$data %>%
    dplyr::filter(plotted_line == "series", !is.na(value)) %>%
    dplyr::arrange(x)
  colours <- rule_points(plot) %>%
    dplyr::arrange(x)

  return(split(colours$colour, drawn$highlight))
}


test_that("the default palette gives rules 1 to 8 and the excluded outline", {
  expect_identical(
    chart_colours(NULL, ids = 1:8),
    c(
      rule1 = "orange", rule2 = "steelblue3", rule3 = "#009E73",
      rule4 = "#D55E00", rule5 = "#CC79A7", rule6 = "#882255",
      rule7 = "#000080", rule8 = "#6A3D9A", excluded = "grey55"
    )
  )
})


test_that("a colour given takes the place of the default of the same name", {
  colours <- chart_colours(c(rule2 = "red", excluded = "black"), ids = 1:3)

  expect_identical(colours[["rule2"]], "red")
  expect_identical(colours[["excluded"]], "black")
  expect_identical(colours[["rule1"]], "orange")
  expect_identical(colours[["rule3"]], "#009E73")
})


test_that("a rule beyond the default palette takes a colour from hcl.colors()", {
  colours <- chart_colours(c(rule10 = "red"), ids = c(1L, 2L, 9L, 10L, 11L))

  expect_identical(
    unname(colours[c("rule9", "rule11")]),
    grDevices::hcl.colors(2L, palette = "Dark 3")
  )
  expect_identical(colours[["rule10"]], "red")
})


test_that("the default chart's legend shows the labels of rule 1 and the shift", {
  legend <- rule_legend(draw())

  expect_identical(legend$.label, c("Outside limits", "Shift", "None"))
  expect_identical(legend$colour, c("orange", "steelblue3", "black"))
})


test_that("the legend shows a rule applied but not broken", {
  plot <- draw(rules = "provost_murray")

  expect_false(any(plot$data$highlight == "rule5"))

  expect_true("Fifteen near the centre line" %in% rule_legend(plot)$.label)
})


test_that("every key of the rule legend has a point, and no other legend has", {
  legends <- legend_grobs(draw(rules = "provost_murray"))

  # the rules, then the periods: no point is excluded
  expect_length(legends, 2L)

  rule_keys <- key_glyphs(legends[[1]])
  period_keys <- key_glyphs(legends[[2]])

  # six keys: five rules, one of them broken by no point, and None
  expect_length(rule_keys, 6L)
  expect_true(all(vapply(rule_keys, function(key) "points" %in% key, TRUE)))
  expect_false(any(vapply(period_keys, function(key) "points" %in% key, TRUE)))
})


test_that("the legend leaves out a rule applied to no point", {
  # the trend rule is not applied to a P' chart
  plot <- autospc(drawing_data,
    chart_type = "P'",
    x = month_start, y = within_4h, n = att_all,
    rules = "provost_murray",
    basic_annotations = TRUE
  )

  expect_false("Trend" %in% rule_legend(plot)$.label)
  expect_true("Outside limits" %in% rule_legend(plot)$.label)
})


test_that("each point is drawn in the colour of the first rule it breaks", {
  colours <- colours_by_highlight(draw(rules = "provost_murray"))

  expect_true(all(colours$rule1 == "orange"))
  expect_true(all(colours$rule2 == "steelblue3"))
  expect_true(all(colours$rule3 == "#009E73"))
  expect_true(all(colours$None == "black"))
})


test_that("a colour belongs to a rule's id, whatever the rule", {
  # Western Electric's shift rule is rule 4
  colours <- colours_by_highlight(draw(rules = "western_electric"))

  expect_gt(length(colours$rule4), 0L)
  expect_true(all(colours$rule4 == "#D55E00"))

  swapped <- colours_by_highlight(draw(
    rules = "western_electric",
    chart_palette = c(rule4 = "steelblue3", rule2 = "#D55E00")
  ))

  expect_true(all(swapped$rule4 == "steelblue3"))
  expect_true(all(swapped$rule2 == "#D55E00"))
})


test_that("the caption of a set with no label lists each rule", {
  caption <- draw()$labels$caption

  expect_identical(
    caption,
    paste(
      "C' Shewhart Chart.",
      "*Rule 1: 1 point outside the limits",
      "Rule 2: 8 in a row on one side of the centre line",
      sep = "\n"
    )
  )
})


test_that("the caption of a set with a label names the set", {
  caption <- draw(rules = "provost_murray")$labels$caption

  expect_identical(
    caption,
    "C' Shewhart Chart.\n*Rules: Provost and Murray"
  )
})


test_that("the caption says where the shift length is not the set's", {
  labelled <- suppressWarnings(
    draw(rules = "provost_murray", shift_rule_threshold = 7L),
    classes = "autospc_shift_rule_mismatch_warning"
  )

  expect_match(
    labelled$labels$caption,
    "*Rules: Provost and Murray, with a shift of 7 rather than 8",
    fixed = TRUE
  )

  unlabelled <- suppressWarnings(
    draw(
      rules = rule_set(shift_id = 2, shift_length = 9),
      shift_rule_threshold = 7L
    ),
    classes = "autospc_shift_rule_mismatch_warning"
  )

  expect_match(
    unlabelled$labels$caption,
    paste(
      "Rule 2: 7 in a row on one side of the centre line",
      "(rather than the set's 9)"
    ),
    fixed = TRUE
  )
})


test_that("the caption says which rule was not applied, and why", {
  caption <- autospc(drawing_data,
    chart_type = "P'",
    x = month_start, y = within_4h, n = att_all,
    rules = "provost_murray",
    basic_annotations = TRUE
  )$labels$caption

  expect_match(
    caption,
    "\nRule 3 (Trend) not applied: the limits vary",
    fixed = TRUE
  )
})


test_that("an excluded point is drawn smaller, inside an outline of full size", {
  plot <- draw(max_exclusions = 3L)

  excluded <- plot$data %>%
    dplyr::filter(plotted_line == "series", excluded %in% TRUE)
  outline <- outline_points(plot)
  layers <- rule_layers(plot)

  expect_gt(nrow(excluded), 0L)

  # the outline is the size of every other point
  expect_identical(sort(outline$x), sort(as.numeric(excluded$x)))
  expect_true(all(outline$colour == "grey55"))
  expect_true(all(outline$size == 2))
  expect_true(all(layers[[1]]$size == 2))

  # the excluded points are drawn by the second layer only, at 60% of the size
  expect_length(layers, 2L)
  expect_false(any(layers[[1]]$x %in% outline$x))
  expect_identical(sort(layers[[2]]$x), sort(outline$x))
  expect_true(all(layers[[2]]$size == 2 * 0.6))
})


test_that("without highlight_exclusions an excluded point is drawn as any other", {
  layers <- rule_layers(draw(max_exclusions = 3L, highlight_exclusions = FALSE))

  expect_equal(nrow(layers[[2]]), 0L)
  expect_true(all(layers[[1]]$size == 2))
})


test_that("the excluded key shows the outline round a white disk", {
  legends <- legend_grobs(draw(
    max_exclusions = 3L,
    chart_palette = c(excluded = "red")
  ))

  # every points grob in a grob, with its colour and size
  points_grobs <- function(g) {
    if (inherits(g, "points")) {
      return(list(g))
    }
    children <- c(g$grobs, g$children)
    return(unlist(lapply(children, points_grobs), recursive = FALSE))
  }

  key <- points_grobs(legends[[2]])
  colours <- vapply(key, function(g) g$gp$col, character(1L), USE.NAMES = FALSE)
  sizes <- vapply(key, function(g) g$gp$fontsize, numeric(1L))

  # ggplot2 gives the colours as hex codes
  expect_identical(colours, c("#FF0000FF", "#FFFFFFFF"))
  expect_lt(sizes[[2]], sizes[[1]])
})


test_that("the outline takes the palette's excluded colour", {
  outline <- outline_points(draw(
    max_exclusions = 3L,
    chart_palette = c(excluded = "red")
  ))

  expect_true(all(outline$colour == "red"))
})


test_that("there is no outline without exclusions or highlight_exclusions", {
  expect_null(outline_points(draw(max_exclusions = 0L)))
  expect_null(
    outline_points(draw(max_exclusions = 3L, highlight_exclusions = FALSE))
  )
})


test_that("the legends are the rules, the excluded outline, then the periods", {
  legends <- legend_grobs(draw(max_exclusions = 3L))

  texts <- vapply(legends, legend_text, character(1L))

  expect_length(texts, 3L)
  expect_match(texts[[1]], "Rule triggered*", fixed = TRUE)
  expect_match(texts[[1]], "Outside limits", fixed = TRUE)
  expect_match(texts[[2]], "Excluded from limits calculation", fixed = TRUE)
  expect_match(texts[[3]], "Period Type", fixed = TRUE)
})


test_that("a series too short for limits draws the trend rule's breaks", {
  short <- data.frame(x = 1:10, y = c(10, 9, 10, 11, 12, 13, 14, 15, 10, 11))

  expect_warning(
    plot <- autospc(short,
      chart_type = "C", period_min = 21L, rules = "provost_murray"
    ),
    "fewer than the minimum number of points"
  )

  points <- ggplot2::layer_data(plot, 2L)

  expect_identical(points$colour[2:8], rep("#009E73", 7))
  expect_identical(points$colour[c(1, 9, 10)], rep("black", 3))
  expect_identical(rule_legend(plot)$.label, c("Trend", "None"))
})


test_that("a short series' legend has a point for a rule applied but not broken", {
  short <- data.frame(x = 1:10, y = c(10, 9, 10, 11, 12, 13, 14, 15, 10, 11))

  # the forced restart adds a legend of its own
  expect_warning(
    plot <- autospc(short,
      chart_type = "C", period_min = 21L, rules = "nelson",
      force_restart_at = 9L
    ),
    "fewer than the minimum number of points"
  )

  legends <- legend_grobs(plot)

  expect_length(legends, 2L)

  # Nelson's trend and alternating rules need no limits; no point alternates
  expect_match(
    legend_text(legends[[1]]),
    "Trend Alternating None Rule triggered",
    fixed = TRUE
  )
  expect_match(legend_text(legends[[2]]), "Forced restart", fixed = TRUE)

  rule_keys <- key_glyphs(legends[[1]])
  restart_keys <- key_glyphs(legends[[2]])

  expect_true(all(vapply(rule_keys, function(key) "points" %in% key, TRUE)))
  expect_false(any(vapply(restart_keys, function(key) "points" %in% key, TRUE)))
})


test_that("a series too short for limits is black where no rule was applied", {
  short <- data.frame(x = 1:10, y = c(10, 9, 10, 11, 12, 13, 14, 15, 10, 11))

  expect_warning(
    plot <- autospc(short, chart_type = "C", period_min = 21L),
    "fewer than the minimum number of points"
  )

  expect_true(all(ggplot2::layer_data(plot, 2L)$colour == "black"))
})


test_that("a series drawn without limits is black", {
  plot <- draw(rules = "provost_murray", show_limits = FALSE)

  expect_true(all(ggplot2::layer_data(plot, 2L)$colour == "black"))
})


test_that("r1_col and r2_col are deprecated, and give rule 1's and the shift's colour", {
  warnings <- character(0)
  plot <- withCallingHandlers(
    draw(rules = "western_electric", r1_col = "red", r2_col = "blue"),
    lifecycle_warning_deprecated = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warnings, 2L)
  expect_match(warnings[[1]], "`r1_col` argument of `autospc()`", fixed = TRUE)
  expect_match(warnings[[2]], "`r2_col` argument of `autospc()`", fixed = TRUE)

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "chart_palette"),
    c(rule1 = "red", rule4 = "blue")
  )

  colours <- colours_by_highlight(plot)

  expect_true(all(colours$rule1 == "red"))
  expect_true(all(colours$rule4 == "blue"))
})


test_that("a colour in chart_palette takes precedence over r1_col", {
  expect_warning(
    plot <- draw(r1_col = "red", chart_palette = c(rule1 = "pink")),
    class = "lifecycle_warning_deprecated"
  )

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "chart_palette"),
    c(rule1 = "pink")
  )
})


test_that("r1_col must still be a colour", {
  expect_error(
    suppressWarnings(
      draw(r1_col = "notacolour"),
      classes = "lifecycle_warning_deprecated"
    ),
    "`r1_col` must be a colour"
  )
})


test_that("facet_stages() takes r2_col with a deprecation warning", {
  expect_warning(
    plot <- facet_stages(drawing_data,
      split_at = drawing_data$month_start[c(40L, 80L)],
      chart_type = "C'",
      x = month_start,
      y = att_all,
      r2_col = "blue",
      basic_annotations = TRUE
    ),
    class = "lifecycle_warning_deprecated"
  )

  expect_identical(
    autospc_plot_visualisation_params(plot, parameter = "chart_palette"),
    c(rule2 = "blue")
  )
})
