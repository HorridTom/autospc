#' Draw an SPC chart, or a pair
#'
#' A pair is drawn as two panels stacked by `cowplot::plot_grid()`, the
#' dispersion one drawn here from the dispersion chart's plot data.
#'
#' `main` below is the plot data the plot is drawn from: the location chart of a
#' pair, the only chart of a single chart plot, or every facet at once of a
#' faceted one. It carries the chart it came from.
#'
#' @param plot_data The plot data to draw, as `build_plot_data()` gives it: a
#' chart object, plus other information needed for plotting. One
#' element per chart for a pair, and just one for a faceted plot, holding every
#' facet.
#' @param visualisation_params The visualisation parameters, with the axis
#'   titles resolved.
#' @param faceted TRUE to facet by stage.
#'
#' @return A ggplot.
#' @noRd
create_spc_plot <- function(plot_data,
                            visualisation_params,
                            faceted = FALSE) {
  main <- location_component(plot_data)

  chart <- main$chart
  table <- main$table
  axis_extents <- main$axis_extents

  charts <- lapply(plot_data, function(each) each$chart)
  pair <- is_chart_pair(charts)

  chart_type <- if (pair) pair_type(charts) else chart_type_label(chart)

  # A stage without limits carries no highlight, so its points take the
  # unhighlighted colour rather than the colour for a missing value.
  if ("highlight" %in% colnames(table)) {
    table$highlight[is.na(table$highlight)] <- "None"
  }

  # number the stretches of the series between missing values, so that the
  # series line is drawn as one polyline per stretch and breaks where a value
  # is missing. The rows are in order of x within each facet
  table <- table %>%
    dplyr::mutate(series_polyline = cumsum(is.na(series)))

  long_table <- table %>%
    tidyr::pivot_longer(
      cols = c(series, cl, ucl, lcl),
      names_to = "plotted_line",
      values_to = "value"
    )

  long_table <- long_table %>%
    dplyr::select(
      x,
      plotted_line,
      value,
      dplyr::everything()
    )

  long_table <- add_limit_connectors(long_table)

  # Create initial plot object without formatting
  plot_unformatted <- ggplot2::ggplot(
    long_table %>%
      dplyr::filter(!is.na(value)),
    ggplot2::aes(
      x = x,
      y = value
    )
  )

  plot_unformatted <- add_prevented_ranges(
    plot_unformatted,
    areas = prevented_range_areas(chart,
      table = table,
      axis_extents = axis_extents
    )
  )

  applied <- applied_rule_ids(chart$rules, table = table)

  # the legend shows the rules applied on either chart of a pair, each once. A
  # rule has the same id in the two charts' sets, so they are joined by id
  legend_rules <- rule_set_table(chart$rules)
  legend_applied <- applied

  if (pair) {
    dispersion_applied <- applied_rule_ids(
      plot_data$dispersion$chart$rules,
      table = plot_data$dispersion$table
    )

    legend_rules <- dplyr::bind_rows(
      legend_rules,
      rule_set_table(plot_data$dispersion$chart$rules)
    ) %>%
      dplyr::distinct(id, .keep_all = TRUE) %>%
      dplyr::arrange(id)

    legend_applied <- sort(union(applied, dispersion_applied))
  }

  if (visualisation_params$use_caption) {
    caption <- rules_caption(
      chart_type = chart_type,
      rule_set = chart$rules,
      shift_rule_threshold = chart$shift_rule_threshold,
      applied = applied
    )
    rule_title <- "Rule triggered*"
  } else {
    caption <- NULL
    rule_title <- "Rule triggered"
  }

  # Apply autospc formatting
  spc_plot <- format_spc_plot(
    plot_unformatted,
    long_table = long_table,
    rule_scale = rule_colour_scale(
      rules = legend_rules,
      applied = legend_applied,
      chart_palette = visualisation_params$chart_palette,
      table = table,
      title = rule_title
    ),
    excluded_colour = chart_colours(
      visualisation_params$chart_palette,
      ids = integer(0)
    )[["excluded"]],
    highlight_exclusions = visualisation_params$highlight_exclusions,
    point_size = visualisation_params$point_size,
    line_width_sf = visualisation_params$line_width_sf
  ) +
    ggplot2::ggtitle(visualisation_params$title,
      subtitle = visualisation_params$subtitle
    ) +
    ggplot2::labs(
      x = visualisation_params$override_x_title,
      y = visualisation_params$override_y_title,
      caption = paste0(caption)
    ) +
    ggplot2::scale_y_continuous(
      breaks = scales::breaks_pretty(),
      labels = scales::label_number(big.mark = ",")
    ) +
    ggplot2::coord_cartesian(
      xlim = axis_extents$window,
      ylim = c(
        axis_extents$ylimlow,
        axis_extents$ylimhigh
      )
    )

  spc_plot <- add_restart_lines(spc_plot,
    lines = restart_line_positions(chart,
      table = table,
      window = axis_extents$window
    ),
    line_width_sf = visualisation_params$line_width_sf
  )

  # Add floating median to chart if needed
  if (floating_median_shown(table, axis_extents$window)) {
    spc_plot <- add_floating_median(
      spc_plot = spc_plot,
      table = table,
      chart = chart,
      visualisation_params = visualisation_params,
      ylimhigh = axis_extents$ylimhigh,
      window = axis_extents$window
    )
  }

  # Add annotations to chart if needed
  if (visualisation_params$include_annotations == TRUE) {
    spc_plot <- add_annotations_to_plot(
      spc_plot = spc_plot,
      table = long_table,
      basic_annotations = visualisation_params$basic_annotations,
      annotation_size = visualisation_params$annotation_size,
      annotation_arrows = visualisation_params$annotation_arrows,
      annotation_arrow_curve = visualisation_params$annotation_arrow_curve,
      window = axis_extents$window
    )
  }

  # Format x-axis depending on x type
  spc_plot <- format_x_axis(
    spc_plot = spc_plot,
    x_class = class(table$x),
    x_break = visualisation_params$x_break,
    x_date_format = visualisation_params$x_date_format,
    start_x = axis_extents$start_x,
    end_x = axis_extents$end_x
  )

  # Facet by stages if needed
  if (faceted) {
    spc_plot <- spc_plot +
      ggplot2::facet_wrap(
        facets = ggplot2::vars(stage),
        ncol = 1L
      )
  }

  # Stack the dispersion panel under a pair's location chart
  if (pair) {
    spc_plot <- spc_plot +
      ggplot2::labs(
        caption = NULL,
        x = NULL
      ) +
      ggplot2::theme(
        axis.text.x = ggplot2::element_blank(),
        axis.ticks.x = ggplot2::element_blank()
      )

    if (visualisation_params$use_caption) {
      caption <- paste(
        c(
          caption,
          dispersion_caption_line(
            dispersion_chart = plot_data$dispersion$chart,
            location_rules = chart$rules,
            applied = applied,
            dispersion_applied = dispersion_applied
          )
        ),
        collapse = "\n"
      )
    }

    dispersion_plot <- draw_dispersion_panel(
      plot_data = plot_data$dispersion,
      visualisation_params = visualisation_params
    ) +
      ggplot2::labs(caption = caption)

    legend <- cowplot::get_legend(spc_plot)

    spc_plot_no_legend <- spc_plot +
      ggplot2::theme(legend.position = "none")
    dispersion_plot_no_legend <- dispersion_plot +
      ggplot2::theme(legend.position = "none")

    spc_plot <- cowplot::plot_grid(
      cowplot::plot_grid(spc_plot_no_legend, dispersion_plot_no_legend,
        ncol = 1,
        align = "v"
      ),
      legend,
      ncol = 2,
      rel_widths = c(1, 0.2)
    )
  }

  return(spc_plot)
}


#' Draw the dispersion panel of a pair
#'
#' The panel carries no title or subtitle, and the axis titles are the
#' dispersion chart's own. Called by `create_spc_plot()` for a pair.
#'
#' @param plot_data The dispersion chart's plot data.
#' @param visualisation_params The visualisation parameters, shared with the
#'   location chart.
#'
#' @return A ggplot.
#' @noRd
draw_dispersion_panel <- function(plot_data,
                                  visualisation_params) {
  visualisation_params["title"] <- list(NULL)
  visualisation_params["subtitle"] <- list(NULL)
  visualisation_params["override_x_title"] <- list(plot_data$axis_titles$x)
  visualisation_params["override_y_title"] <- list(plot_data$axis_titles$y)

  if (!enough_data_for_limits(plot_data$chart)) {
    return(create_timeseries_plot(
      table = plot_data$table,
      visualisation_params = visualisation_params,
      axis_extents = plot_data$axis_extents,
      chart = plot_data$chart
    ))
  }

  return(create_spc_plot(
    plot_data = list(plot_data),
    visualisation_params = visualisation_params
  ))
}


#' Draw a series with no limits
#'
#' What is drawn when the algorithm produced no calculation period, or when the
#' caller asked for no limits. Where the series was too short for limits, the
#' rules that need none, the trend and alternating rules, may still have been
#' applied; their breaks are drawn in their colours, with a legend. Where the
#' caller asked for no limits, every point is black.
#'
#' @return A ggplot.
#' @noRd
create_timeseries_plot <- function(table,
                                   visualisation_params,
                                   axis_extents,
                                   chart,
                                   faceted = FALSE) {
  time_series_plot <- ggplot2::ggplot(
    table,
    ggplot2::aes(x = x, y = series)
  )

  time_series_plot <- add_prevented_ranges(
    time_series_plot,
    areas = prevented_range_areas(chart,
      table = table,
      axis_extents = axis_extents
    )
  )

  applied <- if (isTRUE(visualisation_params$show_limits)) {
    applied_rule_ids(chart$rules, table = table)
  } else {
    integer(0)
  }

  time_series_plot <- time_series_plot +
    ggplot2::geom_line(
      colour = "black",
      linewidth = 0.5 * visualisation_params$line_width_sf
    )

  if (length(applied) == 0L) {
    time_series_plot <- time_series_plot +
      ggplot2::geom_point(
        colour = "black",
        size = visualisation_params$point_size
      )
  } else {
    time_series_plot <- time_series_plot +
      ggplot2::geom_point(
        ggplot2::aes(colour = highlight),
        size = visualisation_params$point_size,
        # a rule applied but not broken has no points, and ggplot2 draws a
        # layer's key only for the values in its data unless show.legend is
        # TRUE for that aesthetic. Named, so the points appear in this legend
        # only; ggplot2 reads a single TRUE, named or not, as TRUE for every
        # legend, hence the second element
        show.legend = c(colour = TRUE, fill = FALSE)
      ) +
      rule_colour_scale(
        rules = rule_set_table(chart$rules),
        applied = applied,
        chart_palette = visualisation_params$chart_palette,
        table = table,
        title = "Rule triggered"
      )
  }

  time_series_plot <- time_series_plot +
    theme_autospc() +
    ggplot2::ggtitle(visualisation_params$title,
      subtitle = visualisation_params$subtitle
    ) +
    ggplot2::labs(
      x = visualisation_params$override_x_title,
      y = visualisation_params$override_y_title
    ) +
    ggplot2::scale_y_continuous(
      breaks = scales::breaks_pretty(),
      labels = scales::label_number(big.mark = ",")
    ) +
    ggplot2::coord_cartesian(
      xlim = axis_extents$window,
      ylim = c(
        axis_extents$ylimlow,
        axis_extents$ylimhigh
      )
    )

  time_series_plot <- add_restart_lines(time_series_plot,
    lines = restart_line_positions(chart,
      table = table,
      window = axis_extents$window
    ),
    line_width_sf = visualisation_params$line_width_sf
  )

  # a floating median does not need limits, so is added here if present
  if (floating_median_shown(table, axis_extents$window)) {
    time_series_plot <- add_floating_median(
      table = table,
      spc_plot = time_series_plot,
      chart = chart,
      visualisation_params = visualisation_params,
      ylimhigh = axis_extents$ylimhigh,
      window = axis_extents$window
    )
  }

  time_series_plot <- format_x_axis(
    spc_plot = time_series_plot,
    x_class = class(table$x),
    x_break = visualisation_params$x_break,
    x_date_format = visualisation_params$x_date_format,
    start_x = axis_extents$start_x,
    end_x = axis_extents$end_x
  )

  if (faceted) {
    time_series_plot <- time_series_plot +
      ggplot2::facet_wrap(
        facets = ggplot2::vars(stage),
        ncol = 1L
      )
  }

  return(time_series_plot)
}


#' Add the lines, the points and their scales to a chart with limits
#'
#' @param plot_unformatted The ggplot, with the plotted data and any prevented
#'   ranges.
#' @param long_table The plot data in long form, one row per plotted line and
#'   point.
#' @param rule_scale The colour scale of the points, as `rule_colour_scale()`
#'   gives it.
#' @param excluded_colour The colour of the outline round an excluded point.
#' @param highlight_exclusions Whether to draw that outline.
#' @param point_size,line_width_sf The visualisation parameters of the same
#'   names.
#'
#' @return A ggplot.
#' @noRd
format_spc_plot <- function(plot_unformatted,
                            long_table,
                            rule_scale,
                            excluded_colour,
                            highlight_exclusions,
                            point_size,
                            line_width_sf) {
  line_colours <- c(
    "Calculation" = "black",
    "Display" = "grey50"
  )

  # keyed by plotted_line, so that renaming one of the four lines cannot
  # silently reassign the rest
  line_types <- c(
    series = "solid",
    cl = "solid",
    ucl = "42",
    lcl = "42"
  )

  line_widths <- c(
    series = 0.5,
    cl = 0.75,
    ucl = 0.5,
    lcl = 0.5
  )

  # Prepare information on plot periods
  plot_periods <- long_table$plot_period

  first_display_period <- plot_periods[grep(
    "display",
    plot_periods
  )[1]]
  first_calc_period <- plot_periods[grep(
    "calculation",
    plot_periods
  )[1]]

  list_of_plot_periods <- unique(plot_periods)

  linecolour_scale <- grepl(
    "calculation",
    list_of_plot_periods
  ) %>%
    ifelse(line_colours["Calculation"],
      line_colours["Display"]
    )

  names(linecolour_scale) <- list_of_plot_periods

  # Create spc plot components. The centre line and limits are drawn as steps:
  # flat over each point, changing halfway between points, so that limits that
  # vary from point to point are not joined by sloping lines. Each period is
  # drawn separately, so a re-establishment leaves a gap
  plot_unformatted <- plot_unformatted +
    ggplot2::geom_step(
      data = . %>% dplyr::filter(
        plotted_line %in% c("cl", "ucl", "lcl")
      ),
      ggplot2::aes(
        colour = plot_period,
        linetype = plotted_line,
        linewidth = plotted_line
      ),
      direction = "mid",
      na.rm = TRUE
    ) +
    ggplot2::geom_line(
      data = . %>% dplyr::filter(plotted_line %in% c("series")),
      ggplot2::aes(
        linetype = plotted_line,
        linewidth = plotted_line,
        group = series_polyline
      ),
      show.legend = FALSE,
      na.rm = TRUE
    ) +
    ggplot2::scale_colour_manual(
      "Period Type",
      values = linecolour_scale,
      breaks = if (!is.na(first_display_period)) {
        c(
          first_calc_period,
          first_display_period
        )
      } else {
        c(first_calc_period)
      },
      labels = if (!is.na(first_display_period)) {
        c("Calculation", "Display")
      } else {
        c("Calculation")
      },
      guide = ggplot2::guide_legend(order = 3L)
    ) +
    ggplot2::scale_linetype_manual(
      values = line_types,
      guide = "none"
    ) +
    ggplot2::scale_linewidth_manual(
      values = line_widths * line_width_sf,
      guide = "none"
    )

  if (highlight_exclusions) {
    plot_unformatted <- add_excluded_outlines(
      plot_unformatted,
      long_table = long_table,
      colour = excluded_colour,
      point_size = point_size
    )
  }

  # where the outline is drawn, an excluded point is drawn by its own layer,
  # smaller, so that it sits inside the outline
  plot_unformatted <- plot_unformatted +
    ggnewscale::new_scale_colour() +
    ggplot2::geom_point(
      data = . %>% dplyr::filter(
        plotted_line == "series",
        !(highlight_exclusions & excluded %in% TRUE)
      ),
      ggplot2::aes(colour = highlight),
      size = point_size,
      na.rm = TRUE,
      # a rule applied but not broken has no points, and ggplot2 draws a
      # layer's key only for the values in its data unless show.legend is
      # TRUE for that aesthetic. Named, so the points appear in this legend
      # only; ggplot2 reads a single TRUE, named or not, as TRUE for every
      # legend, hence the second element
      show.legend = c(colour = TRUE, fill = FALSE)
    ) +
    ggplot2::geom_point(
      data = . %>% dplyr::filter(
        plotted_line == "series",
        highlight_exclusions & excluded %in% TRUE
      ),
      ggplot2::aes(colour = highlight),
      size = point_size * excluded_point_scale(),
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    rule_scale +
    theme_autospc()

  return(plot_unformatted)
}


#' The ids of the rules applied to at least one point
#'
#' A rule is applied to a point when its column holds TRUE or FALSE there, and
#' not applied where it holds NA: for example where the point has no limits, or
#' the rule is the trend rule and the chart's limits vary.
#'
#' @param rule_set The chart's `autospc_rule_set`.
#' @param table The table drawn, holding a `rule<id>` column for each rule.
#'
#' @return An integer vector of ids, in increasing order.
#' @noRd
applied_rule_ids <- function(rule_set,
                             table) {
  ids <- rule_set_table(rule_set)$id

  applied <- vapply(
    paste0("rule", ids),
    function(column) {
      return(column %in% names(table) && any(!is.na(table[[column]])))
    },
    logical(1L)
  )

  return(ids[applied])
}


#' The caption of a chart with limits
#'
#' The chart type, then the rules: the set's name where it has one, and
#' otherwise each rule's id and description. A shift length other than the
#' set's own is said, and each rule applied to no point gets a line saying so.
#'
#' @param chart_type The chart type as drawn, for example "C" or "XMR".
#' @param rule_set The chart's `autospc_rule_set`.
#' @param shift_rule_threshold The shift length the algorithm used.
#' @param applied The ids of the rules applied, as `applied_rule_ids()` gives
#'   them.
#'
#' @return A string.
#' @noRd
rules_caption <- function(chart_type,
                          rule_set,
                          shift_rule_threshold,
                          applied) {
  rules <- rule_set_table(rule_set)
  shift <- rules$id == rule_set$shift_id
  other_length <- shift_rule_threshold != rule_set$shift_length

  if (is.null(rule_set$label)) {
    rules$description[shift] <- sprintf(
      "%d in a row on one side of the centre line%s",
      shift_rule_threshold,
      if (other_length) {
        sprintf(" (rather than the set's %d)", rule_set$shift_length)
      } else {
        ""
      }
    )
    rule_lines <- sprintf("Rule %d: %s", rules$id, rules$description)
  } else {
    rule_lines <- paste0(
      "Rules: ",
      rule_set$label,
      if (other_length) {
        sprintf(
          ", with a shift of %d rather than %d",
          shift_rule_threshold,
          rule_set$shift_length
        )
      }
    )
  }

  not_applied <- rules[!rules$id %in% applied, ]
  not_applied_lines <- sprintf(
    "Rule %d (%s) not applied%s",
    not_applied$id,
    not_applied$label,
    ifelse(not_applied$kind == "trend", ": the limits vary", "")
  )

  return(paste(
    c(
      paste(chart_type, "Shewhart Chart."),
      paste0("*", rule_lines[1L]),
      rule_lines[-1L],
      not_applied_lines
    ),
    collapse = "\n"
  ))
}


#' The caption line naming the rules a pair's dispersion chart did not apply
#'
#' The rules applied on the location chart but on no point of the dispersion
#' chart, for example "MR chart: Rule 2 (Shift) not applied". The legend shows
#' the location chart's rules, so this is where the caption says which of them
#' the dispersion chart lacks.
#'
#' @param dispersion_chart The dispersion chart.
#' @param location_rules The location chart's `autospc_rule_set`.
#' @param applied,dispersion_applied The ids of the rules applied on the
#'   location chart and on the dispersion chart, as `applied_rule_ids()` gives
#'   them.
#'
#' @return A string, or `NULL` where the dispersion chart applied every rule
#'   the location chart did.
#' @noRd
dispersion_caption_line <- function(dispersion_chart,
                                    location_rules,
                                    applied,
                                    dispersion_applied) {
  missing_ids <- setdiff(applied, dispersion_applied)

  if (length(missing_ids) == 0L) {
    return(NULL)
  }

  rules <- rule_set_table(location_rules)
  rules <- rules[match(missing_ids, rules$id), ]

  return(sprintf(
    "%s chart: %s %s not applied",
    chart_type_label(dispersion_chart),
    if (length(missing_ids) == 1L) "Rule" else "Rules",
    paste0(rules$id, " (", rules$label, ")", collapse = ", ")
  ))
}


#' The colour scale of the points
#'
#' Every rule has a colour, so the scale's limits hold every rule, and its
#' legend shows the rules applied to at least one point, broken or not, under
#' their labels. A point that breaks no rule is black, and is in the legend as
#' "None" where there is such a point.
#'
#' @param rules The rules, one row each, as `rule_set_table()` gives them.
#' @param applied The ids of the rules applied, as `applied_rule_ids()` gives
#'   them.
#' @param chart_palette The colours the caller gave, or `NULL`.
#' @param table The table drawn, with `highlight` holding `rule<id>` or
#'   `"None"` for each point.
#' @param title The legend's title.
#'
#' @return A ggplot2 colour scale.
#' @noRd
rule_colour_scale <- function(rules,
                              applied,
                              chart_palette,
                              table,
                              title) {
  keys <- paste0("rule", rules$id)

  colours <- chart_colours(chart_palette, ids = rules$id)

  values <- c(colours[keys], None = "black")
  labels <- c(stats::setNames(rules$label, keys), None = "None")

  breaks <- paste0("rule", applied)
  if ("None" %in% table$highlight) {
    breaks <- c(breaks, "None")
  }

  return(ggplot2::scale_colour_manual(
    title,
    values = values,
    limits = names(values),
    breaks = breaks,
    labels = unname(labels[breaks]),
    guide = ggplot2::guide_legend(order = 1L)
  ))
}


#' The size of an excluded point, as a fraction of the size of every other
#'
#' An excluded point is drawn at this fraction of `point_size`, inside an
#' outline of the full size, so the outline shows as a ring round it.
#'
#' @return A number.
#' @noRd
excluded_point_scale <- function() {
  return(0.6)
}


#' Draw the legend key of the outline round an excluded point
#'
#' The key shows the outline alone: the outline's disk, with a white disk on
#' top of it of the size an excluded point is drawn at. It has the arguments
#' of a ggplot2 `draw_key_*()` function, so it can be given as a layer's
#' `key_glyph`.
#'
#' @param data,params,size As ggplot2 gives them to a key drawing function:
#'   the key's aesthetics, the layer's parameters and the key's size.
#'
#' @return A grob.
#' @noRd
draw_key_excluded_outline <- function(data,
                                      params,
                                      size) {
  inner <- data
  inner$colour <- "white"
  inner$size <- data$size * excluded_point_scale()

  return(grid::grobTree(
    ggplot2::draw_key_point(data, params, size),
    ggplot2::draw_key_point(inner, params, size)
  ))
}


#' Draw an outline round each point excluded from the limits calculation
#'
#' The outline is a disk the size of every other point, drawn behind the
#' excluded point, which is drawn smaller on top of it (see
#' `excluded_point_scale()`) in the colour of the rule it breaks. So an
#' excluded point is no bigger than any other. The disk is drawn only where
#' there is an excluded point, and has its own legend key.
#'
#' @param plot The ggplot, before its points are drawn.
#' @param long_table The plot data in long form.
#' @param colour The outline's colour.
#' @param point_size The size of the points.
#'
#' @return The ggplot.
#' @noRd
add_excluded_outlines <- function(plot,
                                  long_table,
                                  colour,
                                  point_size) {
  excluded_points <- long_table %>%
    dplyr::filter(
      plotted_line == "series",
      !is.na(value),
      excluded %in% TRUE
    )

  if (nrow(excluded_points) == 0L) {
    return(plot)
  }

  return(
    plot +
      ggnewscale::new_scale_colour() +
      ggplot2::geom_point(
        data = excluded_points,
        ggplot2::aes(colour = "excluded"),
        size = point_size,
        key_glyph = draw_key_excluded_outline
      ) +
      ggplot2::scale_colour_manual(
        NULL,
        values = c(excluded = colour),
        labels = "Excluded from limits calculation",
        guide = ggplot2::guide_legend(order = 2L)
      )
  )
}

theme_autospc <- function() {
  thm_aspc <- ggplot2::theme(
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.major.x = ggplot2::element_line(
      colour = "grey80"
    ),
    panel.grid.minor = ggplot2::element_blank(),
    panel.background = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(
      angle = 45,
      hjust = 1,
      vjust = 1.0,
      size = 14
    ),
    axis.text.y = ggplot2::element_text(size = 14),
    axis.title = ggplot2::element_text(size = 14),
    plot.title = ggplot2::element_text(
      size = 20,
      hjust = 0
    ),
    plot.subtitle = ggplot2::element_text(
      size = 16,
      face = "italic"
    ),
    axis.line = ggplot2::element_line(colour = "grey60"),
    plot.caption = ggplot2::element_text(
      size = 10,
      hjust = 0.5
    )
  )

  return(thm_aspc)
}


format_x_axis <- function(spc_plot,
                          x_class,
                          x_break,
                          x_date_format,
                          start_x,
                          end_x) {
  # seq() accepts an interval such as "3 months" only for dates and date-times
  if (is.character(x_break) && !any(x_class %in% c("Date", "POSIXct"))) {
    rlang::abort(paste(
      "x_break can be text, such as \"3 months\", only when x holds",
      "dates or date-times."
    ))
  }

  if (any(x_class == "Date")) {
    if (is.null(x_break)) {
      spc_plot <- spc_plot +
        ggplot2::scale_x_date(
          labels = scales::date_format(x_date_format),
          breaks = scales::breaks_pretty(),
          limits = c(
            as.Date(start_x),
            as.Date(end_x)
          )
        )
    } else {
      spc_plot <- spc_plot +
        ggplot2::scale_x_date(
          labels = scales::date_format(x_date_format),
          breaks = seq(
            as.Date(start_x),
            as.Date(end_x),
            x_break
          ),
          limits = c(
            as.Date(start_x),
            as.Date(end_x)
          )
        )
    }
  } else if (any(x_class == "integer")) {
    if (is.null(x_break)) {
      spc_plot <- spc_plot +
        ggplot2::scale_x_continuous(
          breaks = scales::breaks_extended(),
          limits = c(
            start_x,
            end_x
          )
        )
    } else {
      spc_plot <- spc_plot +
        ggplot2::scale_x_continuous(
          breaks = seq(
            start_x,
            end_x,
            x_break
          ),
          limits = c(
            start_x,
            end_x
          )
        )
    }
  } else if (any(x_class == "POSIXct")) {
    if (is.null(x_break)) {
      spc_plot <- spc_plot +
        ggplot2::scale_x_datetime(
          breaks = scales::breaks_pretty(),
          limits = c(start_x, end_x)
        )
    } else {
      if (!inherits(x_break, "difftime") && !is.character(x_break)) {
        rlang::abort(paste(
          "Please specify x_break as a difftime object, or as text such",
          "as \"3 months\", when x is POSIXct."
        ))
      }
      spc_plot <- spc_plot +
        ggplot2::scale_x_datetime(
          breaks = seq(start_x, end_x, x_break),
          limits = c(start_x, end_x)
        )
    }
  } else {
    if (is.null(x_break)) {
      spc_plot <- spc_plot +
        ggplot2::scale_x_continuous(
          breaks = scales::breaks_extended(),
          limits = c(start_x, end_x)
        )
    } else {
      spc_plot <- spc_plot +
        ggplot2::scale_x_continuous(
          breaks = seq(start_x, end_x, x_break),
          limits = c(start_x, end_x)
        )
    }
  }

  return(spc_plot)
}


add_limit_connectors <- function(long_table) {
  # The table of a faceted plot holds every stage, and an x can be in several
  # of them, in a different period in each. The periods of each stage are
  # joined within that stage only
  stage <- intersect("stage", names(long_table))

  # Each x value in each stage, with the x value before it in that stage
  previous_x <- long_table %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(stage)), x) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(stage))) %>%
    dplyr::arrange(x, .by_group = TRUE) %>%
    dplyr::mutate(prev_x = dplyr::lag(x)) %>%
    dplyr::ungroup()

  # Dataframe listing each display period in the data, with information on
  # first x value in period, and previous x value to that, along with the
  # values of each line at that previous point
  display_periods <- long_table %>%
    dplyr::filter(period_type == "display") %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(stage, "plot_period")))) %>%
    dplyr::summarise(x = dplyr::first(x, order_by = x), .groups = "drop") %>%
    dplyr::left_join(previous_x, by = c(stage, "x")) %>%
    dplyr::filter(!is.na(prev_x)) %>%
    dplyr::left_join(
      long_table %>%
        dplyr::distinct(
          dplyr::across(dplyr::all_of(stage)),
          prev_x = x,
          plotted_line,
          prev_value = value
        ),
      by = c(stage, "prev_x")
    )

  # Create additional rows to be added into long_table, with the line values at
  # the point immediately before the start of each display period. This has the
  # effect of creating an additional point for the control limits and centre
  # line to connect with the preceding calculation period limits and centre line
  display_starts <- long_table %>%
    dplyr::inner_join(
      display_periods %>%
        dplyr::select(-plot_period),
      by = c(stage, "x", "plotted_line")
    ) %>%
    dplyr::filter(plotted_line %in% c("cl", "ucl", "lcl")) %>%
    dplyr::mutate(
      x = prev_x,
      value = prev_value
    ) %>%
    dplyr::select(
      -prev_x,
      -prev_value
    )

  # Add the extra rows into the data, and sort into x order
  long_table <- long_table %>%
    dplyr::bind_rows(display_starts) %>%
    dplyr::arrange(
      x,
      plotted_line
    )

  return(long_table)
}
