# Taking constructed charts through to analysed charts

#' Analyse each chart
#'
#' Aggregate the series, order it, prepare it, and run the limit algorithm over
#' it, for each chart in turn. For a pair whose `dispersion_chart_establishment`
#' is not "independent", the location chart is analysed first, and its
#' calculation periods are recorded in `location_periods` on the dispersion
#' chart. The dispersion chart of a pair is analysed by
#' `analyse_dispersion_chart()`.
#'
#' @param charts A list of `autospc_chart` objects, as `build_charts()` gives
#'   them.
#'
#' @return A list of `autospc_chart` objects, each with `chart$result` set.
#' @noRd
analyse_charts <- function(charts) {
  if (mirrors_location_periods(charts)) {
    # the dispersion chart uses the location chart's calculation periods, so
    # the location chart is analysed first
    charts$location <- analyse_chart(charts$location)
    charts$dispersion$location_periods <- calculation_periods(
      charts$location$result$table
    )
    charts$dispersion <- analyse_dispersion_chart(charts$dispersion)

    return(charts)
  }

  if (!is.null(charts$dispersion)) {
    charts$location <- analyse_chart(charts$location)
    charts$dispersion <- analyse_dispersion_chart(charts$dispersion)

    return(charts)
  }

  return(lapply(charts, analyse_chart))
}


#' Analyse one chart
#'
#' Aggregate the series, order it, prepare it, and run the limit algorithm over
#' it.
#'
#' @param chart An `autospc_chart` object.
#'
#' @return The chart, with `chart$result` set.
#' @noRd
analyse_chart <- function(chart) {
  chart <- aggregate_data(chart)
  chart <- order_series(chart)
  chart <- prepare_data(chart)

  chart <- establish_limits(chart)

  return(chart)
}


#' Analyse the dispersion chart of a pair
#'
#' As `analyse_chart()`, without the warning that the series has too few points
#' for a floating median. The dispersion chart has as many points as the
#' location chart, or one fewer for a moving range chart, so the location
#' chart's warning covers it.
#'
#' @param chart The dispersion chart of a pair.
#'
#' @return The chart, with `chart$result` set.
#' @noRd
analyse_dispersion_chart <- function(chart) {
  return(withCallingHandlers(
    analyse_chart(chart),
    autospc_floating_median_warning = function(condition) {
      invokeRestart("muffleWarning")
    }
  ))
}


#' Whether the dispersion chart's calculation periods mirror the location
#' chart's
#'
#' True for a pair whose `dispersion_chart_establishment` is not
#' "independent".
#'
#' @param charts A list of `autospc_chart` objects, as `build_charts()` returns
#'   them.
#'
#' @return TRUE or FALSE
#' @noRd
mirrors_location_periods <- function(charts) {
  return(
    identical(names(charts), c("location", "dispersion")) &&
      !identical(charts$location$dispersion_chart_establishment, "independent")
  )
}


#' The columns a chart's analysis table holds, in order
#'
#' The contract `autospc(plot_chart = FALSE)` returns: for a given chart type,
#' the same columns whatever the data and whatever the other arguments. Both
#' paths through `establish_limits()` finish against this list.
#'
#' `median` is among them, and holds no value where no floating median was
#' drawn.
#'
#' @param chart The chart being analysed.
#'
#' @return A character vector of column names.
#' @noRd
analysis_table_columns <- function(chart) {
  return(c(
    "x",
    "series",
    limits_table_columns(chart),
    "ucl",
    "lcl",
    "cl",
    period_statistics_columns(chart),
    "period_type",
    "excluded",
    "break_point",
    "restart",
    "run_start",
    "above_or_below_cl",
    rule_columns(chart$rules),
    "highlight",
    "limit_change",
    "period_start",
    "plot_period",
    "cl_change",
    "log",
    "limit_extension",
    "median"
  ))
}


#' The type each analysed column holds
#'
#' A series too short to form a period is given the columns a full analysis
#' would have filled, holding no value. The type is declared because a column
#' of missing values is a different column if it is of a different type.
#'
#' The columns not listed here - `x`, `series`, the data columns and `log` -
#' are on the table by the time either path finishes, so their type comes from
#' the data or from the code that made them. `period_start` is listed, but
#' `fill_analysis_columns()` gives it the type of `x`.
#'
#' @param chart The chart being analysed.
#'
#' @return A named list, one zero-length vector per column.
#' @noRd
analysis_column_types <- function(chart) {
  rule_types <- rep(list(logical(0)), length(rule_columns(chart$rules)))
  names(rule_types) <- rule_columns(chart$rules)

  return(c(rule_types, list(
    ucl = numeric(0),
    lcl = numeric(0),
    cl = numeric(0),
    sd_estimate = numeric(0),
    sbar = numeric(0),
    period_type = character(0),
    excluded = logical(0),
    break_point = logical(0),
    restart = logical(0),
    run_start = logical(0),
    above_or_below_cl = integer(0),
    highlight = integer(0),
    limit_change = logical(0),
    period_start = integer(0),
    plot_period = character(0),
    cl_change = numeric(0),
    limit_extension = logical(0),
    median = numeric(0)
  )))
}


#' Give a table the analysed columns it has not got, holding no value
#'
#' What a series too short to form a period returns.
#'
#' `limit_extension` is set rather than left missing. It says whether the
#' extension put the row there, and on this path no rows were added, so FALSE
#' is what it is, not what is unknown.
#'
#' @param table The prepared data, with the log on it.
#' @param chart The chart being analysed.
#'
#' @return `table`, holding every column of `analysis_table_columns(chart)`.
#'   `finish_analysis_table()` puts them in order.
#' @noRd
fill_analysis_columns <- function(table,
                                  chart) {
  types <- analysis_column_types(chart)

  for (column in setdiff(analysis_table_columns(chart), names(table))) {
    table[[column]] <- rep(types[[column]][NA_integer_], nrow(table))
  }

  # period_start holds values of x, so it takes the type of x
  table$period_start <- table$x[rep(NA_integer_, nrow(table))]

  table$limit_extension <- rep(FALSE, nrow(table))

  return(table)
}


#' Finish a chart's analysis table
#'
#' What both paths through `establish_limits()` end with: the floating median,
#' `restart`, TRUE at the first row of each segment after a restart,
#' `plot_period` as the period type followed by the period's number, and the
#' columns in the order `analysis_table_columns()` declares.
#'
#' @param chart The chart being analysed, with `chart$result$table` set.
#'
#' @return `chart`, with the median drawn where there is one and the columns in
#'   the declared order.
#' @noRd
finish_analysis_table <- function(chart) {
  chart$result$table <- floating_median_column(
    table = chart$result$table,
    floating_median = chart$floating_median,
    floating_median_n = chart$floating_median_n,
    segments = segment_rows(chart),
    shift_column = paste0("rule", chart$rules$shift_id)
  )

  # put back the values of the stranded points after a gap, so that they are
  # drawn, with no limits
  stranded <- gap_restarts(chart)$stranded_points
  chart$result$table$series[stranded] <- chart$data$series[stranded]

  # restart_rows() counts rows of the data, which come before any rows the
  # extension added
  restart_at <- restart_rows(chart)

  chart$result$table <- chart$result$table %>%
    dplyr::mutate(restart = dplyr::row_number() %in% restart_at) %>%
    number_periods()

  # dispersion_observed is used only while the calculation periods are formed,
  # where shares_calculation_periods() is TRUE
  chart$result$table$dispersion_observed <- NULL

  chart$result$table <- chart$result$table %>%
    dplyr::select(
      dplyr::all_of(analysis_table_columns(chart)),
      dplyr::everything()
    )

  return(chart)
}


#' Name each period by its type and number
#'
#' `plot_period` becomes the period type followed by the period's number among
#' the periods of that type, counted in `x` order: "calculation1",
#' "calculation2" and so on, and "display1", "display2" and so on. A row with
#' no period has no `plot_period`.
#'
#' @param table A chart's analysis table, with `period_start` holding the `x`
#'   of the first point of each row's period.
#'
#' @return `table`, with `plot_period` replaced.
#' @noRd
number_periods <- function(table) {
  numbered_periods <- table %>%
    dplyr::mutate(
      plot_period = dplyr::if_else(
        is.na(period_type) | is.na(period_start),
        NA_character_,
        paste0(
          period_type,
          match(period_start, unique(period_start[!is.na(period_start)]))
        )
      ),
      .by = period_type
    )

  return(numbered_periods)
}


#' Order a chart's series by x, and make it a plain data frame
#'
#' The algorithm walks the data in row order, so the rows have to be in x order
#' before it runs, and before `prepare_data()` derives anything from their
#' order - an MR chart's moving ranges are differences between neighbouring
#' rows.
#'
#' `dplyr::arrange()` is stable, so rows sharing an x keep the order they
#' arrived in. Missing x values sort to the end.
#'
#' This is also where `data` becomes a plain data frame, and it is the only
#' place that does it. Every chart type passes through here, and it is after
#' `aggregate_data()`, which is what produces a tibble: `dplyr::summarise()`
#' returns one whatever it was given. Everything the algorithm derives from
#' `data` is therefore a plain data frame as well - the limits table, the
#' analysis in `chart$result$table`, and the tables recorded in
#' `chart$history`. `data_original` is left as the caller passed it.
#'
#' @return autospc_chart object of the same class as chart
#' @noRd
order_series <- function(chart) {
  chart$data <- chart$data %>%
    dplyr::arrange(x) %>%
    as.data.frame()

  return(chart)
}
