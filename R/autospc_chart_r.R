# autospc_chart_r class

#' Construct an autospc_chart_r object
#'
#' @return An object of class `c("autospc_chart_r", "autospc_chart")`.
#' @noRd
new_autospc_chart_r <- function(x) {
  return(
    new_autospc_chart(x,
      class = "autospc_chart_r"
    )
  )
}


#' Validate an autospc_chart_r object
#'
#' See `validate_autospc_chart()` for the class contract.
#'
#' @return `x`, unchanged, if valid; otherwise an error.
#' @noRd
validate_autospc_chart_r <- function(x) {
  if (!inherits(x, "autospc_chart_r")) {
    stop("Not an autospc_chart_r object.", call. = FALSE)
  }

  x <- validate_autospc_chart(x)

  validate_subgroup_elements(x, class_elements = autospc_chart_r_elements())

  validate_range_columns(x$data)

  return(x)
}


#' Elements specific to autospc_chart_r objects
#'
#' Additional to those given by `autospc_chart_elements()`, which every chart
#' carries. `n` and `r` hold the names of the subgroup size and range columns,
#' used where the data is given one row per subgroup.
#'
#' @return A character vector of element names.
#' @noRd
autospc_chart_r_elements <- function() {
  chart_elements <- c(
    "n",
    "r"
  )

  return(chart_elements)
}


#' Create an autospc_chart_r object
#'
#' Helper for R charts: assemble, construct, validate, round, return.
#'
#' @return An object of class `c("autospc_chart_r", "autospc_chart")`.
#' @noRd
autospc_chart_r <- function(data,
                            x,
                            y,
                            n = "n",
                            r = "r",
                            ...) {
  autospc_chart_r_l <- assemble_chart_list(
    data = data,
    x = x,
    y = y,
    ...
  )
  autospc_chart_r_l <- c(
    autospc_chart_r_l,
    list(n = n, r = r)
  )

  autospc_chart_r_l <- normalise_columns(autospc_chart_r_l,
    fields = c("x", "y", "n", "r")
  )

  autospc_chart_r_object <- new_autospc_chart_r(autospc_chart_r_l)

  autospc_chart_r_object <- validate_autospc_chart_r(autospc_chart_r_object)

  autospc_chart_r_object <- round_counts(autospc_chart_r_object)

  return(autospc_chart_r_object)
}


# Helpers for the charts whose limits come from subgroup ranges


#' Check the columns of data for a chart whose limits come from ranges
#'
#' `y` is always needed. Data given one row per subgroup also needs `n` and
#' `r`, the subgroup size and range, and one row for each `x`: the range of two
#' subgroups taken together depends on their smallest and largest values, which
#' a summary does not hold, so rows that share an `x` cannot be combined.
#'
#' @param data The chart's data, with its columns named x, y and, where given,
#'   n and r.
#'
#' @return invisible TRUE, or an error
#' @noRd
validate_range_columns <- function(data) {
  require_column(
    data = data,
    column = "y",
    message = paste(
      "y not specified. For XbarR, Xbar(R) and R charts, y must be",
      "specified."
    )
  )

  require_column_type(
    data = data,
    column = "y",
    types = c("integer", "double"),
    message = paste(
      "For XbarR, Xbar(R) and R charts, y must be of type integer or",
      "double."
    )
  )

  summarised <- c("n", "r") %in% colnames(data)

  if (any(summarised) && !all(summarised)) {
    stop(
      paste(
        "For XbarR, Xbar(R) and R charts given one row per subgroup, n and r",
        "must both be specified: y is then the subgroup mean, n its size and r",
        "its range, the largest measurement minus the smallest."
      ),
      call. = FALSE
    )
  }

  if (!all(summarised)) {
    return(invisible(TRUE))
  }

  for (column in c("n", "r")) {
    require_column_type(
      data = data,
      column = column,
      types = c("integer", "double"),
      message = paste0(
        "For XbarR, Xbar(R) and R charts, ", column, " must be of type ",
        "integer or double."
      )
    )
  }

  if (any(data$n < 0, na.rm = TRUE) || any(data$r < 0, na.rm = TRUE)) {
    stop(
      "For XbarR, Xbar(R) and R charts, n and r cannot be negative.",
      call. = FALSE
    )
  }

  require_unique(
    data = data,
    column = "x",
    message = paste(
      "For XbarR, Xbar(R) and R charts given one row per subgroup, x must be",
      "unique: the range of two subgroups taken together cannot be worked out",
      "from their summaries. Give one row per subgroup, or the individual",
      "measurements."
    )
  )

  return(invisible(TRUE))
}


#' Stop unless every subgroup is the same size, of at least two
#'
#' Checked over the subgroups that have a value. Limits from ranges need
#' subgroups of one size: d2, which turns the mean range into an estimate of
#' the standard deviation, depends on the subgroup size, so the ranges of
#' subgroups of different sizes cannot be averaged. Above ten measurements the
#' range uses little of the information in a subgroup, so a warning suggests
#' the standard deviation charts.
#'
#' @param data One row per subgroup, with columns `y`, `n` and `r`.
#'
#' @return invisible TRUE, or an error
#' @noRd
check_range_subgroup_sizes <- function(data) {
  sizes <- data %>%
    dplyr::filter(!is.na(y), !is.na(n), !is.na(r)) %>%
    dplyr::distinct(n) %>%
    dplyr::arrange(n) %>%
    dplyr::pull(n)

  if (length(sizes) > 1L) {
    stop(
      paste0(
        "For XbarR, Xbar(R) and R charts, every subgroup must have the same ",
        "number of measurements. The subgroups here have ",
        list_with_and(sizes),
        " measurements. For subgroups of ",
        "different sizes, use chart_type \"XbarS\", \"Xbar\" or \"S\"."
      ),
      call. = FALSE
    )
  }

  if (length(sizes) == 1L && sizes < 2) {
    stop(
      paste(
        "For XbarR, Xbar(R) and R charts, subgroups must have at least two",
        "measurements. For individual measurements, use chart_type \"XMR\"."
      ),
      call. = FALSE
    )
  }

  if (length(sizes) == 1L && sizes > 10) {
    warning(
      paste0(
        "XbarR, Xbar(R) and R charts are most useful for subgroups of up to ",
        "10 measurements, and these subgroups have ", sizes, ". For larger ",
        "subgroups, chart_type \"XbarS\", \"Xbar\" or \"S\" uses more of ",
        "the information in each subgroup."
      ),
      call. = FALSE
    )
  }

  return(invisible(TRUE))
}


# Analysis methods


#' Round the subgroup sizes to whole numbers
#'
#' Where the data has no n column each row is one measurement, and there is
#' nothing to round.
#'
#' @return autospc_chart_r object
#' @noRd
round_counts.autospc_chart_r <- function(chart) {
  chart$data <- round_subgroup_sizes(
    chart$data,
    chart_names = "XbarR, Xbar(R) and R"
  )

  return(chart)
}


#' The rules other than rule 1 and the shift the R chart gets
#'
#' All of the location chart's.
#'
#' @return A list of `autospc_rule` objects.
#' @noRd
default_dispersion_rules.autospc_chart_r <- function(chart, rules) {
  return(rules$rules)
}


#' Aggregate data for analysis
#'
#' One row per subgroup, holding its mean `y`, size `n` and range `r`, then a
#' check that the subgroups are all one size.
#'
#' @return autospc_chart_r object
#' @noRd
aggregate_data.autospc_chart_r <- function(chart) {
  chart <- aggregate_range_statistics(chart)

  check_range_subgroup_sizes(chart$data)

  return(chart)
}


#' Turn the aggregated data into the series the algorithm analyses
#'
#' An R chart analyses the subgroup ranges, so `r` becomes the series and `y`
#' keeps the subgroup means.
#'
#' @return autospc_chart_r object
#' @noRd
prepare_data.autospc_chart_r <- function(chart) {
  chart$data <- dplyr::rename(chart$data, series = r)

  return(chart)
}


#' The rows of a prepared R series that hold an observation
#'
#' With `location = TRUE`, the rows where the Xbar(R) chart has a value. An R
#' series keeps the subgroup means in `y`, so these are the rows where `y` is
#' not missing.
#'
#' @return A logical vector, one element per row of `data`.
#' @noRd
observed_rows.autospc_chart_r <- function(chart,
                                          data,
                                          location = FALSE) {
  if (location) {
    return(!is.na(data$y))
  }

  return(NextMethod())
}


#' Calculate control limits for a subset of R-chart data
#'
#' The centre line is rbar, and the standard deviation estimate is that of a
#' subgroup's range, following Provost and Murray.
#'
#' @return list of two vectors (cl, sd_estimate), each the same length as period
#' @noRd
calculate_limits.autospc_chart_r <- function(chart,
                                             period,
                                             exclusion_points) {
  return(get_r_statistics(
    r = period$series,
    n = period$n,
    exclusion_points = exclusion_points
  ))
}


#' Control limits from a period's statistics
#'
#' Three standard errors either side of the centre line, with the lower limit no
#' lower than zero, whether or not limits are being constrained: D3 is zero for
#' a subgroup of fewer than seven.
#'
#' @return list of two numeric vectors named ucl and lcl
#' @noRd
limits_from_statistics.autospc_chart_r <- function(chart, statistics, rows) {
  limits <- NextMethod()

  limits$lcl <- pmax(limits$lcl, 0)

  return(limits)
}


#' The range a subgroup range can take
#'
#' A range is not negative.
#'
#' @return list of two numbers, low and high
#' @noRd
limit_bounds.autospc_chart_r <- function(chart) {
  return(list(
    low = 0,
    high = Inf
  ))
}


#' Columns the limits table carries beside the series under analysis
#'
#' The subgroup mean as supplied, and the subgroup size the limits are
#' calculated at.
#'
#' @return character vector
#' @noRd
limits_table_columns.autospc_chart_r <- function(chart) {
  return(c("y", "n"))
}


#' The R chart's columns in the wide table of an XbarR pair
#'
#' The subgroup ranges and their centre line and limits, as `subgroup_r`,
#' `r_cl`, `r_ucl` and `r_lcl`, and its rule columns and `highlight`, prefixed
#' `r_`.
#'
#' @return named character vector
#' @noRd
paired_columns.autospc_chart_r <- function(chart) {
  return(c(
    subgroup_r = "series", r_cl = "cl", r_ucl = "ucl", r_lcl = "lcl",
    paired_rule_columns(chart, prefix = "r_")
  ))
}


# Presentation methods

#' Chart name
#'
#' @return string, name of chart for labels
#' @noRd
chart_type_label.autospc_chart_r <- function(chart) {
  return("R")
}


#' Rounding accuracy for centre line labels
#'
#' Four significant figures at the scale of the axis, because the values are in
#' the units of the measure rather than percentages.
#'
#' @return number, passed to scales::number(accuracy =)
#' @noRd
label_accuracy.autospc_chart_r <- function(chart,
                                           ylimhigh) {
  accuracy <- 10^(ceiling(log10(ylimhigh)) - 4)

  return(accuracy)
}


#' Do this chart's labels always sit above the centre line?
#'
#' Yes, as for the moving range and S charts: the lower limit is often zero,
#' which leaves no room below the centre line.
#'
#' @return TRUE or FALSE
#' @noRd
labels_stay_above.autospc_chart_r <- function(chart) {
  return(TRUE)
}


#' Lower and upper ends of the y axis
#'
#' @return list of two numbers, low and high
#' @noRd
y_axis_range.autospc_chart_r <- function(chart,
                                         data) {
  high <- max(data$ucl,
    data$series,
    na.rm = TRUE
  ) * 1.1

  return(list(
    low = 0,
    high = high
  ))
}


#' Retrieve default y axis label
#'
#' @return string
#' @noRd
y_axis_title.autospc_chart_r <- function(chart) {
  return("R")
}
