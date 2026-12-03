# autospc_chart_xbar_r class

#' Construct an autospc_chart_xbar_r object
#'
#' The Xbar chart whose limits come from the mean subgroup range, the location
#' half of an XbarR pair. A class of its own, beside `autospc_chart_xbar`,
#' whose limits come from the mean subgroup standard deviation.
#'
#' @return An object of class `c("autospc_chart_xbar_r", "autospc_chart")`.
#' @noRd
new_autospc_chart_xbar_r <- function(x) {
  return(
    new_autospc_chart(x,
      class = "autospc_chart_xbar_r"
    )
  )
}


#' Validate an autospc_chart_xbar_r object
#'
#' See `validate_autospc_chart()` for the class contract.
#'
#' @return `x`, unchanged, if valid; otherwise an error.
#' @noRd
validate_autospc_chart_xbar_r <- function(x) {
  if (!inherits(x, "autospc_chart_xbar_r")) {
    stop("Not an autospc_chart_xbar_r object.", call. = FALSE)
  }

  x <- validate_autospc_chart(x)

  validate_subgroup_elements(x, class_elements = autospc_chart_r_elements())

  validate_range_columns(x$data)

  return(x)
}


#' Create an autospc_chart_xbar_r object
#'
#' Helper for Xbar(R) charts: assemble, construct, validate, round, return. The
#' chart carries the same elements as the R chart, `n` and `r`.
#'
#' @return An object of class `c("autospc_chart_xbar_r", "autospc_chart")`.
#' @noRd
autospc_chart_xbar_r <- function(data,
                                 x,
                                 y,
                                 n = "n",
                                 r = "r",
                                 ...) {
  autospc_chart_xbar_r_l <- assemble_chart_list(
    data = data,
    x = x,
    y = y,
    ...
  )
  autospc_chart_xbar_r_l <- c(
    autospc_chart_xbar_r_l,
    list(n = n, r = r)
  )

  autospc_chart_xbar_r_l <- normalise_columns(autospc_chart_xbar_r_l,
    fields = c("x", "y", "n", "r")
  )

  autospc_chart_xbar_r_object <- new_autospc_chart_xbar_r(
    autospc_chart_xbar_r_l
  )

  autospc_chart_xbar_r_object <- validate_autospc_chart_xbar_r(
    autospc_chart_xbar_r_object
  )

  autospc_chart_xbar_r_object <- round_counts(autospc_chart_xbar_r_object)

  return(autospc_chart_xbar_r_object)
}


# Analysis methods


#' Round the subgroup sizes to whole numbers
#'
#' Where the data has no n column each row is one measurement, and there is
#' nothing to round.
#'
#' @return autospc_chart_xbar_r object
#' @noRd
round_counts.autospc_chart_xbar_r <- function(chart) {
  chart$data <- round_subgroup_sizes(
    chart$data,
    chart_names = "XbarR, Xbar(R) and R"
  )

  return(chart)
}


#' Aggregate data for analysis
#'
#' One row per subgroup, holding its mean `y`, size `n` and range `r`, then a
#' check that the subgroups are all one size.
#'
#' @return autospc_chart_xbar_r object
#' @noRd
aggregate_data.autospc_chart_xbar_r <- function(chart) {
  chart <- aggregate_range_statistics(chart)

  check_range_subgroup_sizes(chart$data)

  return(chart)
}


#' The rows of a segment where the R chart has a value
#'
#' A subgroup has a range wherever it has a mean, since every subgroup has two
#' or more measurements.
#'
#' @return A logical vector, one element per row of `data`.
#' @noRd
dispersion_observed_rows.autospc_chart_xbar_r <- function(chart,
                                                          data) {
  return(!is.na(data$series) & !is.na(data$r))
}


#' The number of points the R chart has in a calculation period of each length
#'
#' The subgroups with a range.
#'
#' @return An integer vector the length of `available`.
#' @noRd
dispersion_point_counts.autospc_chart_xbar_r <- function(chart,
                                                         available) {
  return(cumsum(available))
}


#' Calculate control limits for a subset of Xbar(R)-chart data
#'
#' The centre line is the mean of the subgroup means, and the standard
#' deviation estimate is formed from rbar, following Provost and Murray.
#'
#' @return list of three vectors (cl, sd_estimate, rbar), each the same length
#'   as period
#' @noRd
calculate_limits.autospc_chart_xbar_r <- function(chart,
                                                  period,
                                                  exclusion_points) {
  return(get_xbar_r_statistics(
    y = period$series,
    n = period$n,
    r = period$r,
    exclusion_points = exclusion_points
  ))
}


#' The standard error at each of a set of rows
#'
#' The standard error of a subgroup mean: the sd estimate over the square root
#' of the subgroup size.
#'
#' @return numeric, one value per row of `rows`
#' @noRd
standard_error_at.autospc_chart_xbar_r <- function(chart, sd_estimate, rows) {
  return(rep_len(sd_estimate, nrow(rows)) / sqrt(rows$n))
}


#' Columns the limits table carries beside the series under analysis
#'
#' The subgroup mean as supplied, and the subgroup size and range the limits
#' are calculated from.
#'
#' @return character vector
#' @noRd
limits_table_columns.autospc_chart_xbar_r <- function(chart) {
  return(c("y", "n", "r"))
}


# Presentation methods

#' Chart name
#'
#' The chart type as it is passed to `chart_type`, which `pair_type()` also
#' matches against `autospc_pair_types()`.
#'
#' @return string, name of chart for labels
#' @noRd
chart_type_label.autospc_chart_xbar_r <- function(chart) {
  return("Xbar(R)")
}


#' Rounding accuracy for centre line labels
#'
#' Four significant figures at the scale of the axis, because the values are in
#' the units of the measure rather than percentages. The scale is that of the
#' top of the axis, whatever its sign.
#'
#' @return number, passed to scales::number(accuracy =)
#' @noRd
label_accuracy.autospc_chart_xbar_r <- function(chart,
                                                ylimhigh) {
  accuracy <- 10^(ceiling(log10(abs(ylimhigh))) - 4)

  return(accuracy)
}


#' Lower and upper ends of the y axis
#'
#' See `subgroup_mean_axis_range()`, shared with the Xbar chart.
#'
#' @return list of two numbers, low and high
#' @noRd
y_axis_range.autospc_chart_xbar_r <- function(chart,
                                              data) {
  return(subgroup_mean_axis_range(data))
}


#' Retrieve default y axis label
#'
#' @return string
#' @noRd
y_axis_title.autospc_chart_xbar_r <- function(chart) {
  return("Xbar")
}
