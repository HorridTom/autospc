# autospc_chart_mr class

#' Construct an autospc_chart_mr object
#'
#' @return An object of class `c("autospc_chart_mr", "autospc_chart")`.
#' @noRd
new_autospc_chart_mr <- function(x) {
  return(
    new_autospc_chart(x,
      class = "autospc_chart_mr"
    )
  )
}


#' Validate an autospc_chart_mr object
#'
#' See `validate_autospc_chart()` for the class contract.
#'
#' @return `x`, unchanged, if valid; otherwise an error.
#' @noRd
validate_autospc_chart_mr <- function(x) {
  if (!inherits(x, "autospc_chart_mr")) {
    stop("Not an autospc_chart_mr object.", call. = FALSE)
  }

  x <- validate_autospc_chart(x)

  require_column(
    data = x$data,
    column = "y",
    message = paste(
      "y not specified. For X, MR and XMR charts, y",
      "must be specified."
    )
  )

  require_column_type(
    data = x$data,
    column = "y",
    types = c("integer", "double"),
    message = paste(
      "For X, MR and XMR charts, y must be of",
      "type integer or double."
    )
  )

  require_unique(
    data = x$data,
    column = "x",
    message = paste(
      "For X, MR and XMR charts, x must be unique:",
      "each point is one row, so a repeated x has no place",
      "to be plotted. The C, C', P, P', U and U' charts sum the",
      "rows that share an x into one subgroup."
    )
  )

  return(x)
}


#' Create an autospc_chart_mr object
#'
#' Helper for MR charts: assemble, construct, validate, round, return.
#'
#' @return An object of class `c("autospc_chart_mr", "autospc_chart")`.
#' @noRd
autospc_chart_mr <- function(data,
                             x,
                             y,
                             ...) {
  autospc_chart_mr_l <- assemble_chart_list(
    data = data,
    x = x,
    y = y,
    ...
  )

  autospc_chart_mr_l <- normalise_columns(autospc_chart_mr_l,
    fields = c("x", "y")
  )

  autospc_chart_mr_object <- new_autospc_chart_mr(autospc_chart_mr_l)

  autospc_chart_mr_object <- validate_autospc_chart_mr(autospc_chart_mr_object)

  autospc_chart_mr_object <- round_counts(autospc_chart_mr_object)

  return(autospc_chart_mr_object)
}


# Analysis methods

# No aggregate_data() method: MR charts plot one moving range per
# observation, so the superclass default - return the chart unchanged - is
# the correct behaviour.

#' Turn the aggregated data into the series the algorithm analyses
#'
#' An MR chart analyses the moving ranges of the values the user supplied, so
#' the series is those moving ranges and `y` keeps the values themselves.
#'
#' `moving_ranges()` prepends `NA`, so the series stays aligned with `x` and is
#' one non-missing value shorter - see `n_effective_points()`.
#'
#' @return autospc_chart object of the same class as chart
#' @noRd
prepare_data.autospc_chart_mr <- function(chart) {
  chart$data$series <- moving_ranges(y = chart$data$y)

  return(chart)
}


#' Prepare one segment of a series that starts at a restart
#'
#' Each moving range is the difference between a value and the one before it,
#' so the moving range at the segment's first row was taken from the last value
#' before the restart. The moving ranges are recalculated from the segment's
#' own values, so that its first row holds none, as the first row of the series
#' does, and the moving range across the restart belongs to neither segment.
#'
#' @return `data`, with `series` holding the moving ranges within the segment.
#' @noRd
prepare_segment_data.autospc_chart_mr <- function(chart,
                                                  data) {
  data <- data %>%
    dplyr::mutate(series = moving_ranges(y = y))

  return(data)
}


#' The rows of a prepared MR series that hold an observation
#'
#' The first row with a value of `y` holds no moving range because there is no
#' earlier value to measure one against, not because a value is missing. It
#' stays in the series, so that a calculation period spans `period_min` points
#' of the series the moving ranges were derived from. Rows before it, where `y`
#' is missing, are not observations, as on the X chart.
#'
#' With `location = TRUE`, the rows where the X chart has a value. An MR series
#' keeps the X values in `y`, so these are the rows where `y` is not missing.
#' A missing X value leaves the moving range missing both at its own row and at
#' the next, so a gap in the moving ranges is one point longer than the gap in
#' the X values.
#'
#' @return A logical vector, one element per row of `data`.
#' @noRd
observed_rows.autospc_chart_mr <- function(chart,
                                           data,
                                           location = FALSE) {
  if (location) {
    return(!is.na(data$y))
  }

  observed <- NextMethod()
  first_value <- match(TRUE, !is.na(data$y))

  if (!is.na(first_value)) {
    observed[first_value] <- TRUE
  }

  return(observed)
}


#' Whether the point at the start of a mirrored calculation period is excluded
#' from that period's calculation
#'
#' Excluded: the moving range at the start of the period is the difference
#' between the period's first value and the last value before the period.
#'
#' @return TRUE
#' @noRd
mirrored_period_start_excluded.autospc_chart_mr <- function(chart) {
  return(TRUE)
}


#' Number of points available for analysis
#'
#' One more than the non-missing moving ranges. `moving_ranges()` prepends `NA`,
#' so an MR series always has exactly one fewer non-missing value than the
#' series it was derived from, and the algorithm's data-sufficiency checks are
#' about that underlying series.
#'
#' @return integer
#' @noRd
n_effective_points.autospc_chart_mr <- function(chart,
                                                data) {
  points <- NextMethod() + 1L

  return(points)
}


#' Calculate control limits for a subset of MR-chart data
#'
#' Centre line is the mean moving range of the non-excluded points, with the
#' upper limit `dd4_constant()` times that and the lower limit zero.
#'
#' Screening is deliberately not applied. It exists to estimate the average
#' moving range used for the X chart's limits; the MR chart itself never screens
#' (Provost and Murray), so `mr_screen_max_loops` is fixed at zero rather than
#' read from the chart.
#'
#' @return list of cl, ucl and lcl, each the same length as period, plus the
#'   moving ranges as supplied
#' @noRd
calculate_limits.autospc_chart_mr <- function(chart,
                                              period,
                                              exclusion_points) {
  # the series of an MR chart is the moving ranges, put there by prepare_data()
  limits <- get_mr_statistics(
    mr = period$series,
    mr_screen_max_loops = 0L,
    exclusion_points = exclusion_points
  )

  return(limits)
}


#' Control limits from a period's statistics
#'
#' The upper limit is three standard errors above the centre line, as for every
#' other class. The lower limit is zero: D3 is zero for a subgroup of two, so a
#' moving range chart's lower limit is not three standard errors below the
#' centre line but the bottom of the range itself, whether or not limits are
#' being constrained.
#'
#' @return list of two numeric vectors named ucl and lcl
#' @noRd
limits_from_statistics.autospc_chart_mr <- function(chart, statistics, rows) {
  limits <- NextMethod()

  limits$lcl <- rep_len(0, length(limits$lcl))

  return(limits)
}


#' The range a moving range can take
#'
#' A moving range cannot be negative, and has no upper bound.
#'
#' @return list of two numbers, low and high
#' @noRd
limit_bounds.autospc_chart_mr <- function(chart) {
  return(list(
    low = 0,
    high = Inf
  ))
}


#' Whether the shift rule is applied to the moving range chart
#'
#' Only under "independent", where the algorithm runs on the moving ranges.
#' Under "forced" and "shared" the moving range chart's periods come from the
#' X chart, so a shift on it would never re-establish its limits.
#'
#' @return TRUE or FALSE
#' @noRd
shift_rule_applies.autospc_chart_mr <- function(chart) {
  return(identical(chart$dispersion_chart_establishment, "independent"))
}


#' The rules other than rule 1 and the shift the moving range chart gets
#'
#' None: rule 1, and the shift where it applies, are the only rules used on a
#' moving range chart.
#'
#' @return An empty list.
#' @noRd
default_dispersion_rules.autospc_chart_mr <- function(chart, rules) {
  return(list())
}


#' Columns the moving range chart adds when its pair is joined wide
#'
#' The moving range and its centre line and limits, as `mr`, `amr`, `url` and
#' `lrl`, and its rule columns and `highlight`, prefixed `mr_`.
#'
#' @return named character vector
#' @noRd
paired_columns.autospc_chart_mr <- function(chart) {
  return(c(
    mr = "series", amr = "cl", url = "ucl", lrl = "lcl",
    paired_rule_columns(chart, prefix = "mr_")
  ))
}


# Presentation methods

#' Chart name
#'
#' @return string, name of chart for labels
#' @noRd
chart_type_label.autospc_chart_mr <- function(chart) {
  return("MR")
}


#' The earliest row that can carry the first centre line label
#'
#' The row after the first row with a centre line, because the moving range on
#' that first row is undefined.
#'
#' @return integer, row number, or `NA` where no row has a centre line
#' @noRd
first_label_row.autospc_chart_mr <- function(chart,
                                             cl) {
  return(NextMethod() + 1L)
}


#' Rounding accuracy for centre line labels
#'
#' Four significant figures at the scale of the axis, because the values are in
#' the units of the measure rather than percentages.
#'
#' @return number, passed to scales::number(accuracy =)
#' @noRd
label_accuracy.autospc_chart_mr <- function(chart,
                                            ylimhigh) {
  accuracy <- 10^(ceiling(log10(ylimhigh)) - 4)

  return(accuracy)
}


#' Do this chart's labels always sit above the centre line?
#'
#' Yes. A label below the centre line of a range chart reads badly, so
#' `flip_labels` does not apply here.
#'
#' @return TRUE or FALSE
#' @noRd
labels_stay_above.autospc_chart_mr <- function(chart) {
  return(TRUE)
}


#' Lower and upper ends of the y axis
#'
#' @return list of two numbers, low and high
#' @noRd
y_axis_range.autospc_chart_mr <- function(chart,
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
y_axis_title.autospc_chart_mr <- function(chart) {
  return("MR")
}
