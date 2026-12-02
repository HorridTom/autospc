#' Add the rule break columns
#'
#' One logical column per rule of the chart's rule set, named `rule<id>`:
#' `rule1` (the point is outside the limits), the shift rule's column (the
#' point is in a run of at least `shift_rule_threshold` points on one side of
#' the centre line, as the algorithm finds it, or NA throughout where the
#' shift rule is not applied to the chart), and a column for each of the set's
#' other rules. `highlight` holds the id of the first rule the point
#' breaks, in order of id, and NA where it breaks none. The columns
#' `add_shift_columns()` adds are kept, apart from `shift`, which the shift
#' rule's column replaces.
#'
#' @param x A table with the columns `series`, `cl`, `lcl`, `ucl` and
#'   `sd_estimate`, and those `standard_error_at()` needs for the chart.
#' @param chart The chart being analysed.
#' @param trend_applies Whether the trend rule is applied to the chart, as
#'   `trend_rule_applies()` gives it.
#'
#' @return `x`, with the columns added.
#' @noRd
add_rule_breaks <- function(x,
                            chart,
                            trend_applies) {
  x <- add_shift_columns(x,
    centre_line_tolerance = chart$centre_line_tolerance,
    shift_rule_threshold = chart$shift_rule_threshold
  )

  # rule 1: the point is outside the limits
  x[["rule1"]] <- (x$series > x$ucl) | (x$series < x$lcl)
  x[[paste0("rule", chart$rules$shift_id)]] <- if (shift_rule_applies(chart)) {
    x$shift
  } else {
    rep(NA, nrow(x))
  }
  x[["shift"]] <- NULL

  x <- add_rule_set_columns(x,
    rules = chart$rules$rules,
    chart = chart,
    trend_applies = trend_applies
  )

  x[["highlight"]] <- first_rule_broken(x, set = chart$rules)

  return(x)
}


#' Add the rule break columns to each period of a table separately
#'
#' A pattern does not continue from one period into the next. The periods are
#' separated at the rows where `break_point` is TRUE.
#'
#' @param limits_table The table the algorithm formed, with a `break_point`
#'   column.
#' @param chart The chart being analysed.
#' @param trend_applies Whether the trend rule is applied to the chart.
#'
#' @return `limits_table`, with the columns `add_rule_breaks()` adds.
#' @noRd
add_rule_breaks_by_period <- function(limits_table,
                                      chart,
                                      trend_applies) {
  if (nrow(limits_table) == 0L) {
    return(add_rule_breaks(limits_table,
      chart = chart,
      trend_applies = trend_applies
    ))
  }

  period <- cumsum(dplyr::coalesce(limits_table$break_point, FALSE))

  tables <- lapply(
    split(seq_len(nrow(limits_table)), period),
    function(rows) {
      add_rule_breaks(dplyr::slice(limits_table, rows),
        chart = chart,
        trend_applies = trend_applies
      )
    }
  )

  return(dplyr::bind_rows(tables))
}


#' Add the columns of the rules that need no limits
#'
#' For a segment too short to form a period: the trend and alternating rules
#' are looked for over the points that hold an observation, and every other
#' rule is left out. `highlight` holds the id of the first of those rules the
#' point breaks.
#'
#' @param table The segment's rows of the prepared series.
#' @param observed The segment's rows that hold an observation, with
#'   `run_break`, as `compact_series()` gives them.
#' @param rows Which rows of `table` are in `observed`.
#' @param chart The chart being analysed.
#' @param trend_applies Whether the trend rule is applied to the chart.
#'
#' @return `table`, with a column for each trend and alternating rule of the
#'   chart's rule set, and `highlight`.
#' @noRd
add_rule_breaks_without_limits <- function(table,
                                           observed,
                                           rows,
                                           chart,
                                           trend_applies) {
  direction_rules <- Filter(
    function(rule) rule$kind %in% c("trend", "alternating"),
    chart$rules$rules
  )

  if (length(direction_rules) == 0L) {
    return(table)
  }

  marked <- add_rule_set_columns(
    observed %>%
      dplyr::mutate(
        cl = NA_real_,
        sd_estimate = NA_real_,
        above_or_below_cl = NA_integer_
      ),
    rules = direction_rules,
    chart = chart,
    trend_applies = trend_applies
  )

  for (rule in direction_rules) {
    column <- paste0("rule", rule$id)
    table[[column]] <- rep(NA, nrow(table))
    table[[column]][rows] <- marked[[column]]
  }

  table[["highlight"]] <- first_rule_broken(table, set = chart$rules)

  return(table)
}


#' The id of the first rule each point breaks
#'
#' @param table A table holding a `rule<id>` column for some or all of the
#'   rules of `set`.
#' @param set An `autospc_rule_set`.
#'
#' @return integer, one value per row: the lowest id among the rules the point
#'   breaks, NA where it breaks none
#' @noRd
first_rule_broken <- function(table,
                              set) {
  highlight <- rep(NA_integer_, nrow(table))

  for (id in rev(rule_set_table(set)$id)) {
    broken <- table[[paste0("rule", id)]]

    if (!is.null(broken)) {
      highlight[which(broken)] <- id
    }
  }

  return(highlight)
}


#' Add the columns the algorithm uses to find shifts
#'
#' `above_or_below_cl` (which side of the centre line each point is),
#' `run_start` (whether the point is the first of a run on one side of the
#' centre line) and `shift` (whether the point is in a run of at least
#' `shift_rule_threshold` points on one side of the centre line).
#'
#' @param x A table with the columns `series` and `cl`, and optionally
#'   `run_break`.
#' @param centre_line_tolerance The distance from the centre line within which
#'   a point is taken to be on it.
#' @param shift_rule_threshold The number of points a run needs to break the
#'   shift rule.
#'
#' @return `x`, with the columns added.
#' @noRd
add_shift_columns <- function(x,
                              centre_line_tolerance,
                              shift_rule_threshold) {
  # which side of the centre line each point is: 1 above, -1 below, 0 on it
  # (within centre_line_tolerance), NA where it cannot be compared
  difference <- x$series - x$cl
  side <- rep(NA_integer_, length(difference))
  side[which(difference %<<% -centre_line_tolerance)] <- -1L
  side[which(difference %>>% centre_line_tolerance)] <- 1L
  side[which(abs(difference) %<=% centre_line_tolerance)] <- 0L
  x[["above_or_below_cl"]] <- side

  x <- add_run_columns(x, shift_rule_threshold = shift_rule_threshold)

  # a point on the centre line is not part of a shift
  shift <- x$shift
  on_cl <- shift & side == 0L
  shift[which(on_cl)] <- FALSE
  shift[is.na(on_cl)] <- NA
  x[["shift"]] <- shift

  return(x)
}


#' Add `run_start` and the run length test
#'
#' @param table A table with the column `above_or_below_cl`, and optionally
#'   `run_break`.
#' @param shift_rule_threshold The number of points a run needs to break the
#'   shift rule.
#'
#' @return `table`, with `run_start` and `shift` added. `shift` is TRUE for
#'   every point of a run of at least `shift_rule_threshold` points.
#' @noRd
add_run_columns <- function(table, shift_rule_threshold) {
  # which side of the centre line each point is: 1 above, -1 below, 0 on it
  # (within centre_line_tolerance), NA where there is no point or no centre
  # line to compare it with
  side <- unlist(table$above_or_below_cl)

  if (length(side) == 0L) {
    table$shift <- logical(0)
    table$run_start <- logical(0)

    return(table)
  }

  # Whether each point is above or below the centre line. A point on the centre
  # line neither commences a run nor counts towards the length of one, and a
  # point with no side is not part of one either
  counts <- !is.na(side) & side != 0L

  # a run does not continue into a point with no side, nor into the point after
  # a gap where na_ends_pattern asked for that
  barrier <- is.na(side)

  if ("run_break" %in% names(table)) {
    barrier <- barrier | table$run_break
  }

  # number every run, so that every point carries the number of the run it
  # belongs to, and the points before the first run of the table carry 0
  table$run_start <- commences_a_run(
    side = side,
    counts = counts,
    barrier = barrier
  )

  run <- cumsum(table$run_start)

  run_lengths <- tabulate(run[counts], nbins = max(run))

  length_of_run <- rep(0L, length(side))
  in_a_run <- run > 0L
  length_of_run[in_a_run] <- run_lengths[run[in_a_run]]

  table$shift <- length_of_run >= shift_rule_threshold

  table
}


#' Which points commence a run
#'
#' A run commences at a point above or below the centre line that does not
#' continue the run before it, either because the last such point was on the
#' other side of the centre line or because a barrier lies between the two.
#' Points on the centre line, and points with no side, never commence one.
#'
#' @param side 1 above the centre line, -1 below it, 0 on it, NA for a point
#'   with no side.
#' @param counts Whether each point counts towards the length of a run.
#' @param barrier Whether a run cannot continue into each point.
#'
#' @return logical vector, one value per point
#' @noRd
commences_a_run <- function(side,
                            counts,
                            barrier) {
  commences <- rep(FALSE, length(side))
  counting <- which(counts)

  if (length(counting) == 0L) {
    return(commences)
  }

  # the counting point before each counting point, and how many barriers lie
  # between the two
  previous <- c(NA_integer_, counting[-length(counting)])
  barriers_so_far <- cumsum(barrier)

  blocked <- is.na(previous) |
    barriers_so_far[counting] > barriers_so_far[previous]

  commences[counting] <- !(!blocked & side[counting] == side[previous])

  return(commences)
}
