#' Set control limits over a prepared series
#'
#' Reads `chart$data`. The series is split at each restart, each segment
#' is analysed as if it were a series of its own, and the segments are joined.
#' Where no segment has enough points to form a period the analysed columns hold
#' no value.
#'
#' @return autospc_chart object, with `chart$result$table` set
#' @noRd
establish_limits <- function(chart) {
  segments <- segment_rows(chart)
  trend_applies <- trend_rule_applies(chart, table = chart$data)

  analysed <- lapply(seq_along(segments), function(segment) {
    analyse_segment(
      chart = chart,
      rows = segments[[segment]],
      last_segment = segment == length(segments),
      trend_applies = trend_applies
    )
  })

  has_limits <- vapply(
    analysed,
    function(segment) segment$has_limits,
    logical(1L)
  )

  chart$history <- join_segment_histories(analysed,
    segments = segments,
    forced = forced_restart_rows(chart)
  )
  chart$result$table <- join_segment_tables(analysed, segments = segments)

  if (!any(has_limits)) {
    chart$result$table$log <- render_log(chart)

    chart$result$table <- fill_analysis_columns(
      table = chart$result$table,
      chart = chart
    )

    chart$result$re_establish_rows <- integer(0)
    chart$result$exclusions <- integer(0)
  } else {
    chart$result$table$run_break <- NULL
    chart$result$re_establish_rows <- which(chart$result$table$break_point)
    chart$result$exclusions <- which(chart$result$table$excluded)

    chart$result$table$log <- render_log(chart)

    # extend_limits_to produces limit values. They go on last
    # so that every column they copy from the last row of the data is present.
    # Only the last segment's limits are extended, so a last segment with no
    # limits has no extension
    if (has_limits[length(has_limits)]) {
      chart$result$table <- extend_limits_beyond_data(
        table = chart$result$table,
        chart = chart
      )
    } else {
      chart$result$table$limit_extension <- FALSE
    }
  }

  return(finish_analysis_table(chart))
}


#' Run the algorithm over one segment of a series
#'
#' The segment is the whole series where there is no restart, or the rows
#' from one restart to the next. It is analysed as if it were a series of its
#' own. The algorithm iterates over the rows that hold an observation, so it is
#' given those rows rather than the segment itself, and the rest are put back
#' into the result at the end.
#'
#' @param chart The chart being analysed.
#' @param rows The rows of `chart$data` that make up the segment.
#' @param last_segment Whether the segment ends at the last row of the series.
#'   Any other segment ends at a restart, so no more points can join its
#'   final run.
#' @param trend_applies Whether the trend rule is applied to the chart, as
#'   `trend_rule_applies()` gives it for the whole series.
#'
#' @return A list: `chart`, holding the segment's analysis in `chart$history`
#'   and `chart$result$table`, with the history's row numbers counted in the
#'   whole series; `has_limits`, whether the segment had enough points for a
#'   period; and `observed`, the number of its rows that hold an observation,
#'   including any stranded points after a gap.
#' @noRd
analyse_segment <- function(chart,
                            rows,
                            last_segment,
                            trend_applies) {
  if (!is.null(chart$location_periods)) {
    return(analyse_segment_over_location_periods(chart,
      rows = rows,
      trend_applies = trend_applies
    ))
  }

  prepared_data <- segment_data(chart, rows = rows)
  rows_before <- if (length(rows) > 0L) rows[[1L]] - 1L else 0L
  stranded_points <- sum(rows %in% gap_restarts(chart)$stranded_points)

  chart$data <- prepared_data
  chart$history <- list()
  chart$result <- list()

  # Remove missing values from series for analysis
  observed_data <- compact_series(chart,
    data = prepared_data,
    na_ends_pattern = chart$na_ends_pattern
  )

  # set counter to one
  counter <- 1

  # [1] Counter initialised
  # Check whether there are enough data points to form one period
  if (!enough_data_for_new_period(
    data = observed_data,
    counter = counter,
    chart = chart
  )) {
    chart$result$table <- add_rule_breaks_without_limits(prepared_data,
      observed = observed_data,
      rows = which(observed_rows(chart, data = prepared_data)),
      chart = chart,
      trend_applies = trend_applies
    )

    return(list(
      chart = chart,
      has_limits = FALSE,
      observed = nrow(observed_data) + stranded_points
    ))
  } else {
    # [2] There are enough data points to form one period
    baseline_rows <- calculation_period_length(chart,
      data = observed_data,
      counter = counter
    )

    limits_table <- form_calculation_and_display_limits(
      data = observed_data,
      counter_at_period_start = counter,
      period_length = baseline_rows,
      chart = chart
    )

    # Set counter to first point after end of first period
    chart$history$baseline <- list(length = baseline_rows)
    counter <- counter + baseline_rows
    chart <- record_counter_move(chart,
      from = 1L,
      to = counter,
      reason = "first period established"
    )

    if (!chart$baseline_only) {
      # [3] Algorithm loop starts - unless the caller asked for no
      # re-establishment
      while (counter < nrow(observed_data)) {
        # [4] Check whether enough points after the counter to form new period
        if (!enough_data_for_new_period(
          data = limits_table,
          counter = counter,
          chart = chart
        )) {
          chart <- record_stop(chart,
            counter = counter,
            reason = "not enough data for a further period"
          )

          break
        } else {
          # There are sufficient data points remaining after the counter to form
          # a new period if indicated.

          # Identify the next rule break to consider as a triggering rule break:
          # Check whether counter is part way through a shift rule break
          # already, with at least [shift_rule_threshold] shift rule break
          # points following.
          if (counter_at_rule_break(
            table = limits_table,
            counter = counter,
            shift_rule_threshold =
              chart$shift_rule_threshold
          )
          ) {
            # If so, set next rule break position to the counter.
            shift_break_positions <- NA
            shift_break_position <- counter

            chart <- record_break(chart,
              counter = counter,
              position = shift_break_position,
              already_at_break = TRUE,
              limits_table = limits_table
            )
          } else {
            # If not, i.e. if either the counter is not within a shift rule
            # break, or it is but there are fewer than [shift_rule_threshold]
            # points of the run following, then scan for start of next shift
            # rule break.
            shift_break_positions <- shift_break_start_positions(
              limits_table = limits_table,
              counter = counter
            )

            shift_break_position <- shift_break_positions[1]

            chart <- record_break(chart,
              counter = counter,
              position = shift_break_position,
              already_at_break = FALSE,
              limits_table = limits_table
            )
          }

          # [5] Check whether there are any further shift rule breaks
          if (is.na(shift_break_position) |
            shift_break_position >= nrow(observed_data)) {
            # [5b] If not, then there can be no more additional periods
            chart <- record_stop(chart,
              counter = counter,
              reason = "no further shift rule breaks"
            )

            break
          } else {
            # If so, then consider the next rule break as the start of a
            # potential new period

            # [5a] Set counter to the next rule break position and record the
            # direction of the rule break
            chart <- record_counter_move(
              chart,
              from = counter,
              to = shift_break_position,
              reason = "moved to shift rule break"
            )
            counter <- shift_break_position
            triggering_rule_break_direction <-
              limits_table$above_or_below_cl[counter]

            # A candidate starting in a range given by
            # prevent_establishment_in is not formed. The counter moves to the
            # first row after the range, and the loop looks for the next
            # candidate from there
            row_after_range <- row_after_prevented_range(
              chart,
              table = limits_table,
              counter = counter
            )

            if (!is.null(row_after_range)) {
              chart <- record_prevented_candidate(chart,
                counter = counter,
                trigger_direction = triggering_rule_break_direction,
                limits_table = limits_table
              )

              chart <- record_counter_move(chart,
                from = counter,
                to = row_after_range,
                reason = "in a range where establishment is prevented"
              )
              counter <- row_after_range

              next
            }


            # [6] Check whether there are enough points after the counter to
            # form a new period

            if (!enough_data_for_new_period(
              data = limits_table,
              counter = counter,
              chart = chart
            )) {
              chart <- record_stop(
                chart,
                counter = counter,
                reason = "too few points after the shift rule break"
              )

              break
            } else {
              # [6a] There are sufficient points. Establish candidate limits,
              # with a calculation period from the counter of the length
              # calculation_period_length() returns

              candidate_length <- calculation_period_length(chart,
                data = limits_table,
                counter = counter
              )

              candidate_limits_table <- form_calculation_and_display_limits(
                data = limits_table,
                counter_at_period_start = counter,
                period_length = candidate_length,
                chart = chart
              )

              # Establish whether there is a rule break in the opposite
              # direction within this calculation period

              opposite_rule_break <- identify_opposite_break(
                candidate_limits_table,
                counter = counter,
                period_min = candidate_length,
                triggering_rule_break_direction =
                  triggering_rule_break_direction,
                centre_line_tolerance = chart$centre_line_tolerance,
                shift_rule_threshold = chart$shift_rule_threshold,
                overhanging_reversions = chart$overhanging_reversions
              )[[1]]

              # Establish whether (for no regrets) the final run in the
              # candidate calculation period prevents re-establishment of limits
              # Only the last segment can receive more points. Any other segment
              # ends at a restart, so its final run is complete and
              # cannot become an opposing rule break
              final_run_prevents <- last_segment &&
                final_run_prevents_re_establishment(
                  candidate_limits_table,
                  triggering_rule_break_direction =
                    triggering_rule_break_direction
                )

              # Check whether either we re-establish at every shift OR:
              # 1) There is no opposing rule break AND
              # 2) Either:
              #     a) no_regrets is FALSE OR
              #     b) the final run does not prevent re-establishment of limits
              re_establish <- chart$establish_every_shift |
                (!opposite_rule_break &
                  ((chart$no_regrets == TRUE & !final_run_prevents) |
                    chart$no_regrets == FALSE))

              # Record the candidate. Rejected candidates are not retained
              # anywhere else. The table of limits the candidate would have
              # produced is recorded only if keep_candidate_tables is TRUE,
              # because each one is a copy of the whole limits table and there
              # is one per candidate.
              period_end <- min(
                counter + candidate_length - 1L,
                nrow(limits_table)
              )
              chart$history$candidates <- c(
                chart$history$candidates,
                list(list(
                  counter = as.integer(counter),
                  period_rows = counter:period_end,
                  trigger_direction = triggering_rule_break_direction,
                  table = if (chart$keep_candidate_tables) {
                    candidate_limits_table
                  } else {
                    NULL
                  },
                  prevailing = prevailing_limits(
                    limits_table,
                    counter = counter
                  ),
                  opposite_break = opposite_rule_break,
                  final_run_prevents = final_run_prevents,
                  accepted = re_establish
                ))
              )

              if (re_establish) {
                # [7a] If so, re-establish limits at the counter, confirming the
                # candidate limits

                limits_table <- candidate_limits_table

                # and set the counter to the first point after the end of the
                # new calculation period
                next_counter <- counter + candidate_length
                chart <- record_counter_move(chart,
                  from = counter,
                  to = next_counter,
                  reason = "limits re-established"
                )
                counter <- next_counter
              } else if (!opposite_rule_break &
                chart$no_regrets == TRUE &
                final_run_prevents) {
                # [7c] The final run of the candidate calculation period may
                # still become an opposing rule break, so there are
                # insufficient data to establish a stable new process: the
                # candidate limits are rejected, and the algorithm stops.
                chart <- record_stop(chart,
                  counter = counter,
                  reason = "final run of the candidate period not yet complete"
                )

                break
              } else {
                # [7b] If not (i.e. there is an opposing rule break), limits are
                # not re-established, the candidate limits are rejected, and the
                # algorithm proceeds to the next point that could potentially
                # be the start of a new period.

                # Check whether:
                # 1) no further rule breaks have been identified OR
                # 2) counter is part way through a shift rule break with at
                # least [shift_rule_threshold] points of the run following
                if (is.na(shift_break_positions[2]) |
                  all(
                    limits_table$shift[
                      counter:(counter + chart$shift_rule_threshold - 1)
                    ]
                  )) {
                  # If so, advance the counter by 1
                  chart <- record_counter_move(
                    chart,
                    from = counter,
                    to = counter + 1,
                    reason = "candidate rejected"
                  )
                  counter <- counter + 1
                } else {
                  # If not, move counter to the start of the next shift rule
                  # break
                  chart <- record_counter_move(chart,
                    from = counter,
                    to = shift_break_positions[2],
                    reason = "candidate rejected"
                  )
                  counter <- shift_break_positions[2]
                }
              } # end of: [7b] candidate limits rejected
            } # end of: [6a] establish candidate limits
          } # end of [5a], [6] there are rule breaks to consider
        } # end of: [4a] enough points remaining after the counter
      } # end of: algorithm loop

      # the loop can also end by its own condition, having reached the series
      if (is.null(chart$history$stopped)) {
        chart <- record_stop(chart,
          counter = counter,
          reason = "reached the end of the series"
        )
      }
    } else {
      chart <- record_stop(chart, counter = counter, reason = "baseline only")
    } # end of: [3] !baseline_only


    limits_table <- add_rule_breaks_by_period(limits_table,
      chart = chart,
      trend_applies = trend_applies
    )

    limits_table <- add_period_columns(limits_table)

    # Restore missing values in their original positions, and count the
    # history's rows in the whole series
    chart$history <- restate_history_rows(
      history = chart$history,
      positions = rows_before +
        which(observed_rows(chart, data = prepared_data)),
      n_rows = rows_before + nrow(prepared_data)
    )

    chart$result$table <- restore_missing_rows(
      limits_table = limits_table,
      data = prepared_data,
      chart = chart
    )
  } # end of: [2] enough data points to form one period

  return(list(
    chart = chart,
    has_limits = TRUE,
    observed = nrow(observed_data) + stranded_points
  ))
}


#' Analyse one segment of a series over the location chart's periods
#'
#' Used in place of `analyse_segment()` for the dispersion chart of a pair whose
#' `dispersion_chart_establishment` is not "independent". The algorithm is not
#' run: the calculation periods are the periods in `chart$location_periods` that
#' start in the segment, and limits are formed over them. Where
#' `mirrored_period_start_excluded()` is TRUE, the point at the start of each
#' period after the first is excluded from that period's calculation. Nothing is
#' recorded in the history.
#'
#' @param chart The chart being analysed.
#' @param rows The rows of `chart$data` that make up the segment.
#' @param trend_applies Whether the trend rule is applied to the chart.
#'
#' @return A list, as `analyse_segment()` returns it.
#' @noRd
analyse_segment_over_location_periods <- function(chart,
                                                  rows,
                                                  trend_applies) {
  prepared_data <- segment_data(chart, rows = rows)
  stranded_points <- sum(rows %in% gap_restarts(chart)$stranded_points)

  chart$data <- prepared_data
  chart$history <- list()
  chart$result <- list()

  observed_data <- compact_series(chart,
    data = prepared_data,
    na_ends_pattern = chart$na_ends_pattern
  )

  limits_table <- form_limits_over_periods(observed_data,
    periods = segment_location_periods(chart, data = prepared_data),
    chart = chart
  )

  if (!"cl" %in% names(limits_table)) {
    chart$result$table <- add_rule_breaks_without_limits(prepared_data,
      observed = observed_data,
      rows = which(observed_rows(chart, data = prepared_data)),
      chart = chart,
      trend_applies = trend_applies
    )

    return(list(
      chart = chart,
      has_limits = FALSE,
      observed = nrow(observed_data) + stranded_points
    ))
  }

  limits_table <- add_rule_breaks_by_period(limits_table,
    chart = chart,
    trend_applies = trend_applies
  )

  limits_table <- add_period_columns(limits_table)

  # rows before this chart's first calculation period have no period type.
  # add_period_columns() numbers each of them as a period of its own, so their
  # period columns are set to missing
  no_period <- is.na(limits_table$period_type)
  limits_table$limit_change[no_period] <- NA
  limits_table$period_start[no_period] <- NA_integer_
  limits_table$plot_period[no_period] <- NA_character_
  limits_table$cl_change[no_period] <- NA_real_

  chart$result$table <- restore_missing_rows(
    limits_table = limits_table,
    data = prepared_data,
    chart = chart
  )

  return(list(
    chart = chart,
    has_limits = TRUE,
    observed = nrow(observed_data) + stranded_points
  ))
}


#' The location chart's calculation periods that start in one segment
#'
#' @param chart The chart being analysed, holding `location_periods`.
#' @param data The segment's rows of `chart$data`.
#'
#' @return The rows of `chart$location_periods` whose `first_x` lies from the
#'   segment's first `x` to its last.
#' @noRd
segment_location_periods <- function(chart,
                                     data) {
  periods <- chart$location_periods

  if (nrow(data) == 0L) {
    return(periods[0L, , drop = FALSE])
  }

  return(
    periods %>%
      dplyr::filter(first_x >= min(data$x), first_x <= max(data$x))
  )
}
