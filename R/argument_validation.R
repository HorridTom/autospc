#' Validate chart_type argument
#'
#' Checks that `chart_type` is a single, non-NULL character string corresponding
#' to a supported SPC chart type. Intended for internal use only.
#'
#' @param chart_type Character scalar specifying chart type.
#'
#' @return Invisibly returns TRUE if valid; otherwise errors.
#' @noRd
validate_chart_type <- function(chart_type) {
  allowed_chart_types <- autospc_chart_types()

  # NULL check
  if (is.null(chart_type)) {
    lifecycle::deprecate_stop(
      when = "0.0.0.9008",
      what = I("chart_type  = NULL"),
      details = I(paste(
        "Please explicitly pass the desired chart type.",
        "Available chart types are: ",
        paste(allowed_chart_types, collapse = ", "),
        "."
      ))
    )
  }

  # Length check
  if (length(chart_type) != 1) {
    stop(
      "chart_type must have length one. ",
      "Available chart types are: ",
      paste(allowed_chart_types, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  # Type check (defensive)
  if (!is.character(chart_type)) {
    stop(
      "chart_type must be a character string.",
      call. = FALSE
    )
  }

  # Value check
  if (!chart_type %in% allowed_chart_types) {
    stop(
      sprintf(
        "Invalid chart_type: '%s'. Available chart types are: %s.",
        chart_type,
        paste(allowed_chart_types, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}


#' Warn where x is not a type the axis can be built from
#'
#' Date, POSIXct, numeric and integer are what the scales in `visualisation.R`
#' know how to draw. Anything else is a warning rather than an error, because
#' the analysis itself only needs x to order the rows.
#'
#' Called once per call to `autospc()` or `facet_stages()`, on the series they
#' were given. Checking each chart of an XmR pair, or each facet, would repeat
#' the same warning for the same series.
#'
#' `x` is NULL where the caller named a column the data does not hold. Nothing
#' is checked in that case: the class validator reports the missing column.
#'
#' @param x The column the caller named as x.
#'
#' @return invisible TRUE
#' @noRd
check_x_type <- function(x) {
  if (is.null(x)) {
    return(invisible(TRUE))
  }

  x_class <- class(x)

  if (all(x_class != "Date") &
    all(x_class != c("POSIXct", "POSIXt")) &
    all(x_class != "numeric") &
    all(x_class != "integer")) {
    warning(paste(
      "Please make sure that your x column is a",
      "'Date', 'POSIXct', 'numeric' or 'integer' type."
    ))
  }

  invisible(TRUE)
}


#' Check the algorithm parameters against each other
#'
#' The checks on parameters that are not independent of one another. Where they
#' are inconsistent, the call fails with an error of class
#' `autospc_inconsistent_ssa_parameters_error`.
#'
#' `no_regrets = TRUE` requires `overhanging_reversions = TRUE`.
#'
#' Called once per call to `autospc()` or `facet_stages()`.
#'
#' @param arguments A named list of the argument values for one call.
#' @param call The call the error names. `autospc()` and `facet_stages()` pass
#'   their own, because they are the functions the user calls.
#'
#' @return `arguments`, unchanged.
#' @noRd
validate_algorithm_parameters <- function(arguments,
                                          call = rlang::caller_env()) {
  if (arguments$no_regrets & !arguments$overhanging_reversions) {
    rlang::abort(
      paste(
        "`no_regrets = TRUE` requires `overhanging_reversions = TRUE`,",
        "because no_regrets requires consideration of overhanging",
        "reversions. Set `overhanging_reversions = TRUE`, or leave it at",
        "its default, or set `no_regrets = FALSE`."
      ),
      class = "autospc_inconsistent_ssa_parameters_error",
      call = call
    )
  }

  return(arguments)
}


#' Join values into a list for a message, the last two joined by "and"
#'
#' @param values A character or numeric vector.
#'
#' @return string, such as "3, 4 and 5"; the one value where there is one
#' @noRd
list_with_and <- function(values) {
  if (length(values) < 2L) {
    return(paste(values))
  }

  return(paste(
    paste(utils::head(values, -1L), collapse = ", "),
    utils::tail(values, 1L),
    sep = " and "
  ))
}


#' Warn that an argument for the dispersion chart has no effect on a chart type
#'
#' Called by `autospc()` and `facet_stages()` when the caller set
#' `dispersion_chart_establishment` or `dispersion_rules`. Warns where
#' `chart_type` is not a pair, because only the dispersion chart of a pair
#' reads them. The warning's class is `autospc_<argument>_ignored_warning`.
#'
#' @param argument The argument's name.
#' @param chart_type The chart type the caller gave, already accepted by
#'   `validate_chart_type()`.
#'
#' @return NULL, invisibly.
#' @noRd
warn_pair_argument_ignored <- function(argument,
                                       chart_type) {
  if (!chart_type %in% names(autospc_pair_types())) {
    rlang::warn(
      paste0(
        "`", argument, "` applies only to the pairs ",
        list_with_and(paste0("\"", names(autospc_pair_types()), "\"")),
        ", so it is ignored for chart_type = \"", chart_type, "\"."
      ),
      class = paste0("autospc_", argument, "_ignored_warning")
    )
  }

  return(invisible(NULL))
}


#' Check the rule set given for the dispersion chart of a pair
#'
#' A name or a rule set, as `match_rule_set()` accepts, whose rules other than
#' rule 1 and its own shift rule can sit beside `rules` in one legend: none
#' has the id of the shift rule in `rules`, or the id of a different rule in
#' `rules`. Two rules are the same where their descriptions are.
#'
#' @param value The value given for `dispersion_rules`.
#' @param rules The location chart's `autospc_rule_set`.
#'
#' @return `NULL`, or an `autospc_rule_set`; otherwise an error.
#' @noRd
match_dispersion_rules <- function(value,
                                   rules,
                                   call = rlang::caller_env()) {
  value <- match_rule_set(value, "dispersion_rules", call = call)

  if (is.null(value)) {
    return(value)
  }

  given <- rule_set_table(value)
  given <- given[!given$id %in% c(1L, value$shift_id), ]

  location <- rule_set_table(rules)

  for (row in seq_len(nrow(given))) {
    id <- given$id[[row]]
    match <- location[location$id == id, ]

    if (id == rules$shift_id) {
      rlang::abort(
        sprintf(
          paste(
            "Rule %d of `dispersion_rules` (%s) has the id of the shift rule",
            "in `rules`. The two charts of a pair share their colours and",
            "legend, so a rule must have the same id in both sets."
          ),
          id,
          given$label[[row]]
        ),
        call = call
      )
    }

    if (nrow(match) == 1L && match$description != given$description[[row]]) {
      rlang::abort(
        sprintf(
          paste(
            "Rule %d of `dispersion_rules` (%s) has the id of a different",
            "rule in `rules` (%s). The two charts of a pair share their",
            "colours and legend, so a rule must have the same id in both sets."
          ),
          id,
          given$label[[row]],
          match$label
        ),
        call = call
      )
    }
  }

  return(value)
}


#' Stop unless a column is present in the data
#'
#' The error text is passed in as `message` so that each class can give the
#' wording for the columns it requires.
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_column <- function(data,
                           column,
                           message) {
  if (!column %in% colnames(data)) {
    stop(message, call. = FALSE)
  }

  invisible(TRUE)
}


#' Stop unless a column has one of the given types
#'
#' `types` are the values `typeof()` returns, so a count column is "integer" or
#' "double" and a column of individual binary observations is "logical".
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_column_type <- function(data,
                                column,
                                types,
                                message) {
  if (!typeof(data[[column]]) %in% types) {
    stop(message, call. = FALSE)
  }

  invisible(TRUE)
}


#' Stop unless every value in a column appears once
#'
#' The error text is passed in as `message` so that each class can say why it
#' requires the column to be unique. The values that appear more than once are
#' named after it, up to five of them, so that the caller can find them.
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_unique <- function(data,
                           column,
                           message) {
  repeated <- unique(data[[column]][duplicated(data[[column]])])

  if (length(repeated) == 0L) {
    return(invisible(TRUE))
  }

  shown <- utils::head(repeated, 5L)
  listed <- paste(shown, collapse = ", ")

  if (length(repeated) > length(shown)) {
    listed <- paste0(
      listed, ", and ",
      length(repeated) - length(shown), " more"
    )
  }

  stop(
    paste0(message, " Repeated ", column, ": ", listed, "."),
    call. = FALSE
  )
}


#' Name the rows a check objected to, up to five of them
#'
#' @param data The data the check looked at.
#' @param rows The positions of the rows it objected to.
#' @param columns The columns whose values to show for each row.
#'
#' @return A character scalar, ready to follow a sentence.
#' @noRd
offending_rows <- function(data,
                           rows,
                           columns) {
  shown <- utils::head(rows, 5L)

  described <- vapply(shown, function(row) {
    values <- vapply(columns, function(column) {
      return(paste0(column, " = ", data[[column]][[row]]))
    }, character(1))

    return(paste0("row ", row, " (", paste(values, collapse = ", "), ")"))
  }, character(1))

  listed <- paste(described, collapse = ", ")

  if (length(rows) > length(shown)) {
    listed <- paste0(
      listed, ", and ",
      length(rows) - length(shown), " more"
    )
  }

  return(paste0(listed, "."))
}


#' Stop unless every count lies between zero and its denominator
#'
#' The error text is passed in as `message` so that each class can name itself.
#' The rows outside the range are named after it, up to five of them, so that
#' the caller can find them. A row whose `y` or `n` is NA is not checked, and
#' data with no `n` column holds individual binary observations, for which the
#' range cannot be exceeded.
#'
#' A denominator of zero is a subgroup that had no opportunities, which the
#' analysis gives no value of its own. Its numerator has to be zero: some
#' events in no opportunities is a contradiction rather than a quiet subgroup.
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_counts_within_denominator <- function(data,
                                              message) {
  if (!"n" %in% colnames(data)) {
    return(invisible(TRUE))
  }

  comparable <- !is.na(data$y) & !is.na(data$n)

  outside <- which(comparable & (data$y < 0 | data$y > data$n))

  if (length(outside) == 0L) {
    return(invisible(TRUE))
  }

  stop(
    paste0(
      message, " Outside it: ",
      offending_rows(data = data, rows = outside, columns = c("y", "n"))
    ),
    call. = FALSE
  )
}


#' Stop unless every denominator is zero or more
#'
#' A denominator of zero is left to the analysis, which gives such a row no
#' value of its own. A negative one has no meaning and gives the row a negative
#' percentage and a NaN control limit, so it is refused here.
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_denominator_not_negative <- function(data,
                                             message) {
  if (!"n" %in% colnames(data)) {
    return(invisible(TRUE))
  }

  negative <- which(!is.na(data$n) & data$n < 0)

  if (length(negative) == 0L) {
    return(invisible(TRUE))
  }

  stop(
    paste0(
      message, " Negative: ",
      offending_rows(data = data, rows = negative, columns = "n")
    ),
    call. = FALSE
  )
}


#' Stop unless every count is zero or more
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_count_not_negative <- function(data,
                                       message) {
  negative <- which(!is.na(data$y) & data$y < 0)

  if (length(negative) == 0L) {
    return(invisible(TRUE))
  }

  stop(
    paste0(
      message, " Negative: ",
      offending_rows(data = data, rows = negative, columns = "y")
    ),
    call. = FALSE
  )
}


#' Stop unless every count over a denominator of zero is zero
#'
#' A row with a denominator of zero has no opportunity for an event, so its
#' only possible count is zero, which gives it no value of its own. A positive
#' count there has no finite rate, so it is refused.
#'
#' @return invisible TRUE, or an error with `message` as its text
#' @noRd
require_no_count_without_denominator <- function(data,
                                                 message) {
  without <- which(
    !is.na(data$y) & !is.na(data$n) & data$n == 0 & data$y > 0
  )

  if (length(without) == 0L) {
    return(invisible(TRUE))
  }

  stop(
    paste0(
      message, " Not 0: ",
      offending_rows(data = data, rows = without, columns = c("y", "n"))
    ),
    call. = FALSE
  )
}


is_whole_number <- function(x,
                            tol = .Machine$double.eps^0.5) {
  return(abs(x - round(x)) < tol)
}


#' Round a count column, with a warning, if any value is not a whole number
#'
#' A column whose values are all whole numbers is returned unchanged, whether it
#' is of type integer or double, and no warning is given.
#'
#' @return `data`, with `column` rounded if it needed rounding
#' @noRd
round_count_column <- function(data,
                               column,
                               message) {
  values <- data[[column]]

  if (typeof(values) != "double" ||
    !any(!is_whole_number(values), na.rm = TRUE)) {
    return(data)
  }

  data[[column]] <- round(values)

  warning(message, call. = FALSE)

  return(data)
}


#' Describe a value in an error message
#'
#' @return A character scalar.
#' @noRd
describe_value <- function(value) {
  return(paste(deparse(value), collapse = " "))
}


#' Match one argument against the values it accepts
#'
#' The accepted values are the argument's default in `autospc()`, written there
#' as a vector. An argument the caller did not give arrives as that whole
#' vector, and `rlang::arg_match0()` takes the first of them.
#'
#' @return The matched value, or an error naming the argument.
#' @noRd
match_choice <- function(value,
                         name,
                         call = rlang::caller_env()) {
  return(rlang::arg_match0(
    value,
    values = autospc_default(name),
    arg_nm = name,
    error_call = call
  ))
}


#' Check that one argument is TRUE or FALSE
#'
#' 1 and 0 are accepted, as they are anywhere R expects a condition. NA is not,
#' being neither TRUE nor FALSE.
#'
#' @return TRUE or FALSE, or an error naming the argument.
#' @noRd
match_flag <- function(value,
                       name,
                       call = rlang::caller_env()) {
  is_flag <- length(value) == 1L &&
    !is.na(value) &&
    (is.logical(value) ||
      (is.numeric(value) && value %in% c(0, 1)))

  if (!is_flag) {
    rlang::abort(
      sprintf(
        "`%s` must be TRUE or FALSE, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(as.logical(value))
}


#' Bring one argument into the range it is documented to take
#'
#' A value outside the range is taken as the nearest end of it, and a value
#' between two whole numbers as the ceiling.
#'
#' @return An integer in `range`, or an error naming the argument.
#' @noRd
match_range <- function(value,
                        name,
                        range,
                        call = rlang::caller_env()) {
  if (!is.numeric(value) || length(value) != 1L || is.na(value)) {
    rlang::abort(
      sprintf(
        "`%s` must be a number from %d to %d, not %s.",
        name,
        range[1],
        range[2],
        describe_value(value)
      ),
      call = call
    )
  }

  return(as.integer(min(max(ceiling(value), range[1]), range[2])))
}


#' Check that one numeric argument is of the kind it accepts
#'
#' The kinds are listed in `autospc_numeric_arguments()`. Inf is a number but
#' not a finite one, and is accepted only where the kind says so.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_number <- function(value,
                         name,
                         kind,
                         call = rlang::caller_env()) {
  accepts <- switch(kind,
    count = "a whole number of one or more",
    count_from_zero = "a whole number of zero or more",
    loops = "a whole number of zero or more, or Inf",
    count_or_inf = "a whole number of one or more, or Inf",
    non_negative = "a number of zero or more",
    positive = "a number above zero",
    number = "a number"
  )

  is_kind <- is.numeric(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    switch(kind,
      count = is.finite(value) && is_whole_number(value) && value >= 1,
      count_from_zero = is.finite(value) &&
        is_whole_number(value) &&
        value >= 0,
      loops = identical(value, Inf) ||
        (is.finite(value) && is_whole_number(value) && value >= 0),
      count_or_inf = identical(value, Inf) ||
        (is.finite(value) && is_whole_number(value) && value >= 1),
      non_negative = is.finite(value) && value >= 0,
      positive = is.finite(value) && value > 0,
      number = is.finite(value)
    )

  if (!is_kind) {
    rlang::abort(
      sprintf(
        "`%s` must be %s, not %s.",
        name,
        accepts,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that one argument is a single point on the horizontal axis
#'
#' The types the axis holds are not listed here. It holds dates and times as
#' well as numbers, and is not meant to be limited to the types it holds today,
#' so what cannot be a point on it is named instead of what can. Text is
#' excluded because a string reaches `seq()` in `format_x_axis()` and fails
#' there.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_value <- function(value,
                             name,
                             call = rlang::caller_env()) {
  is_value <- length(value) == 1L &&
    !is.list(value) &&
    !is.character(value) &&
    !is.factor(value) &&
    !is.na(value)

  if (!is_value) {
    rlang::abort(
      sprintf(
        "`%s` must be a single value on the horizontal axis, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that an argument gives a valid spacing between horizontal axis breaks
#'
#' The spacing is a single value on the horizontal axis, or text naming a
#' calendar interval, such as "month" or "3 months". The text is passed as the
#' `by` argument of `seq()`, which accepts it for dates and date-times and keeps
#' the breaks on the same day of each month or year, where a number of days
#' would not. Only the intervals that `seq()` accepts for both dates and
#' date-times are allowed. Whether the axis holds dates or date-times is not
#' known here, so text given for a numeric axis is refused in
#' `format_x_axis()`.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_step <- function(value,
                            name,
                            call = rlang::caller_env()) {
  if (!is.character(value)) {
    return(match_axis_value(value, name, call = call))
  }

  is_interval <- length(value) == 1L &&
    grepl("^([1-9][0-9]* )?(day|week|month|quarter|year)s?$", value)

  if (!is_interval) {
    rlang::abort(
      sprintf(
        paste(
          "`%s` must be a single value on the horizontal axis, or text",
          "naming an interval such as \"month\" or \"3 months\", not %s."
        ),
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that one argument is a range on the vertical axis
#'
#' A single number is the upper end, which is what override_y_lim accepted
#' before it took two. Two numbers are the lower and upper ends, and NA in
#' either position leaves that end to `y_axis_range()`.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_range <- function(value,
                             name,
                             call = rlang::caller_env()) {
  is_range <- is.numeric(value) &&
    length(value) %in% c(1L, 2L) &&
    all(is.na(value) | is.finite(value)) &&
    !all(is.na(value)) &&
    (length(value) == 1L || isTRUE(value[[1L]] < value[[2L]]) ||
      any(is.na(value)))

  if (!is_range) {
    rlang::abort(
      sprintf(
        paste(
          "`%s` must be a number giving the upper end of the vertical",
          "axis, or two numbers giving its lower and upper ends, with NA",
          "for an end to leave as it is, not %s."
        ),
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Stop unless every drawn point of the series is inside the vertical axis
#'
#' A point outside the axis is not drawn, and a point that is not drawn cannot
#' be read. Control limits and centre line annotations are not checked, because
#' the axis zooms rather than clips and so leaves them outside the panel rather
#' than dropping them.
#'
#' @param series The values the chart plots.
#' @param low The lower end of the vertical axis.
#' @param high The upper end of the vertical axis.
#' @param name The argument the range came from.
#'
#' @return `NULL`, or an error naming the argument.
#' @noRd
require_series_within_axis <- function(series,
                                       low,
                                       high,
                                       name,
                                       call = rlang::caller_env()) {
  drawn <- series[!is.na(series)]

  outside <- drawn < low | drawn > high

  if (!any(outside)) {
    return(invisible(NULL))
  }

  rlang::abort(
    sprintf(
      paste(
        "`%s` of %s to %s leaves %d of %d data points outside the",
        "vertical axis, where they would not be drawn. The series runs",
        "from %s to %s."
      ),
      name,
      format(low),
      format(high),
      sum(outside),
      length(drawn),
      format(round(min(drawn), 2L)),
      format(round(max(drawn), 2L))
    ),
    call = call
  )
}


#' Whether an argument was left at a NULL default
#'
#' An argument `autospc()` declares as NULL accepts NULL, so there is nothing
#' to check.
#'
#' @return TRUE or FALSE
#' @noRd
left_at_null <- function(value,
                         name) {
  return(is.null(value) && is.null(autospc_default(name)))
}


#' Check that a value is a rule set, the name of one, or NULL
#'
#' @return `NULL`, or an `autospc_rule_set`: `value`, or the named set it
#'   names. Otherwise an error naming the argument.
#' @noRd
match_rule_set <- function(value,
                           name,
                           call = rlang::caller_env()) {
  if (is.null(value) || inherits(value, "autospc_rule_set")) {
    return(value)
  }

  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    return(named_rule_set(value, call = call))
  }

  rlang::abort(
    sprintf(
      paste(
        "`%s` must be NULL, the name of a rule set, or a rule set made by",
        "`rule_set()`, not %s."
      ),
      name,
      describe_value(value)
    ),
    call = call
  )
}


#' Resolve the rule set and the shift rule threshold of one call
#'
#' `rules` and `shift_rule_threshold` become what `rules_with_shift_length()`
#' gives. Where both a rule set and a `shift_rule_threshold` other than its
#' shift length are given, warns that the algorithm and the highlighted shifts
#' use a different length from the rule set's source.
#'
#' @param arguments A named list of the validated argument values for one call,
#'   with `rules` `NULL` or an `autospc_rule_set`.
#'
#' @return `arguments`, with `rules` an `autospc_rule_set` and
#'   `shift_rule_threshold` a number.
#' @noRd
resolve_shift_rule_threshold <- function(arguments) {
  rules <- arguments$rules
  threshold <- arguments$shift_rule_threshold

  if (!is.null(rules) && !is.null(threshold) &&
    threshold != rules$shift_length) {
    set_name <- if (is.null(rules$label)) {
      "the rule set"
    } else {
      paste0("the rule set (", rules$label, ")")
    }

    rlang::warn(
      sprintf(
        paste(
          "`shift_rule_threshold` is %s, and the shift rule of %s is a run",
          "of %s. The algorithm and the highlighted shifts use %s."
        ),
        threshold,
        set_name,
        rules$shift_length,
        threshold
      ),
      class = "autospc_shift_rule_mismatch_warning"
    )
  }

  resolved <- rules_with_shift_length(
    rules = rules,
    shift_rule_threshold = threshold
  )
  arguments$rules <- resolved$rules
  arguments$shift_rule_threshold <- resolved$shift_rule_threshold

  return(arguments)
}


#' Check that a value is a single string
#'
#' @return `value`, unchanged, or an error naming the argument.
#' @noRd
match_string <- function(value,
                         name,
                         call = rlang::caller_env()) {
  is_string <- is.character(value) &&
    length(value) == 1L &&
    !is.na(value)

  if (!is_string) {
    rlang::abort(
      sprintf(
        "`%s` must be a single string, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check the colours given for the points
#'
#' A character vector of colours, each named `rule<id>` for a rule's id, or
#' `excluded` for the outline of an excluded point, with no name repeated.
#'
#' @return `value`, unchanged, or an error naming the argument.
#' @noRd
match_chart_palette <- function(value,
                                name,
                                call = rlang::caller_env()) {
  if (is.null(value)) {
    return(value)
  }

  if (!is.character(value) || length(value) == 0L) {
    rlang::abort(
      sprintf(
        "`%s` must be a named character vector of colours, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  keys <- names(value)

  if (is.null(keys) || !all(grepl("^(rule[1-9][0-9]*|excluded)$", keys))) {
    rlang::abort(
      sprintf(
        paste(
          "Each colour in `%s` must be named `rule` followed by a rule's id",
          "(for example `rule1`), or `excluded`."
        ),
        name
      ),
      call = call
    )
  }

  if (anyDuplicated(keys) > 0L) {
    rlang::abort(
      sprintf(
        "`%s` names %s more than once.",
        name,
        paste0("`", unique(keys[duplicated(keys)]), "`", collapse = ", ")
      ),
      call = call
    )
  }

  for (key in keys) {
    match_colour(
      unname(value[[key]]),
      sprintf("%s[\"%s\"]", name, key),
      call = call
    )
  }

  return(value)
}


#' Check that a value is a colour
#'
#' Whatever `grDevices::col2rgb()` accepts: a name R knows, a hexadecimal
#' string, or a number indexing the palette.
#'
#' @return `value`, unchanged, or an error naming the argument.
#' @noRd
match_colour <- function(value,
                         name,
                         call = rlang::caller_env()) {
  is_colour <- length(value) == 1L &&
    !is.na(value) &&
    !inherits(
      tryCatch(grDevices::col2rgb(value), error = function(e) e),
      "error"
    )

  if (!is_colour) {
    rlang::abort(
      sprintf(
        "`%s` must be a colour, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check the floating median's style, and fill in the elements not given
#'
#' A list with any of the elements of the default in `autospc()`: `colour`,
#' `linetype` and `linewidth`. Each element given is checked, and those not
#' given take their default values.
#'
#' @return The style with every element, in the order of the default, or an
#'   error naming the argument or the element.
#' @noRd
match_floating_median_style <- function(value,
                                        name,
                                        call = rlang::caller_env()) {
  default <- autospc_default(name)

  element_names <- names(value)

  is_named_list <- is.list(value) &&
    (length(value) == 0L ||
      (!is.null(element_names) &&
        all(nzchar(element_names)) &&
        !anyDuplicated(element_names)))

  if (!is_named_list) {
    rlang::abort(
      sprintf(
        "`%s` must be a list with named elements, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  unknown <- setdiff(element_names, names(default))

  if (length(unknown) > 0L) {
    rlang::abort(
      sprintf(
        "`%s` has %s autospc does not use: %s. Its elements are %s.",
        name,
        if (length(unknown) == 1L) "an element" else "elements",
        paste0("`", unknown, "`", collapse = ", "),
        paste0("`", names(default), "`", collapse = ", ")
      ),
      call = call
    )
  }

  style <- c(value, default[setdiff(names(default), element_names)])
  style <- style[names(default)]

  style$colour <- match_colour(
    style$colour,
    paste0(name, "$colour"),
    call = call
  )

  style$linetype <- match_linetype(
    style$linetype,
    paste0(name, "$linetype"),
    call = call
  )

  style$linewidth <- match_number(
    style$linewidth,
    paste0(name, "$linewidth"),
    kind = "positive",
    call = call
  )

  return(style)
}


#' Check that a value is a single line type
#'
#' A whole number from zero, one of the names grid gives line types, or a
#' string of two, four, six or eight hexadecimal digits from 1 to F, giving
#' the lengths of the dashes and gaps in turn.
#'
#' @return `value`, unchanged, or an error naming the argument.
#' @noRd
match_linetype <- function(value,
                           name,
                           call = rlang::caller_env()) {
  line_type_names <- c(
    "blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash"
  )

  is_linetype <- length(value) == 1L &&
    !is.na(value) &&
    (
      (is.numeric(value) &&
        is.finite(value) &&
        is_whole_number(value) &&
        value >= 0) ||
        (is.character(value) &&
          (value %in% line_type_names ||
            grepl("^([1-9A-Fa-f]{2}){1,4}$", value)))
    )

  if (!is_linetype) {
    rlang::abort(
      sprintf(
        "`%s` must be a line type, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that one argument is a range of the horizontal axis
#'
#' Two values of whatever type the horizontal axis holds, either of which may
#' be NA, the first before the second where both are given. Whether they are of
#' the type the data's axis holds is checked against the data, by
#' `check_display_window_against_data()`.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_window <- function(value,
                              name,
                              call = rlang::caller_env()) {
  is_window <- is_axis_pair(value) &&
    (anyNA(value) || isTRUE(value[[1L]] < value[[2L]]))

  if (!is_window) {
    rlang::abort(
      sprintf(
        paste(
          "`%s` must be two values on the horizontal axis, the start and end",
          "of the range to show, the start first, with NA for an end to",
          "leave where the chart puts it, not %s."
        ),
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that one argument is one or more values on the horizontal axis
#'
#' Values of whatever type the horizontal axis holds, none of them NA. Whether
#' they are of the type the data's axis holds is checked against the data, by
#' `validate_arguments_against_data()`.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_values <- function(value,
                              name,
                              call = rlang::caller_env()) {
  is_values <- length(value) >= 1L &&
    !is.list(value) &&
    !is.character(value) &&
    !is.factor(value) &&
    !anyNA(value)

  if (!is_values) {
    rlang::abort(
      sprintf(
        paste(
          "`%s` must be one or more values on the horizontal axis, with",
          "none missing, not %s."
        ),
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check that one argument is one or more ranges of the horizontal axis
#'
#' A range is two values of whatever type the horizontal axis holds, either of
#' which may be NA, the first no later than the second where both are given.
#' The argument is one range, or a list of them. Whether they are of the type
#' the data's axis holds is checked against the data, by
#' `validate_arguments_against_data()`.
#'
#' @return `value`, or an error naming the argument.
#' @noRd
match_axis_ranges <- function(value,
                              name,
                              call = rlang::caller_env()) {
  ranges <- if (is.list(value)) value else list(value)

  is_range <- function(range) {
    return(is_axis_pair(range) &&
      (anyNA(range) || isTRUE(range[[1L]] <= range[[2L]])))
  }

  is_ranges <- length(ranges) >= 1L &&
    all(vapply(ranges, is_range, logical(1L)))

  if (!is_ranges) {
    rlang::abort(
      sprintf(
        paste(
          "`%s` must be a range of the horizontal axis, two values with the",
          "start first and NA for an open end, or a list of such ranges,",
          "not %s."
        ),
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Whether a value has the shape of two values on the horizontal axis
#'
#' Two values that are not text, a factor or a list. Their order is for the
#' caller to check.
#'
#' @return TRUE or FALSE
#' @noRd
is_axis_pair <- function(value) {
  return(length(value) == 2L &&
    !is.list(value) &&
    !is.character(value) &&
    !is.factor(value))
}


#' Check that a value is a date format
#'
#' A single string holding at least one `%` code. A string with none formats
#' every date as itself, so every label on the axis would read the same.
#'
#' @return `value`, unchanged, or an error naming the argument.
#' @noRd
match_date_format <- function(value,
                              name,
                              call = rlang::caller_env()) {
  value <- match_string(value, name, call = call)

  if (!grepl("%", value, fixed = TRUE)) {
    rlang::abort(
      sprintf(
        "`%s` must hold at least one %% code, as \"%%Y-%%m-%%d\" does, not %s.",
        name,
        describe_value(value)
      ),
      call = call
    )
  }

  return(value)
}


#' Check the arguments whose valid values depend on the data
#'
#' The checks that cannot be made from an argument's value alone. Called once
#' per call to `autospc()` or `facet_stages()`, next to
#' `validate_argument_values()`, which holds the checks that can.
#'
#' Where the data holds no `x` at all - because the caller named a column that
#' is not there, or because every value is missing - there is nothing to compare
#' against and no check is made. The column itself is reported by the code that
#' looks for it.
#'
#' @param arguments A named list of the argument values for one call.
#' @param x_values The `x` column of the data.
#' @param call The environment the error is reported against.
#'
#' @return `arguments`, unchanged.
#' @noRd
validate_arguments_against_data <- function(arguments,
                                            x_values,
                                            call = rlang::caller_env()) {
  extend_limits_to <- arguments$extend_limits_to

  observed_x <- x_values[!is.na(x_values)]

  if (length(observed_x) == 0L) {
    return(arguments)
  }

  if (!is.null(extend_limits_to) && extend_limits_to <= max(observed_x)) {
    rlang::abort(
      "`extend_limits_to` must be a point beyond the end of the data.",
      call = call
    )
  }

  check_display_window_against_data(
    window = arguments$display_window,
    observed_x = observed_x,
    call = call
  )

  if (!is.null(arguments$force_restart_at)) {
    check_axis_type(
      value = arguments$force_restart_at,
      name = "force_restart_at",
      observed_x = observed_x,
      call = call
    )
  }

  ranges <- arguments$prevent_establishment_in

  if (!is.null(ranges) && !is.list(ranges)) {
    ranges <- list(ranges)
  }

  # a range with both ends open covers the whole axis whatever its type
  for (range in ranges) {
    if (!all(is.na(range))) {
      check_axis_type(
        value = range,
        name = "prevent_establishment_in",
        observed_x = observed_x,
        call = call
      )
    }
  }

  return(arguments)
}


#' Stop unless `display_window` suits the horizontal axis the data has
#'
#' The window must hold the same type as `x` - dates for dates, date-times for
#' date-times, numbers for numbers - and must overlap the data, taking an end
#' given as NA to be that end of the data.
#'
#' @param window The `display_window` given, or NULL.
#' @param observed_x The values of `x` that are not NA.
#'
#' @return `NULL`, or an error naming the argument.
#' @noRd
check_display_window_against_data <- function(window,
                                              observed_x,
                                              call = rlang::caller_env()) {
  if (is.null(window) || all(is.na(window))) {
    return(invisible(NULL))
  }

  check_axis_type(
    value = window,
    name = "display_window",
    observed_x = observed_x,
    call = call
  )

  start <- if (is.na(window[[1L]])) min(observed_x) else window[[1L]]
  end <- if (is.na(window[[2L]])) max(observed_x) else window[[2L]]

  if (start > max(observed_x) || end < min(observed_x)) {
    rlang::abort(
      sprintf(
        "`display_window` must overlap the data, which runs from %s to %s.",
        format(min(observed_x)),
        format(max(observed_x))
      ),
      call = call
    )
  }

  return(invisible(NULL))
}


#' Stop unless an argument holds the same type as the horizontal axis
#'
#' Dates for dates, date-times for date-times, numbers for numbers.
#'
#' @param value The argument's value.
#' @param name The argument's name.
#' @param observed_x The values of `x` that are not NA.
#'
#' @return `NULL`, or an error naming the argument.
#' @noRd
check_axis_type <- function(value,
                            name,
                            observed_x,
                            call = rlang::caller_env()) {
  same_type <- inherits(value, "Date") == inherits(observed_x, "Date") &&
    inherits(value, "POSIXct") == inherits(observed_x, "POSIXct") &&
    (is.numeric(value) || inherits(value, c("Date", "POSIXct")))

  if (!same_type) {
    rlang::abort(
      sprintf(
        "`%s` must be of the same type as `x`, which is %s, not %s.",
        name,
        class(observed_x)[[1L]],
        class(value)[[1L]]
      ),
      call = call
    )
  }

  return(invisible(NULL))
}


#' Check the arguments that accept a fixed set of values
#'
#' Called once per call to `autospc()` or `facet_stages()`, before
#' `validate_algorithm_parameters()`, so that a value that is not one of those
#' allowed is reported as such rather than failing the consistency check.
#'
#' @param arguments A named list of the argument values for one call.
#'
#' @return `arguments`, with each checked value as it was matched.
#' @noRd
validate_argument_values <- function(arguments,
                                     call = rlang::caller_env()) {
  arguments$floating_median <- match_choice(
    arguments$floating_median,
    "floating_median",
    call = call
  )

  arguments$floating_median_labels <- match_choice(
    arguments$floating_median_labels,
    "floating_median_labels",
    call = call
  )

  arguments$dispersion_chart_establishment <- match_choice(
    arguments$dispersion_chart_establishment,
    "dispersion_chart_establishment",
    call = call
  )

  arguments$rules <- match_rule_set(arguments$rules, "rules", call = call)

  for (name in autospc_flag_arguments()) {
    arguments[[name]] <- match_flag(arguments[[name]], name, call = call)
  }

  arguments$verbosity <- match_range(
    arguments$verbosity,
    "verbosity",
    range = c(0L, 2L),
    call = call
  )

  kinds <- autospc_numeric_arguments()

  for (name in names(kinds)) {
    value <- arguments[[name]]

    if (left_at_null(value, name)) {
      next
    }

    arguments[[name]] <- switch(kinds[[name]],
      axis_value = match_axis_value(value, name, call = call),
      axis_step = match_axis_step(value, name, call = call),
      axis_range = match_axis_range(value, name, call = call),
      axis_window = match_axis_window(value, name, call = call),
      axis_values = match_axis_values(value, name, call = call),
      axis_ranges = match_axis_ranges(value, name, call = call),
      match_number(value, name, kinds[[name]], call = call)
    )
  }

  for (name in autospc_string_arguments()) {
    if (left_at_null(arguments[[name]], name)) {
      next
    }

    arguments[[name]] <- match_string(arguments[[name]], name, call = call)
  }

  # Assigned as a single-element list so that a NULL sets the element rather
  # than deleting it.
  arguments["chart_palette"] <- list(match_chart_palette(
    arguments$chart_palette,
    "chart_palette",
    call = call
  ))

  arguments$floating_median_style <- match_floating_median_style(
    arguments$floating_median_style,
    "floating_median_style",
    call = call
  )

  arguments$x_date_format <- match_date_format(
    arguments$x_date_format,
    "x_date_format",
    call = call
  )

  return(arguments)
}
