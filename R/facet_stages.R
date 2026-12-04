#' Plot SPC charts at successive stages of a series
#'
#' `facet_stages()` analyses the same series in stages, each time using more of
#' it, and plots the results side by side - one facet per stage. Each facet is
#' what `autospc()` would have drawn from the data available at that point, so
#' the set of them shows how the chart, and the control limits, developed as the
#' data arrived.
#'
#' @inheritParams autospc
#' @param split_at A vector of positions in the analysed series, which holds
#' one point per subgroup in x order, specifying the stages to display results
#' at. Names specify facet strip labels.
#' @param ... Arguments passed to [autospc::autospc()]
#'
#' @returns With `plot_chart = TRUE` (the default), an `autospc_plot`: one
#' ggplot, faceted by stage, which also carries the analysed chart behind each
#' facet and the parameters it was drawn with.
#'
#' With `plot_chart = FALSE`, a data frame holding every stage, with `stage`
#' saying which each row belongs to.
#'
#' @examples
#' # Show progression of C' chart for count of monthly attendances over time
#' facet_stages(
#'   ed_attendances_monthly,
#'   split_at = c(30L, 60L, 90L),
#'   chart_type = "C'",
#'   x = month_start,
#'   y = att_all,
#'   max_exclusions = 3L,
#'   x_break = "1 year"
#' )
#'
#' @export
facet_stages <- function(data,
                         split_at,
                         plot_chart = TRUE,
                         ...) {
  caller <- parent.frame()

  plot_chart <- match_flag(plot_chart, "plot_chart")

  dots_exprs <- rlang::exprs(...)

  column_exprs <- dots_exprs[
    which(names(dots_exprs) %in% autospc_column_arguments())
  ]

  # x, y, n and s name columns and must not be evaluated. Everything else is a
  # value, and takes its default from autospc() where the caller gave none.
  given <- lapply(
    dots_exprs[which(!names(dots_exprs) %in% autospc_column_arguments())],
    eval,
    envir = caller
  )

  if ("na_ends_run" %in% names(given)) {
    lifecycle::deprecate_warn(
      when = "0.4.0",
      what = "facet_stages(na_ends_run)",
      with = "facet_stages(na_ends_pattern)",
      details = "na_ends_run will be removed in autospc 0.5.0."
    )

    if (!"na_ends_pattern" %in% names(given)) {
      given$na_ends_pattern <- given$na_ends_run
    }
    given$na_ends_run <- NULL
  }

  deprecated_colours <- list(
    r1_col = deprecated_colour(given$r1_col, "r1_col", caller = "facet_stages"),
    r2_col = deprecated_colour(given$r2_col, "r2_col", caller = "facet_stages")
  )
  given$r1_col <- NULL
  given$r2_col <- NULL

  arguments <- autospc_argument_values(given)

  arguments <- validate_argument_values(arguments)

  # `[[` gives NULL for a column that is not in the data, which the checks
  # below report
  arguments <- validate_arguments_against_data(
    arguments,
    x_values = data[[column_name_of(column_exprs, field = "x")]]
  )

  arguments <- validate_algorithm_parameters(arguments)

  arguments <- resolve_shift_rule_threshold(arguments)

  # Assigned as single-element lists so that a NULL sets the element rather
  # than deleting it.
  arguments["dispersion_rules"] <- list(match_dispersion_rules(
    arguments$dispersion_rules,
    rules = arguments$rules
  ))

  arguments["chart_palette"] <- list(palette_with_deprecated_colours(
    arguments$chart_palette,
    r1_col = deprecated_colours$r1_col,
    r2_col = deprecated_colours$r2_col,
    shift_id = arguments$rules$shift_id
  ))

  chart_args <- arguments[autospc_chart_parameters()]
  visualisation_params <- arguments[visualisation_param_names()]

  validate_chart_type(arguments$chart_type)

  for (name in c("dispersion_chart_establishment", "dispersion_rules")) {
    if (name %in% names(given)) {
      warn_pair_argument_ignored(name, arguments$chart_type)
    }
  }

  # facet_stages() draws no pairs, so a pair is faceted as its location chart.
  # Each facet is analysed as the pair where dispersion_chart_establishment is
  # not "independent", because "shared" changes the location chart's periods.
  chart_type <- location_chart_type(arguments$chart_type)
  facet_chart_type <- if (
    arguments$chart_type %in% names(autospc_pair_types()) &&
      !identical(arguments$dispersion_chart_establishment, "independent")) {
    arguments$chart_type
  } else {
    chart_type
  }

  # The whole series and each stage can each raise the same warning while they
  # are built and analysed; it is given once
  once <- warn_once()

  # Rows with no x are dropped before any chart is built, as in autospc(), so
  # that the column checks see only the rows that will be analysed
  x_name <- column_name_of(column_exprs, field = "x")

  check_x_type(data[[x_name]])

  data <- drop_missing_x(data, x_column = x_name)

  # Construct one chart from the whole series. It is not analysed: it is
  # constructed for chart$data, which has the columns renamed to x, y, n, s and
  # r, has been checked against the column requirements for the chart type, and
  # has any counts rounded. Doing this here means each of those happens once per
  # call rather than once per facet. aggregation_na_rm is the only chart
  # parameter passed, because it is the only one that affects chart$data.
  whole_series <- once(autospc_chart(
    chart_type = chart_type,
    data = data,
    x = x_name,
    y = column_name_of(column_exprs, field = "y"),
    n = column_name_of(column_exprs, field = "n"),
    s = column_name_of(column_exprs, field = "s"),
    r = column_name_of(column_exprs, field = "r"),
    aggregation_na_rm = arguments$aggregation_na_rm
  ))

  # The split points count points in the analysed series, so the series is
  # aggregated and put in x order before it is split.
  whole_series <- once(order_series(aggregate_data(whole_series)))

  df_rn <- whole_series$data

  # Resolved once for the call, from the chart of the whole series.
  visualisation_params <- resolve_default_visualisation_params(
    visualisation_params = visualisation_params,
    chart = whole_series
  )

  split_at <- normalise_split_at(
    split_at = split_at,
    n_points = nrow(df_rn)
  )

  data_splits_list <- create_splits_list(
    data = df_rn,
    split_at = split_at
  )

  charts <- once(lapply(
    data_splits_list,
    function(split) {
      # The split came from the chart of the whole series, so its columns are
      # already named x, y, n, s and r.
      facet <- rlang::exec(build_charts,
        chart_type = facet_chart_type,
        data = split,
        x = "x",
        y = "y",
        n = "n",
        s = "s",
        r = "r",
        dispersion_rules = arguments$dispersion_rules,
        !!!chart_args
      )

      return(location_component(analyse_charts(facet)))
    }
  ))

  # The facets take their names from split_at where it has them, and their
  # positions where it does not.
  stage_names <- names(charts)

  if (is.null(stage_names)) {
    stage_names <- as.character(seq_along(charts))
  }

  # A facet is named for its stage rather than for its chart type
  report_analysis(
    charts = charts,
    show_limits = visualisation_params$show_limits,
    verbosity = arguments$verbosity,
    log_file_path = arguments$log_file_path,
    labels = stage_names,
    short_message = stages_short_message
  )

  if (!plot_chart) {
    return(charts_as_table(
      charts = charts,
      faceted = TRUE
    ))
  }

  return(autospc_plot(
    charts = charts,
    visualisation_params = visualisation_params,
    faceted = TRUE
  ))
}


#' The split points a call is run with
#'
#' Sorted, with any value beyond the end of the analysed series taken as its
#' last point, duplicates removed, and the last point added if it is not
#' already there. Facet names are kept.
#'
#' @param split_at The `split_at` the caller gave.
#' @param n_points The number of points in the analysed series.
#'
#' @return An integer vector of positions in the analysed series.
#' @noRd
normalise_split_at <- function(split_at,
                               n_points) {
  beyond <- split_at > n_points

  if (any(beyond)) {
    warning(paste0(
      "split_at values beyond the end of the analysed series (",
      paste(unique(split_at[beyond]), collapse = ", "),
      ") have been taken as its last point, ", n_points, "."
    ))
  }

  split_at <- sort(pmin(split_at, n_points))
  split_at <- split_at[!duplicated(split_at)]

  if (split_at[length(split_at)] != n_points) {
    split_at <- c(split_at, n_points)
  }

  return(split_at)
}


#' The series as it stood at each split point
#'
#' The stages are cumulative rather than a partition: each one is the series
#' from its start up to a split point. A split at 12 of 25 points therefore
#' gives a stage of 12 points and a stage of 25, 37 in all, and not stages of
#' 12 and 13.
#'
#' @param data The analysed series, aggregated and in x order.
#' @param split_at The normalised split points.
#'
#' @return A list of data frames, one per stage.
#' @noRd
create_splits_list <- function(data,
                               split_at) {
  if (is.null(split_at)) {
    data_splits <- list(data)
  } else {
    data_splits <- lapply(
      split_at,
      function(x) {
        dplyr::slice_head(data, n = x)
      }
    )
  }

  return(data_splits)
}


#' The value each autospc() argument takes for one call
#'
#' One element per `autospc()` argument: the value the caller gave it, or the
#' default from `autospc()`'s signature where the caller gave none.
#'
#' `data`, `x`, `y`, `n` and `s` are not among them. `data` is the data itself,
#' and the other four hold column names rather than values. Any deprecated
#' arguments are not among them either: their default is a sentinel rather than
#' a value.
#'
#' @param given A named list of the argument values the caller supplied.
#'
#' @return A named list of values, one per argument.
#' @noRd
autospc_argument_values <- function(given) {
  names_wanted <- setdiff(
    names(formals(autospc)),
    c(
      "data", autospc_column_arguments(),
      autospc_deprecated_arguments()
    )
  )

  values <- lapply(names_wanted, autospc_default)
  names(values) <- names_wanted

  values[names(given)] <- given

  return(values)
}
