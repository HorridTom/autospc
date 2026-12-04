#' Plot SPC charts, re-establishing control limits automatically
#'
#' `autospc()` creates a statistical process control chart from a
#' data frame. Control limits are re-established according to specified rules,
#' by default the Stable Shift Algorithm.
#'
#' @param data A data frame. For column requirements by chart type, see
#' \code{vignette("data-requirements", package = "autospc")}.
#' @param x Name of column (passed using tidyselect semantics) to use as
#' subgroups on the horizontal axis of the chart. Rows with NA in this column
#' are excluded, with a warning; see the Options section of
#' \code{\link{autospc-package}} to turn the warning off.
#' @param y Name of column (passed using tidyselect semantics) to use as:
#' \itemize{
#'  \item the variable to be plotted for XMR charts,
#'  \item the measurement for XbarS and XbarR charts or, where `n` and `s` (or
#'  `n` and `r`) are given, the mean of the measurements each row summarises,
#'  \item count (plotted on the vertical axis) for C and C' charts,
#'  \item numerator of the proportion (plotted on the vertical axis) for P and
#'  P' charts,
#'  \item count of events for U and U' charts, which plot the rate `y / n`.
#'  }
#'  See \code{vignette("data-requirements", package = "autospc")} for more
#'  details.
#' @param n Name of column (passed using tidyselect semantics) to use as
#' denominator for P and P' charts, as the area of opportunity each count was
#' made over for U and U' charts, and for XbarS and XbarR charts as the number
#' of measurements each row summarises. For U and U' charts `n` need not be a
#' whole number, and its unit sets the unit of the rate: for infections per
#' 1,000 central line days, `n` is the number of central line days divided by
#' 1,000.
#' \cr
#' See \code{vignette("data-requirements", package = "autospc")} for more
#' details.
#' @param s Name of column (passed using tidyselect semantics) holding the
#' sample standard deviation of the measurements each row summarises, for XbarS
#' charts. Rows that share an `x` are combined into one subgroup.
#' \cr
#' See \code{vignette("data-requirements", package = "autospc")} for more
#' details.
#' @param r Name of column (passed using tidyselect semantics) holding the
#' range of the measurements each row summarises, the largest minus the
#' smallest, for XbarR charts. Data given this way must have one row per
#' subgroup, and every subgroup must be the same size.
#' \cr
#' See \code{vignette("data-requirements", package = "autospc")} for more
#' details.
#' @param aggregation_na_rm Boolean controlling what happens to an observation
#' with no value when aggregating into subgroups. FALSE, the default, makes the
#' whole subgroup missing. TRUE discards the observation and forms the subgroup
#' from the rest. A row is discarded when either its `y` or its `n` (for chart
#' types that require it) has no value, so that a subgroup's numerator and
#' denominator always count the same observations. Where every observation in a
#' subgroup is discarded the subgroup itself is missing. Has no effect on data
#' that is already one row per subgroup, or on X and MR charts.
#' @param chart_type The type of chart you wish to plot. Must must have length
#' one. Available options are: "XMR", "X", "MR", "XbarS", "Xbar", "S",
#' "XbarR", "Xbar(R)", "R", "C", "C'", "P", "P'", "U", "U'". "Xbar" is the Xbar
#' chart with limits from the subgroup standard deviations, as in "XbarS", and
#' "Xbar(R)" the one with limits from the subgroup ranges, as in "XbarR".
#'
#' ## Algorithm Parameters
#' Parameters that control behaviour of the algorithm used to re-establish
#' control limits.
#' @param period_min The minimum number of points (subgroups) per period,
#' i.e. the minimum number of points required to form control limits.
#' @param baseline_length Integer, the number of points used to form the first
#' calculation period. Defaults to period_min. Where the series has fewer points
#' than this, all of them are used. period_min remains the minimum number of
#' points needed to form limits. A value given as a decimal is truncated to a
#' whole number.
#' @param shift_rule_threshold The minimum number of consecutive points above or
#' below the centre line constituting a shift rule break. The algorithm uses it
#' to find shifts, and the highlighted shifts are the same shifts. `NULL`, the
#' default, means 8 where `rules` is `NULL`, and otherwise the shift length of
#' the rule set: 8 for "provost_murray" and "western_electric", 9 for
#' "nelson". Giving a rule set and a value other than its shift length gives a
#' warning of class `autospc_shift_rule_mismatch_warning`.
#' @param baseline_only Boolean - if TRUE, do not re-establish control limits,
#' instead extend the limits calculated from the first calculation period.
#' @param establish_every_shift Boolean - whether to bypass the Stable Shift
#' Algorithm and simply re-establish limits at every shift rule break
#' (respecting period_min)
#' @param no_regrets Boolean signifying which version of the algorithm should be
#' used. Defines whether limits can change as more data is added or not.
#' @param overhanging_reversions Boolean determining whether rule breaks in the
#' opposite direction to a rule break triggering a candidate re-establishment
#' prevent limits being re-established, even where they overhang the end of the
#' candidate calculation period. FALSE requires `no_regrets = FALSE`; with
#' `no_regrets = TRUE` it is an error.
#' @param force_restart_at Optional, one or more values on the horizontal axis
#' at which the algorithm restarts. The series is analysed in segments, each
#' starting at the first point at or after one of these values, and each
#' segment is analysed as if it were a series of its own: its first calculation
#' period is `baseline_length` points, and a segment with fewer than
#' `period_min` points is given no limits. Values outside the data are ignored.
#' @param prevent_establishment_in Optional, a range of the horizontal axis in
#' which the algorithm may not establish new limits, given as two values with NA
#' for an open end, or a list of such ranges. A range includes both its end
#' points. A shift that starts inside a range and continues at least
#' `shift_rule_threshold` points past the end of that range can still
#' re-establish limits after the end of the range. The first calculation period
#' of the series, and the first after each restart, are not affected. Ranges
#' outside the data are ignored.
#' @param restart_after_gap The number of consecutive points (subgroups) with
#' missing value at or above which the algorithm restarts. Defaults to
#' `period_min`; `Inf` turns this feature off. The algorithm restarts at the
#' first point with a value after such a gap, as it does at a value of
#' `force_restart_at`, and the gap is left without limits. An `x` value with no
#' row in the data is not part of a gap. For a location-dispersion pair of
#' charts, gaps are counted on the location chart, and both charts restart at
#' the same point. Where a gap ends inside a range given by
#' `prevent_establishment_in`, the algorithm restarts at the first point with a
#' value after that range instead, and the points between have no limits. Gaps
#' at the start or end of the series are ignored.
#' @param dispersion_chart_establishment How the dispersion chart of a pair (the
#' MR chart of "XMR", the S chart of "XbarS", the R chart of "XbarR")
#' establishes its limits:
#' "forced" (the default) - the dispersion chart uses the location chart's
#' calculation periods, so its limits change where the location chart's do, and
#' in a period where it has fewer points with a value than the location chart,
#' its limits are calculated from fewer than `period_min` points;
#' "independent" - the algorithm runs on the dispersion chart separately from
#' the location chart, so the two charts' limits can change at different points;
#' "shared" - each calculation period is extended until both charts have at
#' least `period_min` points with a value in it, and both charts use these
#' periods, so the location chart's limits can differ from those it has with
#' "independent" or "forced".
#' Ignored, with a warning, for a chart type that is not a pair.
#'
#' ## SPC Parameters
#' Parameters that control how centre line and control limits are established
#' for each period, and details of how SPC rules are applied
#' @param na_ends_pattern Boolean determining whether a missing point starts a
#' new run, for the purpose of the shift rule. TRUE minimises the risk of a
#' false positive shift rule break arising from missing data; FALSE minimises
#' the risk of a false negative.
#' @param max_exclusions The maximum number of extreme points to exclude from
#' limit calculations. The default, 0, excludes none.
#' @param highlight_exclusions Boolean signifying whether points excluded from
#' the limits calculation are drawn with an outline, in the colour
#' `chart_palette` gives as `excluded`.
#' @param mr_screen_max_loops Integer or Inf specifying maximum number of times
#' to recursively ignore moving ranges above the upper range limit when
#' estimating a standard deviation from them: the moving ranges of the data for
#' X charts, and of the points' z-scores for C', P' and U' charts. 0 turns the
#' screening off, as Laney (2002) describes the P' and U' charts. Note this does
#' not affect the calculation of the upper range limit on the mr chart.
#' @param centre_line_tolerance Minimum difference between a point's vertical
#' position and the centre line to count as "on the centre line" for the
#' purposes of shift rule breaks
#' @param rules The rules for highlighting rule breaks. `NULL`, the default,
#' highlights rule 1, a point outside the limits, and rule 2, the shift rule.
#' Otherwise the name of a rule set, "provost_murray", "western_electric" or
#' "nelson", or a rule set made by [rule_set()]. Every rule set has rule 1 and
#' the shift rule; the set gives the shift rule's id and length, and its other
#' rules. The returned table has a logical column `rule<id>` for each rule, and
#' `highlight` holds the id of the first rule each point breaks. A rule set
#' also gives the default of `shift_rule_threshold`, so it can change where the
#' algorithm re-establishes the limits.

#' @param dispersion_rules The rules for the dispersion chart of a pair (the MR
#' chart of "XMR", the S chart of "XbarS" or the R chart of "XbarR"): `NULL`,
#' the name of a rule set or a rule set made by [rule_set()], as for `rules`.
#' The dispersion chart always has rule 1, and the shift rule with the id and
#' length `rules` gives it; an MR chart applies the shift rule only where
#' `dispersion_chart_establishment` is "independent". `NULL`, the default, adds
#' no other rules to an MR chart, and all of `rules`' other rules to an S or R
#' chart. A rule set given adds its rules other than rule 1 and its own shift
#' rule. A rule that has the shift rule's id in `rules`, or the id of a
#' different rule in `rules`, is an error, because the two charts share colour
#' scheme and legend. Ignored, with a warning, for a chart type that is not a
#' pair. The returned table has the dispersion chart's rule columns and
#' `highlight`, prefixed `mr_`, `s_` or `r_`.
#' @param floating_median Whether to add a floating median line to the chart,
#' calculated based on the final floating_median_n data points on the chart:
#' "no" - do not display a floating median,
#' "yes" - display a floating median,
#' "auto" - display a floating median if and only if there are sufficient data
#' to form a median, and at least one point that is part of a shift rule break
#' in the final floating_median_n data points on the chart.
#' @param floating_median_n The number of points to use for calculation of the
#' floating median, if present. Where the series holds fewer non-missing points
#' than this, there are none to take a median over, so none is drawn: "yes"
#' warns, and "auto" is silent.

#' ## Output Type
#' Arguments that control how the result is outputted
#' @param plot_chart Boolean specifying whether to plot the chart. If not, the
#' subgroup-aggregated data is returned with centre line, control limits and
#' other analytic output appended as columns.
#' @param show_limits Boolean controlling whether or not to display centre line
#' and control limits
#' @param verbosity Integer 0-2 specifying how talkative the algorithm is in the
#' standard output log; the higher the number the more information is provided,
#' none if 0. A value outside the range is taken as the nearest end of it, and a
#' value between two whole numbers as the next one up.
#' @param log_file_path if not NULL (the default), path to save log file to.
#' The file extension provided (.rds or .csv) determines the type of file the
#' log data is saved to. Full log data is saved, regardless of verbosity.
#' @param keep_candidate_tables Boolean specifying whether to retain the table
#' of limits for each candidate calculation period the algorithm considers. The
#' candidates themselves are recorded either way, with the reasons they were
#' accepted or rejected; this is the full table of limits for each, and
#' therefore makes an analysed chart several times larger.
#'
#' ## Chart Appearance
#' Arguments that control aspects of chart visualisation
#' @param title Optional string specifying chart title. Overrides data$title.
#' @param subtitle Optional string specifying subtitle. Overrides data$subtitle.
#' @param use_caption Boolean controlling whether the caption is displayed.
#' @param override_x_title String specifying horizontal axis label.
#' @param override_y_title String specifying vertical axis label.
#' @param override_y_lim Optional numeric specifying the ends of the
#' vertical axis. A single number specifies the upper end. A vector of two
#' numbers specifies the lower and upper ends, and NA in either position leaves
#' that end as the chart would have set it. A range that would leave a data
#' point outside the axis is an error; however, control limits and annotations
#' may fall outside the range.
#' @param x_break Optional spacing of the breaks on the horizontal axis,
#' counted from the start of the axis. A number, in the units of the axis, i.e.
#' days where x holds dates; a difftime where x holds date-times; or, where
#' x holds dates or date-times, text naming an interval, such as "month",
#' "3 months" or "1 year", keeping breaks on the same day of each month or year.
#' @param x_date_format Optional string format for date labels on horizontal
#' axis. Passed to scales::date_format.
#' @param x_pad_end Optional, specifies a minimum end point for the horizontal
#' axis.
#' @param extend_limits_to Optional, specifies a point on the horizontal axis
#' to extend the final limits out to
#' @param display_window Optional, two values on the horizontal axis giving the
#' start and end of the range to show, with NA for an end to leave where the
#' chart would put it. The analysis uses the whole series; the plot is zoomed to
#' this range, and the centre line labels are placed for it. The vertical axis
#' is still set from the whole series, and `override_y_lim` is checked against
#' the points in the range. The floating median is drawn only when the range
#' reaches the end of the data.
#' @param chart_palette The colours of the points, as a character vector
#' named `rule<id>` for each rule's colour, and `excluded` for the outline of
#' an excluded point. The colours given take the place of the defaults of the
#' same name, so one colour can be changed alone. `NULL`, the default, uses
#' the defaults: `rule1` "orange", `rule2` "steelblue3", `rule3` "#009E73",
#' `rule4` "#D55E00", `rule5` "#CC79A7", `rule6` "#882255", `rule7` "#000080",
#' `rule8` "#6A3D9A" and `excluded` "grey55". A rule with a higher id takes a
#' colour from [grDevices::hcl.colors()]. A colour belongs to a rule's id, so
#' under Western Electric's set, whose shift rule is rule 4, the shift is drawn
#' in `rule4`'s colour.
#' @param floating_median_style A list setting how the floating median is
#' drawn, with any of the elements `colour`, `linetype` and `linewidth`.
#' Elements not given take their defaults: `"firebrick3"`, `"longdash"` and
#' 0.75. The width is multiplied by `line_width_sf`, as the other lines are. The
#' median's label is drawn in `colour`.
#' @param floating_median_labels Which floating medians to label, where a
#' series restarts and so has more than one: "last" - the median of the last
#' segment of the series only; "all" - every median; "gaps" - the median of the
#' last segment, and every median whose last point is followed by a gap of at
#' least `restart_after_gap` points with no value; "none" - no median. In
#' `facet_stages()`, this applies within each facet.
#' @param point_size Size of plot points, defaults to 2. See
#' \link[ggplot2]{aes_linetype_size_shape} for more details.
#' @param line_width_sf Numeric scale factor for plot line widths.
#' @param include_annotations Boolean specifying whether to show centre line
#' labels
#' @param basic_annotations Boolean specifying whether to force use of basic
#' annotation positioning. When TRUE, suggested packages ggrepel
#' and ggpp are not required, but annotation arrows are not supported. Defaults
#' to TRUE for R versions prior to 4.3, FALSE otherwise.
#' @param annotation_size Text size for centre line labels
#' @param align_labels Boolean specifying whether or not to align centre line
#' labels at a fixed vertical position
#' @param flip_labels Boolean specifying whether or not to place centre line
#' labels on different sides of the centre line depending on the direction of
#' change from the previous period
#' @param upper_annotation_sf Numeric scale factor specifying upper vertical
#' position of centre line labels as a multiple of the upper control limit. A
#' negative limit is multiplied by `2 - upper_annotation_sf`.
#' @param lower_annotation_sf Numeric scale factor specifying lower vertical
#' position of centre line labels as a multiple of the lower control limit. A
#' negative limit is multiplied by `2 - lower_annotation_sf`.
#' @param annotation_arrows Boolean specifying whether or not to display arrows
#' connecting centre line labels to the centre line they refer to
#' @param annotation_arrow_curve Numeric curvature of the annotation arrows
#' @param na_ends_run `r lifecycle::badge("deprecated")` Use `na_ends_pattern`
#' instead. It will be removed in autospc 0.5.0.
#' @param r1_col `r lifecycle::badge("deprecated")` Use `chart_palette`
#' instead, naming the colour `rule1`. It will be removed in autospc 0.5.0.
#' @param r2_col `r lifecycle::badge("deprecated")` Use `chart_palette`
#' instead, naming the colour after the shift rule's id, `rule2` unless the
#' rule set gives another. It will be removed in autospc 0.5.0.
#'
#' @return With `plot_chart = TRUE` (the default), an `autospc_plot`: a ggplot
#' of the chart, or of the pair for `chart_type = "XMR"`, `"XbarS"` or
#' `"XbarR"`, which
#' also carries the analysed chart objects it was drawn from and the parameters
#' it was drawn with. Anything that works on a ggplot works on it, including
#' `+`, `print()` and `ggplot2::ggsave()`, and `as.data.frame()` gives the
#' analysis behind it.
#'
#' With `plot_chart = FALSE`, a data frame: the subgroup-aggregated data with
#' the centre line, the control limits and the rest of the analytic output
#' appended as columns. `series` holds the values analysed and plotted, which
#' are the moving ranges on an MR chart, the subgroup standard deviations on an
#' S chart, percentages on a P or P' chart and rates on a U or U' chart; `y`
#' holds the values as supplied and aggregated.
#'
#' @examples
#' # Using a C' chart to track changes in the count of monthly attendance
#' autospc(
#'   ed_attendances_monthly,
#'   chart_type = "C'",
#'   x = month_start,
#'   y = att_all,
#'   max_exclusions = 3L
#' )
#'
#' # Using a P' chart to track changes in the percentage admitted within 4 hours
#' autospc(
#'   ed_attendances_monthly,
#'   chart_type = "P'",
#'   x = month_start,
#'   y = within_4h,
#'   n = att_all,
#'   max_exclusions = 3L
#' )
#'
#' # using a shift_rule_threshold of 7 when tracking monthly attendance
#' autospc(
#'   ed_attendances_monthly,
#'   chart_type = "C'",
#'   x = month_start,
#'   y = att_all,
#'   max_exclusions = 3L,
#'   shift_rule_threshold = 7
#' )
#'
#' # highlighting Provost and Murray's five rules
#' autospc(
#'   ed_attendances_monthly,
#'   chart_type = "C'",
#'   x = month_start,
#'   y = att_all,
#'   max_exclusions = 3L,
#'   rules = "provost_murray"
#' )
#'
#' @export
autospc <- function(data,
                    x,
                    y,
                    n,
                    s,
                    r,
                    aggregation_na_rm = FALSE,
                    chart_type = NULL,
                    ## Algorithm Parameters
                    period_min = 21L,
                    baseline_length = NULL,
                    shift_rule_threshold = NULL,
                    baseline_only = FALSE,
                    establish_every_shift = FALSE,
                    no_regrets = TRUE,
                    overhanging_reversions = TRUE,
                    force_restart_at = NULL,
                    prevent_establishment_in = NULL,
                    restart_after_gap = NULL,
                    dispersion_chart_establishment = c(
                      "forced", "independent", "shared"
                    ),
                    ## SPC Parameters
                    na_ends_pattern = TRUE,
                    max_exclusions = 0L,
                    highlight_exclusions = TRUE,
                    mr_screen_max_loops = 1L,
                    centre_line_tolerance = 0,
                    rules = NULL,
                    dispersion_rules = NULL,
                    floating_median = c("no", "yes", "auto"),
                    floating_median_n = 12L,
                    ## Output Type
                    plot_chart = TRUE,
                    show_limits = TRUE,
                    verbosity = 0L,
                    log_file_path = NULL,
                    keep_candidate_tables = FALSE,
                    ## Chart Appearance
                    title = NULL,
                    subtitle = NULL,
                    use_caption = TRUE,
                    override_x_title = NULL,
                    override_y_title = NULL,
                    override_y_lim = NULL,
                    x_break = NULL,
                    x_date_format = "%Y-%m-%d",
                    x_pad_end = NULL,
                    extend_limits_to = NULL,
                    display_window = NULL,
                    chart_palette = NULL,
                    floating_median_style = list(
                      colour = "firebrick3",
                      linetype = "longdash",
                      linewidth = 0.75
                    ),
                    floating_median_labels = c("last", "all", "gaps", "none"),
                    point_size = 2,
                    line_width_sf = 1,
                    include_annotations = TRUE,
                    basic_annotations = getRversion() < "4.3.0",
                    annotation_size = 3,
                    align_labels = FALSE,
                    flip_labels = FALSE,
                    upper_annotation_sf = NULL,
                    lower_annotation_sf = NULL,
                    annotation_arrows = FALSE,
                    annotation_arrow_curve = 0.3,
                    na_ends_run = deprecated(),
                    r1_col = deprecated(),
                    r2_col = deprecated()) {
  r1_col <- deprecated_colour(r1_col, "r1_col", caller = "autospc")
  r2_col <- deprecated_colour(r2_col, "r2_col", caller = "autospc")

  if (lifecycle::is_present(na_ends_run)) {
    lifecycle::deprecate_warn(
      when = "0.4.0",
      what = "autospc(na_ends_run)",
      with = "autospc(na_ends_pattern)",
      details = "na_ends_run will be removed in autospc 0.5.0."
    )

    if (missing(na_ends_pattern)) {
      na_ends_pattern <- na_ends_run
    }
  }

  x_name <- resolve_column_name(rlang::enquo(x), fallback = "x")
  y_name <- resolve_column_name(rlang::enquo(y), fallback = "y")
  n_name <- resolve_column_name(rlang::enquo(n), fallback = "n")
  s_name <- resolve_column_name(rlang::enquo(s), fallback = "s")
  r_name <- resolve_column_name(rlang::enquo(r), fallback = "r")

  # `[[` gives NULL for a column that is not in the data, which the checks
  # below report
  check_x_type(data[[x_name]])

  data <- drop_missing_x(data, x_column = x_name)

  # Named list of every argument of the call by name, apart from the data,
  # the columns, and any deprecated arguments.
  arguments <- mget(setdiff(
    names(formals()),
    c(
      "data", autospc_column_arguments(),
      autospc_deprecated_arguments()
    )
  ))

  arguments <- validate_argument_values(arguments)

  arguments <- validate_arguments_against_data(
    arguments,
    x_values = data[[x_name]]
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
    r1_col = r1_col,
    r2_col = r2_col,
    shift_id = arguments$rules$shift_id
  ))

  # The validated analysis parameters
  chart_args <- arguments[autospc_chart_parameters()]

  # The visualisation parameters, as the caller gave them.
  visualisation_params <- arguments[visualisation_param_names()]

  validate_chart_type(chart_type)

  if (!missing(dispersion_chart_establishment)) {
    warn_pair_argument_ignored("dispersion_chart_establishment", chart_type)
  }

  if (!missing(dispersion_rules)) {
    warn_pair_argument_ignored("dispersion_rules", chart_type)
  }

  # The two charts of a pair can each raise the same warning while they are
  # built, analysed and drawn; it is given once
  once <- warn_once()

  # Build the chart objects: one chart, or a pair.
  charts <- once(rlang::exec(build_charts,
    chart_type = chart_type,
    data = data,
    x = x_name,
    y = y_name,
    n = n_name,
    s = s_name,
    r = r_name,
    dispersion_rules = arguments$dispersion_rules,
    !!!chart_args
  ))

  # Run the analysis
  charts <- once(analyse_charts(charts))

  # Resolve visualisation parameters, based on chart type. The chart asked is
  # the one drawn in the main panel: the location chart of a pair, or the only
  # chart. Both halves of a pair answer the same.
  visualisation_params <- resolve_default_visualisation_params(
    visualisation_params = visualisation_params,
    chart = location_component(charts)
  )

  report_analysis(
    charts = charts,
    show_limits = arguments$show_limits,
    verbosity = arguments$verbosity,
    log_file_path = arguments$log_file_path
  )

  if (!arguments$plot_chart) {
    return(charts_as_table(charts = charts))
  }

  return(once(autospc_plot(
    charts = charts,
    visualisation_params = visualisation_params
  )))
}
