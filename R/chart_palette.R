# The colours of the points: one per rule, keyed `rule<id>`, and the colour
# of the outline drawn round a point excluded from the limits calculation.


#' The default colours of the points
#'
#' Rules 1 and 2 keep autospc's colours from before rule sets; rules 3 to 5
#' are Okabe-Ito colours, and rules 6 to 8 were chosen to stay apart from
#' them under simulated colour blindness.
#'
#' @return A named character vector: `rule1` to `rule8` and `excluded`.
#' @noRd
default_chart_palette <- function() {
  return(c(
    rule1 = "orange",
    rule2 = "steelblue3",
    rule3 = "#009E73",
    rule4 = "#D55E00",
    rule5 = "#CC79A7",
    rule6 = "#882255",
    rule7 = "#000080",
    rule8 = "#6A3D9A",
    excluded = "grey55"
  ))
}


#' The colour of each rule of a set, and of the excluded outline
#'
#' The colours the caller gave in `chart_palette` take the place of the
#' default ones of the same name. A rule whose id has a colour in neither
#' takes one from `grDevices::hcl.colors()`.
#'
#' @param chart_palette A named character vector of colours, as
#'   `match_chart_palette()` accepts, or `NULL`.
#' @param ids The ids of the rules of the set.
#'
#' @return A named character vector: `rule<id>` for each id, and `excluded`.
#' @noRd
chart_colours <- function(chart_palette, ids) {
  palette <- default_chart_palette()
  palette[names(chart_palette)] <- chart_palette

  keys <- paste0("rule", ids)
  missing_keys <- setdiff(keys, names(palette))

  if (length(missing_keys) > 0L) {
    palette[missing_keys] <- grDevices::hcl.colors(
      length(missing_keys),
      palette = "Dark 3"
    )
  }

  return(palette[c(keys, "excluded")])
}


#' Add the colours given by the deprecated arguments to the palette
#'
#' `r1_col` is rule 1's colour, and `r2_col` the colour of the shift rule,
#' whatever its id. A colour named in `chart_palette` takes precedence over
#' the deprecated argument that gives the same rule's colour.
#'
#' @param chart_palette A named character vector of colours, or `NULL`.
#' @param r1_col,r2_col A colour, or `NULL` where the caller did not give it.
#' @param shift_id The id of the shift rule in the chart's rule set.
#'
#' @return `chart_palette`, with any colours the deprecated arguments give.
#' @noRd
palette_with_deprecated_colours <- function(chart_palette,
                                            r1_col,
                                            r2_col,
                                            shift_id) {
  deprecated_colours <- character(0)

  if (!is.null(r1_col)) {
    deprecated_colours[["rule1"]] <- r1_col
  }

  if (!is.null(r2_col)) {
    deprecated_colours[[paste0("rule", shift_id)]] <- r2_col
  }

  added <- deprecated_colours[
    !names(deprecated_colours) %in% names(chart_palette)
  ]

  if (length(added) == 0L) {
    return(chart_palette)
  }

  return(c(chart_palette, added))
}



#' Warn that `r1_col` or `r2_col` was given, and check its value
#'
#' @param value The value the caller gave: missing, or `NULL`, where the
#'   caller did not give it.
#' @param name `"r1_col"` or `"r2_col"`.
#' @param caller `"autospc"` or `"facet_stages"`, the function the caller
#'   called.
#' @param user_env The environment of the caller's call, which lifecycle uses
#'   to tell whether the argument was given by the user directly.
#'
#' @return `NULL` where the argument was not given; otherwise `value`, or an
#'   error where it is not a colour.
#' @noRd
deprecated_colour <- function(value,
                              name,
                              caller,
                              user_env = rlang::caller_env(2)) {
  force(user_env)

  if (!lifecycle::is_present(value) || is.null(value)) {
    return(NULL)
  }

  lifecycle::deprecate_warn(
    when = "0.4.0",
    what = sprintf("%s(%s)", caller, name),
    with = sprintf("%s(chart_palette)", caller),
    details = sprintf("%s will be removed in autospc 0.5.0.", name),
    user_env = user_env
  )

  return(match_colour(value, name))
}
