#' A function that evaluates expressions, letting each warning through once
#'
#' A pair builds and analyses two charts, and `facet_stages()` builds and
#' analyses a chart for each stage as well as one for the whole series, so the
#' same warning about the data can be raised several times in one call. The
#' function returned evaluates the expression it is given and lets a warning
#' through only if no warning with the same message has been let through
#' before, by this call or an earlier call of the same function. Each call of
#' `autospc()` or `facet_stages()` makes its own, so a warning is given once in
#' each of them.
#'
#' @return A function of one argument, an expression, returning its value.
#' @noRd
warn_once <- function() {
  given <- character()

  function(expr) {
    withCallingHandlers(
      expr,
      warning = function(condition) {
        message <- conditionMessage(condition)

        if (message %in% given) {
          invokeRestart("muffleWarning")
        }

        given <<- c(given, message)
      }
    )
  }
}
