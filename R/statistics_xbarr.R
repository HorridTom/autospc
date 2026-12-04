# The statistics the Xbar(R) and R charts share: rbar, and the standard
# deviation estimates formed from it.


#' Statistics for a period of an Xbar(R) chart
#'
#' The centre line is the mean of the subgroup means, and `rbar` the mean of
#' the subgroup ranges, over the subgroups that are not excluded. The subgroups
#' are all the same size, so neither mean is weighted. The standard deviation
#' estimate is formed from `rbar` at the subgroups' size.
#'
#' @param y The subgroup means.
#' @param n The subgroup sizes.
#' @param r The subgroup ranges.
#' @param exclusion_points Positions in the period of the excluded subgroups.
#'
#' @return list of three vectors named cl, sd_estimate and rbar, each the length
#'   of `y`
#' @noRd
get_xbar_r_statistics <- function(y,
                                  n,
                                  r,
                                  exclusion_points = NULL) {
  counted <- !seq_along(y) %in% exclusion_points

  cl <- mean(y[counted])

  rbar <- mean(r[counted])

  return(list(
    cl = rep(cl, length(y)),
    sd_estimate = xbar_r_sd_estimate(rbar = rbar, n = n),
    rbar = rep(rbar, length(y))
  ))
}


#' Statistics for a period of an R chart
#'
#' The centre line is `rbar`, the mean of the subgroup ranges over the
#' subgroups that are not excluded.
#'
#' @param r The subgroup ranges.
#' @param n The subgroup sizes.
#' @param exclusion_points Positions in the period of the excluded subgroups.
#'
#' @return list of two vectors named cl and sd_estimate, each the length of `r`
#' @noRd
get_r_statistics <- function(r,
                             n,
                             exclusion_points = NULL) {
  counted <- !seq_along(r) %in% exclusion_points

  rbar <- mean(r[counted])

  return(list(
    cl = rep(rbar, length(r)),
    sd_estimate = r_sd_estimate(rbar = rbar, n = n)
  ))
}


#' The standard deviation of a subgroup's observations, estimated from rbar
#'
#' `rbar / d2`, written as `aa2_constant() * sqrt(n) / 3` times `rbar` so that
#' three standard errors, the estimate over `sqrt(n)`, are A2 times `rbar` -
#' the rounded A2 where `autospc.rounded_constants` is TRUE.
#'
#' @param rbar The period's rbar.
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is below 2
#' @noRd
xbar_r_sd_estimate <- function(rbar,
                               n) {
  return(aa2_constant(n) * sqrt(n) * rbar / 3)
}


#' The standard deviation of a subgroup's range
#'
#' `rbar * d3 / d2`, written as `(dd4_constant() - 1) / 3` times `rbar` so that
#' the upper limit, three of these above `rbar`, is D4 times `rbar` - the
#' rounded D4 where `autospc.rounded_constants` is TRUE. The lower limit, three
#' below `rbar`, is D3 times `rbar` where D3 is above zero (subgroups of seven
#' or more); for smaller subgroups it falls below zero, where the R chart's
#' limit bounds floor it.
#'
#' @param rbar The period's rbar.
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is below 2
#' @noRd
r_sd_estimate <- function(rbar,
                          n) {
  return((dd4_constant(n) - 1) * rbar / 3)
}
