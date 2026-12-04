# The SPC constants, and the option that chooses between the exact values and
# the published rounded ones.
#
# A constant written in upper case in the literature is named with its letter
# doubled - A3 is `aa3_constant()` - because an upper-case constant and the
# lower-case one of the same letter and number are different constants: d3 and
# D3, for instance.


#' Whether to use the rounded constants
#'
#' Read from an option rather than from an argument of `autospc()` so that a
#' caller can set it once for the session. Only TRUE selects the rounded
#' values, so a mis-typed option leaves the exact ones in use.
#'
#' @return TRUE or FALSE
#' @noRd
rounded_constants_enabled <- function() {
  return(isTRUE(getOption("autospc.rounded_constants")))
}


#' d2 for subgroups of the given sizes
#'
#' The mean range of n observations from a normal distribution, in standard
#' deviations, so the standard deviation can be estimated as the mean range
#' divided by d2. For a subgroup of two the range is half-normal, which gives
#' the closed form 2 / sqrt(pi); larger subgroups have no closed form, and the
#' value is worked out by numerical integration in `range_mean()`. Rounded to
#' three decimal places where `autospc.rounded_constants` is TRUE.
#'
#' @param n Subgroup sizes. The default, 2, is the moving range's.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
d2_constant <- function(n = 2) {
  d2 <- exact_range_constants(n)$d2

  if (rounded_constants_enabled()) {
    return(round(d2, 3))
  }

  return(d2)
}


#' D4 for subgroups of the given sizes
#'
#' A range chart's upper limit as a multiple of the mean range: the mean range
#' plus three standard deviations of the range, over the mean range, which is
#' 1 + 3 * d3 / d2. d3 is the standard deviation of the range of n observations
#' from a normal distribution, in standard deviations.
#'
#' Rounded to three decimal places where `autospc.rounded_constants` is TRUE.
#' It is the exact value that is rounded, not a value worked out from the
#' rounded d2 and d3: for a subgroup of two the first gives 3.267 and the second
#' 3.269.
#'
#' @param n Subgroup sizes. The default, 2, is the moving range's.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
dd4_constant <- function(n = 2) {
  constants <- exact_range_constants(n)

  d4 <- 1 + 3 * constants$d3 / constants$d2

  if (rounded_constants_enabled()) {
    return(round(d4, 3))
  }

  return(d4)
}


#' A2 for subgroups of the given sizes
#'
#' The half-width of an Xbar chart's control limits as a multiple of the mean
#' range: three over d2 times the square root of the subgroup size. Rounded to
#' three decimal places where `autospc.rounded_constants` is TRUE.
#'
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
aa2_constant <- function(n) {
  a2 <- rep(NA_real_, length(n))

  valid <- !is.na(n) & n >= 2
  m <- n[valid]

  a2[valid] <- 3 / (exact_range_constants(m)$d2 * sqrt(m))

  if (rounded_constants_enabled()) {
    return(round(a2, 3))
  }

  return(a2)
}


#' The exact d2 and d3 for subgroups of the given sizes
#'
#' d2 is the mean and d3 the standard deviation of the range of n observations
#' from a normal distribution, in standard deviations. For a subgroup of two
#' both have closed forms: the range is half-normal, with mean 2 / sqrt(pi) and
#' mean square 2. Other sizes are worked out by numerical integration, once for
#' each size in a session (`range_constants_for_size()`).
#'
#' @param n Subgroup sizes.
#'
#' @return list of two numeric vectors, named d2 and d3, each the length of
#'   `n`, NA where `n` is NA or less than 2
#' @noRd
exact_range_constants <- function(n) {
  valid <- !is.na(n) & n >= 2
  sizes <- unique(n[valid])

  values <- vapply(sizes, range_constants_for_size, numeric(2))

  # match() gives NA for a size that is missing or below 2, since only the
  # valid sizes are looked up
  position <- match(n, sizes)

  return(list(
    d2 = unname(values[1, position]),
    d3 = unname(values[2, position])
  ))
}


# The d2 and d3 already worked out by numerical integration, by subgroup size.
# The limits are calculated many times in one run, and the integration takes a
# few hundredths of a second, so each size is worked out once in a session.
range_constants_cache <- new.env(parent = emptyenv())


#' The exact d2 and d3 for one subgroup size
#'
#' @param size A subgroup size of 2 or more.
#'
#' @return numeric vector of two values, d2 and d3
#' @noRd
range_constants_for_size <- function(size) {
  if (size == 2) {
    return(c(2 / sqrt(pi), sqrt(2 * (1 - 2 / pi))))
  }

  key <- as.character(size)

  if (is.null(range_constants_cache[[key]])) {
    d2 <- range_mean(size)
    d3 <- sqrt(range_mean_square(size) - d2^2)

    assign(key, c(d2, d3), envir = range_constants_cache)
  }

  return(range_constants_cache[[key]])
}


#' The mean range of n observations from a normal distribution
#'
#' Write L and U for the smallest and largest of the n observations, and F for
#' the standard normal distribution function. The range U - L is the length of
#' the part of the line that lies between them, so its mean is the integral
#' over the whole line of the probability that a point z lies between them:
#'
#'   P(L < z < U) = 1 - F(z)^n - (1 - F(z))^n,
#'
#' one minus the probability that all n observations are below z and the
#' probability that all are above it. The integrand is the same at z and -z,
#' so the integral is twice the one from 0 to infinity. `integrate()` maps the
#' infinite range onto a finite interval and integrates it adaptively.
#'
#' @param n A subgroup size of 2 or more.
#'
#' @return number
#' @noRd
range_mean <- function(n) {
  between <- function(z) {
    1 - stats::pnorm(z)^n - stats::pnorm(z, lower.tail = FALSE)^n
  }

  half <- stats::integrate(between, lower = 0, upper = Inf, rel.tol = 1e-10)

  return(2 * half$value)
}


#' The mean square range of n observations from a normal distribution
#'
#' With L, U and F as in `range_mean()`: for any pair of points y < x, both lie
#' between L and U exactly when L < y and x < U. The area of the set of such
#' pairs is (U - L)^2 / 2, so the mean square range is twice the integral, over
#' the half-plane y < x, of
#'
#'   P(L < y, U > x) = 1 - F(x)^n - (1 - F(y))^n + (F(x) - F(y))^n,
#'
#' by inclusion and exclusion: one minus the probability that all observations
#' are below x and the probability that all are above y, adding back the
#' probability that all lie between y and x, which both of those include.
#'
#' The half-plane is turned through 45 degrees by t = x + y and s = x - y,
#' which makes it s > 0 for any t, with dx dy = dt ds / 2; the factor of a
#' half cancels the factor of two above, so the mean square range is the
#' integral over t and s of the same probability. The integrand is negligible
#' outside |t| <= 14 and 0 <= s <= 14 for any subgroup size used in practice:
#' beyond |t| = 14 one of x and y is more than seven standard deviations from
#' the mean, and an observation would have to lie beyond it; beyond s = 14 the
#' range would have to exceed 14 standard deviations. The integral over that
#' rectangle is worked out by Simpson's rule in each direction, with 400
#' strips each way. For a subgroup of two this gives the known mean square
#' range, 2, to ten decimal places.
#'
#' @param n A subgroup size of 2 or more.
#'
#' @return number
#' @noRd
range_mean_square <- function(n) {
  half_width <- 14
  strips <- 400

  t <- seq(-half_width, half_width, length.out = strips + 1)
  s <- seq(0, half_width, length.out = strips + 1)

  integrand <- outer(t, s, function(t, s) {
    x <- (t + s) / 2
    y <- (t - s) / 2

    1 - stats::pnorm(x)^n - stats::pnorm(y, lower.tail = FALSE)^n +
      (stats::pnorm(x) - stats::pnorm(y))^n
  })

  # Simpson's rule in two directions: the weights are the products of the
  # one-direction weights 1, 4, 2, 4, ..., 2, 4, 1, and the sum is multiplied
  # by the two step lengths over 9
  weights <- outer(simpson_weights(strips), simpson_weights(strips))
  step_t <- 2 * half_width / strips
  step_s <- half_width / strips

  return(step_t * step_s * sum(weights * integrand) / 9)
}


#' The weights of Simpson's rule
#'
#' @param strips An even number of strips.
#'
#' @return numeric vector of `strips + 1` weights: 1, 4, 2, 4, ..., 2, 4, 1
#' @noRd
simpson_weights <- function(strips) {
  weights <- rep(c(2, 4), length.out = strips + 1)
  weights[c(1, strips + 1)] <- 1

  return(weights)
}


#' c4 for subgroups of the given sizes
#'
#' The mean of the sample standard deviation of n observations from a normal
#' distribution, in standard deviations, so an unbiased estimate of the standard
#' deviation is a subgroup's sample standard deviation over it. Always the exact
#' value, whatever `autospc.rounded_constants` is set to.
#'
#' Computed through `lgamma()` rather than `gamma()`, which overflows for
#' subgroups of more than about 340.
#'
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
c4_constant <- function(n) {
  c4 <- rep(NA_real_, length(n))

  valid <- !is.na(n) & n >= 2
  m <- n[valid]

  c4[valid] <- sqrt(2 / (m - 1)) * exp(lgamma(m / 2) - lgamma((m - 1) / 2))

  return(c4)
}


#' A3 for subgroups of the given sizes
#'
#' The half-width of an Xbar chart's control limits as a multiple of sbar:
#' three over c4 times the square root of the subgroup size. Rounded to three
#' decimal places, as the published tables give it, where
#' `autospc.rounded_constants` is TRUE.
#'
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
aa3_constant <- function(n) {
  a3 <- rep(NA_real_, length(n))

  valid <- !is.na(n) & n >= 2
  m <- n[valid]

  a3[valid] <- 3 / (c4_constant(m) * sqrt(m))

  if (rounded_constants_enabled()) {
    return(round(a3, 3))
  }

  return(a3)
}


#' B4 for subgroups of the given sizes
#'
#' An S chart's upper control limit as a multiple of sbar: one plus three
#' standard deviations of a subgroup's sample standard deviation,
#' `sqrt(1 - c4^2)`, over c4. Rounded to three decimal places, as the published
#' tables give it, where `autospc.rounded_constants` is TRUE.
#'
#' @param n Subgroup sizes.
#'
#' @return numeric vector the length of `n`, NA where `n` is NA or less than 2
#' @noRd
bb4_constant <- function(n) {
  c4 <- c4_constant(n)

  b4 <- 1 + 3 * sqrt(1 - c4^2) / c4

  if (rounded_constants_enabled()) {
    return(round(b4, 3))
  }

  return(b4)
}
