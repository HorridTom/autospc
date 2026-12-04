# autospc: Automatically Partitioned SPC Charts

Creates spc charts with control limits and centre line calculations
partitioned into distinct periods.

## Options

- `autospc.warn_missing_x`:

  Whether to warn when rows are excluded because `x` is `NA`. `TRUE`
  unless set otherwise. Set `options(autospc.warn_missing_x = FALSE)` to
  omit this warning, for instance when drawing many charts to avoid many
  warnings. The warning carries the class `"autospc_missing_x_warning"`,
  so it can also be handled on its own with
  [`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html).

- `autospc.rounded_constants`:

  Whether to use the values, rounded to three decimal places, of the
  constants the control limits are calculated with - d2 and D4 for X and
  MR charts, d2 for C', P' and U' charts and D4 in their screening of
  moving ranges, A3, B3 and B4 for Xbar and S charts, A2 and D4 for
  Xbar(R) and R charts - rather than their exact values. `FALSE` unless
  set to `TRUE`, so the exact values are used by default. Set
  `options(autospc.rounded_constants = TRUE)` for limits that agree with
  a hand calculation from a table of constants given to three decimal
  places.

- `autospc.constrain_limits`:

  Whether to constrain control limits to the range the plotted statistic
  can take: a count, a rate, a moving range, a range and a standard
  deviation at or above zero, a percentage between 0 and 100. `TRUE`
  unless set to `FALSE`. Set `options(autospc.constrain_limits = FALSE)`
  to draw the limits where the arithmetic puts them, which shows how
  wide they are but potentially puts them at values the statistic could
  not take. The vertical axis follows the limits either way. An MR chart
  has a lower limit of zero, and an S chart a lower limit of zero or
  above, either way, as is standard.

## See also

Useful links:

- <https://horridtom.github.io/autospc/>

## Author

**Maintainer**: Thomas Woodcock <woodcock.thomas@gmail.com>
([ORCID](https://orcid.org/0000-0002-4735-4856))

Authors:

- Imogen O'Connor <imogen.connor-helleur@imperial.ac.uk>
