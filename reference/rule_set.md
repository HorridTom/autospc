# Rule sets for highlighting rule breaks

A rule set says which patterns of points are highlighted on a chart, in
addition to two rules every chart has: rule 1, a point outside the
control limits, and the shift rule, a run of points on one side of the
centre line whose length is `shift_rule_threshold`. The other rules are
built with
[`zone_rule()`](https://horridtom.github.io/autospc/reference/zone_rule.md),
[`trend_rule()`](https://horridtom.github.io/autospc/reference/trend_rule.md)
and
[`alternating_rule()`](https://horridtom.github.io/autospc/reference/alternating_rule.md).

## Usage

``` r
rule_set(..., shift_id, shift_length, label = NULL)
```

## Arguments

- ...:

  Either the name of a set, as a single string, or the rules of the set,
  each made by
  [`zone_rule()`](https://horridtom.github.io/autospc/reference/zone_rule.md),
  [`trend_rule()`](https://horridtom.github.io/autospc/reference/trend_rule.md)
  or
  [`alternating_rule()`](https://horridtom.github.io/autospc/reference/alternating_rule.md).
  The rules are listed in increasing order of id.

- shift_id:

  The id of the shift rule in this set, a whole number of two or more.
  Not given with the name of a set.

- shift_length:

  The length of the shift rule in the set's source, a whole number of
  one or more. It is the default for `shift_rule_threshold`. Not given
  with the name of a set.

- label:

  The name of the set, used in the chart's caption, or `NULL`. Not given
  with the name of a set.

## Value

An `autospc_rule_set`.

## Details

`rule_set()` takes either the name of one of the sets below, or the
rules of a set of your own. Printing a named set shows its rules, so a
set of your own can start from one of them. A set, or the name of one,
is given to
[`autospc()`](https://horridtom.github.io/autospc/reference/autospc.md)
as `rules`, or as `dispersion_rules` for the dispersion chart of a pair.
Without one, autospc highlights rule 1 and the shift rule only.

## Named sets

- `"provost_murray"`:

  Provost and Murray (2011). Rule 1, a single point outside the limits;
  rule 2, the shift rule, a run of eight or more points on one side of
  the centre line; rule 3, six consecutive points increasing or
  decreasing; rule 4, two out of three consecutive points beyond two
  standard deviations, on either side of the centre line; rule 5,
  fifteen consecutive points within one standard deviation of the centre
  line.

- `"western_electric"`:

  The Western Electric Company (1958) handbook's tests 1 to 4. Test 1, a
  single point outside the limits; test 2, two out of three successive
  points beyond two standard deviations, on one side of the centre line;
  test 3, four out of five successive points beyond one standard
  deviation, on one side; test 4, the shift rule, a run of eight
  successive points on one side.

- `"nelson"`:

  Nelson (1984), tests 1 to 8. Test 1, a single point outside the
  limits; test 2, the shift rule, nine points in a row on one side of
  the centre line; test 3, six points in a row steadily increasing or
  decreasing; test 4, fourteen points in a row alternating up and down;
  test 5, two out of three points in a row beyond two standard
  deviations, on one side; test 6, four out of five points in a row
  beyond one standard deviation, on one side; test 7, fifteen points in
  a row within one standard deviation, on either side; test 8, eight
  points in a row beyond one standard deviation, on either side.

Each named set numbers its rules as its source does, and sets the length
of the shift rule its source gives.

## References

Provost, L. P. and Murray, S. K. (2011). *The Health Care Data Guide:
Learning from Data for Improvement*. Jossey-Bass.

Western Electric Company (1958). *Statistical Quality Control Handbook*
(2nd ed.). Western Electric Company.

Nelson, L. S. (1984). The Shewhart control chart - tests for special
causes. *Journal of Quality Technology*, 16(4), 237-239.
[doi:10.1080/00224065.1984.11978921](https://doi.org/10.1080/00224065.1984.11978921)

## See also

[`zone_rule()`](https://horridtom.github.io/autospc/reference/zone_rule.md),
[`trend_rule()`](https://horridtom.github.io/autospc/reference/trend_rule.md),
[`alternating_rule()`](https://horridtom.github.io/autospc/reference/alternating_rule.md)

## Examples

``` r
rule_set("nelson")
#> <autospc_rule_set> Nelson
#>   rule1  1 point outside the limits                         Outside limits
#>   rule2  9 in a row on one side of the centre line (shift)  Shift
#>   rule3  6 increasing or decreasing                         Trend
#>   rule4  14 alternating up and down                         Alternating
#>   rule5  2 of 3 beyond 2 SD, on one side                    Two of three near a limit
#>   rule6  4 of 5 beyond 1 SD, on one side                    Four of five beyond 1 SD
#>   rule7  15 in a row within 1 SD, either side               Fifteen near the centre line
#>   rule8  8 in a row beyond 1 SD, either side                Eight beyond 1 SD

# Provost and Murray's rules without the trend rule
rule_set(
  zone_rule(k = 2, m = 3, beyond = 2, side = "either", id = 4),
  zone_rule(k = 15, m = 15, within = 1, side = "either", id = 5),
  shift_id = 2,
  shift_length = 8,
  label = "Provost and Murray without the trend rule"
)
#> <autospc_rule_set> Provost and Murray without the trend rule
#>   rule1  1 point outside the limits                         Outside limits
#>   rule2  8 in a row on one side of the centre line (shift)  Shift
#>   rule4  2 of 3 beyond 2 SD, either side                    2 of 3 beyond 2 SD, either side
#>   rule5  15 in a row within 1 SD, either side               15 in a row within 1 SD, either side
```
