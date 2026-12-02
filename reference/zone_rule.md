# A zone rule

A zone rule is broken where `k` out of `m` consecutive points lie in a
zone, measured from the centre line in standard deviations: three
standard deviations is the distance from the centre line to a control
limit. Every point of the pattern in the zone is highlighted.

## Usage

``` r
zone_rule(
  k,
  m,
  beyond = NULL,
  within = NULL,
  side = "either",
  id = NULL,
  label = NULL
)
```

## Arguments

- k:

  The number of points that must lie in the zone, a whole number of one
  or more.

- m:

  The number of consecutive points those `k` are taken from, a whole
  number of at least `k`.

- beyond:

  The zone starts this many standard deviations from the centre line,
  and a point exactly this far from it is not in the zone. `NULL` for a
  zone that starts at the centre line.

- within:

  The zone ends this many standard deviations from the centre line, and
  a point exactly this far from it is in the zone. `NULL` for a zone
  with no outer end, so that points outside the limits are in it.

- side:

  `"either"` where the points may be on either side of the centre line,
  or `"same"` where they must all be on the same side.

- id:

  The rule's number, used in the name of its column `rule<id>`, and to
  order the rules. A whole number other than 1 and the set's `shift_id`.
  `NULL` to number the rules of a set in order.

- label:

  The text for the rule in the chart's legend. `NULL` for a description
  written from the rule's arguments.

## Value

An `autospc_rule`.

## See also

[`rule_set()`](https://horridtom.github.io/autospc/reference/rule_set.md)

## Examples

``` r
# two out of three consecutive points more than two standard deviations from
# the centre line, on the same side of it
zone_rule(k = 2, m = 3, beyond = 2, side = "same")
#> <autospc_rule> 2 of 3 beyond 2 SD, on one side
```
