# A trend rule

A trend rule is broken where `k` consecutive points are each higher than
the one before, or each lower. A point equal to the one before it
neither continues nor ends a trend. Every point of the trend is
highlighted.

## Usage

``` r
trend_rule(k, id = NULL, label = NULL)
```

## Arguments

- k:

  The number of points in the trend, a whole number of two or more.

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
trend_rule(k = 6)
#> <autospc_rule> 6 increasing or decreasing
```
