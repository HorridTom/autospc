# An alternating rule

An alternating rule is broken where `k` consecutive points go up and
down in turn: each step from one point to the next is in the opposite
direction to the step before it. A point equal to the one before it ends
the pattern. Every point of the pattern is highlighted.

## Usage

``` r
alternating_rule(k, id = NULL, label = NULL)
```

## Arguments

- k:

  The number of points in the pattern, a whole number of three or more.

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
alternating_rule(k = 14)
#> <autospc_rule> 14 alternating up and down
```
