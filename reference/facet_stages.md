# Plot SPC charts at successive stages of a series

`facet_stages()` analyses the same series in stages, each time using
more of it, and plots the results side by side - one facet per stage.
Each facet is what
[`autospc()`](https://horridtom.github.io/autospc/reference/autospc.md)
would have drawn from the data available at that point, so the set of
them shows how the chart, and the control limits, developed as the data
arrived.

## Usage

``` r
facet_stages(data, split_at, plot_chart = TRUE, ...)
```

## Arguments

- data:

  A data frame. For column requirements by chart type, see
  [`vignette("data-requirements", package = "autospc")`](https://horridtom.github.io/autospc/articles/data-requirements.md).

- split_at:

  One or more values on the horizontal axis, of the same type as `x`,
  giving the stages to display results at. Each stage is the series as
  it stood at one of these values: every point with an `x` at or before
  it. A value need not be the `x` of a point. A value before the first
  point is an error, and a value after the last point is taken as the
  last point, with a warning. A last stage holding the whole series is
  always drawn. The stages are drawn from top to bottom in `x` order.
  Names give the facet strip labels; a stage without a name, including
  the last stage where `split_at` stops short of the end of the series,
  is labelled with its position among the stages. Each stage's label
  must differ from the others.

- plot_chart:

  Boolean specifying whether to plot the chart. If not, the
  subgroup-aggregated data is returned with centre line, control limits
  and other analytic output appended as columns.

- ...:

  Arguments passed to
  [`autospc()`](https://horridtom.github.io/autospc/reference/autospc.md)

## Value

With `plot_chart = TRUE` (the default), an `autospc_plot`: one ggplot,
faceted by stage, which also carries the analysed chart behind each
facet and the parameters it was drawn with.

With `plot_chart = FALSE`, a data frame holding every stage, with
`stage` saying which each row belongs to.

## Examples

``` r
# Show progression of C' chart for count of monthly attendances over time
facet_stages(
  ed_attendances_monthly,
  split_at = as.Date(c("2017-11-01", "2020-05-01", "2022-11-01")),
  chart_type = "C'",
  x = month_start,
  y = att_all,
  max_exclusions = 3L,
  x_break = "1 year"
)

```
