# Show how much of each variable's variance is explained

Divides the variables of a path diagram made by
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
into the shares of variance that the model explains and does not: pie
wedges, clockwise from the top, in circles, and stacked bars, from the
top, in other shapes. The areas of the parts are proportional to their
shares. Variables with no predictors stay whole.

## Usage

``` r
show_variance(x, by = c("r2", "origin", "none"), fill = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  from a model with standardized estimates

- by:

  how the variance is divided: `"r2"` (the default; explained or not),
  `"origin"` (by the variables where it began), or `"none"` (or
  `FALSE`), which removes the shares

- fill:

  colors. With `by = "r2"`, one color for the explained part (`"gray75"`
  if not given, or as light a mix of the options `ggdiagram.ink` and
  `ggdiagram.paper`). With `by = "origin"`, the `fill` of the variables
  that others depend on: a named vector (e.g., `c(visual = "gold")`), or
  one color for each in the order of `x@variables`. If not given, those
  that have no fill yet, or a white one, are given different colors.

## Value

the diagram, with its shares in `@shares`: a tibble with a row for each
share, and columns `id` (the variable), `part` (`"explained"`,
`"source"`, `"shared"`, or `"residual"`), `source` (where a `"source"`
part came from), and `share`. The shares of a variable sum to 1. A
diagram with several groups also has a column `group`.

## Details

With `by = "r2"`, the explained part is the variable's R-squared.

With `by = "origin"`, the explained part is traced back to the variables
where the variance began, however many paths it took to arrive. In a
higher-order factor model, for example, an indicator has a share from
the general factor and a share from what is unique to its own factor.
Each share has the `fill` of the variable it came from, and what is left
keeps the variable's own `fill`. The colors follow the variables: a
later `restyle(dg, "visual", fill = "gold")` changes the shares of
`visual` everywhere. A product drawn as a moderator's arrow has no node,
so its share is dark gray.

When variables with no predictors (or residuals) are correlated, part of
the explained variance belongs to no one source. It is drawn as one
gray, lined part. It can be negative, usually because of suppression
(e.g., correlated predictors whose effects have opposite signs). Areas
cannot show a negative share, so such a variable is left whole, with a
warning.

In a model with a feedback loop, the part of a variable that is its own
includes what comes back to it through the loop, so with `by = "origin"`
it differs from the variable's standardized residual variance.

Corners rounded by a [`grid::unit()`](https://rdrr.io/r/grid/unit.html)
(e.g., `grid::unit(2, "mm")`) are not cut from the parts, so keep such
corners small, or give a rectangle's `vertex_radius` as a number.

The parts are drawn on the nodes as they are when the diagram is added
to a plot, so they stay with nodes that are moved, resized, or restyled
later. The numbers are in the diagram's `@shares`.

## See also

[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)

## Examples

``` r
model <- "
visual  =~ .8*x1 + .7*x2 + .6*x3
textual =~ .9*x4 + .8*x5 + .7*x6
g =~ .8*visual + .6*textual
"
dg <- ob_path_diagram(model, residuals = "none")

# explained or not
ggdiagram(font_size = 14) + show_variance(dg)


# where the variance began
dg <- show_variance(
  dg,
  by = "origin",
  fill = c(g = "#D3A9CF", visual = "#8DB7CF", textual = "#F2B880")
)
dg@shares
#> # A tibble: 22 × 4
#>    id    part     source share
#>    <chr> <chr>    <chr>  <dbl>
#>  1 x1    source   g      0.410
#>  2 x1    source   visual 0.230
#>  3 x1    residual NA     0.36 
#>  4 x2    source   g      0.314
#>  5 x2    source   visual 0.176
#>  6 x2    residual NA     0.51 
#>  7 x3    source   g      0.230
#>  8 x3    source   visual 0.130
#>  9 x3    residual NA     0.64 
#> 10 x4    source   g      0.292
#> # ℹ 12 more rows
ggdiagram(font_size = 14) + dg
```
