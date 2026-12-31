# Arrange the indicators of latent variables beside them

Puts the indicators of each latent variable or composite chosen in `id`
in a row (or column) on one side of it, centered on it, in the order of
the model, and redraws what is attached to them once. A row above or
below reads left to right, and a column to the left or right reads top
to bottom. The indicators keep their sizes and angles: neighbors are
`node_sep` apart at their edges, and the row is `layer_sep` from the
edge of the latent variable, measured on the outlines of the nodes, so
rotated nodes and rows at any angle keep the same gaps. Rotate
indicators (e.g., with `restyle(dg, "observed", angle = 45)`) before
arranging them. An indicator of several latent variables is placed with
the first.

## Usage

``` r
arrange_indicators(
  x,
  id = c("latent", "composites"),
  where = "below",
  layer_sep = 2,
  node_sep = 0.25
)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- id:

  which latent variables or composites: their names, the keywords
  `"latent"` and `"composites"` (both by default), or a
  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  selection of their names (e.g., `starts_with("eta")`). Names given in
  order (e.g., `c(eta, xi)`) keep it, which matters when `where` or
  `layer_sep` has one value for each; helpers such as `starts_with()`
  and the keywords follow the order of the diagram.

- where:

  the side the indicators go on: numeric (degrees), an angle, or a named
  direction (e.g., `"below"`, `"right"`); one for all, or one for each
  latent variable

- layer_sep:

  distance between the edge of the latent variable and the nearest edges
  of its indicators; one for all, or one for each

- node_sep:

  distance between the edges of neighboring indicators

## Value

the diagram, with the indicators moved

## See also

[place_path_diagram](https://wjschne.github.io/ggdiagram/reference/place_path_diagram.md)
to move variables, and to carry their indicators along
(`with = "indicators"`)

## Examples

``` r
m <- "
xi =~ x1 + x2
eta =~ y1 + y2
eta ~ xi
"
dg <- ob_path_diagram(m, direction = "right")
arrange_indicators(dg, c("xi", "eta"), where = c("left", "right"))
#> <ob_path_diagram>
#> * observed: 4
#> * latent: 2
#> * errors: 0
#> * error labels: 0
#> * intercepts: 0
#> * paths: 5
#> * variances: 6
#> * covariances: 0
#> Add it to a plot with `ggdiagram() + x`.

# \donttest{
# move eta to the right of xi, then put the indicators below and above
dg |>
  place("eta", from = "xi", where = "right", sep = 4) |>
  arrange_indicators(c("xi", "eta"), where = c("below", "above"))
#> <ob_path_diagram>
#> * observed: 4
#> * latent: 2
#> * errors: 0
#> * error labels: 0
#> * intercepts: 0
#> * paths: 5
#> * variances: 6
#> * covariances: 0
#> Add it to a plot with `ggdiagram() + x`.
# }
```
