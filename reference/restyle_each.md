# Restyle a path diagram once for each item

Calls
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
once for each item of `.over`, with `.x` standing for the item (and `.y`
for its id or name) in `id` and in the settings, so that one call styles
many groups of parts, each its own way (e.g., each factor's loadings in
the factor's color).

## Usage

``` r
restyle_each(x, .over, id, ..., group = NULL)
```

## Arguments

- x:

  a diagram made by
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)

- .over:

  the items, as described above

- id:

  the parts to restyle for each item, written as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  and using `.x`, `.y`, `.from`, and `.to` (e.g., `loadings_of(.x)`).
  Not given, the part (or name) `.y` itself.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  settings, as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
  using `.x`, `.y`, `.from`, and `.to` (e.g., `color = .x@fill`)

- group:

  in a diagram with several groups, the names of the groups to change;
  `NULL` for all of them. In each group, `.x`, `.from`, and `.to` are
  the parts of its own diagram.

## Value

the diagram, with the chosen parts rebuilt

## Details

`.over` can be:

- parts of the diagram, chosen as in
  [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md):
  names, ids, keywords such as `"latent"`, or relationship selectors
  such as `indicators_of("visual")`. `.x` is one node (e.g., an
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  with its `id` and `fill`) or connector, as the diagram has it at this
  step, and `.y` its id.

- an
  [`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  with an `id` for each style. `.x` is one style and `.y` its id. Its
  properties are set on the parts chosen, each only on the parts that
  take it (e.g., `fill` on nodes but not on paths); settings in `...`
  override them.

- a
  [`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
  with ids, or another object with ids. `.x` is one of them, and `.y`
  its id.

- a named vector (e.g., `c(visual = "red", speed = "blue")`). `.x` is
  one value and `.y` its name.

When the items are connectors (e.g., `.over = "covariances"`), `.from`
and `.to` are the nodes each joins, as the diagram has them at this
step: the node a path starts at and the one it points to, a covariance's
two variables in the order of its id, or a variance's node twice. For
other items they are `NULL`. So
`restyle_each(dg, "covariances", gradient = c(.from@color, .to@color))`
fades each covariance from the color of one variable to the other's.

Relationship selectors take a node as well as a name, so
`loadings_of(.x)` is the loadings of the node `.x`.

## See also

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
[path_selectors](https://wjschne.github.io/ggdiagram/reference/path_selectors.md),
and the [Path Diagrams from lavaan
Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html)
article, which restyles with styles that have ids and with the labels of
each factor's loadings

## Examples

``` r
model <- "
visual  =~ x1 + x2 + x3
textual =~ x4 + x5 + x6
"
fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)

# each factor and its loadings in the factor's color, and each covariance
# fading from one factor's color to the other's
factor_colors <- c(visual = "#A41E35", textual = "#AD7422")
dg <- ob_path_diagram(fit) |>
  restyle_each(factor_colors, c(.y, loadings_of(.y)), color = .x) |>
  restyle_each("covariances", gradient = c(.from@color, .to@color))
ggdiagram(font_size = 14) + dg
```
