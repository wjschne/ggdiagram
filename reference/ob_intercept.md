# ob_intercept

Triangle polygons used in path diagrams.

## Usage

``` r
ob_intercept(
  center = ob_point(0, 0),
  width = 1,
  label = character(0),
  vertex_radius = numeric(0),
  alpha = numeric(0),
  color = character(0),
  fill = character(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  pattern = list(),
  shade = list(),
  shadow = list(),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- center:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at center

- width:

  length of side *Read-only after creation.*

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object

- vertex_radius:

  A numeric or unit vector of length one, specifying the vertex radius.
  A number is in plot units (see
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md));
  a [`grid::unit()`](https://rdrr.io/r/grid/unit.html) is used as given.

- alpha:

  numeric value for alpha transparency

- color:

  character string for color

- fill:

  character string for fill color

- linewidth:

  Width of lines

- linetype:

  type of lines

- pattern:

  Lines or dots drawn over a shape's fill, made with
  [`pattern_lines()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md),
  [`pattern_crosshatch()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md),
  or
  [`pattern_dots()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
  (or a list of them, one per object). The name of a pattern (`"lines"`,
  `"crosshatch"`, or `"dots"`) makes that pattern with its defaults.
  Used by the same shapes as `shade`. Requires a graphics device that
  supports clipping paths (e.g., ragg, svg, pdf).

- shade:

  A color gradient that fills a shape in place of `fill`, made with
  [`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  or
  [`shade_radial()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  (or a list of them, one per object). A character vector of colors is
  the same as `shade_linear(colors)`. Used by circles, ellipses,
  rectangles, polygons, regular polygons, stars, Reuleaux polygons,
  intercepts, wedges, and circular segments (not by arcs drawn as
  lines). Requires a graphics device that supports gradients (e.g.,
  ragg, svg, pdf).

- shadow:

  A shadow drawn under a shape, made with
  [`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md)
  (or a list of them, one per object). `TRUE` makes a drop shadow with
  the defaults. Used by the same shapes as `shade`.

- style:

  Gets and sets the styles associated with polygons

- x:

  overrides x-coordinate in `center@x`

- y:

  overrides x-coordinate in `center@y`

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_polygon object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@radius`:

  Distance from the center to each vertex. *Settable.*

- `@top`:

  Top vertex of triangle

- `@left`:

  Left vertex of triangle

- `@right`:

  Right vertex of triangle

- `@length`:

  The number of polygons in the ob_polygon object

- `@aesthetics`:

  A list of information about the object's aesthetic properties

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggplot2::geom_polygon`](https://ggplot2.tidyverse.org/reference/geom_polygon.html).

## Examples

``` r
x <- ob_circle(y = 2, label = "X")
i <- ob_intercept(label = 1)
# An intercept in a path diagram
ggdiagram() + x + i + connect(i, x)
```
