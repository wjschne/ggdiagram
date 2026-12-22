# The ob_block_arrow class

A block arrow: a shaft with a head at one end (`heads = 1`) or both
(`heads = 2`), drawn as a filled polygon, as TikZ's `single arrow` and
`double arrow` shapes. Before it is turned by `angle`, the arrow points
right and fills a box `width` long and `height` high, so block arrows
line up with rectangles of the same size. Its center is the middle of
that box. In flowcharts, block arrows show a flow or a step to the next
stage, and often hold a label. Like other shapes with a center, block
arrows can be placed, connected, moved, rotated, and rescaled, and their
edges can be found with `@point_at()` and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).

## Usage

``` r
ob_block_arrow(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  head_length = numeric(0),
  shaft_height = numeric(0),
  angle = 0,
  label = character(0),
  heads = 1,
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

ob_double_arrow(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  head_length = numeric(0),
  shaft_height = numeric(0),
  angle = 0,
  label = character(0),
  heads = 2,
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

  point at the center of the arrow, the middle of its length

- width:

  Length of the arrow from tail to tip (from tip to tip with two heads),
  before it is turned

- height:

  Height of the head, across the arrow

- head_length:

  Length of each head, from its tip to where it meets the shaft.
  Defaults to `height / 2`, a right angle at the tip, as in TikZ. All
  heads together must fit in `width`.

- shaft_height:

  Height of the shaft, at most `height`. Defaults to `height / 2`.

- angle:

  Direction the arrow points, counterclockwise from the right (with two
  heads, the direction of the first). At 0 the arrow points right.

- label:

  A character, angle, or label object

- heads:

  Number of heads: 1 (the default) or 2

- vertex_radius:

  A numeric or unit vector of length one, specifying the corner radius.
  A number is in plot units, as for the radius of a circle (it is scaled
  to the panel width, so it is exact when the axes have the same scale,
  as with `coord_equal()`); a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) such as
  `grid::unit(3, "mm")` is used as given.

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

  Gets and sets the styles associated with `ob_block_arrow`

- x:

  x-coordinate of center point. If specified, overrides x-coordinate of
  `@center`.

- y:

  y-coordinate of center point. If specified, overrides y-coordinate of
  `@center`.

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

`ob_block_arrow` object

## Details

`ob_double_arrow()` is `ob_block_arrow()` with `heads = 2`.

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the object's aesthetic properties

- `@area`:

  The area of each arrow

- `@bounding_box`:

  a rectangle that contains all the arrows

- `@length`:

  The number of arrows in the `ob_block_arrow` object

- `@angle_at`:

  A function that finds the angle from the center to a point

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@normal_at`:

  A function that finds a point at a distance from the edge, straight
  out from it, at an angle (or in the direction of a point) from the
  center

- `@perimeter`:

  The length of each arrow's edge

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center: the first point of the edge that a ray from the center meets

- `@polygon`:

  The arrows as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@segment`:

  The sides of the arrows, as
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)s

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@tips`:

  The tips of the arrows' heads
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md));
  with two heads, the tip in the direction of `angle` comes first

- `@vertices`:

  The corners of the arrows
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)),
  counterclockwise: seven for one head, from the bottom of the tail; ten
  for two heads, from the tip opposite `angle`

- `@east`:

  right point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@north`:

  top point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@west`:

  left point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@south`:

  bottom point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@northeast`:

  upper right point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@northwest`:

  upper left point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@southwest`:

  lower left point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@southeast`:

  lower right point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

## Examples

``` r
plan <- ob_rectangle(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  label = "Plan",
  color = "black"
)
step <- ob_block_arrow(
  center = ob_point(2.5, 0),
  width = 2,
  height = 1,
  label = "then",
  fill = "#DEEFEC",
  color = "black"
)
act <- ob_rectangle(
  center = ob_point(5, 0),
  width = 2,
  height = 1,
  label = "Act",
  color = "black"
)
both <- ob_double_arrow(
  center = ob_point(2.5, -1.5),
  width = 3,
  height = 0.6,
  fill = "#FFF2E8",
  color = "black"
)
ggdiagram(font_size = 14) +
  plan +
  step +
  act +
  both
```
