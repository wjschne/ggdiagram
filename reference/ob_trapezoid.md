# The ob_trapezoid class

A trapezoid: a four-sided shape whose top and bottom sides are parallel.
Its bottom side is `width` long, its sides rise to `height` at
`left_angle` and `right_angle`, and the whole shape is turned by
`angle`. Its center is the middle of the line halfway up, so a label
sits in the middle. In flowcharts, a trapezoid marks a manual operation,
and a parallelogram (`ob_parallelogram()`, a trapezoid whose sides are
parallel) marks input or output. Like other shapes with a center,
trapezoids can be placed, connected, moved, rotated, and rescaled, and
their edges can be found with `@point_at()` and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).

## Usage

``` r
ob_trapezoid(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  left_angle = 60,
  right_angle = 60,
  angle = 0,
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

ob_parallelogram(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  left_angle = 60,
  right_angle = 120,
  angle = 0,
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

  point at the center of the trapezoid: the middle of the line halfway
  between its bottom and its top

- width:

  Length of the bottom side

- height:

  Distance between the bottom and top sides

- left_angle, right_angle:

  Angles (in degrees) inside the trapezoid at the left and right ends of
  the bottom side, between 0 and 180. Below 90 the side leans in, above
  90 it leans out. Default 60, as in TikZ's `trapezium`. With
  `left_angle + right_angle = 180` the sides are parallel (a
  parallelogram); with both 90, the trapezoid is a rectangle.

- angle:

  Rotation of the whole trapezoid, counterclockwise. At 0 the bottom
  side is horizontal.

- label:

  A character, angle, or label object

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

  Gets and sets the styles associated with `ob_trapezoid`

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

`ob_trapezoid` object

## Details

`ob_parallelogram()` is `ob_trapezoid()` with `right_angle = 120`, so
that its sides lean to the right, both 60 degrees from the bottom, and
its top is as wide as its bottom.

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

  The area of each trapezoid

- `@bounding_box`:

  a rectangle that contains all the trapezoids

- `@length`:

  The number of trapezoids in the `ob_trapezoid` object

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

  The length of each trapezoid's edge

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center

- `@polygon`:

  The trapezoids as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@segment`:

  The sides of the trapezoids, as
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)s,
  from the bottom counterclockwise

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@top_width`:

  Length of the top side

- `@vertices`:

  The corners of the trapezoids
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)),
  counterclockwise from the bottom left: bottom left, bottom right, top
  right, top left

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
start <- ob_rectangle(
  center = ob_point(0, 0),
  width = 2,
  height = 0.8,
  vertex_radius = 0.3,
  label = "Start",
  color = "black"
)
read <- ob_parallelogram(
  center = ob_point(0, -1.75),
  width = 2.5,
  height = 0.8,
  label = "Read data",
  color = "black",
  fill = "#DEEFEC"
)
check <- ob_trapezoid(
  center = ob_point(0, -3.5),
  width = 3,
  height = 0.8,
  label = "Check by hand",
  color = "black",
  fill = "#FFF2E8"
)
ggdiagram(font_size = 14) +
  start +
  read +
  check +
  connect(start, read) +
  connect(read, check)
```
