# The ob_cylinder class

A cylinder, the flowchart shape for a database or stored data: two
straight sides and elliptical ends, with the front rim of the top drawn
across it, as TikZ's `cylinder` shape. Before it is turned by `angle`,
it stands upright in a box `width` wide and `height` high, so cylinders
line up with rectangles of the same size. Its center is the middle of
that box. The rim is drawn in the cylinder's `color`, `linewidth`, and
`linetype`: black when no color is set (so that a cylinder with only a
fill still shows its top), and not at all with `color = NA`. Like other
shapes with a center, cylinders can be placed, connected, moved,
rotated, and rescaled, and their edges can be found with `@point_at()`
and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).

## Usage

``` r
ob_cylinder(
  center = ob_point(0, 0),
  width = 1,
  height = 1.5,
  cap_height = numeric(0),
  angle = 0,
  label = character(0),
  n = 50,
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

  point at the center of the cylinder

- width:

  Width of the cylinder, the length of the ends' long axes

- height:

  Height of the cylinder, from the top of its top to the bottom of its
  bottom

- cap_height:

  Height of each elliptical end, from its front to its back. Defaults to
  `width / 4`. At most `height`.

- angle:

  Rotation of the cylinder, counterclockwise. At 0 it stands upright,
  with its rim at the top.

- label:

  A character, angle, or label object

- n:

  Number of points used to draw each half ellipse of the ends (default
  50)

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

  Gets and sets the styles associated with `ob_cylinder`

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

`ob_cylinder` object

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

  The area of each cylinder's outline

- `@bounding_box`:

  a rectangle that contains all the cylinders

- `@length`:

  The number of cylinders in the `ob_cylinder` object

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

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center

- `@polygon`:

  The outlines of the cylinders, as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@rim`:

  The front rims of the tops, as an
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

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
query <- ob_rectangle(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  label = "Query",
  color = "black"
)
db <- ob_cylinder(
  center = ob_point(3, 0),
  width = 1.5,
  height = 1.6,
  label = "Records",
  fill = "#DEEFEC",
  color = "black"
)
ggdiagram(font_size = 14) +
  query +
  db +
  connect(query, db)
```
