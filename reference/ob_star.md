# The ob_star class

A star with `n` points, drawn as a polygon whose vertices alternate
between its tips, on a circle of `radius`, and the notches between them,
on a circle of `inner_radius`. Like other shapes with a center, stars
can be placed, connected, moved, rotated, and rescaled, and their edges
can be found with `@point_at()` and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).

## Usage

``` r
ob_star(
  center = ob_point(0, 0),
  n = 5L,
  radius = 1,
  inner_radius = numeric(0),
  angle = 90,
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

  point at the center of the star

- n:

  Number of points (at least 2)

- radius:

  Distance from the center to each tip

- inner_radius:

  Distance from the center to each notch between the tips. Defaults to
  the classic star, whose edges line up across the notches:
  `radius * cos(360 / n) / cos(180 / n)` (in degrees; about
  `0.382 * radius` for five points), or `radius / 3` when that is not
  positive (`n` of 4 or fewer).

- angle:

  Direction of the first tip. Defaults to 90 degrees, so that the star
  points up.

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

  Gets and sets the styles associated with `ob_star`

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

`ob_star` object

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

  The area of each star

- `@bounding_box`:

  a rectangle that contains all the stars

- `@circumscribed`:

  The circle through the tips

- `@inscribed`:

  The largest circle inside the star, touching its edges

- `@length`:

  The number of stars in the `ob_star` object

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

  The length of each star's edge

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center

- `@polygon`:

  The stars as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@segment`:

  The edges of the stars, as
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)s

- `@side_length`:

  The length of each edge, from a tip to a notch

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@tips`:

  The tips of the stars
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- `@vertices`:

  The tips and notches of the stars, in order around each star
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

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
s <- ob_star(
  center = ob_point(c(0, 3, 6), 0),
  n = c(5, 6, 8),
  inner_radius = c(0.382, 0.5, 0.7),
  fill = "gold",
  label = c("5", "6", "8")
)
ggdiagram(font_size = 16) +
  s +
  connect(s[1], s[2]) +
  connect(s[2], s[3])
```
