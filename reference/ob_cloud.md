# The ob_cloud class

A cloud: puffs around an ellipse, as TikZ's `cloud` shape, for ideas,
networks, or anything vague. The cloud fits a box `width` wide and
`height` high before it is turned by `angle`. Each of its `puffs` is a
circular arc of `puff_arc` degrees, bulging out between points spaced
evenly around an ellipse; larger arcs make rounder puffs. One puff is
centered on the right (at `angle`), and the cloud is symmetric about the
line through it.

## Usage

``` r
ob_cloud(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  puffs = 10,
  puff_arc = 135,
  angle = 0,
  label = character(0),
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

  point at the center

- width, height:

  Width and height of the cloud, before it is turned

- puffs:

  Number of puffs (default 10)

- puff_arc:

  Degrees of arc in each puff, more than 0 and less than 360 (default
  135). Larger arcs make rounder puffs; well over 180, neighboring puffs
  overlap.

- angle:

  Rotation of the cloud, counterclockwise

- label:

  A character, angle, or label object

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

  Gets and sets the styles associated with `ob_cloud`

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

`ob_cloud` object

## Details

Like other shapes with a center, clouds can be connected, and their
edges can be found with `@point_at()` and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).
For a cloud with a trail of bubbles to a point, see
[`ob_callout()`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md)
with `type = "cloud"`.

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

  The area of each cloud

- `@bounding_box`:

  a rectangle that contains all the clouds

- `@length`:

  The number of clouds in the `ob_cloud` object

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

  The length of each cloud's edge

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center

- `@polygon`:

  The clouds as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@segment`:

  The sides of the clouds' outlines, as
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)s

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@vertices`:

  The points of the clouds' outlines
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)),
  counterclockwise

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
internet <- ob_cloud(
  width = 3,
  height = 1.6,
  label = "Internet",
  fill = "#DEEFEC",
  color = "black"
)
server <- ob_rectangle(
  ob_point(4, 0),
  width = 1.6,
  height = 0.8,
  label = "Server",
  color = "black"
)
ggdiagram(font_size = 14) +
  internet +
  server +
  connect(internet, server, resect = 1) +
  ob_cloud(
    ob_point(-4, 0),
    width = 2.2,
    height = 1.4,
    puffs = 8,
    puff_arc = 160,
    label = "Idea",
    fill = "#FFF2E8",
    color = "black"
  )
```
