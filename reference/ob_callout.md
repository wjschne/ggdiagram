# The ob_callout class

A callout: a box, an ellipse, or a cloud with a pointer to what it is
about, as a speech bubble, a thought, or a note on a diagram (TikZ's
`rectangle callout`, `ellipse callout`, and `cloud callout`, with an
absolute pointer). The body is `width` wide and `height` high before it
is turned by `angle`. The pointer's tip is the point `pointer`; its
base, `pointer_width` wide, sits where the line from the center to the
tip crosses the body's edge, kept within that side. A tip inside the
body draws no pointer.

## Usage

``` r
ob_callout(
  center = ob_point(0, 0),
  width = 2,
  height = 1,
  pointer = NULL,
  pointer_width = numeric(0),
  angle = 0,
  label = character(0),
  type = c("rectangle", "ellipse", "cloud"),
  puffs = 10,
  puff_arc = 135,
  bubbles = 3,
  n = 100,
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
  xend = numeric(0),
  yend = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- center:

  point at the center of the body

- width, height:

  Width and height of the body, before it is turned

- pointer:

  The tip of the pointer
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)).
  Defaults to a point below the body, left of its middle: `width / 4`
  left of the center and `height` below it (turned with the body).

- pointer_width:

  Width of the pointer where it meets the body. Defaults to a third of
  the shorter of `width` and `height`. For a cloud, the first bubble's
  diameter.

- angle:

  Rotation of the body, counterclockwise

- label:

  A character, angle, or label object

- type:

  The body: `"rectangle"` (the default), `"ellipse"`, or `"cloud"`

- puffs, puff_arc:

  For clouds, the number of puffs (default 10) and the degrees of arc in
  each (default 135), as in
  [`ob_cloud()`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md)

- bubbles:

  For clouds, the number of bubbles in the pointer (default 3); 0 draws
  none

- n:

  Number of points used to draw an ellipse's edge (default 100)

- vertex_radius:

  Radius of the rectangle's corners, a number in plot units (not a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html), unlike other
  shapes). Only the four corners of the body are rounded; the pointer
  stays sharp. Ignored for ellipses.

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

  Gets and sets the styles associated with `ob_callout`

- x:

  x-coordinate of center point. If specified, overrides x-coordinate of
  `@center`.

- y:

  y-coordinate of center point. If specified, overrides y-coordinate of
  `@center`.

- xend:

  x-coordinate of the pointer's tip. If specified, overrides
  x-coordinate of `pointer`.

- yend:

  y-coordinate of the pointer's tip. If specified, overrides
  y-coordinate of `pointer`.

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

`ob_callout` object

## Details

A cloud callout (`type = "cloud"`) is an
[`ob_cloud()`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md)
whose pointer is a trail of `bubbles` circles: the first,
`pointer_width` across, touches the cloud, and they shrink to half that,
the last centered on the tip. The bubbles are drawn but are not part of
the callout's edge, so `@point_at()`,
[`inside()`](https://wjschne.github.io/ggdiagram/reference/inside.md),
and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
see only the cloud.

The tip is a point of the diagram, not of the callout:
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
and
[`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md)
move it with the body, but
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) and
[`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
move only the body, so the tip stays on what it points at. Like other
shapes with a center, callouts can be connected, and their edges can be
found with `@point_at()` and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md).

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

  The area of each callout, its pointer included (but not a cloud
  callout's bubbles)

- `@bounding_box`:

  a rectangle that contains all the callouts

- `@length`:

  The number of callouts in the `ob_callout` object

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

  The length of each callout's edge

- `@point_at`:

  A function that finds the point on the edge at an angle from the
  center

- `@polygon`:

  The callouts as an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- `@segment`:

  The sides of the callouts, as
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)s

- `@tangent_at`:

  A function that finds the line along the edge at an angle from the
  center

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@vertices`:

  The corners of the callouts
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)),
  counterclockwise, the tip among them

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
node <- ob_circle(ob_point(0, 0), radius = 0.6, label = "X", color = "black")
note <- ob_callout(
  center = ob_point(2.5, 1.5),
  width = 2.4,
  height = 1,
  pointer = node@point_at(30),
  label = "Observed",
  vertex_radius = 0.15,
  fill = "#FFF2E8",
  color = "black"
)
thought <- ob_callout(
  center = ob_point(-2.5, 1.5),
  width = 2.4,
  height = 1.2,
  pointer = node@point_at(150),
  type = "cloud",
  label = "Measured?",
  fill = "#DEEFEC",
  color = "black"
)
ggdiagram(font_size = 14) +
  node +
  note +
  thought
```
