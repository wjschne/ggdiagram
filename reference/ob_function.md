# The ob_function class

A curve traced from a function, \\y = f(x)\\, over a domain, such as a
normal density. Unlike
[`ggplot2::stat_function()`](https://ggplot2.tidyverse.org/reference/geom_function.html),
the curve is an object that can be moved, stretched, and turned without
changing the plot's scales: `origin` says where the point \\(0, 0)\\ of
the function goes in the plot, `x_scale` and `y_scale` stretch the
curve, and `angle` turns it about `origin`.

## Usage

``` r
ob_function(
  f = S7::class_missing,
  xlim = c(-1, 1),
  origin = ob_point(0, 0),
  x_scale = 1,
  y_scale = 1,
  height = numeric(0),
  angle = 0,
  label = character(0),
  label_sloped = TRUE,
  n = 101,
  alpha = numeric(0),
  arrow_head = S7::class_missing,
  arrow_fins = S7::class_missing,
  arrowhead_length = diagram_option("arrowhead_length"),
  distort = character(0),
  force_arrow = logical(0),
  gradient = list(),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = character(0),
  fill = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linewidth_fins = numeric(0),
  linewidth_head = numeric(0),
  linetype = numeric(0),
  mark = list(),
  resect = numeric(0),
  resect_fins = numeric(0),
  resect_head = numeric(0),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- f:

  a function of one argument, `x`, or a list of functions (one curve
  each). A function that does not take a vector of `x` values is wrapped
  with [`Vectorize()`](https://rdrr.io/r/base/Vectorize.html), with a
  message.

- xlim:

  the domain of `f`: two numbers (the first and last values of `x`), or
  a list of them (one for each curve)

- origin:

  the point in the plot
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  where the function's point \\(0, 0)\\ goes

- x_scale, y_scale:

  numbers that stretch the curve along the function's x and y
  directions. The point \\(x, f(x))\\ is drawn at \\(x \cdot x\\scale,
  f(x) \cdot y\\scale)\\ from `origin`, before it is turned by `angle`.

- height:

  the distance from the curve's axis to its farthest point (the largest
  \\\|f(x)\|\\ over `xlim`), in plot units, in place of `y_scale`, which
  it sets. For example, `height = 4` draws a density 4 units high,
  whatever its standard deviation. Give `height` or `y_scale`, not both.

- angle:

  the angle by which the curve is turned about `origin`, in degrees, or
  an
  [`ob_angle`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object, set along the curve at its `position`

- label_sloped:

  A logical value indicating whether the label should be sloped.
  Defaults to `TRUE`

- n:

  Number of points used to draw each curve (default 101)

- alpha:

  numeric value for alpha transparency

- arrow_head:

  A 2-column matrix of polygon points

- arrow_fins:

  A 2-column matrix of polygon points

- arrowhead_length:

  Determines the size of the arrow ornaments. This parameter becomes the
  `length` parameter in ggarrow functions. Numeric values set the
  ornament size relative to the linewidth. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) value sets the ornament
  size in an absolute manner. Segments, paths, Bezier curves, arcs, and
  connectors default to
  [`arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md),
  which is 7 unless changed with
  [`set_default_arrowhead_length()`](https://wjschne.github.io/ggdiagram/reference/arrowhead_length.md).

- distort:

  a wavy, zigzag, or coiled line, made with
  [`wave_snake()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  [`wave_zigzag()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  or
  [`wave_coil()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
  or named (`"snake"`, `"zigzag"`, or `"coil"`). Also a character string
  associated with a ggarrow distort function (or a custom distort
  function with a distort prefix). If the custom function is
  `distort_mydistortion`, then the `distort` slot here should be
  `"mydistortion"`.

- force_arrow:

  Force arrow to be drawn even if the segment, path, curve, or arc is
  too short.

- gradient:

  A character vector of 2 or more colors (or a list of such vectors, one
  per object) that make a smooth color gradient from the arrow's fins to
  its head. Used by
  [ob_segment](https://wjschne.github.io/ggdiagram/reference/ob_segment.md).
  Requires a graphics device that supports gradients (e.g., ragg, svg,
  pdf).

- length_head:

  Determines the size of the arrow head. Numeric values set the ornament
  size relative to the linewidth. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) value sets the ornament
  size in an absolute manner. From ggarrow.

- length_fins:

  Determines the size of the arrow fins. Numeric values set the ornament
  size relative to the linewidth. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) value sets the ornament
  size in an absolute manner. From ggarrow.

- color:

  character string for color

- fill:

  Stored with the curve but not drawn.

- lineend:

  Line end style (round, butt, square).

- linejoin:

  Line join style (round, mitre, bevel).

- linewidth:

  Width of lines

- linewidth_fins:

  Line width for arrow fins

- linewidth_head:

  Line width for arrow fins

- linetype:

  type of lines

- mark:

  Marks drawn on a line, made with
  [`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_slash()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_cross()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  [`mark_chevron()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md),
  or
  [`mark_dot()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md)
  (or a list of them, one per object). The name of a mark (e.g.,
  `"slash"`) makes that mark with its defaults. Used by segments, arcs,
  paths, Bézier curves, and functions.

- resect:

  A numeric(1) denoting millimeters or
  [grid::unit](https://rdrr.io/r/grid/unit.html) to shorten the arrow
  head and fins.

- resect_fins:

  A numeric(1) denoting millimeters or
  [grid::unit](https://rdrr.io/r/grid/unit.html) to shorten the arrow
  fins

- resect_head:

  A numeric(1) denoting millimeters or
  [grid::unit](https://rdrr.io/r/grid/unit.html) to shorten the arrow
  head.

- stroke_color:

  Color of point border line

- stroke_width:

  Stroke width in arrows

- style:

  a style list

- x:

  overrides the x-coordinate of `origin`

- y:

  overrides the y-coordinate of `origin`

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_function object

## Details

The curve is drawn as an
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
(see the `path` property), so it takes the same styles, arrowheads, and
labels. Where the function is not finite (e.g., \\1/x\\ at 0), the curve
is drawn in pieces.

[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
and
[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
move, turn, and stretch the curve (through `origin`, `angle`, and the
scales).
[`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
measures along its length.
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
solves where it crosses lines, segments, circles, ellipses, rectangles,
and polygons, along the function rather than between drawn points.
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
joins it at its point nearest to the other object (that object's center,
if it has one).

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the curve's aesthetic properties

- `@area`:

  A function that makes an
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)
  of the region between each curve and its baseline, from the function's
  `x = from` to `x = to` (each curve's `xlim` by default), for shading
  under a curve (e.g., the tail of a density). `baseline` (default 0) is
  a value of the function's y, so the region turns and stretches with
  the curve. With one curve, `from`, `to`, and `baseline` take any
  number of values (one region each); with several, one value or one for
  each curve. Points where the function is not finite are left out. The
  region has no outline and a `"gray80"` fill unless styles are given in
  `...` (passed to
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)).
  Add it to the plot before the curve, so the curve is drawn on top.

- `@bounding_box`:

  A rectangle that contains all the curves

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggarrow::geom_arrow`](https://teunbrand.github.io/ggarrow/reference/geom_arrow.html).

- `@length`:

  The number of curves in the object

- `@midpoint`:

  A function that finds the point at `position` (default 0.5), a
  fraction of each curve's drawn length, as
  [`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
  does. Additional arguments are passed to
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).

- `@normal_at`:

  A function that finds the point `distance` (default 1) from each
  curve, perpendicular to it, at the function's `x`, to the left of the
  direction in which `x` increases (above the curve when it is not
  turned). Additional arguments are passed to
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).

- `@point_at`:

  A function that finds the point of each curve at the function's `x`
  (not the plot's): the point \\(x, f(x))\\, mapped to the plot. `x`
  need not be in `xlim`. With one curve, it takes any number of values;
  with several, one value or one for each curve. Additional arguments
  are passed to
  [`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).

- `@point_at_x`:

  A function that finds the points where the drawn curves (within
  `xlim`) cross the vertical line at the plot's `x`. It returns one
  `ob_point` with every crossing (curve by curve, then for each value of
  `x`, in order along the curve), as
  [`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
  does. The `ob_point` is empty when no curve crosses.

- `@point_at_y`:

  A function that finds the points where the drawn curves (within
  `xlim`) cross the horizontal line at the plot's `y`, returned as by
  `point_at_x`.

- `@path`:

  The curves as an
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  one path for each unbroken piece

- `@polygon`:

  A
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  of the points used to draw the curves, with a `group` column for each
  curve

- `@tangent_at`:

  A function that finds the tangent line
  ([`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md))
  of each curve at the function's `x`. Additional arguments are passed
  to
  [`ob_line()`](https://wjschne.github.io/ggdiagram/reference/ob_line.md).

- `@tibble`:

  Gets a
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  containing the functions, domains, origins, scales, angles, and styles
  of each curve

## Examples

``` r
# A normal density with mean 50 and sd 10, shrunk to 8 units wide and
# 3 units high, with lines from the mean and one sd above it up to the curve
mu <- 50
sigma <- 10
nd <- ob_function(
  \(x) dnorm(x, mean = mu, sd = sigma),
  xlim = mu + c(-4, 4) * sigma,
  x_scale = 0.1,
  height = 3,
  linewidth = 1,
  color = "dodgerblue"
)
top <- nd@point_at(c(mu, mu + sigma))
ggdiagram(font_size = 14) +
  # shade the upper tail, from one sd above the mean
  nd@area(from = mu + sigma, fill = "dodgerblue", alpha = 0.3) +
  nd +
  ob_segment(ob_point(top@x, 0), top, linetype = "dashed") +
  ob_label(c("Mean", "Mean + 1 SD"), ob_point(top@x, 0), vjust = 1)


# The same function, turned and moved, and a sine curve. (`label` writes
# text along each curve.)
ggdiagram(font_size = 14) +
  ob_function(
    list(dnorm, sin),
    xlim = list(c(-3, 3), c(0, 2 * pi)),
    origin = ob_point(c(0, 4), c(0, 0)),
    y_scale = c(3, 1),
    angle = c(90, 0),
    color = c("dodgerblue", "firebrick")
  )
```
