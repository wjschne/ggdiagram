# Covariance object

Creates double-headed arrow paths indicating variance

## Usage

``` r
ob_covariance(
  x,
  y,
  where = NULL,
  theta = 45,
  bend = 0,
  looseness = 1,
  arc_bend = NULL,
  arrow_head = diagram_option("arrowhead"),
  arrowhead_length = diagram_option("arrowhead_length"),
  resect = diagram_option("resect"),
  style = S7::class_missing,
  ...
)

## S7 method for classes <ggdiagram::centerpoint>, <ggdiagram::centerpoint>
ob_covariance(
  x,
  y,
  where = NULL,
  theta = 45,
  bend = 0,
  looseness = 1,
  arc_bend = NULL,
  arrow_head = diagram_option("arrowhead"),
  arrowhead_length = diagram_option("arrowhead_length"),
  resect = diagram_option("resect"),
  style = S7::class_missing,
  ...
)
```

## Arguments

- x:

  object

- y:

  object

- where:

  exit angle. Can be numeric (degrees),
  [degree](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [radian](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [turn](https://wjschne.github.io/ggdiagram/reference/ob_angle.md), or
  named direction (e.g., "northwest", "east", "below", "left")

- theta:

  when `where` is `NULL`, the angle between the line from `x` to `y` and
  the direction in which the curve leaves `x` (and, mirrored, enters
  `y`). Larger angles make a rounder curve that meets the objects
  farther from the line between them. Defaults to 45 degrees. Can be
  numeric (degrees),
  [degree](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [radian](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  or [turn](https://wjschne.github.io/ggdiagram/reference/ob_angle.md).

- bend:

  Angle by which the control points are rotated. Can be numeric
  (degrees),
  [degree](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [radian](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [turn](https://wjschne.github.io/ggdiagram/reference/ob_angle.md), or
  named direction (e.g., "northwest", "east", "below", "left"). Defaults
  to 0

- looseness:

  distance of control points as a ratio of the distance to the object's
  center (e.g., in a circle of radius 1, looseness = 1.5 means that that
  the control points will be 1.5 units from the start and end points.)

- arc_bend:

  If specified, the covariance is a circular arc (an
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md))
  instead of a Bézier curve: the arc that
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  draws between `x` and `y`, with a sagitta (its largest distance from
  the line between the objects' centers) of `arc_bend` times half that
  distance. 1 makes a semicircle, and about 0.41 (`tan(22.5°)`) matches
  the roundness of the default `theta` of 45 degrees. Positive values
  bulge to the same side as the default Bézier curve (to the left, going
  from `x` to `y`), which is the opposite of the sign in
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md).
  `where`, `theta`, `bend`, and `looseness` do not apply to arcs.

- arrow_head:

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

- resect:

  A numeric(1) denoting millimeters or
  [grid::unit](https://rdrr.io/r/grid/unit.html) to shorten the arrow
  head and fins.

- style:

  an
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  object. Supplied arguments and `...` override it, and it overrides the
  defaults.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

An
[`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
object, or an
[`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
object when `arc_bend` is given

## Methods

`ob_covariance` is an S7 generic with methods available for the
following classes:

- `ggdiagram::centerpoint,ggdiagram::centerpoint`

- `ggdiagram::ob_point,ggdiagram::ob_point`

## Examples

``` r
ggdiagram() +
  {x <- ob_circle(ob_point(c(-2, 2), 0))} +
  ob_covariance(x = x[1],
                y = x[2],
                label = ob_label("A"))


# A circular arc instead of a Bezier curve
ggdiagram() +
  x +
  ob_covariance(x[1], x[2], arc_bend = 0.4, label = ob_label("A"))
```
