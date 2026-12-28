# The ob_path class

An `ob_path` is specified with an
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
object that contains at least 2 points, the start and the end. Any
number of intermediate points are possible.

## Usage

``` r
ob_path(
  p = S7::class_missing,
  label = character(0),
  label_sloped = TRUE,
  from_label = list(),
  to_label = list(),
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
  id = character(0),
  ...
)
```

## Arguments

- p:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  or list of
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  objects

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object

- label_sloped:

  A logical value indicating whether the label should be sloped with the
  curve

- from_label, to_label:

  the
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  objects the connectors start and end at, if any (one for all, one for
  each, or a list with `NULL` for those whose end is not at a label).
  When the plot is drawn, those ends are cut back to the edge of the
  label's box, which has no size until then.
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  sets them for connectors between labels.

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

  Stored with the path but not drawn: ggarrow arrows have no fill. (In
  [ob_arc](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  `fill` colors wedges and circular segments.)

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

  Gets and sets the styles associated with paths

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_path object

## Details

If you wish to specify multiple paths, you must supply a list of
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
objects. When plotted, the `ob_path` function uses the
ggarrow::geom_arrow function to create the geom.

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the path's aesthetic properties

- `@bounding_box`:

  A rectangle that contains all the paths

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggarrow::geom_arrow`](https://teunbrand.github.io/ggarrow/reference/geom_arrow.html).

- `@length`:

  The number of paths in the `ob_path` object

- `@midpoint`:

  A function that selects 1 or more midpoints of the ob_segment. The
  `position` argument can be between 0 and 1. Additional arguments are
  passed to `ob_point`.

- `@tibble`:

  Gets a
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  containing parameters and styles used by
  [`ggarrow::geom_arrow`](https://teunbrand.github.io/ggarrow/reference/geom_arrow.html).

- `@segments`:

  Gets the segments from the path

- `@vertex_angle`:

  Gets angles at each vertex

## Examples

``` r
ggdiagram() +
 ob_path(list(ob_point(c(0, 0, 4), c(0, 1, 4)),
              ob_point(c(1, 2, 5, 6), c(0, 1, 2, 0))), color = c("red", "blue"))
```
