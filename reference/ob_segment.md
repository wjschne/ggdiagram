# ob_segment class

ob_segment class

## Usage

``` r
ob_segment(
  p1 = S7::class_missing,
  p2 = S7::class_missing,
  label = character(0),
  label_sloped = logical(0),
  from_label = list(),
  to_label = list(),
  alpha = numeric(0),
  arrow_head = class_arrowhead(ggarrow::arrow_head_minimal(90)),
  arrow_fins = list(),
  arrowhead_length = diagram_option("arrowhead_length"),
  distort = character(0),
  force_arrow = logical(0),
  gradient = list(),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = character(0),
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
  xend = numeric(0),
  yend = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- p1:

  starting point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- p2:

  end point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object. If it has a box, the box has the color of what is behind it,
  unless the label has a `fill` of its own.

- label_sloped:

  If `TRUE`, the label slopes with the segment; if `FALSE`, it is level.
  Text slopes beside the segment, or is level on it. If not given, text
  of up to 5 characters, not counting markdown's marks and HTML tags, is
  on the segment and longer text is beside it. A set of labels is on the
  segments only if all of them are that short. An
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  is on the segment and slopes with it.

- from_label, to_label:

  the
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  objects the segments start and end at, if any (one for all segments,
  one for each, or a list with `NULL` for segments whose end is not at a
  label). When the plot is drawn, those ends are cut back to the edge of
  the label's box, which has no size until then.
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
  its head. Used by ob_segment. Requires a graphics device that supports
  gradients (e.g., ragg, svg, pdf).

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

  overrides the x-coordinate of p1

- y:

  overrides the y-coordinate of p1

- xend:

  overrides the x-coordinate of p2

- yend:

  overrides the y-coordinate of p2

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_segment object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the segment's aesthetic properties

- `@bounding_box`:

  a rectangle that contains all the segments

- `@distance`:

  Distance between segment endpoints

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggarrow::geom_arrow_segment`](https://teunbrand.github.io/ggarrow/reference/geom_arrow_segment.html).

- `@hatch`:

  Superseded by the `mark` property (see
  [`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md)),
  whose marks stay with the line and keep their size and angle however
  the plot is scaled. `@hatch()` still works, and is useful for marks
  that should grow with the diagram, because its sizes are in the units
  of the plot. A function that puts hatch (tally) marks on segments.
  Often used to indicate which segments have the same length. The `k`
  parameter controls how many hatch marks to display. The `height`
  parameter is the length of each hatch mark (default 0.1), centered on
  the line. The `sep` parameter controls the separation between hatch
  marks when `k > 1`. Additional parameters sent to `ob_segment`.

- `@length`:

  The number of segments in the segment object

- `@line`:

  The line object associated with the segment

- `@midpoint`:

  A function that selects 1 or more midpoints of the ob_segment. The
  `position` argument can be between 0 and 1. Additional arguments are
  passed to `ob_point`.

- `@nudge`:

  A function to move the segment by x and y units.

- `@set_label_x`:

  A function that sets labels to have the same x coordinate. The
  `position` argument can be between 0 and 1, indicating how far along
  on the first segment the x coordinate is selected. If the `x` argument
  is set, the `position` argument is overridden, and the x-coordinate is
  set directly. With neither, the x-coordinate of the first label's
  center is used.

- `@set_label_y`:

  A function that sets labels to have the same y coordinate. The
  `position` argument can be between 0 and 1, indicating how far along
  on the first segment the y coordinate is selected. If the `y` argument
  is set, the `position` argument is overridden, and the y-coordinate is
  set directly. With neither, the y-coordinate of the first label's
  center is used.

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggarrow::geom_arrow_segment`](https://teunbrand.github.io/ggarrow/reference/geom_arrow_segment.html)

## Examples

``` r
s <- ob_segment(ob_point(0, 0), ob_point(3, 2))
ggdiagram() + s + s@midpoint(c(0.25, 0.5, 0.75))

# Several segments with arrowheads
s2 <- ob_segment(
  ob_point(0, c(0, 1)),
  ob_point(3, c(0, 1)),
  color = c("firebrick", "steelblue"),
  arrow_head = ggarrow::arrow_head_wings()
)
ggdiagram() + s2
```
