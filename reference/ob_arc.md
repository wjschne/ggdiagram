# ob_arc class

Create arcs and wedges

## Usage

``` r
ob_arc(
  center = ob_point(0, 0),
  radius = 1,
  start = 0,
  end = 0,
  label = character(0),
  label_sloped = FALSE,
  start_point = S7::class_missing,
  end_point = S7::class_missing,
  n = 360L,
  type = "arc",
  from_label = list(),
  to_label = list(),
  bend_on_page = logical(0),
  alpha = numeric(0),
  arrow_head = list(),
  arrow_fins = list(),
  arrowhead_length = the$arrowhead_length,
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
  pattern = list(),
  shade = list(),
  shadow = list(),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)

ob_wedge(
  center = ob_point(0, 0),
  radius = 1,
  start = 0,
  end = 0,
  label = character(0),
  label_sloped = FALSE,
  start_point = S7::class_missing,
  end_point = S7::class_missing,
  n = 360L,
  type = "wedge",
  from_label = list(),
  to_label = list(),
  bend_on_page = logical(0),
  alpha = numeric(0),
  arrow_head = list(),
  arrow_fins = list(),
  arrowhead_length = the$arrowhead_length,
  distort = character(0),
  force_arrow = logical(0),
  gradient = list(),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = NA,
  fill = "black",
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
  pattern = list(),
  shade = list(),
  shadow = list(),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)

ob_circular_segment(
  center = ob_point(0, 0),
  radius = 1,
  start = 0,
  end = 0,
  label = character(0),
  label_sloped = FALSE,
  start_point = S7::class_missing,
  end_point = S7::class_missing,
  n = 360L,
  type = "segment",
  from_label = list(),
  to_label = list(),
  bend_on_page = logical(0),
  alpha = numeric(0),
  arrow_head = list(),
  arrow_fins = list(),
  arrowhead_length = the$arrowhead_length,
  distort = character(0),
  force_arrow = logical(0),
  gradient = list(),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = NA,
  fill = "black",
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
  pattern = list(),
  shade = list(),
  shadow = list(),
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

- center:

  point at center of the arc (default = `ob_point(0,0)`)

- radius:

  distance between center and edge arc (default = 1)

- start:

  start angle. Can be numeric (degrees),
  [degree](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [radian](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [turn](https://wjschne.github.io/ggdiagram/reference/ob_angle.md), or
  named direction (e.g., "northwest", "east", "below", "left"). Defaults
  to 0.

- end:

  end angle Can be numeric (degrees),
  [degree](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [radian](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
  [turn](https://wjschne.github.io/ggdiagram/reference/ob_angle.md), or
  named direction (e.g., "northwest", "east", "below", "left"). Defaults
  to 0.

- label:

  A character, angle, or label object

- label_sloped:

  If TRUE, label runs along arc.

- start_point:

  Specify where arc starts. Overrides `@center`

- end_point:

  Specify where arc ends Overrides `@center`

- n:

  number of points in arc (default = 360)

- type:

  Type of object to drawn. Can be "arc", "wedge", or "segment"

- from_label, to_label:

  the
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  objects the connectors start and end at, if any (one for all, one for
  each, or a list with `NULL` for those whose end is not at a label).
  When the plot is drawn, those ends are cut back to the edge of the
  label's box, which has no size until then.
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  sets them for connectors between labels.

- bend_on_page:

  If `TRUE`, the arc is drawn between its two ends with its bend
  measured on the page, as
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  does. On a plot whose axes differ in scale, an arc is otherwise drawn
  as part of a stretched circle, as it is in the units of the axes. It
  makes no difference in plots made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).
  The arc's properties (e.g., `@midpoint()`) are always those of the arc
  in the units of the axes.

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

  character string for fill color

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

- stroke_color:

  Color of point border line

- stroke_width:

  Stroke width in arrows

- style:

  an
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  object

- x:

  x-coordinate of center point. If specified, overrides x-coordinate of
  `@center`.

- y:

  x-coordinate of center point. If specified, overrides y-coordinate of
  `@center`.

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style object

## Value

ob_arc object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the arc's aesthetic properties

- `@angle_at`:

  A function that finds the angle of the specified point in relation to
  the arc's center

- `@apothem`:

  Distance from center to the chord's midpoint

- `@arc_length`:

  Distance along arc from `start_point` to `end_point`

- `@auto_label`:

  Places an label at the arc's midpoint

- `@bounding_box`:

  A rectangle that contains all the arcs

- `@chord`:

  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  from `start_point` to `end_point`

- `@circle`:

  Circle object associated with the arc object

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggarrow::geom_arrow`](https://teunbrand.github.io/ggarrow/reference/geom_arrow.html).

- `@hatch`:

  Superseded by the `mark` property (see
  [`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md)),
  whose marks stay with the line and keep their size and angle however
  the plot is scaled. `@hatch()` still works, and is useful for marks
  that should grow with the diagram, because its sizes are in the units
  of the plot. A function that puts hatch (tally) marks on arcs. Often
  used to indicate which arcs have the same angle. The `k` parameter
  controls how many hatch marks to display. The `height` parameter is
  the length of each hatch mark (default 0.1), centered on the line. The
  `sep` parameter controls the separation between hatch marks when
  `k > 1`. Additional parameters sent to
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md).

- `@length`:

  The number of arcs in the arc object

- `@midpoint`:

  A function that selects 1 or more midpoints of the ob_arc. The
  `position` argument can be between 0 and 1. Additional arguments are
  passed to
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md).

- `@point_at`:

  A function that finds a point on the arc at the specified angle.

- `@polygon`:

  A tibble containing information to create all the polygon points in an
  arc

- `@sagitta`:

  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
  from `chord` midpoint to `ob_arc` midpoint

- `@set_label_x`:

  A function that sets labels to have the same x coordinate. The
  `position` argument can be between 0 and 1, indicating how far along
  on the first arc the x coordinate is selected. If the `x` argument is
  set, the `position` argument is overridden, and the x-coordinate is
  set directly.

- `@set_label_y`:

  A function that sets labels to have the same y coordinate. The
  `position` argument can be between 0 and 1, indicating how far along
  on the first arc the y coordinate is selected. If the `y` argument is
  set, the `position` argument is overridden, and the y-coordinate is
  set directly.

- `@tangent_at`:

  A function that finds the tangent line at the specified angle.

- `@theta`:

  Interior angle (end - start)

- `@tibble`:

  Gets a
  [tibble::tibble](https://tibble.tidyverse.org/reference/tibble.html)
  or data.frame containing parameters and styles used by
  [`ggarrow::geom_arrow`](https://teunbrand.github.io/ggarrow/reference/geom_arrow.html).

## Examples

``` r
ob_arc(start = degree(0), end = degree(60))
#> ── <ob_arc> 
#> # A tibble: 1 × 8
#>       x     y radius start   end arrowhead_length     n type 
#>   <dbl> <dbl>  <dbl> <dbl> <dbl>            <dbl> <int> <chr>
#> 1     0     0      1     0    60                7   360 arc  
ob_circular_segment(start = degree(120), end = degree(180))
#> ── <ob_arc> 
#> # A tibble: 1 × 9
#>       x     y radius start   end color fill      n type   
#>   <dbl> <dbl>  <dbl> <dbl> <dbl> <chr> <chr> <int> <chr>  
#> 1     0     0      1   120   180 NA    black   360 segment
ob_wedge(start = degree(240), end = degree(300))
#> ── <ob_arc> 
#> # A tibble: 1 × 9
#>       x     y radius start   end color fill      n type 
#>   <dbl> <dbl>  <dbl> <dbl> <dbl> <chr> <chr> <int> <chr>
#> 1     0     0      1   240   300 NA    black   360 wedge
```
