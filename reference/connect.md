# Arrow connect one shape to another

By default, will create an
[`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
with an arrowhead on the end. If `arc_bend` is specified, an
[`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md) with
an arrowhead will be created instead. If `from_offset` or `to_offset`
are specified, an
[`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
with an arrowhead will be created. If `route` is `"hv"`, `"vh"`,
`"hvh"`, or `"vhv"`, an
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
made of horizontal and vertical legs (an elbow connector) will be
created.

## Usage

``` r
connect(
  from,
  to,
  ...,
  label = character(0),
  label_sloped = logical(0),
  arc_bend = NULL,
  from_offset = NULL,
  to_offset = NULL,
  from_position = NULL,
  to_position = NULL,
  route = c("straight", "hv", "vh", "hvh", "vhv"),
  vertex_radius = numeric(0),
  trunk = FALSE,
  alpha = numeric(0),
  arrow_head = diagram_option("arrowhead"),
  arrow_fins = list(),
  arrowhead_length = diagram_option("arrowhead_length"),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linewidth_fins = numeric(0),
  linewidth_head = numeric(0),
  linetype = numeric(0),
  resect = numeric(0),
  resect_fins = numeric(0),
  resect_head = numeric(0),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  id = character(0)
)

connect_elbow(
  from,
  to,
  ...,
  label = character(0),
  label_sloped = logical(0),
  arc_bend = NULL,
  from_offset = NULL,
  to_offset = NULL,
  from_position = NULL,
  to_position = NULL,
  route = "hv",
  vertex_radius = numeric(0),
  trunk = FALSE,
  alpha = numeric(0),
  arrow_head = diagram_option("arrowhead"),
  arrow_fins = list(),
  arrowhead_length = diagram_option("arrowhead_length"),
  length_head = numeric(0),
  length_fins = numeric(0),
  color = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linewidth_fins = numeric(0),
  linewidth_head = numeric(0),
  linetype = numeric(0),
  resect = numeric(0),
  resect_fins = numeric(0),
  resect_head = numeric(0),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  id = character(0)
)
```

## Arguments

- from, to:

  the objects to connect, each of one of the classes under Methods

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  Arguments passed to
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  (e.g., `distort`, `force_arrow`, or `gradient`), which apply whether
  the connector is a segment, an arc, or a Bezier curve.

- label:

  A character, angle, or label object

- label_sloped:

  A logical value indicating whether the label should be sloped with the
  curve

- arc_bend:

  If specified, the arrow will be an arc with a sagitta sized in
  proportion to the distance between points. The sagitta is the largest
  distance from the arc's chord to the arc itself. Negative values bend
  left. Positive values bend right. 1 and -1 create semi-circles. 0 is
  not allowed; leave it out for a straight connector. If specified, will
  override `from_offset` and `to_offset`.

- from_offset:

  If specified, arrow will be a bezier curve. The `from_offset` is a
  point (ob_point or ob_polar) that is added to `from` to act as a
  control point in the bezier curve.

- to_offset:

  If specified, arrow will be a bezier curve. The `to_offset` is a point
  (ob_point or ob_polar) that is added to `to` to act as a control point
  in the bezier curve.

- from_position, to_position:

  Where the connector meets `from` or `to` when it is a segment, path,
  Bézier curve, or arc (e.g., another connector): a number from 0 (its
  start) to 1 (its end), or one for each. The default is the middle
  (0.5), except that an arc, which has a center, is met at the edge of
  its circle unless a position is given. An arrow to another arrow shows
  moderation, for example. The connector does not follow the line if it
  is moved later.

- route:

  How the connector runs: `"straight"` (the default), or in
  horizontal (h) and vertical (v) legs, as with TikZ's `-|` and `|-`:
  `"hv"` runs horizontally and then vertically, with one corner, `"vh"`
  vertically and then horizontally, `"hvh"` horizontally, vertically
  halfway between the objects, and horizontally again, and `"vhv"`
  vertically, horizontally, and vertically. The route runs between the
  objects' centers (a brace's tip, or a point), and is cut where it
  leaves `from` and enters `to`, so the legs meet the shapes' sides.
  Legs of zero length are dropped, so objects in line give a straight
  connector. Cannot be combined with `arc_bend`, `from_offset`, or
  `to_offset`. Labels on elbow connectors are upright unless
  `label_sloped` is given. On a straight connector, text of up to 5
  characters is level on the line, and longer text slopes above it, and
  is never upside down.

- vertex_radius:

  Corner radius of an elbow connector (a `route` other than
  `"straight"`), in plot units, as for the radius of a circle. Each
  corner becomes a quarter circle, made smaller where a leg is too short
  for it. Empty (the default) or 0 gives square corners. One value, or
  one per connector.

- trunk:

  Do elbow connectors that leave one shape for several, or that go from
  several to one, share a line? If `TRUE`, they turn at the same place,
  what they share is drawn once, and those that merge have one
  arrowhead. The crossbar is halfway between the shape they share and
  the nearest of the others (a third of the way if connectors that
  branch have labels, which need the room). A number between 0 and 1
  puts it closer to the shape they share (e.g., 0.25) or to the others
  (e.g., 0.75). Needs the `route` `"vhv"` or `"hvh"`. A label goes on
  the part that is only its connector's, at its `position` there. With
  `vertex_radius`, corners where another line goes on stay square. If
  the shapes differ in color, the connectors have the color of the shape
  they share. The connectors must all end at different shapes, or all
  start at different ones. In a tree, where both are several, each
  parent has a trunk of its own.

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

  Gets and sets the styles associated with ob_beziers

- id:

  character string to identify object

## Value

An
[`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
or an
[`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
[`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
(or, between shapes, the
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
left when it is cut at their edges), or
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
as described above. It holds no connectors if `from` or `to` holds no
shapes.

## Details

`connect_elbow()` is `connect()` with `route = "hv"`. It takes the other
routes too, e.g., `connect_elbow(a, b, route = "vhv")`.

## Methods

`connect()` is an S7 generic with methods available for the following
classes:

- `from`:
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  [`ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
  [`ob_brace`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md),
  [`ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md),
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
  [`ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md),
  [`ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md),
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  [`ob_function`](https://wjschne.github.io/ggdiagram/reference/ob_function.md),
  [`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
  [`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  [`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md),
  [`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polar`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md),
  [`ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md),
  [`ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

- `to`:
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [`ob_bezier`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  [`ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
  [`ob_brace`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md),
  [`ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md),
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
  [`ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md),
  [`ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md),
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  [`ob_function`](https://wjschne.github.io/ggdiagram/reference/ob_function.md),
  [`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
  [`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  [`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md),
  [`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polar`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [`ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md),
  [`ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

If `color` and `gradient` are not specified, the connector is drawn with
a color gradient from the color of the `from` object to the color of the
`to` object. The color of an object is that of its outline: its `color`,
or black if `color` is not set. If it has no outline (e.g.,
`color = NA`), it is its `fill`, or black if it has no fill either. A
fill that is too pale for a line is made darker, with the same hue,
until its contrast with the page is 4.5 to 1. (The page is white unless
`options(ggdiagram.paper = )` says otherwise.) The color of a label is
the line around its box (`label.color`), or black: its `color` is its
text, and its `fill` a background. If the two colors are identical, no
gradient is used and the connector has that color. The text of a label
has the connector's color (that of the gradient at the label's
`position`), unless the label has a `color` of its own. If that color
would be hard to read on the label's box (or, with no box, on the shape
or page behind it), the text is a darker or lighter version of it. The
box of a label has the color of what is behind it, a filled shape or the
background of the plot's theme, unless the label has a `fill` of its
own.

A connector from or to an
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
runs to the label's point (its `center`, moved by `nudge_x` and
`nudge_y`), and is cut back to the edge of the label's box when the plot
is drawn, because the box has no size until then: its text, font,
padding, and the size of the figure decide it. The labels are kept in
the connector's `from_label` and `to_label`, so its `@p1` and `@p2`, and
a label on it, are at the labels' points, and `resect` is the gap
between the connector and the nearest part of the box.

The bend of an arc (`arc_bend`) is measured on the page, so it looks the
same in any plot. In plots whose axes differ in scale, as in most plots
of data, the
[`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
itself describes an arc in the units of the axes (e.g., its
`@midpoint()`), which is not where the arrow is drawn. Give the arrow a
`label` rather than placing one at a point on the arc.

## Examples

``` r
c1 <- ob_circle(x = 0, label = "A")
c2 <- ob_circle(x = 4, label = "B")
# A segment between the edges of two circles, an arc, and a Bezier curve
# that leaves c1 upward
ggdiagram() +
  c1 +
  c2 +
  connect(c1, c2) +
  connect(c1, c2, arc_bend = 0.5, color = "steelblue") +
  connect(c1, c2, from_offset = ob_polar(degree(90), 2), color = "firebrick")

# Labels, joined at the edges of their boxes: a segment, and elbow
# connectors with square and rounded corners
box <- redefault(
  ob_label,
  fill = "lightblue",
  label.padding = ggplot2::margin(5, 5, 5, 5)
)
start <- box("Start")
step <- box("A much longer step", center = ob_point(0, -1.5))
done <- box("Done", center = ob_point(3, 0))
end <- box("Archive", center = ob_point(1.5, 1.5))
ggdiagram() +
  start + step + done + end +
  connect(start, step) +
  connect_elbow(step, done) +
  connect(done, end, route = "vhv", vertex_radius = 0.2)

# The four elbow routes
routes <- c("hv", "vh", "hvh", "vhv")
from <- ob_circle(ob_point(c(0, 5, 10, 15), 0), radius = 0.8, label = routes)
to <- ob_circle(ob_point(c(3, 8, 13, 18), 3), radius = 0.8)
d <- ggdiagram() + from + to
for (i in 1:4) {
  d <- d + connect(from[i], to[i], route = routes[i])
}
d

# One line that branches to three boxes, and three that merge into one
one <- ob_rectangle(ob_point(0, c(2, -2)), width = 2, height = 0.8, label = c("Invite", "Assess"))
three <- ob_rectangle(ob_point(c(-3, 0, 3), 0), width = 2, height = 0.8, label = 1:3)
ggdiagram() +
  one + three +
  connect(one[1], three, route = "vhv", trunk = TRUE, resect = 1) +
  connect(three, one[2], route = "vhv", trunk = TRUE, resect = 1)

# An arrow that ends on another arrow
effect <- connect(c1, c2)
moderator <- ob_circle(ob_point(2, 3), label = "M")
ggdiagram() +
  c1 + c2 + moderator + effect +
  connect(moderator, effect, to_position = 0.5, resect = 1)
```
