# ob_style class

ob_style class

## Usage

``` r
ob_style(
  id = character(0),
  alpha = numeric(0),
  angle = numeric(0),
  arrow_head = list(),
  arrow_fins = list(),
  arrow_mid = list(),
  color = character(0),
  distort = character(0),
  family = character(0),
  fill = character(0),
  fontface = character(0),
  force_arrow = logical(0),
  gradient = list(),
  hjust = numeric(0),
  justify = numeric(0),
  label.color = character(0),
  label.margin = list(),
  label.padding = list(),
  label.r = numeric(0),
  label.size = numeric(0),
  arrowhead_length = numeric(0),
  length_head = numeric(0),
  length_fins = numeric(0),
  length_mid = numeric(0),
  lineend = numeric(0),
  lineheight = numeric(0),
  linejoin = numeric(0),
  linewidth_fins = numeric(0),
  linewidth_head = numeric(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  mark = list(),
  n = numeric(0),
  nudge_x = numeric(0),
  nudge_y = numeric(0),
  pattern = list(),
  polar_just = numeric(0),
  resect = numeric(0),
  resect_fins = numeric(0),
  resect_head = numeric(0),
  shade = list(),
  shadow = list(),
  shape = numeric(0),
  size = numeric(0),
  size.unit = numeric(0),
  straight = logical(0),
  stroke = numeric(0),
  stroke_color = character(0),
  stroke_width = numeric(0),
  text.color = character(0),
  vjust = numeric(0),
  halign = numeric(0),
  valign = numeric(0),
  text_width = numeric(0),
  center_letters = logical(0),
  ...
)
```

## Arguments

- id:

  character string to identify object

- alpha:

  numeric value for alpha transparency

- angle:

  angle of text

- arrow_head:

  A 2-column matrix of polygon points

- arrow_fins:

  A 2-column matrix of polygon points

- arrow_mid:

  A 2-column matrix of polygon points

- color:

  character string for color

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

- family:

  font family

- fill:

  character string for fill color

- fontface:

  Can be plain, bold, italic, or bold.italic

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

- hjust:

  horizontal justification. 0 means left justified, 1 means right
  justified, 0.5 means horizontally centered

- justify:

  A numeric(1) between 0 and 1 to control where the arrows should be
  drawn relative to the path's endpoints. A value of 0 sets the arrow's
  tips at the path's end, whereas a value of 1 sets the arrow's base at
  the path's end. From ggarrow.

- label.color:

  Color of label outline.

- label.margin:

  Amount of distance around label. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) vector of length four.
  Usually created with
  [`ggplot2::margin`](https://ggplot2.tidyverse.org/reference/element.html).

- label.padding:

  Amount of padding around label. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) vector of length four.
  Usually created with
  [`ggplot2::margin`](https://ggplot2.tidyverse.org/reference/element.html).

- label.r:

  Radius of rounded corners. Defaults to 0.15 lines.

- label.size:

  Width of label outline.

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

- length_mid:

  Determines the size of the middle arrows. Numeric values set the
  ornament size relative to the linewidth. A
  [grid::unit](https://rdrr.io/r/grid/unit.html) value sets the ornament
  size in an absolute manner. From ggarrow.

- lineend:

  Line end style (round, butt, square).

- lineheight:

  Height of line of text

- linejoin:

  Line join style (round, mitre, bevel).

- linewidth_fins:

  Line width for arrow fins

- linewidth_head:

  Line width for arrow fins

- linewidth:

  Width of lines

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

- n:

  Number of points in a polygon, circle, arc, or ellipse

- nudge_x:

  Horizontal adjustment to nudge labels by.

- nudge_y:

  Vertical adjustment to nudge labels by.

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

- polar_just:

  an angle, polar point, or point that alters hjust and vjust (polar
  polar_just not stored in style). A number is read as degrees.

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

- shape:

  Point shape type. Can be specified with an integer (between 0 and 25),
  a single character (which uses that character as the plotting symbol),
  a . to draw the smallest rectangle that is visible (i.e., about one
  pixel), an NA to draw nothing, or a mapping to a discrete variable.

- size:

  numeric size

- size.unit:

  How the size aesthetic is interpreted: as points (`"pt"`), millimeters
  (`"mm"`), centimeters (`"cm"`), inches (`"in"`), or picas (`"pc"`).

- straight:

  logical. If TRUE, make bzpath label text straight instead of curved.

- stroke:

  Width of point border line

- stroke_color:

  Color of point border line

- stroke_width:

  Stroke width in arrows

- text.color:

  Color of label text.

- vjust:

  vertical justification. 0 means bottom aligned, 1 means top aligned,
  0.5 means vertically centered

- halign:

  Alignment of the lines of a label's text within its box: 0 (or
  `"left"`), 0.5 (or `"center"`), or 1 (or `"right"`). If not set, it
  follows `hjust`.

- valign:

  Where the text of a shape's label goes: 1 (or `"top"`), 0.5 (or
  `"middle"`), or 0 (or `"bottom"`). The text starts just inside the top
  (or bottom) edge of the shape, or as near to it as the shape has room
  for text that wide (e.g., in a circle). With a `text_width` of `Inf`,
  `halign` puts it in a corner. For labels with the `same_height`, it
  sets where the text goes in the extra height. If not set, the text is
  centered on the label's position. It has no effect on other labels.

- text_width:

  Width of a label's text in plot units. Longer text wraps to more
  lines, at spaces, and the padding is added around it. The font size
  does not depend on the size of the figure, so the same text takes more
  lines in a smaller figure. If not set (or `NA`), text is not wrapped.
  `Inf` makes the label of a shape as wide as the shape has room for:
  its box, with its padding and margin, is the widest that fits inside
  the outline around the label's position, at about 70% (`sqrt(0.5)`) of
  the shape's height there. That is the whole width of a rectangle and
  the square inside a circle. For a turned shape, give the label the
  same `angle`. A label that is not inside a closed shape (e.g., on a
  segment or an arc, or on its own) is not wrapped by `Inf`. Not used by
  text set along a curve. In a plot made with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md),
  there is a warning when the plot is drawn if text with a `text_width`
  of `Inf` does not fit inside its shape.

- center_letters:

  If `TRUE`, a label's text is centered up and down on the letters it
  has, subscripts and superscripts included. If not set, it is centered
  on the height of the font, whatever its letters, so numbers and
  capitals sit a little high, and text with letters or subscripts below
  the line (e.g., "age") a little low. It suits symbols and numbers in
  small shapes. Labels in a row (e.g., "Home" and "age") no longer share
  a baseline with it. The label's box stays where it is. Not used by
  text set along a curve.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  `colour`, `label.colour`, `text.colour`, and `stroke_colour` as other
  spellings of the color properties. Other names are ignored with a
  warning, so that a misspelled or renamed argument (e.g., `radius` for
  `vertex_radius` in
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md))
  does not fail silently. Constructors pass their own `...` here, so
  they warn too.

## Value

ob_style object

A style with an `id` for each of several styles is a set of named
styles: `[` chooses some of them by id or position, and
[`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
splits it into one style for each id. A property with one value for each
id is split among them; any other (e.g., one `linewidth`) goes to each.

## Examples

``` r
my_style <- ob_style(color = "steelblue", linewidth = 1.5, fill = "lightblue")
ggdiagram() +
  ob_circle(style = my_style) +
  ob_rectangle(x = 3, style = my_style) +
  # Arguments win over the style
  ob_circle(x = 6, style = my_style, fill = "white")


# a set of named styles
roles <- ob_style(
  id = c("input", "output"),
  fill = c("#DEEFEC", "#FFF2E8"),
  linewidth = 1
)
ggdiagram() +
  ob_circle(style = roles["input"]) +
  ob_circle(x = 3, style = roles["output"])

unbind(roles)
#> [[1]]
#> 
#> ── <ggdiagram::ob_style> ───────────────────────────────────────────────────────
#> @ id       : chr "input"
#> @ fill     : chr "#DEEFEC"
#> @ linewidth: num 1
#> 
#> 
#> [[2]]
#> 
#> ── <ggdiagram::ob_style> ───────────────────────────────────────────────────────
#> @ id       : chr "output"
#> @ fill     : chr "#FFF2E8"
#> @ linewidth: num 1
#> 
#> 
```
