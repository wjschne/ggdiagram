# ob_label class

ob_label class

## Usage

``` r
ob_label(
  label = character(0),
  center = S7::class_missing,
  angle = numeric(0),
  plot_point = FALSE,
  position = NA_real_,
  sloped = logical(0),
  spacing = numeric(0),
  same_width = FALSE,
  same_height = FALSE,
  size_group = list(),
  alpha = numeric(0),
  color = character(0),
  family = character(0),
  fill = character(0),
  fontface = character(0),
  hjust = numeric(0),
  label.color = character(0),
  label.margin = list(),
  label.padding = list(),
  label.r = numeric(0),
  label.size = numeric(0),
  lineheight = numeric(0),
  polar_just = numeric(0),
  nudge_x = numeric(0),
  nudge_y = numeric(0),
  size = numeric(0),
  straight = logical(0),
  text.color = character(0),
  vjust = numeric(0),
  halign = numeric(0),
  valign = numeric(0),
  text_width = numeric(0),
  center_letters = logical(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- label:

  text label

- center:

  [ob_point](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  indicating the center of the label. The label of a shape with a center
  (e.g., the `label` of
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md))
  goes at the center of the shape, with a warning if it has another
  `center` of its own.

- angle:

  angle of text

- plot_point:

  plot center
  [ob_point](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  (default = FALSE)

- position:

  position (0 to 1). Used to position a label on an
  [ob_segment](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [ob_arc](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [ob_path](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  or
  [ob_bezier](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
  that is not given a `center`. `NA` (the default) means the middle of
  what is seen of it: if it has an arrowhead at one end, the label is
  moved away from the head when the figure is drawn, by half of the
  head's length. Use 0.5 for the middle of the whole arrow, head
  included.

- sloped:

  If `TRUE`, the label of a line (an
  [ob_segment](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  [ob_arc](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [ob_path](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
  [ob_bezier](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md),
  or
  [ob_function](https://wjschne.github.io/ggdiagram/reference/ob_function.md))
  slopes with it; if `FALSE`, it is level. `NA`, or no value, leaves it
  to the line's `label_sloped`. It has no effect on other labels.

- spacing:

  letter spacing for labels used with ob_path and ob_bezier

- same_width, same_height:

  If `TRUE`, the boxes of the labels are all as wide (or as tall) as the
  largest of them, so that a column of boxes lines up. The size is
  worked out when the plot is drawn, connectors end at the edges of the
  boxes, and `halign` sets where the text goes in the extra width. A
  label taken from the others (e.g., `x[1]`) keeps the size it has among
  them. To give labels made separately the same size, bind them:
  `bind(list(a, b))`. Labels with a `text_width` are left as they are.

- size_group:

  The labels that each label shares its size with, set when labels are
  taken from an `ob_label` with `[`. It is not meant to be set by hand.

- alpha:

  numeric value for alpha transparency

- color:

  character string for color

- family:

  font family

- fill:

  character string for fill color

- fontface:

  Can be plain, bold, italic, or bold.italic

- hjust:

  horizontal justification. 0 means left justified, 1 means right
  justified, 0.5 means horizontally centered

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

- lineheight:

  Height of line of text

- polar_just:

  an angle, polar point, or point that alters hjust and vjust (polar
  polar_just not stored in style). A number is read as degrees.

- nudge_x:

  Horizontal adjustment to nudge labels by.

- nudge_y:

  Vertical adjustment to nudge labels by.

- size:

  numeric size

- straight:

  logical. If TRUE, make bzpath label text straight instead of curved.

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

- style:

  a style list

- x:

  x-coordinate of center point. If specified, overrides x-coordinate of
  `@center`

- y:

  x-coordinate of center point. If specified, overrides y-coordinate of
  `@center`

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_label object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the label's aesthetic properties

- `@auto_label`:

  Places a label of the xy coordinates (e.g., `(0, 1)`)

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggtext::geom_richtext`](https://wilkelab.org/ggtext/reference/geom_richtext.html).

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggtext::geom_richtext`](https://wilkelab.org/ggtext/reference/geom_richtext.html)

- `@xy`:

  Gets a 2-column matrix of the x and y coordinates of the label's
  `center`

## Examples

``` r
ggdiagram() + ob_label("Hello", size = 20, color = "steelblue")

# Several labels, with markdown
ggdiagram() +
  ob_label(
    c("*x*<sub>1</sub>", "*x*<sub>2</sub>", "**bold**"),
    center = ob_point(0:2, 0)
  )

# Text wrapped to a width in plot units
ggdiagram() +
  ob_rectangle(
    width = 3,
    height = 2,
    label = ob_label(
      "Send the *revised* form to the **review** committee",
      text_width = 2.6,
      halign = 0
    )
  )

# Text wrapped to the room in its shape
ggdiagram() +
  ob_circle(
    radius = 1.5,
    label = ob_label("Send the form to the review committee", text_width = Inf)
  )

# Headings that line up at the tops of their shapes
ggdiagram() +
  ob_rectangle(
    center = ob_point(c(0, 3.5), 0),
    width = 3,
    height = 2,
    label = ob_label(
      c("**Screen**<br>By phone", "**Assess**<br>In two sessions, a week apart"),
      text_width = Inf,
      valign = "top"
    )
  )

# Boxes with the same width
steps <- ob_label(
  c("Start", "A much longer step", "Done"),
  center = ob_point(0, c(2, 1, 0)),
  fill = "lightblue",
  same_width = TRUE
)
ggdiagram() + steps + connect(steps[1:2], steps[2:3])
```
