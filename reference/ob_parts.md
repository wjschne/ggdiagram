# A box divided into parts

A rectangle divided into rows or columns, each with its own text, as in
class diagrams, database tables, and flowchart steps with a heading.

## Usage

``` r
ob_parts(
  label,
  center = ob_point(0, 0),
  width = 3,
  height = numeric(0),
  where = "south",
  ratio = numeric(0),
  line_height = 0.4,
  line_pad = 0.3,
  vertex_radius = 0,
  alpha = numeric(0),
  color = character(0),
  fill = character(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  shadow = list(),
  halign = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- label:

  the text of the parts, in order: a character vector or a list. Its
  names are the `id`s of the parts. An element of a list can be an
  [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  for a style of its own, or another list, which divides the part the
  other way.

- center:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at the center of the box

- width, height:

  size of the box. Without a `height`, it is set by the lines of text.

- where:

  direction from each part to the next: `"south"` (or `"below"`),
  `"east"` (`"right"`), `"north"`, `"west"`, or their angles

- ratio:

  the sizes of the parts relative to each other (e.g., `c(1, 3)`). By
  default, rows are sized by their lines of text, and columns are equal.

- line_height:

  height of a line of text, in plot units

- line_pad:

  height added to each part, in plot units

- vertex_radius:

  radius of the corners of the box, in plot units: one number, or named
  corners or sides, as in
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)

- color, fill, linewidth, linetype, alpha:

  style of the parts, one value for all or one for each part

- shadow:

  a shadow under the whole box (see
  [`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md))

- halign:

  alignment of the text: `"left"`, `"center"`, `"right"`, or a number
  from 0 to 1. One value for all parts or one for each.

- style:

  an
  [`ob_style`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  for the parts and their text

- x, y:

  x and y coordinates of the center, which override `center`

- id:

  character string to identify the box

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  other style properties of the parts (e.g., `shade`) or their text
  (e.g., `text.color`, `size`, `fontface`), one value for all parts or
  one for each. `NA` leaves a property of the text unset.

## Value

An
[`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
whose members are the parts

## Parts

The parts are ordinary rectangles
([`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md))
in an
[`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md).
The box is moved, turned, resized, placed, and connected as one, and
each part can be read, changed, and connected on its own by its name
(e.g., `box["name"]@fill <- "gold"` and `connect(box["name"], other)`).

An element of `label` that is a list divides its part the other way:
rows into columns, or columns into rows. A divided part is a group in
the group, so a whole row of a table can be connected, too.

## Sizes

Without a `height`, the box is as tall as its text: `line_height` for
each line, and `line_pad` for each part. Only lines broken with `<br>`
or `"\n"` are counted, because the size of text is not known until it is
drawn. Text wraps to the width of its part, so give a `height` (or
`ratio`) when it takes more lines. Text that does not fit gives a
warning when the plot is drawn.

## See also

[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
for what can be done with the box

## Examples

``` r
animal <- ob_parts(
  c(name = "**Animal**", fields = "name<br>age", methods = "speak()"),
  fill = c("#DEEFEC", NA, NA),
  halign = c("center", "left", "left"),
  vertex_radius = 0.2
)

# Rows divided into columns, and connected by name
visits <- ob_parts(
  list(
    title = "**visits**",
    visit = list("visit_id", "int"),
    animal = list("animal", "chr")
  ),
  x = 6,
  width = 4,
  fill = c("#A41E35", NA, NA),
  text.color = c("white", NA, NA)
)

ggdiagram(font_size = 14) +
  animal +
  visits +
  connect(visits["animal"], animal["name"], resect = 2)
```
