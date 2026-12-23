# Marks on lines

Marks drawn across or on a line, as in TikZ's `decorations.markings`
library. Give one to the `mark` property of segments, arcs, paths,
Bézier curves, and functions, to
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md),
or to
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).

## Usage

``` r
mark_ticks(
  k = 1,
  height = 3,
  sep = 1.2,
  position = 0.5,
  color = NULL,
  linewidth = NULL
)

mark_slash(
  k = 1,
  height = 4,
  sep = 1.2,
  angle = 60,
  position = 0.5,
  color = NULL,
  linewidth = NULL
)

mark_cross(size = 2.5, position = 0.5, color = NULL, linewidth = NULL)

mark_chevron(
  k = 1,
  size = 2.5,
  sep = 1.2,
  position = 0.5,
  color = NULL,
  linewidth = NULL
)

mark_dot(size = 2, position = 0.5, color = NULL)
```

## Arguments

- k:

  The number of marks at each position

- height:

  The length of each tick, in mm, centered on the line

- sep:

  The space between marks at the same position, in mm along the line

- position:

  Where the marks go, as fractions of the length of the line, from 0
  (its start) to 1 (its end)

- color:

  The color of the marks. The default is the line's color.

- linewidth:

  The width of the marks' lines. The default is that of the line.

- angle:

  The angle between a slash and the line, in degrees or made with
  [`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)

- size:

  The height of the mark, in mm. For a dot, its diameter.

## Value

A mark, to give to the `mark` property of a line

## Details

- `mark_ticks()` makes short lines across the line. In geometry figures,
  lines with the same number of ticks have the same length.

- `mark_slash()` makes slanted ticks (e.g., for a path that is blocked).

- `mark_cross()` makes a cross.

- `mark_chevron()` makes open arrowheads that point along the line. In
  geometry figures, they show which lines are parallel.

- `mark_dot()` makes a filled dot.

The name of a mark is the same as the mark with its defaults:
`mark = "slash"` is `mark = mark_slash()`.

A mark belongs to its line, so it stays with the line when the line is
moved, turned, mirrored, or joined with others. It is turned to the
direction in which the line is drawn, and its size is in mm, so it looks
the same however the plot is scaled. `position` is a fraction of the
part of the line that is drawn, so a mark at 0.5 is in the middle of a
connector that stops at the edge of a label. A function that is drawn in
pieces (e.g., `1 / x`) has the marks on each piece.

To give each line in an object its own mark, use a list:
`mark = list(mark_ticks(1), mark_ticks(2), NULL)`. `NULL` is no mark.

## Examples

``` r
p <- ob_point(c(0, 2, 4), c(0, 3, 0))
ggdiagram() +
  ob_segment(p, mark = mark_ticks(2)) +
  connect(p[1], p[3], mark = mark_slash(position = c(0.3, 0.7)))
```
