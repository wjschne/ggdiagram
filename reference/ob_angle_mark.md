# Mark the angle between two lines

Draws an arc across an angle, or a small square in a right angle, as in
geometry figures. The angle is given by three points, with the vertex in
the middle, or by two segments.

## Usage

``` r
ob_angle_mark(
  p1,
  vertex,
  p2 = NULL,
  radius = NULL,
  label = character(0),
  digits = 0,
  reflex = FALSE,
  square = TRUE,
  style = S7::class_missing,
  ...
)
```

## Arguments

- p1:

  a point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  on the first side of the angle, or the first of two segments
  ([`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md))

- vertex:

  the point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  where the sides meet, or the second segment

- p2:

  a point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  on the second side. Not used with segments.

- radius:

  distance from the vertex to the mark. The corner of a square is this
  far from the vertex. The default is a quarter of the length of the
  shortest side of any angle in the call.

- label:

  a character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object, placed just outside the mark, with no box behind it unless it
  has a `fill`. `TRUE` writes the size of each angle in degrees, except
  in squares, which already say it.

- digits:

  the number of decimal places when `label` is `TRUE`

- reflex:

  if `TRUE`, marks the way around that is more than 180 degrees. The
  default, `FALSE`, marks the way that is less.

- square:

  if `TRUE` (the default), right angles get a square. If `FALSE`, they
  get an arc, as other angles do.

- style:

  an
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  object. Properties in `...` override it.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  (e.g., `color`, `linewidth`, `arrow_head`, or `id`). The mark runs
  from the first side to the second.

## Value

An [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
with one path for each angle

## Details

With two segments, the vertex is where the segments (or the lines they
lie on) cross. Each side of the angle runs from the vertex toward the
segment's `p2`, or toward its `p1` if the vertex is at `p2`.

All the marks made in one call have the same radius unless `radius` has
several values. To mark equal angles, use
[`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md)
(e.g., `mark = mark_ticks(2)`). To shade an angle, use
[`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md).

A mark is an
[`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md),
so it can be moved, turned, and mirrored. The text of its label stays on
the side of the label's point where it started, so to turn a figure with
labels, turn its points first, and then mark its angles.

## Examples

``` r
# The angles of a triangle, each between the corners before and after it
p <- ob_point(c(0, 6, 0), c(0, 0, 3.6))
ggdiagram(font_size = 14) +
  ob_polygon(p, fill = NA) +
  ob_angle_mark(p[c(3, 1, 2)], p, p[c(2, 3, 1)], label = TRUE)


# The angle between two segments
s1 <- ob_segment(ob_point(0, 0), ob_point(5, 0))
s2 <- ob_segment(ob_point(0, 0), ob_point(4, 3))
ggdiagram(font_size = 14) +
  s1 +
  s2 +
  ob_angle_mark(s1, s2, label = "\u03b8")
```
