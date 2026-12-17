# Reflect an object in 2 dimensions

Mirrors an object across a line, or through a point. Its label moves
with it. A label reflected on its own (an
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
moves its center and keeps its angle, so its text reads as before, as
with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md).

## Usage

``` r
reflect(x, mirror = ob_line(xintercept = 0), ...)
```

## Arguments

- x:

  object

- mirror:

  an
  [`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md)
  (or an
  [`ob_segment`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md),
  for the line through it) to reflect across, or an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  to reflect through. The default is the y-axis (`x = 0`), which mirrors
  left and right.

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties of the reflected object (e.g., `color`)

## Value

an object of the same class as `x`

## Details

Each shape keeps its class: the center of a circle, ellipse, rectangle,
regular polygon, star, or Reuleaux polygon is reflected and its angle
mirrored; the start and end of an arc are mirrored, so its arrows stay
at the same ends; an intercept
([`ob_intercept()`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md))
moves but stays upright, as it always is; a brace points to the other
side; a function's graph is turned and flipped (`y_scale` changes sign).
Reflection through a point is the same as a rotation of 180 degrees
about it.

## See also

[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)

## Examples

``` r
p <- ob_polygon(ob_point(c(1, 3, 2), c(0, 0, 2)), fill = "steelblue")
m <- ob_line(slope = 1, intercept = -2)
ggdiagram() +
  m +
  p +
  reflect(p, m, fill = "firebrick")


# an arc and its arrow, mirrored left and right
a <- ob_arc(ob_point(2, 0), start = 0, end = 120, arrow_head = arrowhead())
ggdiagram() + a + reflect(a, color = "firebrick")
```
