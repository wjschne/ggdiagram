# Stretch, slant, or transform an object in 2 dimensions

`stretch()` scales an object by different amounts in x and y, as TikZ's
`xscale` and `yscale` do, and `slant()` shears it, as `xslant` and
`yslant` do. `transform_shape()` applies any 2 by 2 matrix, as TikZ's
`cm` option does. All of them keep `origin` fixed, and move the object's
label with it. A label transformed on its own (an
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
moves its center and keeps its size and angle, as with
[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
and
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md).

## Usage

``` r
stretch(x, x_scale = 1, y_scale = 1, origin = ob_point(0, 0), ...)

slant(x, x_slant = 0, y_slant = 0, origin = ob_point(0, 0), ...)

transform_shape(x, matrix, origin = ob_point(0, 0), ...)
```

## Arguments

- x:

  object

- x_scale, y_scale:

  how much to stretch the object in x and in y. Not 0.

- origin:

  the point that stays fixed (an
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  or a length 2 numeric vector)

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties of the stretched or slanted object (e.g., `color`)

- x_slant, y_slant:

  how much x changes with y, and y with x

- matrix:

  a 2 by 2 numeric matrix that can be inverted (a nonzero determinant)

## Value

An object of the same class as `x`, or of the class that can draw it
(see Details)

## Details

With `stretch()`, a point at (x, y) from `origin` goes to
(`x_scale * x`, `y_scale * y`). A negative scale also mirrors the
object, so `stretch(x, x_scale = -1)` is the same as
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)
across the vertical line through `origin`. With `slant()`, it goes to
(`x + x_slant * y`, `y + y_slant * x`). With `transform_shape()`, it
goes to `matrix %*% c(x, y)`: `stretch(x, a, b)` is
`transform_shape(x, diag(c(a, b)))`, and `slant(x, s, t)` is
`transform_shape(x, matrix(c(1, t, s, 1), 2))`. To move the object as
well, add a point to the result or use
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md).

A shape keeps its class when the stretched shape is still one of its
kind, and otherwise becomes the class that can draw it:

- Points, lines, segments, polygons, paths, Bezier curves, and labels
  keep their class.

- A circle stays a circle when stretched by the same amount in x and y,
  and otherwise becomes an
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md).

- An ellipse stays an ellipse. A superellipse (`m1` or `m2` not 2) stays
  one when its axes stay at right angles (e.g., an upright one
  stretched), and otherwise becomes an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md).

- A rectangle stays a rectangle when its sides stay at right angles, and
  otherwise becomes an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)
  of its corners.

- A regular polygon, star, or Reuleaux polygon stays one when stretched
  by the same amount in x and y, and otherwise becomes an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md).
  An intercept, which is always upright, also needs a positive
  `y_scale`.

- An arc stays an arc when stretched by the same amount in x and y, and
  otherwise becomes an
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  (or, for a wedge or circular segment, an
  [`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)).

- A function's graph stays an
  [`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
  when its axes stay at right angles, and otherwise becomes an
  [`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md).

When some shapes of an object can keep their class and others cannot,
all of them change, so the result is one object. Rounded corners
(`vertex_radius`) are not stretched, except that a rectangle with its
own radius at each corner is slanted as it is drawn.

The lines of a pattern
([`pattern_lines()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md))
are turned as lines of the shape would be, and a linear shade
([`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md))
keeps its bands parallel to the same parts of the shape. Shadows
([`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md))
are not changed, since the light that casts them does not move.

## See also

[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md),
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)

## Examples

``` r
r <- ob_rectangle(width = 1, height = 1, fill = "steelblue")
cc <- ob_circle(ob_point(3, 0), radius = 0.5, fill = "gold")
ggdiagram() +
  r +
  stretch(r, x_scale = 2, origin = ob_point(0, 2), fill = "firebrick") +
  cc +
  stretch(cc, y_scale = 0.5, origin = ob_point(3, -1.5))


# a slanted square is a parallelogram
ggdiagram() +
  r +
  slant(r, x_slant = 0.5, origin = ob_point(-2, 0), fill = "firebrick")


# any matrix: here a rotation of 30 degrees and a stretch in x
m <- matrix(c(cospi(1 / 6), sinpi(1 / 6), -sinpi(1 / 6), cospi(1 / 6)), 2) %*%
  diag(c(2, 1))
ggdiagram() +
  r +
  transform_shape(r, m, origin = ob_point(2, 0), fill = "firebrick")
```
