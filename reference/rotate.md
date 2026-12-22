# Rotate an object in 2 dimensions

Turns an object about `origin`. Its label moves with it. A label rotated
on its own (an
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
moves its center and keeps its angle, so its text reads as before.

## Usage

``` r
rotate(x, theta, ..., origin = ob_point(0, 0))
```

## Arguments

- x:

  an object of one of the classes under Methods

- theta:

  angle

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

- origin:

  length 2 vector or point about which rotation occurs

## Value

shape object

## Methods

`rotate()` is an S7 generic with methods available for the following
classes:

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

## Examples

``` r
r <- ob_rectangle(x = 2, width = 2, height = 1)
ggdiagram() +
  r +
  rotate(r, degree(45), fill = "steelblue") +
  rotate(r, degree(90), origin = r@center, fill = "firebrick")
```
