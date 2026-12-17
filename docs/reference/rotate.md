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

  object

- theta:

  angle

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

- origin:

  length 2 vector or point about which rotation occurs

## Value

shape object

## Examples

``` r
r <- ob_rectangle(x = 2, width = 2, height = 1)
ggdiagram() +
  r +
  rotate(r, degree(45), fill = "steelblue") +
  rotate(r, degree(90), origin = r@center, fill = "firebrick")
```
