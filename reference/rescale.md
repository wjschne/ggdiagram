# Rescale an object in 2 dimensions

Scales an object's size and its distance from `origin`, which stays
fixed. Its label moves with it. A label rescaled on its own (an
[`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
moves its center and keeps its font size. The `text_width` of a label,
which is in plot units, is rescaled.

## Usage

``` r
rescale(x, scale = 1, origin = ob_point(0, 0), ...)
```

## Arguments

- x:

  object

- scale:

  numeric value by which the object is rescaled

- origin:

  length 2 vector or point from which scaling occurs

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties of the rescaled object (e.g., `color`)

## Value

shape object

## Examples

``` r
r <- ob_rectangle(width = 2, height = 1, fill = NA, color = "black")
# Twice as large, scaled from the origin
r2 <- rescale(r, scale = 2, color = "red")
ggdiagram() + r + r2
```
