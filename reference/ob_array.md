# Object Arrays

Make an array of shapes along a line, or a grid of shapes in rows and
columns

With `k = c(rows, columns)`, the shapes are laid out in a grid. Each row
runs in the direction `where`, and each new row starts 90 degrees
clockwise from it, so the default (`"east"`) gives rows from left to
right, stacked from top to bottom, as in a matrix. Each shape gets an
`id` of the form `"r{row}c{column}"` (e.g., `"r2c3"`) unless `id` is
given, so a cell can be picked out with `g["r2c3"]` or `g[2, 3]`, a row
with `g[2, ]`, and a column with `g[, 3]`. A label is numbered by row
and column (e.g., X~1,2~).

## Usage

``` r
ob_array(x, k = 2, sep = 1, where = "east", ..., anchor = "center")
```

## Arguments

- x:

  shape

- k:

  number of duplicate shapes to make, or `c(rows, columns)` for a grid

- sep:

  separation distance between shapes: between the edges of neighboring
  shapes (for polygons, between their bounding boxes), or between the
  centers of neighboring points and labels. For a grid,
  `c(between rows, between columns)`, or one value for both.

- where:

  angle or named direction (e.g.,northwest, east, below, left) in which
  the shapes are placed (along each row, in a grid)

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to shape

- anchor:

  bounding box anchor. It comes after `...`, so it must be named in full
  (`anchor = "west"`); a shape's own arguments, such as the `a` of an
  ellipse, go in `...`.

## Value

An array of shapes of the same class as object passed to x

## Methods

`ob_array` is an S7 generic with methods available for the following
classes:

- [`ggdiagram::ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md)

- [`ggdiagram::ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md)

- [`ggdiagram::ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)

- [`ggdiagram::ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md)

- [`ggdiagram::ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md)

- [`ggdiagram::ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)

- [`ggdiagram::ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)

- [`ggdiagram::ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)

- [`ggdiagram::ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)

- [`ggdiagram::ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)

- [`ggdiagram::ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)

- [`ggdiagram::ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)

- [`ggdiagram::ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md)

- [`ggdiagram::ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

## Examples

``` r
ggdiagram() + ob_array(ob_circle(radius = 0.5, label = "X"), k = 4, sep = 0.25)

ggdiagram() + ob_array(ob_rectangle(width = 1, height = 0.5), k = 3, where = "north")

# A grid of 2 rows and 3 columns, with cells picked out by row and column
g <- ob_array(ob_circle(radius = 0.5, label = "X"), k = c(2, 3), sep = 0.5)
g@id
#> [1] "r1c1" "r1c2" "r1c3" "r2c1" "r2c2" "r2c3"
ggdiagram() + g + connect(g[1, 1], g[2, 3])
```
