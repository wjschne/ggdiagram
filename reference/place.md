# Place an object a specified distance from another object

Moves `x` so that it is `sep` from `from`, in the direction `where`.

## Usage

``` r
place(x, from, where = "right", sep = 1, ...)
```

## Arguments

- x:

  the object to place, of one of the classes under Methods

- from:

  the object that `x` is placed in relation to, of one of the classes
  under Methods

- where:

  named direction, angle, or number (degrees)

- sep:

  separation distance

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  Arguments passed to
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)

## Value

object of same class as `x`. It holds no shapes if `x` or `from` holds
none.

## Details

A label
([`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
can be placed beside a point, another label, or a shape, as TikZ's
`label=` option does. Beside a shape, it goes `sep` beyond the point of
the shape's edge in the direction `where`; beside a point or a label,
`sep` from its center. Its `hjust` and `vjust` are set so that the text
lies on the far side: centered above or below, beside on the left or
right, and with a corner toward the object on the diagonals.

Not every pair of classes under Methods has a method: only a label can
be placed beside a label, and an
[`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md)
only beside an
[`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
or an
[`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md).

## Methods

`place()` is an S7 generic with methods available for the following
classes:

- `x`:
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [`ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
  [`ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md),
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
  [`ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md),
  [`ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md),
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  [`ob_graph`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md),
  [`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
  [`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  [`ob_latex`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md),
  [`ob_line`](https://wjschne.github.io/ggdiagram/reference/ob_line.md),
  [`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_path_diagram`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md),
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polar`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  [`ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md),
  [`ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

- `from`:
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  [`ob_block_arrow`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md),
  [`ob_callout`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md),
  [`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
  [`ob_cloud`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md),
  [`ob_cylinder`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md),
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  [`ob_group`](https://wjschne.github.io/ggdiagram/reference/ob_group.md),
  [`ob_intercept`](https://wjschne.github.io/ggdiagram/reference/ob_intercept.md),
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md),
  [`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md),
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polar`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
  [`ob_polygon`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md),
  [`ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_reuleaux`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md),
  [`ob_star`](https://wjschne.github.io/ggdiagram/reference/ob_star.md),
  [`ob_trapezoid`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)

## Examples

``` r
a <- ob_circle(radius = 1, label = "A")
b <- place(ob_circle(radius = 0.5, label = "B"), a, where = "east", sep = 1)
c3 <- place(ob_rectangle(width = 1, height = 0.5, label = "C"), a, where = "south")
ggdiagram() + a + b + c3 + connect(a, b) + connect(a, c3)

# Labels beside a shape
r <- ob_rectangle(width = 3, height = 1.5)
ggdiagram() +
  r +
  place(ob_label("Stage 1"), r, where = "north", sep = 0.1) +
  place(ob_label("note"), r, where = 30, sep = 0.1) +
  place(ob_label(c("in", "out")), r, where = c("west", "east"), sep = 0.1)
```
