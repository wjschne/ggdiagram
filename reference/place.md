# Place an object a specified distance from another object

Place an object a specified distance from another object

## Usage

``` r
place(x, from, where = "right", sep = 1, ...)
```

## Arguments

- x:

  shape object

- from:

  shape that x is placed in relation to

- where:

  named direction, angle, or number (degrees)

- sep:

  separation distance

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  Arguments passed to
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)

## Value

object of same class as `x`

## Details

A label
([`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md))
can be placed beside a point, another label, or a shape, as TikZ's
`label=` option does. Beside a shape, it goes `sep` beyond the point of
the shape's edge in the direction `where`; beside a point or a label,
`sep` from its center. Its `hjust` and `vjust` are set so that the text
lies on the far side: centered above or below, beside on the left or
right, and with a corner toward the object on the diagonals.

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
