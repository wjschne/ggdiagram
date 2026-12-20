# ob_line class

Creates a line

## Usage

``` r
ob_line(
  slope = numeric(0),
  intercept = numeric(0),
  xintercept = numeric(0),
  a = numeric(0),
  b = numeric(0),
  c = numeric(0),
  alpha = numeric(0),
  color = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  style = S7::class_missing,
  id = character(0),
  ...
)
```

## Arguments

- slope:

  coefficient in y = slope \* x + intercept. If `slope` is given without
  `intercept`, the line passes through the origin, or through
  (`xintercept`, 0) when `xintercept` is given. *Read-only after
  creation.*

- intercept:

  value of y when x is 0. If `intercept` is given without `slope`, the
  line is horizontal. *Read-only after creation.*

- xintercept:

  value of x when y is 0. Given alone, it makes a vertical line.
  *Read-only after creation.*

- a:

  coefficient in general form: a \* x + b \* y + c = 0. Give `a`, `b`,
  and `c` together.

- b:

  coefficient in general form: a \* x + b \* y + c = 0

- c:

  constant in general form: a \* x + b \* y + c = 0

- alpha:

  numeric value for alpha transparency

- color:

  character string for color

- lineend:

  Line end style (round, butt, square).

- linejoin:

  Line join style (round, mitre, bevel).

- linewidth:

  Width of lines

- linetype:

  type of lines

- style:

  an
  [ob_style](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
  object

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_line object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the circle's aesthetic properties

- `@angle`:

  The angle of the line

- `@equation`:

  Returns a character string with the equation for the line

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggplot2::geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html).

- `@length`:

  The number of lines in the line object

- `@point_at_x`:

  A function that finds the point on each line where x is equal to the
  `x` argument

- `@point_at_y`:

  A function that finds the point on each line where y is equal to the
  `y` argument

- `@projection`:

  A function that returns the projected point from the point object
  specified in `p`

- `@tibble`:

  Returns a tibble (data frame) with object parameters, one row for each
  line in the line object

## Examples

``` r
l1 <- ob_line(slope = 0.5, intercept = 1)
# A vertical line
l2 <- ob_line(xintercept = 2)
ggdiagram() + l1 + l2 + intersection(l1, l2)

# In general form, a * x + b * y + c = 0
ob_line(a = 1, b = 2, c = -4)@slope
#> [1] -0.5
```
