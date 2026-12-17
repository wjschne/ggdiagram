# The ob_brace class

A curly brace between two points, for grouping objects (e.g., the
indicators of a latent variable) or marking a span. The tip points to
the left of the direction from `p1` to `p2`, so a brace from (0, 0) to
(2, 0) points up. Swap the points, or give a negative `depth`, to point
it the other way. The tip is in the middle unless `position` moves it.
`curvature` sets how much of the brace is curved rather than straight,
`curvature = 0` makes a square brace, and `pointed = FALSE` removes the
tip, making a bracket.

## Usage

``` r
ob_brace(
  p1 = S7::class_missing,
  p2 = S7::class_missing,
  depth = 0.25,
  position = 0.5,
  curvature = 0.5,
  pointed = TRUE,
  offset = 0,
  radius = NA,
  label = character(0),
  n = 101,
  alpha = numeric(0),
  color = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  xend = numeric(0),
  yend = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- p1:

  starting point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- p2:

  end point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

- depth:

  distance from the line between `p1` and `p2` to the tip. Negative
  values point the brace the other way.

- position:

  where the tip is, from 0 (at `p1`) to 1 (at `p2`). The default, 0.5,
  puts it in the middle.

- curvature:

  the proportion of the brace that is curved, from 0 to 1. The tip
  splits the brace into two sections, each made of two quarter ellipses
  with a straight run between them. `curvature` is the proportion of the
  shorter section that is curved. Ignored where `radius` is a number.

- pointed:

  if `TRUE` (the default), the brace has a tip. If `FALSE`, it is a
  bracket that rises from each end to `depth`; `@tip` and the label are
  then at `depth`, at `position`.

- offset:

  distance to move the brace perpendicular to the line between `p1` and
  `p2`: toward the side the tip points to if positive, away from it if
  negative. `p1` and `p2` are kept as given. Use it to leave a gap
  between a brace and the objects it groups.

- radius:

  the width of each quarter ellipse, in plot units, in place of
  `curvature`. If `NA` (the default), `curvature` sets the width. A
  number keeps the curls the same size whatever the brace's length; for
  quarter circles, use half of `depth` (or all of `depth` for a bracket,
  whose quarter ellipses rise the whole depth). It is cut down to what
  `curvature = 1` gives if the brace is too short for it.

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object, placed beyond the tip

- n:

  Number of points used to draw each brace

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

  a style list

- x:

  overrides the x-coordinate of `p1`

- y:

  overrides the y-coordinate of `p1`

- xend:

  overrides the x-coordinate of `p2`

- yend:

  overrides the y-coordinate of `p2`

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_brace object

## Details

A label with no `center` goes beyond the tip, on the side the brace
points to.
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
starts or ends a connector at the tip.

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the brace's aesthetic properties

- `@bounding_box`:

  A rectangle that contains all the braces

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggplot2::geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html).

- `@length`:

  The number of braces in the object

- `@polygon`:

  A
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  of the points used to draw the braces, with a `group` column for each
  brace

- `@tibble`:

  Gets a
  [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
  containing the end points, depth, position, curvature, whether it is
  pointed, offset, radius, and styles of each brace

- `@tip`:

  The tip of each brace
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))

## Examples

``` r
items <- ob_rectangle(
  center = ob_point(0:2 * 1.5, 0),
  width = 1,
  height = 0.5,
  label = paste0("X", 1:3)
)
# Left to right, so the brace points up
# (offset leaves a gap between the brace and the items)
b_above <- ob_brace(items[1]@northwest, items[3]@northeast, offset = 0.1)
# Right to left, so the brace points down, with a label below its tip
b_below <- ob_brace(
  items[3]@southeast,
  items[1]@southwest,
  offset = 0.1,
  label = "Indicators"
)
latent <- ob_circle(ob_point(1.5, 2), radius = 0.5, label = "F")
ggdiagram() +
  items +
  b_above +
  b_below +
  latent +
  connect(latent, b_above, resect = 1)
```
