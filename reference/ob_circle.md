# ob_circle class

ob_circle class

## Usage

``` r
ob_circle(
  center = ob_point(0, 0),
  radius = 1,
  fit = NULL,
  fit_sep = 0.25,
  label = character(0),
  alpha = numeric(0),
  color = character(0),
  fill = character(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  pattern = list(),
  shade = list(),
  shadow = list(),
  n = numeric(0),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- center:

  Point at center of the circle

- radius:

  Distance between center and edge circle

- fit:

  an object, an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md),
  or a list of objects to draw the shape around. The shape is centered
  on their bounding box, grown by `fit_sep` on every side, and sets its
  own center and size (a radius reaching its corners), so it cannot be
  given with `center`, `radius`, `x`, or `y`. Labels count as their
  centers. *Used when the object is made, not kept as a property.*

- fit_sep:

  with `fit`, the padding between the objects' bounding box and the box
  whose corners the circle passes through. Defaults to 0.25.

- label:

  A character, angle, or label object

- alpha:

  numeric value for alpha transparency

- color:

  character string for color

- fill:

  character string for fill color

- linewidth:

  Width of lines

- linetype:

  type of lines

- pattern:

  Lines or dots drawn over a shape's fill, made with
  [`pattern_lines()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md),
  [`pattern_crosshatch()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md),
  or
  [`pattern_dots()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
  (or a list of them, one per object). The name of a pattern (`"lines"`,
  `"crosshatch"`, or `"dots"`) makes that pattern with its defaults.
  Used by the same shapes as `shade`. Requires a graphics device that
  supports clipping paths (e.g., ragg, svg, pdf).

- shade:

  A color gradient that fills a shape in place of `fill`, made with
  [`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  or
  [`shade_radial()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
  (or a list of them, one per object). A character vector of colors is
  the same as `shade_linear(colors)`. Used by circles, ellipses,
  rectangles, polygons, regular polygons, stars, Reuleaux polygons,
  intercepts, wedges, and circular segments (not by arcs drawn as
  lines). Requires a graphics device that supports gradients (e.g.,
  ragg, svg, pdf).

- shadow:

  A shadow drawn under a shape, made with
  [`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md)
  (or a list of them, one per object). `TRUE` makes a drop shadow with
  the defaults. Used by the same shapes as `shade`.

- n:

  Number of points in circle (default = 360)

- style:

  An ob_style object

- x:

  x-coordinate of center point. If specified, overrides x-coordinate of
  `@center`.

- y:

  x-coordinate of center point. If specified, overrides y-coordinate of
  `@center`.

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style object

## Value

ob_circle object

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

- `@angle_at`:

  A function that finds the angle of the specified point in relation to
  the circle's center

- `@arc`:

  A function that creates an arc object with the same center as the
  circle object. Must specify the `start` angle and the `end` angle. In
  addition, any of the parameters of `ob_arc` can be applied.

- `@area`:

  area of the circle

- `@bounding_box`:

  A rectangle that contains all the circles

- `@circumference`:

  Circumference of the circle

- `@diameter`:

  The diameter of the circle

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggforce::geom_circle`](https://ggforce.data-imaginist.com/reference/geom_circle.html).

- `@length`:

  The number of circles in the circle object

- `@normal_at`:

  A function that finds a point that is perpendicular from the circle
  and at a specified distance

- `@point_at`:

  A function that finds a point on the circle at the specified angle

- `@polar_line_at`:

  A function that creates an `ob_line` that passes through the circle's
  center and the point specified in `x`

- `@polygon`:

  A tibble containing information to create all the polygon points in a
  circle

- `@tangent_at`:

  A function that finds the tangent line at the specified angle

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_circle`](https://ggforce.data-imaginist.com/reference/geom_circle.html)

- `@east`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at rightmost point of circle

- `@north`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at highest point of circle

- `@west`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at leftmost point of circle

- `@south`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at lowest point of circle

- `@northeast`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at top-right point of circle

- `@northwest`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at top-left point of circle

- `@southwest`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at bottom-left point of circle

- `@southeast`:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at bottom-right point of circle

## Examples

``` r
# specify center point and radius
ob_circle(center = ob_point(0,0), radius = 6)
#> ── <ob_circle> 
#> # A tibble: 1 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     0     0     6

# a circle around a group of points
p <- ob_point(c(0, 1, 2), c(0, 1, 0))
ggdiagram() + p + ob_circle(fit = p, fit_sep = 0)
```
