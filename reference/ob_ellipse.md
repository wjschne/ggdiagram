# ob_ellipse class

Makes ellipses and superellipses

## Usage

``` r
ob_ellipse(
  center = ob_point(0, 0),
  a = 1,
  b = a,
  angle = 0,
  m1 = numeric(0),
  m2 = numeric(0),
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

  point at center of ellipse.

- a:

  distance of semi-major axis.

- b:

  distance of semi-minor axis.

- angle:

  ellipse rotation.

- m1:

  exponent of semi-major axis. Controls roundedness of superellipse

- m2:

  exponent of semi-minor axis. By default equal to `m1`. If different,
  some functions may not work as expected (e.g., `point_at`).

- fit:

  an object, an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md),
  or a list of objects to draw the shape around. The shape is centered
  on their bounding box, grown by `fit_sep` on every side, and sets its
  own center and size (`a` and `b`, in the box's proportions, passing
  through its corners, also for superellipses), so it cannot be given
  with `center`, `a`, `b`, `x`, `y`, or an `angle`. Labels count as
  their centers. *Used when the object is made, not kept as a property.*

- fit_sep:

  with `fit`, the padding between the objects' bounding box and the box
  the ellipse passes through at its corners. Defaults to 0.25.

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

  number of points in ellipse (default = 360).

- style:

  gets and sets style parameters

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

ob_ellipse object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@aesthetics`:

  A list of information about the object's aesthetic properties

- `@angle_at`:

  A function that finds the angle of the specified point in relation to
  the ellipse's center

- `@area`:

  area of the ellipse

- `@bounding_box`:

  a rectangle that contains all the ellipses

- `@focus_1`:

  left focus point of the ellipse

- `@focus_2`:

  right focus point of the ellipse

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggforce::geom_ellipse`](https://ggforce.data-imaginist.com/reference/geom_ellipse.html).

- `@length`:

  Gets the number of ellipses

- `@normal_at`:

  A function that finds a point perpendicular to the ellipse at angle
  `theta` at the specified `distance`. The `definitional` parameter is
  passed to the `point_at` function. If a point is supplied instead of
  an angle, the point is projected onto the ellipse and then the normal
  is calculated found from the projected point.

- `@perimeter`:

  returns the ellipse's perimeter

- `@point_at`:

  A function that finds a point on the ellipse at an angle `theta`. If
  `definitional` is `FALSE` (default), then `theta` is interpreted as an
  angle. If `TRUE`, then `theta` is the parameter in the definition of
  the ellipse in polar coordinates.

- `@polar_line_at`:

  A function that creates an `ob_line` that passes through the ellipse's
  center and the point specified in `x`.

- `@polygon`:

  a tibble containing information to create all the polygon points in
  ellipse.

- `@tangent_at`:

  A function that finds a tangent line on the ellipse. Uses `point_at`
  to find the tangent point at angle `theta` and then returns the
  tangent line at that point. If a point is supplied instead of an
  angle, the point is projected onto the ellipse and then the tangent
  line is found from there.

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_ellipse`](https://ggforce.data-imaginist.com/reference/geom_ellipse.html).

## Examples

``` r
# specify center point and semi-major axes
ob_ellipse(center = ob_point(0,0), a = 2, b = 3)
#> ── <ob_ellipse> 
#> # A tibble: 1 × 7
#>       x     y     a     b angle    m1    m2
#>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1     0     0     2     3     0     2     2

# an ellipse and a superellipse around a group of objects
x <- ob_rectangle(ob_point(c(0, 2, 4), 0), width = 1.5, height = 1)
ggdiagram() +
  x +
  ob_ellipse(fit = x, color = "gray50") +
  ob_ellipse(fit = x, m1 = 6, color = "firebrick")
```
