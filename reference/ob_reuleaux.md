# Reuleaux polygon

Reuleaux polygon

## Usage

``` r
ob_reuleaux(
  center = ob_point(0, 0),
  n = 5,
  radius = 1,
  angle = 90,
  label = character(0),
  vertex_radius = numeric(0),
  alpha = numeric(0),
  color = character(0),
  fill = character(0),
  linewidth = numeric(0),
  linetype = numeric(0),
  pattern = list(),
  shade = list(),
  shadow = list(),
  style = S7::class_missing,
  x = numeric(0),
  y = numeric(0),
  id = character(0),
  ...
)
```

## Arguments

- center:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  at center of the rectangle

- n:

  Number of sides. True Reuleaux polygons have an odd number of sides,
  but Reauleaux-like shapes with an even number of sides are possible.

- radius:

  Distance from center to a vertex

- angle:

  Angle of the object's rotation

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object

- vertex_radius:

  A numeric or unit vector of length one, specifying the corner radius.
  A number is in plot units, as for the radius of a circle (it is scaled
  to the panel width, so it is exact when the axes have the same scale,
  as with `coord_equal()`); a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) such as
  `grid::unit(3, "mm")` is used as given. A radius too large for the
  shape is reduced to the largest that fits.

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

- style:

  Gets and sets the styles associated with polygons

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
  `colour`, `label.colour`, `text.colour`, and `stroke_colour` as other
  spellings of the color properties. Other names are ignored with a
  warning, so that a misspelled or renamed argument (e.g., `radius` for
  `vertex_radius` in
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md))
  does not fail silently. Constructors pass their own `...` here, so
  they warn too.

## Value

ob_reuleaux object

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
  the circle's center

- `@arc_at`:

  A function that finds the arc at a specified angle

- `@arc_radius`:

  The radius of the arcs used to construct the reuleaux object

- `@arcs`:

  Returns the arcs of each reuleaux object

- `@bounding_box`:

  a rectangle that contains all the reuleaux objects

- `@central_angle`:

  The angle from the center to adjacent vertices of the reuleaux object

- `@chord_length`:

  The length of each chord of the arcs used to construct the reuleaux
  object

- `@circumference`:

  circumference of the reuleaux object

- `@circumscribed`:

  Returns the circle that circumscribes the object

- `@geom`:

  A function that converts the object to a geom. Any additional
  parameters are passed to
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@inscribed`:

  Returns the circle that inscribes the object

- `@inscribed_angle`:

  The angle of the arcs used to construct the reuleaux object

- `@length`:

  The number of circles in the circle object

- `@normal_at`:

  A function that finds a point that is perpendicular from the circle
  and at a specified distance

- `@point_at`:

  A function that finds a point on the circle at the specified angle.

- `@polygon`:

  a tibble containing information to create all the polygon points in a
  reuleaux object

- `@tangent_at`:

  A function that finds the tangent line at the specified angle.

- `@vertices`:

  Returns the vertices of the reuleaux object

## Examples

``` r
ob_reuleaux(n = 3, fill = "royalblue", color = NA)
#> ── <ob_reuleaux> 
#> # A tibble: 1 × 7
#>       x     y radius     n angle color fill     
#>   <dbl> <dbl>  <dbl> <int> <dbl> <chr> <chr>    
#> 1     0     0      1     3    90 NA    royalblue
```
