# The ob_polygon class

A polygon is specified with an
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
that contains at least 3 points, the start and the end. Any number of
intermediate points are possible.

## Usage

``` r
ob_polygon(
  p = S7::class_missing,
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
  id = character(0),
  ...
)
```

## Arguments

- p:

  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  or list of
  [`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
  objects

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

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to style

## Value

ob_polygon object

## Details

If you wish to specify multiple polygons, you must supply a list of
[`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
objects. When plotted, the ob_polygon function uses the
[`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html)
function to create the geom.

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

- `@bounding_box`:

  a rectangle that contains all the polygons

- `@geom`:

  A function that returns the output of
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html)

- `@length`:

  The number of polygons in the ob_polygon object

- `@point_at`:

  A function that finds a point on the polygon at the specified angle.

- `@segment`:

  The segments of each polygon

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html).

- `@center`:

  Points at the centroids of each polygon

## Examples

``` r
tri <- ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), fill = "gold", label = "T")
ggdiagram() + tri

# With rounded corners
ggdiagram() +
  ob_polygon(tri@p, fill = "gold", vertex_radius = grid::unit(3, "mm"))

# A number is in plot units, like the radius of a circle
ggdiagram() +
  ob_polygon(tri@p, fill = "gold", vertex_radius = 0.15)
```
