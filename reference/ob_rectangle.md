# ob_rectangle class

ob_rectangle class

## Usage

``` r
ob_rectangle(
  center = S7::class_missing,
  width = numeric(0),
  height = numeric(0),
  east = S7::class_missing,
  north = S7::class_missing,
  west = S7::class_missing,
  south = S7::class_missing,
  northeast = S7::class_missing,
  northwest = S7::class_missing,
  southwest = S7::class_missing,
  southeast = S7::class_missing,
  angle = numeric(0),
  fit = NULL,
  fit_sep = 0.25,
  vertex_radius = numeric(0),
  label = character(0),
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

- width:

  width

- height:

  height

- east:

  right middle point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- north:

  top middle point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- west:

  left middle point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- south:

  bottom middle point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- northeast:

  upper right point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- northwest:

  upper left point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- southwest:

  lower left point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- southeast:

  lower right point
  ([`ob_point`](https://wjschne.github.io/ggdiagram/reference/ob_point.md))
  *Read-only after creation.*

- angle:

  Rectangle rotation.

- fit:

  an object, an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md),
  or a list of objects to draw the shape around. The shape is centered
  on their bounding box, grown by `fit_sep` on every side, and sets its
  own center and size, so it cannot be given with `center`, `width`,
  `height`, the compass points, `x`, `y`, or an `angle`. Labels count as
  their centers. *Used when the object is made, not kept as a property.*

- fit_sep:

  with `fit`, the padding between the objects' bounding box and the
  rectangle's edges. Defaults to 0.25.

- vertex_radius:

  A numeric or unit vector of length one, specifying the corner radius
  for rounded corners. A number is in plot units, as for the radius of a
  circle (it is scaled to the panel width, so it is exact when the axes
  have the same scale, as with `coord_equal()`); a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) such as
  `grid::unit(3, "mm")` is used as given. A radius too large for the
  shape is reduced to the largest that fits, so half the shorter side of
  a rectangle (or more) gives round ends. For different corners, name
  them: `c(northwest = 0.3, southeast = 0.3)`, or use a side for both of
  its corners (`c(north = 0.3)`). Corners without a name are square, and
  named radii are numbers in plot units.

- label:

  A character, angle, or
  [`ob_label`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
  object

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

  a style object

- x:

  overrides x-coordinate in `center@x`

- y:

  overrides y-coordinate in `center@x`

- id:

  character string to identify object

- ...:

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>
  properties passed to `style`

## Value

`ob_rectangle` object

## Getting and setting properties

The arguments are also properties of the object: get them with `@`
(e.g., `obj@color`) and set them the same way (e.g.,
`obj@color <- "red"`), except those marked *Read-only after creation.*
(`x`, `y`, `xend`, and `yend` only set the coordinates of the object's
points, and are not properties.) The additional properties are computed
from the others and can only be read, except those marked *Settable.*

## Additional properties

- `@xy`:

  returns a matrix of xy coordinates of `center` points

- `@aesthetics`:

  A list of information about the object's aesthetic properties

- `@area`:

  returns rectangle area

- `@bounding_box`:

  returns the `ob_rectangle` that contains all the rectangles in the
  object

- `@perimeter`:

  returns the rectangle perimeter

- `@side`:

  returns the east, north, west, and south `ob_segment` of the
  rectangles

- `@length`:

  returns the number of rectangles in the object

- `@geom`:

  a function that returns a
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html)
  object

- `@normal_at`:

  A function that finds a point perpendicular to the rectangle at angle
  `theta` at the specified distance.

- `@point_at`:

  A function that finds a point on the rectangle at an angle `theta`

- `@tangent_at`:

  A function that finds a tangent line on the rectangle. Uses point_at
  to find the tangent point at angle theta and then returns the tangent
  line at that point. If a point is supplied instead of an angle, the
  point is projected onto the ellipse and then the tangent line is found
  from there.

- `@tibble`:

  Gets a tibble (data.frame) containing parameters and styles used by
  [`ggforce::geom_shape`](https://ggforce.data-imaginist.com/reference/geom_shape.html)

## Examples

``` r
ob_rectangle(center = ob_point(0,0), width = 3, height = 2)
#> ── <ob_rectangle> 
#> # A tibble: 1 × 7
#>       x     y width height angle color fill 
#>   <dbl> <dbl> <dbl>  <dbl> <dbl> <chr> <chr>
#> 1     0     0     3      2     0 black NA   

# a rounded rectangle around a group of objects
x <- ob_circle(ob_point(c(0, 2.5, 5), 0), radius = 0.75, label = subscript("X", 1:3))
ggdiagram(font_size = 14) +
  ob_rectangle(fit = x, vertex_radius = 0.3, color = "gray50") +
  x
```
