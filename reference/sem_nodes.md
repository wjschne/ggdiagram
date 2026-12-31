# Structural equation model nodes

Presets for the nodes of a path diagram: observed variables, latent
variables, composites, and error (or disturbance) terms. Each is a shape
with other defaults, made with
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md),
so it takes every argument of its parent and returns an object of the
parent's class. Any default can be changed (e.g., `ob_observed(a = 1.5)`
for a wider box).

## Usage

``` r
ob_observed(
  center = ob_point(0, 0),
  a = 1,
  b = a,
  angle = 0,
  m1 = 15,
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

ob_latent(
  center = ob_point(0, 0),
  radius = 1.43532047264781,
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

ob_error(
  center = ob_point(0, 0),
  radius = 0.5,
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

ob_composite(
  center = ob_point(0, 0),
  n = 6,
  radius = 1.57833022228152,
  angle = 0,
  label = character(0),
  side_length = numeric(0),
  apothem = numeric(0),
  vertex_radius = numeric(0),
  alpha = numeric(0),
  color = diagram_option("ink"),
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

- radius:

  Distance between center and edge circle

- side_length:

  Distance of each side (can be used instead of radius to set size of
  ngon) *Read-only after creation.*

- apothem:

  Distance from center to a side's midpoint (can be used instead of the
  radius to set size of ngon) *Read-only after creation.*

- vertex_radius:

  A numeric or unit vector of length one, specifying the corner radius.
  A number is in plot units, as for the radius of a circle (it is scaled
  to the panel width, so it is exact when the axes have the same scale,
  as with `coord_equal()`); a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html) such as
  `grid::unit(3, "mm")` is used as given. A radius too large for the
  shape is reduced to the largest that fits.

## Value

`ob_observed()` returns an
[`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
object, `ob_latent()` and `ob_error()` return
[`ob_circle`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
objects, and `ob_composite()` returns an
[`ob_ngon`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)
object

## Details

- `ob_observed()` is
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
  with `m1 = 15`: a 2-by-2 square with rounded corners (a superellipse).

- `ob_latent()` is
  [`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  with `radius = sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)` (about 1.44), so
  that its area is the golden ratio (about 1.62) times that of a 2-by-2
  square, about 1.6 times the area of the default observed node.

- `ob_composite()` is
  [`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)
  with `n = 6`, flat at the top and bottom, and with the same area as
  `ob_latent()`: a hexagon for a variable that is made from its
  indicators, instead of causing them.

- `ob_error()` is
  [`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md)
  with `radius = 0.5`.

The presets set only the shapes. Set label styles with
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
or your own
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
presets.

## See also

[`ob_variance()`](https://wjschne.github.io/ggdiagram/reference/ob_variance.md),
[`ob_covariance()`](https://wjschne.github.io/ggdiagram/reference/ob_covariance.md),
and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
for the paths between nodes

## Examples

``` r
f <- ob_latent(label = "*F*")
x <- ob_observed(
  center = ob_point(c(-2.5, 0, 2.5), -3),
  label = paste0("*X*~", 1:3, "~")
)
e <- ob_error(center = x@south + ob_point(0, -1.2))
ggdiagram(font_size = 16) +
  f +
  x +
  e +
  connect(f, x, resect = 2) +
  connect(e, x, resect = 2) +
  ob_variance(f) +
  ob_variance(e, where = "south")


# a composite is made from its indicators
k <- ob_composite(label = "*C*")
ggdiagram(font_size = 16) + k + x + connect(x, k, resect = 2)
```
