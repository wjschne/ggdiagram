# Shade shapes with color gradients

`shade_linear()` and `shade_radial()` make color gradients that fill
shapes. `shade_ball()` is a radial shade that makes a shape look like a
lit ball (as TikZ's `ball color` does): a highlight near the upper left,
the shape's color, and a darker edge. Give them to the `shade` property
of circles, ellipses, rectangles, polygons, regular polygons, stars,
Reuleaux polygons, intercepts, wedges
([`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
and circular segments
([`ob_circular_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)),
or to
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md).
A shade takes the place of the shape's `fill`, and the border is drawn
with `color` as before. A character vector of colors given as `shade` is
the same as `shade_linear(colors)`.

## Usage

``` r
shade_linear(colors, angle = 0, stops = NULL)

shade_radial(colors, center = c(0.5, 0.5), radius = 1, stops = NULL)

shade_ball(
  color,
  highlight = "white",
  center = c(0.35, 0.65),
  radius = 1,
  darken = 0.5
)
```

## Arguments

- colors:

  A character vector of 2 or more colors, from the start of the shade to
  its end

- angle:

  The direction of a linear shade, from its first color to its last: a
  number (degrees) or an
  [`ob_angle`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md).
  0 runs left to right, 90 bottom to top.

- stops:

  The positions of the colors, as increasing numbers from 0 (the start
  of the shade) to 1 (its end). Defaults to evenly spaced.

- center:

  The center of a radial shade, as `c(x, y)` proportions of the width
  and height of the shape's bounding box. `c(0.5, 0.5)`, the default, is
  the middle of the box, and `c(0, 1)` its upper left corner.

- radius:

  The distance at which a radial shade reaches its last color, as a
  proportion of the distance from `center` to the farthest point of the
  shape. The default, 1, reaches the last color at that point.

- color:

  The color of a ball shade

- highlight:

  The color of the ball's highlight

- darken:

  How much darker the ball's edge is than `color`, from 0 (the same) to
  1 (black)

## Value

A shade, to give to the `shade` property of a shape

## Details

Each shape is shaded on its own. A linear shade runs from the shape's
edge on one side to its edge on the other, in the direction of `angle`.
A radial shade runs out from `center` until it reaches `radius`. When a
shape is turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
its shade turns or is mirrored with it.

The colors are blended in the OKLab color space, as in arrow gradients,
which avoids the dull middle colors of blending in RGB. Set the
`ggdiagram.gradient_space` option to `"oklch"`, `"lab"`, `"lch"`, or
`"rgb"` to blend them in another space.

Shades are drawn as grid gradient fills (R 4.1 or later), so they need a
graphics device that can draw them, such as ragg, svg, cairo, or pdf. A
device that does not report that it can (e.g., the default
[`png()`](https://rdrr.io/r/grDevices/png.html) device on Windows) fills
each shape with the middle color of its shade instead, with a warning
once per session. The angle of a linear shade is exact when the plot's
axes have the same scale, as in
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).

## Examples

``` r
ggdiagram() +
  ob_rectangle(
    width = 3,
    height = 2,
    shade = shade_linear(c("white", "steelblue4"), angle = 90)
  ) +
  ob_circle(
    ob_point(3.5, 0),
    shade = shade_radial(c("white", "firebrick4"), center = c(0.35, 0.65))
  ) +
  ob_circle(ob_point(6, 0), shade = shade_ball("orchid"))
```
