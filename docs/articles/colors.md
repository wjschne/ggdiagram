# Colors, Shadings, and Patterns

``` r

library(ggdiagram)
```

The `class_color` object has some useful utilities for working with
colors. It mostly makes use of functions from the
[tinter](https://github.com/sebdalgarno/tinter) and
[farver](https://github.com/thomasp85/farver) packages.

The `class_color` object takes R color names or hex strings as input.

``` r

my_color <- class_color("orchid")
```

The underlying data of `class_color` can be retrieved with the `c`
function or via the `@color` property:

``` r

c(my_color)
#> [1] "#DA70D6FF"
my_color@color
#> [1] "#DA70D6FF"
```

The `ob_*` classes have fill and color properties that can take direct
character strings or `class_color` objects as input.

``` r

ggdiagram() +
  ob_circle(fill = my_color)
```

![](colors_files/figure-html/ob_circle-1.png)

A variety of color manipulation functions are available. Colors can be
darkened:

``` r

ggdiagram() +
  ob_circle(fill = my_color@darken(0.5))
```

![](colors_files/figure-html/darken-1.png)

Colors can be lightened:

``` r

ggdiagram() +
  ob_circle(fill = my_color@lighten(0.5))
```

![](colors_files/figure-html/lighten-1.png)

Colors can be made transparent:

``` r

ggdiagram() +
  ob_circle(fill = my_color@transparentize(0.5)) +
  ob_circle(fill = my_color@transparentize(0.5), 
            center = ob_point(1, 0))
```

![](colors_files/figure-html/transparent-1.png)

Here we create sequences of shades with the `@lighten` and `@darken`
properties:

``` r

ggdiagram() + 
  {my_array <- ob_circle(color = NA) %>% 
    ob_array(fill = my_color@lighten(seq(0.1,1,length.out = 5)), 
             k = 5, 
             sep = 0.2)} + 
  ob_circle(color = NA) %>% 
    ob_array(fill = my_color@darken(seq(0,0.9,length.out = 5)), 
             k = 5, 
             sep = 0.2) %>% 
    place(my_array, "below", sep = 0.2) 
```

![](colors_files/figure-html/makesequence-1.png)

The `@lighten` function makes colors appear the same as
`@transparentize` with a white background. This feature can make be
useful when text labels need to be placed over transparent shapes. The
`@darken` function makes colors appear the same as `@transparentize`
with a black background (with `@darken`’s `amount` values subtracted
from 1).

## Color Properties

Different properties of colors and be retrieved and set. Using the HSV
color model for Hue (0–360), Saturation (0–1), and Value/Brightness
(0–1)

``` r

my_color@hue
#> [1] 302.2642
my_color@saturation
#> [1] 0.4862385
my_color@brightness
#> [1] 0.854902
```

We can set a sequence of colors with the same brightness and saturation
as the original color but with different hues:

``` r

my_color_array <- class_color(
  my_color, 
  hue = my_color@hue + seq(0,720, length.out = 12))

ggdiagram() +
  ob_circle(color = NA) %>%
  ob_array(fill = my_color_array,
           k = 12,
           sep = 0.2)
```

![](colors_files/figure-html/hsvsequence-1.png)

We can set an array of colors with the same hue as the original color
but with different saturation and/or brightness:

``` r

my_color_array <- class_color(my_color, 
                              saturation = seq(0.1, 0.6, 0.1))

ggdiagram() +
  ob_circle(color = NA) %>%
  ob_array(fill = my_color_array, 
           k = 6, 
           sep = 0.2)
```

![](colors_files/figure-html/samehue-1.png)

Alternately, the RGB (Red/Green/Blue) color properties can also be
retrieved or set. Values are integers ranging from 0 to 255.

``` r

my_color@red
#> [1] 218
my_color@green
#> [1] 112
my_color@blue
#> [1] 214
```

## Shading

The `shade` property fills a shape with a color gradient in place of its
`fill`. It works with circles, ellipses, rectangles, polygons, regular
polygons, stars, Reuleaux polygons, intercepts, wedges, and circular
segments. The border is still drawn with `color`.

A linear shade runs across the shape from one edge to the other.
[`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
takes 2 or more colors and an `angle`: 0 (the default) runs left to
right, and 90 runs bottom to top. A character vector of colors given as
`shade` is the same as
[`shade_linear()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
with those colors.

``` r

ggdiagram() +
  ob_rectangle(
    width = 3,
    height = 2,
    shade = c("white", my_color@color)
  ) +
  ob_rectangle(
    ob_point(3.5, 0),
    width = 3,
    height = 2,
    vertex_radius = 0.3,
    shade = shade_linear(c("white", my_color@color), angle = 90)
  ) +
  ob_ellipse(
    ob_point(7, 0),
    a = 1.5,
    b = 1,
    shade = shade_linear(c("navy", "white", "navy"))
  )
```

![](colors_files/figure-html/fig-shade-linear-1.png)

Figure 1: Linear shades

A radial shade runs out from a `center`, given as proportions of the
width and height of the shape’s bounding box (`c(0.5, 0.5)`, the
default, is the middle). It reaches its last color at the farthest point
of the shape, or at a fraction of that distance set with `radius`.
[`shade_ball()`](https://wjschne.github.io/ggdiagram/reference/shade_linear.md)
is a radial shade with a highlight near the upper left and a darker
edge, so that circles look like lit balls.

``` r

ggdiagram() +
  ob_circle(shade = shade_radial(c("white", my_color@color))) +
  ob_star(
    ob_point(2.5, 0),
    shade = shade_radial(c("yellow", "orange", "red"))
  ) +
  ob_circle(
    ob_point(c(5, 7.5), 0),
    shade = list(shade_ball(my_color), shade_ball("steelblue"))
  )
```

![](colors_files/figure-html/fig-shade-radial-1.png)

Figure 2: Radial shades

Each shape gets a shade of its own, as the list of two balls above
shows. When a shape is turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
its shade turns with it, so a ball’s highlight stays in the same place
on the ball.

``` r

tri <- ob_polygon(
  ob_point(c(0, 2, 2), c(0, 0, 1.5)),
  shade = shade_linear(c("gold", "firebrick4"), angle = 20)
)
ggdiagram() +
  tri +
  rotate(tri, 180, origin = ob_point(3, 0.75)) +
  reflect(tri, ob_line(xintercept = 5))
```

![](colors_files/figure-html/fig-shade-rotate-1.png)

Figure 3: A triangle, turned 180 degrees, and mirrored left to right

Shades are blended in the OKLab color space, as arrow gradients are,
which keeps the middle colors from turning gray. They need a graphics
device that can draw gradients, such as ragg, svg, or pdf. On a device
that cannot (e.g., the default
[`png()`](https://rdrr.io/r/grDevices/png.html) device on Windows), each
shape is filled with the middle color of its shade.

## Patterns

The `pattern` property draws lines or dots over a shape’s fill, which
keeps shapes apart in diagrams printed in black and white.
[`pattern_lines()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
draws evenly spaced lines at an `angle`,
[`pattern_crosshatch()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
adds a second set at right angles, and
[`pattern_dots()`](https://wjschne.github.io/ggdiagram/reference/pattern_lines.md)
draws a grid of dots. The name of a pattern (`"lines"`, `"crosshatch"`,
or `"dots"`) makes that pattern with its defaults. Patterns work with
the same shapes as shades.

``` r

ggdiagram() +
  ob_rectangle(width = 2, height = 2, pattern = "lines") +
  ob_circle(
    ob_point(2.5, 0),
    fill = "lightyellow",
    pattern = pattern_crosshatch(spacing = 3, color = "gray40")
  ) +
  ob_ellipse(
    ob_point(5.25, 0),
    a = 1.25,
    b = 0.8,
    pattern = pattern_dots(spacing = 1.5, color = my_color@color)
  ) +
  ob_circle(
    ob_point(8, 0),
    shade = shade_ball("skyblue"),
    pattern = pattern_lines(angle = 0, color = "white")
  )
```

![](colors_files/figure-html/fig-patterns-1.png)

Figure 4: Patterns

The spacing of lines and dots (in mm) and the width of lines stay the
same however large the shape is. A pattern is cut to the shape’s edge,
drawn over its fill or shade, and covered by its border. Like shades,
patterns turn when their shapes are turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md).
They need a graphics device that supports clipping paths, such as ragg,
svg, or pdf; other devices draw the shapes without their patterns.

## Shadows

The `shadow` property draws a drop shadow under a shape. `shadow = TRUE`
makes one with the defaults: black at 30% opacity, moved 1 mm right and
1 mm down.
[`shadow_drop()`](https://wjschne.github.io/ggdiagram/reference/shadow_drop.md)
sets how far the shadow moves (`x_offset` and `y_offset`, in mm), its
`color` and `alpha`, and how far its edge fades out (`blur`, in mm).
Shadows work with the same shapes as shades and patterns.

``` r

ggdiagram() +
  ob_rectangle(
    width = 2,
    height = 1.2,
    vertex_radius = 0.15,
    fill = "white",
    shadow = TRUE
  ) +
  ob_circle(
    ob_point(2.75, 0),
    radius = 0.7,
    fill = "lightyellow",
    shadow = shadow_drop(x_offset = 1.5, y_offset = -1.5, blur = 1.5)
  ) +
  ob_ngon(
    ob_point(5.25, 0),
    n = 6,
    radius = 0.7,
    shade = shade_ball("skyblue"),
    shadow = shadow_drop(blur = 1)
  ) +
  ob_star(
    ob_point(7.75, 0),
    radius = 0.8,
    fill = my_color@color,
    shadow = shadow_drop(color = "gray20", alpha = 0.5)
  )
```

![](colors_files/figure-html/fig-shadows-1.png)

Figure 5: Shadows

Shadows stay put when their shapes are turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
because the light that casts them does not move. The shapes in a layer
cast their shadows under all of the layer’s shapes, so to cast one
shape’s shadow onto another, add the shapes in separate layers.
