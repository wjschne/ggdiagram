# Colors, Shades, Patterns, and Shadows

Color carries meaning in a diagram: it groups related parts, marks what
matters, and ties a label to the thing it names. ggdiagram’s
`class_color` makes colors that can be lightened, darkened, made
transparent, and changed by hue, saturation, or brightness, so a whole
set of related colors can come from one. Shapes can also be filled with
gradients (shades), covered with lines or dots (patterns), and given
drop shadows. This article shows each in turn.

## Setup

``` r

library(ggdiagram)
library(ggplot2)
```

## Making colors

[`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
takes R color names or hex codes:

``` r

my_color <- class_color("#A41E35")
```

[`c()`](https://rdrr.io/r/base/c.html) or `@color` gives the hex codes
as plain text:

``` r

c(my_color)
#> [1] "#A41E35FF"
my_color@color
#> [1] "#A41E35FF"
```

The `color` and `fill` of every shape take a `class_color` as well as
text:

``` r

ggdiagram() +
  ob_circle(fill = my_color, color = NA)
```

![A dark red circle.](colors_files/figure-html/fig-fill-1.png)

Figure 1: A circle filled with a `class_color`

Colors with names are named sets: the names become the colors’ `id`s,
and `[` picks colors by them. A set like this keeps a diagram’s colors
in one place:

``` r

roles <- class_color(c(
  input = "#2B748E",
  output = "#A41E35",
  note = "#AD7422"
))
roles["output"]@color
#> [1] "#A41E35"
```

## Lighter, darker, and transparent

`@lighten()`, `@darken()`, and `@transparentize()` make new colors from
old ones, one for each value given:

- `@transparentize(alpha)` sets the opacity, from 0 (invisible) to 1
  (solid).
- `@lighten(amount)` mixes the color with white. `amount` is the share
  of white: 0 is the color itself, and 1 is white. On a white
  background, `@lighten(a)` looks the same as `@transparentize(1 - a)`,
  but it is solid, so lines and text behind it do not show through.
- `@darken(amount)` mixes the color with black. `amount` is the share of
  black: 0 is the color itself, and 1 is black. On a black background,
  `@darken(a)` looks the same as `@transparentize(1 - a)`.

``` r

amounts <- c(0.1, 0.3, 0.5, 0.7, 0.9)
lighter <- ob_circle(radius = 0.45, color = NA) |>
  ob_array(k = 5, sep = 0.25, fill = my_color@lighten(amounts))
darker <- ob_circle(radius = 0.45, color = NA) |>
  ob_array(k = 5, sep = 0.25, fill = my_color@darken(amounts)) |>
  nudge(y = -1.6)

# the amounts go halfway between the rows, at plain points: a circle's
# own points carry its style (here, no border color), which a label
# would take on
between <- ob_point(lighter@center@x, -0.8)

ggdiagram(font_family = my_font, font_size = 14) +
  lighter +
  darker +
  ob_label(amounts, between)
```

![Two rows of five circles. The top row goes from dark red to nearly
white; the bottom row goes from dark red to nearly black. Between the
rows are the amounts 0.1, 0.3, 0.5, 0.7, and
0.9.](colors_files/figure-html/fig-lightdark-1.png)

Figure 2: Colors made with `@lighten()` (top) and `@darken()` (bottom),
with the amounts between them

Transparent shapes show what is under them:

``` r

ggdiagram() +
  ob_circle(fill = my_color@transparentize(0.5), color = NA) +
  ob_circle(ob_point(1, 0), fill = my_color@transparentize(0.5), color = NA)
```

![Two half-transparent dark red circles that overlap; where they
overlap, the color is
darker.](colors_files/figure-html/fig-transparent-1.png)

Figure 3: Overlapping circles with `@transparentize(0.5)`

## Hue, saturation, and brightness

In the HSV color model, a color has a hue (its place on the color wheel,
from 0 to 360), a saturation (from 0, gray, to 1, vivid), and a
brightness, or value (from 0, black, to 1, full). `@hue`, `@saturation`,
and `@brightness` get them:

``` r

my_color@hue
#> [1] 349.7015
my_color@saturation
#> [1] 0.8170732
my_color@brightness
#> [1] 0.6431373
```

They can be set with `@`, which changes the color:

``` r

blue_version <- my_color
blue_version@hue <- 210
blue_version@color
#> [1] "#1E61A4FF"
```

[`class_color()`](https://wjschne.github.io/ggdiagram/reference/class_color.md)
also takes `hue`, `saturation`, `brightness`, and `alpha`, which replace
those of the colors given. With several values, it makes several colors,
so one color can give a whole family:

``` r

hues <- class_color(my_color, hue = my_color@hue + seq(0, 330, 30))
saturations <- class_color(my_color, saturation = seq(0.1, 1, length.out = 12))
brightnesses <- class_color(my_color, brightness = seq(0.1, 1, length.out = 12))

make_row <- function(colors, y) {
  ob_circle(radius = 0.4, color = NA) |>
    ob_array(k = 12, sep = 0.15, fill = colors) |>
    nudge(y = y)
}

ggdiagram() +
  make_row(hues, 0) +
  make_row(saturations, -1) +
  make_row(brightnesses, -2)
```

![Three rows of circles. The top row has twelve colors around the color
wheel, from red through yellow, green, blue, and purple, all equally
vivid and bright. The middle row goes from grayish to vivid red. The
bottom row goes from nearly black to bright
red.](colors_files/figure-html/fig-hsv-1.png)

Figure 4: Colors made from one color by changing its hue (top),
saturation (middle), and brightness (bottom)

The red, green, and blue parts of a color (from 0 to 255) and its
opacity (`@alpha`, from 0 to 1) can be read and set the same way:

``` r

my_color@red
#> [1] 164
my_color@green
#> [1] 30
my_color@blue
#> [1] 53
my_color@alpha
#> [1] 1
```

## Mixing colors

[`mean_color()`](https://wjschne.github.io/ggdiagram/reference/mean_color.md)
gives the average of colors, mixed in the OKLab color space, which looks
more even than mixing red, green, and blue. OKLab is the space in which
gradients and shades are blended, so the mean of two colors is the color
halfway along a gradient between them.
[`mean()`](https://rdrr.io/r/base/mean.html) on a `class_color` gives
the same color. The mean suits a connector between two shapes of
different colors:

``` r

a <- ob_circle(fill = roles["input"], color = NA)
b <- ob_circle(ob_point(4, 0), fill = roles["output"], color = NA)

ggdiagram() +
  a +
  b +
  connect(
    a,
    b,
    color = mean_color(c(roles["input"], roles["output"])),
    linewidth = 1.5,
    resect = 2
  )
```

![A blue circle on the left and a red circle on the right, joined by an
arrow in a purple between the
two.](colors_files/figure-html/fig-mean-1.png)

Figure 5: An arrow in the color halfway between two circles’ colors

To fade from one color to the other along the arrow instead, see
`gradient` in the
[segments](https://wjschne.github.io/ggdiagram/articles/segments.html#color-gradients)
article.

## Colors in LaTeX

`@tex` gives the LaTeX command for a color, and
[`latex_color()`](https://wjschne.github.io/ggdiagram/reference/latex_color.md)
wraps an expression in it, so that an equation made with
[`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md)
can match the diagram’s colors:

``` r

my_color@tex
#> [1] "\\color[HTML]{A41E35}"
latex_color("X^2", my_color)
#> [1] "{\\color[HTML]{A41E35} X^2}"
```

See the
[equations](https://wjschne.github.io/ggdiagram/articles/equations.md)
article.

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

![A rectangle that fades from white on the left to dark red on the
right, a rounded rectangle that fades from white at the bottom to dark
red at the top, and an ellipse that is navy at both sides and white in
the middle.](colors_files/figure-html/fig-shade-linear-1.png)

Figure 6: Linear shades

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

![A circle that is white in the middle and dark red at its edge, a star
that is yellow in the middle, orange, then red at its tips, and two
circles shaded like lit balls, one dark red and one steel blue, each
with a highlight at its upper
left.](colors_files/figure-html/fig-shade-radial-1.png)

Figure 7: Radial shades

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

![Three right triangles shaded from gold to dark red. The second is the
first turned upside down, and the third is the first mirrored; in each,
the shade turns with the
triangle.](colors_files/figure-html/fig-shade-rotate-1.png)

Figure 8: A triangle, turned 180 degrees, and mirrored left to right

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

![A square filled with diagonal lines, a light yellow circle with a gray
crosshatch, an ellipse covered with dark red dots, and a sky blue ball
with white horizontal lines across
it.](colors_files/figure-html/fig-patterns-1.png)

Figure 9: Patterns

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

![A white rounded rectangle with a small shadow at its lower right, a
light yellow circle with a larger, blurred shadow farther down and to
the right, a sky blue hexagon with a soft shadow, and a dark red star
with a gray shadow.](colors_files/figure-html/fig-shadows-1.png)

Figure 10: Shadows

Shadows stay put when their shapes are turned with
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) or
mirrored with
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md),
because the light that casts them does not move. The shapes in a layer
cast their shadows under all of the layer’s shapes, so to cast one
shape’s shadow onto another, add the shapes in separate layers.
