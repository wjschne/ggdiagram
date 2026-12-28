# Transformations

Once a shape is made, it can be moved, turned, resized, mirrored,
stretched, or slanted. Each of these transformations returns a new
object, so the original stays as it was and both can be drawn.

| Function | What it does |
|:---|:---|
| `+` and `-` with a point, [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md) | Move a shape by a distance |
| [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) | Move a shape to a side of another |
| [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md) | Make copies of a shape in a row, column, or grid |
| [`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md) | Turn a shape about a point |
| [`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md) | Make a shape larger or smaller, from a point |
| [`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md) | Mirror a shape across a line or through a point |
| [`stretch()`](https://wjschne.github.io/ggdiagram/reference/stretch.md) | Scale a shape by different amounts in *x* and *y* |
| [`slant()`](https://wjschne.github.io/ggdiagram/reference/stretch.md) | Shear a shape |
| [`transform_shape()`](https://wjschne.github.io/ggdiagram/reference/stretch.md) | Apply any 2 by 2 matrix to a shape |

## Setup

### Packages

``` r

library(ggdiagram)
library(ggplot2)
library(dplyr)
library(ggtext)
library(ggarrow)
```

### Base Plot

To avoid repetitive code, we set defaults and make a base plot:

``` r

my_font <- "Roboto Condensed"
my_font_size <- 20
my_point_size <- 2

my_colors <- c("#3B528B", "#21908C", "firebrick")

theme_set(
  theme_minimal(
    base_size = my_font_size,
    base_family = my_font) +
    theme(axis.title.y = element_text(angle = 0, vjust = 0.5)))

bp <- ggdiagram(
  font_family = my_font,
  font_size = my_font_size,
  point_size = my_point_size,
  linewidth = 0.5,
  theme_function = theme_minimal,
  axis.title.x =  element_text(face = "italic"),
  axis.title.y = element_text(
    face = "italic",
    angle = 0,
    hjust = 0.5,
    vjust = 0.5)) +
  scale_x_continuous(labels = signs_centered,
                     limits = c(-4, 4)) +
  scale_y_continuous(labels = signs::signs,
                     limits = c(-4, 4))
```

## Moving

### Moving by a distance

Adding a point to a shape moves the shape by the point’s *x* and *y*
coordinates, and subtracting a point moves it the other way. The `nudge`
function does the same, with the distances given as `x` and `y` (or as a
point). Like the other transformations, `nudge` takes style properties
of the moved shape as additional arguments. The shape’s label moves with
it.

``` r

r <- ob_rectangle(
  ob_point(-2, 2),
  width = 2,
  height = 1,
  fill = my_colors[1],
  color = NA,
  label = ob_label("A", color = "white", fill = NA)
)

bp +
  r +
  (r + ob_point(4, 0)) +
  nudge(r, x = 2, y = -4, fill = my_colors[2])
```

![](transformations_files/figure-html/fig-move-1.png)

Figure 1: A shape moved by adding a point, and by `nudge`

### Placing a shape beside another

The `place` function moves a shape to the side of another shape, `sep`
units beyond its edge. The side (`where`) can be a direction such as
`"east"`, `"below"`, or `"northwest"`, or an angle.

``` r

a <- ob_rectangle(ob_point(-2, 0), width = 2, height = 1, label = "A")
b <- place(ob_circle(radius = 0.6, label = "B"), a, where = "east", sep = 2)
c1 <- place(ob_circle(radius = 0.6, label = "C"), a, where = "north", sep = 1)
d <- place(ob_circle(radius = 0.6, label = "D"), a, where = -45, sep = 1)

bp + a + b + c1 + d + connect(a, b) + connect(a, c1) + connect(a, d)
```

![](transformations_files/figure-html/fig-place-1.png)

Figure 2: Shapes placed beside a rectangle

### Copies in a row, column, or grid

The `ob_array` function makes `k` copies of a shape, `sep` units apart,
in the direction `where`. With two numbers for `k`, it makes a grid of
rows and columns. The copies are centered on the shape unless `anchor`
says otherwise.

``` r

row <- ob_array(
  ob_circle(ob_point(0, 2.5), radius = 0.5, fill = my_colors[1], color = NA),
  k = 4,
  sep = 0.5
)
grid <- ob_array(
  ob_rectangle(
    ob_point(0, -1.5),
    width = 0.8,
    height = 0.8,
    fill = my_colors[2],
    color = NA
  ),
  k = c(3, 5),
  sep = 0.25
)

bp + row + grid
```

![](transformations_files/figure-html/fig-array-1.png)

Figure 3: A row of circles and a grid of squares

## Rotating

The `rotate` function turns a shape by the angle `theta` about the point
`origin`, which defaults to (0, 0). Positive angles turn
counterclockwise. To turn a shape in place, use its center as the
origin. A shape’s label moves with it but keeps its own angle, so its
text stays upright.

``` r

r <- ob_rectangle(
  ob_point(2, 0),
  width = 2,
  height = 1,
  fill = my_colors[1],
  color = NA,
  label = ob_label("A", fill = NA, color = "white")
)

bp +
  r +
  rotate(r, theta = 90, fill = my_colors[2]) +
  rotate(
    r,
    theta = degree(-45),
    origin = r@center,
    fill = my_colors[3],
    alpha = .5
  ) +
  ob_point(0, 0)
```

![](transformations_files/figure-html/fig-rotate-1.png)

Figure 4: A rectangle turned about the origin and about its own center

## Resizing

The `rescale` function multiplies a shape’s size, and its distance from
`origin`, by `scale`. To resize a shape in place, use its center as the
origin. Labels keep their font size. As with the other transformations,
style properties of the result can be set with additional arguments.

``` r

tri <- ob_polygon(
  ob_point(c(0.5, 1.5, 1), c(0.5, 0.5, 1.5)),
  fill = my_colors[1],
  color = NA
)
bp +
  rescale(tri, scale = 2, fill = my_colors[2]) +
  tri +
  rescale(tri, scale = 0.5, origin = tri@center, fill = my_colors[3]) +
  ob_point(0, 0)
```

![](transformations_files/figure-html/fig-rescale-1.png)

Figure 5: A triangle rescaled from the origin and from its own center

## Mirroring

A line can act as a mirror. The `reflect` function moves a point to the
other side of the line, along the same perpendicular path used for
projection. The point’s projection lies exactly halfway between the
point and its reflection.

``` r

m <- ob_line(slope = 1, intercept = 0, color = my_colors[1])
p <- ob_point(3, -1, color = my_colors[2])
p_reflected <- reflect(p, m)
p_reflected
#> ── <ob_point> 
#> # A tibble: 1 × 3
#>       x     y color  
#>   <dbl> <dbl> <chr>  
#> 1    -1     3 #21908C
```

Code

``` r

bp +
  m +
  ob_segment(p, p_reflected, linetype = "dashed") +
  m@projection(p) +
  p@label("*p*", polar_just = ob_polar(degree(-45), 1.5)) +
  p_reflected@label("Reflected *p*", polar_just = ob_polar(degree(135), 1.5)) +
  m@projection(p)@label("Projection", polar_just = ob_polar(degree(-45), 1.5))
```

![](transformations_files/figure-html/fig-reflect_point-1.png)

Figure 6: A point reflected across a line passes through its projection

Any shape can be reflected. Reflection flips a shape’s orientation: an
arrow that turns counterclockwise turns clockwise in its reflection.

``` r

p_triangle <- ob_polygon(
  ob_point(c(1, 3, 3), c(-3.8, -3.8, -2.8)),
  fill = my_colors[2],
  color = NA
)
a <- ob_arc(
  center = ob_point(2, -1.5),
  radius = 1,
  start = 0,
  end = 270,
  arrow_head = arrowhead(),
  color = my_colors[2]
)

bp +
  m +
  p_triangle +
  a +
  reflect(p_triangle, m, fill = my_colors[3]) +
  reflect(a, m, color = my_colors[3])
```

![](transformations_files/figure-html/fig-reflect_shapes-1.png)

Figure 7: Shapes reflected across a line

The mirror can also be a segment (which is extended to the line passing
through it) or a point. Reflecting a shape through a point is the same
as rotating it 180 degrees around that point. If no mirror is given,
shapes are reflected across the *y*-axis, which swaps left and right.

``` r

o <- ob_point(0, 0)
bp +
  o +
  p_triangle +
  a +
  reflect(p_triangle, o, fill = my_colors[3]) +
  reflect(a, o, color = my_colors[3]) +
  reflect(p_triangle, fill = my_colors[1]) +
  reflect(a, color = my_colors[1])
```

![](transformations_files/figure-html/fig-reflect_through_point-1.png)

Figure 8: Shapes reflected through a point and across the *y*-axis

## Stretching and slanting

The `stretch` function scales a shape by different amounts in *x* and
*y* (`x_scale` and `y_scale`), keeping the point `origin` fixed. The
`slant` function shears a shape: `x_slant` moves each point sideways in
proportion to its height above `origin`, and `y_slant` moves it up in
proportion to its distance to the right. Together with `nudge`,
`rotate`, `rescale`, and `reflect`, they can make any transformation
that keeps lines straight and parallel lines parallel.

A shape keeps its class when its stretched form is still a shape of that
kind. Stretched by different amounts, a circle becomes an ellipse. An
upright rectangle stretched is still a rectangle, but a slanted one
becomes a parallelogram, which is a polygon.

``` r

cc <- ob_circle(ob_point(-2, 0),
                radius = 1,
                fill = NA,
                linetype = "dashed")
sq <- ob_rectangle(
  ob_point(2, 0),
  width = 2,
  height = 2,
  fill = NA,
  linetype = "dashed"
)

bp +
  stretch(
    cc,
    x_scale = 1.5,
    y_scale = 0.5,
    origin = cc@center,
    fill = my_colors[2],
    linetype = "solid"
  ) +
  slant(
    sq,
    x_slant = 0.5,
    origin = sq@center,
    fill = my_colors[2],
    linetype = "solid"
  ) +
  cc +
  sq
```

![](transformations_files/figure-html/fig-stretch_slant-1.png)

Figure 9: Shapes (dashed) stretched and slanted about their centers

A negative scale mirrors the shape, so `stretch(x, x_scale = -1)` is the
same as `reflect(x)`.

## Any linear transformation

The `transform_shape` function applies a 2 by 2 matrix to a shape,
keeping `origin` fixed, as TikZ’s `cm` option does. A point at (*x*,
*y*) from `origin` goes to the matrix times (*x*, *y*). Stretching,
slanting, turning, and mirroring are all special cases:
`stretch(x, a, b)` is `transform_shape(x, diag(c(a, b)))`. A matrix can
combine several of them at once, applied right to left. Here a square is
stretched to twice its width and then turned 30 degrees:

``` r

theta <- 1 / 6
turn_30 <- matrix(c(cospi(theta), sinpi(theta), 
                    -sinpi(theta), cospi(theta)), 2)

m <- turn_30 %*% diag(c(2, .5))

sq <- ob_rectangle(
  width = 2,
  height = 2,
  fill = NA,
  linetype = "dashed"
)

bp +
  transform_shape(sq, m, fill = my_colors[2], linetype = "solid") +
  sq
```

![](transformations_files/figure-html/fig-transform_shape-1.png)

Figure 10: A square stretched and turned by one matrix

The shape keeps its class when the result is one of its kind, as with
`stretch`: the stretched and turned square is still a rectangle.

## What transformations keep

Shapes keep their style through every transformation. Other properties
fare differently:

|  | Moved | Turned | Resized | Mirrored | Stretched, slanted, or transformed |
|:---|:---|:---|:---|:---|:---|
| Class | kept | kept | kept | kept | kept when the result is one of its kind; otherwise an ellipse, polygon, or path |
| Label | moves, keeps its angle and size | moves, keeps its angle and size | moves, keeps its size | moves, keeps its angle and size | moves, keeps its angle and size |
| Shade and pattern | kept | turned | kept | mirrored | turned to fit |
| Shadow | kept | kept | kept | kept | kept |

Shadows never change, because the light that casts them does not move
with the shape. Patterns are measured in mm, so their spacing stays the
same when a shape is resized.
