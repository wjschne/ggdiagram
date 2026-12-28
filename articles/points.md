# Points

Every shape in ggdiagram is placed, measured, and connected by its
points: a circle has a center, a rectangle has corners, and an arrow
runs from one point to another. This article shows how to make points,
label them, move them, and get them from other shapes. The same ideas
return in every other article.

## Setup

Because coordinates matter here, the plots in this article keep a grid.
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
starts the plot, with a theme and fixed limits:

``` r

library(ggdiagram)
library(ggplot2)

bp <- ggdiagram(
  font_family = my_font,
  font_size = 16,
  theme_function = theme_minimal
) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making points

[`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
makes a point from its *x* and *y* coordinates. Styles such as `color`,
`size`, and `shape` can be set when it is made.

``` r

p1 <- ob_point(1, 2, color = "#A41E35")
p2 <- ob_point(3, -1, color = "#2B748E", size = 4)

bp +
  p1 +
  p2
```

![A grid with a red point at (1, 2) and a larger blue point at (3,
-1).](points_files/figure-html/fig-points-1.png)

Figure 1: Two points

An `ob_point` can hold many points. Arguments of length 1 are recycled,
as in a data frame, and `[` picks points out by position or by `id`:

``` r

pts <- ob_point(
  x = c(-4, -2, 0, 2, 4),
  y = c(-4, -3.5, -2.5, -0.5, 3.5),
  color = rep(c("#A41E35", "#2B748E"), length.out = 5),
  id = c("a", "b", "c", "d", "e")
)

pts[2]@x
#> [1] -2
pts["d"]@y
#> [1] -0.5

bp +
  pts
```

![Five points along a rising curve, from (-4, -4) to (4, 3.5), in two
alternating colors.](points_files/figure-html/fig-many-1.png)

Figure 2: Five points made with one call

## Labeling points

`@label()` makes a label at each point. With `plot_point = TRUE`, the
points are drawn too. By default, each label is centered on its point;
`polar_just` moves it away in a direction, here 1.5 label-widths to the
northwest:

``` r

bp +
  pts@label(
    label = c("A", "B", "C", "D", "E"),
    plot_point = TRUE,
    polar_just = ob_polar(degree(45), r = 1.5)
  )
```

![The five points, each labeled with a letter above and to its
left.](points_files/figure-html/fig-label-1.png)

Figure 3: Labeled points

By default, `@label()` writes the point’s coordinates.

## Moving points

Points can be added and subtracted like vectors, and multiplied or
divided by numbers:

``` r

p1 <- ob_point(2, 3)
p2 <- ob_point(2, 1)
p1 + p2
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     4     4
p1 - p2
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     0     2
p2 * 2
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     4     2
```

[`ob_polar()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md)
makes a point from a distance and an angle. Adding it to a point moves
that point by the distance in the direction of the angle, which is how
one point is placed relative to another:
`p + ob_polar(degree(30), r = 2)` is the point 2 units from `p` at 30°.

``` r

p <- ob_point(0, 0)
q <- p + ob_polar(degree(c(0, 90, 210)), r = 2, color = "#2B748E")

bp +
  ob_segment(p, q, color = "gray60") +
  p +
  q@label(c("0°", "90°", "210°"), plot_point = TRUE,
          polar_just = ob_polar(degree(c(0, 90, 210)), r = 1.5)) +
  midpoint(q[1], q[2], color = "#A41E35")
```

![A black point at the origin with three points 2 units away at 0, 90,
and 210 degrees, connected to it by gray segments; a small point lies
halfway between the two at 0 and 90
degrees.](points_files/figure-html/fig-move-1.png)

Figure 4: Points 2 units from a point at three angles, and the midpoint
between two of them

[`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
finds the point between two points (halfway, unless `position` says
otherwise), and
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
turns points about the origin (or about a point given in `origin`):

``` r

rotate(ob_point(1, 0), degree(90))
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     0     1
```

## Polar coordinates

Every point also has polar coordinates: `@r` is its distance from the
origin, and `@theta` is the angle from the positive *x*-axis.

``` r

p2 <- ob_point(3, 4)
p2@r
#> [1] 5
p2@theta
#> [1] "0.3π"
```

Code

``` r

bp +
  ob_circle(radius = p2@r, color = "gray60") +
  ob_segment(ob_point(), p2, label = paste0("*r* = ", p2@r)) +
  ob_arc(end = p2@theta, radius = 1, color = "#2B748E",
         label = paste0("&theta; = ", round(p2@theta@degree), "°")) +
  p2@label(plot_point = TRUE, polar_just = ob_polar(p2@theta, r = 1.5)) +
  scale_x_continuous(limits = c(-5.5, 5.5)) +
  scale_y_continuous(limits = c(-5.5, 5.5))
```

![A circle of radius 5 centered on the origin; a segment labeled r = 5
runs from the origin to the point (3, 4), and an arc near the origin
marks the angle of about 53
degrees.](points_files/figure-html/fig-polar-1.png)

Figure 5: The polar coordinates of the point (3, 4)

A numeric angle is taken as radians.
[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
and
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
make angles in other units, and an angle prints in degrees:

``` r

ob_polar(degree(60), r = 5)
#> ── <ob_polar> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1   2.5  4.33
ob_polar(pi, r = 1)@theta
#> [1] "π"
```

## Points that shapes give you

Shapes have points as properties, and functions that find points on
them. These are the points that diagrams are built from:

``` r

c1 <- ob_circle(ob_point(-2.5, 0), radius = 1.5)
r1 <- ob_rectangle(ob_point(3, 0), width = 2, height = 3)
s1 <- ob_segment(r1@center, c1@center, color = "dodgerblue")
hit <- intersection(s1, c1, color = "dodgerblue")
dg <- degree(60)

bp +
  c1 +
  r1 +
  s1 +
  c1@center@label(
    "center",
    plot_point = TRUE,
    polar_just = ob_polar(degree(90), 1.1)) +
  c1@point_at(dg)@label(
    dg, 
    plot_point = TRUE, 
    polar_just = ob_polar(dg, 1.3)) +
  r1@north@label(
    "north", 
    plot_point = TRUE, 
    vjust = -0.1) +
  r1@southwest@label(
    "southwest",
    plot_point = TRUE,
    polar_just = ob_polar("southwest", 1.3),
    nudge_x = -0.1
  ) +
  hit@label(
    "intersection",
    plot_point = TRUE,
    polar_just = ob_polar(degree(315), 1.5))
```

![A circle on the left and a rectangle on the right; points mark the
circle's center, a point on the circle at 60 degrees, the rectangle's
north side and northeast corner, and where a segment from the
rectangle's center crosses the
circle.](points_files/figure-html/fig-shapepoints-1.png)

Figure 6: Points from a circle, a rectangle, and where a segment crosses
the circle

See the articles on
[circles](https://wjschne.github.io/ggdiagram/articles/circles.md),
[rectangles](https://wjschne.github.io/ggdiagram/articles/rectangles.md),
and [lines](https://wjschne.github.io/ggdiagram/articles/lines.md) for
the points each shape gives.

## Measuring

[`distance()`](https://wjschne.github.io/ggdiagram/reference/distance.md)
measures from a point to another point, or to the nearest point of a
line or a circle’s edge:

``` r

p1 <- ob_point(2, 3)
p2 <- ob_point(-1, -1)
distance(p1, p2)
#> [1] 5

l1 <- ob_line(slope = 1, intercept = 2)
distance(p1, l1)
#> [1] 0.7071068

c1 <- ob_circle(radius = 2)
distance(p1, c1)
#> [1] 1.605551
```

To draw the distance from a point to a circle, find the point on the
circle in the direction of the point:

``` r

nearest <- c1@point_at(p1@theta)

bp +
  c1 +
  p1 +
  nearest +
  ob_segment(nearest, p1, color = "#A41E35",
             label = round(distance(p1, c1), 2))
```

![A circle of radius 2 at the origin and a point at (2, 3) outside it; a
segment from the circle's edge to the point is labeled with its length,
1.61.](points_files/figure-html/fig-distance-1.png)

Figure 7: The distance from a point to a circle’s edge

## Bounding box

`@bounding_box` is the smallest rectangle, aligned with the axes, that
holds all the points:

``` r

bp +
  pts +
  pts@bounding_box
```

![Five points inside the smallest rectangle that holds
them.](points_files/figure-html/fig-bounding-1.png)

Figure 8: The bounding box of a set of points

## Under the hood

When a point is added to a plot,
[`as.geom()`](https://wjschne.github.io/ggdiagram/reference/as.geom.md)
turns it into a
[`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html)
layer, with its styles passed through the identity function
[`I()`](https://rdrr.io/r/base/AsIs.html). `@tibble` (or
[`get_tibble()`](https://wjschne.github.io/ggdiagram/reference/get_tibble.md))
shows the data that the layer uses:

``` r

pts@tibble
#> # A tibble: 5 × 4
#>       x     y color   id   
#>   <dbl> <dbl> <chr>   <chr>
#> 1    -4  -4   #A41E35 a    
#> 2    -2  -3.5 #2B748E b    
#> 3     0  -2.5 #A41E35 c    
#> 4     2  -0.5 #2B748E d    
#> 5     4   3.5 #A41E35 e
```

Calling
[`as.geom()`](https://wjschne.github.io/ggdiagram/reference/as.geom.md)
directly overrides any style for that one layer, which is handy when the
same points are drawn twice in different ways:

``` r

bp +
  as.geom(
    pts,
    shape = "triangle filled",
    fill = "yellow",
    color = "black",
    size = 5
  )
```

![The five points drawn as large yellow triangles with black
outlines.](points_files/figure-html/fig-asgeom-1.png)

Figure 9: The same points drawn as filled triangles with
[`as.geom()`](https://wjschne.github.io/ggdiagram/reference/as.geom.md)
