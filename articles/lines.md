# Lines

An `ob_line` is a line that runs forever in both directions, across the
whole plot. In a diagram, lines are mostly guides: the line through two
points, the line through a point at some angle, or the line a shape’s
edge lies on. Their uses are finding where they cross other lines and
shapes, and dropping a point onto them at a right angle. For a line with
two ends, see
[segments](https://wjschne.github.io/ggdiagram/articles/segments.md).

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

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

## Making lines

A line can be made from a slope and an intercept, as in *y* = *mx* +
*b*. `@equation()` writes its equation, and `@angle` is its angle:

``` r

l <- ob_line(slope = 2, intercept = 1, color = "#2B748E")
l@equation()
#> [1] "*y* = 2*x* + 1"
l@angle
#> [1] "63°"

bp +
  l +
  l@point_at_y(-1)@label(l@equation(), angle = l@angle, vjust = 0)
```

![A rising line crossing the y-axis at 1, labeled y = 2x + 1 along its
length.](lines_files/figure-html/fig-slope-1.png)

Figure 1: A line with a slope of 2 and an intercept of 1

`@point_at_y()` finds the point on the line at a given *y* (here, -1),
so the label sits on the line and turns with it. `@point_at_x()` does
the same for a given *x*.

With only an intercept, the line is horizontal. With only an
`xintercept`, it is vertical:

``` r

h <- ob_line(intercept = 2, color = "#2B748E")
v <- ob_line(xintercept = -2, color = "#A41E35")

bp +
  h +
  v +
  h@point_at_x(1.5)@label(h@equation(), vjust = 0) +
  v@point_at_y(-1.5)@label(v@equation(), angle = 90, vjust = 0)
```

![A horizontal line at y = 2 and a vertical line at x = -2, each labeled
with its equation.](lines_files/figure-html/fig-hv-1.png)

Figure 2: A horizontal line at *y* = 2 and a vertical line at *x* = -2

Any line can also be made from the coefficients of its general form,
$`ax + by + c = 0`$, with `a`, `b`, and `c`. The slope is $`-a/b`$, the
*y*-intercept $`-c/b`$, and the *x*-intercept $`-c/a`$:

``` r

l_123 <- ob_line(a = 1, b = 2, c = 3)
l_123@slope
#> [1] -0.5
l_123@intercept
#> [1] -1.5
l_123@equation(type = "general")
#> [1] "*x* + 2*y* + 3 = 0"
```

## Lines through points

More often, a line is defined by points already in the diagram. The line
through two points is the `@line` of the segment between them:

``` r

p1 <- ob_point(-2, -1)
p2 <- ob_point(2, 1)
l12 <- ob_segment(p1, p2)@line
l12@equation()
#> [1] "*y* = 0.5*x*"

bp +
  l12 +
  p1 +
  p2
```

![Two points, at (-2, -1) and (2, 1), with a line through them that
extends to the edges of the
plot.](lines_files/figure-html/fig-through-1.png)

Figure 3: The line through two points

Shapes give lines too: `@tangent_at()` of a circle or an ellipse is the
line that touches it at an angle, and a segment’s `@line` runs along it.

## Where lines cross

[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
finds where a line crosses another line or a shape:

``` r

l1 <- ob_line(slope = 0.5, intercept = 0, color = "#2B748E")
l2 <- ob_line(slope = -1, intercept = 1, color = "#2B748E")
c1 <- ob_circle(radius = 2.5)

bp +
  l1 +
  l2 +
  c1 +
  intersection(l1, l2, color = "#A41E35", size = 3) +
  intersection(l1, c1, color = "#2B748E", size = 3)
```

![A rising line and a falling line cross at a red point; a circle at the
origin is crossed by the rising line at two blue
points.](lines_files/figure-html/fig-intersect-1.png)

Figure 4: Where two lines cross each other and a circle

Lines that never cross (parallel lines) have no intersection, and a line
that misses a shape gives no points.

## Projections and distances

A point can be *projected* onto a line: the projection is the point on
the line nearest to it, where a perpendicular from the point meets the
line.
[`distance()`](https://wjschne.github.io/ggdiagram/reference/distance.md)
is the length of that perpendicular:

``` r

p <- ob_point(3, -2, color = "#A41E35")
l <- ob_line(slope = 2, intercept = 2, color = "#2B748E")
p_on_l <- projection(p, l)

distance(p, l)
#> [1] 4.472136

bp +
  l +
  ob_segment(
    p_on_l,
    p,
    linetype = "dashed",
    label = round(distance(p, l), 2),
    label_sloped = TRUE
  ) +
  p +
  p_on_l
```

![A rising line and a point below and to the right of it; a dashed
segment runs from the point to the line at a right angle, labeled with
its length, 4.47.](lines_files/figure-html/fig-project-1.png)

Figure 5: A point, its projection onto a line, and the distance between
them

`projection(p, l)` can also be written `l@projection(p)`.

## Reflections

A line can act as a mirror:
[`reflect()`](https://wjschne.github.io/ggdiagram/reference/reflect.md)
moves a point or a shape to the other side of a line. The
[Transformations](https://wjschne.github.io/ggdiagram/articles/transformations.md)
article explains reflection, along with the other ways to move, turn,
resize, stretch, and slant shapes.
