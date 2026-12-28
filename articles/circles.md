# Circles

Circles are the simplest closed shapes in ggdiagram, and the ideas in
this article apply to the other shapes too: every shape has points on
its edge at any angle, can be placed beside other shapes, and can be
connected to them with arrows that run from edge to edge.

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

## Making circles

A circle is set by its center and its radius, the distance from the
center to its edge. Both have defaults: the origin and 1.

``` r

c1 <- ob_circle(center = ob_point(0, 0), radius = 3)

bp +
  c1 +
  c1@center +
  ob_segment(
    c1@center,
    c1@east,
    label = paste0("*r* = ", c1@radius),
    label_sloped = FALSE
  )
```

![A circle of radius 3 centered on the origin, with its center marked
and a segment from the center to the right edge labeled r =
3.](circles_files/figure-html/fig-circle-1.png)

Figure 1: A circle with a center at the origin and a radius of 3

`c1@east` is the point on the edge straight to the right of the center.
A circle knows more about itself:

``` r

c1@diameter
#> [1] 6
c1@circumference
#> [1] 18.84956
c1@area
#> [1] 28.27433
```

`x` and `y` can be given in place of `center`. Like points, one
`ob_circle` can hold many circles, with styles for each:

``` r

bp +
  ob_circle(
    x = c(-2.5, 0, 2.7),
    radius = c(0.5, 1, 1.25),
    fill = c("#A41E35", "#AD7422", "#2B748E"),
    color = NA
  )
```

![Three filled circles of growing size in a row, colored red, gold, and
blue.](circles_files/figure-html/fig-many-1.png)

Figure 2: Three circles made with one call

## Labels in circles

A circle’s `label` goes in its center. For more control, give it an
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md).
Text is centered on the height of its font, whatever letters it has, so
that labels in a row share a baseline. In a small circle, a number then
looks a little high, and a letter that goes below the line a little low.
With `center_letters = TRUE`, each label is centered on the letters it
has:

``` r

symbols <- c("7", "*g*", "*x*^2^", "*u*~1~")

ggdiagram(font_family = my_font) +
  ob_circle(
    ob_point(3 * 1:4, 3),
    label = ob_label(symbols, size = 44, fill = NA)
  ) +
  ob_circle(
    ob_point(3 * 1:4, 0),
    label = ob_label(symbols, size = 44, fill = NA, center_letters = TRUE)
  )
```

![Two rows of four circles, labeled 7, g, x squared, and u with
subscript 1. In the bottom row, each label is exactly in the middle of
its circle.](circles_files/figure-html/fig-centerletters-1.png)

Figure 3: Labels centered on the height of the font (top) and on their
own letters (bottom)

It suits symbols and numbers. For words in a row, the default usually
looks better, because words centered one by one (e.g., “Home” and “age”)
sit at different heights. In a path diagram, choose the labels with
[`labels_of()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
(e.g., `restyle(dg, labels_of("latent"), center_letters = TRUE)`).

## Points on a circle

`@point_at()` finds the point on the edge at an angle, measured
counterclockwise from straight right (east):

``` r

theta <- degree(60)
p60 <- c1@point_at(theta)

bp +
  c1 +
  ob_segment(c1@center, p60) +
  ob_arc(radius = 1, end = theta, label = theta) +
  p60@label(plot_point = TRUE, polar_just = ob_polar(theta, 1.5))
```

![A circle of radius 3 with a segment from its center to the point on
its edge at 60 degrees; an arc near the center marks the 60 degree
angle.](circles_files/figure-html/fig-pointat-1.png)

Figure 4: The point on a circle at 60°

Several angles give several points, and named directions (e.g., `"top"`,
`"northeast"`, `"north-northeast"`) work in place of angles. The compass
points also have their own properties, such as `@north` and
`@southwest`.

``` r

positions <- c("top", 
               "bottom", 
               "left", 
               "right", 
               "northeast", 
               "north-northeast")

p <- c1@point_at(positions)

bp +
  c1 +
  p +
  ob_label(positions, p, polar_just = ob_polar(p@theta, 1.7))
```

![A circle with six points on its edge, each labeled with a direction
name such as top, left, and
northeast.](circles_files/figure-html/fig-named-1.png)

Figure 5: Points on a circle at named directions

`@tangent_at()` gives the
[line](https://wjschne.github.io/ggdiagram/articles/lines.md) that
touches the circle at an angle, and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
finds where a circle crosses a line, a segment, or another circle:

``` r

c2 <- ob_circle(ob_point(2.4, -1.6), radius = 1.2)

bp +
  c1 +
  c2 +
  c1@tangent_at(degree(45)) +
  c1@point_at(degree(45)) +
  intersection(c1, c2, color = "#A41E35", size = 3)
```

![A large circle with a line touching it at 45 degrees; a smaller circle
overlaps it on the right, and the two points where the circles cross are
marked in red.](circles_files/figure-html/fig-tangent-1.png)

Figure 6: A tangent line, and where two circles cross

## Placing circles

[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
moves a shape so that it sits in a direction from another, with a gap of
`sep` between their edges. `where` takes named directions or angles, and
several give several copies:

``` r

hub <- ob_circle(radius = 1, fill = "gray35", color = NA)
spokes <- ob_circle(
  radius = 0.6,
  fill = c("#A41E35", "#AD7422", "#2B748E", "#7C878E", "#A41E35", "#AD7422"),
  color = NA
) |>
  place(hub, where = degree(seq(0, 300, 60)), sep = 0.5)

bp +
  hub +
  spokes
```

![A gray circle in the center with six smaller colored circles around
it, evenly spaced, each the same distance from its
edge.](circles_files/figure-html/fig-place-1.png)

Figure 7: Six circles placed around a circle, 0.5 units from its edge

The named directions are east, right, east-northeast, northeast, top
right, above right, north-northeast, north, top, above, north-northwest,
northwest, top left, above left, west-northwest, west, left,
west-southwest, southwest, bottom left, below left, south-southwest,
south, bottom, below, south-southeast, southeast, bottom right, below
right, east-southeast.

[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
works the same way for points and lines: a point can be placed beside a
circle, and a circle beside a point.

With `fit`, a circle is drawn around other shapes instead. Its center is
the center of their bounding box, and it reaches the corners of that box
grown by `fit_sep` (0.25 by default):

``` r

pts <- ob_point(c(-2, 0, 2), c(-1, 1.5, -1))

bp +
  pts +
  ob_rectangle(fit = pts, fit_sep = 0, linetype = "dashed", color = "gray60") +
  ob_circle(fit = pts, fit_sep = 0)
```

![Three points, the dashed rectangle that bounds them, and a circle
passing through the rectangle's
corners.](circles_files/figure-html/fig-fit-1.png)

Figure 8: A circle fitted around three points, with no padding

## Connecting circles

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arrow between two shapes, from edge to edge along the line
between their centers. It takes labels and styles:

``` r

this <- ob_circle(
  ob_point(-2, 2),
  radius = 1,
  fill = "#2B748E",
  color = NA,
  label = ob_label("This", color = "white", fill = NA, size = 28)
)
that <- ob_circle(
  ob_point(1.5, -1.5),
  radius = 1.5,
  fill = "#A41E35",
  color = NA,
  label = ob_label("That", color = "white", fill = NA, size = 40)
)

bp +
  this +
  that +
  connect(this, that, resect = 2, label = "Causes", color = "black")
```

![A blue circle labeled This at the upper left and a larger red circle
labeled That at the lower right, with an arrow labeled Causes from the
edge of one to the edge of the
other.](circles_files/figure-html/fig-connect-1.png)

Figure 9: Two labeled circles connected by a labeled arrow

`resect = 2` leaves a 2 mm gap at each end. A connector takes its style
from the shape it starts at, so `color = "black"` keeps the arrow from
taking the first circle’s colors.

A circle can also be connected to a line, along the shortest path. To
reach the line elsewhere, connect to a point on it, such as
`@point_at_x()` straight across from the circle’s center:

``` r

cl <- ob_circle(ob_point(-2, 2), radius = 1)
l1 <- ob_line(slope = 2, intercept = 0)

bp +
  cl +
  l1 +
  connect(cl, l1) +
  connect(cl, l1@point_at_x(cl@center@x), color = "#A41E35")
```

![A circle at the upper left and a rising line; one arrow runs from the
circle to the line at a right angle, and another runs straight down to
it.](circles_files/figure-html/fig-connectline-1.png)

Figure 10: Arrows from a circle to a line, by the shortest path and
straight across

For curved, elbowed, and other kinds of arrows, see the
[paths](https://wjschne.github.io/ggdiagram/articles/paths.md) and
[Bézier curves](https://wjschne.github.io/ggdiagram/articles/bezier.md)
articles.
