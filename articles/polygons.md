# Polygons

A polygon is a closed shape with straight sides. ggdiagram makes
polygons from any set of points, and has functions for four special
kinds: regular polygons
([`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)),
stars
([`ob_star()`](https://wjschne.github.io/ggdiagram/reference/ob_star.md)),
trapezoids
([`ob_trapezoid()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)
and
[`ob_parallelogram()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)),
and Reuleaux polygons
([`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)),
whose sides are arcs. Block arrows
([`ob_block_arrow()`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md))
are drawn as polygons too. Like other shapes, all of them can be
labeled, rounded, placed, and connected.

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

## Polygons from points

[`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)
joins points in order and closes the shape. A label goes at the
polygon’s centroid (the average of its points) by default, and
`vertex_radius` rounds its corners, as a
[`unit()`](https://rdrr.io/r/grid/unit.html) or a number in plot units:

``` r

p <- ob_point(x = c(-4, -3, 4, 3, -1), y = c(0, 4, 3, -3, -4))

bp +
  ob_polygon(
    p,
    vertex_radius = 0.4,
    fill = "#2B748E",
    color = NA,
    label = ob_label("My<br>polygon", color = "white", fill = NA, size = 20)
  )
```

![A dark blue five-sided shape with rounded corners filling most of the
plot, with the white label My polygon near its
middle.](polygons_files/figure-html/fig-polygon-1.png)

Figure 1: A polygon from five points, with a label and rounded corners

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
aims at the polygons’ centroids and stops at their edges:

``` r

p1 <- ob_polygon(0.5 * p - ob_point(1.9, 1.9), fill = "#2B748E", color = NA)
p2 <- ob_polygon(0.5 * p + ob_point(1.9, 1.9), fill = "#A41E35", color = NA)

bp +
  p1 +
  p2 +
  connect(p1, p2, resect = 1, label = ".45", color = "black")
```

![Two small copies of the five-sided shape, one at the lower left in
blue and one at the upper right in red, joined by an arrow labeled .45
from the edge of one to the edge of the
other.](polygons_files/figure-html/fig-connect-1.png)

Figure 2: An arrow between two polygons

## Regular polygons

[`ob_ngon()`](https://wjschne.github.io/ggdiagram/reference/ob_ngon.md)
makes a regular polygon from its center, its number of sides `n`, and
its `radius` (from the center to a corner). `side_length` or `apothem`
(from the center to the middle of a side) can be given instead of
`radius`:

``` r

ng <- ob_ngon(n = 8, radius = 4, angle = 22.5, fill = "#2B748E", color = NA)
side1 <- ng@segment[1]

bp +
  ng +
  ob_segment(
    ng@center,
    ng@vertices[1],
    color = "white",
    label = ob_label(
      paste0("radius = ", ng@radius),
      color = "white",
      fill = NA,
      vjust = 1.2
    )
  ) +
  ob_segment(
    ng@center,
    side1@midpoint(),
    color = "white",
    label = ob_label(
      paste0("apothem = ", round(ng@apothem, 2)),
      color = "white",
      fill = NA,
      vjust = -0.2
    )
  ) +
  ob_label(
    paste0("side = ", round(ng@side_length, 2)),
    side1@midpoint(),
    angle = side1@line@angle,
    vjust = -0.2,
    fill = NA
  )
```

![A blue octagon with white segments from its center to a corner,
labeled radius = 4, and to the middle of a side, labeled apothem = 3.7;
the length of that side, 3.06, is written along
it.](polygons_files/figure-html/fig-ngon-1.png)

Figure 3: The radius, apothem, and side length of a regular octagon

`@vertices` are the corners, and `@segment` the sides, as
[segments](https://wjschne.github.io/ggdiagram/articles/segments.md).
Several polygons can be made at once:

``` r

ggdiagram() +
  ob_ngon(
    n = 12:3,
    radius = 4 * seq(1, 0.1, length.out = 10)^0.7,
    angle = 90,
    fill = viridis::viridis(n = 10, begin = 0.2, end = 0.8) %>%
      tinter::lighten(0.6),
    color = "white",
    linewidth = 1
  )
```

![Ten regular polygons nested inside one another, from a large
twelve-sided one on the outside to a small triangle in the
middle.](polygons_files/figure-html/fig-ngons-1.png)

Figure 4: Regular polygons from 3 to 12 sides, one inside the next

## Stars

[`ob_star()`](https://wjschne.github.io/ggdiagram/reference/ob_star.md)
makes a star from its center, its number of points `n`, its `radius`
(from the center to each tip), and its `inner_radius` (from the center
to each notch between tips). The default `inner_radius` makes a classic
star, whose edges line up across the notches; smaller values make deeper
notches. Stars point up unless given another `angle`.

``` r

ggdiagram() +
  ob_star(color = NA, radius = 1) |>
  ob_array(
    k = c(3, 5),
    sep = 1,
    n = rep(4:8, 3),
    inner_radius = rep(c(0.692, 0.577, 0.382), each = 5),
    fill = rep(c("#2B748E", "#AD7422", "#A41E35"), each = 5)
  )
```

![A grid of fifteen stars in three rows and five columns; the number of
points rises from 4 to 8 across the columns, and the notches between
points are shallowest in the top row and deepest in the bottom
row.](polygons_files/figure-html/fig-stars-1.png)

Figure 5: Stars with 4 to 8 points (columns), with deeper notches in
lower rows

As with other shapes, `@point_at()`,
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md),
and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
find a star’s edge, and `vertex_radius` rounds its points:

``` r

st <- ob_star(radius = 3, vertex_radius = 0.1, fill = "#2B748E", color = NA)

bp +
  st +
  ob_segment(st@center, st@vertices[1:2], color = "white") +
  connect(ob_point(c(-4, 4), -3.5), st, color = "#A41E35")
```

![A blue five-pointed star with slightly rounded points; white segments
run from its center to a tip and to a notch, and two red arrows from the
lower corners of the plot end at the star's
edge.](polygons_files/figure-html/fig-star-1.png)

Figure 6: The radius and inner radius of a star with rounded points, and
arrows that meet its edge

## Trapezoids and parallelograms

[`ob_trapezoid()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)
makes a trapezoid from its center, the `width` of its bottom side, its
`height`, and the angles inside its two bottom corners, `left_angle` and
`right_angle` (60 degrees unless given). Angles under 90 lean the sides
in, angles over 90 lean them out, and 90 makes a side upright. When the
two angles add up to 180, the sides are parallel:
[`ob_parallelogram()`](https://wjschne.github.io/ggdiagram/reference/ob_trapezoid.md)
is a trapezoid with `right_angle = 120`, and the middle shape below is
one. The center is the middle of the line halfway up, so a label sits in
the middle, and `angle` turns the whole shape. In flowcharts, a
parallelogram stands for input or output and a trapezoid for a manual
step:

``` r

steps <- ob_trapezoid(
  ob_point(0, c(2.5, 0, -2.5)),
  width = 4,
  height = 1.2,
  left_angle = c(60, 60, 90),
  right_angle = c(60, 120, 110),
  label = ob_label(
    c("Collect forms", "Enter data", "Review"),
    color = "white",
    fill = NA
  ),
  fill = c("#AD7422", "#2B748E", "#A41E35"),
  color = NA
)

bp +
  steps +
  connect(steps[1:2], steps[2:3], color = "black")
```

![Three four-sided shapes stacked from top to bottom and joined by
arrows; a gold trapezoid narrower at the top labeled Collect forms, a
blue parallelogram leaning right labeled Enter data, and a red shape
with an upright left side and a right side leaning out labeled
Review.](polygons_files/figure-html/fig-trapezoids-1.png)

Figure 7: A trapezoid, a parallelogram, and a right trapezoid, with
arrows that meet their edges

## Block arrows

[`ob_block_arrow()`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md)
makes a filled arrow, for a flow or a step between stages. Before it is
turned by `angle`, it points right and fills a box `width` long and
`height` high, so it lines up with rectangles of the same size.
`head_length` and `shaft_height` (both half the `height` unless given)
shape the head and the shaft.
[`ob_double_arrow()`](https://wjschne.github.io/ggdiagram/reference/ob_block_arrow.md)
puts a head at each end:

``` r

stages <- ob_rectangle(
  ob_point(c(-3, 0, 3), 1),
  width = 1.6,
  height = 1,
  label = c("Plan", "Do", "Check"),
  color = "black"
)

bp +
  stages +
  ob_block_arrow(
    ob_point(c(-1.5, 1.5), 1),
    width = 1,
    height = 0.8,
    fill = "#2B748E",
    color = NA
  ) +
  ob_double_arrow(
    ob_point(0, -1),
    width = 7.6,
    height = 0.8,
    shaft_height = 0.3,
    fill = "#AD7422",
    color = NA
  )
```

![Three white boxes in a row labeled Plan, Do, and Check, with a blue
block arrow between each pair pointing right, and a long gold arrow with
a head at each end beneath
them.](polygons_files/figure-html/fig-block-arrows-1.png)

Figure 8: Block arrows between stages, and a double arrow

## Reuleaux polygons

A Reuleaux polygon starts as a regular polygon with an odd number of
sides. Each side is replaced by an arc centered on the opposite corner.
The result has the same width in every direction, so it rolls as
smoothly as a circle. With an even number of sides,
[`ob_reuleaux()`](https://wjschne.github.io/ggdiagram/reference/ob_reuleaux.md)
makes a shape that looks similar but does not have a constant width;
with `n = 2`, it makes a lens.

``` r

ggdiagram() +
  ob_reuleaux(
    center = ob_point(c(-3, 0, 3), 0),
    n = c(3, 4, 2),
    fill = c("#F6E3E6", "#F7EEE4", "#DEEFEC"),
    color = c("#A41E35", "#AD7422", "#2B748E")
  )
```

![Three shapes in a row; a triangle with bulging sides, a square with
bulging sides, and a lens made of two
arcs.](polygons_files/figure-html/fig-reuleaux-1.png)

Figure 9: A Reuleaux triangle, a Reuleaux-like square, and a lens

Like regular polygons, several can be made at once:

``` r

ggdiagram() +
  ob_reuleaux(
    n = seq(13, 3, -2),
    radius = seq(2, 1, -0.2),
    fill = viridis::viridis(
      n = 6,
      begin = 0.2,
      end = 0.8) %>%
      tinter::lighten(0.6),
    color = "white",
    linewidth = 1
  )
```

![Six Reuleaux polygons nested inside one another, from a thirteen-sided
one on the outside to a triangle in the
middle](polygons_files/figure-html/fig-reuleauxs-1.png)

Figure 10: Reuleaux polygons with 13, 11, 9, 7, 5, and 3 sides, one
inside the next
