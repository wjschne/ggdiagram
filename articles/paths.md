# Paths

A path is a line through a series of points, turning at each one. Where
a [segment](https://wjschne.github.io/ggdiagram/articles/segments.md)
joins two points, a path can join any number, so it draws zigzags,
routes around other shapes, and, with points close enough together,
smooth curves. Paths carry the same arrowheads, labels, and color
gradients as segments, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
makes them for arrows with right-angle bends. Braces and the curves of
functions are drawn as paths too, and they have sections of their own at
the end of this article.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md) and
[segments](https://wjschne.github.io/ggdiagram/articles/segments.md)
articles, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)

my_colors <- c("#2B748E", "#A41E35", "#AD7422")

bp <- ggdiagram(
  font_family = my_font,
  font_size = 16,
  theme_function = theme_minimal
) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making paths

[`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
makes a path from an `ob_point` object with two or more points. The path
runs through them in order:

``` r

zigzag <- ob_point(c(-3, -1, 1, 3), c(-2, 2, -2, 2))

bp +
  ob_path(zigzag) +
  zigzag
```

![A zigzag line from (-3, -2) up to (-1, 2), down to (1, -2), and up to
(3, 2), with a point at each
corner.](paths_files/figure-html/fig-path-1.png)

Figure 1: A path through four points

To end a path where it started, repeat the first point at the end:

``` r

triangle <- ob_point(c(-3, 0, 3), c(-2, 3, -2))

bp +
  ob_path(triangle[c(1, 2, 3, 1)], color = my_colors[1], linewidth = 1)
```

![A triangle outline with corners at (-3, -2), (0, 3), and (3,
-2).](paths_files/figure-html/fig-closed-1.png)

Figure 2: A closed path

A closed path is only an outline. For a shape with a fill, use
[`ob_polygon()`](https://wjschne.github.io/ggdiagram/reference/ob_polygon.md)
(see the
[polygons](https://wjschne.github.io/ggdiagram/articles/polygons.md)
article).

## Many paths at once

One `ob_path` can hold many paths. Give
[`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
a list of `ob_point` objects, one per path. Styles and labels with one
value per path are matched to the paths in order:

``` r

zigzags <- list(
  zigzag * 0.5 + ob_point(0, 2.5),
  zigzag * 0.5,
  zigzag * 0.5 + ob_point(0, -2.5)
)

bp +
  ob_path(zigzags, color = my_colors, linewidth = 1)
```

![Three zigzag lines stacked one above the other, in blue, red, and
gold.](paths_files/figure-html/fig-many-1.png)

Figure 3: Three paths made with one call

## Smooth curves

A path through points close together looks smooth. Here a path runs
through 81 points of an S-shaped curve:

``` r

x <- seq(-4, 4, 0.1)
s_curve <- ob_point(x, pnorm(x) * 8 - 4)

bp +
  ob_path(s_curve, color = my_colors[1], linewidth = 1)
```

![An S-shaped curve rising from the lower left corner of the plot to the
upper right corner, steepest in the
middle.](paths_files/figure-html/fig-curve-1.png)

Figure 4: A path through 81 points of an S-shaped curve

When the curve comes from a function,
[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
finds the points itself (see [Functions](#functions) below).

## Points along a path

`@midpoint()` finds a point along a path. As with segments, `position`
runs from 0 at the start to 1 at the end, and it is a share of the
path’s whole length, not of its number of points:

``` r

positions <- c(0, 0.25, 0.5, 0.75, 1)
zigzag_path <- ob_path(zigzag)

bp +
  zigzag_path +
  zigzag_path@midpoint(positions)@label(
    label = as.character(positions),
    plot_point = TRUE,
    color = my_colors[2],
    fill = NA,
    polar_just = ob_polar(degree(0), 1.5)
  )
```

![The zigzag path, with labeled points at its start, its end, and a
quarter, half, and three quarters of the way along it; the halfway point
is at the middle of the second
leg.](paths_files/figure-html/fig-midpoint-1.png)

Figure 5: Points at positions 0, 0.25, 0.5, 0.75, and 1 along a path

## Arrows

`arrow_head` and `arrow_fins` put an arrowhead at the end of a path and
fins at its start, and `resect` shortens the path at both ends, in
millimeters. These work as they do on
[segments](https://wjschne.github.io/ggdiagram/articles/segments.html#arrows).
A path makes an arrow that goes around something in its way:

``` r

a <- ob_rectangle(ob_point(-3, -1), width = 1, height = 1, label = "A")
b <- ob_rectangle(ob_point(3, -1), width = 1, height = 1, label = "B")
obstacle <- ob_circle(ob_point(0, -1), radius = 1, fill = "gray90", color = NA)

route <- bind(c(
  a@north,
  a@north + ob_point(0, 2),
  b@north + ob_point(0, 2),
  b@north
))

ggdiagram(font_family = my_font, font_size = 16) +
  obstacle +
  a +
  b +
  ob_path(
    route,
    arrow_head = arrowhead(),
    resect = 1,
    color = my_colors[1],
    linewidth = 1
  )
```

![Two small squares, A at the left and B at the right, with a circle
between them; an arrow leaves the top of A, runs up, across above the
circle, and down into the top of
B.](paths_files/figure-html/fig-arrow-1.png)

Figure 6: An arrow that goes around a circle

## Elbow connectors

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arrow from the edge of one shape to the edge of another. With
`route`, the arrow runs in horizontal (h) and vertical (v) legs, as in
flowcharts, and the result is a path. `"hv"` runs across and then up or
down, with one corner, and `"vh"` runs up or down and then across.
`"hvh"` turns twice, with its vertical leg halfway between the shapes,
and `"vhv"` turns twice, with its horizontal leg halfway between them:

``` r

box <- redefault(ob_rectangle, width = 1, height = 0.7, color = my_colors[1])
centers <- ob_point(c(-2, 2, -2, 2), c(2, 2, -2, -2))
from <- box(centers + ob_point(-1.1, 0.9), label = "A")
to <- box(centers + ob_point(1.1, -0.9), label = "B")
routes <- c("hv", "vh", "hvh", "vhv")

bp +
  from +
  to +
  connect(from[1], to[1], route = routes[1], resect = 1) +
  connect(from[2], to[2], route = routes[2], resect = 1) +
  connect(from[3], to[3], route = routes[3], resect = 1) +
  connect(from[4], to[4], route = routes[4], resect = 1) +
  ob_label(routes, centers + ob_point(-1.1, 1.6), color = my_colors[2])
```

![Four pairs of boxes, A at the upper left and B at the lower right of
each quarter of the plot, joined by arrows with right-angle bends; each
pair is labeled above A with its route, hv, vh, hvh, or
vhv.](paths_files/figure-html/fig-routes-1.png)

Figure 7: The four elbow routes of
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)

When one shape leads to several, `trunk = TRUE` has the arrows share a
line that branches, with the crossbar at the same place for all. When
several lead to one, their lines merge into one arrowhead:

``` r

step <- redefault(
  ob_rectangle,
  width = 2,
  height = 0.8,
  color = my_colors[1]
)
invite <- step(ob_point(0, 3), label = "Invite")
ways <- step(
  ob_point(c(-3, 0, 3), 0),
  label = c("Letter", "Email", "Phone")
)
assess <- step(ob_point(0, -2.4), label = "Assess")
join <- redefault(connect, route = "vhv", trunk = TRUE, resect = 1)

ggdiagram(font_family = my_font, font_size = 16) +
  invite +
  ways +
  assess +
  join(invite, ways, label = c("*n* = 40", "*n* = 41", "*n* = 39")) +
  join(ways, assess)
```

![A box, Invite, has one line down from it that branches to three boxes
below, Letter, Email, and Phone. The branches are labeled n = 40, n =
41, and n = 39. Lines from the three boxes merge into one arrow to a box
at the bottom, Assess.](paths_files/figure-html/fig-trunk-1.png)

Figure 8: A line that branches to three boxes, and three lines that
merge

A number instead of `TRUE` moves the crossbar: 0.25 is close to the
shape that the arrows share, and 0.75 is close to the others. The
`route` is `"vhv"` for shapes above or below each other, and `"hvh"` for
shapes side by side. Only arrows from one shape, or to one shape, can
share a line, because otherwise no one could tell which leads to which.
A tree can be drawn with one call, in which each parent has a trunk of
its own:

``` r

nodes <- ob_circle(
  ob_point(c(0, -2, 2, -3, -1, 1, 3), c(4, 2, 2, 0, 0, 0, 0)),
  radius = 0.5,
  label = letters[1:7],
  id = letters[1:7],
  color = my_colors[1]
)
parents <- c("a", "a", "b", "b", "c", "c")
children <- c("b", "c", "d", "e", "f", "g")

ggdiagram(font_family = my_font, font_size = 16) +
  nodes +
  join(nodes[parents], nodes[children])
```

![Circle a branches to b and c. Circle b branches to d and e, and c
branches to f and g.](paths_files/figure-html/fig-trunktree-1.png)

Figure 9: A tree with a trunk for each parent

Labels on elbow connectors are level unless `label_sloped = TRUE`.
`vertex_radius` rounds the corners into quarter circles of that radius,
in plot units:

``` r

a2 <- box(ob_point(-2.5, 1), label = "A")
b2 <- box(ob_point(2.5, -1), label = "B")

ggdiagram(font_family = my_font, font_size = 16) +
  a2 +
  b2 +
  connect(a2, b2, route = "vhv", vertex_radius = 0.4, resect = 1)
```

![Box A at the upper left and box B at the lower right, joined by an
arrow that runs down from A, turns right along a rounded corner, runs
across, and turns down along another rounded corner into the top of
B.](paths_files/figure-html/fig-vertexradius-1.png)

Figure 10: An elbow connector with rounded corners

## Labels

A path’s label is set along the path, so it bends where the path bends:

``` r

bp +
  ob_path(
    s_curve,
    label = ob_label(
      "A path label will curve along the path.",
      vjust = -0.1,
      size = 20,
      color = my_colors[1]
    ),
    arrow_head = arrowhead()
  )
```

![The S-shaped curve, with the sentence "A path label will curve along
the path." written just above it, following its
bends.](paths_files/figure-html/fig-pathlabel-1.png)

Figure 11: A label that curves along a path

The label is halfway along the path by default. The label’s `position`
moves it, from 0 at the start to 1 at the end:

``` r

bp +
  ob_path(
    s_curve,
    label = ob_label(
      "Near the start",
      vjust = -0.1,
      size = 20,
      color = my_colors[1],
      position = 0.1
    ),
    arrow_head = arrowhead()
  )
```

![The S-shaped curve, with a short label near its lower left end,
curving with it.](paths_files/figure-html/fig-labelposition-1.png)

Figure 12: A label at position 0.1

A label set along a path bends at every corner, which is hard to read on
a zigzag. With `label_sloped = FALSE`, the label is level, at the same
place along the path:

``` r

bp +
  ob_path(zigzag, label = "halfway", label_sloped = FALSE)
```

![The zigzag path with a level label reading "halfway" at its middle,
where the second leg crosses the center of the
plot.](paths_files/figure-html/fig-labellevel-1.png)

Figure 13: A level label on a zigzag path

When one `ob_path` holds several paths, give one label per path. Here
each path’s middle leg is level, so the labels at the default position
are level too:

``` r

arch <- ob_point(c(-1, -0.5, 0.5, 1), c(0, 1, 1, 0))
arches <- list(
  arch * 3 + ob_point(0, -3),
  arch * 2 + ob_point(0, -3),
  arch * 1 + ob_point(0, -3)
)

bp +
  ob_path(arches, color = my_colors, label = c(".52", ".42", ".61"))
```

![Three nested arches, in blue, red, and gold, each rising from the
bottom of the plot to a flat top; the flat tops are labeled .52, .42,
and .61.](paths_files/figure-html/fig-labels-1.png)

Figure 14: Labels on three paths

## Color gradients

`gradient` changes the color of a path from its start to its end. It
takes 2 or more colors. The gradient runs in a straight line from the
first point of the path to the last, so it follows the path closely only
when the path does not double back on itself.

``` r

bp +
  ob_path(
    s_curve,
    gradient = my_colors[c(1, 3, 2)],
    linewidth = 3
  )
```

![The S-shaped curve drawn thick, changing from blue at the lower left
through gold to red at the upper
right.](paths_files/figure-html/fig-gradient-1.png)

Figure 15: A path that changes color from start to end

The colors can come from any palette function, here with some
transparency:

``` r

bp +
  ob_path(
    s_curve,
    gradient = viridis::viridis(10, alpha = 0.5),
    linewidth = 3
  )
```

![The S-shaped curve drawn thick and partly transparent, changing from
dark purple at the lower left through green to yellow at the upper
right.](paths_files/figure-html/fig-gradient2-1.png)

Figure 16: A gradient from a palette function

## Braces

A brace
([`ob_brace()`](https://wjschne.github.io/ggdiagram/reference/ob_brace.md))
is a curly bracket between two points. It is drawn as a path, so it
takes the same line styles (e.g., `color`, `linewidth`, and `linetype`).

The tip of the brace points to the left of the direction from the first
point to the second. A brace from left to right points up, and a brace
from right to left points down. The `depth` argument sets how far the
tip sticks out from the line between the points (0.25 by default). A
negative depth points the brace the other way.

``` r

p1 <- ob_point(-2, -2)
p2 <- ob_point(2, -2)
p3 <- ob_point(0, 3)
p4 <- ob_point(0, -1)

bp +
  ob_brace(p1, p2, color = my_colors[1], offset = 0.2) +
  ob_brace(p2, p1, depth = 0.75, color = my_colors[2], offset = 0.2) +
  ob_brace(p3, p4, color = my_colors[1], offset = 0.2) +
  ob_brace(p4, p3, depth = 0.75, color = my_colors[2], offset = 0.2) +
  bind(c(p1, p2, p3, p4))
```

![Four points, two on a horizontal line and two on a vertical line.
Between each pair are two braces, a shallow blue one from the first
point to the second and a deeper red one back again, pointing opposite
ways.](paths_files/figure-html/fig-brace-1.png)

Figure 17: Braces point to the left of the direction from the first
point to the second.

The tip is in the middle of the brace unless `position` moves it, from 0
(at the first point) to 1 (at the second).

``` r

tip_position <- c(0.1, 0.5, 0.8)

bp +
  ob_brace(
    p1 = ob_point(-3, c(-2, 0, 2)),
    p2 = ob_point(3, c(-2, 0, 2)),
    position = tip_position,
    label = paste0("position = ", tip_position)
  )
```

![Three horizontal braces, one above the next, with tips a tenth, half,
and four fifths of the way from left to right, each labeled with its
position.](paths_files/figure-html/fig-braceposition-1.png)

Figure 18: The position of the tip along the brace

The tip splits a brace into two sections, each made of two quarter
ellipses with a straight run between them. The `curvature` argument is
the proportion of the shorter section that is curved. At 1, its quarter
ellipses meet, with no straight run. At 0.5 (the default), half of it is
straight. At 0, the corners are square, making a square brace. The
longer section has the same quarter ellipses as the shorter one, so both
sections curl alike.

``` r

brace_curvature <- c(0, 0.25, 0.5, 1)

bp +
  ob_brace(
    p1 = ob_point(-3, c(-3, -1.5, 0, 1.5)),
    p2 = ob_point(3, c(-3, -1.5, 0, 1.5)),
    depth = 0.6,
    curvature = brace_curvature,
    label = paste0("curvature = ", brace_curvature),
    color = my_colors[1]
  )
```

![Four horizontal braces, one above the next, labeled curvature = 0,
0.25, 0.5, and 1; the lowest has square corners, and each one above has
rounder, wider curls.](paths_files/figure-html/fig-bracecurvature-1.png)

Figure 19: Lower curvature leaves more of the brace straight, and 0
makes a square brace.

Because `curvature` is a proportion, longer braces have wider curls. To
keep the curls the same size whatever the length, set `radius`, the
width of each quarter ellipse, which replaces `curvature`. Each quarter
ellipse rises half the depth, so a radius of half the depth makes
quarter circles.

``` r

bp +
  ob_brace(
    p1 = ob_point(c(-3, -2, -1), c(-2, 0, 2)),
    p2 = ob_point(c(3, 2, 1), c(-2, 0, 2)),
    depth = 0.6,
    radius = 0.2,
    color = my_colors[1]
  )
```

![Three horizontal braces of different lengths, the longest at the
bottom and the shortest at the top, all with curls of the same
size.](paths_files/figure-html/fig-braceradius-1.png)

Figure 20: With a fixed radius, braces of any length have the same
curls.

With `pointed = FALSE`, the brace has no tip: it is a bracket with one
quarter ellipse at each end. `curvature` is still the proportion of the
shorter section that is curved, so with `curvature = 1` and
`position = 0.5`, the bracket is half an ellipse. The `tip` property and
the label are at `depth`, at `position`.

``` r

bp +
  ob_brace(
    p1 = ob_point(-3, c(-2, 0, 2)),
    p2 = ob_point(3, c(-2, 0, 2)),
    depth = 0.6,
    pointed = c(TRUE, FALSE, FALSE),
    curvature = c(0.5, 0.5, 0),
    label = c(
      "pointed",
      "not pointed, curvature = 0.5",
      "not pointed, curvature = 0"
    ),
    color = my_colors[2]
  )
```

![Three horizontal braces, labeled pointed at the bottom, then not
pointed with curvature 0.5, a bracket with rounded ends, and not pointed
with curvature 0, a bracket with square
ends.](paths_files/figure-html/fig-bracepointed-1.png)

Figure 21: Braces without a tip are brackets.

## Grouping objects with a brace

A label with no center goes just beyond the tip. The `tip` property
gives the tip’s location, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
starts or ends a connector there. Here a brace groups three indicators
of a latent variable, and the latent variable connects to the brace’s
tip.

The braces start and end at the corners of the indicators, and `offset`
moves each one 0.2 units away from them. A positive `offset` moves a
brace toward the side its tip points to, and a negative one moves it the
other way.

``` r

indicators <- ob_rectangle() |>
  ob_array(3, label = paste0("*X*~", 1:3, "~"), color = my_colors[1])

indicator_brace <- ob_brace(
  indicators[1]@northwest,
  indicators[3]@northeast,
  depth = 0.4,
  offset = 0.2,
  curvature = 0.25,
  color = my_colors[1]
)

span_brace <- ob_brace(
  indicators[3]@southeast,
  indicators[1]@southwest,
  offset = 0.2,
  curvature = 0.25,
  label = "Indicators",
  color = my_colors[2]
)

latent <- ob_circle(radius = 1, label = "*X*", color = my_colors[1]) |>
  place(indicators[2], "above", 1.5)

ggdiagram(font_family = my_font, font_size = 16) +
  indicators +
  indicator_brace +
  span_brace +
  latent +
  connect(latent, indicator_brace, resect = 2, color = my_colors[1])
```

![Three squares in a row labeled X1, X2, and X3, with a blue brace above
them pointing up and a red brace below them labeled Indicators; a circle
labeled X above the squares has an arrow to the tip of the upper
brace.](paths_files/figure-html/fig-bracegroup-1.png)

Figure 22: A brace grouping the indicators of a latent variable

## Functions

[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
draws the curve of a function, *y* = *f*(*x*), over a domain (`xlim`).
It is drawn as a path, so it takes the same styles and labels.

``` r

bp +
  ob_function(
    \(x) x ^ 3 / 4 - x,
    xlim = c(-3, 3),
    label = "*y* = *x*^3^/4 &minus; *x*",
    color = my_colors[1]
  )
```

![A cubic curve that rises from the lower left, peaks, dips, and rises
again to the upper right, labeled y = x cubed over 4 minus
x.](paths_files/figure-html/fig-function-1.png)

Figure 23: The curve of a function

Unlike
[`ggplot2::stat_function()`](https://ggplot2.tidyverse.org/reference/geom_function.html),
the curve is an object that can be moved, stretched, and turned without
changing the plot’s scales. `origin` says where the function’s point (0,
0) goes, `x_scale` and `y_scale` stretch the curve (or `height` sets how
far its farthest point is from its axis), and `angle` turns it about
`origin`.

The `@point_at()` function gives the point of the curve at the
function’s own *x*, `@area()` makes a polygon of the region under the
curve, and `@tangent_at()` and `@normal_at()` give the tangent line and
points perpendicular to the curve. Here a standard normal density is
shrunk to half its width and 3 units high, with its upper tail shaded:

``` r

nd <- ob_function(
  dnorm,
  xlim = c(-4, 4),
  origin = ob_point(0, -2),
  x_scale = 0.5,
  height = 3,
  color = my_colors[1]
)
z <- 1.645
p_z <- nd@point_at(z)

bp +
  nd@area(from = z, fill = my_colors[2], alpha = 0.5) +
  nd +
  ob_segment(ob_point(p_z@x, -2), p_z, color = my_colors[2]) +
  ob_label("*z* = 1.645", ob_point(p_z@x, -2), vjust = 1, size = 14) +
  ob_label("5%", nd@normal_at(2.2, distance = 0.3), size = 14)
```

![A bell curve centered at the bottom middle of the plot, with the
region under its right tail shaded red, a vertical line at the start of
the shaded region labeled z = 1.645, and the label 5% beside the
tail.](paths_files/figure-html/fig-functiondensity-1.png)

Figure 24: A normal density with a shaded tail

Because a curve can be placed and turned, it can be part of a larger
diagram. Here normal densities, turned a quarter turn clockwise, show
the distribution of *Y* around a regression line at three values of *X*.
Each density’s `origin` is on the line, so its center is there too, and
`x_scale = 0.4` makes its standard deviation 0.4 units:

``` r

x0 <- c(-2.5, 0, 2.5)
y0 <- 0.6 * x0

bp +
  ob_segment(ob_point(-4, -2.4), ob_point(4, 2.4), color = my_colors[2]) +
  ob_function(
    dnorm,
    xlim = c(-3, 3),
    origin = ob_point(x0, y0),
    x_scale = 0.4,
    height = 1,
    angle = -90,
    color = my_colors[1]
  ) +
  # each density's axis, from x = -3 to 3 in the function's units
  ob_segment(
    ob_point(x0, y0 - 1.2),
    ob_point(x0, y0 + 1.2),
    linetype = "dotted"
  ) +
  ob_point(x0, y0, color = my_colors[2])
```

![A rising red regression line with three blue bell curves standing
sideways on it, at the left, middle, and right, each centered on the
line and bulging to the right, with a dotted vertical axis through
each.](paths_files/figure-html/fig-functionregression-1.png)

Figure 25: Normal distributions of *Y* around a regression line
