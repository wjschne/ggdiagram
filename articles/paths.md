# Paths

### Base Plot

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)
# my_colors <- viridis::viridis(2, begin = .25, end = .5)
my_colors <- c("#3B528B", "#21908C")

bp <- ggdiagram(font_family = my_font, font_size = 16, theme_function = theme_minimal) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Paths

The `path` function creates an object that connects points along a path.

``` r

p <- ob_point(c(-4,-3,4), c(0,-2, 0), color = "dodgerblue")
bp + 
  ob_path(p) +
  p
```

![](paths_files/figure-html/fig-path-1.png)

Figure 1: Plotting a path.

## Path Labels

The label of a path is created with
[`geomtextpath::geom_labelpath`](https://allancameron.github.io/geomtextpath/reference/geom_textpath.html),
and thus will curve if the path is curved.

``` r

p_curve <- tibble::tibble(x = seq(-4, 4, 0.1), 
                  y = (pnorm(x) * 8 - 4)) |>
  ob_point()



bp +
  ob_path(
    p = p_curve,
    label = ob_label(
      "A path label will curve along the path.",
      vjust = -0.1,
      size = 20,
      color = "dodgerblue4"
    ),
    arrowhead_length = 8,
    arrow_head = arrowhead()
  )
```

![](paths_files/figure-html/fig-pathlabel-1.png)

Figure 2: A path with a curved label

You can control the position of the path label with either the label’s
`position` or `hjust` properties.

``` r

bp +
  ob_path(
    p = p_curve,
    label = ob_label(
      "A path label will curve along the path.",
      vjust = -0.1,
      size = 20,
      color = "dodgerblue4",
      position = 0.1
    ),
    arrowhead_length = 8,
    arrow_head = arrowhead()
  )
```

![](paths_files/figure-html/fig-labelposition-1.png)

Figure 3: A path with a curved label at position .1

## Multiple paths

To create multiple paths at once, specify a list or vector of point
objects.

``` r

bp +
  ob_path(c(p_curve, 
         p_curve * 0.5 + ob_point(2,-2),
         p_curve * 0.5 + ob_point(-2,2)), 
       color = c("orchid4",
                 "dodgerblue3",
                 "firebrick4"),
       label = c(".52", ".42", ".61"))
```

![](paths_files/figure-html/fig-multiplepath-1.png)

Figure 4: Multiple paths

## Color Gradients

It is possible to create color gradients along a path with the
`gradient` parameter. The gradient runs in a straight line from the
first point to the last point of the path, so it follows the path
closely only when the path does not double back on itself.

You can use a vector of two or more colors.

``` r

ggdiagram() +
  ob_path(
    p_curve, 
    gradient = c("red", "yellow", "blue"),
    linewidth = 3)
```

![](paths_files/figure-html/fig-pathgradient-1.png)

Figure 5: Color Gradients

The colors can come from any palette function (here, with some
transparency).

``` r

ggdiagram() +
  ob_path(
    p_curve, 
    gradient = viridis::viridis(10, alpha = .5),
    linewidth = 3)
```

![](paths_files/figure-html/fig-pathgradient2-1.png)

Figure 6: Color Gradients with a function

## Braces

A brace (`ob_brace`) is a curly bracket between two points. It is drawn
as a path, so it takes the same line styles (e.g., `color`, `linewidth`,
and `linetype`).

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
  ob_brace(p1, p2, color = my_colors[1], offset = .2) +
  ob_brace(p2,
           p1,
           depth = .75,
           color = my_colors[2],
           offset = .2) +
  ob_brace(p3, p4, color = my_colors[1], offset = .2) +
  ob_brace(p4,
           p3,
           depth = .75,
           color = my_colors[2],
           offset = .2) +
  bind(c(p1, p2, p3, p4))
```

![](paths_files/figure-html/fig-brace-1.png)

Figure 7: Braces point to the left of the direction from the first point
to the second.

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

![](paths_files/figure-html/fig-braceposition-1.png)

Figure 8: The position of the tip along the brace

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

![](paths_files/figure-html/fig-bracecurvature-1.png)

Figure 9: Lower curvature leaves more of the brace straight, and 0 makes
a square brace.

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

![](paths_files/figure-html/fig-braceradius-1.png)

Figure 10: With a fixed radius, braces of any length have the same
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
    label = c("pointed", "not pointed, curvature = 0.5", "not pointed, curvature = 0"),
    color = my_colors[2]
  )
```

![](paths_files/figure-html/fig-bracepointed-1.png)

Figure 11: Braces without a tip are brackets.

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

ggdiagram(my_font, font_size = 16) +
  {indicators <- ob_rectangle() |> 
  ob_array(3,
  label = paste0("*X*~", 1:3, "~"),
  color = my_colors[1]
)} +
  {indicator_brace <- ob_brace(
  indicators[1]@northwest,
  indicators[3]@northeast,
  depth = 0.4,
  offset = 0.2,
  curvature = .25,
  color = my_colors[1]
)} +
  {span_brace <- ob_brace(
  indicators[3]@southeast,
  indicators[1]@southwest,
  offset = 0.2,
  curvature = .25,
  label = "Indicators",
  color = my_colors[2]
)} +
  {latent <- ob_circle(
  radius = 1,
  label = "*X*",
  color = my_colors[1]
) |> 
  place(indicators[2], "above", 1.5)} +
  connect(latent, indicator_brace, resect = 2, color = my_colors[1])
```

![](paths_files/figure-html/fig-bracegroup-1.png)

Figure 12: A brace grouping the indicators of a latent variable

## Functions

[`ob_function()`](https://wjschne.github.io/ggdiagram/reference/ob_function.md)
draws the curve of a function, *y* = *f*(*x*), over a domain (`xlim`).
It is drawn as a path, so it takes the same styles and labels.

``` r

bp +
  ob_function(
    \(x) x ^ 3 / 4 - x,
    xlim = c(-3.5, 3.5),
    label = "*y* = *x*^3^/4 &minus; *x*",
    color = my_colors[1]
  )
#> Warning: Removed 14 rows containing missing values or values outside the scale range
#> (`geom_arrow_gradient()`).
#> Warning: Removed 14 rows containing missing values or values outside the scale range
#> (`geom_labelpath()`).
```

![](paths_files/figure-html/fig-function-1.png)

Figure 13: The curve of a function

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

![](paths_files/figure-html/fig-functiondensity-1.png)

Figure 14: A normal density with a shaded tail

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
  ob_segment(ob_point(x0, y0 - 1.2), ob_point(x0, y0 + 1.2), linetype = "dotted") +
  ob_point(x0, y0, color = my_colors[2])
```

![](paths_files/figure-html/fig-functionregression-1.png)

Figure 15: Normal distributions of *Y* around a regression line
