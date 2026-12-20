# Rectangles

Rectangles are the boxes of most diagrams: steps in a flowchart,
observed variables in a path diagram, and frames around groups of
shapes. This article shows the ways to make a rectangle, the points and
sides it gives, rounded corners and rotation, and how to fit, place, and
connect rectangles.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)

bp <- ggdiagram(font_family = my_font, font_size = 16, theme_function = theme_minimal) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making rectangles

The usual way to make a rectangle is with its center, width, and height:

``` r

r1 <- ob_rectangle(
  center = ob_point(0, 1),
  width = 4,
  height = 2,
  color = "#2B748E",
  fill = "#DEEFEC"
)

bp +
  r1 +
  r1@center
```

![A light blue rectangle with a dark blue border from (-2, 0) to (2, 2),
with its center marked.](rectangles_files/figure-html/fig-rect-1.png)

Figure 1: A rectangle 4 units wide and 2 tall, centered at (0, 1)

Any information that fixes the four corners will do instead. All of
these make the same rectangle:

``` r

nw <- ob_point(-2, 2)
ne <- ob_point(2, 2)
sw <- ob_point(-2, 0)

# a corner, the width, and the height
r1 == ob_rectangle(northeast = ne, width = 4, height = 2)
#> [1] TRUE
# the center and a corner
r1 == ob_rectangle(center = ob_point(0, 1), northeast = ne)
#> [1] TRUE
# opposite corners
r1 == ob_rectangle(northeast = ne, southwest = sw)
#> [1] TRUE
# the two corners of one side, and the other dimension
r1 == ob_rectangle(northwest = nw, southwest = sw, width = 4)
#> [1] TRUE
r1 == ob_rectangle(northwest = nw, northeast = ne, height = 2)
#> [1] TRUE
```

Like other shapes, one `ob_rectangle` can hold many rectangles, and each
can have a label:

``` r

ggdiagram(font_family = my_font, font_size = 16) +
  ob_rectangle(
    x = c(-3, 0, 3),
    width = 2.4,
    height = 1.2,
    fill = c("#F6E3E6", "#F7EEE4", "#DEEFEC"),
    label = c("Input", "Process", "Output")
  )
```

![Three boxes in a row labeled Input, Process, and Output, filled with
light red, gold, and blue.](rectangles_files/figure-html/fig-many-1.png)

Figure 2: Three labeled rectangles made with one call

## Points and sides

A rectangle has named points at its center, its four corners, and the
middles of its four sides. `@point_at()` finds the point on its edge at
any angle from the center:

``` r

compass <- c("center", "north", "northeast", "east", "southeast", "south", "southwest", "west", "northwest")
pts <- bind(lapply(compass, \(n) S7::prop(r1, n)))

bp +
  r1 +
  pts@label(compass, plot_point = TRUE, size = 11, polar_just = ob_polar((pts - r1@center)@theta, 1.4)) +
  set_props(r1@point_at(degree(60)), color = "#A41E35", size = 3)
```

![The rectangle with its nine named points marked and labeled center,
north, northeast, east, southeast, south, southwest, west, and
northwest, and a red point on its top edge at 60 degrees from the
center.](rectangles_files/figure-html/fig-points-1.png)

Figure 3: The named points of a rectangle, and the point at 60°

`@side` holds the four sides as
[segments](https://wjschne.github.io/ggdiagram/articles/segments.md):

``` r

r1@side@north
#> ── <ob_segment> 
#> # A tibble: 1 × 7
#>       x     y  xend  yend arrow_head     arrowhead_length color  
#>   <dbl> <dbl> <dbl> <dbl> <list>                    <dbl> <chr>  
#> 1    -2     2     2     2 <ggdgr::_ [1]>                7 #2B748E

bp +
  r1 +
  set_props(r1@side@north, color = "#A41E35", linewidth = 2)
```

![The rectangle with its top side drawn as a thick red
segment.](rectangles_files/figure-html/fig-side-1.png)

Figure 4: The north side of a rectangle

## Rounded corners and rotation

`vertex_radius` rounds the corners. It can be a
[`unit()`](https://rdrr.io/r/grid/unit.html) (e.g., `unit(3, "mm")`) or
a number in plot units. Rounding does not move the corner points.
`angle` turns a rectangle about its center:

``` r

bp +
  ob_rectangle(ob_point(0, 2), width = 5, height = 1.5, vertex_radius = 0.4) +
  ob_rectangle(ob_point(0, -1.5), width = 5, height = 1.5, vertex_radius = 0.4, angle = 30)
```

![Two rectangles with rounded corners, one level at the top of the plot
and one tilted up 30 degrees below
it.](rectangles_files/figure-html/fig-round-1.png)

Figure 5: A rectangle with rounded corners, and the same rectangle
turned 30°

Angles can differ from one rectangle to the next. Here 72 thin
rectangles, each turned to point away from the center, make a starburst:

``` r

th <- degree(seq(0, 355, 5))
hole <- sqrt(2)
len <- 4 - hole

ggdiagram() +
  ob_rectangle(
    center = ob_polar(th, r = len / 2 + hole),
    width = len,
    height = 0.15,
    angle = th,
    color = NA,
    fill = colorRampPalette(c("#A41E35", "#AD7422", "#2B748E", "#A41E35"))(72)
  )
```

![Seventy-two thin bars radiating from a hole in the center, shading
from red through gold to blue around the
circle.](rectangles_files/figure-html/fig-starburst-1.png)

Figure 6: Many rectangles, each turned to its own angle

## Fitting a rectangle around other shapes

With `fit`, a rectangle is drawn around other shapes: one shape, a list
of shapes, or an `ob_shape_list`. It is their bounding box with
`fit_sep` (0.25 by default) added on every side, so it sets the center,
width, and height. This is how to frame a group:

``` r

group <- list(
  ob_circle(ob_point(-2, -1), radius = 0.75),
  ob_rectangle(ob_point(1.5, 0), width = 1.5, height = 1.5),
  ob_segment(ob_point(-2, 1), ob_point(0, 2))
)
frame <- ob_rectangle(fit = group, vertex_radius = 0.3, linetype = "dashed")

bp +
  group +
  frame +
  ob_label("Stage 1", center = frame@north, vjust = 0)
```

![A circle, a square, and a short segment inside a rectangle with
rounded corners, with the label Stage 1 just above the
rectangle.](rectangles_files/figure-html/fig-fit-1.png)

Figure 7: A labeled frame around a circle, a square, and a segment

## Placing and connecting rectangles

[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) puts
a rectangle beside another, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws arrows between them from edge to edge. To join particular sides,
connect their named points; `route` makes elbow connectors.
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
makes a version of
[`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
with new defaults, so every box has the same size and corners:

``` r

# a rectangle function with our defaults
box <- redefault(ob_rectangle, width = 2.4, height = 1.2, vertex_radius = 0.15)

start <- box(center = ob_point(-2.5, 1.5), label = "Start")
check <- box(label = "Check") |> place(start, where = "right", sep = 1.5)
done <- box(label = "Done") |> place(check, where = "below", sep = 1.2)

bp +
  start +
  check +
  done +
  connect(start, check, resect = 1) +
  connect(check, done, resect = 1) +
  connect(start@south, done@west, route = "vh", resect = 1, color = "#A41E35")
```

![A box labeled Start at the left with an arrow to a box labeled Check
to its right; below Check is a box labeled Done with an arrow down to
it, and an elbow arrow runs from the bottom of Start down and across to
the left side of Done.](rectangles_files/figure-html/fig-connect-1.png)

Figure 8: Boxes placed beside one another and connected, with an elbow
connector from the side of one to the top of another

See the [Getting
started](https://wjschne.github.io/ggdiagram/articles/ggdiagram.md)
article for a whole diagram built this way.
