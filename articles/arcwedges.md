# Arcs and Wedges

As a [segment](https://wjschne.github.io/ggdiagram/articles/segments.md)
is the part of a line between two points, an arc is the part of a circle
between two angles. In diagrams, arcs mark angles, make curved arrows
between shapes, and, filled in as wedges, make pie slices. An arc has
everything a
[circle](https://wjschne.github.io/ggdiagram/articles/circles.md) has (a
center, a radius, points at angles), plus a start and an end.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)

bp <- ggdiagram(font_family = my_font, 
                font_size = 16, 
                theme_function = theme_minimal) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making arcs

[`ob_arc()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
takes a center, a radius, and the angles where the arc starts and ends,
measured counterclockwise from straight right (east). A number is taken
as degrees;
[`degree()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
[`radian()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md),
and
[`turn()`](https://wjschne.github.io/ggdiagram/reference/ob_angle.md)
also work.

``` r

a1 <- ob_arc(center = ob_point(0, 0), 
             radius = 3, 
             start = 25, 
             end = 120)

arc_ends <- a1@midpoint(c(0, 1))

bp +
  a1 +
  ob_segment(a1@center, arc_ends, color = "gray60") +
  arc_ends@label(
    paste0(c(a1@start@degree, a1@end@degree), "°"),
    polar_just = ob_polar(degree(c(25, 120)), 1.5)
  )
```

![An arc of radius 3 centered on the origin, running counterclockwise
from 25 degrees to 120 degrees, with segments from the center to its two
ends labeled with their
angles.](arcwedges_files/figure-html/fig-arc-1.png)

Figure 1: An arc of radius 3 from 25° to 120°

`@theta` is the angle the arc spans, and `@arc_length` its length:

``` r

a1@theta
#> [1] "95°"
a1@arc_length
#> [1] 4.974188
```

## Arcs from a point

Sometimes the start or end of an arc must be at a particular point, and
the center can go wherever that puts it. `start_point` and `end_point`
do this:

``` r

p <- ob_point(0, 0)

bp +
  ob_arc(
    start = -45,
    end = 45,
    radius = 2,
    start_point = p,
    color = "#A41E35"
  ) +
  ob_arc(
    start = -45, 
    end = 45, 
    radius = 2, 
    end_point = p, 
    color = "#2B748E") +
  p
```

![Two arcs of radius 2 meeting at the origin; the red one starts there
and curves to the right, and the blue one ends there, coming from the
left.](arcwedges_files/figure-html/fig-startpoint-1.png)

Figure 2: Two arcs from -45° to 45°, one starting and one ending at the
origin

## Points along an arc

As with segments, `@midpoint()` finds points along an arc, from 0 at the
start to 1 at the end (0.5, halfway, by default). `@point_at()` finds
the point at an angle, as on a circle:

``` r

positions <- c(0, 0.5, 1)

bp +
  a1 +
  a1@midpoint(positions)@label(
    as.character(positions),
    plot_point = TRUE,
    polar_just = ob_polar(a1@start + a1@theta * positions, 1.5)
  )
```

![The arc from 25 to 120 degrees with points at its start, middle, and
end, labeled 0, 0.5, and
1.](arcwedges_files/figure-html/fig-midpoint-1.png)

Figure 3: Points at positions 0, 0.5, and 1 along an arc

## Labels

A label is placed outside the middle of an arc by default. `position` in
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
puts labels elsewhere along it, and `vjust`, `hjust`, and `polar_just`
adjust them:

``` r

bp +
  ob_arc(
    radius = 3,
    start = 25,
    end = 120,
    label = ob_label(
      c("Start", "Middle", "End"),
      position = positions,
      plot_point = TRUE
    )
  )
```

![The arc from 25 to 120 degrees with the labels Start, Middle, and End
at points along it.](arcwedges_files/figure-html/fig-label-1.png)

Figure 4: Labels at the start, middle, and end of an arc

To mark an angle, label the arc with the angle itself. `@auto_label()`
does this for an arc that is already made:

``` r

theta <- degree(c(20, 75))
rays <- ob_segment(ob_point(0, 0), ob_polar(theta, r = 3.5))
mark <- ob_arc(radius = 1, start = theta[1], end = theta[2])

bp +
  rays +
  mark +
  mark@auto_label()
```

![Two segments from the origin at 20 and 75 degrees, with a small arc
between them labeled 55°.](arcwedges_files/figure-html/fig-angle-1.png)

Figure 5: An arc marking the angle between two segments

## Marking angles

[`ob_angle_mark()`](https://wjschne.github.io/ggdiagram/reference/ob_angle_mark.md)
finds the angle for you. Give it three points, with the vertex in the
middle, or two segments. Right angles get a small square instead of an
arc, and `label = TRUE` writes the size of the other angles. Here, one
call marks all the angles of a triangle, each between the corners before
and after it:

``` r

corners <- ob_point(c(-3, 3, -3), c(-1.8, -1.8, 1.8))

bp +
  ob_polygon(corners, fill = NA) +
  ob_angle_mark(
    p1 = corners[c(3, 1, 2)],
    vertex = corners,
    p2 = corners[c(2, 3, 1)],
    label = TRUE
  )
```

![A right triangle with a small square in its right angle, and arcs in
its other two angles labeled 59° and
31°.](arcwedges_files/figure-html/fig-triangle-1.png)

Figure 6: The angles of a right triangle

In geometry, equal angles have the same number of ticks. Where two lines
cross, the angles across from each other are equal:

``` r

o <- ob_point(0, 0)
ends <- ob_point(c(3, -3, -3, 3), c(1.2, 1.2, -1.2, -1.2))

bp +
  ob_segment(ends[1:2], ends[3:4]) +
  ob_angle_mark(
    p1 = ends[c(4, 2)],
    vertex = o,
    p2 = ends[c(1, 3)],
    radius = 1,
    mark = mark_ticks(1)
  ) +
  ob_angle_mark(
    p1 = ends[c(1, 3)],
    vertex = o,
    p2 = ends[c(2, 4)],
    radius = 0.6,
    mark = mark_ticks(2)
  )
```

![Two crossing lines. The narrow angles on the left and right each have
an arc with one tick, and the wide angles above and below each have an
arc with two.](arcwedges_files/figure-html/fig-crossing-1.png)

Figure 7: Equal angles, marked with ticks

## Arrows

An arc can have arrowheads, like a segment, with `arrow_head`,
`arrow_fins`, and `length_head`:

``` r

bp +
  ob_arc(
    radius = 3,
    start = 0,
    end = 180,
    arrow_head = arrowhead(),
    arrow_fins = arrowhead(),
    length_head = 6,
    length_fins = 6
  )
```

![An arc over the top of a circle of radius 3, from 0 to 180 degrees,
with an arrowhead at each
end.](arcwedges_files/figure-html/fig-arrow-1.png)

Figure 8: A half circle with an arrowhead at each end

## Curved connectors

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arc between two shapes when `arc_bend` is given. `arc_bend` is
the ratio of the arc’s *sagitta* (its height above the straight line
between the ends) to half that line’s length. Values near 0 make a
nearly straight arc, and 1 or -1 make a half circle. Negative values
bend left, and positive values bend right. (`arc_bend = 0` is not
allowed; leave it out for a straight connector.)

The arc is aimed at the shapes’ centers and cut where it crosses their
edges. To end it at some other point, connect to that point, as with
`C@south` here:

``` r

A <- ob_circle(
  x = -2.5, 
  label = "A")

B <- ob_ellipse(
  x = 0.5, 
  a = 1, 
  b = 0.5, 
  angle = 60, 
  label = ob_label("B", angle = 0))

C <- ob_rectangle(
  center = ob_point(3, 0), 
  label = "C")

bp +
  A +
  B +
  C +
  connect(A, B, arc_bend = -0.75) +
  connect(B, C, arc_bend = -1) +
  connect(A, C@south, arc_bend = 0.6)
```

![A circle A, a tilted ellipse B, and a square C in a row; arcs curve
over the top from A to B and from B to C, and a third arc curves under
from A to the bottom of
C.](arcwedges_files/figure-html/fig-connect-1.png)

Figure 9: Shapes connected by arcs with different bends

Curved connectors take the same arguments as straight ones, including
`gradient`:

``` r

c1 <- ob_circle(fill = "#2B748E", color = NA)
c2 <- ob_circle(x = 3.5, fill = "#A41E35", color = NA)

ggdiagram() +
  c1 +
  c2 +
  connect(
    c1,
    c2,
    arc_bend = -0.6,
    resect = 2,
    linewidth = 2,
    arrow_head = arrowhead(),
    gradient = c(c1@fill, c2@fill)
  )
```

![A blue circle and a red circle side by side, joined by a thick arc
over the top that changes from blue to red, with an arrowhead at the red
end.](arcwedges_files/figure-html/fig-gradient-1.png)

Figure 10: A curved arrow that fades from one circle’s color to the
other’s

For other curves, see the [Bézier
curves](https://wjschne.github.io/ggdiagram/articles/bezier.md) and
[paths](https://wjschne.github.io/ggdiagram/articles/paths.md) articles.

## Wedges and circular segments

`type` sets how an arc is drawn. The default, `"arc"`, is a curved line
that can carry arrowheads. `"wedge"` fills the slice between the arc and
its center, like a slice of pie; `"segment"` fills the region between
the arc and its *chord*, the straight segment between its ends.
[`ob_wedge()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
and
[`ob_circular_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md)
are shortcuts for these types.

``` r

cuts <- turn(c(0, 1 / 3, 1 / 2, 1))
cuts2 <- turn(seq(0, 1, 1 / 3) + 1 / 12)
fills <- c("#A41E35", "#AD7422", "#2B748E")

ggdiagram() +
  ob_wedge(
    center = ob_point(-2.5, 0),
    radius = 2,
    start = cuts[-4],
    end = cuts[-1],
    fill = fills,
    color = "white",
    linewidth = 1
  ) +
  ob_circular_segment(
    center = ob_point(2.5, 0),
    radius = 2,
    start = cuts2[-4],
    end = cuts2[-1],
    fill = fills,
    color = NA
  )
```

![On the left, a circle cut into three colored wedges of one third, one
sixth, and one half of the circle; on the right, a circle's edge cut
into three colored circular segments, leaving a white triangle in the
middle.](arcwedges_files/figure-html/fig-wedge-1.png)

Figure 11: A circle cut into wedges, and three circular segments

Any arc can return its `@chord`; its `@sagitta`, the segment from the
middle of the chord to the middle of the arc; and its `@apothem`, the
segment from the center to the middle of the chord. The apothem and the
sagitta add up to the radius:

``` r

a2 <- ob_arc(radius = 3, start = 30, end = 150)

bp +
  a2 +
  a2@chord +
  a2@center +
  set_props(a2@sagitta, color = "#A41E35", linewidth = 1) +
  set_props(a2@apothem, color = "#2B748E", linewidth = 1) +
  a2@sagitta@midpoint()@label(
    "sagitta",
    color = "#A41E35",
    hjust = 0,
    nudge_x = 0.15
  ) +
  a2@apothem@midpoint()@label(
    "apothem",
    color = "#2B748E",
    hjust = 0,
    nudge_x = 0.15
  ) +
  a2@chord@midpoint(0.75)@label("chord", vjust = 1.3)
```

![An arc of radius 3 over the top of a circle, with its chord as a
horizontal segment below it, the sagitta as a red segment from the chord
up to the arc, and the apothem as a blue segment from the center up to
the chord, each labeled.](arcwedges_files/figure-html/fig-parts-1.png)

Figure 12: The chord, sagitta, and apothem of an arc

``` r

a2@chord@distance
#> [1] 5.196152
a2@sagitta@distance + a2@apothem@distance
#> [1] 3
```

The words *arc*, *chord*, and *sagitta* all come from archery: in Latin,
*arcus* is a bow, *chorda* a string, and *sagitta* an arrow.

## A puzzle

`start_point` makes it easy to draw a well-known joke: a “square” with
four equal “sides” that meet at “right” angles. Each side is 1 unit
long, and each angle is 1 radian:

``` r

little_r <- 1 / (2 * pi - 1)
p1 <- ob_point(0, 0)
p2 <- ob_point(1, 0)
side2 <- ob_arc(start = 0, 
                end = radian(1), 
                radius = 1 + little_r, 
                start_point = p2)
p3 <- side2@midpoint(1)
p4 <- side2@normal_at(radian(1), distance = -1)

ggdiagram() +
  ob_segment(p1, p2) +
  side2 +
  ob_segment(p3, p4) +
  ob_arc(start_point = p4, 
         radius = little_r, 
         start = radian(1), 
         end = turn(1))
```

![A closed figure made of a straight segment of length 1, an arc,
another segment, and a second arc, so that its four parts have equal
lengths.](arcwedges_files/figure-html/fig-square-1.png)

Figure 13: A “square” with four equal “sides” that meet at “right”
angles
