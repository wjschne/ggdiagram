# Bézier Curves

A Bézier curve is a smooth curve shaped by a few *control points*. It
starts at the first point and ends at the last, and the points in
between pull it toward them without the curve passing through them. In
diagrams, Bézier curves make S-shaped and looping arrows that an
[arc](https://wjschne.github.io/ggdiagram/articles/arcwedges.md) cannot,
such as an arrow that leaves one shape downward and enters another from
the side.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md)
article, the plots keep a grid:

``` r

library(ggdiagram)
library(ggplot2)

my_font <- "Roboto Condensed"

theme_set(
  theme_minimal(base_size = 16, base_family = my_font) +
    theme(
      axis.title.x = element_text(face = "italic"),
      axis.title.y = element_text(face = "italic", angle = 0, vjust = 0.5)
    )
)

bp <- ggdiagram(
  font_family = my_font,
  font_size = 16,
  theme_function = theme_minimal
) +
  scale_x_continuous(limits = c(-4, 4)) +
  scale_y_continuous(limits = c(-4, 4))
```

## Making a Bézier curve

[`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
takes the control points as one `ob_point`. Three points make a
quadratic curve and four a cubic one. Drawing the control points and the
dashed path through them (with
[`ob_path()`](https://wjschne.github.io/ggdiagram/reference/ob_path.md))
shows how they shape the curve:

``` r

cp <- ob_point(x = c(-4, 4, 4), y = c(4, -4, 0))

bp +
  ob_path(cp, linetype = "dashed", color = "gray60") +
  cp +
  ob_bezier(cp)
```

![A curve from the upper left to the right edge of the plot, bending
toward a control point at the lower right; a dashed path joins the three
control points.](bezier_files/figure-html/fig-bezier-1.png)

Figure 1: A Bézier curve and its three control points

A handy way to set the inner control points is to offset them from the
ends. Here the same offset is added to the start and subtracted from the
end, so the curve leaves its start heading up and to the right and
arrives at its end from the same direction, making an S.
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) joins
the separate points into one `ob_point`:

``` r

# start and end of control points
p_start <- ob_point(-3,-2)
p_end <- ob_point(3, 2)
# Offset ob_point from the endpoints
p_offset <- ob_point(4,5)

# Make list of points and bind them into a single ob_point
p <- c(p_start, 
       p_start + p_offset, 
       p_end - p_offset, 
       p_end) |> 
  bind() 

bp + 
  ob_path(p, 
       linetype = "dashed", 
       color = "gray",
       linewidth = 0.25) +
  p + 
  ob_bezier(p, 
          label = ob_label("Labels can follow the path of the bézier curve.")) 
```

![An S-shaped curve from (-3, -2) to (3, 2), with a label along it; a
dashed gray path runs through its four control points: its two ends and
two inner points, one above and one below its
middle.](bezier_files/figure-html/fig-offset-1.png)

Figure 2: A cubic Bézier curve whose inner control points are offset
from its ends

As the figure shows, a label is placed along the curve.

## Many curves at once

Given a list of `ob_point`s (made with
[`c()`](https://rdrr.io/r/base/c.html) or
[`list()`](https://rdrr.io/r/base/list.html)),
[`ob_bezier()`](https://wjschne.github.io/ggdiagram/reference/ob_bezier.md)
makes one curve from each:

``` r

cps <- c(
  ob_point(x = c(-4, -3, 4), y = c(0.1, 4, 0.1)),
  ob_point(x = c(-4, 3, 4), y = c(-0.1, -4, -0.1))
)

bp +
  ob_path(cps, linetype = "dashed", color = "gray60") +
  bind(cps) +
  ob_bezier(cps, color = c("#A41E35", "#2B748E"), linewidth = 1)
```

![Two curves between the left and right edges of the plot, a red one
arching up and a blue one dipping down, each with its control points and
a dashed path through them.](bezier_files/figure-html/fig-many-1.png)

Figure 3: Two Bézier curves made with one call

Bézier curves take the same arrowheads and gradients as
[segments](https://wjschne.github.io/ggdiagram/articles/segments.md):

``` r

bp +
  ob_bezier(
    cps,
    arrow_head = arrowhead(),
    linewidth = 2,
    gradient = c("#2B748E", "#AD7422", "#A41E35")
  )
```

![The two curves drawn thick, each with an arrowhead at its right end,
fading from blue at the left through gold to red at the
right.](bezier_files/figure-html/fig-gradient-1.png)

Figure 4: Bézier curves with arrowheads and a color gradient

A gradient changes color along the straight line from the start of a
curve to its end, not along the curve itself, so a curve that loops back
on itself may not color as expected.

## Curved connectors

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws a Bézier curve between two shapes when it is given `from_offset`,
`to_offset`, or both. These set the inner control points relative to the
ends: `from_offset = ob_polar("south", 3)` puts a control point 3 units
below the start, so the curve leaves heading down. The curve is aimed at
the shapes’ centers and cut where it crosses their edges:

``` r

A <- ob_rectangle(width = 1.8, height = 1.8, label = "A")
B <- ob_ngon(n = 8, radius = 1.1, label = "B", fill = NA, color = "black") |>
  place(A, "southeast")
C <- ob_circle(label = "C") |> place(B, "southeast")

ggdiagram(font_family = my_font, font_size = 16) +
  A +
  B +
  C +
  connect(A, B, resect = 2) +
  connect(B, C, resect = 2) +
  connect(
    A,
    C,
    from_offset = ob_polar("south", 3),
    to_offset = ob_polar("west", 3),
    resect = 2,
    color = "#A41E35"
  )
```

![A square A at the upper left, an octagon B below and to its right, and
a circle C below and to the right of B, joined by straight arrows; a
curved arrow leaves the bottom of A, swings down, and enters C from the
left.](bezier_files/figure-html/fig-connect-1.png)

Figure 5: Straight connectors between neighbors and a curved connector
that leaves A downward and enters C from the left

To end a curve somewhere other than where the line to the center crosses
the edge, connect named points such as `A@south` or `C@southwest`; the
offsets then usually point the same way, so the curve leaves and enters
straight out from the edges:

``` r

tri <- ob_ngon(
  n = 3,
  radius = 1.4,
  angle = 90,
  label = "A",
  fill = NA,
  color = "black"
)
circ <- ob_circle(x = 4.5, y = -2, radius = 1.4, label = "B")

ggdiagram(font_family = my_font, font_size = 16) +
  tri +
  circ +
  connect(
    tri@south,
    circ@southwest,
    from_offset = ob_polar("south", 2),
    to_offset = ob_polar("southwest", 2),
    resect = 2
  )
```

![A triangle at the upper left and a circle at the lower right; a curved
arrow leaves the bottom of the triangle heading down and enters the
circle at its lower left, heading up and to the
right.](bezier_files/figure-html/fig-connect2-1.png)

Figure 6: A curved connector from the bottom of a triangle to the lower
left of a circle

For connectors with right-angle bends, see `route` in the
[paths](https://wjschne.github.io/ggdiagram/articles/paths.md) article.
