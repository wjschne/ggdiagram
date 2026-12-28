# Segments

A segment is a part of a line between two points. It is the shape behind
most arrows in ggdiagram:
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
makes a segment from the edge of one shape to the edge of another, and
segments carry arrowheads, labels, and color gradients. This article
shows how to make segments, find points along them, and dress them up as
arrows.

## Setup

As in the
[points](https://wjschne.github.io/ggdiagram/articles/points.md) and
[lines](https://wjschne.github.io/ggdiagram/articles/lines.md) articles,
the plots keep a grid:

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

## Making segments

[`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)
makes a segment from two points:

``` r

p1 <- ob_point(-3, -1)
p2 <- ob_point(3, 3)
s1 <- ob_segment(p1, p2)

bp +
  s1 +
  p1 +
  p2
```

![A segment from (-3, -1) to (3, 3), with a point at each
end.](segments_files/figure-html/fig-s1-1.png)

Figure 1: A segment between two points

Like points, one `ob_segment` can hold many segments. With several
points in `p1` and several in `p2`, each point in `p1` is joined to the
matching point in `p2`:

``` r

fan <- ob_segment(
  p1 = ob_point(-3, 0),
  p2 = ob_point(3, c(3, 0, -3)),
  color = c("#A41E35", "#2B748E", "#AD7422")
)

bp +
  fan
```

![Three segments fanning out from the point (-3, 0) to points at (3, 3),
(3, 0), and (3, -3).](segments_files/figure-html/fig-many-1.png)

Figure 2: Three segments from one point to three others

With several points in `p1` and none in `p2`, the points are joined in
order, making a chain:

``` r

bp +
  ob_segment(ob_point(x = c(-4, -2, -1, 2, 4), y = c(-2, 1, -2, 3, -3)))
```

![A zigzag of four segments joining five points from left to
right.](segments_files/figure-html/fig-chain-1.png)

Figure 3: A chain of segments through five points

## Measuring a segment

`@distance` is a segment’s length, and `@line` is the
[line](https://wjschne.github.io/ggdiagram/articles/lines.md) it lies
on, with its slope, intercept, and angle:

``` r

s1@distance
#> [1] 7.211103
s1@line@slope
#> [1] 0.6666667
s1@line@angle
#> [1] "34°"
```

## Points along a segment

`@midpoint()` finds a point along a segment. `position` is how far along
it is, from 0 at the start to 1 at the end; the default, 0.5, is
halfway. Several positions give several points, so `c(0, 1)` gives the
two ends:

``` r

positions <- c(0, 0.25, 0.5, 1)

bp +
  s1 +
  s1@midpoint(positions)@label(
    label = as.character(positions),
    plot_point = TRUE,
    polar_just = ob_polar(s1@line@angle + degree(90), 1.5)
  )
```

![The segment from (-3, -1) to (3, 3), with points at its two ends, a
quarter of the way along, and halfway, each labeled with its
position.](segments_files/figure-html/fig-midpoint-1.png)

Figure 4: Points at positions 0, 0.25, 0.5, and 1 along a segment

The labels are placed at right angles to the segment, on its upper side:
`polar_just` moves each label in the direction of the segment’s angle
plus 90°.

## Arrows

`arrow_head` and `arrow_fins` put an arrowhead at the end and fins at
the start.
[`arrowhead()`](https://wjschne.github.io/ggdiagram/reference/arrowhead.md)
is ggdiagram’s default arrowhead; any arrowhead from
[ggarrow](https://teunbrand.github.io/ggarrow/reference/arrow_ornaments.html)
or [arrowheadr](https://wjschne.github.io/arrowheadr/) works too, as
does any 2-column matrix of points. `length_head` and `length_fins` set
their sizes in millimeters.

`resect` shortens a segment at both ends, in millimeters, so that an
arrow stops just short of its target (`resect_head` and `resect_fins`
shorten one end only):

``` r

bp +
  ob_segment(
    p1,
    p2,
    arrow_head = arrowhead(),
    arrow_fins = ggarrow::arrow_fins_feather(),
    length_head = 5,
    length_fins = 7,
    linewidth = 2,
    resect = 3
  ) +
  p1 +
  p2
```

![A thick arrow from near (-3, -1) to near (3, 3), stopping short of the
two end points, with an arrowhead at the upper end and feathers at the
lower end.](segments_files/figure-html/fig-arrow-1.png)

Figure 5: An arrow with a head and feathered fins, shortened by 3 mm at
each end

To change the arrowhead used everywhere, see the
[Styles](https://wjschne.github.io/ggdiagram/articles/styles.md)
article.

## Labels

A label is placed halfway along a segment by default. Plain text of more
than 5 characters (not counting markdown’s marks) sits just above the
segment and turns with it. Shorter text is level and on the line. To
choose for yourself, set `label_sloped` to `TRUE` or `FALSE`:

``` r

bp +
  ob_segment(p1, p2, label = "My label")
```

![The segment from (-3, -1) to (3, 3), with the words "My label" above
its middle, tilted to match
it.](segments_files/figure-html/fig-label-1.png)

Figure 6: A segment with a label

When segments are made together,
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
sets which labels slope:

``` r

bp +
  ob_segment(
    ob_point(-3, c(-2, 1)),
    ob_point(3, c(0, 3)),
    label = ob_label(c("Sloped", "Level"), sloped = c(TRUE, FALSE))
  )
```

![Two parallel segments that rise to the right. The label of the lower
one, "Sloped", is tilted to match it, and the label of the upper one,
"Level", is
horizontal.](segments_files/figure-html/fig-label-sloped-1.png)

Figure 7: Sloped and level labels

[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
sets where the label goes along the segment (`position`) and how it
looks:

``` r

bp +
  ob_segment(
    p1,
    p2,
    label = ob_label(
      "My label",
      position = 0.25,
      color = "#2B748E",
      fill = "#DEEFEC",
      label.padding = ggplot2::margin(4, 4, 4, 4)
    )
  )
```

![The segment from (-3, -1) to (3, 3), with a label in a light blue box
a quarter of the way along
it.](segments_files/figure-html/fig-label2-1.png)

Figure 8: A label a quarter of the way along a segment, in a colored box

When several segments have labels, `@set_label_x()` and `@set_label_y()`
move the labels along their segments so that they line up at the same
*x* or *y*:

``` r

fan_labeled <- ob_segment(
  p1 = ob_point(-3, 0),
  p2 = ob_point(3, c(3, 0, -3)),
  label = c("a", "b", "c")
)

bp +
  fan_labeled@set_label_x(x = 1)
```

![Three segments fanning out from the left, each labeled where it
crosses the same height, so the labels form a
column.](segments_files/figure-html/fig-labely-1.png)

Figure 9: Labels lined up at the same height

## Marks

In geometry figures, sides with the same number of tick marks have the
same length. The `mark` property draws marks on a line.
[`mark_ticks()`](https://wjschne.github.io/ggdiagram/reference/mark_ticks.md)
makes ticks: `k` is the number of ticks, `height` their length, and
`sep` the space between them, in mm. Each segment can have its own mark:

``` r

kite <- ob_point(c(0, 1.5, 0, -1.5), c(2, 0.5, -2.5, 0.5))

bp +
  ob_segment(
    kite,
    kite[c(2:4, 1)],
    mark = list(mark_ticks(1), mark_ticks(2), mark_ticks(2), mark_ticks(1))
  )
```

![A kite whose two short upper sides each have one tick mark across
their middles and whose two long lower sides each have
two.](segments_files/figure-html/fig-ticks-1.png)

Figure 10: Sides of a kite marked as equal

There are also slashes, crosses, chevrons, and dots. `position` places
them anywhere along the line, in as many places as you like. A mark with
its defaults can be given by name (e.g., `mark = "slash"`):

``` r

bp +
  ob_segment(
    ob_point(-3, 2:-2),
    ob_point(3, 2:-2),
    arrow_head = arrowhead(),
    mark = list(
      mark_ticks(3),
      mark_slash(),
      mark_cross(color = "firebrick", linewidth = 1),
      mark_chevron(2, position = c(0.25, 0.75)),
      mark_dot(position = c(0.25, 0.5, 0.75))
    )
  )
```

![Five horizontal arrows. The first has three ticks in the middle, the
second a slash, the third a red cross, the fourth pairs of chevrons at
one quarter and three quarters of its length, and the fifth three
dots.](segments_files/figure-html/fig-marks-1.png)

Figure 11: Kinds of marks

A mark belongs to its line, so it moves and turns with the line. Arcs,
paths, Bézier curves, functions, and connectors take marks, too.

An older way to make tick marks, the `@hatch()` function of segments and
arcs, is superseded by `mark`. It still works, and it is useful for
marks that should grow with the diagram: it returns separate segments
whose `height` and `sep` are in the units of the plot.

## Waves and coils

The `distort` property makes a line wavy (`"snake"`), zigzag
(`"zigzag"`), or coiled (`"coil"`). To set the size, use
[`wave_snake()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
[`wave_zigzag()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md),
or
[`wave_coil()`](https://wjschne.github.io/ggdiagram/reference/wave_snake.md).
`length` is the length of each wave, `width` its height from side to
side, and `lead` the straight part at each end of the line, all in mm:

``` r

bp +
  ob_segment(
    ob_point(-3, 2:-1),
    ob_point(3, 2:-1),
    arrow_head = arrowhead(),
    distort = c(
      "snake",
      "zigzag",
      "coil",
      wave_coil(length = 3, width = 6, lead = 5)
    ),
    label = c(NA, NA, NA, "spring")
  )
```

![Four horizontal arrows. The first is a gentle wave, the second a
zigzag, and the third a tight coil. The fourth, labeled spring, is a
coil with larger loops and longer straight
ends.](segments_files/figure-html/fig-waves-1.png)

Figure 12: Wavy, zigzag, and coiled lines

Arcs, paths, Bézier curves, functions, and connectors take waves, too.

## Color gradients

`gradient` makes a smooth color change from the fins of a segment to its
head. It takes 2 or more colors, which are spread evenly along the
segment (after resection). It needs a graphics device that supports
gradients (e.g., ragg, svg, or pdf).

``` r

c1 <- ob_circle(fill = "#2B748E", color = NA)
c2 <- ob_circle(fill = "#A41E35", color = NA) |>
  place(c1, where = "right", sep = 3)

ggdiagram() +
  c1 +
  c2 +
  ob_segment(
    c1@east,
    c2@west,
    arrow_head = arrowhead(),
    linewidth = 2,
    resect = 2,
    gradient = c(c1@fill, c2@fill)
  )
```

![A dark blue circle on the left and a dark red circle on the right,
joined by a thick arrow that changes from blue to
red.](segments_files/figure-html/fig-gradient-1.png)

Figure 13: An arrow between two circles that fades from one circle’s
color to the other’s

Colors are mixed in the OKLab color space, which looks more even than
RGB. A different space can be chosen for all gradients with
`options(ggdiagram.gradient_space = "oklch")` (or `"lab"`, `"lch"`, or
`"rgb"`).

## Segments between shapes

To draw an arrow between two shapes, use
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
rather than
[`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md):
it finds where the line between the shapes crosses their edges, so the
arrow runs from edge to edge. It takes the same arguments for
arrowheads, labels, resection, and gradients. See the
[circles](https://wjschne.github.io/ggdiagram/articles/circles.md)
article for examples.
