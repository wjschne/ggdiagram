# Rectangles

Rectangles are the boxes of most diagrams: steps in a flowchart,
observed variables in a path diagram, and frames around groups of
shapes. This article shows the ways to make a rectangle, the points and
sides it gives, rounded corners and rotation, and how to fit, place, and
connect rectangles. It ends with shapes built on a box: cylinders, the
flowchart shape for stored data; callouts, boxes with a pointer; and
clouds.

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

## Wrapping text

Text longer than its rectangle can be wrapped. Give the label as an
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
with a `text_width`, in the same units as the rectangle’s `width`.
`halign` aligns the lines: 0 is left, 0.5 is center (the default), and 1
is right.

``` r

step <- "Send the *revised* form to the **review** committee"
wrapped <- redefault(ob_label, text_width = 2.6, fill = NA)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_rectangle(
    ob_point(0, 0),
    width = 3,
    height = 2,
    label = wrapped(step, halign = 0)
  ) +
  ob_rectangle(
    ob_point(3.5, 0), 
    width = 3, 
    height = 2, 
    label = wrapped(step)) +
  ob_rectangle(
    ob_point(7, 0),
    width = 3,
    height = 2,
    label = wrapped(step, halign = 1)
  )
```

![Three boxes in a row, each with the text Send the revised form to the
review committee on several lines, aligned to the left in the first box,
centered in the second, and to the right in the
third.](rectangles_files/figure-html/fig-wrap-1.png)

Figure 3: Text wrapped to a width and aligned left, center, and right

With `text_width = Inf`, the label takes its width from its shape, so
one label style serves boxes of any size. It works in circles, ellipses,
and other closed shapes, too:

``` r

filled <- redefault(ob_label, text_width = Inf, fill = NA)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_rectangle(
    ob_point(0, 0), 
    width = 4, 
    height = 2.4, 
    label = filled(step)) +
  ob_rectangle(
    ob_point(3.75, 0),
    width = 2.5,
    height = 2.4,
    label = filled(step)
  ) +
  ob_circle(
    ob_point(7, 0), 
    radius = 1.5,
    label = filled(step))
```

![A wide box, a narrow box, and a circle, each with the text Send the
revised form to the review committee wrapped to fit inside
it.](rectangles_files/figure-html/fig-wrapfit-1.png)

Figure 4: Text wrapped to the room in each shape

The width follows the plot, but the font size does not. If the figure is
made smaller, the same text takes more lines, so check that it still
fits its box.

Text is in the middle of its shape unless `valign` says otherwise. With
`valign = "top"`, the headings of a row of boxes line up, however much
text is below them. `"bottom"` puts text at the bottom, and with
`halign`, text that fills its shape can go in a corner. The distance
from the edge is the label’s `label.padding`.

``` r

at_edge <- redefault(
  ob_label,
  text_width = Inf,
  fill = NA,
  label.padding = margin(6, 6, 6, 6)
)
card <- redefault(ob_rectangle, width = 3.2, height = 2.2)

ggdiagram(font_family = my_font, font_size = 14) +
  card(
    ob_point(c(0, 3.6, 7.2), 0),
    label = at_edge(
      c(
        "**Screen**<br>By phone",
        "**Assess**<br>Two sessions, a week apart",
        "**Assign**<br>At random, by someone who has not seen the scores"
      ),
      valign = "top"
    )
  ) +
  card(
    ob_point(0, -2.7),
    label = at_edge("*N* = 120", valign = "bottom", halign = "right")
  ) +
  card(ob_point(3.6, -2.7), label = at_edge("Notes", valign = "bottom")) +
  ob_circle(
    ob_point(7.2, -2.7),
    radius = 1.1,
    label = at_edge("Start", valign = "top")
  )
```

![Above, three boxes with the headings Screen, Assess, and Assign, all
at the same height, with one to three lines of text below each. Below, a
box with N = 120 in its bottom right corner, a box with the word Notes
at its bottom, and a circle with the word Start at its
top.](rectangles_files/figure-html/fig-valign-1.png)

Figure 5: Text at the top of its boxes (above), and in a corner, at the
bottom, and at the top of a circle (below)

When the box should follow its text instead, use a filled
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
without a rectangle. With `same_width = TRUE`, the boxes of its labels
are all as wide as the widest (`same_height = TRUE` does the same for
height):

``` r

steps <- ob_label(
  c("Start", "Review by the committee", "Done"),
  center = ob_point(0, c(3, 1.5, 0)),
  fill = "#DEEFEC",
  label.padding = 6,
  same_width = TRUE
)

ggdiagram(font_family = my_font, font_size = 16) +
  steps +
  connect(steps[1:2], steps[2:3], resect = 2)
```

![Three light blue boxes of equal width in a column, labeled Start,
Review by the committee, and Done, joined from top to bottom by
arrows.](rectangles_files/figure-html/fig-samewidth-1.png)

Figure 6: Labels with boxes of the same width

## Points and sides

A rectangle has named points at its center, its four corners, and the
middles of its four sides. `@point_at()` finds the point on its edge at
any angle from the center:

``` r

compass <- c(
  "center",
  "north",
  "northeast",
  "east",
  "southeast",
  "south",
  "southwest",
  "west",
  "northwest"
)
pts <- bind(lapply(compass, \(n) S7::prop(r1, n)))

bp +
  r1 +
  pts@label(
    compass,
    plot_point = TRUE,
    size = 11,
    polar_just = ob_polar((pts - r1@center)@theta, 1.4)
  ) +
  set_props(r1@point_at(degree(60)), color = "#A41E35", size = 3)
```

![The rectangle with its nine named points marked and labeled center,
north, northeast, east, southeast, south, southwest, west, and
northwest, and a red point on its top edge at 60 degrees from the
center.](rectangles_files/figure-html/fig-points-1.png)

Figure 7: The named points of a rectangle, and the point at 60°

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

Figure 8: The north side of a rectangle

## Boxes divided into parts

[`ob_parts()`](https://wjschne.github.io/ggdiagram/reference/ob_parts.md)
divides a box into rows, each with its own text. The names of the text
are the names of the parts:

``` r

class_box <- redefault(
  ob_parts,
  fill = c("#DEEFEC", NA, NA),
  halign = c("center", "left", "left"),
  vertex_radius = 0.2
)
animal <- class_box(
  c(name = "**Animal**", fields = "name<br>age", methods = "speak()")
)
dog <- class_box(
  c(name = "**Dog**", fields = "breed", methods = "speak()<br>fetch()")
) |>
  place(animal, "below", sep = 1.2)

ggdiagram(font_family = my_font) +
  animal +
  dog +
  connect(dog, animal, resect = 2)
```

![A box for the class Animal above a box for the class Dog, with an
arrow from Dog up to Animal. Each box has a shaded heading with the name
of the class, a part that lists its fields, and a part that lists its
methods.](rectangles_files/figure-html/fig-parts-1.png)

Figure 9: A class diagram made of boxes with three parts

Each row is as tall as its lines of text. Only lines broken with `<br>`
are counted, so give the box a `height` when longer text wraps by
itself. `ratio` sets the sizes of the parts relative to each other, and
`where = "east"` makes columns instead of rows.

The box is a group (see
[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)),
so it is placed, turned, and connected as one. A part is an ordinary
rectangle, found by its name: `animal["name"]@fill <- "gold"` changes
one heading.

A part that is given as a list is divided the other way. Here, the rows
of two tables are divided into columns, and an arrow joins one row to
another:

``` r

table_box <- redefault(ob_parts, width = 4, halign = "left")
animals <- table_box(
  list(
    title = "**animals**",
    animal = list("animal", "int"),
    species = list("species", "chr")
  ),
  fill = c("#A41E35", NA, NA),
  text.color = c("white", NA, NA)
)
visits <- table_box(
  list(
    title = "**visits**",
    visit = list("visit", "int"),
    animal = list("animal", "int"),
    date = list("date", "date")
  ),
  fill = c("#A41E35", NA, NA, NA),
  text.color = c("white", NA, NA, NA)
) |>
  place(animals, "right", sep = 2)

ggdiagram(font_family = my_font) +
  animals +
  visits +
  connect(visits["animal"], animals["animal"], resect = 2)
```

![A table named animals, with rows for animal and species, and a table
named visits, with rows for visit, animal, and date. Each row gives the
name and type of a column. An arrow runs from the animal row of visits
to the animal row of
animals.](rectangles_files/figure-html/fig-parts-table-1.png)

Figure 10: Two tables, with an arrow from a row of one to a row of the
other

## Rounded corners and rotation

`vertex_radius` rounds the corners. It can be a
[`unit()`](https://rdrr.io/r/grid/unit.html) (e.g., `unit(3, "mm")`) or
a number in plot units. Rounding does not move the corner points.
`angle` turns a rectangle about its center:

``` r

bp +
  ob_rectangle(
    ob_point(0, 2), 
    width = 5, 
    height = 1.5, 
    vertex_radius = 0.4) +
  ob_rectangle(
    ob_point(0, -1.5),
    width = 5,
    height = 1.5,
    vertex_radius = 0.4,
    angle = 30
  )
```

![Two rectangles with rounded corners, one level at the top of the plot
and one tilted up 30 degrees below
it.](rectangles_files/figure-html/fig-round-1.png)

Figure 11: A rectangle with rounded corners, and the same rectangle
turned 30°

To round some corners and not others, name them. A side stands for both
of its corners, so `c(north = 0.4)` makes the top of a tab. These radii
are numbers in plot units:

``` r

corner_box <- redefault(ob_rectangle, width = 3, height = 1.5, fill = "#DEEFEC")
ggdiagram(font_family = my_font) +
  corner_box(x = 0, vertex_radius = c(north = 0.4)) +
  corner_box(x = 4, vertex_radius = c(northwest = 0.6, southeast = 0.6)) +
  corner_box(x = 8, vertex_radius = c(east = 0.75))
```

![Three rectangles in a row. The first is rounded at its two top
corners, the second at its upper left and lower right corners, and the
third on its whole right side, which is a half
circle.](rectangles_files/figure-html/fig-corners-1.png)

Figure 12: Rectangles with a radius for each corner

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

Figure 13: Many rectangles, each turned to its own angle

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

Figure 14: A labeled frame around a circle, a square, and a segment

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

Figure 15: Boxes placed beside one another and connected, with an elbow
connector from the side of one to the top of another

See the [Getting
started](https://wjschne.github.io/ggdiagram/articles/ggdiagram.md)
article for a whole diagram built this way.

## Cylinders

In flowcharts, a cylinder stands for a database or stored data.
[`ob_cylinder()`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md)
fits one in a box `width` wide and `height` high, as a rectangle of that
size would be, with elliptical ends `cap_height` deep (a quarter of the
width unless given). The front rim of the top is drawn in the cylinder’s
`color`, and `angle` turns the whole shape.
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
and [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
treat cylinders as they treat boxes:

``` r

records <- ob_cylinder(
  ob_point(0, 0),
  width = 1.8,
  height = 2,
  label = "Records",
  fill = "#DEEFEC",
  color = "#2B748E",
  linewidth = 0.8
)
collect <- box(label = "Collect", color = "black") |>
  place(records, where = "left", sep = 0.8)
report <- box(label = "Report", color = "black") |>
  place(records, where = "right", sep = 0.8)

ggdiagram(font_family = my_font, font_size = 16) +
  collect +
  records +
  report +
  connect(collect, records, resect = 1) +
  connect(records, report, resect = 1)
```

![A box labeled Collect at the left with an arrow to a blue cylinder
labeled Records in the middle, which has an arrow to a box labeled
Report at the right.](rectangles_files/figure-html/fig-cylinder-1.png)

Figure 16: A cylinder for stored data, connected to boxes

## Callouts

A callout is a box with a pointer, for a note about part of a diagram.
[`ob_callout()`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md)
makes the box from its `center`, `width`, and `height`, and the pointer
from `pointer`, the point its tip touches. The pointer leaves the box
where the line from the center to the tip crosses its edge.
`type = "ellipse"` makes a speech-bubble ellipse instead, and
`vertex_radius` rounds the box’s corners but not the tip:

``` r

pre <- box(center = ob_point(-2, -1), label = "Pretest", color = "black")
post <- box(center = ob_point(2, -1), label = "Posttest", color = "black")

ggdiagram(font_family = my_font, font_size = 16) +
  pre +
  post +
  connect(pre, post, resect = 1) +
  ob_callout(
    ob_point(-2.6, 1.4),
    width = 2,
    height = 0.9,
    pointer = pre@point_at(80),
    label = "Week 1",
    vertex_radius = 0.15,
    fill = "#FFF2E8",
    color = "black"
  ) +
  ob_callout(
    ob_point(2.6, 1.4),
    width = 2.2,
    height = 1,
    pointer = post@point_at(100),
    type = "ellipse",
    label = "Week 12",
    fill = "#DEEFEC",
    color = "black"
  )
```

![Two boxes labeled Pretest and Posttest joined by an arrow; a rounded
cream note above the first box reads Week 1 and points down to its top
edge, and a blue ellipse above the second reads Week 12 and points down
to its top edge.](rectangles_files/figure-html/fig-callout-1.png)

Figure 17: Callouts pointing at the edges of two shapes

Because `pointer` is a point of the diagram,
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
moves a callout’s box and leaves its tip where it is, while
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md),
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
and the other transformations move the tip with the box.

## Clouds

[`ob_cloud()`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md)
draws a cloud that fills a `width` by `height` box, for a network, an
idea, or anything not yet pinned down. Its `puffs` (default 10) are arcs
of `puff_arc` degrees (default 135); larger arcs make rounder puffs. A
callout with `type = "cloud"` is a thought bubble, its pointer a trail
of shrinking `bubbles`:

``` r

client <- box(center = ob_point(-4, -1), label = "Client", color = "black")
web <- ob_cloud(
  ob_point(0, -1),
  width = 3,
  height = 1.6,
  label = "Internet",
  fill = "#DEEFEC",
  color = "black"
)
server <- box(center = ob_point(4, -1), label = "Server", color = "black")

ggdiagram(font_family = my_font, font_size = 16) +
  client +
  web +
  server +
  connect(client, web, resect = 1) +
  connect(web, server, resect = 1) +
  ob_callout(
    ob_point(-1.6, 1.4),
    width = 2.4,
    height = 1.2,
    pointer = client@point_at(60),
    type = "cloud",
    label = "Is it up?",
    fill = "#FFF2E8",
    color = "black"
  )
```

![A box labeled Client connects by arrows through a blue cloud labeled
Internet to a box labeled Server. Above the client, a cream cloud
reading Is it up? trails three small bubbles down to the client
box.](rectangles_files/figure-html/fig-cloud-1.png)

Figure 18: A cloud between two boxes, and a cloud callout

A cloud’s edge follows its puffs, so connectors and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
meet it where it is drawn. The bubbles of a cloud callout are drawn, but
are not part of its edge.
