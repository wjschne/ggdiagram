# Using ggdiagram

``` r

library(ggplot2)
library(ggdiagram)
```

The [ggplot2](https://ggplot2.tidyverse.org/) package draws shapes well,
but once a shape is drawn, ggplot2 cannot tell you where its edge is,
where a line from it would meet another shape, or where to put the next
shape so that it is precisely aligned with other shapes. By contrast,
ggdiagram makes shapes that know their own geometry. You can ask a shape
for its corners, its sides, or a point at any angle on its edge, and you
can build new shapes from those answers. Shapes are added to a ggplot
like any geom.

To demonstrate the use of ggdiagram, the cycle of planning, teaching,
and assessing will be constructed one step at a time.

## Shapes are objects

Functions that start with `ob_` make shapes (e.g.,
[`ob_point()`](https://wjschne.github.io/ggdiagram/reference/ob_point.md),
[`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
[`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
[`ob_segment()`](https://wjschne.github.io/ggdiagram/reference/ob_segment.md)).
Here is a box with a label:

``` r

plan <- ob_rectangle(width = 3, height = 1.5, label = "Plan")

ggdiagram() +
  plan
```

![](ggdiagram_files/figure-html/fig-one-1.png)

Figure 1: A shape, added to a plot

[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
starts a ggplot with a blank theme, equal scales on both axes, and
defaults for fonts and lines. A shape added with `+` becomes geoms in
the plot.

A ggdiagram shape is an [S7](https://rconsortium.github.io/S7/) object.
Its properties are read with `@`. Some properties are what you gave it
(e.g. width and height); others, like area and its east node, are
computed from them:

``` r

plan@width
#> [1] 3
plan@area
#> [1] 4.5
plan@east
#> ── <ob_point> 
#> # A tibble: 1 × 4
#>       x     y color fill 
#>   <dbl> <dbl> <chr> <chr>
#> 1   1.5     0 black <NA>
```

`plan@east` is a point: the middle of the box’s right side. The ability
to compute and use points such as `@north`, `@southwest`, and `@center`
allows diagrams to be drawn with precision and consistency.

## Place shapes relative to others

Rather than working out coordinates, say where a shape goes relative to
another.
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
moves a shape so that it sits in a direction from another, with a gap
between their edges:

``` r

teach <- ob_rectangle(width = 3, height = 1.5, label = "Teach") |>
  place(from = plan, where = "right", sep = 1.5)

assess <- ob_rectangle(width = 3, height = 1.5, label = "Assess") |>
  place(from = teach, where = "right", sep = 1.5)

ggdiagram() +
  plan +
  teach +
  assess
```

![](ggdiagram_files/figure-html/fig-place-1.png)

Figure 2: Shapes placed to the right of other shapes

The `where` parameter can be a direction (e.g., `"right"`,
`"above left"`), a compass point (e.g., `"north"`, `"northeast"`,
`"north-northeast"`), or an angle (e.g., `degree(30)`). If `plan` moves,
the others can be placed again from it with the same code.

Shapes of one kind can also be held in one object. The
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md)
function can join `plan`, `teach`, and `assess` rectangles into an
object that acts like a vector of all three rectangles. The `[` operator
can select elements from the `step` object like any other vector in R.

``` r

steps <- bind(c(plan, teach, assess))
# names are assigned to the id column in the object
names(steps) <- steps@label@label

# Select with a numeric vector
steps[2]
#> ── <ob_rectangle> 
#> # A tibble: 1 × 8
#>       x         y width height angle color fill  id   
#>   <dbl>     <dbl> <dbl>  <dbl> <dbl> <chr> <chr> <chr>
#> 1   4.5 -1.84e-16     3    1.5     0 black <NA>  Teach
# Select with a character vector
steps[c("Plan", "Assess")]
#> ── <ob_rectangle> 
#> # A tibble: 2 × 8
#>       x         y width height angle color fill  id    
#>   <dbl>     <dbl> <dbl>  <dbl> <dbl> <chr> <chr> <chr> 
#> 1     0  0            3    1.5     0 black <NA>  Plan  
#> 2     9 -3.67e-16     3    1.5     0 black <NA>  Assess
# Select with a logical vector and then extract computed properties
steps[steps@east@x == 6]@northwest@x
#> [1] 3
```

## Connect them

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arrow from one shape to another. It finds where the line
between them crosses each edge, so the arrow starts and ends at the
edges, not the centers. Like the shapes, it is vectorized: here two
arrows join each step to the next.

``` r

ggdiagram() +
  steps +
  connect(steps[1:2], steps[2:3], resect = 1)
```

![](ggdiagram_files/figure-html/fig-connect-1.png)

Figure 3: Arrows from each step to the next

`resect = 1` leaves a gap of 1 mm at each end.

## Ask shapes about themselves

The cycle needs an arrow back from “Assess” to “Plan.” Any points can be
connected, so this one runs from the bottom of one box to the bottom of
the other, bent into an arc and labeled. A note above the boxes is
placed from `assess`, and a dashed elbow connects it to the top of
`teach`:

``` r

revise <- connect(
  assess@southwest,
  plan@southeast,
  arc_bend = -0.3,
  resect = 2,
  label = "Revise")

note <- ob_rectangle(
  width = 3,
  height = 1.5,
  label = "Share results<br>with families") |>
  place(assess, where = "above", sep = 1.2)

ggdiagram() +
  steps +
  connect(steps[1:2], steps[2:3], resect = 2) +
  revise +
  note +
  connect_elbow(
    teach@north,
    note@west,
    route = "vh",
    resect = 2,
    linetype = "dashed")
```

![](ggdiagram_files/figure-html/fig-ask-1.png)

Figure 4: A feedback arc between the two boxes, and an elbow connector
to a note

Shapes can answer other questions too: `point_at()` finds the point on
an edge at any angle,
[`midpoint()`](https://wjschne.github.io/ggdiagram/reference/midpoint.md)
the point halfway between two others, and
[`intersection()`](https://wjschne.github.io/ggdiagram/reference/intersection.md)
where two shapes cross:

``` r


point_at_60 <- plan@point_at(90, color = "firebrick")
mid_plan_teach <- midpoint(plan, teach, color = "#2B748E")
seg_between <- ob_segment(point_at_60, mid_plan_teach, linetype = "dotted")
intersect_with_side <- intersection(seg_between, plan@side@east)

ggdiagram() +
  plan +
  teach +
  seg_between +
  point_at_60@label(
    "Point at 90 degrees",
    vjust = -.2,
    plot_point = TRUE) +
  mid_plan_teach@label(
    "Midpoint", 
    vjust = 1.1, 
    plot_point = TRUE) +
  intersect_with_side@label(
    "Intersection",
    vjust = 0,
    hjust = 0,
    plot_point = TRUE
  )
```

![](ggdiagram_files/figure-html/fig-ask2-1.png)

Figure 5: Asking for midpoints, points on edges, and intersections.

Labels are written in markdown and HTML (rendered by
[ggtext](https://wilkelab.org/ggtext/)), so `<br>` breaks a line,
`*italic*` makes italic, and `x~1~` and `x^2^` make subscripts and
superscripts. Backticks make code, and `~~old~~` is struck out.

## Style it

Styles (e.g., `color`, `fill`, `linewidth`, `linetype`, `alpha`) can be
set when a shape is made, changed afterward with `@`, or changed in a
pipeline with
[`set_props()`](https://rconsortium.github.io/S7/reference/props.html).
To give many shapes the same look, put the style in one
[`ob_style()`](https://wjschne.github.io/ggdiagram/reference/ob_style.md)
and pass it to each:

``` r

step_style <- ob_style(fill = "#DEEFEC", color = "#2B748E", linewidth = 0.8)
steps@style <- step_style
steps@label@color <- "#2B748E"

note@linetype <- "dashed"

revise@color <- "#2B748E"
revise@label@color <- "#2B748E"

ggdiagram() +
  steps +
  connect(steps[1:2], steps[2:3], resect = 1) +
  revise +
  note +
  connect(
    teach@north,
    note@west,
    route = "vh",
    resect = 1,
    linetype = "dashed")
```

![](ggdiagram_files/figure-html/fig-style-1.png)

Figure 6: The finished diagram, with one style for the steps

The [Styles](https://wjschne.github.io/ggdiagram/articles/styles.html)
article shows more: which styles each shape takes,
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
for making your own shape functions with your own defaults, and changing
the default arrowhead.

## Where to go next

- **Shapes**: each kind of shape has its own article, starting with
  [points](https://wjschne.github.io/ggdiagram/articles/points.html),
  [circles](https://wjschne.github.io/ggdiagram/articles/circles.html),
  and
  [rectangles](https://wjschne.github.io/ggdiagram/articles/rectangles.html).
- **Many shapes at once**: [Repetition and
  Automation](https://wjschne.github.io/ggdiagram/articles/automation.html)
  shows
  [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md),
  [`map_ob()`](https://wjschne.github.io/ggdiagram/reference/map_ob.md),
  and
  [`data2shape()`](https://wjschne.github.io/ggdiagram/reference/data2shape.md),
  which makes shapes from the rows of a data frame.
- **Path diagrams**:
  [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
  draws a fitted lavaan model and returns shapes you can change; see
  [Path Diagrams from lavaan
  Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.html).
- **Color**:
  [Colors](https://wjschne.github.io/ggdiagram/articles/colors.html)
  covers color objects, gradients, and shading.
- **AI assistants**: [A Guide for AI
  Assistants](https://wjschne.github.io/ggdiagram/articles/ai-guide.html)
  is a short page to give an assistant that writes ggdiagram code.

## Why ggdiagram?

Making a simple diagram with a point-and-click drawing program saves
time and can produce good results if handled with care. However, making
a complex diagram worthy of publication can take many hours of fuss and
bother.

When I discovered [TikZ](https://tikz.dev/), I was amazed at how much
better my diagrams could be. TikZ knows things about the objects it
draws—like where lines and objects intersect and how far they are from
each other. Instead of eyeballing where to place objects, I could tell
TikZ exactly where to draw objects in relation to each other (e.g., draw
a circle to the right of rectangle with 4cm of space between them). I
suspect that the precision, consistency, and beauty of TikZ diagrams add
to their persuasive power because readers intuit that such figures are
the product of careful deliberation.

Because I mainly compute statistical models in R, getting information
from R to TikZ was an intensive process, and integrating TikZ graphics
with R graphics was often an exercise in frustration. Though I very much
respect the labor of those who have made the TikZ ecosystem open and
flexible, I never felt at ease when trying to automate TikZ or extending
its capabilities.

When the [S7 package](https://rconsortium.github.io/S7/) became
available, it seemed that what I wanted was within my grasp: to draw
diagrams with an object-oriented approach, welding the precision of TikZ
with the flexibility of R. The ggdiagram package makes objects that can
hold or compute various properties and can be placed directly in a
ggplot2 plot. I do not imagine that ggdiagram will ever duplicate the
full functionality of TikZ, but being able to make TikZ-like diagrams
within R eliminates many pain points from my previous workflow and
offers a world of possibilities.
