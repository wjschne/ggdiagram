# Causal Diagrams and Flowcharts

Causal diagrams and flowcharts are both made of nodes joined by arrows.
This article builds them in three steps: define the shapes, place them
relative to one another, and connect them. It then shows how to set
styles once, how to draw many nodes and arrows from tables, and how to
make boxes that fit their text.

ggdiagram draws causal diagrams, but it does not analyze them. To find
adjustment sets or test whether variables are d-separated, use a package
such as [dagitty](https://cran.r-project.org/package=dagitty) or
[ggdag](https://r-causal.github.io/ggdag/). For path diagrams of
structural equation models, see the [Path
Diagrams](https://wjschne.github.io/ggdiagram/articles/causalpaths.md)
and [lavaan
diagrams](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.md)
articles.

``` r

library(ggdiagram)
library(ggplot2)
library(tibble)
```

## Define, place, connect

Suppose that a school offers tutoring, and we want to know whether it
raises achievement. Motivated students might be more likely to sign up
for tutoring and also more likely to do well without it. Motivation is
then a *confounder*: a common cause of the treatment and the outcome.

First, define a shape and place the others in relation to it.
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
moves a shape to a direction (`where`) from another shape, with a
distance (`sep`) between their edges. Then
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws an arrow from the edge of one shape to the edge of another:

``` r

# define and place
motivation <- ob_ellipse(a = 1.4, b = 0.6, label = "Motivation")

tutoring <- ob_ellipse(a = 1.4, b = 0.6, label = "Tutoring") |>
  place(from = motivation, where = "below left", sep = 1.5)

achievement <- ob_ellipse(a = 1.4, b = 0.6, label = "Achievement") |>
  place(from = motivation, where = "below right", sep = 1.5)

# connect
ggdiagram(font_family = my_font, font_size = 16) +
  motivation +
  tutoring +
  achievement +
  connect(motivation, tutoring, resect = 2) +
  connect(motivation, achievement, resect = 2) +
  connect(tutoring, achievement, resect = 2)
```

![Three ellipses. Motivation, at the top, has arrows to Tutoring at the
lower left and Achievement at the lower right. Tutoring has an arrow to
Achievement.](causal-flowcharts_files/figure-html/fig-confounder-1.png)

Figure 1: Motivation confounds the effect of tutoring on achievement.

`resect` leaves a gap (in mm) between the arrow and the shapes. The
direction can be a name, such as `"right"`, `"above"`, or `"southeast"`,
or an angle in degrees.

Placement is relative, so if the first shape moves and the code is run
again, the others follow. A shape can also be given a position of its
own, such as `ob_ellipse(x = 2, y = 1)`. The two can be mixed: set the
position of one shape, and place the rest from it.

## Set styles once

The code above repeats the size of every ellipse and the gap of every
arrow.
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
makes a copy of a function with new defaults, so that each setting is
written once:

``` r

node <- redefault(
  ob_ellipse,
  a = 1.4,
  b = 0.6,
  fill = "#2B748E",
  color = NA
)
node_label <- redefault(ob_label, color = "white", fill = NA)
arrow_to <- redefault(connect, resect = 2, color = "gray30")
```

The new functions take the same arguments as the originals, and any
default can still be changed for a single shape. Here, a white ellipse
with a dashed border marks motivation as unmeasured:

``` r

motivation <- node(
  label = node_label("Motivation", color = "gray30"),
  fill = "white",
  color = "gray30",
  linetype = "dashed"
)
tutoring <- node(label = node_label("Tutoring")) |>
  place(motivation, "below left", sep = 1.5)
achievement <- node(label = node_label("Achievement")) |>
  place(motivation, "below right", sep = 1.5)

ggdiagram(font_family = my_font, font_size = 16) +
  motivation +
  tutoring +
  achievement +
  arrow_to(motivation, tutoring, linetype = "dashed") +
  arrow_to(motivation, achievement, linetype = "dashed") +
  arrow_to(tutoring, achievement)
```

![The three ellipses again. Tutoring and Achievement are dark blue with
white text. Motivation is white with a dashed gray border and gray text,
and its two arrows are
dashed.](causal-flowcharts_files/figure-html/fig-styled-1.png)

Figure 2: The same diagram, with motivation marked as unmeasured

## Arrows that go around a node

Tutoring might work by increasing the time students spend studying.
Study time is then a *mediator*, and any other effect of tutoring needs
an arrow that goes around it. `arc_bend` curves an arrow:

``` r

tutoring <- node(label = node_label("Tutoring"))
study <- node(label = node_label("Study time"), fill = "#AD7422") |>
  place(tutoring, "right", sep = 1.5)
achievement <- node(label = node_label("Achievement")) |>
  place(study, "right", sep = 1.5)

ggdiagram(font_family = my_font, font_size = 16) +
  tutoring +
  study +
  achievement +
  arrow_to(tutoring, study) +
  arrow_to(study, achievement) +
  arrow_to(tutoring, achievement, arc_bend = -0.35)
```

![Three ellipses in a row, Tutoring, Study time, and Achievement, with
an arrow from each to the next and a curved arrow from Tutoring over
Study time to
Achievement.](causal-flowcharts_files/figure-html/fig-mediator-1.png)

Figure 3: Study time mediates part of the effect of tutoring.

A positive `arc_bend` curves this arrow below the row instead.

## Nodes and arrows from tables

With more variables, it is easier to list the nodes in one table and the
arrows in another. ggdiagram functions are vectorized, so one call to
`node()` makes all the nodes from the columns of the table. Nodes with
an `id` can be picked out by name, so `nodes[edges$from]` and
`nodes[edges$to]` give the two ends of every arrow, and one call to
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws them all.

Suppose that places in the tutoring program are offered by lottery. The
lottery is an *instrument*: it affects achievement only by way of
tutoring.

``` r

role_colors <- c(
  instrument = "#6A5A8C",
  treatment = "#2B748E",
  mediator = "#AD7422",
  outcome = "#A41E35",
  unmeasured = "gray45"
)

variables <- tribble(
  ~id,           ~x,  ~y, ~role,
  "Lottery",      0,   0, "instrument",
  "Tutoring",     4,   0, "treatment",
  "Study time",   8,   0, "mediator",
  "Achievement", 12,   0, "outcome",
  "Motivation",   8, 2.5, "unmeasured"
)

nodes <- node(
  x = variables$x,
  y = variables$y,
  id = variables$id,
  label = node_label(variables$id),
  fill = role_colors[variables$role]
)

edges <- tribble(
  ~from,        ~to,
  "Lottery",    "Tutoring",
  "Tutoring",   "Study time",
  "Study time", "Achievement",
  "Motivation", "Tutoring",
  "Motivation", "Achievement"
)

ggdiagram(font_family = my_font, font_size = 16) +
  nodes +
  arrow_to(nodes[edges$from], nodes[edges$to])
```

![Five ellipses. Lottery, Tutoring, Study time, and Achievement are in a
row, each with an arrow to the next. Motivation, above, has arrows to
Tutoring and Achievement. Each type of variable has its own
color.](causal-flowcharts_files/figure-html/fig-tables-1.png)

Figure 4: A causal diagram made from a table of nodes and a table of
arrows

To add a variable, add a row to `variables` and a row to `edges` for
each of its arrows.

## Rows of nodes

[`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md)
makes a row, a column, or a grid of copies of a shape. The array is
centered on the shape it is given, so to put the array somewhere, put
that shape there first, either with a position (e.g.,
`node(x = 0, y = 3)`) or with
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md):

``` r

achievement <- node(label = node_label("Achievement"))

causes <- node(fill = "gray45") |>
  place(achievement, "above", sep = 2) |>
  ob_array(
    k = 4,
    sep = 0.4,
    label = node_label(c("Sleep", "Nutrition", "Practice", "Interest"))
  )

ggdiagram(font_family = my_font, font_size = 16) +
  achievement +
  causes +
  arrow_to(causes, achievement)
```

![Four gray ellipses in a row, labeled Sleep, Nutrition, Practice, and
Interest, each with an arrow down to a blue ellipse labeled Achievement,
which is centered below
them.](causal-flowcharts_files/figure-html/fig-array-1.png)

Figure 5: Four causes of one outcome

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
recycles the single outcome, so each of the four causes gets an arrow to
it.

## Flowcharts with boxes that fit their text

A rectangle has the size it is given, whatever its label. When text
varies in length, a filled
[`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md)
can be the box instead, because its box is drawn to fit its text.
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
joins labels as it does shapes, and cuts each arrow at the edge of the
box:

``` r

box <- redefault(
  ob_label,
  color = "white",
  fill = "#2B748E",
  label.padding = margin(6, 8, 6, 8)
)

steps <- box(
  c(
    "Apply",
    "Review the application",
    "Notify the applicant<br>and the school"
  ),
  center = ob_point(0, c(3, 1.5, 0))
)

ggdiagram(font_family = my_font, font_size = 16) +
  steps +
  arrow_to(steps[1:2], steps[2:3], resect = 1)
```

![Three dark blue boxes in a column, each just wide enough for its white
text. Arrows run down from Apply, to Review the application, to Notify
the applicant and the
school.](causal-flowcharts_files/figure-html/fig-labels-1.png)

Figure 6: Labels as boxes

The size of a label’s box is not known until the plot is drawn, because
it depends on the font and the size of the figure. So labels are spaced
by their centers, not by their edges. To give several boxes the same
width, or to space them by their edges, use
[`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)
and choose a width that suits the longest label.

## Decisions and branches

In many flowcharts, a diamond marks a decision, and arrows run in
horizontal and vertical legs. An
[`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md)
with `m1 = 1` is a diamond that can be wider than it is tall. The
`route` argument of
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
makes elbows: `"hv"` runs horizontally and then vertically.

``` r

step <- redefault(
  ob_rectangle,
  width = 3,
  height = 1,
  fill = "#2B748E",
  color = NA,
  vertex_radius = 0.15
)

referral <- step(label = node_label("Referral"))
eligible <- ob_ellipse(
  a = 1.7,
  b = 1,
  m1 = 1,
  fill = "#AD7422",
  color = NA,
  label = node_label("Eligible?")
) |>
  place(referral, "below", sep = 0.8)
assess <- step(label = node_label("Assess")) |>
  place(eligible, "below left", sep = 1.5)
elsewhere <- step(label = node_label("Refer elsewhere"), fill = "gray45") |>
  place(eligible, "below right", sep = 1.5)

ggdiagram(font_family = my_font, font_size = 16) +
  referral +
  eligible +
  assess +
  elsewhere +
  arrow_to(referral, eligible, resect = 1) +
  arrow_to(eligible, assess, route = "hv", resect = 1, label = "Yes") +
  arrow_to(eligible, elsewhere, route = "hv", resect = 1, label = "No")
```

![A flowchart. Referral leads down to a diamond that asks Eligible? An
arrow labeled Yes runs left from the diamond and down to Assess, and an
arrow labeled No runs right and down to Refer
elsewhere.](causal-flowcharts_files/figure-html/fig-decision-1.png)

Figure 7: A flowchart with a decision

Other flowchart shapes are in the
[rectangles](https://wjschne.github.io/ggdiagram/articles/rectangles.md)
article (cylinders for stored data) and the
[polygons](https://wjschne.github.io/ggdiagram/articles/polygons.md)
article (trapezoids, parallelograms, and block arrows). The
[automation](https://wjschne.github.io/ggdiagram/articles/automation.md)
article draws a flowchart of a study’s participants with counts computed
from data.

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
