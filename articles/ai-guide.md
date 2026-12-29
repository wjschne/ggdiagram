# A Guide for AI Assistants

This page is written for AI assistants that write ggdiagram code. It is
a short account of how the package works, the mistakes that are easy to
make, and complete examples to start from. People may find it a useful
summary, too.

If you use an AI assistant, give it the address of this page, or paste
its text into the conversation. The package is newer than what most
models have learned, so without help they tend to guess at its
functions. A plain-text index of every help page and article is at
<https://wjschne.github.io/ggdiagram/llms.txt>.

## How to work

1.  Pick the approach that fits
    ([below](#which-function-to-start-from)). A diagram that is mostly
    boxes and arrows rarely needs coordinates.
2.  Write the code, starting the plot with
    [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md).
3.  Run `check_diagram(p, width, height)` right after making the plot,
    with the size the figure will have. It lists overlaps, text that
    does not fit, cannot be seen, or is hard to read, and arrows through
    shapes, in words.
4.  Fix what it lists and run it again. Look at the picture as well, if
    you can: the check does not judge whether the diagram is clear.
    `suggest_size(p)` finds a width and height that suit the diagram.
5.  Save the plot with
    [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
    at the same size.

Do not guess the name of an argument. Unknown arguments are ignored with
a warning, so read warnings, and look at the help page (e.g.,
[`?ob_rectangle`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md)).

## The basics

``` r

library(ggdiagram)
```

``` r

box <- redefault(ob_rectangle, width = 2.6, height = 1.2, fill = "#DEEFEC")

recruit <- box(label = "Recruit")
assign <- box(label = "Assign<br>at random") |>
  place(recruit, where = "right", sep = 1.5)
test <- box(label = "Test") |> place(assign, where = "right", sep = 1.5)

p <- ggdiagram(font_size = 14) +
  recruit +
  assign +
  test +
  connect(recruit, assign, resect = 2) +
  connect(assign, test, resect = 2, label = "6 weeks")

check_diagram(p, width = 7, height = 3)
#> No problems found in a figure of 7 x 3 inches
#> The diagram would have less empty space around it in a figure of about 7 x 0.8 inches
p
```

![Three light blue boxes in a row, labeled Recruit, Assign at random,
and Test, with an arrow from each to the next. The second arrow is
labeled 6 weeks.](ai-guide_files/figure-html/fig-basics-1.png)

Figure 1: Shapes placed, connected, and labeled

- **Shapes are objects.**
  [`ob_circle()`](https://wjschne.github.io/ggdiagram/reference/ob_circle.md),
  [`ob_rectangle()`](https://wjschne.github.io/ggdiagram/reference/ob_rectangle.md),
  [`ob_ellipse()`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md),
  and the others make objects that are added to a plot with `+`. Later
  objects are drawn over earlier ones, so add backgrounds first.
- **`x` and `y` are the center of a shape**, not a corner. Sizes are in
  plot units, and one unit is the same length across and up.
- **Text size is in points**, so it does not grow with the shapes.
  Whether text fits depends on the size of the figure.
- **[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  makes a version of a function with new defaults.** Use it for a style
  that repeats.
- **`place(x, from, where, sep)`** puts `x` beside `from`, with a gap of
  `sep` between their edges. `where` is a direction (e.g., `"right"`,
  `"below"`, `"top left"`) or an angle in degrees.
- **`connect(from, to)`** draws an arrow from edge to edge. `resect`
  leaves a gap (in points) at both ends, `label` labels it, `arc_bend`
  curves it, and `route` bends it at right angles (e.g., `"hvh"` between
  shapes side by side, `"vhv"` between shapes above and below).
- **Read and change properties with `@`**: `recruit@center`,
  `recruit@north`, `recruit@fill <- "gray90"`. `recruit@point_at(45)` is
  the point on the edge at 45 degrees.

One object can hold many shapes, which is shorter than a loop:

``` r

nodes <- ob_circle(x = 3 * (1:5), radius = 0.8, label = LETTERS[1:5])

ggdiagram(font_size = 16) +
  nodes +
  connect(nodes[1:4], nodes[2:5], resect = 2)
```

![Five circles in a row, labeled A to E, with an arrow from each to the
next.](ai-guide_files/figure-html/fig-vector-1.png)

Figure 2: Five circles and four arrows from two objects

## Which function to start from

| To draw | Start from |
|:---|:---|
| A causal diagram, tree, or flowchart whose layout does not matter | [`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md) with a table of arrows |
| A structural equation model | [`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md) with a lavaan fit or model |
| A diagram with a particular layout | shapes, [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md), and [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md) |
| A row, column, or grid of shapes | one object with vectors for `x` and `y`, or [`ob_array()`](https://wjschne.github.io/ggdiagram/reference/ob_array.md) |
| A database, cloud, or note | [`ob_cylinder()`](https://wjschne.github.io/ggdiagram/reference/ob_cylinder.md), [`ob_cloud()`](https://wjschne.github.io/ggdiagram/reference/ob_cloud.md), or [`ob_callout()`](https://wjschne.github.io/ggdiagram/reference/ob_callout.md) |
| A box around a group of shapes | `ob_rectangle(fit = list(a, b), fit_sep = 0.5)`, added before them |
| A region that follows some shapes or nodes | `ob_outline(a, b, fill = "gray90")` or `ob_outline(dg, "x", "y")`, added before them |
| Boxes as wide as their text | [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md) with a `fill`, and `same_width = TRUE` for equal widths |

## Mistakes that are easy to make

The first six give no error or warning.

| Mistake | What happens | Instead |
|:---|:---|:---|
| `ggplot() + ob_circle()` | The circle is stretched | `ggdiagram() + ob_circle()` |
| `"\n"` in a label | It becomes a space | `"<br>"` |
| `"x^2"` or `"x_1"` in a label | It is shown as typed | `"x<sup>2</sup>"`, `"x<sub>1</sub>"`, or [`ob_latex()`](https://wjschne.github.io/ggdiagram/reference/ob_latex.md) for equations |
| Only a `fill` for a polygon, star, or wedge | It has no outline (circles, rectangles, and most other shapes do) | Set `color`, too |
| Moving a shape after connecting it | The arrow stays where it was | Place shapes first, then connect them |
| `ob_circle(1, 2)` or `center = c(1, 2)` | An error | `ob_circle(x = 1, y = 2)` or `center = ob_point(1, 2)` |
| `font_size =` in [`ob_label()`](https://wjschne.github.io/ggdiagram/reference/ob_label.md) | Ignored with a warning | `size =` |
| `arrow_head = NULL` in [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md) | An error | `arrow_head = list()` for a line without an arrowhead |
| `shape$center` | An error | `shape@center` |
| `ob_polar(theta = 90, r = 1)` | 90 is taken as radians | `ob_polar(theta = degree(90), r = 1)` |

More to keep in mind:

- Labels are Markdown with some HTML: `"*italic*"`, `"**bold**"`, and
  `"&beta;"` work.
- Long text does not wrap by itself. Give the label as
  `ob_label("long text", text_width = Inf)` to wrap it to the width of
  its shape.
- `ggdiagram(font_size = )` sets the default font of its own plot only.
  Give it for each plot, and start each plot with
  [`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
  rather than `ggplot()`.
- When shapes are meant to overlap (e.g., a Venn diagram, with
  `alpha = 0.3`), use `check_diagram(p, ignore = "overlap")`.
- [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  does not notice a missing outline.

## Complete examples

### A flowchart from a table of arrows

``` r

edges <- data.frame(
  from = c("Screen", "Eligible?", "Eligible?"),
  to = c("Eligible?", "Enroll", "Refer elsewhere"),
  label = c(NA, "yes", "no")
)

p <- ggdiagram(font_size = 13) +
  ob_graph(edges, node = redefault(ob_rectangle, width = 2.8, height = 1.2))
check_diagram(p, width = 7, height = 3.5)
#> No problems found in a figure of 7 x 3.5 inches
#> The diagram would have less empty space around it in a figure of about 7 x 1.9 inches
p
```

![Four boxes from left to right. Screen leads to Eligible, which leads
to Enroll and to Refer, one above the
other.](ai-guide_files/figure-html/fig-graph-1.png)

Figure 3: A flowchart laid out automatically

### A structural equation model

``` r

model <- "
  Verbal =~ .8*v1 + .7*v2 + .6*v3
  Memory =~ .7*m1 + .7*m2 + .5*m3
  Verbal ~~ .5*Memory
"

p <- ggdiagram(font_size = 13) + ob_path_diagram(model)
check_diagram(p, width = 7, height = 5)
#> No problems found in a figure of 7 x 5 inches
p
```

![Two latent variables, Verbal and Memory, drawn as circles above three
observed variables each, joined by a curved double-headed arrow labeled
.50, with standardized loadings on the
paths.](ai-guide_files/figure-html/fig-sem-1.png)

Figure 4: A path diagram from lavaan syntax

### A cycle, placed by angle

``` r

steps <- ob_circle(
  center = ob_polar(theta = degree(c(90, 0, -90, 180)), r = 2.5),
  radius = 0.9,
  label = c("Plan", "Do", "Study", "Act"),
  fill = "#F7EEE4",
  color = "#AD7422"
)

p <- ggdiagram(font_size = 16) +
  steps +
  connect(steps, steps[c(2, 3, 4, 1)], arc_bend = -0.2, resect = 2)
check_diagram(p, width = 5, height = 5)
#> No problems found in a figure of 5 x 5 inches
p
```

![Four gold circles in a ring, labeled Plan, Do, Study, and Act
clockwise from the top, with a curved arrow from each to the
next.](ai-guide_files/figure-html/fig-cycle-1.png)

Figure 5: Four steps in a ring

### Two-way arrows, a plain line, and a group

``` r

box <- redefault(ob_rectangle, width = 2.4, height = 1.4, fill = "white")

client <- box(label = "Client")
server <- box(label = "Server") |> place(client, where = "right", sep = 3)
database <- ob_cylinder(
  width = 2.2,
  height = 1.8,
  label = "Database",
  fill = "white"
) |>
  place(server, where = "right", sep = 2)
network <- ob_rectangle(
  fit = list(server, database),
  fit_sep = 0.8,
  fill = "#FFF2E8",
  color = NA
)

p <- ggdiagram(font_size = 13) +
  network +
  ob_label(
    "Private network",
    center = network@north,
    vjust = 1.2,
    color = "black",
    fill = NA
  ) +
  client +
  server +
  database +
  connect(
    client@point_at(20),
    server@point_at(160),
    label = "request",
    resect = 2
  ) +
  connect(
    server@point_at(200),
    client@point_at(-20),
    label = "response",
    resect = 2
  ) +
  connect(server, database, arrow_head = list(), linetype = "dashed")
check_diagram(p, width = 8, height = 3)
#> 1 problem in a figure of 8 x 3 inches
#> * Text "response" is partly on shape at (7.5, 0).
p
```

![A Client box and a Server box joined by two arrows, request to the
right and response to the left. A dashed line joins Server to a Database
cylinder. A pale box labeled Private network is behind Server and
Database.](ai-guide_files/figure-html/fig-server-1.png)

Figure 6: A client, a server, and a database

[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
takes points as well as shapes. Two arrows between the same shapes need
different points on their edges, or they are drawn on top of each other.
A point on a shape carries the shape’s style, so the label at
`network@north` needs a `color` of its own; otherwise it would take the
`color = NA` of `network` and vanish.

To move, connect, or repeat several shapes as one, put them in an
[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md):
with `backend <- ob_group(network, server, database)`,
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md),
[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md),
and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
treat `backend` as a single shape. Place a group before drawing
connectors to it, because connectors drawn from outside the group do not
follow it.

For a box with a heading, or a table, use
[`ob_parts()`](https://wjschne.github.io/ggdiagram/reference/ob_parts.md)
instead of stacking rectangles:
`ob_parts(c(head = "**Step 1**", text = "Collect<br>the data"))`. Its
parts are connected by name, as in `connect(box["head"], other)`.

## Before you finish

- [`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
  finds no problems at the size the figure will be saved, or the ones it
  lists are intended.
- No warnings were ignored.
- The code runs from the top in a new R session.
- The person asking can change it: names say what shapes are, and
  repeated styles are set once with
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md).
