# Repetition and Automation

Diagrams repeat themselves: a row of boxes, a ring of nodes, an arrow
from every item on the left to every item on the right. Drawing each
piece by hand is slow, and the code breaks when the number of pieces
changes. ggdiagram avoids this in three ways: one object can hold many
shapes, objects can be looped over, and shapes can be made from a data
frame.

``` r

library(ggdiagram)
library(ggplot2)
library(dplyr)
```

## One object, many shapes

Every `ob_*` function is vectorized. Give it vectors, and it makes one
object that holds many shapes, drawn as a single ggplot2 layer.
Arguments of length 1 are recycled.

``` r

clr <- c("#2B748E", "#7C878E", "#AD7422", "#C0504D", "#A41E35")
circles <- ob_circle(
  center = ob_point(x = c(0, 2, 4.5, 7.5, 11), y = 0),
  radius = c(0.5, 0.75, 1, 1.25, 1.5),
  fill = clr,
  color = NA
)
circles
#> ── <ob_circle> 
#> # A tibble: 5 × 5
#>       x     y     r color fill   
#>   <dbl> <dbl> <dbl> <chr> <chr>  
#> 1   0       0  0.5  <NA>  #2B748E
#> 2   2       0  0.75 <NA>  #7C878E
#> 3   4.5     0  1    <NA>  #AD7422
#> 4   7.5     0  1.25 <NA>  #C0504D
#> 5  11       0  1.5  <NA>  #A41E35

ggdiagram(font_family = my_font) +
  circles
```

![Five circles in a row, growing from left to right and shading from
teal to cherry red.](automation_files/figure-html/fig-vector-1.png)

Figure 1: Five circles made with one call

Anything computed from the object is vectorized too. `circles@north`
holds the top of every circle, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
makes one connector for each pair of shapes:

``` r

ggdiagram(font_family = my_font) +
  circles +
  connect(circles[1:4], circles[2:5], resect = 1)
```

![The same five circles, with arrows from each circle to the
next.](automation_files/figure-html/fig-vector-connect-1.png)

Figure 2: Each circle connected to the next, with one call

## Subsetting

The `[` operator picks out shapes by position, as in `circles[1:4]`
above. Subsetting with shifted positions is a compact way to connect
shapes in sequence. In [Figure 3](#fig-c12), one
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
joins each of 12 circles to the next, and `c(2:12, 1)` takes the last
back to the first.

``` r

theta <- degree(seq(0, 330, 30))
clr <- colorRampPalette(c("#2B748E", "#AD7422", "#A41E35", "#2B748E"))(13)[1:12]
c12 <- ob_circle(
  center = ob_polar(theta, r = 6),
  fill = clr,
  color = NA
)
ggdiagram(font_family = my_font) +
  c12 +
  connect(c12, c12[c(2:12, 1)], resect = 2, color = clr)
```

![Twelve circles in a ring, shading around the ring from teal through
gold to cherry red and back, each with an arrow to the next one
counterclockwise.](automation_files/figure-html/fig-c12-1.png)

Figure 3: A ring of 12 circles, connected with one call

Subsetting also works for assignment. In [Figure 4](#fig-path), a `for`
loop places each variable to the right of or below the one before it,
and a single
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
draws all of the paths, from each variable to the next one and to the
one after that. Change `k`, and the diagram has *k* variables and
2*k* − 3 paths.

``` r

k <- 8L

x <- ob_rectangle(
  ob_point(rep(0, k), 0),
  label = paste0("*X*~", 1:k, "~")
)

# even variables go to the right, odd variables below
for (i in 2:k) {
  x[i] <- place(x[i], x[i - 1], if (i %% 2 == 0) "right" else "below")
}

ggdiagram(font_family = my_font) +
  x +
  connect(
    x[c(1:(k - 1), 1:(k - 2))],
    x[c(2:k, 3:k)],
    resect = 2
  )
```

![Eight boxes labeled X1 to X8 in a staircase going down and to the
right, with arrows from each box to the next
two.](automation_files/figure-html/fig-path-1.png)

Figure 4: A model with 8 variables and 13 paths

### Subsetting by id

Shapes have an `id` property, and a character subset picks shapes by
`id`. Ids need not be unique, so one id can pick out a group.

``` r

p <- ob_point(1:3, 4:6, id = c("A", "B", "C"))
p[c("B", "A")]
#> ── <ob_point> 
#> # A tibble: 2 × 3
#>       x     y id   
#>   <int> <int> <chr>
#> 1     2     5 B    
#> 2     1     4 A
```

## Combining and splitting objects

[`c()`](https://rdrr.io/r/base/c.html) puts objects into a list, and
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) turns
a list of objects of one type into one object. Points made separately
can then be used together:

``` r

p1 <- ob_point(1, 2)
p2 <- ob_point(3, 4)
p <- bind(c(p1, p2))
p
#> ── <ob_point> 
#> # A tibble: 2 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     1     2
#> 2     3     4
```

If the list holds more than one type,
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) binds
each type separately and returns an `ob_shape_list`, with one element
per type. A big diagram bound this way needs one ggplot2 layer per type
rather than one per shape.

``` r

p1 <- ob_point(0, 0)
p2 <- ob_point(2, 0)
c1 <- ob_circle(p1, radius = 2)
c2 <- ob_circle(p2, radius = 1.5)

osl <- bind(c(p1, p2, c1, c2))
osl[["ob_circle"]]
#> ── <ob_circle> 
#> # A tibble: 2 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     0     0   2  
#> 2     2     0   1.5

ggdiagram(font_family = my_font) +
  osl
```

![Two overlapping circles, a larger one on the left and a smaller one on
the right, with a point at the center of
each.](automation_files/figure-html/fig-osl-1.png)

Figure 5: Two points and two circles bound into an ob_shape_list

[`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
does the opposite: it turns an object with many shapes into a list of
objects with one shape each.

``` r

unbind(p)
#> [[1]]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     1     2
#> 
#> [[2]]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     3     4
```

## Grouping shapes that act as one

[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
holds several shapes, connectors, and labels that belong together. The
group is moved, turned, resized, placed, and connected as if it were a
single shape. In [Figure 6](#fig-group), a team is made once. The second
team is a copy placed to the right of the first, and one arrow connects
the two.

``` r

box <- redefault(ob_rectangle, width = 2, height = 0.9)

nurse <- box(label = "Nurse", id = "nurse")
doctor <- box(y = -1.8, label = "Doctor", id = "doctor")
team <- ob_group(nurse, doctor, connect(nurse, doctor, resect = 2))

# A card behind the team
card <- ob_rectangle(fit = team, fit_sep = 0.4, fill = "#FFF2E8", color = NA)
clinic <- ob_group(card, team)

# A copy, with one member's label and the lines' color changed
team_2 <- team
team_2["doctor"]@label <- "Chemist"
team_2@color <- "#A41E35"
lab <- ob_group(card, team_2) |>
  place(clinic, "right", sep = 2.5)

ggdiagram(font_family = my_font) +
  clinic +
  lab +
  connect(clinic, lab, label = "refers", resect = 2)
```

![Two teams side by side on pale cards, with an arrow labeled "refers"
from the left card to the right card. In the left team, an arrow runs
from Nurse down to Doctor. In the right team, an arrow runs from Nurse
down to Chemist, in cherry
red.](automation_files/figure-html/fig-group-1.png)

Figure 6: A group, a changed copy of it, and a connector between the
groups

Connectors stop at the box around the group’s members, or at a member
that fills that box, like the cards here. The size of text is not known
until it is drawn, so a label counts as its center.

A member is picked out by its `id`, also when it is in a group in the
group: `lab["doctor"]` is the box labeled *Chemist*. It can be connected
on its own, as in `connect(clinic["doctor"], lab["doctor"])`. Connectors
in a group move with it. A connector drawn to a group from outside does
not follow when the group is moved later, so place the groups before
connecting them.

There are two ways to style a group. Styles given to
[`ob_group()`](https://wjschne.github.io/ggdiagram/reference/ob_group.md)
are defaults for the members that do not set their own, so
`ob_group(nurse, doctor, fill = "gray90")` leaves a red box red. Styles
set later, like the color of `team_2`, replace those of every member.

[`rotate()`](https://wjschne.github.io/ggdiagram/reference/rotate.md)
and
[`rescale()`](https://wjschne.github.io/ggdiagram/reference/rescale.md)
treat the group as one, too:

``` r

turned <- rotate(team, 30, origin = team@center) |>
  place(team, "right", sep = 1.5)
small <- rescale(team, 0.5) |>
  place(turned, "right", sep = 1.5)

ggdiagram(font_family = my_font, font_size = 11) +
  team +
  turned +
  small
```

![Three copies of the Nurse and Doctor team. The first is upright, the
second is turned 30 degrees, and the third is half as large, with the
text at its original
size.](automation_files/figure-html/fig-group-turn-1.png)

Figure 7: A group, the group turned, and the group at half its size

## Outlining shapes that belong together

[`ob_outline()`](https://wjschne.github.io/ggdiagram/reference/ob_outline.md)
draws a region around shapes without making them act as one. It stays
`fit_sep` (0.25 by default) from the edges of everything it encloses.
With `type = "hull"`, the default, it is like a rubber band around them.
With `type = "contour"`, it follows the gaps between them. Either bends
around the objects in `avoid`:

``` r

a <- ob_circle(ob_point(0, 0), radius = 0.6)
b <- ob_rectangle(ob_point(4, 1), width = 1.6, height = 1)
d <- ob_ellipse(ob_point(2, 3.5), a = 1, b = 0.5)
other <- ob_circle(ob_point(2, 1.4), radius = 0.4, fill = "#AD7422")

hull <- ob_outline(a, b, d, avoid = other, fill = "#DEEFEC")
contour <- ob_outline(
  a,
  b,
  d,
  avoid = other,
  fill = "#DEEFEC",
  type = "contour"
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_group(hull, a, b, d, other) +
  nudge(ob_group(contour, a, b, d, other), 7)
```

![Two copies of a circle, a rectangle, and an ellipse at the corners of
a triangle, with a small gold circle in the middle. On the left, a pale
region with straight sides encloses the three shapes. On the right, the
region narrows between them. Both open at the bottom so that the gold
circle is left out.](automation_files/figure-html/fig-outline-1.png)

Figure 8: A hull (left) and a contour (right) around three shapes,
avoiding a fourth

The outline is an ordinary polygon, so it can be placed, connected to,
and labeled as one. Add it to the plot before the shapes, so that it is
behind them, and make it after they are in place, because it does not
follow shapes that are moved later.

In a graph or a path diagram, nodes are chosen by name:

``` r

dg <- ob_graph(data.frame(
  from = c("a", "a", "b", "c"),
  to = c("b", "c", "d", "d")
))
mediators <- ob_outline(dg, "b", "c", fill = "#FFF2E8")

ggdiagram(font_family = my_font, font_size = 14) +
  mediators +
  dg +
  place(ob_label("Mediators"), mediators, "above", sep = 0.1)
```

![A graph in which a points to b and c, which both point to d. A pale
region labeled Mediators encloses b and
c.](automation_files/figure-html/fig-outline-graph-1.png)

Figure 9: An outline around two nodes of a graph

## Looping over shapes

Most repetition needs nothing more than vectors and subsetting. A loop
is needed when each shape gets something built from it: a cluster of
points around each point, or connectors from each shape to every other.
[`map_ob()`](https://wjschne.github.io/ggdiagram/reference/map_ob.md)
does this: it unbinds an object, runs a function on each shape, and
binds the results.

In [Figure 10](#fig-obmap), each of four points gets four points of its
own, connected to it.

``` r

o <- ob_point()
p <- ob_polar(degree(c(0, 90, 180, 270)))

ggdiagram(font_family = my_font) +
  o +
  p +
  connect(o, p, resect = 2) +
  map_ob(p, \(p_i) {
    p_ij <- p_i + ob_polar(
      degree(seq(45, 315, 90)),
      r = sqrt(2) / 3,
      color = "#A41E35"
    )
    list(p_ij, connect(p_i, p_ij, resect = 2))
  })
```

![A point at the center connected to four points around it; each of
those is connected to four cherry-red points arranged diagonally around
it.](automation_files/figure-html/fig-obmap-1.png)

Figure 10: Each of four points gets four points of its own with map_ob()

The function may return a list of objects of different types, as above,
and
[`map_ob()`](https://wjschne.github.io/ggdiagram/reference/map_ob.md)
binds each type separately.

In [Figure 11](#fig-bindt1t2), every circle on the left is connected to
every circle on the right, each set of connectors in the color of the
circle it starts from.

``` r

k <- 5
clr <- colorRampPalette(c("#2B748E", "#AD7422", "#A41E35"))(k)

t1 <- ob_array(ob_circle(), k = k, where = "north", fill = clr, color = clr)
t2 <- ob_circle(fill = clr, color = clr)@place(
  from = t1,
  where = "right",
  sep = 10
)

ggdiagram(font_family = my_font) +
  t1 +
  t2 +
  map_ob(t1, \(t1_i) connect(t1_i, t2, resect = 2, color = t1_i@color))
```

![Two columns of five circles, shading from cherry red at the top to
teal at the bottom; arrows run from each circle on the left to all five
on the right, in the color of their starting
circle.](automation_files/figure-html/fig-bindt1t2-1.png)

Figure 11: Each circle on the left connected to every circle on the
right

If you would rather use [`lapply()`](https://rdrr.io/r/base/lapply.html)
or [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html),
[`unbind()`](https://wjschne.github.io/ggdiagram/reference/unbind.md)
the object first, and
[`bind()`](https://wjschne.github.io/ggdiagram/reference/bind.md) the
result before adding it to the plot.

## Creating shapes from data frames

The
[`data2shape()`](https://wjschne.github.io/ggdiagram/reference/data2shape.md)
function makes shapes from a data frame (or tibble): each row becomes
one shape, and each column whose name is an argument of the shape
function (e.g., `x`, `y`, `width`, `label`, `fill`, `id`) sets that
argument. It is most useful when what the diagram shows has to be
computed, and the computing is easiest in a data frame: counts from raw
data, positions from dates, or shapes from a matrix of statistics. The
shapes that result are ordinary ggdiagram objects, so they can be
connected, subset by `id`, and placed beside other objects.

If all you need is to display data, the standard ggplot2 functions are a
better choice. They are optimized for that purpose, particularly when
the data set is large, and they render more quickly than their ggdiagram
counterparts. Convert data to shapes when you need something that would
otherwise be difficult with ggplot2 alone, such as connectors between
shapes, anchors, or labels placed relative to shapes.

### A participant flow diagram computed from the data

Studies often report how many participants were enrolled, excluded,
assigned, and retained, in a flow diagram like those that the CONSORT
guidelines recommend. The counts in each box should come from the data,
so that they add up and change when the data do. Here the data are
simulated: one row per participant, with their eligibility, their group,
and whether they completed the study. Each box is one row of `boxes`,
computed with dplyr, and the connections are a second table of `id`s.

``` r

set.seed(2026)
participants <- tibble(
  id = 1:300,
  status = sample(
    c("eligible", "Did not meet criteria", "Declined"),
    size = 300,
    replace = TRUE,
    prob = c(0.82, 0.12, 0.06)
  ),
  arm = if_else(
    status == "eligible",
    sample(c("Tutoring", "Comparison"), 300, replace = TRUE),
    NA
  ),
  completed = status == "eligible" & runif(300) > 0.12
)

# box text: a description and its count
n_box <- \(text, n) paste0(text, "<br>(*n* = ", n, ")")

excluded <- participants |>
  filter(status != "eligible") |>
  count(status)

eligible <- participants |>
  filter(status == "eligible")

boxes <- bind_rows(
  tibble(
    id = "enrolled",
    label = n_box("Enrolled", nrow(participants)),
    x = 0,
    y = 4
  ),
  tibble(
    id = "excluded",
    label = paste0(
      n_box("Excluded", sum(excluded$n)), "<br>",
      paste(excluded$status, excluded$n, sep = ": ", collapse = "<br>")
    ),
    x = 4.2,
    y = 3
  ),
  eligible |>
    summarise(
      id = "assigned",
      label = n_box("Randomly assigned", n()),
      x = 0,
      y = 2
    ),
  eligible |>
    summarise(label = n_box(paste("Assigned to", arm[1]), n()), .by = arm) |>
    mutate(id = paste0("assigned_", arm), y = 0),
  eligible |>
    summarise(label = n_box("Completed", sum(completed)), .by = arm) |>
    mutate(id = paste0("completed_", arm), y = -2)
) |>
  mutate(
    x = case_when(
      arm == "Tutoring" ~ -2.5,
      arm == "Comparison" ~ 2.5,
      .default = x
    ),
    width = 3.6,
    height = if_else(id == "excluded", 1.8, 1.2)
  ) |>
  select(-arm) |>
  data2shape(ob_rectangle)

edges <- tribble(
  ~from,                 ~to,
  "enrolled",            "assigned",
  "assigned",            "assigned_Tutoring",
  "assigned",            "assigned_Comparison",
  "assigned_Tutoring",   "completed_Tutoring",
  "assigned_Comparison", "completed_Comparison"
)

# the exclusions branch off halfway between the first two boxes
branch <- midpoint(boxes["enrolled"]@south, boxes["assigned"]@north)

ggdiagram(font_family = my_font, font_size = 14) +
  boxes +
  connect(boxes[edges$from], boxes[edges$to], route = "vhv", resect = 1) +
  connect(branch, boxes["excluded"], resect = 1)
```

![Boxes from top to bottom; Enrolled leads to Randomly assigned, with a
branch to an Excluded box that lists the reasons; Randomly assigned
splits into two groups, Tutoring and Comparison, each leading to a
Completed box. Each box shows its
count.](automation_files/figure-html/fig-flow-1.png)

Figure 12: A participant flow diagram whose counts are computed from
(simulated) data

Because `boxes` has an `id` for each box, `boxes[edges$from]` and
`boxes[edges$to]` pick out the ends of every connection at once, and
`route = "vhv"` makes the elbows where the groups split.

### A study selection chart

Systematic reviews report how many records were found, screened, and
left out at each step, in a chart that the PRISMA guidelines describe.
As in the participant flow diagram, the counts should come from the
data. Here the data are simulated: one row per record, with the source
it came from and the reason it was left out, if it was.

``` r

set.seed(2026)
records <- tibble(
  source = sample(
    c("PsycINFO", "ERIC", "Other sources"),
    size = 1200,
    replace = TRUE,
    prob = c(0.55, 0.35, 0.10)
  ),
  # why each record was left out, or that it was not
  outcome = sample(
    c(
      "Duplicate",
      "Other topic",
      "Not retrieved",
      "No comparison group",
      "Outcome not measured",
      "No usable statistics",
      "Included"
    ),
    size = 1200,
    replace = TRUE,
    prob = c(0.30, 0.52, 0.02, 0.05, 0.04, 0.03, 0.04)
  )
)

# the steps, and what was left out at each
steps <- list(
  `Records identified` = "Duplicate",
  `Records screened` = "Other topic",
  `Reports sought` = "Not retrieved",
  `Reports assessed` = c(
    "No comparison group",
    "Outcome not measured",
    "No usable statistics"
  ),
  `Studies included` = character(0)
)

n_text <- \(text, n) {
  paste0(text, " (*n* = ", format(n, big.mark = ",", trim = TRUE), ")")
}

# a heading, with a line for each kind of record below it
n_list <- \(text, x) {
  n <- sort(table(x), decreasing = TRUE)
  paste(
    c(n_text(text, length(x)), 
      n_text(paste("&bull;", names(n)), n)),
    collapse = "<br>"
  )
}

out <- lapply(steps, \(s) records$outcome[records$outcome %in% s])
n_out <- lengths(out)
n_in <- nrow(records) - cumsum(c(0, head(n_out, -1)))

kept <- n_text(names(steps), n_in)
kept[1] <- n_list(names(steps)[1], records$source)
left_out <- c(
  n_text("Duplicates removed", n_out[1]),
  n_text("Records excluded", n_out[2]),
  n_text("Reports not retrieved", n_out[3]),
  n_list("Reports excluded", out[[4]])
)
```

The boxes are labels with a border, so each is as tall as its text
needs. With `same_width = TRUE`, the boxes of a column are as wide as
the widest of them. Connectors end at the edges of the boxes.

``` r

y <- c(0, -2, -3.5, -5, -6.8)
box <- redefault(
  ob_label,
  halign = 0,
  same_width = TRUE,
  fill = "white",
  label.color = "gray30",
  label.padding = margin(6, 8, 6, 8)
)
main <- box(kept, center = ob_point(0, y))
side <- box(left_out, center = ob_point(5, y[1:4]))

phases <- ob_rectangle(
  center = ob_point(-2.9, c(0, -3.5, -6.8)),
  width = 0.5,
  height = c(1.5, 4.5, 1.3),
  fill = "#2B748E",
  color = NA,
  label = ob_label(
    c("Identification", "Screening", "Included"),
    angle = 90,
    color = "white",
    fill = NA
  )
)

ggdiagram(font_family = my_font, font_size = 14) +
  phases +
  main +
  side +
  connect(main[1:4], main[2:5], resect = 1) +
  connect(main[1:4], side, resect = 1)
```

![Five boxes from top to bottom, from Records identified to Studies
included, each with its count and an arrow to the next. An arrow from
each of the first four leads to a box on the right with the number left
out, and the last of these lists three reasons. Bands on the left mark
the phases Identification, Screening, and
Included.](automation_files/figure-html/fig-selection-1.png)

Figure 13: A study selection chart whose counts are computed from
(simulated) data

In that chart, a box for 850 records is as large as a box for 55. When
the question is where most of the records were lost, draw the same
counts to scale:

``` r

# plot units per record
per_record <- 8 / max(n_in)
bar_y <- -1.6 * seq_along(n_in)
bars <- ob_rectangle(
  center = ob_point(n_in * per_record / 2, bar_y),
  width = n_in * per_record,
  height = 0.7,
  fill = "#A41E35",
  color = NA
)
# what is lost from each bar to the next
wedges <- map_ob(1:4, \(i) {
  ob_polygon(
    ob_point(
      x = c(0, n_in[i], n_in[i + 1], 0) * per_record,
      y = rep(bar_y[c(i, i + 1)] + c(-0.35, 0.35), each = 2)
    ),
    fill = "#EBCBD0",
    color = NA
  )
})
plain <- redefault(ob_label, fill = NA, hjust = 0)
ggdiagram(font_family = my_font, font_size = 14) +
  wedges +
  bars +
  plain(names(steps), center = ob_point(-0.2, bar_y), hjust = 1) +
  plain(
    format(n_in, big.mark = ",", trim = TRUE),
    center = ob_point(n_in * per_record + 0.1, bar_y)
  ) +
  plain(
    paste0("\u2212", n_out[1:4], c(
      " duplicates", " on other topics", " not retrieved",
      " that could not be used"
    )),
    center = ob_point(n_in[1:4] * per_record + 0.1, bar_y[1:4] - 0.8),
    color = "gray35",
    size = 12
  )
```

![Five horizontal bars from top to bottom, for 1,200, 850, 222, 194, and
55 records, joined by pale wedges that narrow from each bar to the next.
The largest loss, 628 records on other topics, is at the second
step.](automation_files/figure-html/fig-selection-scale-1.png)

Figure 14: The same counts, drawn to scale

### A correlation matrix drawn as ellipses

A correlation can be drawn as an ellipse that narrows as the correlation
grows, tilted up for positive correlations and down for negative ones.
Every property of the ellipses (position, width, tilt, and color) is
computed from the correlation matrix, after it is reshaped into one row
per pair of variables.

``` r

tests <- c(
  x1 = "Visual",
  x2 = "Cubes",
  x3 = "Lozenges",
  x4 = "Paragraph",
  x5 = "Sentence",
  x6 = "Word"
)
r <- cor(lavaan::HolzingerSwineford1939[names(tests)])

# one row per pair of tests, below the diagonal
cells <- as_tibble(r, rownames = "row") |>
  tidyr::pivot_longer(-row, names_to = "col", values_to = "r") |>
  mutate(
    i = match(row, names(tests)),
    j = match(col, names(tests))
  ) |>
  filter(i > j) |>
  mutate(
    x = j,
    y = -i,
    a = 0.45,
    b = 0.45 * sqrt(1 - abs(r)),
    angle = if_else(r > 0, 45, -45),
    fill = colorRampPalette(c("#2B748E", "white", "#A41E35"))(201)[
      round(r * 100) + 101
    ],
    color = NA
  )

ellipses <- cells |>
  select(x, y, a, b, angle, fill, color) |>
  data2shape(ob_ellipse)

ggdiagram(font_family = my_font, font_size = 12) +
  ellipses +
  ob_label(
    sub("^0", "", sprintf("%.2f", cells$r)),
    center = ellipses@center,
    fill = NA
  ) +
  ob_label(
    unname(tests),
    center = ob_point(seq_along(tests), -seq_along(tests)),
    fill = NA
  )
```

![A lower-triangular matrix of ellipses below the names of six tests;
ellipses for the three verbal tests, which correlate about .7, are
narrow and dark red, and the others are rounder and
paler.](automation_files/figure-html/fig-corellipse-1.png)

Figure 15: Correlations among six cognitive tests, as ellipses that
narrow as the correlations grow

The labels are placed at `ellipses@center` rather than made with the
ellipses, so that they stay level instead of tilting with them.

## Checking a diagram

A diagram made by a loop or from data is easy to get wrong in ways that
show only when it is drawn.
[`check_diagram()`](https://wjschne.github.io/ggdiagram/reference/check_diagram.md)
lays a plot out for a figure of a given size and lists its problems in
words:

``` r

box <- redefault(ob_rectangle, width = 2, height = 1)
a <- box(label = "Start")
b <- box(x = 3, label = "Review by the committee")
d <- box(x = 6, label = "Done")

p <- ggdiagram(font_family = my_font, font_size = 14) +
  a + b + d +
  connect(a, d)
check_diagram(p, width = 6, height = 3)
#> 2 problems in a figure of 6 x 3 inches
#> * Text "Review by the committee" does not fit in its shape (text 49 x 5 mm, shape 35 x 17 mm).
#> * Arrow from "Start" to "Done" runs through shape "Review by the committee".
#> The diagram would have less empty space around it in a figure of about 6 x 0.8 inches
```

Here, the text needs to wrap (with `text_width`), and the arrows should
go through the middle step rather than past it:

``` r

b <- box(x = 3, label = ob_label("Review by the committee", text_width = Inf))

p <- ggdiagram(font_family = my_font, font_size = 14) +
  a + b + d +
  connect(a, b, resect = 2) +
  connect(b, d, resect = 2)
check_diagram(p, width = 6, height = 3)
#> No problems found in a figure of 6 x 3 inches
#> The diagram would have less empty space around it in a figure of about 6 x 0.8 inches
p
```

![Three boxes in a row, labeled Start, Review by the committee (on two
lines), and Done, with an arrow from each to the
next.](automation_files/figure-html/fig-checked-1.png)

Figure 16: The same diagram without its problems

The scales of a diagram are equal, so a figure that is too tall or too
wide for it has empty space.
[`suggest_size()`](https://wjschne.github.io/ggdiagram/reference/suggest_size.md)
finds the shape of figure that a diagram fills, and the smallest size
with the fewest problems:

``` r

suggest_size(p, width = 6)
#> 6 x 0.8 inches: no problems found
```

This is also a way for an AI assistant, which often cannot see the
figure it writes code for, to find and fix its own mistakes. When an
overlap is intended, leave its check out (e.g., `ignore = "overlap"`).
Check a plot right after making it, because
[`ggdiagram()`](https://wjschne.github.io/ggdiagram/reference/ggdiagram.md)
sets the default font for the plots drawn after it.

## Path diagrams

For path diagrams of structural equation models, which ggdiagram was
first made for,
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
now lays out a fitted lavaan model and returns ordinary ggdiagram
objects; see the [Path Diagrams from lavaan
Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.md)
article.
