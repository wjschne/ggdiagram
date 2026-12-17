# Repetition and Automation

## Setup

``` r

library(ggdiagram)
library(ggplot2)
library(dplyr)
library(ggtext)
library(ggarrow)
library(purrr)
```

## Object Lists

Any ggdiagram object made with `ob_*` functions can be made into a list,
either with the `list` function or the `c` function.

``` r

p1 <- ob_point(1, 2)
p2 <- ob_point(3, 4)
c(p1,p2)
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

## Binding lists of objects into a single object

The `bind` function will take a list of the ggdiagram objects and a
create single object. If all objects in the list are of a single type
(e.g., `ob_point`), `bind` will return an object of that type. If the
objects are of multiple types, `bind` will bind each type of object
separately and return an `ob_shape_list`.

``` r

p <- bind(c(p1,p2))
p
#> ── <ob_point> 
#> # A tibble: 2 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     1     2
#> 2     3     4
```

Binding objects can make subsequent tasks easier and less repetitive.
For example, from the new object `p`, we can create two circles with one
line of code rather than the two lines that would otherwise be needed to
create separate circles from `p1` and `p2`.

``` r

ggdiagram() +
  ob_circle(center = p)
```

![](automation_files/figure-html/circle-1.png)

With only two points, the time savings is small. When many objects are
bound, the time savings can be substantial.

If the list of objects are of different types, the `bind` function will
bind all objects of the same type and the resulting list will be an
`ob_shape_list`. In [Figure 1](#fig-osl) we bind 2 points and 2 circles
into a `ob_shape_list` that has 1 `ob_point` and 1 `ob_circle`.

``` r

p1 <- ob_point(0,0)
p2 <- ob_point(2,0)
c1 <- ob_circle(p1, radius = 2)
c2 <- ob_circle(p2, radius = 1.5)

# bind objectins into an ob_shape_list
osl <- bind(c(p1, p2, c1, c2))
osl
#> 
#> ── <ob_shape_list> ─────────────────────────────────────────────────────────────
#> ── <ob_point> 
#> # A tibble: 2 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     0     0
#> 2     2     0
#> ── <ob_circle> 
#> # A tibble: 2 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     0     0   2  
#> 2     2     0   1.5

ggdiagram() +
  osl
```

![](automation_files/figure-html/fig-osl-1.png)

Figure 1: An ob_shape_list

There is not much benefit to making an `ob_shape_list` as shown here. It
would simpler to just include the objects one at a time. However, it can
be useful in the context of a large diagram with many elements, each of
which would require a separate layer in ggplot2. Binding all the
elements first can reduce the number of ggplot layers to the number of
object types in the `ob_shape_list`.

An `ob_shape_list`’s underlying data is a named list. The names are the
functions that were used to create the objects. For example,

``` r

osl[["ob_point"]]
#> ── <ob_point> 
#> # A tibble: 2 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     0     0
#> 2     2     0
osl[["ob_circle"]]
#> ── <ob_circle> 
#> # A tibble: 2 × 3
#>       x     y     r
#>   <dbl> <dbl> <dbl>
#> 1     0     0   2  
#> 2     2     0   1.5
```

## Use `unbind` to make an object into a list of objects

The `unbind` function will perform the opposite operation as `bind`. It
converts the elements of an object into a list of singleton objects. For
example, object `p` has two points. Unbinding it will create a list of 2
`ob_point` objects.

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

The `unbind` function is needed when we want to loop through each
element using `lapply` or
[`purrr::map`](https://purrr.tidyverse.org/reference/map.html). In
[Figure 2](#fig-unbind), we have three points arranged in an equilateral
triangle. We `unbind` the points so that we can use `map` to place three
points around each point. Each point is then plotted as triangles. To
make the list something that ggplot2 can plot, we can `bind` the list
into a single object.

``` r

theta <- degree(seq(90, 360, 120))
ggdiagram() + 
  {p_3 <- ob_polar(
        theta = theta,
        r = 0.5,
        fill = "black",
        shape = "triangle down filled",
        size = 15)} +
  unbind(p_3) %>%
    purrr::map(
      \(p_i) {
        p_i + ob_polar(
          theta = theta, 
          r = 0.15, 
          color = "orchid", 
          fill = "orchid", 
          size = 15, 
          shape = "triangle filled")}) %>% 
  bind() +
  scale_x_continuous(NULL, expand = expansion(0.15))
```

![](automation_files/figure-html/fig-unbind-1.png)

Figure 2: Using `unbind`, `map`, and `bind` to loop through elements.

Alternatively, we can convert each list item into a geom with `as.geom`
as in [Figure 3](#fig-unbindgeom).

``` r

ggdiagram() + 
  {p <- ob_polar(degree(seq(30,330,60)), 
                 r = 2, 
                 size = 10, 
                 color = "orchid")} +
  unbind(p) %>% 
    lapply(\(pp) {
      p2 <- pp + ob_polar(
        theta = degree(seq(0, 330, 30)),
        r = 0.5)
      
      s <- connect(pp, p2)
        
      as.geom(s)
      }) 
```

![](automation_files/figure-html/fig-unbindgeom-1.png)

Figure 3: Using `unbind`, `lapply`, and `as.geom` to loop through
elements.

## Use `map_ob` to loop through object elements

To `unbind`, `map`, and then `bind` can be tedious every time a loop is
needed. The `map_ob` function is a wrapper for `map` that unbinds the
input and binds the output automatically.

``` r

ggdiagram() +
  {o <- ob_point()} +
  {p <- ob_polar(degree(c(0, 90, 180, 270)))} +
  connect(o, p, resect = 2) +
  p %>%
    map_ob(\(pp) {
      p2 <- pp + ob_polar(theta = degree(seq(45, 315, 90)),
                          r = sqrt(2) / 3,
                          color = "orchid")
      list(p2,
           connect(pp, p2, resect = 2))
    }) 
```

![](automation_files/figure-html/fig-obmap-1.png)

Figure 4

The `ob_map` function can output a list of different object types
simultaneously.

``` r

theta <- degree(seq(0,300, 60))

ggdiagram() +
  {e6 <- ob_ellipse(
    center = ob_polar(
      theta = theta, 
      r = 60),
    m1 = 0.5,
    a = 8,
    b = 4,
    angle = theta + degree(90),
    color = NA,
    fill = "orchid4", 
    size = 4)} +
  map_ob(e6, \(e_i) {
    p_i <- e_i@center
    p_ij <- p_i + ob_polar(theta, 15)
    c_ij <- ob_circle(
      center = p_ij, 
      radius = 2,
      fill = "green4",
      color = NA)
    p_ijk <- map_ob(p_ij, \(pt_ij) {
      ob_segment(pt_ij, pt_ij + ob_polar(theta, 4) )
      })
    list(p_ijk, c_ij)
  })
```

![](automation_files/figure-html/fig-map-1.png)

Figure 5: Outputting a list of different object types in `map_ob`.

In a more practical example, every variable in the left column of
[Figure 6](#fig-bindt1t2) is connected to every variable on the right.

``` r

k <- 5
clr <- viridis::viridis(k, begin = 0.3, end = 0.7)
ggdiagram() +
  {t1 <- ob_array(ob_circle(), k = k, where = "north", 
                  fill = clr,
                  color = clr)} +
  {t2 <- ob_circle(fill = clr, color = clr)@place(
    from = t1, 
    where = "right", 
    sep = 10)} +
  map_ob(t1, \(tt) {
    connect(tt, t2, resect = 2, color = tt@color)
  })
```

![](automation_files/figure-html/fig-bindt1t2-1.png)

Figure 6: Using `map_ob` to the connect variables

## Subsetting objects

The `[` operator can subset ggdiagram objects created with `ob_*`
functions. Object `p` has 2 points in it. To select the first point
only:

``` r

p[1]
#> ── <ob_point> 
#> # A tibble: 1 × 2
#>       x     y
#>   <dbl> <dbl>
#> 1     1     0
```

The strategic use of subsetting can make otherwise repetitive tasks much
less tedious. In [Figure 7](#fig-c12), we connect a ring of 12 circles
with one command rather than 12.

``` r

theta <- degree(seq(0,330,30))
clr <- hsv(theta@degree / 360, s = 0.4, v = 0.6)
ggdiagram() +
  {c12 <- ob_circle(
    center = ob_polar(theta, r = 6),
    fill = clr,
    color = NA)} +
  connect(c12, c12[c(2:12, 1)], 
          resect = 2, 
          color = clr) 
```

![](automation_files/figure-html/fig-c12-1.png)

Figure 7: A ring of connected circles.

Subsetting can be used for assignment in ggdiagram objects. For example,
in [Figure 8](#fig-subsetting), the first of four points is changed from
(1,5) to (0,0)

``` r

p <- ob_point(x = 1:4, 
              y = 2:5)
p[1] <- ob_point(0,0, color = "firebrick", size = 5)

ggplot() + 
  coord_equal() +
  p 
```

![](automation_files/figure-html/fig-subsetting-1.png)

Figure 8: Subsetting objects

In [Figure 9](#fig-path), there are 8 variables with 13 arrows
connecting them. Rather than making a separate connection for each
arrow, subsetting allows us to make all 13 connections with a single
`connect` command. Using subsetting to assign variables within a `for`
loop allows for placing the variables programmatically. If more or fewer
variables are desired, setting `k` to another value, will create *k*
variables and 2*k* − 3 connections.

``` r

# Number of variables
k <- 8L

# Make k variables
x <- ob_rectangle(ob_point(rep(0, k), rep(0, k)),
                  label = ob_label(
                    label = paste0("*X*~", 1:k, "~"),
                    vjust = 0.6,
                    size = 20,
                    family = "Roboto Condensed"
                  ))



# Place even variables to the right and 
# odd variables below the previous variables
for (i in 2:k) {
  x[i] <- place(x[i], x[i - 1], ifelse((i %% 2) == 0, "right", "below"))
}

# Plot
ggdiagram() + 
  x +
  # paths between variables ahead by 1 and by 2
  connect(x[c(seq(1,k - 1), seq(1, k - 2))], 
          x[c(seq(2,k),     seq(3, k))],
          resect = 2)
```

![](automation_files/figure-html/fig-path-1.png)

Figure 9: A model with 8 variables and 13 causal paths

### Subset by id

Functions with an `ob_*` prefix have an `id` property that can be used
to subset objects. The `id` property does not have to be unique.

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

### Creating objects from data frames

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

#### A participant flow diagram computed from the data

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
    summarise(id = "assigned", label = n_box("Randomly assigned", n()), x = 0, y = 2),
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
    height = if_else(id == "excluded", 2, 1.3)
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

Figure 10: A participant flow diagram whose counts are computed from
(simulated) data

Because `boxes` has an `id` for each box, `boxes[edges$from]` and
`boxes[edges$to]` pick out the ends of every connection at once, and
`route = "vhv"` makes the elbows where the groups split.

#### A correlation matrix drawn as ellipses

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
    fill = colorRampPalette(c("#2B748E", "white", "#A41E35"))(201)[round(r * 100) + 101],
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

Figure 11: Correlations among six cognitive tests, as ellipses that
narrow as the correlations grow

The labels are placed at `ellipses@center` rather than made with the
ellipses, so that they stay level instead of tilting with them.

#### A project timeline

In a timeline, each phase’s bar starts at its start date and is as long
as the phase lasts, so the positions and widths are date arithmetic,
which is easy in a data frame. Which phase must wait for which is a
second table, and its rows become elbow connectors from the end of one
bar to the start of the next.

``` r

phases <- tribble(
  ~id,               ~team,        ~start,       ~end,
  "Recruit schools", "Outreach",   "2027-01-11", "2027-03-05",
  "Train tutors",    "Program",    "2027-02-15", "2027-03-26",
  "Pretest",         "Assessment", "2027-03-29", "2027-04-09",
  "Tutoring",        "Program",    "2027-04-12", "2027-06-04",
  "Posttest",        "Assessment", "2027-06-07", "2027-06-18",
  "Analysis",        "Assessment", "2027-06-21", "2027-08-13"
) |>
  mutate(
    start = as.Date(start),
    end = as.Date(end),
    # one unit is one week
    width = as.numeric(end - start) / 7,
    x = as.numeric(start - min(start)) / 7 + width / 2,
    y = -1.6 * row_number(),
    height = 1,
    fill = c(Outreach = "#8CC5C0", Program = "#E8B98A", Assessment = "#D98A97")[team],
    color = NA
  )

bars <- phases |>
  select(id, x, y, width, height, fill, color) |>
  data2shape(ob_rectangle)

waits_for <- tribble(
  ~from,             ~to,
  "Recruit schools", "Pretest",
  "Train tutors",    "Tutoring",
  "Pretest",         "Tutoring",
  "Tutoring",        "Posttest",
  "Posttest",        "Analysis"
)

ggdiagram(font_family = my_font, font_size = 12) +
  bars +
  connect(
    bars[waits_for$from]@east,
    bars[waits_for$to]@west,
    route = "hvh",
    resect = 0.5,
    color = "gray30"
  ) +
  ob_label(
    paste0(
      "**", phases$id, "**<br>",
      format(phases$start, "%b %d"), "–", format(phases$end, "%b %d")
    ),
    center = ob_point(-0.5, phases$y),
    hjust = 1,
    fill = NA
  ) +
  # room on the left for the labels, whose widths ggplot2 does not know
  expand_limits(x = -9)
```

![Six horizontal bars, one per row, for Recruit schools, Train tutors,
Pretest, Tutoring, Posttest, and Analysis, each labeled on the left with
its dates and colored by team; arrows run from the end of each phase to
the start of the phases that wait for
it.](automation_files/figure-html/fig-timeline-1.png)

Figure 12: A project timeline, with each phase’s bar placed and sized by
its dates

Points on a shape, such as `bars@east`, carry the shape’s style, so the
connectors are given a `color` of their own here; otherwise they would
take the bars’ `color = NA` and not be drawn.

For path diagrams of structural equation models, which ggdiagram was
first made for,
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md)
now lays out a fitted lavaan model and returns ordinary ggdiagram
objects; see the [Path Diagrams from lavaan
Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.md)
article.
