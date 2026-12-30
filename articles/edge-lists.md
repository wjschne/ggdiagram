# Diagrams from Edge Lists

A causal diagram, a flowchart, or a tree can be described with a list of
its arrows.
[`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
draws a diagram from such a list: it places the nodes, joins them, and
sends arrows around the nodes in their way. The result is made of
ordinary ggdiagram objects, so any part of it can be moved or restyled.

To place each shape yourself, see [Causal Diagrams and
Flowcharts](https://wjschne.github.io/ggdiagram/articles/causal-flowcharts.md).
For path diagrams of lavaan models, see [Path Diagrams from lavaan
Models](https://wjschne.github.io/ggdiagram/articles/lavaan-diagrams.md).

``` r

library(ggdiagram)
library(tibble)
```

## A table of arrows

Each row of the table is an arrow, from one node to another:

``` r

edges <- tribble(
  ~from,        ~to,
  "Lottery",    "Tutoring",
  "Tutoring",   "Study time",
  "Study time", "Achievement",
  "Motivation", "Tutoring",
  "Motivation", "Achievement",
  "Tutoring",   "Achievement"
)

dg <- ob_graph(edges)

ggdiagram(font_family = my_font, font_size = 13) + dg
```

![Lottery and Motivation, on the left, have arrows to Tutoring. Tutoring
has an arrow to Study time, which has one to Achievement on the right.
Curved arrows run from Tutoring and from Motivation to
Achievement.](edge-lists_files/figure-html/fig-dag-1.png)

Figure 1: A causal diagram from six arrows

Each node goes one layer past the last node that points to it, and each
layer is put in an order in which few arrows cross. `direction` sets
which way the arrows run (`"right"`, `"down"`, `"left"`, or `"up"`),
`node_sep` the distance between nodes in a layer, and `layer_sep` the
distance between layers.

## Set the look of nodes and arrows

`node`, `edge`, and `node_label` are the functions that make the nodes,
the arrows, and the text of the nodes.
[`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
changes their sizes and styles. Text wraps to the room in its node.

This diagram has 13 variables and 19 arrows. It is an example from the
[dagitty](https://cran.r-project.org/package=dagitty) package, of
whether warming up before a game prevents injuries. A second table,
`nodes`, gives the two variables of interest colors of their own:

``` r

injury <- tribble(
  ~from,                        ~to,
  "Coach",                      "Fitness level",
  "Coach",                      "Team motivation",
  "Connective tissue disorder", "Neuromuscular fatigue",
  "Connective tissue disorder", "Tissue weakness",
  "Contact sport",              "Intra-game proprioception",
  "Contact sport",              "Previous injury",
  "Fitness level",              "Neuromuscular fatigue",
  "Fitness level",              "Pre-game proprioception",
  "Genetics",                   "Connective tissue disorder",
  "Genetics",                   "Fitness level",
  "Genetics",                   "Neuromuscular fatigue",
  "Intra-game proprioception",  "Injury",
  "Neuromuscular fatigue",      "Injury",
  "Neuromuscular fatigue",      "Intra-game proprioception",
  "Pre-game proprioception",    "Warm-up exercises",
  "Team motivation",            "Previous injury",
  "Team motivation",            "Warm-up exercises",
  "Tissue weakness",            "Injury",
  "Warm-up exercises",          "Intra-game proprioception"
)

ggdiagram(font_family = my_font, font_size = 12) +
  ob_graph(
    injury,
    nodes = tribble(
      ~id,                 ~fill,
      "Warm-up exercises", "#AD7422",
      "Injury",            "#A41E35"
    ),
    direction = "down",
    node = redefault(ob_ellipse, a = 1.7, b = 1, fill = "#2B748E", color = NA),
    edge = redefault(connect, resect = 2, color = "gray30"),
    node_label = redefault(
      ob_label,
      text_width = Inf,
      color = "white",
      fill = NA,
      size = 12,
      lineheight = .95
    )
  )
```

![Thirteen ellipses in six layers from top to bottom, with 19 arrows
running down. Warm-up exercises is gold and Injury, at the bottom, is
red. The others are blue. No arrows
cross.](edge-lists_files/figure-html/fig-injury-1.png)

Figure 2: Does warming up prevent injuries?

The table of nodes needs rows only for nodes that need more than a name.
Its columns can be `label` (text other than the name), `x` and `y` (a
position of its own), `type` (see [Flowcharts](#flowcharts)), and any
argument of the function in `node`. Columns of the table of arrows, such
as `color` or `linetype`, work the same way with `edge`.

## Two-headed arrows

In causal diagrams, a two-headed arrow stands for unmeasured
confounding: something not in the diagram that affects both variables.
Give the table a column `heads`, with `2` for these arrows:

``` r

confounded <- tribble(
  ~from,      ~to,           ~heads,
  "Lottery",  "Tutoring",    1,
  "Tutoring", "Achievement", 1,
  "Tutoring", "Achievement", 2
)

ggdiagram(font_family = my_font, font_size = 13) +
  ob_graph(confounded) |>
  restyle(contains("<->"), linetype = "dashed")
```

![Lottery has an arrow to Tutoring, and Tutoring has an arrow to
Achievement. A dashed curve with an arrowhead at each end joins Tutoring
and Achievement.](edge-lists_files/figure-html/fig-confounded-1.png)

Figure 3: Tutoring and achievement share an unmeasured cause

Two-headed arrows have names such as `"Tutoring <-> Achievement"`, so
two nodes can be joined by an arrow of each kind. They are always
curved, and they do not affect which layer a node is in.

## Graphs from dagitty and ggdag

[`ob_graph()`](https://wjschne.github.io/ggdiagram/reference/ob_graph.md)
also takes a graph made with
[dagitty](https://cran.r-project.org/package=dagitty) or
[ggdag](https://r-causal.github.io/ggdag/) in place of the table of
arrows. The exposure and the outcome are filled, variables that are
controlled for are rectangles, and latent variables have a dashed
outline. Labels set with ggdag are the text of the nodes:

``` r

causal <- ggdag::dagify(
  ach ~ tut + mot + abl,
  tut ~ mot,
  mot ~ abl,
  exposure = "tut",
  outcome = "ach",
  latent = "abl",
  labels = c(
    ach = "Achievement",
    tut = "Tutoring",
    mot = "Motivation",
    abl = "Ability"
  )
) |>
  ggdag::tidy_dagitty() |>
  ggdag::control_for("mot")

ggdiagram(font_family = my_font, font_size = 13) +
  ob_graph(causal)
```

![Motivation, a rectangle, has arrows to Tutoring, which is light green,
and Achievement, which is light orange. Ability, with a dashed outline,
has arrows to Motivation and Achievement. Tutoring has an arrow to
Achievement.](edge-lists_files/figure-html/fig-ggdag-1.png)

Figure 4: A graph from ggdag, controlling for motivation

The nodes are placed automatically. To put them where the graph does,
use `positions = "dag"`, which stretches the positions until no nodes
overlap. dagitty measures `y` downward and ggdag upward. A graph from
[`ggdag::dagify()`](https://r-causal.github.io/ggdag/reference/dagify.html)
belongs to dagitty until it is tidied, so use
[`ggdag::tidy_dagitty()`](https://r-causal.github.io/ggdag/reference/tidy_dagitty.html)
first, or its positions will be upside down.

To change the look of the roles, give `node` a list of functions with
the names `exposure`, `outcome`, and `adjusted`. The first function in
the list makes the nodes with no function of their own.

## Move and restyle parts

When a node is moved, its arrows follow.
[`place()`](https://wjschne.github.io/ggdiagram/reference/place.md) puts
a node beside another, and
[`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
moves nodes by a distance:

``` r

ggdiagram(font_family = my_font, font_size = 13) +
  dg |>
  place("Motivation",
        from = "Study time",
        where = "above",
        sep = 1) |>
  restyle(c("Motivation", paths_from("Motivation")), 
          linetype = "dashed") |>
  restyle("Tutoring -> Achievement", 
          color = "firebrick")
```

![The first diagram again, with Motivation above Study time. Its border
and its two arrows, to Tutoring and Achievement, are
dashed.](edge-lists_files/figure-html/fig-moved-1.png)

Figure 5: Motivation, moved and marked as unmeasured

[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
changes the parts it is given:

- nodes, by name: `"Motivation"`, or `"nodes"` for all of them
- arrows, by `id`: `"Tutoring -> Achievement"`, or `"edges"` for all of
  them
- the arrows of a node: `paths_from("Motivation")` and
  `paths_to("Achievement")`
- labels: `"node labels"`, `"edge labels"`, or one part’s `id` followed
  by `" label"`

[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
removes parts chosen the same way. Removing a node removes its arrows.
The labels of arrows can be removed without the arrows, but labels of
nodes cannot be removed.

The parts can also be changed with `@`, as with any object:
`dg@nodes["Tutoring"]@fill <- "gold"` or
`dg@edges["Lottery -> Tutoring"]@linewidth <- 2`.

## Flowcharts

Flowcharts use a shape for each type of step and arrows with square
corners. Give `node` a named list of functions and choose among them
with the column `type`. `route = "elbow"` makes the arrows run in
horizontal and vertical legs, and the column `label` labels them. A
loop, such as the return to the first step here, goes around the
outside:

``` r

steps <- tribble(
  ~id,        ~label,                    ~type,
  "apply",    "Submit the application",  "step",
  "complete", "Complete?",               "decision",
  "ask",      "Ask for what is missing", "step",
  "review",   "Review by the committee", "step",
  "accept",   "Accept?",                 "decision",
  "yes",      "Send an offer",           "step",
  "no",       "Send regrets",            "step"
)

flow <- tribble(
  ~from,      ~to,        ~label,
  "apply",    "complete", NA,
  "complete", "ask",      "No",
  "complete", "review",   "Yes",
  "ask",      "apply",    NA,
  "review",   "accept",   NA,
  "accept",   "yes",      "Yes",
  "accept",   "no",       "No"
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_graph(
    flow,
    nodes = steps,
    direction = "down",
    route = "elbow",
    node = list(
      step = redefault(
        ob_rectangle,
        width = 3.2,
        height = 1.2,
        vertex_radius = 0.15,
        fill = "#2B748E",
        color = NA
      ),
      decision = redefault(
        ob_ellipse,
        a = 1.6,
        b = 1,
        m1 = 1,
        fill = "#AD7422",
        color = NA
      )
    ),
    edge = redefault(
      connect, 
      resect = 1, 
      color = "gray30", 
      vertex_radius = 0.15),
    node_label = redefault(
      ob_label, 
      text_width = Inf, 
      color = "white", 
      fill = NA),
    layer_sep = 1
  )
```

![A flowchart from top to bottom. Submit the application leads to a
diamond, Complete? No leads to Ask for what is missing, from which an
arrow runs around the outside back to Submit the application. Yes leads
to Review by the committee, and then to a second diamond, Accept? Yes
leads to Send an offer and No to Send
regrets.](edge-lists_files/figure-html/fig-flowchart-1.png)

Figure 6: A flowchart with two decisions and a loop

### Arrows that share a line

With `trunk = TRUE`, the arrows from a step to several are one line that
branches, and the arrows from several steps to one merge into one
arrowhead. An arrow that skips a layer, such as the one for those who
decline here, has a line of its own:

``` r

groups <- tibble::tribble(
  ~from,    ~to,         ~label,
  "Invite", "Letter",    "*n* = 40",
  "Invite", "Email",     "*n* = 41",
  "Invite", "Phone",     "*n* = 39",
  "Letter", "Follow up", NA,
  "Email",  "Follow up", NA,
  "Phone",  "Follow up", NA,
  "Invite", "Follow up", "declined"
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_graph(
    groups,
    direction = "down",
    route = "elbow",
    trunk = TRUE,
    node = redefault(ob_rectangle, width = 2.4, height = 0.9)
  )
```

![From top to bottom, Invite has a line that branches to Letter, Email,
and Phone, labeled n = 40, n = 41, and n = 39. Lines from the three
merge into one arrow to Follow up. A separate line runs from Invite
around the right side to Follow up, labeled
declined.](edge-lists_files/figure-html/fig-trunks-1.png)

Figure 7: Arrows that branch and merge

If a step can be reached from several that branch, it has an arrowhead
for each of them, side by side. In a single line, no one could tell
which step leads to which:

``` r

sources <- data.frame(
  from = c("Screening", "Screening", "Referral", "Referral"),
  to = c("Interview", "Testing", "Testing", "Records")
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_graph(
    sources,
    direction = "down",
    route = "elbow",
    trunk = TRUE,
    node = redefault(ob_rectangle, width = 2.4, height = 0.9)
  )
```

![Screening branches to Interview and Testing. Referral branches to
Testing and Records. Testing has two arrowheads side by side, one from
each.](edge-lists_files/figure-html/fig-twoparents-1.png)

Figure 8: A step with two parents that branch

### Repeated steps

An arrow with the same node in `from` and `to` is a small loop on a free
side of the node, such as a step that is repeated. Its label lies beyond
it. To choose the side yourself, set `where`, as for the last step here:

``` r

writing <- tribble(
  ~from,       ~to,         ~label,
  "Draft",     "Revise",    NA,
  "Revise",    "Proofread", NA,
  "Revise",    "Revise",    "until clear",
  "Proofread", "Proofread", "twice"
)

ggdiagram(font_family = my_font, font_size = 14) +
  ob_graph(writing) |>
  restyle("Proofread -> Proofread", where = "below")
```

![Three steps from left to right, Draft, Revise, and Proofread. Revise
has a loop above it labeled until clear, and Proofread has a loop below
it labeled twice.](edge-lists_files/figure-html/fig-repeat-1.png)

Figure 9: Steps that are repeated

## Limits

- The size of a node does not follow its text. Choose sizes in `node`
  that suit the longest label.
- Elbow arrows can overlap when many of them run between the same two
  layers. `trunk = TRUE` keeps them apart if `layer_sep` leaves enough
  room, and `route = "direct"` is clearer if there are many.
- Edges without arrowheads, as in some graphs from dagitty (`a -- b`),
  cannot be drawn.

*Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and
edited by W. Joel Schneider, CEHD, Temple University.*
