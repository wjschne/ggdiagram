# Diagrams from a list of arrows

Makes a causal diagram (DAG), a flowchart, a tree, or another diagram of
nodes joined by arrows from a table of the arrows. The nodes are placed
automatically, and arrows go around the nodes in their way. Add the
diagram to a plot with `ggdiagram() + ob_graph(edges)`.

## Usage

``` r
ob_graph(
  edges,
  nodes = NULL,
  direction = c("right", "down", "left", "up"),
  route = c("direct", "elbow"),
  node = list(other = redefault(ob_ellipse, a = 1.4, b = 0.6), exposure =
    redefault(ob_ellipse, a = 1.4, b = 0.6, fill = theme_part("second") %||%
    "#DEEFEC"), outcome = redefault(ob_ellipse, a = 1.4, b = 0.6, fill =
    theme_part("third") %||% "#FFF2E8"), adjusted = redefault(ob_rectangle, width =
    2.8, height = 1.2)),
  edge = redefault(connect, resect = diagram_option("resect"), color =
    diagram_option("ink")),
  node_label = redefault(ob_label, text_width = Inf, fill = NA),
  node_sep = 0.75,
  layer_sep = 1.5,
  margin = 0.2,
  positions = c("auto", "dag"),
  trunk = FALSE
)
```

## Arguments

- edges:

  a graph from dagitty or ggdag (see below), or a data frame with one
  row for each arrow, and columns `from` and `to`, the names of the
  nodes it joins. A column `label` labels the arrows, and a column
  `heads` sets how many arrowheads each has: `1` (or `NA`) or `2`. Other
  columns are given to `edge` as arguments (e.g., `color` or
  `linetype`), where they are not `NA`. A row with `NA` in `to` adds a
  node with no arrow.

- nodes:

  `NULL`, or a data frame with a row for each node that needs more than
  its name. Column `id` has the names. Other columns, all optional and
  used where they are not `NA`, are `label` (the text of the node, if
  not its name), `type` (which of the functions in `node` makes it), `x`
  and `y` (a position of its own, instead of the automatic one), and
  arguments of the functions in `node` (e.g., `fill`).

- direction:

  direction in which the arrows run: `"right"`, `"down"`, `"left"`, or
  `"up"`

- route:

  how arrows run: `"direct"` arrows are straight, and bend around nodes
  in their way; `"elbow"` arrows run in horizontal and vertical legs, as
  in flowcharts. Two-headed arrows curve in both. In a diagram with many
  arrows between the same two layers, elbows can overlap.

- node:

  a function that makes nodes, called with `center`, `label`, and `id`,
  or a named list of such functions, chosen with the column `type` of
  `nodes` (the first is used if there is no `type`). Use
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  to set sizes and styles. The default makes ellipses, and has types for
  the roles in causal diagrams: `"exposure"` and `"outcome"` are filled
  (with the `second` and `third` fills of the
  [`color_theme()`](https://wjschne.github.io/ggdiagram/reference/color_theme.md),
  if there is one), and `"adjusted"` is a rectangle.

- edge:

  a function that makes arrows, called with `from`, `to`, `label`, and
  `id`, such as
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  or a
  [`redefault()`](https://wjschne.github.io/ggdiagram/reference/redefault.md)
  of it

- node_label:

  a function that makes the label of a node from its text. The default
  wraps text to the room in the node. If the text of a node does not fit
  inside it, there is a warning when the plot is drawn.

- node_sep, layer_sep:

  the distance between the edges of neighboring nodes in a layer
  (`node_sep`), and between neighboring layers (`layer_sep`). Neighbors
  in a layer that are joined by a two-headed arrow are at least
  `layer_sep` apart, too.

- margin:

  the least distance from an arrow to the nodes it goes around. The
  heads of curved arrows are kept `1.5 * margin` from others at the same
  node, where there is room.

- positions:

  for a graph from dagitty or ggdag: `"auto"` places the nodes
  automatically, and `"dag"` uses the positions in the graph, stretched
  so that nodes are at least `node_sep` apart

- trunk:

  do arrows with `route = "elbow"` share lines? With `TRUE`, the arrows
  from a node to several in the next layer are one line that branches,
  and arrows from several nodes merge into one arrowhead where they are
  the only arrows of those nodes. If the trunks of several nodes reach
  the same node, it has an arrowhead for each. Arrows that skip a layer
  or run backward have lines of their own. The crossbars are halfway
  between layers (a third of the way where branches have labels, which
  are also given more room), or where a number between 0 and 1 puts
  them: 0.25 is close to the layer where the arrows start. See
  [`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
  for trunks between shapes that are placed by hand.

## Value

An `ob_graph` object

## Details

The nodes are put in layers, so that arrows run in one `direction` as
far as they can: each node is one layer past the last node that points
to it. Each layer is put in an order in which few arrows cross. Diagrams
can have loops; an arrow that closes a loop runs backward. An arrow from
a node to itself is a small loop on a free side of the node.

The parts of the diagram, `@nodes` and `@edges`, are ordinary ggdiagram
objects, which can be read and changed with `@` (e.g.,
`dg@nodes["a"]@fill <- "firebrick"`). When a node is moved or changes
size, its arrows are redrawn, and so are other arrows that now need
another way around it. These functions work on the diagram:

- [`place()`](https://wjschne.github.io/ggdiagram/reference/place.md)
  and
  [`nudge()`](https://wjschne.github.io/ggdiagram/reference/nudge.md)
  move nodes: `place(dg, "a", from = "b", where = "below", sep = 1)` and
  `nudge(dg, y = 1, id = "a")`.

- [`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md)
  changes chosen nodes, arrows, or labels:
  `restyle(dg, "a -> b", linetype = "dashed")`.

- [`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md)
  removes arrows, or nodes with their arrows: `omit(dg, "a")`.
  `omit(dg, "a -> b label")` removes only the label of an arrow.

In all of these, nodes are chosen by name, arrows by an `id` such as
`"a -> b"`, and either with the keywords `"nodes"` and `"edges"`.
`paths_from("a")` and `paths_to("a")` choose the arrows of a node, and
[tidy
selections](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)
such as `ends_with("-> b")` choose among the `id`s of arrows. In
[`restyle()`](https://wjschne.github.io/ggdiagram/reference/restyle.md),
`"node labels"`, `"edge labels"`, and one part's `id` followed by
`" label"` (`"a -> b label"`) choose labels. In
[`omit()`](https://wjschne.github.io/ggdiagram/reference/omit.md), the
labels of arrows can be chosen so.

Two-headed arrows (`2` in the column `heads`) join nodes with no
direction, such as the unmeasured confounding of two variables in a
causal diagram. Their `id`s are such as `"a <-> b"`, so two nodes can be
joined by an arrow of each kind. They are always curved, and do not
affect which layer a node is in (except of nodes with no other arrows).
They point to both nodes, so
[`paths_to()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
chooses them, and
[`paths_from()`](https://wjschne.github.io/ggdiagram/reference/path_selectors.md)
does not; `contains("<->")` chooses all of them.

An arrow from a node to itself (e.g., a step that is repeated) has the
same name in `from` and `to`, and an `id` such as `"a -> a"`. It goes on
the side of the node with the most room, and its label lies beyond it.
To choose the side, set `where` to a direction, in a column of `edges`
or with `restyle(dg, "a -> a", where = "below")`.

The label of an arrow is in the middle of the arrow, unless it would
cover another arrow, another label, a node, or an arrowhead. Then it
slides along its arrow to the nearest place that covers less. The sizes
of labels are estimated, so some can still touch in a crowded diagram.
To choose the place, set `position` from 0 (the start of the arrow) to 1
(its end): `restyle(dg, "a -> b label", position = 0.3)`.

## Graphs from dagitty and ggdag

`edges` can also be a graph made with dagitty
([`dagitty::dagitty()`](https://rdrr.io/pkg/dagitty/man/dagitty.html))
or ggdag
([`ggdag::dagify()`](https://r-causal.github.io/ggdag/reference/dagify.html)
or
[`ggdag::tidy_dagitty()`](https://r-causal.github.io/ggdag/reference/tidy_dagitty.html)).
Labels set with ggdag are the text of the nodes. A variable's role
chooses the function in `node` that makes it: `"exposure"`, `"outcome"`,
or `"adjusted"` (one that is controlled for). Latent variables have a
dashed outline. Rows and columns of `nodes` win over what the graph
says. If ggdag found several adjustment sets, the first is drawn.

The nodes are placed automatically unless `positions = "dag"`, because
ggdag gives every tidied graph positions, whether or not they were set.
dagitty measures `y` downward and ggdag measures it upward. A graph from
[`ggdag::dagify()`](https://r-causal.github.io/ggdag/reference/dagify.html)
is a dagitty object until it is tidied, so use
[`ggdag::tidy_dagitty()`](https://r-causal.github.io/ggdag/reference/tidy_dagitty.html)
first, or its positions will be upside down.

For diagrams of lavaan models, use
[`ob_path_diagram()`](https://wjschne.github.io/ggdiagram/reference/ob_path_diagram.md).

## See also

The [Diagrams from Edge
Lists](https://wjschne.github.io/ggdiagram/articles/edge-lists.html)
article, and
[`connect()`](https://wjschne.github.io/ggdiagram/reference/connect.md)
to join shapes one at a time

## Additional properties

- `@nodes`:

  The nodes, with their names as `id`: one object (e.g., an
  [`ob_ellipse`](https://wjschne.github.io/ggdiagram/reference/ob_ellipse.md))
  if they are all of one class, otherwise an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md).
  *Settable.*

- `@edges`:

  The arrows, with `id`s such as `"a -> b"` or `"a <-> b"`: segments,
  arcs, or paths, as they run, in an
  [`ob_shape_list`](https://wjschne.github.io/ggdiagram/reference/ob_shape_list.md)
  if there are several kinds; `NULL` if there are none. An arrow from a
  node to itself is an
  [`ob_arc`](https://wjschne.github.io/ggdiagram/reference/ob_arc.md),
  or an
  [`ob_path`](https://wjschne.github.io/ggdiagram/reference/ob_path.md)
  if `route = "elbow"`. *Settable.*

- `@layout`:

  A tibble with the position and size of each node (`id`, `rank` (its
  layer), `order` (its place in the layer), `x`, `y`, `width`, and
  `height`). Nodes that were moved have no `rank` or `order`.

- `@recipes,settings`:

  Internal: how each arrow is made

## Examples

``` r
# a causal diagram
edges <- data.frame(
  from = c("Motivation", "Motivation", "Tutoring", "Study time", "Tutoring"),
  to = c("Tutoring", "Achievement", "Study time", "Achievement", "Achievement")
)
dg <- ob_graph(edges)
dg
#> <ob_graph>
#> * nodes: 4
#> * edges: 5
#> Add it to a plot with `ggdiagram() + x`.

# move and restyle parts; the arrows follow
dg <- dg |>
  place("Motivation", from = "Study time", where = "above", sep = 1) |>
  restyle(c("Motivation", paths_from("Motivation")), linetype = "dashed")
ggdiagram(font_size = 14) + dg


# a flowchart, with a shape for each type of node (drawn in the article
# linked above)
chart <- ob_graph(
  data.frame(
    from = c("Apply", "Complete?", "Complete?", "Revise"),
    to = c("Complete?", "Review", "Revise", "Apply"),
    label = c(NA, "Yes", "No", NA)
  ),
  nodes = data.frame(id = "Complete?", type = "decision"),
  node = list(
    step = redefault(ob_rectangle, width = 2.5, height = 1),
    decision = redefault(ob_ellipse, a = 1.6, b = 0.9, m1 = 1)
  ),
  direction = "down",
  route = "elbow"
)
chart
#> <ob_graph>
#> * nodes: 4
#> * edges: 4
#> Add it to a plot with `ggdiagram() + x`.

# a graph from dagitty, with its own positions
if (requireNamespace("dagitty", quietly = TRUE)) {
  dag <- dagitty::dagitty('dag {
    Tutoring [exposure, pos = "0,1"]
    Achievement [outcome, pos = "2,1"]
    Motivation [latent, pos = "1,0"]
    Tutoring -> Achievement
    Tutoring <- Motivation -> Achievement
  }')
  ggdiagram(font_size = 14) + ob_graph(dag, positions = "dag")
}
```
