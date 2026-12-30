# Diagrams from edge lists ----
#
# `graph_layout()` (`graph_layout.R`) places the nodes, `graph_routes()`
# (`graph_routes.R`) finds a way for each arrow that misses the nodes, and
# `ob_graph()` builds the objects from them (`graph_build.R`). The arrows are
# kept as recipes, as in `ob_path_diagram()`, so that they can be made again
# when a node moves.

# ob_graph ----

# Setting the nodes (e.g., with `place()`, or `dg@nodes["a"]@center <- ...`)
# redraws the arrows of nodes that moved or changed size
graph_node_setter <- function(self, value) {
  self@nodes <- value
  lay <- self@layout
  if (nrow(lay) == 0) {
    return(self)
  }
  boxes <- graph_boxes(value)
  if (!identical(boxes$id, lay$id)) {
    cli::cli_abort(
      c(
        "The nodes of a diagram must keep their {.field id}s and their order.",
        i = "Use {.fn omit} to remove a node, or make the diagram again to add one."
      ),
      call = NULL
    )
  }
  size <- c("x", "y", "width", "height")
  change <- abs(as.matrix(boxes[size]) - as.matrix(lay[size])) > 1e-9
  changed <- lay$id[rowSums(change) > 0]
  if (length(changed) == 0) {
    return(self)
  }
  lay[size] <- boxes[size]
  # moved nodes are no longer in a layer
  moved <- rowSums(change[, c("x", "y"), drop = FALSE]) > 0
  lay$rank[moved] <- NA_integer_
  lay$order[moved] <- NA_integer_
  self@layout <- lay
  graph_redraw(self, nodes = changed, boxes = boxes)
}

#' Diagrams from a list of arrows
#'
#' Makes a causal diagram (DAG), a flowchart, a tree, or another diagram of
#' nodes joined by arrows from a table of the arrows. The nodes are placed
#' automatically, and arrows go around the nodes in their way. Add the
#' diagram to a plot with `ggdiagram() + ob_graph(edges)`.
#'
#' The nodes are put in layers, so that arrows run in one `direction` as far
#' as they can: each node is one layer past the last node that points to it.
#' Each layer is put in an order in which few arrows cross. Diagrams can have
#' loops; an arrow that closes a loop runs backward. An arrow from a node to
#' itself is a small loop on a free side of the node.
#'
#' The parts of the diagram, `@nodes` and `@edges`, are ordinary ggdiagram
#' objects, which can be read and changed with `@` (e.g.,
#' `dg@nodes["a"]@fill <- "firebrick"`). When a node is moved or changes
#' size, its arrows are redrawn, and so are other arrows that now need
#' another way around it. These functions work on the diagram:
#'
#' * [place()] and [nudge()] move nodes: `place(dg, "a", from = "b", where =
#'   "below", sep = 1)` and `nudge(dg, y = 1, id = "a")`.
#' * [restyle()] changes chosen nodes, arrows, or labels:
#'   `restyle(dg, "a -> b", linetype = "dashed")`.
#' * [omit()] removes arrows, or nodes with their arrows: `omit(dg, "a")`.
#'   `omit(dg, "a -> b label")` removes only the label of an arrow.
#'
#' In all of these, nodes are chosen by name, arrows by an `id` such as `"a
#' -> b"`, and either with the keywords `"nodes"` and `"edges"`.
#' `paths_from("a")` and `paths_to("a")` choose the arrows of a node, and
#' [tidy selections][dplyr::dplyr_tidy_select] such as `ends_with("-> b")`
#' choose among the `id`s of arrows. In [restyle()], `"node labels"`, `"edge
#' labels"`, and one part's `id` followed by `" label"` (`"a -> b label"`)
#' choose labels. In [omit()], the labels of arrows can be chosen so.
#'
#' Two-headed arrows (`2` in the column `heads`) join nodes with no direction,
#' such as the unmeasured confounding of two variables in a causal diagram.
#' Their `id`s are such as `"a <-> b"`, so two nodes can be joined by an arrow
#' of each kind. They are always curved, and do not affect which layer a node
#' is in (except of nodes with no other arrows). They point to both nodes, so
#' `paths_to()` chooses them, and `paths_from()` does not; `contains("<->")`
#' chooses all of them.
#'
#' An arrow from a node to itself (e.g., a step that is repeated) has the same
#' name in `from` and `to`, and an `id` such as `"a -> a"`. It goes on the side
#' of the node with the most room, and its label lies beyond it. To choose the
#' side, set `where` to a direction, in a column of `edges` or with
#' `restyle(dg, "a -> a", where = "below")`.
#'
#' The label of an arrow is in the middle of the arrow, unless it would cover
#' another arrow, another label, a node, or an arrowhead. Then it slides
#' along its arrow to the nearest place that covers less. The sizes of labels
#' are estimated, so some can still touch in a crowded diagram. To choose the
#' place, set `position` from 0 (the start of the arrow) to 1 (its end):
#' `restyle(dg, "a -> b label", position = 0.3)`.
#'
#' # Graphs from dagitty and ggdag
#'
#' `edges` can also be a graph made with dagitty (`dagitty::dagitty()`) or
#' ggdag (`ggdag::dagify()` or `ggdag::tidy_dagitty()`). Labels set with
#' ggdag are the text of the nodes. A variable's role chooses the function in
#' `node` that makes it: `"exposure"`, `"outcome"`, or `"adjusted"` (one that
#' is controlled for). Latent variables have a dashed outline. Rows and
#' columns of `nodes` win over what the graph says. If ggdag found several
#' adjustment sets, the first is drawn.
#'
#' The nodes are placed automatically unless `positions = "dag"`, because
#' ggdag gives every tidied graph positions, whether or not they were set.
#' dagitty measures `y` downward and ggdag measures it upward. A graph from
#' `ggdag::dagify()` is a dagitty object until it is tidied, so use
#' `ggdag::tidy_dagitty()` first, or its positions will be upside down.
#'
#' For diagrams of lavaan models, use [ob_path_diagram()].
#' @param edges a graph from dagitty or ggdag (see below), or a data frame
#'   with one row for each arrow, and columns `from`
#'   and `to`, the names of the nodes it joins. A column `label` labels the
#'   arrows, and a column `heads` sets how many arrowheads each has: `1` (or
#'   `NA`) or `2`. Other columns are given to `edge` as arguments (e.g., `color` or
#'   `linetype`), where they are not `NA`. A row with `NA` in `to` adds a
#'   node with no arrow.
#' @param nodes `NULL`, or a data frame with a row for each node that needs
#'   more than its name. Column `id` has the names. Other columns, all
#'   optional and used where they are not `NA`, are `label` (the text of the
#'   node, if not its name), `type` (which of the functions in `node` makes
#'   it), `x` and `y` (a position of its own, instead of the automatic one),
#'   and arguments of the functions in `node` (e.g., `fill`).
#' @param direction direction in which the arrows run: `"right"`, `"down"`,
#'   `"left"`, or `"up"`
#' @param route how arrows run: `"direct"` arrows are straight, and bend
#'   around nodes in their way; `"elbow"` arrows run in horizontal and
#'   vertical legs, as in flowcharts. Two-headed arrows curve in both. In a diagram with many arrows between
#'   the same two layers, elbows can overlap.
#' @param node a function that makes nodes, called with `center`, `label`, and
#'   `id`, or a named list of such functions, chosen with the column `type`
#'   of `nodes` (the first is used if there is no `type`). Use
#'   [redefault()] to set sizes and styles. The default makes ellipses, and
#'   has types for the roles in causal diagrams: `"exposure"` and `"outcome"`
#'   are filled (with the `second` and `third` fills of the [color_theme()], if
#'   there is one), and `"adjusted"` is a rectangle.
#' @param edge a function that makes arrows, called with `from`, `to`,
#'   `label`, and `id`, such as [connect()] or a [redefault()] of it
#' @param node_label a function that makes the label of a node from its text.
#'   The default wraps text to the room in the node. If the text of a node
#'   does not fit inside it, there is a warning when the plot is drawn.
#' @param node_sep,layer_sep the distance between the edges of neighboring
#'   nodes in a layer (`node_sep`), and between neighboring layers
#'   (`layer_sep`). Neighbors in a layer that are joined by a two-headed
#'   arrow are at least `layer_sep` apart, too.
#' @param margin the least distance from an arrow to the nodes it goes around.
#'   The heads of curved arrows are kept `1.5 * margin` from others at the same
#'   node, where there is room.
#' @param positions for a graph from dagitty or ggdag: `"auto"` places the
#'   nodes automatically, and `"dag"` uses the positions in the graph,
#'   stretched so that nodes are at least `node_sep` apart
#' @param trunk do arrows with `route = "elbow"` share lines? With `TRUE`, the
#'   arrows from a node to several in the next layer are one line that
#'   branches, and arrows from several nodes merge into one arrowhead where
#'   they are the only arrows of those nodes. If the trunks of several nodes
#'   reach the same node, it has an arrowhead for each. Arrows that skip a
#'   layer or run backward have lines of their own. The crossbars are halfway
#'   between layers (a third of the way where branches have labels, which are
#'   also given more room), or where a number between 0 and 1 puts them: 0.25
#'   is close to the layer where the arrows start. See [connect()] for trunks
#'   between shapes that are placed by hand.
#' @returns An `ob_graph` object
#' @prop nodes The nodes, with their names as `id`: one object (e.g., an
#'   [`ob_ellipse`]) if they are all of one class, otherwise an
#'   [`ob_shape_list`]. *Settable.*
#' @prop edges The arrows, with `id`s such as `"a -> b"` or `"a <-> b"`: segments, arcs, or
#'   paths, as they run, in an [`ob_shape_list`] if there are several kinds;
#'   `NULL` if there are none. An arrow from a node to itself is an [`ob_arc`],
#'   or an [`ob_path`] if `route = "elbow"`. *Settable.*
#' @prop layout A tibble with the position and size of each node (`id`,
#'   `rank` (its layer), `order` (its place in the layer), `x`, `y`, `width`,
#'   and `height`). Nodes that were moved have no `rank` or `order`.
#' @prop recipes,settings Internal: how each arrow is made
#' @seealso The
#'   [Diagrams from Edge Lists](https://wjschne.github.io/ggdiagram/articles/edge-lists.html)
#'   article, and [connect()] to join shapes one at a time
#' @export
#' @examples
#' # a causal diagram
#' edges <- data.frame(
#'   from = c("Motivation", "Motivation", "Tutoring", "Study time", "Tutoring"),
#'   to = c("Tutoring", "Achievement", "Study time", "Achievement", "Achievement")
#' )
#' dg <- ob_graph(edges)
#' dg
#'
#' # move and restyle parts; the arrows follow
#' dg <- dg |>
#'   place("Motivation", from = "Study time", where = "above", sep = 1) |>
#'   restyle(c("Motivation", paths_from("Motivation")), linetype = "dashed")
#' ggdiagram(font_size = 14) + dg
#'
#' # a flowchart, with a shape for each type of node (drawn in the article
#' # linked above)
#' chart <- ob_graph(
#'   data.frame(
#'     from = c("Apply", "Complete?", "Complete?", "Revise"),
#'     to = c("Complete?", "Review", "Revise", "Apply"),
#'     label = c(NA, "Yes", "No", NA)
#'   ),
#'   nodes = data.frame(id = "Complete?", type = "decision"),
#'   node = list(
#'     step = redefault(ob_rectangle, width = 2.5, height = 1),
#'     decision = redefault(ob_ellipse, a = 1.6, b = 0.9, m1 = 1)
#'   ),
#'   direction = "down",
#'   route = "elbow"
#' )
#' chart
#'
#' # a graph from dagitty, with its own positions
#' if (requireNamespace("dagitty", quietly = TRUE)) {
#'   dag <- dagitty::dagitty('dag {
#'     Tutoring [exposure, pos = "0,1"]
#'     Achievement [outcome, pos = "2,1"]
#'     Motivation [latent, pos = "1,0"]
#'     Tutoring -> Achievement
#'     Tutoring <- Motivation -> Achievement
#'   }')
#'   ggdiagram(font_size = 14) + ob_graph(dag, positions = "dag")
#' }
ob_graph <- S7::new_class(
  name = "ob_graph",
  package = "ggdiagram",
  properties = list(
    nodes = S7::new_property(S7::class_any, setter = graph_node_setter),
    edges = S7::class_any,
    layout = S7::class_data.frame,
    recipes = S7::class_list,
    settings = S7::class_list
  ),
  constructor = function(
    edges,
    nodes = NULL,
    direction = c("right", "down", "left", "up"),
    route = c("direct", "elbow"),
    node = list(
      other = redefault(ob_ellipse, a = 1.4, b = 0.6),
      exposure = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = theme_part("second") %||% "#DEEFEC"),
      outcome = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = theme_part("third") %||% "#FFF2E8"),
      adjusted = redefault(ob_rectangle, width = 2.8, height = 1.2)
    ),
    edge = redefault(connect, resect = diagram_option("resect"), color = diagram_option("ink")),
    node_label = redefault(ob_label, text_width = Inf, fill = NA),
    node_sep = 0.75,
    layer_sep = 1.5,
    margin = 0.2,
    positions = c("auto", "dag"),
    trunk = FALSE
  ) {
    call <- rlang::current_env()
    direction <- rlang::arg_match(
      direction,
      c("right", "down", "left", "up"),
      error_call = call
    )
    route <- rlang::arg_match(route, c("direct", "elbow"), error_call = call)
    check_graph_trunk(trunk, route, call = call)
    for (arg in c("node_sep", "layer_sep", "margin")) {
      v <- get(arg)
      if (!(is.numeric(v) && length(v) == 1 && is.finite(v) && v >= 0)) {
        cli::cli_abort(
          "{.arg {arg}} must be a number of at least 0, not {.obj_type_friendly {v}}.",
          call = call
        )
      }
    }
    positions <- rlang::arg_match(positions, c("auto", "dag"), error_call = call)
    if (is.function(node)) {
      node <- list(node)
    }
    dag <- NULL
    if (graph_is_dag(edges)) {
      dag <- graph_from_dag(edges, nodes, names(node), call = call)
      edges <- dag$edges
      nodes <- dag$nodes
    } else if (positions == "dag") {
      cli::cli_abort(
        c(
          '{.code positions = "dag"} needs a graph from dagitty or ggdag.',
          i = "To place the nodes of a table of arrows, give {.arg nodes} columns {.field x} and {.field y}."
        ),
        call = call
      )
    }
    tables <- graph_tables(edges, nodes, call = call)
    edges <- tables$edges
    nodes <- tables$nodes
    # made once at the origin, to measure them, and again where they go
    sizes <- graph_boxes(graph_make_nodes(nodes, node, node_label, call = call))
    lay <- graph_layout(
      edges, sizes, direction, node_sep, layer_sep,
      loop_reach = graph_loop_reach(route),
      label_room = has_trunk(trunk)
    )
    # does each arrow run from one layer to the next?
    next_layer <- lay$rank[match(edges$to, lay$id)] - lay$rank[match(edges$from, lay$id)] == 1
    back <- attr(lay, "back")
    attr(lay, "back") <- NULL
    if (positions == "dag") {
      p <- graph_stretch(dag$positions, sizes, node_sep, call = call)
      nodes$x <- dplyr::coalesce(nodes$x, p$x)
      nodes$y <- dplyr::coalesce(nodes$y, p$y)
    }
    own <- !is.na(nodes$x) & !is.na(nodes$y)
    lay$x[own] <- nodes$x[own]
    lay$y[own] <- nodes$y[own]
    lay$rank[own] <- NA_integer_
    lay$order[own] <- NA_integer_
    lay$width <- sizes$width
    lay$height <- sizes$height

    settings <- setdiff(names(edges), c("from", "to", "label", "heads"))
    recipes <- lapply(seq_len(nrow(edges)), \(e) {
      s <- lapply(edges[e, settings, drop = FALSE], \(v) {
        if (is.list(v)) v[[1]] else v
      })
      list(
        from = edges$from[e],
        to = edges$to[e],
        label = edges$label[e],
        heads = edges$heads[e],
        back = back[e],
        next_layer = next_layer[e],
        route = NULL,
        position = 0.5,
        settings = Filter(\(v) !(is.atomic(v) && all(is.na(v))), s),
        label_settings = list()
      )
    })
    names(recipes) <- graph_edge_ids(edges)
    x <- S7::new_object(
      S7::S7_object(),
      nodes = graph_make_nodes(nodes, node, node_label, lay$x, lay$y, call = call),
      edges = NULL,
      layout = lay,
      recipes = recipes,
      settings = list(
        edge = edge,
        direction = direction,
        route = route,
        margin = margin,
        trunk = trunk
      )
    )
    graph_redraw(x, edges = names(recipes), call = call)
  }
)

# methods ----

S7::method(
  update_ggplot,
  list(ob_graph, class_ggplot)
) <- function(object, plot, ...) {
  if (!is.null(object@edges)) {
    plot <- add_as_geom(plot, object@edges)
  }
  add_as_geom(plot, object@nodes)
}

S7::method(print, ob_graph) <- function(x, ...) {
  cat("<ob_graph>\n")
  cat("* nodes: ", nrow(x@layout), "\n", sep = "")
  cat("* edges: ", length(x@recipes), "\n", sep = "")
  cat("Add it to a plot with `ggdiagram() + x`.\n")
  invisible(x)
}

S7::method(str, ob_graph) <- function(object, ...) {
  cat("<ob_graph>\n")
  for (nm in c("nodes", "edges")) {
    o <- S7::prop(object, nm)
    what <- if (is.null(o)) {
      "NULL"
    } else if (S7::S7_inherits(o, ob_shape_list)) {
      paste0("<ob_shape_list> of ", length(o))
    } else {
      paste0("<", S7::S7_class(o)@name, "> of ", o@length)
    }
    cat(" @ ", format(nm, width = 6), ": ", what, "\n", sep = "")
  }
  cat(" @ layout: ", nrow(object@layout), " nodes\n", sep = "")
  invisible(object)
}

# Moving nodes: the methods of path diagrams, which find and set nodes with
# path_whole_node() and path_set_nodes()
S7::method(place, list(ob_graph, S7::class_any)) <-
  S7::method(place, list(ob_path_diagram, S7::class_any))

S7::method(nudge, list(ob_graph, S7::class_numeric, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_graph, S7::class_numeric, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x, 0, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_graph, S7::class_missing, S7::class_numeric)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, 0, y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}

S7::method(nudge, list(ob_graph, ob_point, S7::class_missing)) <- function(object, x, y, ..., id = NULL, with = NULL) {
  path_nudge(object, x@x, x@y, id = rlang::enquo(id), with = with, call = rlang::caller_env())
}
