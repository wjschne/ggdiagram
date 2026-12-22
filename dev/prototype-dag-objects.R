# Prototype: ob_graph() from dagitty and ggdag objects (2026-12-22).
# Run with devtools::load_all(). Not part of the package.
#
# dag_tables()  the `edges` and `nodes` tables of ob_graph(), from a DAG
# graph_dag()   the diagram; in the package, ob_graph() itself would take
#               the DAG in place of `edges`

# Tables ----

dag_tables <- function(dag) {
  tidy <- inherits(dag, "tidy_dagitty")
  if (!tidy && !inherits(dag, "dagitty")) {
    cli::cli_abort("{.arg dag} must be a dagitty or ggdag object, not {.obj_type_friendly {dag}}.")
  }
  data <- if (tidy) as.data.frame(dag$data)
  graph <- if (tidy) dag$dag else dag

  if (tidy) {
    # one row for each arrow, and one for each node with none leaving it;
    # ggdag repeats them for each adjustment set or path
    e <- unique(data[!is.na(data$to), c("name", "to", "direction")])
    names(e) <- c("from", "to", "mark")
  } else {
    e <- dagitty::edges(graph)
    e <- if (nrow(e) == 0) {
      data.frame(from = character(0), to = character(0), mark = character(0))
    } else {
      data.frame(from = e$v, to = e$w, mark = e$e)
    }
  }
  e[] <- lapply(e, as.character)
  turned <- e$mark %in% "<-"
  e[turned, c("from", "to")] <- e[turned, c("to", "from")]
  e$mark[turned] <- "->"
  other <- setdiff(e$mark, c("->", "<->"))
  if (length(other) > 0) {
    cli::cli_abort("Only arrows such as {.val ->} and {.val <->} can be drawn, but the graph has {.val {other}}.")
  }
  edges <- data.frame(from = e$from, to = e$to, heads = ifelse(e$mark == "<->", 2, 1))

  id <- if (tidy) unique(c(data$name, e$to)) else names(graph)
  if (length(id) == 0) {
    cli::cli_abort("The graph has no nodes.")
  }
  first <- if (tidy) data[match(id, data$name), ]
  label <- if (!is.null(first$label)) as.character(first$label) else {
    unname(attr(graph, "labels")[id])
  }
  has <- \(f) id %in% f(graph)
  role <- rep(NA_character_, length(id))
  role[has(dagitty::adjustedNodes)] <- "adjusted"
  # from ggdag's control_for() or dag_adjustment_sets()
  if (!is.null(first$adjusted)) role[first$adjusted %in% "adjusted"] <- "adjusted"
  role[has(dagitty::outcomes)] <- "outcome"
  role[has(dagitty::exposures)] <- "exposure"
  xy <- if (tidy) {
    list(x = first$x, y = first$y)
  } else {
    # dagitty measures y downward, as on a screen
    xy <- dagitty::coordinates(graph)
    list(x = unname(xy$x[id]), y = -unname(xy$y[id]))
  }
  nodes <- data.frame(
    id = id,
    label = if (is.null(label)) NA_character_ else label,
    type = role,
    linetype = ifelse(has(dagitty::latents), "dashed", NA),
    x = as.numeric(xy$x),
    y = as.numeric(xy$y)
  )
  list(edges = edges, nodes = nodes)
}

# Diagram ----

# How much to stretch positions so that no two nodes come nearer than `sep`:
# for each pair, enough to clear them side by side or one above the other
dag_scale <- function(x, y, width, height, sep) {
  if (length(x) < 2) return(1)
  k <- utils::combn(length(x), 2)
  a <- k[1, ]
  b <- k[2, ]
  gap <- \(p, size) ((size[a] + size[b]) / 2 + sep) / abs(p[a] - p[b])
  need <- pmin(gap(x, width), gap(y, height))
  if (any(is.infinite(need))) {
    cli::cli_abort("Two nodes have the same position.")
  }
  max(need)
}

dag_node <- list(
  other = redefault(ob_ellipse, a = 1.4, b = 0.6),
  exposure = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = "#DEEFEC"),
  outcome = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = "#FFF2E8"),
  adjusted = redefault(ob_rectangle, width = 2.8, height = 1.2)
)

graph_dag <- function(
  dag,
  nodes = NULL,
  positions = c("auto", "dag"),
  node = dag_node,
  node_sep = 0.75,
  ...
) {
  positions <- match.arg(positions)
  tab <- dag_tables(dag)
  n <- tab$nodes
  # a role with no function of its own looks like the others
  if (is.function(node)) node <- list(node)
  n$type[!(n$type %in% names(node))] <- NA
  xy <- n[c("x", "y")]
  n$x <- n$y <- NULL
  # the user's table wins, column by column
  if (!is.null(nodes)) {
    unknown <- setdiff(nodes$id, n$id)
    if (length(unknown) > 0) {
      cli::cli_abort("The graph has no nodes named {.val {unknown}}.")
    }
    k <- match(n$id, nodes$id)
    for (nm in setdiff(names(nodes), "id")) {
      new <- nodes[[nm]][k]
      n[[nm]] <- if (is.null(n[[nm]])) new else dplyr::coalesce(new, n[[nm]])
    }
  }
  if (positions == "dag") {
    if (anyNA(xy)) {
      cli::cli_abort("The graph has no position for {.val {n$id[is.na(xy$x) | is.na(xy$y)]}}.")
    }
    # measured without positions first
    size <- ob_graph(data.frame(from = n$id, to = NA), n, node = node, ...)@layout
    size <- size[match(n$id, size$id), ]
    s <- dag_scale(xy$x, xy$y, size$width, size$height, node_sep)
    own <- if (is.null(n$x)) rep(FALSE, nrow(n)) else !is.na(n$x)
    x <- (xy$x - mean(range(xy$x))) * s
    y <- (xy$y - mean(range(xy$y))) * s
    n$x <- if (is.null(n$x)) x else ifelse(own, n$x, x)
    n$y <- if (is.null(n$y)) y else ifelse(own, n$y, y)
  }
  ob_graph(tab$edges, n, node = node, node_sep = node_sep, ...)
}
