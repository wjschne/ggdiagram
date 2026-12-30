# Building the nodes and arrows ----

#' Names of arrows, such as "a -> b" or "a <-> b"
#' @keywords internal
#' @noRd
graph_edge_ids <- function(edges) {
  paste(edges$from, ifelse(edges$heads == 2, "<->", "->"), edges$to)
}

#' Check the tables given to ob_graph()
#' @returns a list: `edges`, with `from`, `to`, and `label` as text, and
#'   `heads`, 1 or 2; and
#'   `nodes`, with a row for each node, and `label`, `type`, `x`, and `y`
#' @keywords internal
#' @noRd
graph_tables <- function(edges, nodes, call = rlang::caller_env()) {
  if (!is.data.frame(edges) || !all(c("from", "to") %in% names(edges))) {
    cli::cli_abort(
      c(
        "{.arg edges} must be a data frame with columns {.field from} and {.field to}, or a graph from dagitty or ggdag.",
        i = if (is.data.frame(edges)) {
          "Its columns are {.field {names(edges)}}."
        } else {
          "It is {.obj_type_friendly {edges}}."
        }
      ),
      call = call
    )
  }
  if (!is.null(nodes) && !(is.data.frame(nodes) && "id" %in% names(nodes))) {
    cli::cli_abort(
      "{.arg nodes} must be a data frame with a column {.field id}, the names of the nodes.",
      call = call
    )
  }
  edges <- as.data.frame(edges)
  edges$from <- as.character(edges$from)
  edges$to <- as.character(edges$to)
  edges$label <- as.character(edges$label %||% rep(NA_character_, nrow(edges)))
  heads <- edges$heads %||% rep(1, nrow(edges))
  heads[is.na(heads)] <- 1
  if (!all(heads %in% 1:2)) {
    cli::cli_abort(
      "Column {.field heads} of {.arg edges} must be 1 or 2, not {.val {unique(heads[!(heads %in% 1:2)])}}.",
      call = call
    )
  }
  edges$heads <- as.integer(heads)
  if (anyNA(edges$from)) {
    cli::cli_abort("Column {.field from} of {.arg edges} has missing names.", call = call)
  }
  in_edges <- as.vector(rbind(edges$from, edges$to))
  ids <- unique(c(in_edges[!is.na(in_edges)], as.character(nodes$id)))
  if (length(ids) == 0) {
    cli::cli_abort("{.arg edges} and {.arg nodes} name no nodes.", call = call)
  }
  edges <- edges[!is.na(edges$to), , drop = FALSE]
  # a two-headed arrow is the same whichever node comes first
  turned <- edges$heads == 2 & edges$from > edges$to
  twice <- duplicated(data.frame(
    from = ifelse(turned, edges$to, edges$from),
    to = ifelse(turned, edges$from, edges$to),
    heads = edges$heads
  ))
  if (any(twice)) {
    cli::cli_abort(
      "Each arrow can be listed once, but {.val {unique(graph_edge_ids(edges)[twice])}} {?is/are} in {.arg edges} more than once.",
      call = call
    )
  }
  if (anyNA(nodes$id) || anyDuplicated(nodes$id)) {
    cli::cli_abort(
      "Column {.field id} of {.arg nodes} must name each node once.",
      call = call
    )
  }
  k <- match(ids, as.character(nodes$id))
  full <- if (is.null(nodes)) {
    tibble::tibble(id = ids)
  } else {
    d <- tibble::as_tibble(nodes)[k, ]
    d$id <- ids
    d
  }
  # `$` on a tibble without the column would warn
  column <- \(nm, none) if (nm %in% names(full)) full[[nm]] else rep(none, length(ids))
  full$label <- dplyr::coalesce(as.character(column("label", NA)), ids)
  full$type <- as.character(column("type", NA))
  full$x <- as.numeric(column("x", NA))
  full$y <- as.numeric(column("y", NA))
  if (any(is.na(full$x) != is.na(full$y))) {
    cli::cli_abort(
      "Nodes with a position of their own need both {.field x} and {.field y}: {.val {ids[is.na(full$x) != is.na(full$y)]}}.",
      call = call
    )
  }
  list(edges = edges, nodes = full)
}

#' Make the nodes of an ob_graph()
#'
#' Nodes made by the same function, and with the same columns set, are made
#' together.
#' @param nodes from `graph_tables()`
#' @param node a list of functions
#' @param x,y positions
#' @returns one object, or an `ob_shape_list` of single shapes, in order
#' @keywords internal
#' @noRd
graph_make_nodes <- function(nodes, node, node_label, x = 0, y = 0, call = rlang::caller_env()) {
  n <- nrow(nodes)
  x <- rep_len(x, n)
  y <- rep_len(y, n)
  maker <- ifelse(is.na(nodes$type), 1L, match(nodes$type, names(node)))
  if (anyNA(maker)) {
    cli::cli_abort(
      c(
        "Column {.field type} of {.arg nodes} must have names of functions in {.arg node}, not {.val {unique(nodes$type[is.na(maker)])}}.",
        i = if (is.null(names(node))) {
          "Give {.arg node} a named list of functions."
        } else {
          "{.arg node} has {.val {names(node)}}."
        }
      ),
      call = call
    )
  }
  settings <- nodes[setdiff(names(nodes), c("id", "label", "type", "x", "y"))]
  unset <- vapply(settings, \(v) {
    if (is.list(v)) lengths(v) == 0 else is.na(v)
  }, logical(n))
  unset <- matrix(unset, nrow = n)
  key <- paste(maker, apply(unset, 1, paste, collapse = " "))
  made <- vector("list", n)
  for (k in split(seq_len(n), key)) {
    args <- list(
      center = ob_point(x[k], y[k]),
      label = node_label(nodes$label[k]),
      id = nodes$id[k]
    )
    args <- c(args, lapply(settings[!unset[k[1], ]], \(v) v[k]))
    objects <- tryCatch(
      {
        o <- rlang::exec(node[[maker[k[1]]]], !!!args)
        stopifnot(S7::S7_inherits(o, centerpoint), !S7::S7_inherits(o, ob_label))
        o
      },
      error = function(e) {
        cli::cli_abort(
          c(
            "{.arg node} could not make the {cli::qty(length(k))}node{?s} {.val {nodes$id[k]}}.",
            i = "It must be a function that makes shapes with a center and a size, such as {.fn ob_ellipse} or {.fn ob_rectangle}."
          ),
          parent = e,
          call = call
        )
      }
    )
    made[k] <- if (length(k) == 1) list(objects) else unbind(objects)
  }
  shape_list_simplify(made)
}

#' A copy of a node without its style, so that arrows do not take on the
#' colors of the nodes they join
#' @keywords internal
#' @noRd
graph_bare <- function(o) {
  style <- ob_style()
  # `n` and `angle` are geometry in some shapes
  for (nm in setdiff(intersect(style_prop_names, S7::prop_names(o)), c("n", "angle"))) {
    if (length(S7::prop(o, nm)) > 0) {
      S7::prop(o, nm) <- S7::prop(style, nm)
    }
  }
  o
}

#' Make the arrows of a diagram again
#'
#' Finds the way of every arrow, and makes those that are attached to `nodes`,
#' are named in `edges`, or now go another way. Changes made by hand with `@`
#' are kept.
#' @keywords internal
#' @noRd
graph_redraw <- function(
  x,
  nodes = character(0),
  edges = character(0),
  boxes = graph_boxes(x@nodes),
  call = rlang::caller_env()
) {
  if (length(x@recipes) == 0) {
    x@edges <- NULL
    return(x)
  }
  from <- vapply(x@recipes, \(r) r$from, character(1))
  to <- vapply(x@recipes, \(r) r$to, character(1))
  s <- x@settings
  routes <- graph_routes(
    boxes,
    unname(from),
    unname(to),
    vapply(x@recipes, \(r) r$back, logical(1)),
    route = s$route,
    direction = s$direction,
    margin = s$margin,
    both = vapply(x@recipes, \(r) r$heads == 2, logical(1)),
    where = lapply(unname(x@recipes), graph_loop_where, call = call),
    label = vapply(x@recipes, \(r) as.character(r$label), character(1), USE.NAMES = FALSE),
    trunk = s$trunk,
    shares = vapply(x@recipes, \(r) {
      isTRUE(r$next_layer) && !any(graph_way_settings %in% names(r$settings))
    }, logical(1), USE.NAMES = FALSE)
  )
  ways <- attr(routes, "ways")
  # the ways of arrows with settings of their own
  for (e in seq_along(x@recipes)) {
    set <- x@recipes[[e]]$settings
    if (from[e] != to[e] && any(graph_way_settings %in% names(set))) {
      bend <- if (identical(intersect(graph_way_settings, names(set)), "arc_bend")) {
        set$arc_bend
      }
      ways[e] <- list(if (is.numeric(bend) && length(bend) == 1) {
        graph_arc(graph_center(boxes, from[e]), graph_center(boxes, to[e]), bend)
      })
    }
  }
  positions <- graph_label_positions(
    boxes,
    unname(from),
    unname(to),
    ways,
    vapply(x@recipes, \(r) as.character(r$label), character(1)),
    vapply(names(x@recipes), \(e) {
      # a label placed by hand stays
      r <- x@recipes[[e]]
      p <- r$label_settings$position %||% graph_leg_middle(routes[[match(e, names(x@recipes))]])
      if (is.numeric(p) && length(p) == 1) p else NA_real_
    }, numeric(1)),
    legs = lapply(unname(routes), \(r) r$trunk$leg)
  )
  shifted <- vapply(x@recipes, \(r) r$position %||% 0.5, numeric(1)) != positions
  rerouted <- shifted | !mapply(
    \(r, now) identical(r$route, now),
    x@recipes,
    routes
  )
  redo <- names(x@recipes)[
    rerouted | from %in% nodes | to %in% nodes | names(x@recipes) %in% edges
  ]
  old <- part_objects(x@edges)
  names(old) <- vapply(old, \(o) o@id, character(1))
  bare <- lapply(
    stats::setNames(nm = unique(c(from[redo], to[redo]))),
    \(v) graph_bare(x@nodes[v])
  )
  for (e in redo) {
    x@recipes[[e]]$route <- routes[[match(e, names(x@recipes))]]
    x@recipes[[e]]$position <- unname(positions[match(e, names(x@recipes))])
    r <- x@recipes[[e]]
    if (!is.null(old[[e]])) {
      r <- note_by_hand(r, old[[e]], graph_set_text)
    }
    made <- graph_make_edge(r, e, bare[[r$from]], bare[[r$to]], s$edge, call, square = s$route == "elbow")
    made <- set_by_hand(made, r, call)
    r$look <- connector_look(made)
    x@recipes[[e]] <- r
    old[[e]] <- made
  }
  x@edges <- bind_or_null(unname(old[names(x@recipes)]))
  x
}

#' Set the text of the label of an arrow in its recipe
#' @param text the text, or `NA` for no label
#' @keywords internal
#' @noRd
graph_set_text <- function(r, text) {
  if (!is.na(text) && S7::S7_inherits(r$settings$label, ob_label)) {
    r$settings$label@label <- text
    return(r)
  }
  r$settings$label <- NULL
  r$label <- text
  r
}

#' Note in the recipes what was changed by hand (with `@`) in arrows
#' @keywords internal
#' @noRd
graph_note_by_hand <- function(x, ids) {
  for (o in named_objects(x@edges, intersect(ids, names(x@recipes)))) {
    x@recipes[[o@id]] <- note_by_hand(x@recipes[[o@id]], o, graph_set_text)
  }
  x
}

#' The direction set for an arrow from a node to itself, in degrees
#' @returns a number, or `NULL` for none
#' @keywords internal
#' @noRd
graph_loop_where <- function(r, call = rlang::caller_env()) {
  where <- r$settings$where
  if (r$from != r$to || is.null(where)) {
    return(NULL)
  }
  a <- tryCatch(degree(where)@degree, error = \(e) NA)
  if (length(a) != 1 || !is.finite(a)) {
    cli::cli_abort(
      "{.arg where} of {.val {r$from}} must be one direction, such as {.val above} or an angle in degrees.",
      call = call
    )
  }
  a
}

#' Make an arrow from a node to itself
#' @param node the node, without style
#' @param args arguments for `edge`
#' @param square does it have square corners?
#' @returns an `ob_arc`, or an `ob_path` if it has square corners
#' @keywords internal
#' @noRd
graph_make_loop <- function(r, id, node, args, edge, square) {
  # measuring needs the name, which the copy without style lacks
  node@id <- r$from
  box <- graph_boxes(node)
  # an ordinary arrow of the same kind, for its look
  args <- args[setdiff(
    names(args),
    c("where", graph_way_settings)
  )]
  label <- args$label
  args$label <- character(0)
  if (square) {
    args$route <- "hv"
  }
  plain <- rlang::exec(
    edge,
    from = node,
    to = nudge(node, x = 3 * box$width, y = 3 * box$height),
    !!!args
  )

  depth <- graph_loop_depth(box$width, box$height)
  loop <- r$route$loop
  legs <- graph_loop_legs(c(box$box_x, box$box_y), depth, loop)
  far <- box$width + box$height
  edge_point <- \(p) {
    q <- p + far * legs$out
    e <- route_exit(node, ob_point(c(p[1], q[1]), c(p[2], q[2])))
    c(e@x, e@y)
  }
  a <- edge_point(legs$start)
  b <- edge_point(legs$end)
  if (square) {
    corners <- graph_loop_corners(box, loop, depth, a, b)
    out <- legs$out
    top <- (corners[2, ] + corners[3, ]) / 2
  } else {
    o <- graph_loop_circle(a, b, graph_loop_reach("direct") * depth)
    out <- o$out
    top <- o$top
  }

  # beyond the loop, which is too small for a label to sit on
  if (is.character(label) && length(label) > 0) {
    label <- edge_label(label, outward = atan2(out[2], out[1]) * 180 / pi)
  }
  if (S7::S7_inherits(label, ob_label)) {
    label@center <- ob_point(top[1], top[2])
    # over the middle of the loop, also when only one end has a head
    label@position[is.na(label@position)] <- 0.5
  }
  if (!square) {
    return(ob_arc(
      center = ob_point(o$center[1], o$center[2]),
      radius = o$radius,
      start = o$start,
      end = o$end,
      label = label,
      style = plain@style,
      id = id
    ))
  }
  ob_path(
    graph_round_corners(ob_point(corners[, 1], corners[, 2]), args, edge),
    label = label,
    label_sloped = FALSE,
    style = plain@style,
    id = id
  )
}

#' Round the corners of a path by the `vertex_radius` of an arrow
#' @keywords internal
#' @noRd
graph_round_corners <- function(p, args, edge) {
  radius <- graph_corner_radius(args, edge)
  if (length(radius) > 0) {
    p <- round_route_corners(list(p), radius)[[1]]
  }
  p
}

#' The `vertex_radius` of an arrow, or `numeric(0)`
#' @keywords internal
#' @noRd
graph_corner_radius <- function(args, edge) {
  radius <- args$vertex_radius %||% tryCatch(
    eval(formals(edge)$vertex_radius, envir = environment(edge)),
    error = \(e) numeric(0)
  )
  if (is.numeric(radius) && length(radius) == 1) radius else numeric(0)
}

#' Where along its own leg the label of an arrow in a trunk goes
#'
#' An arrowhead takes some of a branch, so the middle of the rest is before
#' its middle, as in connect_trunk().
#' @param route from graph_routes()
#' @returns a number, or `NA` for an arrow in no trunk
#' @keywords internal
#' @noRd
graph_leg_middle <- function(route) {
  if (is.null(route$trunk)) {
    NA_real_
  } else if (route$trunk$branch) {
    0.4
  } else {
    0.5
  }
}

#' Settings that give an arrow a way of its own
#' @keywords internal
#' @noRd
graph_way_settings <- c("from", "to", "arc_bend", "route", "from_offset", "to_offset")

#' Make one arrow of a diagram
#' @param r its recipe
#' @param from,to the nodes it joins, without style
#' @param edge the function that makes arrows
#' @param square does an arrow from a node to itself have square corners?
#' @keywords internal
#' @noRd
graph_make_edge <- function(r, id, from, to, edge, call = rlang::caller_env(), square = FALSE) {
  label <- if (is.na(r$label)) character(0) else edge_label(r$label)
  if (S7::S7_inherits(label, ob_label)) {
    if (r$position != 0.5) {
      label@position <- r$position
    }
    label <- set_label_props(label, r$label_settings, call)
  }
  args <- list(from = from, to = to, label = label, id = id)
  args[names(r$settings)] <- r$settings
  if (r$from == r$to) {
    # text is placed with the loop; a label given as an object is kept
    if (is.null(r$settings$label)) {
      args$label <- if (is.na(r$label)) character(0) else r$label
    }
    return(finish_graph_edge(
      graph_make_loop(r, id, from, args, edge, square),
      r,
      call
    ))
  }
  for (end in intersect(c("from", "to"), names(r$settings))) {
    a <- r$settings[[end]]
    if (is.character(a) || is.numeric(a) || S7::S7_inherits(a, ob_angle)) {
      args[[end]] <- node_anchor(if (end == "from") from else to, a, end, call)
    }
  }
  # a way of its own, given with restyle() or a column of `edges`, wins
  own <- any(graph_way_settings %in% names(r$settings))
  if (own) {
    return(finish_graph_edge(rlang::exec(edge, !!!args), r, call))
  }
  if (!is.null(r$route$trunk)) {
    return(graph_make_trunk(r, id, from, to, args, edge, call))
  }
  corners <- r$route$corners
  if (is.null(corners)) {
    args[names(r$route)] <- r$route
    return(finish_graph_edge(rlang::exec(edge, !!!args), r, call))
  }
  # around the outside: a path with the look of an ordinary arrow
  args$route <- "hv"
  plain <- rlang::exec(edge, !!!args)
  p <- ob_point(corners[, 1], corners[, 2])
  n <- nrow(corners)
  ends <- bind(c(route_exit(from, p), route_exit(to, p[rev(seq_len(n))])))
  p <- ob_point(
    c(ends@x[1], corners[-c(1, n), 1], ends@x[2]),
    c(ends@y[1], corners[-c(1, n), 2], ends@y[2])
  )
  ob_path(
    graph_round_corners(p, args, edge),
    label = label,
    label_sloped = FALSE,
    style = plain@style,
    id = id
  ) |>
    finish_graph_edge(r, call)
}

#' Give an arrow its second head, and set its label styles again, in case its
#' maker changed them
#' @keywords internal
#' @noRd
finish_graph_edge <- function(o, r, call) {
  if (r$heads == 2) {
    if (!("arrow_fins" %in% names(r$settings)) && length(o@arrow_fins) == 0) {
      o@arrow_fins <- o@arrow_head
    }
    if (!("length_fins" %in% names(r$settings)) && length(o@length_head) > 0) {
      o@length_fins <- o@length_head
    }
  }
  if (length(r$label_settings) > 0 && S7::S7_inherits(o@label, ob_label)) {
    o@label <- set_label_props(o@label, r$label_settings, call)
  }
  o
}
