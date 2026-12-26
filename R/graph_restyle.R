# restyle and omit ----

#' The parts of an ob_graph() chosen by `id` in restyle() and omit()
#' @param labels can labels be chosen?
#' @returns a list of names: `nodes`, `edges`, `node_labels`, `edge_labels`
#' @keywords internal
#' @noRd
graph_select <- function(x, quo, labels = TRUE, call = rlang::caller_env()) {
  if (rlang::quo_is_missing(quo)) {
    cli::cli_abort("{.arg id} must choose the parts to change.", call = call)
  }
  nodes <- x@layout$id
  edges <- names(x@recipes)
  ends <- function(end) {
    function(v) {
      if (S7::S7_inherits(v, has_style)) {
        v <- v@id
      }
      bad <- setdiff(v, nodes)
      if (length(bad) > 0) {
        cli::cli_abort(
          c(
            "There are no nodes named {.val {bad}} in the diagram.",
            i = "Its nodes are {.val {nodes}}."
          ),
          class = "ggdiagram_selector_error",
          call = call
        )
      }
      # two-headed arrows point to both nodes, and start at neither
      edges[vapply(x@recipes, \(r) {
        if (r$heads == 2) {
          end == "to" && any(c(r$from, r$to) %in% v)
        } else {
          r[[end]] %in% v
        }
      }, logical(1))]
    }
  }
  mask <- list(
    all_of = identity,
    paths_from = ends("from"),
    paths_to = ends("to")
  )
  value <- tryCatch(rlang::eval_tidy(quo, data = mask), error = identity)
  if (inherits(value, "ggdiagram_selector_error")) {
    rlang::cnd_signal(value)
  }
  if (!is.character(value)) {
    value <- tryCatch(
      names(tidyselect::eval_select(
        quo,
        rlang::set_names(as.list(edges), edges),
        allow_rename = FALSE
      )),
      error = function(e) {
        cli::cli_abort(
          c(
            "{.arg id} could not choose parts of the diagram.",
            i = "Give the names of nodes, {.field id}s of arrows such as {.val {edges[1]}}, or keywords such as {.val edges}, as strings."
          ),
          parent = e,
          call = call
        )
      }
    )
  }
  keywords <- list(nodes = nodes, edges = edges)
  label_keywords <- list("node labels" = nodes, "edge labels" = edges)
  out <- list(
    nodes = character(0),
    edges = character(0),
    node_labels = character(0),
    edge_labels = character(0)
  )
  bad <- character(0)
  for (v in value) {
    one <- sub(paste0(one_label_mark, "$"), "", v)
    part <- if (v %in% names(keywords)) {
      v
    } else if (labels && v %in% names(label_keywords)) {
      sub(" ", "_", v)
    } else if (v %in% nodes) {
      "nodes"
    } else if (v %in% edges) {
      "edges"
    } else if (labels && one != v && one %in% nodes) {
      "node_labels"
    } else if (labels && one != v && one %in% edges) {
      "edge_labels"
    } else {
      bad <- c(bad, v)
      next
    }
    out[[part]] <- unique(c(
      out[[part]],
      keywords[[v]] %||% label_keywords[[v]] %||% (if (endsWith(part, "labels")) one else v)
    ))
  }
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "The diagram has no parts named {.val {bad}}.",
        i = "Its nodes are {.val {nodes}}.",
        i = if (length(edges) > 0) "Its arrows have {.field id}s such as {.val {edges[1]}}.",
        i = "Keywords are {.val {c(names(keywords), if (labels) names(label_keywords))}}."
      ),
      call = call
    )
  }
  if (sum(lengths(out)) == 0) {
    cli::cli_abort("{.arg id} chose no parts of the diagram.", call = call)
  }
  out
}

#' restyle() for an ob_graph()
#' @keywords internal
#' @noRd
graph_restyle <- function(x, quo, settings, call = rlang::caller_env()) {
  chosen <- graph_select(x, quo, call = call)
  n <- sum(lengths(chosen))
  x <- graph_note_by_hand(x, c(chosen$edges, chosen$edge_labels))
  if (is_label_text(settings$label)) {
    of_nodes <- c(chosen$nodes, chosen$node_labels)
    text <- c(
      stats::setNames(vapply(of_nodes, \(v) {
        lb <- x@nodes[v]@label
        if (S7::S7_inherits(lb, ob_label)) lb@label[1] else ""
      }, character(1)), of_nodes),
      vapply(x@recipes[c(chosen$edges, chosen$edge_labels)], \(r) {
        lb <- r$settings$label
        if (S7::S7_inherits(lb, ob_label)) lb@label[1] else as.character(r$label)
      }, character(1))
    )
    # in the order in which settings are given to the parts
    order <- c(chosen$nodes, chosen$edges, chosen$node_labels, chosen$edge_labels)
    settings$label <- unname(new_label_text(unname(text[order]), settings$label, call = call))
  }
  each <- each_has_own(settings, n)
  at <- 0
  # the settings of the next part chosen: its own value of each setting with
  # one for each part
  next_settings <- function() {
    at <<- at + 1
    settings[each] <- lapply(settings[each], \(v) v[[at]])
    settings
  }

  moving <- intersect(names(settings), c("center", "x", "y", "id"))
  if (length(moving) > 0 && length(chosen$nodes) > 0) {
    cli::cli_abort(
      "{.arg {moving}} of nodes cannot be set with {.fn restyle}. Move nodes with {.fn place} or {.fn nudge}.",
      call = call
    )
  }
  nodes <- x@nodes
  for (v in chosen$nodes) {
    nodes[v] <- graph_set_props(nodes[v], next_settings(), v, call)
  }
  edges <- chosen$edges
  for (e in edges) {
    s <- next_settings()
    if ("label" %in% names(s) && !S7::S7_inherits(s$label, ob_label)) {
      x@recipes[[e]] <- graph_set_text(
        x@recipes[[e]],
        if (length(s$label) == 0) NA_character_ else s$label
      )
      s$label <- NULL
    }
    # the second head of an arrow looks like the first
    replaced <- s
    if ("arrow_head" %in% names(s)) {
      replaced["arrow_fins"] <- s["arrow_head"]
    }
    if ("length_head" %in% names(s)) {
      replaced["length_fins"] <- s["length_head"]
    }
    x@recipes[[e]] <- drop_by_hand(x@recipes[[e]], replaced)
    x@recipes[[e]]$settings[names(s)] <- s
  }
  for (v in chosen$node_labels) {
    s <- next_settings()
    o <- nodes[v]
    if (length(s$label) == 0) {
      s$label <- NULL
    }
    o@label <- set_label_props(o@label, s, call)
    nodes[v] <- o
  }
  for (e in chosen$edge_labels) {
    s <- next_settings()
    if ("label" %in% names(s)) {
      if (length(s$label) > 0) {
        x@recipes[[e]] <- graph_set_text(x@recipes[[e]], s$label)
      }
      s$label <- NULL
    }
    x@recipes[[e]] <- drop_by_hand(x@recipes[[e]], s, "label")
    x@recipes[[e]]$label_settings[names(s)] <- s
  }
  if (length(c(chosen$nodes, chosen$node_labels)) > 0) {
    x@nodes <- nodes
  }
  redo <- c(edges, chosen$edge_labels)
  if (length(redo) > 0) {
    x <- graph_redraw(x, edges = redo, call = call)
  }
  x
}

#' Set properties of one node, as `@` would
#' @keywords internal
#' @noRd
graph_set_props <- function(o, settings, id, call) {
  bad <- setdiff(names(settings), S7::prop_names(o))
  if (length(bad) > 0) {
    cli::cli_abort(
      "{.arg {bad}} cannot be set on node {.val {id}}, {.obj_type_friendly {o}}.",
      call = call
    )
  }
  if ("label" %in% names(settings) && !S7::S7_inherits(settings$label, ob_label)) {
    # text replaces the text of the label, keeping its style
    if (!is.na(settings$label)) {
      o@label@label <- as.character(settings$label)
    }
    settings$label <- NULL
  }
  set_label_props(o, settings, call)
}

#' omit() for an ob_graph()
#' @keywords internal
#' @noRd
graph_omit <- function(x, quo, call = rlang::caller_env()) {
  chosen <- graph_select(x, quo, call = call)
  if (length(chosen$node_labels) > 0) {
    cli::cli_abort(
      c(
        "{.arg id} chose labels of nodes, {.val {chosen$node_labels}}, but only labels of arrows can be removed.",
        i = "Change the labels of nodes with {.fn restyle}."
      ),
      call = call
    )
  }
  # labels of arrows: the arrows stay
  labeled <- chosen$edge_labels
  x <- graph_note_by_hand(x, labeled)
  x@recipes[labeled] <- lapply(x@recipes[labeled], graph_set_text, text = NA_character_)
  keep <- !(x@layout$id %in% chosen$nodes)
  if (!any(keep)) {
    cli::cli_abort("A diagram must keep at least one node.", call = call)
  }
  gone <- vapply(
    x@recipes,
    \(r) r$from %in% chosen$nodes || r$to %in% chosen$nodes,
    logical(1)
  )
  x@recipes <- x@recipes[!gone & !(names(x@recipes) %in% chosen$edges)]
  if (!all(keep)) {
    lay <- x@layout
    nodes <- x@nodes[lay$id[keep]]
    # with no layout, the nodes are set without comparing them
    x@layout <- lay[0, ]
    x@nodes <- nodes
    x@layout <- lay[keep, ]
  }
  graph_redraw(x, edges = intersect(labeled, names(x@recipes)), call = call)
}
