# DAG objects ----

#' Is this a graph from dagitty or ggdag?
#' @keywords internal
#' @noRd
graph_is_dag <- function(x) {
  inherits(x, "dagitty") || inherits(x, "tidy_dagitty")
}

#' The tables of ob_graph() from a dagitty or ggdag object
#'
#' The role of a variable is its `type`, and latent variables have a dashed
#' outline, so that a latent variable can have a role as well.
#' @param dag a `dagitty` or `tidy_dagitty` object
#' @param nodes the user's table of nodes, whose values win
#' @param types names of the functions that make nodes; a role with no
#'   function of its own has no type
#' @returns a list: `edges`, `nodes`, and `positions`, a data frame with
#'   `id`, `x`, and `y`, with `y` measured upward
#' @keywords internal
#' @noRd
graph_from_dag <- function(dag, nodes, types, call = rlang::caller_env()) {
  rlang::check_installed("dagitty", "to read dagitty and ggdag objects.", call = call)
  tidy <- inherits(dag, "tidy_dagitty")
  data <- if (tidy) as.data.frame(dag$data)
  graph <- if (tidy) dag$dag else dag

  edges <- if (tidy) {
    # ggdag repeats the graph for each adjustment set or path
    e <- unique(data[!is.na(data$to), c("name", "to", "direction")])
    list(e$name, e$to, e$direction)
  } else {
    e <- dagitty::edges(graph)
    if (nrow(e) == 0) rep(list(character(0)), 3) else list(e$v, e$w, e$e)
  }
  edges <- lapply(edges, as.character)
  marks <- edges[[3]]
  other <- setdiff(marks, c("->", "<-", "<->"))
  if (length(other) > 0) {
    cli::cli_abort(
      c(
        "Every edge of the graph must have an arrowhead, as in {.val {'->'}} and {.val {'<->'}}.",
        i = "This graph has edges such as {.val {other}}."
      ),
      call = call
    )
  }
  turned <- marks == "<-"
  edges <- data.frame(
    from = ifelse(turned, edges[[2]], edges[[1]]),
    to = ifelse(turned, edges[[1]], edges[[2]]),
    heads = ifelse(marks == "<->", 2, 1)
  )

  id <- if (tidy) unique(c(data$name, edges$to)) else names(graph)
  if (length(id) == 0) {
    cli::cli_abort("The graph has no nodes.", call = call)
  }
  data <- data[match(id, data$name), ]
  label <- data[["label"]]
  if (is.null(label)) {
    label <- attr(graph, "labels")[id]
  }
  if (is.null(label)) {
    label <- rep(NA, length(id))
  }
  type <- rep(NA_character_, length(id))
  # ggdag marks the variables it is told to control for, or finds to be an
  # adjustment set, in the column `adjusted`
  controlled <- data$name[data[["adjusted"]] %in% "adjusted"]
  type[id %in% c(dagitty::adjustedNodes(graph), controlled)] <- "adjusted"
  type[id %in% dagitty::outcomes(graph)] <- "outcome"
  type[id %in% dagitty::exposures(graph)] <- "exposure"
  type[!(type %in% types)] <- NA
  full <- data.frame(
    id = id,
    label = unname(as.character(label)),
    type = type,
    linetype = ifelse(id %in% dagitty::latents(graph), "dashed", NA_character_)
  )

  positions <- if (tidy) {
    data.frame(id = id, x = data$x, y = data$y)
  } else {
    # dagitty measures y downward, as on a screen
    xy <- dagitty::coordinates(graph)
    data.frame(id = id, x = unname(xy$x[id]), y = -unname(xy$y[id]))
  }

  # tables that are wrong are left for `graph_tables()` to describe
  if (is.data.frame(nodes) && "id" %in% names(nodes) &&
        !anyNA(nodes$id) && !anyDuplicated(nodes$id)) {
    unknown <- setdiff(as.character(nodes$id), id)
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "The graph has no {cli::qty(length(unknown))}node{?s} named {.val {unknown}}, listed in {.arg nodes}.",
          i = "Its nodes are {.val {id}}."
        ),
        call = call
      )
    }
    k <- match(id, as.character(nodes$id))
    for (nm in setdiff(names(nodes), "id")) {
      v <- nodes[[nm]][k]
      if (nm %in% names(full)) {
        v <- as.character(v)
        v <- ifelse(is.na(v), full[[nm]], v)
      }
      full[[nm]] <- v
    }
    nodes <- full
  } else if (is.null(nodes)) {
    nodes <- full
  }
  list(edges = edges, nodes = nodes, positions = positions)
}

#' Stretch positions until no two nodes are nearer than `sep`
#'
#' Both directions are stretched alike, so that the diagram keeps its shape.
#' Each pair of nodes must clear one another side by side or one above the
#' other.
#' @param positions data frame with `id`, `x`, and `y`
#' @param sizes data frame with `id`, `width`, and `height`
#' @returns `positions`, centered on the origin, in the order of `sizes`
#' @keywords internal
#' @noRd
graph_stretch <- function(positions, sizes, sep, call = rlang::caller_env()) {
  p <- positions[match(sizes$id, positions$id), ]
  none <- is.na(p$x) | is.na(p$y)
  if (any(none)) {
    cli::cli_abort(
      c(
        "The graph has no position for {.val {p$id[none]}}.",
        i = 'Use {.code positions = "auto"} to place the nodes automatically.'
      ),
      call = call
    )
  }
  if (nrow(p) > 1) {
    pairs <- utils::combn(nrow(p), 2)
    a <- pairs[1, ]
    b <- pairs[2, ]
    need <- \(u, size) ((size[a] + size[b]) / 2 + sep) / abs(u[a] - u[b])
    stretch <- pmin(need(p$x, sizes$width), need(p$y, sizes$height))
    same <- which(is.infinite(stretch))
    if (length(same) > 0) {
      cli::cli_abort(
        "{.val {p$id[a[same[1]]]}} and {.val {p$id[b[same[1]]]}} have the same position in the graph.",
        call = call
      )
    }
    p$x <- p$x * max(stretch)
    p$y <- p$y * max(stretch)
  }
  p$x <- p$x - mean(range(p$x))
  p$y <- p$y - mean(range(p$y))
  p
}
