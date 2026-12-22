# Diagrams from edge lists ----
#
# `graph_layout()` places the nodes, `graph_routes()` finds a way for each
# arrow that misses the nodes, and `ob_graph()` builds the objects from them.
# The arrows are kept as recipes, as in `ob_path_diagram()`, so that they can
# be made again when a node moves.

# Layout ----

#' Which arrows to turn around so that no loops are left
#'
#' Found depth first, starting from the nodes no arrow points to.
#' @param ids names of the nodes
#' @param edges data frame with `from` and `to`
#' @returns a logical vector, one for each arrow
#' @keywords internal
#' @noRd
graph_loops <- function(ids, edges) {
  # 0 = not seen, 1 = on the way here, 2 = done
  state <- stats::setNames(rep(0L, length(ids)), ids)
  out <- split(seq_len(nrow(edges)), factor(edges$from, levels = ids))
  back <- rep(FALSE, nrow(edges))
  visit <- function(v) {
    state[[v]] <<- 1L
    for (e in out[[v]]) {
      w <- edges$to[e]
      if (state[[w]] == 1L) {
        back[e] <<- TRUE
      } else if (state[[w]] == 0L) {
        visit(w)
      }
    }
    state[[v]] <<- 2L
  }
  for (v in c(setdiff(ids, edges$to), ids)) {
    if (state[[v]] == 0L) {
      visit(v)
    }
  }
  back
}

#' Number of crossings between neighboring layers
#' @param pos place of each node in its layer, named
#' @param rank layer of each node, named
#' @param links data frame with `from` and `to`, each one layer long
#' @keywords internal
#' @noRd
graph_crossings <- function(pos, rank, links) {
  sum(vapply(split(links, rank[links$from]), \(l) {
    a <- pos[l$from]
    b <- pos[l$to]
    sum(outer(a, a, `<`) & outer(b, b, `>`))
  }, numeric(1)))
}

#' Order each layer so that few links cross
#'
#' Sweeps down and up, putting each node at the mean place of its neighbors
#' in the layer before, and then swaps neighbors where that removes
#' crossings. Starts from the order given and from its reverse, and keeps the
#' best order seen.
#' @returns a list with the names in each layer, in order
#' @keywords internal
#' @noRd
graph_order <- function(all, rank, links, sweeps = 12) {
  by_node <- stats::setNames(all, all)
  near <- list(
    before = lapply(by_node, \(v) links$from[links$to == v]),
    after = lapply(by_node, \(v) links$to[links$from == v])
  )
  place_of <- \(ly) stats::setNames(
    unlist(lapply(ly, seq_along), use.names = FALSE),
    unlist(ly, use.names = FALSE)
  )[all]
  layers <- unname(split(all, rank[all]))
  best <- layers
  fewest <- Inf
  for (ly in list(layers, lapply(layers, rev))) {
    for (s in seq(0, sweeps)) {
      if (s > 0) {
        down <- s %% 2 == 1
        side <- if (down) "before" else "after"
        steps <- if (down) seq_along(ly)[-1] else rev(seq_along(ly))[-1]
        for (r in steps) {
          pos <- place_of(ly)
          want <- vapply(ly[[r]], \(v) {
            n <- near[[side]][[v]]
            if (length(n) == 0) as.numeric(pos[[v]]) else mean(pos[n])
          }, numeric(1))
          ly[[r]] <- ly[[r]][order(want)]
        }
        pos <- place_of(ly)
        for (r in seq_along(ly)) {
          for (i in seq_len(length(ly[[r]]) - 1)) {
            a <- ly[[r]][i]
            b <- ly[[r]][i + 1]
            # only the links of these two nodes change
            now <- swapped <- 0
            for (side in names(near)) {
              pa <- pos[near[[side]][[a]]]
              pb <- pos[near[[side]][[b]]]
              now <- now + sum(outer(pa, pb, `>`))
              swapped <- swapped + sum(outer(pa, pb, `<`))
            }
            if (swapped < now) {
              ly[[r]][c(i, i + 1)] <- c(b, a)
              pos[c(a, b)] <- pos[c(b, a)]
            }
          }
        }
      }
      crossings <- graph_crossings(place_of(ly), rank, links)
      if (crossings < fewest) {
        fewest <- crossings
        best <- ly
      }
      if (fewest == 0) {
        return(best)
      }
    }
  }
  best
}

#' Positions of the nodes of a directed graph, in layers
#'
#' Arrows that make a loop are turned around, each node goes one layer past
#' the last node that points to it, each layer is ordered so that few arrows
#' cross, and the nodes of each layer are lined up with the nodes they are
#' joined to. An arrow that skips layers holds a place in each layer it
#' passes, so that there is room for it. Arrows that run backward go around
#' the outside (or bend), so they hold no places.
#'
#' Two-headed arrows have no direction, so they put no node before another.
#' A node with no other arrows goes in the layer of a node it is joined to.
#' Arrows from a node to itself are left out, except that a node between two
#' others in its layer has room for its loop.
#' @param edges data frame with `from`, `to`, and `heads`
#' @param sizes data frame with `id`, `width`, and `height`
#' @param loop_reach how far loops reach, in units of `graph_loop_depth()`
#' @returns a data frame with `id`, `rank`, `order`, `x`, and `y`, with the
#'   attribute `back`: which arrows run backward
#' @keywords internal
#' @noRd
graph_layout <- function(edges, sizes, direction, node_sep, layer_sep, loop_reach = 1.25) {
  ids <- sizes$id
  rows <- direction %in% c("down", "up")
  along <- stats::setNames(if (rows) sizes$width else sizes$height, ids)
  across <- stats::setNames(if (rows) sizes$height else sizes$width, ids)

  # arrows from a node to itself put no node before another, but need room
  own <- edges$from == edges$to
  looped <- unique(edges$from[own])
  loop_room <- stats::setNames(numeric(length(ids)), ids)
  depth <- graph_loop_depth(sizes$width, sizes$height)
  text <- graph_label_size(edges$label %||% rep(NA_character_, nrow(edges)))
  for (v in looped) {
    loop_room[[v]] <- loop_reach * depth[match(v, ids)] +
      max(text[own & edges$from == v, if (rows) 1 else 2])
  }
  all_back <- rep(FALSE, nrow(edges))
  edges <- edges[!own, ]
  both <- edges$heads == 2
  joined <- edges[both, ]
  back <- rep(FALSE, nrow(edges))
  edges <- edges[!both, ]
  back[!both] <- graph_loops(ids, edges)
  all_back[!own] <- back
  back <- back[!both]
  forward <- data.frame(
    from = ifelse(back, edges$to, edges$from),
    to = ifelse(back, edges$from, edges$to)
  )
  rank <- path_ranks(ids, forward)
  # a node nothing points to goes just before the first node it points to
  for (v in intersect(setdiff(ids, forward$to), forward$from)) {
    rank[[v]] <- min(rank[forward$to[forward$from == v]]) - 1L
  }
  for (v in setdiff(c(joined$from, joined$to), c(forward$from, forward$to))) {
    partners <- c(joined$to[joined$from == v], joined$from[joined$to == v])
    partners <- intersect(partners, c(forward$from, forward$to))
    if (length(partners) > 0) {
      rank[[v]] <- min(rank[partners])
    }
  }

  # a chain of links, one layer long each, for each arrow
  forward <- unique(forward[!back, ])
  held <- character(0)
  links <- data.frame(from = character(0), to = character(0))
  for (i in seq_len(nrow(forward))) {
    a <- forward$from[i]
    b <- forward$to[i]
    between <- seq_len(rank[[b]] - rank[[a]] - 1L)
    h <- if (length(between) > 0) paste0("<held ", i, " ", between, ">")
    rank[h] <- rank[[a]] + between
    held <- c(held, h)
    links <- rbind(links, data.frame(from = c(a, h), to = c(h, b)))
  }
  along[held] <- 0
  loop_room[held] <- 0
  all <- c(ids, held)
  layers <- graph_order(all, rank, links)

  # Along its layer, each node goes as near the mean of its neighbors as the
  # order and the sizes allow. `isoreg()` gives the least-squares positions
  # of a layer; weighting each node by its number of links (by repeating
  # it) makes every step lower the same sum of squares, so the steps settle.
  gaps <- lapply(layers, \(l) {
    half <- along[l] / 2
    by_held <- l[-1] %in% held | l[-length(l)] %in% held
    sep <- node_sep / (1 + by_held)
    # an arrow between neighbors needs as much room as one between layers
    pair <- paste(l[-1], l[-length(l)], sep = "\r") %in%
      paste(c(joined$from, joined$to), c(joined$to, joined$from), sep = "\r")
    sep[pair] <- max(node_sep, layer_sep)
    # the loops of the first and last nodes go on the outside
    inner <- seq_along(sep) > 1
    sep[inner] <- sep[inner] + loop_room[l[-length(l)]][inner]
    cumsum(c(0, half[-1] + half[-length(l)] + sep))
  })
  u <- stats::setNames(numeric(length(all)), all)
  for (r in seq_along(layers)) {
    u[layers[[r]]] <- gaps[[r]] - mean(range(gaps[[r]]))
  }
  near <- lapply(stats::setNames(all, all), \(v) {
    c(links$from[links$to == v], links$to[links$from == v])
  })
  for (s in seq_len(400)) {
    was <- u
    for (r in if (s %% 2 == 1) seq_along(layers) else rev(seq_along(layers))) {
      l <- layers[[r]]
      want <- vapply(l, \(v) {
        if (length(near[[v]]) == 0) u[[v]] else mean(u[near[[v]]])
      }, numeric(1))
      times <- pmax(lengths(near[l]), 1L)
      fit <- stats::isoreg(rep(want - gaps[[r]], times))$yf
      u[l] <- fit[cumsum(times)] + gaps[[r]]
    }
    if (max(abs(u - was)) < 1e-6) {
      break
    }
  }
  # whatever is left of the last steps would show as small jogs
  u <- round(u[ids] - mean(range(u[ids])), 3)

  depth <- vapply(split(across[ids], rank[ids]), max, numeric(1))
  v <- cumsum(c(0, (depth[-1] + depth[-length(depth)]) / 2 + layer_sep))
  rank <- match(rank[ids], as.integer(names(depth)))
  v <- unname(v)[rank]
  xy <- switch(
    direction,
    down = list(x = u, y = -v),
    up = list(x = u, y = v),
    right = list(x = v, y = -u),
    left = list(x = -v, y = -u)
  )
  order <- match(ids, unlist(lapply(layers, setdiff, y = held)))
  tibble::tibble(
    id = ids,
    rank = rank,
    order = as.integer(stats::ave(order, rank, FUN = base::rank)),
    x = unname(xy$x),
    y = unname(xy$y)
  ) |>
    structure(back = all_back)
}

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

# Routes ----

#' The centers of nodes, and the boxes around them
#' @param nodes a shape or an `ob_shape_list`
#' @returns a tibble: `id`, `x` and `y` (center), `width`, `height`, and
#'   `box_x` and `box_y` (center of the box)
#' @keywords internal
#' @noRd
graph_boxes <- function(nodes) {
  objects <- if (S7::S7_inherits(nodes, ob_shape_list)) S7::S7_data(nodes) else list(nodes)
  purrr::map(objects, \(o) {
    # shapes that hold their size are measured together
    size <- if (S7::S7_inherits(o, ob_circle)) {
      list(2 * o@radius, 2 * o@radius)
    } else if (S7::S7_inherits(o, ob_ellipse) && all(c(o@angle) == 0)) {
      list(2 * o@a, 2 * o@b)
    } else if (S7::S7_inherits(o, ob_rectangle) && all(c(o@angle) == 0)) {
      list(o@width, o@height)
    }
    if (!is.null(size)) {
      return(tibble::tibble(
        id = o@id,
        x = o@center@x,
        y = o@center@y,
        width = size[[1]],
        height = size[[2]],
        box_x = .data$x,
        box_y = .data$y
      ))
    }
    purrr::map(if (o@length == 1) list(o) else unbind(o), \(o) {
      b <- o@bounding_box
      tibble::tibble(
        id = o@id,
        x = o@center@x,
        y = o@center@y,
        width = b@width,
        height = b@height,
        box_x = b@center@x,
        box_y = b@center@y
      )
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()
}

#' Points along the arc that `connect(arc_bend = bend)` draws between centers
#'
#' A positive bend bulges to the right, by `bend` times half the length.
#' @returns a two-column matrix
#' @keywords internal
#' @noRd
graph_arc <- function(a, b, bend, n = 60) {
  t <- seq(0, 1, length.out = n)
  chord <- b - a
  half <- sqrt(sum(chord^2)) / 2
  off <- 0
  if (bend != 0 && half > 0) {
    s <- abs(bend) * half
    r <- (half^2 + s^2) / (2 * s)
    off <- sign(bend) * (sqrt(pmax(r^2 - (half * (2 * t - 1))^2, 0)) - (r - s))
    off <- off / (2 * half)
  }
  cbind(a[1] + t * chord[1] + off * chord[2], a[2] + t * chord[2] - off * chord[1])
}

#' Points along straight legs
#' @param v the corners, a two-column matrix
#' @keywords internal
#' @noRd
graph_legs <- function(v, n = 40) {
  t <- seq(0, 1, length.out = n)
  do.call(rbind, lapply(seq_len(nrow(v) - 1), \(i) {
    cbind(
      v[i, 1] + t * (v[i + 1, 1] - v[i, 1]),
      v[i, 2] + t * (v[i + 1, 2] - v[i, 2])
    )
  }))
}

#' Which points are within `margin` of any of the boxes?
#' @keywords internal
#' @noRd
graph_inside <- function(p, boxes, margin = 0) {
  if (nrow(boxes) == 0) {
    return(rep(FALSE, nrow(p)))
  }
  near <- \(at, center, size) {
    abs(outer(at, center, `-`)) < rep(size / 2 + margin, each = length(at))
  }
  rowSums(near(p[, 1], boxes$box_x, boxes$width) &
    near(p[, 2], boxes$box_y, boxes$height)) > 0
}

#' How each arrow runs
#'
#' With `route = "direct"`, an arrow is straight, or bends as little as
#' misses the other nodes. With `"elbow"`, it takes the first elbow route of
#' `connect()` that misses the other nodes and does not run along an arrow
#' already drawn, or else goes around the outside of the diagram.
#'
#' Two-headed arrows are always arcs, found after those with one head, by
#' `graph_two_headed()`. Arrows from a node to itself come last
#' (`graph_loop_side()`).
#' @param boxes from `graph_boxes()`
#' @param from,to names of the nodes joined
#' @param back which arrows run backward (these find their way last)
#' @param both which arrows have two heads
#' @param where a list: the direction (in degrees) chosen for each arrow from
#'   a node to itself, or `NULL`
#' @param label the text of each arrow
#' @returns a list with one route for each arrow: a list with `arc_bend` or
#'   `route`, arguments of `connect()`; or `corners`, a matrix; or `loop`,
#'   the direction and the shift of an arrow from a node to itself; or empty,
#'   for a straight arrow
#' @keywords internal
#' @noRd
graph_routes <- function(
  boxes,
  from,
  to,
  back,
  route,
  direction,
  margin,
  both = rep(FALSE, length(from)),
  where = vector("list", length(from)),
  label = rep(NA_character_, length(from))
) {
  own <- from == to
  one <- which(!both & !own)
  found <- graph_one_headed(
    boxes, from[one], to[one], back[one], route, direction, margin
  )
  routes <- rep(list(list()), length(from))
  routes[one] <- found$routes
  ways <- vector("list", length(from))
  ways[one] <- found$ways
  for (e in which(both & !own)) {
    bend <- graph_two_headed(boxes, from, to, both, e, routes, ways, margin)
    ways[[e]] <- graph_arc(
      graph_center(boxes, from[e]),
      graph_center(boxes, to[e]),
      bend
    )
    # `connect()` cannot make an arc between nodes that overlap
    if (!all(graph_inside(ways[[e]], boxes[boxes$id %in% c(from[e], to[e]), ]))) {
      routes[[e]] <- list(arc_bend = bend)
    }
  }
  # loops with a side of their own first, so that the others keep clear
  loops <- which(own)
  for (e in loops[order(vapply(where[loops], is.null, logical(1)))]) {
    loop <- graph_loop_side(boxes, from[e], ways, route, direction, margin, where[[e]], label[e])
    routes[[e]] <- list(loop = loop)
    ways[[e]] <- graph_loop_way(boxes[match(from[e], boxes$id), ], loop, route)
  }
  # the points along each arrow, for `graph_label_positions()`
  attr(routes, "ways") <- ways
  routes
}

# Labels of arrows ----

#' The part of a line between the two nodes it joins
#' @param p a two-column matrix of points
#' @param boxes the boxes of the two nodes
#' @returns a matrix, or `NULL` if nothing is left
#' @keywords internal
#' @noRd
graph_between <- function(p, boxes) {
  ends <- graph_ends(p, boxes)
  # as in `graph_ends()`, nodes are the ellipses in their boxes
  outside <- \(k) {
    ((p[, 1] - boxes$box_x[k]) / boxes$width[k])^2 +
      ((p[, 2] - boxes$box_y[k]) / boxes$height[k])^2 > 0.25
  }
  first <- which(outside(1))[1]
  last <- utils::tail(which(outside(2)), 1)
  if (is.na(first) || length(last) == 0 || first > last) {
    return(NULL)
  }
  rbind(ends[1, ], p[first:last, , drop = FALSE], ends[2, ])
}

#' Points at positions from 0 to 1 along a line, by its length
#' @keywords internal
#' @noRd
graph_along <- function(p, position) {
  d <- c(0, cumsum(sqrt(rowSums(diff(p)^2))))
  at <- \(v) stats::approx(d, v, position * d[length(d)], ties = "ordered")$y
  cbind(at(p[, 1]), at(p[, 2]))
}

#' Where along its arrow each label goes
#'
#' In the middle, unless that covers another arrow, another label, a node, or
#' the end of its own arrow. Then the label slides along its arrow to the
#' nearest place that covers the least. Each label is placed three times, so
#' that it takes account of where the others went. Sizes of labels are
#' estimates.
#' @param ways points along each arrow, or `NULL` where they are not known
#' @param label the text of each arrow
#' @param fixed position set for each label, or `NA`
#' @returns positions, from 0 to 1; loops, whose labels lie beyond them, and
#'   arrows with no text have 0.5
#' @keywords internal
#' @noRd
graph_label_positions <- function(boxes, from, to, ways, label, fixed) {
  n <- length(from)
  position <- ifelse(is.na(fixed), 0.5, fixed)
  size <- graph_label_size(label)
  own <- from == to
  lines <- lapply(seq_len(n), \(e) {
    if (own[e] || is.null(ways[[e]])) {
      return(ways[[e]])
    }
    graph_between(ways[[e]], boxes[match(c(from[e], to[e]), boxes$id), ])
  })
  known <- !vapply(lines, is.null, logical(1))
  shown <- size[, 1] > 0 & known
  movable <- which(shown & !own & is.na(fixed))
  if (length(movable) == 0) {
    return(position)
  }

  center <- matrix(NA_real_, n, 2)
  for (e in which(shown)) {
    center[e, ] <- if (own[e]) {
      # a loop's label is beyond its top
      p <- lines[[e]]
      node <- graph_center(boxes, from[e])
      out <- p[ceiling(nrow(p) / 2), ] - node
      out <- out / sqrt(sum(out^2))
      p[ceiling(nrow(p) / 2), ] + out * size[e, ] / 2
    } else {
      graph_along(lines[[e]], position[e])
    }
  }

  # steps of 0.05, nearest the middle first
  step <- seq(0.05, 0.35, by = 0.05)
  tried <- c(0.5, 0.5 + rbind(-step, step))
  # points close enough together that a label cannot fall between them
  points <- lapply(lines, \(p) {
    if (is.null(p)) p else graph_along(p, seq(0, 1, length.out = 200))
  })
  spots <- lapply(lines, \(p) if (is.null(p)) p else graph_along(p, tried))
  covers <- function(e) {
    half <- size[e, ] / 2
    at <- spots[[e]]
    # 1 where a line runs through the middle of the label, falling to 0 near
    # its edge, because sizes are estimates
    on_line <- \(p) {
      off <- pmax(
        abs(outer(at[, 1], p[, 1], `-`)) / half[1],
        abs(outer(at[, 2], p[, 2], `-`)) / half[2]
      )
      pmin(pmax((0.9 - apply(off, 1, min)) / 0.4, 0), 1)
    }
    # how much of the label is on each box, as a share of the smaller one's
    # width and height
    on_box <- \(x, y, w, h) {
      dx <- half[1] + w / 2 - abs(outer(at[, 1], x, `-`))
      dy <- half[2] + h / 2 - abs(outer(at[, 2], y, `-`))
      most <- rep(1, length(tried))
      dx <- pmin(pmax(dx, 0) / outer(most, pmin(w, size[e, 1])), 1)
      dy <- pmin(pmax(dy, 0) / outer(most, pmin(h, size[e, 2])), 1)
      rowSums(matrix(dx * dy, nrow = length(tried)))
    }
    others <- setdiff(which(known), e)
    fixed_cost <- rowSums(cbind(
      0,
      vapply(points[others], on_line, numeric(length(tried)))
    )) +
      6 * on_box(boxes$box_x, boxes$box_y, boxes$width, boxes$height) +
      # its own end, and above all its head
      on_line(lines[[e]][1, , drop = FALSE]) +
      3 * on_line(lines[[e]][nrow(lines[[e]]), , drop = FALSE])
    list(
      fixed = fixed_cost,
      on_labels = \(k) 3 * on_box(center[k, 1], center[k, 2], size[k, 1], size[k, 2])
    )
  }
  costs <- lapply(movable, covers)
  names(costs) <- movable
  for (pass in 1:3) {
    was <- position
    for (e in movable) {
      k <- setdiff(which(shown), e)
      # each step from the middle costs a little
      cost <- costs[[as.character(e)]]$fixed + abs(tried - 0.5)
      if (length(k) > 0) {
        cost <- cost + costs[[as.character(e)]]$on_labels(k)
      }
      best <- which.min(round(cost, 6))
      position[e] <- tried[best]
      center[e, ] <- spots[[e]][best, ]
    }
    if (identical(was, position)) {
      break
    }
  }
  position
}

# Arrows from a node to itself ----

#' How far the loop of an arrow from a node to itself reaches from the node
#'
#' Its ends are `graph_loop_depth()` apart, and it reaches `graph_loop_reach()`
#' times as far. Loops with square corners reach farther, to have legs long
#' enough for an arrowhead.
#' @keywords internal
#' @noRd
graph_loop_depth <- function(width, height) {
  pmin(width, height) / 2
}

#' @rdname graph_loop_depth
#' @noRd
graph_loop_reach <- function(route) {
  if (route == "elbow") 1.5 else 1.25
}

#' Estimated size of the labels of loops
#' @returns a two-column matrix, width and height, 0 for no label
#' @keywords internal
#' @noRd
graph_label_size <- function(label) {
  size <- cbind(rep(0, length(label)), 0)
  shown <- !is.na(label) & nzchar(label)
  if (any(shown)) {
    text <- path_text_size(label[shown])
    size[shown, ] <- cbind(text$width, text$height)
  }
  size
}

#' The two lines on which a loop leaves and reaches its node
#'
#' They run in the direction of the loop, on either side of its middle.
#' @param center center of the node
#' @param depth how far the loop reaches
#' @param loop `c(angle, shift)`: the direction of the loop in degrees, and how
#'   far its middle is to the right of the node's (seen looking outward)
#' @returns a list: `out`, the direction; `start` and `end`, points in line
#'   with the center
#' @keywords internal
#' @noRd
graph_loop_legs <- function(center, depth, loop) {
  a <- loop[[1]] * pi / 180
  out <- c(cos(a), sin(a))
  right <- c(out[2], -out[1])
  list(
    out = out,
    start = center + (loop[[2]] - depth / 2) * right,
    end = center + (loop[[2]] + depth / 2) * right
  )
}

#' The circle through the ends of a loop, most of it beyond the node
#' @param a,b where the loop starts and ends, clockwise
#' @param depth how far it reaches beyond the line from `a` to `b`
#' @returns a list: `center`, `radius`, `start` and `end` (degrees), and
#'   `top`, the point farthest from the node
#' @keywords internal
#' @noRd
graph_loop_circle <- function(a, b, depth) {
  chord <- b - a
  half <- sqrt(sum(chord^2)) / 2
  out <- c(-chord[2], chord[1]) / (2 * half)
  radius <- (half^2 + depth^2) / (2 * depth)
  center <- (a + b) / 2 + (depth - radius) * out
  angle <- \(p) atan2(p[2] - center[2], p[1] - center[1]) * 180 / pi
  start <- angle(a)
  list(
    center = center,
    radius = radius,
    start = start,
    # clockwise
    end = start - (start - angle(b)) %% 360,
    out = out,
    top = center + radius * out
  )
}

#' Points along a loop, for a node taken to be the ellipse in its box
#' @param box one row of `graph_boxes()`
#' @keywords internal
#' @noRd
graph_loop_way <- function(box, loop, route) {
  depth <- graph_loop_depth(box$width, box$height)
  legs <- graph_loop_legs(c(box$box_x, box$box_y), depth, loop)
  half <- c(box$width, box$height) / 2
  # from `p`, how far out is the edge of the ellipse?
  edge_point <- \(p) {
    u <- (p - c(box$box_x, box$box_y)) / half
    v <- legs$out / half
    uv <- sum(u * v)
    k <- uv^2 - sum(v^2) * (sum(u^2) - 1)
    p + max(0, (-uv + sqrt(max(k, 0))) / sum(v^2)) * legs$out
  }
  a <- edge_point(legs$start)
  b <- edge_point(legs$end)
  if (route == "elbow") {
    return(graph_legs(graph_loop_corners(box, loop, depth, a, b)))
  }
  o <- graph_loop_circle(a, b, graph_loop_reach(route) * depth)
  t <- seq(o$start, o$end, length.out = 60) * pi / 180
  cbind(o$center[1] + o$radius * cos(t), o$center[2] + o$radius * sin(t))
}

#' Corners of a loop with square corners
#' @param start,end where it starts and ends
#' @returns a matrix with 4 rows
#' @keywords internal
#' @noRd
graph_loop_corners <- function(box, loop, depth, start, end) {
  out <- graph_loop_legs(c(0, 0), depth, loop)$out
  half <- sum(abs(out) * c(box$width, box$height)) / 2
  far <- sum(out * c(box$box_x, box$box_y)) + half + graph_loop_reach("elbow") * depth
  beyond <- \(p) p + (far - sum(p * out)) * out
  rbind(start, beyond(start), beyond(end), end, deparse.level = 0)
}

#' The side of a node on which an arrow to itself goes
#'
#' The side with the fewest other arrows, which the loop neither crosses nor
#' comes near, clear of the other nodes. A loop goes beside the arrows' main
#' direction and in the middle of a side if it can, and away from the middle
#' of the diagram. On a side chosen for it, only its place is found.
#' @param id the node
#' @param ways points of the arrows found so far
#' @param where the direction chosen for it, or `NULL`
#' @param label its text
#' @returns `c(angle, shift)`, for `graph_loop_legs()`
#' @keywords internal
#' @noRd
graph_loop_side <- function(boxes, id, ways, route, direction, margin, where = NULL, label = NA) {
  angles <- c(90, 0, 270, 180)
  if (!is.null(where)) {
    # square loops lie on a side
    angles <- if (route == "elbow") (round(where / 90) * 90) %% 360 else where
  }
  # the length of the side that faces an angle
  side <- \(angle) if (abs(cos(angle * pi / 180)) > 0.71) box$height else box$width
  k <- match(id, boxes$id)
  box <- boxes[k, ]
  label_size <- graph_label_size(label)[1, ]
  ways <- Filter(Negate(is.null), ways)
  middle <- c(mean(range(boxes$x)), mean(range(boxes$y)))
  tried <- expand.grid(angle = angles, shift = c(0, 0.25, -0.25))
  beside <- if (direction %in% c("down", "up")) c(0, 180) else c(90, 270)
  cost <- vapply(seq_len(nrow(tried)), \(i) {
    angle <- tried$angle[i]
    p <- graph_loop_way(box, c(angle, tried$shift[i] * side(angle)), route)
    top <- p[ceiling(nrow(p) / 2), ]
    from_middle <- sum((top - middle)^2) > sum((c(box$x, box$y) - middle)^2) + 1e-6
    # the label lies beyond the loop
    out <- c(cos(angle * pi / 180), sin(angle * pi / 180))
    at <- top + out * label_size / 2
    text_box <- data.frame(
      box_x = at[1],
      box_y = at[2],
      width = label_size[1],
      height = label_size[2]
    )
    text <- cbind(
      at[1] + rep(-4:4, 5) / 8 * label_size[1],
      at[2] + rep(-2:2, each = 9) / 4 * label_size[2]
    )
    # only the parts of other arrows outside the node count
    near <- vapply(ways, \(w) {
      w <- w[!graph_inside(w, box), , drop = FALSE]
      if (nrow(w) == 0) {
        return(0)
      }
      d <- sqrt(min(outer(p[, 1], w[, 1], `-`)^2 + outer(p[, 2], w[, 2], `-`)^2))
      if (margin == 0) 0 else max(0, 1 - d / margin)
    }, numeric(1))
    100 * mean(graph_inside(p, boxes[-k, ], margin)) +
      3 * graph_line_crossings(p, ways, box) +
      2 * sum(near) +
      1.5 * any(graph_inside(text, boxes[-k, ])) +
      any(vapply(ways, \(w) any(graph_inside(w, text_box)), logical(1))) +
      0.5 * (!(angle %in% beside)) +
      0.3 * (tried$shift[i] != 0) +
      0.1 * (!from_middle)
  }, numeric(1))
  i <- order(round(cost, 6))[1]
  c(tried$angle[i], tried$shift[i] * side(tried$angle[i]))
}

#' Center of a node, as a vector
#' @keywords internal
#' @noRd
graph_center <- function(boxes, id) {
  i <- match(id, boxes$id)
  c(boxes$x[i], boxes$y[i])
}

#' How many of the lines `ways` does the line `p` cross?
#'
#' Parts of `p` within `joined`, the boxes of the nodes it joins, do not
#' count.
#' @param p a two-column matrix of points
#' @param ways a list of such matrices
#' @keywords internal
#' @noRd
graph_line_crossings <- function(p, ways, joined) {
  n <- nrow(p)
  a <- p[-n, , drop = FALSE]
  b <- p[-1, , drop = FALSE]
  open <- !graph_inside((a + b) / 2, joined)
  a <- a[open, , drop = FALSE]
  b <- b[open, , drop = FALSE]
  if (nrow(a) == 0) {
    return(0)
  }
  # which side of the line from u to v is each point of w?
  side <- function(u, v, w) {
    sign(
      outer(v[, 1] - u[, 1], w[, 2]) - outer(v[, 2] - u[, 2], w[, 1]) -
        ((v[, 1] - u[, 1]) * u[, 2] - (v[, 2] - u[, 2]) * u[, 1])
    )
  }
  sum(vapply(ways, \(w) {
    m <- nrow(w)
    pq <- side(a, b, w)
    at <- pq[, -m, drop = FALSE] != pq[, -1, drop = FALSE]
    ab <- t(side(w[-m, , drop = FALSE], w[-1, , drop = FALSE], a)) !=
      t(side(w[-m, , drop = FALSE], w[-1, , drop = FALSE], b))
    any(at & ab)
  }, logical(1)))
}

#' The bend of a two-headed arrow
#'
#' Always curved, so that it is not taken for an arrow with one head. The
#' curve misses the other nodes if it can, keeps apart from other arrows
#' between the same two nodes and from the heads of others, and crosses few
#' arrows without bending far.
#' If two sides are as good, it bulges away from the middle of the diagram.
#' @param both which arrows have two heads
#' @param e which arrow
#' @param routes,ways the arguments and the points of the arrows found so far
#' @returns a number, for `arc_bend`
#' @keywords internal
#' @noRd
graph_two_headed <- function(boxes, from, to, both, e, routes, ways, margin) {
  a <- graph_center(boxes, from[e])
  b <- graph_center(boxes, to[e])
  joined <- boxes$id %in% c(from[e], to[e])
  # a curve of less than 0.3 looks almost straight, so it is a last resort
  size <- seq(0.1, 1, by = 0.1)
  bends <- c(rbind(size, -size))
  drawn <- which(!vapply(ways, is.null, logical(1)))
  # the bends of arrows between the same nodes, as seen from `from`
  same <- drawn[from[drawn] == from[e] & to[drawn] == to[e]]
  turned <- drawn[from[drawn] == to[e] & to[drawn] == from[e]]
  bend_of <- \(i) vapply(routes[i], \(r) r$arc_bend %||% 0, numeric(1))
  used <- c(bend_of(same), -bend_of(turned))
  free <- vapply(bends, \(k) all(abs(k - used) > 0.25), logical(1))
  if (any(free)) {
    bends <- bends[free]
  }
  middle <- c(mean(range(boxes$x)), mean(range(boxes$y)))
  others <- ways[setdiff(drawn, c(same, turned))]
  # the heads already at each of the two nodes
  ends_of <- \(p, i) graph_ends(p, boxes[match(c(from[i], to[i]), boxes$id), ])
  heads_at <- \(id) c(
    lapply(drawn[to[drawn] == id], \(i) ends_of(ways[[i]], i)[2, ]),
    lapply(drawn[from[drawn] == id & both[drawn]], \(i) ends_of(ways[[i]], i)[1, ])
  )
  at_from <- heads_at(from[e])
  at_to <- heads_at(to[e])
  gap <- 1.5 * margin
  cost <- vapply(bends, \(k) {
    p <- graph_arc(a, b, k)
    hit <- mean(graph_inside(p, boxes[!joined, ], margin))
    crossed <- graph_line_crossings(p, others, boxes[joined, ])
    h <- ends_of(p, e)
    near <- graph_lack(h[1, ], at_from, gap) + graph_lack(h[2, ], at_to, gap)
    100 * hit + crossed + 2 * abs(k) + 5 * (abs(k) < 0.25) + 2 * near
  }, numeric(1))
  away <- vapply(bends, \(k) {
    sqrt(sum((graph_arc(a, b, k, n = 3)[2, ] - middle)^2))
  }, numeric(1))
  bends[order(round(cost, 6), -round(away, 6))[1]]
}

#' Where a line leaves the first node it joins, and reaches the second
#'
#' Nodes are taken to be ellipses that fill their boxes, which is near enough
#' to tell whether arrowheads are apart.
#' @param p a two-column matrix of points
#' @param boxes the boxes of the two nodes
#' @returns a matrix with a row for each end
#' @keywords internal
#' @noRd
graph_ends <- function(p, boxes) {
  # from the box's center, 1 is on the edge
  edge_point <- \(p, k) {
    r <- 2 * sqrt(
      ((p[, 1] - boxes$box_x[k]) / boxes$width[k])^2 +
        ((p[, 2] - boxes$box_y[k]) / boxes$height[k])^2
    )
    i <- which(r > 1)[1]
    # nodes that overlap: the end of the line
    if (is.na(i) || i == 1) {
      return(p[1, ])
    }
    # between the last point inside and the first one outside
    w <- (1 - r[i - 1]) / (r[i] - r[i - 1])
    p[i - 1, ] + w * (p[i, ] - p[i - 1, ])
  }
  rbind(
    edge_point(p, 1),
    edge_point(p[rev(seq_len(nrow(p))), , drop = FALSE], 2)
  )
}

#' How much nearer than `gap` is the nearest of `others` to the head `h`?
#' @returns a number from 0 (no nearer) to 1 (at the same place)
#' @keywords internal
#' @noRd
graph_lack <- function(h, others, gap) {
  if (length(others) == 0 || gap == 0) {
    return(0)
  }
  d <- vapply(others, \(o) sqrt(sum((o - h)^2)), numeric(1))
  max(0, 1 - min(d) / gap)
}

#' Keep the heads of curved arrows apart from others at the same node
#'
#' Straight arrows stay as they are. Then each curved arrow, from the least
#' bent and shortest to the most, keeps its bend unless its head would be nearer than
#' `1.5 * margin` to one at the same node. If so, it takes the bend nearest
#' to its own that puts the heads farther apart and misses the other nodes. It
#' crosses more arrows only if the heads would almost coincide.
#' @param routes,ways the arrows found by `graph_one_headed()`
#' @param two_way which arrows have another one running the other way
#' @returns a list: `routes` and `ways`
#' @keywords internal
#' @noRd
graph_part_heads <- function(boxes, from, to, routes, ways, two_way, margin) {
  bend <- vapply(routes, \(r) r$arc_bend %||% 0, numeric(1))
  gap <- 1.5 * margin
  head_of <- \(p, e) graph_ends(p, boxes[match(c(from[e], to[e]), boxes$id), ])[2, ]
  heads <- lapply(seq_along(ways), \(e) head_of(ways[[e]], e))
  placed <- which(bend == 0)
  # of two with the same bend, the longer one moves
  long <- vapply(ways, \(p) sqrt(sum((p[nrow(p), ] - p[1, ])^2)), numeric(1))
  curved <- setdiff(order(abs(bend), round(long, 6)), placed)
  # the second time, each is compared with all the others
  for (e in rep(curved, 2)) {
    placed <- setdiff(placed, e)
    beside <- heads[placed[to[placed] == to[e]]]
    lack <- \(p) graph_lack(head_of(p, e), beside, gap)
    now <- lack(ways[[e]])
    if (now > 0) {
      a <- graph_center(boxes, from[e])
      b <- graph_center(boxes, to[e])
      joined <- boxes$id %in% c(from[e], to[e])
      size <- seq(0.1, 1, by = 0.05)
      # two arrows between the same nodes each bulge to their own right
      bends <- if (two_way[e]) size[size >= 0.3] else c(size, -size)
      others <- ways[-e]
      hit <- mean(graph_inside(ways[[e]], boxes[!joined, ], margin))
      crossed <- graph_line_crossings(ways[[e]], others, boxes[joined, ])
      lines <- lapply(bends, \(k) graph_arc(a, b, k))
      far <- vapply(lines, lack, numeric(1))
      cost <- 2 * far + abs(bends - bend[e])
      cost[far >= now] <- Inf
      # what takes longer to find is found only for bends that could be best
      best <- Inf
      for (k in order(cost)) {
        if (cost[k] >= min(best, 2 * now)) {
          break
        }
        if (mean(graph_inside(lines[[k]], boxes[!joined, ], margin)) > hit) {
          cost[k] <- Inf
        } else {
          more <- graph_line_crossings(lines[[k]], others, boxes[joined, ]) - crossed
          cost[k] <- cost[k] + 0.75 * max(0, more)
        }
        best <- min(best, cost[k])
      }
      if (min(cost) < 2 * now) {
        bend[e] <- bends[which.min(cost)]
        routes[[e]] <- list(arc_bend = bend[e])
        ways[[e]] <- graph_arc(a, b, bend[e])
        heads[[e]] <- head_of(ways[[e]], e)
      }
    }
    placed <- c(placed, e)
  }
  list(routes = routes, ways = ways)
}

#' How arrows with one head run
#' @returns a list: `routes`, as in `graph_routes()`, and `ways`, a matrix of
#'   points along each arrow
#' @keywords internal
#' @noRd
graph_one_headed <- function(boxes, from, to, back, route, direction, margin) {
  i <- match(from, boxes$id)
  j <- match(to, boxes$id)
  two_way <- paste(from, to, sep = "\r") %in% paste(to, from, sep = "\r")
  routes <- rep(list(list()), length(from))
  ways <- vector("list", length(from))
  xy <- cbind(boxes$x, boxes$y)
  if (route == "direct") {
    size <- seq(0.1, 1, by = 0.1)
    for (e in seq_along(from)) {
      # two arrows between the same nodes each bulge to their own right
      bends <- if (two_way[e]) size[size >= 0.3] else c(0, rbind(size, -size))
      others <- boxes[-c(i[e], j[e]), ]
      hits <- numeric(length(bends))
      for (k in seq_along(bends)) {
        hits[k] <- mean(graph_inside(
          graph_arc(xy[i[e], ], xy[j[e], ], bends[k]), others, margin
        ))
        if (hits[k] == 0) {
          hits <- hits[seq_len(k)]
          break
        }
      }
      bend <- bends[which.min(hits)]
      if (bend != 0) {
        routes[[e]] <- list(arc_bend = bend)
      }
      ways[[e]] <- graph_arc(xy[i[e], ], xy[j[e], ], bend)
    }
    return(graph_part_heads(boxes, from, to, routes, ways, two_way, margin))
  }

  rows <- direction %in% c("up", "down")
  # if the layers are columns, everything is found with x and y exchanged
  flip <- if (rows) 1:2 else 2:1
  if (!rows) {
    xy <- xy[, flip, drop = FALSE]
    boxes[c("box_x", "box_y", "width", "height")] <-
      boxes[c("box_y", "box_x", "height", "width")]
  }
  name <- if (rows) identity else c(vhv = "hvh", hv = "vh", vh = "hv", hvh = "vhv")
  sides <- c(
    min(boxes$box_x - boxes$width / 2),
    max(boxes$box_x + boxes$width / 2)
  )
  taken <- list()
  # does the route run along (not just across) an arrow already drawn?
  # Arrows with the same start, or the same end, may share a line.
  # With `crossing = TRUE`, any touch counts.
  overlaps <- function(p, e, crossing) {
    p <- p[!graph_inside(p, boxes[c(i[e], j[e]), ]), , drop = FALSE]
    for (o in taken) {
      if (o$i == i[e] || o$j == j[e] || nrow(p) == 0) {
        next
      }
      near <- outer(p[, 1], o$p[, 1], `-`)^2 + outer(p[, 2], o$p[, 2], `-`)^2
      if (mean(rowSums(near < margin^2) > 0) > (if (crossing) 0 else 0.1)) {
        return(TRUE)
      }
    }
    FALSE
  }
  for (e in order(back)) {
    a <- xy[i[e], ]
    b <- xy[j[e], ]
    others <- boxes[-c(i[e], j[e]), ]
    mid <- (a[2] + b[2]) / 2
    middle <- (a[1] + b[1]) / 2
    # the arrows of a node with several leave it by its sides
    tried <- list(
      vhv = rbind(a, c(a[1], mid), c(b[1], mid), b),
      hv = rbind(a, c(b[1], a[2]), b),
      vh = rbind(a, c(a[1], b[2]), b),
      hvh = rbind(a, c(middle, a[2]), c(middle, b[2]), b)
    )
    if (sum(from == from[e]) > 1) {
      tried <- tried[c("hv", "vhv", "vh", "hvh")]
    }
    # nodes in line: a route whose corners all fall on one line
    if (abs(a[1] - b[1]) < 0.005) {
      tried <- tried["vhv"]
    } else if (abs(a[2] - b[2]) < 0.005) {
      tried <- tried["hvh"]
    }
    # around the outside: the nearer side first, and farther out where
    # another arrow is
    toward <- if (a[1] + b[1] > sum(sides)) c(2, 1) else c(1, 2)
    around <- unlist(lapply(1:6, \(lane) {
      lapply(toward, \(s) {
        out <- sides[s] + c(-1, 1)[s] * 3 * margin * lane
        rbind(a, c(out, a[2]), c(out, b[2]), b)
      })
    }), recursive = FALSE)
    all <- c(tried, around)
    find_open <- \(crossing) Position(\(v) {
      p <- graph_legs(v)
      !any(graph_inside(p, others, margin)) && !overlaps(p, e, crossing)
    }, all)
    # an arrow that runs backward goes around the others if it can
    open <- if (back[e]) find_open(TRUE) else NA
    if (is.na(open)) {
      open <- find_open(FALSE)
    }
    if (is.na(open)) {
      open <- length(tried) + 1L
      if (length(tried) > 1) {
        # better across an arrow or a node than far around it
        open <- 1L
      }
    }
    v <- all[[open]]
    taken <- c(taken, list(list(i = i[e], j = j[e], p = graph_legs(v))))
    ways[[e]] <- graph_legs(unname(v[, flip]))
    r <- names(tried)[open]
    routes[[e]] <- if (is.na(r)) {
      list(corners = unname(v[, flip]))
    } else {
      list(route = if (is.function(name)) r else name[[r]])
    }
  }
  list(routes = routes, ways = ways)
}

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
#'
#' In all of these, nodes are chosen by name, arrows by an `id` such as `"a
#' -> b"`, and either with the keywords `"nodes"` and `"edges"`.
#' `paths_from("a")` and `paths_to("a")` choose the arrows of a node, and
#' [tidy selections][dplyr::dplyr_tidy_select] such as `ends_with("-> b")`
#' choose among the `id`s of arrows. In [restyle()], `"node labels"`, `"edge
#' labels"`, and one part's `id` followed by `" label"` (`"a -> b label"`)
#' choose labels.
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
#'   are filled, and `"adjusted"` is a rectangle.
#' @param edge a function that makes arrows, called with `from`, `to`,
#'   `label`, and `id`, such as [connect()] or a [redefault()] of it
#' @param node_label a function that makes the label of a node from its text.
#'   The default wraps text to the room in the node.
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
      exposure = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = "#DEEFEC"),
      outcome = redefault(ob_ellipse, a = 1.4, b = 0.6, fill = "#FFF2E8"),
      adjusted = redefault(ob_rectangle, width = 2.8, height = 1.2)
    ),
    edge = redefault(connect, resect = 2, color = "black"),
    node_label = redefault(ob_label, text_width = Inf, fill = NA),
    node_sep = 0.75,
    layer_sep = 1.5,
    margin = 0.2,
    positions = c("auto", "dag")
  ) {
    call <- rlang::current_env()
    direction <- rlang::arg_match(
      direction,
      c("right", "down", "left", "up"),
      error_call = call
    )
    route <- rlang::arg_match(route, c("direct", "elbow"), error_call = call)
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
      loop_reach = graph_loop_reach(route)
    )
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
        margin = margin
      )
    )
    graph_redraw(x, edges = names(recipes), call = call)
  }
)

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
#' are named in `edges`, or now go another way. Styles set by hand with `@`
#' are kept, except the ones named in `new`.
#' @param new names of settings just given with restyle()
#' @keywords internal
#' @noRd
graph_redraw <- function(
  x,
  nodes = character(0),
  edges = character(0),
  new = character(0),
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
    label = vapply(x@recipes, \(r) as.character(r$label), character(1), USE.NAMES = FALSE)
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
    vapply(x@recipes, \(r) {
      # a label placed by hand stays
      p <- r$label_settings$position
      if (is.numeric(p) && length(p) == 1) p else NA_real_
    }, numeric(1))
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
  # the second head of an arrow looks like the first
  if ("arrow_head" %in% new) {
    new <- c(new, "arrow_fins")
  }
  if ("length_head" %in% new) {
    new <- c(new, "length_fins")
  }
  old <- path_objects(x@edges)
  names(old) <- vapply(old, \(o) o@id, character(1))
  bare <- lapply(
    stats::setNames(nm = unique(c(from[redo], to[redo]))),
    \(v) graph_bare(x@nodes[v])
  )
  for (e in redo) {
    x@recipes[[e]]$route <- routes[[match(e, names(x@recipes))]]
    x@recipes[[e]]$position <- unname(positions[match(e, names(x@recipes))])
    r <- x@recipes[[e]]
    made <- graph_make_edge(r, e, bare[[r$from]], bare[[r$to]], s$edge, call, square = s$route == "elbow")
    was <- old[[e]]
    if (!is.null(was) && !("style" %in% new)) {
      kept <- setdiff(style_prop_names, new)
      for (nm in intersect(intersect(kept, S7::prop_names(was)), S7::prop_names(made))) {
        if (length(S7::prop(was, nm)) > 0) {
          S7::prop(made, nm) <- S7::prop(was, nm)
        }
      }
    }
    old[[e]] <- made
  }
  x@edges <- path_bind(unname(old[names(x@recipes)]))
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
    label <- path_label(label, outward = atan2(out[2], out[1]) * 180 / pi)
  }
  if (S7::S7_inherits(label, ob_label)) {
    label@center <- ob_point(top[1], top[2])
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
  radius <- args$vertex_radius %||% tryCatch(
    eval(formals(edge)$vertex_radius, envir = environment(edge)),
    error = \(e) numeric(0)
  )
  if (is.numeric(radius) && length(radius) == 1) {
    p <- round_route_corners(list(p), radius)[[1]]
  }
  p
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
  label <- if (is.na(r$label)) character(0) else path_label(r$label)
  if (S7::S7_inherits(label, ob_label)) {
    if (r$position != 0.5) {
      label@position <- r$position
    }
    label <- path_set_label_props(label, r$label_settings, call)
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
      args[[end]] <- path_anchor(if (end == "from") from else to, a, end, call)
    }
  }
  # a way of its own, given with restyle() or a column of `edges`, wins
  own <- any(graph_way_settings %in% names(r$settings))
  if (own) {
    return(finish_graph_edge(rlang::exec(edge, !!!args), r, call))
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
  # `connect()` measures positions on an arc from center to center
  if (
    r$from != r$to && r$position != 0.5 && S7::S7_inherits(o, ob_arc) &&
      S7::S7_inherits(o@label, ob_label)
  ) {
    o@label@center <- midpoint(o, position = r$position)
  }
  if (length(r$label_settings) > 0 && S7::S7_inherits(o@label, ob_label)) {
    o@label <- path_set_label_props(o@label, r$label_settings, call)
  }
  o
}

# methods ----

S7::method(
  update_ggplot,
  list(ob_graph, class_ggplot)
) <- function(object, plot, ...) {
  if (!is.null(object@edges)) {
    plot <- plot + as.geom(object@edges)
  }
  plot + as.geom(object@nodes)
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
    one <- sub(paste0(path_one_label, "$"), "", v)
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
  each <- path_each_part(settings, n)
  at <- 0
  # the settings of the next part chosen: its own value of each setting with
  # one for each part
  next_settings <- function() {
    at <<- at + 1
    settings[each] <- lapply(settings[each], \(v) v[[at]])
    settings
  }
  label_text <- function(old, new) {
    if (is.function(new) || rlang::is_formula(new)) {
      new <- rlang::as_function(new, call = call)(old)
    }
    if (length(new) == 0 || is.na(new)) old else as.character(new)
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
      x@recipes[[e]]$label <- if (length(s$label) == 0) {
        NA_character_
      } else {
        label_text(x@recipes[[e]]$label, s$label)
      }
      s$label <- NULL
    }
    x@recipes[[e]]$settings[names(s)] <- s
  }
  for (v in chosen$node_labels) {
    s <- next_settings()
    o <- nodes[v]
    if ("label" %in% names(s)) {
      s$label <- label_text(o@label@label, s$label)
    }
    o@label <- path_set_label_props(o@label, s, call)
    nodes[v] <- o
  }
  for (e in chosen$edge_labels) {
    s <- next_settings()
    if ("label" %in% names(s)) {
      x@recipes[[e]]$label <- label_text(x@recipes[[e]]$label, s$label)
      s$label <- NULL
    }
    x@recipes[[e]]$label_settings[names(s)] <- s
  }
  if (length(c(chosen$nodes, chosen$node_labels)) > 0) {
    x@nodes <- nodes
  }
  redo <- c(edges, chosen$edge_labels)
  if (length(redo) > 0) {
    x <- graph_redraw(
      x,
      edges = redo,
      new = if (length(edges) > 0) names(settings) else character(0),
      call = call
    )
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
  path_set_label_props(o, settings, call)
}

#' omit() for an ob_graph()
#' @keywords internal
#' @noRd
graph_omit <- function(x, quo, call = rlang::caller_env()) {
  chosen <- graph_select(x, quo, labels = FALSE, call = call)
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
  graph_redraw(x, call = call)
}
