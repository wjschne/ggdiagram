# Routes ----

#' The centers of nodes, and the boxes around them
#' @param nodes a shape or an `ob_shape_list`
#' @returns a tibble: `id`, `x` and `y` (center), `width`, `height`,
#'   `box_x` and `box_y` (center of the box), and `full_x` and `full_y`: how
#'   much of its width a shape still has at 0.3 of the way from its middle to
#'   its top, and of its height as far to the side (1 for a rectangle, 0.7 for
#'   a diamond)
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
      full <- list(1, 1)
      if (!S7::S7_inherits(o, ob_rectangle)) {
        m <- if (S7::S7_inherits(o, ob_ellipse)) list(o@m1, o@m2) else list(2, 2)
        full <- list((1 - 0.3^m[[2]])^(1 / m[[1]]), (1 - 0.3^m[[1]])^(1 / m[[2]]))
      }
      return(tibble::tibble(
        id = o@id,
        x = o@center@x,
        y = o@center@y,
        width = size[[1]],
        height = size[[2]],
        box_x = .data$x,
        box_y = .data$y,
        full_x = full[[1]],
        full_y = full[[2]]
      ))
    }
    purrr::map(if (o@length == 1) list(o) else unbind(o), \(o) {
      b <- o@bounding_box
      # the farthest point inside, on either side
      full <- \(dx, dy) {
        k <- seq(0.5, 1, by = 0.02)
        in_shape <- \(s, t) {
          p <- b@center + ob_point(
            s * (if (dx) k else 0.3) * b@width / 2,
            t * (if (dy) k else 0.3) * b@height / 2
          )
          max(0, k[inside(p, o) >= 0])
        }
        tryCatch(
          max(in_shape(1, 1), in_shape(1, -1), in_shape(-1, 1), in_shape(-1, -1)),
          error = \(e) 1
        )
      }
      tibble::tibble(
        id = o@id,
        x = o@center@x,
        y = o@center@y,
        width = b@width,
        height = b@height,
        box_x = b@center@x,
        box_y = b@center@y,
        full_x = full(TRUE, FALSE),
        full_y = full(FALSE, TRUE)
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
#' @param trunk the argument of ob_graph()
#' @param shares which arrows may share trunks
#' @returns a list with one route for each arrow: a list with `arc_bend` or
#'   `route`, arguments of `connect()`; or `corners`, a matrix; or `trunk`,
#'   from graph_trunks(); or `loop`,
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
  label = rep(NA_character_, length(from)),
  trunk = FALSE,
  shares = rep(FALSE, length(from))
) {
  own <- from == to
  one <- which(!both & !own)
  found <- graph_one_headed(
    boxes, from[one], to[one], back[one], route, direction, margin,
    trunk = trunk, shares = shares[one], labeled = !is.na(label[one])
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

#' Where along its arrow each label goes
#'
#' In the middle, or where `slide_labels()` puts it. Sizes of labels are
#' estimates.
#' @param ways points along each arrow, or `NULL` where they are not known
#' @param label the text of each arrow
#' @param fixed position set for each label, or `NA`
#' @param legs the part of each arrow that its label is on, or `NULL` where it
#'   is not in a trunk
#' @returns positions, from 0 to 1; loops, whose labels lie beyond them, and
#'   arrows with no text have 0.5
#' @keywords internal
#' @noRd
graph_label_positions <- function(boxes, from, to, ways, label, fixed, legs = vector("list", length(from))) {
  n <- length(from)
  position <- ifelse(is.na(fixed), 0.5, fixed)
  size <- graph_label_size(label)
  own <- from == to
  lines <- lapply(seq_len(n), \(e) {
    if (!is.null(legs[[e]])) {
      return(legs[[e]])
    }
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
      along_line(lines[[e]], position[e])
    }
  }

  # labels keep clear of all of a trunk, not only the legs with labels
  whole <- ways[!vapply(legs, is.null, logical(1))]
  if (length(whole) == 0) {
    return(slide_labels(lines, size, boxes, position, movable, center))
  }
  none <- matrix(0, length(whole), 2)
  slide_labels(
    c(lines, whole),
    rbind(size, none),
    boxes,
    c(position, none[, 1]),
    movable,
    rbind(center, none + NA_real_)
  )[seq_len(n)]
}
