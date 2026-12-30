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
    text <- label_size_estimate(label[shown])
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

#' Does an elbow route run along the edge of a node it joins?
#'
#' Its first and last legs start at the middle of a node, and are left out.
#' @param v the corners of the route, a two-column matrix
#' @param boxes the boxes of the two nodes
#'
#' A line beside a shape that slopes away from it (e.g., one down from the
#' side of a diamond) does not run along its edge.
#' @param margin how near an edge is along it
#' @returns `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
graph_hugs <- function(v, boxes, margin) {
  center <- cbind(boxes$box_x, boxes$box_y)
  half <- cbind(boxes$width, boxes$height) / 2
  slope <- half * (1 - cbind(boxes$full_x, boxes$full_y))
  for (k in seq_len(nrow(v) - 1)) {
    # the direction the leg runs in, and the one across it
    along <- if (abs(v[k, 1] - v[k + 1, 1]) > abs(v[k, 2] - v[k + 1, 2])) 1 else 2
    across <- 3 - along
    for (b in seq_len(nrow(boxes))) {
      off <- abs(v[k, across] - center[b, across])
      # a line farther inside leaves by the next side, and is straight
      outside <- off - half[b, across]
      ends <- range(v[k + 0:1, along])
      beside <- min(ends[2], center[b, along] + half[b, along]) -
        max(ends[1], center[b, along] - half[b, along])
      if (off > 1e-6 && outside > -margin / 4 && outside < margin && slope[b, across] < margin && beside > 1e-6) {
        return(TRUE)
      }
    }
  }
  FALSE
}

#' How arrows with one head run
#' @returns a list: `routes`, as in `graph_routes()`, and `ways`, a matrix of
#'   points along each arrow
#' @keywords internal
#' @noRd
graph_one_headed <- function(
  boxes, from, to, back, route, direction, margin,
  trunk = FALSE, shares = FALSE, labeled = FALSE
) {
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
    boxes[c("box_x", "box_y", "width", "height", "full_x", "full_y")] <-
      boxes[c("box_y", "box_x", "height", "width", "full_y", "full_x")]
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
  # trunks first; the other arrows of their nodes use other sides
  in_trunk <- rep(FALSE, length(from))
  used <- vector("list", nrow(boxes))
  if (has_trunk(trunk)) {
    way <- if (direction %in% c("up", "right")) 1 else -1
    plan <- graph_trunks(
      boxes, i, j, rep_len(shares, length(from)) & !back, way, trunk, margin,
      rep_len(labeled, length(from))
    )
    in_trunk <- !vapply(plan, is.null, logical(1))
    for (e in which(in_trunk)) {
      t <- plan[[e]]
      used[[i[e]]] <- c(used[[i[e]]], way)
      used[[j[e]]] <- c(used[[j[e]]], -way)
      taken <- c(taken, list(list(i = 0, j = 0, p = graph_legs(t$full))))
      ways[[e]] <- graph_legs(unname(t$full[, flip]))
      t$xy <- unname(t$xy[, flip])
      t$leg <- unname(t$leg[, flip])
      routes[[e]] <- list(trunk = c(t[names(t) != "full"], list(down = rows)))
    }
  }
  open_sides <- \(v, e) {
    p <- graph_legs(v)
    !(graph_side(p, boxes[i[e], ]) %in% used[[i[e]]]) &&
      !(graph_side(p[rev(seq_len(nrow(p))), ], boxes[j[e], ]) %in% used[[j[e]]])
  }
  for (e in setdiff(order(back), which(in_trunk))) {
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
    # not along the edge of a node the arrow joins, if there is another way
    clear <- Filter(\(v) !graph_hugs(v, boxes[c(i[e], j[e]), ], margin), tried)
    if (length(clear) > 0) {
      tried <- clear
    }
    if (any(in_trunk)) {
      tried <- Filter(\(v) open_sides(v, e), tried)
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
