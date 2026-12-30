# Arrows of a graph that share trunks ----

# With `trunk`, the elbow arrows from one layer of an ob_graph() to the next
# run in "nets", each drawn as `connect(trunk = )` draws one: the arrows of a
# node with several branch from one line, and arrows that are the only ones of
# their nodes merge at the node they share. A node that several nets reach has
# an arrowhead for each, side by side, so that no line seems to lead from one
# parent to the children of another (DRAW-9). Arrows that skip a layer, or run
# backward, find ways of their own (graph_one_headed()), by the sides that
# trunks do not use.
#
# As in graph_one_headed(), places are worked out as if layers were rows: `u`
# runs along a layer, and `v` from layer to layer.

#' Check the `trunk` argument of `ob_graph()`
#' @keywords internal
#' @noRd
check_graph_trunk <- function(trunk, route, call = rlang::caller_env()) {
  if (has_trunk(trunk) && route != "elbow") {
    cli::cli_abort(
      "{.arg trunk} needs {.code route = \"elbow\"}, not {.val {route}}.",
      call = call
    )
  }
  check_trunk(trunk, "vhv", call = call)
}

#' Plan the trunks of a graph
#'
#' @param boxes from graph_boxes(), with `x` for `u` and `y` for `v`
#' @param i,j rows of `boxes`: where each arrow starts and ends
#' @param can which arrows may be in a trunk
#' @param way 1 if `v` increases from layer to layer, or -1
#' @param trunk the argument of ob_graph()
#' @param labeled which arrows have labels
#' @returns a list with, for each arrow, `NULL` if it is in no trunk, or a
#'   list: `xy`, `round`, and `stem`, from trunk_lines(), but from the arrow's
#'   start to its end; `branch`, whether it branches or merges; `bar`, where
#'   its leg meets the crossbar (`NA` if it is alone and straight); `full`,
#'   the corners from node to node; and `leg`, the two ends of its own leg
#' @keywords internal
#' @noRd
graph_trunks <- function(boxes, i, j, can, way, trunk, margin, labeled) {
  n <- length(i)
  plan <- vector("list", n)
  near <- boxes$box_y + way * boxes$height / 2
  far <- boxes$box_y - way * boxes$height / 2
  can <- can & (far[j] - near[i]) * way > 2 * margin
  # an arrow that would run through a node finds its own way instead, which
  # leaves other trunks for the rest
  while (any(can)) {
    plan <- graph_plan_nets(boxes, i, j, which(can), way, trunk, margin, labeled)
    blocked <- vapply(which(can), \(e) {
      any(graph_inside(graph_legs(plan[[e]]$full), boxes[-c(i[e], j[e]), ], margin / 2))
    }, logical(1))
    if (!any(blocked)) {
      break
    }
    can[which(can)[blocked]] <- FALSE
    plan <- vector("list", n)
  }
  plan
}

#' @rdname graph_trunks
#' @param arrows the arrows to put in trunks
#' @keywords internal
#' @noRd
graph_plan_nets <- function(boxes, i, j, arrows, way, trunk, margin, labeled) {
  plan <- vector("list", length(i))
  several <- i[arrows] %in% i[arrows][duplicated(i[arrows])]
  # arrows that are the only ones of their nodes merge, if there are several
  merging <- !several & j[arrows] %in% j[arrows][!several][duplicated(j[arrows][!several])]
  key <- ifelse(merging, paste("to", j[arrows]), paste("from", i[arrows]))
  nets <- lapply(unname(split(arrows, factor(key, unique(key)))), \(e) {
    list(e = e, branch = !(paste("to", j[e[1]]) %in% key[merging] && e[1] %in% arrows[merging]))
  })

  # where each net reaches the nodes at its end
  start <- boxes$box_x[i]
  end <- boxes$box_x[j]
  net_of <- integer(length(i))
  for (k in seq_along(nets)) {
    net_of[nets[[k]]$e] <- k
  }
  from_u <- vapply(nets, \(m) mean(boxes$box_x[i[m$e]]), numeric(1))
  for (node in unique(j[arrows])) {
    here <- arrows[j[arrows] == node]
    ks <- unique(net_of[here])
    if (length(ks) > 1) {
      ports <- graph_ports(from_u[ks] - boxes$box_x[node], boxes$width[node])
      end[here] <- end[here] + ports[match(net_of[here], ks)]
    }
  }

  near <- boxes$box_y + way * boxes$height / 2
  far <- boxes$box_y - way * boxes$height / 2
  nets <- lapply(nets, \(m) {
    tops <- unique(start[m$e])
    bottoms <- unique(end[m$e])
    # from the last node it leaves to the first it reaches
    gap <- c(max(way * near[i[m$e]]), min(way * far[j[m$e]]))
    c(m, list(
      tops = tops,
      bottoms = bottoms,
      span = range(tops, bottoms),
      gap = gap,
      labeled = m$branch && any(labeled[m$e])
    ))
  })
  bars <- graph_crossbars(nets, trunk, margin) * way

  for (k in seq_along(nets)) {
    m <- nets[[k]]
    e <- m$e
    one <- if (m$branch) i[e[1]] else j[e[1]]
    lines <- trunk_lines(
      u0 = if (m$branch) start[e[1]] else end[e[1]],
      v0 = boxes$box_y[one],
      u = if (m$branch) end[e] else start[e],
      v = boxes$box_y[if (m$branch) j[e] else i[e]],
      bar = bars[k],
      # closer than this, nodes are in line
      tol = 0.005
    )
    for (l in seq_along(e)) {
      a <- e[l]
      line <- lines[[l]]
      if (!m$branch) {
        line$xy <- line$xy[rev(seq_len(nrow(line$xy))), , drop = FALSE]
        line$round <- rev(line$round)
      }
      alone <- length(e) == 1 && diff(m$span) <= 0.005
      full <- rbind(
        c(start[a], boxes$box_y[i[a]]),
        c(start[a], bars[k]),
        c(end[a], bars[k]),
        c(end[a], boxes$box_y[j[a]])
      )
      plan[[a]] <- c(line, list(
        branch = m$branch,
        bar = if (alone) NA_real_ else bars[k],
        full = full,
        leg = if (alone) {
          rbind(c(start[a], near[i[a]]), c(end[a], far[j[a]]))
        } else if (m$branch) {
          rbind(c(end[a], bars[k]), c(end[a], far[j[a]]))
        } else {
          rbind(c(start[a], near[i[a]]), c(start[a], bars[k]))
        }
      ))
    }
  }
  plan
}

#' Where several trunks meet one side of a node
#'
#' They are in the order of the nodes they come from, so that they do not
#' cross. One that comes from straight across keeps the middle.
#' @param from where each comes from, from the middle of the node
#' @param width how wide the node is
#' @returns distances from the middle of the node
#' @keywords internal
#' @noRd
graph_ports <- function(from, width) {
  n <- length(from)
  place <- rank(from, ties.method = "first")
  middle <- which(abs(from) <= 0.005)
  if (length(middle) == 0) {
    return(width * ((place - 0.5) / n - 0.5))
  }
  off <- place - place[middle[1]]
  # as many places on each side as the fuller side needs
  width / 3 * off / max(abs(off))
}

#' Where the crossbar of each trunk is
#'
#' Trunks between the same layers have crossbars at the same place, unless
#' they would run into each other. Those are put in the order in which the
#' fewest lines cross and none runs along another.
#' @param nets a list with, for each trunk, `tops` and `bottoms`, where lines
#'   run to and from its crossbar; `span`, the ends of its crossbar; `gap`, the
#'   room it has; and `labeled`, whether its branches have labels
#' @returns a number for each, in the direction of the arrows
#' @keywords internal
#' @noRd
graph_crossbars <- function(nets, trunk, margin) {
  n <- length(nets)
  gap <- t(vapply(nets, \(m) m$gap, numeric(2)))
  span <- t(vapply(nets, \(m) m$span, numeric(2)))
  has_bar <- span[, 2] - span[, 1] > 0.005
  bar <- numeric(n)

  # trunks between the same two layers
  channel <- integer(n)
  order_v <- order(gap[, 1])
  reach <- -Inf
  id <- 0L
  for (k in order_v) {
    if (gap[k, 1] >= reach) {
      id <- id + 1L
    }
    reach <- max(if (gap[k, 1] >= reach) -Inf else reach, gap[k, 2])
    channel[k] <- id
  }

  for (ks in split(seq_len(n), channel)) {
    room <- c(max(gap[ks, 1]), min(gap[ks, 2]))
    shared <- room[2] - room[1] > 2 * margin
    level <- rep(1L, length(ks))
    bars <- which(has_bar[ks])
    if (length(bars) > 1) {
      level[bars] <- graph_bar_levels(nets[ks[bars]], margin)
    }
    most <- max(level)
    at <- if (!isTRUE(trunk)) {
      trunk
    } else if (any(vapply(nets[ks], \(m) m$labeled, logical(1)))) {
      # labels and arrowheads need room on the same legs
      1 / 3
    } else {
      0.5
    }
    # evenly spaced, with the middle one there
    part <- level / (most + 1)
    part <- ifelse(part <= 0.5, 2 * at * part, 1 - 2 * (1 - at) * (1 - part))
    for (l in seq_along(ks)) {
      g <- if (shared) room else gap[ks[l], ]
      bar[ks[l]] <- g[1] + part[l] * (g[2] - g[1])
    }
  }
  bar
}

#' Which crossbars come before others
#' @returns an integer for each: 1 for the first in the direction of arrows
#' @keywords internal
#' @noRd
graph_bar_levels <- function(nets, margin) {
  n <- length(nets)
  within <- \(u, span) sum(u > span[1] - margin & u < span[2] + margin)
  # what it costs to have the crossbar of a before that of b
  cost <- \(a, b) {
    along <- sum(abs(outer(a$bottoms, b$tops, `-`)) < margin)
    within(a$bottoms, b$span) + within(b$tops, a$span) + 100 * along
  }
  touch <- costs <- matrix(0, n, n)
  for (a in seq_len(n)) {
    for (b in seq_len(n)[-a]) {
      x <- nets[[a]]$span
      y <- nets[[b]]$span
      touch[a, b] <- x[1] < y[2] + margin && y[1] < x[2] + margin
      costs[a, b] <- touch[a, b] * cost(nets[[a]], nets[[b]])
    }
  }
  # move one at a time to where it costs least, until none moves
  total <- \(o) sum(costs[o, o][upper.tri(costs)])
  o <- order(vapply(nets, \(m) m$span[1], numeric(1)))
  for (pass in seq_len(n)) {
    was <- o
    for (k in was) {
      rest <- setdiff(o, k)
      tried <- lapply(0:(n - 1), \(p) append(rest, k, after = p))
      now <- total(o)
      each <- vapply(tried, total, numeric(1))
      if (min(each) < now) {
        o <- tried[[which.min(each)]]
      }
    }
    if (identical(o, was)) {
      break
    }
  }
  level <- integer(n)
  for (k in seq_along(o)) {
    before <- o[seq_len(k - 1)]
    before <- before[touch[o[k], before] == 1]
    level[o[k]] <- 1L + max(0L, level[before])
  }
  level
}

#' By which side a way leaves the box it starts in
#' @param p points along the way, a two-column matrix
#' @returns 1 or -1 for the sides toward higher and lower `v`, or 0 for others
#' @keywords internal
#' @noRd
graph_side <- function(p, box) {
  out <- which(!graph_inside(p, box))[1]
  if (is.na(out)) {
    return(0)
  }
  off <- p[out, 2] - box$box_y
  if (abs(off) >= box$height / 2) sign(off) else 0
}

#' Make an arrow that is part of a trunk
#' @param r its recipe
#' @param from,to the nodes it joins, without style
#' @param args arguments for `edge`
#' @returns an `ob_path` that ends where it meets other lines of its trunk
#' @keywords internal
#' @noRd
graph_make_trunk <- function(r, id, from, to, args, edge, call) {
  t <- r$route$trunk
  label <- args$label
  args$label <- character(0)
  args$route <- "hv"
  plain <- rlang::exec(edge, !!!args)
  xy <- t$xy
  n <- nrow(xy)
  # which of its ends meets the shared line, not a node
  free <- if (t$stem) "none" else if (t$branch) "fins" else "head"
  p <- ob_point(xy[, 1], xy[, 2])
  if (free != "fins") {
    e <- route_exit(from, p)
    xy[1, ] <- c(e@x, e@y)
  }
  if (free != "head") {
    e <- route_exit(to, p[rev(seq_len(n))])
    xy[n, ] <- c(e@x, e@y)
  }
  p <- ob_point(xy[, 1], xy[, 2])
  radius <- graph_corner_radius(args, edge)
  if (length(radius) > 0) {
    p <- round_route_corners(list(p), list(radius * t$round))[[1]]
  }
  o <- ob_path(p, label = label, label_sloped = FALSE, style = plain@style, id = id) |>
    finish_graph_edge(r, call)
  if (free != "none") {
    o <- trunk_ends(o, TRUE, free)
  }
  if (S7::S7_inherits(o@label, ob_label) && !("center" %in% names(r$label_settings))) {
    # labels go on the leg that is the arrow's own
    v <- if (t$down) 2 else 1
    long <- sum(sqrt(diff(p@x)^2 + diff(p@y)^2))
    leg <- if (is.na(t$bar)) {
      long
    } else {
      abs(xy[if (t$branch) n else 1, v] - t$bar)
    }
    o@label@position <- if (t$branch) {
      1 - (1 - r$position) * leg / long
    } else {
      r$position * leg / long
    }
  }
  o
}
