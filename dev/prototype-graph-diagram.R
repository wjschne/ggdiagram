# Prototype: diagrams from an edge list (priorities.md, sections 6 and 7)
#
# Two functions, to see which of them (or both) ggdiagram should have:
#
# - graph_layout(edges, nodes, ...) only finds positions. Its table goes
#   straight into any ggdiagram constructor.
# - graph_diagram(edges, nodes, ...) also makes the nodes and arrows, with
#   arrows that go around nodes. It returns ordinary objects in two named
#   lists, which can be changed before they are drawn.
#
# The layout is the usual one for directed graphs (Sugiyama's): turn around
# the arrows that make loops, put nodes in layers, order each layer so that
# few arrows cross, then line nodes up with their neighbors. An arrow that
# skips layers holds a place in each layer it passes, so there is room for
# it. No packages are needed beyond the ones ggdiagram imports.
#
# Run from the package root: source("dev/prototype-graph-diagram.R")
# (set the environment variable PROTO_OUT to keep the pictures)

devtools::load_all(quiet = TRUE)

# Layout ----

# Arrows to turn around so that no loops are left (found depth first)
graph_loops <- function(ids, edges) {
  state <- stats::setNames(rep(0L, length(ids)), ids) # 1 = open, 2 = done
  back <- rep(FALSE, nrow(edges))
  visit <- function(v) {
    state[[v]] <<- 1L
    for (e in which(edges$from == v)) {
      w <- edges$to[e]
      if (state[[w]] == 1L) {
        back[e] <<- TRUE
      } else if (state[[w]] == 0L) {
        visit(w)
      }
    }
    state[[v]] <<- 2L
  }
  # start from nodes with no arrows to them, then any left (in loops)
  for (v in c(setdiff(ids, edges$to), ids)) {
    if (state[[v]] == 0L) visit(v)
  }
  back
}

# Number of crossings between neighboring layers; `pos` is each node's place
# in its layer
graph_crossings <- function(pos, rank, links) {
  total <- 0
  for (r in unique(rank[links$from])) {
    l <- links[rank[links$from] == r, ]
    a <- pos[l$from]
    b <- pos[l$to]
    total <- total + sum(outer(a, a, `<`) & outer(b, b, `>`))
  }
  total
}

graph_order <- function(all, rank, links, sweeps = 12) {
  layers <- split(all, rank[all])
  place <- \(ly) stats::setNames(
    unlist(lapply(ly, seq_along), use.names = FALSE),
    unlist(ly, use.names = FALSE)
  )[all]
  by_node <- stats::setNames(all, all)
  near <- list(
    before = lapply(by_node, \(v) links$from[links$to == v]),
    after = lapply(by_node, \(v) links$to[links$from == v])
  )
  best <- layers
  fewest <- graph_crossings(place(layers), rank, links)
  keep <- function(ly) {
    n <- graph_crossings(place(ly), rank, links)
    if (n < fewest) {
      fewest <<- n
      best <<- ly
    }
  }
  # from the order given, and from its reverse
  for (start in list(layers, lapply(layers, rev))) {
    ly <- start
    keep(ly)
    for (s in seq_len(sweeps)) {
      down <- s %% 2 == 1
      steps <- if (down) seq_along(ly)[-1] else rev(seq_along(ly))[-1]
      for (r in steps) {
        pos <- place(ly)
        want <- vapply(ly[[r]], \(v) {
          n <- near[[if (down) "before" else "after"]][[v]]
          if (length(n) == 0) pos[[v]] else mean(pos[n])
        }, numeric(1))
        ly[[r]] <- ly[[r]][order(want)]
      }
      # swap neighbors wherever that removes crossings
      pos <- place(ly)
      for (r in seq_along(ly)) {
        for (i in seq_len(length(ly[[r]]) - 1)) {
          # only the arrows of these two nodes matter
          a <- ly[[r]][i]
          b <- ly[[r]][i + 1]
          now <- swap <- 0
          for (side in c("before", "after")) {
            pa <- pos[near[[side]][[a]]]
            pb <- pos[near[[side]][[b]]]
            now <- now + sum(outer(pa, pb, `>`))
            swap <- swap + sum(outer(pa, pb, `<`))
          }
          if (swap < now) {
            ly[[r]][c(i, i + 1)] <- c(b, a)
            pos[c(a, b)] <- pos[c(b, a)]
          }
        }
      }
      keep(ly)
    }
  }
  list(layers = best, crossings = fewest)
}

#' @param edges data frame with `from` and `to`
#' @param nodes `NULL`, or a data frame with `id` and, optionally, `width`
#'   and `height`, and `x` and `y` (nodes given both stay where they are put)
#' @returns a tibble with `id`, `rank`, `order`, `x`, `y`; attributes
#'   `crossings` and `loops` (the arrows that run backward)
graph_layout <- function(
  edges,
  nodes = NULL,
  direction = c("down", "right", "up", "left"),
  node_sep = 0.75,
  layer_sep = 1.5
) {
  direction <- rlang::arg_match(direction)
  ids <- unique(c(nodes$id, as.vector(t(as.matrix(edges[, c("from", "to")])))))
  size <- \(col) {
    s <- nodes[[col]][match(ids, nodes$id)] %||% rep(NA_real_, length(ids))
    stats::setNames(ifelse(is.na(s), 1, s), ids)
  }
  rows <- direction %in% c("down", "up")
  along <- size(if (rows) "width" else "height")
  across <- size(if (rows) "height" else "width")

  real <- edges$from != edges$to
  back <- rep(FALSE, nrow(edges))
  back[real] <- graph_loops(ids, edges[real, ])
  acyclic <- data.frame(
    from = ifelse(back, edges$to, edges$from),
    to = ifelse(back, edges$from, edges$to),
    back = back
  )[real, ]
  rank <- path_ranks(ids, acyclic)
  # a node nothing points to goes just before the first node it points to
  for (v in setdiff(ids, acyclic$to)) {
    if (v %in% acyclic$from) {
      rank[[v]] <- min(rank[acyclic$to[acyclic$from == v]]) - 1L
    }
  }

  # an arrow that skips layers is a chain of links through placeholders.
  # Arrows that run backward go around the outside, so they hold no places
  # and do not push the steps they pass out of line.
  acyclic <- unique(acyclic[!acyclic$back, c("from", "to")])
  held <- character(0)
  links <- do.call(rbind, lapply(seq_len(nrow(acyclic)), \(i) {
    a <- acyclic$from[i]
    b <- acyclic$to[i]
    between <- seq_len(rank[[b]] - rank[[a]] - 1)
    h <- if (length(between)) paste0(".held", i, "_", between)
    rank[h] <<- rank[[a]] + between
    held <<- c(held, h)
    data.frame(from = c(a, h), to = c(h, b))
  }))
  along[held] <- 0
  all <- c(ids, held)

  o <- graph_order(all, rank, links)
  # positions along each layer: as near as the order and the sizes allow to
  # the mean of the neighbors'. isoreg() gives the least-squares answer.
  gaps <- lapply(o$layers, \(l) {
    half <- along[l] / 2
    sep <- ifelse(l[-1] %in% held | l[-length(l)] %in% held, node_sep / 2, node_sep)
    cumsum(c(0, half[-1] + half[-length(l)] + sep))
  })
  u <- stats::setNames(numeric(length(all)), all)
  for (r in seq_along(o$layers)) {
    u[o$layers[[r]]] <- gaps[[r]] - mean(range(gaps[[r]]))
  }
  pull <- lapply(stats::setNames(all, all), \(v) {
    c(links$from[links$to == v], links$to[links$from == v])
  })
  for (s in seq_len(400)) {
    was <- u
    steps <- seq_along(o$layers)
    if (s %% 2 == 0) steps <- rev(steps)
    for (r in steps) {
      l <- o$layers[[r]]
      want <- vapply(l, \(v) {
        if (length(pull[[v]]) == 0) u[[v]] else mean(u[pull[[v]]])
      }, numeric(1))
      # weighted by the number of arrows (by repeating), so that every step
      # lowers the same sum of squares and the steps settle
      times <- pmax(lengths(pull[l]), 1)
      fit <- stats::isoreg(rep(want - gaps[[r]], times))$yf
      u[l] <- fit[cumsum(times)] + gaps[[r]]
    }
    if (max(abs(u - was)) < 1e-5) break
  }

  depth <- vapply(split(across[ids], rank[ids]), max, numeric(1))
  v <- cumsum(c(0, (depth[-1] + depth[-length(depth)]) / 2 + layer_sep))
  v <- unname(v)[match(rank[ids], as.integer(names(depth)))]
  u <- u[ids]
  u <- u - mean(range(u))
  xy <- switch(
    direction,
    down = list(x = u, y = -v),
    up = list(x = u, y = v),
    right = list(x = v, y = -u),
    left = list(x = -v, y = -u)
  )
  out <- tibble::tibble(
    id = ids,
    rank = unname(rank[ids]),
    order = unname(match(ids, unlist(o$layers))),
    x = unname(xy$x),
    y = unname(xy$y)
  )
  if (!is.null(nodes$x) && !is.null(nodes$y)) {
    k <- match(ids, nodes$id)
    set <- !is.na(nodes$x[k]) & !is.na(nodes$y[k])
    out$x[set] <- nodes$x[k][set]
    out$y[set] <- nodes$y[k][set]
  }
  structure(out, crossings = o$crossings, loops = back)
}

# Arrows ----

# Points along a circular arc between centers. As in connect(), a positive
# `bend` bulges to the right, by bend * length / 2.
graph_arc <- function(a, b, bend, n = 60) {
  t <- seq(0, 1, length.out = n)
  chord <- b - a
  half <- sqrt(sum(chord^2)) / 2
  right <- c(chord[2], -chord[1]) / (2 * half)
  s <- bend * half
  off <- if (abs(bend) < 1e-8) {
    0
  } else {
    r <- (half^2 + s^2) / (2 * abs(s))
    z <- half * (2 * t - 1)
    if (abs(bend) > 1) {
      rlang::abort("bends over 1 are not needed here")
    }
    sign(s) * (sqrt(pmax(r^2 - z^2, 0)) - (r - abs(s)))
  }
  cbind(a[1] + t * chord[1] + off * right[1], a[2] + t * chord[2] + off * right[2])
}

graph_polyline <- function(v, n = 40) {
  do.call(rbind, lapply(seq_len(nrow(v) - 1), \(i) {
    t <- seq(0, 1, length.out = n)
    cbind(v[i, 1] + t * (v[i + 1, 1] - v[i, 1]), v[i, 2] + t * (v[i + 1, 2] - v[i, 2]))
  }))
}

# Share of the points `p` that are in any of the boxes, with a margin
graph_hits <- function(p, boxes, margin) {
  if (nrow(boxes) == 0) {
    return(0)
  }
  mean(rowSums(
    abs(outer(p[, 1], boxes$x, `-`)) < rep(boxes$width / 2 + margin, each = nrow(p)) &
      abs(outer(p[, 2], boxes$y, `-`)) < rep(boxes$height / 2 + margin, each = nrow(p))
  ) > 0)
}

# The least bend that misses every other node
graph_bend <- function(a, b, boxes, margin, two_way) {
  size <- seq(0.1, 1, by = 0.1)
  bends <- c(if (!two_way) 0, rbind(size, -size))
  if (two_way) bends <- bends[bends >= 0.3]
  hits <- vapply(bends, \(k) graph_hits(graph_arc(a, b, k), boxes, margin), numeric(1))
  bends[which.min(hits)]
}

# Does the route `p` run along (not just across) an arrow already drawn?
# Arrows with the same start, or the same end, may share a line.
graph_overlaps <- function(p, i, j, boxes, taken, margin) {
  outside <- p[!apply(p, 1, \(q) graph_hits(rbind(q), boxes[c(i, j), ], 0) > 0), , drop = FALSE]
  for (o in taken) {
    if (o$i == i || o$j == j) next
    near <- apply(outside, 1, \(q) min((o$p[, 1] - q[1])^2 + (o$p[, 2] - q[2])^2) < margin^2)
    if (mean(near) > 0.1) return(TRUE)
  }
  FALSE
}

# `taken` is an environment whose `arrows` are the routes drawn so far
graph_connect <- function(from, to, boxes, i, j, route, branches, two_way, rows, label, connector, margin, taken) {
  a <- c(boxes$x[i], boxes$y[i])
  b <- c(boxes$x[j], boxes$y[j])
  others <- boxes[-c(i, j), ]
  args <- list(from, to)
  if (!is.na(label)) args$label <- label
  if (route == "arc") {
    k <- graph_bend(a, b, others, margin, two_way)
    if (k != 0) args$arc_bend <- k
    return(do.call(connector, args))
  }
  tried <- if (rows) c("vhv", "hv", "vh", "hvh") else c("hvh", "vh", "hv", "vhv")
  # the arrows of a decision leave it by its sides
  if (branches) tried <- tried[c(2, 1, 3, 4)]
  straight <- abs(if (rows) a[1] - b[1] else a[2] - b[2]) < 0.01
  take <- function(p) {
    taken$arrows <- c(taken$arrows, list(list(i = i, j = j, p = p)))
  }
  open <- function(p) {
    graph_hits(p, others, margin) == 0 &&
      !graph_overlaps(p, i, j, boxes, taken$arrows, margin)
  }
  for (r in if (straight) "straight" else tried) {
    v <- if (r == "straight") {
      rbind(a, b)
    } else {
      z <- route_vertices(ob_point(a[1], a[2]), ob_point(b[1], b[2]), r)[[1]]
      cbind(z@x, z@y)
    }
    p <- graph_polyline(v)
    if (open(p)) {
      take(p)
      args$route <- r
      return(do.call(connector, args))
    }
  }
  # none is open: out of the side, along the outside, and back in, farther
  # out for each arrow already there
  ends <- if (rows) {
    c(min(boxes$x - boxes$width / 2), max(boxes$x + boxes$width / 2))
  } else {
    c(min(boxes$y - boxes$height / 2), max(boxes$y + boxes$height / 2))
  }
  middle <- if (rows) a[1] + b[1] else a[2] + b[2]
  # the nearer side first
  signs <- if (middle > sum(ends)) c(1, -1) else c(-1, 1)
  lanes <- expand.grid(sign = signs, lane = 1:6)
  around <- lapply(seq_len(nrow(lanes)), \(l) {
    side <- (if (lanes$sign[l] < 0) ends[1] else ends[2]) +
      lanes$sign[l] * 3 * margin * lanes$lane[l]
    if (rows) {
      rbind(a, c(side, a[2]), c(side, b[2]), b)
    } else {
      rbind(a, c(a[1], side), c(b[1], side), b)
    }
  })
  free <- Position(\(v) open(graph_polyline(v)), around)
  if (is.na(free)) {
    cli::cli_warn("No clear elbow route from {.val {boxes$id[i]}} to {.val {boxes$id[j]}}. Try {.code route = \"arc\"}.")
    free <- 1
  }
  v <- around[[free]]
  take(graph_polyline(v))
  p <- ob_point(unname(v[, 1]), unname(v[, 2]))
  s <- route_exit(from, p)
  e <- route_exit(to, p[4:1])
  p <- ob_point(c(s@x, v[2:3, 1], e@x), c(s@y, v[2:3, 2], e@y))
  # take the look of the connector from one made between the same nodes
  like <- do.call(connector, args)
  ob_path(
    p,
    arrow_head = like@arrow_head,
    resect = 2,
    color = like@color,
    linetype = like@linetype,
    linewidth = like@linewidth,
    label = if (is.na(label)) character(0) else label
  )
}

# Diagram ----

#' @param nodes data frame with `id`, and optionally `label`, `shape` (a name
#'   in `shapes`), `x` and `y`, and any argument of the shapes (e.g., `fill`)
#' @param shapes a function that makes a node, or a named list of them
#' @param node_label a function that makes a label from text
#' @param connector a function that makes an arrow, such as `connect()`
#' @param route `"arc"` (straight, or bent around nodes) or `"elbow"`
#' @returns a list with `layout`, `nodes` (named by `id`), and `edges` (named
#'   `from->to`)
graph_diagram <- function(
  edges,
  nodes = NULL,
  shapes = redefault(ob_ellipse, a = 1.4, b = 0.6),
  node_label = redefault(ob_label, text_width = Inf, fill = NA),
  connector = redefault(connect, resect = 2),
  route = c("arc", "elbow"),
  direction = "right",
  node_sep = 0.75,
  layer_sep = 1.5,
  margin = 0.2
) {
  route <- rlang::arg_match(route)
  edges <- as.data.frame(edges)
  if (is.function(shapes)) shapes <- list(shapes)
  ids <- unique(c(nodes$id, as.vector(t(as.matrix(edges[, c("from", "to")])))))
  k <- match(ids, nodes$id)
  column <- \(name, default) {
    v <- nodes[[name]][k] %||% rep(NA, length(ids))
    ifelse(is.na(v), default, v)
  }
  text <- column("label", ids)
  shape <- column("shape", names(shapes)[1] %||% NA)
  settings <- setdiff(names(nodes), c("id", "label", "shape", "x", "y", "width", "height"))
  make <- function(i, x = 0, y = 0) {
    f <- if (is.na(shape[i])) shapes[[1]] else shapes[[shape[i]]]
    extra <- lapply(stats::setNames(settings, settings), \(s) nodes[[s]][k[i]])
    extra <- extra[!vapply(extra, is.na, logical(1))]
    do.call(f, c(
      list(center = ob_point(x, y), label = node_label(text[i]), id = ids[i]),
      extra
    ))
  }
  # sizes come from the shapes themselves
  boxes <- lapply(seq_along(ids), \(i) make(i)@bounding_box)
  sizes <- data.frame(
    id = ids,
    width = vapply(boxes, \(b) b@width, numeric(1)),
    height = vapply(boxes, \(b) b@height, numeric(1))
  )
  sizes$x <- column("x", NA_real_)
  sizes$y <- column("y", NA_real_)
  lay <- graph_layout(edges, sizes, direction, node_sep, layer_sep)
  sizes$x <- lay$x
  sizes$y <- lay$y
  made <- lapply(seq_along(ids), \(i) make(i, lay$x[i], lay$y[i]))
  names(made) <- ids

  label <- edges$label %||% rep(NA_character_, nrow(edges))
  taken <- new.env()
  # arrows that run backward find their way last
  turn <- which(edges$from != edges$to)
  turn <- turn[order(attr(lay, "loops")[turn])]
  drawn <- lapply(turn, \(e) {
    i <- match(edges$from[e], ids)
    j <- match(edges$to[e], ids)
    graph_connect(
      made[[i]], made[[j]], sizes, i, j,
      route = route,
      branches = sum(edges$from == ids[i]) > 1,
      two_way = any(edges$from == ids[j] & edges$to == ids[i]),
      rows = direction %in% c("up", "down"),
      label = label[e],
      connector = connector,
      margin = margin,
      taken = taken
    )
  })
  names(drawn) <- paste0(edges$from, "->", edges$to)[turn]
  list(layout = lay, nodes = made, edges = drawn)
}

# A DAG from its arrows alone ----

tutoring <- tibble::tribble(
  ~from,        ~to,
  "Lottery",    "Tutoring",
  "Tutoring",   "Study time",
  "Study time", "Achievement",
  "Motivation", "Tutoring",
  "Motivation", "Achievement",
  "Tutoring",   "Achievement"
)

node <- redefault(ob_ellipse, a = 1.4, b = 0.6, fill = "#2B748E", color = NA)
white <- redefault(ob_label, color = "white", fill = NA, text_width = Inf)
# a color of its own, or an arrow blends the colors of the nodes it joins
arrow <- redefault(connect, resect = 2, color = "gray30")
draw <- \(d, ...) ggdiagram(...) + d$edges + d$nodes

dag <- graph_diagram(tutoring, shapes = node, node_label = white,
  connector = arrow)
# the parts are ordinary objects, picked out by name
dag$nodes$Motivation@fill <- "gray45"
dag$edges[["Motivation->Tutoring"]]@linetype <- "dashed"

# A published DAG: 13 variables and 19 arrows (Shrier & Platt, 2008; as
# given by dagitty::getExample("Shrier")) ----

shrier <- tibble::tribble(
  ~from,                      ~to,
  "Coach",                    "Fitness level",
  "Coach",                    "Team motivation",
  "Connective tissue disorder", "Neuromuscular fatigue",
  "Connective tissue disorder", "Tissue weakness",
  "Contact sport",            "Intra-game proprioception",
  "Contact sport",            "Previous injury",
  "Fitness level",            "Neuromuscular fatigue",
  "Fitness level",            "Pre-game proprioception",
  "Genetics",                 "Connective tissue disorder",
  "Genetics",                 "Fitness level",
  "Genetics",                 "Neuromuscular fatigue",
  "Intra-game proprioception", "Injury",
  "Neuromuscular fatigue",    "Injury",
  "Neuromuscular fatigue",    "Intra-game proprioception",
  "Pre-game proprioception",  "Warm-up exercises",
  "Team motivation",          "Previous injury",
  "Team motivation",          "Warm-up exercises",
  "Tissue weakness",          "Injury",
  "Warm-up exercises",        "Intra-game proprioception"
)
big <- graph_diagram(
  shrier,
  data.frame(id = c("Warm-up exercises", "Injury"), fill = c("#AD7422", "#A41E35")),
  shapes = redefault(node, a = 1.5, b = 0.75),
  node_label = white,
  connector = arrow,
  direction = "down"
)

# A flowchart with decisions and a loop ----

steps <- tibble::tribble(
  ~id,        ~label,                       ~shape,
  "apply",    "Submit the application",     "step",
  "complete", "Complete?",                  "decision",
  "ask",      "Ask for what is missing",    "step",
  "review",   "Review by the committee",    "step",
  "accept",   "Accept?",                    "decision",
  "yes",      "Send an offer",              "step",
  "no",       "Send regrets",               "step"
)
flow <- tibble::tribble(
  ~from,      ~to,        ~label,
  "apply",    "complete", NA,
  "complete", "review",   "Yes",
  "complete", "ask",      "No",
  "ask",      "apply",    NA,
  "review",   "accept",   NA,
  "accept",   "yes",      "Yes",
  "accept",   "no",       "No"
)
chart <- graph_diagram(
  flow,
  steps,
  shapes = list(
    step = redefault(ob_rectangle, width = 3, height = 1.1, vertex_radius = 0.15, fill = "#2B748E", color = NA),
    decision = redefault(ob_ellipse, a = 1.7, b = 1, m1 = 1, fill = "#AD7422", color = NA)
  ),
  node_label = white,
  connector = arrow,
  route = "elbow",
  direction = "down",
  layer_sep = 1
)

# The layout alone, in the constructor of one's choice ----

lay <- graph_layout(tutoring, data.frame(id = unique(unlist(tutoring)), width = 2.8, height = 1.2), "right")
own <- node(x = lay$x, y = lay$y, id = lay$id, label = white(lay$id))

out <- Sys.getenv("PROTO_OUT")
if (nzchar(out)) {
  save <- \(p, name, w, h) ggplot2::ggsave(file.path(out, name), p, width = w, height = h, dpi = 100, device = ragg::agg_png)
  save(draw(dag, font_size = 15), "dag.png", 8, 3)
  save(draw(big, font_size = 11), "shrier.png", 7, 9)
  save(draw(chart, font_size = 13), "flow.png", 6, 8)
  save(
    ggdiagram(font_size = 15) + own +
      connect(own[tutoring$from], own[tutoring$to], resect = 2, color = "gray30"),
    "own.png", 8, 3
  )
}
