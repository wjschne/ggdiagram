# Prototype: feedback loops in ob_path_diagram() (priorities.md, section 5)
#
# Models with loops (y1 ~ y2 with y2 ~ y1, or a -> b -> c -> a) stop with an
# error because a variable cannot be a layer past its predictors if it also
# comes before them. Two ways around that, to compare:
#
# - "together": the variables of a loop share a layer, as in most published
#   figures of nonrecursive models
# - "back": loops are cut as in ob_graph(), so that one path runs backward
#   (options(proto.loops = "back"))
#
# "together" was easier to read in every model tried, and is the default.
#
# Either way, two paths between the same two variables are drawn side by
# side, and neighbors joined by a loop are as far apart as layers are.
#
# The functions below replace internal ones after load_all(), so nothing in
# R/ changes.
#
# Run from the package root: source("dev/prototype-feedback-loops.R")
# (set the environment variables PROTO_DRAW=1 to draw the models, and PROTO_OUT
# to choose where the pictures go)

devtools::load_all(quiet = TRUE)

ns <- asNamespace("ggdiagram")
# the prototype's own functions, which the replaced ones can also see
extra <- new.env(parent = ns)
put <- function(name, f) {
  environment(f) <- extra
  utils::assignInNamespace(name, f, ns = "ggdiagram")
}
# edits to a long function, each of which must match once
patch <- function(name, ...) {
  code <- paste(deparse(get(name, ns), width.cutoff = 500, control = c("keepNA", "keepInteger", "useSource")), collapse = "\n")
  edits <- list(...)
  for (e in edits) {
    stopifnot(lengths(regmatches(code, gregexpr(e[1], code, fixed = TRUE))) == 1)
    code <- sub(e[1], e[2], code, fixed = TRUE)
  }
  put(name, eval(parse(text = code)))
}

# Which loop each variable is in ----

# the variables of a loop share a number; the others have their own
path_loops <- function(vars, edges) {
  k <- length(vars)
  reach <- diag(k) > 0
  reach[cbind(match(edges$from, vars), match(edges$to, vars))] <- TRUE
  for (i in seq_len(k)) {
    reach <- reach | outer(reach[, i], reach[i, ], `&`)
  }
  stats::setNames(apply(reach & t(reach), 1, \(r) which(r)[1]), vars)
}

# The order of the variables of one loop along their layer: neighbors in the
# loop side by side, as far as possible, and otherwise as they are now
path_loop_order <- function(members, edges) {
  k <- length(members)
  inside <- edges[edges$from %in% members & edges$to %in% members, ]
  if (k < 3 || k > 7) {
    return(members)
  }
  perms <- function(v) {
    if (length(v) < 2) {
      return(list(v))
    }
    do.call(c, lapply(seq_along(v), \(i) lapply(perms(v[-i]), \(p) c(v[i], p))))
  }
  all <- perms(seq_len(k))
  from <- match(inside$from, members)
  to <- match(inside$to, members)
  cost <- vapply(all, \(p) {
    at <- order(p)
    sum(abs(at[from] - at[to])) + 1e-3 * sum(outer(at, at, `>`)[upper.tri(diag(k))])
  }, numeric(1))
  members[all[[which.min(cost)]]]
}

add <- function(name, f) {
  if (is.function(f)) environment(f) <- extra
  assign(name, f, envir = extra)
}
add("path_loops", path_loops)
add("path_loop_order", path_loop_order)

# Layers ----

put("path_ranks", function(vars, edges, call = rlang::caller_env()) {
  edges <- unique(edges[edges$from != edges$to, ])
  if (identical(getOption("proto.loops"), "back")) {
    edges <- edges[!graph_loops(vars, edges), ]
  }
  # a loop is one step: its variables are one layer past whatever outside
  # the loop comes before any of them
  loop <- path_loops(vars, edges)
  rank <- integer(0)
  visit <- function(l) {
    key <- as.character(l)
    if (is.na(rank[key])) {
      from <- setdiff(unique(loop[edges$from[loop[edges$to] == l]]), l)
      rank[key] <<- if (length(from) == 0) 1L else 1L + max(vapply(from, visit, integer(1)))
    }
    rank[[key]]
  }
  stats::setNames(vapply(loop, visit, integer(1)), vars)
})

patch(
  "path_layout",
  # reading order: the variables of a loop are together
  c(
    "reading <- stats::setNames(order(order(sr, seq_along(vars))), vars)",
    "loop <- path_loops(vars, regressions)
  if (identical(getOption(\"proto.loops\"), \"back\")) loop[] <- seq_along(vars)
  looped <- loop %in% loop[duplicated(loop)]
  in_order <- vars[order(sr, loop, seq_along(vars))]
  for (l in unique(loop[looped])) {
    k <- which(loop[in_order] == l)
    in_order[k] <- path_loop_order(in_order[k], regressions)
  }
  reading <- if (any(looped)) {
    stats::setNames(match(vars, in_order), vars)
  } else {
    stats::setNames(order(order(sr, seq_along(vars))), vars)
  }
  # neighbors joined by a path of a loop are as far apart as layers are
  loop_gap <- function(layer, gaps) {
    for (i in seq_along(gaps)) {
      a <- layer[i]
      b <- layer[i + 1]
      joined <- any(regressions$from == a & regressions$to == b | regressions$from == b & regressions$to == a)
      if (loop[[a]] == loop[[b]] && joined) {
        half <- c(along[[a]], along[[b]]) / 2
        half[is.na(half)] <- path_observed_half
        gaps[i] <- max(gaps[i], sum(half) + (layer_sep %||% path_default_layer_sep))
      }
    }
    gaps
  }"
  ),
  c(
    "u[first] <- cumsum(c(0, label_gap(first, base_spacing(first, node_spacing))))",
    "u[first] <- cumsum(c(0, loop_gap(first, label_gap(first, base_spacing(first, node_spacing)))))"
  ),
  c(
    "    o <- order(wanted)
    gaps <- label_gap(layer[o], base_spacing(layer, node_spacing, extra))",
    "    # the variables of a loop trade places, so that neighbors in it are
    # neighbors in the layer
    for (l in unique(loop[layer][duplicated(loop[layer])])) {
      k <- which(loop[layer] == l)
      now <- layer[k][order(wanted[k])]
      best <- path_loop_order(now, regressions)
      wanted[match(best, layer)] <- sort(wanted[k])
    }
    o <- order(wanted)
    gaps <- loop_gap(layer[o], label_gap(layer[o], base_spacing(layer, node_spacing, extra)))"
  )
)

# Without latent variables, a path that arcs over others in its layer meets
# the first and last variables where their variances are, so those go to the
# ends of the layer, as they do in middle layers
path_outward_now <- get("path_outward", ns)
assign("path_outward_now", path_outward_now, envir = extra)
put("path_outward", function(lay, direction) {
  out <- path_outward_now(lay, direction)
  ends <- attr(lay, "arced")
  if (length(ends$first) > 0) {
    rows <- direction %in% c("up", "down")
    out[ends$first] <- if (rows) 180 else 90
    out[ends$last] <- if (rows) 0 else 270
  }
  out
})
path_layout_now <- get("path_layout", ns)
assign("path_layout_now", path_layout_now, envir = extra)
put("path_layout", function(model, direction = NULL, ...) {
  lay <- path_layout_now(model, direction = direction, ...)
  if (!is.data.frame(model) || any(model$op == "=~") || !any(model$op == "~")) {
    return(lay)
  }
  # a loop with nothing before it is the only layer: a row, unless the
  # layers are asked to run sideways (the direction cannot be read back from
  # one layer, so it is kept)
  if (max(lay$rank) == 1) {
    direction <- direction %||% "up"
    lay <- path_layout_now(model, direction = direction, ...)
    attr(lay, "direction") <- direction
  }
  r <- model[model$op == "~", ]
  a <- match(r$rhs, lay$id)
  b <- match(r$lhs, lay$id)
  far <- lay$rank[a] == lay$rank[b] & abs(lay$order[a] - lay$order[b]) > 1
  if (any(far)) {
    ranks <- unique(lay$rank[a[far]])
    attr(lay, "arced") <- list(
      first = lay$id[lay$rank %in% ranks & lay$order == 1],
      last = unlist(lapply(ranks, \(k) utils::tail(lay$id[lay$rank == k], 1)))
    )
  }
  lay
})

path_direction_now <- get("path_direction", ns)
assign("path_direction_now", path_direction_now, envir = extra)
put("path_direction", function(lay) attr(lay, "direction") %||% path_direction_now(lay))

# Two paths between the same two variables ----

# How far each path is from the line between the centers, at most
path_pair_half <- 0.42

path_two_way <- function(x, r) {
  if (r$role != "regression") {
    return(FALSE)
  }
  any(vapply(x@recipes, \(o) o$role == "regression" && identical(o$vars, rev(r$vars)), logical(1)))
}

# Where the line beside the one between the centers of `from` and `to`
# leaves and meets the nodes: `off` to the left of the direction of the path
path_beside <- function(from, to, off) {
  a <- c(from@center@x, from@center@y)
  b <- c(to@center@x, to@center@y)
  along <- (b - a) / sqrt(sum((b - a)^2))
  left <- c(-along[2], along[1])
  # the point of the node's edge at the offset, found by halving the angle
  edge <- function(node, at, toward) {
    base <- atan2(toward[2], toward[1])
    gap <- function(turn) {
      p <- node@point_at(radian(base + turn))
      sum((c(p@x, p@y) - at) * left) - off
    }
    turn <- stats::uniroot(gap, c(-pi / 2, pi / 2) * 0.98, tol = 1e-9)$root
    p <- node@point_at(radian(base + turn))
    ob_point(p@x, p@y)
  }
  list(from = edge(from, a, along), to = edge(to, b, -along))
}

add("path_pair_half", path_pair_half)
add("path_two_way", path_two_way)
add("path_beside", path_beside)

path_geometry_now <- get("path_geometry", ns)
assign("path_geometry_now", path_geometry_now, envir = extra)
put("path_geometry", function(x, r, reach = NULL, call = rlang::caller_env()) {
  args <- path_geometry_now(x, r, reach = reach, call = call)
  if (!path_two_way(x, r) || any(c("from", "to") %in% names(r$settings))) {
    return(args)
  }
  bend <- args$arc_bend
  if (is.null(bend)) {
    # traffic keeps to the right, so the two never cross
    ends <- path_beside(path_node(x, r$vars[1]), path_node(x, r$vars[2]), -path_pair_half)
    args[names(ends)] <- ends
    # each label nearer the start of its own path
    if (S7::S7_inherits(args$label, ob_label) && length(r$label_settings) == 0) {
      args$label@position <- 0.42
    }
  } else if (is.null(r$settings$arc_bend) && path_skipped(x@layout, r$vars[1], r$vars[2]) > 0) {
    # one arc inside the other
    if (match(r$vars[1], x@layout$id) > match(r$vars[2], x@layout$id)) {
      args$arc_bend <- bend * 1.4
    }
  }
  args
})

# Shares of variance ----

# In a loop, the residual of a variable comes back to it, so its share is its
# total effect on the variable, squared, times its variance. (Without a loop,
# that total effect is 1.)
patch(
  "path_shares",
  c("effect <- m$total[y, ]", "effect <- m$total[y, ]\n    residual <- unname(effect[y]^2 * residual)")
)

# Models ----

out <- Sys.getenv("PROTO_OUT", tempdir())
save_as <- function(name, dg, width = 7, height = 5) {
  p <- ggdiagram() + dg
  ggplot2::ggsave(file.path(out, paste0(name, ".png")), p, width = width, height = height, dpi = 100, bg = "white")
  invisible(dg)
}

proto_models <- list(
  # two variables that affect one another, each with its own instrument
  reciprocal = "
    y1 ~ .4*x1 + .3*y2
    y2 ~ .5*x2 + .2*y1
    x1 ~~ .3*x2
    y1 ~~ .2*y2
  ",
  # the same, with an outcome of both, so the loop is in a middle layer
  middle = "
    y1 ~ .4*x1 + .3*y2
    y2 ~ .5*x2 + .2*y1
    x1 ~~ .3*x2
    z ~ .4*y1 + .3*y2
  ",
  # a loop of three
  three = "
    y1 ~ .4*x1 + .3*y3
    y2 ~ .4*x2 + .4*y1
    y3 ~ .3*x3 + .4*y2
  ",
  # latent variables
  latent = "
    F1 =~ .7*a1 + .8*a2 + .6*a3
    F2 =~ .7*b1 + .8*b2 + .6*b3
    F3 =~ .7*c1 + .8*c2 + .6*c3
    F2 ~ .5*F1 + .3*F3
    F3 ~ .4*F2
  ",
  # loops with nothing before them, and every pair joined both ways
  triangle = "
    a ~ .3*b + .2*c
    b ~ .3*a + .1*c
    c ~ .2*a + .3*b
  ",
  # four in a ring, written out of order
  ring = "
    d ~ .4*c
    b ~ .4*a
    a ~ .3*d + .5*x
    c ~ .4*b
  ",
  # a loop of three latent variables
  latent_three = "
    F1 =~ .7*a1 + .8*a2 + .6*a3
    F2 =~ .7*b1 + .8*b2 + .6*b3
    F3 =~ .7*c1 + .8*c2 + .6*c3
    F2 ~ .4*F1
    F3 ~ .4*F2
    F1 ~ .3*F3
  ",
  # a loop whose variables are not neighbors, with residuals that covary
  latent_apart = "
    F1 =~ .7*a1 + .8*a2
    F2 =~ .7*b1 + .8*b2
    F3 =~ .7*c1 + .8*c2
    F1 ~ .3*F3 + .5*F2
    F3 ~ .4*F1
    F1 ~~ .2*F3
  "
)

if (nzchar(Sys.getenv("PROTO_DRAW"))) {
  for (k in names(proto_models)) {
    save_as(k, ob_path_diagram(proto_models[[k]], estimates = "est"))
  }
}
