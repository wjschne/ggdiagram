# Building and rebuilding the parts of a path diagram ----

#' The part of a path diagram that a maker's objects go in
#' @keywords internal
#' @noRd
path_part <- function(maker) {
  switch(
    maker,
    path = "paths",
    variance = "variances",
    covariance = "covariances"
  )
}

#' A node of a path diagram by name, without its style (for connectors)
#' @keywords internal
#' @noRd
path_node <- function(x, v) {
  # while path_rebuild() makes connectors, the nodes do not change, so each
  # is made bare once (a connector asks for its nodes several times)
  cache <- path_node_cache$nodes
  if (!is.null(cache)) {
    node <- cache[[v]]
    if (is.null(node)) {
      node <- path_node_uncached(x, v)
      path_node_cache$nodes[[v]] <- node
    }
    return(node)
  }
  path_node_uncached(x, v)
}

# the bare nodes of the diagram path_rebuild() is making connectors for
path_node_cache <- new.env(parent = emptyenv())

path_node_uncached <- function(x, v) {
  if (startsWith(v, "e_") && !(v %in% x@layout$id)) {
    return(path_bare_of(x@errors, v))
  }
  if (startsWith(v, "1_") && !(v %in% x@layout$id)) {
    return(path_bare(x@intercepts[v]))
  }
  type <- x@layout$type[match(v, x@layout$id)]
  if (type == "intercept") {
    return(path_bare(x@intercepts[v]))
  }
  # (a "part" is one of the two of a score, in a two-level model)
  if (type == "composite") {
    return(path_bare_of(x@composites, v))
  }
  path_bare_of(if (type %in% c("latent", "part")) x@latent else x@observed, v)
}

#' path_bare() of the shape with id `v`, made from the shapes' properties
#' for circles and ellipses rather than from `o[v]`, which makes the whole
#' styled shape first
#' @keywords internal
#' @noRd
path_bare_of <- function(o, v) {
  is_ellipse <- S7::S7_inherits(o, ob_ellipse)
  if (!is_ellipse && !S7::S7_inherits(o, ob_circle)) {
    return(path_bare(o[v]))
  }
  k <- match(v, o@id)
  if (length(k) != 1 || is.na(k)) {
    return(path_bare(o[v]))
  }
  pick <- \(p) if (length(p) == 1) p else p[k]
  center <- o@center
  center <- ob_point(center@x[k], center@y[k])
  if (is_ellipse) {
    ob_ellipse(
      center = center,
      a = pick(o@a),
      b = pick(o@b),
      angle = pick(o@angle),
      m1 = pick(o@m1),
      m2 = pick(o@m2),
      id = o@id[k]
    )
  } else {
    ob_circle(center = center, radius = pick(o@radius), id = o@id[k])
  }
}

#' The arguments of a connector that depend on the layout: its nodes, and
#' the direction of a variance, the arc of a path that passes over nodes,
#' and the side, angle, and looseness of a covariance
#' @keywords internal
#' @noRd
path_geometry <- function(x, r, reach = NULL, width = NULL, call = rlang::caller_env()) {
  if (r$role != "moderation") {
    # (a moderator's arrow ends on a path that has just been drawn)
    x <- path_level_view(x, r$vars)
  }
  lay <- x@layout
  args <- r$args
  if (r$role %in% c("loading", "regression")) {
    args$from <- path_node(x, r$vars[1])
    args$to <- path_node(x, r$vars[2])
    args$arc_bend <- path_bend(x, r, reach = reach)
    back <- path_way_back(x, r)
    if (!is.null(back) && is.null(args$arc_bend) && !any(c("from", "to", "arc_bend") %in% names(r$settings))) {
      beside <- path_beside(x, r, back, args$label)
      args[names(beside)] <- beside
    } else if (is.null(args$arc_bend) && !any(c("to", "arc_bend") %in% names(r$settings))) {
      args$to <- path_loading_end(x, r) %||% args$to
    }
    if (length(x@interval_settings) > 0) {
      args$to <- path_interval_end(x, r, reach = reach) %||% args$to
    }
    if (path_is_weight(r)) {
      # the arrow runs the other way
      args[c("from", "to")] <- args[c("to", "from")]
      if (!is.null(args$arc_bend)) {
        args$arc_bend <- -args$arc_bend
      }
    }
  } else if (r$role == "moderation") {
    ends <- path_moderation_ends(x, r, reach = reach)
    args[names(ends)] <- ends
    # (where on the path it ends, which its maker is given as a point)
    r$settings$to_position <- NULL
  } else if (r$role == "part") {
    args$from <- path_node(x, r$vars[1])
    args$to <- path_node(x, r$vars[2])
  } else if (r$role == "error") {
    args$from <- path_node(x, paste0("e_", r$vars))
    args$to <- path_node(x, r$vars)
  } else if (r$role == "intercept") {
    args$from <- path_node(x, paste0("1_", r$vars))
    args$to <- path_node(x, r$vars)
  } else if (r$role == "variance") {
    v <- r$vars
    args$x <- path_node(x, if (isTRUE(r$on_error)) paste0("e_", v) else v)
    # the side given with restyle(), if any, or the outer side
    where <- r$settings$where %||% x@outward[[v]]
    if (!S7::S7_inherits(where, ob_angle)) {
      where <- degree(where)
    }
    args$where <- x@outward[[v]]
    if (path_shares_width(x, r)) {
      args$width <- width
    }
    toward <- where@degree
    g <- which(x@layout$rank == 0)
    if (length(g) == 1 && is.null(r$settings$where) && isTRUE(x@layout$rank[match(v, x@layout$id)] == 1)) {
      # turned back, away from the general factor's loading on the next one
      back <- x@outward[[x@layout$id[g]]]
      toward <- toward - path_corner_label * path_corner_side(x, v, back)
    }
    args$label <- edge_label(args$label, outward = toward)
  } else if (r$role == "covariance" && isTRUE(r$on_error)) {
    ends <- multilevel_covariance(x, r)
    args[names(ends)] <- ends
  } else if (r$role == "covariance" && path_joins_errors(x, r)) {
    ends <- path_error_covariance(x, r)
    args[names(ends)] <- ends
  } else if (r$role == "covariance") {
    e <- path_cov_ends(x, r)
    args$x <- path_node(x, e$a)
    args$y <- path_node(x, e$b)
    # The angle, from the line between the nodes, at which the curve leaves
    # them: 45 degrees, to leave room for variances on the outer sides;
    # wider over skipped nodes, so the arrowheads do not land where those of
    # neighboring covariances do, and the curve rises above the variances of
    # the nodes in between; 90 degrees (the outer sides) when the sides are
    # free. Observed variables with residuals on that side have shallow curves
    # beside them (path_cov_beside()), unless restyle() sets how they leave;
    # then those of neighbors leave at 55 degrees where it does not say, as
    # at 45 the curve would join their facing corners
    widened <- !e$free && (e$skipped > 0 || e$crowded)
    theta <- if (e$free) {
      90
    } else if (e$crowded) {
      55
    } else if (widened) {
      min(45 + 15 * e$skipped, 75)
    } else {
      45
    }
    if (e$faces) {
      # a shallow curve
      args$x <- path_facing_point(x, e$a, e$v)
      args$y <- path_facing_point(x, e$b, -e$v)
      args$theta <- 30
    } else if (e$around) {
      ends <- path_cov_around(x, r, e)
      args[names(ends)] <- ends
    } else if (e$free) {
      # ends spread along the free sides, so that covariances sharing a
      # side do not meet there
      side <- atan2(e$v[[2]], e$v[[1]]) * 180 / pi + 90
      args$x <- path_side_point(x, e$a, e$b, side)
      args$y <- path_side_point(x, e$b, e$a, side)
      if (!path_draws_arc(x, r)) {
        args$theta <- theta
      }
    } else if (path_draws_arc(x, r)) {
      # An arc ignores theta and looseness (and warns). It is drawn between
      # the nodes themselves, as ob_covariance() draws it: on the circle
      # through their centers, cut at their edges. The order of the nodes
      # (from path_cov_ends()) makes it bulge away from the diagram's center.
      NULL
    } else if (e$beside && !any(c("theta", "where") %in% names(r$settings))) {
      ends <- path_cov_beside(x, r, e, width)
      args[names(ends)] <- ends
    } else if (widened) {
      span <- sqrt(sum(e$v^2))
      args$theta <- theta
      # loose enough to clear the variances of the skipped nodes at a
      # looseness of 1, times the looseness of the covariance maker
      args$looseness <- max(
        1,
        2 * path_clearance / (0.75 * sin(theta * pi / 180) * span)
      ) * path_maker_looseness(x@makers[[r$maker]])
    }
  }
  args <- Filter(Negate(is.null), args)
  # settings given with restyle() win over the computed ones
  args[names(r$settings)] <- r$settings
  path_anchor_ends(x, r, args, call = call)
}

# The distance between the ends of a variance, as a share of the side of the
# node that it is on: on a typical node, wide enough for the curve to be seen
# between its arrowheads in a small figure (at 6 by 4 inches with nine
# indicators, 0.4 left only the heads), and at most what fits on the smallest
# node. Where covariances crowd a side, it is less, but at least `crowded`
path_variance_share <- c(typical = 0.5, crowded = 0.4, smallest = 0.6)

# The part of a side, from its middle (0) to its corner (1), that the ends of
# covariances beside a variance can use, for up to two of them and for more,
# and the distance between two ends that keeps their arrowheads apart
path_beside_room <- c(few = 0.8, many = 0.9, gap = 0.16)

#' The most covariances that end on the same half of a side of a variable,
#' beside its variance or error node
#' @keywords internal
#' @noRd
path_most_beside <- function(x) {
  ends <- lapply(x@recipes, \(r) {
    if (r$role != "covariance" || isTRUE(r$on_error) || path_joins_errors(x, r) || path_draws_arc(x, r)) {
      return(NULL)
    }
    e <- path_cov_ends(x, r)
    if (e$beside) {
      way <- sign(round(e$v, 6))
      c(paste(c(e$a, way), collapse = " "), paste(c(e$b, -way), collapse = " "))
    }
  })
  max(0, table(unlist(ends)))
}

#' Where a loading meets an indicator that it shares with other loadings
#'
#' They are spread evenly around the middle of the side that faces their
#' latent variables, in the order of the latent variables (PATH-11 in
#' `dev/PRINCIPLES.md`). Aimed at the center, those from far away land at a
#' corner, on the arrowheads of the next indicator. The loadings of a general
#' factor, or of an intercept and slope, already arrive apart, and their labels
#' have less room if they are drawn together.
#' @returns a point, or `NULL` to aim at the center, as other loadings do
#' @keywords internal
#' @noRd
path_loading_end <- function(x, r) {
  side <- path_loading_side(x, r)
  if (is.null(side)) {
    return(NULL)
  }
  lay <- x@layout
  v <- r$vars[2]
  # that of the general factor of a bifactor model is beside the variance
  if (isTRUE(lay$rank[match(r$vars[1], lay$id)] == 0)) {
    node <- path_node(x, v)
    middle <- node@point_at(degree(side))
    drawn <- \(role) any(vapply(x@recipes, \(q) q$role == role && q$vars[1] == v, logical(1)))
    turn <- if (drawn("variance") || drawn("error")) path_corner_side(x, v, side) else 0
    # (that of the middle indicator less, as the next one's leans toward it,
    # unless it would go through an error node)
    away <- unlist(lay[match(v, lay$id), c("x", "y")]) - unlist(lay[match(r$vars[1], lay$id), c("x", "y")])
    aim <- path_corner_aim / if (min(abs(away)) < 1e-6 && !drawn("error")) 2 else 1
    corner <- node@point_at(degree(side - 45 * turn))
    target <- middle + (corner - middle) * aim
    return(node@point_at((target - node@center)@theta))
  }
  shared <- Filter(
    \(q) q$role == "loading" && q$vars[2] == v && identical(path_loading_side(x, q), side),
    x@recipes
  )
  factors <- vapply(shared, \(q) q$vars[1], character(1))
  n <- length(factors)
  if (n < 2 || any(vapply(factors, \(f) path_is_general(x, f), logical(1)))) {
    return(NULL)
  }
  # along the side, so that latent variables are in the order of their ends
  t <- c(cos((side - 90) * pi / 180), sin((side - 90) * pi / 180))
  k <- match(factors, lay$id)
  at <- rank(lay$x[k] * t[1] + lay$y[k] * t[2], ties.method = "first")[factors == r$vars[1]][1]
  node <- path_node(x, v)
  middle <- node@point_at(degree(side))
  extent <- (node@point_at(degree(side + 90)) - node@point_at(degree(side - 90)))@r
  # near enough to the middle to point at it, with room for the arrowheads
  offset <- (at - (n + 1) / 2) * extent * min(0.25, 0.8 / n)
  target <- middle + ob_point(offset * t[1], offset * t[2])
  node@point_at((target - node@center)@theta)
}

#' Which way the variance of an indicator of a general factor is turned from
#' `side` (degrees): 1 counterclockwise, -1 clockwise, or 0 if it is not
#' @keywords internal
#' @noRd
path_corner_side <- function(x, v, side) {
  turned <- ((x@outward[[v]] %||% side) - side + 180) %% 360 - 180
  if (abs(turned) < 90) sign(round(turned, 6)) else 0
}

#' Whether a latent variable shares every one of its indicators with another
#' @keywords internal
#' @noRd
path_is_general <- function(x, f) {
  loadings <- Filter(\(q) q$role == "loading", x@recipes)
  on <- vapply(loadings, \(q) q$vars[2], character(1))
  mine <- vapply(loadings, \(q) q$vars[1] == f, logical(1))
  all(on[mine] %in% on[!mine])
}

#' The ids of loadings that share an indicator with the given ones
#' @keywords internal
#' @noRd
path_sharing_indicator <- function(x, ids) {
  loads_on <- vapply(
    x@recipes,
    \(r) if (r$role == "loading") r$vars[2] else NA_character_,
    character(1)
  )
  chosen <- loads_on[names(loads_on) %in% ids]
  names(loads_on)[!is.na(loads_on) & loads_on %in% chosen]
}

#' The side of an indicator (degrees) that faces its latent variable: the top
#' or bottom of indicators in a row, and the left or right in a column
#' @keywords internal
#' @noRd
path_loading_side <- function(x, r) {
  lay <- x@layout
  v <- match(r$vars[2], lay$id)
  f <- match(r$vars[1], lay$id)
  if (r$role != "loading" || is.na(v) || is.na(f) || lay$type[v] != "observed") {
    return(NULL)
  }
  siblings <- vapply(
    Filter(\(q) q$role == "loading" && q$vars[1] == r$vars[1], x@recipes),
    \(q) q$vars[2],
    character(1)
  )
  k <- match(siblings, lay$id)
  d <- c(lay$x[f] - lay$x[v], lay$y[f] - lay$y[v])
  spread <- c(diff(range(lay$x[k])), diff(range(lay$y[k])))
  level <- if (near_equal(spread[1], spread[2])) abs(d[2]) >= abs(d[1]) else spread[1] > spread[2]
  out <- if (level) d[2] else d[1]
  # a latent variable beside the row would reach the side at a glancing angle
  if (abs(out) < 0.25 * sqrt(sum(d^2))) {
    return(NULL)
  }
  if (level) (if (out > 0) 90 else 270) else (if (out > 0) 0 else 180)
}

#' Whether a variance has the size and shape that all of them have: not if
#' it was given a `theta` or a `width` with restyle() or by the maker, if
#' the maker has no `width`, or on an error node, which is too small
#' @keywords internal
#' @noRd
path_shares_width <- function(x, r) {
  if (r$role != "variance" || isTRUE(r$on_error) || any(c("theta", "width") %in% names(r$settings))) {
    return(FALSE)
  }
  given <- formals(x@makers[[r$maker]])
  "width" %in% names(given) && is.null(given$width) && identical(given$theta, formals(ob_variance)$theta)
}

#' The distance between the ends of every variance of a diagram
#'
#' Variances have one size and shape (PATH-13 in `dev/PRINCIPLES.md`). It
#' suits the typical (median) side of the latent or of the observed variables,
#' whichever is shorter, so that one small node does not make every variance
#' tiny, unless that would be too wide for the smallest.
#' @returns a number, or `NULL` if no variances share a width
#' @keywords internal
#' @noRd
path_variance_width <- function(x) {
  shared <- Filter(\(r) path_shares_width(x, r), x@recipes)
  if (length(shared) == 0) {
    return(NULL)
  }
  vars <- vapply(shared, \(r) r$vars, character(1))
  sides <- vapply(vars, \(v) path_residual_side(x, v), numeric(1))
  typical <- Inf
  smallest <- Inf
  for (part in c("latent", "composites", "observed")) {
    nodes <- S7::prop(x, part)
    if (is.null(nodes)) {
      next
    }
    # all the nodes at once, as in path_reaches()
    at <- sides[match(nodes@id, vars)]
    mine <- !all(is.na(at))
    if (!mine) {
      # observed variables with no such variances (e.g., with error nodes) still
      # set the size, so that it is the same however residuals are drawn, and
      # those of latent variables leave room for the covariances beside them
      if (part != "observed") {
        next
      }
      at <- vapply(nodes@id, \(v) as.numeric(x@outward[[v]] %||% NA), numeric(1))
      if (all(is.na(at))) {
        next
      }
    }
    has <- !is.na(at)
    at[!has] <- 0
    a <- nodes@point_at(degree(at + 90))
    b <- nodes@point_at(degree(at - 90))
    side <- sqrt((a@x - b@x)^2 + (a@y - b@y)^2)[has]
    typical <- min(typical, stats::median(side))
    if (mine) {
      smallest <- min(smallest, side)
    }
  }
  if (is.finite(smallest)) {
    share <- path_variance_share[["typical"]]
    k <- path_most_beside(x)
    if (k > 1) {
      room <- path_beside_room[[if (k > 2) "many" else "few"]] - k * path_beside_room[["gap"]]
      share <- min(share, max(room, path_variance_share[["crowded"]]))
    }
    min(
      typical * share,
      smallest * path_variance_share[["smallest"]]
    )
  }
}

#' Ends of a connector set with restyle() as anchors
#'
#' `from` and `to` given as an anchor (a name such as `"north"`, or an
#' angle) are looked up on the node each time the connector is made, so
#' they follow the node when it moves. For a covariance, `from` is the
#' first variable of its id and `to` the second; when only one end is
#' anchored, the other is where the curve would otherwise leave its node.
#' @keywords internal
#' @noRd
path_anchor_ends <- function(x, r, args, call = rlang::caller_env()) {
  ends <- switch(
    r$role,
    loading = ,
    regression = list(from = r$vars[1], to = r$vars[2]),
    moderation = list(from = r$vars[1]),
    error = list(from = paste0("e_", r$vars), to = r$vars),
    intercept = list(from = paste0("1_", r$vars), to = r$vars),
    covariance = list(from = r$vars[1], to = r$vars[2]),
    NULL
  )
  on_error <- path_joins_errors(x, r)
  if (on_error) {
    ends <- lapply(ends, \(v) paste0("e_", v))
  }
  if (is.null(ends)) {
    return(args)
  }
  is_anchor <- \(a) {
    is.character(a) || is.numeric(a) || S7::S7_inherits(a, ob_angle)
  }
  anchored <- Filter(\(e) is_anchor(r$settings[[e]]), intersect(c("from", "to"), names(ends)))
  if (length(anchored) == 0) {
    return(args)
  }
  points <- lapply(stats::setNames(anchored, anchored), \(e) {
    node_anchor(path_node(x, ends[[e]]), r$settings[[e]], e, call)
  })
  if (r$role != "covariance") {
    args[anchored] <- points
    return(args)
  }
  # a covariance is made from `x` and `y`, in the order it is drawn
  args$from <- NULL
  args$to <- NULL
  slot <- if (isTRUE(r$on_error)) {
    \(e) if (e == "to") "x" else "y"
  } else {
    first <- if (on_error) path_error_cov_ends(x, r)$a else path_cov_ends(x, r)$a
    \(e) if (r$vars[if (e == "from") 1 else 2] == first) "x" else "y"
  }
  for (e in anchored) {
    args[[slot(e)]] <- points[[e]]
  }
  # the other end, if still a node, becomes the point the curve leaves from
  for (k in c("x", "y")) {
    if (!S7::S7_inherits(args[[k]], ob_point)) {
      other <- if (k == "x") args$y else args$x
      theta <- args$theta %||% 45
      d <- (other - args[[k]]@center)@theta@degree
      args[[k]] <- args[[k]]@point_at(
        degree(if (k == "x") d + theta else d + theta * -1)
      )
    }
  }
  args
}

#' The ends of a covariance, in the order in which it is drawn
#'
#' The curve bulges to the left of `a` -> `b`, away from the middle of the
#' layout. `v` is the vector from `a` to `b` in the layout, `skipped` the
#' number of nodes between them, and `free` whether they are observed
#' variables of the same rank and neither has a variance or error node on
#' its outer side. Covariances of latent variables are never free: they
#' leave their nodes as they would beside variances, which suits the round
#' nodes better than ends spread along a side.
#' @keywords internal
#' @noRd
path_cov_ends <- function(x, r) {
  x <- path_level_view(x, r$vars)
  lay <- x@layout
  a <- r$vars[1]
  b <- r$vars[2]
  pa <- unlist(lay[lay$id == a, c("x", "y")])
  pb <- unlist(lay[lay$id == b, c("x", "y")])
  v <- pb - pa
  around <- path_cov_goes_around(x, r)
  w <- if (around) {
    # (the curve is on the side of the next layer)
    -path_forward(x@direction)
  } else {
    (attr(lay, "middle") %||% c(mean(lay$x), mean(lay$y))) - (pa + pb) / 2
  }
  if (-v[[2]] * w[[1]] + v[[1]] * w[[2]] > 0) {
    tmp <- a
    a <- b
    b <- tmp
    v <- -v
  }
  # a variable moved with place() or nudge() is in no layer (`NA`)
  moved <- anyNA(lay$rank[match(c(a, b), lay$id)])
  if (!is.null(r$first) && a != r$first && !(moved && isTRUE(r$unless_moved))) {
    # (its side is set: path_wave_connectors(), path_columns_connectors())
    tmp <- a
    a <- b
    b <- tmp
    v <- -v
  }
  same_rank <- isTRUE(lay$rank[lay$id == a] == lay$rank[lay$id == b])
  # the side the curve bulges toward, and whether a variance or error node
  # of either variable is there
  side <- atan2(v[[2]], v[[1]]) * 180 / pi + 90
  occupied <- vapply(c(a, b), \(n) {
    at <- path_residual_side(x, n)
    !is.null(at) && abs(((at - side + 180) %% 360) - 180) < 45
  }, logical(1))
  latent <- lay$type[match(c(a, b), lay$id)] %in% path_construct_types
  skipped <- path_skipped(lay, a, b)
  faces <- !any(latent) && skipped == 0 && path_cov_faces(x, r, a, b, v)
  list(
    a = a,
    b = b,
    v = v,
    skipped = skipped,
    # between the facing sides of neighbors
    faces = faces,
    # from facing sides, around the variables between them
    around = around,
    free = same_rank && !any(occupied) && !any(latent) && !faces && !around,
    # observed variables with a residual on the side the curve bulges to
    beside = same_rank && any(occupied) && !any(latent) && !faces && !around,
    # observed neighbors with a residual on the side the curve bulges to:
    # their facing corners are too close for a curve at 45 degrees
    crowded = same_rank && skipped == 0 && any(occupied) && !any(latent) && !faces
  )
}

#' The side (degrees) of a variable's variance or error node, or `NULL` if
#' it has neither
#' @keywords internal
#' @noRd
path_residual_side <- function(x, v) {
  variance <- x@recipes[[paste(v, "~~", v)]]
  if (!is.null(variance)) {
    where <- variance$settings$where %||% x@outward[[v]]
    if (!S7::S7_inherits(where, ob_angle)) {
      where <- degree(where)
    }
    return(where@degree)
  }
  if (!is.null(x@recipes[[paste0("e_", v, " -> ", v)]])) {
    return(path_error_where(x, v))
  }
  NULL
}

#' Where a covariance with a free side meets node `v`
#'
#' The covariances that meet `v` on its free side (at angle `side`, in
#' degrees) are spread evenly along it. They are ordered so that the curves
#' nest: the nearer the other node, the nearer the end is to it.
#' @keywords internal
#' @noRd
path_side_point <- function(x, v, partner, side) {
  lay <- x@layout
  partners <- character(0)
  for (r in x@recipes) {
    if (r$role == "covariance" && v %in% r$vars && path_cov_ends(x, r)$free) {
      partners <- c(partners, setdiff(r$vars, v))
    }
  }
  node <- path_node(x, v)
  mid <- node@point_at(degree(side))
  if (length(partners) < 2) {
    return(mid)
  }
  # along the side
  t <- c(cos((side - 90) * pi / 180), sin((side - 90) * pi / 180))
  pv <- unlist(lay[lay$id == v, c("x", "y")])
  key <- vapply(
    partners,
    \(p) sum((unlist(lay[lay$id == p, c("x", "y")]) - pv) * t),
    numeric(1)
  )
  partners <- partners[order(1 / key)]
  k <- length(partners)
  extent <- (node@point_at(degree(side + 90)) -
    node@point_at(degree(side - 90)))@r
  offset <- (match(partner, partners) - (k + 1) / 2) * extent / (k + 1)
  target <- mid + ob_point(offset * t[1], offset * t[2])
  node@point_at((target - node@center)@theta)
}

#' A covariance of observed variables with residuals on the side it is on
#'
#' The curve starts straight out from the side, beside the residual in its
#' middle. Between neighbors it goes out about as far as a variance, and no
#' farther than its ends are apart (PATH-12 in `dev/PRINCIPLES.md`). Over
#' other variables, it clears their residuals.
#'
#' On a curve that short, a label would hide it, so between neighbors the
#' label is just beyond the curve, as that of a variance is.
#' @param e what path_cov_ends() gives
#' @param width the width of the diagram's variances, or `NULL`
#' @returns the arguments `x`, `y`, `theta`, `looseness`, and `label`
#' @keywords internal
#' @noRd
path_cov_beside <- function(x, r, e, width = NULL) {
  side <- atan2(e$v[[2]], e$v[[1]]) * 180 / pi + 90
  a <- path_beside_point(x, e$a, e$b, side, width)
  b <- path_beside_point(x, e$b, e$a, side, width)
  span <- (b - a)@r
  # How far out the curve goes at a looseness of 1. That of the default
  # covariance maker is 0.8, which makes it as deep as a variance
  loop <- 1.28 * (width %||% 0.8)
  depth <- if (e$skipped == 0) {
    # (at 0.8, no deeper than its ends are apart: PATH-12)
    min(loop, 1.2 * span)
  } else {
    path_over_depth(x, e, side, loop) + 1.1 * (e$skipped - 1)
  }
  label <- r$args$label
  if (e$skipped == 0 && S7::S7_inherits(label, ob_label)) {
    label <- edge_label(label@label, outward = side)
  }
  list(
    x = a,
    y = b,
    theta = 90,
    looseness = 2 * depth / (0.75 * span) * path_maker_looseness(x@makers[[r$maker]]),
    label = label
  )
}

#' How far out a covariance goes to clear the residuals of the variables
#' between its ends: the loop of a variance, its label, and half of the
#' covariance's own label
#' @param loop how far out a variance goes
#' @keywords internal
#' @noRd
path_over_depth <- function(x, e, side, loop) {
  lay <- x@layout
  ends <- lay[match(c(e$a, e$b), lay$id), ]
  over <- lay$id[
    lay$rank %in% ends$rank & lay$order > min(ends$order) & lay$order < max(ends$order)
  ]
  variances <- x@recipes[paste(over, "~~", over)]
  if (any(vapply(variances, is.null, logical(1)))) {
    return(path_clearance)
  }
  level <- abs(sin(side * pi / 180)) > 0.71
  # (text beside a column is larger relative to it: see path_arc_height())
  em <- path_em(lay) * if (level) 1 else 1.4
  text <- unlist(lapply(variances, \(r) if (is.character(r$args$label)) r$args$label))
  size <- label_size_estimate(c("", text), em = em)
  loop + max(if (level) size$height else size$width) + max(0.9, em)
}

#' Where a covariance meets node `v` beside its residual
#'
#' The covariances with variables on the same hand as `partner` are spread
#' over the part of the side between the residual and the corner. They are
#' ordered so that the curves nest: the nearer the other node, the nearer the
#' end is to it.
#' @keywords internal
#' @noRd
path_beside_point <- function(x, v, partner, side, width = NULL) {
  lay <- x@layout
  # along the side, toward the partner
  at <- \(id) unlist(lay[lay$id == id, c("x", "y")])
  t <- c(cos((side - 90) * pi / 180), sin((side - 90) * pi / 180))
  along <- \(id) sum((at(id) - at(v)) * t)
  hand <- sign(along(partner))
  partners <- character(0)
  for (r in x@recipes) {
    on_side <- r$role == "covariance" && v %in% r$vars && !isTRUE(r$on_error) &&
      !path_joins_errors(x, r) && !path_draws_arc(x, r)
    if (on_side && path_cov_ends(x, r)$beside) {
      partners <- c(partners, setdiff(r$vars, v))
    }
  }
  far <- vapply(partners, along, numeric(1)) * hand
  partners <- partners[order(-far)]
  partners <- partners[sort(-far) < 0]
  k <- length(partners)
  node <- path_node(x, v)
  half <- (node@point_at(degree(side + 90)) - node@point_at(degree(side - 90)))@r / 2
  # evenly spaced from the end of the variance, or from beside the arrow of an
  # error node, to short of the corner
  from <- if (paste(v, "~~", v) %in% names(x@recipes)) {
    min((width %||% 0.8) / 2, 0.6 * half)
  } else {
    0.25 * half
  }
  to <- half * path_beside_room[[if (k > 2) "many" else "few"]]
  share <- if (k < 2) 0.75 else match(partner, partners) / k
  offset <- from + share * (to - from)
  target <- node@point_at(degree(side)) + ob_point(hand * offset * t[1], hand * offset * t[2])
  node@point_at((target - node@center)@theta)
}

#' Does a covariance's recipe draw an arc?
#'
#' It does when `arc_bend` is set with `restyle()`, given to the connector, or
#' made a default of its maker (e.g., with `redefault()`).
#' @keywords internal
#' @noRd
path_draws_arc <- function(x, r) {
  ab <- r$settings$arc_bend %||% r$args$arc_bend
  if (is.null(ab)) {
    maker <- x@makers[[r$maker]]
    f <- formals(maker)$arc_bend
    ab <- tryCatch(eval(f, environment(maker)), error = \(e) NULL)
  }
  !is.null(ab)
}

#' Run `f(x)`, rebuilding connectors once at the end
#'
#' Restyling sets recipes and nodes step by step, and each step would
#' rebuild the connectors it touches (and line up the labels again). A
#' connector is made from its recipe and the nodes alone, so within `f` the
#' rebuilds are only noted (path_rebuild()), and the connectors noted are
#' rebuilt once, from the final recipes and nodes. `f` must not read the
#' connectors it has restyled. Nested calls rebuild at the outermost end.
#'
#' If `f` changed only nodes, the rebuild waits until the connectors are read
#' (path_part_getter()) or drawn, so that a chain of moves is rebuilt once.
#' The attribute `waiting` is an environment that holds the ids and `x` as it
#' is now, and then the diagram rebuilt from them, so the result is the same
#' whenever that is. The next edit adds its connectors to those that wait,
#' unless they have been read, or `x` was changed in another way since.
#' @keywords internal
#' @noRd
path_deferred <- function(x, f, call = rlang::caller_env()) {
  if (!is.null(path_defer$ids)) {
    return(f(x))
  }
  before <- character(0)
  waiting <- attr(x, "waiting", exact = TRUE)
  if (!is.null(waiting)) {
    if (is.null(waiting$drawn) && identical(path_unread(x), waiting$x)) {
      x <- path_unread(x)
      before <- waiting$ids
    } else {
      x <- path_settle(x)
    }
  }
  path_defer$ids <- before
  path_defer$now <- FALSE
  on.exit(path_defer$ids <- NULL, add = TRUE)
  x <- f(x)
  ids <- path_defer$ids
  path_defer$ids <- NULL
  if (length(ids) == 0) {
    return(x)
  }
  if (path_defer$now || !path_can_wait(x)) {
    return(path_rebuild(x, ids, call = call))
  }
  waiting <- new.env(parent = emptyenv())
  waiting$x <- x
  waiting$ids <- ids
  attr(x, "waiting") <- waiting
  x
}

# the connectors noted for path_deferred() to rebuild (`ids`, NULL outside
# it), and whether to rebuild them at its end rather than wait (`now`)
path_defer <- new.env(parent = emptyenv())

# the parts of a diagram that a rebuild can change, if path_can_wait()
path_waiting_parts <- c("recipes", "paths", "variances", "covariances", "corner_labels")

#' Whether rebuilding the connectors of a diagram can wait: not if nodes
#' move with them (intercepts and random effects) or arrows end on them
#' (moderators)
#' @keywords internal
#' @noRd
path_can_wait <- function(x) {
  !any(vapply(
    path_unread(x)@recipes,
    \(r) r$role %in% c("moderation", "intercept") || !is.null(r$rider),
    logical(1)
  ))
}

#' A diagram without what waits to be rebuilt, for reading what rebuilding
#' does not change (e.g., the names and roles in `@recipes`)
#' @keywords internal
#' @noRd
path_unread <- function(x) {
  attr(x, "waiting") <- NULL
  x
}

#' The diagram whose connectors waited, rebuilt the first time it is needed
#' @param waiting the attribute `waiting` of a diagram (path_deferred())
#' @keywords internal
#' @noRd
path_drawn <- function(waiting) {
  if (is.null(waiting$drawn)) {
    # another diagram can be read while one is being changed, so what is
    # noted for that one is put aside
    ids <- path_defer$ids
    now <- path_defer$now
    riding <- path_riding$on
    nodes <- path_node_cache$nodes
    on.exit({
      path_defer$ids <- ids
      path_defer$now <- now
      path_riding$on <- riding
      path_node_cache$nodes <- nodes
    })
    path_defer$ids <- NULL
    path_riding$on <- NULL
    path_node_cache$nodes <- NULL
    waiting$drawn <- path_rebuild(waiting$x, waiting$ids)
    waiting$x <- NULL
  }
  waiting$drawn
}

#' Put the rebuilt connectors in a diagram in which they waited
#' @keywords internal
#' @noRd
path_settle <- function(x) {
  waiting <- attr(x, "waiting", exact = TRUE)
  if (is.null(waiting)) {
    return(x)
  }
  drawn <- path_drawn(waiting)
  attr(x, "waiting") <- NULL
  # (as attributes, because the setters would change each group, too)
  for (part in path_waiting_parts) {
    attr(x, part) <- attr(drawn, part, exact = TRUE)
  }
  x
}

#' Set the text of the label of a connector in its recipe
#' @param text the text, or `NA` for no label
#' @keywords internal
#' @noRd
path_set_text <- function(r, text) {
  if (is.na(text)) {
    r$settings$label <- character(0)
    return(r)
  }
  lb <- r$settings$label
  if (S7::S7_inherits(lb, ob_label)) {
    r$settings$label@label <- text
    return(r)
  }
  r$settings$label <- NULL
  if (S7::S7_inherits(r$args$label, ob_label)) {
    r$args$label@label <- text
  } else {
    # path_geometry() places the label of a variance
    r$args$label <- if (r$role == "variance") text else edge_label(text)
  }
  r
}

#' Note in the recipes what was changed by hand (with `@`) in connectors
#' @param ids of connectors; others are ignored
#' @keywords internal
#' @noRd
path_note_by_hand <- function(x, ids) {
  ids <- intersect(ids, names(x@recipes))
  part_of <- vapply(x@recipes[ids], \(r) path_part(r$maker), character(1))
  for (part in unique(part_of)) {
    for (o in named_objects(S7::prop(x, part), ids)) {
      x@recipes[[o@id]] <- note_by_hand(x@recipes[[o@id]], o, path_set_text)
    }
  }
  x
}

#' Rebuild the connectors with the given ids from their recipes, and put
#' them where the old ones were, so that the other connectors keep any
#' changes made to them
#' @keywords internal
#' @noRd
path_rebuild <- function(x, ids, call = rlang::caller_env()) {
  # within path_deferred(), the ids are noted and rebuilt once at its end
  if (!is.null(path_defer$ids)) {
    path_defer$ids <- union(path_defer$ids, ids)
    return(x)
  }
  # the intercepts of the variables touched go beside them again, as their
  # variances may have moved, and so are redrawn
  touched <- unique(unlist(lapply(x@recipes[ids], \(r) r$vars)))
  int_ids <- names(x@recipes)[vapply(
    x@recipes,
    \(r) r$role == "intercept" && r$vars %in% touched,
    logical(1)
  )]
  x <- path_place_intercepts(x, vapply(x@recipes[int_ids], \(r) r$vars, character(1)))
  ids <- union(ids, int_ids)
  # loadings of the same indicator are spread over its side
  ids <- union(ids, path_sharing_indicator(x, ids))
  # and so are paths with bands, over that of their outcome
  ids <- union(ids, path_sharing_band(x, ids))
  # covariances leave from sides without variances, so they make way for one
  # that is moved
  moved <- unlist(lapply(x@recipes[ids], \(r) if (r$role == "variance" && !is.null(r$settings$where)) r$vars))
  beside <- vapply(x@recipes, \(r) r$role == "covariance" && any(r$vars %in% moved), logical(1))
  ids <- union(ids, names(x@recipes)[beside])
  # moderators' arrows end on paths, so they follow them
  ids <- union(ids, path_moderating(x, ids))
  # a change in the size of a node can change the width of all the variances,
  # and so where the covariances beside them go
  width <- path_variance_width(x)
  resized <- \(r) {
    !is.null(r$width) && !is.null(width) && !near_equal(r$width, width) &&
      (r$role == "covariance" || path_shares_width(x, r))
  }
  ids <- union(ids, names(Filter(resized, x@recipes)))
  # the nodes stay put while the connectors are made (path_node()); the
  # cache is dropped when they are done, and restored for an outer rebuild
  outer_cache <- path_node_cache$nodes
  path_node_cache$nodes <- list()
  on.exit(path_node_cache$nodes <- outer_cache, add = TRUE)
  for (step in c("paths", "moderations", "variances", "covariances")) {
    # (moderators' arrows come after the paths that they end on)
    part <- if (step == "moderations") "paths" else step
    in_part <- ids[vapply(
      ids,
      \(pid) {
        path_part(x@recipes[[pid]]$maker) == part &&
          (part != "paths" || (x@recipes[[pid]]$role == "moderation") == (step == "moderations"))
      },
      logical(1)
    )]
    if (length(in_part) == 0) {
      next
    }
    objects <- part_objects(S7::prop(x, part))
    old_ids <- vapply(objects, \(o) o@id, character(1))
    # the sizes of the nodes, measured once for all the paths
    reach <- if (part == "paths") path_reaches(x)
    noted <- \(pid) {
      r <- x@recipes[[pid]]
      k <- match(pid, old_ids)
      if (is.na(k)) r else note_by_hand(r, objects[[k]], path_set_text)
    }
    args_of <- \(r) {
      args <- path_geometry(x, r, reach = reach, width = width, call = call)
      # label styles given with restyle(), set before the connector is made,
      # which places its label by them (e.g., `position`), and again after,
      # in case the maker changed them
      if (length(r$label_settings) > 0 && S7::S7_inherits(args$label, ob_label)) {
        args$label <- set_label_props(args$label, r$label_settings, call)
      }
      args
    }
    ready <- list()
    if (step == "paths") {
      # where a path goes does not depend on the other paths drawn
      recipes <- lapply(stats::setNames(nm = in_part), noted)
      args <- lapply(recipes, args_of)
      ready <- path_make_together(args, lapply(recipes, \(r) x@makers[[r$maker]]))
    }
    for (pid in in_part) {
      r <- if (step == "paths") recipes[[pid]] else noted(pid)
      k <- match(pid, old_ids)
      made <- ready[[pid]] %||%
        rlang::exec(x@makers[[r$maker]], !!!(if (step == "paths") args[[pid]] else args_of(r)))
      if (length(r$label_settings) > 0 && S7::S7_inherits(made@label, ob_label)) {
        made@label <- set_label_props(made@label, r$label_settings, call)
      }
      made <- set_by_hand(made, r, call)
      r$look <- connector_look(made)
      if (r$role %in% c("variance", "covariance")) {
        r$width <- width
      }
      x@recipes[[pid]] <- r
      if (is.na(k)) {
        objects[[length(objects) + 1]] <- made
        old_ids <- c(old_ids, pid)
      } else {
        objects[[k]] <- made
      }
    }
    S7::prop(x, part) <- bind_or_null(objects)
  }
  if (length(x@corner_text) > 0) {
    x@corner_labels <- path_corner_labels(x)
  }
  path_node_cache$nodes <- outer_cache
  # rebuilt paths get their labels from their recipes, so line them up again,
  # and then slide the others clear of them
  path_set_riders(path_slide_labels(path_realign(x, call = call)), ids)
}

#' Straight paths of the same kind, made by one call to connect(), which takes
#' much less time than a call for each
#'
#' Only those that would be the same if made one at a time: from the function
#' connect() itself (perhaps with other defaults, as from redefault()), with
#' the same settings, each a single value.
#' @param args a named list with the arguments of each path
#' @param makers the function that makes each path
#' @returns a named list of the paths made; the others are left out
#' @keywords internal
#' @noRd
path_make_together <- function(args, makers) {
  ends <- c("from", "to", "label", "id")
  single <- \(v) is.atomic(v) && is.null(attributes(v)) && length(v) == 1
  # the properties that are set, which must be the same ones for all
  is_set <- \(v) if (S7::S7_inherits(v)) list(class(v), lengths(attributes(v)) > 0) else length(v)
  kind <- vapply(names(args), \(pid) {
    a <- args[[pid]]
    settings <- a[setdiff(names(a), ends)]
    alone <- !path_connects_only(makers[[pid]]) ||
      !all(c("from", "to", "id") %in% names(a)) ||
      any(names(settings) %in% c(connect_line_args, "label_sloped", "style")) ||
      !all(vapply(settings, single, logical(1))) ||
      !all(vapply(a[c("from", "to")], \(o) S7::S7_inherits(o, shape) && o@length == 1, logical(1))) ||
      !(length(a$label) == 0 || (S7::S7_inherits(a$label, ob_label) && a$label@length == 1))
    if (alone) {
      return(NA_character_)
    }
    rlang::hash(list(makers[[pid]], settings, lapply(a[intersect(ends, names(a))], is_set)))
  }, character(1))
  out <- list()
  for (g in unique(kind[!is.na(kind)])) {
    pids <- names(args)[kind %in% g]
    if (length(pids) < 3) {
      next
    }
    all_of <- \(nm) {
      v <- unname(lapply(args[pids], \(a) a[[nm]]))
      if (S7::S7_inherits(v[[1]])) bind(v) else unlist(v)
    }
    a <- args[[pids[1]]]
    ours <- intersect(ends, names(a))
    a[ours] <- lapply(ours, all_of)
    a <- Filter(\(v) length(v) > 0, a)
    made <- rlang::exec(makers[[pids[1]]], !!!a)
    if (S7::S7_inherits(made, ob_segment) && made@length == length(pids)) {
      out[pids] <- lapply(seq_along(pids), \(i) made[i])
    }
  }
  out
}

# the arguments of connect() with which a connector may not be a segment
connect_line_args <- c(
  "arc_bend", "from_offset", "to_offset", "from_position", "to_position", "route", "vertex_radius", "trunk"
)

#' Whether the maker of paths is connect(), with no default that would give
#' each of several paths another value
#' @keywords internal
#' @noRd
path_connects_only <- function(maker) {
  if (!inherits(maker, "S7_generic") || !identical(maker@name, "connect")) {
    return(FALSE)
  }
  given <- as.list(formals(maker))
  usual <- as.list(formals(connect))
  changed <- names(given)[!vapply(names(given), \(n) identical(given[[n]], usual[[n]]), logical(1))]
  !any(changed %in% c(connect_line_args, "label", "label_sloped", "style")) &&
    all(vapply(given[changed], \(v) is.atomic(v) && length(v) <= 1, logical(1)))
}

#' Labels for the residual variances of error nodes, just beyond each node:
#' a variance loop on a node this small is too short for ggarrow to draw
#' @keywords internal
#' @noRd
path_error_labels <- function(x) {
  txt <- x@error_text[nzchar(x@error_text)]
  if (length(txt) == 0) {
    return(NULL)
  }
  # labels drawn before keep their style (e.g., from restyle() or `@`),
  # and only their text and place are made again
  old <- x@error_labels
  if (is.null(old) && length(txt) > 1 && !S7::S7_inherits(x@errors, ob_shape_list)) {
    # the first time, all at once, and then with the same properties as if made
    # one at a time
    ids <- paste0("e_", names(txt))
    side <- degree(vapply(names(txt), \(v) as.numeric(path_error_where(x, v)), numeric(1), USE.NAMES = FALSE))
    center <- x@errors[match(ids, x@errors@id)]@point_at(side)
    if (!anyNA(center@color)) {
      return(bind(unbind(ob_label(
        unname(txt),
        center = center,
        polar_just = ob_polar(side, r = 1.2),
        id = ids,
        fill = if (length(x@levels) > 0) NA else character(0)
      ))))
    }
  }
  bind_or_null(purrr::map2(names(txt), unname(txt), \(v, lb) {
    id <- paste0("e_", v)
    side <- degree(path_error_where(x, v))
    center <- x@errors[id]@point_at(side)
    if (anyNA(center@color)) {
      # the node is not drawn, but its label is
      center <- ob_point(center@x, center@y)
    }
    polar_just <- ob_polar(side, r = 1.2)
    if (!is.null(old) && id %in% old@id) {
      kept <- old[id]
      kept@label <- lb
      kept@center <- center
      kept@polar_just <- polar_just
      return(kept)
    }
    if (length(x@levels) > 0) {
      # (on a band)
      return(ob_label(lb, center = center, polar_just = polar_just, id = id, fill = NA))
    }
    ob_label(lb, center = center, polar_just = polar_just, id = id)
  }))
}

#' The side (degrees) of variable `v` on which its error node goes: the side
#' given with restyle(), or its outer side
#' @keywords internal
#' @noRd
path_error_where <- function(x, v) {
  x@error_where[[v]] %||% x@outward[[v]]
}

#' Place the error node of variable `v` beside node `from` (the variable),
#' on its side and at its distance
#' @keywords internal
#' @noRd
path_place_error <- function(x, v, from = path_node(x, v)) {
  sep <- unname(x@error_sep[v])
  spacing <- unname(x@error_spacing[v])
  path_put_error(
    x@errors[paste0("e_", v)],
    from = from,
    where = path_error_where(x, v),
    sep = if (is.na(sep)) path_default_error_sep else sep,
    spacing = if (is.na(spacing)) NULL else spacing
  )
}

#' Put error node `e` beside node `from` toward `where` (degrees): `sep`
#' from its edge, or, with `spacing`, that far from its center
#' @keywords internal
#' @noRd
path_put_error <- function(e, from, where, sep, spacing = NULL) {
  if (is.null(spacing)) {
    return(place(e, from = from, where = where, sep = sep))
  }
  e@center <- from@center + ob_polar(degree(where), r = spacing)
  e
}

#' Put each of several error nodes beside its variable, together where the
#' nodes and the variables are of one kind
#' @param errors,from lists of single nodes
#' @returns the error nodes, bound
#' @keywords internal
#' @noRd
path_put_errors <- function(errors, from, where, sep, spacing = NULL) {
  n <- length(errors)
  kind <- vapply(seq_len(n), \(i) paste(class(errors[[i]])[1], class(from[[i]])[1]), character(1))
  # (a function given as `error` may return anything)
  one <- all(vapply(c(errors, from), \(o) S7::S7_inherits(o, centerpoint) && o@length == 1, logical(1)))
  if (!one || length(c(sep, spacing)) != 1 + !is.null(spacing)) {
    kind <- as.character(seq_len(n))
  }
  for (k in unique(kind)) {
    i <- which(kind == k)
    if (length(i) == 1) {
      errors[[i]] <- path_put_error(errors[[i]], from[[i]], where[[i]], sep, spacing)
    } else {
      errors[i] <- unbind(path_put_error(bind(errors[i]), bind(from[i]), unname(where[i]), sep, spacing))
    }
  }
  bind_or_null(errors)
}

#' The intercepts to draw: those of variables in the diagram, chosen by
#' `intercepts` (`NULL` for those written in the syntax, `TRUE` for all, or
#' `FALSE` for none)
#' @keywords internal
#' @noRd
path_chosen_intercepts <- function(pt, vars, intercepts, call = rlang::caller_env()) {
  if (!is.null(intercepts) && !rlang::is_bool(intercepts)) {
    cli::cli_abort(
      "{.arg intercepts} must be {.code NULL}, {.code TRUE}, or {.code FALSE}, not {.obj_type_friendly {intercepts}}.",
      call = call
    )
  }
  ints <- attr(pt, "intercepts")
  if (is.null(ints) || isFALSE(intercepts)) {
    return(pt[0, , drop = FALSE])
  }
  ints <- ints[ints$lhs %in% vars & !duplicated(ints$lhs), , drop = FALSE]
  if (is.null(intercepts) && "user" %in% names(ints)) {
    ints <- ints[!is.na(ints$user) & ints$user == 1, , drop = FALSE]
  }
  ints
}

# Distance from a variable's edge to its intercept's triangle
path_intercept_sep <- 1.75

#' The side (degrees) of a variable on which its intercept goes: its outer
#' side, or, if its variance (or error node) is there, beside it (45 degrees
#' either way, toward the outside of the diagram)
#' @keywords internal
#' @noRd
path_intercept_side <- function(x, v) {
  outward <- x@outward[[v]]
  side <- path_residual_side(x, v)
  if (is.null(side)) {
    return(outward)
  }
  part <- path_part_intercept_side(x, v, side)
  if (!is.null(part)) {
    return(part)
  }
  lay <- path_level_view(x, v)@layout
  k <- match(v, lay$id)
  away <- c(lay$x[k] - mean(range(lay$x)), lay$y[k] - mean(range(lay$y)))
  sides <- side + c(45, -45)
  score <- round(cos(sides * pi / 180) * away[1] + sin(sides * pi / 180) * away[2], 6)
  sides[which.max(score)] %% 360
}

#' Place the triangles of the intercepts of variables `vars` beside them
#' @keywords internal
#' @noRd
path_place_intercepts <- function(x, vars) {
  if (is.null(x@intercepts) || length(vars) == 0) {
    return(x)
  }
  for (v in vars) {
    id <- paste0("1_", v)
    if (id %in% x@intercepts@id) {
      x@intercepts[id] <- place(
        x@intercepts[id],
        from = path_node(x, v),
        where = path_intercept_side(x, v),
        sep = path_intercept_sep
      )
    }
  }
  x
}

# How far a curve that passes over nodes rises above them: a node's
# half-width, its variance loop, and the loop's label
path_clearance <- 4

#' The default looseness of a covariance maker
#'
#' The `looseness` default of the function given as `covariance` (e.g.,
#' `redefault(ob_covariance, looseness = 0.5)`), or 1 if it has none that
#' is a positive number.
#' @keywords internal
#' @noRd
path_maker_looseness <- function(maker) {
  value <- tryCatch(
    eval(formals(maker)$looseness, envir = environment(maker)),
    error = function(e) NULL
  )
  if (is.numeric(value) && length(value) == 1 && is.finite(value) && value > 0) {
    value
  } else {
    1
  }
}

#' Number of nodes between two variables in the same layer (0 if they are
#' neighbors or in different layers)
#' @keywords internal
#' @noRd
path_skipped <- function(lay, a, b) {
  ra <- lay[lay$id == a, ]
  rb <- lay[lay$id == b, ]
  if (is.na(ra$rank) || is.na(rb$rank) || ra$rank != rb$rank) {
    return(0L)
  }
  max(0L, abs(ra$order - rb$order) - 1L)
}

#' The direction from the first layer to the last, as a vector
#' @keywords internal
#' @noRd
path_forward <- function(direction) {
  switch(
    direction,
    up = c(0, 1),
    down = c(0, -1),
    right = c(1, 0),
    left = c(-1, 0)
  )
}

#' The `arc_bend` for a path from `f` to `t` that passes over nodes in its
#' layer, bulging forward (away from the first layer); `NULL` for other
#' paths. A positive `arc_bend` bulges to the right of the path's
#' direction.
#' @keywords internal
#' @noRd
path_skip_bend <- function(x, f, t) {
  lay <- x@layout
  if (path_skipped(lay, f, t) == 0) {
    return(NULL)
  }
  forward <- path_forward(x@direction)
  pf <- unlist(lay[lay$id == f, c("x", "y")])
  pt <- unlist(lay[lay$id == t, c("x", "y")])
  v <- pt - pf
  span <- sqrt(sum(v^2))
  # the bulge (sagitta) is about arc_bend * span / 2
  size <- min(max(2 * path_arc_height(x, f, t, forward) / span, 0.2), 0.9)
  left <- c(-v[[2]], v[[1]])
  if (sum(left * forward) > 0) -size else size
}

#' The `arc_bend` for a path from `f` to `t` whose straight line would cross
#' other nodes, so that it bends around them; `NULL` if it crosses none, or
#' if it passes between nodes on both sides (a lane between them). It
#' bulges away from the nodes it crosses (from a node it crosses through
#' the middle, away from that node's variance), far enough to clear them.
#' @param around bulge toward the variance of a node crossed through the
#'   middle instead, and clear it, too
#' @keywords internal
#' @noRd
path_cross_bend <- function(x, f, t, reach = NULL, around = FALSE) {
  reach <- reach %||% path_reaches(x)
  lay <- x@layout
  pf <- unlist(lay[lay$id == f, c("x", "y")])
  pt <- unlist(lay[lay$id == t, c("x", "y")])
  v <- pt - pf
  span <- sqrt(sum(v^2))
  if (span == 0) {
    return(NULL)
  }
  along <- v / span
  right <- c(along[[2]], -along[[1]])
  # room for the path's label, too
  margin <- 0.4
  hits <- NULL
  for (n in setdiff(lay$id, c(f, t))) {
    w <- unlist(lay[lay$id == n, c("x", "y")]) - pf
    pos <- sum(w * along) / span
    if (pos <= 0.05 || pos >= 0.95) {
      next
    }
    d <- sum(w * right)
    reach_n <- reach[[n]] + margin
    if (abs(d) < reach_n) {
      hits <- rbind(hits, data.frame(id = n, pos = pos, d = d, reach = reach_n))
    }
  }
  if (is.null(hits)) {
    return(NULL)
  }
  tol <- 1e-6
  if (any(hits$d > tol) && any(hits$d < -tol)) {
    return(NULL)
  }
  side <- if (any(hits$d > tol)) {
    # nodes to the right: bulge left
    -1
  } else if (any(hits$d < -tol)) {
    1
  } else {
    # through the middle: away from the first crossed node's variance
    o <- x@outward[[hits$id[1]]] * pi / 180
    away <- if (sum(c(cos(o), sin(o)) * right) > 0) -1 else 1
    if (around) {
      hits$reach <- hits$reach + if (is.null(x@errors)) 2.2 else 2.8
      -away
    } else {
      away
    }
  }
  # a circular arc's distance from its chord at position p is about
  # 4 * p * (1 - p) times its sagitta
  sagitta <- max((hits$reach - abs(hits$d)) / (4 * hits$pos * (1 - hits$pos)))
  bend <- side * min(2 * sagitta / span, 1)
  # the arc may go through nodes that the straight line misses
  path_clear_bend(x, f, t, bend, half = attr(reach, "half")) %||% bend
}

#' The least bend with which an arc clears every node
#'
#' For an arc that bends around some nodes and meets others, such as the next
#' layer's. It may bulge to either side, and goes around the residuals, too.
#' @param bend the `arc_bend` it would have
#' @param half the half sizes of the nodes, from path_reaches()
#' @returns the `arc_bend`, or `NULL` if `bend` is clear or no other is
#' @keywords internal
#' @noRd
path_clear_bend <- function(x, f, t, bend, half = attr(path_reaches(x), "half")) {
  lay <- x@layout
  pf <- unlist(lay[lay$id == f, c("x", "y")])
  v <- unlist(lay[lay$id == t, c("x", "y")]) - pf
  span <- sqrt(sum(v^2))
  along <- v / span
  right <- c(along[[2]], -along[[1]])
  others <- lay[!(lay$id %in% c(f, t)), ]
  boxes <- data.frame(
    x = others$x,
    y = others$y,
    w = half$w[match(others$id, half$id)],
    h = half$h[match(others$id, half$id)],
    round = others$type %in% c("latent", "composite", "part")
  )
  boxes <- boxes[!is.na(boxes$w), ]
  # points of the arc, whose bulge is `bend` times half the span
  arc <- function(b) {
    a <- 2 * atan(b)
    s <- seq(-1, 1, length.out = 100)
    r <- span / 2 / sin(abs(a))
    u <- span / 2 + r * sin(s * abs(a))
    off <- sign(b) * r * (cos(s * abs(a)) - cos(a))
    cbind(pf[[1]] + u * along[[1]] + off * right[[1]], pf[[2]] + u * along[[2]] + off * right[[2]])
  }
  # no point (a row) is within the margin of a box (a column)
  clear <- function(b, boxes, margin) {
    p <- arc(b)
    each <- \(v) rep(v, each = nrow(p))
    beyond <- \(at, center, size) {
      d <- abs(outer(at, center, `-`)) - each(ifelse(boxes$round, 0, size))
      d[d < 0] <- 0
      d
    }
    off <- sqrt(beyond(p[, 1], boxes$x, boxes$w)^2 + beyond(p[, 2], boxes$y, boxes$h)^2)
    !any(off <= each(margin + ifelse(boxes$round, boxes$w, 0)))
  }
  if (nrow(boxes) == 0 || clear(bend, boxes, 0)) {
    return(NULL)
  }
  boxes <- rbind(boxes, path_residual_boxes(x, others$id, half))
  # the smallest first, and first on the side it is on
  sizes <- seq(0.1, 1.2, by = 0.05)
  for (b in c(rbind(sizes, -sizes)) * sign(bend)) {
    if (clear(b, boxes, path_clear_margin)) {
      return(b)
    }
  }
  NULL
}

# the room between an arc and the nodes it goes around
path_clear_margin <- 0.4

#' About where the variances or error nodes of variables are, as circles
#' @keywords internal
#' @noRd
path_residual_boxes <- function(x, ids, half) {
  ids <- ids[!vapply(ids, \(v) is.null(path_residual_side(x, v)), logical(1))]
  if (length(ids) == 0) {
    return(NULL)
  }
  lay <- x@layout
  k <- match(ids, lay$id)
  angle <- vapply(ids, \(v) path_residual_side(x, v), numeric(1)) * pi / 180
  # how far they reach (see path_cross_bend())
  r <- if (is.null(x@errors)) 1.1 else 1.4
  h <- half[match(ids, half$id), ]
  out <- pmax(h$w, h$h) + r
  data.frame(x = lay$x[k] + out * cos(angle), y = lay$y[k] + out * sin(angle), w = r, h = r, round = TRUE)
}

#' A copy of a node with its geometry but none of its style, for making
#' connectors (which would otherwise take on the node's style, ARG-2a)
#' @keywords internal
#' @noRd
path_bare <- function(o) {
  center <- ob_point(o@center@x, o@center@y)
  if (S7::S7_inherits(o, ob_ellipse)) {
    ob_ellipse(
      center = center,
      a = o@a,
      b = o@b,
      angle = o@angle,
      m1 = o@m1,
      m2 = o@m2,
      id = o@id
    )
  } else if (S7::S7_inherits(o, ob_circle)) {
    ob_circle(center = center, radius = o@radius, id = o@id)
  } else if (S7::S7_inherits(o, ob_ngon) && !S7::S7_inherits(o, ob_intercept)) {
    ob_ngon(
      center = center,
      radius = o@radius,
      n = o@n,
      angle = o@angle,
      vertex_radius = o@vertex_radius,
      id = o@id
    )
  } else {
    o
  }
}

#' Direction of a layout, read back from its coordinates
#'
#' The variables of a layer are in a line, across the direction. How far the
#' layers are from one another decides only if no layer has two variables: a
#' wide layer can have its middle far to the side of the next.
#' @keywords internal
#' @noRd
path_direction <- function(lay) {
  if (!is.null(attr(lay, "direction"))) {
    return(attr(lay, "direction"))
  }
  if (max(lay$rank) == 1) {
    return("up")
  }
  first <- lay[lay$rank == 1, ]
  last <- lay[lay$rank == max(lay$rank), ]
  dx <- mean(last$x) - mean(first$x)
  dy <- mean(last$y) - mean(first$y)
  extent <- \(z) sum(tapply(z, lay$rank, \(i) diff(range(i))))
  wide <- extent(lay$x)
  tall <- extent(lay$y)
  level <- if (near_equal(wide, tall)) abs(dy) >= abs(dx) else wide > tall
  if (level) {
    if (dy > 0) "up" else "down"
  } else {
    if (dx > 0) "right" else "left"
  }
}

#' Where each variable's variance (or error node) goes: back for the first
#' layer, forward for the last, and to the side in between. In a middle
#' layer, the variables at its ends point away from it (`start` for the
#' first, `side` for the last), and those between them to the side. So do
#' the first and last variables of a layer in which a path arcs over others.
#' Indicators between a general factor (layer 0) and group factors have
#' loadings on both sides, so theirs are turned `turn` degrees away from the
#' general factor.
#' @keywords internal
#' @noRd
path_outward <- function(lay, direction, turn = path_corner_turn) {
  angles <- switch(
    direction,
    up = c(back = 270, forward = 90, side = 0, start = 180),
    down = c(back = 90, forward = 270, side = 0, start = 180),
    right = c(back = 180, forward = 0, side = 270, start = 90),
    left = c(back = 0, forward = 180, side = 270, start = 90)
  )
  last <- max(lay$rank)
  n_in_rank <- stats::ave(lay$order, lay$rank, FUN = length)
  a <- ifelse(
    lay$rank <= 1,
    angles[["back"]],
    ifelse(
      lay$rank == last,
      angles[["forward"]],
      ifelse(n_in_rank > 1 & lay$order == 1, angles[["start"]], angles[["side"]])
    )
  )
  out <- stats::setNames(as.list(a), lay$id)
  if (any(lay$rank == 0)) {
    g <- lay[lay$rank == 0, ]
    corners <- angles[["back"]] + c(-1, 1) * turn
    # (in the middle, on the usual side of a middle layer)
    corners <- corners[order(-round(cos((corners - angles[["side"]]) * pi / 180), 6))]
    for (k in which(lay$rank == 1)) {
      away <- c(lay$x[k] - g$x, lay$y[k] - g$y)
      along <- round(cos(corners * pi / 180) * away[1] + sin(corners * pi / 180) * away[2], 6)
      out[[lay$id[k]]] <- corners[which.max(along)] %% 360
    }
  }
  arced <- attr(lay, "arced")
  out[arced$first] <- angles[["start"]]
  out[arced$last] <- angles[["side"]]
  out
}

#' The estimates shown, when `estimates` is not given
#' @keywords internal
#' @noRd
path_estimate_kind <- function(pt, estimates) {
  if (isFALSE(estimates)) {
    "none"
  } else if (!is.null(estimates)) {
    estimates
  } else if ("std.all" %in% names(pt)) {
    "std.all"
  } else if (isTRUE(attr(pt, "fixed_coefficients"))) {
    # coefficients written in the model syntax, not standardized
    "est"
  } else {
    "none"
  }
}

#' Estimate labels, one per row of the parameter table ("" if none)
#' @keywords internal
#' @noRd
path_estimate_labels <- function(
  pt,
  estimates,
  signif,
  call = rlang::caller_env()
) {
  choices <- c("std.all", "est", "std.lv", "none")
  estimates <- false_to_none(estimates, "estimates", choices, call = call)
  estimates <- path_estimate_kind(pt, estimates)
  estimates <- rlang::arg_match(estimates, choices, error_call = call)
  if (estimates == "none") {
    return(path_name_labels(pt, rep("", nrow(pt))))
  }
  if (!(estimates %in% names(pt))) {
    cli::cli_abort(
      c(
        "{.arg model} has no {.val {estimates}} estimates.",
        i = "Give a fitted model, or use {.code estimates = \"none\"}."
      ),
      call = call
    )
  }
  x <- pt[[estimates]]
  accuracy <- 10^-diagram_option("decimals")
  out <- if (estimates == "est") {
    # a parameter fixed in the model (lavaan's `free` is 0) shows the value
    # it was fixed to, as it would be written (`1`, `0.5`, `1.25`), so that
    # set and estimated values can be told apart; estimates keep their
    # decimals (`1.00`). Floating-point noise is rounded away first.
    fixed <- if ("free" %in% names(pt)) {
      !is.na(pt$free) & pt$free == 0
    } else {
      rep(FALSE, length(x))
    }
    ifelse(
      fixed,
      scales::number(round(x, 10), accuracy = min(accuracy, 0.01), drop0trailing = TRUE),
      scales::number(x, accuracy = accuracy)
    ) |>
      # a true minus sign, as for standardized estimates
      sub(pattern = "^-", replacement = "\u2212")
  } else {
    # values fixed at 0 or 1 show without decimals (`1`), and estimates
    # that round to them keep them (`1.00`). Floating-point noise is
    # rounded away first, because lavaan can give a value fixed at 1 as
    # 0.99999999999999989.
    round_probability(round(x, 10), accuracy = accuracy, round_zero_one = TRUE)
  }
  out[is.na(x)] <- ""
  if (isTRUE(signif) && "pvalue" %in% names(pt)) {
    p <- pt$pvalue
    stars <- ifelse(
      is.na(p),
      "",
      ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "")))
    )
    out <- paste0(out, stars)
  }
  path_name_labels(pt, out)
}

#' A function applied to the text of the labels of connectors, from
#' `path_labels` (the identity if it is `NULL`). Empty labels are left
#' empty, and labels for which it returns `NA` keep their text.
#' @keywords internal
#' @noRd
path_label_function <- function(path_labels, call = rlang::caller_env(), arg = "path_labels") {
  if (is.null(path_labels)) {
    return(identity)
  }
  if (!is.function(path_labels) && !rlang::is_formula(path_labels)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or a function, not {.obj_type_friendly {path_labels}}.",
      call = call
    )
  }
  fn <- rlang::as_function(path_labels, call = call)
  function(text) {
    shown <- !is.na(text) & nzchar(text)
    if (!any(shown)) {
      return(text)
    }
    out <- fn(text[shown])
    if (!is.character(out) || length(out) != sum(shown)) {
      cli::cli_abort(
        c(
          "A function in {.arg {arg}} must return a character vector with one label for each label it is given.",
          i = "Given {sum(shown)} label{?s}, it returned {.obj_type_friendly {out}} of length {length(out)}."
        ),
        call = call
      )
    }
    keep <- is.na(out)
    out[keep] <- text[shown][keep]
    text[shown] <- out
    text
  }
}

#' Node labels as a named character vector: `labels` as given, or a
#' function (or formula) applied to the names of all variables at once
#' @keywords internal
#' @noRd
path_node_labels <- function(labels, vars, call = rlang::caller_env()) {
  if (is.null(labels)) {
    return(NULL)
  }
  if (is.function(labels) || rlang::is_formula(labels)) {
    fn <- rlang::as_function(labels, call = call)
    out <- fn(vars)
    if (!is.character(out) || length(out) != length(vars)) {
      cli::cli_abort(
        c(
          "A function in {.arg labels} must return a character vector with one label for each variable.",
          i = "Given {length(vars)} variable name{?s}, it returned {.obj_type_friendly {out}} of length {length(out)}."
        ),
        call = call
      )
    }
    out[is.na(out)] <- vars[is.na(out)]
    return(stats::setNames(unname(out), vars))
  }
  if (!is.character(labels) || is.null(names(labels))) {
    cli::cli_abort(
      "{.arg labels} must be a named character vector or a function, not {.obj_type_friendly {labels}}.",
      call = call
    )
  }
  labels
}

#' Break names that are too wide for their nodes into lines
#'
#' A name is broken after an underscore, a period, a hyphen, a slash, or a
#' colon, at a space, or before a capital letter in the middle of it (e.g.,
#' `readingSpeed`), into as few lines as fit, as equal in width as they can be
#' (as `apa7::str_wrap_equal()` does with words). An underscore where a line ends
#' is left out, as the break separates the words. One with no such place stays on
#' one line. So does one that has tags (e.g., `<br>`) or an equation, which has
#' its lines as they were meant.
#' @param text the names
#' @param width the width of the node of each, or one width for all
#' @param em the size of the text, in the same units
#' @returns `text`, with `<br>` where lines end
#' @keywords internal
#' @noRd
path_wrap_names <- function(text, width, em) {
  room <- rep_len(0.92 * width, length(text))
  wide <- \(x) label_size_estimate(x, em = em)$width - 0.25 * em
  line_end <- \(x) sub("(?<=[^_])_+$", "", trimws(x), perl = TRUE)
  too_wide <- which(!is.na(text) & nzchar(text) & !grepl("[<$\n]", text))
  too_wide <- too_wide[wide(text[too_wide]) > room[too_wide]]
  text[too_wide] <- vapply(too_wide, \(i) {
    parts <- strsplit(
      gsub("([_.:/-]+| +|(?<=[a-z])(?=[A-Z]))(?=[^_.:/ -])", "\\1\r", text[i], perl = TRUE),
      "\r",
      fixed = TRUE
    )[[1]]
    fill <- function(room) {
      lines <- parts[1]
      for (p in parts[-1]) {
        k <- length(lines)
        longer <- paste0(lines[k], p)
        if (wide(line_end(longer)) <= room) lines[k] <- longer else lines <- c(lines, p)
      }
      # the last line ends as the name does
      k <- length(lines)
      c(line_end(lines[-k]), trimws(lines[k]))
    }
    # the narrowest that takes no more lines
    lines <- fill(room[i])
    for (narrower in seq(0.95, 0.3, by = -0.05) * room[i]) {
      tried <- fill(narrower)
      if (length(tried) > length(lines)) {
        break
      }
      lines <- tried
    }
    paste(lines, collapse = "<br>")
  }, character(1))
  text
}

#' The width and height of each variable's node, made at the origin with
#' its maker and label
#' @returns a data frame: `id`, `width`, `height`
#' @keywords internal
#' @noRd
path_node_sizes <- function(pt, observed, latent, composite, node_label) {
  vars <- path_variables(pt)
  type <- path_variable_types(pt, vars)
  measure <- function(fn, ids) {
    if (length(ids) == 0) {
      return(NULL)
    }
    nodes <- fn(
      center = ob_point(rep(0, length(ids)), 0),
      label = node_label(ids),
      id = ids
    )
    if (!S7::S7_inherits(nodes, ob_shape_list)) {
      # measured together
      box <- nodes@bounding_box
      sizes <- list(box@width, box@height)
      if (all(lengths(sizes) %in% c(1, length(ids)))) {
        return(data.frame(id = ids, width = sizes[[1]], height = sizes[[2]]))
      }
    }
    boxes <- lapply(unbind(nodes), \(o) o@bounding_box)
    data.frame(
      id = ids,
      width = vapply(boxes, \(b) b@width, numeric(1)),
      height = vapply(boxes, \(b) b@height, numeric(1))
    )
  }
  rbind(
    measure(observed, vars[type == "observed"]),
    measure(latent, vars[type == "latent"]),
    measure(composite, vars[type == "composite"])
  )
}

#' The larger side of a layout, nodes included
#' @keywords internal
#' @noRd
path_layout_side <- function(lay) {
  max(diff(range(lay$x)), diff(range(lay$y))) + 2 * path_latent_half
}

#' Labels of paths, with their estimated sizes, for the layout
#' @keywords internal
#' @noRd
path_label_sizes <- function(pt, est, lay) {
  is_edge <- pt$op %in% path_directed_ops
  has_parts <- pt$op %in% path_indicator_ops
  d <- data.frame(
    from = ifelse(has_parts, pt$lhs, pt$rhs)[is_edge],
    to = ifelse(has_parts, pt$rhs, pt$lhs)[is_edge]
  )
  cbind(d, label_size_estimate(est[is_edge], em = path_em(lay)))
}

#' Where a parameter has no number to show, its label in the model syntax
#' (e.g., `a` in `y ~ a*x`), if it has one
#' @keywords internal
#' @noRd
path_name_labels <- function(pt, out) {
  # (the name of a random slope is on its path: path_level_diagram())
  if (!is.null(pt$slope_label)) {
    random <- !is.na(pt$slope_label) & nzchar(pt$slope_label)
    out[random] <- pt$slope_label[random]
  }
  if (!"label" %in% names(pt)) {
    return(out)
  }
  named <- !is.na(pt$label) & nzchar(pt$label) & !nzchar(out)
  out[named] <- pt$label[named]
  out
}

#' Whether the covariance of `a` and `b`, neighbors `v` apart, goes between
#' their facing sides
#'
#' In a layer between others, the covariance would otherwise leave where the
#' paths to the next layer do, and cross them. It needs facing sides without
#' residuals, room for its label, and no path between the two variables.
#' @keywords internal
#' @noRd
path_cov_faces <- function(x, r, a, b, v) {
  own <- c("x", "y", "theta", "where", "arc_bend")
  if (!path_between_layers(x@layout, a, b) || any(own %in% names(r$settings)) || path_draws_arc(x, r)) {
    return(FALSE)
  }
  joined <- vapply(x@recipes, \(p) p$role == "regression" && all(c(a, b) %in% p$vars), logical(1))
  if (any(joined)) {
    return(FALSE)
  }
  angle <- atan2(v[[2]], v[[1]]) * 180 / pi
  sides <- c(angle, angle + 180)
  if (path_side_taken(x, a, sides[1]) || path_side_taken(x, b, sides[2])) {
    return(FALSE)
  }
  (path_facing_point(x, b, -v) - path_facing_point(x, a, v))@r >= path_faced_least
}

#' The middle of the side of `id` that faces the direction `v`
#' @keywords internal
#' @noRd
path_facing_point <- function(x, id, v) {
  path_node(x, id)@point_at(degree(atan2(v[[2]], v[[1]]) * 180 / pi))
}

#' Whether a covariance of two mediators goes around those between them
#'
#' It leaves from their facing sides, as those of neighbors do
#' (`path_cov_faces()`), and passes close to the variables between them, on
#' the side of the next layer. From their outer sides, it would run among the
#' paths to the next layer, and over a variable there. In layers with paths
#' between variables, which arc on that side, it does not.
#' @keywords internal
#' @noRd
path_cov_goes_around <- function(x, r) {
  lay <- x@layout
  a <- r$vars[1]
  b <- r$vars[2]
  own <- c("x", "y", "theta", "where", "arc_bend")
  if (!path_between_layers(lay, a, b) || path_skipped(lay, a, b) == 0 || !is.null(r$first) ||
    isTRUE(r$on_error) || any(own %in% names(r$settings)) || path_draws_arc(x, r)) {
    return(FALSE)
  }
  layer <- lay[lay$rank %in% lay$rank[lay$id == a], ]
  if (any(layer$type %in% path_construct_types)) {
    return(FALSE)
  }
  within <- vapply(x@recipes, \(p) p$role == "regression" && all(p$vars %in% layer$id), logical(1))
  if (any(within)) {
    return(FALSE)
  }
  ends <- layer[match(c(a, b), layer$id), ]
  v <- c(diff(ends$x), diff(ends$y))
  angle <- atan2(v[2], v[1]) * 180 / pi
  if (path_side_taken(x, a, angle) || path_side_taken(x, b, angle + 180)) {
    return(FALSE)
  }
  # room for the arrowheads before the next variable
  layer <- layer[order(layer$order), ]
  k <- sort(match(c(a, b), layer$id))
  if (layer$id[k[1]] != a) {
    v <- -v
  }
  gap <- vapply(k[1]:(k[2] - 1), \(i) {
    (path_facing_point(x, layer$id[i + 1], -v) - path_facing_point(x, layer$id[i], v))@r
  }, numeric(1))
  min(gap) >= path_faced_least
}

#' Whether the variance or error node of `v` is on its side at `angle`
#' @keywords internal
#' @noRd
path_side_taken <- function(x, v, angle) {
  at <- path_residual_side(x, v)
  !is.null(at) && abs(((at - angle + 180) %% 360) - 180) < 45
}

# How far a covariance that goes around variables is from their edges, and how
# much farther for each one after the first
path_around_clear <- c(first = 0.6, more = 0.5)
# where it leaves the facing side, from its middle (0) to its corner (1): one
# alone, and the nearest and farthest of several
path_around_ends <- c(alone = 0.6, near = 0.45, far = 0.85)

#' A covariance around the variables between its ends
#'
#' The ends of several nest: the farther the other variable, the nearer the
#' end is to the corner.
#' @param e what path_cov_ends() gives
#' @keywords internal
#' @noRd
path_cov_around <- function(x, r, e) {
  lay <- x@layout
  forward <- path_forward(x@direction)
  end <- function(v, partner, toward) {
    sign_of <- \(p) sign(lay$order[lay$id == p] - lay$order[lay$id == v])
    partners <- unlist(lapply(x@recipes, \(o) {
      if (o$role == "covariance" && v %in% o$vars && path_cov_goes_around(x, o)) setdiff(o$vars, v)
    }))
    partners <- partners[vapply(partners, sign_of, numeric(1)) == sign_of(partner)]
    far <- abs(lay$order[match(partners, lay$id)] - lay$order[lay$id == v])
    share <- if (length(partners) < 2) {
      path_around_ends[["alone"]]
    } else {
      s <- (rank(far)[match(partner, partners)] - 1) / (length(partners) - 1)
      path_around_ends[["near"]] + s * (path_around_ends[["far"]] - path_around_ends[["near"]])
    }
    node <- path_node(x, v)
    out <- share * path_forward_half(x, v, forward)
    node@point_at((path_facing_point(x, v, toward) + ob_point(out * forward[1], out * forward[2]) - node@center)@theta)
  }
  a <- end(e$a, e$b, e$v)
  b <- end(e$b, e$a, -e$v)
  ends <- lay[match(c(e$a, e$b), lay$id), ]
  over <- lay$id[lay$rank %in% ends$rank & lay$order > min(ends$order) & lay$order < max(ends$order)]
  # how far forward its middle is, past where its ends are
  edge <- max(vapply(over, \(v) {
    sum(forward * unlist(lay[lay$id == v, c("x", "y")])) + path_forward_half(x, v, forward)
  }, numeric(1)))
  start <- mean(c(sum(forward * c(a@x, a@y)), sum(forward * c(b@x, b@y))))
  depth <- edge + path_around_clear[["first"]] + path_around_clear[["more"]] * (length(over) - 1) - start
  theta <- 45
  list(
    x = a,
    y = b,
    theta = theta,
    looseness = 2 * depth / (0.75 * sin(theta * pi / 180) * (b - a)@r) *
      path_maker_looseness(x@makers[[r$maker]])
  )
}

#' How far a node reaches from its center toward the next layer
#' @keywords internal
#' @noRd
path_forward_half <- function(x, v, forward) {
  (path_facing_point(x, v, forward) - path_node(x, v)@center)@r
}

#' Turn the variances of mediators that are between two others, and share a
#' covariance on that side, toward the corner by the paths that arrive
#' @keywords internal
#' @noRd
path_turn_variances <- function(x) {
  lay <- x@layout
  back <- -path_forward(x@direction)
  covs <- Filter(\(r) r$role == "covariance" && !isTRUE(r$on_error), x@recipes)
  for (i in seq_len(nrow(lay))) {
    v <- lay$id[i]
    layer <- lay[lay$rank == lay$rank[i], ]
    inside <- lay$rank[i] > min(lay$rank) && lay$rank[i] < max(lay$rank) &&
      lay$order[i] > 1 && lay$order[i] < max(layer$order)
    if (!inside || any(layer$type %in% path_construct_types) || is.null(x@recipes[[paste(v, "~~", v)]])) {
      next
    }
    within <- vapply(x@recipes, \(p) p$role == "regression" && all(p$vars %in% layer$id), logical(1))
    if (any(within)) {
      next
    }
    here <- unlist(lay[i, c("x", "y")])
    partners <- setdiff(unlist(lapply(covs, \(r) if (v %in% r$vars && all(r$vars %in% layer$id)) r$vars)), v)
    toward <- lapply(partners, \(p) unlist(lay[lay$id == p, c("x", "y")]) - here)
    crowded <- vapply(toward, \(d) path_side_taken(x, v, atan2(d[[2]], d[[1]]) * 180 / pi), logical(1))
    if (any(crowded)) {
      d <- toward[[which(crowded)[1]]]
      d <- d / sqrt(sum(d^2)) + back
      x@outward[[v]] <- (atan2(d[[2]], d[[1]]) * 180 / pi) %% 360
    }
  }
  x
}
