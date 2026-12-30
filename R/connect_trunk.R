# Connectors that share a trunk ----

# With `trunk`, elbow connectors that leave one shape for several (or that go
# from several to one) turn at the same place, and what they share is drawn
# once. One connector of each set, the one that turns the least, has the stem
# between the shape they share and the crossbar. Each of the others starts
# where it leaves the line of its neighbor, so no line is drawn over another,
# and connectors that merge have one arrowhead. Every connector is still one
# path of an `ob_path`, with its own label and id.
#
# Places are worked out in two directions: `v`, the way the connectors run
# (up or down for the route "vhv", across for "hvh"), and `u`, along the
# crossbar.

#' Is a trunk asked for?
#' @param trunk the `trunk` argument of [connect()]
#' @keywords internal
#' @noRd
has_trunk <- function(trunk) {
  !is.null(trunk) && !isFALSE(trunk)
}

#' Check the `trunk` argument of `connect()`
#' @keywords internal
#' @noRd
check_trunk <- function(trunk, route, call = rlang::caller_env()) {
  if (!has_trunk(trunk)) {
    return(invisible())
  }
  ok <- isTRUE(trunk) ||
    (is.numeric(trunk) && length(trunk) == 1 && !is.na(trunk) && trunk > 0 && trunk < 1)
  if (!ok) {
    cli::cli_abort(
      "{.arg trunk} must be {.code TRUE}, {.code FALSE}, or one number between 0 and 1.",
      call = call
    )
  }
  if (!route %in% c("hvh", "vhv")) {
    cli::cli_abort(
      c(
        "{.arg trunk} needs the {.arg route} {.val vhv} or {.val hvh}, not {.val {route}}.",
        i = "Use {.val vhv} for shapes above or below each other, and {.val hvh} for shapes side by side."
      ),
      call = call
    )
  }
}

#' Where the ends of connectors are, as a matrix with a row for each
#' @returns `NULL` for an object without a center
#' @keywords internal
#' @noRd
trunk_anchors <- function(o, n) {
  p <- if (route_anchors(o)) {
    route_anchor(o)
  } else if (S7::S7_inherits(o) && S7::prop_exists(o, "center")) {
    o@center
  }
  if (!S7::S7_inherits(p, ob_point)) {
    return(NULL)
  }
  cbind(rep_len(p@x, n), rep_len(p@y, n))
}

#' Which end the connectors share
#'
#' Connectors that all go to different places branch from where they start, and
#' those that all start at different places merge where they end. With some of
#' each, no one could tell which shape leads to which (DRAW-9).
#' @param a,b matrices of where they start and end
#' @returns "from", "to", or `NA` if neither
#' @keywords internal
#' @noRd
trunk_shared <- function(a, b) {
  if (!anyDuplicated(trunk_key(b))) {
    "from"
  } else if (!anyDuplicated(trunk_key(a))) {
    "to"
  } else {
    NA_character_
  }
}

trunk_key <- function(m) {
  paste(signif(m[, 1], 10), signif(m[, 2], 10))
}

#' Make connectors that share trunks
#' @param from,to objects that `route_anchors()` takes
#' @param args the other arguments of `connect()`
#' @returns an `ob_path`
#' @keywords internal
#' @noRd
connect_trunk <- function(from, to, args, call) {
  a <- route_anchor(from)
  b <- route_anchor(to)
  n <- max(a@length, b@length)
  a <- trunk_anchors(from, n)
  b <- trunk_anchors(to, n)
  shared <- trunk_shared(a, b)
  if (is.na(shared)) {
    cli::cli_abort(
      c(
        "Connectors with a {.arg trunk} must share the shape they start at, or the shape they end at.",
        x = "Here, some shapes have several arrows from them, and others have several to them.",
        i = "Without {.arg trunk}, each arrow has a line of its own."
      ),
      call = call
    )
  }
  pieces <- \(o) rep_len(if (o@length == 1L) list(o) else unbind(o), n)
  down <- args$route[1] == "vhv"
  turn <- if (down) identity else \(m) m[, 2:1, drop = FALSE]
  branch <- shared == "from"
  one <- turn(if (branch) a else b)
  many <- turn(if (branch) b else a)
  one_shape <- pieces(if (branch) from else to)
  many_shape <- pieces(if (branch) to else from)
  # where a line straight along v leaves a shape
  edge <- \(shape, start, v) {
    p <- turn(rbind(start, c(start[1], v)))
    e <- route_exit(shape, ob_point(unname(p[, 1]), unname(p[, 2])))
    if (down) e@y else e@x
  }
  side <- sign(many[, 2] - one[, 2])
  v_one <- vapply(seq_len(n), \(i) edge(one_shape[[i]], one[i, ], many[i, 2]), numeric(1))
  v_many <- vapply(seq_len(n), \(i) edge(many_shape[[i]], many[i, ], one[i, 2]), numeric(1))
  gap <- (v_many - v_one) * side
  size <- max(1, abs(one), abs(many))
  if (any(!(gap > 1e-8 * size))) {
    other <- if (down) "hvh" else "vhv"
    cli::cli_abort(
      c(
        "There is no room for a {.arg trunk} between shapes that are {if (down) 'beside' else 'above or below'} each other with the {.arg route} {.val {args$route[1]}}.",
        i = "Try {.code route = \"{other}\"}."
      ),
      call = call
    )
  }

  p <- vector("list", n)
  free <- logical(n)
  middle <- numeric(n)
  sets <- split(seq_len(n), paste(trunk_key(one), side))
  # labels and arrowheads need room on the same legs
  frac <- if (!isTRUE(args$trunk)) {
    args$trunk
  } else if (branch && length(args$label) > 0) {
    1 / 3
  } else {
    0.5
  }
  radius <- if (length(args$vertex_radius) > 0) rep_len(args$vertex_radius, n) else numeric(n)
  # an arrowhead takes some of the leg, so the middle of the rest is before
  # its middle (DRAW-16)
  position <- trunk_label_position(args$label, n, if (branch) 0.4 else 0.5)
  for (set in sets) {
    i1 <- set[1]
    bar <- v_one[i1] + side[i1] * min(gap[set]) * frac
    lines <- trunk_lines(
      u0 = one[i1, 1],
      v0 = v_one[i1],
      u = many[set, 1],
      v = v_many[set],
      bar = bar,
      tol = 1e-8 * size
    )
    for (k in seq_along(set)) {
      i <- set[k]
      l <- lines[[k]]
      v <- turn(l$xy)
      r <- radius[i] * l$round
      if (!branch) {
        v <- v[rev(seq_len(nrow(v))), , drop = FALSE]
        r <- rev(r)
      }
      p[i] <- round_route_corners(list(ob_point(unname(v[, 1]), unname(v[, 2]))), list(r))
      free[i] <- !l$stem
      # labels go on the leg that is the connector's own
      len <- sum(sqrt(diff(p[[i]]@x)^2 + diff(p[[i]]@y)^2))
      leg <- abs(v_many[i] - bar)
      middle[i] <- if (branch) 1 - (1 - position[i]) * leg / len else position[i] * leg / len
    }
  }

  not_path <- c(
    "arc_bend", "from_offset", "to_offset", "from_position", "to_position",
    "route", "vertex_radius", "trunk"
  )
  s <- rlang::inject(ob_path(p = p, !!!args[setdiff(names(args), not_path)]))
  trunk_ends(s, free, if (branch) "fins" else "head") |>
    trunk_labels(middle)
}

#' The lines of connectors that share a trunk
#'
#' @param u0,v0 where the trunk leaves the shape they share
#' @param u,v where each meets its own shape
#' @param bar where the crossbar is
#' @returns a list for each connector, from the shared shape to its own: `xy`,
#'   its corners; `round`, whether each corner between its ends may be round
#'   (one where another line goes on is square); and `stem`, whether it has the
#'   stem
#' @keywords internal
#' @noRd
trunk_lines <- function(u0, v0, u, v, bar, tol) {
  off <- u - u0
  way <- ifelse(abs(off) <= tol, 0, sign(off))
  carrier <- order(abs(off))[1]
  lapply(seq_along(u), \(k) {
    # the neighbor between this one and the stem, whose corner it starts at
    inside <- way == way[k] & abs(off) < abs(off[k]) - tol
    start <- if (any(inside)) u[inside][which.max(abs(off[inside]))] else u0
    is_last <- !any(way == way[k] & abs(off) > abs(off[k]) + tol)
    stem <- k == carrier
    if (way[k] == 0) {
      xy <- if (stem) rbind(c(u0, v0), c(u[k], v[k])) else rbind(c(u0, bar), c(u[k], v[k]))
      round <- logical(0)
    } else {
      xy <- rbind(if (stem) c(u0, v0), c(start, bar), c(u[k], bar), c(u[k], v[k]))
      round <- c(if (stem) all(way == way[k]), is_last)
    }
    list(xy = xy, round = round, stem = stem)
  })
}

#' Take the arrowheads and gaps from the ends that meet other lines
#' @param s an `ob_path`
#' @param free which of its paths start or end at another
#' @param end "head" or "fins"
#' @keywords internal
#' @noRd
trunk_ends <- function(s, free, end) {
  if (!any(free)) {
    return(s)
  }
  n <- s@length
  arrow <- paste0("arrow_", end)
  heads <- S7::prop(s, arrow)
  if (length(heads) > 0) {
    heads <- rep_len(if (is.matrix(heads)) list(heads) else as.list(heads), n)
    heads[free] <- list(class_arrowhead(ggarrow::arrow_head_minimal(90)))
    S7::prop(s, arrow) <- class_arrowhead(heads)
  }
  resect <- paste0("resect_", end)
  gap <- S7::prop(s, resect)
  if (length(gap) == 0) {
    gap <- s@resect
  }
  if (length(gap) > 0) {
    gap <- rep_len(gap, n)
    gap[free] <- 0
    S7::prop(s, resect) <- gap
  }
  s
}

#' Take the labels that connectors end at from the ends that meet other lines
#' instead
#' @param labels from label_end_list()
#' @param s an `ob_path`
#' @param at the labels' points
#' @param first is it the first end of each path?
#' @keywords internal
#' @noRd
trunk_label_ends <- function(labels, s, at, first) {
  xy <- cbind(rep_len(at@x, s@length), rep_len(at@y, s@length))
  for (i in seq_along(labels)) {
    p <- s@p[[i]]@xy
    end <- p[if (first) 1 else nrow(p), ]
    if (any(abs(end - xy[i, ]) > 1e-8 * max(1, abs(xy[i, ])))) {
      labels[i] <- list(NULL)
    }
  }
  labels
}

#' Where each label is on its connector's own leg
#' @param default for labels with no `position`
#' @keywords internal
#' @noRd
trunk_label_position <- function(label, n, default) {
  p <- if (S7::S7_inherits(label, ob_label)) label@position else NA_real_
  p <- rep_len(as.numeric(p), n)
  p[is.na(p)] <- default
  p
}

#' Put labels at positions along their paths, unless they have a center
#' @keywords internal
#' @noRd
trunk_labels <- function(s, position) {
  l <- s@label
  if (!S7::S7_inherits(l, ob_label) || !all(l@center == ob_point(0, 0))) {
    return(s)
  }
  if (l@length < s@length) {
    l <- label_rows(l, rep_len(seq_len(l@length), s@length))
  }
  l@position <- position
  s@label <- l
  s
}
