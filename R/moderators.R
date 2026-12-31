# Moderators in path diagrams ----
#
# The product `x:w` in a regression of `y` is drawn as an arrow from `w` to
# the path from `x` to `y`. `path_moderations()` finds the products,
# `path_place_moderators()` places the moderators, and `path_geometry()` (in
# R/path_diagram.R) ends the arrows on their paths.

# How far a moderator outside the paths is from the nearest of them
path_moderator_sep <- 2.2
# The least length of its paths, so that their labels do not hide them
path_moderator_least <- 2.4
# Where on a path a moderator's arrow ends, and how far apart several are
path_moderator_at <- 0.6
path_moderator_step <- 0.2
# The default of `layer_sep` where paths have moderators: room for the label
# of the path beside the arrow
path_moderator_layer_sep <- 3.4

#' The moderation in a model
#'
#' In the product `a:b` predicting `y`, `b` moderates the path from `a` to
#' `y`, because lavaan keeps the order in which a product was written. A
#' product stays an ordinary predictor if it has three or more variables, if
#' its focal variable does not predict each outcome the product does, or if
#' it has any other place in the model than as a predictor.
#' @param moderators `TRUE`, `FALSE`, or the names of variables that moderate
#'   wherever they are in a product
#' @returns a data frame with a row for each arrow: the outcome `y`, the
#'   moderator `w`, the focal predictor `x`, the `product`, its `row` in `pt`,
#'   and where `at` on the path the arrow ends
#' @keywords internal
#' @noRd
path_moderations <- function(pt, moderators = TRUE, call = rlang::caller_env()) {
  if (!rlang::is_bool(moderators) && (!is.character(moderators) || length(moderators) == 0 || anyNA(moderators))) {
    cli::cli_abort(
      "{.arg moderators} must be {.code TRUE}, {.code FALSE}, or the names of moderators, not {.obj_type_friendly {moderators}}.",
      call = call
    )
  }
  none <- data.frame(
    y = character(0), w = character(0), x = character(0),
    product = character(0), row = integer(0), at = numeric(0)
  )
  if (isFALSE(moderators)) {
    return(none)
  }
  rows <- which(pt$op == "~" & grepl(":", pt$rhs, fixed = TRUE))
  parts <- strsplit(pt$rhs[rows], ":", fixed = TRUE)
  two <- lengths(parts) == 2
  rows <- rows[two]
  parts <- parts[two]
  if (is.character(moderators)) {
    unknown <- setdiff(moderators, unlist(parts))
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.arg moderators} must name variables in products of two variables, not {.val {unknown}}.",
          i = if (length(parts) > 0) {
            "The products are {.val {unique(pt$rhs[rows])}}."
          } else {
            "The model has no such products (e.g., {.code y ~ x + w + x:w})."
          }
        ),
        call = call
      )
    }
  }
  out <- purrr::map2(rows, parts, \(i, v) {
    # a name given says which variable moderates; otherwise the second does
    named <- if (is.character(moderators)) v %in% moderators else c(FALSE, FALSE)
    w <- if (sum(named) == 1) which(named) else 2
    data.frame(y = pt$lhs[i], w = v[w], x = v[3 - w], product = pt$rhs[i], row = i)
  }) |>
    purrr::list_rbind()
  if (nrow(out) == 0) {
    return(none)
  }
  has_path <- paste(out$y, out$x) %in% paste(pt$lhs, pt$rhs)[pt$op == "~"]
  elsewhere <- c(pt$lhs[pt$op != "~~"], pt$rhs[pt$op %in% path_indicator_ops])
  ordinary <- c(out$product[!has_path | out$x == out$w], elsewhere)
  out <- out[!(out$product %in% ordinary), ]
  # arrows that end on the same path are spread along it
  path <- paste(out$y, out$x)
  k <- stats::ave(seq_along(path), path, FUN = seq_along)
  n <- stats::ave(seq_along(path), path, FUN = length)
  out$at <- path_moderator_at +
    pmin(path_moderator_step, 0.6 / pmax(n - 1, 1)) * (k - (n + 1) / 2)
  out$at <- pmin(out$at, 0.9)
  rownames(out) <- NULL
  out
}

#' The moderators that go outside the paths: those with no other place in the
#' model than as predictors
#'
#' A moderator that is predicted, that is a factor or an indicator, or whose
#' own path is moderated has a place in the layout already.
#' @keywords internal
#' @noRd
path_outside_moderators <- function(pt, mods) {
  is_loading <- pt$op %in% path_indicator_ops
  unique(setdiff(mods$w, c(mods$x, pt$lhs[pt$op == "~"], pt$lhs[is_loading], pt$rhs[is_loading])))
}

# Placing moderators ----

#' Lines and nodes that a moderator's arrows should not cross, from the
#' layout alone, before any connector is made
#' @returns `lines`, a list with a matrix of points along each path and
#'   covariance, named by their ids; and `discs`, a data frame of circles
#'   around the nodes and their residuals (`id` is the variable, and `part`
#'   `"node"` or `"residual"`)
#' @keywords internal
#' @noRd
path_obstacles <- function(x) {
  lay <- x@layout
  reach <- path_reaches(x)
  bends <- path_bends(x)
  at <- \(v) c(lay$x[match(v, lay$id)], lay$y[match(v, lay$id)])
  # the arc between two nodes, `bend` times half its span high at its middle
  # (to the right of its direction), without the parts inside the nodes
  arc <- function(a, b, bend) {
    chord <- at(b) - at(a)
    span <- sqrt(sum(chord^2))
    if (span <= reach[[a]] + reach[[b]]) {
      return(NULL)
    }
    s <- seq(reach[[a]] / span, 1 - reach[[b]] / span, length.out = 25)
    right <- c(chord[2], -chord[1]) / span
    off <- bend * span / 2 * 4 * s * (1 - s)
    cbind(at(a)[1] + s * chord[1] + off * right[1], at(a)[2] + s * chord[2] + off * right[2])
  }
  lines <- lapply(x@recipes, \(r) {
    if (r$role %in% c("loading", "regression")) {
      arc(r$vars[1], r$vars[2], bends[[r$args$id]] %||% 0)
    } else if (r$role == "covariance") {
      e <- path_cov_ends(x, r)
      arc(e$a, e$b, -0.4)
    }
  })
  # moderators' arrows, to where their paths are
  for (r in Filter(\(r) r$role == "moderation", x@recipes)) {
    target <- lines[[r$on_path]]
    if (!is.null(target)) {
      a <- at(r$vars[1])
      b <- path_line_at(target, r$settings$to_position %||% r$at)
      span <- sqrt(sum((b - a)^2))
      if (span > reach[[r$vars[1]]]) {
        s <- seq(reach[[r$vars[1]]] / span, 1, length.out = 25)
        lines[[r$args$id]] <- cbind(a[1] + s * (b[1] - a[1]), a[2] + s * (b[2] - a[2]))
      }
    }
  }
  sides <- lapply(stats::setNames(lay$id, lay$id), \(v) path_residual_side(x, v))
  sides <- Filter(Negate(is.null), sides)
  angle <- unlist(sides) * pi / 180
  k <- match(names(sides), lay$id)
  out <- unname(reach[names(sides)]) + 0.9
  list(
    lines = Filter(Negate(is.null), lines),
    discs = rbind(
      data.frame(id = lay$id, part = rep("node", nrow(lay)), x = lay$x, y = lay$y, r = unname(reach[lay$id])),
      if (length(k) > 0) {
        data.frame(id = lay$id[k], part = "residual", x = lay$x[k] + out * cos(angle), y = lay$y[k] + out * sin(angle), r = 0.9)
      }
    )
  )
}

#' The point at a fraction of the way along a line of path_obstacles()
#' @keywords internal
#' @noRd
path_line_at <- function(line, at) {
  i <- 1 + at * (nrow(line) - 1)
  low <- pmin(floor(i), nrow(line) - 1)
  line[low, ] + (i - low) * (line[low + 1, ] - line[low, ])
}

#' How many lines and nodes the straight arrow from `a` to `b` meets
#' @param near names of lines that it may meet
#' @param own the variable at each end, whose node it may meet
#' @returns a number, in which a node counts as much as three lines
#' @keywords internal
#' @noRd
path_arrow_cost <- function(a, b, obstacles, near = character(0), own = character(0)) {
  turn <- \(px, py, qx, qy, rx, ry) sign((qx - px) * (ry - py) - (qy - py) * (rx - px))
  lines <- obstacles$lines[setdiff(names(obstacles$lines), near)]
  crossed <- vapply(lines, \(l) {
    i <- seq_len(nrow(l) - 1)
    p <- l[i, , drop = FALSE]
    q <- l[i + 1, , drop = FALSE]
    any(
      turn(a[1], a[2], b[1], b[2], p[, 1], p[, 2]) != turn(a[1], a[2], b[1], b[2], q[, 1], q[, 2]) &
        turn(p[, 1], p[, 2], q[, 1], q[, 2], a[1], a[2]) != turn(p[, 1], p[, 2], q[, 1], q[, 2], b[1], b[2])
    )
  }, logical(1))
  d <- obstacles$discs
  d <- d[!(d$part == "node" & d$id %in% own), ]
  v <- b - a
  t <- pmin(pmax(((d$x - a[1]) * v[1] + (d$y - a[2]) * v[2]) / max(sum(v^2), 1e-9), 0), 1)
  met <- (a[1] + t * v[1] - d$x)^2 + (a[2] + t * v[2] - d$y)^2 < d$r^2
  sum(crossed) + 3 * sum(met)
}

#' Place the moderators of a new diagram
#'
#' A moderator outside the paths goes above or below the middle of the paths
#' it moderates (or beside them, where they run up or down), where its arrows
#' meet the fewest paths, nodes, and residuals. A moderator in the layout is
#' moved along its layer if its arrow would be too short to see or would meet
#' a node, unless it is a factor or an indicator.
#' @param mods from path_moderations()
#' @param outside from path_outside_moderators(). Their nodes are in the
#'   diagram already, but not in its layout.
#' @param mains a list with, for each moderator, the variables it has a path to
#' @keywords internal
#' @noRd
path_place_moderators <- function(x, mods, outside, mains) {
  if (nrow(mods) == 0) {
    return(x)
  }
  reach <- path_reaches(x, extra = outside)
  mods$path <- paste(mods$y, "~", mods$x)
  moved <- list()
  inside <- setdiff(mods$w, outside)
  in_model <- unique(unlist(lapply(x@recipes, \(r) if (r$role == "loading") r$vars)))
  for (w in setdiff(inside, in_model)) {
    place <- path_shift_moderator(x, w, mods[mods$w == w, ], reach)
    if (!is.null(place)) {
      k <- match(w, x@layout$id)
      # (first in the layout, so that the node does not count as moved)
      x@layout$x[k] <- place$at[1]
      x@layout$y[k] <- place$at[2]
      x@layout$rank[k] <- NA_integer_
      x@layout$order[k] <- NA_integer_
      x@outward[[w]] <- place$outward
      moved[[w]] <- place$at
    }
  }
  for (w in inside) {
    # its variance is not where its arrow leaves
    line <- path_obstacles(x)
    ends <- path_moderated_points(mods[mods$w == w, ], line)
    side <- path_residual_side(x, w)
    if (!is.null(ends) && !is.null(side)) {
      k <- match(w, x@layout$id)
      leaves <- atan2(ends[, 2] - x@layout$y[k], ends[, 1] - x@layout$x[k]) * 180 / pi
      from_side <- ((leaves - side + 180) %% 360) - 180
      if (any(abs(from_side) < 50)) {
        x@outward[[w]] <- (side - 45 * sign(sum(from_side[abs(from_side) < 50]) + 1e-9)) %% 360
      }
    }
  }
  for (w in outside) {
    m <- mods[mods$w == w, ]
    place <- path_outside_place(x, w, m, mains[[w]], reach)
    if (place$cost >= 3) {
      # A variable between two others, with a residual on one side and a path
      # passing on the other, leaves no side for a path from the moderator.
      # That path can go around the residual.
      passing <- names(Filter(Negate(is.null), path_bends(x)))
      other <- x
      for (id in passing) {
        other@recipes[[id]]$around <- TRUE
      }
      if (length(passing) > 0) {
        new <- path_outside_place(other, w, m, mains[[w]], reach)
        if (new$cost + 1 < place$cost) {
          x <- other
          place <- new
        }
      }
    }
    x@layout <- tibble::add_row(
      x@layout,
      id = w, type = "observed", rank = NA_integer_, order = NA_integer_,
      x = place$at[1], y = place$at[2]
    )
    x@outward[[w]] <- place$outward
    moved[[w]] <- place$at
  }
  if (length(moved) > 0) {
    path_set_nodes(x, purrr::imap(moved, \(at, w) {
      node <- x@observed[w]
      node@center <- ob_point(at[[1]], at[[2]])
      node
    }))
  } else {
    x
  }
}

#' Where an arrow to each path ends, as the rows of a matrix
#' @keywords internal
#' @noRd
path_moderated_points <- function(m, obstacles) {
  do.call(rbind, lapply(seq_len(nrow(m)), \(i) {
    line <- obstacles$lines[[m$path[i]]]
    if (!is.null(line)) path_line_at(line, m$at[i])
  }))
}

#' The place of a moderator outside the paths
#' @returns a list: `at` (x and y) and `outward` (degrees)
#' @keywords internal
#' @noRd
path_outside_place <- function(x, w, m, mains, reach) {
  lay <- x@layout
  o <- path_obstacles(x)
  ends <- path_moderated_points(m, o)
  if (is.null(ends)) {
    # paths too short to draw
    ends <- cbind(mean(lay$x[lay$id %in% m$y]), mean(lay$y[lay$id %in% m$y]))
  }
  middle <- colMeans(ends)
  # beside the paths, across the way most of them run
  k <- \(v) match(v, lay$id)
  level <- sum(abs(lay$x[k(m$y)] - lay$x[k(m$x)])) >= sum(abs(lay$y[k(m$y)] - lay$y[k(m$x)]))
  across <- if (level) 2 else 1
  r <- reach[[w]]
  # past everything in the diagram, or only the nodes and lines near a place
  all_lines <- do.call(rbind, o$lines)
  extent <- function(side, near) {
    hit <- \(u, r) if (is.null(near)) rep(TRUE, length(u)) else abs(u - near) < r + reach[[w]] + 0.4
    u <- if (level) o$discs$x else o$discs$y
    v <- if (level) o$discs$y else o$discs$x
    is_node <- o$discs$part == "node"
    keep <- hit(u, o$discs$r)
    keep_line <- hit(all_lines[, 3 - across], 0)
    # a residual takes less room than a gap between nodes
    max(
      side * middle[across],
      side * v[keep] + o$discs$r[keep] - ifelse(is_node[keep], 0, 1),
      side * all_lines[keep_line, across] - 0.4
    )
  }
  tries <- expand.grid(shift = seq(-5, 5, by = 0.5), side = c(1, -1), all = c(TRUE, FALSE))
  best <- NULL
  for (i in seq_len(nrow(tries))) {
    side <- tries$side[i]
    along <- middle[3 - across] + tries$shift[i]
    at <- numeric(2)
    at[3 - across] <- along
    at[across] <- side * (extent(side, if (!tries$all[i]) along) + path_moderator_sep + r)
    # (on the right, or above, when nothing else decides)
    far <- mean(sqrt(colSums((t(ends) - at)^2)))
    cost <- 0.12 * far + 0.12 * abs(tries$shift[i]) + 0.01 * (side < 0)
    d <- o$discs
    cost <- cost + 20 * sum((d$x - at[1])^2 + (d$y - at[2])^2 < (d$r + r + 0.3)^2)
    for (j in seq_len(nrow(ends))) {
      cost <- cost + path_arrow_cost(at, ends[j, ], o, near = m$path[j])
    }
    for (v in mains) {
      to <- c(lay$x[k(v)], lay$y[k(v)])
      cost <- cost + path_arrow_cost(at, to, o, own = v) +
        2 * max(0, path_moderator_least - (sqrt(sum((to - at)^2)) - r - reach[[v]]))
    }
    if (is.null(best) || cost < best$cost - 1e-9) {
      best <- list(at = at, cost = cost, outward = if (level) 90 * side else if (side > 0) 0 else 180)
    }
  }
  best$outward <- best$outward %% 360
  best
}

#' A better place along its layer for a moderator in the layout, or `NULL` if
#' it can stay where it is
#' @keywords internal
#' @noRd
path_shift_moderator <- function(x, w, m, reach) {
  k <- match(w, x@layout$id)
  level <- x@direction %in% c("left", "right")
  across <- if (level) 2 else 1
  start <- c(x@layout$x[k], x@layout$y[k])
  own <- vapply(x@recipes, \(r) r$role != "variance" && w %in% r$vars, logical(1))
  try <- function(shift) {
    at <- start
    at[across] <- at[across] + shift
    # the paths bend around the moderator, wherever it is
    y <- x
    y@layout[k, c("x", "y")] <- as.list(at)
    if (shift != 0) {
      y@layout$rank[k] <- y@layout$order[k] <- NA_integer_
    }
    o <- path_obstacles(y)
    ends <- path_moderated_points(m, o)
    if (is.null(ends)) {
      return(list(cost = Inf))
    }
    cost <- 0
    for (j in seq_len(nrow(ends))) {
      cost <- cost + path_arrow_cost(at, ends[j, ], o, near = c(m$path[j], names(own)[own]), own = w)
      if (sqrt(sum((ends[j, ] - at)^2)) < reach[[w]] + path_moderator_least - 0.4) {
        cost <- cost + 5
      }
    }
    d <- o$discs[o$discs$id != w, ]
    cost <- cost + 20 * sum((d$x - at[1])^2 + (d$y - at[2])^2 < (d$r + reach[[w]] + 0.3)^2)
    list(at = at, cost = cost, ends = ends)
  }
  stay <- try(0)
  if (stay$cost < 3) {
    return(NULL)
  }
  best <- list(at = start, cost = stay$cost)
  for (shift in c(rbind(seq(0.5, 9, by = 0.5), -seq(0.5, 9, by = 0.5)))) {
    new <- try(shift)
    new$cost <- new$cost + 0.3 * abs(shift)
    if (new$cost < best$cost - 1e-9) {
      best <- new
    }
  }
  if (identical(best$at, start)) {
    return(NULL)
  }
  up <- best$at[across] > mean(best$ends[, across])
  list(at = best$at, outward = if (level) (if (up) 90 else 270) else if (up) 0 else 180)
}

#' Put the labels of moderators' paths where there is room for them
#'
#' When the diagram is made and when nodes move, the labels of moderators'
#' arrows, of their own paths, and of paths that these cross go as far as
#' they can be from other paths, nodes, and labels. The positions are kept in
#' the arguments of the recipes, so one given with
#' `restyle(labels_of(...), position = )` wins.
#' @param rebuild draw the paths again if their labels moved?
#' @keywords internal
#' @noRd
path_spread_moderator_labels <- function(x, rebuild = TRUE) {
  recipes <- x@recipes
  role <- vapply(recipes, \(r) r$role, character(1))
  is_mod <- role == "moderation"
  if (!any(is_mod)) {
    return(x)
  }
  o <- path_obstacles(x)
  labeled <- vapply(recipes, \(r) S7::S7_inherits(r$args$label, ob_label), logical(1))
  labeled <- intersect(names(recipes)[labeled], names(o$lines))
  moderators <- vapply(recipes[is_mod], \(r) r$vars[1], character(1))
  moderated <- vapply(recipes[is_mod], \(r) r$on_path, character(1))
  is_main <- role == "regression" & !(names(recipes) %in% moderated) &
    vapply(recipes, \(r) r$vars[1] %in% moderators, logical(1))
  arrows <- c(names(recipes)[is_mod], names(recipes)[is_main])
  # paths that a moderator's paths cross
  crossed <- Filter(\(id) {
    !(id %in% c(arrows, moderated)) && any(vapply(intersect(arrows, names(o$lines)), \(a) {
      l <- o$lines[[a]]
      only <- list(lines = o$lines[id], discs = o$discs[0, ])
      path_arrow_cost(l[1, ], l[nrow(l), ], only) > 0
    }, logical(1)))
  }, names(recipes)[role == "regression"])
  move <- intersect(c(arrows, crossed), labeled)
  if (length(move) == 0) {
    return(x)
  }
  # labels are wider than tall, so distances up and down count double
  wide <- \(m) cbind(m[, 1], 2 * m[, 2])
  lines <- lapply(o$lines, wide)
  position <- \(id) {
    p <- recipes[[id]]$args$label@position
    if (length(p) == 0 || is.na(p)) 0.5 else p
  }
  placed <- lapply(setdiff(labeled, move), \(id) path_line_at(lines[[id]], position(id)))
  changed <- character(0)
  tries <- seq(0.2, 0.8, by = 0.05)
  for (id in move) {
    room <- vapply(tries, \(t) {
      p <- path_line_at(lines[[id]], t)
      near <- vapply(lines[names(lines) != id], \(l) {
        sqrt(min((l[, 1] - p[1])^2 + (l[, 2] - p[2])^2))
      }, numeric(1))
      node <- sqrt((o$discs$x - p[1])^2 + (o$discs$y - p[2] / 2)^2) - o$discs$r
      apart <- vapply(placed, \(q) sqrt(sum((p - q)^2)), numeric(1))
      min(1.4, near) + 2 * min(2, apart) + min(0.7, node) - 0.4 * abs(t - 0.5)
    }, numeric(1))
    best <- tries[which.max(round(room, 6))]
    placed <- c(placed, list(path_line_at(lines[[id]], best)))
    if (!isTRUE(all.equal(recipes[[id]]$args$label@position, best))) {
      recipes[[id]]$args$label@position <- best
      changed <- c(changed, id)
    }
  }
  x@recipes <- recipes
  if (rebuild && length(changed) > 0) path_rebuild(x, changed) else x
}

# Drawing moderators ----

#' The ends of a moderator's arrow, as arguments of its maker
#'
#' It bends around the nodes in its way, as other paths do.
#' @keywords internal
#' @noRd
path_moderation_ends <- function(x, r, reach = NULL) {
  target <- path_connector_object(x, r$on_path)
  end <- target@midpoint(r$settings$to_position %||% r$at)
  end <- ob_point(end@x, end@y)
  bend <- if (!isTRUE(r$straight)) {
    # the end of the arrow as one more variable of the layout
    x@layout <- tibble::add_row(
      x@layout,
      id = " end", type = "observed", rank = NA_integer_, order = NA_integer_,
      x = end@x, y = end@y
    )
    reach <- reach %||% path_reaches(x)
    path_cross_bend(x, r$vars[1], " end", reach = reach)
  }
  list(from = path_node(x, r$vars[1]), to = end, arc_bend = bend)
}

#' The ids of the arrows that end on the paths `ids`
#' @keywords internal
#' @noRd
path_moderating <- function(x, ids) {
  names(x@recipes)[vapply(
    x@recipes,
    \(r) r$role == "moderation" && r$on_path %in% ids,
    logical(1)
  )]
}
