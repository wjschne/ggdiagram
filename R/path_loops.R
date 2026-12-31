# Feedback loops in path diagrams ----
#
# In a nonrecursive model, a variable can come before itself (`y1 ~ y2` with
# `y2 ~ y1`), so it cannot be a layer past all of its predictors. The
# variables of a loop share a layer instead, as in most published figures.
# Neighbors in the loop are side by side as far as possible, as far apart as
# layers are, and two paths between the same two variables are drawn beside
# one another.

#' The order of the variables of one loop along their layer
#'
#' Of the orders in which the paths of the loop are shortest, the one nearest
#' the order given. Loops of more than seven variables, which would take long
#' to try in every order, keep the order given.
#' @param members the variables of the loop, in the order they would have
#' @keywords internal
#' @noRd
path_loop_order <- function(members, edges) {
  k <- length(members)
  if (k < 3 || k > 7) {
    return(members)
  }
  from <- match(edges$from, members)
  to <- match(edges$to, members)
  inside <- !is.na(from) & !is.na(to)
  # each row is an order: where each member goes
  at <- matrix(1L)
  for (i in 2:k) {
    at <- do.call(rbind, lapply(seq_len(i), \(p) cbind(at + (at >= p), p)))
  }
  long <- rowSums(abs(at[, from[inside], drop = FALSE] - at[, to[inside], drop = FALSE]))
  pairs <- utils::combn(k, 2)
  turned <- rowSums(at[, pairs[1, ], drop = FALSE] > at[, pairs[2, ], drop = FALSE])
  members[order(at[order(long, turned)[1], ])]
}

#' The first and last variables of layers in which a path arcs over others
#'
#' The arc meets them on the side where their variances would be.
#' @param lay a layout
#' @param regressions data frame with `from` and `to`
#' @returns a list of names, `first` and `last`, or `NULL` without such paths
#' @keywords internal
#' @noRd
path_arced <- function(lay, regressions) {
  a <- match(regressions$from, lay$id)
  b <- match(regressions$to, lay$id)
  far <- lay$rank[a] == lay$rank[b] & abs(lay$order[a] - lay$order[b]) > 1
  if (!any(far)) {
    return(NULL)
  }
  ranks <- unique(lay$rank[a[far]])
  ids <- lapply(ranks, \(r) lay$id[lay$rank == r][order(lay$order[lay$rank == r])])
  list(
    first = vapply(ids, \(i) i[1], character(1)),
    last = vapply(ids, \(i) i[length(i)], character(1))
  )
}

# Paths ----

# How far each of two paths between the same variables is from the line
# between their centers, at least
path_beside_least <- 0.42

#' The path that runs the other way between the variables of a regression
#' @param r the regression's recipe
#' @returns its id, or `NULL` if there is none
#' @keywords internal
#' @noRd
path_way_back <- function(x, r) {
  if (r$role != "regression") {
    return(NULL)
  }
  back <- vapply(
    x@recipes,
    \(o) o$role == "regression" && identical(o$vars, rev(r$vars)),
    logical(1)
  )
  if (any(back)) names(x@recipes)[back][1]
}

#' The `arc_bend` of a loading or regression, from the layout, or `NULL` for
#' a straight path
#' @keywords internal
#' @noRd
path_bend <- function(x, r, reach = NULL) {
  x <- path_level_view(x, r$vars)
  if (isTRUE(r$straight)) {
    return(NULL)
  }
  skip <- path_skip_bend(x, r$vars[1], r$vars[2])
  if (is.null(skip)) {
    bend <- path_cross_bend(x, r$vars[1], r$vars[2], reach = reach, around = isTRUE(r$around))
    return(path_bend_over(x, r, bend, reach = reach, apart = path_over_apart))
  }
  skip <- path_bend_over(x, r, skip, reach = reach)
  # of two that arc over the same variables, one is outside the other
  k <- match(r$vars, x@layout$id)
  if (k[1] > k[2] && !is.null(path_way_back(x, r))) {
    skip <- skip * 1.4
  }
  skip
}

# How much higher an arc is than a shorter one beneath it, so that neither is
# on the label of the other
path_over_clear <- 1
# and how much more it is bent (`arc_bend`) than one that shares an end with it,
# so that their arrowheads are apart. (In a row, the variances above the
# variables leave no room for that.)
path_over_apart <- 0.15

#' Bend a path enough to clear the shorter ones beneath it
#'
#' Paths that skip variables in a line would otherwise have about the same
#' height, whatever their length, and lie on one another.
#' @param r the path's recipe
#' @param bend its `arc_bend`, or `NULL` if it is straight
#' @param apart how much more it is bent than a shorter one with the same end
#' @returns `bend`, larger if it needs to be
#' @keywords internal
#' @noRd
path_bend_over <- function(x, r, bend, reach = NULL, apart = 0) {
  if (is.null(bend)) {
    return(NULL)
  }
  lay <- x@layout
  at <- \(v) unlist(lay[match(v, lay$id), c("x", "y")])
  from <- at(r$vars[1])
  span <- sqrt(sum((at(r$vars[2]) - from)^2))
  along <- (at(r$vars[2]) - from) / span
  right <- c(along[[2]], -along[[1]])
  size <- abs(bend)
  for (q in x@recipes) {
    if (!(q$role %in% c("loading", "regression")) || setequal(q$vars, r$vars) || !all(q$vars %in% lay$id)) {
      next
    }
    ends <- rbind(at(q$vars[1]) - from, at(q$vars[2]) - from)
    pos <- drop(ends %*% along) / span
    if (any(abs(ends %*% right) > 1e-6) || any(pos < -1e-6 | pos > 1 + 1e-6)) {
      next
    }
    # (only shorter ones, so that this ends)
    if (abs(diff(pos)) > 1 - 1e-6) {
      next
    }
    under <- path_bend(x, q, reach = reach)
    # on the same side, seen from the path's start
    if (is.null(under) || sign(under) * sign(diff(pos)) != sign(bend)) {
      next
    }
    # an arc's height is about `arc_bend` times half its length, and at
    # position p, 4 * p * (1 - p) times that
    middle <- mean(pos)
    height <- abs(under) * abs(diff(pos)) * span / 2 + path_over_clear
    size <- max(size, 2 * height / (4 * middle * (1 - middle)) / span)
    if (any(q$vars %in% r$vars)) {
      size <- max(size, abs(under) + apart)
    }
  }
  sign(bend) * min(size, 1)
}

#' The size of text in a diagram, in its units (see label_size_estimate())
#' @keywords internal
#' @noRd
path_em <- function(lay) {
  max(diagram_label_em, path_layout_side(lay) * path_label_share)
}

#' The ends and label of a path beside the one that runs the other way
#'
#' Each path is to the right of the line between the centers, as seen along
#' it, so that the two do not cross. They are far enough apart that the
#' label of one does not cover the other, and if the labels still would
#' overlap, each is nearer the start of its own path.
#' @param r the path's recipe
#' @param back the id of the other path
#' @param label the path's label
#' @returns a list with `from`, `to`, and `label`
#' @keywords internal
#' @noRd
path_beside <- function(x, r, back, label) {
  from <- path_node(x, r$vars[1])
  to <- path_node(x, r$vars[2])
  a <- c(from@center@x, from@center@y)
  b <- c(to@center@x, to@center@y)
  span <- sqrt(sum((b - a)^2))
  if (span == 0) {
    return(list(from = from, to = to, label = label))
  }
  along <- (b - a) / span
  right <- c(along[2], -along[1])
  angle <- atan2(along[2], along[1])
  text <- \(l) if (S7::S7_inherits(l, ob_label)) as.character(l@label) else ""
  size <- label_size_estimate(
    c(text(label), text(x@recipes[[back]]$args$label)),
    em = path_em(x@layout)
  )
  across <- max(size$width * abs(right[1]) + size$height * abs(right[2]))
  # how far the smaller node reaches to the side
  side <- min(vapply(
    list(from@point_at(radian(angle - pi / 2)), to@point_at(radian(angle - pi / 2))),
    \(p) p@x * right[1] + p@y * right[2],
    numeric(1)
  ) - c(sum(a * right), sum(b * right)))
  off <- min(max(path_beside_least, (across / 2 + path_label_margin) / 2), 0.8 * side)
  # the point of a node's edge that is `off` to the right
  edge <- function(node, center, base) {
    gap <- function(turn) {
      p <- node@point_at(radian(base + turn))
      sum((c(p@x, p@y) - center) * right) - off
    }
    turn <- stats::uniroot(gap, c(-pi / 2, pi / 2), tol = 1e-9)$root
    p <- node@point_at(radian(base + turn))
    ob_point(p@x, p@y)
  }
  ends <- list(from = edge(from, a, angle), to = edge(to, b, angle + pi))
  if (S7::S7_inherits(label, ob_label)) {
    # (a moderated path has its label nearer its start already)
    apart <- if (across > 2 * off) {
      max(size$width * abs(along[1]) + size$height * abs(along[2]))
    } else {
      0
    }
    long <- (ends$to - ends$from)@r
    position <- 0.5 - min(max(0.08, apart / (2 * long)), 0.25)
    label@position <- min(label@position, position, na.rm = TRUE)
  }
  c(ends, list(label = label))
}

#' How high an arc must rise to clear the nodes it passes over, with their
#' residuals
#'
#' `path_clearance` is enough for variances above nodes in a row. Error nodes
#' reach farther, as do labels beside the nodes of a column.
#' @param f,t the ends of the path
#' @param forward the way the arc bulges, as a unit vector
#' @keywords internal
#' @noRd
path_arc_height <- function(x, f, t, forward) {
  lay <- x@layout
  ends <- lay[match(c(f, t), lay$id), ]
  over <- lay[
    lay$rank %in% ends$rank &
      lay$order > min(ends$order) &
      lay$order < max(ends$order),
  ]
  level <- forward[2] != 0
  # (a column is drawn smaller to fit a figure wider than it is tall, so its
  # text is larger relative to it)
  em <- path_em(lay) * if (level) 1 else 1.4
  extent <- function(text) {
    size <- label_size_estimate(text, em = em)
    if (level) size$height else size$width
  }
  side <- atan2(forward[2], forward[1]) * 180 / pi
  # half of the arc's own label, and a gap
  margin <- label_size_estimate("0", em = em)$height / 2 + path_label_margin
  needed <- vapply(over$id, \(v) {
    at <- path_residual_side(x, v)
    if (is.null(at) || abs(((at - side + 180) %% 360) - 180) >= 45) {
      return(0)
    }
    node <- path_node(x, v)
    half <- (node@point_at(degree(side)) - node@center)@r
    eid <- paste0("e_", v)
    reach <- if (!is.null(x@errors) && eid %in% x@errors@id) {
      e <- path_node(x, eid)
      r <- (e@point_at(degree(side)) - e@center)@r
      spacing <- unname(x@error_spacing[v])
      sep <- unname(x@error_sep[v])
      center <- if (is.na(spacing)) {
        half + (if (is.na(sep)) path_default_error_sep else sep) + r
      } else {
        spacing
      }
      text <- if (v %in% names(x@error_text)) x@error_text[[v]] else ""
      center + r + if (nzchar(text)) extent(text) + path_label_margin else 0
    } else if (!level) {
      label <- x@recipes[[paste(v, "~~", v)]]$args$label
      half + 0.95 + if (is.character(label) && length(label) == 1) extent(label) else 0
    } else {
      0
    }
    if (reach == 0) {
      return(0)
    }
    # an arc is lower toward its ends (see path_cross_bend())
    u <- if (level) "x" else "y"
    p <- (lay[[u]][lay$id == v] - ends[[u]][1]) / diff(ends[[u]])
    (reach + margin) / (4 * p * (1 - p))
  }, numeric(1))
  max(path_clearance, needed)
}
