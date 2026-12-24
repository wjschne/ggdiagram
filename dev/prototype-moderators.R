# Prototype: moderator arrows, which end on another arrow (2026-12-23).
#
#   connect_line(from, line, position = 0.5)    # any diagram
#   m <- moderated_diagram(fit)                 # x:w -> w points at x's path
#   plot_moderated(m)
#   moderated_diagram(fit, moderators = "x")    # x moderates, whatever the order
#   moderated_diagram(fit, main = FALSE)        # conceptual diagram
#
# Run from the package folder, after devtools::load_all().
#
# The rule: in the product `a:b` predicting `y`, `b` points at the path from
# `a` to `y`. lavaan keeps the order as written. Products of three or more,
# and those whose `a` does not predict `y`, stay ordinary predictors.

#' An arrow from a shape to a point along a line (segment, arc, or connector)
connect_line <- function(from, line, position = 0.5, resect = 1, ...) {
  p <- line@midpoint(position)
  connect(from, ob_point(p@x, p@y), resect = resect, ...)
}

#' The moderation in a model: one row per arrow, with the outcome `y`, the
#' moderator `w`, the focal predictor `x`, and the label
moderator_table <- function(pt, est, moderators = TRUE) {
  out <- data.frame()
  for (i in which(pt$op == "~" & grepl(":", pt$rhs, fixed = TRUE))) {
    v <- strsplit(pt$rhs[i], ":", fixed = TRUE)[[1]]
    if (length(v) != 2) next
    # names given say which variable moderates; otherwise the second one does
    w <- if (is.character(moderators) && sum(v %in% moderators) == 1) {
      v[v %in% moderators]
    } else {
      v[2]
    }
    x <- if (w == v[2]) v[1] else v[2]
    if (!any(pt$op == "~" & pt$lhs == pt$lhs[i] & pt$rhs == x)) next
    out <- rbind(out, data.frame(y = pt$lhs[i], w = w, x = x, product = pt$rhs[i], label = est[i]))
  }
  out
}

#' A path diagram with moderator arrows
#'
#' A moderator that nothing predicts, and that is not itself moderated, is
#' put outside the paths, above or below the middle of those it moderates,
#' on the side where its arrows cross the fewest paths, nodes, and variances.
#' Any other moderator stays where the layout puts it.
#' @param main show the path from each moderator to the outcome?
#' @param at where on a path the arrow ends; `label_at` where the path's own
#'   label goes, out of its way
moderated_diagram <- function(
  model, moderators = TRUE, main = TRUE, at = 0.6, label_at = 0.3,
  estimates = NULL, sep = 1.6, layer_sep = 3.4, side = NULL, ...
) {
  pt <- path_partable(model)
  est <- path_estimate_labels(pt, estimates, FALSE)
  m <- moderator_table(pt, est, moderators)
  is_product <- pt$rhs %in% m$product | pt$lhs %in% m$product
  is_main <- pt$op == "~" & paste(pt$lhs, pt$rhs) %in% paste(m$y, m$w)
  outside <- setdiff(m$w, c(m$x, pt$lhs[pt$op == "~"], pt$lhs[pt$op == "=~"], pt$rhs[pt$op == "=~"]))
  drop <- is_product | (!main & is_main) |
    (pt$op != "=~" & (pt$rhs %in% outside | pt$lhs %in% outside))
  mains <- data.frame(y = pt$lhs, w = pt$rhs, label = est)[
    pt$op == "~" & pt$rhs %in% outside & (main | !is_main), ]
  pt <- pt[!drop, ]
  attr(pt, "intercepts") <- NULL
  d <- ob_path_diagram(pt, estimates = estimates, layer_sep = layer_sep, ...)
  ids <- unique(paste(m$y, "~", m$x))
  if (nrow(m) > 0) d <- align_labels(d, all_of(ids), position = label_at)
  out <- list(diagram = d, table = m, at = at, extra = list(), mains = mains)
  taken <- list()
  for (w in unique(outside)) {
    ends <- moderator_targets(out)[m$w == w, , drop = FALSE]
    x <- mean(ends$x)
    ys <- c(max(d@layout$y) + 2 + sep, min(d@layout$y) - 2 - sep)
    cost <- vapply(1:2, \(k) {
      hit <- moderator_crossings(d, c(x, ys[k]), ends, paste(ends$y0, "~", ends$x0))
      busy <- any(vapply(taken, \(t) abs(t[1] - x) < 2.4 && t[2] == ys[k], TRUE))
      hit + 10 * busy + 0.1 * (k - 1)
    }, 1)
    y <- if (is.null(side)) ys[which.min(cost)] else ys[match(side, c("above", "below"))]
    taken[[w]] <- c(x, y)
    out$extra[[w]] <- ob_observed(ob_point(x, y), label = w, id = w)
  }
  out
}

#' How many paths, variances, and nodes the straight arrows from `from` to
#' the points `ends` would cross, other than the paths they end on
moderator_crossings <- function(d, from, ends, own) {
  k <- seq(0, 1, length.out = 25)
  lines <- unlist(lapply(c("paths", "variances", "covariances"), \(part) {
    unlist(lapply(path_objects(S7::prop(d, part)), \(o) lapply(o@id, \(i) {
      p <- o[i]@midpoint(k)
      list(id = i, x = p@x, y = p@y)
    })), recursive = FALSE)
  }), recursive = FALSE)
  turn <- \(ax, ay, bx, by, cx, cy) sign((bx - ax) * (cy - ay) - (by - ay) * (cx - ax))
  sum(vapply(seq_len(nrow(ends)), \(j) {
    a <- from
    b <- c(ends$x[j], ends$y[j])
    n <- sum(vapply(lines, \(l) {
      if (l$id == own[j]) return(FALSE)
      i <- seq_len(length(l$x) - 1)
      any(turn(a[1], a[2], b[1], b[2], l$x[i], l$y[i]) != turn(a[1], a[2], b[1], b[2], l$x[i + 1], l$y[i + 1]) &
        turn(l$x[i], l$y[i], l$x[i + 1], l$y[i + 1], a[1], a[2]) != turn(l$x[i], l$y[i], l$x[i + 1], l$y[i + 1], b[1], b[2]))
    }, TRUE))
    # nodes, as circles that hold them
    t <- seq(0, 1, length.out = 50)
    px <- a[1] + t * (b[1] - a[1]); py <- a[2] + t * (b[2] - a[2])
    n + 3 * sum(vapply(seq_len(nrow(d@layout)), \(i) {
      any((px - d@layout$x[i])^2 + (py - d@layout$y[i])^2 < 1.1^2)
    }, TRUE))
  }, 1))
}

#' Where each arrow ends. Arrows that end on the same path are spread along it.
moderator_targets <- function(m) {
  t <- m$table
  path <- paste(t$y, "~", t$x)
  k <- stats::ave(seq_along(path), path, FUN = seq_along)
  n <- stats::ave(seq_along(path), path, FUN = length)
  at <- m$at + 0.2 * (k - (n + 1) / 2)
  p <- lapply(seq_along(path), \(i) path_connector_object(m$diagram, path[i])@midpoint(at[i]))
  data.frame(x = vapply(p, \(q) q@x, 1), y = vapply(p, \(q) q@y, 1), at = at, path = path, y0 = t$y, x0 = t$x)
}

#' The arrows, made from where the nodes and paths are
moderator_arrows <- function(m) {
  t <- m$table
  ends <- moderator_targets(m)
  node <- \(v) path_bare(m$extra[[v]] %||% path_node(m$diagram, v))
  text <- \(l) if (nzchar(l)) path_label(l)
  c(
    lapply(seq_len(nrow(m$mains)), \(i) {
      connect(node(m$mains$w[i]), node(m$mains$y[i]), label = text(m$mains$label[i]))
    }),
    lapply(seq_len(nrow(t)), \(i) {
      connect_line(node(t$w[i]), path_connector_object(m$diagram, ends$path[i]), ends$at[i], label = text(t$label[i]))
    })
  )
}

plot_moderated <- function(m, title = NULL, ...) {
  p <- ggdiagram(...) + m$diagram
  for (a in moderator_arrows(m)) p <- p + a
  for (e in m$extra) p <- p + e
  p + ggplot2::labs(title = title)
}
