# show_variance() ----

#' Show how much of each variable's variance is explained
#'
#' Divides the variables of a path diagram made by [ob_path_diagram()] into
#' the shares of variance that the model explains and does not: pie wedges,
#' clockwise from the top, in circles, and stacked bars, from the top, in
#' other shapes. The areas of the parts are proportional to their shares.
#' Variables with no predictors stay whole.
#'
#' With `by = "r2"`, the explained part is the variable's R-squared.
#'
#' With `by = "origin"`, the explained part is traced back to the variables
#' where the variance began, however many paths it took to arrive. In a
#' higher-order factor model, for example, an indicator has a share from the
#' general factor and a share from what is unique to its own factor. Each
#' share has the `fill` of the variable it came from, and what is left keeps
#' the variable's own `fill`. The colors follow the variables: a later
#' `restyle(dg, "visual", fill = "gold")` changes the shares of `visual`
#' everywhere. A product drawn as a moderator's arrow has no node, so its
#' share is dark gray.
#'
#' When variables with no predictors (or residuals) are correlated, part of
#' the explained variance belongs to no one source. It is drawn as one gray,
#' lined part. It can be negative, usually because of suppression (e.g.,
#' correlated predictors whose effects have opposite signs). Areas cannot
#' show a negative share, so such a variable is left whole, with a warning.
#'
#' In a model with a feedback loop, the part of a variable that is its own
#' includes what comes back to it through the loop, so with `by = "origin"`
#' it differs from the variable's standardized residual variance.
#'
#' Corners rounded by a [grid::unit()] (e.g., `grid::unit(2, "mm")`) are not
#' cut from the parts, so keep such corners small, or give a rectangle's
#' `vertex_radius` as a number.
#'
#' The parts are drawn on the nodes as they are when the diagram is added to
#' a plot, so they stay with nodes that are moved, resized, or restyled later.
#' The numbers are in the diagram's `@shares`.
#' @param x a diagram made by [ob_path_diagram()] from a model with
#'   standardized estimates
#' @param by how the variance is divided: `"r2"` (the default; explained or
#'   not), `"origin"` (by the variables where it began), or `"none"` (or
#'   `FALSE`), which removes the shares
#' @param fill colors. With `by = "r2"`, one color for the explained part
#'   (`"gray75"` if not given, or as light a mix of the options `ggdiagram.ink` and `ggdiagram.paper`). With `by = "origin"`, the `fill` of the
#'   variables that others depend on: a named vector (e.g., `c(visual =
#'   "gold")`), or one color for each in the order of `x@variables`. If not
#'   given, those that have no fill yet, or a white one, are given different
#'   colors.
#' @returns the diagram, with its shares in `@shares`: a tibble with a row
#'   for each share, and columns `id` (the variable), `part` (`"explained"`,
#'   `"source"`, `"shared"`, or `"residual"`), `source` (where a `"source"`
#'   part came from), and `share`. The shares of a variable sum to 1. A
#'   diagram with several groups also has a column `group`.
#' @seealso [ob_path_diagram()], [restyle()]
#' @export
#' @examples
#' model <- "
#' visual  =~ .8*x1 + .7*x2 + .6*x3
#' textual =~ .9*x4 + .8*x5 + .7*x6
#' g =~ .8*visual + .6*textual
#' "
#' dg <- ob_path_diagram(model, residuals = "none")
#'
#' # explained or not
#' ggdiagram(font_size = 14) + show_variance(dg)
#'
#' # where the variance began
#' dg <- show_variance(
#'   dg,
#'   by = "origin",
#'   fill = c(g = "#D3A9CF", visual = "#8DB7CF", textual = "#F2B880")
#' )
#' dg@shares
#' ggdiagram(font_size = 14) + dg
show_variance <- function(x, by = c("r2", "origin", "none"), fill = NULL) {
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}."
    )
  }
  by <- false_to_none(by, "by", c("r2", "origin", "none"))
  by <- rlang::arg_match(by, c("r2", "origin", "none"))
  if (S7::S7_inherits(fill, class_color)) {
    fill <- stats::setNames(c(fill@color), names(fill))
  }
  if (!is.null(fill) && !is.character(fill)) {
    cli::cli_abort("{.arg fill} must be a vector of colors, not {.obj_type_friendly {fill}}.")
  }
  if (length(x@groups) > 0) {
    x@groups <- lapply(x@groups, show_variance, by = by, fill = fill)
    x@shares <- if (by == "none") {
      data.frame()
    } else {
      purrr::list_rbind(lapply(x@groups, \(d) d@shares), names_to = "group")
    }
    return(x)
  }
  if (by == "none") {
    x@shares <- data.frame()
    return(x)
  }
  m <- path_standardized(x)
  x@shares <- path_shares(m, by)
  if (by == "r2") {
    if (length(fill) > 1) {
      cli::cli_abort(
        "With {.code by = \"r2\"}, {.arg fill} must be one color, not {length(fill)}."
      )
    }
    x@share_fill <- unname(fill %||% page_gray(75))
  } else {
    x <- path_fill_sources(x, m, fill)
  }
  lost <- path_undrawn_shares(x@shares)
  if (length(lost) > 0) {
    cli::cli_warn(c(
      "The shares of {.val {lost}} cannot be drawn, because at least one is negative.",
      i = "This happens with suppression (e.g., correlated predictors with effects of opposite signs) and with negative variances.",
      i = "The numbers are in the diagram's {.code @shares}."
    ))
  }
  x
}

# The numbers ----

#' The standardized model of a path diagram
#'
#' Paths `A` (a row for each outcome) and covariances `S` of the variables
#' without predictors and of the residuals. A one-unit change in the
#' residual of a variable changes the others by `total`, so the correlations
#' are `total %*% S %*% t(total)`.
#' @keywords internal
#' @noRd
path_standardized <- function(x, call = rlang::caller_env()) {
  pt <- x@data
  is_combined <- length(x@groups) == 0 && any(c("across", "differs") %in% names(pt)) && !("std.all" %in% names(pt))
  if (!is.null(pt$missing)) {
    # paths of other models (path_models.R)
    pt <- pt[!(pt$missing %in% TRUE), ]
  }
  is_edge <- pt$op %in% c("=~", "~")
  if (path_has_slopes(x)) {
    path_abort_slopes("{.arg x} has no shares of variance.", call = call)
  }
  if (is.null(pt$std.all) || anyNA(pt$std.all[is_edge])) {
    cli::cli_abort(
      c(
        "The model of {.arg x} has no standardized estimates.",
        i = if (is_combined) "A diagram that combines several groups or models has no one number for each variable. Use {.code groups = \"separate\"}.",
        i = "Make the diagram from a fitted model, or from syntax with standardized coefficients (e.g., {.code \"visual =~ .7*x1 + .8*x2\"})."
      ),
      call = call
    )
  }
  # products drawn as moderators' arrows are in the model, but not nodes
  v <- union(x@variables$id, path_variables(pt))
  A <- S <- matrix(0, length(v), length(v), dimnames = list(v, v))
  l <- pt[pt$op == "=~", ]
  A[cbind(l$rhs, l$lhs)] <- l$std.all
  r <- pt[pt$op == "~", ]
  A[cbind(r$lhs, r$rhs)] <- r$std.all
  own <- pt[pt$op == "~~" & pt$lhs == pt$rhs, ]
  S[cbind(own$lhs, own$rhs)] <- own$std.all
  # a variable without predictors has a variance of 1, listed or not
  outcomes <- rowSums(A != 0) > 0
  diag(S)[!outcomes] <- 1
  unknown <- union(
    setdiff(v[outcomes], own$lhs),
    own$lhs[is.na(own$std.all) & own$lhs %in% v[outcomes]]
  )
  if (length(unknown) > 0) {
    cli::cli_abort(
      "The model of {.arg x} has no residual variance for {.val {unknown}}.",
      call = call
    )
  }
  # lavaan's standardized covariance of two residuals is their correlation
  k <- pt[pt$op == "~~" & pt$lhs != pt$rhs & !is.na(pt$std.all), ]
  k$cov <- k$std.all * sqrt(abs(diag(S)[k$lhs] * diag(S)[k$rhs]))
  S[cbind(k$lhs, k$rhs)] <- S[cbind(k$rhs, k$lhs)] <- k$cov
  total <- solve(diag(length(v)) - A)
  dimnames(total) <- dimnames(A)
  list(A = A, S = S, total = total)
}

#' The shares of each outcome's variance, which sum to 1
#' @keywords internal
#' @noRd
path_shares <- function(m, by) {
  v <- rownames(m$A)
  # variables furthest back first, so that sources are in the same order in
  # every node
  depth <- rowSums(abs(m$total) > 1e-12)
  outcomes <- v[rowSums(m$A != 0) > 0]
  purrr::map(outcomes, \(y) {
    residual <- m$S[y, y]
    if (by == "r2") {
      return(tibble::tibble(
        id = y,
        part = c("explained", "residual"),
        source = NA_character_,
        share = c(1 - residual, residual)
      ))
    }
    effect <- m$total[y, ]
    # in a feedback loop, a residual's effect comes back to its own variable
    residual <- unname(effect[y]^2 * residual)
    from <- v[v != y & abs(effect) > 1e-12 & diag(m$S) != 0]
    from <- from[order(depth[from], match(from, v))]
    own <- unname(effect[from]^2 * diag(m$S)[from])
    shared <- 1 - residual - sum(own)
    if (abs(shared) < 1e-6) {
      shared <- numeric(0)
    }
    tibble::tibble(
      id = y,
      part = c(rep("source", length(from)), rep("shared", length(shared)), "residual"),
      source = c(from, rep(NA_character_, length(shared) + 1)),
      share = c(own, shared, residual)
    )
  }) |>
    purrr::list_rbind()
}

#' The variables whose shares include a negative one
#' @keywords internal
#' @noRd
path_undrawn_shares <- function(shares) {
  unique(shares$id[shares$share < -1e-6])
}

# Drawing ----

#' Give the sources of variance different fills
#' @keywords internal
#' @noRd
path_fill_sources <- function(x, m, fill, call = rlang::caller_env()) {
  v <- rownames(m$A)
  sources <- v[colSums(m$A != 0) > 0 & v %in% x@layout$id]
  if (is.null(fill)) {
    fills <- unlist(lapply(sources, \(s) path_node_fill(path_whole_node(x, s))))
    plain <- is.na(fills) | tolower(fills) %in% c("white", "#ffffff", "transparent", tolower(paper_color()))
    if (!any(plain)) {
      return(x)
    }
    fill <- grDevices::hcl.colors(length(sources), "Set 2")[plain]
    sources <- sources[plain]
  } else if (!is.null(names(fill))) {
    unknown <- setdiff(names(fill), sources)
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "The names of {.arg fill} must be variables that others depend on, not {.val {unknown}}.",
          i = "They are {.val {sources}}."
        ),
        call = call
      )
    }
    sources <- names(fill)
  } else if (!(length(fill) %in% c(1, length(sources)))) {
    cli::cli_abort(
      c(
        "{.arg fill} must be named, or have one color for each of the {length(sources)} variables that others depend on.",
        i = "They are {.val {sources}}."
      ),
      call = call
    )
  }
  if (length(sources) == 0) {
    return(x)
  }
  path_restyle_nodes(x, sources, list(fill = unname(fill)), call = call)
}

# The fill of the share of a product that is drawn as a moderator's arrow
path_product_fill <- 65

#' The fill of one node, `NA` if it has none
#' @keywords internal
#' @noRd
path_node_fill <- function(o) {
  if (length(o@fill) == 0) NA_character_ else as.character(o@fill)[1]
}

#' What is drawn for the observed or latent variables: the nodes, or with
#' shares, the nodes without their labels, the parts, and then the outlines
#' and labels
#' @keywords internal
#' @noRd
path_node_layers <- function(x, part) {
  nodes <- S7::prop(x, part)
  shares <- x@shares
  if (nrow(shares) == 0) {
    return(list(nodes))
  }
  each <- part_objects(nodes)
  names(each) <- vapply(each, \(o) o@id, character(1))
  # what is left (the residual) is the node itself
  shares <- shares[
    shares$part != "residual" &
      shares$share > 1e-6 &
      shares$id %in% names(each) &
      !(shares$id %in% path_undrawn_shares(shares)),
  ]
  if (nrow(shares) == 0) {
    return(list(nodes))
  }
  from <- unique(shares$source[shares$part == "source"])
  fills <- vapply(
    stats::setNames(from, from),
    \(v) if (v %in% x@layout$id) path_node_fill(path_whole_node(x, v)) else page_gray(path_product_fill),
    character(1)
  )
  shares$fill <- unname(ifelse(
    shares$part == "source",
    fills[shares$source],
    ifelse(shares$part == "shared", page_gray(85), x@share_fill[1])
  ))
  shares$fill[is.na(shares$fill)] <- paper_color()
  # each part runs from one share of the node's area to another
  shares$to <- pmin(stats::ave(shares$share, shares$id, FUN = cumsum), 1)
  shares$from <- pmax(shares$to - shares$share, 0)
  is_round <- vapply(each[shares$id], S7::S7_inherits, logical(1), class = ob_circle)
  c(
    list(path_each_node(nodes, path_without_label)),
    path_share_wedges(each, shares[is_round, ]),
    path_share_bars(each, shares[!is_round, ]),
    list(path_each_node(nodes, path_outline_only))
  )
}

#' Apply a function to nodes, which are one object, or a list if they are of
#' several classes
#' @keywords internal
#' @noRd
path_each_node <- function(nodes, f) {
  if (S7::S7_inherits(nodes, ob_shape_list)) {
    bind_or_null(lapply(part_objects(nodes), f))
  } else {
    f(nodes)
  }
}

path_without_label <- function(o) {
  o@label <- character(0)
  o
}

path_outline_only <- function(o) {
  o@fill <- NA_character_
  for (nm in intersect(c("shade", "pattern", "shadow"), S7::prop_names(o))) {
    S7::prop(o, nm) <- list()
  }
  o
}

#' Mark layers as parts of nodes, which check_diagram() does not take for
#' more shapes
#' @keywords internal
#' @noRd
mark_node_part <- function(g) {
  if (inherits(g, "Layer")) {
    g$ggdiagram_node_part <- TRUE
    return(g)
  }
  lapply(g, mark_node_part)
}

#' Mark layers of nodes that paths run through on purpose, which
#' check_diagram() does not report
#' @keywords internal
#' @noRd
mark_on_path <- function(g) {
  if (inherits(g, "Layer")) {
    g$ggdiagram_on_path <- TRUE
    return(g)
  }
  lapply(g, mark_on_path)
}

#' The parts of circles, as wedges clockwise from the top. All of them are
#' one object, and those that are shared, which are lined, another.
#' @keywords internal
#' @noRd
path_share_wedges <- function(each, d) {
  at <- each[d$id]
  x <- vapply(at, \(o) o@center@x, numeric(1), USE.NAMES = FALSE)
  y <- vapply(at, \(o) o@center@y, numeric(1), USE.NAMES = FALSE)
  r <- vapply(at, \(o) o@radius, numeric(1), USE.NAMES = FALSE)
  whole <- d$share > 1 - 1e-6
  lined <- d$part == "shared"
  c(
    if (any(whole)) {
      list(ob_circle(ob_point(x[whole], y[whole]), radius = r[whole], fill = d$fill[whole], color = NA))
    },
    lapply(Filter(any, list(!lined & !whole, lined & !whole)), \(k) {
      ob_wedge(
        ob_point(x[k], y[k]),
        radius = r[k],
        start = turn(0.25 - d$to[k]),
        end = turn(0.25 - d$from[k]),
        fill = d$fill[k],
        color = NA,
        pattern = if (lined[k][1]) "lines" else list()
      )
    })
  )
}

#' The parts of other shapes, as bars stacked from the top
#' @keywords internal
#' @noRd
path_share_bars <- function(each, d) {
  outlines <- lapply(each[unique(d$id)], path_node_outline)
  bars <- purrr::pmap(list(d$id, d$from, d$to), \(id, from, to) {
    xy <- outlines[[id]]
    cuts <- path_area_cuts(xy, c(from, to))
    p <- cut_outline(cut_outline(xy, cuts[1], above = FALSE), cuts[2], above = TRUE)
    if (nrow(p) < 3) NULL else ob_point(p[, 1], p[, 2])
  })
  drawn <- !vapply(bars, is.null, logical(1))
  lined <- d$part == "shared"
  lapply(Filter(any, list(drawn & !lined, drawn & lined)), \(k) {
    ob_polygon(
      bars[k],
      fill = d$fill[k],
      color = NA,
      pattern = if (lined[k][1]) "lines" else list()
    )
  })
}

#' The points of a node's outline, as a matrix
#' @keywords internal
#' @noRd
path_node_outline <- function(o) {
  d <- if (S7::S7_inherits(o, ob_rectangle)) {
    r <- o@vertex_radius
    if (is.numeric(r) && !grid::is.unit(r) && length(r) %in% c(1, 4)) {
      if (length(r) == 1) {
        r <- unname(r)
        o@vertex_radius <- c(northeast = r, northwest = r, southwest = r, southeast = r)
      }
      rectangle_corner_outline(o)
    } else {
      bind(list(o@northeast, o@northwest, o@southwest, o@southeast))
    }
  } else {
    # corners are exact, and faster than points found around the shape
    d <- o
    if (!S7::S7_inherits(o, ob_ellipse) && "polygon" %in% S7::prop_names(o)) {
      d <- o@polygon
    }
    if (S7::S7_inherits(d, ob_polygon)) d@p[[1]] else affine_outline(o)
  }
  cbind(d@x, d@y)
}

#' The part of an outline above or below a height
#' @keywords internal
#' @noRd
cut_outline <- function(xy, height, above) {
  n <- nrow(xy)
  if (n < 3) {
    return(xy)
  }
  d <- if (above) xy[, 2] - height else height - xy[, 2]
  after <- c(2:n, 1)
  crossing <- (d > 0 & d[after] < 0) | (d < 0 & d[after] > 0)
  w <- d / (d - d[after])
  cross <- xy + w * (xy[after, , drop = FALSE] - xy)
  # each point kept, then the crossing on the way to the next one
  out <- matrix(NA_real_, 2 * n, 2)
  out[2 * seq_len(n) - 1, ][d >= 0, ] <- xy[d >= 0, ]
  out[2 * seq_len(n), ][crossing, ] <- cross[crossing, ]
  out[!is.na(out[, 1]), , drop = FALSE]
}

#' The heights that leave shares of an outline's area above them
#' @keywords internal
#' @noRd
path_area_cuts <- function(xy, share) {
  ends <- range(xy[, 2])
  whole <- outline_area(xy)
  vapply(share, \(s) {
    if (s <= 1e-9) {
      return(ends[2])
    }
    if (s >= 1 - 1e-9) {
      return(ends[1])
    }
    stats::uniroot(
      \(h) {
        p <- cut_outline(xy, h, above = TRUE)
        (if (nrow(p) < 3) 0 else outline_area(p) / whole) - s
      },
      ends,
      tol = diff(ends) * 1e-5
    )$root
  }, numeric(1))
}
