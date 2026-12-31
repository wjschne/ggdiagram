# ob_outline ----

#' An outline around objects
#'
#' @description
#' Draws an outline that follows a set of objects, for a region behind them:
#' a cluster in a graph, a factor and its indicators, or a level of a model.
#' It stays `fit_sep` away from the edges of all of them.
#'
#' To draw a rectangle, circle, or ellipse around objects instead, use `fit`
#' in [ob_rectangle()], [ob_circle()], or [ob_ellipse()].
#'
#' @details
#' The outline is an [`ob_polygon`]. It can be connected to, placed, moved, and
#' styled as other polygons are. Without a `fill`, it is a line (black, unless
#' `color` is given); with a `fill` alone, it has no line. It does not follow objects that are moved
#' later, so make it after they are where they go. Add it to the plot before
#' them, so that it is drawn behind them.
#'
#' To label an outline, put a label beside it (e.g.,
#' `place(ob_label("Cluster 1"), outline, "above", sep = 0.1)`). The `label`
#' of the outline itself is at its center, where an object may be.
#'
#' # What is enclosed
#'
#' Shapes and lines are enclosed whole, and groups and lists by their members.
#' A label or a point counts as its center, because its size is not known
#' until it is drawn.
#'
#' After a diagram made by [ob_path_diagram()] or [ob_graph()], names choose
#' its parts, as in [restyle()]: `ob_outline(dg, "visual",
#' indicators_of("visual"))`. `avoid` can name parts of the same diagram. A
#' diagram alone stands for all its nodes.
#'
#' # Objects left out
#'
#' The outline bends around the objects in `avoid`. If one is well inside, the
#' outline opens to it from the nearest edge. Objects that are enclosed
#' keep at least half of `fit_sep`, so an object that is very close to them
#' may not be left out entirely. An object that the enclosed objects surround
#' cannot be left out, and gives a warning.
#'
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> the objects: shapes, lines,
#'   labels, points, groups, or lists of them; or a diagram and names of its
#'   parts (see What is enclosed). Named arguments are style properties of
#'   the outline (see [`ob_style`]).
#' @param type `"hull"` (the default) for the shape of a rubber band around
#'   the objects, or `"contour"` for one that follows the gaps between them
#' @param fit_sep distance between the objects' edges and the outline, 0 or
#'   more
#' @param avoid objects to leave out: an object, a list of them, or names of
#'   parts of the diagram in `...`
#' @param avoid_sep distance between the edges of the objects in `avoid` and
#'   the outline
#' @param label A character, angle, or [`ob_label`] object, at the center of
#'   the outline
#' @param style an [`ob_style`] for the outline
#' @param id character string to identify the outline
#' @returns an [`ob_polygon`] with one polygon
#' @seealso [ob_group()], which makes objects act as one
#' @export
#' @examples
#' a <- ob_circle(ob_point(0, 0), radius = 0.6)
#' b <- ob_rectangle(ob_point(4, 1), width = 1.6, height = 1)
#' d <- ob_ellipse(ob_point(2, 3.5), a = 1, b = 0.5)
#' other <- ob_circle(ob_point(2, 1.2), radius = 0.3, fill = "gold")
#'
#' hull <- ob_outline(a, b, d, fill = "gray90")
#' ggdiagram() + hull + a + b + d
#'
#' # closer, and around an object that does not belong
#' contour <- ob_outline(a, b, d, type = "contour", avoid = other)
#' ggdiagram() + contour + a + b + d + other
#'
#' # nodes of a diagram, by name
#' dg <- ob_graph(data.frame(from = c("a", "a", "b", "c"), to = c("b", "c", "d", "d")))
#' ggdiagram() +
#'   ob_outline(dg, "b", "c", linetype = "dashed", color = "firebrick") +
#'   dg
ob_outline <- function(
  ...,
  type = c("hull", "contour"),
  fit_sep = 0.25,
  avoid = NULL,
  avoid_sep = fit_sep,
  label = character(0),
  style = S7::class_missing,
  id = character(0)
) {
  call <- rlang::current_env()
  type <- rlang::arg_match(type)
  for (arg in c("fit_sep", "avoid_sep")) {
    v <- get(arg)
    if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v < 0) {
      cli::cli_abort("{.arg {arg}} must be a number of at least 0, not {.obj_type_friendly {v}}.")
    }
  }
  dots <- rlang::enquos(..., .ignore_empty = "all")
  named <- rlang::have_name(dots)
  found <- outline_objects(dots[!named], call = call)
  members <- outline_edges(found$objects, call = call)
  if (length(members) == 0) {
    cli::cli_abort("{.fn ob_outline} needs at least one object to enclose.")
  }
  # arcs are drawn with points this far from a true circle
  x <- unlist(lapply(members, \(o) o$x))
  y <- unlist(lapply(members, \(o) o$y))
  size <- max(diff(range(x)), diff(range(y)), 2 * fit_sep)
  tolerance <- max(fit_sep, size / 200) / 500
  p <- if (type == "hull") {
    outline_hull(x, y, fit_sep, tolerance)
  } else {
    outline_contour(outline_grow(members, fit_sep, tolerance), size, tolerance)
  }
  if (is.null(p) || outline_size(p) < size^2 * 1e-9) {
    cli::cli_abort(c(
      "The outline would have no area.",
      i = "Give {.arg fit_sep} a positive value."
    ))
  }
  avoid <- outline_objects(rlang::quos(!!rlang::enquo(avoid)), found$diagram, arg = "avoid", call = call)
  gone <- outline_edges(avoid$objects, arg = "avoid", call = call)
  if (length(gone) > 0) {
    p <- outline_avoid(p, gone, members, fit_sep, avoid_sep, tolerance, call = call)
  }
  p <- outline_tidy(p, tolerance)
  styles <- lapply(dots[named], rlang::eval_tidy)
  given <- names(styles)
  if (S7::S7_inherits(style, ob_style)) {
    given <- c(given, names(get_non_empty_props(style)))
  }
  if (!any(c("fill", "pattern", "shade") %in% given)) {
    # a line, through which what it encloses can be seen
    styles$fill <- NA
    if (!"color" %in% given) {
      styles$color <- diagram_option("ink")
    }
  }
  rlang::inject(
    ob_polygon(ob_point(p$x, p$y), label = label, style = style, id = id, !!!styles)
  )
}

# What is enclosed ----

#' The objects given to ob_outline(), with names standing for parts of the
#' diagram given before them
#' @param quos the arguments, as quosures
#' @param diagram a diagram given earlier
#' @returns a list: `objects`, and `diagram` (the last one given)
#' @keywords internal
#' @noRd
outline_objects <- function(quos, diagram = NULL, arg = "...", call = rlang::caller_env()) {
  is_diagram <- \(o) S7::S7_inherits(o, ob_path_diagram) || S7::S7_inherits(o, ob_graph)
  objects <- list()
  whole <- NULL # a diagram that no names follow (yet)
  for (q in as.list(quos)) {
    value <- tryCatch(rlang::eval_tidy(q), error = identity)
    if (is.null(value)) {
      next
    }
    # a name, or a selection, which cannot be evaluated by itself
    chooses <- inherits(value, "error") || is.character(value)
    if (chooses) {
      if (is.null(diagram)) {
        if (inherits(value, "error")) {
          rlang::cnd_signal(value)
        }
        cli::cli_abort(
          c(
            "{.arg {arg}} has names ({.val {value}}), but no diagram to find them in.",
            i = "Give the diagram first (e.g., {.code ob_outline(dg, \"x1\", \"x2\")})."
          ),
          call = call
        )
      }
      whole <- NULL
      objects <- c(objects, outline_chosen(diagram, q, call = call))
      next
    }
    objects <- c(objects, whole)
    whole <- NULL
    if (is_diagram(value)) {
      diagram <- value
      whole <- list(value)
    } else {
      objects <- c(objects, list(value))
    }
  }
  list(objects = c(objects, whole), diagram = diagram)
}

#' Parts of a diagram chosen by name, as a list of objects
#' @keywords internal
#' @noRd
outline_chosen <- function(x, quo, call) {
  if (S7::S7_inherits(x, ob_graph)) {
    ids <- graph_select(x, quo, labels = FALSE, call = call)
    return(c(
      lapply(ids$nodes, \(i) x@nodes[i]),
      Filter(\(o) o@id %in% ids$edges, part_objects(x@edges))
    ))
  }
  ids <- path_select(x, quo, nodes = TRUE, call = call)
  nodes <- path_node_ids(x)
  lapply(ids, \(i) {
    part <- names(nodes)[vapply(nodes, \(n) i %in% n, logical(1))]
    if (length(part) > 0) {
      return(S7::prop(x, part[1])[i])
    }
    if (startsWith(i, path_label_mark) || startsWith(i, path_error_label_mark)) {
      cli::cli_abort(
        c(
          "An outline encloses variables and connectors, not labels.",
          i = "Choose the parts themselves (e.g., {.val {x@layout$id[1]}})."
        ),
        call = call
      )
    }
    path_connector_object(x, i)
  })
}

#' The edges of objects: a list with `x`, `y`, and `closed` (a shape, rather
#' than a line or a point) for each
#' @keywords internal
#' @noRd
outline_edges <- function(o, arg = "...", call = rlang::caller_env()) {
  again <- \(v) {
    unlist(lapply(unname(v), outline_edges, arg = arg, call = call), recursive = FALSE)
  }
  is <- \(...) any(vapply(list(...), \(cl) S7::S7_inherits(o, cl), logical(1)))
  if (is.null(o)) {
    return(NULL)
  }
  if (is.list(o) && !S7::S7_inherits(o)) {
    return(again(o))
  }
  if (is(ob_shape_list)) {
    return(again(S7::S7_data(o)))
  }
  if (is(ob_group)) {
    return(again(o@members))
  }
  if (is(ob_path_diagram)) {
    return(again(list(o@observed, o@latent, o@composites, o@errors, o@intercepts)))
  }
  if (is(ob_graph)) {
    return(again(list(o@nodes)))
  }
  if (is(ob_latex)) {
    return(again(list(o@rectangle)))
  }
  if (is(ob_line) || !(S7::S7_inherits(o) && S7::prop_exists(o, "length")) || is(ob_style, ob_angle)) {
    cli::cli_abort(
      c(
        if (is(ob_line)) {
          "{.arg {arg}} cannot have an {.cls ob_line}, which has no ends."
        } else {
          "{.arg {arg}} must have ggdiagram objects, not {.obj_type_friendly {o}}."
        }
      ),
      call = call
    )
  }
  edge <- function(p, closed) {
    if (!all(is.finite(c(p@x, p@y)))) {
      cli::cli_abort("{.arg {arg}} must have objects with finite coordinates.", call = call)
    }
    list(list(x = p@x, y = p@y, closed = closed))
  }
  # one at a time (each point is a member by itself)
  if (is(ob_point, ob_label)) {
    p <- if (is(ob_label)) o@center else o
    return(unlist(
      lapply(seq_len(p@length), \(i) edge(ob_point(p@x[i], p@y[i]), FALSE)),
      recursive = FALSE
    ))
  }
  if (o@length != 1) {
    return(again(unbind(o)))
  }
  along <- seq(0, 1, length.out = 61)
  if (is(ob_segment)) {
    return(edge(bind(c(o@p1, o@p2)), FALSE))
  }
  if (is(ob_path)) {
    return(edge(o@p[[1]], FALSE))
  }
  if (is(ob_polygon)) {
    return(edge(o@p[[1]], TRUE))
  }
  if (is(ob_bezier)) {
    return(edge(o@midpoint(along), FALSE))
  }
  if (is(ob_rectangle)) {
    return(edge(bind(c(o@northeast, o@northwest, o@southwest, o@southeast)), TRUE))
  }
  if (is(ob_circle, ob_ellipse, ob_reuleaux)) {
    return(edge(o@point_at(degree(seq(0, 357, 3))), TRUE))
  }
  shape <- o@polygon
  if (S7::S7_inherits(shape, ob_polygon)) {
    return(edge(shape@p[[1]], TRUE))
  }
  # arcs (open, or closed as a wedge or a circular segment), braces, and
  # curves of functions
  open <- is(ob_function, ob_brace) || (is(ob_arc) && !identical(o@type, "wedge") && !identical(o@type, "segment"))
  shape <- shape[is.finite(shape$x) & is.finite(shape$y), ]
  edge(ob_point(shape$x, shape$y), !open)
}

# Geometry ----

# Polygons are lists of `x` and `y`, as polyclip has them

#' The area of a polygon (negative for a hole)
#' @keywords internal
#' @noRd
outline_area_signed <- function(p) {
  sum(p$x * c(p$y[-1], p$y[1]) - c(p$x[-1], p$x[1]) * p$y) / 2
}
outline_size <- function(p) abs(outline_area_signed(p))

outline_offset <- function(ps, by, tolerance) {
  if (by == 0 || length(ps) == 0) {
    return(ps)
  }
  polyclip::polyoffset(ps, by, jointype = "round", arctol = tolerance)
}

# polygons that are not holes
outline_outer <- function(ps) Filter(\(p) outline_area_signed(p) > 0, ps)

#' Edges grown by `sep`, joined where they overlap
#' @keywords internal
#' @noRd
outline_grow <- function(edges, sep, tolerance) {
  sep <- max(sep, tolerance)
  grown <- lapply(edges, \(o) {
    if (o$closed) {
      return(outline_offset(list(o[c("x", "y")]), sep, tolerance))
    }
    if (length(o$x) == 1) {
      # a point is a very short line
      o <- list(x = o$x + c(0, tolerance / 100), y = rep(o$y, 2))
    }
    polyclip::polylineoffset(
      list(o[c("x", "y")]), sep,
      jointype = "round", endtype = "openround", arctol = tolerance
    )
  })
  Reduce(
    \(a, b) polyclip::polyclip(a, b, "union", fillA = "nonzero", fillB = "nonzero"),
    grown
  )
}

outline_hull <- function(x, y, sep, tolerance) {
  k <- rev(grDevices::chull(x, y))
  if (sep == 0) {
    return(if (length(k) > 2) list(x = x[k], y = y[k]))
  }
  outline_grow(list(list(x = x[k], y = y[k], closed = length(k) > 2)), sep, tolerance)[[1]]
}

#' One outline around polygons, following the gaps between them
#'
#' The polygons are grown by some reach and shrunk again, which fills the gaps
#' narrower than twice the reach. The reach is half again the least that
#' makes one piece, so that no neck is thin.
#' @keywords internal
#' @noRd
outline_contour <- function(ps, size, tolerance) {
  closed <- \(reach, tol) {
    outline_outer(outline_offset(outline_offset(ps, reach, tol), -reach, tol))
  }
  low <- 0
  high <- size
  if (length(outline_outer(ps)) == 1) {
    high <- 0
  } else {
    # small objects that are far apart need a long reach
    while (length(closed(high, 10 * tolerance)) > 1) {
      low <- high
      high <- 2 * high
      if (high > 1e4 * size) {
        # nothing to follow: a rubber band
        x <- unlist(lapply(ps, \(p) p$x))
        y <- unlist(lapply(ps, \(p) p$y))
        return(outline_hull(x, y, 0, tolerance))
      }
    }
    # (to within 1%, with coarser arcs, which is faster)
    while (high - low > 0.01 * high) {
      mid <- (low + high) / 2
      if (length(closed(mid, 10 * tolerance)) == 1) high <- mid else low <- mid
    }
  }
  out <- closed(max(1.5 * high, 200 * tolerance), tolerance)
  out[[which.max(vapply(out, outline_size, numeric(1)))]]
}

#' Cut out what an outline is to avoid
#' @param gone,members edges, from outline_edges()
#' @keywords internal
#' @noRd
outline_avoid <- function(p, gone, members, sep, avoid_sep, tolerance, call) {
  clip <- \(a, b, op) polyclip::polyclip(a, b, op, fillA = "nonzero", fillB = "nonzero")
  kept <- outline_grow(members, sep / 2, tolerance)
  gone <- outline_outer(outline_grow(gone, avoid_sep, tolerance))
  gone <- Filter(\(g) length(clip(list(p), list(g), "intersection")) > 0, gone)
  if (length(gone) == 0) {
    return(p)
  }
  closed_in <- FALSE
  bays <- list()
  for (g in gone) {
    cut <- clip(list(p), list(g), "minus")
    if (length(outline_outer(cut)) < length(cut)) {
      # a hole: open it to the nearest edge
      b <- outline_bay(p, g, kept, clip)
      closed_in <- closed_in || is.null(b)
      bays <- c(bays, list(b))
    } else {
      bays <- c(bays, list(g))
    }
  }
  if (closed_in) {
    cli::cli_warn(
      "Something in {.arg avoid} is surrounded by the objects enclosed, so the outline goes around it.",
      call = call
    )
  }
  cuts <- Filter(Negate(is.null), bays)
  if (length(cuts) == 0) {
    return(p)
  }
  cuts <- clip(Reduce(\(a, b) clip(a, list(b), "union"), cuts[-1], list(cuts[[1]])), kept, "minus")
  left <- clip(list(p), cuts, "minus")
  # the corners that the cuts make are rounded
  r <- 0.45 * min(sep, avoid_sep)
  left <- outline_outer(outline_offset(outline_offset(left, -r, tolerance), r, tolerance))
  if (length(left) != 1) {
    cli::cli_abort(
      c(
        "What is in {.arg avoid} cuts the outline into {length(left)} pieces.",
        i = "Use a smaller {.arg avoid_sep}, or make an outline for each piece."
      ),
      call = call
    )
  }
  left[[1]]
}

#' The shortest way from a hole `g` to the edge of `p` that does not cut into
#' `kept`: the hole moved along it, or `NULL` if there is none
#' @keywords internal
#' @noRd
outline_bay <- function(p, g, kept, clip) {
  far <- 2 * max(diff(range(p$x)), diff(range(p$y)))
  total <- \(ps) sum(vapply(ps, outline_area_signed, numeric(1)))
  best <- NULL
  least <- Inf
  for (th in seq(0, 355, 5) * pi / 180) {
    x <- c(g$x, g$x + far * cos(th))
    y <- c(g$y, g$y + far * sin(th))
    k <- rev(grDevices::chull(x, y))
    bay <- list(x = x[k], y = y[k])
    if (total(clip(kept, list(bay), "intersection")) > 1e-6 * outline_size(g)) {
      next
    }
    taken <- total(clip(list(p), list(bay), "intersection"))
    # (of equal ways, the first)
    if (taken < least * (1 - 1e-6)) {
      best <- bay
      least <- taken
    }
  }
  best
}

#' Fewer points on the curves of an outline, and more on its straight sides
#'
#' Points that are within `tolerance` of a line between others are dropped
#' (the Douglas-Peucker algorithm). Long sides are divided, so that the
#' points are spread along the outline, and their mean, the center of an
#' `ob_polygon`, is near its middle.
#' @keywords internal
#' @noRd
outline_tidy <- function(p, tolerance) {
  n <- length(p$x)
  # start where the outline is furthest from its center, which is kept
  start <- which.max((p$x - mean(p$x))^2 + (p$y - mean(p$y))^2)
  i <- c(start:n, seq_len(start))
  x <- p$x[i]
  y <- p$y[i]
  keep <- logical(n + 1)
  half <- which.max((x - x[1])^2 + (y - y[1])^2)
  keep[c(1, half, n + 1)] <- TRUE
  todo <- list(c(1, half), c(half, n + 1))
  while (length(todo) > 0) {
    a <- todo[[1]][1]
    b <- todo[[1]][2]
    todo <- todo[-1]
    if (b - a < 2) {
      next
    }
    k <- (a + 1):(b - 1)
    dx <- x[b] - x[a]
    dy <- y[b] - y[a]
    off <- abs(dx * (y[k] - y[a]) - dy * (x[k] - x[a])) / max(sqrt(dx^2 + dy^2), 1e-300)
    if (max(off) > tolerance) {
      m <- k[which.max(off)]
      keep[m] <- TRUE
      todo <- c(todo, list(c(a, m), c(m, b)))
    }
  }
  x <- x[keep]
  y <- y[keep]
  side <- sqrt(diff(x)^2 + diff(y)^2)
  parts <- pmax(1, ceiling(side / (sum(side) / 90)))
  at <- \(v) unlist(lapply(seq_along(parts), \(j) {
    v[j] + (v[j + 1] - v[j]) * (seq_len(parts[j]) - 1) / parts[j]
  }))
  list(x = at(x), y = at(y))
}
