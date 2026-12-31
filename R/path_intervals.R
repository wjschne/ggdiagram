# show_intervals() ----
#
# Paths as wide as their confidence intervals. The intervals of standardized
# estimates are in the parameter table when the diagram is made
# (`path_std_intervals()`). `show_intervals()` notes which paths have bands and
# on what scale (`@intervals`, `@interval_settings`), and spreads the ends of
# those that meet (`path_interval_end()`). The bands are drawn along the paths
# as they are when the diagram is added to a plot (`path_draw_intervals()`).

#' Draw paths as wide as their confidence intervals
#'
#' Shows the size and the precision of effects together, in a diagram made by
#' [ob_path_diagram()] from a fitted lavaan model. Each path has a pale band as
#' wide as the end of its 95% confidence interval that is farthest from zero,
#' and over it a dark band as wide as the end nearest zero. The estimate is
#' between the two. An interval that includes zero has no dark band, and one that
#' barely excludes zero has a thread. A path that is known precisely is mostly
#' dark, and one that is not is mostly pale.
#'
#' The intervals are always those of the standardized estimates (from
#' [lavaan::standardizedSolution()]), whatever the labels show, because widths
#' can be compared only on a common scale. Width shows size, not sign, which
#' has a color. The colors can look the same in gray print, so keep the labels,
#' which have the minus signs.
#'
#' Readers need to be told what the widths mean. `@interval_note` has a
#' sentence or two for the figure's note.
#'
#' Paths with bands that end on the same side of a variable are spread along
#' it, and variables that they start from are filled with the color of the page
#' if they have no `fill`. Bands need more room than arrows do: give
#' [ob_path_diagram()] a larger `layer_sep` or `node_sep`, or the bands less
#' `width`. Bands on loadings, which are usually large, can hide the paths that
#' the model is about, so only regressions have them unless `id` says otherwise.
#'
#' The bands follow paths that are moved, restyled, or removed later. In a
#' diagram with several groups, every group has the same scale.
#' @param x a diagram made by [ob_path_diagram()] from a lavaan model fitted to
#'   data, or from a parameter table with columns `std.lower` and `std.upper`,
#'   the ends of the intervals of its standardized estimates (`std.all`)
#' @param id which paths have bands, chosen as in [restyle()] (e.g.,
#'   `paths_to("y")`, or `c("y ~ x", "y ~ m")`): loadings, regressions, and the
#'   arrows of moderators. `FALSE` removes the bands.
#' @param width the width in millimeters of the widest band
#' @param limit the standardized value that `width` stands for, so that figures
#'   can have the same scale. If `NULL`, the interval's end that is farthest from
#'   zero in this diagram.
#' @param color two colors, for positive and for negative estimates. The pale
#'   bands are tints of them.
#' @returns the diagram, with its bands. The numbers are in `@intervals`: a
#'   tibble with a row for each band and columns `id`, `est`, `lower`, and
#'   `upper` (and `group`, with several groups).
#' @seealso [ob_path_diagram()], [show_variance()], [show_effects()]
#' @export
#' @examples
#' set.seed(1)
#' d <- data.frame(a = rnorm(100), b = rnorm(100), c = rnorm(100))
#' d$y <- .5 * d$a - .3 * d$b + .1 * d$c + rnorm(100)
#' fit <- lavaan::sem("y ~ a + b + c", d)
#' dg <- show_intervals(ob_path_diagram(fit, residuals = "none"))
#' ggdiagram(font_size = 14) + dg
#'
#' # for the figure's note
#' dg@interval_note
show_intervals <- function(
  x,
  id = "regressions",
  width = 5,
  limit = NULL,
  color = c("#A41E35", "#2B6C8A")
) {
  if (!S7::S7_inherits(x, ob_path_diagram)) {
    cli::cli_abort(
      "{.arg x} must be a diagram made by {.fn ob_path_diagram}, not {.obj_type_friendly {x}}."
    )
  }
  call <- rlang::current_env()
  id <- if (missing(id)) rlang::quo("regressions") else rlang::enquo(id)
  if (isFALSE(rlang::quo_get_expr(id))) {
    return(path_in_groups(x, \(d) path_set_intervals(d, character(0))))
  }
  positive <- \(v) is.numeric(v) && length(v) == 1 && is.finite(v) && v > 0
  if (!positive(width)) {
    cli::cli_abort("{.arg width} must be a positive number of millimeters, not {.obj_type_friendly {width}}.")
  }
  if (!is.null(limit) && !positive(limit)) {
    cli::cli_abort("{.arg limit} must be {.code NULL} or a positive number, not {.obj_type_friendly {limit}}.")
  }
  if (S7::S7_inherits(color, class_color)) {
    color <- c(color@color)
  }
  if (!is.character(color) || length(color) != 2 || !all(vapply(color, is_one_color, logical(1)))) {
    cli::cli_abort("{.arg color} must be two colors, for positive and negative estimates.")
  }
  if (path_has_slopes(x)) {
    path_abort_slopes("{.arg x} has no confidence intervals of standardized estimates.", call = call)
  }
  each <- if (length(x@groups) > 0) x@groups else list(x)
  if (!any(vapply(each, \(d) !all(is.na(d@data[["std.lower"]])), logical(1)))) {
    cli::cli_abort(c(
      "{.arg x} has no confidence intervals of standardized estimates.",
      i = "They come from a lavaan model fitted to data, with standard errors, or from the columns {.field std.lower} and {.field std.upper} of a parameter table.",
      i = "Model syntax, models fitted with lme4, and diagrams with {.code groups = \"combined\"} have none."
    ))
  }
  x <- path_in_groups(x, call = call, \(d) {
    chosen <- as.character(path_select(d, id, call = call))
    role <- vapply(d@recipes[chosen], \(r) r$role, character(1))
    bad <- chosen[!(role %in% path_band_roles)]
    if (length(bad) > 0) {
      cli::cli_abort(
        c(
          "{.arg id} must choose loadings, regressions, or the arrows of moderators, not {.val {bad}}.",
          i = "Variances, covariances, and the paths of error nodes have no bands."
        ),
        call = call
      )
    }
    path_set_intervals(d, chosen, list(width = width, color = unname(color)))
  })
  # one scale for all the groups
  each <- if (length(x@groups) > 0) x@groups else list(x)
  ends <- unlist(lapply(each, \(d) abs(as.numeric(c(d@intervals$lower, d@intervals$upper)))))
  if (length(ends) == 0) {
    cli::cli_abort(c(
      "{.arg id} chose no paths with confidence intervals.",
      i = "To show those of loadings, use {.code id = \"loadings\"}."
    ))
  }
  limit <- limit %||% max(ends)
  set_limit <- function(d) {
    if (length(d@interval_settings) > 0) {
      d@interval_settings$limit <- limit
    }
    d
  }
  x@groups <- lapply(x@groups, set_limit)
  path_sync_intervals(set_limit(x))
}

#' Bring `@intervals` and `@interval_note` in line with the paths there are
#'
#' A diagram with several groups has the intervals of all of them, and one note.
#' @keywords internal
#' @noRd
path_sync_intervals <- function(x) {
  trim <- function(d) {
    if (length(d@interval_settings) > 0) {
      d@intervals <- d@intervals[d@intervals$id %in% names(d@recipes), ]
      if (nrow(d@intervals) == 0) {
        d@intervals <- data.frame()
        d@interval_settings <- list()
      }
    }
    d
  }
  if (length(x@groups) == 0) {
    x <- trim(x)
    all <- x@intervals
    color <- x@interval_settings$color
  } else {
    x@groups <- lapply(x@groups, trim)
    x@intervals <- all <- purrr::list_rbind(lapply(x@groups, \(d) d@intervals), names_to = "group")
    color <- unlist(lapply(x@groups, \(d) d@interval_settings$color), use.names = FALSE)[1:2]
  }
  note <- if (nrow(all) > 0) path_interval_text(all, color) else character(0)
  x@interval_note <- note
  x@groups <- lapply(x@groups, \(d) {
    d@interval_note <- note
    d
  })
  x
}

# the connectors that can have bands
path_band_roles <- c("loading", "regression", "moderation")

#' The standardized intervals of a fit, as columns of its parameter table
#' @keywords internal
#' @noRd
path_std_intervals <- function(pt, model) {
  if (!inherits(model, "lavaan")) {
    return(pt)
  }
  # (as_partable() has already given lavaan's warnings about its intervals)
  s <- tryCatch(
    as.data.frame(suppressWarnings(lavaan::standardizedSolution(model))),
    error = \(e) NULL
  )
  if (!all(c("ci.lower", "ci.upper") %in% names(s))) {
    return(pt)
  }
  by <- intersect(c("lhs", "op", "rhs", "group", "level"), intersect(names(s), names(pt)))
  key <- \(d) do.call(paste, unname(as.list(d[by])))
  k <- match(key(pt), key(s))
  pt$std.lower <- as.numeric(s$ci.lower)[k]
  pt$std.upper <- as.numeric(s$ci.upper)[k]
  pt
}

#' Note which paths have bands, and draw them again with their ends spread
#' @param ids of the paths; none removes the bands
#' @keywords internal
#' @noRd
path_set_intervals <- function(x, ids, settings = list()) {
  pt <- x@data
  k <- match(ids, paste(pt$lhs, pt$op, pt$rhs))
  get <- \(col) if (is.null(pt[[col]])) rep(NA_real_, length(k)) else as.numeric(pt[[col]])[k]
  d <- tibble::tibble(
    id = ids, est = get("std.all"), lower = get("std.lower"), upper = get("std.upper")
  )
  d <- d[!is.na(d$est) & !is.na(d$lower) & !is.na(d$upper), ]
  before <- if (length(x@interval_settings) > 0) x@intervals$id
  has_bands <- nrow(d) > 0
  x@intervals <- if (has_bands) d else data.frame()
  x@interval_settings <- if (has_bands) settings else list()
  x@interval_note <- character(0)
  again <- intersect(union(before, d$id), names(x@recipes))
  if (length(again) > 0) {
    x <- path_rebuild(x, again)
  }
  x
}

#' What the bands mean, for a figure's note
#' @keywords internal
#' @noRd
path_interval_text <- function(d, color) {
  holds_zero <- d$lower * d$upper <= 0
  shown <- c("Red", "blue")
  if (!identical(unname(color), c("#A41E35", "#2B6C8A"))) {
    shown <- unname(color)
  }
  paste(c(
    "The width of a path shows the 95% confidence interval of its standardized estimate: the pale band is as wide as the end farthest from 0, and the dark band is as wide as the end nearest 0.",
    if (any(holds_zero)) "A path with no dark band has an interval that includes 0.",
    if (any(d$est < 0) && any(d$est >= 0)) {
      paste0(shown[1], " paths are positive, and ", shown[2], " paths are negative.")
    }
  ), collapse = " ")
}

# Where the paths end ----

#' The paths with bands that end at the same variable as `ids` do
#' @keywords internal
#' @noRd
path_sharing_band <- function(x, ids) {
  if (length(x@interval_settings) == 0) {
    return(character(0))
  }
  ends_at <- vapply(
    x@recipes[intersect(x@intervals$id, names(x@recipes))],
    \(r) if (r$role == "moderation") NA_character_ else r$vars[2],
    character(1)
  )
  names(ends_at)[!is.na(ends_at) & ends_at %in% ends_at[names(ends_at) %in% ids]]
}

#' Where a path with a band ends, if others with bands end on the same side
#'
#' They are spread evenly along the side, in the order of the directions they
#' come from. An arc that rises far over others comes in on another side.
#' @returns a point on the outline, or `NULL` to leave the end as it is
#' @keywords internal
#' @noRd
path_interval_end <- function(x, r, reach = NULL) {
  ids <- path_sharing_band(x, r$args$id)
  if (!(r$args$id %in% ids) || length(ids) < 2) {
    return(NULL)
  }
  come_from <- \(q) path_band_arrival(x, q, reach)
  angles <- unlist(lapply(x@recipes[ids], come_from))
  own <- come_from(r)
  if (is.null(own)) {
    return(NULL)
  }
  v <- r$vars[2]
  node <- path_node(x, v)
  # the side: in a diagram that runs left or right, the left or right one,
  # unless the path comes from straight above or below
  level <- x@direction %in% c("left", "right")
  side_of <- \(a) {
    u <- c(cos(a * pi / 180), sin(a * pi / 180))
    along <- if (level) 1 else 2
    if (abs(u[along]) > 0.35) {
      if (level) (if (u[1] > 0) 0 else 180) else if (u[2] > 0) 90 else 270
    } else {
      if (level) (if (u[2] > 0) 90 else 270) else if (u[1] > 0) 0 else 180
    }
  }
  side <- side_of(own)
  angles <- angles[vapply(angles, side_of, numeric(1)) == side]
  n <- length(angles)
  if (n < 2) {
    return(NULL)
  }
  turned <- \(a) ((a - side + 180) %% 360) - 180
  at <- match(r$args$id, names(angles)[order(-turned(angles))])
  t <- c(cos((side - 90) * pi / 180), sin((side - 90) * pi / 180))
  middle <- node@point_at(degree(side))
  extent <- (node@point_at(degree(side + 90)) - node@point_at(degree(side - 90)))@r
  offset <- (at - (n + 1) / 2) / (n - 1) * extent * min(0.8, 0.24 * n)
  node@point_at((middle + ob_point(offset * t[1], offset * t[2]) - node@center)@theta)
}

#' The direction from which a path comes to its end, in degrees; `NULL` for one
#' whose end is not to be moved
#' @keywords internal
#' @noRd
path_band_arrival <- function(x, r, reach = NULL) {
  if (any(c("from", "to") %in% names(r$settings)) || !is.null(path_way_back(x, r))) {
    return(NULL)
  }
  lay <- x@layout
  k <- match(r$vars, lay$id)
  if (anyNA(k)) {
    return(NULL)
  }
  bend <- r$settings$arc_bend %||% path_bend(x, r, reach = reach) %||% 0
  # an arc turns by this much between its chord and its end
  turn <- 2 * atan(bend) * 180 / pi
  if (abs(turn) > 40) {
    return(NULL)
  }
  # in order of where they start, or else they would cross; of two on one line,
  # the arc is on its own side
  atan2(lay$y[k[1]] - lay$y[k[2]], lay$x[k[1]] - lay$x[k[2]]) * 180 / pi + turn / 1000
}

# Drawing the bands ----

#' The length of a connector's arrowhead in millimeters
#' @keywords internal
#' @noRd
path_head_length <- function(o) {
  size <- if (length(o@length_head) > 0) {
    o@length_head
  } else if (length(o@arrowhead_length) > 0) {
    o@arrowhead_length
  } else {
    diagram_option("arrowhead_length")
  }
  if (grid::is.unit(size)) {
    return(margin_points(size) * 25.4 / 72.27)
  }
  width <- if (length(o@linewidth) > 0) o@linewidth[1] else diagram_option("linewidth") %||% 0.5
  as.numeric(size[1]) * width * line_mm
}

# the width in millimeters of a line with a `linewidth` of 1
line_mm <- ggplot2::.pt * 25.4 / 96

#' Take a diagram with bands apart for drawing
#'
#' A band is a copy of its path, with no arrowhead and no label, that stops at
#' the path's arrowhead, and a piece inside the node it starts from, so that a
#' wide band that leaves at a slant has no corner showing. The node, filled,
#' covers that piece. The path itself is drawn over the bands with only its
#' arrowhead and label, because a line would hide a narrow dark band.
#' @param page the color of the page
#' @returns a list: `bands`, a list of objects to draw first, and the `diagram`
#' @keywords internal
#' @noRd
path_draw_intervals <- function(x, page = paper_color()) {
  s <- x@interval_settings
  paths <- part_objects(x@paths)
  names(paths) <- vapply(paths, \(o) o@id, character(1))
  d <- x@intervals
  d <- d[d$id %in% names(paths), ]
  if (length(s) == 0 || nrow(d) == 0) {
    return(list(bands = list(), diagram = x))
  }
  far <- pmax(abs(d$lower), abs(d$upper))
  near <- ifelse(d$lower * d$upper <= 0, 0, pmin(abs(d$lower), abs(d$upper)))
  color <- ifelse(d$est < 0, s$color[2], s$color[1])
  mm <- s$width / s$limit
  reach <- path_reaches(x)
  band <- function(i, value, color) {
    o <- paths[[d$id[i]]]
    gap <- if (length(o@resect_head) > 0) o@resect_head else if (length(o@resect) > 0) o@resect else 0
    if (grid::is.unit(gap)) {
      gap <- margin_points(gap) * 25.4 / 72.27
    }
    o@resect_head <- as.numeric(gap[1]) + 1.05 * path_head_length(o)
    o@resect_fins <- 0
    o@label <- character(0)
    o@arrow_head <- list()
    o@arrow_fins <- list()
    o@gradient <- list()
    o@linetype <- 1
    o@alpha <- numeric(0)
    o@color <- color
    o@linewidth <- value * mm / line_mm
    from <- x@recipes[[d$id[i]]]$vars[1]
    start <- midpoint(o, position = 0)
    onward <- midpoint(o, position = 0.02)
    back <- c(start@x - onward@x, start@y - onward@y)
    back <- back / sqrt(sum(back^2)) * 0.4 * (if (is.na(reach[from])) 1 else reach[[from]])
    inside <- ob_segment(
      ob_point(start@x + back[1], start@y + back[2]),
      # (overlapping, so that no seam shows)
      ob_point(start@x - 0.02 * back[1], start@y - 0.02 * back[2]),
      color = color,
      linewidth = o@linewidth,
      arrow_head = list()
    )
    list(inside, o)
  }
  # the widest first, and every dark band over every pale one
  pale <- unlist(lapply(order(-far), \(i) band(i, far[i], mix_colors(page, color[i], 0.25))))
  dark <- unlist(lapply(which(near > 0), \(i) band(i, near[i], color[i])))
  x@paths <- bind_or_null(unname(lapply(paths, \(o) {
    # (for all of them, as lengths with and without units cannot be combined)
    o@length_head <- grid::unit(path_head_length(o), "mm")
    if (o@id %in% d$id) {
      o@linewidth <- 0
    }
    o
  })))
  starts <- vapply(x@recipes[d$id], \(r) path_arrow_vars(r)[1], character(1))
  for (part in c("observed", "latent", "composites")) {
    nodes <- part_objects(S7::prop(x, part))
    if (length(nodes) > 0) {
      S7::prop(x, part) <- bind_or_null(lapply(nodes, \(o) {
        if (o@id %in% starts && (length(o@fill) == 0 || all(is.na(o@fill)))) {
          o@fill <- page
        }
        o
      }))
    }
  }
  list(bands = Filter(Negate(is.null), list(bind_or_null(pale), bind_or_null(dark))), diagram = x)
}

#' Mark layers as bands, which check_diagram() does not take for arrows
#' @keywords internal
#' @noRd
mark_band <- function(g) {
  if (inherits(g, "Layer")) {
    g$ggdiagram_band <- TRUE
    return(g)
  }
  lapply(g, mark_band)
}
