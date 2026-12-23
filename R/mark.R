# Marks on lines ----

#' A mark drawn on a line
#'
#' Made by [mark_ticks()] and the other `mark_*()` functions. Built on a list,
#' so that tibbles of lines can be grouped by their marks. `size` and `sep`
#' are in mm.
#' @keywords internal
#' @noRd
class_mark <- S7::new_class(
  name = "class_mark",
  package = "ggdiagram",
  parent = S7::class_list,
  properties = list(
    type = S7::class_character,
    k = S7::class_numeric,
    size = S7::class_numeric,
    sep = S7::class_numeric,
    angle = S7::class_numeric,
    position = S7::class_numeric,
    color = S7::class_character,
    linewidth = S7::class_numeric
  ),
  validator = function(self) {
    if (length(self@type) != 1 || !(self@type %in% c("line", "cross", "chevron", "dot"))) {
      return("@type must be \"line\", \"cross\", \"chevron\", or \"dot\"")
    }
    for (p in c("k", "size", "sep", "angle")) {
      if (length(S7::prop(self, p)) != 1) {
        return(paste0("@", p, " must have 1 value"))
      }
    }
    NULL
  }
)

#' Check the arguments of a mark and make it
#' @keywords internal
#' @noRd
new_mark <- function(
  type,
  k,
  size,
  sep,
  angle,
  position,
  color,
  linewidth,
  size_arg = "size",
  call = rlang::caller_env()
) {
  number <- function(x, arg, min = -Inf, whole = FALSE) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < min ||
      (whole && x != round(x))) {
      kind <- if (whole) "whole number" else "number"
      range <- if (is.finite(min)) paste0(" of at least ", min) else ""
      cli::cli_abort(
        "{.arg {arg}} must be one {kind}{range}, not {.obj_type_friendly {x}}.",
        call = call
      )
    }
    as.double(x)
  }
  if (S7::S7_inherits(angle, ob_angle)) {
    angle <- c(angle) * 360
  }
  if (!is.numeric(position) || length(position) == 0 || anyNA(position) ||
    any(position < 0 | position > 1)) {
    cli::cli_abort(
      "{.arg position} must be one or more numbers from 0 to 1.",
      call = call
    )
  }
  if (S7::S7_inherits(color, class_color)) {
    color <- c(color)
  }
  if (length(color) > 0 &&
    (!is.character(color) || length(color) != 1 || !is_valid_color(color))) {
    cli::cli_abort(
      "{.arg color} must be one color, not {.obj_type_friendly {color}}.",
      call = call
    )
  }
  class_mark(
    type = type,
    k = number(k, "k", min = 1, whole = TRUE),
    size = number(size, size_arg, min = 0),
    sep = number(sep, "sep", min = 0),
    angle = number(angle, "angle"),
    position = as.double(position),
    color = as.character(color),
    linewidth = if (length(linewidth) == 0) {
      numeric(0)
    } else {
      number(linewidth, "linewidth", min = 0)
    }
  )
}

#' Marks on lines
#'
#' Marks drawn across or on a line, as in TikZ's `decorations.markings`
#' library. Give one to the `mark` property of segments, arcs, paths, Bézier
#' curves, and functions, to [connect()], or to [ob_style()].
#'
#' * `mark_ticks()` makes short lines across the line. In geometry figures,
#'   lines with the same number of ticks have the same length.
#' * `mark_slash()` makes slanted ticks (e.g., for a path that is blocked).
#' * `mark_cross()` makes a cross.
#' * `mark_chevron()` makes open arrowheads that point along the line. In
#'   geometry figures, they show which lines are parallel.
#' * `mark_dot()` makes a filled dot.
#'
#' The name of a mark is the same as the mark with its defaults:
#' `mark = "slash"` is `mark = mark_slash()`.
#'
#' A mark belongs to its line, so it stays with the line when the line is
#' moved, turned, mirrored, or joined with others. It is turned to the direction in
#' which the line is drawn, and its size is in mm, so it looks the same
#' however the plot is scaled. `position` is a fraction of the part of the
#' line that is drawn, so a mark at 0.5 is in the middle of a connector that
#' stops at the edge of a label. A function that is drawn in pieces (e.g.,
#' `1 / x`) has the marks on each piece.
#'
#' To give each line in an object its own mark, use a list:
#' `mark = list(mark_ticks(1), mark_ticks(2), NULL)`. `NULL` is no mark.
#' @param k The number of marks at each position
#' @param height The length of each tick, in mm, centered on the line
#' @param size The height of the mark, in mm. For a dot, its diameter.
#' @param sep The space between marks at the same position, in mm along the
#'   line
#' @param angle The angle between a slash and the line, in degrees or made
#'   with [degree()]
#' @param position Where the marks go, as fractions of the length of the
#'   line, from 0 (its start) to 1 (its end)
#' @param color The color of the marks. The default is the line's color.
#' @param linewidth The width of the marks' lines. The default is that of
#'   the line.
#' @returns A mark, to give to the `mark` property of a line
#' @name mark_ticks
#' @examples
#' p <- ob_point(c(0, 2, 4), c(0, 3, 0))
#' ggdiagram() +
#'   ob_segment(p, mark = mark_ticks(2)) +
#'   connect(p[1], p[3], mark = mark_slash(position = c(0.3, 0.7)))
NULL

#' @rdname mark_ticks
#' @export
mark_ticks <- function(
  k = 1,
  height = 3,
  sep = 1.2,
  position = 0.5,
  color = NULL,
  linewidth = NULL
) {
  new_mark("line", k, height, sep, 90, position, color, linewidth, "height")
}

#' @rdname mark_ticks
#' @export
mark_slash <- function(
  k = 1,
  height = 4,
  sep = 1.2,
  angle = 60,
  position = 0.5,
  color = NULL,
  linewidth = NULL
) {
  new_mark("line", k, height, sep, angle, position, color, linewidth, "height")
}

#' @rdname mark_ticks
#' @export
mark_cross <- function(
  size = 2.5,
  position = 0.5,
  color = NULL,
  linewidth = NULL
) {
  new_mark("cross", 1, size, 0, 0, position, color, linewidth)
}

#' @rdname mark_ticks
#' @export
mark_chevron <- function(
  k = 1,
  size = 2.5,
  sep = 1.2,
  position = 0.5,
  color = NULL,
  linewidth = NULL
) {
  new_mark("chevron", k, size, sep, 0, position, color, linewidth)
}

#' @rdname mark_ticks
#' @export
mark_dot <- function(size = 2, position = 0.5, color = NULL) {
  new_mark("dot", 1, size, 0, 0, position, color, NULL)
}

#' Turn the `mark` argument of a style into a list of marks
#'
#' A mark becomes a list of one; a name becomes that mark with its defaults;
#' a list may hold marks, names, and `NULL` (no mark), one per object.
#' @keywords internal
#' @noRd
as_mark_list <- function(mark, call = rlang::caller_env()) {
  # a mark is built on an empty list, so check its class before its length
  if (S7::S7_inherits(mark, class_mark)) {
    return(list(mark))
  }
  if (length(mark) == 0) {
    return(list())
  }
  makers <- list(
    ticks = mark_ticks,
    slash = mark_slash,
    cross = mark_cross,
    chevron = mark_chevron,
    dot = mark_dot
  )
  one <- function(m) {
    if (is.null(m) || S7::S7_inherits(m, class_mark)) {
      return(m)
    }
    if (is.character(m) && length(m) == 1) {
      m <- rlang::arg_match0(m, names(makers), arg_nm = "mark", error_call = call)
      return(makers[[m]]())
    }
    cli::cli_abort(
      "{.arg mark} must be made with a function such as {.fn mark_ticks}, or be one of {.val {names(makers)}}, not {.obj_type_friendly {m}}.",
      call = call
    )
  }
  if (!is.list(mark) && !is.character(mark)) {
    return(list(one(mark)))
  }
  lapply(unname(mark), one)
}

#' A mark whose slant is mirrored as its line is by `reflect()`
#'
#' The slant is measured from the direction of the line, which a mirror
#' reverses the sense of. A point turns the line half way around, and its
#' marks with it.
#' @param m a mirror from `reflect_mirror()`
#' @keywords internal
#' @noRd
mark_reflect <- function(mark, m) {
  if (m$type == "line") {
    mark@angle <- 180 - mark@angle
  }
  mark
}

# Drawing marks ----

#' Have an arrow grob draw a mark on each of its lines
#'
#' The marks are made when the grob is drawn, because only then are the
#' lines' lengths and directions in mm known.
#' @param x the grob ggarrow makes
#' @param mark a `class_mark`, or `NULL`
#' @keywords internal
#' @noRd
mark_lines <- function(x, mark) {
  if (!S7::S7_inherits(mark, class_mark)) {
    return(x)
  }
  if (inherits(x, "arrow_path")) {
    x$ggdiagram_mark <- mark
    class(x) <- unique(c("ggdiagram_marked", class(x)))
  } else if (inherits(x, "gTree")) {
    x$children[] <- lapply(x$children, mark_lines, mark = mark)
  }
  x
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_marked <- function(x) {
  mark <- x$ggdiagram_mark
  # taken before ggarrow draws the lines, whose grob then has only polygons
  mm <- function(u, n) {
    if (length(u) == 0) {
      return(rep(0, n))
    }
    if (grid::is.unit(u)) {
      u <- grid::convertWidth(u, "mm", valueOnly = TRUE)
    }
    rep_len(as.numeric(u), n)
  }
  size <- vctrs::field(x$id_rle, "length")
  n <- length(size)
  last <- cumsum(size)
  px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
  py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
  start <- mm(x$resect$fins, n)
  end <- mm(x$resect$head, n)
  width <- mm(x$shaft_width, sum(size))
  fill <- rep_len(as.character(x$gp$fill), n)
  gradient <- x$ggdiagram_gradient

  marks <- lapply(seq_len(n), \(i) {
    rows <- seq(last[i] - size[i] + 1, last[i])
    at <- mark_places(px[rows], py[rows], mark, start[i], end[i])
    if (is.null(at)) {
      return(NULL)
    }
    color <- if (length(mark@color) > 0) {
      # as see-through as the line
      ggplot2::alpha(mark@color, grDevices::col2rgb(fill[i], alpha = TRUE)[4] / 255)
    } else if (!is.null(gradient)) {
      # the color of the line where the mark is. The colors change along the
      # shaft only, so arrowheads and fins are solid.
      shaft <- shaft_setbacks(x, i, rows[1], last[i])
      gradient_colours_at(
        gradient$colors,
        gradient$stops,
        (at$position * at$total - shaft[["start"]]) /
          max(at$total - sum(shaft), 1e-6),
        gradient$space %||% getOption("ggdiagram.gradient_space", "oklab")
      )
    } else {
      fill[i]
    }
    # `linewidth` 1 is 0.75 mm, as ggarrow and ggplot2 draw it
    w <- if (length(mark@linewidth) > 0) {
      mark@linewidth * ggplot2::.pt * 25.4 / 96
    } else {
      width[rows[1]]
    }
    mark_grob(mark, at, color, w, paste0("mark.", i))
  })
  x <- NextMethod()
  grid::setChildren(
    x,
    do.call(grid::gList, c(unclass(x$children)[x$childrenOrder], purrr::compact(marks)))
  )
}

#' Where the marks of one line go, and the line's direction there
#'
#' @param x,y the points of the line, in mm
#' @param mark a `class_mark`
#' @param start,end how much of the line is not drawn at its ends, in mm.
#'   Positions are fractions of the part that is drawn.
#' @returns `NULL` if there is no line to mark, or a list with the place
#'   (`x`, `y`), direction (`theta`, radians), and `position` of each mark,
#'   and the `total` length of the line
#' @keywords internal
#' @noRd
mark_places <- function(x, y, mark, start = 0, end = 0) {
  if (anyNA(x) || anyNA(y) || line_used_up(x, y, start, end)) {
    return(NULL)
  }
  d <- c(0, cumsum(sqrt(diff(x)^2 + diff(y)^2)))
  keep <- !duplicated(d)
  if (sum(keep) < 2) {
    return(NULL)
  }
  d <- d[keep]
  x <- x[keep]
  y <- y[keep]
  total <- d[length(d)]
  low <- start
  high <- total - end
  if (low >= high) {
    return(NULL)
  }
  # marks at the same position are spread out along the line, and kept on it
  # where there is room
  offset <- (seq_len(mark@k) - (mark@k + 1) / 2) * mark@sep
  center <- low + mark@position * (high - low)
  half <- min(max(offset), (high - low) / 2)
  center <- pmin(pmax(center, low + half), high - half)
  s <- rep(center, each = mark@k) + rep(offset, length(center))
  s <- pmin(pmax(s, low), high)
  at <- function(v, s) stats::approx(d, v, s, rule = 2)$y
  # the direction across a very short piece, so that a mark at a corner is
  # turned halfway between the lines that meet there
  e <- 0.01
  theta <- atan2(at(y, s + e) - at(y, s - e), at(x, s + e) - at(x, s - e))
  list(x = at(x, s), y = at(y, s), theta = theta, position = s / total, total = total)
}

#' Draw marks at places on a line
#' @param at the places, from `mark_places()`
#' @param color one color, or one for each place
#' @param width the width of the marks' lines, in mm
#' @keywords internal
#' @noRd
mark_grob <- function(mark, at, color, width, name) {
  n <- length(at$x)
  color <- rep_len(color, n)
  r <- mark@size / 2
  if (mark@type == "dot") {
    return(grid::circleGrob(
      grid::unit(at$x, "mm"),
      grid::unit(at$y, "mm"),
      grid::unit(r, "mm"),
      gp = grid::gpar(col = NA, fill = color),
      name = name
    ))
  }
  # the points of the strokes of one mark on a line that runs to the right
  slant <- function(degrees) r * c(cospi(degrees / 180), sinpi(degrees / 180))
  strokes <- switch(
    mark@type,
    line = list(rbind(-slant(mark@angle), slant(mark@angle))),
    # `size` is its height, as for a chevron
    cross = list(rbind(c(-r, -r), c(r, r)), rbind(c(-r, r), c(r, -r))),
    chevron = list(rbind(c(-r / 2, r), c(r / 2, 0), c(-r / 2, -r)))
  )
  xy <- do.call(rbind, strokes)
  id <- rep(seq_along(strokes), vapply(strokes, nrow, integer(1)))
  k <- rep(seq_len(n), each = nrow(xy))
  u <- rep(xy[, 1], n)
  v <- rep(xy[, 2], n)
  th <- at$theta[k]
  grid::polylineGrob(
    grid::unit(at$x[k] + u * cos(th) - v * sin(th), "mm"),
    grid::unit(at$y[k] + u * sin(th) + v * cos(th), "mm"),
    id = (k - 1) * length(strokes) + rep(id, n),
    gp = grid::gpar(
      col = rep(color, each = length(strokes)),
      lwd = width / 25.4 * 96,
      lineend = "butt",
      linejoin = "mitre"
    ),
    name = name
  )
}
