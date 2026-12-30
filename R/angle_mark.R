# ob_angle_mark ----

#' Mark the angle between two lines
#'
#' Draws an arc across an angle, or a small square in a right angle, as in
#' geometry figures. The angle is given by three points, with the vertex in
#' the middle, or by two segments.
#'
#' With two segments, the vertex is where the segments (or the lines they lie
#' on) cross. Each side of the angle runs from the vertex toward the
#' segment's `p2`, or toward its `p1` if the vertex is at `p2`.
#'
#' All the marks made in one call have the same radius unless `radius` has
#' several values. To mark equal angles, use [mark_ticks()] (e.g.,
#' `mark = mark_ticks(2)`). To shade an angle, use [ob_wedge()].
#'
#' A mark is an [`ob_path`], so it can be moved, turned, and mirrored. The
#' text of its label stays on the side of the label's point where it started,
#' so to turn a figure with labels, turn its points first, and then mark its
#' angles.
#' @param p1 a point ([`ob_point`]) on the first side of the angle, or the
#'   first of two segments ([`ob_segment`])
#' @param vertex the point ([`ob_point`]) where the sides meet, or the second
#'   segment
#' @param p2 a point ([`ob_point`]) on the second side. Not used with
#'   segments.
#' @param radius distance from the vertex to the mark. The corner of a square
#'   is this far from the vertex. The default is a quarter of the length of
#'   the shortest side of any angle in the call.
#' @param label a character, angle, or [`ob_label`] object, placed just
#'   outside the mark, with no box behind it unless it has a `fill`. `TRUE`
#'   writes the size of each angle in degrees, except in squares, which
#'   already say it.
#' @param digits the number of decimal places when `label` is `TRUE`
#' @param reflex if `TRUE`, marks the way around that is more than 180
#'   degrees. The default, `FALSE`, marks the way that is less.
#' @param square if `TRUE` (the default), right angles get a square. If
#'   `FALSE`, they get an arc, as other angles do.
#' @param style an [ob_style] object. Properties in `...` override it.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to
#'   [`ob_path`] (e.g., `color`, `linewidth`, `arrow_head`, or `id`). The mark
#'   runs from the first side to the second.
#' @returns An [`ob_path`] with one path for each angle
#' @export
#' @examples
#' # The angles of a triangle, each between the corners before and after it
#' p <- ob_point(c(0, 6, 0), c(0, 0, 3.6))
#' ggdiagram(font_size = 14) +
#'   ob_polygon(p, fill = NA) +
#'   ob_angle_mark(p[c(3, 1, 2)], p, p[c(2, 3, 1)], label = TRUE)
#'
#' # The angle between two segments
#' s1 <- ob_segment(ob_point(0, 0), ob_point(5, 0))
#' s2 <- ob_segment(ob_point(0, 0), ob_point(4, 3))
#' ggdiagram(font_size = 14) +
#'   s1 +
#'   s2 +
#'   ob_angle_mark(s1, s2, label = "\u03b8")
ob_angle_mark <- function(
  p1,
  vertex,
  p2 = NULL,
  radius = NULL,
  label = character(0),
  digits = 0,
  reflex = FALSE,
  square = TRUE,
  style = S7::class_missing,
  ...
) {
  sides <- angle_mark_sides(p1, vertex, p2)
  n <- nrow(sides)
  if (n == 0) {
    return(ob_path(ob_point(0:1, 0))[0])
  }
  if (any(sides$r1 == 0 | sides$r2 == 0)) {
    cli::cli_abort(
      "The sides of an angle cannot have a length of 0: {.arg p1} and {.arg p2} must be away from {.arg vertex}."
    )
  }
  radius <- radius %||% (min(sides$r1, sides$r2) / 4)
  radius <- angle_mark_recycle(radius, n, "radius")
  reflex <- angle_mark_recycle(reflex, n, "reflex")
  square <- angle_mark_recycle(square, n, "square")

  # the turn from the first side to the second, in degrees, the short way
  turned <- (sides$a2 - sides$a1) %% 360
  turned <- ifelse(turned > 180, turned - 360, turned)
  turned <- ifelse(reflex, turned - ifelse(turned < 0, -360, 360), turned)
  square <- square & abs(abs(turned) - 90) < 1e-6

  paths <- purrr::pmap(
    list(sides$x, sides$y, sides$a1, turned, radius, square),
    \(x, y, start, turned, r, square) {
      if (square) {
        a <- start + turned * c(0, 0.5, 1)
        r <- r * c(sqrt(0.5), 1, sqrt(0.5))
      } else {
        # a point every 2 degrees or less
        a <- start + turned * seq(0, 1, length.out = max(3, ceiling(abs(turned) / 2) + 1))
      }
      ob_point(x + r * cospi(a / 180), y + r * sinpi(a / 180))
    }
  )

  if (isTRUE(label)) {
    label <- ifelse(
      square,
      NA_character_,
      paste0(round(abs(turned), digits), "\u00b0")
    )
  } else if (isFALSE(label)) {
    label <- character(0)
  }
  if (length(label) > 0) {
    outward <- degree(sides$a1 + turned / 2)
    label <- angle_mark_label(label, outward, n)
  }

  ob_path(paths, label = label, label_sloped = FALSE, style = style, ...)
}

#' The sides of angles
#' @param p1,vertex,p2 as in ob_angle_mark()
#' @returns a data frame with a row for each angle: the vertex (`x`, `y`), and
#'   the directions (`a1`, `a2`, in degrees) and lengths (`r1`, `r2`) of the
#'   sides
#' @keywords internal
#' @noRd
angle_mark_sides <- function(p1, vertex, p2, call = rlang::caller_env()) {
  if (S7::S7_inherits(p1, ob_segment) && S7::S7_inherits(vertex, ob_segment)) {
    if (!is.null(p2)) {
      cli::cli_abort("Give two segments or three points, not both.", call = call)
    }
    n <- angle_mark_n(list(p1, vertex), call)
    s1 <- angle_mark_ends(p1, n)
    s2 <- angle_mark_ends(vertex, n)
    d1 <- list(x = s1$xend - s1$x, y = s1$yend - s1$y)
    d2 <- list(x = s2$xend - s2$x, y = s2$yend - s2$y)
    cross <- d1$x * d2$y - d1$y * d2$x
    if (any(abs(cross) <= 1e-9 * sqrt((d1$x^2 + d1$y^2) * (d2$x^2 + d2$y^2)))) {
      cli::cli_abort("Parallel segments do not make an angle.", call = call)
    }
    # how far along each segment the vertex is, from 0 to 1
    t1 <- ((s2$x - s1$x) * d2$y - (s2$y - s1$y) * d2$x) / cross
    t2 <- ((s2$x - s1$x) * d1$y - (s2$y - s1$y) * d1$x) / cross
    v <- list(x = s1$x + t1 * d1$x, y = s1$y + t1 * d1$y)
    toward <- \(s, t) {
      back <- t > 1 - 1e-9
      list(x = ifelse(back, s$x, s$xend), y = ifelse(back, s$y, s$yend))
    }
    e1 <- toward(s1, t1)
    e2 <- toward(s2, t2)
  } else {
    points <- list(p1 = p1, vertex = vertex, p2 = p2)
    if (!all(purrr::map_lgl(points, S7::S7_inherits, class = ob_point))) {
      cli::cli_abort(
        "An angle needs three points ({.arg p1}, {.arg vertex}, and {.arg p2}) or two segments.",
        call = call
      )
    }
    n <- angle_mark_n(points, call)
    xy <- purrr::map(points, \(p) list(x = rep_len(p@x, n), y = rep_len(p@y, n)))
    v <- xy$vertex
    e1 <- xy$p1
    e2 <- xy$p2
  }
  direction <- \(e) atan2(e$y - v$y, e$x - v$x) * 180 / pi
  data.frame(
    x = v$x,
    y = v$y,
    a1 = direction(e1),
    a2 = direction(e2),
    r1 = sqrt((e1$x - v$x)^2 + (e1$y - v$y)^2),
    r2 = sqrt((e2$x - v$x)^2 + (e2$y - v$y)^2)
  )
}

# The ends of segments as numbers, recycled to n
angle_mark_ends <- function(s, n) {
  list(
    x = rep_len(s@p1@x, n),
    y = rep_len(s@p1@y, n),
    xend = rep_len(s@p2@x, n),
    yend = rep_len(s@p2@y, n)
  )
}

# How many angles objects make: each has that many, or 1
angle_mark_n <- function(objects, call) {
  k <- purrr::map_int(objects, \(o) as.integer(o@length))
  if (any(k == 0)) {
    return(0L)
  }
  if (!all(k %in% c(1L, max(k)))) {
    cli::cli_abort(
      "The points or segments of angles must have the same length, or a length of 1, not {k}.",
      call = call
    )
  }
  max(k)
}

# An argument with a value for each angle, or one for all
angle_mark_recycle <- function(x, n, arg, call = rlang::caller_env()) {
  if (!(length(x) %in% c(1L, n))) {
    cli::cli_abort(
      "{.arg {arg}} must have 1 value or {n}, not {length(x)}.",
      call = call
    )
  }
  rep_len(x, n)
}

# A label for each angle, with its text on the outer side of the mark unless
# it is placed by hand. There it does not touch the mark, so it needs no box,
# which could hide part of a side of a narrow angle.
angle_mark_label <- function(label, outward, n) {
  if (!S7::S7_inherits(label, ob_label)) {
    label <- ob_label(
      rep_len(label, n),
      fill = NA,
      polar_just = ob_polar(outward, r = 1.4)
    )
    return(label)
  }
  if (length(label@hjust) == 0 && length(label@vjust) == 0) {
    label@fill[label@fill %in% label_page_fill] <- NA
    if (label@length == 1 && n > 1) {
      label <- label[rep(1, n)]
    }
    label@hjust <- polar2just(outward, 1.4, axis = "h")
    label@vjust <- polar2just(outward, 1.4, axis = "v")
  }
  label
}
