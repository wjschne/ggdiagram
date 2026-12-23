# Reflect ----

#' Reflect an object in 2 dimensions
#'
#' Mirrors an object across a line, or through a point. Its label moves
#' with it. A label reflected on its own (an [`ob_label`]) moves its center
#' and keeps its angle, so its text reads as before, as with [rotate()].
#'
#' Each shape keeps its class: the center of a circle, ellipse, rectangle,
#' regular polygon, star, or Reuleaux polygon is reflected and its angle
#' mirrored; the start and end of an arc are mirrored, so its arrows stay at
#' the same ends; an intercept ([ob_intercept()]) moves but stays upright,
#' as it always is; a brace points to the other side; a function's graph is
#' turned and flipped (`y_scale` changes sign). Reflection through a point
#' is the same as a rotation of 180 degrees about it.
#'
#' # Methods
#' `reflect()` is an S7 generic with methods available for the following classes:
#'
#' `r generic_classes("reflect")`
#'
#' @param x an object of one of the classes under Methods
#' @param mirror an [`ob_line`] (or an [`ob_segment`], for the line through
#'   it) to reflect across, or an [`ob_point`] to reflect through. The
#'   default is the y-axis (`x = 0`), which mirrors left and right.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties of the
#'   reflected object (e.g., `color`)
#' @export
#' @returns an object of the same class as `x`
#' @seealso [rotate()], [rescale()]
#' @examples
#' p <- ob_polygon(ob_point(c(1, 3, 2), c(0, 0, 2)), fill = "steelblue")
#' m <- ob_line(slope = 1, intercept = -2)
#' ggdiagram() +
#'   m +
#'   p +
#'   reflect(p, m, fill = "firebrick")
#'
#' # an arc and its arrow, mirrored left and right
#' a <- ob_arc(ob_point(2, 0), start = 0, end = 120, arrow_head = arrowhead())
#' ggdiagram() + a + reflect(a, color = "firebrick")
reflect <- S7::new_generic(
  name = "reflect",
  dispatch_args = "x",
  fun = function(x, mirror = ob_line(xintercept = 0), ...) {
    # checked before dispatch, so that an error names reflect() (CODE-2)
    reflect_mirror(mirror, call = rlang::current_env())
    S7::S7_dispatch()
  }
)

#' The mirror of reflect(), checked: a line (`a`, `b`, `c`, and its angle)
#' or a point
#' @keywords internal
#' @noRd
reflect_mirror <- function(mirror, call = rlang::caller_env()) {
  if (S7::S7_inherits(mirror, ob_segment)) {
    if (mirror@length != 1) {
      cli::cli_abort(
        "{.arg mirror} must be one segment, not {mirror@length}.",
        call = call
      )
    }
    if (isTRUE(mirror@distance < sqrt(.Machine$double.eps))) {
      cli::cli_abort(
        "{.arg mirror} must be a segment of nonzero length.",
        call = call
      )
    }
    mirror <- mirror@line
  }
  if (S7::S7_inherits(mirror, ob_line)) {
    if (length(mirror@a) != 1) {
      cli::cli_abort(
        "{.arg mirror} must be one line, not {length(mirror@a)}.",
        call = call
      )
    }
    a <- mirror@a
    b <- mirror@b
    return(list(
      type = "line",
      a = a,
      b = b,
      c = mirror@c,
      # the direction of the line ax + by + c = 0 is (b, -a)
      angle = degree(atan2(-a, b) * 180 / pi)
    ))
  }
  if (S7::S7_inherits(mirror, ob_point)) {
    if (mirror@length != 1) {
      cli::cli_abort(
        "{.arg mirror} must be one point, not {mirror@length}.",
        call = call
      )
    }
    return(list(type = "point", x = mirror@x, y = mirror@y))
  }
  cli::cli_abort(
    "{.arg mirror} must be an {.cls ob_line}, {.cls ob_segment}, or {.cls ob_point}, not {.obj_type_friendly {mirror}}.",
    call = call
  )
}

#' Reflected coordinates
#' @keywords internal
#' @noRd
reflect_xy <- function(x, y, m) {
  if (m$type == "point") {
    return(list(x = 2 * m$x - x, y = 2 * m$y - y))
  }
  k <- 2 * (m$a * x + m$b * y + m$c) / (m$a^2 + m$b^2)
  list(x = x - k * m$a, y = y - k * m$b)
}

#' A reflected direction: mirrored about a line's angle, or turned half way
#' around by a point
#' @keywords internal
#' @noRd
reflect_angle <- function(theta, m) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  if (m$type == "point") {
    return(theta + degree(180))
  }
  m$angle * 2 - theta
}

#' An angle of text, turned half way around if the text would be upside
#' down. Vertical text can be read in either direction, so it is left as it is.
#' @keywords internal
#' @noRd
upright_angle <- function(theta) {
  d <- ((theta@degree + 180) %% 360) - 180
  upside_down <- abs(d) > 90 + 1e-6
  degree(ifelse(upside_down, d - 180 * sign(d), theta@degree))
}

#' Set the style properties given in `...`
#' @keywords internal
#' @noRd
reflect_set <- function(x, ...) {
  s <- rlang::list2(...)
  if (length(s) == 0) {
    return(x)
  }
  rlang::inject(S7::set_props(x, !!!s))
}

## Reflect point ----
S7::method(reflect, ob_point) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  xy <- reflect_xy(x@x, x@y, m)
  ob_point(x = xy$x, y = xy$y, style = x@style, id = x@id, ...)
}

## Reflect line ----
S7::method(reflect, ob_line) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  a <- x@a
  b <- x@b
  # the point of the line nearest the origin, and its normal (a, b)
  n2 <- a^2 + b^2
  p0 <- reflect_xy(-x@c * a / n2, -x@c * b / n2, m)
  if (m$type == "line") {
    k <- 2 * (a * m$a + b * m$b) / (m$a^2 + m$b^2)
    a <- a - k * m$a
    b <- b - k * m$b
  }
  x <- S7::set_props(x, a = a, b = b, c = -(a * p0$x + b * p0$y))
  reflect_set(x, ...)
}

## Reflect segment ----
S7::method(reflect, ob_segment) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  x <- S7::set_props(
    x,
    p1 = reflect(x@p1, m_object(m)),
    p2 = reflect(x@p2, m_object(m))
  )
  x <- move_label(x, \(p) reflect(p, m_object(m)))
  # a sloped label lies along the reflected segment, upright
  if (S7::S7_inherits(x@label, ob_label) && isTRUE(all(x@label_sloped))) {
    x@label@angle <- upright_angle(reflect_angle(x@label@angle, m))
  }
  reflect_set(x, ...)
}

#' The mirror as an object again, for reflecting parts
#' @keywords internal
#' @noRd
m_object <- function(m) {
  if (m$type == "point") {
    ob_point(m$x, m$y)
  } else {
    ob_line(a = m$a, b = m$b, c = m$c)
  }
}

## Reflect centerpoint ----
# circles, ellipses, rectangles, regular polygons, stars, Reuleaux polygons,
# intercepts, and arcs
S7::method(reflect, centerpoint) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  mo <- m_object(m)
  x@center <- reflect(x@center, mo)
  x <- move_label(x, \(p) reflect(p, mo))
  # an intercept is always upright
  if (S7::prop_exists(x, "angle") && length(x@angle) > 0 &&
    !S7::S7_inherits(x, ob_intercept)) {
    x@angle <- reflect_angle(x@angle, m)
  }
  if (S7::S7_inherits(x, ob_rectangle) && m$type == "line") {
    x@vertex_radius <- rectangle_flip_radii(x@vertex_radius)
  }
  x <- shade_mirror(x, m)
  # an arc runs the other way around its center, from the image of its
  # start to the image of its end, so its arrows stay at the same ends
  if (S7::S7_inherits(x, ob_arc)) {
    x <- S7::set_props(
      x,
      start = reflect_angle(x@start, m),
      end = reflect_angle(x@end, m)
    )
  }
  reflect_set(x, ...)
}

## Reflect trapezoid ----
# The mirror image of a trapezoid's bottom runs right to left, so the image
# is turned half around and its left and right angles swap, keeping the
# bottom at the bottom.
S7::method(reflect, ob_trapezoid) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  mo <- m_object(m)
  x@center <- reflect(x@center, mo)
  x <- move_label(x, \(p) reflect(p, mo))
  if (m$type == "point") {
    # a point mirror turns the shape half around without mirroring it
    x@angle <- reflect_angle(x@angle, m)
  } else {
    x <- trapezoid_mirror(x, c(reflect_angle(x@angle, m)) * 360)
  }
  x <- shade_mirror(x, m)
  reflect_set(x, ...)
}

#' Turn a mirrored trapezoid so that its bottom stays the bottom
#' @param th the direction (degrees) of the image of its bottom side
#' @keywords internal
#' @noRd
trapezoid_mirror <- function(x, th) {
  la <- x@left_angle
  S7::set_props(
    x,
    angle = degree(th + 180),
    left_angle = x@right_angle,
    right_angle = la
  )
}

## Reflect cylinder ----
# A cylinder is symmetric about its upright axis but for the rim on its top,
# so its image points up the image of its own up direction.
S7::method(reflect, ob_cylinder) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  mo <- m_object(m)
  x@center <- reflect(x@center, mo)
  x <- move_label(x, \(p) reflect(p, mo))
  up <- reflect_angle(x@angle + degree(90), m)
  x <- cylinder_set_up(x, c(up) * 360)
  x <- shade_mirror(x, m)
  reflect_set(x, ...)
}

## Reflect label ----
# A label moves with its center but keeps its angle, as in rotate().
S7::method(reflect, ob_label) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  x@center <- reflect(x@center, m_object(reflect_mirror(mirror)))
  reflect_set(x, ...)
}

## Reflect polygon, path, Bezier ----
S7::method(reflect, ob_point_list) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  mo <- m_object(m)
  x@p <- lapply(x@p, \(pp) reflect(pp, mo))
  x <- shade_mirror(x, m)
  x <- move_label(x, \(p) reflect(p, mo))
  reflect_set(x, ...)
}

## Reflect brace ----
S7::method(reflect, ob_brace) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  mo <- m_object(m)
  x <- brace_move(x, \(p) reflect(p, mo))
  # mirrored, the brace points to the other side of p1 to p2
  if (m$type == "line") {
    x@depth <- -x@depth
  }
  reflect_set(x, ...)
}

## Reflect function ----
S7::method(reflect, ob_function) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  m <- reflect_mirror(mirror)
  x@origin <- reflect(x@origin, m_object(m))
  x@angle <- reflect_angle(x@angle, m)
  # mirrored, the graph's y-axis points the other way
  if (m$type == "line") {
    x@y_scale <- -x@y_scale
  }
  reflect_set(x, ...)
}

## Reflect shape list ----
S7::method(reflect, ob_shape_list) <- function(
  x,
  mirror = ob_line(xintercept = 0),
  ...
) {
  purrr::map(x, \(xx) reflect(xx, mirror, ...)) |>
    ob_shape_list()
}
