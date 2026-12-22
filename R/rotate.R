# Rotate ----

#' Rotate an object in 2 dimensions
#'
#' Turns an object about `origin`. Its label moves with it. A label rotated
#' on its own (an [`ob_label`]) moves its center and keeps its angle, so its
#' text reads as before.
#'
#' # Methods
#' `rotate()` is an S7 generic with methods available for the following classes:
#'
#' `r generic_classes("rotate")`
#'
#' @param x an object of one of the classes under Methods
#' @param theta angle
#' @param origin length 2 vector  or point about which rotation occurs
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @export
#' @returns shape object
#' @examples
#' r <- ob_rectangle(x = 2, width = 2, height = 1)
#' ggdiagram() +
#'   r +
#'   rotate(r, degree(45), fill = "steelblue") +
#'   rotate(r, degree(90), origin = r@center, fill = "firebrick")
rotate <- S7::new_generic(
  name = "rotate",
  dispatch_args = c("x", "theta"),
  fun = function(x, theta, ..., origin = ob_point(0, 0)) {
    S7::S7_dispatch()
  }
)

## Rotate Line ----
S7::method(rotate, list(ob_line, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  # https://math.stackexchange.com/a/2278909
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }

  A <- x@a * cos(theta) + x@b * sin(theta)
  B <- x@b * cos(theta) - x@a * sin(theta)
  C <- (x@a - A) * origin@x + (x@b - B) * origin@y + x@c
  ob_line(a = A, b = B, c = C, ...)
}


## Rotate point ----
S7::method(rotate, list(ob_point, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }

  x0 <- x@x - origin@x
  y0 <- x@y - origin@y
  th <- theta@turn
  ox <- origin@x
  oy <- origin@y
  v <- list(x0, y0, th)
  sizes <- lengths(v)
  n <- if (any(sizes != 1L)) sizes[sizes != 1L][1] else 1L
  if (
    sizes_compatible(sizes) &&
      length(ox) %in% c(1L, n) &&
      length(oy) %in% c(1L, n) &&
      all(vapply(c(v, list(ox, oy)), \(vv) is.null(attributes(vv)), TRUE))
  ) {
    # Same as the tibble below, without its overhead
    x0 <- rep_len(x0, n)
    y0 <- rep_len(y0, n)
    th <- rep_len(th, n)
    d <- list(
      xr = x0 * cospi(th * 2) - y0 * sinpi(th * 2) + ox,
      yr = x0 * sinpi(th * 2) + y0 * cospi(th * 2) + oy
    )
  } else {
    d <- tibble::tibble(
      x0 = x@x - origin@x,
      y0 = x@y - origin@y,
      th = theta@turn,
      xr = x0 * cospi(th * 2) - y0 * sinpi(th * 2) + origin@x,
      yr = x0 * sinpi(th * 2) + y0 * cospi(th * 2) + origin@y
    )
  }

  id <- if (length(x@id) == length(d$xr)) x@id else character(0)
  ob_point(x = d$xr, y = d$yr, style = x@style, id = id, ...)
}


## Rotate segment----
S7::method(rotate, list(ob_segment, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  p1r <- rotate(x@p1, theta, origin = origin)
  p2r <- rotate(x@p2, theta, origin = origin)
  style <- ob_style(...)
  x <- set_props(x, p1 = p1r, p2 = p2r)
  x <- move_label(x, \(p) rotate(p, theta, origin = origin))
  # a sloped label turns with the segment
  if (S7::S7_inherits(x@label, ob_label) && isTRUE(all(x@label_sloped))) {
    x@label@angle <- upright_angle(x@label@angle + theta)
  }
  x@style <- style
  x
}


## Rotate brace ----
S7::method(rotate, list(ob_brace, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  x <- brace_move(x, \(p) rotate(p, theta, origin = origin))
  x@style <- ob_style(...)
  x
}


## Rotate function ----
S7::method(rotate, list(ob_function, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  x@origin <- rotate(x@origin, theta, origin = origin)
  x@angle <- x@angle + theta
  x@style <- ob_style(...)
  x
}


## Rotate centerpoint ----
S7::method(rotate, list(centerpoint, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  x@center <- rotate(x@center, theta, origin = origin, ...)
  x <- move_label(x, \(p) rotate(p, theta, origin = origin))

  if (S7::prop_exists(x, "angle")) {
    x@angle <- x@angle + theta
  }
  x <- shade_turn(x, theta@degree)
  # an arc turns about its center as its center turns about `origin`
  if (S7::S7_inherits(x, ob_arc)) {
    x@start <- x@start + theta
    x@end <- x@end + theta
  }

  s <- rlang::list2(...)
  rlang::inject(set_props(x, !!!s))
}

## Rotate label ----
# A label moves with its center but keeps its angle, so its text stays as
# it was set (decided 2026-12-09).
S7::method(rotate, list(ob_label, ob_angle_or_numeric)) <- function(
  x,
  theta,
  origin = ob_point(0, 0),
  ...
) {
  x@center <- rotate(x@center, theta, origin = origin)
  s <- rlang::list2(...)
  rlang::inject(set_props(x, !!!s))
}

## Rotate polygon ----
S7::method(rotate, list(ob_point_list, ob_angle_or_numeric)) <- function(
    x,
    theta,
    origin = ob_point(0, 0),
    ...) {
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  x <- purrr::pmap(list(
    xx = unbind(x),
    th = unbind(theta),
    o = unbind(origin)
  ), \(xx, th, o) {
    xx@p <- map_ob(xx@p, \(pp) {
      rotate(x = pp, theta = th, origin = o)
    })
    xx
  }) |>
    bind()
  x <- move_label(x, \(p) rotate(p, theta, origin = origin))
  x <- shade_turn(x, theta@degree)

  s <- rlang::list2(...)
  rlang::inject(set_props(x, !!!s))
}
