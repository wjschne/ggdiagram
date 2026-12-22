# Rescale ----

#' Rescale an object in 2 dimensions
#'
#' Scales an object's size and its distance from `origin`, which stays
#' fixed. Its label moves with it. A label rescaled on its own (an
#' [`ob_label`]) moves its center and keeps its font size. The `text_width`
#' of a label, which is in plot units, is rescaled.
#'
#' # Methods
#' `rescale()` is an S7 generic with methods available for the following classes:
#'
#' `r generic_classes("rescale")`
#'
#' @param x an object of one of the classes under Methods
#' @param scale numeric value by which the object is rescaled
#' @param origin length 2 vector or point from which scaling occurs
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties of the
#'   rescaled object (e.g., `color`)
#' @export
#' @returns shape object
#' @examples
#' r <- ob_rectangle(width = 2, height = 1, fill = NA, color = "black")
#' # Twice as large, scaled from the origin
#' r2 <- rescale(r, scale = 2, color = "red")
#' ggdiagram() + r + r2
rescale <- S7::new_generic(
  name = "rescale",
  dispatch_args = "x",
  fun = function(x, scale = 1, origin = ob_point(0, 0), ...) {
    out <- S7::S7_dispatch()
    if (S7::prop_exists(out, "label") && S7::S7_inherits(out@label, ob_label)) {
      out@label <- rescale_text_width(out@label, scale)
    }
    transform_set(out, ...)
  }
)

#' A label's `text_width` is in plot units, so it is rescaled with the label
#' or the shape that holds it
#' @keywords internal
#' @noRd
rescale_text_width <- function(x, scale) {
  if (length(x@text_width) > 0) {
    x@text_width <- x@text_width * abs(scale)
  }
  x
}


## Rescale point ----
S7::method(rescale, ob_point) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  (x - origin) * scale + origin
}

ob_radius <- S7::new_union(ob_circle, ob_ngon, ob_reuleaux)

## Rescale circle, ngon, reuleaux ----
S7::method(rescale, ob_radius) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@radius <- x@radius * scale
  x
}

## Rescale star ----
S7::method(rescale, ob_star) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@radius <- x@radius * scale
  x@inner_radius <- x@inner_radius * scale
  x
}

## Rescale trapezoid ----
S7::method(rescale, ob_trapezoid) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x
}

## Rescale block arrow ----
S7::method(rescale, ob_block_arrow) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x@head_length <- x@head_length * scale
  x@shaft_height <- x@shaft_height * scale
  x
}

## Rescale cylinder ----
S7::method(rescale, ob_cylinder) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x@cap_height <- x@cap_height * scale
  x
}

## Rescale callout ----
S7::method(rescale, ob_callout) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  # moves the label and the pointer's tip
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x@pointer_width <- x@pointer_width * scale
  x
}

## Rescale cloud ----
S7::method(rescale, ob_cloud) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x
}

## Rescale ellipse ----
S7::method(rescale, ob_ellipse) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@a <- x@a * scale
  x@b <- x@b * scale
  x
}


## Rescale arc ----
S7::method(rescale, ob_arc) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x@center <- rescale(x@center, scale = scale, origin = origin)
  x@radius <- x@radius * scale
  move_label(x, \(p) rescale(p, scale = scale, origin = origin))
}

## Rescale rectangle ----
S7::method(rescale, ob_rectangle) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x@center <- (x@center - origin) * scale + origin
  x@width <- x@width * scale
  x@height <- x@height * scale
  x
}

## Rescale ob_polygon, ob_path, ob_bezier ----
S7::method(rescale, ob_point_list) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x@p <- purrr::pmap(
    list(pp = x@p, s = scale, o = unbind(origin)),
    \(pp, s, o) {
      rescale(x = pp, scale = s, origin = o)
    }
  )
  move_label(x, \(p) rescale(p, scale = scale, origin = origin))
}

## Rescale ob_segment ----
S7::method(rescale, ob_segment) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x@p1 <- rescale(x@p1, scale = scale, origin = origin)
  x@p2 <- rescale(x@p2, scale = scale, origin = origin)
  x <- move_label(x, \(p) rescale(p, scale = scale, origin = origin))
  x
}

## Rescale ob_brace ----
S7::method(rescale, ob_brace) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x <- brace_move(x, \(p) rescale(p, scale = scale, origin = origin))
  x@depth <- x@depth * scale
  x@offset <- x@offset * scale
  x@radius <- x@radius * scale
  x
}

## Rescale ob_function ----
S7::method(rescale, ob_function) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x@origin <- rescale(x@origin, scale = scale, origin = origin)
  x@x_scale <- x@x_scale * scale
  x@y_scale <- x@y_scale * scale
  x
}

## Rescale ob_label ----
# A label moves with its center but keeps its size (decided 2026-12-09).
S7::method(rescale, ob_label) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  x@center <- rescale(x@center, scale = scale, origin = origin)
  rescale_text_width(x, scale)
}

## Rescale ob_shape_list ----
S7::method(rescale, ob_shape_list) <- function(
  x,
  scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  purrr::map(x, \(xx) rescale(xx, scale = scale, origin = origin, ...)) |>
    ob_shape_list()
}
