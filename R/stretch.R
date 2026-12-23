# Stretch, slant, and transform ----

#' Stretch, slant, or transform an object in 2 dimensions
#'
#' `stretch()` scales an object by different amounts in x and y, as TikZ's
#' `xscale` and `yscale` do, and `slant()` shears it, as `xslant` and
#' `yslant` do. `transform_shape()` applies any 2 by 2 matrix, as TikZ's
#' `cm` option does. All of them keep `origin` fixed, and move the object's
#' label with it. A label transformed on its own (an [`ob_label`]) moves its
#' center and keeps its size and angle, as with [rescale()] and [rotate()].
#'
#' With `stretch()`, a point at (x, y) from `origin` goes to
#' (`x_scale * x`, `y_scale * y`). A negative scale also mirrors the object,
#' so `stretch(x, x_scale = -1)` is the same as [reflect()] across the
#' vertical line through `origin`. With `slant()`, it goes to
#' (`x + x_slant * y`, `y + y_slant * x`). With `transform_shape()`, it goes
#' to `matrix %*% c(x, y)`: `stretch(x, a, b)` is
#' `transform_shape(x, diag(c(a, b)))`, and `slant(x, s, t)` is
#' `transform_shape(x, matrix(c(1, t, s, 1), 2))`. To move the object as
#' well, add a point to the result or use [nudge()].
#'
#' A shape keeps its class when the stretched shape is still one of its
#' kind, and otherwise becomes the class that can draw it:
#'
#' - Points, lines, segments, polygons, paths, Bezier curves, and labels
#'   keep their class.
#' - A circle stays a circle when stretched by the same amount in x and y,
#'   and otherwise becomes an [ob_ellipse()].
#' - An ellipse stays an ellipse. A superellipse (`m1` or `m2` not 2) stays
#'   one when its axes stay at right angles (e.g., an upright one
#'   stretched), and otherwise becomes an [ob_polygon()].
#' - A rectangle stays a rectangle when its sides stay at right angles, and
#'   otherwise becomes an [ob_polygon()] of its corners.
#' - A regular polygon, star, or Reuleaux polygon stays one when stretched
#'   by the same amount in x and y, and otherwise becomes an
#'   [ob_polygon()]. An intercept, which is always upright, also needs a
#'   positive `y_scale`.
#' - An arc stays an arc when stretched by the same amount in x and y, and
#'   otherwise becomes an [ob_path()] (or, for a wedge or circular segment,
#'   an [ob_polygon()]).
#' - A function's graph stays an [ob_function()] when its axes stay at right
#'   angles, and otherwise becomes an [ob_path()].
#'
#' When some shapes of an object can keep their class and others cannot, all
#' of them change, so the result is one object. Rounded corners
#' (`vertex_radius`) are not stretched, except that a rectangle with its own
#' radius at each corner is slanted as it is drawn.
#'
#' The lines of a pattern ([pattern_lines()]) are turned as lines of the
#' shape would be, and a linear shade ([shade_linear()]) keeps its bands
#' parallel to the same parts of the shape. Shadows ([shadow_drop()]) are
#' not changed, since the light that casts them does not move.
#' @param x object
#' @param x_scale,y_scale how much to stretch the object in x and in y. Not
#'   0.
#' @param x_slant,y_slant how much x changes with y, and y with x
#' @param matrix a 2 by 2 numeric matrix that can be inverted (a nonzero
#'   determinant)
#' @param origin the point that stays fixed (an [`ob_point`] or a length 2
#'   numeric vector)
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties of the
#'   stretched or slanted object (e.g., `color`)
#' @returns An object of the same class as `x`, or of the class that can
#'   draw it (see Details)
#' @seealso [rescale()], [rotate()], [reflect()]
#' @export
#' @examples
#' r <- ob_rectangle(width = 1, height = 1, fill = "steelblue")
#' cc <- ob_circle(ob_point(3, 0), radius = 0.5, fill = "gold")
#' ggdiagram() +
#'   r +
#'   stretch(r, x_scale = 2, origin = ob_point(0, 2), fill = "firebrick") +
#'   cc +
#'   stretch(cc, y_scale = 0.5, origin = ob_point(3, -1.5))
#'
#' # a slanted square is a parallelogram
#' ggdiagram() +
#'   r +
#'   slant(r, x_slant = 0.5, origin = ob_point(-2, 0), fill = "firebrick")
#'
#' # any matrix: here a rotation of 30 degrees and a stretch in x
#' m <- matrix(c(cospi(1 / 6), sinpi(1 / 6), -sinpi(1 / 6), cospi(1 / 6)), 2) %*%
#'   diag(c(2, 1))
#' ggdiagram() +
#'   r +
#'   transform_shape(r, m, origin = ob_point(2, 0), fill = "firebrick")
stretch <- function(
  x,
  x_scale = 1,
  y_scale = 1,
  origin = ob_point(0, 0),
  ...
) {
  for (nm in c("x_scale", "y_scale")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v == 0) {
      cli::cli_abort(
        "{.arg {nm}} must be one nonzero number, not {.obj_type_friendly {v}}."
      )
    }
  }
  # checked before dispatch, so that an error names stretch()
  o <- affine_origin(origin)
  A <- matrix(c(x_scale, 0, 0, y_scale), 2, 2)
  affine(x, A, o, ...)
}

#' @rdname stretch
#' @export
slant <- function(
  x,
  x_slant = 0,
  y_slant = 0,
  origin = ob_point(0, 0),
  ...
) {
  for (nm in c("x_slant", "y_slant")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) != 1 || is.na(v)) {
      cli::cli_abort(
        "{.arg {nm}} must be one number, not {.obj_type_friendly {v}}."
      )
    }
  }
  A <- matrix(c(1, y_slant, x_slant, 1), 2, 2)
  if (abs(det(A)) < sqrt(.Machine$double.eps)) {
    cli::cli_abort(
      "{.arg x_slant} times {.arg y_slant} must not be 1, which would flatten the object onto a line."
    )
  }
  o <- affine_origin(origin)
  affine(x, A, o, ...)
}

#' @rdname stretch
#' @export
transform_shape <- function(x, matrix, origin = ob_point(0, 0), ...) {
  if (
    !is.matrix(matrix) ||
      !is.numeric(matrix) ||
      !identical(dim(matrix), c(2L, 2L)) ||
      anyNA(matrix) ||
      !all(is.finite(matrix))
  ) {
    cli::cli_abort(
      "{.arg matrix} must be a 2 by 2 numeric matrix, not {.obj_type_friendly {matrix}}."
    )
  }
  if (abs(det(matrix)) < sqrt(.Machine$double.eps) * max(1, abs(matrix))^2) {
    cli::cli_abort(
      "{.arg matrix} must have a nonzero determinant; this one would flatten the object onto a line or a point."
    )
  }
  o <- affine_origin(origin)
  A <- matrix(as.double(matrix), 2, 2)
  affine(x, A, o, ...)
}

#' The origin of stretch() and slant(), checked
#' @keywords internal
#' @noRd
affine_origin <- function(origin, call = rlang::caller_env()) {
  if (is.numeric(origin) && length(origin) == 2) {
    origin <- ob_point(origin[1], origin[2])
  }
  if (!S7::S7_inherits(origin, ob_point) || origin@length != 1) {
    cli::cli_abort(
      "{.arg origin} must be one {.cls ob_point} or a length 2 numeric vector.",
      call = call
    )
  }
  c(origin@x, origin@y)
}

#' Apply a linear map `A` about the point `o` (a length 2 vector)
#' @keywords internal
#' @noRd
affine <- S7::new_generic(
  name = "affine",
  dispatch_args = "x",
  fun = function(x, A, o, ...) {
    S7::S7_dispatch()
  }
)

# Helpers ----

#' Mapped coordinates
#' @keywords internal
#' @noRd
affine_xy <- function(x, y, A, o) {
  u <- x - o[1]
  v <- y - o[2]
  list(x = A[1, 1] * u + A[1, 2] * v + o[1], y = A[2, 1] * u + A[2, 2] * v + o[2])
}

#' A mapped point
#' @keywords internal
#' @noRd
affine_point <- function(p, A, o) {
  xy <- affine_xy(p@x, p@y, A, o)
  ob_point(x = xy$x, y = xy$y, style = p@style, id = p@id)
}

#' An angle in degrees, from an `ob_angle` or a number of degrees
#' @keywords internal
#' @noRd
affine_degree <- function(theta) {
  if (S7::S7_inherits(theta, ob_angle)) theta@degree else theta
}

#' The direction (in degrees) that a direction `theta` (degrees) goes to
#' @keywords internal
#' @noRd
affine_direction <- function(theta, A) {
  theta <- affine_degree(theta)
  dx <- cospi(theta / 180)
  dy <- sinpi(theta / 180)
  atan2(A[2, 1] * dx + A[2, 2] * dy, A[1, 1] * dx + A[1, 2] * dy) * 180 / pi
}

#' Does `A` keep shapes the same but for their size (a rotation or
#' reflection and one scale)?
#' @keywords internal
#' @noRd
affine_similar <- function(A) {
  k <- crossprod(A)
  tol <- sqrt(.Machine$double.eps) * max(1, abs(k))
  abs(k[1, 2]) < tol && abs(k[1, 1] - k[2, 2]) < tol
}

#' How much `A` scales lengths, when it is similar
#' @keywords internal
#' @noRd
affine_scale <- function(A) {
  sqrt(abs(det(A)))
}

#' The images of the axes of a shape turned by `angle` (degrees): the
#' columns of `A R(angle)`, their lengths, whether they stay at right
#' angles, and the direction of the first
#' @keywords internal
#' @noRd
affine_axes <- function(A, angle) {
  angle <- affine_degree(angle)
  ca <- cospi(angle / 180)
  sa <- sinpi(angle / 180)
  b1 <- c(A[1, 1] * ca + A[1, 2] * sa, A[2, 1] * ca + A[2, 2] * sa)
  b2 <- c(-A[1, 1] * sa + A[1, 2] * ca, -A[2, 1] * sa + A[2, 2] * ca)
  l1 <- sqrt(sum(b1^2))
  l2 <- sqrt(sum(b2^2))
  list(
    l1 = l1,
    l2 = l2,
    square = abs(sum(b1 * b2)) < sqrt(.Machine$double.eps) * max(1, l1 * l2),
    angle = atan2(b1[2], b1[1]) * 180 / pi
  )
}

#' The sweep of an arc, its start and end mapped by a similar `A`
#'
#' A map that mirrors (`det(A) < 0`) runs the arc the other way around,
#' from the image of its start to the image of its end.
#' @keywords internal
#' @noRd
affine_arc_ends <- function(start, end, A) {
  s <- affine_direction(start, A)
  sweep <- affine_degree(end) - affine_degree(start)
  list(start = degree(s), end = degree(s + sign(det(A)) * sweep))
}

#' Shades and patterns of an object, mapped by `A`
#'
#' The lines of a pattern go where lines of the shape would go. A linear
#' shade runs across bands that stay parallel to the same parts of the
#' shape, so its direction is mapped by the inverse transpose of `A`. The
#' center of a radial shade, in the shape's bounding box, is moved as the
#' shape is, which is exact for stretches and rotations.
#' @keywords internal
#' @noRd
shade_affine <- function(x, A) {
  At <- t(solve(A))
  rn <- sqrt(rowSums(A^2))
  for (prop in c("shade", "pattern")) {
    if (!S7::prop_exists(x, prop)) {
      next
    }
    v <- S7::prop(x, prop)
    if (length(v) == 0) {
      next
    }
    v <- lapply(v, \(s) {
      if (S7::S7_inherits(s, class_shade)) {
        w <- s@center - 0.5
        w <- c(sum(A[1, ] * w), sum(A[2, ] * w)) / rn
        S7::set_props(
          s,
          angle = affine_direction(s@angle, At) %% 360,
          center = 0.5 + w
        )
      } else if (S7::S7_inherits(s, class_pattern)) {
        S7::set_props(s, angle = affine_direction(s@angle, A) %% 360)
      } else {
        s
      }
    })
    S7::prop(x, prop) <- v
  }
  x
}

#' Map each shape of an object
#'
#' Shapes that `keep()` says stay in their class are mapped by `same()`;
#' if any cannot, all of them are made into another class by `other()`, so
#' that the result is one object.
#' @keywords internal
#' @noRd
affine_each <- function(x, keep, same, other) {
  xs <- unbind(x)
  if (S7::S7_inherits(xs, has_style) || !is.list(xs)) {
    xs <- list(xs)
  }
  f <- if (all(vapply(xs, keep, logical(1)))) same else other
  out <- lapply(xs, f)
  if (length(out) == 1) out[[1]] else bind(out)
}

#' Give a new shape the mapped label of the shape it came from
#' @keywords internal
#' @noRd
affine_label <- function(new, old, A, o) {
  if (S7::prop_exists(old, "label") && S7::S7_inherits(old@label, ob_label)) {
    lb <- old@label
    lb@center <- affine_point(lb@center, A, o)
    new@label <- lb
  }
  new
}

#' A shape as a polygon through mapped points
#' @keywords internal
#' @noRd
affine_polygon <- function(x, p, A, o, vertex_radius = numeric(0)) {
  out <- ob_polygon(
    affine_point(p, A, o),
    vertex_radius = vertex_radius,
    style = x@style,
    id = x@id
  )
  affine_label(out, x, A, o)
}

#' Points around an outline, from its `point_at()`, without repeating the
#' first
#' @keywords internal
#' @noRd
affine_outline <- function(x, n = 360) {
  th <- degree(seq(0, 360, length.out = n + 1)[-(n + 1)])
  x@point_at(th)
}

#' Finish: map shades and patterns and set the properties in `...`
#' @keywords internal
#' @noRd
affine_finish <- function(x, A, ...) {
  x <- shade_affine(x, A)
  reflect_set(x, ...)
}

# Methods ----

## Point ----
S7::method(affine, ob_point) <- function(x, A, o, ...) {
  reflect_set(affine_point(x, A, o), ...)
}

## Line ----
S7::method(affine, ob_line) <- function(x, A, o, ...) {
  a <- x@a
  b <- x@b
  n2 <- a^2 + b^2
  # the point of the line nearest the origin, and its direction (b, -a)
  p0 <- affine_xy(-x@c * a / n2, -x@c * b / n2, A, o)
  dx <- A[1, 1] * b - A[1, 2] * a
  dy <- A[2, 1] * b - A[2, 2] * a
  x <- S7::set_props(x, a = -dy, b = dx, c = dy * p0$x - dx * p0$y)
  reflect_set(x, ...)
}

## Segment ----
S7::method(affine, ob_segment) <- function(x, A, o, ...) {
  x <- S7::set_props(
    x,
    p1 = affine_point(x@p1, A, o),
    p2 = affine_point(x@p2, A, o)
  )
  x <- move_label(x, \(p) affine_point(p, A, o))
  # a sloped label lies along the segment, upright
  if (S7::S7_inherits(x@label, ob_label) && isTRUE(all(x@label_sloped))) {
    x@label@angle <- upright_angle(degree(affine_direction(x@label@angle, A)))
  }
  reflect_set(x, ...)
}

## Label ----
S7::method(affine, ob_label) <- function(x, A, o, ...) {
  x@center <- affine_point(x@center, A, o)
  reflect_set(x, ...)
}

## Polygon, path, Bezier ----
S7::method(affine, ob_point_list) <- function(x, A, o, ...) {
  x@p <- lapply(x@p, \(pp) affine_point(pp, A, o))
  x <- move_label(x, \(p) affine_point(p, A, o))
  affine_finish(x, A, ...)
}

## Circle ----
S7::method(affine, ob_circle) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    x@center <- affine_point(x@center, A, o)
    x@radius <- x@radius * affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    return(affine_finish(x, A, ...))
  }
  # the image of a circle is an ellipse, whose axes come from the singular
  # value decomposition of A
  s <- svd(A)
  out <- affine_each(
    x,
    keep = \(xx) TRUE,
    same = \(xx) {
      e <- ob_ellipse(
        affine_point(xx@center, A, o),
        a = xx@radius * s$d[1],
        b = xx@radius * s$d[2],
        angle = atan2(s$u[2, 1], s$u[1, 1]) * 180 / pi,
        n = xx@n,
        style = xx@style,
        id = xx@id
      )
      affine_label(e, xx, A, o)
    },
    other = NULL
  )
  affine_finish(out, A, ...)
}

## Ellipse ----
S7::method(affine, ob_ellipse) <- function(x, A, o, ...) {
  out <- affine_each(
    x,
    keep = \(xx) {
      # an ellipse (not a superellipse) is always an ellipse
      m <- c(
        if (length(xx@m1) == 1) xx@m1 else 2,
        if (length(xx@m2) == 1) xx@m2 else 2
      )
      affine_axes(A, xx@angle)$square || all(m == 2)
    },
    same = \(xx) {
      ax <- affine_axes(A, xx@angle)
      if (ax$square) {
        xx@a <- xx@a * ax$l1
        xx@b <- xx@b * ax$l2
        xx@angle <- degree(ax$angle)
      } else {
        # an ellipse: its axes come from the singular values of A R D
        ca <- cospi(affine_degree(xx@angle) / 180)
        sa <- sinpi(affine_degree(xx@angle) / 180)
        M <- A %*% matrix(c(ca, sa, -sa, ca), 2, 2) %*% diag(c(xx@a, xx@b))
        s <- svd(M)
        xx@a <- s$d[1]
        xx@b <- s$d[2]
        xx@angle <- degree(atan2(s$u[2, 1], s$u[1, 1]) * 180 / pi)
      }
      xx@center <- affine_point(xx@center, A, o)
      move_label(xx, \(p) affine_point(p, A, o))
    },
    other = \(xx) affine_polygon(xx, affine_outline(xx), A, o)
  )
  affine_finish(out, A, ...)
}

## Rectangle ----
S7::method(affine, ob_rectangle) <- function(x, A, o, ...) {
  out <- affine_each(
    x,
    keep = \(xx) affine_axes(A, xx@angle)$square,
    same = \(xx) {
      ax <- affine_axes(A, xx@angle)
      xx@center <- affine_point(xx@center, A, o)
      xx@width <- xx@width * ax$l1
      xx@height <- xx@height * ax$l2
      xx@angle <- degree(ax$angle)
      if (det(A) < 0) {
        xx@vertex_radius <- rectangle_flip_radii(xx@vertex_radius)
      }
      move_label(xx, \(p) affine_point(p, A, o))
    },
    other = \(xx) {
      if (has_corner_radii(xx@vertex_radius)) {
        return(affine_polygon(xx, rectangle_corner_outline(xx), A, o))
      }
      th <- affine_degree(xx@angle)
      ca <- cospi(th / 180)
      sa <- sinpi(th / 180)
      u <- c(1, -1, -1, 1) * xx@width / 2
      v <- c(1, 1, -1, -1) * xx@height / 2
      p <- ob_point(
        xx@center@x + u * ca - v * sa,
        xx@center@y + u * sa + v * ca
      )
      affine_polygon(xx, p, A, o, xx@vertex_radius)
    }
  )
  affine_finish(out, A, ...)
}

## Regular polygon, star, Reuleaux polygon ----
affine_radial <- function(x, A, o, ...) {
  intercept <- S7::S7_inherits(x, ob_intercept)
  keep <- affine_similar(A) &&
    (!intercept || (abs(A[1, 2]) < 1e-12 && A[2, 2] > 0))
  if (keep) {
    k <- affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    if (!intercept) {
      # turn the shape so that the image of its first vertex is a vertex
      x@angle <- degree(affine_direction(x@angle, A))
    }
    x@center <- affine_point(x@center, A, o)
    x@radius <- x@radius * k
    if (S7::S7_inherits(x, ob_star)) {
      x@inner_radius <- x@inner_radius * k
    }
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) {
      if (S7::S7_inherits(xx, ob_reuleaux)) {
        affine_polygon(xx, affine_outline(xx), A, o)
      } else {
        affine_polygon(xx, xx@vertices, A, o, xx@vertex_radius)
      }
    }
  )
  affine_finish(out, A, ...)
}
S7::method(affine, ob_ngon) <- affine_radial
S7::method(affine, ob_star) <- affine_radial
S7::method(affine, ob_reuleaux) <- affine_radial

## Trapezoid ----
# A rotation, a reflection, and one scale keep a trapezoid; a reflection
# swaps its left and right sides and turns it half around, so that its
# bottom stays the bottom. Other maps make a polygon.
S7::method(affine, ob_trapezoid) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    k <- affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    x@center <- affine_point(x@center, A, o)
    x@width <- x@width * k
    x@height <- x@height * k
    th <- affine_direction(x@angle, A)
    if (det(A) < 0) {
      x <- trapezoid_mirror(x, th)
    } else {
      x@angle <- degree(th)
    }
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) affine_polygon(xx, xx@vertices, A, o, xx@vertex_radius)
  )
  affine_finish(out, A, ...)
}

## Block arrow ----
# A block arrow is symmetric about its axis, so a rotation, a reflection,
# and one scale keep it, pointing along the image of its axis. Other maps
# make a polygon.
S7::method(affine, ob_block_arrow) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    k <- affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    x@center <- affine_point(x@center, A, o)
    x@width <- x@width * k
    x@height <- x@height * k
    x@head_length <- x@head_length * k
    x@shaft_height <- x@shaft_height * k
    x@angle <- degree(affine_direction(x@angle, A))
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) affine_polygon(xx, xx@vertices, A, o, xx@vertex_radius)
  )
  affine_finish(out, A, ...)
}

## Cylinder ----
# A rotation, a reflection, and one scale keep a cylinder, pointing up the
# image of its own up direction. Other maps make a polygon of its outline
# (without the rim).
S7::method(affine, ob_cylinder) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    k <- affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    x@center <- affine_point(x@center, A, o)
    x@width <- x@width * k
    x@height <- x@height * k
    x@cap_height <- x@cap_height * k
    x <- cylinder_set_up(x, affine_direction(x@angle + degree(90), A))
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) affine_polygon(xx, xx@polygon@p[[1]], A, o)
  )
  affine_finish(out, A, ...)
}

## Callout ----
# A rotation, a reflection, and one scale keep a callout (its body is
# symmetric, and its tip is mapped as a point). Other maps make a polygon.
S7::method(affine, ob_callout) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    k <- affine_scale(A)
    # moves the label and the pointer's tip
    x <- move_label(x, \(p) affine_point(p, A, o))
    x@center <- affine_point(x@center, A, o)
    x@width <- x@width * k
    x@height <- x@height * k
    x@pointer_width <- x@pointer_width * k
    x@angle <- degree(affine_direction(x@angle, A))
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) affine_polygon(xx, xx@vertices, A, o, xx@vertex_radius)
  )
  affine_finish(out, A, ...)
}

## Cloud ----
# A cloud is symmetric about the line through its center at `angle`, so a
# rotation, a reflection, and one scale keep it. Other maps make a polygon.
S7::method(affine, ob_cloud) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    k <- affine_scale(A)
    x <- move_label(x, \(p) affine_point(p, A, o))
    x@center <- affine_point(x@center, A, o)
    x@width <- x@width * k
    x@height <- x@height * k
    x@angle <- degree(affine_direction(x@angle, A))
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) affine_polygon(xx, xx@vertices, A, o)
  )
  affine_finish(out, A, ...)
}

## Arc ----
S7::method(affine, ob_arc) <- function(x, A, o, ...) {
  if (affine_similar(A)) {
    ends <- affine_arc_ends(x@start, x@end, A)
    x <- S7::set_props(
      x,
      center = affine_point(x@center, A, o),
      radius = x@radius * affine_scale(A),
      start = ends$start,
      end = ends$end
    )
    x <- move_label(x, \(p) affine_point(p, A, o))
    return(affine_finish(x, A, ...))
  }
  out <- affine_each(
    x,
    keep = \(xx) FALSE,
    same = NULL,
    other = \(xx) {
      n <- if (length(xx@n) == 1) xx@n else 360
      th <- seq(
        affine_degree(xx@start),
        affine_degree(xx@start) + c(xx@end@degree - xx@start@degree),
        length.out = n
      )
      p <- ob_point(
        xx@center@x + xx@radius * cospi(th / 180),
        xx@center@y + xx@radius * sinpi(th / 180)
      )
      type <- if (length(xx@type) == 1) xx@type else "arc"
      if (type == "arc") {
        out <- ob_path(affine_point(p, A, o), style = xx@style, id = xx@id)
        return(affine_label(out, xx, A, o))
      }
      if (type == "wedge") {
        p <- bind(c(p, xx@center))
      }
      affine_polygon(xx, p, A, o)
    }
  )
  affine_finish(out, A, ...)
}

## Brace ----
S7::method(affine, ob_brace) <- function(x, A, o, ...) {
  # the depth, offset, and radius lie across the brace, so they scale as
  # the direction across it does
  dx <- x@p2@x - x@p1@x
  dy <- x@p2@y - x@p1@y
  len <- sqrt(dx^2 + dy^2)
  nx <- -dy / len
  ny <- dx / len
  k <- sqrt((A[1, 1] * nx + A[1, 2] * ny)^2 + (A[2, 1] * nx + A[2, 2] * ny)^2)
  x <- brace_move(x, \(p) affine_point(p, A, o))
  x@depth <- x@depth * k * sign(det(A))
  x@offset <- x@offset * k
  x@radius <- x@radius * k
  reflect_set(x, ...)
}

## Function ----
S7::method(affine, ob_function) <- function(x, A, o, ...) {
  out <- affine_each(
    x,
    keep = \(xx) affine_axes(A, xx@angle)$square,
    same = \(xx) {
      ax <- affine_axes(A, xx@angle)
      xx@origin <- affine_point(xx@origin, A, o)
      xx@angle <- degree(ax$angle)
      xx@x_scale <- xx@x_scale * ax$l1
      xx@y_scale <- xx@y_scale * ax$l2 * sign(det(A))
      xx
    },
    other = \(xx) {
      path <- xx@path
      path@p <- lapply(path@p, \(pp) affine_point(pp, A, o))
      path
    }
  )
  reflect_set(out, ...)
}

## Shape list ----
S7::method(affine, ob_shape_list) <- function(x, A, o, ...) {
  purrr::map(x, \(xx) affine(xx, A, o, ...)) |>
    ob_shape_list()
}
