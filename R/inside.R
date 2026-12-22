# inside----
#' is an ob_point inside a shape ?
#'
#' @param x object
#' @param y object
#' @export
#' @returns numeric vector where 1 = inside, 0 = on, -1 = outside
#' @examples
#' e <- ob_ellipse(a = 2, b = 1)
#' p <- ob_point(c(0, 2, 3), c(0, 0, 0))
#' # 1 = inside, 0 = on the edge, -1 = outside
#' inside(p, e)
#' ggdiagram() + e + p
inside <- S7::new_generic("inside", c("x", "y"), fun = function(x, y) {
  S7::S7_dispatch()
})

S7::method(inside, list(ob_point, ob_rectangle)) <- function(x, y) {
  # In plain numbers (it is called many times, e.g., by elbow connectors):
  # the point turned back about the center as rotate() turns it, and the
  # sides of the unturned rectangle, as its corners give them
  cx <- y@center@x
  cy <- y@center@y
  th <- (-1 * y@angle)@turn
  x0 <- x@x - cx
  y0 <- x@y - cy
  rx <- x0 * cospi(th * 2) - y0 * sinpi(th * 2) + cx
  ry <- x0 * sinpi(th * 2) + y0 * cospi(th * 2) + cy
  east <- y@width / 2 + cx
  west <- y@width / -2 + cx
  north <- y@height / 2 + cy
  south <- y@height / -2 + cy
  insideTF <- (rx <= east & rx >= west & ry <= north & ry >= south) * 2 - 1

  insideTF[
    insideTF == 1 &
      (rx == east | rx == west | ry == north | ry == south)
  ] <- 0

  insideTF
}

S7::method(inside, list(ob_point, ob_circle)) <- function(x, y) {
  xc <- x - y@center
  -1 * sign(round(xc@r - y@radius, digits = 10))
}

S7::method(inside, list(ob_point, ob_ellipse)) <- function(x, y) {
  rx <- rotate(x, theta = -1 * y@angle, origin = y@center)
  xc <- rx - y@center
  # abs(): with an odd exponent (e.g., m1 = 15 in ob_observed()), a point
  # left of or below the center would give a negative term
  -1 * sign(abs(xc@x / y@a)^y@m1 + abs(xc@y / y@b)^y@m2 - 1)
}

point_in_polygon <- function(x, y, vertices) {
  if (!is.matrix(vertices) && !is.data.frame(vertices)) {
    cli::cli_abort("{.arg vertices} must be a matrix or data frame.")
  }
  if (!all(c("x", "y") %in% colnames(vertices))) {
    cli::cli_abort("{.arg vertices} must have columns {.var x} and {.var y}.")
  }

  n <- nrow(vertices)
  inside <- FALSE
  # plain numbers, for a matrix, data frame, or tibble
  vx <- as.numeric(vertices[, "x", drop = TRUE])
  vy <- as.numeric(vertices[, "y", drop = TRUE])
  tol <- sqrt(.Machine$double.eps)

  for (i in 1:n) {
    j <- if (i == 1) n else i - 1

    xi <- vx[i]
    yi <- vy[i]
    xj <- vx[j]
    yj <- vy[j]

    # Check if point is on the edge: collinear with it (within a tolerance
    # for rounding) and within its extent
    edge_scale <- max(1, (xj - xi)^2 + (yj - yi)^2)
    cross <- (y - yi) * (xj - xi) - (x - xi) * (yj - yi)
    on_edge <- abs(cross) <= tol * edge_scale &&
      (x >= min(xi, xj) - tol && x <= max(xi, xj) + tol) &&
      (y >= min(yi, yj) - tol && y <= max(yi, yj) + tol)
    if (on_edge) {
      return(0)
    }

    # Ray casting algorithm https://en.wikipedia.org/wiki/Point_in_polygon
    intersect <- ((yi > y) != (yj > y)) &&
      (x < (xj - xi) * (y - yi) / (yj - yi + 1e-12) + xi)
    if (intersect) inside <- !inside
  }

  if (inside) {
    return(1)
  } else {
    return(-1)
  }
}


S7::method(inside, list(ob_point, ob_polygon)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} polygons) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  vertices <- lapply(y@p, \(p) p@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_ngon)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} polygons) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }

  # each shape's vertices once, then plain numbers for the points (it is
  # called many times, e.g., by elbow connectors)
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}

#' point_in_polygon() for each point, paired with its polygon's vertices
#' (recycled when there is 1 point or 1 polygon)
#' @keywords internal
#' @noRd
points_in_polygons <- function(px, py, vertices) {
  n <- max(length(px), length(vertices))
  px <- rep_len(px, n)
  py <- rep_len(py, n)
  vertices <- rep_len(vertices, n)
  vapply(
    seq_len(n),
    \(i) point_in_polygon(px[i], py[i], vertices[[i]]),
    numeric(1)
  )
}


S7::method(inside, list(ob_point, ob_star)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} stars) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_trapezoid)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} trapezoids) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_block_arrow)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} block arrows) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_cylinder)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} cylinders) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  n <- max(x@length, y@length)
  ang <- rep_len(c(y@angle) * 360, n)
  dx <- rep_len(x@x, n) - rep_len(y@center@x, n)
  dy <- rep_len(x@y, n) - rep_len(y@center@y, n)
  # in the cylinder's own frame, upright
  ca <- cospi(ang / 180)
  sa <- sinpi(ang / 180)
  lx <- abs(dx * ca + dy * sa)
  ly <- abs(-dx * sa + dy * ca)
  a <- rep_len(y@width / 2, n)
  ry <- rep_len(y@cap_height / 2, n)
  yc <- rep_len(y@height / 2, n) - ry
  # how far out of the edge, relative to the size of the cylinder
  f <- ifelse(
    ly <= yc,
    (lx - a) / a,
    sqrt((lx / a)^2 + ((ly - yc) / ry)^2) - 1
  )
  -1 * sign(round(f, digits = 9))
}


S7::method(inside, list(ob_point, ob_callout)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} callouts) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_cloud)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} clouds) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  shapes <- if (y@length == 1) list(y) else unbind(y)
  vertices <- lapply(shapes, \(s) s@vertices@tibble)
  points_in_polygons(x@x, x@y, vertices)
}


S7::method(inside, list(ob_point, ob_reuleaux)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} Reuleaux polygons) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }

  tibble::tibble(p = unbind(x), pg = unbind(y)) |>
    purrr::pmap_int(\(p, pg) {
      min(inside(p, pg@arcs@circle))
    })
}
