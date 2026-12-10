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
  rx <- rotate(x, theta = -1 * y@angle, origin = y@center)
  ry <- y
  ry@angle <- degree(0)
  insideTF <- (rx@x <= ry@northeast@x &
    rx@x >= ry@northwest@x &
    rx@y <= ry@northeast@y &
    rx@y >= ry@southeast@y) *
    2 -
    1

  insideTF[
    insideTF == 1 &
      (rx@x == ry@east@x |
        rx@x == ry@west@x |
        rx@y == ry@north@y |
        rx@y == ry@south@y)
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
  tibble::tibble(
    xx = x@x,
    xy = x@y,
    pg = y@p
  ) |>
    dplyr::mutate(vertices = purrr::map(pg, \(x) x@tibble)) |>
    dplyr::select(x = xx, y = xy, vertices) |>
    purrr::pmap_dbl(point_in_polygon)
}


S7::method(inside, list(ob_point, ob_ngon)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} polygons) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }

  tibble::tibble(
    p = unbind(x),
    pg = unbind(y)
  ) |>
    dplyr::mutate(
      x = purrr::map_dbl(p, \(x) x@x),
      y = purrr::map_dbl(p, \(x) x@y),
      vertices = purrr::map(pg, \(x) x@vertices@tibble)
    ) |>
    dplyr::select(x, y, vertices) |>
    purrr::pmap_dbl(point_in_polygon)
}


S7::method(inside, list(ob_point, ob_star)) <- function(x, y) {
  if (!(x@length == 1 || y@length == 1 || x@length == y@length)) {
    cli::cli_abort(
      "{.arg x} ({x@length} points) and {.arg y} ({y@length} stars) must have the same length, or one of them must have length 1.",
      call = rlang::caller_env()
    )
  }
  purrr::map2_dbl(unbind(x), unbind(y), \(p, s) {
    point_in_polygon(p@x, p@y, s@vertices@tibble)
  })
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
