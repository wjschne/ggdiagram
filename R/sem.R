# SEM node presets ----

#' Structural equation model nodes
#'
#' Presets for the nodes of a path diagram: observed variables, latent
#' variables, composites, and error (or disturbance) terms. Each is a shape with other
#' defaults, made with [redefault()], so it takes every argument
#' of its parent and returns an object of the parent's class. Any default
#' can be changed (e.g., `ob_observed(a = 1.5)` for a wider box).
#'
#' * `ob_observed()` is [ob_ellipse()] with `m1 = 15`: a 2-by-2 square
#'   with rounded corners (a superellipse).
#' * `ob_latent()` is [ob_circle()] with
#'   `radius = sqrt(.5 + sqrt(5) / 2) * sqrt(4 / pi)` (about 1.44), so that
#'   its area is the golden ratio (about 1.62) times that of a 2-by-2
#'   square, about 1.6 times the area of the default observed node.
#' * `ob_composite()` is [ob_ngon()] with `n = 6`, flat at the top and bottom,
#'   and with the same area as `ob_latent()`: a hexagon for a variable that is
#'   made from its indicators, instead of causing them.
#' * `ob_error()` is [ob_circle()] with `radius = 0.5`.
#'
#' The presets set only the shapes. Set label styles with [ob_label()] or
#' your own [redefault()] presets.
#' @inheritParams ob_ellipse
#' @inheritParams ob_circle
#' @inheritParams ob_ngon
#' @returns `ob_observed()` returns an [`ob_ellipse`] object,
#'   `ob_latent()` and `ob_error()` return [`ob_circle`] objects, and
#'   `ob_composite()` returns an [`ob_ngon`] object
#' @seealso [ob_variance()], [ob_covariance()], and [connect()] for the paths
#'   between nodes
#' @name sem_nodes
#' @examples
#' f <- ob_latent(label = "*F*")
#' x <- ob_observed(
#'   center = ob_point(c(-2.5, 0, 2.5), -3),
#'   label = paste0("*X*~", 1:3, "~")
#' )
#' e <- ob_error(center = x@south + ob_point(0, -1.2))
#' ggdiagram(font_size = 16) +
#'   f +
#'   x +
#'   e +
#'   connect(f, x, resect = 2) +
#'   connect(e, x, resect = 2) +
#'   ob_variance(f) +
#'   ob_variance(e, where = "south")
#'
#' # a composite is made from its indicators
#' k <- ob_composite(label = "*C*")
#' ggdiagram(font_size = 16) + k + x + connect(x, k, resect = 2)
NULL

#' @rdname sem_nodes
#' @export
ob_observed <- redefault(ob_ellipse, m1 = 15)

#' @rdname sem_nodes
#' @export
ob_latent <- redefault(
  ob_circle,
  radius = sqrt(.5 + sqrt(5) / 2) *  sqrt(4 / pi)
)

#' @rdname sem_nodes
#' @export
ob_error <- redefault(ob_circle, radius = 0.5)
