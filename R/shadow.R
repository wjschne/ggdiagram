# Shadows ----

#' A shadow drawn under a shape
#'
#' Made by [shadow_drop()]. Built on a list, so that tibbles of shapes can be
#' grouped by their shadows. `x_offset`, `y_offset`, and `blur` are in mm.
#' @keywords internal
#' @noRd
class_shadow <- S7::new_class(
  name = "class_shadow",
  package = "ggdiagram",
  parent = S7::class_list,
  properties = list(
    x_offset = S7::class_numeric,
    y_offset = S7::class_numeric,
    color = prop_color("color"),
    alpha = S7::class_numeric,
    blur = S7::class_numeric
  ),
  validator = function(self) {
    for (p in c("x_offset", "y_offset", "color", "alpha", "blur")) {
      if (length(S7::prop(self, p)) != 1) {
        return(paste0("@", p, " must have 1 value"))
      }
    }
    NULL
  }
)

#' Check one number of a shadow
#' @keywords internal
#' @noRd
shadow_check_number <- function(
  x,
  arg,
  min = -Inf,
  max = Inf,
  call = rlang::caller_env()
) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < min || x > max) {
    range <- if (is.finite(max)) {
      paste0(" from ", min, " to ", max)
    } else if (is.finite(min)) {
      paste0(" of at least ", min)
    } else {
      ""
    }
    cli::cli_abort(
      "{.arg {arg}} must be one number{range}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  as.double(x)
}

#' Draw a shadow under a shape
#'
#' `shadow_drop()` makes a drop shadow, as in TikZ's `shadows` library: a
#' copy of the shape in a dark, partly transparent color, drawn under the
#' shape and moved down and to the right. Give it to the `shadow` property
#' of circles, ellipses, rectangles, polygons, regular polygons, stars,
#' Reuleaux polygons, intercepts, wedges ([ob_wedge()]), and circular
#' segments ([ob_circular_segment()]), or to [ob_style()]. `shadow = TRUE`
#' makes a drop shadow with the defaults.
#'
#' The offsets and the blur are in mm, so a shadow keeps its size however
#' large its shape is or however the plot is scaled. The light that casts
#' the shadow does not move with the shape, so shadows are not turned by
#' [rotate()] or mirrored by [reflect()]. The shape's `alpha` applies to its
#' shadow as well. Each layer's shadows are drawn under all of the layer's
#' shapes, and over the layers drawn before it.
#'
#' A blurred shadow (`blur > 0`) is drawn as many faint copies of the shape,
#' spread over a circle of radius `blur`, so that its edge fades out. It
#' needs no special graphics device.
#' @param x_offset,y_offset How far the shadow is moved right and up from
#'   the shape, in mm. The defaults move it 1 mm right and 1 mm down.
#' @param color The color of the shadow
#' @param alpha The opacity of the shadow, from 0 (none) to 1 (solid)
#' @param blur How far the edge of the shadow fades out, in mm. 0 makes a
#'   sharp edge.
#' @returns A shadow, to give to the `shadow` property of a shape
#' @export
#' @examples
#' ggdiagram() +
#'   ob_rectangle(
#'     width = 2,
#'     height = 1,
#'     fill = "white",
#'     shadow = shadow_drop()
#'   ) +
#'   ob_circle(
#'     ob_point(2.5, 0),
#'     radius = 0.6,
#'     fill = "lightyellow",
#'     shadow = shadow_drop(x_offset = 1.5, y_offset = -1.5, blur = 1)
#'   )
shadow_drop <- function(
  x_offset = 1,
  y_offset = -1,
  color = "black",
  alpha = 0.3,
  blur = 0
) {
  if (S7::S7_inherits(color, class_color)) {
    color <- c(color)
  }
  if (!is.character(color) || length(color) != 1 || !is_valid_color(color)) {
    cli::cli_abort(
      "{.arg color} must be one color, not {.obj_type_friendly {color}}."
    )
  }
  class_shadow(
    x_offset = shadow_check_number(x_offset, "x_offset"),
    y_offset = shadow_check_number(y_offset, "y_offset"),
    color = color,
    alpha = shadow_check_number(alpha, "alpha", min = 0, max = 1),
    blur = shadow_check_number(blur, "blur", min = 0)
  )
}

#' Turn the `shadow` argument of a style into a list of shadows
#'
#' A shadow becomes a list of one; `TRUE` becomes a drop shadow with the
#' defaults; a list may hold shadows, `TRUE`, `FALSE`, and `NULL` (no
#' shadow), one per object.
#' @keywords internal
#' @noRd
as_shadow_list <- function(shadow, call = rlang::caller_env()) {
  # a shadow is built on an empty list, so check its class before its length
  if (S7::S7_inherits(shadow, class_shadow)) {
    return(list(shadow))
  }
  if (length(shadow) == 0) {
    return(list())
  }
  one <- function(s) {
    if (is.null(s) || S7::S7_inherits(s, class_shadow)) {
      return(s)
    }
    if (is.logical(s) && length(s) == 1 && !is.na(s)) {
      return(if (s) shadow_drop() else NULL)
    }
    cli::cli_abort(
      "{.arg shadow} must be made with {.fn shadow_drop}, or be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {s}}.",
      call = call
    )
  }
  if (is.logical(shadow)) {
    return(lapply(shadow, one))
  }
  if (!is.list(shadow)) {
    return(list(one(shadow)))
  }
  lapply(shadow, one)
}

# Drawing shadows ----

#' Where the copies of a shadow go, in mm from the shape
#'
#' One copy at the offset for a sharp shadow. A blurred shadow is drawn as
#' copies on rings around the offset, out to `blur`, so that the middle of
#' the shadow is covered by all of them and its edge by fewer.
#' @param shadow a `class_shadow`
#' @param rings the number of rings of copies around the middle one
#' @keywords internal
#' @noRd
shadow_offsets <- function(shadow, rings = 3L) {
  dx <- 0
  dy <- 0
  if (shadow@blur > 0) {
    for (k in seq_len(rings)) {
      th <- seq(0, 2 * pi, length.out = 6L * k + 1L)[-1]
      r <- shadow@blur * k / rings
      dx <- c(dx, r * cos(th))
      dy <- c(dy, r * sin(th))
    }
  }
  list(x = shadow@x_offset + dx, y = shadow@y_offset + dy)
}

#' The grobs that draw the shadows of the shapes of a polygon or path grob
#'
#' Copies of the shapes, filled with the shadow's color and without a
#' border. A blurred shadow has many copies, each so faint that where all
#' of them overlap the shadow has its `alpha` (see `shadow_copy_alpha()`).
#' @param shadow a `class_shadow`
#' @param g a polygon or path grob
#' @param px,py the grob's points, in mm
#' @param alpha the alpha of each shape (`NA` for none)
#' @keywords internal
#' @noRd
shadow_grobs <- function(shadow, g, px, py, alpha) {
  offsets <- shadow_offsets(shadow)
  n <- length(offsets$x)
  shape_alpha <- ifelse(is.na(alpha), 1, alpha)
  # one row per copy, one column per shape
  a <- vapply(
    shadow@alpha * shape_alpha,
    \(ai) shadow_copy_alpha(ai, n),
    numeric(n)
  )
  a <- matrix(a, nrow = n)
  lapply(seq_len(n), \(i) {
    s <- g
    s$x <- grid::unit(px + offsets$x[i], "mm")
    s$y <- grid::unit(py + offsets$y[i], "mm")
    s$gp <- grid::gpar(col = NA, fill = ggplot2::alpha(shadow@color, a[i, ]))
    s$name <- paste0(g$name, ".shadow.", i)
    s
  })
}

#' The alpha of each of `n` copies of a shadow that together have `alpha`
#'
#' Devices store alpha in 255 steps, so the faint copies of a blurred shadow
#' would lose much of their opacity to rounding. The copies take the two
#' steps either side of the exact value, the middle copies the higher one,
#' in the numbers that come nearest to `alpha` where all of them overlap.
#' @keywords internal
#' @noRd
shadow_copy_alpha <- function(alpha, n) {
  if (n == 1L || alpha <= 0 || alpha >= 1) {
    return(rep(alpha, n))
  }
  exact <- 1 - (1 - alpha)^(1 / n)
  k <- floor(exact * 255)
  low <- log(1 - k / 255)
  high <- log(1 - (k + 1) / 255)
  # n_low * low + (n - n_low) * high = log(1 - alpha)
  n_low <- round((log(1 - alpha) - n * high) / (low - high))
  n_low <- min(max(n_low, 0), n)
  c(rep((k + 1) / 255, n - n_low), rep(k / 255, n_low))
}
