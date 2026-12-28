# Patterns ----

#' Lines or dots that fill a shape
#'
#' Made by [pattern_lines()], [pattern_crosshatch()], and [pattern_dots()].
#' Built on a list, so that tibbles of shapes can be grouped by their
#' patterns. `angle` is in degrees, and `spacing` and `size` in mm.
#' @keywords internal
#' @noRd
class_pattern <- S7::new_class(
  name = "class_pattern",
  package = "ggdiagram",
  parent = S7::class_list,
  properties = list(
    type = S7::class_character,
    angle = S7::class_numeric,
    spacing = S7::class_numeric,
    color = prop_color("color"),
    linewidth = S7::class_numeric,
    size = S7::class_numeric
  ),
  validator = function(self) {
    if (length(self@type) != 1 ||
      !(self@type %in% c("lines", "crosshatch", "dots"))) {
      return("@type must be \"lines\", \"crosshatch\", or \"dots\"")
    }
    for (p in c("angle", "spacing", "linewidth", "size")) {
      if (length(S7::prop(self, p)) != 1) {
        return(paste0("@", p, " must have 1 value"))
      }
    }
    if (length(self@color) != 1) {
      return("@color must have 1 value")
    }
    NULL
  }
)

#' Check an argument of a pattern: one positive number
#' @keywords internal
#' @noRd
pattern_check_number <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0) {
    cli::cli_abort(
      "{.arg {arg}} must be one positive number, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  as.double(x)
}

#' Check the angle and color of a pattern
#' @keywords internal
#' @noRd
pattern_check <- function(angle, color, call = rlang::caller_env()) {
  if (S7::S7_inherits(angle, ob_angle)) {
    angle <- angle@degree
  }
  if (!is.numeric(angle) || length(angle) != 1 || is.na(angle)) {
    cli::cli_abort(
      "{.arg angle} must be one number or {.cls ob_angle}, not {.obj_type_friendly {angle}}.",
      call = call
    )
  }
  if (S7::S7_inherits(color, class_color)) {
    color <- c(color)
  }
  if (!is.character(color) || length(color) != 1 || !is_valid_color(color)) {
    cli::cli_abort(
      "{.arg color} must be one color, not {.obj_type_friendly {color}}.",
      call = call
    )
  }
  list(angle = as.double(angle) %% 360, color = color)
}

#' Fill shapes with lines or dots
#'
#' `pattern_lines()`, `pattern_crosshatch()`, and `pattern_dots()` make
#' patterns of evenly spaced lines, crossed lines, and dots, as in TikZ's
#' `patterns` library. Give them to the `pattern` property of circles,
#' ellipses, rectangles, polygons, regular polygons, stars, Reuleaux
#' polygons, intercepts, wedges ([ob_wedge()]), and circular segments
#' ([ob_circular_segment()]), or to [ob_style()]. The name of a pattern
#' (`"lines"`, `"crosshatch"`, or `"dots"`) given as `pattern` makes that
#' pattern with its defaults.
#'
#' A pattern is drawn over the shape's `fill` (or its `shade`), and under
#' its border. It is cut to the shape's edge, and its lines and dots keep
#' their size and spacing however large the shape is, so patterns suit
#' diagrams printed in black and white. When a shape is turned with
#' [rotate()] or mirrored with [reflect()], its pattern turns with it. The
#' shape's `alpha` applies to the pattern's color.
#'
#' Patterns are cut to the shape with grid clipping paths (R 4.1 or later),
#' so they need a graphics device that can draw them, such as ragg, svg,
#' cairo, or pdf. A device that does not report that it can (e.g., the
#' default `png()` device on Windows) draws the shape without its pattern,
#' with a warning once per session.
#' @param angle The direction of the lines, or of the rows of dots: a
#'   number (degrees) or an [`ob_angle`]. 0 makes horizontal lines, and 90
#'   vertical ones. In `pattern_crosshatch()`, a second set of lines runs
#'   at `angle + 90`.
#' @param spacing The distance between the lines, or between the dots, in mm
#' @param color The color of the lines or dots
#' @param linewidth The width of the lines, in the units of ggplot2's
#'   `linewidth` (about 0.75 mm each)
#' @param size The diameter of the dots, in mm
#' @returns A pattern, to give to the `pattern` property of a shape
#' @export
#' @examples
#' ggdiagram() +
#'   ob_rectangle(width = 2, height = 2, pattern = pattern_lines()) +
#'   ob_circle(
#'     ob_point(2.5, 0),
#'     fill = "lightyellow",
#'     pattern = pattern_crosshatch(spacing = 3, color = "gray40")
#'   ) +
#'   ob_ngon(
#'     ob_point(5, 0),
#'     n = 6,
#'     fill = "white",
#'     pattern = pattern_dots(color = "firebrick")
#'   )
pattern_lines <- function(
  angle = 45,
  spacing = 2,
  color = diagram_option("ink"),
  linewidth = 0.25
) {
  ac <- pattern_check(angle, color)
  class_pattern(
    type = "lines",
    angle = ac$angle,
    spacing = pattern_check_number(spacing, "spacing"),
    color = ac$color,
    linewidth = pattern_check_number(linewidth, "linewidth"),
    size = 0.6
  )
}

#' @rdname pattern_lines
#' @export
pattern_crosshatch <- function(
  angle = 45,
  spacing = 2,
  color = diagram_option("ink"),
  linewidth = 0.25
) {
  # checked here, so that an error names pattern_crosshatch() (CODE-2)
  ac <- pattern_check(angle, color)
  class_pattern(
    type = "crosshatch",
    angle = ac$angle,
    spacing = pattern_check_number(spacing, "spacing"),
    color = ac$color,
    linewidth = pattern_check_number(linewidth, "linewidth"),
    size = 0.6
  )
}

#' @rdname pattern_lines
#' @export
pattern_dots <- function(angle = 45, spacing = 2, size = 0.6, color = diagram_option("ink")) {
  ac <- pattern_check(angle, color)
  class_pattern(
    type = "dots",
    angle = ac$angle,
    spacing = pattern_check_number(spacing, "spacing"),
    color = ac$color,
    linewidth = 0.25,
    size = pattern_check_number(size, "size")
  )
}

#' Turn the `pattern` given to a style into a list of patterns
#'
#' A pattern becomes a list of one; a pattern's name becomes that pattern
#' with its defaults; a list may hold patterns, names, and `NULL` (no
#' pattern), one per object.
#' @keywords internal
#' @noRd
as_pattern_list <- function(pattern, call = rlang::caller_env()) {
  # a pattern is built on an empty list, so check its class before its length
  if (S7::S7_inherits(pattern, class_pattern)) {
    return(list(pattern))
  }
  if (length(pattern) == 0) {
    return(list())
  }
  one <- function(p) {
    if (is.null(p) || S7::S7_inherits(p, class_pattern)) {
      return(p)
    }
    if (is.character(p) && length(p) == 1) {
      p <- rlang::arg_match0(
        p,
        c("lines", "crosshatch", "dots"),
        arg_nm = "pattern",
        error_call = call
      )
      return(switch(
        p,
        lines = pattern_lines(),
        crosshatch = pattern_crosshatch(),
        dots = pattern_dots()
      ))
    }
    cli::cli_abort(
      "{.arg pattern} must be made with {.fn pattern_lines}, {.fn pattern_crosshatch}, or {.fn pattern_dots}, or be one of their names, not {.obj_type_friendly {p}}.",
      call = call
    )
  }
  if (is.character(pattern)) {
    return(lapply(pattern, one))
  }
  if (!is.list(pattern)) {
    return(list(one(pattern)))
  }
  lapply(pattern, one)
}

# Turning patterns with their shapes ----

#' A pattern turned by `theta` degrees
#' @keywords internal
#' @noRd
pattern_rotate <- function(p, theta) {
  S7::set_props(p, angle = (p@angle + theta) %% 360)
}

#' A pattern mirrored as its shape is by `reflect()`
#' @param m a mirror from `reflect_mirror()`
#' @keywords internal
#' @noRd
pattern_reflect <- function(p, m) {
  angle <- if (m$type == "point") {
    p@angle + 180
  } else {
    2 * m$angle@degree - p@angle
  }
  S7::set_props(p, angle = angle %% 360)
}

# Drawing patterns ----

#' The lines or dots of a pattern on one shape, cut to the shape
#' @param p a `class_pattern`
#' @param x,y the shape's points, in mm from the origin of the current
#'   viewport
#' @param alpha the shape's alpha, or `NA` to keep the pattern's color
#' @keywords internal
#' @noRd
pattern_grob <- function(p, x, y, alpha = NA) {
  color <- p@color
  if (length(alpha) == 1 && !is.na(alpha)) {
    color <- ggplot2::alpha(color, alpha)
  }
  vp <- grid::viewport(clip = grid::polygonGrob(x, y, default.units = "mm"))
  if (p@type == "dots") {
    d <- pattern_dot_centers(p, x, y)
    return(grid::circleGrob(
      d$x,
      d$y,
      r = p@size / 2,
      default.units = "mm",
      gp = grid::gpar(fill = color, col = NA),
      vp = vp
    ))
  }
  angles <- p@angle
  if (p@type == "crosshatch") {
    angles <- c(angles, angles + 90)
  }
  s <- do.call(
    rbind,
    lapply(angles, \(a) pattern_line_ends(a, p@spacing, x, y))
  )
  grid::segmentsGrob(
    s$x0,
    s$y0,
    s$x1,
    s$y1,
    default.units = "mm",
    gp = grid::gpar(
      col = color,
      lwd = p@linewidth * ggplot2::.pt,
      lineend = "butt"
    ),
    vp = vp
  )
}

#' Lines across a shape at an angle, one through the middle of its bounding
#' box and the others `spacing` apart, long enough to cross the shape
#' @keywords internal
#' @noRd
pattern_line_ends <- function(angle, spacing, x, y) {
  cx <- mean(range(x))
  cy <- mean(range(y))
  r <- max(sqrt((x - cx)^2 + (y - cy)^2)) + spacing
  k <- spacing * seq(-ceiling(r / spacing), ceiling(r / spacing))
  ux <- cospi(angle / 180)
  uy <- sinpi(angle / 180)
  data.frame(
    x0 = cx - k * uy - r * ux,
    y0 = cy + k * ux - r * uy,
    x1 = cx - k * uy + r * ux,
    y1 = cy + k * ux + r * uy
  )
}

#' Centers of the dots of a pattern on a shape: a square grid `spacing`
#' apart, turned by `angle`, with a dot in the middle of the bounding box
#' @keywords internal
#' @noRd
pattern_dot_centers <- function(p, x, y) {
  cx <- mean(range(x))
  cy <- mean(range(y))
  r <- max(sqrt((x - cx)^2 + (y - cy)^2)) + p@spacing
  k <- p@spacing * seq(-ceiling(r / p@spacing), ceiling(r / p@spacing))
  g <- expand.grid(i = k, j = k)
  ux <- cospi(p@angle / 180)
  uy <- sinpi(p@angle / 180)
  dx <- g$i * ux - g$j * uy
  dy <- g$i * uy + g$j * ux
  keep <- dx >= min(x) - cx - p@size & dx <= max(x) - cx + p@size &
    dy >= min(y) - cy - p@size & dy <= max(y) - cy + p@size
  list(x = cx + dx[keep], y = cy + dy[keep])
}

#' Can the current device cut patterns to a shape?
#' @keywords internal
#' @noRd
pattern_device_ok <- function() {
  isTRUE(grDevices::dev.capabilities("clippingPaths")$clippingPaths)
}

#' Warn once per session that patterns are not drawn
#' @keywords internal
#' @noRd
pattern_device_warn <- function() {
  cli::cli_warn(
    c(
      "This graphics device cannot draw clipping paths, so patterns are not drawn.",
      i = "Use a device that can, such as {.fn ragg::agg_png}, {.fn grDevices::svg}, or {.fn grDevices::pdf}."
    ),
    class = "ggdiagram_pattern_device",
    .frequency = "once",
    .frequency_id = "ggdiagram_pattern_device"
  )
}
