# Shades ----

#' A color gradient that fills a shape
#'
#' Made by [shade_linear()] and [shade_radial()]. Built on a list, so that
#' tibbles of shapes can be grouped by their shades. `angle` is in degrees.
#' @keywords internal
#' @noRd
class_shade <- S7::new_class(
  name = "class_shade",
  package = "ggdiagram",
  parent = S7::class_list,
  properties = list(
    type = S7::class_character,
    colors = S7::class_character,
    stops = S7::class_numeric,
    angle = S7::class_numeric,
    center = S7::class_numeric,
    radius = S7::class_numeric
  ),
  validator = function(self) {
    if (!identical(self@type, "linear") && !identical(self@type, "radial")) {
      return("@type must be \"linear\" or \"radial\"")
    }
    if (length(self@colors) < 2) {
      return("@colors must have at least 2 colors")
    }
    if (length(self@stops) != length(self@colors)) {
      return("@stops must have one value per color")
    }
    if (length(self@center) != 2) {
      return("@center must have 2 values")
    }
    if (length(self@angle) != 1 || length(self@radius) != 1) {
      return("@angle and @radius must have 1 value each")
    }
    NULL
  }
)

#' Check the colors and stops of a shade
#' @keywords internal
#' @noRd
shade_check <- function(colors, stops, call = rlang::caller_env()) {
  if (!is.character(colors) || length(colors) < 2) {
    cli::cli_abort(
      "{.arg colors} must be a character vector of 2 or more colors, not {.obj_type_friendly {colors}}.",
      call = call
    )
  }
  bad <- !is_valid_color(colors)
  if (any(bad)) {
    cli::cli_abort(
      "{.arg colors} must be colors. {.val {colors[bad]}} {?is/are} not.",
      call = call
    )
  }
  if (is.null(stops)) {
    return(seq(0, 1, length.out = length(colors)))
  }
  if (!is.numeric(stops) || length(stops) != length(colors) ||
    anyNA(stops) || any(stops < 0 | stops > 1) || is.unsorted(stops)) {
    cli::cli_abort(
      c(
        "{.arg stops} must be increasing numbers between 0 and 1, one per color.",
        i = "{.arg colors} has {length(colors)} value{?s}.",
        i = "{.arg stops} has {length(stops)} value{?s}."
      ),
      call = call
    )
  }
  as.double(stops)
}

#' Is each value a color?
#' @keywords internal
#' @noRd
is_valid_color <- function(x) {
  vapply(
    x,
    \(cl) !is.na(cl) && !inherits(try(grDevices::col2rgb(cl), silent = TRUE), "try-error"),
    logical(1)
  )
}

#' Shade shapes with color gradients
#'
#' `shade_linear()` and `shade_radial()` make color gradients that fill
#' shapes. `shade_ball()` is a radial shade that makes a shape look like a
#' lit ball (as TikZ's `ball color` does): a highlight near the upper left,
#' the shape's color, and a darker edge. Give them to the `shade` property
#' of circles, ellipses, rectangles, polygons, regular polygons, stars,
#' Reuleaux polygons, intercepts, wedges ([ob_wedge()]), and circular
#' segments ([ob_circular_segment()]), or to [ob_style()]. A shade takes the place of the shape's
#' `fill`, and the border is drawn with `color` as before. A character
#' vector of colors given as `shade` is the same as `shade_linear(colors)`.
#'
#' Each shape is shaded on its own. A linear shade runs from the shape's
#' edge on one side to its edge on the other, in the direction of `angle`.
#' A radial shade runs out from `center` until it reaches `radius`. When a
#' shape is turned with [rotate()] or mirrored with [reflect()], its shade
#' turns or is mirrored with it.
#'
#' The colors are blended in the OKLab color space, as in arrow gradients,
#' which avoids the dull middle colors of blending in RGB. Set the
#' `ggdiagram.gradient_space` option to `"oklch"`, `"lab"`, `"lch"`, or
#' `"rgb"` to blend them in another space.
#'
#' Shades are drawn as grid gradient fills (R 4.1 or later), so they need a
#' graphics device that can draw them, such as ragg, svg, cairo, or pdf.
#' A device that does not report that it can (e.g., the default `png()`
#' device on Windows) fills each shape with the middle color of its shade
#' instead, with a warning once per session. The angle of a linear shade
#' is exact when the plot's axes have the same scale, as in [ggdiagram()].
#' @param colors A character vector of 2 or more colors, from the start of
#'   the shade to its end
#' @param angle The direction of a linear shade, from its first color to its
#'   last: a number (degrees) or an [`ob_angle`]. 0 runs left to right, 90
#'   bottom to top.
#' @param stops The positions of the colors, as increasing numbers from 0
#'   (the start of the shade) to 1 (its end). Defaults to evenly spaced.
#' @param center The center of a radial shade, as `c(x, y)` proportions of
#'   the width and height of the shape's bounding box. `c(0.5, 0.5)`, the
#'   default, is the middle of the box, and `c(0, 1)` its upper left corner.
#' @param radius The distance at which a radial shade reaches its last
#'   color, as a proportion of the distance from `center` to the farthest
#'   point of the shape. The default, 1, reaches the last color at that
#'   point.
#' @param color The color of a ball shade
#' @param highlight The color of the ball's highlight
#' @param darken How much darker the ball's edge is than `color`, from 0
#'   (the same) to 1 (black)
#' @returns A shade, to give to the `shade` property of a shape
#' @export
#' @examples
#' ggdiagram() +
#'   ob_rectangle(
#'     width = 3,
#'     height = 2,
#'     shade = shade_linear(c("white", "steelblue4"), angle = 90)
#'   ) +
#'   ob_circle(
#'     ob_point(3.5, 0),
#'     shade = shade_radial(c("white", "firebrick4"), center = c(0.35, 0.65))
#'   ) +
#'   ob_circle(ob_point(6, 0), shade = shade_ball("orchid"))
shade_linear <- function(colors, angle = 0, stops = NULL) {
  stops <- shade_check(colors, stops)
  if (S7::S7_inherits(angle, ob_angle)) {
    angle <- angle@degree
  }
  if (!is.numeric(angle) || length(angle) != 1 || is.na(angle)) {
    cli::cli_abort(
      "{.arg angle} must be one number or {.cls ob_angle}, not {.obj_type_friendly {angle}}."
    )
  }
  class_shade(
    type = "linear",
    colors = colors,
    stops = stops,
    angle = as.double(angle) %% 360,
    center = c(0.5, 0.5),
    radius = 1
  )
}

#' @rdname shade_linear
#' @export
shade_radial <- function(colors, center = c(0.5, 0.5), radius = 1, stops = NULL) {
  stops <- shade_check(colors, stops)
  if (!is.numeric(center) || length(center) != 2 || anyNA(center)) {
    cli::cli_abort(
      "{.arg center} must be 2 numbers, {.code c(x, y)}, not {.obj_type_friendly {center}}."
    )
  }
  if (!is.numeric(radius) || length(radius) != 1 || is.na(radius) || radius <= 0) {
    cli::cli_abort("{.arg radius} must be one positive number.")
  }
  class_shade(
    type = "radial",
    colors = colors,
    stops = stops,
    angle = 0,
    center = as.double(center),
    radius = as.double(radius)
  )
}

#' @rdname shade_linear
#' @export
shade_ball <- function(
  color,
  highlight = "white",
  center = c(0.35, 0.65),
  radius = 1,
  darken = 0.5
) {
  if (S7::S7_inherits(color, class_color)) {
    color <- c(color)
  }
  if (!is.character(color) || length(color) != 1 || !is_valid_color(color)) {
    cli::cli_abort("{.arg color} must be one color, not {.obj_type_friendly {color}}.")
  }
  if (!is.numeric(darken) || length(darken) != 1 || is.na(darken) ||
    darken < 0 || darken > 1) {
    cli::cli_abort("{.arg darken} must be one number between 0 and 1.")
  }
  # checked here too, so that an error names shade_ball() (CODE-2)
  if (S7::S7_inherits(highlight, class_color)) {
    highlight <- c(highlight)
  }
  if (!is.character(highlight) || length(highlight) != 1 || !is_valid_color(highlight)) {
    cli::cli_abort("{.arg highlight} must be one color, not {.obj_type_friendly {highlight}}.")
  }
  if (!is.numeric(center) || length(center) != 2 || anyNA(center)) {
    cli::cli_abort(
      "{.arg center} must be 2 numbers, {.code c(x, y)}, not {.obj_type_friendly {center}}."
    )
  }
  if (!is.numeric(radius) || length(radius) != 1 || is.na(radius) || radius <= 0) {
    cli::cli_abort("{.arg radius} must be one positive number.")
  }
  edge <- gradient_colours_at(c(color, "black"), c(0, 1), darken, "oklab")
  shade_radial(
    c(highlight, color, edge),
    center = center,
    radius = radius,
    stops = c(0, 0.5, 1)
  )
}

#' Turn the `shade` given to a style into a list of shades
#'
#' A shade becomes a list of one; a character vector of colors becomes a
#' linear shade; a list may hold shades, color vectors, and `NULL` (no
#' shade), one per object.
#' @keywords internal
#' @noRd
as_shade_list <- function(shade, call = rlang::caller_env()) {
  # a shade is built on an empty list, so check its class before its length
  if (S7::S7_inherits(shade, class_shade)) {
    return(list(shade))
  }
  if (length(shade) == 0) {
    return(list())
  }
  if (is.character(shade)) {
    return(list(shade_linear(shade)))
  }
  if (!is.list(shade)) {
    cli::cli_abort(
      "{.arg shade} must be made with {.fn shade_linear} or {.fn shade_radial}, not {.obj_type_friendly {shade}}.",
      call = call
    )
  }
  lapply(shade, \(s) {
    if (is.null(s) || S7::S7_inherits(s, class_shade)) {
      s
    } else if (is.character(s)) {
      shade_linear(s)
    } else {
      cli::cli_abort(
        "Each {.arg shade} must be made with {.fn shade_linear} or {.fn shade_radial}, not {.obj_type_friendly {s}}.",
        call = call
      )
    }
  })
}

# Turning shades and patterns with their shapes ----

#' Turn the shades and patterns of an object by `theta` degrees, one angle
#' per object
#' @keywords internal
#' @noRd
shade_turn <- function(x, theta) {
  for (prop in c("shade", "pattern")) {
    if (!S7::prop_exists(x, prop) || length(S7::prop(x, prop)) == 0) {
      next
    }
    v <- S7::prop(x, prop)
    n <- max(length(v), length(theta))
    S7::prop(x, prop) <- Map(
      \(s, th) {
        if (S7::S7_inherits(s, class_shade)) {
          shade_rotate(s, th)
        } else if (S7::S7_inherits(s, class_pattern)) {
          pattern_rotate(s, th)
        } else {
          s
        }
      },
      rep_len(v, n),
      rep_len(theta, n)
    )
  }
  x
}

#' Mirror the shades, patterns, and marks of an object as `reflect()` does
#' @param m a mirror from `reflect_mirror()`
#' @keywords internal
#' @noRd
shade_mirror <- function(x, m) {
  for (prop in c("shade", "pattern", "mark")) {
    if (!S7::prop_exists(x, prop) || length(S7::prop(x, prop)) == 0) {
      next
    }
    S7::prop(x, prop) <- lapply(S7::prop(x, prop), \(s) {
      if (S7::S7_inherits(s, class_shade)) {
        shade_reflect(s, m)
      } else if (S7::S7_inherits(s, class_pattern)) {
        pattern_reflect(s, m)
      } else if (S7::S7_inherits(s, class_mark)) {
        mark_reflect(s, m)
      } else {
        s
      }
    })
  }
  x
}

#' A shade turned by `theta` degrees about the shape's center
#'
#' The center of a radial shade is turned about the middle of the bounding
#' box, which is exact when the box is square (e.g., a circle).
#' @keywords internal
#' @noRd
shade_rotate <- function(s, theta) {
  v <- s@center - 0.5
  ct <- cospi(theta / 180)
  st <- sinpi(theta / 180)
  S7::set_props(
    s,
    angle = (s@angle + theta) %% 360,
    center = 0.5 + c(ct * v[1] - st * v[2], st * v[1] + ct * v[2])
  )
}

#' A shade mirrored as its shape is by `reflect()`
#' @param m a mirror from `reflect_mirror()`
#' @keywords internal
#' @noRd
shade_reflect <- function(s, m) {
  v <- s@center - 0.5
  if (m$type == "point") {
    return(S7::set_props(
      s,
      angle = (s@angle + 180) %% 360,
      center = 0.5 - v
    ))
  }
  phi <- m$angle@degree
  c2 <- cospi(2 * phi / 180)
  s2 <- sinpi(2 * phi / 180)
  S7::set_props(
    s,
    angle = (2 * phi - s@angle) %% 360,
    center = 0.5 + c(c2 * v[1] + s2 * v[2], s2 * v[1] - c2 * v[2])
  )
}

# Drawing shades, patterns, and shadows ----

#' A geom function that takes a `shade`, a `pattern`, and a `shadow`
#'
#' The layer is drawn by its own geom, whose grobs are then marked to be
#' filled with the shade (one gradient per shape), covered with the
#' pattern, and drawn over the shadow when they are drawn.
#' @param geom a geom function, such as `ggforce::geom_circle`
#' @keywords internal
#' @noRd
shade_geom <- function(geom) {
  force(geom)
  function(..., shade = NULL, pattern = NULL, shadow = NULL) {
    shade_layer(geom(...), shade, pattern, shadow)
  }
}

#' Give a layer a shade, a pattern, a shadow, or any of them together
#' @keywords internal
#' @noRd
shade_layer <- function(layer, shade = NULL, pattern = NULL, shadow = NULL) {
  if (is.null(shade) && is.null(pattern) && is.null(shadow)) {
    return(layer)
  }
  parent <- layer$geom
  layer$geom <- ggplot2::ggproto(
    NULL,
    parent,
    draw_layer = function(self, data, params, layout, coord) {
      grobs <- ggplot2::ggproto_parent(parent, self)$draw_layer(
        data,
        params,
        layout,
        coord
      )
      panels <- if (nlevels(as.factor(data$PANEL)) > 1L) {
        split(data, data$PANEL)
      } else {
        list(data)
      }
      if (length(panels) != length(grobs)) {
        panels <- rep(list(NULL), length(grobs)) # nocov
      }
      # one alpha per shape, in the order of the groups the geom draws
      out <- Map(
        \(g, d) {
          alpha <- NULL
          if (!is.null(d) && all(c("group", "alpha") %in% colnames(d))) {
            first <- d[!duplicated(d$group), , drop = FALSE]
            alpha <- first$alpha[order(first$group)]
          }
          shade_grob(
            g,
            list(shade = shade, pattern = pattern, shadow = shadow, alpha = alpha)
          )
        },
        grobs,
        panels
      )
      names(out) <- names(grobs)
      out
    }
  )
  # for check_diagram(), which cannot tell what color is behind text on it
  layer$ggdiagram_many_colors <- !is.null(shade) || !is.null(pattern)
  layer
}

#' Mark the polygons in a grob to be shaded or patterned
#'
#' Each polygon grob is wrapped in a gTree. Grid sets a grob's graphical
#' parameters before it calls `makeContent()`, so a fill made there would
#' not be used by the grob itself, but it is used by a child the gTree's
#' `makeContent()` returns.
#' @param spec a list with `shade`, `pattern`, `shadow`, and `alpha`
#' @keywords internal
#' @noRd
shade_grob <- function(g, spec) {
  if (inherits(g, c("polygon", "shape", "pathgrob"))) {
    return(grid::gTree(
      children = grid::gList(g),
      ggdiagram_fill = spec,
      name = paste0("ggdiagram_fill.", g$name),
      cl = "ggdiagram_fill"
    ))
  }
  if (inherits(g, "gTree")) {
    g$children[] <- lapply(g$children, shade_grob, spec = spec)
  }
  g
}

#' Shade, pattern, and cast a shadow from each shape of a grob
#'
#' Grid places a gradient relative to the bounding box of the shape it
#' fills (with `group = FALSE`, of each shape), and the shapes are known
#' only when they are drawn (ggforce rounds corners then), so the gradients
#' and patterns are made here. A shape with a pattern is drawn in three
#' layers: its fill, then the pattern cut to the shape, then its border.
#' Shadows are drawn first, under all of the grob's shapes.
#' @param x a gTree made by `shade_grob()`, holding one polygon, shape, or
#'   path grob
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_fill <- function(x) {
  spec <- x$ggdiagram_fill
  g <- grid::makeContent(x$children[[1]])
  if (!inherits(g, c("polygon", "pathgrob"))) {
    return(x)
  }
  px <- grid::convertX(g$x, "mm", valueOnly = TRUE)
  py <- grid::convertY(g$y, "mm", valueOnly = TRUE)
  id <- shade_grob_ids(g, length(px))
  if (length(id) != length(px) || length(px) == 0) {
    return(x) # nocov
  }
  xs <- split(px, id)
  ys <- split(py, id)
  alpha <- spec$alpha
  if (length(alpha) != length(xs)) {
    alpha <- rep(NA_real_, length(xs))
  }
  if (!is.null(spec$shade)) {
    fills <- Map(
      \(sx, sy, a) shade_pattern(spec$shade, sx, sy, a),
      xs,
      ys,
      alpha
    )
    names(fills) <- NULL
    if (!shade_device_ok(spec$shade@type)) {
      shade_device_warn()
      fills <- unlist(lapply(fills, shade_flat_color))
    }
    g$gp$fill <- if (length(fills) == 1L) fills[[1]] else fills
  }
  shadows <- list()
  if (!is.null(spec$shadow)) {
    shadows <- shadow_grobs(spec$shadow, g, px, py, alpha)
  }
  layers <- list(g)
  if (!is.null(spec$pattern)) {
    if (pattern_device_ok()) {
      # children of a gTree need names of their own
      body <- g
      body$gp$col <- NA
      body$name <- paste0(g$name, ".fill")
      border <- g
      border$gp$fill <- NA
      border$name <- paste0(g$name, ".border")
      marks <- Map(
        \(sx, sy, a) pattern_grob(spec$pattern, sx, sy, a),
        xs,
        ys,
        alpha
      )
      names(marks) <- NULL
      layers <- c(list(body), marks, list(border))
    } else {
      pattern_device_warn()
    }
  }
  grid::setChildren(x, do.call(grid::gList, c(shadows, layers)))
}

#' Can the current device draw a gradient of this type?
#'
#' Devices that draw gradients list them. A device that does not say
#' (`NA`), such as the Windows `png()` device, draws no fill, so it is
#' treated as one that cannot.
#' @param type `"linear"` or `"radial"`
#' @keywords internal
#' @noRd
shade_device_ok <- function(type) {
  patterns <- grDevices::dev.capabilities("patterns")$patterns
  if (!is.character(patterns)) {
    return(FALSE)
  }
  wanted <- if (type == "linear") "LinearGradient" else "RadialGradient"
  wanted %in% patterns
}

#' Warn once per session that shades are drawn as solid fills
#' @keywords internal
#' @noRd
shade_device_warn <- function() {
  cli::cli_warn(
    c(
      "This graphics device cannot draw color gradients, so shades are drawn as solid fills.",
      i = "Use a device that can, such as {.fn ragg::agg_png}, {.fn grDevices::svg}, or {.fn grDevices::pdf}."
    ),
    class = "ggdiagram_shade_device",
    .frequency = "once",
    .frequency_id = "ggdiagram_shade_device"
  )
}

#' The middle color of a gradient, to fill a shape where gradients cannot
#' be drawn
#' @param g a grid gradient
#' @keywords internal
#' @noRd
shade_flat_color <- function(g) {
  colours <- g$colours
  stops <- g$stops
  if (length(colours) == 1) {
    return(colours)
  }
  out <- gradient_colours_at(colours, stops, 0.5, "rgb")
  alpha <- farver::decode_colour(colours, alpha = TRUE)[, "alpha"]
  a <- stats::approx(stops, alpha, xout = 0.5, rule = 2)$y
  if (a < 1) {
    out <- ggplot2::alpha(out, a)
  }
  out
}

#' Which shape each point of a polygon or path grob belongs to
#' @keywords internal
#' @noRd
shade_grob_ids <- function(g, n) {
  if (inherits(g, "pathgrob")) {
    ids <- g$pathId
    lengths <- g$pathId.lengths
  } else {
    ids <- g$id
    lengths <- g$id.lengths
  }
  if (!is.null(ids)) {
    return(ids)
  }
  if (!is.null(lengths)) {
    return(rep(seq_along(lengths), lengths))
  }
  rep(1L, n)
}

#' The gradient that shades one shape
#' @param shade a `class_shade`
#' @param x,y the shape's points, in mm
#' @param alpha the shape's alpha, or `NA` to keep the colors' own
#' @keywords internal
#' @noRd
shade_pattern <- function(shade, x, y, alpha = NA) {
  g <- expand_gradient(shade@colors, shade@stops)
  colours <- g$colours
  if (length(alpha) == 1 && !is.na(alpha)) {
    colours <- ggplot2::alpha(colours, alpha)
  }
  pos <- shade_positions(shade, x, y)
  if (shade@type == "linear") {
    grid::linearGradient(
      colours = colours,
      stops = g$stops,
      x1 = pos$x1,
      y1 = pos$y1,
      x2 = pos$x2,
      y2 = pos$y2,
      default.units = "mm",
      extend = "pad",
      group = FALSE
    )
  } else {
    grid::radialGradient(
      colours = colours,
      stops = g$stops,
      cx1 = pos$cx,
      cy1 = pos$cy,
      r1 = 0,
      cx2 = pos$cx,
      cy2 = pos$cy,
      r2 = pos$r,
      default.units = "mm",
      extend = "pad",
      group = FALSE
    )
  }
}

#' Where a shade starts and ends on one shape
#'
#' Positions are in mm from the lower left corner of the shape's bounding
#' box, where grid places a pattern drawn with `group = FALSE`. A linear
#' shade starts at the shape's farthest point against `angle` and ends at
#' its farthest point along it.
#' @param shade a `class_shade`
#' @param x,y the shape's points, in mm
#' @keywords internal
#' @noRd
shade_positions <- function(shade, x, y) {
  rx <- range(x)
  ry <- range(y)
  if (shade@type == "linear") {
    ux <- cospi(shade@angle / 180)
    uy <- sinpi(shade@angle / 180)
    t <- x * ux + y * uy
    cx <- mean(rx)
    cy <- mean(ry)
    tc <- cx * ux + cy * uy
    list(
      x1 = cx + ux * (min(t) - tc) - rx[1],
      y1 = cy + uy * (min(t) - tc) - ry[1],
      x2 = cx + ux * (max(t) - tc) - rx[1],
      y2 = cy + uy * (max(t) - tc) - ry[1]
    )
  } else {
    cx <- rx[1] + shade@center[1] * diff(rx)
    cy <- ry[1] + shade@center[2] * diff(ry)
    r <- max(sqrt((x - cx)^2 + (y - cy)^2)) * shade@radius
    list(cx = cx - rx[1], cy = cy - ry[1], r = max(r, 1e-6))
  }
}

#' Geoms of circles and ellipses that take a `shade`
#' @keywords internal
#' @noRd
geom_circle_shaded <- shade_geom(ggforce::geom_circle)

#' @rdname geom_circle_shaded
#' @keywords internal
#' @noRd
geom_ellipse_shaded <- shade_geom(ggforce::geom_ellipse)
