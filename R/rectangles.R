#' @keywords internal
#' @noRd
find_side <- function(theta, width = 1, height = 1) {
  my_pi <- turn(0.5)
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- radian(theta)
  }
  theta <- turn(theta@turn + 1 * (theta@turn < 0))
  ne <- radian(atan2(height, width))
  corners <- c(ne, my_pi - ne, ne + my_pi, 2 * my_pi - ne)
  side <- as.integer(theta > ne) +
    as.integer(theta > my_pi - ne) +
    as.integer(theta > my_pi + ne) +
    as.integer(theta > 2 * my_pi - ne) +
    1L
  side[side == 5L] <- 1L
  side
}

#' Points on (or beyond) the edges of rectangles at angles, as the columns
#' for ob_point()
#'
#' The arithmetic of `@point_at()` and `@normal_at()`, in plain vectors (they
#' are called many times, e.g., by `ob_variance()` and `ob_path_diagram()`):
#' each rectangle's point at `theta` from its center, `distance` beyond its
#' edge for `@normal_at()`, turned with the rectangle by
#' `rotate2columnmatrix()` (row by row, so that the rounding is the same),
#' with the rectangle's styles repeated for its points.
#' @param self an ob_rectangle
#' @param theta an ob_angle
#' @param distance `NULL` for points on the edges, or the distance beyond
#' @returns a list of columns
#' @keywords internal
#' @noRd
rectangle_edge_columns <- function(self, theta, distance = NULL) {
  cols <- list(
    x0 = self@center@x,
    y0 = self@center@y,
    width = self@width,
    height = self@height,
    angle = self@angle@radian,
    group = seq(self@length),
    theta = theta@radian
  )
  # recycled as tibble() recycles: length 1 to the others' length
  n <- max(lengths(cols))
  bad <- !(lengths(cols) %in% c(1L, n))
  if (any(bad)) {
    # let tibble() give its usual error
    tibble::tibble(!!!cols) # nocov
  }
  cols <- lapply(cols, rep_len, length.out = n)
  rtheta <- cols$theta - cols$angle
  width <- cols$width
  height <- cols$height
  side <- find_side(rtheta, width, height)
  if (is.null(distance)) {
    x <- ifelse(
      side %in% c(1L, 3L),
      sign(cos(rtheta)) * width / 2,
      sign(cos(rtheta)) * (height / 2) * abs(cos(rtheta) / sin(rtheta))
    )
    y <- ifelse(
      side %in% c(2L, 4L),
      sign(sin(rtheta)) * height / 2,
      sign(sin(rtheta)) * (width / 2) * abs(sin(rtheta) / cos(rtheta))
    )
  } else {
    x <- ifelse(
      side %in% c(1L, 3L),
      sign(cos(rtheta)) * (width / 2 + distance),
      sign(cos(rtheta)) * (height / 2) * abs(cos(rtheta) / sin(rtheta))
    )
    y <- ifelse(
      side %in% c(2L, 4L),
      sign(sin(rtheta)) * (height / 2 + distance),
      sign(sin(rtheta)) * (width / 2) * abs(tan(rtheta))
    )
  }
  xy <- vapply(
    seq_len(n),
    \(i) {
      rotate2columnmatrix(matrix(c(x[i], y[i]), nrow = 1), cols$angle[i])[1, ]
    },
    numeric(2)
  )
  out <- list(
    group = cols$group,
    x = unname(xy[1, ] + cols$x0),
    y = unname(xy[2, ] + cols$y0)
  )
  dl <- list(
    alpha = self@alpha,
    color = self@color,
    fill = self@fill,
    linewidth = self@linewidth,
    linetype = self@linetype,
    vertex_radius = radius_column(self@vertex_radius)
  ) |>
    get_non_empty_tibble()
  if (ncol(dl) > 0) {
    # each rectangle's styles, for each of its points
    rows <- if (nrow(dl) == 1) rep(1L, n) else cols$group
    out <- c(out, as.list(dl[rows, , drop = FALSE]))
  }
  out
}

#' @keywords internal
#' @noRd
rectangle_side <- S7::new_class(
  name = "rectangle_side",
  package = "ggdiagram",
  properties = list(
    east = ob_segment,
    north = ob_segment,
    west = ob_segment,
    south = ob_segment
  )
)

rc_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow"
)

#' @keywords internal
#' @noRd
rc_aesthetics_list <- class_aesthetics_list(
  geom = geom_shape_diagram,
  mappable_bare = character(0),
  mappable_identity = c(
    "color",
    "fill",
    "linewidth",
    "linetype",
    "alpha"
  ),
  not_mappable = c(
    "radius",
    "pattern",
    "shade",
    "shadow"
  ),
  required_aes = c(
    "x",
    "y",
    "group"
  ),
  omit_names = c(
    "rule",
    "angle",
    "label",
    "id"
  ),
  inherit.aes = FALSE,
  style = rc_styles
)

rc_props <- list(
  # Primary ----
  primary = list(
    width = S7::new_property(class = S7::class_numeric, default = 1),
    height = S7::new_property(class = S7::class_numeric, default = 1),
    angle = angle_property()
  ),
  # extra ----
  extra = list(
    vertex_radius = S7::new_property(
      class = class_numeric_or_unit,
      setter = function(self, value) {
        self@vertex_radius <- rectangle_radii(value)
        self
      },
      validator = function(value) {
        if (length(value) > 1 && !has_corner_radii(value)) {
          "The vertex_radius property must be of length 1. For a radius for each corner, name them (e.g., `c(northwest = 0.2, northeast = 0.2)` or `c(north = 0.2)`)."
        }
      }
    )
  ),
  styles = ob_style@properties[rc_styles],
  # Derived ----
  derived = list(
    area = S7::new_property(getter = function(self) {
      self@width * self@height
    }),
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- tibble::tibble(
        x = c(
          self@northwest@x,
          self@northeast@x,
          self@southwest@x,
          self@southeast@x
        ),
        y = c(
          self@northwest@y,
          self@northeast@y,
          self@southwest@y,
          self@southeast@y
        )
      ) |>
        dplyr::summarise(
          xmin = min(x),
          xmax = max(x),
          ymin = min(y),
          ymax = max(y)
        )

      ob_rectangle(
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    perimeter = S7::new_property(getter = function(self) {
      self@width * 2 + self@height * 2
    }),
    northeast = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(
          ob_point(self@width / 2, self@height / 2, style = self@style),
          self@angle
        ) +
          self@center
      }
    ),
    northwest = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(
          ob_point(self@width / -2, self@height / 2, style = self@style),
          self@angle
        ) +
          self@center
      }
    ),
    southwest = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(
          ob_point(self@width / -2, self@height / -2, style = self@style),
          self@angle
        ) +
          self@center
      }
    ),
    southeast = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(
          ob_point(self@width / 2, self@height / -2, style = self@style),
          self@angle
        ) +
          self@center
      }
    ),
    east = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(ob_point(self@width / 2, 0, style = self@style), self@angle) +
          self@center
      }
    ),
    north = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(ob_point(0, self@height / 2, style = self@style), self@angle) +
          self@center
      }
    ),
    west = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(ob_point(self@width / -2, 0, style = self@style), self@angle) +
          self@center
      }
    ),
    south = S7::new_property(
      ob_point,
      getter = function(self) {
        rotate(ob_point(0, self@height / -2, style = self@style), self@angle) +
          self@center
      }
    ),
    side = S7::new_property(rectangle_side, getter = function(self) {
      re = rectangle_side(
        east = ob_segment(
          p1 = self@northeast,
          p2 = self@southeast,
          style = self@style
        ),
        north = ob_segment(
          p1 = self@northwest,
          p2 = self@northeast,
          style = self@style
        ),
        west = ob_segment(
          p1 = self@northwest,
          p2 = self@southwest,
          style = self@style
        ),
        south = ob_segment(
          p1 = self@southwest,
          p2 = self@southeast,
          style = self@style
        )
      )
    }),
    length = S7::new_property(
      getter = function(self) {
        length(self@width)
      }
    ),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(rc_styles, prop, object = self) |>
          `names<-`(rc_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% rc_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        width = self@width,
        height = self@height,
        vertex_radius = radius_column(self@vertex_radius),
        angle = self@angle@degree,
        alpha = self@alpha,
        color = self@color,
        fill = self@fill,
        linewidth = self@linewidth,
        linetype = self@linetype,
        pattern = self@pattern,
        shade = self@shade,
        shadow = self@shadow,
        id = self@id
      )
      get_non_empty_tibble(d)
    })
  ),
  # Functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    normal_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), distance = 1) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        data2shape(rectangle_edge_columns(self, theta, distance), ob_point)
      }
    }),
    place = pr_place,
    point_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }

          rectangle_edge_columns(self, theta) |>
            data2shape(ob_point) |>
            # styles given here (e.g., color = "red") win
            (\(p) rlang::inject(set_props(p, !!!rlang::list2(...))))()
        }
      }
    )
  ),
  # Information ----
  info = list(
    aesthetics = S7::new_property(getter = function(self) {
      rc_aesthetics_list
    })
  )
)

# ob_rectangle ----

#' ob_rectangle class
#' @param center [`ob_point`] at center of the rectangle
#' @param width width
#' @param height height
#' @param east right middle point ([`ob_point`]) *Read-only after creation.*
#' @param north top middle point ([`ob_point`]) *Read-only after creation.*
#' @param west left middle point ([`ob_point`]) *Read-only after creation.*
#' @param south bottom middle point ([`ob_point`]) *Read-only after creation.*
#' @param northeast upper right point ([`ob_point`]) *Read-only after creation.*
#' @param northwest upper left point ([`ob_point`]) *Read-only after creation.*
#' @param southwest lower left point ([`ob_point`]) *Read-only after creation.*
#' @param southeast lower right point ([`ob_point`]) *Read-only after creation.*
#' @param label A character, angle, or [`ob_label`] object
#' @param angle Rectangle rotation.
#' @param fit an object, an [`ob_shape_list`], or a list of objects to
#'   draw the shape around. The shape is centered on their bounding box,
#'   grown by `fit_sep` on every side, and sets its own center and size, so it cannot be given with `center`, `width`, `height`, the compass points, `x`, `y`, or an `angle`.
#'   Labels count as their centers. *Used when the object is made, not
#'   kept as a property.*
#' @param fit_sep with `fit`, the padding between the objects' bounding
#'   box and the rectangle's edges. Defaults to 0.25.
#' @param x overrides x-coordinate in `center@x`
#' @param y overrides y-coordinate in `center@x`
#' @param vertex_radius A numeric or unit vector of length one, specifying the corner radius for rounded corners. A number is in plot units, as for the radius of a circle (it is scaled to the panel width, so it is exact when the axes have the same scale, as with `coord_equal()`); a [grid::unit()] such as `grid::unit(3, "mm")` is used as given. A radius too large for the shape is reduced to the largest that fits, so half the shorter side of a rectangle (or more) gives round ends. For different corners, name them: `c(northwest = 0.3, southeast = 0.3)`, or use a side for both of its corners (`c(north = 0.3)`). Corners without a name are square, and named radii are numbers in plot units.
#' @param style a style object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to `style`
#' @inherit ob_style params
#' @prop xy returns a matrix of xy coordinates of `center` points
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop area returns rectangle area
#' @prop bounding_box returns the `ob_rectangle` that contains all the rectangles in the object
#' @prop perimeter returns the rectangle perimeter
#' @prop side returns the east, north, west, and south `ob_segment` of the rectangles
#' @prop length returns the number of rectangles in the object
#' @prop geom a function that returns a `ggforce::geom_shape` object
#' @prop normal_at A function that finds a point perpendicular to the rectangle at angle `theta` at the specified distance.
#' @prop point_at A function that finds a point on the rectangle at an angle `theta`
#' @prop tangent_at A function that finds a tangent line on the rectangle. Uses point_at to find the tangent point at angle theta and then returns the tangent line at that point. If a point is supplied instead of an angle, the point is projected onto the ellipse and then the tangent line is found from there.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggforce::geom_shape`
#' @export
#' @returns [`ob_rectangle`] object
#'
#' @examples
#' ob_rectangle(center = ob_point(0,0), width = 3, height = 2)
#'
#' # a rounded rectangle around a group of objects
#' x <- ob_circle(ob_point(c(0, 2.5, 5), 0), radius = 0.75, label = subscript("X", 1:3))
#' ggdiagram(font_size = 14) +
#'   ob_rectangle(fit = x, vertex_radius = 0.3, color = "gray50") +
#'   x
#' @template properties
ob_rectangle <- S7::new_class(
  name = "ob_rectangle",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!rc_props$primary,
    !!!rc_props$extra,
    !!!rc_props$styles,
    !!!rc_props$derived,
    !!!rc_props$funs,
    !!!rc_props$info
  ),
  constructor = function(
    center = S7::class_missing,
    width = numeric(0),
    height = numeric(0),
    east = S7::class_missing,
    north = S7::class_missing,
    west = S7::class_missing,
    south = S7::class_missing,
    northeast = S7::class_missing,
    northwest = S7::class_missing,
    southwest = S7::class_missing,
    southeast = S7::class_missing,
    angle = numeric(0),
    fit = NULL,
    fit_sep = 0.25,
    vertex_radius = numeric(0),
    label = character(0),
    alpha = numeric(0),
    color = character(0),
    fill = character(0),
    linewidth = numeric(0),
    linetype = numeric(0),
    pattern = list(),
    shade = list(),
    shadow = list(),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, rc_styles)
    id <- as.character(id)

    if (!is.null(fit)) {
      fit_check_conflicts(
        c(
          center = !missing(center),
          width = length(width) > 0,
          height = length(height) > 0,
          east = !missing(east),
          north = !missing(north),
          west = !missing(west),
          south = !missing(south),
          northeast = !missing(northeast),
          northwest = !missing(northwest),
          southwest = !missing(southwest),
          southeast = !missing(southeast),
          x = length(x) > 0,
          y = length(y) > 0,
          angle = length(angle) > 0 && any(c(angle) != 0)
        ),
        call = rlang::current_env()
      )
      box <- fit_box(fit, fit_sep, call = rlang::current_env())
      center <- box$center
      width <- box$width
      height <- box$height
    }

    if (length(angle) == 0) {
      angle <- degree(0)
    }

    if (!S7::S7_inherits(angle, ob_angle)) {
      angle <- degree(angle)
    }

    if (length(x) > 0 || length(y) > 0) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(fast_tibble(x = x, y = y))
    }

    # Each anchor fixes an edge, a corner, or the middle of an edge. The
    # horizontal and vertical extents are then found separately.
    left <- right <- top <- bottom <- numeric(0)
    has_center <- length(center) > 0
    cx <- if (has_center) center@x else numeric(0)
    cy <- if (has_center) center@y else numeric(0)
    if (length(north) > 0) {
      top <- north@y
      if (!has_center) cx <- north@x
    }
    if (length(south) > 0) {
      bottom <- south@y
      if (!has_center) cx <- south@x
    }
    if (length(west) > 0) {
      left <- west@x
      if (!has_center) cy <- west@y
    }
    if (length(east) > 0) {
      right <- east@x
      if (!has_center) cy <- east@y
    }
    if (length(northeast) > 0) {
      top <- northeast@y
      right <- northeast@x
    }
    if (length(northwest) > 0) {
      top <- northwest@y
      left <- northwest@x
    }
    if (length(southeast) > 0) {
      bottom <- southeast@y
      right <- southeast@x
    }
    if (length(southwest) > 0) {
      bottom <- southwest@y
      left <- southwest@x
    }

    h <- rectangle_span(left, right, cx, width)
    v <- rectangle_span(bottom, top, cy, height)
    width <- h$size
    height <- v$size
    if (!has_center) {
      center <- ob_point(h$mid, v$mid)
    }

    rc_style <- ob_style(fill = NA_character_, color = "black") +
      style +
      ob_style(
        alpha = alpha,
        color = color,
        fill = fill,
        linewidth = linewidth,
        linetype = linetype,
        pattern = pattern,
        shade = shade,
        shadow = shadow,
        id = id
      ) +
      ob_style(...)

    non_empty_list <- get_non_empty_props(rc_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      angle = angle@radian
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)
    center@style <- rc_style
    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_rectangle",
      angle = angle
    )

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    S7::new_object(
      centerpoint(center = center),
      width = d$width,
      height = d$height,
      angle = radian(d$angle),
      label = label,
      vertex_radius = vertex_radius,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      fill = d[["fill"]] %||% fill,
      linewidth = d[["linewidth"]] %||% linewidth,
      linetype = d[["linetype"]] %||% linetype,
      pattern = d[["pattern"]] %||% pattern,
      shade = d[["shade"]] %||% shade,
      shadow = d[["shadow"]] %||% shadow,
      id = d[["id"]] %||% id
    )
  }
)


S7::method(str, ob_rectangle) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("center", "width", "height")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(get_tibble, ob_rectangle) <- function(x) {
  if (has_corner_radii(x@vertex_radius)) {
    return(rectangle_corner_tibble(x))
  }
  xx <- x
  d <- list(
    p = tibble::tibble(
      x = c(xx@northeast@x, xx@northwest@x, xx@southwest@x, xx@southeast@x),
      y = c(xx@northeast@y, xx@northwest@y, xx@southwest@y, xx@southeast@y),
      group = rep(seq(1, xx@length), 4)
    ) |>
      tidyr::nest(.by = group) |>
      dplyr::mutate(p = purrr::map(data, ob_point)) |>
      dplyr::pull(p),
    group = seq(1, x@length),
    alpha = xx@alpha,
    color = xx@color,
    fill = xx@fill,
    linewidth = xx@linewidth,
    linetype = xx@linetype,
    pattern = xx@pattern,
    shade = xx@shade,
    shadow = xx@shadow,
    radius = xx@vertex_radius
  )
  get_non_empty_tibble(d) |>
    dplyr::mutate(
      p = purrr::map(p, \(xxx) {
        xxx@tibble |>
          dplyr::select(dplyr::all_of(c("x", "y")))
      })
    ) |>
    tidyr::unnest(p)
}


# A radius for each corner ----

rectangle_corners <- c("northeast", "northwest", "southwest", "southeast")

#' The corners a named `vertex_radius` sets, as one number for each corner
#'
#' Unnamed values (one radius for all corners) are returned unchanged. Later
#' names win over earlier ones, and corners without a value are square.
#' @returns a numeric vector named with `rectangle_corners`, or `value`
#' @keywords internal
#' @noRd
rectangle_radii <- function(value) {
  # a column made by `radius_column()`
  if (is.list(value) && !inherits(value, "unit") && length(unique(value)) == 1) {
    value <- value[[1]]
  }
  nms <- names(value)
  if (is.null(nms) || length(value) == 0) {
    return(value)
  }
  if (inherits(value, "unit") || !is.numeric(value) || anyNA(value) || any(value < 0)) {
    cli::cli_abort(
      "A {.arg vertex_radius} with names must be non-negative numbers, in plot units.",
      call = NULL
    )
  }
  bad <- setdiff(nms, c(rectangle_corners, "north", "south", "east", "west"))
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "{.arg vertex_radius} has {cli::qty(bad)}{?a name/names} that {?is/are} not a corner or a side: {.val {bad}}.",
        i = "Use {.val {rectangle_corners}}, or a side for both of its corners (e.g., {.val north})."
      ),
      call = NULL
    )
  }
  out <- stats::setNames(numeric(4), rectangle_corners)
  for (i in seq_along(value)) {
    out[grepl(nms[i], rectangle_corners, fixed = TRUE)] <- value[[i]]
  }
  out
}

has_corner_radii <- function(value) {
  is.numeric(value) && identical(names(value), rectangle_corners)
}

# corner radii as a column of a tibble with a row for each rectangle
radius_column <- function(value) {
  if (has_corner_radii(value)) list(value) else value
}

#' Corner radii of a rectangle that is mirrored top to bottom
#'
#' A mirrored rectangle is drawn turned, with its top side now its bottom.
#' @keywords internal
#' @noRd
rectangle_flip_radii <- function(value) {
  if (!has_corner_radii(value)) {
    return(value)
  }
  stats::setNames(value[c(4, 3, 2, 1)], rectangle_corners)
}

#' The outline of one rectangle with its own radius at each corner
#'
#' Radii that together are longer than a side are all reduced by the same
#' share, as in CSS.
#' @returns an ob_point, counterclockwise from the northeast corner
#' @keywords internal
#' @noRd
rectangle_corner_outline <- function(x) {
  w <- abs(x@width)
  h <- abs(x@height)
  r <- unname(x@vertex_radius)
  # the radii at the two ends of the north, west, south, and east sides
  ends <- r + r[c(2, 3, 4, 1)]
  fits <- (c(w, h, w, h) / ends)[ends > 0]
  r <- r * min(1, fits)
  sx <- c(1, -1, -1, 1)
  sy <- c(1, 1, -1, -1)
  xy <- lapply(1:4, \(i) {
    if (r[i] == 0) {
      return(cbind(sx[i] * w / 2, sy[i] * h / 2))
    }
    th <- (seq(0, 90, by = 3) + 90 * (i - 1)) * pi / 180
    cbind(
      sx[i] * (w / 2 - r[i]) + r[i] * cos(th),
      sy[i] * (h / 2 - r[i]) + r[i] * sin(th)
    )
  })
  xy <- do.call(rbind, xy)
  a <- x@angle@radian
  ob_point(
    x@center@x + xy[, 1] * cos(a) - xy[, 2] * sin(a),
    x@center@y + xy[, 1] * sin(a) + xy[, 2] * cos(a)
  )
}

# The rounded outlines as polygons, so that everything drawn from the tibble
# (shades, patterns, shadows) follows them
rectangle_corner_tibble <- function(x) {
  xx <- x
  xx@vertex_radius <- numeric(0)
  d <- get_tibble(xx)
  first <- d[!duplicated(d$group), ]
  outlines <- lapply(seq_len(x@length), \(i) rectangle_corner_outline(x[i]))
  n <- vapply(outlines, \(p) p@length, 1)
  out <- first[rep(seq_len(nrow(first)), n), ]
  out$x <- unlist(lapply(outlines, \(p) p@x))
  out$y <- unlist(lapply(outlines, \(p) p@y))
  out
}

S7::method(get_tibble_defaults, ob_rectangle) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c(rc_aesthetics_list@required_aes, "radius")
  )
}

S7::method(`==`, list(ob_rectangle, ob_rectangle)) <- function(e1, e2) {
  # nocov start
  (e1@center == e2@center) &&
    (e1@width == e2@width) &&
    (e1@height == e2@height) &&
    (e1@angle == e2@angle)
} # nocov end

# Not `shape`'s method, which fails when nothing is selected and the
# rectangles have a `vertex_radius` in units or for each corner
S7::method(`[`, ob_rectangle) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)

  d <- list(
    x = x@center@x,
    y = x@center@y,
    width = x@width,
    height = x@height,
    alpha = x@alpha,
    color = x@color,
    fill = x@fill,
    linewidth = x@linewidth,
    linetype = x@linetype,
    pattern = x@pattern,
    shade = x@shade,
    shadow = x@shadow,
    angle = x@angle@radian,
    id = x@id
  ) |>
    get_non_empty_tibble()

  d <- slice_styles(d, i)
  z <- data2shape(d, ob_rectangle)

  z@label <- na2zero(x@label[i])
  if (!is.null(d$angle)) {
    z@angle <- x@angle[i]
  }
  # one vertex radius for all of the rectangles
  z@vertex_radius <- x@vertex_radius
  z
}


S7::method(place, list(ob_point, ob_rectangle)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p <- from@point_at(where)
  p_sep <- ob_polar((p - from@center)@theta, sep)
  x@x <- p@x + p_sep@x
  x@y <- p@y + p_sep@y
  x
}

S7::method(place, list(ob_rectangle, ob_point)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p_sep <- ob_polar(where, sep)
  p <- x@center - x@point_at(where + degree(180))
  x@center@x <- from@x + p@x + p_sep@x
  x@center@y <- from@y + p@y + p_sep@y
  if (S7::S7_inherits(x@label)) {
    x@label@center <- x@center
  }
  x
}

S7::method(ob_array, ob_rectangle) <- function(
  x,
  k = 2,
  sep = 1,
  where = "east",
  ...,
  anchor = "center"
) {
  sa <- ob_array_helper(
    x = x,
    k = k,
    sep = sep,
    where = where,
    anchor = anchor,
    ...,
    call = rlang::caller_env()
  )

  rlang::inject(ob_rectangle(!!!array_args(
    list(
      center = sa$p_center,
      width = x@width,
      height = x@height,
      angle = x@angle@degree,
      style = x@style,
      vertex_radius = x@vertex_radius
    ),
    sa$dots
  )))
}

# Sizes and centers from anchors ----

#' The middle and size of a rectangle in one direction
#'
#' Used by `ob_rectangle()` for each direction (left to right, and bottom to
#' top). A given middle and size are kept. Otherwise, two edges give both;
#' one edge and the middle give the size; one edge and the size give the
#' middle; one edge alone gives a size of 1. With no edges, the size defaults
#' to 1 and the middle to 0.
#' @param lo,hi the low and high edges (numeric, or `numeric(0)` if unknown)
#' @param mid the middle (numeric, or `numeric(0)` if unknown)
#' @param size the size (numeric, or `numeric(0)` if unknown)
#' @returns a list with `mid` and `size`
#' @keywords internal
#' @noRd
rectangle_span <- function(lo, hi, mid, size) {
  has <- function(v) length(v) > 0
  if (has(mid) && has(size)) {
    # kept as given
  } else if (has(lo) && has(hi)) {
    size <- abs(hi - lo)
    mid <- (lo + hi) / 2
  } else if (has(lo)) {
    if (has(mid)) {
      size <- 2 * abs(mid - lo)
    } else {
      if (!has(size)) {
        size <- 1
      }
      mid <- lo + size / 2
    }
  } else if (has(hi)) {
    if (has(mid)) {
      size <- 2 * abs(hi - mid)
    } else {
      if (!has(size)) {
        size <- 1
      }
      mid <- hi - size / 2
    }
  } else {
    if (!has(size)) {
      size <- 1
    }
    if (!has(mid)) {
      mid <- 0
    }
  }
  list(mid = mid, size = size)
}
