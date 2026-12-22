# ob_trapezoid ----

# Geometry of trapezoids ----

#' The vertices of trapezoids, relative to their centers, before rotation
#'
#' The bottom side is `width` long, the sides rise at `left_angle` and
#' `right_angle` (interior angles at the bottom corners, in degrees), and
#' the center is the middle of the line halfway up. Vertices go
#' counterclockwise from the bottom left: bottom left, bottom right, top
#' right, top left.
#' @returns a list of `dx` and `dy`, each a matrix with one row per
#'   trapezoid and four columns
#' @keywords internal
#' @noRd
trapezoid_offsets <- function(width, height, left_angle, right_angle) {
  # cospi(1/2) is exactly 0, so a right angle gives no offset
  dl <- height * cospi(left_angle / 180) / sinpi(left_angle / 180)
  dr <- height * cospi(right_angle / 180) / sinpi(right_angle / 180)
  m <- width - (dl + dr) / 2
  list(
    dx = cbind(-m / 2 - dl / 2, m / 2 + dr / 2, m / 2 - dr / 2, -m / 2 + dl / 2),
    dy = cbind(-height / 2, -height / 2, height / 2, height / 2)
  )
}

#' The vertices of trapezoids, rotated about their centers
#' @returns a list of `x` and `y`, each a matrix with one row per trapezoid
#'   and four columns
#' @keywords internal
#' @noRd
trapezoid_corners <- function(cx, cy, width, height, left_angle, right_angle,
                              angle) {
  o <- trapezoid_offsets(width, height, left_angle, right_angle)
  ca <- cospi(angle / 180)
  sa <- sinpi(angle / 180)
  list(
    x = cx + o$dx * ca - o$dy * sa,
    y = cy + o$dx * sa + o$dy * ca
  )
}

#' Length of the top side of trapezoids
#' @keywords internal
#' @noRd
trapezoid_top <- function(width, height, left_angle, right_angle) {
  o <- trapezoid_offsets(width, height, left_angle, right_angle)
  o$dx[, 3] - o$dx[, 4]
}

#' Where rays from a point inside a polygon first cross its edge
#'
#' The polygon need not be convex: each ray stops at the first edge it
#' meets.
#' @param cx,cy the point the rays start from (inside the polygon)
#' @param vx,vy the vertices, counterclockwise
#' @param theta angles in degrees (numbers)
#' @returns a list: `x` and `y` of the points, and `edge`, the direction
#'   (degrees) of the edge each point is on, going counterclockwise, or `NA`
#'   at a vertex
#' @keywords internal
#' @noRd
polygon_ray <- function(cx, cy, vx, vy, theta) {
  k <- length(vx)
  ax <- vx - cx
  ay <- vy - cy
  ex <- c(vx[-1], vx[1]) - vx
  ey <- c(vy[-1], vy[1]) - vy
  out <- lapply(theta, \(th) {
    ux <- cospi(th / 180)
    uy <- sinpi(th / 180)
    denom <- ux * ey - uy * ex
    t <- (ax * ey - ay * ex) / denom
    s <- (ax * uy - ay * ux) / denom
    tol <- 1e-9
    ok <- abs(denom) > 1e-12 & t > 0 & s > -tol & s < 1 + tol
    if (!any(ok)) {
      return(c(NA_real_, NA_real_, NA_real_))
    }
    i <- which(ok)[which.min(t[ok])]
    at_vertex <- s[i] < tol || s[i] > 1 - tol
    c(
      cx + t[i] * ux,
      cy + t[i] * uy,
      if (at_vertex) NA_real_ else atan2(ey[i], ex[i]) * 180 / pi
    )
  })
  m <- matrix(unlist(out), ncol = 3, byrow = TRUE)
  list(x = m[, 1], y = m[, 2], edge = m[, 3])
}

#' Where a ray from the center of one trapezoid crosses its edge
#' @keywords internal
#' @noRd
trapezoid_ray <- function(s, theta) {
  v <- s@vertices
  polygon_ray(s@center@x, s@center@y, v@x, v@y, theta)
}

#' Check the geometry of trapezoids
#' @keywords internal
#' @noRd
trapezoid_check <- function(width, height, left_angle, right_angle,
                            call = rlang::caller_env()) {
  if (any(width <= 0) || any(height <= 0)) {
    cli::cli_abort(
      "{.arg width} and {.arg height} must be positive.",
      call = call
    )
  }
  if (any(left_angle <= 0 | left_angle >= 180) ||
    any(right_angle <= 0 | right_angle >= 180)) {
    cli::cli_abort(
      "{.arg left_angle} and {.arg right_angle} must be between 0 and 180 degrees.",
      call = call
    )
  }
  top <- trapezoid_top(width, height, left_angle, right_angle)
  if (any(top < -1e-9)) {
    cli::cli_abort(
      c(
        "The sides of a trapezoid cross below its top.",
        i = "Make {.arg width} wider, {.arg height} shorter, or {.arg left_angle} and {.arg right_angle} steeper (closer to 90)."
      ),
      call = call
    )
  }
  invisible(TRUE)
}

ob_trapezoid_props <- list(
  ## primary ----
  primary = list(
    width = S7::class_numeric,
    height = S7::class_numeric,
    left_angle = S7::class_numeric,
    right_angle = S7::class_numeric,
    angle = ob_angle_or_character
  ),
  ## derived ----
  derived = list(
    area = S7::new_property(getter = \(self) {
      self@height * (self@width + self@top_width) / 2
    }),
    bounding_box = S7::new_property(getter = \(self) {
      self@vertices@bounding_box
    }),
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    perimeter = S7::new_property(getter = \(self) {
      v <- trapezoid_corners(
        self@center@x,
        self@center@y,
        self@width,
        self@height,
        self@left_angle,
        self@right_angle,
        c(self@angle) * 360
      )
      nx <- v$x[, c(2, 3, 4, 1), drop = FALSE]
      ny <- v$y[, c(2, 3, 4, 1), drop = FALSE]
      rowSums(sqrt((nx - v$x)^2 + (ny - v$y)^2))
    }),
    polygon = S7::new_property(getter = \(self) {
      map_ob(self, \(s) ob_polygon(s@vertices, style = s@style))
    }),
    segment = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        v <- s@vertices
        ob_segment(v[1:4], v[c(2, 3, 4, 1)], style = s@style)
      })
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(ob_polygon_styles, prop, object = self) |>
          `names<-`(ob_polygon_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% ob_polygon_styles]
        rlang::inject(set_props(self, !!!s_list))
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        width = self@width,
        height = self@height,
        left_angle = self@left_angle,
        right_angle = self@right_angle,
        angle = c(self@angle) * 360,
        vertex_radius = self@vertex_radius,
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
    }),
    top_width = S7::new_property(getter = \(self) {
      trapezoid_top(
        self@width,
        self@height,
        self@left_angle,
        self@right_angle
      )
    }),
    vertices = S7::new_property(getter = \(self) {
      v <- trapezoid_corners(
        self@center@x,
        self@center@y,
        self@width,
        self@height,
        self@left_angle,
        self@right_angle,
        c(self@angle) * 360
      )
      ob_point(c(t(v$x)), c(t(v$y)))
    })
  ),
  ## functions ----
  funs = list(
    angle_at = S7::new_property(S7::class_function, getter = function(self) {
      \(point) {
        (point - self@center)@theta
      }
    }),
    normal_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), distance = 1, ...) {
        if (S7::S7_inherits(theta, ob_point)) {
          theta <- (theta - self@center)@theta
        }
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
          deg <- c(th) * 360
          ray <- trapezoid_ray(s, deg)
          # outward from an edge (the vertices go counterclockwise), or
          # straight out from the center at a vertex
          out <- if (is.na(ray$edge)) deg else ray$edge - 90
          ob_point(ray$x, ray$y) + ob_polar(degree(out), r = distance)
        }) |>
          bind()
        rlang::inject(set_props(p, !!!rlang::list2(...)))
      }
    }),
    point_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), ...) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
          # an NA angle gives an NA point, as for circles and ellipses
          if (is.na(c(th))) {
            return(ob_point(NA_real_, NA_real_))
          }
          ray <- trapezoid_ray(s, c(th) * 360)
          ob_point(ray$x, ray$y)
        }) |>
          bind()
        rlang::inject(set_props(p, !!!rlang::list2(...)))
      }
    }),
    tangent_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), ...) {
        if (S7::S7_inherits(theta, ob_point)) {
          theta <- (theta - self@center)@theta
        }
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        p <- self@point_at(theta)
        p_normal <- self@normal_at(theta)
        l <- ob_segment(
          p1 = p,
          p2 = rotate(p_normal, degree(90), origin = p)
        )@line
        rlang::inject(set_props(l, !!!rlang::list2(...)))
      }
    })
  )
)

#' The ob_trapezoid class
#'
#' A trapezoid: a four-sided shape whose top and bottom sides are parallel.
#' Its bottom side is `width` long, its sides rise to `height` at
#' `left_angle` and `right_angle`, and the whole shape is turned by `angle`.
#' Its center is the middle of the line halfway up, so a label sits in the
#' middle. In flowcharts, a trapezoid marks a manual operation, and a
#' parallelogram (`ob_parallelogram()`, a trapezoid whose sides are
#' parallel) marks input or output. Like other shapes with a center,
#' trapezoids can be placed, connected, moved, rotated, and rescaled, and
#' their edges can be found with `@point_at()` and [intersection()].
#'
#' `ob_parallelogram()` is `ob_trapezoid()` with `right_angle = 120`, so
#' that its sides lean to the right, both 60 degrees from the bottom, and
#' its top is as wide as its bottom.
#' @export
#' @returns [`ob_trapezoid`] object
#' @param center point at the center of the trapezoid: the middle of the
#'   line halfway between its bottom and its top
#' @param width Length of the bottom side
#' @param height Distance between the bottom and top sides
#' @param left_angle,right_angle Angles (in degrees) inside the trapezoid
#'   at the left and right ends of the bottom side, between 0 and 180. Below
#'   90 the side leans in, above 90 it leans out. Default 60, as in TikZ's
#'   `trapezium`. With `left_angle + right_angle = 180` the sides are
#'   parallel (a parallelogram); with both 90, the trapezoid is a rectangle.
#' @param angle Rotation of the whole trapezoid, counterclockwise. At 0 the
#'   bottom side is horizontal.
#' @param label A character, angle, or label object
#' @param vertex_radius A numeric or unit vector of length one, specifying
#'   the corner radius. A number is in plot units, as for the radius of a
#'   circle (it is scaled to the panel width, so it is exact when the axes
#'   have the same scale, as with `coord_equal()`); a [grid::unit()] such as
#'   `grid::unit(3, "mm")` is used as given.
#' @param x x-coordinate of center point. If specified, overrides
#'   x-coordinate of `@center`.
#' @param y y-coordinate of center point. If specified, overrides
#'   y-coordinate of `@center`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with [`ob_trapezoid`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each trapezoid
#' @prop bounding_box a rectangle that contains all the trapezoids
#' @prop length The number of trapezoids in the [`ob_trapezoid`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop perimeter The length of each trapezoid's edge
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center
#' @prop polygon The trapezoids as an [`ob_polygon`]
#' @prop segment The sides of the trapezoids, as [`ob_segment`]s, from the
#'   bottom counterclockwise
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
#' @prop top_width Length of the top side
#' @prop vertices The corners of the trapezoids ([`ob_point`]),
#'   counterclockwise from the bottom left: bottom left, bottom right, top
#'   right, top left
#' @prop east right point ([`ob_point`])
#' @prop north top point ([`ob_point`])
#' @prop west left point ([`ob_point`])
#' @prop south bottom point ([`ob_point`])
#' @prop northeast upper right point ([`ob_point`])
#' @prop northwest upper left point ([`ob_point`])
#' @prop southwest lower left point ([`ob_point`])
#' @prop southeast lower right point ([`ob_point`])
#' @inherit ob_style params
#' @examples
#' start <- ob_rectangle(
#'   center = ob_point(0, 0),
#'   width = 2,
#'   height = 0.8,
#'   vertex_radius = 0.3,
#'   label = "Start",
#'   color = "black"
#' )
#' read <- ob_parallelogram(
#'   center = ob_point(0, -1.75),
#'   width = 2.5,
#'   height = 0.8,
#'   label = "Read data",
#'   color = "black",
#'   fill = "#DEEFEC"
#' )
#' check <- ob_trapezoid(
#'   center = ob_point(0, -3.5),
#'   width = 3,
#'   height = 0.8,
#'   label = "Check by hand",
#'   color = "black",
#'   fill = "#FFF2E8"
#' )
#' ggdiagram(font_size = 14) +
#'   start +
#'   read +
#'   check +
#'   connect(start, read) +
#'   connect(read, check)
#' @template properties
ob_trapezoid <- S7::new_class(
  name = "ob_trapezoid",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_trapezoid_props$primary,
    !!!ob_polygon_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_trapezoid_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_trapezoid_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 2,
    height = 1,
    left_angle = 60,
    right_angle = 60,
    angle = 0,
    label = character(0),
    vertex_radius = numeric(0),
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
    style <- style_with_defaults(style, ob_polygon_styles)
    id <- as.character(id)
    if (!S7::S7_inherits(angle, ob_angle)) {
      angle <- degree(angle)
    }
    if (S7::S7_inherits(left_angle, ob_angle)) {
      left_angle <- c(left_angle) * 360
    }
    if (S7::S7_inherits(right_angle, ob_angle)) {
      right_angle <- c(right_angle) * 360
    }

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(x = x, y = y)
    }

    tz_style <- ob_style() +
      center@style +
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

    non_empty_list <- get_non_empty_props(tz_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      left_angle = left_angle,
      right_angle = right_angle,
      angle = c(angle)
    )
    trapezoid_check(d$width, d$height, d$left_angle, d$right_angle)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_trapezoid"
    )

    # If there is one trapezoid but many labels, make one per label
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
        center <- set_props(center, x = d$x, y = d$y)
      }
    }

    S7::new_object(
      centerpoint(center = center, label = label),
      center = center,
      width = d$width,
      height = d$height,
      left_angle = d$left_angle,
      right_angle = d$right_angle,
      angle = turn(d$angle),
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

#' ob_parallelogram
#' @rdname ob_trapezoid
#' @export
ob_parallelogram <- redefault(ob_trapezoid, right_angle = 120)

# Methods for trapezoids ----

S7::method(get_tibble, ob_trapezoid) <- function(x) {
  d <- x@tibble |>
    dplyr::rename(x0 = "x", y0 = "y") |>
    dplyr::mutate(group = dplyr::row_number())
  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius_vertex = "vertex_radius")
  }
  v <- trapezoid_corners(
    d$x0,
    d$y0,
    d$width,
    d$height,
    d$left_angle,
    d$right_angle,
    d$angle
  )
  d |>
    dplyr::mutate(
      v = purrr::map(seq_len(dplyr::n()), \(i) {
        tibble::tibble(x = v$x[i, ], y = v$y[i, ])
      })
    ) |>
    dplyr::select(
      -"x0",
      -"y0",
      -"width",
      -"height",
      -"left_angle",
      -"right_angle",
      -"angle"
    ) |>
    tidyr::unnest("v") |>
    dplyr::rename_with(\(nm) sub("^radius_vertex$", "radius", nm))
}

S7::method(get_tibble_defaults, ob_trapezoid) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  ) |>
    default_outline()
}

S7::method(as.geom, ob_trapezoid) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label, label_shape = x))
  }
  gp
}

S7::method(str, ob_trapezoid) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c(
      "center",
      "width",
      "height",
      "left_angle",
      "right_angle",
      "angle"
    )
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_trapezoid) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  z <- slice_styles(x@tibble, i) |>
    data2shape(ob_trapezoid)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of trapezoids ----

S7::method(ob_array, ob_trapezoid) <- function(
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
  rlang::inject(ob_trapezoid(
    !!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        height = x@height,
        left_angle = x@left_angle,
        right_angle = x@right_angle,
        angle = x@angle,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    )
  ))
}
