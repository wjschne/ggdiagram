# ob_star ----

# Geometry of stars ----

#' The vertices of stars, as angles (degrees) and radii
#'
#' A star with `n` points has `2 * n` vertices, alternating between the tips
#' (at `radius`) and the notches between them (at `inner_radius`), the first
#' tip at `angle`, going counterclockwise.
#' @keywords internal
#' @noRd
star_vertex_polar <- function(n, radius, inner_radius, angle) {
  k <- seq(0, 2 * n - 1)
  list(
    theta = angle + k * 180 / n,
    r = ifelse(k %% 2 == 0, radius, inner_radius)
  )
}

#' Where a ray from the center of one star crosses its edge
#'
#' @param s one star
#' @param theta angles in degrees (numbers)
#' @returns a list: `x` and `y` of the points, and `edge`, the direction
#'   (degrees) of the edge each point is on, going counterclockwise, or `NA`
#'   at a vertex
#' @keywords internal
#' @noRd
star_ray <- function(s, theta) {
  n <- s@n
  step <- 180 / n
  a <- c(s@angle) * 360
  rel <- (theta - a) %% 360
  k <- floor(rel / step + 1e-12)
  at_vertex <- abs(rel - k * step) < 1e-9 | abs(rel - (k + 1) * step) < 1e-9
  r_of <- \(j) ifelse(j %% 2 == 0, s@radius, s@inner_radius)
  th1 <- a + k * step
  th2 <- a + (k + 1) * step
  ax <- r_of(k) * cospi(th1 / 180)
  ay <- r_of(k) * sinpi(th1 / 180)
  bx <- r_of(k + 1) * cospi(th2 / 180)
  by <- r_of(k + 1) * sinpi(th2 / 180)
  ux <- cospi(theta / 180)
  uy <- sinpi(theta / 180)
  ex <- bx - ax
  ey <- by - ay
  # center + t * u lies on the line through A and B
  t <- (ax * ey - ay * ex) / (ux * ey - uy * ex)
  list(
    x = s@center@x + t * ux,
    y = s@center@y + t * uy,
    edge = ifelse(at_vertex, NA_real_, atan2(ey, ex) * 180 / pi)
  )
}

ob_star_props <- list(
  ## primary ----
  primary = list(
    n = S7::new_property(S7::class_numeric, validator = \(value) {
      if (!all(value >= 2)) {
        "A star must have at least 2 points."
      }
    }),
    radius = S7::class_numeric,
    inner_radius = S7::new_property(S7::class_numeric, validator = \(value) {
      if (!all(value > 0)) {
        "`inner_radius` must be positive."
      }
    }),
    angle = ob_angle_or_character
  ),
  ## derived ----
  derived = list(
    area = S7::new_property(getter = \(self) {
      self@n * self@radius * self@inner_radius * sin(pi / self@n)
    }),
    bounding_box = S7::new_property(getter = \(self) {
      self@vertices@bounding_box
    }),
    circumscribed = S7::new_property(getter = \(self) {
      ob_circle(self@center, radius = self@radius, style = self@style)
    }),
    inscribed = S7::new_property(getter = \(self) {
      # the distance from the center to the line of each edge
      ob_circle(
        self@center,
        radius = self@radius *
          self@inner_radius *
          sin(pi / self@n) /
          self@side_length,
        style = self@style
      )
    }),
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    perimeter = S7::new_property(getter = \(self) {
      2 * self@n * self@side_length
    }),
    polygon = S7::new_property(getter = \(self) {
      ob_polygon(self@vertices, style = self@style)
    }),
    segment = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        v <- s@vertices
        m <- 2 * s@n
        ob_segment(v[seq(1, m)], v[c(seq(2, m), 1)], style = s@style)
      })
    }),
    side_length = S7::new_property(getter = \(self) {
      sqrt(
        self@radius^2 +
          self@inner_radius^2 -
          2 * self@radius * self@inner_radius * cos(pi / self@n)
      )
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
        n = self@n,
        radius = self@radius,
        inner_radius = self@inner_radius,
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
    tips = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        s@vertices[seq(1, 2 * s@n, by = 2)]
      })
    }),
    vertices = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        v <- star_vertex_polar(
          s@n,
          s@radius,
          s@inner_radius,
          c(s@angle) * 360
        )
        s@center + ob_polar(degree(v$theta), r = v$r, color = s@color)
      })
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
          ray <- star_ray(s, deg)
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
          ray <- star_ray(s, c(th) * 360)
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

#' The ob_star class
#'
#' A star with `n` points, drawn as a polygon whose vertices alternate
#' between its tips, on a circle of `radius`, and the notches between them,
#' on a circle of `inner_radius`. Like other shapes with a center, stars can
#' be placed, connected, moved, rotated, and rescaled, and their edges can be
#' found with `@point_at()` and [intersection()].
#' @export
#' @returns [`ob_star`] object
#' @param center point at the center of the star
#' @param n Number of points (at least 2)
#' @param radius Distance from the center to each tip
#' @param inner_radius Distance from the center to each notch between the
#'   tips. Defaults to the classic star, whose edges line up across the
#'   notches: `radius * cos(360 / n) / cos(180 / n)` (in degrees; about
#'   `0.382 * radius` for five points), or `radius / 3` when that is not
#'   positive (`n` of 4 or fewer).
#' @param angle Direction of the first tip. Defaults to 90 degrees, so that
#'   the star points up.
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
#' @param style Gets and sets the styles associated with [`ob_star`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each star
#' @prop bounding_box a rectangle that contains all the stars
#' @prop circumscribed The circle through the tips
#' @prop inscribed The largest circle inside the star, touching its edges
#' @prop length The number of stars in the [`ob_star`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop perimeter The length of each star's edge
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center
#' @prop polygon The stars as an [`ob_polygon`]
#' @prop segment The edges of the stars, as [`ob_segment`]s
#' @prop side_length The length of each edge, from a tip to a notch
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
#' @prop tips The tips of the stars ([`ob_point`])
#' @prop vertices The tips and notches of the stars, in order around each
#'   star ([`ob_point`])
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
#' s <- ob_star(
#'   center = ob_point(c(0, 3, 6), 0),
#'   n = c(5, 6, 8),
#'   inner_radius = c(0.382, 0.5, 0.7),
#'   fill = "gold",
#'   label = c("5", "6", "8")
#' )
#' ggdiagram(font_size = 16) +
#'   s +
#'   connect(s[1], s[2]) +
#'   connect(s[2], s[3])
#' @template properties
ob_star <- S7::new_class(
  name = "ob_star",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_star_props$primary,
    !!!ob_polygon_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_star_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_star_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    n = 5L,
    radius = 1,
    inner_radius = numeric(0),
    angle = 90,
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

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(x = x, y = y)
    }

    star_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(star_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      n = n,
      radius = radius,
      angle = c(angle)
    )
    if (length(inner_radius) == 0) {
      d$inner_radius <- d$radius * cos(turn(1 / d$n)) / cos(turn(.5 / d$n))
      d$inner_radius[d$inner_radius <= 0] <- d$radius[d$inner_radius <= 0] / 3
    } else {
      d$inner_radius <- rep_len(inner_radius, nrow(d))
    }
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_star"
    )

    # If there is one star but many labels, make one star per label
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
      n = d$n,
      radius = d$radius,
      inner_radius = d$inner_radius,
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

# Methods for stars ----

S7::method(get_tibble, ob_star) <- function(x) {
  d <- x@tibble |>
    dplyr::rename(x0 = "x", y0 = "y") |>
    dplyr::mutate(group = dplyr::row_number())
  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius_vertex = "vertex_radius")
  }
  d |>
    dplyr::mutate(
      v = purrr::pmap(
        list(.data$n, .data$radius, .data$inner_radius, .data$angle),
        \(nn, rr, ii, aa) {
          v <- star_vertex_polar(nn, rr, ii, aa)
          tibble::tibble(
            dx = cospi(v$theta / 180) * v$r,
            dy = sinpi(v$theta / 180) * v$r
          )
        }
      )
    ) |>
    tidyr::unnest("v") |>
    dplyr::mutate(x = .data$x0 + .data$dx, y = .data$y0 + .data$dy) |>
    dplyr::select(
      -"x0",
      -"y0",
      -"dx",
      -"dy",
      -"n",
      -"radius",
      -"inner_radius",
      -"angle"
    ) |>
    dplyr::rename_with(\(nm) sub("^radius_vertex$", "radius", nm))
}

S7::method(get_tibble_defaults, ob_star) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_star) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label, label_shape = x))
  }
  gp
}

S7::method(str, ob_star) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("center", "n", "radius", "inner_radius", "angle")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_star) <- function(x, i, j) {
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
    data2shape(ob_star)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of stars ----

S7::method(ob_array, ob_star) <- function(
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
  rlang::inject(ob_star(
    !!!array_args(
      list(
        center = sa$p_center,
        n = x@n,
        radius = x@radius,
        inner_radius = x@inner_radius,
        angle = x@angle,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    )
  ))
}
