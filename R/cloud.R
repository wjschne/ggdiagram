# ob_cloud ----

# Shapes drawn from an outline ----

#' Properties of a shape drawn as one outline per shape
#'
#' Clouds and callouts are polygons worked out from their properties.
#' `corners_of(self)` gives a list with one element per shape, each with the
#' outline's `x` and `y`, counterclockwise. Edges are found by casting rays
#' from the center (`polygon_ray()`).
#' @returns a list of `derived` and `funs` properties
#' @keywords internal
#' @noRd
outline_props <- function(corners_of) {
  list(
    derived = list(
      area = S7::new_property(getter = \(self) {
        vapply(
          corners_of(self),
          \(v) {
            abs(sum(v$x * c(v$y[-1], v$y[1]) - c(v$x[-1], v$x[1]) * v$y)) / 2
          },
          numeric(1)
        )
      }),
      bounding_box = S7::new_property(getter = \(self) {
        self@vertices@bounding_box
      }),
      perimeter = S7::new_property(getter = \(self) {
        vapply(
          corners_of(self),
          \(v) {
            sum(sqrt(
              (c(v$x[-1], v$x[1]) - v$x)^2 + (c(v$y[-1], v$y[1]) - v$y)^2
            ))
          },
          numeric(1)
        )
      }),
      polygon = S7::new_property(getter = \(self) {
        map_ob(self, \(s) ob_polygon(s@vertices, style = s@style))
      }),
      segment = S7::new_property(getter = \(self) {
        map_ob(self, \(s) {
          v <- s@vertices
          m <- v@length
          ob_segment(v[seq(1, m)], v[c(seq(2, m), 1)], style = s@style)
        })
      }),
      vertices = S7::new_property(getter = \(self) {
        v <- corners_of(self)
        ob_point(
          unlist(lapply(v, `[[`, "x")),
          unlist(lapply(v, `[[`, "y"))
        )
      })
    ),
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
            v <- s@vertices
            ray <- polygon_ray(s@center@x, s@center@y, v@x, v@y, deg)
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
          if (self@length == 1) {
            v <- self@vertices
            deg <- c(theta) * 360
            ray <- polygon_ray(
              self@center@x,
              self@center@y,
              v@x,
              v@y,
              ifelse(is.na(deg), 0, deg)
            )
            p <- ob_point(
              ifelse(is.na(deg), NA_real_, ray$x),
              ifelse(is.na(deg), NA_real_, ray$y)
            )
          } else {
            p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
              s@point_at(th)
            }) |>
              bind()
          }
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
}

#' A style property for shapes with polygon styles
#' @keywords internal
#' @noRd
polygon_style_prop <- function() {
  S7::new_property(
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
  )
}

# Geometry of clouds ----

#' The puffs of a cloud around an ellipse, relative to its center
#'
#' Puffs are circular arcs of `puff_arc` degrees, bulging out between points
#' spaced evenly (by length) around the ellipse with half-axes `a` and
#' `b`. One puff is centered on the positive x-axis, so the cloud is
#' symmetric about it.
#' @returns a list of `dx` and `dy`, counterclockwise
#' @keywords internal
#' @noRd
cloud_ring <- function(a, b, puffs, puff_arc, m = 12) {
  # equal lengths of the ellipse between the puffs' ends
  tt <- seq(0, 2 * pi, length.out = 721)
  len <- c(0, cumsum(sqrt(diff(a * cos(tt))^2 + diff(b * sin(tt))^2)))
  t <- stats::approx(len, tt, (seq_len(puffs) - 0.5) * max(len) / puffs)$y
  px <- a * cos(t)
  py <- b * sin(t)
  qx <- c(px[-1], px[1])
  qy <- c(py[-1], py[1])
  phi <- puff_arc * pi / 180
  chord <- sqrt((qx - px)^2 + (qy - py)^2)
  r <- chord / (2 * sin(phi / 2))
  d <- r * cos(phi / 2)
  # outward normal of each chord, and the center of its arc
  nx <- (qy - py) / chord
  ny <- -(qx - px) / chord
  cx <- (px + qx) / 2 - nx * d
  cy <- (py + qy) / 2 - ny * d
  steps <- seq(0, phi, length.out = m + 1)[-(m + 1)]
  dx <- numeric(0)
  dy <- numeric(0)
  for (i in seq_len(puffs)) {
    a0 <- atan2(py[i] - cy[i], px[i] - cx[i])
    dx <- c(dx, cx[i] + r[i] * cos(a0 + steps))
    dy <- c(dy, cy[i] + r[i] * sin(a0 + steps))
  }
  list(dx = dx, dy = dy)
}

#' The outline of one cloud, relative to its center, before rotation
#'
#' The ellipse the puffs sit on is shrunk until the cloud is `width` wide
#' and `height` high, and the cloud is centered in that box.
#' @returns a list of `dx` and `dy`, counterclockwise
#' @keywords internal
#' @noRd
cloud_offsets <- function(width, height, puffs, puff_arc) {
  a <- width / 2
  b <- height / 2
  for (i in seq_len(50)) {
    o <- cloud_ring(a, b, puffs, puff_arc)
    ex <- (max(o$dx) - min(o$dx)) / 2
    ey <- (max(o$dy) - min(o$dy)) / 2
    if (abs(ex - width / 2) < 1e-10 && abs(ey - height / 2) < 1e-10) {
      break
    }
    a <- max(a * width / 2 / ex, 1e-9)
    b <- max(b * height / 2 / ey, 1e-9)
  }
  list(
    dx = o$dx - (max(o$dx) + min(o$dx)) / 2,
    dy = o$dy - (max(o$dy) + min(o$dy)) / 2
  )
}

#' Outlines of each cloud from its properties
#' @keywords internal
#' @noRd
cloud_corners_of <- function(self) {
  purrr::pmap(
    list(
      self@center@x,
      self@center@y,
      self@width,
      self@height,
      self@puffs,
      self@puff_arc,
      c(self@angle) * 360
    ),
    \(x0, y0, w, h, pf, pa, ang) {
      o <- cloud_offsets(w, h, pf, pa)
      ca <- cospi(ang / 180)
      sa <- sinpi(ang / 180)
      list(
        x = x0 + o$dx * ca - o$dy * sa,
        y = y0 + o$dx * sa + o$dy * ca
      )
    }
  )
}

#' Check the geometry of clouds
#' @keywords internal
#' @noRd
cloud_check <- function(width, height, puffs, puff_arc,
                        call = rlang::caller_env()) {
  if (any(width <= 0) || any(height <= 0)) {
    cli::cli_abort(
      "{.arg width} and {.arg height} must be positive.",
      call = call
    )
  }
  if (any(puffs < 3) || any(puffs != round(puffs))) {
    cli::cli_abort("{.arg puffs} must be a whole number, at least 3.", call = call)
  }
  if (any(puff_arc <= 0) || any(puff_arc >= 360)) {
    cli::cli_abort(
      "{.arg puff_arc} must be more than 0 and less than 360 degrees.",
      call = call
    )
  }
  invisible(TRUE)
}

cloud_outline <- outline_props(cloud_corners_of)

ob_cloud_props <- list(
  ## primary ----
  primary = list(
    width = S7::class_numeric,
    height = S7::class_numeric,
    puffs = S7::class_numeric,
    puff_arc = S7::class_numeric,
    angle = ob_angle_or_character
  ),
  ## extra ----
  extra = list(
    label = label_or_character_or_angle
  ),
  ## derived ----
  derived = rlang::list2(
    !!!cloud_outline$derived,
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    style = polygon_style_prop(),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        width = self@width,
        height = self@height,
        puffs = self@puffs,
        puff_arc = self@puff_arc,
        angle = c(self@angle) * 360,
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
  ## functions ----
  funs = cloud_outline$funs
)

#' The ob_cloud class
#'
#' A cloud: puffs around an ellipse, as TikZ's `cloud` shape, for ideas,
#' networks, or anything vague. The cloud fits a box `width` wide and
#' `height` high before it is turned by `angle`. Each of its `puffs` is a
#' circular arc of `puff_arc` degrees, bulging out between points spaced
#' evenly around an ellipse; larger arcs make rounder puffs. One puff is
#' centered on the right (at `angle`), and the cloud is symmetric about the
#' line through it.
#'
#' Like other shapes with a center, clouds can be connected, and their edges
#' can be found with `@point_at()` and [intersection()]. For a cloud with a
#' trail of bubbles to a point, see [ob_callout()] with `type = "cloud"`.
#' @export
#' @returns [`ob_cloud`] object
#' @param center point at the center
#' @param width,height Width and height of the cloud, before it is turned
#' @param puffs Number of puffs (default 10)
#' @param puff_arc Degrees of arc in each puff, more than 0 and less than
#'   360 (default 135). Larger arcs make rounder puffs; well over 180,
#'   neighboring puffs overlap.
#' @param angle Rotation of the cloud, counterclockwise
#' @param label A character, angle, or label object
#' @param x x-coordinate of center point. If specified, overrides
#'   x-coordinate of `@center`.
#' @param y y-coordinate of center point. If specified, overrides
#'   y-coordinate of `@center`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with [`ob_cloud`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each cloud
#' @prop bounding_box a rectangle that contains all the clouds
#' @prop length The number of clouds in the [`ob_cloud`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop perimeter The length of each cloud's edge
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center
#' @prop polygon The clouds as an [`ob_polygon`]
#' @prop segment The sides of the clouds' outlines, as [`ob_segment`]s
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
#' @prop vertices The points of the clouds' outlines ([`ob_point`]),
#'   counterclockwise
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
#' internet <- ob_cloud(
#'   width = 3,
#'   height = 1.6,
#'   label = "Internet",
#'   fill = "#DEEFEC",
#'   color = "black"
#' )
#' server <- ob_rectangle(
#'   ob_point(4, 0),
#'   width = 1.6,
#'   height = 0.8,
#'   label = "Server",
#'   color = "black"
#' )
#' ggdiagram(font_size = 14) +
#'   internet +
#'   server +
#'   connect(internet, server, resect = 1) +
#'   ob_cloud(
#'     ob_point(-4, 0),
#'     width = 2.2,
#'     height = 1.4,
#'     puffs = 8,
#'     puff_arc = 160,
#'     label = "Idea",
#'     fill = "#FFF2E8",
#'     color = "black"
#'   )
#' @template properties
ob_cloud <- S7::new_class(
  name = "ob_cloud",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_cloud_props$primary,
    !!!ob_cloud_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_cloud_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_cloud_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 2,
    height = 1,
    puffs = 10,
    puff_arc = 135,
    angle = 0,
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

    cl_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(cl_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      puffs = puffs,
      puff_arc = puff_arc,
      angle = c(angle)
    )
    cloud_check(d$width, d$height, d$puffs, d$puff_arc)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_cloud"
    )

    # If there is one cloud but many labels, make one per label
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
      puffs = d$puffs,
      puff_arc = d$puff_arc,
      angle = turn(d$angle),
      label = label,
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

# Methods for clouds ----

S7::method(get_tibble, ob_cloud) <- function(x) {
  d <- x@tibble |>
    dplyr::mutate(group = dplyr::row_number())
  v <- cloud_corners_of(x)
  d |>
    dplyr::mutate(
      v = lapply(v, \(vv) tibble::tibble(x = vv$x, y = vv$y))
    ) |>
    dplyr::select(
      -"x",
      -"y",
      -"width",
      -"height",
      -"puffs",
      -"puff_arc",
      -"angle"
    ) |>
    tidyr::unnest("v")
}

S7::method(get_tibble_defaults, ob_cloud) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  ) |>
    default_outline()
}

S7::method(as.geom, ob_cloud) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label, label_shape = x))
  }
  gp
}

S7::method(str, ob_cloud) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("center", "width", "height", "puffs", "puff_arc", "angle")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_cloud) <- function(x, i, j) {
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
    data2shape(ob_cloud)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of clouds ----

S7::method(ob_array, ob_cloud) <- function(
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
  rlang::inject(ob_cloud(
    !!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        height = x@height,
        puffs = x@puffs,
        puff_arc = x@puff_arc,
        angle = x@angle,
        style = x@style
      ),
      sa$dots
    )
  ))
}
