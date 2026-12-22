# ob_callout ----

# Geometry of callouts ----

#' The outline of one callout, relative to its center, before rotation
#'
#' The body is a rectangle (`width` by `height`, its corners rounded with
#' radius `r`) or the ellipse in that box. The pointer leaves the body where
#' the line from the center to the tip (`px`, `py`) crosses its edge, with a
#' base `pointer_width` wide, kept within the straight part of the side it
#' leaves from. A tip inside the body draws no pointer. Vertices go
#' counterclockwise.
#'
#' Corners are rounded here rather than by `ggforce::geom_shape()`, which
#' rounds by shrinking a polygon and growing it back, and so would erase a
#' pointer narrower than twice the radius.
#' @returns a list of `dx` and `dy`
#' @keywords internal
#' @noRd
callout_offsets <- function(width, height, px, py, pointer_width, type, n,
                            r = 0) {
  a <- width / 2
  b <- height / 2
  w2 <- pointer_width / 2
  if (type == "ellipse") {
    if ((px / a)^2 + (py / b)^2 <= 1) {
      t <- seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
      return(list(dx = a * cos(t), dy = b * sin(t)))
    }
    # the parameter where the line to the tip leaves the ellipse, and half
    # the base as a parameter step, from the speed of the ellipse there
    t0 <- atan2(py / b, px / a)
    speed <- sqrt(a^2 * sin(t0)^2 + b^2 * cos(t0)^2)
    delta <- min(w2 / speed, pi / 3)
    t <- seq(t0 + delta, t0 + 2 * pi - delta, length.out = n)
    return(list(dx = c(a * cos(t), px), dy = c(b * sin(t), py)))
  }
  r <- min(max(r, 0), a, b)
  inside_body <- abs(px) <= a && abs(py) <= b
  side <- "none"
  if (!inside_body) {
    # the side the line to the tip leaves from
    tx <- if (px == 0) Inf else a / abs(px)
    ty <- if (py == 0) Inf else b / abs(py)
    ex <- min(tx, ty) * px
    ey <- min(tx, ty) * py
    side <- if (tx < ty) {
      if (px > 0) "right" else "left"
    } else {
      if (py > 0) "top" else "bottom"
    }
    # the base, kept within the straight part of its side
    half <- (if (side %in% c("top", "bottom")) a else b) - r
    w2 <- max(min(w2, half), 0)
    along <- if (side %in% c("top", "bottom")) ex else ey
    cc <- min(max(along, -half + w2), half - w2)
  }
  # quarter circles at the corners, from angle `from` (degrees)
  arc <- \(x0, y0, from) {
    if (r == 0) {
      return(list(x = x0, y = y0))
    }
    th <- seq(from, from + 90, length.out = 9) * pi / 180
    list(x = x0 + r * cos(th), y = y0 + r * sin(th))
  }
  pieces <- list(
    arc(-a + r, -b + r, 180),
    if (side == "bottom") list(x = c(cc - w2, px, cc + w2), y = c(-b, py, -b)),
    arc(a - r, -b + r, 270),
    if (side == "right") list(x = c(a, px, a), y = c(cc - w2, py, cc + w2)),
    arc(a - r, b - r, 0),
    if (side == "top") list(x = c(cc + w2, px, cc - w2), y = c(b, py, b)),
    arc(-a + r, b - r, 90),
    if (side == "left") list(x = c(-a, px, -a), y = c(cc + w2, py, cc - w2))
  )
  pieces <- pieces[!vapply(pieces, is.null, logical(1))]
  dx <- unlist(lapply(pieces, `[[`, "x"))
  dy <- unlist(lapply(pieces, `[[`, "y"))
  # a base that reaches a corner would repeat a point
  same <- \(i, j) abs(dx[i] - dx[j]) < 1e-12 & abs(dy[i] - dy[j]) < 1e-12
  m <- length(dx)
  keep <- !c(FALSE, same(seq(2, m), seq(1, m - 1)))
  keep[m] <- keep[m] && !same(m, 1)
  list(dx = dx[keep], dy = dy[keep])
}

#' The outlines of callouts, turned about their centers
#' @returns a list with one element per callout, each a list of `x` and `y`
#' @keywords internal
#' @noRd
callout_corners <- function(cx, cy, width, height, xend, yend, pointer_width,
                            angle, type, n, vertex_radius = 0) {
  if (length(vertex_radius) == 0) {
    vertex_radius <- 0
  }
  purrr::pmap(
    list(
      cx, cy, width, height, xend, yend, pointer_width, angle, type, n,
      vertex_radius
    ),
    \(x0, y0, w, h, x1, y1, pw, ang, sh, nn, vr) {
      ca <- cospi(ang / 180)
      sa <- sinpi(ang / 180)
      # the tip in the callout's own frame
      px <- (x1 - x0) * ca + (y1 - y0) * sa
      py <- -(x1 - x0) * sa + (y1 - y0) * ca
      o <- callout_offsets(w, h, px, py, pw, sh, nn, vr)
      list(
        x = x0 + o$dx * ca - o$dy * sa,
        y = y0 + o$dx * sa + o$dy * ca
      )
    }
  )
}

#' Outlines of each callout from its properties
#' @keywords internal
#' @noRd
callout_corners_of <- function(self) {
  callout_corners(
    self@center@x,
    self@center@y,
    self@width,
    self@height,
    self@pointer@x,
    self@pointer@y,
    self@pointer_width,
    c(self@angle) * 360,
    self@type,
    self@n,
    self@vertex_radius
  )
}

#' Check the geometry of callouts
#' @keywords internal
#' @noRd
callout_check <- function(width, height, pointer_width, n,
                          call = rlang::caller_env()) {
  if (any(width <= 0) || any(height <= 0) || any(pointer_width <= 0)) {
    cli::cli_abort(
      "{.arg width}, {.arg height}, and {.arg pointer_width} must be positive.",
      call = call
    )
  }
  if (any(n < 3)) {
    cli::cli_abort("{.arg n} must be at least 3.", call = call)
  }
  invisible(TRUE)
}

#' Check the shapes of callouts, one or more of the choices
#' @keywords internal
#' @noRd
callout_type <- function(type, call = rlang::caller_env()) {
  choices <- c("rectangle", "ellipse")
  for (s in unique(type)) {
    rlang::arg_match(s, choices, error_arg = "type", error_call = call)
  }
  type
}

ob_callout_props <- list(
  ## primary ----
  primary = list(
    width = S7::class_numeric,
    height = S7::class_numeric,
    pointer = ob_point,
    pointer_width = S7::class_numeric,
    angle = ob_angle_or_character
  ),
  ## extra ----
  extra = list(
    label = label_or_character_or_angle,
    type = S7::class_character,
    n = S7::class_numeric,
    vertex_radius = ob_polygon_props$extra$vertex_radius
  ),
  ## derived ----
  derived = list(
    area = S7::new_property(getter = \(self) {
      vapply(
        callout_corners_of(self),
        \(v) {
          abs(sum(v$x * c(v$y[-1], v$y[1]) - c(v$x[-1], v$x[1]) * v$y)) / 2
        },
        numeric(1)
      )
    }),
    bounding_box = S7::new_property(getter = \(self) {
      self@vertices@bounding_box
    }),
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    perimeter = S7::new_property(getter = \(self) {
      vapply(
        callout_corners_of(self),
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
        xend = self@pointer@x,
        yend = self@pointer@y,
        pointer_width = self@pointer_width,
        angle = c(self@angle) * 360,
        type = self@type,
        n = self@n,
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
    vertices = S7::new_property(getter = \(self) {
      v <- callout_corners_of(self)
      ob_point(
        unlist(lapply(v, `[[`, "x")),
        unlist(lapply(v, `[[`, "y"))
      )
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

#' The ob_callout class
#'
#' A callout: a box or an ellipse with a pointer to what it is about, as a
#' speech bubble or a note on a diagram (TikZ's `rectangle callout` and
#' `ellipse callout`, with an absolute pointer). The body is `width` wide and
#' `height` high before it is turned by `angle`. The pointer's tip is the
#' point `pointer`; its base, `pointer_width` wide, sits where the line from
#' the center to the tip crosses the body's edge, kept within that side. A
#' tip inside the body draws no pointer.
#'
#' The tip is a point of the diagram, not of the callout: `nudge()`,
#' `rotate()`, `rescale()`, `reflect()`, and `stretch()` move it with the
#' body, but `place()` and `ob_array()` move only the body, so the tip stays
#' on what it points at. Like other shapes with a center, callouts can be
#' connected, and their edges can be found with `@point_at()` and
#' [intersection()].
#' @export
#' @returns [`ob_callout`] object
#' @param center point at the center of the body
#' @param width,height Width and height of the body, before it is turned
#' @param pointer The tip of the pointer ([`ob_point`]). Defaults to a point
#'   below the body, left of its middle: `width / 4` left of the center and
#'   `height` below it (turned with the body).
#' @param pointer_width Width of the pointer where it meets the body.
#'   Defaults to a third of the shorter of `width` and `height`.
#' @param angle Rotation of the body, counterclockwise
#' @param label A character, angle, or label object
#' @param type The body: `"rectangle"` (the default) or `"ellipse"`
#' @param n Number of points used to draw an ellipse's edge (default 100)
#' @param vertex_radius Radius of the rectangle's corners, a number in plot
#'   units (not a [grid::unit()], unlike other shapes). Only the four
#'   corners of the body are rounded; the pointer stays sharp. Ignored for
#'   ellipses.
#' @param x x-coordinate of center point. If specified, overrides
#'   x-coordinate of `@center`.
#' @param y y-coordinate of center point. If specified, overrides
#'   y-coordinate of `@center`.
#' @param xend x-coordinate of the pointer's tip. If specified, overrides
#'   x-coordinate of `pointer`.
#' @param yend y-coordinate of the pointer's tip. If specified, overrides
#'   y-coordinate of `pointer`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with [`ob_callout`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each callout, its pointer included
#' @prop bounding_box a rectangle that contains all the callouts
#' @prop length The number of callouts in the [`ob_callout`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop perimeter The length of each callout's edge
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center
#' @prop polygon The callouts as an [`ob_polygon`]
#' @prop segment The sides of the callouts, as [`ob_segment`]s
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
#' @prop vertices The corners of the callouts ([`ob_point`]),
#'   counterclockwise, the tip among them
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
#' node <- ob_circle(ob_point(0, 0), radius = 0.6, label = "X", color = "black")
#' note <- ob_callout(
#'   center = ob_point(2.5, 1.5),
#'   width = 2.4,
#'   height = 1,
#'   pointer = node@point_at(30),
#'   label = "Observed",
#'   vertex_radius = 0.15,
#'   fill = "#FFF2E8",
#'   color = "black"
#' )
#' thought <- ob_callout(
#'   center = ob_point(-2.5, 1.5),
#'   width = 2.4,
#'   height = 1.2,
#'   pointer = node@point_at(150),
#'   type = "ellipse",
#'   label = "Measured?",
#'   fill = "#DEEFEC",
#'   color = "black"
#' )
#' ggdiagram(font_size = 14) +
#'   node +
#'   note +
#'   thought
#' @template properties
ob_callout <- S7::new_class(
  name = "ob_callout",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_callout_props$primary,
    !!!ob_callout_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_callout_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_callout_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 2,
    height = 1,
    pointer = NULL,
    pointer_width = numeric(0),
    angle = 0,
    label = character(0),
    type = c("rectangle", "ellipse"),
    n = 100,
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
    xend = numeric(0),
    yend = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, ob_polygon_styles)
    id <- as.character(id)
    # the default is the first choice; several shapes come from bind()
    if (missing(type)) {
      type <- "rectangle"
    }
    type <- callout_type(type)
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

    co_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(co_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      angle = c(angle),
      type = type,
      n = n
    )
    k <- nrow(d)
    if (length(xend) > 0 || length(yend) > 0) {
      pointer <- ob_point(
        if (length(xend) > 0) xend else pointer@x,
        if (length(yend) > 0) yend else pointer@y
      )
    }
    if (is.null(pointer)) {
      # below the body, left of its middle, turned with it
      th <- d$angle * 360
      ox <- -d$width / 4
      oy <- -d$height
      pointer <- ob_point(
        d$x + ox * cospi(th / 180) - oy * sinpi(th / 180),
        d$y + ox * sinpi(th / 180) + oy * cospi(th / 180)
      )
    }
    d$xend <- rep_len(pointer@x, k)
    d$yend <- rep_len(pointer@y, k)
    d$pointer_width <- if (length(pointer_width) == 0) {
      pmin(d$width, d$height) / 3
    } else {
      rep_len(pointer_width, k)
    }
    callout_check(d$width, d$height, d$pointer_width, d$n)
    if (inherits(vertex_radius, "unit")) {
      cli::cli_abort(
        c(
          "A callout's {.arg vertex_radius} must be a number, in plot units.",
          i = "Its corners are rounded in its outline, so that its pointer is kept."
        )
      )
    }
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_callout"
    )

    # If there is one callout but many labels, make one per label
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
      pointer = ob_point(d$xend, d$yend),
      pointer_width = d$pointer_width,
      angle = turn(d$angle),
      label = label,
      type = d$type,
      n = d$n,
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

# Methods for callouts ----

S7::method(get_tibble, ob_callout) <- function(x) {
  # corners are rounded in the outline itself (see callout_offsets())
  d <- x@tibble |>
    dplyr::rename(x0 = "x", y0 = "y") |>
    dplyr::mutate(group = dplyr::row_number()) |>
    dplyr::select(-dplyr::any_of("vertex_radius"))
  v <- callout_corners_of(x)
  d |>
    dplyr::mutate(
      v = lapply(v, \(vv) tibble::tibble(x = vv$x, y = vv$y))
    ) |>
    dplyr::select(
      -"x0",
      -"y0",
      -"width",
      -"height",
      -"xend",
      -"yend",
      -"pointer_width",
      -"angle",
      -"type",
      -"n"
    ) |>
    tidyr::unnest("v")
}

S7::method(get_tibble_defaults, ob_callout) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_callout) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label))
  }
  gp
}

S7::method(str, ob_callout) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c(
      "center",
      "width",
      "height",
      "pointer",
      "pointer_width",
      "angle",
      "type"
    )
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_callout) <- function(x, i, j) {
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
    data2shape(ob_callout)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of callouts ----

S7::method(ob_array, ob_callout) <- function(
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
  rlang::inject(ob_callout(
    !!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        height = x@height,
        pointer = x@pointer,
        pointer_width = x@pointer_width,
        angle = x@angle,
        type = x@type,
        n = x@n,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    )
  ))
}
