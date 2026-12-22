# ob_block_arrow ----

# Geometry of block arrows ----

#' The vertices of one block arrow, relative to its center, pointing east
#'
#' The arrow runs `width` from tail to tip and is `height` across its head.
#' Each head is `head_length` long; the shaft between is `shaft_height`
#' across. Vertices go counterclockwise: from the bottom of the tail for one
#' head, from the left tip for two.
#' @returns a list of `dx` and `dy`
#' @keywords internal
#' @noRd
block_arrow_offsets <- function(width, height, head_length, shaft_height,
                                heads) {
  w <- width / 2
  hh <- height / 2
  s <- shaft_height / 2
  n <- w - head_length
  if (heads == 1) {
    list(
      dx = c(-w, n, n, w, n, n, -w),
      dy = c(-s, -s, -hh, 0, hh, s, s)
    )
  } else {
    list(
      dx = c(-w, -n, -n, n, n, w, n, n, -n, -n),
      dy = c(0, -hh, -s, -s, -hh, 0, hh, s, s, hh)
    )
  }
}

#' The vertices of block arrows, turned about their centers
#' @returns a list with one element per arrow, each a list of `x` and `y`
#' @keywords internal
#' @noRd
block_arrow_corners <- function(cx, cy, width, height, head_length,
                                shaft_height, heads, angle) {
  purrr::pmap(
    list(cx, cy, width, height, head_length, shaft_height, heads, angle),
    \(x0, y0, w, h, hl, sh, k, a) {
      o <- block_arrow_offsets(w, h, hl, sh, k)
      ca <- cospi(a / 180)
      sa <- sinpi(a / 180)
      list(
        x = x0 + o$dx * ca - o$dy * sa,
        y = y0 + o$dx * sa + o$dy * ca
      )
    }
  )
}

#' Corners of each block arrow from its properties
#' @keywords internal
#' @noRd
block_arrow_corners_of <- function(self) {
  block_arrow_corners(
    self@center@x,
    self@center@y,
    self@width,
    self@height,
    self@head_length,
    self@shaft_height,
    self@heads,
    c(self@angle) * 360
  )
}

#' Check the geometry of block arrows
#' @keywords internal
#' @noRd
block_arrow_check <- function(width, height, head_length, shaft_height,
                              heads, call = rlang::caller_env()) {
  if (!all(heads %in% c(1, 2))) {
    cli::cli_abort("{.arg heads} must be 1 or 2.", call = call)
  }
  if (any(width <= 0) || any(height <= 0) || any(head_length <= 0) ||
    any(shaft_height <= 0)) {
    cli::cli_abort(
      "{.arg width}, {.arg height}, {.arg head_length}, and {.arg shaft_height} must be positive.",
      call = call
    )
  }
  if (any(shaft_height > height + 1e-12)) {
    cli::cli_abort(
      "{.arg shaft_height} must not be more than {.arg height}, the height of the head.",
      call = call
    )
  }
  if (any(heads * head_length > width + 1e-12)) {
    cli::cli_abort(
      c(
        "The heads of a block arrow are longer than the arrow.",
        i = "Make {.arg width} longer or {.arg head_length} shorter."
      ),
      call = call
    )
  }
  invisible(TRUE)
}

ob_block_arrow_props <- list(
  ## primary ----
  primary = list(
    width = S7::class_numeric,
    height = S7::class_numeric,
    head_length = S7::class_numeric,
    shaft_height = S7::class_numeric,
    angle = ob_angle_or_character,
    heads = S7::class_numeric
  ),
  ## derived ----
  derived = list(
    area = S7::new_property(getter = \(self) {
      (self@width - self@heads * self@head_length) * self@shaft_height +
        self@heads * self@head_length * self@height / 2
    }),
    bounding_box = S7::new_property(getter = \(self) {
      self@vertices@bounding_box
    }),
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    perimeter = S7::new_property(getter = \(self) {
      vapply(
        block_arrow_corners_of(self),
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
        head_length = self@head_length,
        shaft_height = self@shaft_height,
        angle = c(self@angle) * 360,
        heads = self@heads,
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
        v <- s@vertices
        if (s@heads == 1) v[4] else v[c(6, 1)]
      })
    }),
    vertices = S7::new_property(getter = \(self) {
      v <- block_arrow_corners_of(self)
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
        p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
          # an NA angle gives an NA point, as for circles and ellipses
          if (is.na(c(th))) {
            return(ob_point(NA_real_, NA_real_))
          }
          v <- s@vertices
          ray <- polygon_ray(s@center@x, s@center@y, v@x, v@y, c(th) * 360)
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

#' The ob_block_arrow class
#'
#' A block arrow: a shaft with a head at one end (`heads = 1`) or both
#' (`heads = 2`), drawn as a filled polygon, as TikZ's `single arrow` and
#' `double arrow` shapes. Before it is turned by `angle`, the arrow points
#' right and fills a box `width` long and `height` high, so block arrows
#' line up with rectangles of the same size. Its center is the middle of
#' that box. In flowcharts, block arrows show a flow or a step to the next
#' stage, and often hold a label. Like other shapes with a center, block
#' arrows can be placed, connected, moved, rotated, and rescaled, and their
#' edges can be found with `@point_at()` and [intersection()].
#'
#' `ob_double_arrow()` is `ob_block_arrow()` with `heads = 2`.
#' @export
#' @returns [`ob_block_arrow`] object
#' @param center point at the center of the arrow, the middle of its length
#' @param width Length of the arrow from tail to tip (from tip to tip with
#'   two heads), before it is turned
#' @param height Height of the head, across the arrow
#' @param head_length Length of each head, from its tip to where it meets
#'   the shaft. Defaults to `height / 2`, a right angle at the tip, as in
#'   TikZ. All heads together must fit in `width`.
#' @param shaft_height Height of the shaft, at most `height`. Defaults to
#'   `height / 2`.
#' @param angle Direction the arrow points, counterclockwise from the right
#'   (with two heads, the direction of the first). At 0 the arrow points
#'   right.
#' @param label A character, angle, or label object
#' @param heads Number of heads: 1 (the default) or 2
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
#' @param style Gets and sets the styles associated with [`ob_block_arrow`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each arrow
#' @prop bounding_box a rectangle that contains all the arrows
#' @prop length The number of arrows in the [`ob_block_arrow`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop perimeter The length of each arrow's edge
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center: the first point of the edge that a ray from the center
#'   meets
#' @prop polygon The arrows as an [`ob_polygon`]
#' @prop segment The sides of the arrows, as [`ob_segment`]s
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
#' @prop tips The tips of the arrows' heads ([`ob_point`]); with two heads,
#'   the tip in the direction of `angle` comes first
#' @prop vertices The corners of the arrows ([`ob_point`]), counterclockwise:
#'   seven for one head, from the bottom of the tail; ten for two heads, from
#'   the tip opposite `angle`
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
#' plan <- ob_rectangle(
#'   center = ob_point(0, 0),
#'   width = 2,
#'   height = 1,
#'   label = "Plan",
#'   color = "black"
#' )
#' step <- ob_block_arrow(
#'   center = ob_point(2.5, 0),
#'   width = 2,
#'   height = 1,
#'   label = "then",
#'   fill = "#DEEFEC",
#'   color = "black"
#' )
#' act <- ob_rectangle(
#'   center = ob_point(5, 0),
#'   width = 2,
#'   height = 1,
#'   label = "Act",
#'   color = "black"
#' )
#' both <- ob_double_arrow(
#'   center = ob_point(2.5, -1.5),
#'   width = 3,
#'   height = 0.6,
#'   fill = "#FFF2E8",
#'   color = "black"
#' )
#' ggdiagram(font_size = 14) +
#'   plan +
#'   step +
#'   act +
#'   both
#' @template properties
ob_block_arrow <- S7::new_class(
  name = "ob_block_arrow",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_block_arrow_props$primary,
    !!!ob_polygon_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_block_arrow_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_block_arrow_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 2,
    height = 1,
    head_length = numeric(0),
    shaft_height = numeric(0),
    angle = 0,
    label = character(0),
    heads = 1,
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

    ba_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(ba_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      angle = c(angle),
      heads = heads
    )
    d$head_length <- if (length(head_length) == 0) {
      d$height / 2
    } else {
      rep_len(head_length, nrow(d))
    }
    d$shaft_height <- if (length(shaft_height) == 0) {
      d$height / 2
    } else {
      rep_len(shaft_height, nrow(d))
    }
    block_arrow_check(d$width, d$height, d$head_length, d$shaft_height, d$heads)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_block_arrow"
    )

    # If there is one arrow but many labels, make one per label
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
      head_length = d$head_length,
      shaft_height = d$shaft_height,
      angle = turn(d$angle),
      heads = d$heads,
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

#' ob_double_arrow
#' @rdname ob_block_arrow
#' @export
ob_double_arrow <- redefault(ob_block_arrow, heads = 2)

# Methods for block arrows ----

S7::method(get_tibble, ob_block_arrow) <- function(x) {
  d <- x@tibble |>
    dplyr::rename(x0 = "x", y0 = "y") |>
    dplyr::mutate(group = dplyr::row_number())
  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius_vertex = "vertex_radius")
  }
  v <- block_arrow_corners(
    d$x0,
    d$y0,
    d$width,
    d$height,
    d$head_length,
    d$shaft_height,
    d$heads,
    d$angle
  )
  d |>
    dplyr::mutate(
      v = lapply(v, \(vv) tibble::tibble(x = vv$x, y = vv$y))
    ) |>
    dplyr::select(
      -"x0",
      -"y0",
      -"width",
      -"height",
      -"head_length",
      -"shaft_height",
      -"angle",
      -"heads"
    ) |>
    tidyr::unnest("v") |>
    dplyr::rename_with(\(nm) sub("^radius_vertex$", "radius", nm))
}

S7::method(get_tibble_defaults, ob_block_arrow) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  ) |>
    default_outline()
}

S7::method(as.geom, ob_block_arrow) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label, label_shape = x))
  }
  gp
}

S7::method(str, ob_block_arrow) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c(
      "center",
      "width",
      "height",
      "head_length",
      "shaft_height",
      "angle",
      "heads"
    )
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_block_arrow) <- function(x, i, j) {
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
    data2shape(ob_block_arrow)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of block arrows ----

S7::method(ob_array, ob_block_arrow) <- function(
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
  rlang::inject(ob_block_arrow(
    !!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        height = x@height,
        head_length = x@head_length,
        shaft_height = x@shaft_height,
        angle = x@angle,
        heads = x@heads,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    )
  ))
}
