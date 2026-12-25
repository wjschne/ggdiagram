ob_polygon_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow"
)

ob_polygon_aesthetics <- class_aesthetics_list(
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
    "label",
    "id"
  ),
  inherit.aes = FALSE,
  style = ob_polygon_styles
)

ob_polygon_props <- list(
  # primary ----
  primary = list(
    p = S7::new_property(
      class = point_or_list,
      setter = path_props$primary$p$setter,
      validator = function(value) {
        if (inherits(value, "list")) {
          allsameclass(value, "ob_point")
        }

        if (S7::S7_inherits(value, ob_point)) {
          value <- list(value) # nocov
        }

        chk_points <- purrr::imap_chr(value, \(x, idx) {
          if (x@length < 3) {
            paste0(
              "Group ",
              idx,
              " needs at least 3 points. It has ",
              x@length,
              ". "
            )
          } else {
            ""
          }
        }) |>
          paste0(collapse = "")
        if (nchar(chk_points) > 0) chk_points
      }
    )
  ),
  # extra ----
  extra = list(
    label = label_or_character_or_angle,
    vertex_radius = S7::new_property(
      class = class_numeric_or_unit,
      validator = function(value) {
        if (length(value) > 1) {
          "The vertex_radius property must be of length 1."
        }
      }
    )
  ),
  styles = ob_style@properties[ob_polygon_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- get_tibble(self) |>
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
    center = S7::new_property(ob_point, getter = function(self) {
      d <- get_tibble(self)
      gr <- dplyr::intersect(colnames(d), c("group", pt_styles))
      d <- dplyr::summarise(
        d,
        .by = dplyr::any_of(gr),
        x = mean(x, na.rm = TRUE),
        y = mean(y, na.rm = TRUE)
      ) |>
        dplyr::select(!"group")

      rlang::inject(ob_point(!!!d))
    }),
    length = S7::new_property(
      getter = function(self) {
        length(self@p)
      }
    ),
    segment = S7::new_property(getter = function(self) {
      self@p |>
        purrr::map(\(pp) {
          k <- pp@length
          ob_segment(pp[c(1:k, 1)])
        }) |>
        bind()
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
        self <- rlang::inject(set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      p <- self@p
      if (S7::S7_inherits(self@p, ob_point)) {
        p <- list(p) # nocov
      }
      d <- list(
        p = p,
        group = seq(1, length(p)),
        alpha = self@alpha,
        color = self@color,
        fill = self@fill,
        linewidth = self@linewidth,
        linetype = self@linetype,
        pattern = self@pattern,
        shade = self@shade,
        shadow = self@shadow,
        vertex_radius = self@vertex_radius,
        id = self@id
      )
      get_non_empty_tibble(d)
    })
  ),
  # functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    point_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), ...) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        map2_ob(self, theta, polygon_point_at) |>
          # styles given here (e.g., color = "red") are applied
          (\(p) rlang::inject(set_props(p, !!!rlang::list2(...))))()
      }
    })
  ),
  # info ----
  info = list(
    aesthetics = S7::new_property(
      getter = function(self) {
        ob_polygon_aesthetics
      }
    )
  )
)


# ob_polygon ----

#' The ob_polygon class
#'
#' A polygon is specified with an [`ob_point`] that contains at least 3 points, the start and the end. Any number of intermediate points are possible.
#'
#' If you wish to specify multiple polygons, you must supply a list of [`ob_point`] objects. When plotted, the ob_polygon function uses the [`ggforce::geom_shape`] function to create the geom.
#' @export
#' @returns ob_polygon object
#' @param p [`ob_point`] or list of [`ob_point`] objects
#' @param label A character, angle, or [`ob_label`] object
#' @param vertex_radius A numeric or unit vector of length one, specifying the corner radius. A number is in plot units, as for the radius of a circle (it is scaled to the panel width, so it is exact when the axes have the same scale, as with `coord_equal()`); a [grid::unit()] such as `grid::unit(3, "mm")` is used as given. A radius too large for the shape is reduced to the largest that fits.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with polygons
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop bounding_box a rectangle that contains all the polygons
#' @prop geom A function that returns the output of [`ggforce::geom_shape`]
#' @prop length The number of polygons in the ob_polygon object
#' @prop point_at A function that finds a point on the polygon at the specified angle.
#' @prop segment The segments of each polygon
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by [`ggforce::geom_shape`].
#' @prop center Points at the centroids of each polygon
#' @inherit ob_style params
#' @examples
#' tri <- ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), fill = "gold", label = "T")
#' ggdiagram() + tri
#' # With rounded corners
#' ggdiagram() +
#'   ob_polygon(tri@p, fill = "gold", vertex_radius = grid::unit(3, "mm"))
#' # A number is in plot units, like the radius of a circle
#' ggdiagram() +
#'   ob_polygon(tri@p, fill = "gold", vertex_radius = 0.15)
#' @template properties
ob_polygon <- S7::new_class(
  name = "ob_polygon",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_polygon_props$primary,
    !!!ob_polygon_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_polygon_props$derived,
    !!!ob_polygon_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    p = S7::class_missing,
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

    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, ob_polygon_styles)
    id <- as.character(id)

    ob_polygon_style <- style +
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

    non_empty_list <- get_non_empty_props(ob_polygon_style)

    if (S7::S7_inherits(p, ob_point)) {
      p <- list(p)
    }

    d <- tibble::tibble(
      p = p
    )

    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    if (length(label) == 0) {
      label = character(0)
    } else {
      center <- dplyr::bind_rows(
        purrr::imap(p, \(pp, idx) {
          tibble::as_tibble(pp@xy) |>
            dplyr::mutate(group = idx)
        })
      ) |>
        dplyr::bind_rows() |>
        dplyr::summarise(
          .by = "group",
          x = mean(.data$x),
          y = mean(.data$y)
        ) |>
        dplyr::select(-"group") |>
        ob_point()

      center@style <- ob_polygon_style
      if (S7::S7_inherits(label, ob_label)) {
        if (all(label@center@x == 0) && all(label@center@y == 0)) {
          label@center <- center
        }
        if (
          length(label@fill) == 0 ||
            all(label@fill == "white") && !anyNA(label@fill)
        ) {
          label@fill <- d[["fill"]] %||% fill
        }
      } else {
        label <- ob_label(label, center, fill = d[["fill"]] %||% fill)
      }
    }

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    S7::new_object(
      S7::S7_object(),
      p = d$p,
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


S7::method(str, ob_polygon) <- function(
  object,
  nest.lev = 0,
  additional = TRUE,
  omit = omit_props(object, include = c("")),
  ...
) {
  str_properties(
    object,
    omit = omit,
    nest.lev = nest.lev,
    additional = additional
  )
  str_h1("<points>")
  purrr::walk(object@p, \(o) {
    str_properties(
      o,
      omit = omit_props(
        o,
        include = c("x", "y")
      ),
      nest.lev = 2,
      additional = TRUE
    )
  })
}

S7::method(get_tibble, ob_polygon) <- function(x) {
  d <- x@tibble |>
    dplyr::mutate(
      p = purrr::map(p, \(x) {
        x@tibble |> dplyr::select(x, y)
      })
    ) |>
    tidyr::unnest(p)
  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius = vertex_radius)
  }
  d
}

S7::method(unique, ob_polygon) <- function(x, incomparables = FALSE, ...) {
  unique_shapes(x)
}

S7::method(`[`, ob_polygon) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  z <- data2shape(slice_styles(x@tibble, i), ob_polygon)
  z@label <- na2zero(x@label[i])
  z
}


#' Where a ray from the center of one polygon leaves it for the last time
#'
#' The center of a polygon that is not convex can be outside of it, where a
#' ray can miss it. Then the point is the vertex furthest in that direction.
#' @keywords internal
#' @noRd
polygon_point_at <- function(s, theta) {
  p <- s@p[[1]]
  o <- s@center
  th <- c(theta) * 360
  ux <- cospi(th / 180)
  uy <- sinpi(th / 180)
  ax <- p@x - o@x
  ay <- p@y - o@y
  ex <- c(ax[-1], ax[1]) - ax
  ey <- c(ay[-1], ay[1]) - ay
  denom <- ux * ey - uy * ex
  t <- (ax * ey - ay * ex) / denom
  along <- (ax * uy - ay * ux) / denom
  ok <- abs(denom) > 1e-12 & t > 0 & along > -1e-9 & along < 1 + 1e-9
  if (!any(ok)) {
    k <- which.max(ax * ux + ay * uy)
    return(ob_point(p@x[k], p@y[k]))
  }
  r <- max(t[ok])
  ob_point(o@x + r * ux, o@y + r * uy)
}

# Placing polygons ----

# A polygon is placed by the point of its edge that faces `from`, as shapes
# with a center are. Its center is the mean of its vertices.

#' Place one or more copies of a polygon with `target`, a function that gives
#' the new center from the polygon and one direction, distance, and `from`
#' @keywords internal
#' @noRd
place_polygon <- function(x, from, where, sep) {
  where <- degree(where)@degree
  n <- max(x@length, from@length, length(where), length(sep))
  pick <- \(v, i) v[(i - 1) %% length(v) + 1]
  one <- \(o, i) if (o@length == 1) o else o[(i - 1) %% o@length + 1]
  bind(lapply(seq_len(n), \(i) {
    p <- one(x, i)
    f <- one(from, i)
    th <- degree(pick(where, i))
    edge <- if (S7::S7_inherits(f, ob_point)) f else f@point_at(th)
    to <- edge + ob_polar(th, pick(sep, i)) - p@point_at(th + degree(180))
    nudge(p, to@x, to@y)
  }))
}

S7::method(place, list(ob_polygon, ob_point)) <- function(x, from, where = "right", sep = 1) {
  place_polygon(x, from, where, sep)
}

S7::method(place, list(ob_polygon, centerpoint)) <- function(x, from, where = "right", sep = 1) {
  place_polygon(x, from, where, sep)
}

S7::method(place, list(ob_polygon, ob_polygon)) <- function(x, from, where = "right", sep = 1) {
  place_polygon(x, from, where, sep)
}

# beside a polygon, as beside the point of its edge in that direction
S7::method(place, list(ob_point, ob_polygon)) <- function(x, from, where = "right", sep = 1) {
  where <- degree(where)
  p <- from@point_at(where) + ob_polar(where, sep)
  x@x <- p@x
  x@y <- p@y
  x
}

S7::method(place, list(centerpoint, ob_polygon)) <- function(x, from, where = "right", sep = 1) {
  where <- degree(where)
  place(x, from@point_at(where), where = where, sep = sep)
}

# A label beside a polygon starts `sep` beyond the point of its edge in the
# direction `where` from its center (see place_label_just() in labels.R).

S7::method(place, list(ob_label, ob_polygon)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  place_label_at(x, from@point_at(where) + ob_polar(where, sep), where)
}

# Arrays of polygons ----

S7::method(ob_array, ob_polygon) <- function(
  x,
  k = 2,
  sep = 1,
  where = "east",
  ...,
  anchor = "center"
) {
  if (x@length > 1) {
    cli::cli_abort(
      "{.fn ob_array} needs a shape of length 1, not {x@length}.",
      call = rlang::caller_env()
    )
  }
  # The polygon's bounding box is spaced, and the vertices (and label) are
  # moved by the same offsets.
  bb <- x@bounding_box
  sa <- ob_array_helper(
    x = bb,
    k = k,
    sep = sep,
    where = where,
    anchor = anchor,
    call = rlang::caller_env()
  )
  offsets <- unbind(sa$p_center - bb@center)
  p <- purrr::map(offsets, \(o) x@p[[1]] + o)

  dots <- rlang::list2(...)
  if (is.null(dots$label) && S7::S7_inherits(x@label, ob_label)) {
    if (x@label@length == 1) {
      dots$label <- ob_label(
        subscript(x@label@label, seq(k)),
        center = bind(purrr::map(offsets, \(o) x@label@center + o)),
        style = x@label@style
      )
    }
  }

  rlang::inject(ob_polygon(
    p = p,
    vertex_radius = x@vertex_radius,
    style = x@style,
    !!!dots
  ))
}

S7::method(get_tibble_defaults, ob_polygon) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_polygon) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label, label_shape = x)
    gp <- list(gp, gl)
  }
  gp
}

# ob_ngon ----

ob_ngon_props <- list(
  ## primary ----
  primary = list(
    n = S7::new_property(S7::class_numeric, validator = \(value) {
      if (!all(value >= 3)) {
        "There must be at least three sides to a regular polygon."
      }
    }),
    radius = S7::class_numeric,
    angle = ob_angle_or_character
  ),
  ## derived----
  derived = list(
    side_length = S7::new_property(getter = \(self) {
      self@radius * 2 * sin(pi / self@n)
    }),
    apothem = S7::new_property(getter = \(self) {
      self@radius * cos(pi / self@n)
    }),
    area = S7::new_property(getter = \(self) {
      self@n * self@side_length * self@apothem / 2
    }),
    bounding_box = S7::new_property(getter = \(self) {
      self@vertices@bounding_box
    }),
    circumscribed = S7::new_property(getter = \(self) {
      ob_circle(self@center, radius = self@radius, style = self@style)
    }),
    inscribed = S7::new_property(getter = \(self) {
      ob_circle(self@center, radius = self@apothem, style = self@style)
    }),
    length = S7::new_property(
      getter = function(self) {
        nrow(self@tibble)
      }
    ),
    perimeter = S7::new_property(getter = \(self) {
      self@n * self@side_length
    }),
    polygon = S7::new_property(getter = \(self) {
      ob_polygon(self@vertices, style = self@style)
    }),
    segment = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        theta <- degree(seq(0, 360, length.out = s@n + 1)) + s@angle

        p <- s@center + ob_polar(theta, r = s@radius)

        ob_segment(p[seq(1, s@n)], p[seq(2, s@n + 1)], style = s@style)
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
        self <- rlang::inject(set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(
      getter = function(self) {
        d <- list(
          x = self@center@x,
          y = self@center@y,
          radius = self@radius,
          n = self@n,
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
      }
    ),
    vertices = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        theta <- degree(seq(0, 360 - 360 / s@n, length.out = s@n)) + s@angle

        s@center + ob_polar(theta, r = s@radius, color = s@color)
      })
    })
  ),
  # functions ----
  funs = list(
    angle_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(point) {
          dp <- point - self@center
          dp@theta
        }
      }
    ),
    normal_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), distance = 1, ...) {
          if (S7::S7_inherits(theta, ob_point)) {
            pr <- projection(theta, self)
            cpr <- pr - self@center
            theta <- cpr@theta
          }

          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }

          p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
            th_p <- th@turn - s@angle@turn
            th_n <- 1 / s@n
            th_r <- th_p / th_n
            th_floor <- floor(th_r)

            th_normal <- turn(
              th_floor * th_n + ifelse(th_floor == th_r, 0, th_n / 2)
            ) +
              s@angle

            s@point_at(th) + ob_polar(theta = th_normal, r = distance)
          }) |>
            bind()
          st <- rlang::list2(...)
          rlang::inject(set_props(p, !!!st))
        }
      }
    ),
    point_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          st <- rlang::list2(...)

          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }

          p <- purrr::map2(unbind(self), unbind(theta), \(s, th) {
            # an NA angle gives an NA point, as for circles and ellipses
            if (is.na(c(th))) {
              return(ob_point(NA_real_, NA_real_))
            }
            s_radius <- ob_segment(
              s@center,
              s@center + ob_polar(theta = th, r = s@radius + 1)
            )
            intersection(s_radius, s@segment)[1]
          }) |>
            bind()

          rlang::inject(set_props(p, !!!st))
        }
      }
    ),
    tangent_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          if (S7::S7_inherits(theta, ob_point)) {
            theta <- (projection(theta, self) - self@center)@theta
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

          s <- rlang::list2(...)
          rlang::inject(set_props(l, !!!s))
        }
      }
    )
  )
)

#' The ob_ngon (regular polygon) class
#'
#' An ngon is a regular polygon, meaning that each side is of equal length. The [`ob_ngon`] object can be specified with a center, n (number of sides), radius, and angle. Instead of specifying a radius, one can specify either the `side_length` or the length of the `apothem` (i.e., the distance from the center to a side's midpoint.
#' @export
#' @returns [`ob_ngon`] object
#' @param center point at center of the ngon
#' @param n Number of sides
#' @param radius Distance from center to a vertex
#' @param side_length Distance of each side (can be used instead of radius to set size of ngon) *Read-only after creation.*
#' @param apothem Distance from center to a side's midpoint (can be used instead of the radius to set size of ngon) *Read-only after creation.*
#' @param angle Angle of rotation for ngon
#' @param label A character, angle, or label object
#' @param vertex_radius A numeric or unit vector of length one, specifying the corner radius. A number is in plot units, as for the radius of a circle (it is scaled to the panel width, so it is exact when the axes have the same scale, as with `coord_equal()`); a [grid::unit()] such as `grid::unit(3, "mm")` is used as given. A radius too large for the shape is reduced to the largest that fits.
#' @param x x-coordinate of center point. If specified, overrides x-coordinate of `@center`.
#' @param y x-coordinate of center point. If specified, overrides y-coordinate of `@center`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with [`ob_ngon`]
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop area The area of the ngons in the [`ob_ngon`] object
#' @prop bounding_box a rectangle that contains all the ngons
#' @prop circumscribed Returns the circle that circumscribes the ngon.
#' @prop inscribed Returns the circle that inscribes the ngon.
#' @prop length The number of ngons in the [`ob_ngon`] object
#' @prop normal_at A function that finds a point that is perpendicular from the ngon and at a specified distance
#' @prop perimeter The length of the sum of all the side segments
#' @prop point_at A function that finds a point on the ngon at the specified angle.
#' @prop segments side segments of the regular polygon
#' @prop tangent_at A function that finds the tangent line at the specified angle.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggforce::geom_shape`.
#' @prop vertices points on the regular polygon
#' @prop east right point ([`ob_point`])
#' @prop north top point ([`ob_point`])
#' @prop west left point ([`ob_point`])
#' @prop south top point ([`ob_point`])
#' @prop northeast upper right point ([`ob_point`])
#' @prop northwest upper left point ([`ob_point`])
#' @prop southwest lower left point ([`ob_point`])
#' @prop southeast lower right point ([`ob_point`])
#' @inherit ob_style params
#' @examples
#' ob_ngon(center = ob_point(x = 3:8, y = 0),
#'         n = 3:8,
#'         radius = 0.4)
#' @template properties
ob_ngon <- S7::new_class(
  name = "ob_ngon",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_ngon_props$primary,
    !!!ob_polygon_props$extra,
    !!!ob_polygon_props$styles,
    !!!ob_ngon_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_ngon_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    n = 3L,
    radius = numeric(0),
    angle = 0,
    label = character(0),
    side_length = numeric(0),
    apothem = numeric(0),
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

    if (length(side_length) > 0) {
      radius <- side_length / (2 * sin(turn(1 / (2 * n))))
    }

    if (length(apothem) > 0) {
      radius <- apothem / (cos(turn(1 / (2 * n))))
    }

    if (length(radius) == 0) {
      radius <- 1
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

    ob_polygon_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(ob_polygon_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      n = n,
      radius = radius,
      angle = c(angle)
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    if (S7::S7_inherits(label, ob_label)) {
      if (all(label@center == ob_point(0, 0))) {
        label@center <- center
      }
    }

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_intercept"
    )

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    S7::new_object(
      centerpoint(center = center, label = label),
      center = center,
      n = d$n %||% n,
      radius = d$radius %||% radius,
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

# unions ----
ob_point_list <- S7::new_union(
  ob_path,
  ob_bezier,
  ob_polygon
)

# Nudging polygons, paths, and Bézier curves ----

#' Move every point of a polygon, path, or Bézier curve by `d`
#'
#' `d` holds one point for all the shapes or one point per shape.
#' @keywords internal
#' @noRd
point_list_nudge <- function(object, d, call = rlang::caller_env()) {
  n <- length(object@p)
  if (!(d@length %in% c(1L, n))) {
    cli::cli_abort(
      c(
        "The distance to move must have 1 point or 1 per shape ({n}), not {d@length}.",
        i = "Give {.arg x} and {.arg y} (or the {.cls ob_point}) one value, or one per shape."
      ),
      call = call
    )
  }
  ds <- if (d@length == 1L) rep(list(d), n) else unbind(d)
  object@p <- purrr::map2(object@p, ds, \(pp, dd) pp + dd)
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(ob_point_list, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  point_list_nudge(object, ob_point(x, y), call = rlang::caller_env())
}

S7::method(
  nudge,
  list(ob_point_list, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  point_list_nudge(object, ob_point(x, 0), call = rlang::caller_env())
}

S7::method(
  nudge,
  list(ob_point_list, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  point_list_nudge(object, ob_point(0, y), call = rlang::caller_env())
}

S7::method(
  nudge,
  list(ob_point_list, ob_point, S7::class_missing)
) <- function(object, x, y, ...) {
  point_list_nudge(object, x, call = rlang::caller_env())
}

S7::method(`+`, list(ob_point_list, ob_point)) <- function(e1, e2) {
  point_list_nudge(e1, e2, call = rlang::caller_env())
}

S7::method(`-`, list(ob_point_list, ob_point)) <- function(e1, e2) {
  point_list_nudge(e1, e2 * -1, call = rlang::caller_env())
}

S7::method(`+`, list(ob_point, ob_point_list)) <- function(e1, e2) {
  point_list_nudge(e2, e1, call = rlang::caller_env())
}

S7::method(get_tibble, ob_ngon) <- function(x) {
  ngon_tibble_points(x@tibble)
}

#' The points drawn for regular polygons
#'
#' @param d a tibble with `x`, `y`, `radius`, `n`, and `angle` (degrees),
#'   one row per polygon, and their styles
#' @keywords internal
#' @noRd
ngon_tibble_points <- function(d) {
  # columns are named with strings and .data, for R CMD check
  d <- dplyr::rename(d, x0 = "x", y0 = "y")
  if ("radius" %in% colnames(d)) {
    d <- dplyr::rename(d, r = "radius")
  }

  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius = "vertex_radius")
  }

  d |>
    dplyr::mutate(
      group = dplyr::row_number(),
      theta = purrr::map2(.data$n, .data$angle, \(nn, aa) {
        seq(0, 360, length.out = nn + 1) + aa
      })
    ) |>
    tidyr::unnest("theta") |>
    dplyr::mutate(
      x = cospi(.data$theta / 180) * .data$r + .data$x0,
      y = sinpi(.data$theta / 180) * .data$r + .data$y0
    ) |>
    dplyr::select(-dplyr::all_of(c("x0", "y0", "r", "theta")))
}


# Arrays of regular polygons ----

S7::method(ob_array, ob_ngon) <- function(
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

  if (S7::S7_inherits(x, ob_intercept)) {
    return(rlang::inject(ob_intercept(!!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    ))))
  }
  rlang::inject(ob_ngon(!!!array_args(
    list(
      center = sa$p_center,
      n = x@n,
      radius = x@radius,
      angle = x@angle,
      vertex_radius = x@vertex_radius,
      style = x@style
    ),
    sa$dots
  )))
}

S7::method(get_tibble_defaults, ob_ngon) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_ngon) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label, label_shape = x)
    gp <- list(gp, gl)
  }
  gp
}

S7::method(str, ob_ngon) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("center", "radius", "n", "angle")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_ngon) <- function(x, i, j) {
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
    data2shape(ob_ngon)
  z@label <- na2zero(x@label[i])
  z
}


# ob_intercept ----
#' ob_intercept
#'
#' Triangle polygons used in path diagrams.
#' @param center [`ob_point`] at center
#' @param width length of side *Read-only after creation.*
#' @param label A character, angle, or [`ob_label`] object
#' @param vertex_radius A numeric or unit vector of length one, specifying the vertex radius. A number is in plot units (see [ob_polygon()]); a [grid::unit()] is used as given.
#' @prop radius Distance from the center to each vertex. *Settable.*
#' @prop top Top vertex of triangle
#' @prop left Left vertex of triangle
#' @prop right Right vertex of triangle
#' @param x overrides x-coordinate in `center@x`
#' @param y overrides x-coordinate in `center@y`
#' @prop length The number of polygons in the ob_polygon object
#' @param style Gets and sets the styles associated with polygons
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggplot2::geom_polygon`.
#' @inherit ob_style params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @export
#' @returns ob_polygon object
#' @examples
#' x <- ob_circle(y = 2, label = "X")
#' i <- ob_intercept(label = 1)
#' # An intercept in a path diagram
#' ggdiagram() + x + i + connect(i, x)
#' @template properties
ob_intercept <- S7::new_class(
  name = "ob_intercept",
  parent = ob_ngon,
  package = "ggdiagram",
  properties = rlang::list2(
    width = S7::new_property(getter = function(self) {
      self@side_length
    }),
    top = S7::new_property(getter = function(self) {
      self@center + ob_polar(degree(90), r = self@width * 0.5 / cos(degree(30)))
    }),
    left = S7::new_property(getter = function(self) {
      self@center +
        ob_polar(degree(210), r = self@width * 0.5 / cos(degree(30)))
    }),
    right = S7::new_property(getter = function(self) {
      self@center +
        ob_polar(degree(330), r = self@width * 0.5 / cos(degree(30)))
    }),
    # the arguments of ob_intercept() (`width`, not the `radius`, `n`, and
    # `angle` of its parent), so that bind(), `[`, and data2shape() can
    # rebuild it from its tibble
    tibble = S7::new_property(
      getter = function(self) {
        d <- list(
          x = self@center@x,
          y = self@center@y,
          width = self@width,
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
      }
    )
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 1,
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
    n <- 3L
    angle <- degree(90)
    id <- as.character(id)
    radius <- width / (2 * sin(turn(1 / (2 * n))))

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(x = x, y = y)
    }

    ob_polygon_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(ob_polygon_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      n = n,
      radius = radius,
      angle = c(angle)
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    if (S7::S7_inherits(label, ob_label)) {
      if (all(label@center == ob_point(0, 0))) {
        label@center <- center
      }
    }

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_intercept"
    )

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
        center = set_props(center, x = d$x, y = d$y)
      }
    }

    S7::new_object(
      ob_ngon(
        center = center,
        n = d$n %||% n,
        radius = d$radius %||% radius,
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
    )
  }
)


# Methods for intercepts ----

S7::method(get_tibble, ob_intercept) <- function(x) {
  d <- x@tibble
  d$width <- NULL
  d$radius <- x@radius
  d$n <- 3L
  d$angle <- 90
  ngon_tibble_points(d)
}

S7::method(`[`, ob_intercept) <- function(x, i, j) {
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
    data2shape(ob_intercept)
  z@label <- na2zero(x@label[i])
  z
}

# ob_reuleaux ----
#' Reuleaux polygon
#'
#' @param center [`ob_point`] at center of the rectangle
#' @param n Number of sides. True Reuleaux polygons have an odd number of sides, but Reauleaux-like shapes with an even number of sides are possible.
#' @param radius Distance from center to a vertex
#' @param angle Angle of the object's rotation
#' @inherit ob_style params
#' @inherit ob_polygon params
#' @inherit ob_ngon params
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop angle_at A function that finds the angle of the specified point in relation to the circle's center
#' @prop arc_at A function that finds the arc at a specified angle
#' @prop arc_radius The radius of the arcs used to construct the reuleaux object
#' @prop arcs Returns the arcs of each reuleaux object
#' @prop bounding_box a rectangle that contains all the reuleaux objects
#' @prop central_angle The angle from the center to adjacent vertices of the reuleaux object
#' @prop chord_length The length of each chord of the arcs used to construct the reuleaux object
#' @prop circumference circumference of the reuleaux object
#' @prop circumscribed Returns the circle that circumscribes the object
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggforce::geom_shape`.
#' @prop inscribed Returns the circle that inscribes the object
#' @prop inscribed_angle The angle of the arcs used to construct the reuleaux object
#' @prop length The number of circles in the circle object
#' @prop normal_at A function that finds a point that is perpendicular from the circle and at a specified distance
#' @prop point_at A function that finds a point on the circle at the specified angle.
#' @prop polygon a tibble containing information to create all the polygon points in a reuleaux object
#' @prop tangent_at A function that finds the tangent line at the specified angle.
#' @prop vertices Returns the vertices of the reuleaux object
#' @export
#' @returns ob_reuleaux object
#' @examples
#' ob_reuleaux(n = 3, fill = "royalblue", color = NA)
#' @template properties
ob_reuleaux <- S7::new_class(
  name = "ob_reuleaux",
  parent = centerpoint,
  package = "ggdiagram",
  properties = list(
    n = S7::class_integer,
    radius = S7::class_numeric,
    angle = angle_property(),
    label = label_or_character_or_angle,
    vertex_radius = S7::new_property(
      class = class_numeric_or_unit,
      validator = function(value) {
        if (length(value) > 1) {
          "The vertex_radius property must be of length 1."
        }
      }
    ),
    ob_style@properties$alpha,
    ob_style@properties$color,
    ob_style@properties$fill,
    ob_style@properties$linewidth,
    ob_style@properties$linetype,
    ob_style@properties$pattern,
    ob_style@properties$shade,
    ob_style@properties$shadow,
    ob_polygon@properties$style,
    arc_radius = S7::new_property(getter = \(self) {
      purrr::map_dbl(unbind(self), \(s) {
        s@arcs[1]@radius
      })
    }),
    arcs = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        ntheta <- 360 / s@n
        even <- 1 - s@n %% 2
        theta <- seq(0, 360, length.out = s@n + 1)[1:s@n] +
          s@angle@degree +
          even * 180 / s@n

        purrr::map(theta, \(th) {
          start <- degree(180 + th - ntheta / 2)
          end <- start + degree(ntheta)
          p_start <- ob_polar(start, s@radius)
          p_end <- ob_polar(end, s@radius)
          p_opposite <- ob_polar(degree(th), s@radius)
          start1 <- (p_start - p_opposite)@theta@degree
          end1 <- (p_end - p_opposite)@theta@degree
          if (start1 > end1) {
            end1 <- end1 + 360
          }
          ob_arc(
            center = p_opposite + s@center,
            start = start1,
            end = end1,
            radius = (p_start - p_opposite)@r,
          )
        }) |>
          bind()
      })
    }),
    bounding_box = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        s@arcs
      })@bounding_box
    }),
    central_angle = S7::new_property(getter = \(self) {
      degree(360 / self@n)
    }),
    chord_length = S7::new_property(getter = \(self) {
      sqrt((2 * self@radius^2) * (1 - cos(self@inscribed_angle)))
    }),
    circumscribed = S7::new_property(getter = \(self) {
      ob_circle(self@center, radius = self@radius, style = self@style)
    }),
    circumference = S7::new_property(getter = \(self) {
      purrr::map_dbl(unbind(self), \(s) {
        sum(s@arcs@arc_length)
      })
    }),
    inscribed = S7::new_property(getter = \(self) {
      ob_circle(
        self@center,
        radius = distance(self@arcs[1]@midpoint(), self@center),
        style = self@style
      )
    }),
    inscribed_angle = S7::new_property(getter = \(self) {
      degree(180 / self@n)
    }),
    length = ob_ngon@properties$length,
    tibble = S7::new_property(
      getter = function(self) {
        d <- list(
          x = self@center@x,
          y = self@center@y,
          radius = self@radius,
          n = self@n,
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
      }
    ),
    vertices = ob_ngon@properties$vertices,
    aesthetics = ob_polygon_props$info$aesthetics,
    # functions ----
    angle_at = S7::new_property(S7::class_function, getter = function(self) {
      \(point) {
        dp <- point - self@center
        dp@theta
      }
    }),
    arc_at = S7::new_property(S7::class_function, getter = \(self) {
      \(theta, ...) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        th <- theta - self@angle
        i_arc <- floor(c(th) / c(self@central_angle))
        a_start <- i_arc * self@central_angle + self@angle
        a_end <- a_start + self@central_angle
        a_center <- a_start + (self@central_angle / 2) + turn(0.5)
        p_center <- ob_polar(a_center, self@radius) + self@center
        p_start <- ob_polar(a_start, self@radius) + self@center
        p_end <- ob_polar(a_end, self@radius) + self@center
        a_start1 <- (p_start - p_center)@theta
        a_end1 <- (p_end - p_center)@theta
        a_end1 <- a_end1 + ifelse(a_start1 > a_end1, turn(1), turn(0))
        r1 <- (p_start - p_center)@r
        ob_arc(
          center = p_center,
          radius = r1,
          start = a_start1,
          end = a_end1,
          style = self@style,
          ...
        )
      }
    }),
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    normal_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), distance = 1, ...) {
        if (S7::S7_inherits(theta, ob_point)) {
          theta <- self@angle_at(theta)
        }
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        p <- self@point_at(theta)
        a <- self@arc_at(theta)
        theta_a <- (p - a@center)@theta
        a@normal_at(theta_a, distance = distance, ...)
      }
    }),
    point_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }
          # Each side is an arc about the point across from its middle, which
          # is `radius` from the center (`w` is its direction). The edge
          # point is where the ray from the center (direction `u`) meets it.
          side <- c(self@central_angle)
          i <- floor(c(theta - self@angle) / side)
          w <- c(self@angle) + (i + 0.5) * side + 0.5
          uw <- cospi(2 * (c(theta) - w))
          side_radius <- 2 * cospi(side / 2)
          r <- self@radius * (uw + sqrt(side_radius^2 - 1 + uw^2))
          ob_point(
            self@center@x + r * cospi(2 * c(theta)),
            self@center@y + r * sinpi(2 * c(theta)),
            ...
          )
        }
      }
    )
  ),
  constructor = function(
    center = ob_point(0, 0),
    n = 5,
    radius = 1,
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
    n <- as.integer(n)

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(x = x, y = y)
    }

    # a black outline by default, beneath `style` (ARG-2a)
    ob_polygon_style <- ob_style() +
      center@style +
      ob_style(color = "black") +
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

    non_empty_list <- get_non_empty_props(ob_polygon_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      n = n,
      radius = radius,
      angle = c(angle)
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center = set_props(center, x = d$x, y = d$y)

    if (S7::S7_inherits(label, ob_label)) {
      if (all(label@center == ob_point(0, 0))) {
        label@center <- center
      }
    }

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_reuleaux"
    )

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    S7::new_object(
      centerpoint(center = center, label = label),
      center = center,
      n = d$n %||% n,
      radius = d$radius %||% radius,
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


S7::method(get_tibble, ob_reuleaux) <- function(x) {
  # TODO: Use parametric  equations instead
  # https://tpfto.wordpress.com/2011/09/15/parametric-equations-for-regular-and-reuleaux-polygons/
  d <- x@tibble
  if ("radius" %in% colnames(d)) {
    d <- dplyr::rename(d, r = radius)
  }

  if ("vertex_radius" %in% colnames(d)) {
    d <- dplyr::rename(d, radius = vertex_radius)
  }

  d |>
    dplyr::mutate(group = dplyr::row_number()) |>
    dplyr::mutate(
      p = purrr::pmap(
        list(x, y, n, r, angle),
        \(x, y, n, r, angle) {
          ntheta <- 360 / n
          theta <- seq(0, 360, length.out = n + 1)[1:n] + angle
          s <- purrr::map_df(theta, \(th) {
            start <- degree(th)
            end <- start + degree(ntheta)
            opposite <- start + degree(ntheta / 2) + turn(0.5)
            p_start <- ob_polar(start, r)
            p_end <- ob_polar(end, r)
            p_opposite <- ob_polar(opposite, r)
            start1 <- (p_start - p_opposite)@theta
            end1 <- (p_end - p_opposite)@theta
            if (start1 > end1) {
              end1 <- end1 + turn(1) # nocov
            }
            ob_arc(
              center = p_opposite + ob_point(x, y),
              start = degree(start1),
              end = degree(end1),
              radius = (p_start - p_opposite)@r,
            )@polygon |>
              dplyr::select(-group)
          })
        }
      )
    ) |>
    dplyr::select(-x, -y, -n, -r, -angle) |>
    tidyr::unnest(p)
}

S7::method(str, ob_reuleaux) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("center", "radius", "n", "angle")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

# Arrays of Reuleaux polygons ----

S7::method(ob_array, ob_reuleaux) <- function(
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

  rlang::inject(ob_reuleaux(!!!array_args(
    list(
      center = sa$p_center,
      n = x@n,
      radius = x@radius,
      angle = x@angle,
      vertex_radius = x@vertex_radius,
      style = x@style
    ),
    sa$dots
  )))
}

S7::method(get_tibble_defaults, ob_reuleaux) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  )
}

S7::method(as.geom, ob_reuleaux) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label, label_shape = x)
    gp <- list(gp, gl)
  }
  gp
}
