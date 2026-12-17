el_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow",
  "n"
)

el_props <- list(
  # primary ----
  primary = list(
    a = S7::new_property(class = S7::class_numeric, default = 1),
    b = S7::new_property(class = S7::class_numeric, default = 1),
    angle = angle_property(),
    m1 = S7::new_property(class = S7::class_numeric, default = 2),
    m2 = S7::new_property(class = S7::class_numeric, default = 2)
  ),
  styles = ob_style@properties[el_styles],
  # derived ----
  derived = list(
    area = S7::new_property(getter = function(self) {
      pi * self@a * self@b
    }),
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- self@tibble |>
        dplyr::mutate(
          group = dplyr::row_number(),
          d = purrr::pmap(
            list(x0 = x, y0 = y, a = a, b = b, angle = angle, m1 = m1, m2 = m2),
            \(x0, y0, a, b, angle, m1, m2) {
              th <- degree(seq(0, 359.5, 0.5))
              cs <- cos(th)
              sn <- sin(th)
              x <- a * (abs(cs)^(2 / m1)) * sign(cs)
              y <- b * (abs(sn)^(2 / m2)) * sign(sn)
              xy <- rotate2columnmatrix(
                cbind(x, y),
                angle
              )
              xr <- xy[, 1] + x0
              yr <- xy[, 2] + y0
              tibble::tibble(
                xmin = min(xr),
                xmax = max(xr),
                ymin = min(yr),
                ymax = max(yr)
              )
            }
          )
        ) |>
        tidyr::unnest(d) |>
        dplyr::summarise(
          xmin = min(xmin),
          xmax = max(xmax),
          ymin = min(ymin),
          ymax = max(ymax)
        )
      ob_rectangle(
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    focus_1 = S7::new_property(ob_point, getter = function(self) {
      ab_df <- self@a^2 - self@b^2
      ab_df[ab_df < 0] <- 0
      x <- sqrt(ab_df) * -1
      ab_df <- self@a^2 - self@b^2
      ab_df[ab_df > 0] <- 0
      y <- sqrt(abs(ab_df))
      self@center + ob_point(x, y)
    }),
    focus_2 = S7::new_property(ob_point, getter = function(self) {
      ab_df <- self@a^2 - self@b^2
      ab_df[ab_df < 0] <- 0
      x <- sqrt(ab_df)
      ab_df <- self@a^2 - self@b^2
      ab_df[ab_df > 0] <- 0
      y <- sqrt(abs(ab_df)) * -1
      self@center + ob_point(x, y)
    }),
    length = pt_props$derived$length,
    perimeter = S7::new_property(getter = function(self) {
      # Ramanujan's approximation
      # https://www.johndcook.com/blog/2024/09/22/ellipse-perimeter-approx/
      ab <- self@a + self@b
      lamba <- (self@a - self@b) / ab
      pi * ab * (1 + (3 * lamba^2) / (10 + sqrt(4 - 3 * lamba^2)))
    }),
    polygon = S7::new_property(getter = function(self) {
      d <- self@tibble |>
        dplyr::mutate(group = factor(dplyr::row_number()))
      if (!("n" %in% colnames(d))) {
        d$n <- 360
      }

      d$xy <- unbind(self) |>
        purrr::map(\(x) {
          if (length(x@n) > 0) {
            n <- x@n
          } else {
            n <- 360
          }
          th <- degree(seq(0, 360, length.out = n + 1))
          xy <- tibble::as_tibble(x@point_at(th)@xy) |>
            dplyr::mutate(degree = th@degree)
        })

      d |>
        dplyr::rename(x0 = x, y0 = y) |>
        tidyr::unnest(xy)
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(el_styles, prop, object = self) |>
          `names<-`(el_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% el_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        a = self@a,
        b = self@b,
        angle = c(self@angle) * 360,
        m1 = self@m1,
        m2 = self@m2,
        alpha = self@alpha,
        color = self@color,
        fill = self@fill,
        linewidth = self@linewidth,
        linetype = self@linetype,
        pattern = self@pattern,
        shade = self@shade,
        shadow = self@shadow,
        n = self@n,
        id = self@id
      )
      get_non_empty_tibble(d)
    })
  ),
  # functions ----
  funs = list(
    angle_at = S7::new_property(S7::class_function, getter = function(self) {
      \(point) {
        dp <- point - self@center
        dp@theta
      }
    }),
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    normal_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), distance = 1) {
          if (S7::S7_inherits(theta, ob_point)) {
            theta <- projection(theta, self)@theta
          }
          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }

          # the point in the ellipse's own (unrotated) frame, where the
          # gradient of |x/a|^m1 + |y/b|^m2 is the normal; signs come from
          # the point, so that no negative number is raised to a power
          p0 <- rotate(self@point_at(theta) - self@center, -1 * self@angle)
          p1 <- ob_point(
            sign(p0@x) * self@m1 * abs(p0@x)^(self@m1 - 1) / self@a^self@m1,
            sign(p0@y) * self@m2 * abs(p0@y)^(self@m2 - 1) / self@b^self@m2
          )
          self@point_at(
            theta
          ) +
            distance / p1@r * rotate(p1, self@angle)
        }
      }
    ),
    place = pr_place,
    point_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), definitional = FALSE, ...) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }

        rtheta <- theta - radian(self@angle)

        if (definitional) {
          return(
            self@center +
              rotate(
                ob_point(
                  abs(cos(theta)^(2 / self@m1)) * self@a * sign(cos(theta)),
                  abs(sin(theta)^(2 / self@m2)) * self@b * sign(sin(theta)),
                  ...
                ),
                theta = self@angle,
                origin = self@center
              )
          )
        } else {
          t <- radian(
            dplyr::if_else(
              abs(cos(rtheta)) < .Machine$double.eps,
              rtheta@radian,
              atan(
                (abs(suppressWarnings(tan(rtheta))) *
                  self@a /
                  self@b)^(self@m1 / 2)
              )
            )
          )

          rp <- rotate(
            ob_point(
              (abs(cos(t))^(2 / self@m1)) *
                self@a *
                ((cos(rtheta) >= 0) * 2 - 1),
              (abs(sin(t))^(2 / self@m1)) *
                self@b *
                ((sin(rtheta) >= 0) * 2 - 1),
              ...
            ),
            self@angle
          )

          self@center + rp
        }
      }
    }),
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
    ),
    polar_line_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(x) {
          x0 <- x - self@center
          ob_line(
            a = x0@x * self@b^self@m2,
            b = x0@y * self@a^self@m1,
            c = -1 *
              (self@b^self@m2) *
              (self@a^self@m1) -
              self@center@x * x0@x -
              self@center@y * x0@y
          )
        }
      }
    )
  ),
  info = list(
    aesthetics = S7::new_property(getter = function(self) {
      class_aesthetics_list(
        geom = geom_ellipse_shaded,
        mappable_bare = c(
          "m1",
          "m2"
        ),
        mappable_identity = c(
          "linewidth",
          "linetype",
          "alpha",
          "color",
          "fill"
        ),
        not_mappable = c("n", "pattern", "shade", "shadow"),
        required_aes = c(
          "x0",
          "y0",
          "a",
          "b",
          "angle",
          "group"
        ),
        omit_names = c(
          "linejoin",
          "rule",
          "label"
        ),
        inherit.aes = FALSE,
        style = el_styles
      )
    })
  )
)

# ob_ellipse----

#' ob_ellipse class
#'
#' Makes ellipses and superellipses
#' @param center point at center of ellipse.
#' @param a distance of semi-major axis.
#' @param b distance of semi-minor axis.
#' @param m1 exponent of semi-major axis. Controls roundedness of superellipse
#' @param m2 exponent of semi-minor axis. By default equal to `m1`. If different, some functions may not work as expected (e.g., `point_at`).
#' @param angle ellipse rotation.
#' @param fit an object, an [`ob_shape_list`], or a list of objects to
#'   draw the shape around. The shape is centered on their bounding box,
#'   grown by `fit_sep` on every side, and sets its own center and size (`a` and `b`, in the box's proportions, passing through its corners, also for superellipses), so it cannot be given with `center`, `a`, `b`, `x`, `y`, or an `angle`.
#'   Labels count as their centers. *Used when the object is made, not
#'   kept as a property.*
#' @param fit_sep with `fit`, the padding between the objects' bounding
#'   box and the box the ellipse passes through at its corners. Defaults to 0.25.
#' @param label A character, angle, or label object
#' @param n number of points in ellipse (default = 360).
#' @param x x-coordinate of center point. If specified, overrides x-coordinate of `@center`.
#' @param y x-coordinate of center point. If specified, overrides y-coordinate of `@center`.
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop angle_at A function that finds the angle of the specified point in relation to the ellipse's center
#' @prop area area of the ellipse
#' @prop bounding_box a rectangle that contains all the ellipses
#' @prop focus_1 left focus point of the ellipse
#' @prop focus_2 right focus point of the ellipse
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggforce::geom_ellipse`.
#' @prop length Gets the number of ellipses
#' @prop normal_at A function that finds a point perpendicular to the ellipse at angle `theta` at the specified `distance`. The `definitional` parameter is passed to the `point_at` function. If a point is supplied instead of an angle, the point is projected onto the ellipse and then the normal is calculated found from the projected point.
#' @prop perimeter returns the ellipse's perimeter
#' @prop point_at A function that finds a point on the ellipse at an angle `theta`. If `definitional` is `FALSE` (default), then `theta` is interpreted as an angle. If `TRUE`, then `theta` is the parameter in the definition of the ellipse in polar coordinates.
#' @prop polar_line_at A function that creates an `ob_line` that passes through the ellipse's center and the point specified in `x`.
#' @prop polygon a tibble containing information to create all the polygon points in ellipse.
#' @prop tangent_at A function that finds a tangent line on the ellipse. Uses `point_at` to find the tangent point at angle `theta` and then returns the tangent line at that point. If a point is supplied instead of an angle, the point is projected onto the ellipse and then the tangent line is found from there.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggforce::geom_ellipse`.
#' @inherit ob_style params
#' @param style gets and sets style parameters
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style object
#' @examples
#' # specify center point and semi-major axes
#' ob_ellipse(center = ob_point(0,0), a = 2, b = 3)
#'
#' # an ellipse and a superellipse around a group of objects
#' x <- ob_rectangle(ob_point(c(0, 2, 4), 0), width = 1.5, height = 1)
#' ggdiagram() +
#'   x +
#'   ob_ellipse(fit = x, color = "gray50") +
#'   ob_ellipse(fit = x, m1 = 6, color = "firebrick")
#' @export
#' @returns ob_ellipse object
#' @template properties
ob_ellipse <- S7::new_class(
  name = "ob_ellipse",
  package = "ggdiagram",
  parent = centerpoint,
  properties = rlang::list2(
    !!!el_props$primary,
    !!!el_props$styles,
    !!!el_props$derived,
    !!!compass_props,
    !!!el_props$funs,
    !!!el_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    a = 1,
    b = a,
    angle = 0,
    m1 = numeric(0),
    m2 = numeric(0),
    fit = NULL,
    fit_sep = 0.25,
    label = character(0),
    alpha = numeric(0),
    color = character(0),
    fill = character(0),
    linewidth = numeric(0),
    linetype = numeric(0),
    pattern = list(),
    shade = list(),
    shadow = list(),
    n = numeric(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, el_styles)
    id <- as.character(id)
    if (!S7::S7_inherits(angle, ob_angle)) {
      angle <- degree(angle)
    }

    if (length(m1) == 0) {
      m1 <- 2
    }

    if (length(m2) == 0) {
      m2 <- m1
    }

    if (!is.null(fit)) {
      fit_check_conflicts(
        c(
          center = !missing(center),
          a = !missing(a),
          b = !missing(b),
          x = length(x) > 0,
          y = length(y) > 0,
          angle = !missing(angle) && any(c(angle) != 0)
        ),
        call = rlang::current_env()
      )
      if (length(m1) != 1 || length(m2) != 1) {
        cli::cli_abort(
          "With {.arg fit}, {.arg m1} and {.arg m2} must be single numbers."
        )
      }
      box <- fit_box(fit, fit_sep, call = rlang::current_env())
      k <- superellipse_fit_ratio(m1, m2)
      center <- box$center
      a <- k * box$width / 2
      b <- k * box$height / 2
    }

    el_style <- center@style +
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
        n = n
      ) +
      ob_style(...)

    if (length(x) > 0 || length(y) > 0) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(fast_tibble(x = x, y = y))
    }

    non_empty_list <- get_non_empty_props(el_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      a = a,
      b = b,
      angle = angle@radian,
      m1 = m1,
      m2 = m2
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center = set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label = label,
      center = center,
      d = d,
      shape_name = "ob_ellipse",
      angle = angle
    )

    # If there is one ellipse but many labels, make multiple ellipses
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    S7::new_object(
      centerpoint(center = center, label = label),
      a = d$a,
      b = d$b,
      angle = radian(d$angle),
      m1 = d$m1,
      m2 = d$m2,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      fill = d[["fill"]] %||% fill,
      linewidth = d[["linewidth"]] %||% linewidth,
      linetype = d[["linetype"]] %||% linetype,
      pattern = d[["pattern"]] %||% pattern,
      shade = d[["shade"]] %||% shade,
      shadow = d[["shadow"]] %||% shadow,
      n = d[["n"]] %||% n,
      id = d[["id"]] %||% id
    )
  }
)


S7::method(str, ob_ellipse) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("center", "a", "b", "angle", "m1", "m2")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

circle_or_ellipse <- S7::new_union(ob_circle, ob_ellipse)

S7::method(get_tibble, ob_ellipse) <- function(x) {
  # gets data ready for ggforce::geom_ellipse, which expects angles to be in radians, not degrees
  d <- x@tibble
  if ("angle" %in% colnames(d)) {
    d$angle <- pi * d$angle / 180
  }
  d
}

S7::method(get_tibble_defaults, ob_ellipse) <- function(x) {
  # ggforce::geom_ellipse uses GeomCircle
  sp <- ob_style(
    alpha = replace_na(as.double(ggforce::GeomCircle$default_aes$alpha), 1),
    color = replace_na(ggforce::GeomCircle$default_aes$colour, "black"),
    fill = geom_default_fill(ggforce::GeomCircle),
    lineend = "butt",
    linejoin = "round",
    linewidth = replace_na(ggforce::GeomCircle$default_aes$linewidth, 0.5),
    linetype = replace_na(
      ggforce::GeomCircle$default_aes$default_aes$linetype,
      1
    ),
    n = 360
  )
  get_tibble_defaults_helper(
    x,
    sp,
    required_aes = c("x0", "y0", "a", "b", "m1", "m2", "angle")
  )
}

S7::method(`[`, ob_ellipse) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  d <- slice_styles(x@tibble, i)

  z <- data2shape(d, ob_ellipse)
  z@label <- na2zero(x@label[i])
  if (!is.null(d$angle)) {
    z@angle <- x@angle[i]
  }
  z
}


# Placing ----
S7::method(place, list(ob_line, ob_ellipse)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p1 <- from@point_at(where)
  p2 <- from@normal_at(where, distance = sep)
  p3 <- rotate(p1, theta = degree(90), origin = p2)
  ob_segment(p2, p3)@line
}


S7::method(ob_array, ob_ellipse) <- function(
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

  rlang::inject(ob_ellipse(!!!array_args(
    list(
      center = sa$p_center,
      a = x@a,
      b = x@b,
      m1 = x@m1,
      m2 = x@m2,
      angle = x@angle,
      style = x@style
    ),
    sa$dots
  )))
}

#' @export
`[<-.ggdiagram::shape` <- function(x, i, value) {
  .fn <- S7::S7_class(x)
  if (!S7::S7_inherits(value, .fn)) {
    cli::cli_abort(
      "The replacement value must be a {.cls {(.fn)@name}} object, not {.obj_type_friendly {value}}."
    )
  }

  i <- character_index(i, x@id)

  d <- add_missing_columns(x@tibble, value@tibble)

  dv <- add_missing_columns(value@tibble, d) |>
    dplyr::select(dplyr::any_of(colnames(d)))
  dv <- assign_none_colors(x@tibble, i, dv, colnames(value@tibble))
  d <- replace_rows(d, i, dv)

  z <- data2shape(d, S7::S7_class(x))
  z@label <- x@label

  # If original object x has no label and value does,
  # then z needs blank labels
  if (length(z@label) == 0) {
    if (length(value@label) > 0) {
      z@label <- ob_label("", center = z@center)
    }
  } else {
    # if object x has a label, but value does not,
    # then value needs blank labels
    if (length(value@label) == 0) {
      value@label <- ob_label("", center = value@center)
    }
  }

  z@label[i] <- value@label

  if (S7::S7_inherits(z@label, ob_label)) {
    z@label@center <- z@center
  }

  if (length(x@id) > 0) {
    if (length(value@id) > 0) {
      x@id[i] <- value@id
    }
    z@id <- x@id
  }
  if ("angle" %in% colnames(d)) {
    z@angle[i] <- value@angle
  }
  z
}
