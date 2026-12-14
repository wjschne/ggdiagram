cr_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow",
  "n",
  "id"
)

compass_props <- list(
  east = S7::new_property(getter = function(self) self@point_at("east")),
  northeast = S7::new_property(getter = function(self) {
    self@point_at("northeast")
  }),
  north = S7::new_property(getter = function(self) self@point_at("north")),
  northwest = S7::new_property(getter = function(self) {
    self@point_at("northwest")
  }),
  west = S7::new_property(getter = function(self) self@point_at("west")),
  southwest = S7::new_property(getter = function(self) {
    self@point_at("southwest")
  }),
  south = S7::new_property(getter = function(self) self@point_at("south")),
  southeast = S7::new_property(getter = function(self) {
    self@point_at("southeast")
  })
)

cr_props <- list(
  # primary ----
  primary = list(
    radius = S7::new_property(class = S7::class_numeric, default = 1)
  ),
  styles = ob_style@properties[cr_styles],
  # derived ----
  derived = list(
    area = S7::new_property(getter = function(self) {
      pi * self@radius^2
    }),
    bounding_box = S7::new_property(getter = function(self) {
      ob_rectangle(
        southwest = ob_point(
          x = min(self@center@x - self@radius),
          y = min(self@center@y - self@radius)
        ),
        northeast = ob_point(
          x = max(self@center@x + self@radius),
          y = max(self@center@y + self@radius)
        )
      )
    }),
    circumference = S7::new_property(getter = function(self) {
      pi * self@radius * 2
    }),
    diameter = S7::new_property(getter = function(self) {
      self@radius * 2
    }),
    length = S7::new_property(
      getter = function(self) {
        nrow(self@tibble)
      }
    ),
    polygon = S7::new_property(getter = function(self) {
      d <- self@tibble
      if (!("n" %in% colnames(d))) {
        d$n <- 360L
      }
      d |>
        dplyr::mutate(group = factor(dplyr::row_number())) |>
        tidyr::uncount(.data$n, .remove = FALSE) |>
        dplyr::mutate(
          theta = 2 * pi * (dplyr::row_number() - 1) / n,
          x = x + r * cos(theta),
          y = y + r * sin(theta),
          .by = group
        )
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(cr_styles, prop, object = self) |>
          `names<-`(cr_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% cr_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        r = self@radius,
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
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    arc = S7::new_property(S7::class_function, getter = \(self) {
      \(start, end, type = "arc", ...) {
        dots <- rlang::list2(...)
        if (is.null(dots$radius)) {
          dots$radius <- self@radius
        }

        rlang::inject(ob_arc(
          self@center,
          start = start,
          end = end,
          type = type,
          style = self@style,
          !!!dots
        ))
      }
    }),
    angle_at = S7::new_property(S7::class_function, getter = function(self) {
      \(point) {
        if (S7::S7_inherits(point, ob_point)) {
          dp <- point - self@center
          dp@theta
        } else {
          return(NULL)
        }
      }
    }),
    normal_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), distance = 1, ...) {
        if (S7::S7_inherits(theta, ob_point)) {
          theta <- projection(theta, self)@theta
        }
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        self@center + ob_polar(theta, self@radius + distance, ...)
      }
    }),
    tangent_at = S7::new_property(
      class = S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          if (S7::S7_inherits(theta, ob_point)) {
            theta <- (projection(theta, self) - self@center)@theta
          }

          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }

          x <- self@center@x
          y <- self@center@y
          x1 <- cos(theta) * self@radius + self@center@x
          y1 <- sin(theta) * self@radius + self@center@y
          ob_line(
            a = x1 - x,
            b = y1 - y,
            c = x^2 - (x1 * x) + y^2 - (y1 * y) - self@radius^2,
            style = self@style,
            ...
          )
        }
      }
    ),
    place = pr_place,
    point_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(theta = degree(0), ...) {
          if (!S7::S7_inherits(theta, ob_angle)) {
            theta <- degree(theta)
          }
          self@center +
            ob_polar(theta = theta, r = self@radius, style = self@style, ...)
        }
      }
    ),
    polar_line_at = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(x) {
          x0 <- x - self@center
          ob_line(
            a = x0@x,
            b = x0@y,
            c = -self@radius^2 - self@center@x * x0@x - self@center@y * x0@y
          )
        }
      }
    )
  ),
  # info ----
  info = list(
    aesthetics = S7::new_property(getter = function(self) {
      class_aesthetics_list(
        geom = geom_circle_shaded,
        mappable_bare = character(0),
        mappable_identity = c(
          "linewidth",
          "linetype",
          "alpha",
          "color",
          "fill"
        ),
        not_mappable = c("n", "pattern", "shade", "shadow"),
        required_aes = c("x0", "y0", "r", "group"),
        omit_names = c("linejoin", "rule", "id"),
        inherit.aes = FALSE,
        style = cr_styles
      )
    })
  )
)

# Circle----

#' ob_circle class
#' @param center Point at center of the circle
#' @param radius Distance between center and edge circle
#' @param fit an object, an [`ob_shape_list`], or a list of objects to
#'   draw the shape around. The shape is centered on their bounding box,
#'   grown by `fit_sep` on every side, and sets its own center and size (a radius reaching its corners), so it cannot be given with `center`, `radius`, `x`, or `y`.
#'   Labels count as their centers. *Used when the object is made, not
#'   kept as a property.*
#' @param fit_sep with `fit`, the padding between the objects' bounding
#'   box and the box whose corners the circle passes through. Defaults to 0.25.
#' @param label A character, angle, or label object
#' @param x x-coordinate of center point. If specified, overrides x-coordinate of `@center`.
#' @param y x-coordinate of center point. If specified, overrides y-coordinate of `@center`.
#' @param n Number of points in circle (default = 360)
#' @param style An ob_style object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style object
#' @inherit ob_style params
#' @prop aesthetics A list of information about the circle's aesthetic properties
#' @prop angle_at A function that finds the angle of the specified point in relation to the circle's center
#' @prop arc A function that creates an arc object with the same center as the circle object. Must specify the `start` angle and the `end` angle. In addition, any of the parameters of `ob_arc` can be applied.
#' @prop area area of the circle
#' @prop bounding_box A rectangle that contains all the circles
#' @prop circumference Circumference of the circle
#' @prop diameter The diameter of the circle
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggforce::geom_circle`.
#' @prop length The number of circles in the circle object
#' @prop normal_at A function that finds a point that is perpendicular from the circle and at a specified distance
#' @prop point_at A function that finds a point on the circle at the specified angle
#' @prop polar_line_at A function that creates an `ob_line` that passes through the circle's center and the point specified in `x`
#' @prop polygon A tibble containing information to create all the polygon points in a circle
#' @prop tangent_at A function that finds the tangent line at the specified angle
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggforce::geom_circle`
#' @prop east [`ob_point`] at rightmost point of circle
#' @prop north [`ob_point`] at highest point of circle
#' @prop west [`ob_point`] at leftmost point of circle
#' @prop south [`ob_point`] at lowest point of circle
#' @prop northeast [`ob_point`] at top-right point of circle
#' @prop northwest [`ob_point`] at top-left point of circle
#' @prop southwest [`ob_point`] at bottom-left point of circle
#' @prop southeast [`ob_point`] at bottom-right point of circle
#' @export
#' @returns ob_circle object
#' @examples
#' # specify center point and radius
#' ob_circle(center = ob_point(0,0), radius = 6)
#'
#' # a circle around a group of points
#' p <- ob_point(c(0, 1, 2), c(0, 1, 0))
#' ggdiagram() + p + ob_circle(fit = p, fit_sep = 0)
#' @template properties
ob_circle <- S7::new_class(
  name = "ob_circle",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!cr_props$primary,
    !!!cr_props$styles,
    !!!cr_props$derived,
    !!!compass_props,
    !!!cr_props$funs,
    !!!cr_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    radius = 1,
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
    style <- style_with_defaults(style, cr_styles)
    id <- as.character(id)
    if (!is.null(fit)) {
      fit_check_conflicts(
        c(
          center = !missing(center),
          radius = !missing(radius),
          x = length(x) > 0,
          y = length(y) > 0
        ),
        call = rlang::current_env()
      )
      box <- fit_box(fit, fit_sep, call = rlang::current_env())
      center <- box$center
      radius <- sqrt(box$width^2 + box$height^2) / 2
    }
    c_style <- style +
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

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(fast_tibble(x = x, y = y))
    }

    non_empty_list <- get_non_empty_props(c_style)
    d <- fast_tibble(x = center@x, y = center@y, radius = radius)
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
      shape_name = "ob_circle"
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
      radius = d$radius,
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

S7::method(str, ob_circle) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("center", "radius")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(get_tibble, ob_circle) <- function(x) {
  x@tibble
}


S7::method(get_tibble_defaults, ob_circle) <- function(x) {
  sp <- ob_style(
    alpha = replace_na(as.double(ggforce::GeomCircle$default_aes$alpha), 1),
    color = replace_na(ggforce::GeomCircle$default_aes$colour, "black"),
    fill = replace_na(ggforce::GeomCircle$default_aes$fill, "black"),
    lineend = "butt",
    linejoin = "round",
    linewidth = replace_na(ggforce::GeomCircle$default_aes$linewidth, 0.5),
    linetype = replace_na(
      ggforce::GeomCircle$default_aes$default_aes$linetype,
      1
    ),
    n = 360L
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x0", "y0", "r", "n"))
}

S7::method(`[`, ob_circle) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  z <- data2shape(slice_styles(x@tibble, i), ob_circle)
  z@label <- na2zero(x@label[i])
  z
}

S7::method(`==`, list(ob_circle, ob_circle)) <- function(e1, e2) {
  (e1@center == e2@center) & (e1@radius == e2@radius)
}

# Place ----

S7::method(place, list(ob_line, ob_circle)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  from@radius <- sep + from@radius
  from@tangent_at(where)
}

S7::method(ob_array, ob_circle) <- function(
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

  rlang::inject(ob_circle(!!!array_args(
    list(
      center = sa$p_center,
      radius = x@radius,
      style = x@style
    ),
    sa$dots
  )))
}

S7::method(equation, ob_circle) <- function(
  x,
  type = c("y", "general", "parametric"),
  output = c("markdown", "latex"),
  digits = 2
) {
  if (length(type) == 3) {
    type <- "general"
  }
  type <- rlang::arg_match(type, error_call = rlang::caller_env())
  output <- rlang::arg_match(output, error_call = rlang::caller_env())
  myrounder <- redefault(rounder, digits = digits, output = output)
  myemphasis <- redefault(emphasis, output = output)
  mysuperscript <- redefault(superscript, output = output)
  minus <- ifelse(output == "markdown", "\u2212", "-")
  linebreak <- ifelse(output == "markdown", "<br>", "\\\\ ")
  mysine <- ifelse(output == "markdown", "sin", "\\sin")
  mycosine <- ifelse(output == "markdown", "cos", "\\cos")

  eq <- rep("", x@length)

  if (type == "general" || type == "y") {
    eq <- trimmer(paste0(
      ifelse(
        x@center@x == 0,
        paste0(mysuperscript(myemphasis("x"), "2")),
        mysuperscript(
          paste0(
            "(",
            myemphasis("x"),
            " ",
            minus,
            " ",
            myrounder(x@center@x),
            ")"
          ),
          "2"
        )
      ),
      " + ",
      ifelse(
        x@center@y == 0,
        paste0(mysuperscript(myemphasis("y"), "2")),
        mysuperscript(
          paste0(
            "(",
            myemphasis("y"),
            " ",
            minus,
            " ",
            myrounder(x@center@y),
            ")"
          ),
          "2"
        )
      ),
      " = ",
      mysuperscript(myrounder(x@radius), "2")
    ))
  }

  if (type == "parametric") {
    eq <- paste0(
      ifelse(x@radius == 1, "", myrounder(x@radius)),
      mycosine,
      "(",
      myemphasis("t"),
      ")",
      ifelse(x@center@x == 0, "", myrounder(x@center@x, add = TRUE)),
      linebreak,
      ifelse(x@radius == 1, "", myrounder(x@radius)),
      mysine,
      "(",
      myemphasis("t"),
      ")",
      ifelse(x@center@y == 0, "", myrounder(x@center@y, add = TRUE))
    )
  }

  eq
}

#' Get a circle from 3 points
#'
#' Makes the circle that passes through three points. The points must not lie
#' on one line.
#'
#' @param p1 an [`ob_point`] with 3 points, or an [`ob_point`] with 1 point
#'   (with `p2` and `p3`)
#' @param p2 an [`ob_point`] with 1 point, or `NULL` (the default) when `p1`
#'   has 3 points
#' @param p3 an [`ob_point`] with 1 point, or `NULL` (the default) when `p1`
#'   has 3 points
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> arguments passed to
#'   [`ob_circle`] (e.g., `color` or `label`)
#' @returns an [`ob_circle`] object
#' @export
#'
#' @examples
#' circle_from_3_points(ob_point(1,1),
#'                      ob_point(2,4),
#'                      ob_point(5,3))
#'
#' # The 3 points in one ob_point
#' p <- ob_point(c(1, 2, 5), c(1, 4, 3))
#' ggdiagram() +
#'   circle_from_3_points(p, color = "dodgerblue") +
#'   p
circle_from_3_points <- function(p1, p2 = NULL, p3 = NULL, ...) {
  # from https://math.stackexchange.com/a/1460096

  if (p1@length == 3 && is.null(p2) && is.null(p3)) {
    p <- p1
  } else if (p1@length == 1 && p2@length == 1 && p3@length == 1) {
    p <- bind(c(p1, p2, p3))
  } else {
    cli::cli_abort(
      "Either {.arg p1} must have 3 points, or {.arg p1}, {.arg p2}, and {.arg p3} must each have 1 point."
    )
  }

  # Minor M11
  m11 <- det(cbind(p@x, p@y, rep(1, 3)))
  if (m11 == 0) {
    cli::cli_abort("Points on the same line cannot lie on a circle.")
  }

  # Minor m12
  m12 <- det(cbind(p@x^2 + p@y^2, p@y, rep(1, 3)))
  # Minor m13
  m13 <- det(cbind(p@x^2 + p@y^2, p@x, rep(1, 3)))

  x <- 0.5 * m12 / m11
  y <- -0.5 * m13 / m11
  center <- ob_point(x, y)
  # one circle: the distance to the first of the 3 points (p1 may hold all
  # 3, which would give 3 radii)
  ob_circle(center, radius = distance(center, p[1]), ...)
}

