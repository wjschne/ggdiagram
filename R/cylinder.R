# ob_cylinder ----

# Geometry of cylinders ----

# In its own frame (before it is turned by `angle`) a cylinder stands
# upright in a box `width` by `height`: two straight sides at x = +/-a, and
# ends that are ellipses with radii a and ry, centered at y = +/-yc, where
# a = width / 2, ry = cap_height / 2, and yc = height / 2 - ry.

#' The outline and the front rim of the top of one cylinder
#'
#' The outline goes counterclockwise: up the right side, over the back of the
#' top, down the left side, and around the front of the bottom.
#' @returns a list of `outline` and `rim`, each a list of `x` and `y`
#' @keywords internal
#' @noRd
cylinder_curves <- function(cx, cy, width, height, cap_height, angle, n) {
  a <- width / 2
  ry <- cap_height / 2
  yc <- height / 2 - ry
  t_up <- seq(0, pi, length.out = n)
  t_down <- seq(pi, 2 * pi, length.out = n)
  ox <- c(a * cos(t_up), a * cos(t_down))
  oy <- c(yc + ry * sin(t_up), -yc + ry * sin(t_down))
  rx <- a * cos(t_down)
  ry_ <- yc + ry * sin(t_down)
  ca <- cospi(angle / 180)
  sa <- sinpi(angle / 180)
  turn_xy <- \(x, y) list(x = cx + x * ca - y * sa, y = cy + x * sa + y * ca)
  list(outline = turn_xy(ox, oy), rim = turn_xy(rx, ry_))
}

#' Where rays from the center of one cylinder cross its edge
#'
#' @param theta angles in degrees (numbers)
#' @returns a list: `x` and `y` of the points, and `nx` and `ny`, the unit
#'   normal pointing out of the edge there
#' @keywords internal
#' @noRd
cylinder_ray <- function(s, theta) {
  a <- s@width / 2
  ry <- s@cap_height / 2
  yc <- s@height / 2 - ry
  ang <- c(s@angle) * 360
  phi <- theta - ang
  ux <- cospi(phi / 180)
  uy <- sinpi(phi / 180)
  # the sides
  t <- ifelse(abs(ux) > 1e-15, a / abs(ux), Inf)
  on_side <- abs(t * uy) <= yc
  # the ends: the outer half of the ellipse at (0, sgn * yc)
  sgn <- ifelse(uy >= 0, 1, -1)
  A <- ux^2 / a^2 + uy^2 / ry^2
  B <- -2 * uy * sgn * yc / ry^2
  C <- yc^2 / ry^2 - 1
  t_cap <- (-B + sqrt(pmax(B^2 - 4 * A * C, 0))) / (2 * A)
  t <- ifelse(on_side, t, t_cap)
  lx <- t * ux
  ly <- t * uy
  nx <- ifelse(on_side, sign(ux), lx / a^2)
  ny <- ifelse(on_side, 0, (ly - sgn * yc) / ry^2)
  len <- sqrt(nx^2 + ny^2)
  nx <- nx / len
  ny <- ny / len
  ca <- cospi(ang / 180)
  sa <- sinpi(ang / 180)
  list(
    x = s@center@x + lx * ca - ly * sa,
    y = s@center@y + lx * sa + ly * ca,
    nx = nx * ca - ny * sa,
    ny = nx * sa + ny * ca
  )
}

#' Check the geometry of cylinders
#' @keywords internal
#' @noRd
cylinder_check <- function(width, height, cap_height, n,
                           call = rlang::caller_env()) {
  if (any(width <= 0) || any(height <= 0) || any(cap_height <= 0)) {
    cli::cli_abort(
      "{.arg width}, {.arg height}, and {.arg cap_height} must be positive.",
      call = call
    )
  }
  if (any(cap_height > height + 1e-12)) {
    cli::cli_abort(
      "{.arg cap_height} must not be more than {.arg height}.",
      call = call
    )
  }
  if (any(n < 2)) {
    cli::cli_abort("{.arg n} must be at least 2.", call = call)
  }
  invisible(TRUE)
}

#' Turn a cylinder so that it points up the image of its own up direction
#' @param up the direction (degrees) of the image of the cylinder's up
#' @keywords internal
#' @noRd
cylinder_set_up <- function(x, up) {
  x@angle <- degree(up - 90)
  x
}

ob_cylinder_props <- list(
  ## primary ----
  primary = list(
    width = S7::class_numeric,
    height = S7::class_numeric,
    cap_height = S7::class_numeric,
    angle = ob_angle_or_character
  ),
  ## extra ----
  extra = list(
    label = label_or_character_or_angle,
    n = S7::class_numeric
  ),
  ## derived ----
  derived = list(
    area = S7::new_property(getter = \(self) {
      # the box less the four corners outside the half ellipses at the ends
      self@width * self@height -
        (self@width * self@cap_height) * (1 - pi / 4)
    }),
    bounding_box = S7::new_property(getter = \(self) {
      # the outline is the convex hull of the two end ellipses, so its reach
      # in a direction u is yc |u . up| + sqrt((a u . right)^2 +
      # (ry u . up)^2)
      a <- self@width / 2
      ry <- self@cap_height / 2
      yc <- self@height / 2 - ry
      th <- c(self@angle) * 360
      ca <- cospi(th / 180)
      sa <- sinpi(th / 180)
      # u = (1, 0): u . right = ca, u . up = -sa; u = (0, 1): sa and ca
      hx <- yc * abs(sa) + sqrt((a * ca)^2 + (ry * sa)^2)
      hy <- yc * abs(ca) + sqrt((a * sa)^2 + (ry * ca)^2)
      ob_rectangle(
        southwest = ob_point(
          min(self@center@x - hx),
          min(self@center@y - hy)
        ),
        northeast = ob_point(
          max(self@center@x + hx),
          max(self@center@y + hy)
        )
      )
    }),
    length = S7::new_property(getter = \(self) {
      nrow(self@tibble)
    }),
    polygon = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        o <- cylinder_curves(
          s@center@x, s@center@y, s@width, s@height, s@cap_height,
          c(s@angle) * 360, s@n
        )$outline
        ob_polygon(ob_point(o$x, o$y), style = s@style)
      })
    }),
    rim = S7::new_property(getter = \(self) {
      map_ob(self, \(s) {
        r <- cylinder_curves(
          s@center@x, s@center@y, s@width, s@height, s@cap_height,
          c(s@angle) * 360, s@n
        )$rim
        ob_path(ob_point(r$x, r$y), color = s@color, linewidth = s@linewidth,
                linetype = s@linetype)
      })
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(cylinder_styles, prop, object = self) |>
          `names<-`(cylinder_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% cylinder_styles]
        rlang::inject(set_props(self, !!!s_list))
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@center@x,
        y = self@center@y,
        width = self@width,
        height = self@height,
        cap_height = self@cap_height,
        angle = c(self@angle) * 360,
        n = self@n,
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
        p <- cylinder_each(self, theta, \(s, deg) {
          r <- cylinder_ray(s, deg)
          ob_point(r$x + distance * r$nx, r$y + distance * r$ny)
        })
        rlang::inject(set_props(p, !!!rlang::list2(...)))
      }
    }),
    point_at = S7::new_property(S7::class_function, getter = function(self) {
      \(theta = degree(0), ...) {
        if (!S7::S7_inherits(theta, ob_angle)) {
          theta <- degree(theta)
        }
        p <- cylinder_each(self, theta, \(s, deg) {
          r <- cylinder_ray(s, deg)
          ob_point(r$x, r$y)
        })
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

#' Apply a function of one cylinder and angles (degrees) to each cylinder
#'
#' One cylinder takes every angle at once; several are paired with the
#' angles. An `NA` angle gives an `NA` point, as for circles and ellipses.
#' @keywords internal
#' @noRd
cylinder_each <- function(self, theta, f) {
  deg <- c(theta) * 360
  one <- \(s, d) {
    out <- f(s, ifelse(is.na(d), 0, d))
    if (anyNA(d)) {
      out <- ob_point(ifelse(is.na(d), NA_real_, out@x), ifelse(is.na(d), NA_real_, out@y))
    }
    out
  }
  if (self@length == 1) {
    return(one(self, deg))
  }
  purrr::map2(unbind(self), deg, one) |>
    bind()
}

cylinder_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow"
)

#' The ob_cylinder class
#'
#' A cylinder, the flowchart shape for a database or stored data: two
#' straight sides and elliptical ends, with the front rim of the top drawn
#' across it, as TikZ's `cylinder` shape. Before it is turned by `angle`, it
#' stands upright in a box `width` wide and `height` high, so cylinders line
#' up with rectangles of the same size. Its center is the middle of that box.
#' The outline and the rim are drawn in the cylinder's `color`, `linewidth`,
#' and `linetype`: black when no color is set, and not at all with
#' `color = NA`.
#' Like other shapes with a center, cylinders can be placed, connected,
#' moved, rotated, and rescaled, and their edges can be found with
#' `@point_at()` and [intersection()].
#' @export
#' @returns [`ob_cylinder`] object
#' @param center point at the center of the cylinder
#' @param width Width of the cylinder, the length of the ends' long axes
#' @param height Height of the cylinder, from the top of its top to the
#'   bottom of its bottom
#' @param cap_height Height of each elliptical end, from its front to its
#'   back. Defaults to `width / 4`. At most `height`.
#' @param angle Rotation of the cylinder, counterclockwise. At 0 it stands
#'   upright, with its rim at the top.
#' @param label A character, angle, or label object
#' @param n Number of points used to draw each half ellipse of the ends
#'   (default 50)
#' @param x x-coordinate of center point. If specified, overrides
#'   x-coordinate of `@center`.
#' @param y y-coordinate of center point. If specified, overrides
#'   y-coordinate of `@center`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @param style Gets and sets the styles associated with [`ob_cylinder`]
#' @prop aesthetics A list of information about the object's aesthetic
#'   properties
#' @prop area The area of each cylinder's outline
#' @prop bounding_box a rectangle that contains all the cylinders
#' @prop length The number of cylinders in the [`ob_cylinder`] object
#' @prop angle_at A function that finds the angle from the center to a point
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to `ggforce::geom_shape`.
#' @prop normal_at A function that finds a point at a distance from the edge,
#'   straight out from it, at an angle (or in the direction of a point) from
#'   the center
#' @prop point_at A function that finds the point on the edge at an angle
#'   from the center
#' @prop polygon The outlines of the cylinders, as an [`ob_polygon`]
#' @prop rim The front rims of the tops, as an [`ob_path`]
#' @prop tangent_at A function that finds the line along the edge at an
#'   angle from the center
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles
#'   used by `ggforce::geom_shape`.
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
#' query <- ob_rectangle(
#'   center = ob_point(0, 0),
#'   width = 2,
#'   height = 1,
#'   label = "Query",
#'   color = "black"
#' )
#' db <- ob_cylinder(
#'   center = ob_point(3, 0),
#'   width = 1.5,
#'   height = 1.6,
#'   label = "Records",
#'   fill = "#DEEFEC",
#'   color = "black"
#' )
#' ggdiagram(font_size = 14) +
#'   query +
#'   db +
#'   connect(query, db)
#' @template properties
ob_cylinder <- S7::new_class(
  name = "ob_cylinder",
  parent = centerpoint,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!ob_cylinder_props$primary,
    !!!ob_cylinder_props$extra,
    !!!ob_style@properties[cylinder_styles],
    !!!ob_cylinder_props$derived,
    !!!compass_props,
    !!!ob_polygon_props$funs["geom"],
    !!!ob_cylinder_props$funs,
    !!!ob_polygon_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    width = 1,
    height = 1.5,
    cap_height = numeric(0),
    angle = 0,
    label = character(0),
    n = 50,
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
    style <- style_with_defaults(style, cylinder_styles)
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

    cy_style <- ob_style() +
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

    non_empty_list <- get_non_empty_props(cy_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      width = width,
      height = height,
      angle = c(angle),
      n = n
    )
    d$cap_height <- if (length(cap_height) == 0) {
      d$width / 4
    } else {
      rep_len(cap_height, nrow(d))
    }
    cylinder_check(d$width, d$height, d$cap_height, d$n)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center <- set_props(center, x = d$x, y = d$y)

    label <- centerpoint_label(
      label,
      center = center,
      d = d,
      shape_name = "ob_cylinder"
    )

    # If there is one cylinder but many labels, make one per label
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
      cap_height = d$cap_height,
      angle = turn(d$angle),
      label = label,
      n = d$n,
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

# Methods for cylinders ----

S7::method(get_tibble, ob_cylinder) <- function(x) {
  d <- x@tibble |>
    dplyr::rename(x0 = "x", y0 = "y") |>
    dplyr::mutate(group = dplyr::row_number())
  o <- purrr::pmap(
    list(d$x0, d$y0, d$width, d$height, d$cap_height, d$angle, d$n),
    \(...) {
      oo <- cylinder_curves(...)$outline
      tibble::tibble(x = oo$x, y = oo$y)
    }
  )
  d |>
    dplyr::mutate(v = o) |>
    dplyr::select(
      -"x0",
      -"y0",
      -"width",
      -"height",
      -"cap_height",
      -"angle",
      -"n"
    ) |>
    tidyr::unnest("v")
}

S7::method(get_tibble_defaults, ob_cylinder) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  ) |>
    default_outline()
}

#' The front rims of cylinders, as a layer drawn in their border styles
#' @keywords internal
#' @noRd
cylinder_rim_layer <- function(x, ...) {
  d <- get_tibble_defaults(x)
  overrides <- get_non_empty_props(quiet_style(...))
  st <- d[!duplicated(d$group), ]
  # unset styles are drawn with the defaults the outline is drawn with
  def <- default_style_geom_shape()
  for (nm in c("color", "linewidth", "linetype")) {
    if (!(nm %in% names(st))) {
      st[[nm]] <- rep_len(S7::prop(def, nm), nrow(st))
    }
  }
  for (nm in intersect(c("color", "linewidth", "linetype"), names(overrides))) {
    st[[nm]] <- rep_len(overrides[[nm]], nrow(st))
  }
  tb <- x@tibble
  rims <- purrr::pmap(
    list(tb$x, tb$y, tb$width, tb$height, tb$cap_height, tb$angle, tb$n),
    \(...) {
      r <- cylinder_curves(...)$rim
      tibble::tibble(x = r$x, y = r$y)
    }
  )
  rd <- tibble::tibble(
    group = st$group,
    color = st$color,
    linewidth = st$linewidth,
    linetype = st$linetype,
    v = rims
  ) |>
    tidyr::unnest("v")
  # a cylinder with no border (color NA) has no rim
  rd <- rd[!is.na(rd$color), ]
  if (nrow(rd) == 0) {
    return(NULL)
  }
  ggplot2::geom_path(
    data = rd,
    mapping = ggplot2::aes(
      x = .data$x,
      y = .data$y,
      group = .data$group,
      colour = I(.data$color),
      linewidth = I(.data$linewidth),
      linetype = I(.data$linetype)
    ),
    inherit.aes = FALSE,
    show.legend = FALSE,
    lineend = "round"
  )
}

S7::method(as.geom, ob_cylinder) <- function(x, ...) {
  gp <- list(as.geom(S7::super(x, has_style), ...))
  rim <- cylinder_rim_layer(x, ...)
  if (!is.null(rim)) {
    gp <- c(gp, list(rim))
  }
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- c(gp, list(as.geom(x@label, label_shape = x)))
  }
  gp
}

S7::method(str, ob_cylinder) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("center", "width", "height", "cap_height", "angle")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(`[`, ob_cylinder) <- function(x, i, j) {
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
    data2shape(ob_cylinder)
  z@label <- na2zero(x@label[i])
  z
}

# Arrays of cylinders ----

S7::method(ob_array, ob_cylinder) <- function(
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
  rlang::inject(ob_cylinder(
    !!!array_args(
      list(
        center = sa$p_center,
        width = x@width,
        height = x@height,
        cap_height = x@cap_height,
        angle = x@angle,
        n = x@n,
        style = x@style
      ),
      sa$dots
    )
  ))
}
