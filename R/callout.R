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
                            r = 0, puffs = 10, puff_arc = 135, bubbles = 3) {
  if (type == "cloud") {
    return(callout_cloud_offsets(
      width, height, px, py, pointer_width, puffs, puff_arc, bubbles
    ))
  }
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
    th <- seq(from, from + 90, length.out = 16) * pi / 180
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
                            angle, type, n, vertex_radius = 0, puffs = 10,
                            puff_arc = 135, bubbles = 3) {
  if (length(vertex_radius) == 0) {
    vertex_radius <- 0
  }
  purrr::pmap(
    list(
      cx, cy, width, height, xend, yend, pointer_width, angle, type, n,
      vertex_radius, puffs, puff_arc, bubbles
    ),
    \(x0, y0, w, h, x1, y1, pw, ang, sh, nn, vr, pf, pa, bb) {
      ca <- cospi(ang / 180)
      sa <- sinpi(ang / 180)
      # the tip in the callout's own frame
      px <- (x1 - x0) * ca + (y1 - y0) * sa
      py <- -(x1 - x0) * sa + (y1 - y0) * ca
      o <- callout_offsets(w, h, px, py, pw, sh, nn, vr, pf, pa, bb)
      list(
        x = x0 + o$dx * ca - o$dy * sa,
        y = y0 + o$dx * sa + o$dy * ca,
        bx = x0 + (o$bx %||% numeric(0)) * ca - (o$by %||% numeric(0)) * sa,
        by = y0 + (o$bx %||% numeric(0)) * sa + (o$by %||% numeric(0)) * ca,
        bg = o$bg %||% numeric(0)
      )
    }
  )
}

#' The outline of one cloud callout and its bubbles
#'
#' The body is a cloud (`cloud_offsets()`). Its bubbles are circles on the
#' line from where that line leaves the body to the tip: the first,
#' `pointer_width` across, just touches the body, and they shrink to half
#' that, the last centered on the tip. A tip inside the body draws none.
#' @returns a list of `dx` and `dy` (the body), and `bx`, `by`, and `bg` (the
#'   bubbles' outlines and their numbers), empty when there are none
#' @keywords internal
#' @noRd
callout_cloud_offsets <- function(width, height, px, py, pointer_width,
                                  puffs, puff_arc, bubbles) {
  o <- cloud_offsets(width, height, puffs, puff_arc)
  o$bx <- o$by <- o$bg <- numeric(0)
  if (bubbles == 0 || (px == 0 && py == 0)) {
    return(o)
  }
  deg <- atan2(py, px) * 180 / pi
  e <- polygon_ray(0, 0, o$dx, o$dy, deg)
  if (is.na(e$x) || px^2 + py^2 <= e$x^2 + e$y^2) {
    return(o)
  }
  len <- sqrt((px - e$x)^2 + (py - e$y)^2)
  ux <- (px - e$x) / len
  uy <- (py - e$y) / len
  r1 <- pointer_width / 2
  j <- seq_len(bubbles)
  r <- if (bubbles == 1) r1 else r1 * (1 - 0.5 * (j - 1) / (bubbles - 1))
  # from touching the body to the tip
  along <- if (bubbles == 1) len else r1 + (len - r1) * (j - 1) / (bubbles - 1)
  th <- seq(0, 2 * pi, length.out = 25)[-25]
  for (i in j) {
    o$bx <- c(o$bx, e$x + ux * along[i] + r[i] * cos(th))
    o$by <- c(o$by, e$y + uy * along[i] + r[i] * sin(th))
    o$bg <- c(o$bg, rep(i, length(th)))
  }
  o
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
    self@vertex_radius,
    self@puffs,
    self@puff_arc,
    self@bubbles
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
  choices <- c("rectangle", "ellipse", "cloud")
  for (s in unique(type)) {
    rlang::arg_match(s, choices, error_arg = "type", error_call = call)
  }
  type
}

callout_outline <- outline_props(callout_corners_of)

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
    puffs = S7::class_numeric,
    puff_arc = S7::class_numeric,
    bubbles = S7::class_numeric,
    n = S7::class_numeric,
    vertex_radius = ob_polygon_props$extra$vertex_radius
  ),
  ## derived ----
  derived = rlang::list2(
    !!!callout_outline$derived,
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
        xend = self@pointer@x,
        yend = self@pointer@y,
        pointer_width = self@pointer_width,
        angle = c(self@angle) * 360,
        type = self@type,
        puffs = if (any(self@type == "cloud")) self@puffs,
        puff_arc = if (any(self@type == "cloud")) self@puff_arc,
        bubbles = if (any(self@type == "cloud")) self@bubbles,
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
  ),
  ## functions ----
  funs = callout_outline$funs
)

#' The ob_callout class
#'
#' A callout: a box, an ellipse, or a cloud with a pointer to what it is
#' about, as a speech bubble, a thought, or a note on a diagram (TikZ's
#' `rectangle callout`, `ellipse callout`, and `cloud callout`, with an
#' absolute pointer). The body is `width` wide and
#' `height` high before it is turned by `angle`. The pointer's tip is the
#' point `pointer`; its base, `pointer_width` wide, sits where the line from
#' the center to the tip crosses the body's edge, kept within that side. A
#' tip inside the body draws no pointer.
#'
#' A cloud callout (`type = "cloud"`) is an [ob_cloud()] whose pointer is a
#' trail of `bubbles` circles: the first, `pointer_width` across, touches
#' the cloud, and they shrink to half that, the last centered on the tip.
#' The bubbles are drawn but are not part of the callout's edge, so
#' `@point_at()`, [inside()], and [intersection()] see only the cloud.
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
#'   Defaults to a third of the shorter of `width` and `height`. For a
#'   cloud, the first bubble's diameter.
#' @param angle Rotation of the body, counterclockwise
#' @param label A character, angle, or label object
#' @param type The body: `"rectangle"` (the default), `"ellipse"`, or
#'   `"cloud"`
#' @param puffs,puff_arc For clouds, the number of puffs (default 10) and
#'   the degrees of arc in each (default 135), as in [ob_cloud()]
#' @param bubbles For clouds, the number of bubbles in the pointer (default
#'   3); 0 draws none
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
#' @prop area The area of each callout, its pointer included (but not a
#'   cloud callout's bubbles)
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
#'   type = "cloud",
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
    type = c("rectangle", "ellipse", "cloud"),
    puffs = 10,
    puff_arc = 135,
    bubbles = 3,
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
      puffs = puffs,
      puff_arc = puff_arc,
      bubbles = bubbles,
      n = n
    )
    k <- nrow(d)
    # binding callouts with clouds to those without leaves these empty
    d$puffs[is.na(d$puffs)] <- 10
    d$puff_arc[is.na(d$puff_arc)] <- 135
    d$bubbles[is.na(d$bubbles)] <- 3
    clouds <- d$type == "cloud"
    if (any(clouds)) {
      cloud_check(d$width[clouds], d$height[clouds], d$puffs[clouds], d$puff_arc[clouds])
      if (any(d$bubbles < 0) || any(d$bubbles != round(d$bubbles))) {
        cli::cli_abort("{.arg bubbles} must be a whole number, 0 or more.")
      }
    }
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
      puffs = d$puffs,
      puff_arc = d$puff_arc,
      bubbles = d$bubbles,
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
  # corners are rounded in the outline itself (see callout_offsets()); a
  # cloud callout's bubbles are drawn first, each as a group of its own, so
  # that the body covers where they meet it
  d <- x@tibble |>
    dplyr::mutate(row = dplyr::row_number()) |>
    dplyr::select(
      -dplyr::any_of(c(
        "x", "y", "width", "height", "xend", "yend", "pointer_width",
        "angle", "type", "puffs", "puff_arc", "bubbles", "n", "vertex_radius"
      ))
    )
  v <- callout_corners_of(x)
  m <- max(vapply(v, \(vv) max(c(0, vv$bg)), numeric(1))) + 1
  d |>
    dplyr::mutate(
      v = lapply(seq_along(v), \(i) {
        vv <- v[[i]]
        tibble::tibble(
          x = c(vv$bx, vv$x),
          y = c(vv$by, vv$y),
          group = (i - 1) * m + c(vv$bg, rep(m, length(vv$x)))
        )
      })
    ) |>
    dplyr::select(-"row") |>
    tidyr::unnest("v")
}

S7::method(get_tibble_defaults, ob_callout) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_shape(),
    required_aes = c("x", "y", "group")
  ) |>
    default_outline()
}

S7::method(as.geom, ob_callout) <- function(x, ...) {
  gp <- as.geom(S7::super(x, has_style), ...)
  if (S7::S7_inherits(x@label, ob_label)) {
    gp <- list(gp, as.geom(x@label, label_shape = x))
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
        puffs = x@puffs,
        puff_arc = x@puff_arc,
        bubbles = x@bubbles,
        n = x@n,
        vertex_radius = x@vertex_radius,
        style = x@style
      ),
      sa$dots
    )
  ))
}
