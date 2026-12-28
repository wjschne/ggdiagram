brace_styles <- c(
  "alpha",
  "color",
  "lineend",
  "linejoin",
  "linewidth",
  "linetype",
  "n"
)

# Brace geometry ----

# Points along a curly brace from (x1, y1) to (x2, y2), with its tip `depth`
# to the left of the direction from the first point to the second (to the
# right if `depth` is negative), at `position` (0 to 1) of the way along.
# `position` splits the brace into two sections, from the first point to the
# tip and from the tip to the second. Each section is two quarter ellipses
# (cubic Bezier curves), each rising half the depth, with a straight run
# between them. `curvature` is the proportion of the shorter section that is
# curved: at 1 its quarter ellipses meet, with no straight run, and at 0 the
# corners are square. The longer section uses the same quarter ellipses, so
# the two sections curl alike and the extra length is straight.
# Without a point (`pointed = FALSE`), the brace is a bracket: one quarter
# ellipse rises the full depth at each end, and `curvature` is the proportion
# of the shorter section that each one spans (so at `position = 0.5` and
# `curvature = 1`, the bracket is half an ellipse). A number in `radius`
# replaces `curvature`: it is the width of every quarter ellipse, cut down
# if needed to what `curvature = 1` gives. `offset` moves the whole
# brace perpendicular to the line from the first point to the second, toward
# the tip if positive.
brace_points <- function(
  x1,
  y1,
  x2,
  y2,
  depth,
  position = 0.5,
  curvature = 1,
  pointed = TRUE,
  offset = 0,
  radius = NA,
  n = 101
) {
  len <- sqrt((x2 - x1)^2 + (y2 - y1)^2)
  theta <- atan2(y2 - y1, x2 - x1)
  # move the ends toward the tip; the brace is then drawn from there
  shift <- offset * brace_side(depth)
  x1 <- x1 - shift * sin(theta)
  y1 <- y1 + shift * cos(theta)
  # control-point distance that makes a cubic Bezier curve a quarter ellipse
  k <- 4 / 3 * (sqrt(2) - 1)
  t <- seq(0, 1, length.out = max(2, ceiling(n / 4)))
  # quarter ellipse from (u0, v0) to (u1, v1), leaving its start vertically
  # if `rise_first`, horizontally otherwise
  quarter <- function(u0, v0, u1, v1, rise_first) {
    du <- u1 - u0
    dv <- v1 - v0
    p <- if (rise_first) {
      rbind(c(u0, v0), c(u0, v0 + k * dv), c(u1 - k * du, v1), c(u1, v1))
    } else {
      rbind(c(u0, v0), c(u0 + k * du, v0), c(u1, v1 - k * dv), c(u1, v1))
    }
    bezier::bezier(t, p = p)
  }
  # the widest the quarter ellipses can be: the shorter section's share
  widest <- min(position, 1 - position) * len / ifelse(pointed, 2, 1)
  rx <- if (is.na(radius)) curvature * widest else min(radius, widest)
  if (pointed) {
    h <- depth / 2
    # one section, from its end at (0, 0) to the tip at (a, depth)
    section <- function(a) {
      rbind(quarter(0, 0, rx, h, TRUE), quarter(a - rx, h, a, depth, FALSE))
    }
    other <- section((1 - position) * len)
    other <- other[rev(seq_len(nrow(other))), , drop = FALSE]
    other[, 1] <- len - other[, 1]
    uv <- rbind(section(position * len), other)
  } else {
    uv <- rbind(
      quarter(0, 0, rx, depth, TRUE),
      quarter(len - rx, depth, len, 0, FALSE)
    )
  }
  tibble::tibble(
    x = x1 + uv[, 1] * cos(theta) - uv[, 2] * sin(theta),
    y = y1 + uv[, 1] * sin(theta) + uv[, 2] * cos(theta)
  )
}

# 1 if the tip is to the left of the direction from the first point to the
# second, -1 if it is to the right
brace_side <- function(depth) {
  ifelse(depth < 0, -1, 1)
}

# The tip of each brace
brace_tip <- function(p1, p2, depth, position = 0.5, offset = 0) {
  d <- p2 - p1
  p1 +
    d * position +
    ob_polar(theta = d@theta + degree(90), r = depth + offset * brace_side(depth))
}

# Puts a label with no center at the tip of each brace, on the side the
# brace points to (CLASS-5: a brace's label goes at its tip, not at a
# position along it)
brace_place_label <- function(label, p1, p2, depth, position, offset) {
  if (!S7::S7_inherits(label, ob_label)) {
    return(label)
  }
  if (all(label@center == ob_point(0, 0))) {
    label@center <- brace_tip(p1, p2, depth, position, offset)
    if (all(length(label@hjust) == 0) && all(length(label@vjust) == 0)) {
      outward <- (p2 - p1)@theta + degree(ifelse(depth < 0, -90, 90))
      label@hjust <- polar2just(outward, 1.2, axis = "h")
      label@vjust <- polar2just(outward, 1.2, axis = "v")
    }
  }
  label
}

brace_props <- list(
  # primary ----
  primary = list(
    p1 = S7::new_property(class = ob_point),
    p2 = S7::new_property(class = ob_point),
    depth = S7::new_property(class = S7::class_numeric),
    position = S7::new_property(class = S7::class_numeric),
    curvature = S7::new_property(class = S7::class_numeric),
    pointed = S7::new_property(class = S7::class_logical),
    offset = S7::new_property(class = S7::class_numeric),
    radius = S7::new_property(class = S7::class_numeric)
  ),
  extra = list(
    label = S7::new_property(label_or_character_or_angle)
  ),
  styles = ob_style@properties[brace_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- self@polygon |>
        dplyr::summarise(
          xmin = min(x),
          xmax = max(x),
          ymin = min(y),
          ymax = max(y)
        )
      ob_rectangle(
        fill = NA,
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    length = S7::new_property(getter = function(self) {
      length(self@p1@x)
    }),
    polygon = S7::new_property(getter = function(self) {
      get_tibble(self) |>
        dplyr::select(group, x, y)
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(brace_styles, prop, object = self) |>
          `names<-`(brace_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% brace_styles]
        rlang::inject(S7::set_props(self, !!!s_list))
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@p1@x,
        y = self@p1@y,
        xend = self@p2@x,
        yend = self@p2@y,
        depth = self@depth,
        position = self@position,
        curvature = self@curvature,
        pointed = self@pointed,
        offset = self@offset,
        radius = self@radius,
        alpha = self@alpha,
        color = self@color,
        lineend = self@lineend,
        linejoin = self@linejoin,
        linewidth = self@linewidth,
        linetype = self@linetype,
        n = self@n,
        id = self@id
      )
      shape_tibble(d)
    }),
    tip = S7::new_property(getter = function(self) {
      brace_tip(self@p1, self@p2, self@depth, self@position, self@offset)
    })
  ),
  # functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    })
  ),
  # info ----
  info = list(
    aesthetics = S7::new_property(getter = function(self) {
      class_aesthetics_list(
        geom = ggplot2::geom_path,
        mappable_bare = character(0),
        mappable_identity = c("color", "linewidth", "linetype", "alpha"),
        not_mappable = c("lineend", "linejoin", "linemitre"),
        required_aes = c("x", "y", "group"),
        omit_names = c("label", "n"),
        inherit.aes = FALSE,
        style = brace_styles
      )
    })
  )
)

# ob_brace ----

#' The ob_brace class
#'
#' A curly brace between two points, for grouping objects (e.g., the
#' indicators of a latent variable) or marking a span. The tip points to the
#' left of the direction from `p1` to `p2`, so a brace from (0, 0) to (2, 0)
#' points up. Swap the points, or give a negative `depth`, to point it the
#' other way. The tip is in the middle unless `position` moves it.
#' `curvature` sets how much of the brace is curved rather than straight,
#' `curvature = 0` makes a square brace, and `pointed = FALSE` removes the
#' tip, making a bracket.
#'
#' A label with no `center` goes beyond the tip, on the side the brace points
#' to. `connect()` starts or ends a connector at the tip.
#' @param p1 starting point ([`ob_point`])
#' @param p2 end point ([`ob_point`])
#' @param depth distance from the line between `p1` and `p2` to the tip.
#'   Negative values point the brace the other way.
#' @param position where the tip is, from 0 (at `p1`) to 1 (at `p2`). The
#'   default, 0.5, puts it in the middle.
#' @param curvature the proportion of the brace that is curved, from 0 to 1.
#'   The tip splits the brace into two sections, each made of two quarter
#'   ellipses with a straight run between them. `curvature` is the
#'   proportion of the shorter section that is curved. Ignored where
#'   `radius` is a number.
#' @param radius the width of each quarter ellipse, in plot units, in place
#'   of `curvature`. If `NA` (the default), `curvature` sets the width. A
#'   number keeps the curls the same size whatever the brace's length; for
#'   quarter circles, use half of `depth` (or all of `depth` for a bracket,
#'   whose quarter ellipses rise the whole depth). It is cut down to what
#'   `curvature = 1` gives if the brace is too short for it.
#' @param pointed if `TRUE` (the default), the brace has a tip. If `FALSE`,
#'   it is a bracket that rises from each end to `depth`; `@tip` and the
#'   label are then at `depth`, at `position`.
#' @param offset distance to move the brace perpendicular to the line between
#'   `p1` and `p2`: toward the side the tip points to if positive, away from
#'   it if negative. `p1` and `p2` are kept as given. Use it to leave a gap
#'   between a brace and the objects it groups.
#' @param label A character, angle, or [`ob_label`] object, placed beyond the
#'   tip
#' @param n Number of points used to draw each brace
#' @param x overrides the x-coordinate of `p1`
#' @param y overrides the y-coordinate of `p1`
#' @param xend overrides the x-coordinate of `p2`
#' @param yend overrides the y-coordinate of `p2`
#' @param style a style list
#' @inherit ob_style params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the brace's aesthetic
#'   properties
#' @prop bounding_box A rectangle that contains all the braces
#' @prop geom A function that converts the object to a geom. Any additional
#'   parameters are passed to [ggplot2::geom_path()].
#' @prop length The number of braces in the object
#' @prop polygon A [`tibble::tibble`] of the points used to draw the braces,
#'   with a `group` column for each brace
#' @prop tibble Gets a [`tibble::tibble`] containing the end points, depth,
#'   position, curvature, whether it is pointed, offset, radius, and styles of each
#'   brace
#' @prop tip The tip of each brace ([`ob_point`])
#' @examples
#' items <- ob_rectangle(
#'   center = ob_point(0:2 * 1.5, 0),
#'   width = 1,
#'   height = 0.5,
#'   label = paste0("X", 1:3)
#' )
#' # Left to right, so the brace points up
#' # (offset leaves a gap between the brace and the items)
#' b_above <- ob_brace(items[1]@northwest, items[3]@northeast, offset = 0.1)
#' # Right to left, so the brace points down, with a label below its tip
#' b_below <- ob_brace(
#'   items[3]@southeast,
#'   items[1]@southwest,
#'   offset = 0.1,
#'   label = "Indicators"
#' )
#' latent <- ob_circle(ob_point(1.5, 2), radius = 0.5, label = "F")
#' ggdiagram() +
#'   items +
#'   b_above +
#'   b_below +
#'   latent +
#'   connect(latent, b_above, resect = 1)
#' @export
#' @returns ob_brace object
#' @template properties
ob_brace <- S7::new_class(
  name = "ob_brace",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!brace_props$primary,
    !!!brace_props$extra,
    !!!brace_props$styles,
    !!!brace_props$derived,
    !!!brace_props$funs,
    !!!brace_props$info
  ),
  constructor = function(
    p1 = S7::class_missing,
    p2 = S7::class_missing,
    depth = 0.25,
    position = 0.5,
    curvature = .5,
    pointed = TRUE,
    offset = 0,
    radius = NA,
    label = character(0),
    n = 101,
    alpha = numeric(0),
    color = character(0),
    lineend = numeric(0),
    linejoin = numeric(0),
    linewidth = numeric(0),
    linetype = numeric(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    xend = numeric(0),
    yend = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, brace_styles)
    id <- as.character(id)

    if ((length(x) > 0) || (length(y) > 0)) {
      p1 <- ob_point(
        if (length(x) > 0) x else 0,
        if (length(y) > 0) y else 0
      )
    }
    if ((length(xend) > 0) || (length(yend) > 0)) {
      p2 <- ob_point(
        if (length(xend) > 0) xend else 0,
        if (length(yend) > 0) yend else 0
      )
    }
    if (length(p1) == 0 || length(p2) == 0) {
      cli::cli_abort(
        "{.arg p1} and {.arg p2} must be {.cls ob_point} objects with one or more points."
      )
    }
    if (!is.numeric(depth)) {
      cli::cli_abort(
        "{.arg depth} must be numeric, not {.obj_type_friendly {depth}}."
      )
    }
    if (!is.numeric(position) || any(position < 0 | position > 1, na.rm = TRUE)) {
      cli::cli_abort(c(
        "{.arg position} must be a number from 0 to 1.",
        x = "It is {.val {position}}."
      ))
    }
    if (!is.numeric(curvature) || any(curvature < 0 | curvature > 1, na.rm = TRUE)) {
      cli::cli_abort(c(
        "{.arg curvature} must be a number from 0 to 1.",
        x = "It is {.val {curvature}}."
      ))
    }
    if (!is.numeric(offset)) {
      cli::cli_abort(
        "{.arg offset} must be numeric, not {.obj_type_friendly {offset}}."
      )
    }
    if (is.logical(radius) && all(is.na(radius))) {
      radius <- as.numeric(radius)
    }
    if (!is.numeric(radius) || any(radius < 0, na.rm = TRUE)) {
      cli::cli_abort(c(
        "{.arg radius} must be {.code NA} or a number of at least 0.",
        x = "It is {.val {radius}}."
      ))
    }
    if (!is.logical(pointed) || anyNA(pointed)) {
      cli::cli_abort(
        "{.arg pointed} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {pointed}}."
      )
    }

    # Points' styles, then `style`, then supplied arguments, then `...`
    # (ARG-2a)
    b_style <- p1@style +
      p2@style +
      style +
      ob_style(
        alpha = alpha,
        color = color,
        lineend = lineend,
        linejoin = linejoin,
        linewidth = linewidth,
        linetype = linetype,
        n = n,
        id = id
      ) +
      ob_style(...)

    d <- get_non_empty_tibble(list(
      p1x = p1@x,
      p1y = p1@y,
      p2x = p2@x,
      p2y = p2@y,
      depth = depth,
      position = position,
      curvature = curvature,
      pointed = pointed,
      offset = offset,
      radius = radius
    ))

    non_empty_list <- get_non_empty_props(b_style)
    non_empty_list <- non_empty_list[names(non_empty_list) %in% c(brace_styles, "id")]
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    if (
      is.character(label) ||
        is.numeric(label) ||
        S7::S7_inherits(label, ob_angle)
    ) {
      if (length(label) > 0) {
        label <- ob_label(label)
        label@style <- b_style + label@style
      }
    }
    if (length(label) == 0) {
      label <- character(0)
    }
    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    p1 <- set_props(p1, x = d$p1x, y = d$p1y)
    p2 <- set_props(p2, x = d$p2x, y = d$p2y)
    label <- brace_place_label(label, p1, p2, d$depth, d$position, d$offset)

    S7::new_object(
      S7::S7_object(),
      p1 = p1,
      p2 = p2,
      depth = d$depth,
      position = d$position,
      curvature = d$curvature,
      pointed = d$pointed,
      offset = d$offset,
      radius = d$radius,
      label = label,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      lineend = d[["lineend"]] %||% lineend,
      linejoin = d[["linejoin"]] %||% linejoin,
      linewidth = d[["linewidth"]] %||% linewidth,
      linetype = d[["linetype"]] %||% linetype,
      n = d[["n"]] %||% n,
      id = d[["id"]] %||% id
    )
  }
)

S7::method(str, ob_brace) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c(
    "p1", "p2", "depth", "position", "curvature", "pointed", "offset",
    "radius"
  )),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev, additional = FALSE)
}

S7::method(get_tibble, ob_brace) <- function(x) {
  d <- x@tibble
  n <- d[["n"]] %||% rep(101, nrow(d))
  d$group <- seq_len(nrow(d))
  d$p_unnest <- purrr::pmap(
    list(
      d$x, d$y, d$xend, d$yend, d$depth, d$position, d$curvature, d$pointed,
      d$offset, d$radius, n
    ),
    brace_points
  )
  d |>
    dplyr::select(-dplyr::any_of(c(
      "x", "y", "xend", "yend", "depth", "position", "curvature", "pointed",
      "offset", "radius", "n"
    ))) |>
    tidyr::unnest("p_unnest")
}

S7::method(get_tibble_defaults, ob_brace) <- function(x) {
  sp <- ob_style(
    alpha = 1,
    color = diagram_option("ink"),
    lineend = "butt",
    linejoin = "round",
    linewidth = 0.5,
    linetype = 1
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x", "y", "group"))
}

S7::method(as.geom, ob_brace) <- function(x, ...) {
  gb <- make_geom_helper(
    d = get_tibble_defaults(x),
    user_overrides = get_non_empty_props(quiet_style(...)),
    aesthetics = x@aesthetics
  )
  if (S7::S7_inherits(x@label, ob_label)) {
    gb <- list(gb, as.geom(x@label))
  }
  gb
}

S7::method(`[`, ob_brace) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  d <- as.list(slice_styles(x@tibble, i))
  l <- slice_label(x, i)
  rlang::inject(ob_brace(label = l, !!!d))
}

# A brace and its label move together
brace_move <- function(object, f) {
  object@p1 <- f(object@p1)
  object@p2 <- f(object@p2)
  if (S7::S7_inherits(object@label, ob_label)) {
    object@label@center <- f(object@label@center)
  }
  object
}

S7::method(
  nudge,
  list(ob_brace, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  brace_move(object, \(p) p + ob_point(x, y))
}

S7::method(
  nudge,
  list(ob_brace, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  brace_move(object, \(p) p + ob_point(x, 0))
}

S7::method(
  nudge,
  list(ob_brace, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  brace_move(object, \(p) p + ob_point(0, y))
}

S7::method(
  nudge,
  list(ob_brace, S7::class_missing, S7::class_missing)
) <- function(object, x, y, ...) {
  object
}

S7::method(nudge, list(ob_brace, ob_point, S7::class_missing)) <- function(
  object,
  x,
  y,
  ...
) {
  brace_move(object, \(p) p + x)
}
