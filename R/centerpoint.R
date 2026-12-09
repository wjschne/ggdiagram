# Centerpoint ----

# The parent class of shapes with a center (circles, ellipses, arcs,
# rectangles, and regular and Reuleaux polygons). Its methods let any such
# shape be moved, projected onto, placed, and given variances and
# covariances, whatever its class.

centerpoint <- S7::new_class(
  name = "centerpoint",
  package = "ggdiagram",
  parent = xy,
  properties = list(
    center = S7::new_property(
      class = ob_point,
      default = quote(ob_point(0, 0))
    ),
    label = S7::new_property(label_or_character_or_angle),
    xy = S7::new_property(getter = function(self) {
      self@center@xy
    })
  )
)

S7::method(as.geom, centerpoint) <- function(x, ...) {
  gc <- as.geom(S7::super(x, has_style), ...)

  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label)
    gc <- list(gc, gl)
  }
  gc
}

S7::method(`+`, list(centerpoint, ob_point)) <- function(e1, e2) {
  # nocov start
  e1@center <- e1@center + e2
  if (S7::S7_inherits(e1@label, ob_label)) {
    e1@label@center <- e1@label@center + e2
  }
  e1
  # nocov end
}

S7::method(`-`, list(centerpoint, ob_point)) <- function(e1, e2) {
  # nocov start
  e1@center <- e1@center - e2
  if (S7::S7_inherits(e1@label, ob_label)) {
    e1@label@center <- e1@label@center - e2
  }
  e1
  # nocov end
}

S7::method(`+`, list(ob_point, centerpoint)) <- function(e1, e2) {
  # nocov start
  e2@center <- e1 + e2@center
  if (S7::S7_inherits(e2@label, ob_label)) {
    e2@label@center <- e2@label@center + e1
  }
  e2
  # nocov end
}

S7::method(`-`, list(ob_point, centerpoint)) <- function(e1, e2) {
  # nocov start
  e2@center <- e1 - e2@center
  if (S7::S7_inherits(e2@label, ob_label)) {
    e2@label@center <- e2@label@center - e1
  }
  e2
  # nocov end
}

S7::method(`%|-%`, list(centerpoint, ob_point)) <- function(e1, e2) {
  `%|-%`(e1@center, e2)
}

S7::method(`%|-%`, list(ob_point, centerpoint)) <- function(e1, e2) {
  `%|-%`(e1, e2@center)
}

S7::method(`%|-%`, list(centerpoint, centerpoint)) <- function(e1, e2) {
  `%|-%`(e1@center, e2@center)
}

S7::method(`%-|%`, list(centerpoint, ob_point)) <- function(e1, e2) {
  `%-|%`(e1@center, e2)
}

S7::method(`%-|%`, list(ob_point, centerpoint)) <- function(e1, e2) {
  `%-|%`(e1, e2@center)
}

S7::method(`%-|%`, list(centerpoint, centerpoint)) <- function(e1, e2) {
  `%-|%`(e1@center, e2@center)
}

# Projections and midpoints ----

S7::method(projection, list(ob_point, centerpoint)) <- function(
  p,
  object,
  ...
) {
  d <- p - object@center
  object@point_at(d@theta, ...)
}

S7::method(midpoint, list(centerpoint, centerpoint)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  midpoint(connect(x, y), position = position, ...)
}

# Variances and covariances ----

#' @name ob_variance
#' @export
#' @rdname ob_variance
#' @examples
#' theta <- degree(seq(0, 360 - 45, 45))
#' ggdiagram() +
#' {x <- ob_circle(ob_polar(theta, r = 3))} +
#' connect(x, lag_cycle(x, 3), resect = 2) +
#' ob_variance(x,
#'             label = ob_label(LETTERS[seq_along(c(theta))]),
#'             where = theta,
#'             looseness = 1.25)
S7::method(ob_variance, centerpoint) <- function(
  x,
  where = "north",
  theta = 50,
  bend = 0,
  looseness = 1,
  arrow_head = the$arrow_head,
  arrow_fins = the$arrow_head,
  resect = 2,
  style = S7::class_missing,
  ...
) {
  if (!S7::S7_inherits(where, ob_angle)) {
    where <- degree(where)
  }
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  if (!S7::S7_inherits(bend, ob_angle)) {
    bend <- degree(bend)
  }

  p <- purrr::pmap(
    list(
      el = unbind(x),
      th = unbind(theta),
      ww = unbind(where),
      ll = looseness,
      bb = unbind(bend)
    ),
    \(el, th, ww, ll, bb) {
      start_angle <- ww - (th / 2)
      end_angle <- ww + (th / 2)
      s <- el@point_at(start_angle)
      m <- el@point_at(ww)
      e <- el@point_at(end_angle)
      # s_dist <- (s - m)@r * looseness * 2
      # e_dist <- (e - m)@r * looseness * 2
      # m_dist <- (s_dist + e_dist) / 2
      radius <- (s - e)@r * ll

      bind(c(
        s,
        rotate(
          el@normal_at(
            theta = start_angle,
            distance = (s - el@center)@r * ll
          ),
          theta = bb,
          origin = s
        ),
        el@normal_at(
          theta = ww,
          distance = (m - el@center)@r * ll
        ),
        rotate(
          el@normal_at(
            theta = end_angle,
            distance = (e - el@center)@r * ll
          ),
          theta = bb * -1,
          origin = e
        ),
        e
      ))
    }
  )

  dots <- rlang::list2(...)

  l <- character(0)

  if (!is.null(dots$label)) {
    l <- dots$label
    dots$label <- NULL
  }

  # The generic has put the defaults of unsupplied arguments beneath
  # `style`; the variance's own linewidth and arrowhead length go there too,
  # so that supplied arguments, `style`, and `...` override them (ARG-2a)
  style <- ob_style(linewidth = 0.5, arrowhead_length = 7) + style

  rlang::inject(ob_bezier(
    p = p,
    label = l,
    label_sloped = FALSE,
    arrow_head = arrow_head,
    arrow_fins = arrow_fins,
    resect = resect,
    style = style,
    !!!dots
  ))
}

# Covariances drawn as arcs ----

#' Warn about Bezier settings given to a covariance arc
#' @keywords internal
#' @noRd
covariance_arc_check <- function(curve, bend, looseness, call) {
  if (curve != "arc") {
    return(invisible())
  }
  given <- c(
    bend = any(c(bend) != 0),
    looseness = any(looseness != 1)
  )
  if (any(given)) {
    ignored <- names(given)[given]
    cli::cli_warn(
      c(
        "{.arg {ignored}} {cli::qty(length(ignored))}do{?es/} not apply to arcs, so {?it is/they are} ignored.",
        i = "Use {.arg theta} (or {.arg where}) to set how round the arc is."
      ),
      call = call
    )
  }
  invisible()
}

#' The arc of a covariance from its end points and starting direction
#'
#' A circular arc from `s` to `e` that leaves `s` in direction `dir` meets
#' the chord at the same angle (`phi`) at both ends, and its central angle
#' is `2 * phi`.
#' @param p a list with, for each covariance, `s` and `e` (`ob_point`s) and
#'   `dir` (an `ob_angle`)
#' @keywords internal
#' @noRd
covariance_arc <- function(
  p,
  label,
  arrow_head,
  arrowhead_length,
  resect,
  style,
  dots,
  call
) {
  # lapply(), not purrr::map(), which would wrap the error below (CODE-2)
  parts <- lapply(p, \(pp) {
    chord <- pp$e - pp$s
    # signed angle (in turns) from the chord to the direction of departure
    phi <- ((c(degree(pp$dir)) - c(degree(chord@theta)) + 0.5) %% 1) - 0.5
    if (abs(phi) < 1e-9 || abs(abs(phi) - 0.5) < 1e-9) {
      cli::cli_abort(
        c(
          "A covariance arc cannot leave along the line between the objects.",
          i = "Give {.arg theta} a value between 0 and 180 degrees, not 0 or 180."
        ),
        call = call
      )
    }
    r <- chord@r / (2 * abs(sinpi(2 * phi)))
    # the center is beside s, on the side toward which the arc turns
    center <- pp$s + ob_polar(degree(pp$dir) - sign(phi) * degree(90), r = r)
    start <- c(degree((pp$s - center)@theta))
    end <- c(degree((pp$e - center)@theta))
    # an arc that leaves to the left of the chord turns clockwise
    if (phi > 0 && end > start) end <- end - 1
    if (phi < 0 && end < start) end <- end + 1
    list(x = center@x, y = center@y, r = r, start = start, end = end)
  })
  get <- \(nm) vapply(parts, \(pp) pp[[nm]], numeric(1))
  rlang::inject(ob_arc(
    center = ob_point(get("x"), get("y")),
    radius = get("r"),
    start = turn(get("start")),
    end = turn(get("end")),
    label = label,
    label_sloped = FALSE,
    arrow_head = arrow_head,
    arrow_fins = arrow_head,
    arrowhead_length = arrowhead_length,
    resect = resect,
    style = style,
    !!!dots
  ))
}

#' @name ob_covariance
#' @export
#' @rdname ob_covariance
#' @examples
#' ggdiagram() +
#'   {x <- ob_circle(ob_point(c(-2, 2), 0))} +
#'   ob_covariance(x = x[1],
#'                 y = x[2],
#'                 label = ob_label("A"))
#'
#' # A circular arc instead of a Bezier curve
#' ggdiagram() +
#'   x +
#'   ob_covariance(x[1], x[2], curve = "arc", label = ob_label("A"))
S7::method(ob_covariance, list(centerpoint, centerpoint)) <- function(
  x,
  y,
  where = NULL,
  theta = 45,
  bend = 0,
  looseness = 1,
  curve = c("bezier", "arc"),
  arrow_head = the$arrow_head,
  arrowhead_length = 7,
  resect = 2,
  style = S7::class_missing,
  ...
) {
  curve <- rlang::arg_match(curve, error_call = rlang::caller_env())
  covariance_arc_check(curve, bend, looseness, call = rlang::caller_env())
  if (!S7::S7_inherits(where, ob_angle) && !is.null(where)) {
    where <- degree(where)
  }
  if (!S7::S7_inherits(theta, ob_angle)) {
    theta <- degree(theta)
  }
  if (!S7::S7_inherits(bend, ob_angle)) {
    bend <- degree(bend)
  }

  p <- purrr::pmap(
    .l = list(
      xx = unbind(x),
      yy = unbind(y),
      bb = unbind(bend)
    ),
    .f = \(xx, yy, bb) {
      if (is.null(where)) {
        d_xy <- yy@center - xx@center
        x_angle <- d_xy@theta + theta
        y_angle <- d_xy@theta + degree(180) - theta
      } else {
        x_angle <- where
        y_angle <- degree(180) - where
      }
      s <- xx@point_at(x_angle)
      e <- yy@point_at(y_angle)
      if (curve == "arc") {
        # the arc leaves along the normal at s, as the Bezier curve does
        dir <- (xx@normal_at(theta = x_angle, distance = 1) - s)@theta
        return(list(s = s, e = e, dir = dir))
      }
      m_dist <- looseness * (s - e)@r / 2

      bind(c(
        s,
        rotate(
          xx@normal_at(theta = x_angle, distance = m_dist),
          theta = bb,
          origin = s
        ),
        rotate(
          yy@normal_at(theta = y_angle, distance = m_dist),
          theta = bb * -1,
          origin = e
        ),
        e
      ))
    }
  )

  dots <- rlang::list2(...)
  l <- character(0)

  if (!is.null(dots$label)) {
    l <- dots$label
    if (!S7::S7_inherits(l, ob_label)) {
      l <- ob_label(l)
    }
    dots$label <- NULL
  }

  if (curve == "arc") {
    return(covariance_arc(
      p,
      label = l,
      arrow_head = arrow_head,
      arrowhead_length = arrowhead_length,
      resect = resect,
      style = style,
      dots = dots,
      call = rlang::caller_env()
    ))
  }

  # The generic has put the defaults of unsupplied arguments (and fins that
  # match the default head) beneath `style` (ARG-2a)
  rlang::inject(ob_bezier(
    p = p,
    label = l,
    label_sloped = FALSE,
    arrow_head = arrow_head,
    arrow_fins = arrow_head,
    arrowhead_length = arrowhead_length,
    resect = resect,
    style = style,
    !!!dots
  ))
}

# Placing shapes with a center ----

S7::method(place, list(centerpoint, centerpoint)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p <- from@point_at(where)
  p_sep <- ob_polar((p - from@center)@theta, sep)

  xp <- x@point_at(where + degree(180)) - x@center
  x@center <- (p + p_sep) - xp
  if (S7::S7_inherits(x@label)) {
    x@label@center <- x@center
  }
  x
}


S7::method(place, list(ob_point, centerpoint)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p <- from@point_at(where)
  p_sep <- ob_polar((p - from@center)@theta, sep)
  x@x <- p@x + p_sep@x
  x@y <- p@y + p_sep@y
  x
}

S7::method(place, list(centerpoint, ob_point)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  p_sep <- ob_polar(where, sep)
  p <- x@center - x@point_at(where + degree(180))
  x@center@x <- from@x + p@x + p_sep@x
  x@center@y <- from@y + p@y + p_sep@y
  if (S7::S7_inherits(x@label)) {
    x@label@center <- x@center
  }
  x
}

# Nudging shapes with a center ----

S7::method(
  nudge,
  list(centerpoint, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y) {
  d <- ob_point(x, y)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, S7::class_numeric, S7::class_missing)
) <- function(object, x, y) {
  d <- ob_point(x, 0)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, S7::class_missing, S7::class_numeric)
) <- function(object, x, y) {
  d <- ob_point(0, y)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, ob_point, S7::class_missing)
) <- function(object, x, y) {
  object@center <- object@center + x
  move_label(object, \(p) p + x)
}

# Labels of shapes with a center ----

#' Make the label of a shape with a center
#'
#' Used by the constructors of shapes with a center to put a label (a
#' character string, number, angle, or `ob_label`) at the shape's center.
#' @keywords internal
#' @noRd
centerpoint_label <- function(label, center, d, shape_name = "shape", ...) {
  if (S7::S7_inherits(label, ob_label)) {
    label@center <- center
  }

  if (
    (is.character(label) && length(label) > 0) ||
      S7::S7_inherits(label, ob_angle) ||
      is.numeric(label)
  ) {
    label <- ob_label(label = label, center = center, fill = NA, ...)
  }

  if (length(label) == 0) {
    label <- character(0)
  }
  label
}
