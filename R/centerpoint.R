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
    label = S7::new_property(
      label_or_character_or_angle,
      # a label set after the shape is made (e.g., with set_props()) is
      # placed as the constructor would place it
      setter = function(self, value) {
        self@label <- place_text_label(self, value)
        self
      }
    ),
    xy = S7::new_property(getter = function(self) {
      self@center@xy
    })
  )
)

S7::method(as.geom, centerpoint) <- function(x, ...) {
  gc <- as.geom(S7::super(x, has_style), ...)

  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label, label_shape = x)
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
#'
#' # the same size and shape on objects of different sizes
#' ggdiagram() +
#' {x <- ob_circle(ob_point(c(0, 3)), radius = c(0.6, 1.2))} +
#' ob_variance(x, width = 0.5)
S7::method(ob_variance, centerpoint) <- function(
  x,
  where = "north",
  theta = 50,
  bend = 0,
  looseness = 1,
  arrow_head = diagram_option("arrowhead"),
  arrow_fins = diagram_option("arrowhead"),
  resect = diagram_option("resect"),
  style = S7::class_missing,
  ...,
  width = NULL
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

  call <- rlang::current_env()
  if (!is.null(width)) {
    if (!is.numeric(width) || length(width) == 0 || anyNA(width) || any(width <= 0)) {
      cli::cli_abort("{.arg width} must be one or more numbers greater than 0, not {.val {width}}.")
    }
    if (any(theta@degree != 50)) {
      cli::cli_warn(c(
        "{.arg theta} does not apply when {.arg width} is given, so it is ignored.",
        i = "Use {.arg looseness} to make the curve taller or flatter."
      ))
    }
  }

  p <- purrr::pmap(
    list(
      el = unbind(x),
      th = unbind(theta),
      ww = unbind(where),
      ll = looseness,
      bb = unbind(bend),
      wd = width %||% NA_real_
    ),
    \(el, th, ww, ll, bb, wd) {
      if (!is.na(wd)) {
        return(variance_of_width(el, ww, wd, ll, bb, call))
      }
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
  # `style`; the variance's own color, linewidth, and arrowhead length go there too,
  # so that supplied arguments, `style`, and `...` override them (ARG-2a)
  style <- ob_style(
    color = connect_end_color(x, length(p)),
    linewidth = 0.5,
    arrowhead_length = diagram_option("arrowhead_length")
  ) +
    style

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

#' The curve of a variance with a given distance between its ends
#'
#' The control points are those that `theta = 50` gives on a circle, placed
#' on the line between the two ends, so that every object with the same
#' `width` has the same curve.
#' @param el one object
#' @param where,bend an `ob_angle`
#' @param width,looseness numbers
#' @returns an `ob_point` of 5 control points
#' @keywords internal
#' @noRd
variance_of_width <- function(el, where, width, looseness, bend, call = rlang::caller_env()) {
  ends <- \(half) el@point_at(degree(where@degree + c(-half, half)))
  apart <- \(p) sqrt(diff(p@x)^2 + diff(p@y)^2)
  most <- apart(ends(90))
  if (most < width) {
    cli::cli_abort(
      c(
        "{.arg width} is {width}, which is wider than the object.",
        i = "The ends of the curve can be at most {signif(most, 3)} apart."
      ),
      call = call
    )
  }
  # Half the angle between ends `width` apart, by the secant method, within
  # bounds. Few points are tried, because they are slow to find on some
  # objects (e.g., regular polygons)
  low <- 0
  high <- 90
  before <- c(0, -width)
  half <- asin(min(width / most, 1)) * 180 / pi
  for (i in 1:50) {
    p <- ends(half)
    off <- apart(p) - width
    if (abs(off) < 1e-10 * width) {
      break
    }
    if (off < 0) low <- half else high <- half
    after <- half - off * (half - before[1]) / (off - before[2])
    before <- c(half, off)
    half <- if (is.finite(after) && after > low && after < high) after else (low + high) / 2
  }
  s <- p[1]
  e <- p[2]
  # along the line between the ends, and away from the object
  along <- c(s@x - e@x, s@y - e@y)
  along <- along / sqrt(sum(along^2))
  away <- c(-along[2], along[1])
  if (sum(away * c(cos(where@radian), sin(where@radian))) < 0) {
    away <- -away
  }
  # on a circle, ends `width` and 50 degrees apart give this radius
  a <- 25 * pi / 180
  r <- width / (2 * sin(a))
  lean <- a - bend@radian
  out <- width / 2 + r * looseness * sin(lean)
  up <- r * looseness * cos(lean)
  top <- r * (1 - cos(a)) + r * looseness
  u <- c(width / 2, out, 0, -out, -width / 2)
  v <- c(0, up, top, up, 0)
  ob_point(
    (s@x + e@x) / 2 + u * along[1] + v * away[1],
    (s@y + e@y) / 2 + u * along[2] + v * away[2]
  )
}

# Covariances drawn as arcs ----

#' A covariance drawn as the arc that connect() draws
#'
#' The arc is the one `connect(x, y, arc_bend = -arc_bend)` draws, with fins
#' that match the head. It is negated so that positive values bulge to the
#' same side as the default Bezier curve.
#' @keywords internal
#' @noRd
covariance_connect <- function(
  x,
  y,
  arc_bend,
  where,
  theta,
  bend,
  looseness,
  label,
  arrow_head,
  arrowhead_length,
  resect,
  style,
  dots,
  call
) {
  if (!is.numeric(arc_bend)) {
    cli::cli_abort("{.arg arc_bend} must be numeric.", call = call)
  }
  given <- c(
    where = !is.null(where),
    theta = any(theta@degree != 45),
    bend = any(bend@degree != 0),
    looseness = any(looseness != 1)
  )
  if (any(given)) {
    ignored <- names(given)[given]
    cli::cli_warn(
      c(
        "{.arg {ignored}} {cli::qty(length(ignored))}do{?es/} not apply when {.arg arc_bend} is given, so {?it is/they are} ignored.",
        i = "Use {.arg arc_bend} to set how far the arc bulges."
      ),
      call = call
    )
  }
  # An unsloped arc label is set beside the arc; a covariance's label is
  # centered on its line, as on a Bezier covariance
  if (
    S7::S7_inherits(label, ob_label) &&
      length(label@hjust) == 0 &&
      length(label@vjust) == 0
  ) {
    label@hjust <- 0.5
    label@vjust <- 0.5
  }
  rlang::inject(connect(
    x,
    y,
    arc_bend = -arc_bend,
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

#' The arguments of each covariance, one per pair of objects
#'
#' `x`, `y`, `bend`, `theta`, `where`, and `looseness` are recycled to a
#' common length (a length of 1 is recycled; other lengths must match), so
#' that each curve gets its own (e.g., `theta = c(45, 60)`). `where` may be
#' `NULL`.
#' @returns a list for purrr::pmap(): `xx`, `yy`, `bb`, `th`, `wh`, `lo`
#' @keywords internal
#' @noRd
covariance_pairs <- function(
  x,
  y,
  bend,
  theta,
  where,
  looseness,
  call = rlang::caller_env()
) {
  l <- list(
    xx = unbind(x),
    yy = unbind(y),
    bb = unbind(bend),
    th = unbind(theta),
    wh = if (is.null(where)) list(NULL) else unbind(where),
    lo = as.list(looseness)
  )
  n <- lengths(l)
  size <- max(n)
  bad <- n != 1 & n != size
  if (any(bad)) {
    cli::cli_abort(
      c(
        "The arguments of {.fn ob_covariance} must have length 1 or the same length.",
        i = "{.arg {c(x = 'x', y = 'y', bend = 'bend', theta = 'theta', where = 'where', looseness = 'looseness')[bad]}} {?has/have} length {.val {n[bad]}}, but the longest has {.val {size}}."
      ),
      call = call
    )
  }
  lapply(l, \(e) if (length(e) == 1) rep(e, size) else e)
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
#'   ob_covariance(x[1], x[2], arc_bend = 0.4, label = ob_label("A"))
S7::method(ob_covariance, list(centerpoint, centerpoint)) <- function(
  x,
  y,
  where = NULL,
  theta = 45,
  bend = 0,
  looseness = 1,
  arc_bend = NULL,
  arrow_head = diagram_option("arrowhead"),
  arrowhead_length = diagram_option("arrowhead_length"),
  resect = diagram_option("resect"),
  style = S7::class_missing,
  ...
) {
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
    .l = covariance_pairs(x, y, bend, theta, where, looseness),
    .f = \(xx, yy, bb, th, wh, lo) {
      if (is.null(wh)) {
        d_xy <- yy@center - xx@center
        x_angle <- d_xy@theta + th
        y_angle <- d_xy@theta + degree(180) - th
      } else {
        x_angle <- wh
        y_angle <- degree(180) - wh
      }
      s <- xx@point_at(x_angle)
      e <- yy@point_at(y_angle)
      m_dist <- lo * (s - e)@r / 2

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

  if (length(dots$label) > 0) {
    l <- dots$label
    if (!S7::S7_inherits(l, ob_label)) {
      l <- ob_label(l)
    }
  }
  # an empty label (e.g., character(0)) means no label
  dots$label <- NULL

  if (!is.null(arc_bend)) {
    return(covariance_connect(
      x,
      y,
      arc_bend = arc_bend,
      where = where,
      theta = theta,
      bend = bend,
      looseness = looseness,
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
  s <- rlang::inject(ob_bezier(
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
  # colored from x to y unless a color is given, as arcs are by connect()
  s <- connect_default_gradient(
    s,
    x,
    y,
    color_given = "color" %in% names(dots),
    style = style,
    dots = dots
  )
  connect_label_color(s, l)
}

# Placing shapes with a center ----

# A label beside a shape starts `sep` beyond the point of the shape's edge
# in the direction `where` from its center (see place_label_just() in
# labels.R).

S7::method(place, list(ob_label, centerpoint)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  place_label_at(x, from@point_at(where) + ob_polar(where, sep), where)
}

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
  move_points(x, p + p_sep)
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
) <- function(object, x, y, ...) {
  d <- ob_point(x, y)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  d <- ob_point(x, 0)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  d <- ob_point(0, y)
  object@center <- object@center + d
  move_label(object, \(p) p + d)
}

S7::method(
  nudge,
  list(centerpoint, ob_point, S7::class_missing)
) <- function(object, x, y, ...) {
  object@center <- object@center + x
  move_label(object, \(p) p + x)
}

# Labels of shapes with a center ----

#' Place a text label set on a shape after it was made
#'
#' Text, numbers, and angles become an `ob_label` placed as the shape's
#' constructor would place it: at the center (turned with the shape when it
#' has an angle), or, for an arc, an `ob_label` that the arc places when
#' drawn. Other values are returned as they are.
#' @keywords internal
#' @noRd
place_text_label <- function(self, value) {
  is_text <- (is.character(value) && length(value) > 0) ||
    S7::S7_inherits(value, ob_angle) ||
    is.numeric(value)
  if (!is_text || length(self@center@x) == 0) {
    return(value)
  }
  if (S7::S7_inherits(self, ob_arc)) {
    return(ob_label(label = value))
  }
  angle <- if ("angle" %in% S7::prop_names(self)) self@angle else NULL
  if (is.null(angle) || length(angle) == 0) {
    centerpoint_label(value, center = self@center)
  } else {
    centerpoint_label(value, center = self@center, angle = angle)
  }
}

#' Warn that a label's own center is not used
#'
#' A label at (0, 0) is one made with no `center`. A label already at the
#' center of its shape is where it belongs.
#' @param own The label's center.
#' @param center The shape's center.
#' @keywords internal
#' @noRd
check_label_center <- function(own, center) {
  if (all(own@x == 0 & own@y == 0)) {
    return(invisible())
  }
  d <- suppressWarnings(c(own@x - center@x, own@y - center@y))
  size <- max(1, abs(c(own@x, own@y)), na.rm = TRUE)
  if (all(abs(d) < 1e-8 * size, na.rm = TRUE)) {
    return(invisible())
  }
  cli::cli_warn(
    c(
      "A shape's label goes at the center of the shape, so the label's own {.arg center} was not used.",
      i = "To put the text elsewhere in the shape, use {.arg valign}, {.arg halign} (with {.code text_width = Inf}), {.arg nudge_x}, or {.arg nudge_y} of {.fn ob_label}.",
      i = "To put it outside the shape, add the {.fn ob_label} to the diagram by itself."
    ),
    class = "ggdiagram_label_center"
  )
}

#' Make the label of a shape with a center
#'
#' Used by the constructors of shapes with a center to put a label (a
#' character string, number, angle, or `ob_label`) at the shape's center.
#' @keywords internal
#' @noRd
centerpoint_label <- function(label, center, d, shape_name = "shape", ...) {
  if (S7::S7_inherits(label, ob_label)) {
    check_label_center(label@center, center)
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
