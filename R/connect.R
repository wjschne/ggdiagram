# Building connect() methods ----

# These run when the package is built, so they come before the methods that
# use them (CODE-4).

#' Make a connect() method from the work only it does
#'
#' Every `connect()` method has the generic's arguments (S7 warns about a
#' method that leaves out any of them). Most methods only find where the
#' connector starts and ends and then call `connect()` again with all the other
#' arguments. `connect_method()` gives `fn` the generic's arguments, so that
#' `fn` contains only that work: `fn(from, to, args, call)`, where `args` holds
#' every other argument (including `...`), to be passed on with
#' `connect_points()`, and `call` is the frame of the `connect()` call, for
#' errors.
#' An elbow connector (a `route` other than `"straight"`) between objects
#' that `route_anchors()` takes is made by `connect_route()` instead of `fn`.
#' @param fn a function of `from`, `to`, `args`, and `call`
#' @returns a function with the arguments of `connect()`
#' @keywords internal
#' @noRd
connect_method <- function(fn) {
  # `from` and `to` are named here for R CMD check; formals() then gives the
  # method all of the generic's arguments. Elbow connectors between objects
  # with a center (or points) are made the same way for every method.
  method <- function(from, to) {
    args <- connect_args()
    call <- rlang::caller_env()
    if (routes_elbow(args) && route_anchors(from) && route_anchors(to)) {
      return(connect_route(from, to, args, call))
    }
    fn(from, to, args, call = call)
  }
  formals(method) <- formals(connect)
  method
}

#' The arguments of a connect() method, except `from` and `to`
#' @param env the method's frame
#' @returns a named list
#' @keywords internal
#' @noRd
connect_args <- function(env = rlang::caller_env()) {
  arg_names <- setdiff(names(formals(connect)), c("from", "to", "..."))
  c(
    mget(arg_names, envir = env),
    eval(quote(rlang::list2(...)), env)
  )
}

#' Connect two objects with the other arguments of a connect() method
#' @keywords internal
#' @noRd
connect_points <- function(from, to, args) {
  rlang::inject(connect(from, to, !!!args))
}

# Connectors between points ----

S7::method(connect, list(ob_point, ob_point)) <- function(
  from,
  to,
  label = character(0),
  label_sloped = TRUE,
  arc_bend = NULL,
  from_offset = NULL,
  to_offset = NULL,
  route = c("straight", "hv", "vh", "hvh", "vhv"),
  vertex_radius = numeric(0),
  alpha = numeric(0),
  arrow_head = the$arrow_head,
  arrow_fins = list(),
  arrowhead_length = the$arrowhead_length,
  length_head = numeric(0),
  length_fins = numeric(0),
  color = character(0),
  lineend = numeric(0),
  linejoin = numeric(0),
  linewidth = numeric(0),
  linewidth_fins = numeric(0),
  linewidth_head = numeric(0),
  linetype = numeric(0),
  resect = numeric(0),
  resect_fins = numeric(0),
  resect_head = numeric(0),
  stroke_color = character(0),
  stroke_width = numeric(0),
  style = S7::class_missing,
  id = character(0),
  ...
) {
  route <- rlang::arg_match(route, connect_routes)
  if (route != "straight") {
    s <- ob_path(
      p = round_route_corners(route_vertices(from, to, route), vertex_radius),
      label = label,
      alpha = alpha,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      color = color,
      lineend = lineend,
      linejoin = linejoin,
      linewidth = linewidth,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linetype = linetype,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      stroke_color = stroke_color,
      stroke_width = stroke_width,
      style = style,
      label_sloped = label_sloped,
      id = id,
      ...
    )
  } else if (
    is.null(from_offset) &&
      is.null(to_offset) &&
      (is.null(arc_bend) || all(arc_bend == 0))
  ) {
    s <- ob_segment(
      from,
      to,
      label = label,
      alpha = alpha,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      color = color,
      lineend = lineend,
      linejoin = linejoin,
      linewidth = linewidth,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linetype = linetype,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      stroke_color = stroke_color,
      stroke_width = stroke_width,
      style = style,
      label_sloped = label_sloped,
      id = id,
      ...
    )
  } else if (!is.null(arc_bend)) {
    if (any(arc_bend == 0)) {
      cli::cli_abort(
        "An arc cannot have an {.arg arc_bend} of 0.",
        call = rlang::caller_env()
      )
    }
    m <- midpoint(from, to)
    chord_distance <- distance(from, to)
    theta_arc <- (m - from)@theta + sign(arc_bend) * degree(-90)
    m_arc <- ob_polar(theta_arc, r = 0.5 * chord_distance * abs(arc_bend)) + m
    sagitta_distance <- distance(m, m_arc)
    r_arc <- sagitta_distance / 2 + (chord_distance^2) / (8 * sagitta_distance)
    center <- m_arc + ob_polar(theta_arc - turn(0.5), r_arc)
    cc <- ob_circle(center = center, radius = distance(from, center))
    theta_start <- cc@angle_at(from)@positive
    theta_end <- cc@angle_at(to)@positive
    theta_end[arc_bend < 0 & theta_end > theta_start] <- theta_end[
      arc_bend < 0 & theta_end > theta_start
    ] +
      turn(-1)

    theta_end[arc_bend > 0 & theta_end < theta_start] <- theta_end[
      arc_bend > 0 & theta_end < theta_start
    ] +
      turn(1)

    s <- ob_arc(
      center = center,
      radius = cc@radius,
      label = label,
      start = theta_start,
      end = theta_end,
      alpha = alpha,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      color = color,
      lineend = lineend,
      linejoin = linejoin,
      linewidth = linewidth,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linetype = linetype,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      stroke_color = stroke_color,
      stroke_width = stroke_width,
      style = style,
      label_sloped = label_sloped,
      id = id,
      ...
    )
  } else {
    from1 <- NULL
    to1 <- NULL
    if (is.character(from_offset)) {
      from_offset <- ob_polar(
        theta = degree(from_offset),
        r = distance(from, to)
      )
    }

    if (is.character(to_offset)) {
      to_offset <- ob_polar(theta = degree(to_offset), r = distance(from, to))
    }

    d <- tibble::tibble(
      from_x = from@x,
      from_y = from@y,
      to_x = to@x,
      to_y = to@y
    )

    if (!is.null(from_offset)) {
      from1 <- from + from_offset
      d <- d |>
        dplyr::mutate(fromoffset_x = from1@x, fromoffset_y = from1@y)
    }

    if (!is.null(to_offset)) {
      to1 <- to + to_offset
      d <- d |>
        dplyr::mutate(tooffset_x = to1@x, tooffset_y = to1@y)
    }

    p_control <- d |>
      dplyr::mutate(rowid = dplyr::row_number()) |>
      tidyr::pivot_longer(-rowid) |>
      tidyr::separate(name, c("control", "name")) |>
      tidyr::pivot_wider() |>
      dplyr::mutate(
        control = factor(
          control,
          levels = c("from", "fromoffset", "tooffset", "to")
        )
      ) |>
      dplyr::arrange(rowid, control) |>
      dplyr::select(-control) |>
      tidyr::nest(.by = rowid) |>
      dplyr::pull(data) |>
      purrr::map(ob_point)

    s <- ob_bezier(
      p = p_control,
      label = label,
      alpha = alpha,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      color = color,
      lineend = lineend,
      linejoin = linejoin,
      linewidth = linewidth,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linetype = linetype,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      stroke_color = stroke_color,
      stroke_width = stroke_width,
      style = style,
      label_sloped = label_sloped,
      id = id,
      ...
    )
  }

  s
}

# Connectors between shapes with a center ----

# Circles, ellipses, rectangles, and other shapes with a center meet the
# connector at their edge, on the line between the centers. Arcs and Bezier
# curves start at the centers and are then cut where they enter each shape.

S7::method(connect, list(centerpoint, centerpoint)) <- connect_method(
  \(from, to, args, call) {
    if (connects_straight(args)) {
      theta <- radian(atan2(
        to@center@y - from@center@y,
        to@center@x - from@center@x
      ))
      p_from <- from@point_at(theta)
      p_to <- to@point_at(theta + degree(180))
    } else {
      p_from <- from@center
      p_to <- to@center
    }
    s <- connect_points(p_from, p_to, args)
    trim_connector(s, from, to, args$arc_bend)
  }
)

S7::method(connect, list(centerpoint, ob_point)) <- connect_method(
  \(from, to, args, call) {
    if (connects_straight(args)) {
      theta <- radian(atan2(to@y - from@center@y, to@x - from@center@x))
      p_from <- from@point_at(theta)
    } else {
      p_from <- from@center
    }
    s <- connect_points(p_from, to, args)
    trim_connector(s, from, to, args$arc_bend)
  }
)

S7::method(connect, list(ob_point, centerpoint)) <- connect_method(
  \(from, to, args, call) {
    if (connects_straight(args)) {
      theta <- radian(atan2(to@center@y - from@y, to@center@x - from@x))
      p_to <- to@point_at(theta + degree(180))
    } else {
      p_to <- to@center
    }
    s <- connect_points(from, p_to, args)
    trim_connector(s, from, to, args$arc_bend)
  }
)

# Connectors from and to braces ----

# A connector starts or ends at a brace's tip.

S7::method(connect, list(ob_brace, S7::class_any)) <- connect_method(
  \(from, to, args, call) {
    connect_points(from@tip, to, args)
  }
)

S7::method(connect, list(S7::class_any, ob_brace)) <- connect_method(
  \(from, to, args, call) {
    connect_points(from, to@tip, args)
  }
)

# Connectors from and to function curves ----

# A connector starts or ends at the point of the curve nearest to the other
# object (its center, if it has one).

connect_anchor <- function(o, call) {
  if (S7::S7_inherits(o, ob_point)) {
    o
  } else if (S7::S7_inherits(o, ob_brace)) {
    o@tip
  } else if (S7::prop_exists(o, "center")) {
    o@center
  } else {
    cli::cli_abort(
      "{.fn connect} can join an {.cls ob_function} only to a point or to a shape with a center, not to {.obj_type_friendly {o}}.",
      call = call
    )
  }
}

S7::method(connect, list(ob_function, S7::class_any)) <- connect_method(
  \(from, to, args, call) {
    p_from <- fn_nearest_points(from, connect_anchor(to, call), call = call)
    connect_points(p_from, to, args)
  }
)

S7::method(connect, list(S7::class_any, ob_function)) <- connect_method(
  \(from, to, args, call) {
    p_to <- fn_nearest_points(to, connect_anchor(from, call), call = call)
    connect_points(from, p_to, args)
  }
)

# Connectors between shapes and lines ----

# The connector meets the line at the projection of the shape's center.

S7::method(connect, list(centerpoint, ob_line)) <- connect_method(
  \(from, to, args, call) {
    connect_points(from, projection(from@center, to), args)
  }
)

S7::method(connect, list(ob_line, centerpoint)) <- connect_method(
  \(from, to, args, call) {
    connect_points(projection(to@center, from), to, args)
  }
)

# Connectors from lists of shapes ----

S7::method(connect, list(S7::class_list, centerpoint)) <- connect_method(
  \(from, to, args, call) {
    is_shape <- purrr::map_lgl(from, \(xx) S7::S7_inherits(xx, shape))
    if (!all(is_shape)) {
      first_bad <- from[[which(!is_shape)[1]]]
      cli::cli_abort(
        "Every item in {.arg from} must be a ggdiagram shape, not {.obj_type_friendly {first_bad}}.",
        call = call
      )
    }
    purrr::map(from, \(xx) connect_points(xx, to, args)) |>
      bind()
  }
)

# Connectors between polygons ----

# Polygons and regular polygons meet the connector where their edge crosses
# the segment between the two centers (or a center and a point). The same
# methods serve ob_polygon and ob_ngon. Regular polygons connected to other
# shapes with a center (and not from them) use the centerpoint methods above.

connect_polygon_polygon <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(intersection(from, s), intersection(to, s), args)
}

connect_polygon_point <- \(from, to, args, call) {
  s <- ob_segment(from@center, to)
  connect_points(intersection(from, s), to, args)
}

connect_point_polygon <- \(from, to, args, call) {
  s <- ob_segment(from, to@center)
  connect_points(from, intersection(to, s), args)
}

connect_centerpoint_polygon <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(from, intersection(to, s), args)
}

connect_polygon_centerpoint <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(intersection(from, s), to, args)
}

S7::method(connect, list(ob_polygon, ob_polygon)) <-
  connect_method(connect_polygon_polygon)
S7::method(connect, list(ob_polygon, ob_point)) <-
  connect_method(connect_polygon_point)
S7::method(connect, list(ob_point, ob_polygon)) <-
  connect_method(connect_point_polygon)
S7::method(connect, list(centerpoint, ob_polygon)) <-
  connect_method(connect_centerpoint_polygon)
S7::method(connect, list(ob_polygon, centerpoint)) <-
  connect_method(connect_polygon_centerpoint)

S7::method(connect, list(ob_ngon, ob_ngon)) <-
  connect_method(connect_polygon_polygon)
S7::method(connect, list(ob_ngon, ob_point)) <-
  connect_method(connect_polygon_point)
S7::method(connect, list(ob_point, ob_ngon)) <-
  connect_method(connect_point_polygon)
S7::method(connect, list(centerpoint, ob_ngon)) <-
  connect_method(connect_centerpoint_polygon)

# Elbow connectors ----

# An elbow connector runs in horizontal and vertical legs (`route`) between
# the objects' centers (a brace's tip, or a point), and is cut where it
# leaves `from` and enters `to`. The cut ends are then joined again with the
# same route, which keeps the corners where they were (the middle leg of
# "hvh" and "vhv" goes halfway between the cut ends).

connect_routes <- c("straight", "hv", "vh", "hvh", "vhv")

#' Is the connector an elbow connector?
#' @keywords internal
#' @noRd
routes_elbow <- function(args) {
  !is.null(args$route) && args$route[1] != "straight"
}

#' Can an elbow connector start or end at the object?
#'
#' Points, braces (at their tips), and shapes with a center and a way to find
#' their edge.
#' @keywords internal
#' @noRd
route_anchors <- function(o) {
  S7::S7_inherits(o, ob_point) ||
    S7::S7_inherits(o, ob_brace) ||
    S7::S7_inherits(o, centerpoint) ||
    S7::S7_inherits(o, ob_polygon) ||
    S7::S7_inherits(o, ob_ngon)
}

#' Where an elbow connector starts or ends on an object
#' @keywords internal
#' @noRd
route_anchor <- function(o) {
  if (S7::S7_inherits(o, ob_point)) {
    o
  } else if (S7::S7_inherits(o, ob_brace)) {
    o@tip
  } else {
    o@center
  }
}

#' The points of elbow connectors, without styles
#'
#' @param from,to `ob_point`s, recycled to the same length
#' @param route one of `connect_routes` other than `"straight"`
#' @returns a list with an `ob_point` of vertices for each connector. Legs of
#'   zero length are dropped.
#' @keywords internal
#' @noRd
route_vertices <- function(from, to, route) {
  n <- max(from@length, to@length)
  ax <- rep_len(from@x, n)
  ay <- rep_len(from@y, n)
  bx <- rep_len(to@x, n)
  by <- rep_len(to@y, n)
  lapply(seq_len(n), \(i) {
    a <- c(ax[i], ay[i])
    b <- c(bx[i], by[i])
    mx <- (a[1] + b[1]) / 2
    my <- (a[2] + b[2]) / 2
    v <- switch(
      route,
      hv = rbind(a, c(b[1], a[2]), b),
      vh = rbind(a, c(a[1], b[2]), b),
      hvh = rbind(a, c(mx, a[2]), c(mx, b[2]), b),
      vhv = rbind(a, c(a[1], my), c(b[1], my), b)
    )
    tol <- 1e-12 * max(1, abs(v))
    keep <- c(TRUE, abs(diff(v[, 1])) > tol | abs(diff(v[, 2])) > tol)
    v <- v[keep, , drop = FALSE]
    if (nrow(v) == 1L) {
      v <- rbind(v, v)
    }
    ob_point(unname(v[, 1]), unname(v[, 2]))
  })
}

#' Round the corners of elbow connectors
#'
#' Each corner becomes a quarter circle of radius `r`, made smaller where a leg
#' is too short: a leg between two corners gives each at most half its
#' length, and the first and last legs give their one corner all of theirs.
#' @param v a list of `ob_point`s, as from `route_vertices()`, whose legs are
#'   horizontal or vertical
#' @param r corner radius in plot units, recycled to the length of `v`;
#'   `numeric(0)` or 0 leaves the corners square
#' @param n number of points drawn along each corner
#' @returns a list of `ob_point`s
#' @keywords internal
#' @noRd
round_route_corners <- function(v, r, n = 16) {
  if (length(r) == 0) {
    return(v)
  }
  r <- rep_len(r, length(v))
  phi <- seq(0, pi / 2, length.out = n)
  purrr::map2(v, r, \(p, ri) {
    m <- p@length
    if (ri <= 0 || m < 3) {
      return(p)
    }
    xy <- cbind(p@x, p@y)
    leg <- sqrt(rowSums(diff(xy)^2))
    # how much of each leg a corner may use
    room <- leg / 2
    room[1] <- leg[1]
    room[m - 1] <- leg[m - 1]
    if (m == 3) room <- leg
    out <- xy[1, , drop = FALSE]
    for (k in 2:(m - 1)) {
      rk <- min(ri, room[k - 1], room[k])
      u1 <- (xy[k, ] - xy[k - 1, ]) / leg[k - 1]
      u2 <- (xy[k + 1, ] - xy[k, ]) / leg[k]
      # the center lies back along the leg in and over toward the leg out
      ctr <- xy[k, ] - rk * u1 + rk * u2
      arc <- t(vapply(
        phi,
        \(a) ctr - rk * cos(a) * u2 + rk * sin(a) * u1,
        numeric(2)
      ))
      out <- rbind(out, arc)
    }
    out <- rbind(out, xy[m, , drop = FALSE])
    # where a corner used a whole leg, the leg's end repeats
    tol <- 1e-12 * max(1, abs(out))
    keep <- c(TRUE, abs(diff(out[, 1])) > tol | abs(diff(out[, 2])) > tol)
    out <- out[keep, , drop = FALSE]
    ob_point(unname(out[, 1]), unname(out[, 2]))
  })
}

#' Where a route leaves a shape
#'
#' @param shape a shape, or a point or brace (which are not cut)
#' @param v the route's vertices (an `ob_point`), starting inside `shape`
#' @returns an `ob_point`: where the route crosses the shape's edge, found
#'   with `inside()` (by search along the leg that leaves it), or along
#'   the first leg with `@point_at()` for shapes without an `inside()`
#'   method. A route that never leaves the shape keeps its last vertex.
#' @keywords internal
#' @noRd
route_exit <- function(shape, v) {
  if (S7::S7_inherits(shape, ob_point) || S7::S7_inherits(shape, ob_brace)) {
    return(v[1])
  }
  n <- v@length
  ins <- tryCatch(inside(v, shape), error = \(e) NULL)
  if (is.null(ins)) {
    leg <- v[2] - v[1]
    return(shape@point_at(leg@theta))
  }
  k <- which(ins < 0)[1]
  if (is.na(k)) {
    return(v[n])
  }
  lo <- c(v@x[k - 1], v@y[k - 1])
  hi <- c(v@x[k], v@y[k])
  # Each round tests 31 points along the interval in one call to inside()
  # and keeps the 32nd part where the edge is crossed: 12 rounds narrow it as
  # far as 60 halvings would, with a fifth of the calls
  t <- (1:31) / 32
  for (j in seq_len(12)) {
    px <- lo[1] + (hi[1] - lo[1]) * t
    py <- lo[2] + (hi[2] - lo[2]) * t
    out <- which(inside(ob_point(px, py), shape) < 0)[1]
    if (is.na(out)) {
      lo <- c(px[31], py[31])
    } else {
      if (out > 1) {
        lo <- c(px[out - 1], py[out - 1])
      }
      hi <- c(px[out], py[out])
    }
  }
  ob_point(lo[1], lo[2])
}

#' Make an elbow connector between objects
#' @keywords internal
#' @noRd
connect_route <- function(from, to, args, call) {
  route <- args$route[1]
  a <- route_anchor(from)
  b <- route_anchor(to)
  n <- max(a@length, b@length)
  v <- route_vertices(a, b, route)
  pieces <- \(o) if (o@length == 1L) list(o) else unbind(o)
  from_i <- rep_len(pieces(from), n)
  to_i <- rep_len(pieces(to), n)
  ends <- lapply(seq_len(n), \(i) {
    vi <- v[[i]]
    s <- route_exit(from_i[[i]], vi)
    e <- route_exit(to_i[[i]], vi[rev(seq_len(vi@length))])
    c(s@x, s@y, e@x, e@y)
  })
  ends <- do.call(rbind, ends)
  connect_points(
    ob_point(ends[, 1], ends[, 2]),
    ob_point(ends[, 3], ends[, 4]),
    args
  )
}

# Trimming connectors at shapes ----

#' Does a connector run straight between edges?
#'
#' Without `arc_bend`, `from_offset`, or `to_offset`, a connector is a segment
#' from edge to edge. Otherwise it starts and ends at the centers and is
#' trimmed with `trim_connector()`.
#' @keywords internal
#' @noRd
connects_straight <- function(args) {
  is.null(args$arc_bend) && is.null(args$from_offset) && is.null(args$to_offset)
}

#' Cut an arc or Bezier connector where it enters the shapes it connects
#'
#' An arc gets new start and end angles where it crosses `from` and `to`, and
#' its label moves to the same `position` between them; a
#' Bezier curve becomes a path without the points inside them, ending where
#' it crosses their edges, and its label moves in the same way. A point at either end is left as it is. Segments
#' are returned unchanged.
#' @param s the connector
#' @param from,to the objects connected (shapes or points)
#' @param arc_bend the `arc_bend` of the connector, for the direction of arcs
#' @keywords internal
#' @noRd
trim_connector <- function(s, from, to, arc_bend) {
  if (S7::S7_inherits(s, ob_arc)) {
    i_from <- connector_crossing(s, from)
    i_to <- connector_crossing(s, to)
    ss <- s@circle@angle_at(i_from)
    ee <- s@circle@angle_at(i_to)
    ee[ee > ss & arc_bend < 0] <- ee[ee > ss & arc_bend < 0] + turn(-1)
    ee[ee < ss & arc_bend >= 0] <- ee[ee < ss & arc_bend >= 0] + turn(1)
    old <- s
    s@start <- ss
    s@end <- ee
    s@label <- move_arc_label(old, s)
  } else if (S7::S7_inherits(s, ob_bezier)) {
    pp <- s@path
    pp@p <- trim_bezier_points(s, from, to)
    pp@label <- move_curve_label(s, pp)
    pp@label_sloped <- s@label_sloped
    s <- pp
  }
  s
}

#' Are two sets of points the same?
#' @keywords internal
#' @noRd
same_points <- function(a, b) {
  a@length == b@length &&
    isTRUE(all(abs(a@x - b@x) < 1e-8 & abs(a@y - b@y) < 1e-8))
}

#' The label of a Bezier curve that was cut
#'
#' As `move_arc_label()`, for curves.
#' @param old the curve
#' @param new the path it became
#' @returns the label
#' @keywords internal
#' @noRd
move_curve_label <- function(old, new) {
  label <- old@label
  if (!S7::S7_inherits(label, ob_label)) {
    return(label)
  }
  position <- label@position
  position[is.na(position)] <- 0.5
  position <- rep_len(position, new@length)
  at <- \(o) {
    bind(lapply(seq_len(o@length), \(i) midpoint(o[i], position = position[i])))
  }
  if (label@center@length == new@length && same_points(label@center, at(old))) {
    label@center <- at(new)
  }
  label
}

#' The label of an arc whose ends have moved
#'
#' A label the arc put at its `position` goes to the same `position` between
#' the new ends, with the justification that belongs there. A label with a
#' `center` of its own stays.
#' @param old,new the arc before and after its ends moved
#' @returns the label
#' @keywords internal
#' @noRd
move_arc_label <- function(old, new) {
  label <- old@label
  if (!S7::S7_inherits(label, ob_label)) {
    return(label)
  }
  position <- label@position
  position[is.na(position)] <- 0.5
  # as in the constructor of `ob_arc`
  theta <- \(a) a@start + (a@end - a@start) * position
  at <- \(a) a@center + ob_polar(theta = theta(a), r = a@radius)
  same <- \(u, v) length(u) == length(v) && isTRUE(all(abs(u - v) < 1e-8))
  if (!same_points(label@center, at(old))) {
    return(label)
  }
  label@center <- at(new)
  if (!all(old@label_sloped)) {
    just <- \(a, axis) polar2just(theta(a), 1.4, axis = axis)
    if (same(label@hjust, just(old, "h")) && same(label@vjust, just(old, "v"))) {
      label@hjust <- just(new, "h")
      label@vjust <- just(new, "v")
    }
  }
  label
}

#' Where arcs cross a shape (or the point itself, for a point)
#'
#' Each arc is paired with its own shape when there are as many arcs as
#' shapes.
#' @keywords internal
#' @noRd
connector_crossing <- function(s, x) {
  if (S7::S7_inherits(x, ob_point)) {
    return(x)
  }
  if (s@length == x@length) {
    purrr::map2(unbind(s), unbind(x), intersection) |> bind()
  } else {
    map_ob(s, \(sss) intersection(sss, x))
  }
}

#' The points of Bezier connectors outside the shapes they connect
#'
#' Each curve keeps its drawn points that are not inside `from` or `to`, and
#' gains the points where it crosses their edges (`curve_crossings()`), so
#' that it ends on them. A point at either end trims nothing. Each curve is
#' paired with its own shape when there are as many curves as shapes.
#' @returns a list of `ob_point`, one per curve
#' @keywords internal
#' @noRd
trim_bezier_points <- function(s, from, to) {
  cps <- curve_params(s)
  k <- length(cps)
  shapes_for <- \(x) {
    if (S7::S7_inherits(x, ob_point)) {
      return(vector("list", k))
    }
    xs <- unbind(x)
    if (length(xs) == k) xs else rep(list(x), k)
  }
  purrr::pmap(list(cps, shapes_for(from), shapes_for(to)), \(cp, f, t) {
    tt <- cp$t
    m <- cp$f(tt)
    keep <- rep(TRUE, length(tt))
    cross <- double(0)
    for (sh in list(f, t)) {
      if (!is.null(sh)) {
        keep <- keep & inside(ob_point(m[, 1], m[, 2]), sh) != 1
        cross <- c(cross, curve_crossings(cp, sh))
      }
    }
    tt <- sort(unique(c(tt[keep], cross)))
    m <- cp$f(tt)
    ob_point(m[, 1], m[, 2])
  })
}

# Replacing connectors by index ----

# Connectors (segments, paths, Bezier curves, and arcs) have no center, so
# `[<-` for shapes, which rebuilds labels at each shape's center, does not
# fit them. They are split into single connectors, the replacements are put
# in, and they are bound again, which keeps each one's label and
# `label_sloped`.
assign_connectors <- function(x, i, value) {
  .fn <- S7::S7_class(x)
  if (!S7::S7_inherits(value, .fn)) {
    cli::cli_abort(
      "The replacement value must be a {.cls {(.fn)@name}} object, not {.obj_type_friendly {value}}.",
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id, call = rlang::caller_env())
  objects <- unbind(x)
  values <- unbind(value)
  if (length(values) != length(i)) {
    values <- rep_len(values, length(i))
  }
  objects[i] <- values
  bind(objects)
}

#' @export
`[<-.ggdiagram::ob_segment` <- function(x, i, value) {
  assign_connectors(x, i, value)
}

#' @export
`[<-.ggdiagram::ob_path` <- function(x, i, value) {
  assign_connectors(x, i, value)
}

#' @export
`[<-.ggdiagram::ob_bezier` <- function(x, i, value) {
  assign_connectors(x, i, value)
}

#' @export
`[<-.ggdiagram::ob_arc` <- function(x, i, value) {
  assign_connectors(x, i, value)
}

# Connectors that end at labels ----

# A label's box has no size in data units until the plot is drawn (its text,
# font, padding, and the size of the figure decide it), so a connector from or
# to a label runs to the label's point, and records the label in its
# `from_label` or `to_label`. When the plot is drawn, the geom adds to that
# end's `resect` the distance from the label's point to the edge of its box,
# measured on the grob ggtext draws for the label (grid's `grobwidth` and
# `grobheight` units, which are resolved only then). The distance is taken
# along the direction in which the connector leaves the label as it is drawn,
# which is not its direction in data units where the axes differ in scale.

#' The point a connector to a label runs to: its center, nudged
#' @keywords internal
#' @noRd
label_end_point <- function(x) {
  nx <- if (length(x@nudge_x) > 0) x@nudge_x else 0
  ny <- if (length(x@nudge_y) > 0) x@nudge_y else 0
  # a plain point, so that the connector takes no style from the label
  ob_point(x@center@x + nx, x@center@y + ny)
}

#' Record the labels a connector starts and ends at
#' @keywords internal
#' @noRd
set_label_ends <- function(s, from = NULL, to = NULL) {
  if (S7::S7_inherits(from, ob_label)) {
    s@from_label <- label_end_list(from, s@length, "from")
  }
  if (S7::S7_inherits(to, ob_label)) {
    s@to_label <- label_end_list(to, s@length, "to")
  }
  s
}

S7::method(connect, list(ob_label, S7::class_any)) <- connect_method(
  \(from, to, args, call) {
    s <- connect_points(label_end_point(from), to, args)
    set_label_ends(s, from = from)
  }
)

S7::method(connect, list(S7::class_any, ob_label)) <- connect_method(
  \(from, to, args, call) {
    s <- connect_points(from, label_end_point(to), args)
    set_label_ends(s, to = to)
  }
)

#' The directions (radians) in which connectors leave their first and last
#' points, pointing away from the object at that end
#' @returns a list with `fins` and `head`, one angle for each connector
#' @keywords internal
#' @noRd
connector_end_angles <- function(x) {
  away <- function(p, q) atan2(q@y - p@y, q@x - p@x)
  # the first point of `p` that is not `p[1]`, or the last that is not p[n]
  ends_of <- function(p) {
    xy <- cbind(p@x, p@y)
    n <- nrow(xy)
    moved <- rowSums(abs(sweep(xy, 2, xy[1, ]))) > 1e-9
    i2 <- if (any(moved)) which(moved)[1] else n
    moved_end <- rowSums(abs(sweep(xy, 2, xy[n, ]))) > 1e-9
    j2 <- if (any(moved_end)) max(which(moved_end)) else 1
    c(
      fins = atan2(xy[i2, 2] - xy[1, 2], xy[i2, 1] - xy[1, 1]),
      head = atan2(xy[j2, 2] - xy[n, 2], xy[j2, 1] - xy[n, 1])
    )
  }
  if (S7::S7_inherits(x, ob_segment)) {
    return(list(fins = away(x@p1, x@p2), head = away(x@p2, x@p1)))
  }
  if (S7::S7_inherits(x, ob_arc)) {
    s <- c(x@start@radian)
    e <- c(x@end@radian)
    turning <- ifelse(e >= s, 1, -1)
    return(list(fins = s + turning * pi / 2, head = e - turning * pi / 2))
  }
  # paths and Bezier curves: their points (control points for a curve, whose
  # ends leave along the line to the next control point)
  a <- purrr::map(x@p, ends_of)
  list(
    fins = purrr::map_dbl(a, "fins"),
    head = purrr::map_dbl(a, "head")
  )
}

#' Read a justification as a number between 0 and 1
#' @keywords internal
#' @noRd
just_number <- function(j) {
  if (is.null(j) || length(j) == 0) {
    return(0.5)
  }
  j <- j[1]
  if (is.character(j)) {
    j <- unname(c(left = 0, bottom = 0, center = 0.5, centre = 0.5,
      middle = 0.5, right = 1, top = 1)[j])
    if (is.na(j)) {
      j <- 0.5
    }
  }
  min(max(as.numeric(j), 0), 1)
}

#' What a connector's geom needs to cut its ends back to its labels' boxes
#'
#' For each end at a label: the label's drawing data (as ggtext gets it, but
#' unrotated, to measure the box's own width and height) and parameters, its
#' justification, its angle, and the direction (radians, in data units) in
#' which the connector leaves it (`theta`).
#' @returns `NULL` when no end is at a label, else a list with one element
#'   for each connector, each a list with `fins` and `head` (`NULL` for an end
#'   not at a label)
#' @keywords internal
#' @noRd
label_end_info <- function(x) {
  fl <- x@from_label
  tl <- x@to_label
  if (length(fl) == 0 && length(tl) == 0) {
    return(NULL)
  }
  n <- x@length
  boxes <- new.env(parent = emptyenv())
  box_of <- function(lab) {
    key <- rlang::hash(lab)
    boxes[[key]] <- boxes[[key]] %||% label_end_box(lab)
  }
  angles <- connector_end_angles(x)
  end_info <- function(lab, theta) if (!is.null(lab)) c(box_of(lab), theta = theta)
  purrr::map(seq_len(n), \(i) {
    list(
      fins = if (length(fl) > 0) end_info(fl[[i]], angles$fins[i]),
      head = if (length(tl) > 0) end_info(tl[[i]], angles$head[i])
    )
  })
}

#' A label's drawing data and parameters, as its own layer gives them to
#' ggtext, with its justification and angle
#' @keywords internal
#' @noRd
label_end_box <- function(lab) {
  first_layer <- function(l) {
    if (inherits(l, "Layer")) l else if (is.list(l) && length(l) > 0) first_layer(l[[1]])
  }
  lyr <- first_layer(as.geom(lab))
  if (is.null(lyr)) {
    # a label with no text: the connector runs to its point
    return(list(data = NULL, params = list(), hjust = 0.5, vjust = 0.5, angle = 0))
  }
  ld <- ggplot2::layer_data(ggplot2::ggplot() + lyr)[1, , drop = FALSE]
  angle <- if (is.null(ld$angle) || is.na(ld$angle)) 0 else ld$angle
  ld$angle <- 0
  list(
    data = ld,
    params = lyr$geom_params[setdiff(names(lyr$geom_params), "na.rm")],
    hjust = just_number(ld$hjust),
    vjust = just_number(ld$vjust),
    angle = angle
  )
}

#' Columns of a connector's data for its geom: without the labels, and with
#' the connector each row belongs to (`label_end_row`) when an end is at a
#' label
#' @keywords internal
#' @noRd
label_end_data <- function(d) {
  ends <- intersect(c("from_label", "to_label"), colnames(d))
  if (length(ends) == 0) {
    return(d)
  }
  d[ends] <- NULL
  d$label_end_row <- if ("group" %in% colnames(d)) {
    match(d$group, unique(d$group))
  } else {
    seq_len(nrow(d))
  }
  d
}

#' A connector's aesthetics, leaving `label_end_row` unmapped
#' @keywords internal
#' @noRd
label_end_aesthetics <- function(aesthetics) {
  aesthetics@omit_names <- unique(c(aesthetics@omit_names, "label_end_row"))
  aesthetics
}

#' Give each layer of a connector what it needs to cut its ends back to the
#' labels they are at (label_end_info()), in the order it draws its arrows
#' @keywords internal
#' @noRd
label_end_layers <- function(layers, x) {
  info <- label_end_info(x)
  if (is.null(info)) {
    return(layers)
  }
  give <- function(l) {
    if (inherits(l, "Layer")) {
      rows <- unique(l$data$label_end_row)
      if (!is.null(rows)) {
        l$geom_params$label_ends <- info[rows]
      }
      l
    } else if (is.list(l)) {
      lapply(l, give)
    } else {
      l
    }
  }
  give(layers)
}

#' Cut the ends of drawn arrows back to the edges of their labels' boxes
#'
#' Called by the geoms ggdiagram draws arrows with, on the arrow grob
#' ggarrow makes, before a gradient is placed. `label_ends` has one element
#' for each arrow, in the order the grob draws them.
#' @keywords internal
#' @noRd
label_end_resect <- function(grob, label_ends, panel_params, coord) {
  if (length(label_ends) == 0 || !inherits(grob, "arrow_path")) {
    return(grob)
  }
  n <- length(label_ends)
  if (length(grob$id_rle) != n) {
    # (e.g., an arrow left out for a missing value): leave the ends as they are
    return(grob)
  }
  ways <- arrow_end_directions(grob)
  trim <- function(e, way) {
    if (is.null(e) || is.null(e$data)) {
      return(grid::unit(0, "mm"))
    }
    box <- do.call(
      GeomLabelText$draw_panel,
      c(list(data = e$data, panel_params = panel_params, coord = coord), e$params)
    )
    step <- coord$transform(
      data.frame(x = c(0, cos(e$theta)), y = c(0, sin(e$theta))),
      panel_params
    )
    grid::unit(1, "grobwidth", grid::grob(
      box = box,
      way = way,
      tangent = list(
        x = grid::unit(diff(step$x), "npc"),
        y = grid::unit(diff(step$y), "npc")
      ),
      angle = e$angle,
      hjust = e$hjust,
      vjust = e$vjust,
      cl = "ggdiagram_label_reach"
    ))
  }
  fins <- purrr::map(seq_len(n), \(i) trim(label_ends[[i]]$fins, ways$fins[[i]]))
  head <- purrr::map(seq_len(n), \(i) trim(label_ends[[i]]$head, ways$head[[i]]))
  grob$resect$fins <- rep(grob$resect$fins, length.out = n) + do.call(grid::unit.c, fins)
  grob$resect$head <- rep(grob$resect$head, length.out = n) + do.call(grid::unit.c, head)
  grob
}

#' The directions in which arrows leave their first and last points
#' @param grob the arrows, as ggarrow draws them
#' @returns a list with `fins` and `head`, each a list with a unit of length 2
#'   for each arrow: across and up to the nearest point that is not the end
#' @keywords internal
#' @noRd
arrow_end_directions <- function(grob) {
  size <- vctrs::field(grob$id_rle, "length")
  last <- cumsum(size)
  x <- as.numeric(grob$x)
  y <- as.numeric(grob$y)
  way <- function(from, others) {
    moved <- others[abs(x[others] - x[from]) + abs(y[others] - y[from]) > 1e-9]
    to <- if (length(moved) > 0) moved[1] else from
    list(x = grob$x[to] - grob$x[from], y = grob$y[to] - grob$y[from])
  }
  rows <- purrr::map2(last - size + 1, last, seq)
  list(
    fins = purrr::map(rows, \(i) way(i[1], i[-1])),
    head = purrr::map(rows, \(i) way(i[length(i)], rev(i)[-1]))
  )
}

#' The distance from a label's point to the edge of its box, in the direction
#' in which an arrow is drawn
#' @noRd
#' @exportS3Method grid::widthDetails
widthDetails.ggdiagram_label_reach <- function(x) {
  direction <- function(way) {
    atan2(
      grid::convertHeight(way$y, "mm", valueOnly = TRUE),
      grid::convertWidth(way$x, "mm", valueOnly = TRUE)
    )
  }
  # The first piece of a drawn curve is a little off its tangent. The tangent
  # is that of the data, so it is not the direction drawn where a scale
  # changes the data (e.g., a log or reversed axis).
  theta <- direction(x$way)
  tangent <- direction(x$tangent)
  if (cos(tangent - theta) > cos(5 * pi / 180)) {
    theta <- tangent
  }
  theta <- theta - x$angle * pi / 180
  # to the side of the box that the arrow meets first
  reach <- function(u, just, size) {
    if (abs(u) < 1e-9) Inf else (if (u > 0) 1 - just else just) * size / abs(u)
  }
  width <- grid::convertWidth(grid::grobWidth(x$box), "mm", valueOnly = TRUE)
  height <- grid::convertHeight(grid::grobHeight(x$box), "mm", valueOnly = TRUE)
  grid::unit(
    min(reach(cos(theta), x$hjust, width), reach(sin(theta), x$vjust, height)),
    "mm"
  )
}

# Presets ----

#' @rdname connect
#' @export
connect_elbow <- redefault(connect, route = "hv")
