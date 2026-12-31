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
    if (meets_line(from, args$from_position) || meets_line(to, args$to_position)) {
      return(connect_lines(from, to, args, call))
    }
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

# Connectors from or to nothing ----

#' Is `x` an object with no shapes, or an empty list?
#' @keywords internal
#' @noRd
holds_nothing <- function(x) {
  is_empty_shape(x) || (is.list(x) && length(x) == 0)
}

#' The connector, holding none, that connect() makes when there is nothing to
#' connect: of the class that it makes between points with these arguments
#' @keywords internal
#' @noRd
empty_connector <- function(route, arc_bend, from_offset, to_offset) {
  p <- ob_point(c(0, 1), 0)
  s <- if (route != "straight") {
    ob_path(p)
  } else if (!is.null(arc_bend) && !all(arc_bend == 0)) {
    ob_arc(bend_on_page = TRUE)
  } else if (!is.null(from_offset) || !is.null(to_offset)) {
    ob_bezier(p)
  } else {
    ob_segment(p[1], p[2])
  }
  empty_shape(s)
}

# Connectors between points ----

S7::method(connect, list(ob_point, ob_point)) <- function(
  from,
  to,
  label = character(0),
  label_sloped = logical(0),
  arc_bend = NULL,
  from_offset = NULL,
  to_offset = NULL,
  from_position = NULL,
  to_position = NULL,
  route = c("straight", "hv", "vh", "hvh", "vhv"),
  vertex_radius = numeric(0),
  trunk = FALSE,
  alpha = numeric(0),
  arrow_head = diagram_option("arrowhead"),
  arrow_fins = list(),
  arrowhead_length = diagram_option("arrowhead_length"),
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
  if (!is.null(from_position) || !is.null(to_position)) {
    connect_not_line(if (is.null(from_position)) "to" else "from", rlang::caller_env())
  }
  if (has_trunk(trunk)) {
    return(connect_trunk(from, to, connect_args(), rlang::caller_env()))
  }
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
      # drawn with this bend whatever the scales of the plot's axes
      bend_on_page = TRUE,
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

# Connectors from and to segments, paths, curves, and arcs ----

# The connector meets the line at a position along it. Arcs have a center, and
# are met as other shapes with a center are, unless a position is given.

#' Does a connector meet the object at a position along it?
#' @keywords internal
#' @noRd
meets_line <- function(o, position) {
  !is.null(position) ||
    S7::S7_inherits(o, ob_segment) ||
    S7::S7_inherits(o, ob_path) ||
    S7::S7_inherits(o, ob_bezier)
}

#' Stop because a position was given for an object that is not a line
#' @keywords internal
#' @noRd
connect_not_line <- function(end, call) {
  arg <- paste0(end, "_position")
  cli::cli_abort(
    "{.arg {arg}} is a place along a line, so it needs a segment, path, B\u00e9zier curve, or arc in {.arg {end}}.",
    call = call
  )
}

#' Connect objects of which at least one is a line met at a position
#' @keywords internal
#' @noRd
connect_lines <- function(from, to, args, call) {
  end_point <- function(o, end) {
    arg <- paste0(end, "_position")
    position <- args[[arg]]
    if (!meets_line(o, position)) {
      return(o)
    }
    if (!meets_line(o, NULL) && !S7::S7_inherits(o, ob_arc)) {
      connect_not_line(end, call)
    }
    position <- position %||% 0.5
    if (!is.numeric(position) || length(position) == 0 || anyNA(position) || any(position < 0 | position > 1)) {
      cli::cli_abort(
        "{.arg {arg}} must be numbers from 0 (the start of the line) to 1 (its end), not {.val {position}}.",
        call = call
      )
    }
    if (o@length > 1 && !(length(position) %in% c(1, o@length))) {
      cli::cli_abort(
        "{.arg {arg}} must have one value, or one for each of the {o@length} lines, not {length(position)}.",
        call = call
      )
    }
    lines <- if (o@length > 1) unbind(o) else rep(list(o), length(position))
    p <- purrr::map2(lines, rep_len(position, length(lines)), \(l, at) l@midpoint(at))
    # without the style of the line's label or ends
    ob_point(
      vapply(p, \(q) q@x, numeric(1)),
      vapply(p, \(q) q@y, numeric(1))
    )
  }
  from <- end_point(from, "from")
  to <- end_point(to, "to")
  args["from_position"] <- list(NULL)
  args["to_position"] <- list(NULL)
  connect_points(from, to, args)
}

for (line in list(ob_segment, ob_path, ob_bezier)) {
  S7::method(connect, list(line, S7::class_any)) <- connect_method(connect_lines)
  S7::method(connect, list(S7::class_any, line)) <- connect_method(connect_lines)
}
rm(line)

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

#' Where segments between centers (or points) cross the edges of polygons
#'
#' A polygon that is not convex can be crossed several times by one segment.
#' The connector meets it where it comes to it first from the other end. If
#' the segment misses the polygon (its center can be outside of it), the
#' connector meets the vertex nearest to its center. A regular polygon is
#' crossed once, but at a vertex both of its edges are, so one is taken. If
#' the segment ends inside of it, there is no connector.
#' @param o an `ob_polygon` or `ob_ngon`
#' @param s the segments
#' @param other the ends of the segments away from the polygon
#' @keywords internal
#' @noRd
connect_polygon_edge <- function(o, s, other) {
  n <- max(o@length, s@length)
  is_ngon <- S7::S7_inherits(o, ob_ngon)
  pick <- \(v, i) if (v@length == 1) v else v[(i - 1) %% v@length + 1]
  found <- lapply(seq_len(n), \(i) {
    p <- pick(o, i)
    away <- pick(other, i)
    x <- intersection(p, pick(s, i))
    if (is.null(x) || x@length == 0) {
      if (is_ngon) {
        return(NULL)
      }
      x <- p@p[[1]]
      away <- p@center
    }
    if (x@length == 1) {
      return(x)
    }
    x[which.min((x@x - away@x)^2 + (x@y - away@y)^2)]
  })
  found <- purrr::compact(found)
  if (length(found) == 0) {
    return(intersection(o, s))
  }
  if (length(found) == 1) found[[1]] else bind(found)
}

connect_polygon_polygon <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(
    connect_polygon_edge(from, s, s@p2),
    connect_polygon_edge(to, s, s@p1),
    args
  )
}

connect_polygon_point <- \(from, to, args, call) {
  s <- ob_segment(from@center, to)
  connect_points(connect_polygon_edge(from, s, s@p2), to, args)
}

connect_point_polygon <- \(from, to, args, call) {
  s <- ob_segment(from, to@center)
  connect_points(from, connect_polygon_edge(to, s, s@p1), args)
}

connect_centerpoint_polygon <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(from, connect_polygon_edge(to, s, s@p1), args)
}

connect_polygon_centerpoint <- \(from, to, args, call) {
  s <- ob_segment(from@center, to@center)
  connect_points(connect_polygon_edge(from, s, s@p2), to, args)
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
#' @param r corner radius in plot units, recycled to the length of `v`, or a
#'   list with a radius for each corner of each; `numeric(0)` or 0 leaves the
#'   corners square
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
    if (m < 3 || all(ri <= 0)) {
      return(p)
    }
    ri <- rep_len(ri, m - 2)
    xy <- cbind(p@x, p@y)
    leg <- sqrt(rowSums(diff(xy)^2))
    # how much of each leg a corner may use
    room <- leg / 2
    room[1] <- leg[1]
    room[m - 1] <- leg[m - 1]
    if (m == 3) room <- leg
    out <- xy[1, , drop = FALSE]
    for (k in 2:(m - 1)) {
      rk <- min(ri[k - 1], room[k - 1], room[k])
      if (rk <= 0) {
        out <- rbind(out, xy[k, , drop = FALSE])
        next
      }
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
  if (has_trunk(args$trunk)) {
    return(connect_trunk(from, to, args, call))
  }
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
  at <- \(o) midpoint(o, position = position)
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
  if (s@length == 1 && x@length == 1 && S7::S7_inherits(s, ob_arc) && S7::S7_inherits(x, ob_circle)) {
    p <- cross1arc1circle(s, x)
    if (!is.null(p)) {
      return(p)
    }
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
# `grobheight` units, which are resolved only then), so that the drawn end is
# `resect` away from the box, however the connector leaves it.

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
    s <- set_label_ends(s, from = from)
    if (has_trunk(args$trunk)) {
      s@from_label <- trunk_label_ends(s@from_label, s, label_end_point(from), TRUE)
    }
    s
  }
)

S7::method(connect, list(S7::class_any, ob_label)) <- connect_method(
  \(from, to, args, call) {
    s <- connect_points(from, label_end_point(to), args)
    s <- set_label_ends(s, to = to)
    if (has_trunk(args$trunk)) {
      s@to_label <- trunk_label_ends(s@to_label, s, label_end_point(to), FALSE)
    }
    s
  }
)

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
#' justification, and its angle.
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
  end_info <- function(lab) if (!is.null(lab)) box_of(lab)
  purrr::map(seq_len(n), \(i) {
    list(
      fins = if (length(fl) > 0) end_info(fl[[i]]),
      head = if (length(tl) > 0) end_info(tl[[i]])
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
label_end_data <- function(d, always = FALSE) {
  ends <- intersect(c("from_label", "to_label"), colnames(d))
  if (length(ends) == 0 && !always) {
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
#' for each arrow, in the order the grob draws them. `page_bend` is that of
#' page_bend_grob(), which bends the arrows later.
#' @keywords internal
#' @noRd
label_end_resect <- function(grob, label_ends, panel_params, coord, page_bend = NULL) {
  if (length(label_ends) == 0 || !inherits(grob, "arrow_path")) {
    return(grob)
  }
  n <- length(label_ends)
  if (length(grob$id_rle) != n) {
    # (e.g., an arrow left out for a missing value): leave the ends as they are
    return(grob)
  }
  size <- vctrs::field(grob$id_rle, "length")
  last <- cumsum(size)
  if (length(page_bend) != n) {
    page_bend <- rep(NA_real_, n)
  }
  # how far each arrow is cut back at one end, `resect` included
  cuts <- function(end) {
    resect <- rep(grob$resect[[end]], length.out = n)
    cut <- purrr::map(seq_len(n), \(i) {
      e <- label_ends[[i]][[end]]
      if (is.null(e) || is.null(e$data)) {
        return(resect[i])
      }
      box <- do.call(
        GeomLabelText$draw_panel,
        c(list(data = e$data, panel_params = panel_params, coord = coord), e$params)
      )
      rows <- seq(last[i] - size[i] + 1, last[i])
      grid::unit(1, "grobwidth", grid::grob(
        box = box,
        px = grob$x[rows],
        py = grob$y[rows],
        sweep = page_bend[i],
        at_end = end == "head",
        resect = resect[i],
        angle = e$angle,
        hjust = e$hjust,
        vjust = e$vjust,
        cl = "ggdiagram_label_reach"
      ))
    })
    do.call(grid::unit.c, cut)
  }
  grob$resect <- list(head = cuts("head"), fins = cuts("fins"))
  grob
}

#' How far from its label's point an arrow is cut back, so that it ends
#' `resect` away from the label's box
#'
#' ggarrow removes the part of an arrow within a distance of its end, so the
#' width is the distance from the label's point to where the arrow, as it is
#' drawn, is first `resect` away from the nearest part of the box.
#' @noRd
#' @exportS3Method grid::widthDetails
widthDetails.ggdiagram_label_reach <- function(x) {
  px <- grid::convertX(x$px, "mm", valueOnly = TRUE)
  py <- grid::convertY(x$py, "mm", valueOnly = TRUE)
  bent <- bend_line(px, py, x$sweep)
  width <- grid::convertWidth(grid::grobWidth(x$box), "mm", valueOnly = TRUE)
  height <- grid::convertHeight(grid::grobHeight(x$box), "mm", valueOnly = TRUE)
  resect <- grid::convertWidth(x$resect, "mm", valueOnly = TRUE)
  if (x$at_end) {
    bent <- lapply(bent, rev)
  }
  reach <- label_box_reach(
    bent$x - bent$x[1],
    bent$y - bent$y[1],
    left = -x$hjust * width,
    bottom = -x$vjust * height,
    width = width,
    height = height,
    angle = x$angle,
    gap = max(resect, 0)
  )
  # a negative `resect` runs the arrow into the box
  grid::unit(reach + min(resect, 0), "mm")
}

#' How far from its start a line is first `gap` away from a box
#' @param x,y the points of the line, from the label's point (0, 0), in mm
#' @param left,bottom,width,height the box before it is turned, in mm
#' @param angle the angle of the box, in degrees
#' @returns the distance in a straight line from the start
#' @keywords internal
#' @noRd
label_box_reach <- function(x, y, left, bottom, width, height, angle = 0, gap = 0) {
  if (anyNA(x) || anyNA(y)) {
    return(gap)
  }
  # in the directions of the box's sides
  a <- angle / 180
  u <- x * cospi(a) + y * sinpi(a)
  v <- y * cospi(a) - x * sinpi(a)
  outside <- function(u, v) {
    du <- pmax(left - u, 0, u - left - width)
    dv <- pmax(bottom - v, 0, v - bottom - height)
    sqrt(du^2 + dv^2) > gap + 1e-9
  }
  k <- which(outside(u, v))[1]
  if (is.na(k)) {
    # all of the line is too close: nothing is left of it
    return(max(sqrt(u^2 + v^2)) + gap + 0.01)
  }
  if (k == 1) {
    return(0)
  }
  # where it gets that far, between two points
  low <- 0
  high <- 1
  between <- function(t) c(u[k - 1] + t * (u[k] - u[k - 1]), v[k - 1] + t * (v[k] - v[k - 1]))
  for (i in seq_len(40)) {
    middle <- (low + high) / 2
    at <- between(middle)
    if (outside(at[1], at[2])) high <- middle else low <- middle
  }
  sqrt(sum(between(low)^2))
}

# Arcs bent on the page ----

# `connect(arc_bend = )` makes an arc of a circle in data units. Where the
# axes differ in scale, that circle is drawn squashed or stretched, and so is
# the bend. Such an arc (`bend_on_page`) is therefore drawn anew when the plot
# is drawn: a circle's arc, on the page, between the same two ends and with the
# same angle from its start to its end. In a plot whose axes have one scale it
# is the arc it was.

#' The angles (radians) arcs turn through, for those bent on the page
#' @returns a number for each arc (`NA` for one that is part of a circle in
#'   data units), or `NULL` if none is bent on the page
#' @keywords internal
#' @noRd
page_sweeps <- function(x) {
  on_page <- x@bend_on_page %in% TRUE
  if (!any(on_page) || x@type != "arc") {
    return(NULL)
  }
  # in turns, because `@radian` leaves out whole turns
  sweep <- rep_len(2 * pi * (c(turn(x@end)) - c(turn(x@start))), x@length)
  sweep[!rep_len(on_page, x@length)] <- NA
  sweep
}

#' The points of a line bent into a circle's arc between its ends
#' @param x,y the points of the line, in mm. Only the ends and the number of
#'   points are used.
#' @param sweep the angle (radians) from the arc's start to its end, positive
#'   when it turns counterclockwise; `NA` leaves the line as it is
#' @returns a list with `x` and `y`
#' @keywords internal
#' @noRd
bend_line <- function(x, y, sweep) {
  n <- length(x)
  if (is.na(sweep) || n < 2 || anyNA(x[c(1, n)]) || anyNA(y[c(1, n)])) {
    return(list(x = x, y = y))
  }
  bend_point(x[c(1, n)], y[c(1, n)], sweep, seq(0, 1, length.out = n))
}

#' Points on a circle's arc between two points
#' @param position how far along the arc, from 0 to 1
#' @keywords internal
#' @noRd
bend_point <- function(x, y, sweep, position) {
  half <- sweep / 2
  dx <- x[2] - x[1]
  dy <- y[2] - y[1]
  if (abs(sin(half)) < 1e-9) {
    return(list(x = x[1] + position * dx, y = y[1] + position * dy))
  }
  # along the line between the ends, and to the left of it
  turned <- position * sweep - half
  along <- (sin(half) + sin(turned)) / (2 * sin(half))
  left <- (cos(half) - cos(turned)) / (2 * sin(half))
  list(x = x[1] + along * dx - left * dy, y = y[1] + along * dy + left * dx)
}

#' Give the layers of arcs the angles they turn through (page_sweeps())
#' @param layers a layer or a list of them
#' @param sweeps from page_sweeps()
#' @keywords internal
#' @noRd
page_bend_layers <- function(layers, sweeps) {
  if (is.null(sweeps)) {
    return(layers)
  }
  if (!inherits(layers, "Layer")) {
    return(if (is.list(layers)) lapply(layers, page_bend_layers, sweeps) else layers)
  }
  # each group is the number of its arc
  bend <- sweeps[as.integer(as.character(unique(layers$data$group)))]
  if (inherits(layers$geom, "GeomLabelpath")) {
    layers$geom <- GeomBentLabelpath
  }
  layers$geom_params$page_bend <- bend
  page_bend_layer(layers, \(d, place) {
    rows <- split(seq_len(nrow(d)), match(d$group, unique(d$group)))
    for (i in which(!is.na(bend))) {
      r <- rows[[i]]
      n <- length(r)
      if (n < 3) {
        next
      }
      at <- place(d$x[r[c(1, n)]], d$y[r[c(1, n)]], bend[i], seq(0, 1, length.out = n))
      # the ends are what the arc is drawn from, so they stay as they are
      d$x[r[-c(1, n)]] <- at$x[-c(1, n)]
      d$y[r[-c(1, n)]] <- at$y[-c(1, n)]
    }
    d
  })
}

#' Have a layer put its arcs about where they will be drawn
#'
#' A layer's points set the plot's limits. An arc of a circle in data units
#' can reach far beyond the arc drawn on the page, or not as far, so in a plot
#' whose axes can differ in scale the points are moved to where the arc will
#' be, as nearly as can be told before the plot is drawn (page_view()).
#' @param layer a layer
#' @param move a function of the layer's data and of a function like
#'   bend_point() for points in data units
#' @keywords internal
#' @noRd
page_bend_layer <- function(layer, move) {
  ggplot2::ggproto(
    NULL,
    layer,
    setup_layer = function(self, data, plot) {
      data <- ggplot2::ggproto_parent(layer, self)$setup_layer(data, plot)
      if (identical(as.numeric(plot@coordinates$ratio), 1)) {
        return(data)
      }
      move(data, page_view(plot)$place %||% chord_point)
    }
  )
}

#' As bend_point(), for a line that is not bent
#' @keywords internal
#' @noRd
chord_point <- function(x, y, sweep, position) {
  list(
    x = x[1] + position * (x[2] - x[1]),
    y = y[1] + position * (y[2] - y[1])
  )
}

#' How a plot will show its axes, with room for the arcs bent on the page
#'
#' The plot is built once with straight lines for its arcs, to find the size
#' of its panel (the first, with facets) and the ranges of its axes. The
#' ranges are then widened until they hold the arcs, whose reach in data
#' units depends on the ranges.
#' @param plot the plot being built. All of its layers ask about the same one,
#'   so the last answer is kept.
#' @returns a list with `place`, a function like bend_point() for points in
#'   data units, which is `NULL` when this cannot be worked out
#' @keywords internal
#' @noRd
page_view <- function(plot) {
  if (isTRUE(the$page_view_building)) {
    return(NULL)
  }
  if (!is.null(the$page_view) && rlang::is_reference(the$page_view$plot, plot)) {
    return(the$page_view$view)
  }
  the$page_view_building <- TRUE
  on.exit(the$page_view_building <- FALSE)
  # without it, the arcs are drawn as they should be, but can be cut off
  view <- tryCatch(
    list(place = find_page_view(plot)),
    error = function(e) NULL
  )
  the$page_view <- list(plot = plot, view = view)
  view
}

#' @keywords internal
#' @noRd
find_page_view <- function(plot) {
  coord <- plot@coordinates
  if (!inherits(coord, "CoordCartesian") || inherits(coord, c("CoordTransform", "CoordSf"))) {
    return(NULL)
  }
  built <- ggplot2::ggplot_build(plot)
  # about the size of a figure's panel, when no figure is being drawn
  mm <- if (grDevices::dev.cur() == 1) c(150, 100) else panel_size_mm(built)
  scales <- list(
    x = built@layout$panel_scales_x[[1]],
    y = built@layout$panel_scales_y[[1]]
  )
  flipped <- inherits(coord, "CoordFlip")
  if (flipped) {
    mm <- rev(mm)
  }
  names(mm) <- c("x", "y")
  # the range of the data on each axis, and the space beside it
  fixed <- c(x = !is.null(coord$limits$x), y = !is.null(coord$limits$y)) |
    vapply(scales, \(s) !is.null(s$limits) && !s$is_discrete(), logical(1))
  start <- lapply(c(x = "x", y = "y"), \(a) {
    axis_view(scales[[a]], coord$limits[[a]], coord$expand %||% TRUE)
  })
  inner <- lapply(c(x = "x", y = "y"), \(a) {
    axis_view(scales[[a]], coord$limits[[a]], FALSE)
  })
  space <- lapply(c(x = "x", y = "y"), \(a) {
    beside <- abs(start[[a]] - inner[[a]])
    if (scales[[a]]$is_discrete() || diff(inner[[a]]) == 0) {
      list(add = beside, times = 0)
    } else {
      list(add = 0, times = beside / diff(inner[[a]]))
    }
  })
  if (any(!is.finite(c(unlist(start), mm))) || any(mm <= 0)) {
    return(NULL)
  }
  # an axis that runs the other way turns the bends of a mirror image
  reverse <- coord$reverse %||% "none"
  way <- c(x = if (reverse %in% c("x", "xy")) -1 else 1, y = if (reverse %in% c("y", "xy")) -1 else 1)
  per_unit <- function(view) {
    s <- mm / c(diff(view$x), diff(view$y))
    if (!is.null(coord$ratio)) {
      s <- min(s[1], s[2] / coord$ratio) * c(1, coord$ratio)
    }
    s * way
  }
  # x and y are in the units of the axes after their scales change them
  bend <- function(x, y, sweep, position, s) {
    at <- bend_point(x * s[1], y * s[2], if (flipped) -sweep else sweep, position)
    list(x = at$x / s[1], y = at$y / s[2])
  }
  ends <- do.call(c, lapply(built@plot@layers, \(l) {
    sweeps <- l$geom_params$page_bend
    if (is.null(sweeps) || !inherits(l$geom, "GeomArrow")) {
      return(NULL)
    }
    d <- l$data
    rows <- split(seq_len(nrow(d)), match(d$group, unique(d$group)))
    purrr::map2(rows, sweeps, \(r, sweep) {
      if (!is.na(sweep)) {
        r <- r[c(1, length(r))]
        list(x = on_scale(scales$x, d$x[r]), y = on_scale(scales$y, d$y[r]), sweep = sweep)
      }
    }) |>
      unname() |>
      purrr::compact()
  }))
  view <- start
  for (k in seq_len(30)) {
    s <- per_unit(view)
    arcs <- lapply(ends, \(e) bend(e$x, e$y, e$sweep, seq(0, 1, length.out = 60), s))
    new <- lapply(c(x = "x", y = "y"), \(a) {
      if (fixed[[a]]) {
        return(start[[a]])
      }
      r <- range(inner[[a]], unlist(lapply(arcs, `[[`, a)), finite = TRUE)
      r + c(-1, 1) * (space[[a]]$add + space[[a]]$times * diff(r))
    })
    # an arc about as tall as the panel would leave no room for the data
    if (any(purrr::map2_lgl(new, start, \(v, w) diff(v) > 3 * diff(w)))) {
      return(NULL)
    }
    moved <- max(abs(new$x - view$x) / diff(new$x), abs(new$y - view$y) / diff(new$y))
    view <- new
    if (moved < 1e-5) {
      break
    }
  }
  s <- per_unit(view)
  back <- function(a, v) {
    scale <- scales[[a]]
    if (scale$is_discrete()) {
      return(v)
    }
    # beyond an axis with set limits, points would be left out
    if (!is.null(scale$limits)) {
      r <- range(scale$get_limits())
      v <- pmin(pmax(v, r[1]), r[2])
    }
    change <- scale$get_transformation()
    if (change$name %in% c("date", "time", "hms")) v else as.numeric(change$inverse(v))
  }
  function(x, y, sweep, position) {
    at <- bend(on_scale(scales$x, x), on_scale(scales$y, y), sweep, position, s)
    list(x = back("x", at$x), y = back("y", at$y))
  }
}

#' Have a grob bend its lines when it is drawn
#' @param x the grob ggarrow makes, or geomtextpath's
#' @param page_bend the angle (radians) each line turns through, or `NULL`
#' @keywords internal
#' @noRd
page_bend_grob <- function(x, page_bend) {
  if (is.null(page_bend) || !inherits(x, c("arrow_path", "labelpath"))) {
    return(x)
  }
  x$ggdiagram_page_bend <- page_bend
  class(x) <- unique(c("ggdiagram_page_bend", class(x)))
  x
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_page_bend <- function(x) {
  # curved text keeps its line in `textpath`
  on_text <- !is.null(x$textpath)
  d <- if (on_text) x$textpath$data else x
  line <- if (on_text) d$id else rep(seq_along(x$id_rle), vctrs::field(x$id_rle, "length"))
  bend <- x$ggdiagram_page_bend
  rows <- split(seq_along(line), match(line, unique(line)))
  if (length(rows) == length(bend)) {
    px <- grid::convertX(d$x, "mm", valueOnly = TRUE)
    py <- grid::convertY(d$y, "mm", valueOnly = TRUE)
    for (i in seq_along(rows)) {
      bent <- bend_line(px[rows[[i]]], py[rows[[i]]], bend[i])
      px[rows[[i]]] <- bent$x
      py[rows[[i]]] <- bent$y
    }
    px <- grid::unit(px, "mm")
    py <- grid::unit(py, "mm")
    if (on_text) {
      x$textpath$data$x <- x$textpath$data$line_x <- px
      x$textpath$data$y <- x$textpath$data$line_y <- py
    } else {
      x$x <- px
      x$y <- py
    }
  }
  # the rest of the steps, with the new lines
  class(x) <- setdiff(class(x), "ggdiagram_page_bend")
  grid::makeContent(x)
}

#' geomtextpath's geom for text on a curve, with arcs bent on the page
#' @keywords internal
#' @noRd
GeomBentLabelpath <- ggplot2::ggproto(
  "GeomBentLabelpath",
  geomtextpath::GeomLabelpath,
  # ggplot2 only passes parameters named in draw_panel's formals, so they are
  # listed
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    lineend = "butt",
    linejoin = "round",
    linemitre = 10,
    label.padding = grid::unit(0.25, "lines"),
    label.r = grid::unit(0.15, "lines"),
    arrow = NULL,
    text_params = geomtextpath::static_text_params("label"),
    page_bend = NULL
  ) {
    ggplot2::ggproto_parent(geomtextpath::GeomLabelpath, self)$draw_panel(
      data,
      panel_params,
      coord,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      label.padding = label.padding,
      label.r = label.r,
      arrow = arrow,
      text_params = text_params
    ) |>
      page_bend_grob(page_bend)
  }
)

#' The arcs that labels are on, for labels that move with them
#'
#' As segment_label_line(), for level labels. A label the arc put at its
#' `position` moves with it. A label with a `center` of its own stays.
#' @returns a data frame with a row for each arc (`NA` for a label that
#'   stays), or `NULL`
#' @keywords internal
#' @noRd
arc_label_line <- function(x, sweeps) {
  label <- x@label
  if (is.null(sweeps) || label@center@length != x@length) {
    return(NULL)
  }
  position <- label@position
  position[is.na(position)] <- 0.5
  position <- rep_len(position, x@length)
  # as in the constructor of `ob_arc`
  theta <- x@start + (x@end - x@start) * position
  at <- x@center + ob_polar(theta = theta, r = x@radius)
  same <- \(u, v) if (length(u) == 0) FALSE else abs(rep_len(u, x@length) - v) < 1e-8
  size <- pmax(x@radius, 1)
  moves <- !is.na(sweeps) &
    abs(label@center@x - at@x) < 1e-8 * size &
    abs(label@center@y - at@y) < 1e-8 * size
  if (!any(moves, na.rm = TRUE)) {
    return(NULL)
  }
  p1 <- x@midpoint(0)
  p2 <- x@midpoint(1)
  d <- data.frame(
    p1@x, p1@y, p2@x, p2@y,
    reach = 0,
    sweep = sweeps,
    position = position,
    # justified by where it is on the arc
    just = same(label@hjust, polar2just(theta, 1.4, axis = "h")) &
      same(label@vjust, polar2just(theta, 1.4, axis = "v"))
  )
  d[!(moves %in% TRUE), ] <- NA
  d
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_arc_label <- function(x) {
  width <- grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  height <- grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  placed <- arc_label_place(
    cbind(c(x$ends$xmin, x$ends$xmax) * width, c(x$ends$ymin, x$ends$ymax) * height),
    x$sweep,
    x$position
  )
  label <- x$draw(
    placed$at[1] / width,
    placed$at[2] / height,
    if (isTRUE(x$just)) placed$just
  )
  grid::setChildren(x, grid::gList(label))
}

#' Where the label of an arc bent on the page goes
#' @param ends the ends of the arc, a two-row matrix, in mm
#' @param sweep,position the angle (radians) the arc turns through, and how
#'   far along it the label is
#' @returns a list with the point `at`, in mm, and `just`, the `h` and `v` of
#'   a label outside the arc there
#' @keywords internal
#' @noRd
arc_label_place <- function(ends, sweep, position) {
  # the direction from the arc's center to the label
  outward <- atan2(diff(ends[, 2]), diff(ends[, 1])) + (position - 0.5) * sweep -
    sign(sweep) * pi / 2
  list(
    at = unlist(bend_point(ends[, 1], ends[, 2], sweep, position), use.names = FALSE),
    just = c(
      h = polar2just(outward, 1.4, axis = "h"),
      v = polar2just(outward, 1.4, axis = "v")
    )
  )
}

# Presets ----

#' @rdname connect
#' @export
connect_elbow <- redefault(connect, route = "hv")
