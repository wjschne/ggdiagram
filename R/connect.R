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
#' @param fn a function of `from`, `to`, `args`, and `call`
#' @returns a function with the arguments of `connect()`
#' @keywords internal
#' @noRd
connect_method <- function(fn) {
  # `from` and `to` are named here for R CMD check; formals() then gives the
  # method all of the generic's arguments
  method <- function(from, to) {
    fn(from, to, connect_args(), call = rlang::caller_env())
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
  alpha = numeric(0),
  arrow_head = the$arrow_head,
  arrow_fins = list(),
  arrowhead_length = 7,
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
  if (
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
#' An arc gets new start and end angles where it crosses `from` and `to`; a
#' Bezier curve becomes a path without the points inside them, ending where
#' it crosses their edges. A point at either end is left as it is. Segments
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
    s@start <- ss
    s@end <- ee
  } else if (S7::S7_inherits(s, ob_bezier)) {
    pp <- s@path
    pp@p <- trim_bezier_points(s, from, to)
    pp@label <- s@label
    s <- pp
  }
  s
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
