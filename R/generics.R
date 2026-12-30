# generics ----

## variance ----
#' Variance object
#'
#' @description
#' Creates double-headed arrow paths indicating variance. Unless `color` is
#' given (directly or in `style`), a variance has the color of its shape's
#' outline. If the shape has no outline (`color = NA`), the variance has the
#' color of its fill, or is black if it has no fill either.
#'
#' # Methods
#' `ob_variance` is an S7 generic with methods available for the following classes:
#'
#' `r doclisting::methods_list("ob_variance", "ggdiagram")`
#'
#' @param x object of type `r doclisting::methods_inline("ob_variance", "ggdiagram")`
#' @param where Location on object. Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left")
#' @param theta angle width
#' @param width distance between the two ends of the curve. If given, the curve has the same size and shape on every object, whatever its size, with the round shape that `theta = 50` gives on a circle. `theta` does not apply, and `looseness` makes the curve taller or flatter. Defaults to `NULL`, so that the size of the curve depends on `theta` and the size of the object.
#' @param looseness distance of control points as a ratio of the distance to the object's center (e.g., in a circle of radius 1, looseness = 1.5 means that that the control points will be 1.5 units from the start and end points.)
#' @param bend Angle by which the control points are rotated. Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left"). Defaults to 0.
#' @inherit ob_style params
#' @param style an [ob_style] object. Supplied arguments and `...` override it, and it overrides the defaults.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @returns Returns an object of type [`ob_bezier`]
#' @export
ob_variance <- S7::new_generic(
  "ob_variance",
  dispatch_args = "x",
  fun = function(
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
    # S7 passes every argument to the method as supplied, so the defaults of
    # unsupplied style arguments are put beneath `style` here (ARG-2a)
    style <- style_with_defaults(style)
    S7::S7_dispatch()
  }
)


## covariance ----
#' Covariance object
#'
#' @description Creates double-headed arrow paths indicating variance
#'
#' # Methods
#' `ob_covariance` is an S7 generic with methods available for the following classes:
#'
#' `r doclisting::methods_list("ob_covariance", "ggdiagram")`
#'
#' @param x object of type `r doclisting::methods_inline("ob_covariance", "ggdiagram")`
#'
#' @param x object
#' @param y object
#' @param where exit angle. Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left")
#' @param theta when `where` is `NULL`, the angle between the line from `x` to `y` and the direction in which the curve leaves `x` (and, mirrored, enters `y`). Larger angles make a rounder curve that meets the objects farther from the line between them. Defaults to 45 degrees. Can be numeric (degrees), [degree], [radian], or [turn].
#' @param looseness distance of control points as a ratio of the distance to the object's center (e.g., in a circle of radius 1, looseness = 1.5 means that that the control points will be 1.5 units from the start and end points.)
#' @param bend Angle by which the control points are rotated. Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left"). Defaults to 0
#' @param arc_bend If specified, the covariance is a circular arc (an
#'   [`ob_arc`]) instead of a Bézier curve: the arc that [connect()] draws
#'   between `x` and `y`, with a sagitta (its largest distance from the line
#'   between the objects' centers) of `arc_bend` times half that distance. 1
#'   makes a semicircle, and about 0.41 (`tan(22.5°)`) matches the
#'   roundness of the default `theta` of 45 degrees. Positive values bulge to
#'   the same side as the default Bézier curve (to the left, going from `x` to
#'   `y`), which is the opposite of the sign in [connect()]. `where`, `theta`,
#'   `bend`, and `looseness` do not apply to arcs.
#' @inherit ob_style params
#' @param style an [ob_style] object. Supplied arguments and `...` override it, and it overrides the defaults.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @returns An [`ob_bezier`] object, or an [`ob_arc`] object when
#'   `arc_bend` is given
#' @export
ob_covariance <- S7::new_generic(
  "ob_covariance",
  dispatch_args = c("x", "y"),
  fun = function(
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
    # S7 passes every argument to the method as supplied, so the defaults of
    # unsupplied style arguments are put beneath `style` here (ARG-2a). The
    # fins match the head.
    head_supplied <- !missing(arrow_head)
    fins <- arrow_head
    style <- style_with_defaults(style)
    if (!head_supplied) {
      style <- ob_style(arrow_fins = fins) + style
    }
    S7::S7_dispatch()
  }
)

## ob_array ----
#' Object Arrays
#'
#' @description
#' Make an array of shapes along a line, or a grid of shapes in rows and
#' columns
#'
#' With `k = c(rows, columns)`, the shapes are laid out in a grid. Each row
#' runs in the direction `where`, and each new row starts 90 degrees
#' clockwise from it, so the default (`"east"`) gives rows from left to
#' right, stacked from top to bottom, as in a matrix. Each shape gets an
#' `id` of the form `"r{row}c{column}"` (e.g., `"r2c3"`) unless `id` is
#' given, so a cell can be picked out with `g["r2c3"]` or `g[2, 3]`, a row
#' with `g[2, ]`, and a column with `g[, 3]`. A label is numbered by row and
#' column (e.g., X~1,2~).
#'
#' # Methods
#' `ob_array` is an S7 generic with methods available for the following classes:
#'
#' `r doclisting::methods_list("ob_array", "ggdiagram")`
#' @param x shape
#' @param k number of duplicate shapes to make, or `c(rows, columns)` for a
#'   grid
#' @param sep separation distance between shapes: between the edges of neighboring shapes (for polygons, between their bounding boxes), or between the centers of neighboring points and labels. For a grid, `c(between rows, between columns)`, or one value for both.
#' @param where angle or named direction (e.g.,northwest, east, below, left) in which the shapes are placed (along each row, in a grid)
#' @param anchor bounding box anchor. It comes after `...`, so it must be named in full (`anchor = "west"`); a shape's own arguments, such as the `a` of an ellipse, go in `...`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to shape
#' @returns An array of shapes of the same class as object passed to x
#' @export
#' @examples
#' ggdiagram() + ob_array(ob_circle(radius = 0.5, label = "X"), k = 4, sep = 0.25)
#' ggdiagram() + ob_array(ob_rectangle(width = 1, height = 0.5), k = 3, where = "north")
#' # A grid of 2 rows and 3 columns, with cells picked out by row and column
#' g <- ob_array(ob_circle(radius = 0.5, label = "X"), k = c(2, 3), sep = 0.5)
#' g@id
#' ggdiagram() + g + connect(g[1, 1], g[2, 3])
ob_array <- S7::new_generic(
  name = "ob_array",
  dispatch_args = "x",
  fun = function(x, k = 2, sep = 1, where = "east", ..., anchor = "center") {
    if (!is.numeric(k) || length(k) > 2 || length(k) == 0) {
      cli::cli_abort(
        "{.arg k} must be one number, or two (rows and columns), not {.obj_type_friendly {k}}.",
        call = rlang::current_env()
      )
    }
    if (length(k) == 2) {
      return(ob_array_grid(
        x,
        k = k,
        sep = sep,
        where = where,
        anchor = anchor,
        ...,
        call = rlang::current_env()
      ))
    }
    S7::S7_dispatch()
  }
)

## bind ----

#' bind method
#' @param x list of objects to bind, or the first of them
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> more objects to bind
#'   (unnamed), or properties for the bound object (named)
#' @examples
#' bind(ob_point(1,2), ob_point(3,4))
#' # A list of objects
#' bind(c(ob_point(1,2), ob_point(3,4)))
#' bind(c(ob_circle(ob_point(0,0), radius = 1),
#'        ob_circle(ob_point(1,1), radius = 2)))
#' @export
#' @returns a bound object of same class as x (or list of objects if x contains objects of different types)
bind <- S7::new_generic(name = "bind", dispatch_args = "x")

#' Bind one object to those after it. The method for shapes and
#' labels, and for styles and angles in the files of their classes
#' @keywords internal
#' @noRd
bind_object <- function(x, ...) {
  dots <- rlang::list2(...)
  if (length(dots) == 0) {
    return(x)
  }
  more <- bind_more(dots, call = rlang::caller_env())
  bind(c(list(x), more$objects), !!!more$properties)
}

S7::method(bind, has_style) <- bind_object

#' Split what follows the first argument of bind() into objects (unnamed)
#' and properties (named)
#' @keywords internal
#' @noRd
bind_more <- function(dots, call = rlang::caller_env()) {
  named <- rlang::have_name(dots)
  objects <- dots[!named]
  check <- function(o) {
    known <- purrr::map_lgl(
      list(has_style, ob_angle, ob_shape_list, ob_style, ob_group),
      \(k) S7::S7_inherits(o, k)
    )
    if (any(known) || is.null(o)) {
      return(NULL)
    }
    if (rlang::is_bare_list(o)) {
      return(for (p in o) check(p))
    }
    cli::cli_abort(
      "{.fn bind} takes ggdiagram objects, not {.obj_type_friendly {o}}.",
      call = call
    )
  }
  for (o in objects) check(o)
  objects <- purrr::map(objects, \(o) {
    if (S7::S7_inherits(o, ob_shape_list)) S7::S7_data(o) else o
  })
  list(objects = objects, properties = dots[named])
}

S7::method(bind, S7::class_list) <- function(x, ...) {
  dots <- rlang::list2(...)
  if (!all(rlang::have_name(dots))) {
    more <- bind_more(dots, call = rlang::caller_env())
    return(bind(c(x, more$objects), !!!more$properties))
  }
  all_angles <- all(purrr::map_lgl(x, S7::S7_inherits, class = ob_angle))
  if (all_angles) {
    if (length(x) == 0) {
      return(degree()) # nocov
    }
    trns <- unlist(x)
    if (S7::S7_inherits(x[[1]], turn)) {
      return(turn(trns))
    } else if (S7::S7_inherits(x[[1]], radian)) {
      return(radian(trns * pi * 2))
    } else {
      return(degree(trns * 360))
    }
  }

  x <- unlist(x)
  # groups stay whole
  if (length(x) > 0 && all(purrr::map_lgl(x, is_group))) {
    x <- purrr::map(x, \(g) rlang::inject(S7::set_props(g, !!!dots)))
    return(if (length(x) == 1) x[[1]] else ob_shape_list(x))
  }
  # objects with no shapes add nothing, and many cannot be rebuilt
  none <- purrr::map_lgl(x, is_empty_shape)
  if (any(none) && !all(none)) {
    x <- x[!none]
  }
  .f <- S7::S7_class(x[[1]])@name
  allsame <- allsameclass(x, .f)
  if (all(none) && length(allsame) == 0 && !S7::S7_inherits(x[[1]], ob_point)) {
    return(x[[1]])
  }
  if (length(allsame) > 0) {
    return(bind(ob_shape_list(x)))
  }
  if (.f == "ob_rectangle" && !same_vertex_radius(x)) {
    cli::cli_abort(c(
      "Can't bind rectangles with different values of {.arg vertex_radius} into one object.",
      i = "Keep them apart in an {.fn ob_shape_list}, or make them one with {.fn ob_group}."
    ))
  }

  d <- get_non_empty_list(
    bind_rows_units(
      bind_none_colors(purrr::map(
        x,
        \(o) {
          if (S7::S7_inherits(o, ob_style)) get_tibble(o) else o@tibble
        }
      ) |>
        bind_no_heads())
    )
  )

  .fn <- switch(
    .f,
    degree = degree,
    radian = radian,
    turn = turn,
    ob_arc = ob_arc,
    ob_block_arrow = ob_block_arrow,
    ob_bezier = ob_bezier,
    ob_brace = ob_brace,
    ob_callout = ob_callout,
    ob_cloud = ob_cloud,
    ob_circle = ob_circle,
    ob_cylinder = ob_cylinder,
    ob_ellipse = ob_ellipse,
    ob_function = ob_function,
    ob_intercept = ob_intercept,
    ob_label = ob_label,
    ob_line = ob_line,
    ob_ngon = ob_ngon,
    ob_path = ob_path,
    ob_point = ob_point,
    ob_polygon = ob_polygon,
    ob_rectangle = ob_rectangle,
    ob_reuleaux = ob_reuleaux,
    ob_segment = ob_segment,
    ob_star = ob_star,
    ob_trapezoid = ob_trapezoid,
    ob_style = ob_style,
    ob_polar = ob_point,
    cli::cli_abort("{.fn bind} does not support {.cls {(.f)}} objects.")
  )
  # drop columns the constructor cannot take (e.g., `group`), which it
  # would ignore with a warning
  args <- collapse_vertex_radius(d)
  args <- args[usable_arg_names(names(args), .fn)]
  o <- rlang::inject(.fn(!!!args))
  if (S7::prop_exists(o, "label_sloped")) {
    ls <- unlist(purrr::map(x, pick_label_sloped))
    if (length(ls) == o@length || length(ls) == length(x)) {
      ls <- if (length(unique(ls)) == 1) ls[1] else rep_len(ls, o@length)
      o@label_sloped <- ls
    }
  }
  if (length(dots) > 0) {
    o <- rlang::inject(S7::set_props(o, !!!dots))
  }
  if (
    S7::prop_exists(x[[1]], "label") &&
    !S7::S7_inherits(x[[1]], ob_label)
  ) {
    x_label <- purrr::map(x, \(xx) xx@label)
    is_ob_label <- purrr::map_lgl(x_label, S7::S7_inherits, class = ob_label)
    if (any(is_ob_label)) {
      # a label for each object, so that labels stay with their objects
      x_label <- purrr::map2(x_label, x, \(xx, o) {
        if (!S7::S7_inherits(xx, ob_label)) {
          xx <- ob_label(rep(NA, o@length))
        } else if (xx@length == 1 && o@length > 1) {
          xx <- xx[rep(1, o@length)]
        }
        xx
      })
      o@label <- bind(x_label)
    }
  }
  if (nrow(d) == 0) o[0] else o
}


S7::method(bind, ob_shape_list) <- function(x, ...) {
  dots <- rlang::list2(...)
  if (!all(rlang::have_name(dots))) {
    more <- bind_more(dots, call = rlang::caller_env())
    return(bind(c(S7::S7_data(x), more$objects), !!!more$properties))
  }
  .f <- unique(lapply(x, S7::S7_class))

  csl <- lapply(.f, \(.ff) {
    same <- Filter(
      f = \(xx) {
        S7::S7_inherits(xx, .ff)
      },
      x = S7::S7_data(x)
    )
    # groups stay whole
    if (is_group(same[[1]])) same else list(bind(same))
  }) |>
    unlist(recursive = FALSE)

  # Remove length 0
  csl[names(Filter(function(o) length(o) == 0, csl))] <- NULL

  if (length(csl) > 1) {
    csl_names <- purrr::map_chr(csl, \(xx) S7::S7_class(xx)@name)
    ob_shape_list(csl) |>
      `names<-`(csl_names)
  } else {
    csl[[1]]
  }
}


## unbind ----

#' unbind
#'
#' Converts an object with k elements into a list of k objects
#' @param x object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> additional arguments (not used at this time)
#' @export
#' @returns a list of objects, each of length 1
#' @examples
#' p <- ob_point(1:3, 0)
#' # A list of 3 points
#' unbind(p)
#' # bind() puts them back together
#' bind(unbind(p))
unbind <- S7::new_generic("unbind", dispatch_args = "x")

S7::method(unbind, has_style) <- function(x) {
  # kept in the list, so that what is made from the pieces can be bound
  if (x@length == 0) {
    return(list(x))
  }
  purrr::map(seq_len(x@length), \(i) x[i])
}

S7::method(unbind, ob_shape_list) <- function(x) {
  S7::S7_data(x)
}


#' Map over a ggdiagram object
#'
#' A wrapper for [purrr::map]. It takes a ggdiagram object with multiple elements, applies a function to each element within the object, and returns a ggdiagram object
#' @param .x a ggdiagram object
#' @param .f a function that returns a ggdiagram object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> arguments passed to .f
#' @param .progress display progress if TRUE
#'
#' @returns a ggdiagram object
#' @export
#' @examples
#' p <- ob_point(1:3, 0)
#' # A circle, labeled with its coordinates, at each point
#' ggdiagram() +
#'   map_ob(p, \(pp) ob_circle(pp, radius = 0.4, label = label_object(pp)))
map_ob <- function(.x, .f, ..., .progress = FALSE) {
  if (S7::S7_inherits(.x, has_style) || S7::S7_inherits(.x, ob_angle)) {
    .x <- unbind(.x)
  }
  if (S7::S7_inherits(.x, ob_shape_list)) {
    .x <- c(.x)
  }
  purrr::map(.x, .f, ..., .progress = .progress) |>
    bind()
}

#' Map over two ggdiagram objects
#'
#' A wrapper for [purrr::map2]. It takes two ggdiagram objects with multiple elements, applies a function to each element within the objects, and returns a ggdiagram object
#' @param .x a ggdiagram object
#' @param .y a ggdiagram object
#' @param .f a function that returns a ggdiagram object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> arguments passed to .f
#' @param .progress display progress if TRUE
#'
#' @returns a ggdiagram object
#' @export
#' @examples
#' top <- ob_circle(ob_point(1:3, 2), radius = 0.4)
#' bottom <- ob_circle(ob_point(1:3, 0), radius = 0.4)
#' # Connect each circle on top with the circle below it
#' ggdiagram() + top + bottom + map2_ob(top, bottom, \(a, b) connect(a, b))
map2_ob <- function(.x, .y, .f, ..., .progress = FALSE) {
  if (S7::S7_inherits(.x, has_style) || S7::S7_inherits(.x, ob_angle)) {
    .x <- unbind(.x)
  }
  if (S7::S7_inherits(.y, has_style) || S7::S7_inherits(.y, ob_angle)) {
    .y <- unbind(.y)
  }

  if (S7::S7_inherits(.x, ob_shape_list)) {
    .x <- c(.x)
  }

  if (S7::S7_inherits(.y, ob_shape_list)) {
    .y <- c(.y)
  }
  purrr::map2(.x, .y, .f, ..., .progress = .progress) |>
    bind()
}


## str----
str <- S7::new_external_generic(
  package = "utils",
  name = "str",
  dispatch_args = "object"
)


## plus----
S7::method(`+`, list(S7::class_any, S7::class_any)) <- function(e1, e2) {
  .Primitive("+")(e1, e2) # nocov
}

S7::method(`+`, list(S7::class_character, S7::class_character)) <- function(
    e1,
    e2
) {
  paste0(e1, e2) # nocov
}
S7::method(`+`, list(S7::class_numeric, S7::class_character)) <- function(
    e1,
    e2
) {
  paste0(e1, e2) # nocov
}
S7::method(`+`, list(S7::class_character, S7::class_numeric)) <- function(
    e1,
    e2
) {
  paste0(e1, e2) # nocov
}

## get_tibble----
#' Get object data with styles in a tibble
#'
#' @param x object
#' @export
#' @returns a [tibble::tibble]
#' @examples
#' get_tibble(ob_circle(x = 1:3, radius = 1))
#' # With the geom's defaults where some shapes have no style
#' get_tibble_defaults(bind(c(ob_circle(color = "red"), ob_circle(x = 3))))
get_tibble <- S7::new_generic("get_tibble", "x", fun = function(x) {
  S7::S7_dispatch()
})
S7::method(get_tibble, S7::class_list) <- function(x) {
  purrr::map_df(x, get_tibble)
}

S7::method(get_tibble, ob_shape_list) <- function(x) {
  purrr::map(S7::S7_data(x), get_tibble)
}


## Resect ----
#' resect
#'
#' Shorten segments
#' @param resect a numeric distance
#' @param x object
#' @param distance resect distance
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @export
#' @returns object of same class as x
#' @examples
#' s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
#' # Shortened by 1 at each end
#' s_short <- resect(s, 1)
#' s_short@p1@x
#' s_short@p2@x
#' ggdiagram() + s + s_short@nudge(y = 0.5)
resect <- S7::new_generic("resect", c("x", "distance"))


#' Get object data in a tibble, filling in any missing styles with defaults
#'
#' @param x object
#' @export
#' @returns a [tibble::tibble]
#' @rdname get_tibble
get_tibble_defaults <- S7::new_generic(
  "get_tibble_defaults",
  "x",
  fun = function(x) S7::S7_dispatch()
)
S7::method(get_tibble_defaults, S7::class_any) <- function(x) {
  get_tibble(x)
}




#' Move an object
#'
#' Moves a shape, with its label, by `x` and `y`, or by an [`ob_point`].
#' Polygons, paths, and Bézier curves move every point. For an object
#' holding several shapes, give one distance for all of them or one per
#' shape (e.g., `nudge(p, x = c(0, 2))`).
#'
#' # Methods
#' `nudge()` is an S7 generic with methods available for the following classes:
#'
#' `r generic_classes("nudge")`
#'
#' @param object an object of one of the classes under Methods
#' @param x nudge right and left, or an [`ob_point`] giving both
#'   distances (then omit `y`)
#' @param y nudge up and down
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties of the moved
#'   object (e.g., `color`)
#' @examples
#' ob_circle() |> nudge(x = 2)
#' ob_circle() |> nudge(ob_point(2, 1), fill = "gold")
#' # Alternative to nudge:
#' ob_circle() + ob_point(2, 0)
#' @export
#' @returns object of same class as `object`
nudge <- S7::new_generic(
  "nudge",
  c("object", "x", "y"),
  function(object, x, y, ...) {
    # S7_dispatch() must be called here, not in a lazy argument
    out <- S7::S7_dispatch()
    transform_set(out, ...)
  }
)

#' Set the properties given in `...` of a transformed object
#'
#' The transformations (`nudge()`, `rescale()`, ...) take style properties
#' of the result in `...`. A shape list passes them on to its shapes.
#' @keywords internal
#' @noRd
transform_set <- function(x, ...) {
  # the `...` of a whole diagram holds the arguments of its methods (`id`,
  # `with`), not properties; `id` can be a selection, so they are not
  # evaluated here
  if (inherits(x, c("ggdiagram::ob_path_diagram", "ggdiagram::ob_graph"))) {
    return(x)
  }
  s <- rlang::list2(...)
  if (length(s) == 0 || S7::S7_inherits(x, ob_shape_list)) {
    return(x)
  }
  rlang::inject(S7::set_props(x, !!!s))
}

#' Move the stored position of an object's label
#'
#' Shapes such as circles, segments, arcs, and polygons store where their
#' label goes when they are made. When the shape is moved, turned, or
#' rescaled, `f` (a function of an `ob_point`) moves the label the same way.
#' The tip of a callout's pointer (`@pointer`) moves with it, so that every
#' transformation that moves labels carries the pointer along. Objects
#' without an `ob_label` or a pointer are returned unchanged.
#' @keywords internal
#' @noRd
move_label <- function(x, f) {
  if (S7::prop_exists(x, "label") && S7::S7_inherits(x@label, ob_label)) {
    x@label@center <- f(x@label@center)
  }
  if (S7::prop_exists(x, "pointer")) {
    x@pointer <- f(x@pointer)
  }
  x
}

# unions ----
class_numeric_or_character <- S7::new_union(
  S7::class_numeric,
  S7::class_character
)
class_numeric_or_unit <- S7::new_union(S7::class_numeric, class_unit)

#' Make a variant of a function with alternate defaults
#'
#' Makes a copy of a function with new defaults. Similar to [`purrr::partial`] except that arguments with new defaults still accept input.
#'
#' @param .f function
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> new defaults
#'
#' @returns function
#' @export
#'
#' @examples
#' squircle <- redefault(ob_ellipse, m1 = 4)
#' squircle(a = 3)
redefault <- function(.f, ...) {
  # adapted from diversitree::set.defaults
  new_defs <- rlang::list2(...)
  att <- attributes(.f)
  formals(.f)[names(new_defs)] <- new_defs
  attributes(.f) <- att[names(att) != "srcref"]
  .f
}




## as.geom ----
#' as.geom function
#'
#' Converts a ggdiagram shape to a ggplot2 geom
#'
#' Usually the `as.geom` function is not necessary to call explicitly because it is called whenever a ggdiagram shape is added to a ggplot. However, in complex situations (e.g., making a function that assembles many objects), it is sometimes necessary to make the call explicitly.
#'
#' @param x a shape
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Pass arguments to ggplot2::geom_point
#' @rdname as.geom
#' @returns geom
#' @export
#' @examples
#' c1 <- ob_circle(radius = 3)
#' ggplot2::ggplot() +
#'   as.geom(c1, fill = "black") +
#'   ggplot2::coord_equal()
#'
as.geom <- S7::new_generic("as.geom", "x", function(x, ...) {
  if (is_empty_shape(x)) {
    return(list())
  }
  S7::S7_dispatch()
})

S7::method(as.geom, ob_shape_list) <- function(x, ...) {
  unlist(lapply(c(x), \(g) as.geom(g, ...)))
}

S7::method(`+`, list(class_gg, has_style)) <- function(e1, e2) {
  add_as_geom(e1, e2) # nocov
}

S7::method(`+`, list(class_gg, ob_shape_list)) <- function(e1, e2) {
  add_as_geom(e1, e2) # nocov
}

S7::method(update_ggplot, list(has_style, class_ggplot)) <-
  function(object, plot, ...) {
    add_as_geom(plot, object) # nocov
  }

#' @noRd
#' @keywords internal
make_geom_helper <- function(d = NULL, aesthetics, user_overrides, ...) {
  dots <- list(...)
  # the fill of a curve (e.g., from the shapes that it joins) is not drawn, so
  # labels must not find it behind them (label_find_behind())
  if (identical(aesthetics@geom, geom_arrow_maybe_gradient) && !is.null(d)) {
    d$fill <- NULL
  }
  # labels' padding and margins reach ggtext as parameters, which the plot's
  # coordinate system cannot see; copies in the data let it measure the
  # labels' boxes and make room for them (CoordDiagram)
  if (identical(aesthetics@geom, geom_label_text) && !is.null(d)) {
    d$label_box_padding <- d[["label.padding"]] %||% list(NULL)
    d$label_box_margin <- d[["label.margin"]] %||% list(NULL)
    d$label_box_text_width <- d[["text_width"]] %||% NA_real_
    d$label_box_width <- d[["box_width"]] %||% NA_real_
    aesthetics@omit_names <- unique(c(aesthetics@omit_names, label_box_columns))
  }
  omit_names <- unique(
    c(
      aesthetics@omit_names,
      setdiff(
        names(ob_style@properties),
        unique(c(
          aesthetics@mappable_bare,
          aesthetics@required_aes,
          aesthetics@not_mappable,
          aesthetics@mappable_identity
        ))
      )
    )
  )

  # add group so that I() function will not disturb drawing order
  if (!("group" %in% unique(c(omit_names, colnames(d))))) {
    d$group <- seq_len(nrow(d))
  }
  # 1 row per unique combination of not mappable arguments
  d_nested <- tidyr::nest(d, .by = dplyr::any_of(aesthetics@not_mappable))

  # all colnames  but data
  not_mapped_names <- colnames(d_nested)[colnames(d_nested) != "data"]
  d_isunit <- purrr::map_lgl(d_nested, grid::is.unit)
  d_unit_names <- names(d_isunit[d_isunit])
  # a column has one type of unit, whatever the number of rows
  d_unit_types <- purrr::map_chr(d_nested[, d_unit_names], \(u) grid::unitType(u)[1])

  d_nested <- dplyr::mutate(
    d_nested,
    dplyr::across(dplyr::all_of(d_unit_names), .fns = as.numeric)
  )

  d_all <- tidyr::nest(
    d_nested,
    .by = dplyr::all_of("data"),
    .key = "unmappable"
  )

  # make geom for each row in d_nested
  purrr::pmap(d_all, \(data, unmappable) {
    if ("p_unnest" %in% colnames(data)) {
      data <- tidyr::unnest(data = data, "p_unnest")
    }

    # make list of not mapped arguments
    not_mapped <- as.list(unmappable)

    not_mapped <- purrr::map2(not_mapped, names(not_mapped), \(x, name) {
      if (name %in% c("label.margin", "label.padding", "gradient", "shade", "pattern", "shadow", "mark")) {
        x <- x[[1]]
      }
      x
    })

    not_mapped <- purrr::map2(not_mapped, names(not_mapped), \(x, name) {
      if (name %in% d_unit_names) {
        x <- grid::unit(x, d_unit_types[name]) # nocov
      }
      x
    })

    # where only some of the objects have one, the others use `resect`
    not_mapped <- not_mapped[
      !(names(not_mapped) %in% c("resect", "resect_fins", "resect_head") & is.na(not_mapped))
    ]

    # get mappable names
    data_names <- colnames(data)

    # get names for bare mapping
    bare_mapping <- intersect(
      unique(c(aesthetics@required_aes, aesthetics@mappable_bare)),
      data_names
    )

    # omitted arguments
    omit_mapping <- unique(c(
      omit_names,
      names(user_overrides),
      not_mapped_names
    ))

    # gename names for identity mapping
    identity_mapping <- setdiff(
      data_names,
      unique(c(bare_mapping, omit_mapping))
    )

    myaes <- aes_injection(
      bare_mapping = bare_mapping,
      identity_mapping = identity_mapping,
      omit_mapping = omit_mapping
    )

    # Call the geom from the global environment with fully evaluated
    # arguments. ggplot2 layers record the environment they were called
    # from; if that were this frame, its unevaluated promises would chain
    # back through every calling frame, and saving the plot (e.g., in a
    # knitr/Quarto cache) would serialize all of them.
    layer <- rlang::exec(
      aesthetics@geom,
      mapping = myaes,
      data = data,
      !!!user_overrides,
      !!!not_mapped,
      !!!dots,
      .env = globalenv()
    )
    separate_layer(layer)
  })
}

#' Keep a layer apart from the plot's own aesthetics and legends
#'
#' An object has its own data, so the plot's aesthetics (e.g., `x = wt` in
#' `ggplot(mtcars, aes(wt, mpg))`) would look for columns it does not have.
#' Its styles are used as they are, so it has nothing to show in a legend,
#' but it would be drawn in the keys of the plot's other layers. These are
#' set on the layer, not given to the geom, because `geom_abline()` and
#' `geom_vline()` do not take `inherit.aes`.
#' @param layer a ggplot2 layer
#' @keywords internal
#' @noRd
separate_layer <- function(layer) {
  layer$inherit.aes <- FALSE
  layer$show.legend <- FALSE
  layer
}

#' @keywords internal
#' @noRd
trimmer <- function(x) {
  notabs <- gsub(x = x, pattern = "\\t", replacement = " ")
  trimws(gsub(
    x = notabs,
    pattern = "\\s+",
    replacement = " "
  ))
}

#' @keywords internal
#' @noRd
rounder <- function(
    x,
    digits = 2,
    add = FALSE,
    output = c("markdown", "latex")
) {
  output <- rlang::arg_match(output)
  minus <- if (output == "markdown") "\u2212" else "-"
  x <- drop_noise(x)
  size <- trimws(formatC(abs(x), digits = digits, format = "fg"))
  size[is.na(x)] <- "NA"
  # zero (and a missing value) takes no minus sign
  negative <- !is.na(x) & x < 0
  if (add) {
    paste0(ifelse(negative, paste0(" ", minus, " "), " + "), size)
  } else {
    paste0(ifelse(negative, minus, ""), size)
  }
}

#' Set to 0 numbers that are only floating-point noise (e.g., 0.3 - 0.1 - 0.2)
#' @keywords internal
#' @noRd
drop_noise <- function(x) {
  x[!is.na(x) & abs(x) < 1e-10] <- 0
  x
}

#' A sum of terms, such as "2x + 3", as an equation shows it
#'
#' Terms that round to 0 are left out, a coefficient that rounds to 1 is
#' left out before a variable ("x", not "1x"), and the first term takes a
#' sign only if negative. With no terms left, the expression is "0".
#' @param coefs a list of numeric vectors, one per term, all the same length
#' @param vars the variable of each term, already emphasized (e.g., "*x*"),
#'   or "" for a constant
#' @param digits,output passed to `rounder()`
#' @returns a character vector, one expression per element of the vectors
#' @keywords internal
#' @noRd
linear_expression <- function(coefs, vars, digits = 2, output = "markdown") {
  n <- length(coefs[[1]])
  vapply(
    seq_len(n),
    \(i) {
      out <- ""
      for (k in seq_along(coefs)) {
        cf <- drop_noise(coefs[[k]][i])
        size <- trimws(formatC(abs(cf), digits = digits, format = "fg"))
        if (size == "0") {
          next
        }
        first <- out == ""
        signed <- rounder(cf, digits = digits, add = !first, output = output)
        if (vars[k] != "" && size == "1") {
          signed <- sub("1$", "", signed)
        }
        out <- paste0(out, signed, vars[k])
      }
      if (out == "") "0" else trimmer(out)
    },
    character(1)
  )
}

#' @keywords internal
#' @noRd
emphasis <- function(x, output = "markdown") {
  if (output == "markdown") {
    x <- paste0("*", x, "*")
  }
  x
}

## Equation ----
#' equation
#'
#' Get equation for object
#'
#' @param x object
#' @param type equation type. Can be `y` (default), `general`, or `parametric`
#' @param output Can be `markdown` (default) or `latex`
#' @param digits rounding digits
#' @export
#' @returns string
#' @examples
#' l1 <- ob_line(slope = 2, intercept = 4)
#' c1 <- ob_circle(radius = 3)
#' equation(c1)
#' equation(l1)
equation <- S7::new_generic(
  "equation",
  dispatch_args = "x",
  fun = function(
    x,
    type = c("y", "general", "parametric"),
    output = c("markdown", "latex"),
    digits = 2
  ) {
    S7::S7_dispatch()
  }
)


# Projection ----
#' Find projection of a point on an object (e.g., line or segment)
#'
#' @param p ob_point
#' @param object object (e.g., line or segment)
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style object
#' @export
#' @returns ob_point
#' @examples
#' l1 <- ob_line(slope = 0.5, intercept = 1)
#' p <- ob_point(c(0, 2, 4), c(3, 4, 1))
#' # The nearest point on the line to each point
#' p_proj <- projection(p, l1)
#' ggdiagram() +
#'   l1 +
#'   ob_segment(p, p_proj, linetype = "dashed") +
#'   p +
#'   p_proj
projection <- S7::new_generic("projection", c("p", "object"))


## midpoint----
#' Get one or more points at positions from 0 to 1
#'
#' It is possible to get more than one midpoint by specifying a position vector with a length greater than 1. Position values outside 0 and 1 will usually work, but will be outside the object.
#' @param x object
#' @param y object (can be omitted for segments and arcs)
#' @param position numeric vector. 0 is start, 1 is end. Defaults to 0.5
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @export
#' @returns ob_point
#' @examples
#' p1 <- ob_point(0, 0)
#' p2 <- ob_point(4, 2)
#' midpoint(p1, p2)
#' # A quarter of the way from p1 to p2
#' midpoint(p1, p2, position = 0.25)
#' # Between the edges of two circles
#' c1 <- ob_circle(x = 0)
#' c2 <- ob_circle(x = 5)
#' ggdiagram() + c1 + c2 + midpoint(c1, c2)
midpoint <- S7::new_generic(
  "midpoint",
  c("x", "y"),
  fun = function(x, y, position = 0.5, ...) {
    S7::S7_dispatch()
  }
)


#' @keywords internal
#' @noRd
rotate2columnmatrix <- function(x, theta) {
  if (all(theta == 0)) {
    return(x)
  }
  x_rotated <- x %*%
    matrix(
      c(cos(theta), -sin(theta), sin(theta), cos(theta)),
      nrow = 2,
      ncol = 2
    )
  colnames(x_rotated) <- NULL
  x_rotated
}


#' Automatic label for objects
#'
#' @param object object
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> additional arguments
#' @returns string
#' @export
#' @examples
#' label_object(ob_point(1.234, 5))
#' label_object(ob_point(1.234, 5), accuracy = 0.01)
#' # Label points with their coordinates
#' p <- ob_point(c(1, 3), c(2, 1))
#' ggdiagram() +
#'   p +
#'   ob_label(label_object(p), center = p + ob_point(0, 0.3))
label_object <- S7::new_generic("label_object", "object")

# connect ----

#' Arrow connect one shape to another
#'
#' By default, will create an [`ob_segment`] with an arrowhead on the end. If `arc_bend` is specified, an [`ob_arc`] with an arrowhead will be created instead. If `from_offset` or `to_offset` are specified, an [`ob_bezier`] with an arrowhead will be created. If `route` is `"hv"`, `"vh"`, `"hvh"`, or `"vhv"`, an [`ob_path`] made of horizontal and vertical legs (an elbow connector) will be created.
#'
#' `connect_elbow()` is `connect()` with `route = "hv"`. It takes the other
#' routes too, e.g., `connect_elbow(a, b, route = "vhv")`.
#'
#' # Methods
#' `connect()` is an S7 generic with methods available for the following classes:
#'
#' * `from`: `r generic_classes("connect")`
#' * `to`: `r generic_classes("connect", 2)`
#'
#' @param from,to the objects to connect, each of one of the classes under Methods
#' @param arc_bend If specified, the arrow will be an arc with a sagitta sized in proportion to the distance between points. The sagitta is the largest distance from the arc's chord to the arc itself. Negative values bend left. Positive values bend right. 1 and -1 create semi-circles. 0 is not allowed; leave it out for a straight connector. If specified, will override `from_offset` and `to_offset`.
#' @param from_offset If specified, arrow will be a bezier curve. The `from_offset` is a point (ob_point or ob_polar) that is added to `from` to act as a control point in the bezier curve.
#' @param to_offset If specified, arrow will be a bezier curve. The `to_offset` is a point (ob_point or ob_polar) that is added to `to` to act as a control point in the bezier curve.
#' @param from_position,to_position Where the connector meets `from` or `to`
#'   when it is a segment, path, Bézier curve, or arc (e.g., another
#'   connector): a number from 0 (its start) to 1 (its end), or one for each.
#'   The default is the middle (0.5), except that an arc, which has a center,
#'   is met at the edge of its circle unless a position is given. An arrow to
#'   another arrow shows moderation, for example. The connector does not follow
#'   the line if it is moved later.
#' @param route How the connector runs: `"straight"` (the default), or in
#'   horizontal (h) and vertical (v) legs, as with TikZ's `-|` and `|-`:
#'   `"hv"` runs horizontally and then vertically, with one corner, `"vh"`
#'   vertically and then horizontally, `"hvh"` horizontally, vertically
#'   halfway between the objects, and horizontally again, and `"vhv"`
#'   vertically, horizontally, and vertically. The route runs between the
#'   objects' centers (a brace's tip, or a point), and is cut where it leaves
#'   `from` and enters `to`, so the legs meet the shapes' sides. Legs of zero
#'   length are dropped, so objects in line give a straight connector. Cannot
#'   be combined with `arc_bend`, `from_offset`, or `to_offset`. Labels on
#'   elbow connectors are upright unless `label_sloped` is given. On a
#'   straight connector, text of up to 5 characters is level on the line, and
#'   longer text slopes above it, and is never upside down.
#' @param vertex_radius Corner radius of an elbow connector (a `route` other
#'   than `"straight"`), in plot units, as for the radius of a circle. Each
#'   corner becomes a quarter circle, made smaller where a leg is too short
#'   for it. Empty (the default) or 0 gives square corners. One value, or one
#'   per connector.
#' @param trunk Do elbow connectors that leave one shape for several, or that
#'   go from several to one, share a line? If `TRUE`, they turn at the same
#'   place, what they share is drawn once, and those that merge have one
#'   arrowhead. The crossbar is halfway between the shape they share and the
#'   nearest of the others (a third of the way if connectors that branch have
#'   labels, which need the room). A number between 0 and 1 puts it closer to the
#'   shape they share (e.g., 0.25) or to the others (e.g., 0.75). Needs the
#'   `route` `"vhv"` or `"hvh"`. A label goes on the part that is only its
#'   connector's, at its `position` there. With `vertex_radius`, corners where
#'   another line goes on stay square. If the shapes differ in color, the
#'   connectors have the color of the shape they share. The connectors must
#'   all end at different shapes, or all start at different ones. In a tree,
#'   where both are several, each parent has a trunk of its own.
#' @details If `color` and `gradient` are not specified, the connector is drawn with a color gradient from the color of the `from` object to the color of the `to` object. The color of an object is that of its outline: its `color`, or black if `color` is not set. If it has no outline (e.g., `color = NA`), it is its `fill`, or black if it has no fill either. A fill that is too pale for a line is made darker, with the same hue, until its contrast with the page is 4.5 to 1. (The page is white unless `options(ggdiagram.paper = )` says otherwise.) The color of a label is the line around its box (`label.color`), or black: its `color` is its text, and its `fill` a background. If the two colors are identical, no gradient is used and the connector has that color. The text of a label has the connector's color (that of the gradient at the label's `position`), unless the label has a `color` of its own. If that color would be hard to read on the label's box (or, with no box, on the shape or page behind it), the text is a darker or lighter version of it. The box of a label has the color of what is behind it, a filled shape or the background of the plot's theme, unless the label has a `fill` of its own.
#'
#' A connector from or to an [`ob_label`] runs to the label's point (its `center`, moved by `nudge_x` and `nudge_y`), and is cut back to the edge of the label's box when the plot is drawn, because the box has no size until then: its text, font, padding, and the size of the figure decide it. The labels are kept in the connector's `from_label` and `to_label`, so its `@p1` and `@p2`, and a label on it, are at the labels' points, and `resect` is the gap between the connector and the nearest part of the box.
#'
#' The bend of an arc (`arc_bend`) is measured on the page, so it looks the same in any plot. In plots whose axes differ in scale, as in most plots of data, the [`ob_arc`] itself describes an arc in the units of the axes (e.g., its `@midpoint()`), which is not where the arrow is drawn. Give the arrow a `label` rather than placing one at a point on the arc.
#'
#' @inheritParams ob_bezier
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Arguments passed to [ob_style] (e.g., `distort`, `force_arrow`, or `gradient`), which apply whether the connector is a segment, an arc, or a Bezier curve.
#' @export
#' @returns An [`ob_segment`], or an [`ob_arc`], [`ob_bezier`] (or, between
#'   shapes, the [`ob_path`] left when it is cut at their edges), or
#'   [`ob_path`], as described above. It holds no connectors if `from` or `to`
#'   holds no shapes.
#' @examples
#' c1 <- ob_circle(x = 0, label = "A")
#' c2 <- ob_circle(x = 4, label = "B")
#' # A segment between the edges of two circles, an arc, and a Bezier curve
#' # that leaves c1 upward
#' ggdiagram() +
#'   c1 +
#'   c2 +
#'   connect(c1, c2) +
#'   connect(c1, c2, arc_bend = 0.5, color = "steelblue") +
#'   connect(c1, c2, from_offset = ob_polar(degree(90), 2), color = "firebrick")
#' # Labels, joined at the edges of their boxes: a segment, and elbow
#' # connectors with square and rounded corners
#' box <- redefault(
#'   ob_label,
#'   fill = "lightblue",
#'   label.padding = ggplot2::margin(5, 5, 5, 5)
#' )
#' start <- box("Start")
#' step <- box("A much longer step", center = ob_point(0, -1.5))
#' done <- box("Done", center = ob_point(3, 0))
#' end <- box("Archive", center = ob_point(1.5, 1.5))
#' ggdiagram() +
#'   start + step + done + end +
#'   connect(start, step) +
#'   connect_elbow(step, done) +
#'   connect(done, end, route = "vhv", vertex_radius = 0.2)
#' # The four elbow routes
#' routes <- c("hv", "vh", "hvh", "vhv")
#' from <- ob_circle(ob_point(c(0, 5, 10, 15), 0), radius = 0.8, label = routes)
#' to <- ob_circle(ob_point(c(3, 8, 13, 18), 3), radius = 0.8)
#' d <- ggdiagram() + from + to
#' for (i in 1:4) {
#'   d <- d + connect(from[i], to[i], route = routes[i])
#' }
#' d
#' # One line that branches to three boxes, and three that merge into one
#' one <- ob_rectangle(ob_point(0, c(2, -2)), width = 2, height = 0.8, label = c("Invite", "Assess"))
#' three <- ob_rectangle(ob_point(c(-3, 0, 3), 0), width = 2, height = 0.8, label = 1:3)
#' ggdiagram() +
#'   one + three +
#'   connect(one[1], three, route = "vhv", trunk = TRUE, resect = 1) +
#'   connect(three, one[2], route = "vhv", trunk = TRUE, resect = 1)
#' # An arrow that ends on another arrow
#' effect <- connect(c1, c2)
#' moderator <- ob_circle(ob_point(2, 3), label = "M")
#' ggdiagram() +
#'   c1 + c2 + moderator + effect +
#'   connect(moderator, effect, to_position = 0.5, resect = 1)
connect <- S7::new_generic(
  "connect",
  c("from", "to"),
  function(
    from,
    to,
    ...,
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
    id = character(0)
  ) {
    # S7 passes every argument to the method as supplied, so the defaults of
    # unsupplied style arguments are put beneath `style` here (ARG-2a)
    style <- style_with_defaults(style)
    # the choices are given, because presets such as connect_elbow() change
    # the default
    route <- rlang::arg_match(route, connect_routes)
    if (
      route != "straight" &&
        !(is.null(arc_bend) && is.null(from_offset) && is.null(to_offset))
    ) {
      cli::cli_abort(
        "{.arg route} cannot be combined with {.arg arc_bend}, {.arg from_offset}, or {.arg to_offset}.",
        call = rlang::current_env()
      )
    }
    check_trunk(trunk, route, call = rlang::current_env())
    if (length(vertex_radius) > 0) {
      if (route == "straight") {
        cli::cli_abort(
          "{.arg vertex_radius} rounds the corners of elbow connectors, so it needs a {.arg route} other than {.val straight}.",
          call = rlang::current_env()
        )
      }
      if (inherits(vertex_radius, "unit") || !is.numeric(vertex_radius) || anyNA(vertex_radius) || any(vertex_radius < 0)) {
        cli::cli_abort(
          "{.arg vertex_radius} must be a non-negative number in plot units, not {.obj_type_friendly {vertex_radius}}.",
          call = rlang::current_env()
        )
      }
    }
    if (length(label_sloped) == 0) {
      if (route != "straight") {
        # text set along an elbow would bend around its corners
        label_sloped <- FALSE
      } else if (any(arc_bend != 0) || !is.null(from_offset) || !is.null(to_offset)) {
        label_sloped <- TRUE
      }
      # otherwise, ob_segment() decides
    }
    if (holds_nothing(from) || holds_nothing(to)) {
      return(empty_connector(route, arc_bend, from_offset, to_offset))
    }
    s <- S7::S7_dispatch()
    s <- connect_default_gradient(
      s,
      from,
      to,
      # methods that call connect() again pass on a color that is not given
      color_given = length(color) > 0,
      style = style,
      dots = rlang::list2(...),
      trunk = trunk
    )
    connect_label_color(s, label)
  }
)


#' Place an object a specified distance from another object
#'
#' @description
#' Moves `x` so that it is `sep` from `from`, in the direction `where`.
#'
#' # Methods
#' `place()` is an S7 generic with methods available for the following classes:
#'
#' * `x`: `r generic_classes("place")`
#' * `from`: `r generic_classes("place", 2)`
#'
#' @param x the object to place, of one of the classes under Methods
#' @param from the object that `x` is placed in relation to, of one of the classes under Methods
#' @param where named direction, angle, or number (degrees)
#' @param sep separation distance
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Arguments passed to [ob_style]
#' @details
#' A label ([ob_label()]) can be placed beside a point, another label, or a
#' shape, as TikZ's `label=` option does. Beside a shape, it goes `sep`
#' beyond the point of the shape's edge in the direction `where`; beside a
#' point or a label, `sep` from its center. Its `hjust` and `vjust` are set so
#' that the text lies on the far side: centered above or below, beside on the
#' left or right, and with a corner toward the object on the diagonals.
#'
#' Not every pair of classes under Methods has a method: only a label can be
#' placed beside a label, and an [`ob_line`] only beside
#' an [`ob_circle`] or an [`ob_ellipse`].
#' @export
#' @returns object of same class as `x`. It holds no shapes if `x` or `from`
#'   holds none.
#' @examples
#' a <- ob_circle(radius = 1, label = "A")
#' b <- place(ob_circle(radius = 0.5, label = "B"), a, where = "east", sep = 1)
#' c3 <- place(ob_rectangle(width = 1, height = 0.5, label = "C"), a, where = "south")
#' ggdiagram() + a + b + c3 + connect(a, b) + connect(a, c3)
#' # Labels beside a shape
#' r <- ob_rectangle(width = 3, height = 1.5)
#' ggdiagram() +
#'   r +
#'   place(ob_label("Stage 1"), r, where = "north", sep = 0.1) +
#'   place(ob_label("note"), r, where = 30, sep = 0.1) +
#'   place(ob_label(c("in", "out")), r, where = c("west", "east"), sep = 0.1)
place <- S7::new_generic(
  name = "place",
  c("x", "from"),
  fun = function(x, from, where = "right", sep = 1, ...) {
    if (is_empty_shape(x)) {
      return(x)
    }
    # nothing is placed beside an object with no shapes
    if (is_empty_shape(from)) {
      if (S7::S7_inherits(x, shape)) {
        return(empty_shape(x))
      }
      cli::cli_abort("{.arg from} holds no shapes to place {.arg x} beside.")
    }
    S7::S7_dispatch()
  }
)



