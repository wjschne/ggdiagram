# Arrays of shapes ----

#' The arguments that make the copies in an array
#'
#' `own` holds the copied shape's geometry and style, which `ob_array()`
#' passes to the constructor; `dots` holds what the caller passed in `...`.
#' An argument given in both is taken from `dots`, so that, e.g.,
#' `ob_array(ob_star(), k = 3, inner_radius = c(0.2, 0.4, 0.6))` makes stars
#' with those inner radii instead of failing with an argument given twice.
#' @keywords internal
#' @noRd
array_args <- function(own, dots) {
  c(own[!names(own) %in% names(dots)], dots)
}

#' @keywords internal
#' @noRd
ob_array_helper <- function(
  x,
  k = 2,
  sep = 1,
  where = "east",
  ...,
  anchor = "center",
  call = rlang::caller_env()
) {
  if (x@length > 1) {
    cli::cli_abort(
      "{.fn ob_array} needs a shape of length 1, not {x@length}.",
      call = call
    )
  }

  dots <- rlang::list2(...)

  p <- as.list(seq(k))
  p[1] <- unbind(x)

  for (i in seq(2, k)) {
    p[i] <- unbind(place(x, p[[i - 1]], where = where, sep = sep))
  }
  p <- bind(p)

  bb <- p@bounding_box
  if (anchor == "center") {
    p_anchor <- bb@center
  } else {
    p_anchor <- bb@point_at(anchor)
  }

  p_center <- p@center - p_anchor + x@center

  l <- character(0)

  if (S7::S7_inherits(x@label, ob_label)) {
    if (x@label@length == 1) {
      l <- ob_label(
        subscript(x@label@label, seq(k)),
        style = x@style,
        center = p_center
      )
    }
  }

  if (is.null(dots$label)) {
    if (length(l) > 0) {
      dots$label <- l
    }
  } else {
    if (S7::S7_inherits(dots$label, ob_label)) {
      dots$label <- ob_label(
        center = p_center,
        label = dots$label@label,
        style = dots$label@style
      )
    }
  }

  list(
    x = x,
    k = k,
    sep = sep,
    anchor = anchor,
    p_center = p_center,
    dots = dots
  )
}

#' Make a grid of shapes with ob_array()
#'
#' The cells are made by the class's own `ob_array()` method, as one row of
#' `rows * columns` shapes (so that `...`, labels, and styles are handled as
#' in other arrays), and then moved to their places. The offsets of the
#' columns come from an array along `where`, and those of the rows from an
#' array 90 degrees clockwise from it, so neighboring shapes are spaced as in
#' an array of one row or column. The grid is then moved so that its
#' bounding box's `anchor` is at the shape's center, as for other arrays.
#' @keywords internal
#' @noRd
ob_array_grid <- function(
  x,
  k,
  sep = 1,
  where = "east",
  ...,
  anchor = "center",
  call = rlang::caller_env()
) {
  if (any(k < 1) || any(k != round(k)) || prod(k) < 2) {
    cli::cli_abort(
      c(
        "{.arg k} must be whole numbers of rows and columns that make at least 2 shapes.",
        x = "{.arg k} is {.val {k}}."
      ),
      call = call
    )
  }
  if (!is.numeric(sep) || !(length(sep) %in% 1:2)) {
    cli::cli_abort(
      "{.arg sep} must be one number, or two (between rows and between columns).",
      call = call
    )
  }
  if (x@length > 1) {
    cli::cli_abort(
      "{.fn ob_array} needs a shape of length 1, not {x@length}.",
      call = call
    )
  }
  sep <- rep_len(sep, 2)
  n_row <- k[1]
  n_col <- k[2]
  row <- rep(seq_len(n_row), each = n_col)
  col <- rep(seq_len(n_col), times = n_row)

  position <- \(o) if (S7::S7_inherits(o, ob_point)) o else o@center
  x0 <- position(x)
  offsets <- \(kk, s, w) {
    if (kk == 1) {
      return(ob_point(0, 0))
    }
    p <- position(ob_array(x, k = kk, sep = s, where = w)) - x0
    ob_point(p@x, p@y)
  }
  where_rows <- degree(where) - degree(90)
  o_col <- offsets(n_col, sep[2], degree(where))
  o_row <- offsets(n_row, sep[1], where_rows)

  dots <- rlang::list2(...)
  if (
    is.null(dots$label) &&
      !S7::S7_inherits(x, ob_label) &&
      S7::prop_exists(x, "label") &&
      S7::S7_inherits(x@label, ob_label) &&
      x@label@length == 1
  ) {
    dots$label <- ob_label(
      subscript(x@label@label, paste0(row, ",", col)),
      style = x@label@style
    )
  }
  id <- dots$id
  dots$id <- NULL

  g <- rlang::inject(ob_array(
    x,
    k = n_row * n_col,
    sep = sep[2],
    where = where,
    !!!dots
  ))
  target <- ob_point(
    x0@x + o_row@x[row] + o_col@x[col],
    x0@y + o_row@y[row] + o_col@y[col]
  )
  now <- position(g)
  g <- nudge(g, ob_point(target@x - now@x, target@y - now@y))

  bb <- if (S7::S7_inherits(g, ob_label)) {
    g@center@bounding_box
  } else {
    g@bounding_box
  }
  p_anchor <- if (anchor == "center") bb@center else bb@point_at(anchor)
  g <- nudge(g, ob_point(x0@x - p_anchor@x, x0@y - p_anchor@y))
  g@id <- if (is.null(id)) {
    paste0("r", row, "c", col)
  } else {
    rep_len(as.character(id), n_row * n_col)
  }
  g
}


# Making shapes from data ----

#' The `label_sloped` values of objects `i` of `x`
#'
#' `label_sloped` is not in an object's `@tibble`, so objects rebuilt from
#' it (by `[` and `bind()`) would get the constructor's default. One value
#' if they all agree. None if it was not given, so that the text of a segment
#' still decides; the labels themselves keep whether they slope.
#' @keywords internal
#' @noRd
pick_label_sloped <- function(x, i = seq_len(x@length)) {
  if (length(attr(x, "label_sloped_given")) == 0) {
    return(logical(0))
  }
  ls <- x@label_sloped
  if (length(ls) == 0) {
    return(ls)
  }
  ls <- rep_len(ls, x@length)[i]
  if (length(unique(ls)) == 1) ls[1] else ls
}

#' Which names a constructor can take
#'
#' `TRUE` for names that match an argument of `fn` (exactly, or as a unique
#' prefix of an argument before `...`, as R matches them, e.g., the `r`
#' column of a circle's tibble for `radius`) or a style property. Functions
#' without `...` take everything, so that they raise their own errors.
#' @keywords internal
#' @noRd
usable_arg_names <- function(nms, fn) {
  args <- names(formals(fn))
  if (!("..." %in% args)) {
    return(rep(TRUE, length(nms)))
  }
  before_dots <- args[seq_len(match("...", args) - 1)]
  exact <- nms %in% c(args, style_all_prop_names, style_alias_names)
  partial <- vapply(nms, function(nm) {
    nzchar(nm) && sum(startsWith(before_dots, nm)) == 1
  }, logical(1))
  exact | partial
}

#' Make shapes from data
#'
#' Allows a data.frame or tibble to be converted to shape objects.
#' @param data data.frame or tibble
#' @param shape shape function
#' @returns shape object
#' @export
#' @examples
#' d <- data.frame(
#'   x = 1:2,
#'   y = 1:2,
#'   fill = c("blue", "forestgreen"),
#'   color = NA,
#'   radius = c(0.25, 0.5))
#'
#' data2shape(d, ob_circle)
data2shape <- function(data, shape) {
  l <- collapse_vertex_radius(data)
  # data can hold other columns (e.g., `group`, or a user's own variables),
  # which are dropped rather than passed on, where they would be ignored
  # with a warning
  l <- l[usable_arg_names(names(l), shape)]
  rlang::inject(shape(!!!l))
}

#' Do shapes of one class have one `vertex_radius`, as an object must?
#' @param x a list of shapes
#' @keywords internal
#' @noRd
same_vertex_radius <- function(x) {
  radii <- lapply(x, \(o) {
    if (!S7::prop_exists(o, "vertex_radius")) return(NULL)
    v <- o@vertex_radius
    if (inherits(v, "unit")) as.character(v) else v
  })
  length(unique(radii)) == 1
}

#' One `vertex_radius` for shapes rebuilt from a tibble
#'
#' Polygons hold one `vertex_radius` for all their shapes, which a tibble
#' repeats on every row. A column whose values are all the same becomes one
#' value, so that `bind()`, `[`, and `data2shape()` can rebuild the shapes.
#' Different values are left for the constructor to refuse.
#' @param l a list of columns
#' @keywords internal
#' @noRd
collapse_vertex_radius <- function(l) {
  # a list, not a tibble, which would recycle one value to every row
  l <- as.list(l)
  v <- l[["vertex_radius"]]
  if (is.list(v) && !inherits(v, "unit")) {
    # radii for each corner of a rectangle; `rectangle_radii()` takes them out
    return(l)
  }
  if (length(v) > 1) {
    key <- if (inherits(v, "unit")) as.character(v) else v
    if (length(unique(key)) == 1) {
      l[["vertex_radius"]] <- v[1]
    }
  }
  l
}


# Fitting shapes around objects ----

#' The bounding box of the objects a shape is fitted around
#'
#' @param fit an object, an `ob_shape_list`, or a list of objects. Labels
#'   count as their centers (their size in plot units is not known), and
#'   LaTeX equations as their rectangles.
#' @param fit_sep padding added on every side
#' @returns a list with `center` (an `ob_point`), `width`, and `height`
#' @keywords internal
#' @noRd
fit_box <- function(fit, fit_sep, call = rlang::caller_env()) {
  if (
    !is.numeric(fit_sep) ||
      length(fit_sep) != 1 ||
      !is.finite(fit_sep)
  ) {
    cli::cli_abort(
      "{.arg fit_sep} must be a single finite number, not {.obj_type_friendly {fit_sep}}.",
      call = call
    )
  }
  xy <- fit_extremes(fit, call = call)
  xr <- range(xy$x)
  yr <- range(xy$y)
  width <- diff(xr) + 2 * fit_sep
  height <- diff(yr) + 2 * fit_sep
  if (width <= 0 || height <= 0) {
    cli::cli_abort(
      c(
        "The shape fitted around {.arg fit} would have no width or height.",
        i = "Give {.arg fit_sep} a positive value."
      ),
      call = call
    )
  }
  list(
    center = ob_point(mean(xr), mean(yr)),
    width = width,
    height = height
  )
}

#' The x and y extremes of the objects in `fit`
#' @keywords internal
#' @noRd
fit_extremes <- function(fit, call) {
  objs <- if (S7::S7_inherits(fit, ob_shape_list)) {
    S7::S7_data(fit)
  } else if (is.list(fit) && !S7::S7_inherits(fit)) {
    fit
  } else {
    list(fit)
  }
  if (length(objs) == 0) {
    cli::cli_abort("{.arg fit} must hold at least one object.", call = call)
  }
  xs <- ys <- numeric(0)
  for (o in objs) {
    if (is_group(o) || (is.list(o) && !S7::S7_inherits(o))) {
      xy <- fit_extremes(if (is_group(o)) o@members else o, call = call)
      xs <- c(xs, xy$x)
      ys <- c(ys, xy$y)
      next
    }
    if (S7::S7_inherits(o, ob_line)) {
      cli::cli_abort(
        "A shape cannot be fitted around an {.cls ob_line}, which has no ends.",
        call = call
      )
    }
    if (S7::S7_inherits(o, ob_label)) {
      xs <- c(xs, o@center@x)
      ys <- c(ys, o@center@y)
      next
    }
    bb <- if (S7::S7_inherits(o, ob_latex)) {
      o@rectangle@bounding_box
    } else if (S7::S7_inherits(o, ob_rectangle) && all(degree(o@angle)@degree == 0)) {
      # its own box
      o
    } else if (S7::S7_inherits(o) && S7::prop_exists(o, "bounding_box")) {
      o@bounding_box
    } else {
      cli::cli_abort(
        "{.arg fit} must hold ggdiagram objects, not {.obj_type_friendly {o}}.",
        call = call
      )
    }
    # from the center, because each corner of a rectangle is slow to find;
    # these boxes are not turned
    center <- bb@center
    xs <- c(xs, center@x - bb@width / 2, center@x + bb@width / 2)
    ys <- c(ys, center@y - bb@height / 2, center@y + bb@height / 2)
  }
  if (length(xs) == 0 || !all(is.finite(c(xs, ys)))) {
    cli::cli_abort(
      "{.arg fit} must hold objects with finite coordinates.",
      call = call
    )
  }
  list(x = xs, y = ys)
}

#' Stop when `fit` is given with the arguments it sets
#'
#' @param given a named logical vector: which of the arguments that `fit`
#'   sets were supplied
#' @keywords internal
#' @noRd
fit_check_conflicts <- function(given, call) {
  if (any(given)) {
    nms <- names(given)[given]
    cli::cli_abort(
      c(
        "Give {.arg fit} or {.arg {nms}}, not both.",
        i = "{.arg fit} sets the position and size of the shape."
      ),
      call = call
    )
  }
  invisible()
}

#' How much larger than half a box a superellipse through its corners is
#'
#' A superellipse |x/a|^m1 + |y/b|^m2 = 1 with `a = k * w / 2` and
#' `b = k * h / 2` passes through the corners of a `w` by `h` box when
#' k^-m1 + k^-m2 = 1: sqrt(2) for an ellipse, nearer 1 as the shape
#' becomes a rectangle.
#' @keywords internal
#' @noRd
superellipse_fit_ratio <- function(m1, m2) {
  if (isTRUE(all.equal(m1, m2))) {
    return(2^(1 / m1))
  }
  stats::uniroot(
    \(k) k^-m1 + k^-m2 - 1,
    lower = 1,
    upper = 2^(1 / min(m1, m2)),
    tol = 1e-12
  )$root
}
