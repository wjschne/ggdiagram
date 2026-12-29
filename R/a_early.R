do_nothing <- function(x) {
  # nocov start
  # Helps devtools:check find packages
  if (FALSE) {
    p1 <- ggforce::geom_circle()
    p2 <- arrowheadr::arrow_head_deltoid(d = 2.3, n = 100)
    p3 <- geomtextpath::geom_labelcurve()
    p4 <- bezier::bezier(t = 0.5, p = c(0, 0, 1, 1))
    p5 <- tinter::tinter("red")
  }
  # nocov end
}

#' @export
#' @importFrom S7 prop
S7::prop

#' @export
#' @importFrom S7 set_props
S7::set_props

#' @export
#' @importFrom S7 props
S7::props

# internal states ----
the <- new.env(parent = emptyenv())


#' Add the columns of a template that a data frame lacks, as `NA`
#'
#' Used to line up the columns of two tibbles before rows are replaced.
#' Binding a zero-row slice would do the same, but unit columns (e.g., a
#' `vertex_radius` given with [grid::unit()]) cannot be sliced to length 0.
#' @keywords internal
#' @noRd
add_missing_columns <- function(d, template) {
  for (col in setdiff(colnames(template), colnames(d))) {
    d[[col]] <- rep(NA, nrow(d))
  }
  d
}

#' Replace rows of a data frame, column by column
#'
#' `d[i, ] <- value` on a tibble goes through vctrs, which cannot assign
#' into unit columns; base `[<-` on each column can.
#' @keywords internal
#' @noRd
replace_rows <- function(d, i, value) {
  for (col in colnames(d)) {
    d[[col]][i] <- value[[col]]
  }
  d
}

#' @keywords internal
#' @noRd
character_index <- function(i, id, call = rlang::caller_env()) {
  if (is.character(i) || is.factor(i)) {
    requested <- as.character(i)
    i <- vctrs::vec_locate_matches(i, id)$haystack |>
      stats::na.omit() |>
      unclass()
    if (length(i) == 0) {
      cli::cli_abort(
        "There are no objects with an {.arg id} equal to {.val {requested}}.",
        call = call
      )
    }
  }
  i
}

#' `FALSE` for a choice that includes `"none"` (ARG-5)
#'
#' Returns `"none"` for `FALSE`, fails for `TRUE`, which names no choice,
#' and returns other values as they are, for `rlang::arg_match()`.
#' @param x the value given
#' @param arg the name of the argument
#' @param choices the choices, for the error message
#' @keywords internal
#' @noRd
false_to_none <- function(x, arg, choices, call = rlang::caller_env()) {
  if (isFALSE(x)) {
    return("none")
  }
  if (isTRUE(x)) {
    others <- setdiff(choices, "none")
    cli::cli_abort(
      c(
        "{.arg {arg}} cannot be {.code TRUE}, which names no choice.",
        i = "Use {.code FALSE} (or {.val none}), or one of {.or {.val {others}}}."
      ),
      call = call
    )
  }
  x
}

#' Positions of grid cells picked out by row and column
#'
#' `x[i, j]` on a grid made by `ob_array(k = c(rows, columns))` looks up the
#' ids `"r{i}c{j}"`. A missing `i` or `j` means every row or column that the
#' ids have. Cells come row by row.
#' @param i,j row and column numbers, or `NULL` for all
#' @returns integer positions
#' @keywords internal
#' @noRd
grid_index <- function(x, i, j, call = rlang::caller_env()) {
  id <- x@id
  m <- regmatches(id, regexec("^r([0-9]+)c([0-9]+)$", id))
  is_cell <- lengths(m) == 3
  if (!any(is_cell)) {
    cli::cli_abort(
      c(
        "{.code x[i, j]} needs a grid made by {.fn ob_array} with {.code k = c(rows, columns)}.",
        i = "Its cells have ids such as {.val r1c2}; use {.code x[i]} or {.code x[id]} for other objects."
      ),
      call = call
    )
  }
  rows <- as.integer(vapply(m[is_cell], `[`, character(1), 2))
  cols <- as.integer(vapply(m[is_cell], `[`, character(1), 3))
  for (nm in c("i", "j")) {
    v <- get(nm)
    if (!is.null(v) && (!is.numeric(v) || any(v < 1) || any(v != round(v)))) {
      cli::cli_abort(
        "{.arg {nm}} must be row or column numbers.",
        call = call
      )
    }
  }
  i <- i %||% sort(unique(rows))
  j <- j %||% sort(unique(cols))
  wanted <- paste0("r", rep(i, each = length(j)), "c", rep(j, times = length(i)))
  pos <- match(wanted, id)
  if (anyNA(pos)) {
    cli::cli_abort(
      "There {?is/are} no cell{?s} {.val {wanted[is.na(pos)]}}.",
      call = call
    )
  }
  pos
}

# classes ----
## class_aesthetics_list ----
#' class_aesthetics_list
#'
#' list of aesthetics
#' @param geom Which geom function converts the shape
#' @param style vector of style names
#' @param mappable_bare aesthetics used without identity function
#' @param mappable_identity aesthetics used with identity function
#' @param not_mappable properties that cannot be mapped and thus are created with separate geom objects for each unique combination of values
#' @param required_aes required aesthetics
#' @param omit_names properties that are ignored
#' @param inherit.aes Defaults to `FALSE` so that ggdiagram objects do not interfere with other layers in the ggplot
#' @keywords internal
#' @returns a class_aesthetics_list object
class_aesthetics_list <- S7::new_class(
  name = "class_aesthetics_list",
  package = "ggdiagram",
  properties = list(
    geom = S7::class_function,
    style = S7::class_character,
    mappable_bare = S7::class_character,
    mappable_identity = S7::class_character,
    not_mappable = S7::class_character,
    required_aes = S7::class_character,
    omit_names = S7::class_character,
    inherit.aes = S7::class_logical
  )
)

## class_gg ----
class_gg <- S7::new_S3_class("gg")

## class_unit ----
class_unit <- S7::new_S3_class(
  "unit",
  constructor = function(.data = numeric(), units = "mm") {
    if (inherits(.data, "unit")) {
      return(.data)
    } else {
      grid::unit(.data, units)
    }
  },
  validator = function(self) {
    if (!is.numeric(self)) {
      "Underlying data for units must be numeric."
    }
  }
)

## class_margin ----
#' Create a structure for label margins and label padding
#' @keywords internal
#' @param x A vector of numeric data, grid
#' @return class_margin
class_margin <- S7::new_class(
  name = "class_margin",
  package = "ggdiagram",
  parent = S7::class_list,
  constructor = function(x = numeric(0), units = "pt") {
    if (S7::S7_inherits(x, class_margin)) {
      return(x)
    }
    # a plain list of margins (as labels hold them) is already what the
    # list case below would make of it, so it is returned as it is
    if (
      typeof(x) == "list" &&
        !is.object(x) &&
        length(x) > 0 &&
        all(names(attributes(x)) == "names") &&
        all(vapply(x, \(o) S7::S7_inherits(o, class_margin), logical(1)))
    ) {
      return(x)
    }
    if (length(x) > 0) {
      if (is.numeric(x) && !grid::is.unit(x)) {
        x <- grid::unit(x, units = units)
      }
      # a unit with sides in several units is also a list
      if (is.list(x) && !grid::is.unit(x)) {
        if (
          all(purrr::map_lgl(x, \(o) {
            inherits(o, "margin")
          }))
        ) {
          return(purrr::map(x, class_margin)) # nocov
        }
        if (
          all(purrr::map_lgl(x, \(o) {
            inherits(o, "unit")
          }))
        ) {
          return(purrr::map(x, class_margin))
        }
        if (
          all(purrr::map_lgl(x, \(o) {
            S7::S7_inherits(o, class_margin)
          }))
        ) {
          return(purrr::map(x, class_margin))
        }
      }

      if (grid::is.unit(x)) {
        sides <- switch(
          as.character(length(x)),
          "1" = c(1, 1, 1, 1),
          "2" = c(1, 2, 1, 2),
          "4" = 1:4
        )
        if (is.null(sides)) {
          cli::cli_abort(c(
            "Margins must have 1, 2, or 4 elements, not {length(x)}.",
            i = "Use 1 for all sides, 2 for vertical and horizontal, or 4 for top, right, bottom, and left."
          ))
        }
        x <- x[sides]
        type <- unique(grid::unitType(x))
        # ggplot2::margin() takes numbers in one unit, so sides in several
        # units (e.g., mm and pt) stay a plain unit
        if (length(type) == 1 && !type %in% c("sum", "min", "max")) {
          x <- as.numeric(x)
          x <- ggplot2::margin(x[1], x[2], x[3], x[4], unit = type)
        }
      } else {
        cli::cli_abort(
          "Margins must be a {.cls margin}, {.cls unit}, or {.cls numeric} object, not {.obj_type_friendly {x}}."
        )
      }
    }
    S7::new_object(list(x))
  }
)

#' The first side of a margin, in points
#'
#' Text along a curve has one padding for all sides, given as a number.
#' Units that depend on the font (e.g., lines) are read at grid's defaults,
#' 12 points and a line height of 1.2.
#' @keywords internal
#' @noRd
margin_points <- function(x) {
  x <- x[1]
  per <- c(
    points = 1, bigpts = 72.27 / 72, mm = 72.27 / 25.4, cm = 72.27 / 2.54,
    inches = 72.27, picas = 12, lines = 14.4, char = 12
  )[grid::unitType(x)]
  if (is.na(per)) {
    per <- 1
  }
  as.numeric(x) * unname(per)
}

## class_arrowhead ----
class_arrowhead <- S7::new_class(
  "class_arrowhead",
  package = "ggdiagram",
  S7::class_list,
  constructor = function(x) {
    if (S7::S7_inherits(x, class_arrowhead)) {
      return(x)
    }
    if (is.list(x)) {
      return(purrr::map(x, class_arrowhead))
    }
    if (
      !(is.numeric(x) &&
        is.matrix(x) &&
        ncol(x) == 2)
    ) {
      cli::cli_abort("Arrowheads must be a 2-column numeric matrix.")
    }

    S7::new_object(list(x))
  }
)


#' The default arrowhead: a deltoid whose notch, where the shaft meets it,
#' is at the origin. ggarrow cuts the shaft at the origin and points the head
#' along the shaft there, so a head whose back reaches past the origin (as
#' the plain deltoid's does, to x = -0.5) lies straight over a shaft that may
#' still be curving, and meets a curved shaft at an angle. Scaled by 0.7 and
#' moved forward by 0.3, the notch is at the origin; the `length` attribute
#' (1 / 0.7) restores its size, so that it looks as before on straight lines.
#' The shaft is cut 1 / 0.7 times as far back, so arrows on very short paths
#' are dropped sooner.
#' @keywords internal
#' @noRd
default_arrowhead <- function() {
  m <- arrowheadr::arrow_head_deltoid(d = 2.3, n = 100) |>
    arrowheadr::rescaler(0.72) |>
    arrowheadr::nudger(c(0.28, 0))
  attr(m, "length") <- 1 / 0.72
  m
}

# the package's own arrowhead; the option may set another (diagram_option())
the$arrow_head <- class_arrowhead(default_arrowhead())


#' Return default arrowhead
#'
#' The arrowhead function returns the default arrowhead. The set_default_arrowhead function will change the default arrowhead in the current R session, by setting the option `ggdiagram.arrowhead` (see [ggdiagram_options]). For details about making arrowheads, see the [ggarrow](https://teunbrand.github.io/ggarrow/articles/customisation.html) and [arrowheadr](https://wjschne.github.io/arrowheadr/) packages.
#' @param m A matrix used to make a ggarrow arrowhead
#' @export
#' @returns 2-column matrix
#' @examples
#' arrowhead()
#' # Set new default
#' set_default_arrowhead(ggarrow::arrow_head_wings(offset = 25))
#' arrowhead()
#' # restore default
#' set_default_arrowhead()
#' arrowhead()
arrowhead <- function() {
  diagram_option("arrowhead")
}

#' @rdname arrowhead
#' @export
#' @returns previous default arrowhead
set_default_arrowhead <- function(m = NULL) {
  old <- diagram_option("arrowhead")
  options(ggdiagram.arrowhead = if (!is.null(m)) class_arrowhead(m))
  invisible(old)
}

#' Return or set the default size of arrowheads
#'
#' `arrowhead_length()` returns the size that arrows are drawn with when
#' `arrowhead_length` is not given (as an argument or in a style), and
#' `set_default_arrowhead_length()` changes it for the current R session, by
#' setting the option `ggdiagram.arrowhead_length` (see [ggdiagram_options]).
#' It is 7 unless changed. Objects keep the size they were made with, so
#' set it before making them. Smaller arrowheads fit tight curves, such as
#' the loops of small variances, better.
#'
#' Arrows too short for their arrowheads are drawn with smaller arrowheads
#' and fins, so that they are not left out. So are arrows with corners (e.g.,
#' `connect(route = "vhv")`) whose last leg is shorter than the arrowhead,
#' so that the head stays on that leg. Only those arrows change, and
#' how much depends on the size of the figure. Arrows that still do not fit
#' (e.g., because `resect` leaves no room) are left out with a warning. To
#' leave short arrows out instead of shrinking their heads, set
#' `options(ggdiagram.shrink_arrowheads = FALSE)`.
#' @param length the size of arrowheads: a number, relative to the width of
#'   the line, or a [grid::unit()] for an absolute size. `NULL` restores 7.
#' @returns `arrowhead_length()` returns the default size;
#'   `set_default_arrowhead_length()` returns the previous default,
#'   invisibly, so that it can be restored
#' @seealso [set_default_arrowhead()] to change the arrowhead's shape
#' @export
#' @examples
#' arrowhead_length()
#' old <- set_default_arrowhead_length(5)
#' ggdiagram() + connect(ob_circle(), ob_circle(ob_point(3, 0)))
#' # restore the previous default
#' set_default_arrowhead_length(old)
arrowhead_length <- function() {
  diagram_option("arrowhead_length")
}

#' @rdname arrowhead_length
#' @export
set_default_arrowhead_length <- function(length = NULL) {
  if (!is.null(length) && !diagram_options$arrowhead_length$check(length)) {
    cli::cli_abort(
      "{.arg length} must be one positive number or a {.cls unit}, not {.obj_type_friendly {length}}."
    )
  }
  old <- diagram_option("arrowhead_length")
  options(ggdiagram.arrowhead_length = length)
  invisible(old)
}

## has_style ----
has_style <- S7::new_class(
  name = "has_style",
  package = "ggdiagram",
  properties = list(id = class_character),
  abstract = TRUE
)
S7::S4_register(has_style)
S7::method(print, has_style) <- function(x, ...) {
  str_h3(paste0("<", S7::S7_class(x)@name, ">"))
  print(x@tibble)
  invisible(x)
}
### has_style names ----
#' Get names
#'
#' get names from id
#' @param x object
#' @returns a vector of names
#' @keywords internal
#' @export
`names.ggdiagram::has_style` <- function(x) {
  if (length(x@id) == 0) NULL else x@id
}

#' Set names
#'
#' Set names to id
#' @param x object
#' @param value vector
#' @returns x
#' @keywords internal
#' @export
`names<-.ggdiagram::has_style` <- function(x, value) {
  if (length(x) == length(value)) {
    x@id <- value
    x
  } else {
    cli::cli_abort(
      "Can't assign a vector of names with length {length(value)} to a shape with length {length(x)}"
    )
  }
}


## ob_shape_list ----

#' ob_shape_list
#'
#' makes a heterogeneous list of different ggdiagram objects
#' @param .data a list of objects
#' @export
#' @returns An object of [`ob_shape_list`] class. List of objects that can be converted to geoms
#' @examples
#' s <- ob_shape_list(list(ob_circle(), ob_rectangle(x = 3), ob_point(1.5, 2)))
#' ggdiagram() + s
ob_shape_list <- S7::new_class(
  "ob_shape_list",
  package = "ggdiagram",
  S7::class_list,
  validator = function(self) {
    ok <- purrr::map_lgl(self, \(o) S7::S7_inherits(o, has_style) || is_group(o))
    if (!all(ok)) {
      "All objects must be ggdiagram objects that can be converted to geoms."
    }
  }
)

## assign data ----

#' @keywords internal
#' @noRd
assign_data <- function(x, i, value) {
  dx <- x@tibble
  dx_unit <- purrr::map_lgl(dx, grid::is.unit)
  dx_unit <- names(dx_unit[dx_unit])

  dx <- dplyr::select(dx, !dplyr::all_of(dx_unit))

  dv <- value@tibble
  dv_unit <- purrr::map_lgl(dv, grid::is.unit)
  dv_unit <- names(dv_unit[dv_unit])
  dv <- dplyr::select(dv, !dplyr::all_of(dv_unit))

  # Filtering late necessary because unit variable cannot be
  # zero-length
  d_combined <- dplyr::bind_rows(
    dx,
    dv
  ) |>
    dplyr::filter(FALSE)

  dx <- d_combined |>
    dplyr::add_row(dx)

  dv <- d_combined |>
    dplyr::add_row(dv)
  dv <- assign_none_colors(x@tibble, i, dv, colnames(value@tibble))

  dx[i, ] <- dv
  dx
}

# shape ----
shape <- S7::new_class(
  name = "shape",
  package = "ggdiagram",
  parent = has_style,
  abstract = TRUE
)

# Objects with no shapes ----
#
# Choosing none of an object's shapes (e.g., `x[x@width > 99]`) gives an
# object of the same class with no shapes. Many constructors cannot make one,
# so it is made from the object (empty_shape()). bind() leaves such objects
# out, and as.geom() makes no layers for them.

#' Does `[` with this index choose none of the shapes?
#' @param x a shape
#' @param i an index, after character_index()
#' @keywords internal
#' @noRd
selects_none <- function(x, i) {
  if (length(i) == 0) {
    return(TRUE)
  }
  if (is.logical(i)) {
    return(!anyNA(i) && !any(i))
  }
  is.numeric(i) && !anyNA(i) && all(i <= 0) && length(seq_len(x@length)[i]) == 0
}

#' Is this a shape object that holds no shapes?
#' @keywords internal
#' @noRd
is_empty_shape <- function(x) {
  S7::S7_inherits(x, shape) && x@length == 0
}

#' The same object with no shapes
#'
#' The properties it stores for each shape are cut to length 0 without
#' validation. Those with one value for the whole object are kept, and styles
#' are not set, as in a new object.
#' @param x a shape
#' @keywords internal
#' @noRd
empty_shape <- function(x) {
  props <- S7::S7_class(x)@properties
  unset <- ob_style()
  whole <- c("label_sloped", "plot_point", "bend_on_page")
  for (nm in setdiff(intersect(names(attributes(x)), names(props)), whole)) {
    v <- attr(x, nm, exact = TRUE)
    if (is.function(v) || (nm == "type" && S7::S7_inherits(x, ob_arc))) {
      next
    }
    attr(x, nm) <- if (nm == "label") {
      character(0)
    } else if (nm == "vertex_radius") {
      # a unit cannot have length 0
      numeric(0)
    } else if (S7::S7_inherits(v, ob_point)) {
      ob_point(numeric(0), numeric(0))
    } else if (S7::S7_inherits(v, ob_angle)) {
      v[0]
    } else if (nm %in% style_all_prop_names) {
      attr(unset, nm, exact = TRUE)
    } else {
      v[0]
    }
  }
  x
}

#' The class that a shape is rebuilt with
#'
#' That of the shape, or, for a class that someone derived from one of
#' ggdiagram's, the nearest that is ggdiagram's, because the constructor of a
#' derived class need not take the columns of `@tibble`.
#' @param x a shape
#' @keywords internal
#' @noRd
rebuild_class <- function(x) {
  ns <- topenv(environment())
  # a class made in the package's namespace, as in its tests, has its name too
  is_own <- \(cls) {
    identical(cls@package, "ggdiagram") && exists(cls@name, envir = ns, inherits = FALSE)
  }
  cls <- S7::S7_class(x)
  while (!is_own(cls) && inherits(cls@parent, "S7_class")) {
    cls <- cls@parent
  }
  cls
}

#' The label of the chosen shapes
#'
#' A shape can have fewer labels than shapes (e.g., after `@label` is set to
#' one `ob_label`), so a position past the last label is a shape without one.
#' @param x a shape
#' @param i an index, after character_index()
#' @keywords internal
#' @noRd
slice_label <- function(x, i) {
  l <- x@label
  na2zero(if (S7::S7_inherits(l, ob_label)) label_rows(l, i, past_end = TRUE) else l[i])
}

S7::method(`[`, shape) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  z <- data2shape(slice_styles(x@tibble, i), rebuild_class(x))
  z@label <- slice_label(x, i)
  z
}

# Leaves out the shapes that repeat an earlier one. Rows of `@tibble` are
# compared whole, by hash, so that list columns holding S7 objects (a polygon's
# points, a label's center) are compared by value. Labels are compared too,
# because most tables do not hold them.
S7::method(unique, shape) <- function(x, incomparables = FALSE, ...) {
  n <- x@length
  if (n <= 1) {
    return(x)
  }
  hash_rows <- \(d) vapply(seq_len(nrow(d)), \(i) rlang::hash(d[i, ]), character(1))
  # `group` only counts the rows
  key <- hash_rows(x@tibble[setdiff(colnames(x@tibble), "group")])
  if (S7::prop_exists(x, "label") && S7::S7_inherits(x@label, ob_label) && x@label@length > 0) {
    # one label is shared by every shape
    key <- paste(key, rep_len(hash_rows(x@label@tibble), n))
    if (S7::prop_exists(x, "label_sloped") && length(x@label_sloped) > 0) {
      key <- paste(key, rep_len(x@label_sloped, n))
    }
  }
  x[which(!duplicated(key))]
}

# length shape
S7::method(length, shape) <- function(x) {
  x@length
}


S7::method(unique, ob_shape_list) <- function(x, incomparables = FALSE, ...) {
  purrr::map(x, unique) |>
    ob_shape_list()
}

# Subsets an ob_shape_list by position (of its objects) or by id (of the
# shapes inside them, which may hold several shapes each). The result is
# simplified as path diagrams build their parts: one object of a class if
# every piece has that class, otherwise an ob_shape_list (CLASS-5).
S7::method(`[`, ob_shape_list) <- function(x, i) {
  objects <- S7::S7_data(x)
  if (is.character(i) || is.factor(i)) {
    n <- vapply(
      objects,
      \(o) if (S7::prop_exists(o, "length")) as.integer(o@length) else 1L,
      integer(1)
    )
    k <- rep(seq_along(objects), n)
    j <- unlist(lapply(n, seq_len), use.names = FALSE)
    ids <- unlist(lapply(seq_along(objects), \(m) {
      id <- objects[[m]]@id
      if (length(id) == n[m]) id else rep(NA_character_, n[m])
    }), use.names = FALSE)
    rows <- character_index(i, ids)
    pieces <- lapply(rows, \(r) {
      o <- objects[[k[r]]]
      # `[` on a group picks out its members
      if (is_group(o)) o else o[j[r]]
    })
  } else {
    if (is.numeric(i) && any(abs(i) > length(objects) | is.na(i))) {
      cli::cli_abort(
        "Can't subset an {.cls ob_shape_list} of {length(objects)} object{?s} at {.val {i}}."
      )
    }
    pieces <- objects[i]
  }
  shape_list_simplify(pieces)
}

# Replaces shapes of an ob_shape_list by id or objects by position. A shape
# that takes the place of one of another class splits the object it was in.
#' @export
`[<-.ggdiagram::ob_shape_list` <- function(x, i, value) {
  objects <- S7::S7_data(x)
  values <- if (S7::S7_inherits(value, ob_shape_list)) {
    S7::S7_data(value)
  } else if (is_group(value)) {
    list(value)
  } else if (is.list(value)) {
    value
  } else {
    unbind(value)
  }
  if (!is.character(i) && !is.factor(i)) {
    objects[i] <- values
    return(ob_shape_list(objects))
  }
  i <- as.character(i)
  values <- rep_len(values, length(i))
  for (k in seq_along(i)) {
    at <- Position(\(o) i[k] %in% o@id, objects)
    if (is.na(at)) {
      cli::cli_abort("There are no objects with an {.arg id} equal to {.val {i[k]}}.")
    }
    pieces <- if (is_group(objects[[at]])) objects[at] else unbind(objects[[at]])
    pieces[[match(i[k], objects[[at]]@id)]] <- values[[k]]
    same <- length(unique(vapply(pieces, \(o) S7::S7_class(o)@name, character(1)))) == 1 &&
      same_vertex_radius(pieces)
    objects <- append(objects[-at], if (same) list(bind(pieces)) else pieces, at - 1)
  }
  ob_shape_list(objects)
}

#' One object if every object in a list has the same class (bound
#' together), otherwise an ob_shape_list, in the same order
#' @keywords internal
#' @noRd
shape_list_simplify <- function(x) {
  if (length(x) == 0) {
    return(ob_shape_list(list()))
  }
  if (length(x) == 1) {
    return(x[[1]])
  }
  classes <- vapply(x, \(o) S7::S7_class(o)@name, character(1))
  if (length(unique(classes)) == 1 && same_vertex_radius(x)) {
    bind(x)
  } else {
    ob_shape_list(x)
  }
}


xy <- S7::new_class(
  name = "xy",
  package = "ggdiagram",
  parent = shape,
  abstract = TRUE
)




#' ggdiagram function
#'
#' Starts a diagram, and sets the font, line width, and point size of
#' whatever is added to it without its own.
#'
#' @details
#' The defaults apply to this plot only: other diagrams and other ggplots
#' keep theirs. A plot started with [ggplot2::ggplot()] has the defaults of
#' the R session, which [ggplot2::update_geom_defaults()] changes.
#'
#' The plot has equal scales (as with [ggplot2::coord_equal()]), and its
#' limits leave room for the text of labels ([ob_label()], and the labels of
#' shapes and connectors), whose size in data units is known only when the
#' plot is drawn. The labels' boxes are measured on the device the plot is
#' drawn on, so text near an edge fits the figure at its size. The room is
#' figured for a panel that fills the figure, so a title or legend can still
#' crowd it. Limits set with `coord_equal(xlim = , ylim = )` are kept, and
#' another coordinate system added to the plot replaces this one.
#'
#' @param font_family font family. Like the font size, line width, point size,
#'   and background color, its default can be changed with an option (see
#'   [ggdiagram_options]). It is `"sans"` unless changed.
#' @param font_size font size in points (11 unless changed)
#' @param point_size point size (1.5 unless changed)
#' @param linewidth line width (0.5 unless changed)
#' @param rect_linewidth line width of rectangles
#' @param theme_function A complete [ggplot2 theme][ggplot2::theme_minimal] function (e.g., [ggplot2::theme_minimal]). Defaults to [ggplot2::theme_void]
#' @param paper background color, as in ggplot2's themes. `NULL` leaves the background of the theme, which is empty in [ggplot2::theme_void]. The labels of lines take the color of what is behind them. As in any ggplot with equal scales, the background covers the diagram, not the strips left beside it in a figure of another shape. [ggplot2::ggsave()] fills those too; with knitr, set the chunk option `dev.args = list(bg = "ivory")`, or choose a figure size that fits.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Arguments sent to [ggplot2::theme]
#' @returns ggplot function
#' @export
#'
#' @examples
#' ggdiagram(font_size = 20, font_family = "serif", linewidth = 3) +
#'    ob_circle(label = "Circle") +
#'    ob_rectangle(label = "Rectangle", x = 3, width = 3)
ggdiagram <- function(
  font_family = diagram_option("font_family"),
  font_size = diagram_option("font_size"),
  linewidth = diagram_option("linewidth"),
  point_size = diagram_option("point_size"),
  rect_linewidth = linewidth,
  theme_function = ggplot2::theme_void,
  paper = diagram_option("paper"),
  ...
) {
  if (!is.null(paper) && !is_one_color(paper)) {
    cli::cli_abort(
      "{.arg paper} must be {.code NULL} or one color, not {.obj_type_friendly {paper}}."
    )
  }
  # a theme that does not know `ink` and `paper` (one from before ggplot2 4.0,
  # or a wrapper) is given what they would make
  colors <- list(ink = given_ink(), paper = paper)
  colors <- colors[lengths(colors) > 0]
  takes <- names(colors) %in% names(formals(theme_function))
  p <- ggplot2::ggplot() +
    rlang::exec(
      theme_function,
      base_family = font_family,
      base_size = font_size,
      base_line_size = linewidth,
      base_rect_size = rect_linewidth,
      !!!colors[takes]
    ) +
    do.call(theme_colors, colors[!takes]) +
    coord_diagram(clip = "off") +
    ggplot2::theme(...)

  attr(p, "geom_defaults") <- list(
    text = c(
      list(family = font_family, size = font_size / ggplot2::.pt),
      if (!is.null(colors$ink)) list(colour = colors$ink)
    ),
    line = list(linewidth = linewidth),
    point = list(size = point_size)
  )
  class(p) <- c("ggdiagram_plot", class(p))
  p
}

#' What `ink` and `paper` make in a theme that does not take them
#' @keywords internal
#' @noRd
theme_colors <- function(ink = NULL, paper = NULL) {
  if (is.null(ink) && is.null(paper)) {
    return(NULL)
  }
  parts <- list(geom = rlang::inject(ggplot2::element_geom(!!!c(ink = ink, paper = paper))))
  if (!is.null(ink)) {
    parts$text <- ggplot2::element_text(colour = ink)
  }
  if (!is.null(paper)) {
    parts$plot.background <- ggplot2::element_rect(fill = paper, colour = NA)
  }
  rlang::inject(ggplot2::theme(!!!parts))
}

# Geom defaults of one plot ----

# The defaults given to ggdiagram() are kept with its plot. Geoms look their
# defaults up in the geoms themselves, so the plot's are put there while
# something is added to it, while it is built, and while it is drawn, and
# what was there before is put back.

#' The geoms that ggdiagram()'s arguments set defaults for (ggdiagram's own
#' geoms inherit from them)
#' @keywords internal
#' @noRd
geoms_with_defaults <- function() {
  list(
    text = list(ggtext::GeomRichText, geomtextpath::GeomLabelpath),
    line = list(
      ggplot2::GeomLine,
      ggplot2::GeomPolygon,
      ggarrow::GeomArrowSegment,
      ggarrow::GeomArrow,
      ggforce::GeomCircle,
      ggforce::GeomShape
    ),
    point = list(ggplot2::GeomPoint)
  )
}

#' Evaluate code with the geom defaults of a plot made with ggdiagram()
#'
#' @param x a plot, a built plot, or anything else (which has no defaults, so
#'   those of the session apply)
#' @param code evaluated once the defaults are in place
#' @keywords internal
#' @noRd
with_geom_defaults <- function(x, code) {
  defaults <- attr(x, "geom_defaults", exact = TRUE)
  if (is.null(defaults)) {
    return(code)
  }
  geoms <- geoms_with_defaults()
  before <- lapply(geoms, lapply, \(g) g$default_aes)
  on.exit(
    for (kind in names(geoms)) {
      for (i in seq_along(geoms[[kind]])) {
        geom <- geoms[[kind]][[i]]
        geom$default_aes <- before[[kind]][[i]]
      }
    }
  )
  for (kind in names(geoms)) {
    for (geom in geoms[[kind]]) {
      new <- geom$default_aes
      new[names(defaults[[kind]])] <- defaults[[kind]]
      geom$default_aes <- new
    }
  }
  code
}

#' Add an object to a plot, with the plot's geom defaults
#' @keywords internal
#' @noRd
add_as_geom <- function(plot, object) {
  with_geom_defaults(plot, plot + as.geom(object))
}

#' @noRd
#' @exportS3Method ggplot2::ggplot_build
ggplot_build.ggdiagram_plot <- function(plot, ...) {
  built <- with_geom_defaults(plot, NextMethod())
  attr(built, "geom_defaults") <- attr(plot, "geom_defaults", exact = TRUE)
  class(built) <- c("ggdiagram_built", class(built))
  built
}

#' @noRd
#' @exportS3Method ggplot2::ggplot_gtable
ggplot_gtable.ggdiagram_built <- function(data) {
  with_geom_defaults(data, NextMethod())
}

