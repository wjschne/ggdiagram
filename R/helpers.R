# Named positions ----
.namedpositions <- c(
  east = 0,
  right = 0,
  `east-northeast` = 22.5,
  northeast = 45,
  `top right` = 45,
  `above right` = 45,
  `north-northeast` = 67.5,
  north = 90,
  top = 90,
  above = 90,
  `north-northwest` = 112.5,
  northwest = 135,
  `top left` = 135,
  `above left` = 135,
  `west-northwest` = 157.5,
  west = 180,
  left = 180,
  `west-southwest` = 202.5,
  southwest = 225,
  `bottom left` = 225,
  `below left` = 225,
  `south-southwest` = 247.5,
  south = 270,
  bottom = 270,
  below = 270,
  `south-southeast` = 292.5,
  southeast = 315,
  `bottom right` = 315,
  `below right` = 315,
  `east-southeast` = 337.5
)

#' @keywords internal
#' @noRd
cardinalpoint <- function(x, call = rlang::caller_env()) {
  if (!all(x %in% names(.namedpositions))) {
    unknown <- unique(x[!(x %in% names(.namedpositions))])
    position_names <- cli::cli_vec(
      names(.namedpositions),
      list("vec-trunc" = Inf)
    )
    cli::cli_abort(
      c(
        "{.val {unknown}} {?is/are} not {?a/} named position{?s}.",
        i = "A position must be an angle, a number (degrees), or one of these names: {.val {position_names}}."
      ),
      call = call
    )
  }
  unname(.namedpositions[x])
}

# Arguments, styles, and defaults ----

#' Put the defaults of unsupplied style arguments beneath `style`
#'
#' Arguments win over `style` (ARG-2a), but a default is not an argument:
#' `ob_arc(n = 360)` should not override `ob_style(n = 5)` unless the caller
#' wrote `n`. Called first in a constructor or method, this finds the
#' caller's formal arguments that are style properties, were not supplied
#' (`missing()`), and have a non-empty default (including defaults set with
#' `redefault()`). It returns those defaults as an `ob_style` with `style`
#' added on top, and sets the arguments to empty in the caller, so that the
#' caller's own combination (`... + style + ob_style(<arguments>) + ...`)
#' lets only supplied arguments override the style.
#' @param style the caller's `style` argument (an `ob_style` or
#'   `S7::class_missing`)
#' @param props the style properties of the caller's class (e.g.,
#'   `arc_styles`), so that geometry arguments that share a name with a style
#'   property (e.g., `angle` and `n` in `ob_ngon`) are left alone
#' @param env,fn the caller's frame and function (`fn` found from the
#'   frame stack, which is much faster than `rlang::caller_fn()`)
#' @returns an `ob_style`
#' @keywords internal
#' @noRd
style_with_defaults <- function(
  style,
  props = style_prop_names,
  env = rlang::caller_env(),
  fn = NULL
) {
  if (is.null(fn)) {
    fn <- sys.function(sys.parent())
  }
  arg_names <- intersect(
    names(formals(fn)),
    intersect(props, style_prop_names)
  )
  defaults <- list()
  for (nm in arg_names) {
    if (eval(call("missing", as.name(nm)), env)) {
      value <- get(nm, envir = env)
      # a shade, pattern, shadow, or mark is built on an empty list, so it has
      # length 0
      if (length(value) > 0 || S7::S7_inherits(value, class_shade) ||
        S7::S7_inherits(value, class_pattern) ||
        S7::S7_inherits(value, class_shadow) ||
        S7::S7_inherits(value, class_mark)) {
        defaults[[nm]] <- value
        # empty of the type the style property takes, not the default's
        # type: a ggplot2 margin given as a default (e.g., with
        # `redefault(ob_label, label.padding = margin(2))`) is a unit, but
        # `label.padding` is a list
        empty <- if (identical(ob_style@properties[[nm]]$class, S7::class_list)) {
          list()
        } else {
          empty_like(value)
        }
        assign(nm, empty, envir = env)
      }
    }
  }
  s <- if (length(defaults) == 0) empty_style() else rlang::inject(ob_style(!!!defaults))
  if (S7::S7_inherits(style, ob_style)) {
    s <- s + style
  }
  s
}

#' An `ob_style()` with no properties set, made once and kept
#' (style_with_defaults() returns it when there are no defaults and no
#' style, so that constructors can tell that nothing was set)
#' @keywords internal
#' @noRd
empty_style <- function() {
  s <- .ggd_cache$empty_style
  if (is.null(s)) {
    s <- ob_style()
    .ggd_cache$empty_style <- s
  }
  s
}

#' A zero-length value of the same basic type
#' @keywords internal
#' @noRd
empty_like <- function(x) {
  if (is.list(x)) {
    list()
  } else if (is.character(x)) {
    character(0)
  } else if (is.logical(x)) {
    logical(0)
  } else {
    numeric(0)
  }
}

# Comparing values and classes ----

#' Are two numeric vectors equal within a relative tolerance?
#'
#' Equal infinities are equal; a finite and an infinite value are not. `NaN`
#' gives `NA`.
#' @keywords internal
#' @noRd
near_equal <- function(x, y, tolerance = sqrt(.Machine$double.eps)) {
  (x == y) |
    (is.finite(x) &
      is.finite(y) &
      abs(x - y) <= tolerance * pmax(1, abs(y)))
}

#' @keywords internal
#' @noRd
allsameclass <- function(l, classname) {
  classname[classname == "ob_polar"] <- "ob_point"
  classname <- paste0("ggdiagram::", classname)
  allsame <- all(sapply(lapply(l, class), function(x) {
    classname %in% x
  }))
  if (!allsame) {
    paste0("All items must be ", classname, ".")
  }
}

# Aesthetics and geom defaults ----

#' @keywords internal
#' @noRd
aes_injection <- function(bare_mapping, identity_mapping, omit_mapping = NULL) {
  identity_mapping <- setdiff(identity_mapping, c(bare_mapping, omit_mapping))
  bare_mapping <- setdiff(bare_mapping, omit_mapping)
  i_styles <- purrr::map(rlang::syms(identity_mapping), \(i) call("I", i))
  names(i_styles) <- identity_mapping
  b_styles <- rlang::syms(bare_mapping)
  names(b_styles) <- bare_mapping

  # Evaluate aes() in the base environment so the quosures do not capture
  # this function's frame. The aesthetics refer only to data columns, and a
  # captured frame (through its promises) can drag along caller frames,
  # making cached ggplot objects very large.
  rlang::inject(ggplot2::aes(!!!b_styles, !!!i_styles), env = baseenv())
}


#' The fill a geom gives a shape whose fill is not set: its default when
#' that is a color, else none (`NA`), so that a row left unset beside rows
#' with a fill is unfilled, as a shape with no fill set is (ARG-2b). Defaults
#' that ggplot2 takes from the theme (e.g., `from_theme(fill %||% NA)`) are
#' none.
#' @param geom a ggproto geom
#' @keywords internal
#' @noRd
geom_default_fill <- function(geom) {
  f <- geom$default_aes$fill
  if (is.character(f) && length(f) == 1 && !is.na(f)) f else NA_character_
}

#' The label tibble of an arc, Bezier curve, or path, with the label's
#' defaults in rows left unset beside set ones (ARG-2b), so that a color set
#' on some labels does not leave the others with none. `text.color` and
#' `label.color` are not filled: unset, the text takes the label's `color`
#' and there is no box outline.
#' @keywords internal
#' @noRd
label_tibble_on_curve <- function(label) {
  d <- get_tibble_defaults(label)
  raw <- label@tibble
  for (n in intersect(c("text.color", "label.color"), colnames(raw))) {
    d[[n]] <- raw[[n]]
  }
  # text along a curve has no box to share a size
  d[setdiff(colnames(d), c("same_width", "same_height", "size_group", "sloped"))]
}

#' Default styles of the geoms that draw shapes
#'
#' Used by `get_tibble_defaults()` methods to fill in values that are missing
#' for some shapes in a bound object (e.g., the color of the second of two
#' bound polygons when only the first has a color).
#' `default_style_geom_shape()` is for shapes drawn with
#' `ggforce::geom_shape()` (rectangles, polygons, regular polygons, Reuleaux
#' polygons, and intercepts); `default_style_geom_arrow()` is for shapes drawn
#' with `ggarrow::geom_arrow()` (paths and Bezier curves).
#' @keywords internal
#' @noRd
default_style_geom_shape <- function() {
  ob_style(
    alpha = replace_na(as.double(ggforce::GeomShape$default_aes$alpha), 1),
    color = replace_na(ggforce::GeomShape$default_aes$colour, "black"),
    fill = geom_default_fill(ggforce::GeomShape),
    lineend = "butt",
    linewidth = replace_na(ggforce::GeomShape$default_aes$linewidth, 0.5),
    linetype = replace_na(ggforce::GeomShape$default_aes$linetype, 1)
  )
}

#' No fill, and a black outline, for shapes that are not given them, as
#' rectangles and circles have. The defaults of ggforce::geom_shape() are a
#' dark fill, on which labels cannot be read, and no outline.
#' @param d a tibble of drawing data
#' @param outline `"always"`, or `"unfilled"` for the kinds of shapes that have
#'   no outline when they have a fill, unless they are given a `color`
#' @keywords internal
#' @noRd
default_outline <- function(d, outline = c("always", "unfilled")) {
  outline <- rlang::arg_match(outline)
  if (!("fill" %in% colnames(d))) {
    d$fill <- rep(NA_character_, nrow(d))
  }
  if (!("color" %in% colnames(d))) {
    black <- default_style_geom_shape()@color
    if (outline == "always") {
      d$color <- rep(black, nrow(d))
    } else {
      # a shade fills the shape
      empty <- is.na(d$fill) & !("shade" %in% colnames(d))
      if (any(empty)) {
        d$color <- ifelse(empty, black, NA_character_)
      }
    }
  }
  d
}

#' @rdname default_style_geom_shape
#' @keywords internal
#' @noRd
default_style_geom_arrow <- function() {
  ob_style(
    alpha = replace_na(as.double(ggarrow::GeomArrow$default_aes$alpha), 1),
    arrow_head = ggarrow::arrow_head_minimal(90),
    arrow_fins = ggarrow::arrow_fins_minimal(90),
    color = replace_na(ggarrow::GeomArrow$default_aes$colour, "black"),
    stroke_color = replace_na(ggarrow::GeomArrow$default_aes$colour, "black"),
    stroke_width = replace_na(
      ggarrow::GeomArrow$default_aes$stroke_width,
      0.25
    ),
    lineend = "butt",
    linejoin = "round",
    linewidth = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 0.5),
    linewidth_head = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 1),
    linewidth_fins = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 1),
    linetype = replace_na(ggarrow::GeomArrow$default_aes$linetype, 1)
  )
}

#' @keywords internal
#' @noRd
get_tibble_defaults_helper <- function(
  x,
  default_style,
  required_aes = c("x", "y")
) {
  d <- get_tibble(x) |>
    dplyr::select(-dplyr::any_of("id"))

  if ("x0" %in% required_aes && "x" %in% colnames(d)) {
    d <- dplyr::rename(d, dplyr::all_of(c(x0 = "x")))
  }

  if ("y0" %in% required_aes && "y" %in% colnames(d)) {
    d <- dplyr::rename(d, dplyr::all_of(c(y0 = "y")))
  }

  for (n in setdiff(colnames(d), required_aes)) {
    if (S7::prop_exists(default_style, n)) {
      d_prop <- S7::prop(default_style, n)
      if (!(is.null(d_prop) || identical(d_prop, list()))) {
        d_prop <- ifelse(is.vector(d_prop), d_prop, c(d_prop))
        missings <- is.na(`[[`(d, n))
        if (!all(missings) && any(missings)) {
          # a numeric default in a character column (e.g., linetype 1 where
          # some objects have "dashed") is given by name
          if (is.character(d[[n]]) && is.numeric(d_prop)) {
            d_prop <- if (n == "linetype") {
              c("blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[d_prop + 1]
            } else {
              as.character(d_prop)
            }
          }
          d[missings, n] <- d_prop
        }
      }
    }
  }
  d
}


# Non-empty properties ----

#' @keywords internal
#' @noRd
get_non_empty_props <- function(x) {
  if (identical(class(x), style_class_attr)) {
    # ob_style properties are stored as attributes (none has a getter)
    p <- attributes(x)[style_all_prop_names]
  } else {
    p <- props(x)
  }
  Filter(
    function(s) {
      if (length(s) > 0) {
        if (S7::S7_inherits(s)) {
          length(S7::S7_data(s)) > 0
        } else {
          !rlang::is_function(s)
        }
      } else {
        FALSE
      }
    },
    p
  )
}

#' @keywords internal
#' @noRd
get_non_empty_list <- function(l) {
  Filter(\(x) length(x) > 0, l)
}

#' @keywords internal
#' @noRd
get_non_empty_tibble <- function(d) {
  d <- Filter(\(x) length(x) > 0, d)
  d <- Filter(\(x) !is.null(x), d)
  fast_tibble_list(d) %||% tibble::as_tibble(d)
}

#' The table of an object, from its properties
#'
#' The first column has a value for each shape. With none, the object has no
#' shapes, and the table no rows, even if a style is set (e.g.,
#' `x[x@radius > 99]@fill <- "red"`), whose one value would make a row.
#' @param d a list of columns
#' @keywords internal
#' @noRd
shape_tibble <- function(d) {
  if (length(d[[1]]) == 0) {
    return(tibble::tibble())
  }
  get_non_empty_tibble(d)
}

# Fast tibbles ----
#
# tibble::tibble() and dplyr::bind_cols() check and recycle their inputs
# with vctrs, which costs about 0.5 ms per call. For named columns that are
# plain vectors or lists (no attributes), the same tibble can be made by
# recycling with rep_len() and calling tibble::new_tibble(). Other inputs
# (or incompatible sizes) go through the original functions, so results
# and errors are unchanged.

# Returns a tibble from a named list of plain columns, or NULL
#' @keywords internal
#' @noRd
fast_tibble_list <- function(cols) {
  nms <- names(cols)
  if (
    length(cols) == 0L ||
      is.null(nms) ||
      any(nms == "") ||
      anyDuplicated(nms) > 0L
  ) {
    return(NULL)
  }
  for (v in cols) {
    if (!(is.atomic(v) || is.list(v)) || !is.null(attributes(v))) {
      return(NULL)
    }
  }
  sizes <- lengths(cols)
  if (!sizes_compatible(sizes)) {
    return(NULL)
  }
  n <- if (any(sizes != 1L)) sizes[sizes != 1L][1] else 1L
  for (i in which(sizes != n)) {
    cols[[i]] <- rep_len(cols[[i]], n)
  }
  tibble::new_tibble(cols, nrow = n)
}

# Same as tibble::tibble(...) when no argument refers to an earlier column
#' @keywords internal
#' @noRd
fast_tibble <- function(...) {
  fast_tibble_list(list(...)) %||% tibble::tibble(...)
}

# TRUE if d is a tibble whose columns are plain vectors or lists
#' @keywords internal
#' @noRd
is_plain_tibble <- function(d) {
  identical(class(d), c("tbl_df", "tbl", "data.frame")) &&
    all(vapply(
      d,
      \(v) (is.atomic(v) || is.list(v)) && is.null(attributes(v)),
      logical(1)
    ))
}

# Same as d[i, ] for a tibble d and a valid row index i
#' @keywords internal
#' @noRd
fast_slice <- function(d, i) {
  n <- nrow(d)
  if (is.logical(i) && length(i) == n && !anyNA(i)) {
    i <- which(i)
  }
  if (
    is.numeric(i) &&
      is.null(attributes(i)) &&
      !anyNA(i) &&
      all(i >= 1 & i <= n & i == trunc(i)) &&
      is_plain_tibble(d)
  ) {
    i <- as.integer(i)
    return(tibble::new_tibble(lapply(unclass(d), `[`, i), nrow = length(i)))
  }
  d[i, ]
}

# NA in styles ----
#
# In a style property, NA means "none" (e.g., no border) when every value is
# NA, and "not set" (drawn with the default) when other values are set:
# get_tibble_defaults_helper() fills NA with the geom's default only in a
# column that has other values. bind() and `[` keep the two apart.

#' Style properties that take "transparent" for none
#' @keywords internal
#' @noRd
style_color_names <- c("color", "fill", "label.color", "stroke_color", "text.color")

#' Fail for positions past the last of an object's shapes
#' @param i an index, after character_index()
#' @param n how many shapes the object has
#' @keywords internal
#' @noRd
check_positions <- function(i, n, call = rlang::caller_env()) {
  at <- if (is.logical(i)) which(i) else i
  past <- unique(at[!is.na(at) & trunc(at) > n])
  if (length(past) > 0) {
    cli::cli_abort(
      c(
        "There {cli::qty(length(past))}{?is/are} no object{?s} at position{?s} {.val {past}}.",
        i = "There {cli::qty(n)}{?is/are} {if (n > 0) 'only '}{n}."
      ),
      call = call
    )
  }
}

#' Rows of a tibble, as fast_slice(), with style columns that were set for
#' some rows but are NA (not set) in every chosen row dropped, so that the
#' shape rebuilt from them leaves those styles unset rather than none.
#' Colors that are "transparent" in every chosen row (as bind() gives none)
#' become NA again.
#' @param past_end are positions past the last row allowed (as `NA`)?
#' @keywords internal
#' @noRd
slice_styles <- function(d, i, past_end = FALSE, call = rlang::caller_env()) {
  if (!past_end) {
    check_positions(i, nrow(d), call = call)
  }
  out <- fast_slice(d, i)
  if (nrow(out) == 0) {
    return(out)
  }
  unset <- vapply(names(out), \(n) {
    n %in% style_all_prop_names && is.atomic(out[[n]]) &&
      all(is.na(out[[n]])) && !all(is.na(d[[n]]))
  }, logical(1))
  out <- out[!unset]
  for (n in intersect(style_color_names, names(out))) {
    v <- out[[n]]
    if (is.character(v) && all(!is.na(v) & v == "transparent")) {
      out[[n]] <- rep(NA_character_, length(v))
    }
  }
  out
}

#' Tibbles of objects to bind, with a head that cannot be seen where other
#' objects have a head and these do not
#'
#' `arrow_head_minimal(90)` is as wide as the line, at either end. (With
#' `arrow_fins_minimal(90)`, ggarrow does not draw the line at all.)
#' @keywords internal
#' @noRd
bind_no_heads <- function(dl) {
  none <- class_arrowhead(ggarrow::arrow_head_minimal(90))
  for (n in c("arrow_head", "arrow_fins")) {
    unset <- vapply(dl, \(d) is.null(d[[n]]), logical(1))
    if (any(unset) && !all(unset)) {
      dl[unset] <- lapply(dl[unset], \(d) {
        d[[n]] <- rep(list(none), nrow(d))
        d
      })
    }
  }
  dl
}

#' Tibbles of objects to bind, with colors set to none (NA in every row of
#' an object) given as "transparent" where other objects set or leave
#' unset the same color, in which NA would be filled with the default
#' @keywords internal
#' @noRd
bind_none_colors <- function(dl) {
  cols <- intersect(style_color_names, unique(unlist(lapply(dl, names))))
  for (n in cols) {
    none <- vapply(dl, \(d) {
      v <- d[[n]]
      nrow(d) > 0 && !is.null(v) && is.atomic(v) && all(is.na(v))
    }, logical(1))
    if (any(none) && !all(none)) {
      dl[none] <- lapply(dl[none], \(d) {
        d[[n]] <- rep("transparent", nrow(d))
        d
      })
    }
  }
  dl
}

#' Rows replacing rows `i` of an object (`[<-`), with colors set to none
#' (NA in every row of the replacement) given as "transparent" where the
#' object has other rows, in which NA would be filled with the default.
#' Colors are left NA where the object is none in every row (`dx` has the
#' color, NA everywhere).
#' @param dx the object's tibble
#' @param dv the replacement's rows, with the columns of the result
#' @param value_cols the columns the replacement set
#' @keywords internal
#' @noRd
assign_none_colors <- function(dx, i, dv, value_cols) {
  if (nrow(dx) <= length(unique(i))) {
    return(dv)
  }
  for (n in intersect(style_color_names, value_cols)) {
    v <- dv[[n]]
    if (is.null(v) || !is.atomic(v) || !all(is.na(v))) {
      next
    }
    old <- dx[[n]]
    if (!is.null(old) && is.atomic(old) && all(is.na(old))) {
      next
    }
    dv[[n]] <- rep("transparent", length(v))
  }
  dv
}

# Same as dplyr::bind_rows(dl) for a list of tibbles with the same columns
# of the same types
#' @keywords internal
#' @noRd
fast_bind_rows <- function(dl) {
  if (length(dl) == 0L || !all(vapply(dl, is_plain_tibble, logical(1)))) {
    return(dplyr::bind_rows(dl))
  }
  nms <- names(dl[[1]])
  types <- vapply(dl[[1]], typeof, character(1))
  same <- vapply(
    dl,
    \(d) {
      identical(names(d), nms) &&
        identical(vapply(d, typeof, character(1)), types)
    },
    logical(1)
  )
  if (!all(same) || length(nms) == 0L || anyDuplicated(nms) > 0L) {
    return(dplyr::bind_rows(dl))
  }
  cols <- lapply(nms, \(nm) do.call(c, lapply(dl, `[[`, nm)))
  names(cols) <- nms
  tibble::new_tibble(cols, nrow = sum(vapply(dl, nrow, integer(1))))
}

#' Bind tibbles whose columns may be grid units
#'
#' `dplyr::bind_rows()` cannot combine `grid::unit()` columns (e.g., a
#' `vertex_radius` of `grid::unit(2, "mm")`), so they are taken out, joined
#' with `grid::unit.c()`, and put back. A tibble without a unit column that
#' others have gets `NA` units there, so that shapes with and without the
#' value stay different, as they do for numbers.
#' @keywords internal
#' @noRd
bind_rows_units <- function(dl) {
  is_unit_col <- \(d) names(d)[vapply(d, inherits, logical(1), what = "unit")]
  unit_cols <- unique(unlist(lapply(dl, is_unit_col)))
  if (length(unit_cols) == 0) {
    return(fast_bind_rows(dl))
  }
  units <- lapply(unit_cols, \(nm) {
    do.call(grid::unit.c, lapply(dl, \(d) {
      v <- d[[nm]]
      if (is.null(v)) grid::unit(rep(NA_real_, nrow(d)), "mm") else v
    }))
  })
  out <- fast_bind_rows(lapply(dl, \(d) d[setdiff(names(d), unit_cols)]))
  for (i in seq_along(unit_cols)) {
    out[[unit_cols[i]]] <- units[[i]]
  }
  out
}

# Same as dplyr::bind_cols(d, tibble::tibble(!!!l)) for a tibble d
#' @keywords internal
#' @noRd
fast_bind_cols <- function(d, l) {
  out <- NULL
  if (identical(class(d), c("tbl_df", "tbl", "data.frame"))) {
    out <- fast_tibble_list(c(unclass(d), l))
  }
  out %||% dplyr::bind_cols(d, tibble::tibble(!!!l))
}

# Missing values ----

#' @keywords internal
#' @noRd
replace_na <- function(x, y) {
  if (rlang::is_quosure(x)) {
    return(y)
  }
  ifelse(is.na(x), y, x)
}

#' @keywords internal
#' @noRd
na2zero <- function(x) {
  if (is_empty_shape(x)) {
    return(character(0))
  }
  if (is.character(x)) {
    if (all(is.na(x))) {
      x <- character(0)
    }
  }
  x
}

# Shapes with rounded corners ----

#' The geom of shapes that can have rounded corners
#'
#' `ggforce::geom_shape()` reads a plain number given as `radius` as a
#' fraction of the panel width (`"npc"`). A fraction that large first shrinks
#' a small shape away entirely, so that polygons with `vertex_radius = 0.1`
#' disappeared. `GeomShapeDiagram` reads a plain number in plot units (as for
#' the radius of a circle) by converting it to a fraction of the panel's x
#' range, which is exact when the axes have the same scale (e.g.,
#' `coord_equal()`). A `grid::unit()` is passed on unchanged. A radius too
#' large for a shape is reduced when the shape is drawn (see
#' `makeContent.ggdiagram_shape()`).
#' @keywords internal
#' @noRd
GeomShapeDiagram <- ggplot2::ggproto(
  "GeomShapeDiagram",
  ggforce::GeomShape,
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    expand = 0,
    radius = 0
  ) {
    if (!grid::is.unit(radius) && length(radius) == 1 && !is.na(radius)) {
      x_range <- panel_params$x.range
      radius <- if (is.null(x_range) || diff(x_range) == 0) {
        grid::unit(radius, "mm")
      } else {
        grid::unit(radius / abs(diff(x_range)), "npc")
      }
    }
    g <- ggplot2::ggproto_parent(ggforce::GeomShape, self)$draw_panel(
      data,
      panel_params,
      coord,
      expand = expand,
      radius = radius
    )
    if (inherits(g, "shape")) {
      class(g) <- c("ggdiagram_shape", class(g))
    }
    g
  }
)

#' Round the corners of shapes as they are drawn
#'
#' Corners are rounded as ggforce rounds them, by shrinking a shape by the
#' radius and growing it back with round joins, but with two differences.
#' The arcs are drawn within 0.01 mm of true circles, so they look smooth at
#' any size; ggforce allows an error of 1/100 of the radius, which shows as
#' straight pieces on large corners. And a radius too large for a shape,
#' which would shrink it to nothing (e.g., a stadium, whose radius is half
#' its height), is reduced to the largest that fits. Sizes in mm are known
#' only when the shape is drawn, so this works for a radius in plot units or
#' a `grid::unit()`.
#' @param x a grob made by `ggforce::shapeGrob()`
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_shape <- function(x) {
  class(x) <- setdiff(class(x), "ggdiagram_shape")
  if (grid::convertWidth(x$expand, "mm", valueOnly = TRUE) != 0) {
    # ggforce also expands shapes
    return(grid::makeContent(x))
  }
  radius <- grid::convertWidth(x$radius, "mm", valueOnly = TRUE)
  pieces <- Map(
    \(px, py) round_corners(px, py, radius),
    split(grid::convertX(x$x, "mm", valueOnly = TRUE), x$id),
    split(grid::convertY(x$y, "mm", valueOnly = TRUE), x$id)
  )
  x$x <- grid::unit(unlist(lapply(pieces, `[[`, "x"), use.names = FALSE), "mm")
  x$y <- grid::unit(unlist(lapply(pieces, `[[`, "y"), use.names = FALSE), "mm")
  x$id <- rep(seq_along(pieces), lengths(lapply(pieces, `[[`, "x")))
  class(x)[1] <- "polygon"
  x
}

#' Round the corners of one polygon
#' @param x,y the polygon's points, in mm
#' @param radius the corner radius, in mm. If it is too large for the
#'   polygon, the largest that fits is found by halving.
#' @param tolerance how far the arcs may be from true circles, in mm
#' @returns a list with `x` and `y`
#' @keywords internal
#' @noRd
round_corners <- function(x, y, radius, tolerance = 0.01) {
  p <- list(x = x, y = y)
  if (length(x) < 3 || radius <= 0) {
    return(p)
  }
  shrink <- \(r) {
    polyclip::polyoffset(p, -r, jointype = "miter", miterlim = 10)
  }
  inner <- shrink(radius)
  if (length(inner) == 0) {
    low <- 0
    high <- radius
    for (k in seq_len(25)) {
      mid <- (low + high) / 2
      smaller <- shrink(mid)
      if (length(smaller) == 0) {
        high <- mid
      } else {
        low <- mid
        inner <- smaller
      }
    }
    radius <- low
  }
  if (length(inner) == 0) {
    # a shape with no area cannot be rounded
    return(p)
  }
  polyclip::polyoffset(
    inner,
    radius,
    jointype = "round",
    arctol = min(tolerance, radius / 100)
  )[[1]]
}

#' `ggforce::geom_shape()` with `GeomShapeDiagram` as its geom
#' @keywords internal
#' @noRd
geom_shape_diagram <- function(..., shade = NULL, pattern = NULL, shadow = NULL) {
  layer <- ggforce::geom_shape(...)
  layer$geom <- GeomShapeDiagram
  shade_layer(layer, shade, pattern, shadow)
}

# Documentation ----

#' The classes a generic has methods for, as links for its help page
#'
#' For generics that dispatch on more than one argument, or on a parent
#' class, where `doclisting::methods_list()` would list every combination of
#' classes, or a parent that is not exported (DOC-6). Used by roxygen2 when
#' the help pages are made.
#' @param generic name of the generic
#' @param arg which of the arguments it dispatches on
#' @returns markdown: the exported classes with a method, their own or
#'   inherited, in alphabetical order
#' @keywords internal
#' @noRd
generic_classes <- function(generic, arg = 1) {
  ns <- environment(generic_classes)
  keys <- function(table, depth) {
    k <- ls(table)
    if (depth == 1) {
      return(k)
    }
    unlist(lapply(k, \(i) if (is.environment(table[[i]])) keys(table[[i]], depth - 1)))
  }
  has_method <- unique(keys(attr(ns[[generic]], "methods"), arg))
  has_method <- sub("^ggdiagram::", "", has_method)
  exported <- grep("^ob_", getNamespaceExports(ns), value = TRUE)
  works <- vapply(exported, \(n) {
    k <- ns[[n]]
    # presets (e.g., ob_latent) make objects of another class
    if (!inherits(k, "S7_class") || k@name != n) {
      return(FALSE)
    }
    while (inherits(k, "S7_class")) {
      if (k@name %in% has_method) {
        return(TRUE)
      }
      k <- k@parent
    }
    # ob_shape_list is built on a base list
    inherits(k, "S7_base_class") && k$class %in% has_method
  }, logical(1))
  paste0("[`", sort(exported[works]), "`]", collapse = ", ")
}
