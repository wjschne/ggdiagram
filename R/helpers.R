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

#' A black outline for shapes whose color is not set, as rectangles and
#' circles have. ggforce::geom_shape() draws none.
#' @param d a tibble of drawing data
#' @keywords internal
#' @noRd
default_outline <- function(d) {
  if (!("color" %in% colnames(d))) {
    d$color <- rep(default_style_geom_shape()@color, nrow(d))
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

#' Rows of a tibble, as fast_slice(), with style columns that were set for
#' some rows but are NA (not set) in every chosen row dropped, so that the
#' shape rebuilt from them leaves those styles unset rather than none.
#' Colors that are "transparent" in every chosen row (as bind() gives none)
#' become NA again.
#' @keywords internal
#' @noRd
slice_styles <- function(d, i) {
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
  if (is.character(x)) {
    if (all(is.na(x))) {
      x <- character(0)
    }
  }
  x
}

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


# Formatting text and numbers ----

#' Numbers as text, as `as.character()` gives them but without scientific
#' notation where the digits can be written out ("100000", not "1e+05").
#' Anything but plain numbers is returned as it is.
#' @keywords internal
#' @noRd
plain_number <- function(x) {
  if (!is.numeric(x) || is.object(x)) {
    return(x)
  }
  out <- as.character(x)
  long <- grepl("e", out, fixed = TRUE) & abs(x) < 1e15 & abs(x) > 1e-10
  out[long] <- vapply(
    x[long],
    \(v) format(v, scientific = FALSE, digits = 15),
    character(1)
  )
  out
}

#' Create subscripts
#'
#' @param x text
#' @param subscript subscript
#' @param output Can be `markdown` (default) or `latex`
#'
#' @returns text
#' @export
#'
#' @examples
#' subscript("X", 1)
#' superscript("A", 2)
subscript <- function(
  x,
  subscript = seq_along(x),
  output = c("markdown", "latex")
) {
  output <- rlang::arg_match(output)
  x <- plain_number(x)
  subscript <- plain_number(subscript)
  if (output == "markdown") {
    paste0(x, "<sub>", subscript, "</sub>", recycle0 = TRUE)
  } else {
    paste0(x, "_{", subscript, "}", recycle0 = TRUE)
  }
}

#' Create superscript
#'
#' @param x string
#' @param superscript superscript
#' @param output Can be `markdown` (default) or `latex`
#'
#' @returns string
#' @rdname subscript
#' @export
superscript <- function(
  x,
  superscript = seq_along(x),
  output = c("markdown", "latex")
) {
  output <- rlang::arg_match(output)
  x <- plain_number(x)
  superscript <- plain_number(superscript)
  if (output == "markdown") {
    paste0(x, "<sup>", superscript, "</sup>", recycle0 = TRUE)
  } else {
    paste0(x, "^{", superscript, "}", recycle0 = TRUE)
  }
}


#' Replace names of Greek letters with Greek letters
#'
#' Names of Greek letters in text (e.g., `"eta_1"` or `"Sigma"`) become the
#' letters (\ifelse{latex}{\out{$\eta$\_1, $\Sigma$}}{\code{"η_1"}, \code{"Σ"}}). Lowercase names give lowercase
#' letters, and capitalized names capital letters. `varepsilon`,
#' `vartheta`, `varphi`, and `varsigma` give the variant forms, as in
#' LaTeX.
#'
#' A name is replaced only where it is not part of a longer word: it may
#' not follow a letter or be followed by a lowercase letter, with or without
#' an accent. So `"eta1"`,
#' `"eta_1"`, and `"etaX"` change, but the letters of `"Beta"` (other than
#' the whole name), `"Capitals"` (`pi`), and `"Stimulus"` (`mu`) do not, and
#' `"theta"` and `"epsilon"` are read whole, not as `"th"` and `"eta"` or
#' `"e"` and `"psilon"`.
#'
#' The function can be the `labels` of [ob_path_diagram()] (e.g.,
#' `ob_path_diagram(m, labels = replace_greek_text)`).
#' @param text character vector
#' @param italic if `TRUE`, each Greek letter is italicized with markdown
#'   (`*...*`), as [ob_label()] draws it. Most style guides (e.g., APA) set
#'   Greek letters upright, the default.
#' @returns a character vector the length of `text`
#' @seealso [subscript()] for subscripts, as in
#'   \ifelse{latex}{\out{$\eta_1$}}{\code{"η<sub>1</sub>"}}
#' @export
#' @examples
#' replace_greek_text(c("eta_1", "theta", "Sigma", "Capitals", "Stimulus"))
#' replace_greek_text("alpha + beta", italic = TRUE)
replace_greek_text <- function(text, italic = FALSE) {
  if (!is.character(text)) {
    cli::cli_abort(
      "{.arg text} must be a character vector, not {.obj_type_friendly {text}}."
    )
  }
  if (!rlang::is_bool(italic)) {
    cli::cli_abort(
      "{.arg italic} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {italic}}."
    )
  }
  greek <- greek_letters
  if (italic) {
    greek[] <- paste0("*", greek, "*")
  }
  # longest names first, so that "epsilon" is not read as "e" and "psilon"
  nms <- names(greek)[order(-nchar(names(greek)))]
  pattern <- paste0(
    "(?<![\\p{L}\\p{M}])(",
    paste(nms, collapse = "|"),
    ")(?!\\p{Ll})"
  )
  stringr::str_replace_all(text, pattern, \(m) unname(greek[m]))
}

#' Replace subscripts written with a separator by subscripts
#'
#' Names with a subscript written after a separator (e.g., `"x_1"`,
#' `"x_12"`, or `"y_ij"`) become subscripts (`"x<sub>1</sub>"`,
#' `"x<sub>12</sub>"`, `"y<sub>ij</sub>"`), made with [subscript()].
#'
#' A name is replaced only where it is one word of letters and digits, a
#' separator, and a subscript matching `pattern`, with no letter, digit, or
#' separator on either side. By default, a subscript is digits or one or two
#' letters, so `"reading_speed"`, `"grade_4_score"`, and `"x_1_2"` are left
#' alone. Text with no separator (e.g., `"x<sub>1</sub>"`) is left as it
#' is.
#'
#' The function can be the `labels` of [ob_path_diagram()], alone or after
#' [replace_greek_text()] (e.g.,
#' `labels = \(x) replace_subscript_text(replace_greek_text(x))`, which turns
#' `"eta_1"` into \ifelse{latex}{\out{$\eta_1$}}{\code{"η<sub>1</sub>"}}).
#' @param text character vector
#' @param sep the separator before a subscript
#' @param output Can be `markdown` (default) or `latex`, as in [subscript()]
#' @param pattern a regular expression the whole subscript must match (by
#'   default, digits or one or two letters). Use, e.g., `"[[:alnum:]]+"` for
#'   any letters and digits.
#' @returns a character vector the length of `text`
#' @export
#' @examples
#' replace_subscript_text(c("x_1", "x_12", "y_ij", "reading_speed"))
#' replace_subscript_text("y_1 = b_0 + b_1 * x_1")
#' replace_subscript_text("x.1", sep = ".", output = "latex")
replace_subscript_text <- function(
  text,
  sep = "_",
  output = c("markdown", "latex"),
  pattern = "[0-9]+|[A-Za-z]{1,2}"
) {
  if (!is.character(text)) {
    cli::cli_abort(
      "{.arg text} must be a character vector, not {.obj_type_friendly {text}}."
    )
  }
  if (!rlang::is_string(sep) || !nzchar(sep)) {
    cli::cli_abort(
      "{.arg sep} must be a single string of at least one character, not {.obj_type_friendly {sep}}."
    )
  }
  if (!rlang::is_string(pattern) || !nzchar(pattern)) {
    cli::cli_abort(
      "{.arg pattern} must be a single regular expression, not {.obj_type_friendly {pattern}}."
    )
  }
  output <- rlang::arg_match(output)
  s <- gsub("([][{}()+*^$|\\\\?.\\-])", "\\\\\\1", sep)
  edge <- paste0("[\\p{L}\\p{N}]|", s)
  regex <- paste0(
    "(?<!", edge, ")",
    "([\\p{L}\\p{N}]+)", s, "(", pattern, ")",
    "(?!", edge, ")"
  )
  # `pattern` may have groups of its own, so the name and the subscript are
  # split again at the separator
  stringr::str_replace_all(text, regex, \(m) {
    k <- regexpr(sep, m, fixed = TRUE)
    base <- substr(m, 1, k - 1)
    sub <- substr(m, k + nchar(sep), nchar(m))
    subscript(base, sub, output = output)
  })
}

#' Greek letters by name, lowercase and capital, with the variant forms
#' named as in LaTeX
#' @keywords internal
#' @noRd
greek_letters <- c(
  alpha = "\u03b1", beta = "\u03b2", gamma = "\u03b3", delta = "\u03b4",
  epsilon = "\u03b5", zeta = "\u03b6", eta = "\u03b7", theta = "\u03b8",
  iota = "\u03b9", kappa = "\u03ba", lambda = "\u03bb", mu = "\u03bc",
  nu = "\u03bd", xi = "\u03be", omicron = "\u03bf", pi = "\u03c0",
  rho = "\u03c1", sigma = "\u03c3", tau = "\u03c4", upsilon = "\u03c5",
  phi = "\u03c6", chi = "\u03c7", psi = "\u03c8", omega = "\u03c9",
  varepsilon = "\u03f5", vartheta = "\u03d1", varphi = "\u03d5",
  varsigma = "\u03c2",
  Alpha = "\u0391", Beta = "\u0392", Gamma = "\u0393", Delta = "\u0394",
  Epsilon = "\u0395", Zeta = "\u0396", Eta = "\u0397", Theta = "\u0398",
  Iota = "\u0399", Kappa = "\u039a", Lambda = "\u039b", Mu = "\u039c",
  Nu = "\u039d", Xi = "\u039e", Omicron = "\u039f", Pi = "\u03a0",
  Rho = "\u03a1", Sigma = "\u03a3", Tau = "\u03a4", Upsilon = "\u03a5",
  Phi = "\u03a6", Chi = "\u03a7", Psi = "\u03a8", Omega = "\u03a9"
)

#' Centering signed numbers
#'
#'
#' A wrapper function for the signs::signs function. It adds a space to the right side of numbers shown with a minus sign so that it appears as if the minus sign does not affect the number's centering. A negative number that rounds to 0 is shown without a minus sign, so it gets no space.
#' @param x a numeric vector
#' @param space a character to be added to negative numbers (defaults to a UTF-8 figure space)
#' @param encoding type of encoding (defaults to UTF-8)
#' @param ... parameters passed to signs:signs
#'
#' @returns a vector of numbers converted to characters (`NA` where `x` is missing)
#' @export
#' @examples
#' signs_centered(c(-2, -1, 0, 1, 2))
#' # In a ggplot axis, the numbers stay centered on their tick marks:
#' #   scale_x_continuous(labels = signs_centered)
#' # The minus sign and figure space need a graphics device that supports
#' # Unicode (e.g., ragg::agg_png() or svg()); pdf() does not.
signs_centered <- function(x, space = NULL, encoding = "UTF-8", ...) {
  if (is.null(space)) {
    space <- "\u2007"
  }
  if (is.logical(x) && all(is.na(x))) {
    storage.mode(x) <- "double"
  }
  x_new <- signs::signs(x, ...)
  minus <- !is.na(x) & x < 0 & grepl("[-\u2212]", x_new)
  x_new <- paste0(x_new, ifelse(minus, space, ""), recycle0 = TRUE)
  x_new[is.na(x)] <- NA_character_
  Encoding(x_new) <- encoding
  x_new
}

#' Probability rounding
#'
#' Rounds to an increment (`accuracy`) or to significant digits (`digits`), removing leading zeros.
#'
#' With `digits`, a probability near 0 shows that many significant digits (`.012` and `.010` with `digits = 2`), and one above .99 shows enough decimals to tell it from 1 (`.992` and `.9997`). Values beyond 1 or \eqn{-1} (e.g., some standardized loadings) show `digits` decimals (`1.05`).
#'
#' @param p numeric vector (or matrix) of probabilities, or other values that are mostly between \eqn{-1} and 1 (e.g., correlations)
#' @param accuracy smallest increment, used if `digits` is `NULL`
#' @param digits significant digits, a whole number of at least 1
#' @param max_digits maximum rounding digits
#' @param remove_leading_zero remove leading zero
#' @param round_zero_one round 0 and 1
#' @param phantom_text invisible text inserted on the right
#' @param phantom_color color of phantom text
#' @returns a character vector. Missing values are `NA`, or `""` if `digits` is given.
#' @export
#' @examples
#' round_probability(c(0, 0.0012, 0.012, 0.12, 0.99, 0.992, 0.9997, 1), digits = 2)
round_probability <- function(
  p,
  accuracy = 0.01,
  digits = NULL,
  max_digits = NULL,
  remove_leading_zero = TRUE,
  round_zero_one = TRUE,
  phantom_text = NULL,
  phantom_color = NULL
) {
  if (is.logical(p) && all(is.na(p))) {
    storage.mode(p) <- "double"
  }
  if (!is.null(p) && !is.numeric(p)) {
    cli::cli_abort(
      "{.arg p} must be numeric, not {.obj_type_friendly {p}}."
    )
  }
  if (is.null(digits)) {
    l <- scales::number(p, accuracy = accuracy)
  } else {
    if (!rlang::is_integerish(digits, finite = TRUE) || any(digits < 1)) {
      cli::cli_abort(
        "{.arg digits} must be a whole number of at least 1."
      )
    }
    l <- purrr::map2_chr(p, digits, format_significant)
  }
  if (remove_leading_zero) {
    # a 0 with nothing after it stays
    l <- sub("^(-?)0(?=[^0-9])", "\\1", l, perl = TRUE)
  }
  if (round_zero_one) {
    l[p == 0] <- "0"
    l[p == 1] <- "1"
    l[p == -1] <- "-1"
  }
  if (!is.null(max_digits)) {
    if (round_zero_one) {
      l[round(p, digits = max_digits) == 0] <- "0"
      l[round(p, digits = max_digits) == 1] <- "1"
      l[round(p, digits = max_digits) == -1] <- "-1"
    } else {
      zeros <- strrep("0", max_digits)
      point <- if (max_digits > 0) "." else ""
      zero <- paste0(if (max_digits == 0 || !remove_leading_zero) "0", point, zeros)
      l[round(p, digits = max_digits) == 0] <- zero
      l[round(p, digits = max_digits) == 1] <- paste0("1", point, zeros)
      l[round(p, digits = max_digits) == -1] <- paste0("-1", point, zeros)
    }
  }
  l <- sub(pattern = "-", replacement = "\u2212", x = l)
  if (!is.null(phantom_text)) {
    plain <- l
    phantom_text <- paste0(
      ifelse(p < 0, "\u2212", ""),
      phantom_text
    )
    if (is.null(phantom_color)) {
      phantom_color <- "white"
    }
    l <- paste0(
      l,
      "<span style='color: ",
      phantom_color,
      "'>",
      phantom_text,
      "</span>"
    )
    # missing values take no phantom text
    l[is.na(p)] <- plain[is.na(p)]
  }

  Encoding(l) <- "UTF-8"
  dim(l) <- dim(p)
  l
}


#' One number with the significant digits of `round_probability()`
#' @keywords internal
#' @noRd
format_significant <- function(p, digits) {
  if (is.na(p)) {
    return("")
  }
  size <- abs(p)
  if (is.infinite(p)) {
    return(if (p > 0) "Inf" else "-Inf")
  }
  decimals <- if (size == 0 || size >= 1) {
    digits
  } else if (size > 0.99) {
    # The digits of 1 - p, whose floating-point noise is rounded away so that
    # .9999 is treated like .9998
    d <- digits - 2 - floor(log10(signif(1 - size, 8)) + 1e-9)
    # with one digit, .996 would round to 1.00
    if (round(size, d) == 1) d + 1 else d
  } else {
    # the exponent after rounding, so that .0996 is .10, not .100
    exponent <- as.numeric(sub(".*e", "", sprintf("%.*e", as.integer(digits) - 1L, size)))
    if (exponent == 0) digits else digits - 1 - exponent
  }
  formatC(if (size == 0) 0 else p, digits = decimals, format = "f")
}


#' @keywords internal
#' @noRd
.simpleCap <- function(x) {
  s <- strsplit(x, " ")[[1]]
  paste(toupper(substring(s, 1, 1)), substring(s, 2), sep = "", collapse = " ")
}


# Ranges and cycles of values ----

#' @keywords internal
#' @noRd
.between <- function(x, lb, ub) {
  b <- cbind(lb = lb, ub = ub)
  ub <- apply(b, 1, max)
  lb <- apply(b, 1, min)
  (x >= lb) & (x <= ub)
}


#' Finds the "previous" (lag) or "next" (lead) values in a vector or object with values at the end of the vector recycled to the beginning.
#'
#' @param x A vector or ggdiagram object
#' @param n Positive integer of length 1, giving the number of positions to lag or lead by
#'
#' @returns A vector with the same type and size as x but with elements shifted and cycled by n.
#' @export
#'
#' @examples
#' lead_cycle(1:5)
#' lead_cycle(1:5, 2)
#' lag_cycle(1:5)
#' lag_cycle(1:5, 2)
lead_cycle <- function(x, n = 1L) {
  k <- length(x)
  if (k < 2L) {
    return(x)
  }

  ni <- as.integer(n)

  if (!((ni == n) && ni > 0L && ni < k)) {
    cli::cli_abort(
      "{.arg n} must be a positive integer less than the length of {.arg x} ({k})."
    )
  }

  x[c(seq(ni + 1, k), seq(1, ni))]
}

#' @rdname lead_cycle
#' @export
lag_cycle <- function(x, n = 1L) {
  k <- length(x)
  if (k < 2) {
    return(x)
  }

  ni <- as.integer(n)

  if (!((ni == n) && ni > 0 && ni < k)) {
    cli::cli_abort(
      "{.arg n} must be a positive integer less than the length of {.arg x} ({k})."
    )
  }
  x[c(seq(k - ni + 1, k), seq(1, k - ni))]
}


# Making shapes from data ----

#' The `label_sloped` values of objects `i` of `x`
#'
#' `label_sloped` is not in an object's `@tibble`, so objects rebuilt from
#' it (by `[` and `bind()`) would get the constructor's default. One value
#' if they all agree.
#' @keywords internal
#' @noRd
pick_label_sloped <- function(x, i = seq_len(x@length)) {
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

# lavaan models ----

#' A lavaan parameter table from a fit, model syntax, or a parameter table
#'
#' A fit gives its estimates, with standardized ones (`std.all`) when lavaan
#' can compute them (a fit without data cannot). Syntax gives a table
#' without estimates.
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param arg the argument name, for errors
#' @param call the function the user called, for errors
#' @returns a data.frame with at least `lhs`, `op`, and `rhs`
#' @keywords internal
#' @noRd
as_partable <- function(
  model,
  arg = rlang::caller_arg(model),
  call = rlang::caller_env()
) {
  if (is.character(model)) {
    model <- lavaan::lavaanify(model)
  } else if (inherits(model, "lavaan")) {
    model <- tryCatch(
      lavaan::parameterEstimates(model, standardized = TRUE),
      error = function(e) lavaan::parametertable(model)
    )
  }
  if (!is.data.frame(model) || !all(c("op", "lhs", "rhs") %in% colnames(model))) {
    cli::cli_abort(
      "{.arg {arg}} must be a lavaan fit object, a lavaan parameter table, or a character string with lavaan model syntax.",
      call = call
    )
  }
  model
}

# Depth of variables in lavaan models ----

#' Function to calculate hierarchy depth in lavaan models
#'
#' @param x character vector of variables in a lavaan model
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param depth initial depth
#' @param max_depth max depth at which to stop (prevents infinite loops for non-recursive models)
#'
#' @returns integer
#' @export
#'
#' @examples
#' model <- "X =~ X1 + X2"
#' get_depth("X", model = model)
#' get_depth("X1", model = model)
get_depth <- function(x, model, depth = 0L, max_depth = 20) {
  model <- as_partable(model)

  # vapply() rather than purrr::map_int(), which would wrap errors from
  # get_depth_helper() in an "In index" error
  call <- rlang::current_env()
  depths <- vapply(
    x,
    \(xx) {
      as.integer(get_depth_helper(
        xx,
        model = model,
        depth = depth,
        max_depth = max_depth,
        call = call
      ))
    },
    integer(1),
    USE.NAMES = FALSE
  )
  names(depths) <- names(x)
  depths
}

#' Function to calculate hierarchy depth in lavaan models
#'
#' Helps with get_depth
#' @param x character vector of variables in a lavaan model
#' @param model character, lavaan fit object, or lavaan parameter table
#' @param depth initial depth
#' @param max_depth max depth at which to stop (prevents infinite loops for non-recursive models)
#' @keywords internal
#' @noRd
get_depth_helper <- function(
  x,
  model,
  depth = 0L,
  max_depth = 20,
  call = rlang::caller_env()
) {
  # Does it have children?
  children <- model |>
    dplyr::filter(.data$op == "=~", .data$lhs %in% x) |>
    dplyr::pull(.data$rhs) |>
    unique()

  # Detect infinite loops
  if (depth >= max_depth) {
    cli::cli_abort(
      c(
        "Reached the maximum depth ({max_depth}) of the model hierarchy.",
        i = "The model may be nonrecursive. Increase {.arg max_depth} if it is not."
      ),
      call = call
    )
  }

  # Do children have children?
  if (length(children) > 0) {
    get_depth_helper(
      children,
      model,
      depth = depth + 1,
      max_depth = max_depth,
      call = call
    )
  } else {
    # No children, return depth
    return(depth + 1)
  }
}


# Arrow gradients ----

#' Arrow segments with a color gradient
#'
#' ggarrow does not accept [grid::linearGradient] patterns as colors. This geom lets ggarrow draw each arrow and then replaces the arrow's fill with a gradient running from its first point (fin) to its last point (head). The colors change along the shaft only, so arrowheads and fins stay solid.
#'
#' Gradients require a graphics device that supports them (e.g., ragg, svg, pdf, or cairo png). The `gradient` colors apply to all arrows in the layer. The gradient replaces the `colour` of the arrow body; the stroke is unchanged (set `stroke_colour = NA` to hide it).
#'
#' @section Acknowledgments:
#' The idea of drawing color gradients along arrows was inspired by [ggforce::geom_link()] by Thomas Lin Pedersen. Sampling gradients in a perceptual color space was inspired by Matt DesLauriers' post [Perceptually Smooth Multi-Color Linear Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients).
#'
#' @inheritParams ggarrow::geom_arrow_segment
#' @param gradient Character vector of 2 or more colors, from fin to head. If `NULL`, the arrow is drawn as usual.
#' @param stops Numeric vector of gradient stops, the same length as `gradient`. Defaults to equal spacing.
#' @param space Color space in which the gradient is interpolated: `"oklab"` (the default), `"oklch"`, `"lab"`, `"lch"`, or `"rgb"`. In the perceptual spaces, the gradient is sampled at many closely spaced stops so that the colors blend smoothly and avoid the muddy midpoints of simple RGB interpolation. If `NULL`, the `ggdiagram.gradient_space` option is used (default `"oklab"`).
#' @return A ggplot2 layer
#' @export
#' @examples
#' d <- data.frame(x = c(0, 0), y = c(0, 1), xend = c(1, 1), yend = c(0.3, 0.9))
#' ggplot2::ggplot(d) +
#'   geom_arrow_segment_gradient(
#'     ggplot2::aes(x, y, xend = xend, yend = yend),
#'     gradient = c("#DEEFEC", "#AD7422", "#a41e35"),
#'     linewidth = 6,
#'     stroke_colour = NA
#'   )
geom_arrow_segment_gradient <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  gradient = c("white", "black"),
  stops = NULL,
  space = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  l <- ggarrow::geom_arrow_segment(
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    ...,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes
  )
  l$geom <- GeomArrowSegmentGradient
  l$geom_params$gradient <- gradient
  l$geom_params$stops <- stops
  l$geom_params$space <- space
  l
}

#' @keywords internal
#' @noRd
GeomArrowSegmentGradient <- ggplot2::ggproto(
  "GeomArrowSegmentGradient",
  ggarrow::GeomArrowSegment,
  # ggplot2 only passes parameters named in draw_panel's formals, so they are
  # spelled out here (same as ggarrow::GeomArrowSegment) rather than using `...`
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    linejoin = "round",
    linemitre = 10,
    lineend = "butt",
    na.rm = FALSE,
    arrow = list(head = ggarrow::arrow_head_wings(), fins = NULL, mid = NULL),
    length = list(head = 4, fins = 4, mid = 4),
    justify = 0,
    force_arrow = FALSE,
    mid_place = 0.5,
    resect = list(head = 0, fins = 0),
    sep = 0,
    distort = NULL,
    gradient = NULL,
    stops = NULL,
    space = NULL,
    label_ends = NULL,
    mark = NULL
  ) {
    # ggdiagram's own waves; ggarrow draws the others
    wave <- read_wave(distort)
    grob <- ggplot2::ggproto_parent(ggarrow::GeomArrowSegment, self)$draw_panel(
      data,
      panel_params,
      coord,
      linejoin = linejoin,
      linemitre = linemitre,
      lineend = lineend,
      na.rm = na.rm,
      arrow = arrow,
      length = length,
      justify = justify,
      force_arrow = force_arrow,
      mid_place = mid_place,
      resect = resect,
      sep = sep,
      distort = if (is.null(wave) && !identical(is.na(distort), TRUE)) distort
    )
    grob <- label_end_resect(grob, label_ends, panel_params, coord)
    if (length(gradient) > 1L) {
      grob <- gradient_arrows(
        grob,
        gradient,
        stops %||% seq(0, 1, length.out = length(gradient)),
        space
      )
    }
    # outermost, so arrowheads are fitted before the gradient is placed
    mark_lines(wave_lines(check_short_arrows(grob), wave), mark)
  }
)

#' The geom ggdiagram draws straight arrows with: ggarrow's, with a gradient
#' when one is specified, and a warning when arrows are too short for their
#' arrowheads (check_short_arrows())
#' @keywords internal
#' @noRd
geom_arrow_segment_maybe_gradient <- function(..., gradient = NULL, mark = NULL) {
  l <- geom_arrow_segment_gradient(
    ...,
    gradient = if (length(gradient) > 1L) gradient
  )
  l$geom_params$mark <- mark
  l
}

#' Expand a gradient into many stops interpolated in a perceptual color space
#'
#' Gradients drawn by graphics devices interpolate linearly in sRGB between stops, which makes dull midpoints. Sampling the gradient densely in a perceptual space (e.g., OKLab) and passing all the samples as stops gives smoother, more even gradients.
#' @param colors character vector of colors
#' @param stops numeric vector of stop positions, same length as `colors`
#' @param space one of "oklab", "oklch", "lab", "lch", "rgb"
#' @param n approximate number of sampled stops
#' @return list with `colours` and `stops`
#' @keywords internal
#' @noRd
expand_gradient <- function(colors, stops, space = NULL, n = 32L) {
  space <- space %||% getOption("ggdiagram.gradient_space", "oklab")
  space <- rlang::arg_match(space, c("oklab", "oklch", "lab", "lch", "rgb"))
  if (space == "rgb" || length(colors) < 2L) {
    return(list(colours = colors, stops = stops))
  }
  pos <- sort(unique(c(stops, seq(min(stops), max(stops), length.out = n))))
  list(
    colours = gradient_colours_at(colors, stops, pos, space),
    stops = pos
  )
}

#' Colors of a gradient at given positions
#'
#' Interpolates the gradient defined by `colors` and `stops` at `pos`, in the given color space.
#' @param colors character vector of colors
#' @param stops numeric vector of stop positions, same length as `colors`
#' @param pos numeric vector of positions at which to evaluate the gradient
#' @param space one of "oklab", "oklch", "lab", "lch", "rgb"
#' @return character vector of colors, same length as `pos`
#' @keywords internal
#' @noRd
gradient_colours_at <- function(colors, stops, pos, space = "oklab") {
  o <- order(stops)
  colors <- colors[o]
  stops <- stops[o]
  pos <- pmin(pmax(pos, min(stops)), max(stops))
  m <- farver::decode_colour(
    colors,
    alpha = TRUE,
    to = space,
    na_value = "transparent"
  )
  alpha <- m[, "alpha"]
  m <- m[, setdiff(colnames(m), "alpha"), drop = FALSE]
  # interval of the user's stops containing each position
  k <- pmin(
    findInterval(pos, stops, rightmost.closed = TRUE),
    length(stops) - 1L
  )
  k <- pmax(k, 1L)
  width <- stops[k + 1L] - stops[k]
  t <- ifelse(width > 0, (pos - stops[k]) / width, 0)
  out <- m[k, , drop = FALSE] +
    t * (m[k + 1L, , drop = FALSE] - m[k, , drop = FALSE])
  if (space %in% c("oklch", "lch")) {
    # hue is the 3rd channel, in degrees; take the shorter arc
    h1 <- m[k, 3]
    dh <- ((m[k + 1L, 3] - h1 + 180) %% 360) - 180
    out[, 3] <- (h1 + t * dh) %% 360
  }
  farver::encode_colour(
    out,
    alpha = alpha[k] + t * (alpha[k + 1L] - alpha[k]),
    from = space
  )
}

#' Gradient stops that follow a path's length rather than its chord
#'
#' A linear gradient colors each point by its projection onto the line from the path's first point to its last point. On a curved path, the ends run nearly perpendicular to that line, so the color barely changes there and changes abruptly in the middle. This function places the gradient's stops along the chord so that, along the path itself, the color changes in proportion to the distance traveled.
#'
#' If `start` or `end` are positive, the gradient runs only over the part of the path between them, and the ends of the path keep the first and last colors. This keeps arrowheads (and fins) solid.
#' @param x,y numeric vectors of path coordinates
#' @param colors,stops,space gradient specification (see `expand_gradient()`)
#' @param n number of sampled stops
#' @param start,end distances along the path (in the units of `x` and `y`) from the first and last points to where the gradient starts and ends
#' @return list with `colours` and `stops`, or `NULL` if no remapping is needed or possible
#' @keywords internal
#' @noRd
path_gradient_stops <- function(
  x,
  y,
  colors,
  stops,
  space = NULL,
  n = 64L,
  start = 0,
  end = 0
) {
  space <- space %||% getOption("ggdiagram.gradient_space", "oklab")
  space <- rlang::arg_match(space, c("oklab", "oklch", "lab", "lch", "rgb"))
  np <- length(x)
  if (np < 2L || length(colors) < 2L) {
    return(NULL)
  }
  dx <- x[np] - x[1]
  dy <- y[np] - y[1]
  chord2 <- dx^2 + dy^2
  seg <- sqrt(diff(x)^2 + diff(y)^2)
  total <- sum(seg)
  if (!is.finite(chord2) || chord2 <= 0 || !is.finite(total) || total <= 0) {
    return(NULL)
  }
  # part of the path (as fractions of its length) over which colors change
  a <- max(start, 0, na.rm = TRUE) / total
  b <- 1 - max(end, 0, na.rm = TRUE) / total
  if (b - a < 0.1) {
    # too little shaft left: spread the gradient over the whole path
    a <- 0
    b <- 1
  }
  # fraction of path length traveled at each point
  s <- c(0, cumsum(seg)) / total
  # position of each point along the chord (the gradient's axis)
  t <- ((x - x[1]) * dx + (y - y[1]) * dy) / chord2
  straight <- max(abs(t - s)) < 1e-3
  if (straight && a == 0 && b == 1) {
    # the linear gradient already follows the path
    return(NULL)
  }
  pos <- seq(0, 1, length.out = n)
  if (straight) {
    s_at <- pos
  } else {
    t <- pmin(pmax(cummax(t), 0), 1)
    keep <- !duplicated(t)
    if (sum(keep) < 2L) {
      return(NULL)
    }
    s_at <- stats::approx(t[keep], s[keep], xout = pos, rule = 2)$y
  }
  u <- pmin(pmax((s_at - a) / (b - a), 0), 1)
  list(
    colours = gradient_colours_at(colors, stops, u, space),
    stops = pos
  )
}

#' How far an arrow ornament sets back the arrow's shaft
#'
#' Mirrors how ggarrow sizes arrowheads and fins: the shaft ends where the ornament begins. Returns 0 if the ornament is absent or cannot be measured.
#' @param ornament an ornament matrix, function, or list of them (one per arrow), or `NULL`
#' @param length ornament length (unit or mm)
#' @param width shaft width at that end, in mm
#' @param resect resection at that end, in mm
#' @param i which arrow
#' @return setback in mm
#' @keywords internal
#' @noRd
ornament_setback <- function(ornament, length, width, resect, i = 1L) {
  tryCatch(
    {
      if (is.list(ornament) && !is.matrix(ornament)) {
        ornament <- ornament[[min(i, length(ornament))]]
      }
      if (is.null(ornament)) {
        return(0)
      }
      len <- if (grid::is.unit(length)) {
        grid::convertWidth(length, "mm", valueOnly = TRUE)
      } else {
        as.numeric(length)
      }
      len <- len[min(i, length(len))]
      if (is.function(ornament)) {
        o <- ornament(length = len, width = width, resect = resect)
        return(attr(o, "resect") %||% 0)
      }
      if (is.matrix(ornament)) {
        y_range <- diff(range(ornament[, "y"]))
        len <- max(len, if (y_range > 0) width / y_range else 0)
        len <- len * (attr(ornament, "length") %||% max(ornament[, "x"]))
        return((attr(ornament, "resect") %||% 1) * len)
      }
      0
    },
    error = function(e) 0
  )
}

#' Distance from each end of an arrow's path to where its shaft is drawn
#'
#' @param x an `arrow_path` grob
#' @param i which arrow
#' @param first,last indices of the arrow's first and last points
#' @return numeric vector with `start` and `end`, in mm
#' @keywords internal
#' @noRd
shaft_setbacks <- function(x, i, first, last) {
  tryCatch(
    {
      mm <- function(u, k = i) {
        if (is.null(u)) {
          return(0)
        }
        v <- if (grid::is.unit(u)) {
          grid::convertWidth(u, "mm", valueOnly = TRUE)
        } else {
          as.numeric(u)
        }
        if (length(v) == 0L) 0 else v[min(k, length(v))]
      }
      width <- grid::convertWidth(x$shaft_width, "mm", valueOnly = TRUE)
      justify <- x$justify %||% 0
      justify <- justify[min(i, length(justify))]
      r_head <- mm(x$resect$head)
      r_fins <- mm(x$resect$fins)
      head <- ornament_setback(
        x$arrow_head,
        x$length_head,
        width[min(last, length(width))],
        r_head,
        i
      )
      fins <- ornament_setback(
        x$arrow_fins,
        x$length_fins,
        width[min(first, length(width))],
        r_fins,
        i
      )
      c(
        start = r_fins + fins * (1 - justify),
        end = r_head + head * (1 - justify)
      )
    },
    error = function(e) c(start = 0, end = 0)
  )
}

#' Mark arrow grobs so that drawing them checks for arrows too short for
#' their arrowheads (makeContent.ggdiagram_arrow_check())
#' @keywords internal
#' @noRd
check_short_arrows <- function(x) {
  if (inherits(x, "arrow_path")) {
    class(x) <- unique(c("ggdiagram_arrow_check", class(x)))
    return(x)
  }
  if (inherits(x, "gTree")) {
    x$children[] <- lapply(x$children, check_short_arrows)
  }
  x
}

#' Whether ggarrow leaves out a line cut back from both ends
#'
#' Follows ggarrow's resection: from the end, the points closer to the end
#' than the cut (in a straight line, not along the line) are removed, and the
#' line ends where it crosses that distance; then the same from the start.
#' The arrow is left out when every point is removed at either end.
#' @param x,y the points of one line, in mm
#' @param start,end the cuts at the start (fins) and end (head), in mm
#' @returns `TRUE` if the line is used up
#' @keywords internal
#' @noRd
line_used_up <- function(x, y, start, end) {
  n <- length(x)
  if (n < 2L) {
    return(TRUE)
  }
  if (end > 0) {
    d <- sqrt((x - x[n])^2 + (y - y[n])^2)
    far <- which(d >= end)
    if (length(far) == 0L) {
      return(TRUE)
    }
    k <- max(far)
    if (k < n) {
      t <- (d[k] - end) / (d[k] - d[k + 1L])
      nx <- x[k] + t * (x[k + 1L] - x[k])
      ny <- y[k] + t * (y[k + 1L] - y[k])
      x <- c(x[seq_len(k)], nx)
      y <- c(y[seq_len(k)], ny)
    }
  }
  if (start > 0) {
    d <- sqrt((x - x[1L])^2 + (y - y[1L])^2)
    if (!any(d >= start)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Find the arrows of an arrow grob that ggarrow will leave out
#'
#' ggarrow cuts each arrow's line back from the head and from the fins by
#' the length of each (and by `resect`), and leaves out an arrow whose line
#' is used up, unless `force_arrow` is set (line_used_up()). Whether that
#' happens depends on the size of the figure, because arrowheads are sized
#' in mm, so it is checked when the arrow is drawn.
#' @param x an `arrow_path` grob, drawn in its viewport
#' @returns `NULL` if no arrow is left out, else a list with `which` (the
#'   arrows left out), the points `px` and `py` in mm, and each arrow's
#'   `first` and `last` point
#' @keywords internal
#' @noRd
find_short_arrows <- function(x) {
  if (
    isTRUE(any(x$force_arrow)) ||
      (is.null(x$arrow_head) && is.null(x$arrow_fins))
  ) {
    return(NULL)
  }
  tryCatch(
    {
      len <- vctrs::field(x$id_rle, "length")
      n <- length(len)
      px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
      py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
      last <- cumsum(len)
      first <- last - len + 1L
      # The cuts depend only on which head, fins, lengths, resections, and
      # justification an arrow takes (each recycled by arrow) and on the
      # width of its line at its ends, so they are worked out once for each
      # combination.
      width <- grid::convertWidth(x$shaft_width, "mm", valueOnly = TRUE)
      pick <- \(v, i) if (length(v) == 0L) 0L else min(i, length(v))
      n_orn <- \(o) if (is.list(o) && !is.matrix(o)) length(o) else 1L
      key <- vapply(seq_len(n), \(i) {
        paste(
          min(i, n_orn(x$arrow_head)), min(i, n_orn(x$arrow_fins)),
          pick(x$length_head, i), pick(x$length_fins, i),
          pick(x$resect$head, i), pick(x$resect$fins, i),
          pick(x$justify, i),
          width[pick(width, last[i])], width[pick(width, first[i])]
        )
      }, character(1))
      todo <- match(unique(key), key)
      cuts <- lapply(todo, \(i) shaft_setbacks(x, i, first[i], last[i]))
      cuts <- cuts[match(key, key[todo])]
      short <- which(vapply(seq_len(n), \(i) {
        j <- first[i]:last[i]
        line_used_up(px[j], py[j], cuts[[i]][["start"]], cuts[[i]][["end"]])
      }, logical(1)))
      if (length(short) == 0L) {
        return(NULL)
      }
      list(which = short, px = px, py = py, first = first, last = last)
    },
    error = function(e) NULL
  )
}

#' Count the arrows of an arrow grob that ggarrow will leave out
#' @param x an `arrow_path` grob, drawn in its viewport
#' @returns the number of arrows left out
#' @keywords internal
#' @noRd
count_short_arrows <- function(x) {
  length(find_short_arrows(x)$which)
}

#' Make the arrowheads and fins of short arrows smaller so they are drawn
#'
#' For each arrow that ggarrow would leave out, the head and fins are
#' scaled down together, by the largest factor that leaves a shaft at least
#' as long as they cut back (so that the head never takes more than about
#' half of the line). Arrows that do not fit even with tiny heads (e.g.,
#' because of `resect`, or because a head cannot be narrower than its
#' line) are left as they are.
#' @param x an `arrow_path` grob, drawn in its viewport
#' @param short the result of find_short_arrows()
#' @returns a list with the grob `x` and `left`, which arrows are still
#'   left out
#' @keywords internal
#' @noRd
shrink_short_arrows <- function(x, short) {
  n <- length(short$first)
  per_arrow <- function(u) {
    if (is.null(u) || length(u) == 0L) {
      return(NULL)
    }
    v <- if (grid::is.unit(u)) {
      grid::convertWidth(u, "mm", valueOnly = TRUE)
    } else {
      as.numeric(u)
    }
    rep_len(v, n)
  }
  len_head <- per_arrow(x$length_head)
  len_fins <- per_arrow(x$length_fins)
  if (is.null(len_head) && is.null(len_fins)) {
    return(list(x = x, left = short$which))
  }
  left <- integer(0)
  for (i in short$which) {
    j <- short$first[i]:short$last[i]
    # the cuts with heads and fins scaled by f, doubled apart from resect
    fits <- function(f) {
      y <- x
      if (!is.null(len_head)) y$length_head <- grid::unit(len_head * f, "mm")
      if (!is.null(len_fins)) y$length_fins <- grid::unit(len_fins * f, "mm")
      cut <- shaft_setbacks(y, i, short$first[i], short$last[i])
      r_head <- shaft_setbacks(
        utils::modifyList(y, list(arrow_head = NULL, arrow_fins = NULL)),
        i, short$first[i], short$last[i]
      )
      !line_used_up(
        short$px[j], short$py[j],
        2 * cut[["start"]] - r_head[["start"]],
        2 * cut[["end"]] - r_head[["end"]]
      )
    }
    lo <- 0.02
    if (!fits(lo)) {
      left <- c(left, i)
      next
    }
    hi <- 1
    for (k in seq_len(12)) {
      mid <- (lo + hi) / 2
      if (fits(mid)) lo <- mid else hi <- mid
    }
    if (!is.null(len_head)) len_head[i] <- len_head[i] * lo
    if (!is.null(len_fins)) len_fins[i] <- len_fins[i] * lo
  }
  if (!is.null(len_head)) x$length_head <- grid::unit(len_head, "mm")
  if (!is.null(len_fins)) x$length_fins <- grid::unit(len_fins, "mm")
  list(x = x, left = left)
}

#' Fit arrowheads to short arrows, and warn about arrows that still cannot
#' be drawn, then let ggarrow draw them
#'
#' Arrowheads are made smaller to fit short arrows unless
#' `options(ggdiagram.shrink_arrowheads = FALSE)`.
#' @param x an `arrow_path` grob marked by check_short_arrows()
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_arrow_check <- function(x) {
  short <- find_short_arrows(x)
  left <- short$which
  if (length(left) > 0 && isTRUE(getOption("ggdiagram.shrink_arrowheads", TRUE))) {
    fitted <- tryCatch(
      shrink_short_arrows(x, short),
      error = function(e) list(x = x, left = left)
    )
    x <- fitted$x
    left <- fitted$left
  }
  n <- length(left)
  if (is.list(the$short_arrows)) {
    # check_diagram() lists them instead
    the$short_arrows <- c(the$short_arrows, purrr::map(left, \(i) {
      j <- short$first[i]:short$last[i]
      c(mean(short$px[j]), mean(short$py[j]))
    }))
  } else if (n > 0) {
    cli::cli_warn(
      c(
        "{n} arrow{?s} {?is/are} too short for {?its/their} arrowheads and {?is/are} not drawn.",
        i = "Use a smaller {.arg arrowhead_length} (or {.fn set_default_arrowhead_length}), less {.arg resect}, or a larger figure."
      ),
      call = NULL,
      .frequency = "regularly",
      .frequency_id = "ggdiagram_short_arrows"
    )
  }
  NextMethod()
}

#' Replace the fill of each arrow grob with a fin-to-head gradient
#' @keywords internal
#' @noRd
gradient_arrows <- function(x, colors, stops, space = NULL) {
  if (inherits(x, "arrow_path")) {
    # The gradient is built at draw time (see makeContent method below),
    # because grid resolves a pattern's coordinates relative to the bounding
    # box of the shape it fills, which is known only after ggarrow has
    # turned the path into polygons.
    x$ggdiagram_gradient <- list(colors = colors, stops = stops, space = space)
    class(x) <- unique(c("ggdiagram_gradient_arrow", class(x)))
    return(x)
  }
  if (inherits(x, "gTree")) {
    x$children[] <- lapply(
      x$children,
      gradient_arrows,
      colors = colors,
      stops = stops,
      space = space
    )
  }
  x
}

#' Draw a ggarrow path with a fin-to-head gradient fill
#'
#' Lets ggarrow build the arrow polygons, then fills each arrow with a linear gradient from its first point to its last point. Grid places a pattern relative to the bounding box of the shape it fills, so the gradient's end points are given in npc of each arrow's bounding box. Stops are placed so that the color changes evenly along the visible shaft, from where the fins (or resection) end to where the arrowhead begins, leaving arrowheads and fins solid (see `path_gradient_stops()`).
#' @param x an `arrow_path` grob with a `ggdiagram_gradient` element
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_gradient_arrow <- function(x) {
  spec <- x$ggdiagram_gradient
  x <- NextMethod()
  if (length(x$children) != 1L || !inherits(x$children[[1]], "pathgrob")) {
    return(x)
  }
  poly <- x$children[[1]]
  len <- vctrs::field(x$id_rle, "length")
  id <- rep(seq_along(len), len)
  px <- grid::convertX(x$x, "mm", valueOnly = TRUE)
  py <- grid::convertY(x$y, "mm", valueOnly = TRUE)
  first <- match(unique(id), id)
  last <- length(id) + 1L - match(unique(id), rev(id))

  # bounding box of each arrow polygon, in mm
  qx <- grid::convertX(poly$x, "mm", valueOnly = TRUE)
  qy <- grid::convertY(poly$y, "mm", valueOnly = TRUE)
  path_len <- poly$pathId.lengths %||% length(qx)
  path_id <- rep(seq_along(path_len), path_len)
  n_path <- length(path_len)
  if (n_path > length(first)) {
    return(x)
  }

  gs <- expand_gradient(spec$colors, spec$stops, spec$space)
  to_npc <- function(v, r) {
    w <- r[2] - r[1]
    if (w > 0) (v - r[1]) / w else 0.5
  }
  poly$gp$fill <- lapply(seq_len(n_path), function(i) {
    rx <- range(qx[path_id == i])
    ry <- range(qy[path_id == i])
    idx <- first[i]:last[i]
    setback <- shaft_setbacks(x, i, first[i], last[i])
    gi <- path_gradient_stops(
      px[idx],
      py[idx],
      spec$colors,
      spec$stops,
      spec$space,
      start = setback[["start"]],
      end = setback[["end"]]
    ) %||%
      gs
    grid::linearGradient(
      colours = gi$colours,
      stops = gi$stops,
      x1 = to_npc(px[first[i]], rx),
      y1 = to_npc(py[first[i]], ry),
      x2 = to_npc(px[last[i]], rx),
      y2 = to_npc(py[last[i]], ry),
      default.units = "npc",
      extend = "pad",
      group = FALSE
    )
  })
  if (n_path == 1L) {
    poly$gp$fill <- poly$gp$fill[[1]]
  }
  grid::setChildren(x, grid::gList(poly))
}

#' Arrows and paths with a color gradient
#'
#' Like [geom_arrow_segment_gradient()], but for [ggarrow::geom_arrow()], which draws paths and curves. The gradient runs in a straight line from each path's first point (fin) to its last point (head), with its stops placed so that the color changes evenly along the length of the shaft, leaving arrowheads and fins solid. Paths that double back on themselves (e.g., arcs of more than 180 degrees) are colored only approximately.
#'
#' @section Acknowledgments:
#' The idea of drawing color gradients along arrows was inspired by [ggforce::geom_link()] by Thomas Lin Pedersen. Sampling gradients in a perceptual color space was inspired by Matt DesLauriers' post [Perceptually Smooth Multi-Color Linear Gradients](https://observablehq.com/@mattdesl/perceptually-smooth-multi-color-linear-gradients).
#'
#' @inheritParams ggarrow::geom_arrow
#' @inheritParams geom_arrow_segment_gradient
#' @return A ggplot2 layer
#' @export
#' @examples
#' d <- data.frame(x = c(0, 1, 2), y = c(0, 1, 0))
#' ggplot2::ggplot(d) +
#'   geom_arrow_gradient(
#'     ggplot2::aes(x, y),
#'     gradient = c("#DEEFEC", "#a41e35"),
#'     linewidth = 6,
#'     stroke_colour = NA
#'   )
geom_arrow_gradient <- function(
  mapping = NULL,
  data = NULL,
  stat = "identity",
  position = "identity",
  ...,
  gradient = c("white", "black"),
  stops = NULL,
  space = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  l <- ggarrow::geom_arrow(
    mapping = mapping,
    data = data,
    stat = stat,
    position = position,
    ...,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes
  )
  l$geom <- GeomArrowGradient
  l$geom_params$gradient <- gradient
  l$geom_params$stops <- stops
  l$geom_params$space <- space
  l
}

#' @keywords internal
#' @noRd
GeomArrowGradient <- ggplot2::ggproto(
  "GeomArrowGradient",
  ggarrow::GeomArrow,
  # ggplot2 only passes parameters named in draw_panel's formals, so they are
  # spelled out here (same as ggarrow::GeomArrow) rather than using `...`
  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    lineend = "butt",
    linejoin = "round",
    linemitre = 10,
    na.rm = FALSE,
    arrow = list(head = ggarrow::arrow_head_wings(), fins = NULL, mid = NULL),
    length = list(head = 4, fins = 4, mid = 4),
    justify = 0,
    force_arrow = FALSE,
    mid_place = 0.5,
    sep = 0,
    resect = list(head = 0, fins = 0),
    distort = NULL,
    gradient = NULL,
    stops = NULL,
    space = NULL,
    label_ends = NULL,
    page_bend = NULL,
    mark = NULL
  ) {
    # ggdiagram's own waves; ggarrow draws the others
    wave <- read_wave(distort)
    grob <- ggplot2::ggproto_parent(ggarrow::GeomArrow, self)$draw_panel(
      data,
      panel_params,
      coord,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      na.rm = na.rm,
      arrow = arrow,
      length = length,
      justify = justify,
      force_arrow = force_arrow,
      mid_place = mid_place,
      sep = sep,
      resect = resect,
      distort = if (is.null(wave) && !identical(is.na(distort), TRUE)) distort
    )
    grob <- label_end_resect(grob, label_ends, panel_params, coord, page_bend)
    if (length(gradient) > 1L) {
      grob <- gradient_arrows(
        grob,
        gradient,
        stops %||% seq(0, 1, length.out = length(gradient)),
        space
      )
    }
    # outermost, so arrowheads are fitted before the gradient is placed
    mark_lines(wave_lines(check_short_arrows(grob), wave), mark) |>
      page_bend_grob(page_bend)
  }
)

#' The geom ggdiagram draws paths and curves with: ggarrow's, with a
#' gradient when one is specified, and a warning when arrows are too short
#' for their arrowheads (check_short_arrows())
#' @keywords internal
#' @noRd
geom_arrow_maybe_gradient <- function(..., gradient = NULL, mark = NULL) {
  l <- geom_arrow_gradient(
    ...,
    gradient = if (length(gradient) > 1L) gradient
  )
  l$geom_params$mark <- mark
  l
}

# Connector colors ----

#' Color used for one end of a connector: color, else fill, else black
#' @keywords internal
#' @noRd
connect_end_color <- function(x, n) {
  get_chr <- function(prop) {
    v <- if (S7::prop_exists(x, prop)) {
      as.character(S7::prop(x, prop))
    } else {
      character(0)
    }
    if (length(v) == 0L) NA_character_ else v
  }
  # a label's `color` is its text and its `fill` a background (white by
  # default), so a label gives the line around its box (`label.color`), or
  # black
  if (S7::S7_inherits(x, ob_label)) {
    col <- rep_len(get_chr("label.color"), n)
    return(dplyr::if_else(!is.na(col), col, "black"))
  }
  col <- rep_len(get_chr("color"), n)
  fill <- rep_len(get_chr("fill"), n)
  dplyr::if_else(!is.na(col), col, dplyr::if_else(!is.na(fill), fill, "black"))
}

#' Default color or gradient for connectors
#'
#' If the `from` and `to` objects have different colors, the connector gets a gradient from the `from` color to the `to` color. Otherwise it gets the common color. The color of each object is its `color`, or its `fill` if `color` is `NA`, or black if both are `NA`.
#' Nothing is changed if the user specified `color`, `gradient`, or a style with a color.
#' @keywords internal
#' @noRd
connect_default_gradient <- function(s, from, to, color_given, style, dots) {
  if (color_given || "gradient" %in% names(dots)) {
    return(s)
  }
  if (S7::S7_inherits(style, ob_style) && length(style@color) > 0L) {
    return(s)
  }
  if (
    !S7::S7_inherits(s, has_style) ||
      !S7::prop_exists(s, "gradient") ||
      !S7::S7_inherits(from, has_style) ||
      !S7::S7_inherits(to, has_style)
  ) {
    return(s)
  }
  n <- s@length
  from_color <- connect_end_color(from, n)
  to_color <- connect_end_color(to, n)
  same <- from_color == to_color
  s@color <- from_color
  if (!all(same)) {
    s@gradient <- purrr::map(seq_len(n), \(i) {
      if (same[i]) character(0) else c(from_color[i], to_color[i])
    })
  }
  s
}

#' The color a label was given, before it takes the style of its line
#' @param label the `label` argument of a line
#' @returns a character vector, empty if the label has no color of its own
#' @keywords internal
#' @noRd
label_own_color <- function(label) {
  if (S7::S7_inherits(label, ob_label)) {
    as.character(label@color)
  } else {
    character(0)
  }
}

#' Give the labels of lines the colors of their lines
#'
#' On a line with a gradient, a label takes the gradient's color at its
#' position, as marks do (see [mark_ticks()]). A label that has a color of
#' its own keeps it; `NA` among other colors is not a color of its own.
#' @param label the lines' label, an [`ob_label`] (anything else is returned
#'   as it is)
#' @param own the color the label was given (label_own_color())
#' @param color,gradient the colors and gradients of the lines
#' @param n the number of lines
#' @keywords internal
#' @noRd
label_line_color <- function(label, own, color, gradient, n) {
  if (!S7::S7_inherits(label, ob_label) || (length(own) > 0 && all(is.na(own)))) {
    return(label)
  }
  k <- label@length
  if (k == 0 || n == 0 || (length(own) > 0 && !anyNA(own))) {
    return(label)
  }
  i <- rep_len(seq_len(n), k)
  line_color <- if (length(color) == 0) {
    rep(NA_character_, k)
  } else {
    rep_len(as.character(color), n)[i]
  }
  if (any(lengths(gradient) > 1)) {
    gradient <- rep_len(gradient, n)[i]
    position <- label@position
    position[is.na(position)] <- 0.5
    position <- rep_len(if (length(position) == 0) 0.5 else position, k)
    space <- getOption("ggdiagram.gradient_space", "oklab")
    for (l in which(lengths(gradient) > 1)) {
      g <- gradient[[l]]
      line_color[l] <- gradient_colours_at(
        g,
        seq(0, 1, length.out = length(g)),
        position[l],
        space
      )
    }
  }
  if (length(own) > 0) {
    own <- rep_len(own, k)
    line_color <- ifelse(is.na(own), line_color, own)
  }
  if (all(is.na(line_color))) {
    return(label)
  }
  label@color <- one_if_same(line_color)
  label
}

#' Give the labels of a connector its color, once the default color or
#' gradient has been set (connect_default_gradient())
#' @param s a connector
#' @param label the label as it was given
#' @keywords internal
#' @noRd
connect_label_color <- function(s, label) {
  if (S7::S7_inherits(s, has_style) && S7::prop_exists(s, "gradient")) {
    s@label <- label_line_color(
      s@label,
      label_own_color(label),
      s@color,
      s@gradient,
      s@length
    )
  }
  s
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
