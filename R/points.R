pt_styles <- c("alpha", "color", "fill", "shape", "size", "stroke")

pr_place <- S7::new_property(S7::class_function, getter = function(self) {
  \(from, where = "right", sep = 1, ...) {
    place(x = self, from = from, where = where, sep = sep, ...)
  }
})

pt_props <- list(
  # Primary ----
  primary = list(
    x = S7::new_property(class = S7::class_numeric, default = 0),
    y = S7::new_property(class = S7::class_numeric, default = 0)
  ),
  styles = ob_style@properties[pt_styles],
  # Derived ----
  derived = list(
    auto_label = S7::new_property(getter = function(self) {
      label_object(self)
    }),
    bounding_box = S7::new_property(getter = function(self) {
      ob_rectangle(
        fill = NA,
        southwest = ob_point(x = min(self@x), y = min(self@y)),
        northeast = ob_point(x = max(self@x), y = max(self@y))
      )
    }),
    centroid = S7::new_property(getter = function(self) {
      ob_point(mean(self@x), mean(self@y), style = self[1]@style)
    }),
    length = S7::new_property(
      getter = function(self) {
        nrow(self@tibble)
      }
    ),
    r = S7::new_property(
      getter = function(self) {
        sqrt(self@x^2 + self@y^2)
      },
      setter = function(self, value) {
        set_props(
          self,
          x = cos(self@theta) * value,
          y = sin(self@theta) * value
        )
      }
    ),
    theta = S7::new_property(
      getter = function(self) {
        radian(radian = atan2(self@y, self@x))
      },
      setter = function(self, value) {
        set_props(self, x = cos(value) * self@r, y = sin(value) * self@r)
      }
    ),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(pt_styles, prop, object = self) |>
          `names<-`(pt_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% pt_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      d <- list(
        x = self@x,
        y = self@y,
        alpha = self@alpha,
        color = self@color,
        fill = self@fill,
        shape = self@shape,
        size = self@size,
        stroke = self@stroke,
        id = self@id
      )
      shape_tibble(d)
    }),
    xy = S7::new_property(
      getter = function(self) {
        cbind(x = self@x, y = self@y)
      }
    )
  ),
  # Functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    label = S7::new_property(S7::class_function, getter = function(self) {
      \(label = NULL, accuracy = 0.1, ...) {
        if (is.null(label)) {
          label = label_object(self, accuracy)
        }
        if (is.numeric(label) && !S7::S7_inherits(label)) {
          if (rlang::is_integerish(label)) {
            label <- signs::signs(label)
          } else {
            label = signs::signs(
              label,
              accuracy = accuracy,
              trim_leading_zeros = TRUE
            )
          }
        }
        ob_label(center = self, label = label, ...)
      }
    }),
    place = pr_place
  ),
  info = list(
    aesthetics = S7::new_property(getter = function(self) {
      class_aesthetics_list(
        geom = ggplot2::geom_point,
        mappable_bare = character(0),
        mappable_identity = c(
          "shape",
          "color",
          "size",
          "fill",
          "alpha",
          "stroke"
        ),
        not_mappable = character(0),
        required_aes = c("x", "y"),
        omit_names = "group",
        inherit.aes = FALSE,
        style = pt_styles
      )
    })
  )
)

# ob_point----

#' ob_point
#'
#' Points are specified with x and y coordinates.
#' @export
#' @param x Vector of coordinates on the x-axis (also can take a tibble/data.frame or 2-column matrix as input.)
#' @param y Vector of coordinates on the y-axis
#' @param r Radius = Distance from the origin to the ob_point
#' @param theta Angle of the vector from the origin to the [`ob_point`]
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to `style`
#' @prop auto_label Gets x and y coordinates and makes a label `"(x,y)"`
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggplot2::geom_point`.
#' @prop length The number of points in the ob_point object
#' @param style Gets and sets the styles associated with points
#' @prop tibble Gets a [`tibble::tibble`] containing parameters and styles used by [`ggplot2::geom_point`].
#' @prop xy Gets a 2-column matrix of the x and y coordinates of the ob_point object.
#' @prop centroid ob_point at the average of the x and y values
#' @prop bounding_box ob_rectangle that contains all the points in the object
#' @prop place function to place point in relation to other objects
#' @prop label function to create ob_label for points in the object
#' @prop aesthetics returns class_aesthetics for ob_point
#' @inherit ob_style params
#' @export
#' @returns ob_point object
#' @examples
#' ggdiagram(theme = ggplot2::theme_minimal) +
#'   ob_point(x = -1:1, y = -1:1, color = "red") +
#'   ob_polar(theta = degree(seq(0, 330, 30)), r = 2, color = "blue")
#' @template properties
ob_point <- S7::new_class(
  name = "ob_point",
  package = "ggdiagram",
  parent = xy,
  properties = rlang::list2(
    !!!pt_props$primary,
    !!!pt_props$styles,
    !!!pt_props$derived,
    !!!pt_props$funs,
    !!!pt_props$info
  ),
  constructor = function(
    x = 0,
    y = 0,
    alpha = numeric(0),
    color = character(0),
    fill = character(0),
    shape = numeric(0),
    size = numeric(0),
    stroke = numeric(0),
    style = S7::class_missing,
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, pt_styles)
    id <- as.character(id)

    if (inherits(x, "data.frame")) {
      return(rlang::inject(ob_point(!!!get_non_empty_list(x))))
    }

    if (is.character(x) || is.character(y)) {
      cli::cli_abort(c(
        "{.arg x} and {.arg y} must be numbers, not text.",
        i = "For a category on a plot's axis, use {.fn category_at}."
      ))
    }

    if (inherits(x, "matrix")) {
      if (ncol(x) == 2) {
        y <- x[, 2]
        x <- x[, 1]
        # return(ob_point(x[,1], x[,2]))
      } else {
        cli::cli_abort("The input matrix must have 2 columns, not {ncol(x)}.")
      }
    }

    args <- list(
      alpha = alpha,
      color = color,
      fill = fill,
      shape = shape,
      size = size,
      stroke = stroke,
      id = id
    )

    if (
      (identical(style, S7::class_missing) || identical(style, empty_style())) &&
        ...length() == 0L
    ) {
      # Fast path: equivalent to the style handling below without building
      # ob_style objects (an empty style adds nothing). ob_style() converts
      # colors to character.
      non_empty_list <- get_non_empty_list(args)
      for (cl in intersect(c("color", "fill"), names(non_empty_list))) {
        non_empty_list[[cl]] <- as.character(non_empty_list[[cl]])
      }
      fast <- fast_ob_point(x, y, non_empty_list, args)
      if (!is.null(fast)) {
        return(fast)
      }
    }

    p_style <- style +
      ob_style(
        alpha = alpha,
        color = color,
        fill = fill,
        shape = shape,
        size = size,
        stroke = stroke,
        id = id
      ) +
      ob_style(...)

    non_empty_list <- get_non_empty_props(p_style)

    fast <- fast_ob_point(x, y, non_empty_list, args)
    if (!is.null(fast)) {
      return(fast)
    }

    d <- tibble::tibble(x = x, y = y)
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    o <- S7::new_object(
      S7::S7_object(),
      x = d$x,
      y = d$y,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      fill = d[["fill"]] %||% fill,
      shape = d[["shape"]] %||% shape,
      size = d[["size"]] %||% size,
      stroke = d[["stroke"]] %||% stroke,
      id = d[["id"]] %||% id
    )
    # (slice_one_point() sets only some of the properties of a copy, so a point
    # with a style cannot be the template)
    if (length(non_empty_list) == 0) {
      fast_set_template(ob_point, o)
    }
    o
  }
)

# Builds an ob_point from a template, mirroring the tibble recycling in the
# ob_point constructor: x, y, and the non-empty style values are recycled
# to a common size, and empty point styles are stored as given (`args`).
# Returns NULL when the inputs need the regular constructor.
#' @keywords internal
#' @noRd
fast_ob_point <- function(x, y, non_empty_list, args) {
  v <- c(list(x = x, y = y), non_empty_list)
  for (i in seq_along(v)) {
    if (!is.null(attributes(v[[i]])) || is.object(v[[i]])) {
      return(NULL)
    }
  }
  sizes <- lengths(v)
  if (!sizes_compatible(sizes)) {
    return(NULL)
  }
  n <- if (any(sizes != 1L)) sizes[sizes != 1L][1] else 1L
  for (i in seq_along(v)) {
    if (sizes[i] != n) {
      v[[i]] <- rep_len(v[[i]], n)
    }
  }
  vals <- list(x = v[["x"]], y = v[["y"]])
  for (nm in names(args)) {
    vals[[nm]] <- v[[nm]] %||% args[[nm]]
    if (is.null(vals[[nm]])) {
      return(NULL)
    }
  }
  fast_new(ob_point, vals)
}


# ob_polar point class ----
#' ob_polar
#'
#' Polar points are ordinary points but are specified with an angle (theta) and a radial distance (r)
#' @rdname ob_point
#' @export
ob_polar <- S7::new_class(
  name = "ob_polar",
  parent = ob_point,
  package = "ggdiagram",
  constructor = function(
    theta = S7::class_missing,
    r = numeric(0),
    alpha = numeric(0),
    color = character(0),
    fill = character(0),
    shape = numeric(0),
    size = numeric(0),
    stroke = numeric(0),
    style = S7::class_missing,
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, pt_styles)
    id <- as.character(id)

    if (length(r) == 0) {
      r <- 1
    }
    if (length(theta) == 0) {
      theta <- degree(0)
    }
    if (is.character(theta)) {
      theta <- degree(theta)
    }

    p <- ob_point(
      x = cos(theta) * r,
      y = sin(theta) * r,
      alpha = alpha,
      color = color,
      fill = fill,
      shape = shape,
      size = size,
      stroke = stroke,
      style = style,
      id = id,
      ...
    )

    S7::new_object(p)
  }
)


S7::method(str, ob_point) <- function(
  object,
  nest.lev = 0,
  additional = TRUE,
  omit = omit_props(object, include = c("x", "y")),
  ...
) {
  str_properties(
    object,
    omit = omit,
    nest.lev = nest.lev,
    additional = additional
  )
}

S7::method(str, ob_polar) <- function(
  object,
  nest.lev = 0,
  additional = TRUE,
  omit = omit_props(object, include = c("x", "y", "r", 'theta')),
  ...
) {
  str_properties(
    object,
    omit = omit,
    nest.lev = nest.lev,
    additional = additional
  )
}

S7::method(get_tibble, ob_point) <- function(x) {
  x@tibble
}

S7::method(get_tibble_defaults, ob_point) <- function(x) {
  sp <- ob_style(
    alpha = replace_na(ggplot2::GeomPoint$default_aes$alpha, 1),
    color = ink_or(ggplot2::GeomPoint$default_aes$colour),
    fill = geom_default_fill(ggplot2::GeomPoint),
    shape = replace_na(ggplot2::GeomPoint$default_aes$shape, 19),
    size = replace_na(ggplot2::GeomPoint$default_aes$size, 2),
    stroke = replace_na(ggplot2::GeomPoint$default_aes$stroke, 0.5)
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x", "y"))
}

#' Convert hjust and vjust parameters from polar coordinates
#'
#' This function is how [`ob_label`]'s `vjust` and
#' `hjust` values are recalculated automatically when the `polar_just` parameter is specified.
#' @param x angle. Can be a named direction (e.g., "north"), number (in degrees), [`degree`], [`radian`], or [`turn`]
#' @param multiplier distance
#' @param axis vertical (v) or horizontal (h)
#' @export
#' @returns ob_angle object
#' @examples
#' a <- "northwest"
#' polar2just(a, axis = "h")
#' polar2just(a, axis = "v")
polar2just <- S7::new_generic(
  name = "polar2just",
  dispatch_args = "x",
  fun = function(x, multiplier = NULL, axis = c("h", "v")) {
    S7::S7_dispatch()
  }
)
S7::method(polar2just, S7::class_numeric) <- function(
  x,
  multiplier = NULL,
  axis = c("h", "v")
) {
  if (length(multiplier) == 0 || is.null(multiplier)) {
    multiplier <- 1.2
  }
  axis <- rlang::arg_match(axis, error_call = rlang::caller_env())
  if (axis == "h") {
    (((cos(x + pi) + 1) / 2) - 0.5) * multiplier + 0.5
  } else {
    (((sin(x + pi) + 1) / 2) - 0.5) * multiplier + 0.5
  }
}

S7::method(polar2just, S7::class_character) <- function(
  x,
  multiplier = NULL,
  axis = c("h", "v")
) {
  x <- degree(x)
  polar2just(x@radian, multiplier, axis)
}

S7::method(polar2just, ob_angle) <- function(
  x,
  multiplier = NULL,
  axis = c("h", "v")
) {
  polar2just(x@radian, multiplier, axis)
}

S7::method(polar2just, ob_point) <- function(
  x,
  multiplier = NULL,
  axis = c("h", "v")
) {
  if (length(multiplier) == 0 || is.null(multiplier)) {
    multiplier <- x@r
  }
  polar2just(x@theta, multiplier, axis)
}

S7::method(polar2just, ob_polar) <- function(
  x,
  multiplier = NULL,
  axis = c("h", "v")
) {
  if (length(multiplier) == 0 || is.null(multiplier)) {
    multiplier <- x@r
  }
  polar2just(x@theta, multiplier, axis)
}

S7::method(`==`, list(ob_point, ob_point)) <- function(e1, e2) {
  (e1@x == e2@x) & (e1@y == e2@y) # nocov
}


# arithmetic ----

#' The ids of the result of arithmetic on two sets of points
#'
#' The ids of the left-hand points when there is one for each result, else
#' those of the right-hand points, else none. So `p + ob_point(1, 1)` and
#' `ob_point(1, 1) + p` both keep the ids of `p`.
#' @keywords internal
#' @noRd
point_ids <- function(e1, e2, n) {
  if (length(e1@id) == n) {
    e1@id
  } else if (length(e2@id) == n) {
    e2@id
  } else {
    character(0)
  }
}
#' Point `p` with `e1`'s style beneath its own: what `p@style <- e1@style +
#' p@style` gives, without making styles. Point styles have no getters or
#' validators, and ob_point() no validator, so each style property empty in
#' `p` takes `e1`'s value; colors become plain text, as in ob_style().
#' @keywords internal
#' @noRd
point_style_under <- function(p, e1) {
  if (!stores_point_style(p) || !stores_point_style(e1)) {
    p@style <- e1@style + p@style
    return(p)
  }
  for (nm in pt_styles) {
    v <- attr(p, nm, exact = TRUE)
    if (length(v) == 0) {
      v <- attr(e1, nm, exact = TRUE)
      if (length(v) == 0) {
        next
      }
    }
    if (nm %in% c("color", "fill")) {
      v <- as.character(v)
    }
    attr(p, nm) <- v
  }
  p
}

#' Whether a point is an `ob_point` or `ob_polar`, and of no class made from one
#' @keywords internal
#' @noRd
stores_point_style <- function(p) {
  cl <- class(p)
  identical(cl, point_class_attr) || identical(cl, c("ggdiagram::ob_polar", point_class_attr))
}

point_class_attr <- c("ggdiagram::ob_point", "ggdiagram::xy", "ggdiagram::shape", "ggdiagram::has_style", "S7_object")

purrr::walk(list(base::`+`, `-`, `*`, `/`, `^`), \(operator) {
  # method<- replaces this binding; keep operator callable in the methods.
  generic <- operator

  # nocov start
  S7::method(generic, list(ob_point, ob_point)) <- function(e1, e2) {
    x <- operator(e1@x, e2@x)
    y <- operator(e1@y, e2@y)
    e2 <- S7::set_props(e2, x = x, y = y, id = point_ids(e1, e2, length(x)))
    point_style_under(e2, e1)
  } # nocov end

  S7::method(generic, list(ob_point, S7::class_numeric)) <- function(e1, e2) {
    # nocov start
    e1@x <- operator(e1@x, e2)
    e1@y <- operator(e1@y, e2)
    e1
    # nocov end
  }
  S7::method(generic, list(S7::class_numeric, ob_point)) <- function(e1, e2) {
    # nocov start
    e2@x <- operator(e1, e2@x)
    e2@y <- operator(e1, e2@y)
    e2
    # nocov end
  }
})

S7::method(midpoint, list(ob_point, ob_point)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  p <- x + ((y - x) * position)
  s <- rlang::list2(...)
  rlang::inject(set_props(p, !!!s))
}

S7::method(`%*%`, list(ob_point, ob_point)) <- function(x, y) {
  # nocov start
  x@xy %*% t(y@xy)
  # nocov end
}

# Perpendicular ----

#' Find point perpendicular to 2 points
#'
#' @name perpendicular_point
#' @param e1 first ob_point
#' @param e2 second ob_point
#' @examples
#' x <- ob_point(0,0)
#' y <- ob_point(1,1)
#' # Find point perpendicular to x and y going vertically first
#' x %|-% y
#' # Find point perpendicular to x and y going horizontally first
#' x %-|% y
NULL

#' @name perpendicular_vertical
#' @rdname perpendicular_point
#' @aliases %|-%
#' @export
#' @returns ob_point object
`%|-%` <- S7::new_generic("%|-%", c("e1", "e2"), fun = function(e1, e2) {
  S7::S7_dispatch()
})

S7::method(`%|-%`, list(ob_point, ob_point)) <- function(e1, e2) {
  e2@x <- e1@x
  e2
}


#' @name perpendicular_horizontal
#' @rdname perpendicular_point
#' @aliases %-|%
#' @export
#' @returns ob_point object
`%-|%` <- S7::new_generic("%-|%", c("e1", "e2"), fun = function(e1, e2) {
  S7::S7_dispatch()
})

S7::method(`%-|%`, list(ob_point, ob_point)) <- function(e1, e2) {
  e2@y <- e1@y
  e2
}

#' Coordinates as text (e.g., "(1,2.5)"): whole numbers if all are whole,
#' otherwise rounded to `accuracy`
#' @keywords internal
#' @noRd
coordinate_text <- function(x, y, accuracy = 0.1, trim_leading_zeros = FALSE) {
  number <- function(v) {
    if (length(v) == 0) {
      character(0)
    } else if (rlang::is_integerish(v)) {
      signs::signs(v)
    } else {
      signs::signs(
        v,
        accuracy = accuracy,
        trim_leading_zeros = trim_leading_zeros
      )
    }
  }
  paste0("(", number(x), ",", number(y), ")", recycle0 = TRUE)
}

S7::method(label_object, ob_point) <- function(object, accuracy = 0.1) {
  coordinate_text(
    object@x,
    object@y,
    accuracy = accuracy,
    trim_leading_zeros = TRUE
  )
}


S7::method(`[`, ob_point) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  one <- slice_one(x, i)
  if (!is.null(one)) {
    return(one)
  }
  d <- slice_styles(x@tibble, i)

  if (nrow(d) == 0) {
    ob_point(double(0), double(0))
  } else {
    data2shape(d, ob_point)
  }
}

#' @export
`[<-.ggdiagram::ob_point` <- function(x, i, value) {
  i <- character_index(i, x@id)
  d <- assign_data(x, i, value)
  data2shape(d, ob_point)
}

# Place ----

S7::method(place, list(ob_point, ob_point)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  move_points(x, from + ob_polar(degree(where), sep))
}

#' Points moved to other places, with their styles and ids
#'
#' Several points can go to one place, and one point to several.
#' @param x,p `ob_point` objects: the points, and their places
#' @keywords internal
#' @noRd
move_points <- function(x, p) {
  n <- max(x@length, p@length)
  x@x <- rep_len(p@x, n)
  x@y <- rep_len(p@y, n)
  x
}

point_or_list <- S7::new_union(ob_point, S7::class_list)

# Nudge ----

S7::method(
  nudge,
  list(ob_point, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  object + ob_point(x, y)
}

S7::method(
  nudge,
  list(ob_point, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  object + ob_point(x, 0)
}

S7::method(
  nudge,
  list(ob_point, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  object + ob_point(0, y)
}

S7::method(
  nudge,
  list(ob_point, ob_point, S7::class_missing)
) <- function(object, x, y, ...) {
  object + x
}

S7::method(ob_array, ob_point) <- function(
  x,
  k = 2,
  sep = 1,
  where = "east",
  ...,
  anchor = "center"
) {
  s <- seq(0, sep * (k - 1), sep)
  px <- cos(degree(where)) * s
  py <- sin(degree(where)) * s
  p <- ob_point(px, py)
  bb <- p@bounding_box
  if (anchor == "center") {
    p_anchor <- bb@center
  } else {
    p_anchor <- bb@point_at(anchor)
  }
  ob_point((p - p_anchor + x)@xy, style = x@style, ...)
}


S7::method(ob_covariance, list(ob_point, ob_point)) <- function(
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
    covariance_pairs(x, y, bend, theta, where, looseness),
    \(xx, yy, bb, th, wh, lo) {
      if (is.null(wh)) {
        d_xy <- yy - xx
        x_angle <- d_xy@theta + th
        y_angle <- d_xy@theta + degree(180) - th
      } else {
        x_angle <- wh
        y_angle <- degree(180) - wh
      }
      s <- xx
      e <- yy
      m_dist <- lo * (s - e)@r / 2

      bind(c(
        s,
        rotate(
          xx + ob_polar(theta = x_angle, r = m_dist),
          theta = bb,
          origin = s
        ),
        rotate(
          yy + ob_polar(theta = y_angle, r = m_dist),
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

S7::method(unique, ob_point) <- function(x, incomparables = FALSE, ...) {
  d <- x@tibble |>
    unique()
  if (nrow(d) == 0L) {
    ob_point(double(0), double(0))
  } else {
    data2shape(d, S7::S7_class(x))
  }
}
