bz_styles <- c(
  "alpha",
  "arrow_head",
  "arrow_fins",
  "arrowhead_length",
  "distort",
  "force_arrow",
  "gradient",
  "length_head",
  "length_fins",
  "color",
  "fill",
  "lineend",
  "linejoin",
  "linewidth",
  "linewidth_fins",
  "linewidth_head",
  "linetype",
  "mark",
  "n",
  "resect",
  "resect_fins",
  "resect_head",
  "stroke_color",
  "stroke_width"
)


# The points where Bezier curves cross x = value or y = value. Returns one
# ob_point with every crossing: curve by curve, value by value, in order along
# each curve. It is empty when nothing crosses, as intersection() is.
bezier_point_at <- function(object, value, axis = c("x", "y"), call = rlang::caller_env()) {
  axis <- rlang::arg_match(axis, error_call = call)
  if (!is.numeric(value)) {
    cli::cli_abort("{.arg {axis}} must be numeric, not {.obj_type_friendly {value}}.", call = call)
  }
  j <- if (axis == "x") 1 else 2
  value <- value[!is.na(value)]
  t_grid <- seq(0, 1, length.out = 1001)
  xy <- purrr::map(object@p, \(p) {
    cp <- p@xy
    purrr::map(value, \(v) {
      f <- \(t) bezier::bezier(t, p = cp)[, j] - v
      ft <- f(t_grid)
      # grid points on the line, then sign changes solved between grid points
      bracket <- which(ft[-length(ft)] * ft[-1] < 0)
      roots <- purrr::map_dbl(bracket, \(i) {
        stats::uniroot(f, t_grid[c(i, i + 1)], tol = 1e-12)$root
      })
      tt <- sort(c(t_grid[ft == 0], roots))
      if (length(tt) == 0) {
        return(NULL)
      }
      m <- bezier::bezier(tt, p = cp)
      m[, j] <- v
      m
    })
  }) |>
    purrr::list_flatten() |>
    purrr::compact()
  if (length(xy) == 0) {
    return(ob_point(numeric(0), numeric(0)))
  }
  m <- do.call(rbind, xy)
  ob_point(m[, 1], m[, 2])
}

bz_props <- list(
  # primary ----
  primary = list(
    p = path_props$primary$p
  ),
  extra = list(
    label = label_or_character_or_angle,
    label_sloped = pr_label_sloped
  ),
  styles = ob_style@properties[bz_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- get_tibble(self) |>
        tidyr::unnest(p_unnest) |>
        dplyr::summarise(
          xmin = min(x),
          xmax = max(x),
          ymin = min(y),
          ymax = max(y)
        )

      ob_rectangle(
        fill = NA,
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    length = S7::new_property(
      getter = function(self) {
        length(self@p)
      }
    ),
    path = S7::new_property(getter = function(self) {
      get_tibble_defaults(self) |>
        dplyr::rename(p = p_unnest) |>
        dplyr::mutate(p = purrr::map(p, ob_point)) |>
        data2shape(ob_path)
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(bz_styles, prop, object = self) |>
          `names<-`(bz_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% bz_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      p <- self@p
      d <- list(
        p = p,
        group = seq_len(self@length),
        alpha = self@alpha,
        arrow_head = self@arrow_head,
        arrow_fins = self@arrow_fins,
        arrowhead_length = self@arrowhead_length,
        distort = self@distort,
        force_arrow = self@force_arrow,
        gradient = self@gradient,
        length_head = self@length_head,
        length_fins = self@length_fins,
        color = self@color,
        fill = self@fill,
        lineend = self@lineend,
        linejoin = self@linejoin,
        linewidth = self@linewidth,
        linewidth_fins = self@linewidth_fins,
        linewidth_head = self@linewidth_head,
        linetype = self@linetype,
        mark = self@mark,
        n = self@n,
        resect = self@resect,
        resect_fins = self@resect_fins,
        resect_head = self@resect_head,
        stroke_color = self@stroke_color,
        stroke_width = self@stroke_width,
        id = self@id,
        from_label = self@from_label,
        to_label = self@to_label
      )
      shape_tibble(d)
    })
  ),
  # functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    midpoint = S7::new_property(S7::class_function, getter = function(self) {
      \(position = 0.5, ...) {
        midpoint(self, position = position, ...)
      }
    }),
    point_at_x = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(x = 0, ...) {
          bezier_point_at(self, x, axis = "x")
        }
      }
    ),
    point_at_y = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(y = 0, ...) {
          bezier_point_at(self, y, axis = "y")
        }
      }
    ),
    set_label_x = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, x = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_bezier} object does not have a label.")
          }
          if (is.null(x)) {
            if (is.null(position)) {
              x <- self[1]@label@center@x
            } else {
              x <- self[1]@midpoint(position)@x
            }
          }
          lc <- map2_ob(self, x, \(s, xx) {
            pp <- s@point_at_x(xx)
            if (pp@length == 0) {
              pp <- ob_point(NA_real_, NA_real_)
            }
            pp[1]
          })

          self@label_sloped = FALSE
          # (not `NA`, with which it would be moved when it is drawn)
          self@label@position = 0.5
          self@label@center <- lc
          self
        }
      }
    ),
    set_label_y = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, y = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_bezier} object does not have a label.")
          }
          if (is.null(y)) {
            if (is.null(position)) {
              y <- self[1]@label@center@y
            } else {
              y <- self[1]@midpoint(position)@y
            }
          }

          lc <- map2_ob(self, y, \(s, yy) {
            pp <- s@point_at_y(yy)
            if (pp@length == 0) {
              pp <- ob_point(NA_real_, NA_real_)
            }
            pp[1]
          })

          self@label_sloped = FALSE
          # (not `NA`, with which it would be moved when it is drawn)
          self@label@position = 0.5
          self@label@center <- lc

          self
        }
      }
    )
  ),
  # info ----
  info = list(
    aesthetics = S7::new_property(
      getter = function(self) {
        class_aesthetics_list(
          geom = geom_arrow_maybe_gradient,
          mappable_bare = character(0),
          mappable_identity = c(
            "color",
            "linewidth",
            "linetype",
            "alpha"
          ),
          not_mappable = c(
            "n",
            "lineend",
            "linejoin",
            "arrow_head",
            "arrow_fins",
            "distort",
            "force_arrow",
            "length",
            "length_head",
            "length_fins",
            "length_mid",
            "resect",
            "resect_fins",
            "resect_head",
            "gradient",
            "mark",
            "linemitre"
          ),
          required_aes = c(
            "x",
            "y",
            "group"
          ),
          omit_names = c(
            "linejoin",
            "rule",
            "label",
            "label_sloped",
            "id"
          ),
          inherit.aes = FALSE,
          style = bz_styles
        )
      }
    )
  )
)

# ob_bezier----

#' The ob_bezier (i.e., bezier curve) class
#'
#' The ob_bezier is specified with an ob_point object that contains at least 2 points, the start and the end. Such a "curve" would actually be a straight line segment. If three points are specified, the middle point is a control point, and a quadratic bezier curve will result. Higher-order bezier curves can be created by having more control points in the middle.
#'
#' If you wish to specify multiple bezier curves, you must supply a list of ob_point objects. When plotted, the ob_bezier function uses the bezier::bezier function to create the point coordinates of the curve and the ggarrow::geom_arrow function to create the geom.
#' @export
#' @returns ob_bezier object
#' @param p [`ob_point`] or list of [`ob_point`] objects
#' @param label A character, angle, or label object
#' @param label_sloped A logical value indicating whether the label should be sloped with the curve
#' @param from_label,to_label the [`ob_label`] objects the connectors start and end at, if any (one for all, one for each, or a list with `NULL` for those whose end is not at a label). When the plot is drawn, those ends are cut back to the edge of the label's box, which has no size until then. [connect()] sets them for connectors between labels.
#' @param fill Stored with the curve but not drawn: ggarrow arrows have no fill. (In [ob_arc], `fill` colors wedges and circular segments.)
#' @inherit ob_style params
#' @param style Gets and sets the styles associated with ob_beziers
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]>  properties passed to style
#' @prop aesthetics A list of information about the object's aesthetic properties
#' @prop bounding_box A rectangle that contains all the bezier curves
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggarrow::geom_arrow`.
#' @prop length The number of curves in the ob_bezier object
#' @prop midpoint A function that selects 1 or more midpoints of the ob_bezier. The `position` argument can be between 0 and 1, a fraction of each curve's length. Additional arguments are passed to `ob_point`.
#' @prop path A path object consisting of the control points
#' @prop point_at_x A function that finds the points where the curves cross the vertical line at the `x` argument. It returns one `ob_point` with every crossing (curve by curve, then for each value of `x`, in order along the curve), as [intersection()] does. The `ob_point` is empty when no curve crosses.
#' @prop point_at_y A function that finds the points where the curves cross the horizontal line at the `y` argument. It returns one `ob_point` with every crossing (curve by curve, then for each value of `y`, in order along the curve), as [intersection()] does. The `ob_point` is empty when no curve crosses.
#' @prop set_label_x A function that sets labels to have the same x coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first curve the x coordinate is selected. If the `x` argument is set, the `position` argument is overridden, and the x-coordinate is set directly. With neither, the x-coordinate of the first label's center is used.
#' @prop set_label_y A function that sets labels to have the same y coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first curve the y coordinate is selected. If the `y` argument is set, the `position` argument is overridden, and the y-coordinate is set directly. With neither, the y-coordinate of the first label's center is used.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggarrow::geom_arrow`.
#' @examples
#' control_points <- ob_point(c(0,1,2,4), c(0,4,0,1))
#' ob_bezier(control_points, color = "blue")
#' @template properties
ob_bezier <- S7::new_class(
  name = "ob_bezier",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!bz_props$primary,
    !!!bz_props$extra,
    !!!label_end_props,
    !!!bz_props$styles,
    !!!bz_props$derived,
    !!!bz_props$funs,
    !!!bz_props$info
  ),
  constructor = function(
    p = S7::class_missing,
    label = character(0),
    label_sloped = TRUE,
    n = 101,
    from_label = list(),
    to_label = list(),
    alpha = numeric(0),
    arrow_head = S7::class_missing,
    arrow_fins = S7::class_missing,
    arrowhead_length = diagram_option("arrowhead_length"),
    distort = character(0),
    force_arrow = logical(0),
    gradient = list(),
    length_head = numeric(0),
    length_fins = numeric(0),
    color = character(0),
    fill = character(0),
    lineend = numeric(0),
    linejoin = numeric(0),
    linewidth = numeric(0),
    linewidth_fins = numeric(0),
    linewidth_head = numeric(0),
    linetype = numeric(0),
    mark = list(),
    resect = numeric(0),
    resect_fins = numeric(0),
    resect_head = numeric(0),
    stroke_color = character(0),
    stroke_width = numeric(0),
    style = S7::class_missing,
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, bz_styles)
    id <- as.character(id)

    if (S7::S7_inherits(p, ob_point)) {
      p <- list(p)
    }
    if (missing(p)) {
      cli::cli_abort("Must specify 2 or more control points in {.arg p}.")
    }
    valid_p <- purrr::map_lgl(p, \(pp) {
      S7::S7_inherits(pp, ob_point) && pp@length >= 2
    })
    if (!all(valid_p)) {
      cli::cli_abort(
        "Each item in list {.arg p} must be an {.cls ob_point} object of length 2 or more."
      )
    }

    p_style <- purrr::map(p, points_style) |>
      bind()

    bz_style <- p_style +
      style +
      ob_style(
        alpha = alpha,
        arrow_head = arrow_head,
        arrow_fins = arrow_fins,
        arrowhead_length = arrowhead_length,
        distort = distort,
        force_arrow = force_arrow,
        gradient = gradient,
        length_head = length_head,
        length_fins = length_fins,
        color = color,
        fill = fill,
        lineend = lineend,
        linejoin = linejoin,
        linewidth = linewidth,
        linewidth_fins = linewidth_fins,
        linewidth_head = linewidth_head,
        linetype = linetype,
        mark = mark,
        n = n,
        resect = resect,
        resect_fins = resect_fins,
        resect_head = resect_head,
        stroke_color = stroke_color,
        stroke_width = stroke_width
      ) +
      ob_style(...)

    non_empty_list <- get_non_empty_props(bz_style)

    d <- tibble::tibble(
      p = p
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    own_color <- label_own_color(label)
    if (
      is.character(label) ||
        is.numeric(label) ||
        S7::S7_inherits(label, ob_angle)
    ) {
      if (length(label) > 0) {
        label = ob_label(label)
        label@style <- bz_style + label@style
      }
    }

    if (length(label) == 0) {
      label = character(0)
    }
    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      label <- fill_label_sloped(label, label_sloped)
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    label <- label_line_color(
      label,
      own_color,
      d[["color"]],
      d[["gradient"]],
      nrow(d)
    )

    bz <- S7::new_object(
      S7::S7_object(),
      p = d$p,
      label = label,
      label_sloped = label_sloped,
      from_label = label_end_list(from_label, nrow(d), "from_label"),
      to_label = label_end_list(to_label, nrow(d), "to_label"),
      alpha = d[["alpha"]] %||% alpha,
      arrow_head = d[["arrow_head"]] %||% arrow_head,
      arrow_fins = d[["arrow_fins"]] %||% arrow_fins,
      arrowhead_length = d[["arrowhead_length"]] %||% arrowhead_length,
      distort = d[["distort"]] %||% distort,
      force_arrow = d[["force_arrow"]] %||% force_arrow,
      gradient = d[["gradient"]] %||% gradient,
      length_head = d[["length_head"]] %||% length_head,
      length_fins = d[["length_fins"]] %||% length_fins,
      color = d[["color"]] %||% color,
      fill = d[["fill"]] %||% fill,
      lineend = d[["lineend"]] %||% lineend,
      linejoin = d[["linejoin"]] %||% linejoin,
      linewidth = d[["linewidth"]] %||% linewidth,
      linewidth_fins = d[["linewidth_fins"]] %||% linewidth_fins,
      linewidth_head = d[["linewidth_head"]] %||% linewidth_head,
      linetype = d[["linetype"]] %||% linetype,
      mark = d[["mark"]] %||% mark,
      n = d[["n"]] %||% n,
      resect = d[["resect"]] %||% resect,
      resect_fins = d[["resect_fins"]] %||% resect_fins,
      resect_head = d[["resect_head"]] %||% resect_head,
      stroke_color = d[["stroke_color"]] %||% stroke_color,
      stroke_width = d[["stroke_width"]] %||% stroke_width,
      id = d[["id"]] %||% id
    )
    # A label with no center goes at its position along the curve (the
    # middle if position is NA), and the center is stored (CLASS-5).
    if (
      S7::S7_inherits(bz@label, ob_label) &&
        all(bz@label@center == ob_point(0, 0))
    ) {
      pos <- bz@label@position
      pos[is.na(pos)] <- 0.5
      bz@label@center <- midpoint(bz, position = rep_len(pos, bz@length))
    }
    bz
  }
)


S7::method(str, ob_bezier) <- function(
  object,
  nest.lev = 0,
  additional = TRUE,
  omit = omit_props(object, include = c("")),
  ...
) {
  str_properties(
    object,
    omit = omit,
    nest.lev = nest.lev,
    additional = additional
  )
  purrr::walk(object@p, \(o) {
    str_properties(
      o,
      omit = omit_props(
        o,
        include = c("x", "y")
      ),
      nest.lev = 2,
      additional = TRUE
    )
  })
}

S7::method(get_tibble, ob_bezier) <- function(x) {
  x@tibble |>
    dplyr::mutate(
      p = purrr::map(p, \(x) {
        x@tibble |> dplyr::select(x, y) |> as.matrix()
      })
    ) |>
    dplyr::mutate(
      p_unnest = purrr::map2(p, n, \(pp, nn) {
        bezier::bezier(t = seq(0, 1, length.out = nn), p = pp) |>
          `colnames<-`(c("x", "y")) |>
          tibble::as_tibble()
      })
    ) |>
    # tidyr::unnest(p) |>
    dplyr::select(-n, -p)
}


S7::method(get_tibble_defaults, ob_bezier) <- function(x) {
  sp <- default_style_geom_arrow() + ob_style(n = 360)
  get_tibble_defaults_helper(x, sp, required_aes = c("group", "p_unnest"))
}


S7::method(as.geom, ob_bezier) <- function(x, ...) {
  middle <- label_middle_rows(x)
  d <- label_end_data(get_tibble_defaults(x), always = !is.null(middle))
  if ("arrowhead_length" %in% colnames(d)) {
    d <- dplyr::rename(d, length = arrowhead_length)
  }

  overrides <- get_non_empty_props(quiet_style(...))
  if (!("arrow_head" %in% c(colnames(d), names(overrides)))) {
    overrides$arrow_head <- ggarrow::arrow_head_minimal(90)
  }

  gc <- make_geom_helper(
    d = d,
    user_overrides = overrides,
    aesthetics = label_end_aesthetics(x@aesthetics)
  )
  gc <- label_end_layers(gc, x)

  # a label with no text (e.g., ob_label(character(0))) is not drawn
  if (
    S7::S7_inherits(x@label, ob_label) &&
      "label" %in% colnames(x@label@tibble)
  ) {
    if (length(unique(x@label_sloped)) > 1) {
      return(list(gc, mixed_label_layers(x)))
    }
    if (all(x@label_sloped)) {
      d_label <- tidyr::nest(dplyr::select(d, p_unnest, group), .by = group) |>
        dplyr::bind_cols(
          dplyr::select(label_tibble_on_curve(x@label), -c(x, y)),
          label_middle_row = middle
        ) |>
        tidyr::unnest(data)

      if (!("hjust" %in% colnames(d_label))) {
        pos <- x@label@position
        pos[is.na(pos)] <- 0.5
        d_label <- dplyr::mutate(
          d_label,
          hjust = rep_len(pos, dplyr::n_distinct(group))[match(group, unique(group))]
        )
      }

      if ("size" %in% colnames(d_label)) {
        d_label <- dplyr::mutate(d_label, size = size / ggplot2::.pt)
      }

      d_label <- textpath_label_names(d_label)
      if (!("boxcolour" %in% colnames(d_label))) {
        d_label <- dplyr::mutate(d_label, boxcolour = NA)
      }

      if ("label.padding" %in% colnames(d_label)) {
        d_label <- dplyr::mutate(
          d_label,
          label.padding = purrr::map(label.padding, 1),
          .by = group
        )
      }

      gl <- make_geom_helper(
        d_label,
        aesthetics = gtextcurve_aes,
        user_overrides = NULL
      ) |>
        label_middle_layers(gc)
    } else {
      d_label <- label_tibble_on_curve(x@label)
      d_label$label_middle_row <- middle
      d_label <- d_label[!is.na(d_label$label), , drop = FALSE]

      if ("size" %in% colnames(d_label)) {
        d_label <- dplyr::mutate(d_label, size = size / ggplot2::.pt)
      }

      gl <- make_geom_helper(
        d = d_label,
        aesthetics = x@label@aesthetics,
        user_overrides = NULL
      ) |>
        label_middle_layers(gc)
    }

    gc <- list(gc, page_label_layers(gl, x))
  }
  gc
}

S7::method(`[`, ob_bezier) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  z <- data2shape(slice_styles(x@tibble, i), ob_bezier)
  z@label <- slice_label(x, i)
  z@label_sloped <- pick_label_sloped(x, i)
  z
}

S7::method(midpoint, list(ob_bezier, S7::class_missing)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  # position is a fraction of each curve's length, as for paths, segments,
  # and arcs. The parameter t is found from the length of a fine polyline.
  t_grid <- seq(0, 1, length.out = 1001)
  purrr::map2(x@p, position, \(xx, pos) {
    if (is.na(pos) || pos < 0 || pos > 1) {
      ob_point(NA_real_, NA_real_, ...)
    } else {
      cp <- xx@xy
      pts <- bezier::bezier(t = t_grid, p = cp)
      s <- c(0, cumsum(sqrt(rowSums(diff(pts)^2))))
      t <- if (s[length(s)] == 0) {
        pos
      } else {
        stats::approx(s / s[length(s)], t_grid, xout = pos, ties = "ordered")$y
      }
      ob_point(bezier::bezier(t = t, p = cp), ...)
    }
  }) |>
    bind()
}
