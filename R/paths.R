path_styles <- c(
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
  "resect",
  "resect_fins",
  "resect_head",
  "stroke_color",
  "stroke_width"
)

path_props <- list(
  # primary ----
  primary = list(
    p = S7::new_property(
      class = point_or_list,
      validator = function(value) {
        if (inherits(value, "list")) {
          allsameclass(value, "ob_point")
        }
      },
      setter = function(self, value) {
        if (S7::S7_inherits(value, ob_point)) {
          self@p <- list(value)
        } else if (inherits(value, "list")) {
          self@p <- value
        } else {
          cli::cli_abort(
            "Control points must be an {.cls ob_point} object or a list of {.cls ob_point} objects, not {.obj_type_friendly {value}}.",
            call = NULL
          )
        }
        return(self)
      }
    )
  ),
  extra = list(
    label = label_or_character_or_angle,
    label_sloped = pr_label_sloped
  ),
  styles = ob_style@properties[path_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- get_tibble(self) |>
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
    length = pt_props$derived$length,
    segment = S7::new_property(getter = function(self) {
      st <- self@style
      st@arrow_head <- list()
      st@arrow_fins <- list()
      purrr::map2(self@p, unbind(self), \(s, ss) {
        ob_segment(s, style = ss@style)
      }) |>
        bind()
    }),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(path_styles, prop, object = self) |>
          `names<-`(path_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% path_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      p <- self@p
      d <- list(
        p = p,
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
        resect = self@resect,
        resect_fins = self@resect_fins,
        resect_head = self@resect_head,
        stroke_color = self@stroke_color,
        stroke_width = self@stroke_width,
        id = self@id,
        from_label = self@from_label,
        to_label = self@to_label
      )
      shape_tibble(d) |>
        dplyr::mutate(group = dplyr::row_number())
    }),
    vertex_angle = S7::new_property(getter = function(self) {
      a <- purrr::map(self@p, \(pp) {
        if (pp@length > 2) {
          aa <- purrr::map(seq(2, pp@length - 1), \(i) {
            a1 <- (pp[i - 1] - pp[i])@theta
            a2 <- (pp[i + 1] - pp[i])@theta
            a21 <- a1 - a2
            a21@positive
          }) |>
            bind()

          if (pp[1] == pp[pp@length]) {
            a11 <- (pp[pp@length - 1] - pp[1])@theta -
              (pp[2] - pp[1])@theta
            a11@positive
            aa <- bind(list(aa, a11))
          }
          aa
        }
      })

      if (length(a) == 1) {
        a <- a[[1]]
      }
      a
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
      \(position = 0.5, ...) midpoint(self, position = position, ...)
    })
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
            "label"
          ),
          inherit.aes = FALSE,
          style = path_styles
        )
      }
    )
  )
)

# ob_path----

#' The ob_path class
#'
#' An [`ob_path`] is specified with an [`ob_point`] object that contains at least 2 points, the start and the end. Any number of intermediate points are possible.
#'
#' If you wish to specify multiple paths, you must supply a list of [`ob_point`] objects. When plotted, the [`ob_path`] function uses the ggarrow::geom_arrow function to create the geom.
#' @export
#' @returns ob_path object
#' @param p [`ob_point`] or list of [`ob_point`] objects
#' @param label A character, angle, or [`ob_label`] object
#' @param style Gets and sets the styles associated with paths
#' @param fill Stored with the path but not drawn: ggarrow arrows have no fill. (In [ob_arc], `fill` colors wedges and circular segments.)
#' @inherit ob_style params
#' @inherit ob_bezier params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the path's aesthetic properties
#' @prop bounding_box A rectangle that contains all the paths
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggarrow::geom_arrow`.
#' @prop length The number of paths in the [`ob_path`] object
#' @prop midpoint A function that selects 1 or more midpoints of the ob_segment. The `position` argument can be between 0 and 1. Additional arguments are passed to `ob_point`.
#' @prop tibble Gets a [`tibble::tibble`] containing parameters and styles used by [`ggarrow::geom_arrow`].
#' @prop segments Gets the segments from the path
#' @prop vertex_angle Gets angles at each vertex
#' @examples
#' ggdiagram() +
#'  ob_path(list(ob_point(c(0, 0, 4), c(0, 1, 4)),
#'               ob_point(c(1, 2, 5, 6), c(0, 1, 2, 0))), color = c("red", "blue"))
#' @template properties
ob_path <- S7::new_class(
  name = "ob_path",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!path_props$primary,
    !!!path_props$extra,
    !!!label_end_props,
    !!!path_props$styles,
    !!!path_props$derived,
    !!!path_props$funs,
    !!!path_props$info
  ),
  constructor = function(
    p = S7::class_missing,
    label = character(0),
    label_sloped = TRUE,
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
    style <- style_with_defaults(style, path_styles)
    id <- as.character(id)

    if (length(p) == 0) {
      cli::cli_abort("A path cannot have 0 points.")
    }

    if (S7::S7_inherits(p, ob_point)) {
      p <- list(p)
    }

    n_points <- purrr::map_int(p, \(x) x@length)
    if (any(n_points < 2)) {
      short <- which(n_points < 2)[1]
      cli::cli_abort(
        "A path must have at least 2 points. Path group {short} has {n_points[short]} point{?s}."
      )
    }

    p_style <- purrr::map(p, points_style)

    p_style <- bind(p_style)

    path_style <- p_style +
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
        resect = resect,
        resect_fins = resect_fins,
        resect_head = resect_head,
        stroke_color = stroke_color,
        stroke_width = stroke_width,
        id = id
      ) +
      ob_style(...)

    non_empty_list <- get_non_empty_props(path_style)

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
        label@style <- path_style + label@style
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

    S7::new_object(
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
      resect = d[["resect"]] %||% resect,
      resect_fins = d[["resect_fins"]] %||% resect_fins,
      resect_head = d[["resect_head"]] %||% resect_head,
      stroke_color = d[["stroke_color"]] %||% stroke_color,
      stroke_width = d[["stroke_width"]] %||% stroke_width,
      id = d[["id"]] %||% id
    )
  }
)

S7::method(get_tibble, ob_path) <- function(x) {
  x@tibble |>
    dplyr::mutate(
      p = purrr::map(p, \(x) {
        x@tibble |> dplyr::select(x, y)
      })
    ) |>
    tidyr::unnest(p)
}

S7::method(get_tibble_defaults, ob_path) <- function(x) {
  get_tibble_defaults_helper(
    x = x,
    default_style = default_style_geom_arrow(),
    required_aes = c("p", "group")
  )
}

S7::method(as.geom, ob_path) <- function(x, ...) {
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

  if (S7::S7_inherits(x@label, ob_label) && length(unique(x@label_sloped)) > 1) {
    return(list(gc, mixed_label_layers(x)))
  }

  if (S7::S7_inherits(x@label, ob_label) && !all(x@label_sloped)) {
    return(list(gc, page_label_layers(label_middle_layers(path_label_level(x, middle), gc), x)))
  }

  if (S7::S7_inherits(x@label, ob_label)) {
    d <- tidyr::nest(d |> dplyr::select(x, y, group), .by = group) |>
      dplyr::bind_cols(label_tibble_on_curve(x@label) |> dplyr::select(-c(x, y)))
    d$label_middle_row <- middle
    if (!("hjust" %in% colnames(d))) {
      pos <- x@label@position
      pos[is.na(pos)] <- 0.5
      d <- dplyr::mutate(d, hjust = pos)
    }
    # paths without text (NA placeholders from bind(), or "") get no label:
    # geomtextpath warns about NA and fails on ""
    d <- d[!is.na(d$label) & d$label != "", , drop = FALSE]
  }

  if (S7::S7_inherits(x@label, ob_label) && nrow(d) > 0) {
    d <- tidyr::unnest(d, data)

    if ("size" %in% colnames(d)) {
      d <- dplyr::mutate(d, size = size / ggplot2::.pt)
    }

    d <- textpath_label_names(d)
    if (!("boxcolour" %in% colnames(d))) {
      d <- dplyr::mutate(d, boxcolour = NA)
    }

    if ("label.padding" %in% colnames(d)) {
      d <- dplyr::mutate(
        d,
        label.padding = purrr::map_dbl(label.padding, \(lp) margin_points(lp) / 96)
      )
    }

    gl <- make_geom_helper(
      d,
      aesthetics = gtextcurve_aes,
      user_overrides = NULL
    ) |>
      label_middle_layers(gc)
    gc <- list(gc, page_label_layers(gl, x))
  }
  gc
}

#' Level labels on paths
#'
#' With `label_sloped = FALSE`, a path's label is drawn level, as an
#' [`ob_label`], at its `position` along the path (the middle if `NA`). A
#' label given a center keeps it. The center is found when the path is drawn
#' rather than when it is made, because connectors (e.g., elbow connectors
#' from `connect(route = )`) are trimmed after their paths are made.
#' @param x an [`ob_path`] with an [`ob_label`]
#' @param middle from label_middle_rows()
#' @returns a geom for the labels, or `NULL` if none has text
#' @keywords internal
#' @noRd
path_label_level <- function(x, middle = NULL) {
  lab <- x@label
  if (all(lab@center == ob_point(0, 0))) {
    pos <- lab@position
    pos[is.na(pos)] <- 0.5
    lab@center <- midpoint(x, position = rep_len(pos, x@length))
  }
  d_label <- label_tibble_on_curve(lab)
  d_label$label_middle_row <- middle
  if (!("label" %in% colnames(d_label))) {
    return(NULL)
  }
  # paths without text (NA placeholders from bind(), or "") get no label
  d_label <- d_label[!is.na(d_label$label) & d_label$label != "", , drop = FALSE]
  if (nrow(d_label) == 0) {
    return(NULL)
  }
  if ("size" %in% colnames(d_label)) {
    d_label <- dplyr::mutate(d_label, size = .data$size / ggplot2::.pt)
  }
  make_geom_helper(
    d = d_label,
    aesthetics = lab@aesthetics,
    user_overrides = NULL
  )
}


S7::method(`[`, ob_path) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  z <- data2shape(slice_styles(x@tibble, i), ob_path)
  z@label <- slice_label(x, i)
  z@label_sloped <- pick_label_sloped(x, i)
  z
}

S7::method(str, ob_path) <- function(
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

#' The style that points give to the line through them
#'
#' Later points' styles are added to those of earlier ones. Points that all
#' have the same style, as most do, are not taken apart, which is slow.
#' @param p an [`ob_point`]
#' @returns an [`ob_style`]
#' @keywords internal
#' @noRd
points_style <- function(p) {
  d <- p@tibble
  same <- vapply(
    setdiff(colnames(d), c("x", "y")),
    \(n) is.atomic(d[[n]]) && !anyNA(d[[n]]) && length(unique(d[[n]])) == 1,
    logical(1)
  )
  if (nrow(d) > 0 && all(same)) {
    return(p[1]@style)
  }
  purrr::map(unbind(p), \(x) x@style) |>
    purrr::reduce(`+`)
}

S7::method(midpoint, list(ob_path, S7::class_missing)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  # worked out from the coordinates, as making a segment for each piece of a
  # long path is slow
  k <- vctrs::vec_recycle_common(seq_len(x@length), position)[[1]]
  position <- rep_len(position, length(k))
  xy <- purrr::map(x@p, \(p) p@xy)
  m <- purrr::map2(k, position, \(i, pos) point_along_path(xy[[i]], pos))
  # the points take the styles of their paths that points have
  d <- x@tibble
  styles <- purrr::map(as.list(d[intersect(pt_styles, colnames(d))]), \(v) v[k])
  # as a point of a segment, black if the path has no color
  styles$color <- styles$color %||% diagram_option("ink")
  dots <- rlang::list2(...)
  styles <- styles[setdiff(names(styles), names(dots))]
  rlang::inject(ob_point(
    x = purrr::map_dbl(m, 1),
    y = purrr::map_dbl(m, 2),
    !!!styles,
    !!!dots
  ))
}

#' The point at a fraction of a path's length
#' @param xy the path's points, a matrix with a row for each
#' @param position a number from 0 to 1
#' @returns x and y (`NA` for a position that is not on the path)
#' @keywords internal
#' @noRd
point_along_path <- function(xy, position) {
  if (is.na(position) || position < 0 || position > 1) {
    return(c(NA_real_, NA_real_))
  }
  xy <- unname(xy)
  step <- diff(xy)
  d <- sqrt(rowSums(step^2))
  if (anyNA(d)) {
    return(c(NA_real_, NA_real_))
  }
  end <- cumsum(d)
  total <- end[length(end)]
  if (total == 0) {
    return(xy[1, ])
  }
  # the first piece that reaches the position and has a length
  i <- which(d > 0 & end / total >= position)[1]
  xy[i, ] + step[i, ] * (total * position - (end[i] - d[i])) / d[i]
}
