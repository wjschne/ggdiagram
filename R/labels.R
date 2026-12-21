lb_styles <- c(
  "alpha",
  "angle",
  "color",
  "family",
  "fill",
  "fontface",
  "hjust",
  "label.color",
  "label.margin",
  "label.padding",
  "label.r",
  "label.size",
  "lineheight",
  "nudge_x",
  "nudge_y",
  "polar_just",
  "size",
  "straight",
  "text.color",
  "vjust",
  "id"
)

gtextcurve_aes <- class_aesthetics_list(
  geom = purrr::partial(
    geomtextpath::geom_labelpath,
    rich = TRUE,
    arrow = NULL,
    text_only = TRUE,
    # geomtextpath 0.2.1 draws the path even with text_only = TRUE; the
    # shape draws its own line (resected, with arrowheads), so hide this one
    linetype = 0
  ),
  mappable_bare = c(
    "family",
    "fontface",
    "group",
    "hjust",
    "vjust",
    "lineheight",
    "spacing"
  ),
  mappable_identity = c(
    "color",
    "fill",
    "size",
    "alpha",
    "textcolour",
    "boxcolour",
    "boxlinewidth"
  ),
  not_mappable = c(
    "halign",
    "label.padding",
    "label.r",
    "straight"
  ),
  required_aes = c("x", "y", "label"),
  omit_names = c("position", "id", "label.margin"),
  inherit.aes = FALSE,
  style = lb_styles
)

# geomtextpath names the label styles differently from ggtext. Renames
# label.color to boxcolour, text.color to textcolour, and label.size to
# boxlinewidth, so labels along a curve (paths, sloped Bézier labels, arcs)
# keep them. A missing text color is the label's color.
textpath_label_names <- function(d) {
  nms <- colnames(d)
  if ("label.color" %in% nms && !("boxcolour" %in% nms)) {
    d <- dplyr::rename(d, boxcolour = "label.color")
  }
  if ("text.color" %in% nms && !("textcolour" %in% nms)) {
    tc <- d$text.color
    fallback <- if ("color" %in% nms) d$color else rep("black", nrow(d))
    tc[is.na(tc)] <- fallback[is.na(tc)]
    d$textcolour <- tc
    d$text.color <- NULL
  }
  if ("label.size" %in% nms && !("boxlinewidth" %in% nms)) {
    d <- dplyr::rename(d, boxlinewidth = "label.size")
    d$boxlinewidth[is.na(d$boxlinewidth)] <- 0.25
  }
  d
}

lb_props <- list(
  # primary ----
  primary = list(
    label = S7::new_property(class = S7::class_character),
    center = S7::new_property(class = ob_point)
  ),
  styles = ob_style@properties[lb_styles],
  # derived ----
  derived = list(
    auto_label = S7::new_property(getter = function(self) {
      label_object(self@center)
    }),
    length = pt_props$derived$length,
    style = S7::new_property(
      getter = function(self) {
        pr <- `names<-`(purrr::map(lb_styles, prop, object = self), lb_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% lb_styles]
        self <- rlang::inject(set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(getter = function(self) {
      if (length(self@angle) > 0) {
        if (S7::S7_inherits(self@angle, ob_angle)) {
          self@angle <- self@angle@degree
        }
      }
      d <- list(
        x = self@center@x,
        y = self@center@y,
        label = self@label,
        spacing = self@spacing,
        alpha = self@alpha,
        color = self@color,
        angle = self@angle,
        family = self@family,
        fill = self@fill,
        fontface = self@fontface,
        hjust = self@hjust,
        label.color = self@label.color,
        label.margin = self@label.margin,
        label.padding = self@label.padding,
        label.r = self@label.r,
        label.size = self@label.size,
        lineheight = self@lineheight,
        nudge_x = self@nudge_x,
        nudge_y = self@nudge_y,
        polar_just = self@polar_just,
        position = self@position,
        straight = self@straight,
        size = self@size,
        text.color = self@text.color,
        vjust = self@vjust,
        id = self@id
      )
      d <- get_non_empty_tibble(d)
      if (!is.null(d[["label.margin"]])) {
        d$label.margin <- purrr::map(d$label.margin, \(m) {
          if (S7::S7_inherits(m, class_margin)) {
            m <- c(m)[[1]]
          }
          m
        })
      }
      if (!is.null(d[["label.padding"]])) {
        d$label.padding <- purrr::map(d$label.padding, \(m) {
          if (S7::S7_inherits(m, class_margin)) {
            m <- c(m)[[1]]
          }
          m
        })
      }
      d
    })
  ),
  # functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    place = pr_place
  ),
  extra = list(
    plot_point = S7::new_property(
      S7::class_logical,
      validator = function(value) {
        if (length(value) != 1) {
          "The plot_point property must be a TRUE/FALSE value of length 1."
        }
      }
    ),
    position = S7::new_property(S7::class_numeric),
    spacing = S7::new_property(S7::class_numeric)
  ),
  info = list(
    aesthetics = S7::new_property(
      getter = function(self) {
        class_aesthetics_list(
          geom = ggtext::geom_richtext,
          mappable_bare = c(
            "angle",
            "family",
            "fontface",
            "hjust",
            "vjust",
            "lineheight"
          ),
          mappable_identity = c(
            "color",
            "fill",
            "size",
            "alpha",
            "text.color",
            "label.color",
            "label.size"
          ),
          not_mappable = c(
            "label.margin",
            "label.padding",
            "label.r",
            "nudge_x",
            "nudge_y"
          ),
          required_aes = c("x", "y", "label"),
          omit_names = c("group", "position", "straight", "id"),
          inherit.aes = FALSE,
          style = lb_styles
        )
      }
    )
  )
)


# ob_label----

#' ob_label class
#'
#' @param label text label
#' @param center [ob_point] indicating the center of the label
#' @param style a style list
#' @param plot_point plot center [ob_point] (default = FALSE)
#' @param spacing letter spacing for labels used with ob_path and ob_bezier
#' @param position position (0 to 1). Used to position a label on an [ob_segment], [ob_arc], [ob_path], or [ob_bezier] that is not given a `center`. `NA` means the middle (0.5).
#' @param x x-coordinate of center point. If specified, overrides x-coordinate of `@center`
#' @param y x-coordinate of center point. If specified, overrides y-coordinate of `@center`
#' @inherit ob_style params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the label's aesthetic properties
#' @prop auto_label Places a label of the xy coordinates (e.g., `(0, 1)`)
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggtext::geom_richtext`.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggtext::geom_richtext`
#' @prop xy Gets a 2-column matrix of the x and y coordinates of the label's `center`
#' @export
#' @returns ob_label object
#' @examples
#' ggdiagram() + ob_label("Hello", size = 20, color = "steelblue")
#' # Several labels, with markdown
#' ggdiagram() +
#'   ob_label(
#'     c("*x*<sub>1</sub>", "*x*<sub>2</sub>", "**bold**"),
#'     center = ob_point(0:2, 0)
#'   )
#' @template properties
ob_label <- S7::new_class(
  name = "ob_label",
  parent = has_style,
  package = "ggdiagram",
  properties = rlang::list2(
    !!!lb_props$primary,
    !!!lb_props$styles,
    !!!lb_props$extra,
    !!!lb_props$derived,
    !!!lb_props$funs,
    !!!lb_props$info
  ),
  constructor = function(
    label = character(0),
    center = S7::class_missing,
    angle = numeric(0),
    plot_point = FALSE,
    position = 0.5,
    spacing = numeric(0),
    alpha = numeric(0),
    color = character(0),
    family = character(0),
    fill = character(0),
    fontface = character(0),
    hjust = numeric(0),
    label.color = character(0),
    label.margin = list(),
    label.padding = list(),
    label.r = numeric(0),
    label.size = numeric(0),
    lineheight = numeric(0),
    polar_just = numeric(0),
    nudge_x = numeric(0),
    nudge_y = numeric(0),
    size = numeric(0),
    straight = logical(0),
    text.color = character(0),
    vjust = numeric(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, lb_styles)
    id <- as.character(id)

    # If center is missing, assign x and y
    if (missing(center)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(x, y)
    } else {
      if (length(x) > 0) {
        center@x <- x
      }
      if (length(y) > 0) {
        center@y <- y
      }
    }

    is_center_segment <- FALSE
    if (S7::S7_inherits(center, ob_segment)) {
      alt_center = center
      center <- midpoint(alt_center)
      is_center_segment <- TRUE
    }

    is_center_arc <- FALSE
    if (S7::S7_inherits(center, ob_arc)) {
      alt_center <- center
      center <- midpoint(alt_center)
      is_center_arc <- TRUE
    }

    if (length(label.padding) > 0) {
      label.padding <- class_margin(label.padding)
    }

    if (length(label.margin) > 0) {
      label.margin <- class_margin(label.margin)
    }

    if (length(polar_just) > 0) {
      if (
        S7::S7_inherits(polar_just, ob_angle) ||
          is.numeric(polar_just)
      ) {
        polar_just <- ob_polar(theta = degree(polar_just), r = 1.2)
      }
      hjust <- polar2just(polar_just@theta, polar_just@r, axis = "h")
      vjust <- polar2just(polar_just@theta, polar_just@r, axis = "v")
      polar_just <- S7::class_missing
    }

    # Default label is point location or arc degree
    if (missing(label)) {
      if (is_center_arc) {
        label = as.character(degree(alt_center@theta@degree))
      } else {
        label = paste0(
          "(",
          ifelse(
            rlang::is_integerish(center@x),
            center@x,
            signs::signs(center@x, accuracy = 0.1)
          ),
          ",",
          ifelse(
            rlang::is_integerish(center@y),
            center@y,
            signs::signs(center@y, accuracy = 0.1)
          ),
          ")"
        )
      }
    }

    d <- fast_tibble(x = center@x, y = center@y, label = as.character(label))

    if (length(angle) > 0) {
      if (nrow(d) > 1 && length(angle) == 1) {
        if (S7::S7_inherits(angle, ob_angle)) {
          S7::S7_data(angle) <- rep(S7::S7_data(angle), nrow(d))
        } else {
          angle <- degree(rep(angle, nrow(d)))
        }
      }
    }

    p_style <- center@style
    # a point's size is not a font size
    p_style@size <- numeric(0)

    l_style <- p_style +
      # size is left unset, so that a label takes the font size in effect
      # when it is drawn (e.g., from ggdiagram(font_size)), not when it is
      # made
      ob_style(
        label.color = NA,
        label.margin = class_margin(ggplot2::margin(1, 1, 1, 1, "pt")),
        label.padding = class_margin(ggplot2::margin(2, 2, 2, 2, "pt")),
        fill = "white"
      ) +
      style +
      ob_style(
        alpha = alpha,
        color = as.character(color),
        angle = angle,
        family = family,
        fill = as.character(fill),
        fontface = fontface,
        hjust = hjust,
        label.color = as.character(label.color),
        label.padding = label.padding,
        label.margin = label.margin,
        label.r = label.r,
        label.size = label.size,
        lineheight = lineheight,
        nudge_x = nudge_x,
        nudge_y = nudge_y,
        polar_just = polar_just,
        size = size,
        straight = straight,
        text.color = as.character(text.color),
        vjust = vjust,
        id = id
      )

    if (is_center_segment) {
      l_style@angle <- alt_center@line@angle@degree
      l_style@vjust = ifelse(
        length(l_style@vjust) == 0 ||
          is.na(l_style@vjust),
        0,
        l_style@vjust
      )
    }

    if (is_center_arc) {
      l_style <- l_style +
        ob_style(
          polar_just = ob_polar(
            theta = (center - alt_center@center)@theta + turn(0.5),
            r = 1.15
          )
        )
    }

    non_empty_list <- get_non_empty_props(l_style)

    if (!is.null(non_empty_list$label.margin)) {
      non_empty_list$label.margin <- purrr::map(
        non_empty_list$label.margin,
        class_margin
      )
    }

    if (!is.null(non_empty_list$label.padding)) {
      non_empty_list$label.padding <- purrr::map(
        non_empty_list$label.padding,
        class_margin
      )
    }

    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center@x <- d$x
    center@y <- d$y

    S7::new_object(
      S7::S7_object(),
      label = d[["label"]],
      center = center,
      alpha = d[["alpha"]] %||% alpha,
      color = d[["color"]] %||% color,
      angle = d[["angle"]] %||% angle,
      family = d[["family"]] %||% family,
      fill = d[["fill"]] %||% fill,
      fontface = d[["fontface"]] %||% fontface,
      hjust = d[["hjust"]] %||% hjust,
      label.color = d[["label.color"]] %||% label.color,
      label.margin = d[["label.margin"]] %||% label.margin,
      label.padding = d[["label.padding"]] %||% label.padding,
      label.r = d[["label.r"]] %||% label.r,
      label.size = d[["label.size"]] %||% label.size,
      lineheight = d[["lineheight"]] %||% lineheight,
      nudge_x = d[["nudge_x"]] %||% nudge_x,
      nudge_y = d[["nudge_y"]] %||% nudge_y,
      polar_just = d[["polar_just"]] %||% polar_just,
      size = d[["size"]] %||% size,
      straight = d[["straight"]] %||% straight,
      text.color = d[["text.color"]] %||% text.color,
      vjust = d[["vjust"]] %||% vjust,
      plot_point = plot_point,
      position = position,
      spacing = spacing,
      id = d[["id"]] %||% id
    )
  }
)

label_or_character_or_angle <- S7::new_union(
  ob_label,
  S7::class_character,
  ob_angle
)

S7::method(str, ob_label) <- function(
  object,
  nest.lev = 0,
  additional = TRUE,
  omit = omit_props(object, include = c("label", "center")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(get_tibble, ob_label) <- function(x) {
  x@tibble
}

S7::method(get_tibble_defaults, ob_label) <- function(x) {
  sp <- ob_style(
    alpha = replace_na(ggtext::GeomRichText$default_aes$alpha, 1),
    color = replace_na(ggtext::GeomRichText$default_aes$colour, "black"),
    angle = replace_na(ggtext::GeomRichText$default_aes$angle, degree(0)),
    family = replace_na(ggtext::GeomRichText$default_aes$family, "sans"),
    fill = "fill",
    fontface = "plain",
    hjust = 0.5,
    label.color = "black",
    label.margin = class_margin(ggplot2::margin(2, 2, 2, 2, "pt")),
    label.padding = class_margin(ggplot2::margin(1, 1, 1, 1, "pt")),
    label.size = 0.25,
    lineheight = 1.2,
    nudge_x = 0,
    nudge_y = 0,
    size = replace_na(ggtext::GeomRichText$default_aes$size, 11 / ggplot2::.pt) * ggplot2::.pt,
    text.color = "black",
    vjust = 0.5
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x", "y", "label"))
}


S7::method(as.geom, ob_label) <- function(x, ...) {
  overides <- get_non_empty_props(quiet_style(...))
  if ("size" %in% names(overides)) {
    overides$size <- overides$size / ggplot2::.pt
  }

  d <- get_tibble_defaults(x)
  # NA labels are placeholders for unlabeled objects (e.g., from binding
  # labeled and unlabeled segments); drawing them would only make ggplot2
  # warn about missing values
  # a label with no text (e.g., a covariance without an estimate) has no
  # `label` column
  if (!("label" %in% names(d))) {
    return(list())
  }
  d <- d[!is.na(d$label), , drop = FALSE]
  if (nrow(d) == 0) {
    return(list())
  }

  if ("size" %in% colnames(d)) {
    d <- dplyr::mutate(d, size = size / ggplot2::.pt)
  }

  gl <- make_geom_helper(
    d = d,
    aesthetics = x@aesthetics,
    user_overrides = overides
  )

  if (x@plot_point) {
    gp <- as.geom(x@center)
    gl <- list(gl, gp)
  }
  gl
}

S7::method(label_object, ob_label) <- function(object, accuracy = 0.1) {
  label_object(object@center, accuracy = accuracy)
}


S7::method(`[`, ob_label) <- function(x, i, j) {
  if (nargs() > 2) {
    i <- grid_index(
      x,
      if (!missing(i)) i,
      if (!missing(j)) j,
      call = rlang::caller_env()
    )
  }
  i <- character_index(i, x@id)
  d <- slice_styles(x@tibble, i)

  if (all(is.na(d[["label"]]))) {
    return(character(0))
  }

  as.list(d) |>
    get_non_empty_tibble() |>
    data2shape(ob_label)
}

#' @export
`[<-.ggdiagram::ob_label` <- function(x, i, value) {
  if (!S7::S7_inherits(value, ob_label)) {
    cli::cli_abort(
      "The replacement value must be an {.cls ob_label} object, not {.obj_type_friendly {value}}."
    )
  }
  i <- character_index(i, x@id)
  d <- add_missing_columns(x@tibble, value@tibble)

  v <- add_missing_columns(value@tibble, d) |>
    dplyr::select(colnames(d))
  v <- assign_none_colors(x@tibble, i, v, colnames(value@tibble))

  d <- replace_rows(d, i, v)

  if (all(is.na(d$label))) {
    return(character(0))
  }

  as.list(d) |>
    get_non_empty_tibble() |>
    data2shape(ob_label)
}


S7::method(unbind, ob_label) <- function(x) {
  purrr::map(seq(1, x@length), \(i) x[i])
}

S7::method(
  nudge,
  list(ob_label, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  object@center <- object@center + ob_point(x, y)
  object
}

S7::method(
  nudge,
  list(ob_label, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  object@center <- object@center + ob_point(x, 0)
  object
}

S7::method(
  nudge,
  list(ob_label, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  object@center <- object@center + ob_point(0, y)
  object
}

S7::method(
  nudge,
  list(ob_label, ob_point, S7::class_missing)
) <- function(object, x, y, ...) {
  object@center <- object@center + x
  object
}

S7::method(`+`, list(ob_label, ob_point)) <- function(e1, e2) {
  e1@center <- e1@center + e2
  e1
}

S7::method(`-`, list(ob_label, ob_point)) <- function(e1, e2) {
  e1@center <- e1@center - e2
  e1
}

S7::method(`+`, list(ob_point, ob_label)) <- function(e1, e2) {
  e2@center <- e2@center + e1
  e2
}


# Arrays of labels ----

# A label has no size in data units, so `sep` is the distance between the
# centers of neighboring labels, as for points.
S7::method(ob_array, ob_label) <- function(
  x,
  k = 2,
  sep = 1,
  where = "east",
  ...,
  anchor = "center"
) {
  if (x@length > 1) {
    cli::cli_abort(
      "{.fn ob_array} needs a shape of length 1, not {x@length}.",
      call = rlang::caller_env()
    )
  }
  centers <- ob_array(
    x@center,
    k = k,
    sep = sep,
    where = where,
    anchor = anchor
  )
  dots <- rlang::list2(...)
  text <- dots$label %||% x@label
  dots$label <- NULL

  rlang::inject(ob_label(
    label = text,
    center = ob_point(centers@x, centers@y),
    plot_point = x@plot_point,
    style = x@style,
    !!!dots
  ))
}

# Placing labels ----

# A label placed in a direction from a point, a label, or a shape is
# justified so that its text lies on the far side: its box is anchored at the
# point of its edge that faces back toward `from`, as with TikZ's `label=`.
# The text has no size in data units, so the anchor is found on a square:
# straight above, the text is centered over the point (hjust 0.5, vjust 0);
# at 45 degrees, its lower-left corner is at the point; and in between, it
# slides along the side.

#' Justification of labels placed in a direction
#' @param x an `ob_label`
#' @param where an `ob_angle`, the direction from the object to the label
#' @returns `x` with `hjust` and `vjust` set (in the frame of its text, which
#'   is turned by its `angle`)
#' @keywords internal
#' @noRd
place_label_just <- function(x, where) {
  a <- x@angle
  a <- if (length(a) == 0) {
    0
  } else if (S7::S7_inherits(a, ob_angle)) {
    a@degree
  } else {
    replace(as.numeric(a), is.na(a), 0)
  }
  th <- (where@degree - a) * pi / 180
  cs <- cos(th)
  sn <- sin(th)
  m <- pmax(abs(cs), abs(sn))
  n <- max(x@length, length(th))
  # rounded, so that the compass directions give exactly 0, 0.5, and 1
  x@hjust <- rep_len(round(0.5 - 0.5 * cs / m, 12), n)
  x@vjust <- rep_len(round(0.5 - 0.5 * sn / m, 12), n)
  x
}

#' Move a label to points, and justify it away from them
#' @keywords internal
#' @noRd
place_label_at <- function(x, p, where) {
  x@center <- ob_point(p@x, p@y)
  place_label_just(x, where)
}

S7::method(place, list(ob_label, ob_point)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  place_label_at(x, from + ob_polar(where, sep), where)
}

S7::method(place, list(ob_label, ob_label)) <- function(
  x,
  from,
  where = "right",
  sep = 1
) {
  where <- degree(where)
  place_label_at(x, from@center + ob_polar(where, sep), where)
}

# Connectors that end at labels ----

# A label's box has no size in data units until the plot is drawn, so a
# connector from or to a label (its `from_label` and `to_label`) runs to the
# label's point, and its geom cuts that end back to the edge of the label's
# box when the plot is drawn (label_end_layers(), in R/connect.R). These
# properties are shared by every connector class, so they are defined here,
# before the classes (CODE-4).

#' The labels a connector starts or ends at, one (or NULL) for each connector
#'
#' @param value an `ob_label` (one label for every connector, or one for
#'   each), or a list of one-row `ob_label` objects and `NULL`s (`NULL` for a
#'   connector whose end is not at a label), as `@tibble` holds them
#' @param n the number of connectors, or `NULL` to leave the length as given
#' @param arg the argument's name, for errors
#' @returns a list with one element for each connector, or `list()` when no
#'   connector ends at a label
#' @keywords internal
#' @noRd
label_end_list <- function(value, n = NULL, arg = "from_label",
                           call = rlang::caller_env()) {
  if (is.null(value) || (!S7::S7_inherits(value) && length(value) == 0)) {
    return(list())
  }
  if (S7::S7_inherits(value, ob_label)) {
    value <- purrr::map(seq_len(value@length), \(i) value[i])
  }
  ok <- is.list(value) && !S7::S7_inherits(value) &&
    all(purrr::map_lgl(value, \(v) is.null(v) || S7::S7_inherits(v, ob_label)))
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be an {.cls ob_label} object or a list of them (and {.code NULL}s), not {.obj_type_friendly {value}}.",
      call = call
    )
  }
  if (!is.null(n)) {
    if (length(value) == 1) {
      value <- rep(value, n)
    }
    if (length(value) != n) {
      cli::cli_abort(
        "{.arg {arg}} must have 1 label or one for each of the {n} connectors, not {length(value)}.",
        call = call
      )
    }
  }
  if (all(purrr::map_lgl(value, is.null))) {
    return(list())
  }
  value
}

label_end_props <- list(
  from_label = S7::new_property(
    S7::class_list,
    setter = function(self, value) {
      self@from_label <- label_end_list(value, arg = "from_label", call = NULL)
      self
    }
  ),
  to_label = S7::new_property(
    S7::class_list,
    setter = function(self, value) {
      self@to_label <- label_end_list(value, arg = "to_label", call = NULL)
      self
    }
  )
)
