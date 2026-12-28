sg_styles <- c(
  "alpha",
  "arrow_head",
  "arrow_fins",
  "arrowhead_length",
  "color",
  "distort",
  "force_arrow",
  "gradient",
  "length_head",
  "length_fins",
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

sg_props <- list(
  # primary ----
  primary = list(
    p1 = S7::new_property(class = ob_point),
    p2 = S7::new_property(class = ob_point)
  ),
  # extra ----
  extra = list(
    label = S7::new_property(
      label_or_character_or_angle,
      # a text label set after the segment is made (e.g., with
      # set_props()) is placed as the constructor would place it
      setter = function(self, value) {
        is_text <- (is.character(value) && length(value) > 0) ||
          S7::S7_inherits(value, ob_angle) ||
          is.numeric(value)
        if (is_text && length(self@p1@x) > 0) {
          given <- attr(self, "label_sloped_given")
          sloped <- if (length(given) > 0) !isFALSE(given[1]) else text_slopes(value)
          m <- midpoint(self@p1, self@p2)
          value <- ob_label(
            label = value,
            center = ob_point(m@x, m@y),
            vjust = ifelse(sloped, 0, 0.5),
            angle = if (sloped) upright_angle((self@p2 - self@p1)@theta) else degree(0),
            fill = ifelse(sloped, NA, label_page_fill)
          )
          value@sloped <- sloped
          value@style <- self@style + value@style
        } else if (S7::S7_inherits(value, ob_label) && S7::S7_inherits(self@label, ob_label)) {
          value <- slope_changed(self, value)
        }
        self@label <- value
        self
      }
    ),
    label_sloped = pr_label_sloped
  ),
  styles = ob_style@properties[sg_styles],
  # derived ----
  derived = list(
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- self@tibble |>
        dplyr::summarise(
          xmin = min(c(x, xend)),
          xmax = max(c(x, xend)),
          ymin = min(c(y, yend)),
          ymax = max(c(y, yend))
        )

      ob_rectangle(
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    distance = S7::new_property(
      getter = function(self) {
        distance(self)
      }
    ),
    length = S7::new_property(
      getter = function(self) {
        length(self@p1@x)
      }
    ),
    line = S7::new_property(
      getter = function(self) {
        ob_line(
          a = self@p1@y - self@p2@y,
          b = self@p2@x - self@p1@x,
          c = self@p1@x * self@p2@y - self@p2@x * self@p1@y,
          style = self@style
        )
      }
    ),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(sg_styles, prop, object = self) |>
          `names<-`(sg_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% sg_styles]
        self <- rlang::inject(set_props(self, !!!s_list))
        self
      }
    ),
    tibble = S7::new_property(
      getter = function(self) {
        d <- list(
          x = self@p1@x,
          y = self@p1@y,
          xend = self@p2@x,
          yend = self@p2@y,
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
        shape_tibble(d)
      }
    )
  ),
  # functions ----
  funs = list(
    geom = S7::new_property(S7::class_function, getter = function(self) {
      \(...) {
        as.geom(self, ...)
      }
    }),
    hatch = S7::new_property(S7::class_function, getter = function(self) {
      \(k = 1, sep = 0.05, height = 0.1, position = 0.5, ...) {
        h <- map_ob(self, \(s) {
          m <- s@midpoint(position = position)
          p_center <- ob_array(m, k = k, sep = sep, where = s@line@angle)
          # height is the length of each mark, as for arcs
          p_top <- p_center + ob_polar(s@line@angle + degree(90), height / 2)
          p_bottom <- p_center + ob_polar(s@line@angle - degree(90), height / 2)
          ob_segment(p_top, p_bottom, style = s@style)
        })

        h@style <- h@style + ob_style(lineend = "square", ...)
        h
      }
    }),
    midpoint = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = 0.5, ...) midpoint(self, position = position, ...)
      }
    ),
    nudge = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(x = 0, y = 0) nudge(self, x, y)
      }
    ),
    set_label_x = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, x = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_segment} object does not have a label.")
          }
          if (is.null(x)) {
            if (is.null(position)) {
              x <- self[1]@label@center@x
            } else {
              x <- self[1]@midpoint(position)@x
            }
          }
          self@label@position <- 0.5
          self@label@center <- self@line@point_at_x(x)
          self
        }
      }
    ),
    set_label_y = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, y = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_segment} object does not have a label.")
          }
          if (is.null(y)) {
            if (is.null(position)) {
              y <- self[1]@label@center@y
            } else {
              y <- self[1]@midpoint(position)@y
            }
          }
          self@label@position <- 0.5
          self@label@center <- self@line@point_at_y(y)
          self
        }
      }
    )
  ),
  # info ----
  info = list(
    aesthetics = S7::new_property(S7::class_function, getter = function(self) {
      class_aesthetics_list(
        geom = geom_arrow_segment_maybe_gradient,
        mappable_bare = character(0),
        mappable_identity = c(
          "color",
          "linewidth",
          "linewidth_head",
          "linewidth_fins",
          "linetype",
          "arrow_head",
          "arrow_fins",
          "arrow_mid",
          "resect_head",
          "resect_fins",
          "alpha",
          "stroke_colour",
          "stroke_width"
        ),
        not_mappable = c(
          "lineend",
          "linejoin",
          "arrow_head",
          "arrow_fins",
          "distort",
          "force_arrow",
          "gradient",
          "mark",
          "length",
          "length_head",
          "length_fins",
          "length_mid",
          "resect",
          "resect_fins",
          "resect_head",
          "linemitre",
          "force_arrow"
        ),
        required_aes = c("x", "y", "xend", "yend"),
        omit_names = c("linejoin", "rule", "group", "label", "label_sloped"),
        inherit.aes = FALSE,
        style = sg_styles
      )
    })
  )
)

# ob_segment----

#' ob_segment class
#'
#' @param p1 starting point ([`ob_point`])
#' @param p2 end point ([`ob_point`])
#' @param label A character, angle, or [`ob_label`] object. If it has a box, the box has the color of what is behind it, unless the label has a `fill` of its own.
#' @param label_sloped If `TRUE`, the label slopes with the segment; if `FALSE`, it is level. Text slopes beside the segment, or is level on it. If not given, text of up to 5 characters, not counting markdown's marks and HTML tags, is on the segment and longer text is beside it. A set of labels is on the segments only if all of them are that short. An [`ob_label`] is on the segment and slopes with it.
#' @param from_label,to_label the [`ob_label`] objects the segments start and end at, if any (one for all segments, one for each, or a list with `NULL` for segments whose end is not at a label). When the plot is drawn, those ends are cut back to the edge of the label's box, which has no size until then. [connect()] sets them for connectors between labels.
#' @param x overrides the x-coordinate of p1
#' @param xend overrides the x-coordinate of p2
#' @param y overrides the y-coordinate of p1
#' @param yend overrides the y-coordinate of p2
#' @param style a style list
#' @inherit ob_style params
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style
#' @prop aesthetics A list of information about the segment's aesthetic properties
#' @prop bounding_box a rectangle that contains all the segments
#' @prop distance Distance between segment endpoints
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to `ggarrow::geom_arrow_segment`.
#' @prop hatch Superseded by the `mark` property (see [mark_ticks()]), whose marks stay with the line and keep their size and angle however the plot is scaled. `@hatch()` still works, and is useful for marks that should grow with the diagram, because its sizes are in the units of the plot. A function that puts hatch (tally) marks on segments. Often used to indicate which segments have the same length. The `k` parameter controls how many hatch marks to display. The `height` parameter is the length of each hatch mark (default 0.1), centered on the line. The `sep` parameter controls the separation between hatch marks when `k > 1`. Additional parameters sent to `ob_segment`.
#' @prop length The number of segments in the segment object
#' @prop line The line object associated with the segment
#' @prop midpoint A function that selects 1 or more midpoints of the ob_segment. The `position` argument can be between 0 and 1. Additional arguments are passed to `ob_point`.
#' @prop nudge A function to move the segment by x and y units.
#' @prop set_label_x A function that sets labels to have the same x coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first segment the x coordinate is selected. If the `x` argument is set, the `position` argument is overridden, and the x-coordinate is set directly. With neither, the x-coordinate of the first label's center is used.
#' @prop set_label_y A function that sets labels to have the same y coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first segment the y coordinate is selected. If the `y` argument is set, the `position` argument is overridden, and the y-coordinate is set directly. With neither, the y-coordinate of the first label's center is used.
#' @prop tibble Gets a tibble (data.frame) containing parameters and styles used by `ggarrow::geom_arrow_segment`
#' @export
#' @returns ob_segment object
#' @examples
#' s <- ob_segment(ob_point(0, 0), ob_point(3, 2))
#' ggdiagram() + s + s@midpoint(c(0.25, 0.5, 0.75))
#' # Several segments with arrowheads
#' s2 <- ob_segment(
#'   ob_point(0, c(0, 1)),
#'   ob_point(3, c(0, 1)),
#'   color = c("firebrick", "steelblue"),
#'   arrow_head = ggarrow::arrow_head_wings()
#' )
#' ggdiagram() + s2
#' @template properties
ob_segment <- S7::new_class(
  name = "ob_segment",
  parent = shape,
  package = "ggdiagram",
  properties = rlang::inject(
    list(
      !!!sg_props$primary,
      !!!sg_props$extra,
      !!!label_end_props,
      !!!sg_props$styles,
      !!!sg_props$derived,
      !!!sg_props$funs,
      !!!sg_props$info
    )
  ),
  constructor = function(
    p1 = S7::class_missing,
    p2 = S7::class_missing,
    label = character(0),
    label_sloped = logical(0),
    from_label = list(),
    to_label = list(),
    alpha = numeric(0),
    arrow_head = class_arrowhead(ggarrow::arrow_head_minimal(90)),
    arrow_fins = list(),
    arrowhead_length = diagram_option("arrowhead_length"),
    distort = character(0),
    force_arrow = logical(0),
    gradient = list(),
    length_head = numeric(0),
    length_fins = numeric(0),
    color = character(0),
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
    x = numeric(0),
    y = numeric(0),
    xend = numeric(0),
    yend = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, sg_styles)
    id <- as.character(id)

    if ((length(x) > 0) || (length(y) > 0)) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      p1 <- ob_point(fast_tibble(x = x, y = y))
    }

    if ((length(xend) > 0) || (length(yend) > 0)) {
      if (length(xend) == 0) {
        xend <- 0
      }
      if (length(yend) == 0) {
        yend <- 0
      }
      p2 <- ob_point(tibble::tibble(x = xend, y = yend))
    }

    if (length(p1) == 0) {
      cli::cli_abort("{.arg p1} must be an {.cls ob_point} object with one or more points.")
    } else {
      if (length(p2) == 0) {
        if (p1@length < 2) {
          cli::cli_abort(
            "If {.arg p2} is missing, {.arg p1} must be an {.cls ob_point} object with 2 or more points."
          )
        } else {
          p2 <- p1
          p2 <- set_props(
            p2,
            x = p2@x[-1],
            y = p2@y[-1],
            alpha = p2@alpha[-1],
            color = p2@color[-1],
            shape = p2@shape[-1],
            size = p2@size[-1],
            stroke = p2@stroke[-1]
          )
          n <- p1@length * -1
          p1 <- set_props(
            p1,
            x = p1@x[n],
            y = p1@y[n],
            alpha = p1@alpha[n],
            color = p1@color[n],
            shape = p1@shape[n],
            size = p1@size[n],
            stroke = p1@stroke[n]
          )
        }
      }
    }

    user_overrides <- rlang::list2(...)



    # Points' styles, then `style` (with the defaults of unsupplied
    # arguments beneath it), then supplied arguments, then `...` (ARG-2a)
    s_style <- p1@style +
      p2@style +
      style +
      ob_style(
        id = id,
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
        stroke_width = stroke_width
      ) +
      rlang::inject(ob_style(!!!user_overrides))

    # It is confusing the points have no color to inherit no color
    # So unless the color is explicitly set to NA (by the `color` argument,
    # its default set with redefault(), or `...`), the default color is black.
    # A color in `style` does not count, as before.
    default_color <- eval(formals(sys.function())$color)
    color_set <- length(color) > 0 ||
      length(default_color) > 0 ||
      length(user_overrides[["color"]]) > 0

    if (all(is.na(s_style@color)) && !color_set) {
      s_style@color <- "black"
    }

    d <- get_non_empty_tibble(list(
      p1x = p1@x,
      p1y = p1@y,
      p2x = p2@x,
      p2y = p2@y
    ))

    d_names <- colnames(d)

    non_empty_list <- get_non_empty_props(s_style)

    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
      if ("arrow_head" %in% colnames(d)) {
        d <- dplyr::mutate(
          d,
          arrow_head = purrr::map(arrow_head, class_arrowhead)
        )
      }
      if ("arrow_fins" %in% colnames(d)) {
        d <- dplyr::mutate(
          d,
          arrow_fins = purrr::map(arrow_fins, class_arrowhead)
        )
      }
    }
    pos <- 0.5
    own_color <- label_own_color(label)
    sloped_given <- label_sloped
    if (length(label_sloped) == 0) {
      label_sloped <- S7::S7_inherits(label, ob_label) || text_slopes(label)
    }

    if (S7::S7_inherits(label, ob_label)) {
      pos <- label@position
      pos[is.na(pos)] <- 0.5
      if (all(label@center == ob_point(0, 0))) {
        label@center <- midpoint(p1, p2, position = pos)
      }
      # a label with an angle keeps it, unless it is set to slope
      if (length(label@angle) == 0) {
        label <- fill_label_sloped(label, label_sloped)
      }
      slopes <- label@sloped %in% TRUE
      if (any(slopes)) {
        th <- upright_angle((p2 - p1)@theta)@degree
        k <- max(length(th), length(slopes), label@length)
        slopes <- rep_len(slopes, k)
        own <- if (length(label@angle) == 0) 0 else c(degree(label@angle)@degree)
        label@angle <- if (all(slopes)) {
          upright_angle((p2 - p1)@theta)
        } else {
          degree(ifelse(slopes, rep_len(th, k), rep_len(own, k)))
        }
      }
      label@style <- s_style + label@style
    } else {
      if (length(label) > 0) {
        th <- degree(0)
        if (all(label_sloped)) {
          th <- upright_angle((p2 - p1)@theta)
        } else if (any(label_sloped)) {
          k <- max(length(label), length(label_sloped), nrow(d))
          th <- upright_angle((p2 - p1)@theta)@degree
          th <- degree(ifelse(rep_len(label_sloped, k), rep_len(th, k), 0))
        }
        # an unstyled center: a midpoint carries the style of p1 (e.g., a
        # point on a shape's edge with color = NA), which would override
        # the segment's own style
        m <- midpoint(p1, p2, position = pos)
        label <- ob_label(
          label = label,
          center = ob_point(m@x, m@y),
          vjust = ifelse(label_sloped, 0, 0.5),
          sloped = one_if_same(label_sloped),
          angle = th,
          # NA among other colors would be filled with a default
          fill = if (all(label_sloped)) NA else ifelse(label_sloped, "transparent", label_page_fill)
        )

        label@style <- s_style + label@style
      } else {
        label = character(0)
      }
    }

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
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

    p1 <- set_props(p1, x = d$p1x, y = d$p1y)
    p2 <- set_props(p2, x = d$p2x, y = d$p2y)

    S7::new_object(
      S7::S7_object(),
      p1 = p1,
      p2 = p2,
      label = label,
      label_sloped = sloped_given,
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

# arithmetic ----
purrr::walk(list(base::`+`, `-`, `*`, `/`, `^`), \(operator) {
  # method<- replaces this binding; keep operator callable in the methods.
  generic <- operator

  S7::method(generic, list(ob_segment, ob_segment)) <- function(e1, e2) {
    # nocov start
    e2@p1 <- operator(e1@p1, e2@p1)
    e2@p2 <- operator(e1@p2, e2@p2)
    e2@style <- e1@style + e2@style
    e2
  } # nocov end
})

# Moving a segment by a point keeps its label, id, and other properties
S7::method(`+`, list(ob_segment, ob_point)) <- function(e1, e2) {
  e1 <- set_props(e1, p1 = e1@p1 + e2, p2 = e1@p2 + e2)
  move_label(e1, \(p) p + e2)
}

S7::method(`-`, list(ob_segment, ob_point)) <- function(e1, e2) {
  e1 <- set_props(e1, p1 = e1@p1 - e2, p2 = e1@p2 - e2)
  move_label(e1, \(p) p - e2)
}

S7::method(`+`, list(ob_point, ob_segment)) <- function(e1, e2) {
  e2 + e1 # nocov
}

S7::method(`-`, list(ob_point, ob_segment)) <- function(e1, e2) {
  # nocov start
  e1p1 <- e1 - e2@p1
  e1p2 <- e1 - e2@p2
  ob_segment(e1p1, e1p2, style = e2@style)
} # nocov end

S7::method(str, ob_segment) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(object, include = c("p1", "p2")),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev, additional = FALSE)
}

S7::method(midpoint, list(ob_segment, S7::class_missing)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  x@p1@style <- x@p1@style + x@style
  x@p2@style <- x@p2@style + x@style
  midpoint(x@p1, x@p2, position = position, ...)
}

S7::method(get_tibble, ob_segment) <- function(x) {
  x@tibble
}

S7::method(get_tibble_defaults, ob_segment) <- function(x) {
  sp <- ob_style(
    alpha = replace_na(
      as.double(
        ggarrow::GeomArrowSegment$default_aes$alpha
      ),
      1
    ),
    arrow_head = ggarrow::arrow_head_minimal(90),
    arrow_fins = ggarrow::arrow_fins_minimal(90),
    color = replace_na(ggarrow::GeomArrowSegment$default_aes$colour, "black"),
    stroke_color = replace_na(
      ggarrow::GeomArrowSegment$default_aes$colour,
      "black"
    ),
    stroke_width = replace_na(
      ggarrow::GeomArrowSegment$default_aes$stroke_width,
      0.25
    ),
    lineend = "butt",
    linejoin = "round",
    linewidth = replace_na(
      ggarrow::GeomArrowSegment$default_aes$linewidth,
      0.5
    ),
    linewidth_head = replace_na(
      ggarrow::GeomArrowSegment$default_aes$linewidth,
      1
    ),
    linewidth_fins = replace_na(
      ggarrow::GeomArrowSegment$default_aes$linewidth,
      1
    ),
    linetype = replace_na(ggarrow::GeomArrowSegment$default_aes$linetype, 1),
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x", "y", "xend", "yend"))
}


S7::method(as.geom, ob_segment) <- function(x, ...) {
  middle <- label_middle_rows(x)
  d <- label_end_data(get_tibble_defaults(x), always = !is.null(middle))
  if ("arrowhead_length" %in% colnames(d)) {
    d <- dplyr::rename(d, length = arrowhead_length)
  }

  # no arrowhead is a line, not ggarrow's default arrowhead
  overrides <- get_non_empty_props(quiet_style(...))
  if (!("arrow_head" %in% c(colnames(d), names(overrides)))) {
    overrides$arrow_head <- ggarrow::arrow_head_minimal(90)
  }

  gs <- make_geom_helper(
    d = d,
    user_overrides = overrides,
    aesthetics = label_end_aesthetics(x@aesthetics)
  )
  gs <- label_end_layers(gs, x)

  if (S7::S7_inherits(x@label, ob_label)) {
    gl <- as.geom(x@label, label_line = segment_label_line(x), label_middle = middle) |>
      label_middle_layers(gs)
    gs <- list(gs, page_label_layers(gl, x))
  }
  gs
}

#' Turn labels whose `sloped` was changed after their segments were made
#' @param x an [`ob_segment`] with its old label
#' @param label its new label
#' @returns the new label. Where `sloped` has become `TRUE`, its angle is the
#'   segment's, and where it has become `FALSE`, 0.
#' @keywords internal
#' @noRd
slope_changed <- function(x, label) {
  n <- x@length
  old <- x@label@sloped
  new <- label@sloped
  if (
    identical(old, new) || length(old) == 0 || length(new) == 0 ||
      label@length != x@label@length || !identical(label@angle, x@label@angle)
  ) {
    return(label)
  }
  new <- rep_len(new, n)
  changed <- !is.na(new) & !(new == rep_len(old, n)) %in% TRUE
  if (!any(changed)) {
    return(label)
  }
  angle <- if (length(label@angle) == 0) 0 else c(degree(label@angle)@degree)
  to <- ifelse(new, c(upright_angle((x@p2 - x@p1)@theta)@degree), 0)
  label@angle <- degree(ifelse(changed, to, rep_len(angle, n)))
  label
}

#' Turn the sloped labels of segments
#' @param x an [`ob_segment`]
#' @param f takes the labels' angles and gives their new angles
#' @returns the segment, with its level labels as they were
#' @keywords internal
#' @noRd
turn_sloped_labels <- function(x, f) {
  sloped <- x@label_sloped
  if (!S7::S7_inherits(x@label, ob_label) || !any(sloped %in% TRUE)) {
    return(x)
  }
  turned <- upright_angle(f(x@label@angle))
  if (!all(sloped)) {
    old <- c(degree(x@label@angle)@degree)
    turned <- degree(ifelse(rep_len(sloped, length(old)), c(turned@degree), old))
  }
  x@label@angle <- turned
  x
}

#' The ends of the segments whose labels slope with them
#'
#' A label given an angle of its own keeps it.
#' @returns a data frame with a row for each segment (`NA` for a label that
#'   does not slope), or `NULL` if none does. Its last column is how far (mm)
#'   the waves of a wavy line reach to the side.
#' @keywords internal
#' @noRd
segment_label_line <- function(x) {
  turned <- x@label@angle
  sloped <- x@label@sloped %in% TRUE
  if (!any(sloped) || length(turned) == 0) {
    return(NULL)
  }
  if (!S7::S7_inherits(turned, ob_angle)) {
    turned <- degree(turned)
  }
  off <- (turned@degree - (x@p2 - x@p1)@theta@degree) %% 180
  # NA for a segment without a label, among others with one. A label whose
  # angle was changed after its segment was made keeps that angle.
  slopes <- rep_len(sloped, length(off)) & !is.na(off) & pmin(off, 180 - off) < 1e-6
  if (!any(slopes)) {
    return(NULL)
  }
  d <- data.frame(x@p1@x, x@p1@y, x@p2@x, x@p2@y)
  d[!slopes, ] <- NA
  # how far the waves of a wavy line reach, which the label must clear
  reach <- vapply(
    rep_len(if (length(x@distort) == 0) NA_character_ else x@distort, nrow(d)),
    \(w) (read_wave(w)$width %||% 0) / 2,
    numeric(1),
    USE.NAMES = FALSE
  )
  d$reach <- reach
  d
}


S7::method(resect, list(ob_segment, S7::class_numeric)) <- function(
  x,
  distance,
  distance_end = distance
) {
  d <- x@p2 - x@p1
  x@p1 <- x@p1 + ob_polar(theta = d@theta, r = distance)
  x@p2 <- x@p2 + ob_polar(theta = d@theta + turn(0.5), r = distance_end)
  x
}


S7::method(
  nudge,
  list(ob_segment, S7::class_numeric, S7::class_numeric)
) <- function(object, x, y, ...) {
  object + ob_point(x, y)
}

S7::method(
  nudge,
  list(ob_segment, S7::class_missing, S7::class_numeric)
) <- function(object, x, y, ...) {
  object + ob_point(0, y)
}

S7::method(
  nudge,
  list(ob_segment, S7::class_missing, S7::class_missing)
) <- function(object, x, y, ...) {
  object
}


S7::method(
  nudge,
  list(ob_segment, S7::class_numeric, S7::class_missing)
) <- function(object, x, y, ...) {
  object + ob_point(x, 0)
}

S7::method(nudge, list(ob_segment, ob_point, S7::class_missing)) <- function(
  object,
  x,
  y,
  ...
) {
  object + x
}

S7::method(nudge, list(ob_segment, ob_point, S7::class_numeric)) <- function(
  object,
  x,
  y,
  ...
) {
  object + (x + y)
}

S7::method(nudge, list(ob_segment, ob_segment, S7::class_missing)) <- function(
  object,
  x,
  y,
  ...
) {
  object + x
}


S7::method(`[`, ob_segment) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  d <- as.list(slice_styles(x@tibble, i))
  l <- slice_label(x, i)

  z <- rlang::inject(ob_segment(label = l, !!!d))
  z@label_sloped <- pick_label_sloped(x, i)
  z
}


S7::method(`==`, list(ob_segment, ob_segment)) <- function(e1, e2) {
  (e1@p1 == e2@p1) & (e1@p2 == e2@p2) # nocov
}


S7::method(equation, ob_segment) <- function(
  x,
  type = c("y", "general", "parametric"),
  output = c("markdown", "latex"),
  digits = 2
) {
  type <- rlang::arg_match(type, error_call = rlang::caller_env())
  output <- rlang::arg_match(output, error_call = rlang::caller_env())
  equation(
    x@line,
    type = type,
    output = output,
    digits = digits
  )
}
