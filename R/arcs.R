arc_styles <- c(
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
  "pattern",
  "shade",
  "shadow",
  "stroke_color",
  "stroke_width"
)

wedge_styles <- c(
  "alpha",
  "color",
  "fill",
  "linewidth",
  "linetype",
  "pattern",
  "shade",
  "shadow"
)

wedge_aesthetics <- class_aesthetics_list(
  geom = shade_geom(ggplot2::geom_polygon),
  mappable_bare = character(0),
  mappable_identity = c(
    "color",
    "fill",
    "linewidth",
    "linetype",
    "alpha"
  ),
  not_mappable = c(
    "pattern",
    "shade",
    "shadow"
  ),
  required_aes = c(
    "x",
    "y",
    "group"
  ),
  omit_names = c(
    "rule",
    "label",
    "arrow_head",
    "arrow_fins",
    "id"
  ),
  inherit.aes = FALSE,
  style = wedge_styles
)

arc_props <- list(
  # primary ----
  primary = list(
    radius = S7::new_property(class = S7::class_numeric, default = 1),
    start = S7::new_property(class = ob_angle_or_numeric, default = 0),
    end = S7::new_property(class = ob_angle_or_numeric, default = 0)
  ),
  styles = ob_style@properties[arc_styles],
  extra = list(
    label_sloped = pr_label_sloped,
    bend_on_page = S7::new_property(
      class = S7::class_logical,
      default = logical(0)
    ),
    type = S7::new_property(
      class = S7::class_character,
      validator = function(value) {
        if (length(value) != 1) {
          return("The type property must be of length 1.")
        }
        if (!(value %in% c("arc", "wedge", "segment"))) {
          'The type property must be "arc", "wedge", or "segment".'
        }
      }
    )
  ),
  # derived ----
  derived = list(
    apothem = S7::new_property(getter = function(self) {
      ob_segment(
        p1 = self@center,
        p2 = self@chord@midpoint(),
        style = self@style
      )
    }),
    arc_length = S7::new_property(getter = function(self) {
      abs(self@radius) * abs(self@theta@radian)
    }),
    sagitta = S7::new_property(getter = function(self) {
      ob_segment(
        p1 = self@chord@midpoint(),
        p2 = self@midpoint(),
        style = self@style
      )
    }),
    bounding_box = S7::new_property(getter = function(self) {
      d_rect <- self@tibble |>
        dplyr::mutate(
          d = purrr::pmap(
            list(x = x, y = y, r = radius, start = start, end = end, n = n),
            \(x, y, r, start, end, n) {
              theta <- degree(seq(start, end, length.out = n))
              d <- tibble::tibble(
                x = x + cos(theta) * r,
                y = y + sin(theta) * r
              )

              if (self@type == "wedge") {
                d <- dplyr::add_row(d, x = x, y = y)
              }

              dplyr::summarise(
                d,
                xmin = min(x),
                xmax = max(x),
                ymin = min(y),
                ymax = max(y)
              )
            }
          )
        ) |>
        tidyr::unnest(d) |>
        dplyr::summarise(
          xmin = min(xmin),
          xmax = max(xmax),
          ymin = min(ymin),
          ymax = max(ymax)
        )

      ob_rectangle(
        fill = NA,
        southwest = ob_point(d_rect$xmin, d_rect$ymin),
        northeast = ob_point(d_rect$xmax, d_rect$ymax)
      )
    }),
    circle = S7::new_property(getter = \(self) {
      # the arc's label moves from the arc to the center of the circle
      label <- self@label
      if (S7::S7_inherits(label, ob_label)) {
        label@center <- self@center
      }
      ob_circle(
        center = self@center,
        radius = self@radius,
        label = label,
        style = self@style
      )
    }),
    chord = S7::new_property(getter = \(self) {
      ob_segment(self@start_point, self@end_point, style = self@style)
    }),
    length = S7::new_property(
      getter = \(self) {
        nrow(self@tibble)
      }
    ),
    end_point = S7::new_property(
      getter = \(self) {
        self@midpoint(1)
      },
      setter = \(self, value) {
        if (S7::S7_inherits(value, ob_point)) {
          if (
            value@length == self@length || value@length == 1 || self@length == 1
          ) {
            self@center <- self@center + value - self@end_point
          } else {
            cli::cli_abort(
              "The number of points in {.arg end_point} ({value@length}) differs from the number of arcs ({self@length}).",
              call = NULL
            )
          }
        } else {
          cli::cli_abort(
            "{.arg end_point} must be an {.cls ob_point} or {.cls ob_polar} object, not {.obj_type_friendly {value}}.",
            call = NULL
          )
        }
        self
      }
    ),
    polygon = S7::new_property(getter = function(self) {
      d <- self@tibble
      if (!("n" %in% colnames(d))) {
        d$n <- 360L
      }
      d |>
        dplyr::mutate(group = factor(dplyr::row_number())) |>
        dplyr::mutate(
          xy = purrr::pmap(
            list(x, y, radius, start, end, n, type),
            \(X, Y, R, START, END, N, TYPE) {
              THETA <- seq(c(START), c(END), length.out = N)
              dd <- tibble::tibble(
                x = X + cospi(THETA / 180) * R,
                y = Y + sinpi(THETA / 180) * R
              )
              if (TYPE == "wedge") {
                dd <- dplyr::bind_rows(
                  dd,
                  tibble::tibble(x = X, y = Y)
                )
              }
              dd
            }
          )
        ) |>
        dplyr::select(-x, -y) |>
        tidyr::unnest(xy) |>
        dplyr::select(-c(radius, start, end, n, type))
    }),
    start_point = S7::new_property(
      getter = function(self) {
        self@midpoint(0)
      },
      setter = function(self, value) {
        if (S7::S7_inherits(value, ob_point)) {
          if (
            value@length == self@length || value@length == 1 || self@length == 1
          ) {
            self@center <- self@center + value - self@start_point
          } else {
            cli::cli_abort(
              "The number of points in {.arg start_point} ({value@length}) differs from the number of arcs ({self@length}).",
              call = NULL
            )
          }
        } else {
          cli::cli_abort(
            "{.arg start_point} must be an {.cls ob_point} or {.cls ob_polar} object, not {.obj_type_friendly {value}}.",
            call = NULL
          )
        }
        self
      }
    ),
    style = S7::new_property(
      getter = function(self) {
        pr <- purrr::map(arc_styles, prop, object = self) |>
          `names<-`(arc_styles)
        rlang::inject(ob_style(!!!get_non_empty_list(pr)))
      },
      setter = function(self, value) {
        s <- self@style + value
        s_list <- get_non_empty_props(s)
        s_list <- s_list[names(s_list) %in% arc_styles]
        self <- rlang::inject(S7::set_props(self, !!!s_list))
        self
      }
    ),
    theta = S7::new_property(getter = function(self) {
      self@end - self@start
    }),
    tibble = S7::new_property(getter = function(self) {
      if (self@type != "arc") {
        d <- list(
          x = self@center@x,
          y = self@center@y,
          radius = self@radius,
          start = c(self@start) * 360,
          end = c(self@end) * 360,
          alpha = self@alpha,
          color = self@color,
          fill = self@fill,
          linewidth = self@linewidth,
          linetype = self@linetype,
          pattern = self@pattern,
          shade = self@shade,
          shadow = self@shadow,
          n = self@n,
          type = self@type,
          id = self@id
        )
      } else {
        d <- list(
          x = self@center@x,
          y = self@center@y,
          radius = self@radius,
          start = c(self@start) * 360,
          end = c(self@end) * 360,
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
          pattern = self@pattern,
          shade = self@shade,
          shadow = self@shadow,
          n = self@n,
          resect = self@resect,
          resect_fins = self@resect_fins,
          resect_head = self@resect_head,
          stroke_color = self@stroke_color,
          stroke_width = self@stroke_width,
          type = self@type,
          id = self@id,
          from_label = self@from_label,
          to_label = self@to_label,
          bend_on_page = self@bend_on_page
        )
      }
      if (length(self@center@x) == 0) {
        d$type <- character(0)
      }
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
    angle_at = ob_circle@properties$angle_at,
    auto_label = S7::new_property(S7::class_function, getter = function(self) {
      \(
        label = as.character(degree(self@theta)),
        position = 0.5,
        polar_just_angle = (self@midpoint(position) - self@center)@theta,
        polar_just_distance = 1.4,
        ...
      ) {
        mp <- midpoint(self, position = position, ...)
        ob_label(
          center = mp,
          label = label,
          polar_just = ob_polar(
            theta = polar_just_angle,
            r = polar_just_distance
          ),
          ...
        )
      }
    }),
    hatch = S7::new_property(S7::class_function, getter = function(self) {
      \(k = 1, sep = 0.05, height = 0.1, position = 0.5, ...) {
        h <- map_ob(self, \(s) {
          m <- s@midpoint(position = position)
          m_theta <- (m - s@center)@theta
          theta_sep <- sep / s@radius
          theta_width <- c(theta_sep) * (k - 1)
          # sep is a distance along the arc, so sep / radius is in radians
          h_theta <- radian(
            seq(0, theta_width, length.out = k) - theta_width / 2
          ) +
            m_theta

          p_top <- s@normal_at(h_theta, distance = height / 2)
          p_bottom <- s@normal_at(h_theta, distance = height / -2)
          ob_segment(p_top, p_bottom, style = s@style)
        })

        h@style <- h@style + ob_style(lineend = "square", ...)
        h
      }
    }),
    midpoint = S7::new_property(S7::class_function, getter = function(self) {
      \(position = 0.5, ...) {
        m <- self@start@turn + (self@theta@turn * position)
        self@center +
          ob_polar(
            theta = turn(m),
            r = self@radius,
            style = self@style + ob_style(...)
          )
      }
    }),
    normal_at = ob_circle@properties$normal_at,
    place = pr_place,
    point_at = ob_circle@properties$point_at,
    set_label_x = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, x = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_arc} object does not have a label.")
          }
          if (is.null(x)) {
            if (is.null(position)) {
              x <- self[1]@label@center@x
            } else {
              x <- self[1]@midpoint(position)@x
            }
          }
          self@label_sloped = FALSE
          self@label@position <- 0.5
          self@label@center <- intersection(self, ob_line(xintercept = x))
          self
        }
      }
    ),
    set_label_y = S7::new_property(
      S7::class_function,
      getter = function(self) {
        \(position = NULL, y = NULL) {
          if (!S7::S7_inherits(self@label, ob_label)) {
            cli::cli_abort("The {.cls ob_arc} object does not have a label.")
          }
          if (is.null(y)) {
            if (is.null(position)) {
              y <- self[1]@label@center@y
            } else {
              y <- self[1]@midpoint(position)@y
            }
          }
          self@label_sloped = FALSE
          self@label@position <- 0.5
          self@label@center <- intersection(self, ob_line(intercept = y))
          self
        }
      }
    ),
    tangent_at = ob_circle@properties$tangent_at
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
            "x0",
            "y0",
            "r",
            "start",
            "end",
            "label",
            "label_sloped"
          ),
          inherit.aes = FALSE,
          style = arc_styles
        )
      }
    )
  )
)


# ob_arc----

#' ob_arc class
#'
#' Create arcs and wedges
#' @param center point at center of the arc (default = `ob_point(0,0)`)
#' @param radius distance between center and edge arc (default = 1)
#' @param start start angle. Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left"). Defaults to 0.
#' @param end end angle Can be numeric (degrees), [degree], [radian], [turn], or named direction (e.g., "northwest", "east", "below", "left"). Defaults to 0.
#' @param label A character, angle, or label object
#' @param label_sloped If TRUE, label runs along arc.
#' @param from_label,to_label the [`ob_label`] objects the connectors start and end at, if any (one for all, one for each, or a list with `NULL` for those whose end is not at a label). When the plot is drawn, those ends are cut back to the edge of the label's box, which has no size until then. [connect()] sets them for connectors between labels.
#' @param bend_on_page If `TRUE`, the arc is drawn between its two ends with its bend measured on the page, as [connect()] does. On a plot whose axes differ in scale, an arc is otherwise drawn as part of a stretched circle, as it is in the units of the axes. It makes no difference in plots made with [ggdiagram()]. The arc's properties (e.g., `@midpoint()`) are always those of the arc in the units of the axes.
#' @param start_point Specify where arc starts. Overrides `@center`
#' @param end_point Specify where arc ends Overrides `@center`
#' @param n number of points in arc (default = 360)
#' @param type Type of object to drawn. Can be "arc", "wedge", or "segment"
#' @param style an [`ob_style`] object
#' @param x x-coordinate of center point. If specified, overrides x-coordinate of `@center`.
#' @param y x-coordinate of center point. If specified, overrides y-coordinate of `@center`.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> properties passed to style object
#' @inherit ob_style params
#' @prop aesthetics A list of information about the arc's aesthetic properties
#' @prop angle_at A function that finds the angle of the specified point in relation to the arc's center
#' @prop apothem Distance from center to the chord's midpoint
#' @prop arc_length Distance along arc from `start_point` to `end_point`
#' @prop auto_label Places an label at the arc's midpoint
#' @prop bounding_box A rectangle that contains all the arcs
#' @prop chord [`ob_segment`] from `start_point` to `end_point`
#' @prop circle Circle object associated with the arc object
#' @prop geom A function that converts the object to a geom. Any additional parameters are passed to [`ggarrow::geom_arrow`].
#' @prop hatch Superseded by the `mark` property (see [mark_ticks()]), whose marks stay with the line and keep their size and angle however the plot is scaled. `@hatch()` still works, and is useful for marks that should grow with the diagram, because its sizes are in the units of the plot. A function that puts hatch (tally) marks on arcs. Often used to indicate which arcs have the same angle. The `k` parameter controls how many hatch marks to display. The `height` parameter is the length of each hatch mark (default 0.1), centered on the line. The `sep` parameter controls the separation between hatch marks when `k > 1`. Additional parameters sent to [`ob_segment`].
#' @prop length The number of arcs in the arc object
#' @prop midpoint A function that selects 1 or more midpoints of the ob_arc. The `position` argument can be between 0 and 1. Additional arguments are passed to [`ob_point`].
#' @prop point_at A function that finds a point on the arc at the specified angle.
#' @prop polygon A tibble containing information to create all the polygon points in an arc
#' @prop sagitta [`ob_segment`] from `chord` midpoint to [`ob_arc`] midpoint
#' @prop set_label_x A function that sets labels to have the same x coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first arc the x coordinate is selected. If the `x` argument is set, the `position` argument is overridden, and the x-coordinate is set directly.
#' @prop set_label_y A function that sets labels to have the same y coordinate. The `position` argument can be between 0 and 1, indicating how far along on the first arc the y coordinate is selected. If the `y` argument is set, the `position` argument is overridden, and the y-coordinate is set directly.
#' @prop tangent_at A function that finds the tangent line at the specified angle.
#' @prop theta Interior angle (end - start)
#' @prop tibble Gets a [tibble::tibble] or data.frame containing parameters and styles used by [`ggarrow::geom_arrow`].
#' @export
#' @returns ob_arc object
#' @examples
#' ob_arc(start = degree(0), end = degree(60))
#' ob_circular_segment(start = degree(120), end = degree(180))
#' ob_wedge(start = degree(240), end = degree(300))
#' @template properties
ob_arc <- S7::new_class(
  name = "ob_arc",
  package = "ggdiagram",
  parent = centerpoint,
  properties = rlang::list2(
    !!!arc_props$primary,
    !!!arc_props$extra,
    !!!label_end_props,
    !!!arc_props$styles,
    !!!arc_props$derived,
    !!!arc_props$funs,
    !!!arc_props$info
  ),
  constructor = function(
    center = ob_point(0, 0),
    radius = 1,
    start = 0,
    end = 0,
    label = character(0),
    label_sloped = FALSE,
    start_point = S7::class_missing,
    end_point = S7::class_missing,
    n = 360L,
    type = "arc",
    from_label = list(),
    to_label = list(),
    bend_on_page = logical(0),
    alpha = numeric(0),
    arrow_head = list(),
    arrow_fins = list(),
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
    pattern = list(),
    shade = list(),
    shadow = list(),
    stroke_color = character(0),
    stroke_width = numeric(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, arc_styles)
    id <- as.character(id)

    if (!S7::S7_inherits(start, ob_angle)) {
      start <- degree(start)
    }

    if (!S7::S7_inherits(end, ob_angle)) {
      end <- degree(end)
    }

    if (length(x) > 0 || length(y) > 0) {
      if (length(x) == 0) {
        x <- 0
      }
      if (length(y) == 0) {
        y <- 0
      }
      center <- ob_point(fast_tibble(x = x, y = y))
    }

    if (S7::S7_inherits(start_point, ob_point)) {
      c1 <- ob_circle(radius = radius)
      p1 <- c1@point_at(start)
      center <- start_point - p1
    } else if (S7::S7_inherits(end_point, ob_point)) {
      c1 <- ob_circle(radius = radius)
      p2 <- c1@point_at(end)
      center <- end_point - p2
    }

    arc_style <- (if (identical(type, "arc")) center@style else over_default_style(center@style)) +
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
        pattern = pattern,
        shade = shade,
        shadow = shadow,
        stroke_color = stroke_color,
        stroke_width = stroke_width,
        id = id
      ) +
      ob_style(...)

    own_color <- label_own_color(label)
    if (length(label) > 0) {
      if (is.character(label) || is.numeric(label) || S7::S7_inherits(label, ob_angle)) {
        label <- ob_label(label = label)
      }
    }

    non_empty_list <- get_non_empty_props(arc_style)
    d <- fast_tibble(
      x = center@x,
      y = center@y,
      radius = radius,
      start = c(start),
      end = c(end)
    )
    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    label <- centerpoint_label(
      label,
      center = label@center,
      d = d,
      shape_name = "ob_arc"
    )

    # If there is one object but many labels, make multiple objects
    if (S7::S7_inherits(label, ob_label)) {
      if (label@length > 1 && nrow(d) == 1) {
        d <- dplyr::mutate(d, k = label@length) |>
          tidyr::uncount(.data$k)
      }
    }

    # the label of a wedge is on a filled shape, not on a line
    if (identical(type, "arc")) {
      label <- label_line_color(
        label,
        own_color,
        d[["color"]],
        d[["gradient"]],
        nrow(d)
      )
    }

    center <- set_props(center, x = d$x, y = d$y)
    center@style <- arc_style

    if (S7::S7_inherits(start, degree)) {
      start <- degree(d$start * 360)
    } else if (S7::S7_inherits(start, radian)) {
      start <- radian(d$start * 2 * pi)
    } else {
      start <- turn(d$start)
    }

    if (S7::S7_inherits(end, degree)) {
      end <- degree(d$end * 360)
    } else if (S7::S7_inherits(end, radian)) {
      end <- radian(d$end * 2 * pi)
    } else {
      end <- turn(d$end)
    }

    if (S7::S7_inherits(label, ob_label)) {
      label <- fill_label_sloped(label, label_sloped)
      slopes <- label@sloped
      if (all(label@center@x == 0) && all(label@center@y == 0)) {
        pos <- label@position
        pos[is.na(pos)] <- 0.5
        m <- start + ((end - start) * pos)
        label@center <- center + ob_polar(theta = m, r = radius)

        if (all(slopes)) {
          # text along the arc starts its run at position, as on paths
          if (all(length(label@hjust) == 0)) {
            label@hjust <- pos
          }

          if (all(length(label@vjust) == 0)) {
            label@vjust <- 0.5
          }
        } else {
          if (all(length(label@hjust) == 0) && all(length(label@vjust) == 0)) {
            label@hjust <- polar2just(m, 1.4, axis = "h")
            label@vjust <- polar2just(m, 1.4, axis = "v")
            if (any(slopes)) {
              label@hjust <- ifelse(slopes, pos, label@hjust)
              label@vjust <- ifelse(slopes, 0.5, label@vjust)
            }
          } else {
            if (all(length(label@hjust) == 0)) {
              label@hjust <- 0.5
            }

            if (all(length(label@vjust) == 0)) {
              label@vjust <- 0.5
            }
          }
        }
      }
    }

    S7::new_object(
      centerpoint(center = center, label = label),
      label_sloped = label_sloped,
      from_label = label_end_list(from_label, length(d$radius), "from_label"),
      to_label = label_end_list(to_label, length(d$radius), "to_label"),
      bend_on_page = d[["bend_on_page"]] %||% bend_on_page,
      radius = d$radius,
      start = start,
      end = end,
      type = type[1],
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
      pattern = d[["pattern"]] %||% pattern,
      shade = d[["shade"]] %||% shade,
      shadow = d[["shadow"]] %||% shadow,
      stroke_color = d[["stroke_color"]] %||% stroke_color,
      stroke_width = d[["stroke_width"]] %||% stroke_width,
      id = d[["id"]] %||% id
    )
  }
)


S7::method(str, ob_arc) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = omit_props(
    object,
    include = c("center", "radius", "start", "end", "theta")
  ),
  ...
) {
  str_properties(object, omit = omit, nest.lev = nest.lev)
}

S7::method(as.geom, ob_arc) <- function(x, ...) {
  d <- get_tibble_defaults(x)
  if ("arrowhead_length" %in% colnames(d)) {
    d <- dplyr::rename(d, length = arrowhead_length)
  }

  d <- d |>
    dplyr::mutate(group = factor(dplyr::row_number())) |>
    dplyr::mutate(
      xy = purrr::pmap(
        list(x0, y0, r, start, end, n),
        \(X0, Y0, R, START, END, N) {
          THETA <- seq(c(START), c(END), length.out = N)
          dd <- tibble::tibble(
            x = X0 + cos(THETA) * R,
            y = Y0 + sin(THETA) * R
          )

          if (x@type == "wedge") {
            dd <- dplyr::bind_rows(
              dd,
              tibble::tibble(x = X0, y = Y0)
            )
          }
          dd
        }
      )
    ) |>
    tidyr::unnest(xy) |>
    dplyr::select(-c(x0, y0, r, start, end, n))
  sweeps <- page_sweeps(x)
  middle <- if (all(x@type == "arc")) label_middle_rows(x)
  d <- label_end_data(d, always = !is.null(middle))
  d$bend_on_page <- NULL

  overrides <- get_non_empty_props(quiet_style(...))

  if (all(x@type != "arc")) {
    arc_aesthetics <- wedge_aesthetics
  } else {
    if (!("arrow_head" %in% c(colnames(d), names(overrides)))) {
      overrides$arrow_head <- ggarrow::arrow_head_minimal(90)
    }
    arc_aesthetics <- label_end_aesthetics(x@aesthetics)
  }

  gc <- make_geom_helper(
    d = d,
    user_overrides = overrides,
    aesthetics = arc_aesthetics
  )
  gc <- page_bend_layers(label_end_layers(gc, x), sweeps)

  if (S7::S7_inherits(x@label, ob_label)) {
    if (length(unique(x@label_sloped)) > 1) {
      return(list(gc, mixed_label_layers(x)))
    }
    if (all(x@label_sloped)) {
      d <- x@polygon |>
        dplyr::select(group, x, y) |>
        tidyr::nest(.by = group) |>
        dplyr::bind_cols(
          label_tibble_on_curve(x@label) |>
            dplyr::select(-c(x, y))
        )
      d$label_middle_row <- middle

      if (!("hjust" %in% colnames(d))) {
        pos <- x@label@position
        pos[is.na(pos)] <- 0.5
        d <- dplyr::mutate(d, hjust = pos)
      }

      d <- tidyr::unnest(d, data)

      if ("size" %in% colnames(d)) {
        d <- dplyr::mutate(d, size = size / ggplot2::.pt)
      }

      d <- textpath_label_names(d)
      if (!("boxcolour" %in% colnames(d))) {
        d <- dplyr::mutate(d, boxcolour = NA)
      }

      if (!("label.padding" %in% colnames(d))) {
        d <- dplyr::mutate(d, label.padding = ggplot2::unit(2, "pt")) # nocov
      }

      d <- dplyr::mutate(
        d,
        label.padding = purrr::map_dbl(label.padding, \(lp) margin_points(lp) / 96)
      )

      gl <- make_geom_helper(
        d,
        aesthetics = gtextcurve_aes,
        user_overrides = NULL
      ) |>
        page_bend_layers(sweeps) |>
        label_middle_layers(gc)
    } else {
      gl <- as.geom(x@label, label_line = arc_label_line(x, sweeps), label_middle = middle) |>
        label_middle_layers(gc)
    }

    gc <- list(gc, page_label_layers(gl, x))
  }
  gc
}

S7::method(get_tibble, ob_arc) <- function(x) {
  x@tibble |>
    dplyr::rename(r = radius) |>
    dplyr::mutate(start = pi * start / 180, end = pi * end / 180) |>
    dplyr::select(-type)
}

S7::method(get_tibble_defaults, ob_arc) <- function(x) {
  sp <- ob_style(
    alpha = replace_na(as.double(ggarrow::GeomArrow$default_aes$alpha), 1),
    arrow_head = ggarrow::arrow_head_minimal(90),
    arrow_fins = ggarrow::arrow_fins_minimal(90),
    color = ink_or(ggarrow::GeomArrow$default_aes$colour),
    stroke_color = ink_or(ggarrow::GeomArrow$default_aes$colour),
    stroke_width = replace_na(
      ggarrow::GeomArrow$default_aes$stroke_width,
      0.25
    ),
    lineend = "butt",
    linejoin = "round",
    linewidth = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 0.5),
    linewidth_head = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 1),
    linewidth_fins = replace_na(ggarrow::GeomArrow$default_aes$linewidth, 1),
    linetype = replace_na(ggarrow::GeomArrow$default_aes$linetype, 1),
    n = 360L
  )
  d <- get_tibble_defaults_helper(
    x,
    sp,
    required_aes = c("x0", "y0", "r", "start", "end", "group")
  )
  # wedges and circular segments are closed shapes (ARG-2c)
  if (all(x@type != "arc")) {
    d <- default_outline(d, "unfilled")
  }
  d
}

S7::method(midpoint, list(ob_arc, S7::class_missing)) <- function(
  x,
  y,
  position = 0.5,
  ...
) {
  x@midpoint(position = position, ...)
}

S7::method(`[`, ob_arc) <- function(x, i) {
  i <- character_index(i, x@id)
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  one <- slice_one(x, i)
  if (!is.null(one)) {
    return(one)
  }
  z <- data2shape(slice_styles(x@tibble, i), ob_arc)
  z@start <- x@start[i]
  z@end <- x@end[i]
  z@label <- slice_label(x, i)
  z@type <- x@type
  z@label_sloped <- pick_label_sloped(x, i)
  z
}

# ob_wedge ----

#' ob_wedge
#' @rdname ob_arc
#' @export
ob_wedge <- redefault(ob_arc, type = "wedge")

# ob_circular_segment ----

#' ob_circular_segment
#' @rdname ob_arc
#' @export
ob_circular_segment <- redefault(ob_arc, type = "segment")
