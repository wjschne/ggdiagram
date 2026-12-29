prop_hjust <- S7::new_property(
  class_numeric_or_character
)

prop_vjust <- S7::new_property(
  class_numeric_or_character
)

# Fast construction ----
#
# Building S7 objects validates every property, which makes the constructors
# of classes with many properties (e.g., ob_style has 50) slow. The helpers
# below build objects by copying a previously constructed (and therefore
# valid) template and overwriting its stored property values. They only do
# so when each new value has a base type that the property's class accepts
# (the same check S7 makes for base-type classes). Otherwise they return
# NULL, and the caller falls back to the regular (validating) constructor,
# which produces the same object or the same error as before.

.ggd_cache <- new.env(parent = emptyenv())

#' @keywords internal
#' @noRd
s7_base_types <- function(cls) {
  if (inherits(cls, "S7_base_class")) {
    return(cls$class)
  }
  if (inherits(cls, "S7_union")) {
    return(unique(unlist(lapply(cls$classes, s7_base_types))))
  }
  character(0)
}

#' @keywords internal
#' @noRd
s7_has_validator <- function(cls) {
  # S7_object's own validator only checks that the object is not corrupt
  while (inherits(cls, "S7_class") && !identical(cls@name, "S7_object")) {
    if (!is.null(cls@validator)) {
      return(TRUE)
    }
    cls <- cls@parent
  }
  FALSE
}

# Base types accepted by each property that is stored directly as an
# attribute (no getter, setter, or validator); NULL for other properties.
#' @keywords internal
#' @noRd
fast_prop_types <- function(cls) {
  key <- paste0("types_", cls@name)
  types <- .ggd_cache[[key]]
  if (is.null(types)) {
    types <- lapply(cls@properties, \(p) {
      if (is.null(p$getter) && is.null(p$setter) && is.null(p$validator)) {
        s7_base_types(p$class)
      } else if (is_prop_color(p)) {
        # its setter only turns a class_color into text, so plain text is
        # stored as the setter would store it
        fast_color_type
      }
    })
    .ggd_cache[[key]] <- types
  }
  types
}

# Stores a valid object of class `cls` to use as a template
#' @keywords internal
#' @noRd
fast_set_template <- function(cls, object) {
  key <- paste0("template_", cls@name)
  if (
    is.null(.ggd_cache[[key]]) &&
      identical(class(object), class_dispatch_names(cls)) &&
      !s7_has_validator(cls)
  ) {
    .ggd_cache[[key]] <- object
  }
  invisible(object)
}

#' @keywords internal
#' @noRd
class_dispatch_names <- function(cls) {
  cl <- character(0)
  while (inherits(cls, "S7_class") && !identical(cls@name, "S7_object")) {
    cl <- c(cl, paste0(cls@package, "::", cls@name))
    cls <- cls@parent
  }
  c(cl, "S7_object")
}

#' @keywords internal
#' @noRd
value_base_type <- function(x) {
  switch(
    typeof(x),
    closure = ,
    special = ,
    builtin = "function",
    typeof(x)
  )
}

# Returns a copy of the template with `values` (a named list of property
# values) stored, or NULL if any value cannot be stored without validation.
#' @keywords internal
#' @noRd
fast_new <- function(cls, values) {
  template <- .ggd_cache[[paste0("template_", cls@name)]]
  if (is.null(template)) {
    return(NULL)
  }
  types <- fast_prop_types(cls)
  nms <- names(values)
  for (i in seq_along(values)) {
    v <- values[[i]]
    nm <- nms[[i]]
    if (identical(v, attr(template, nm, exact = TRUE))) {
      next
    }
    if (identical(types[[nm]], fast_color_type)) {
      # a color property (prop_color()) takes plain text as it is; anything
      # else (e.g., a class_color) goes through its setter
      if (!is.character(v) || is.object(v)) {
        return(NULL)
      }
    } else if (is.null(v) || !(value_base_type(v) %in% types[[nm]])) {
      # Same check S7 makes for base-type classes (and base-type members of
      # unions), which ignores attributes
      return(NULL)
    }
    attr(template, nm) <- v
  }
  template
}

# fast_prop_types() marks color properties (prop_color()) with this
fast_color_type <- "<plain color text>"

#' Is the property one made by prop_color(): text, with a setter that only
#' turns a class_color into text?
#' @keywords internal
#' @noRd
is_prop_color <- function(p) {
  is.null(p$getter) &&
    is.null(p$validator) &&
    is.function(p$setter) &&
    identical(s7_base_types(p$class), "character") &&
    identical(deparse(body(p$setter)), deparse(body(prop_color("color")$setter)))
}

# TRUE if vectors of these sizes can be combined in a tibble
#' @keywords internal
#' @noRd
sizes_compatible <- function(sizes) {
  length(unique(sizes[sizes != 1L])) <= 1L
}

# TRUE if the list's elements can be combined in a tibble without error
#' @keywords internal
#' @noRd
columns_compatible <- function(l) {
  plain <- vapply(
    l,
    \(v) (is.atomic(v) || is.list(v)) && is.null(attributes(v)),
    logical(1)
  )
  if (all(plain)) {
    return(sizes_compatible(lengths(l)))
  }
  tryCatch(
    {
      do.call(vctrs::vec_size_common, unname(l))
      TRUE
    },
    error = function(e) FALSE
  )
}

# ob_style----
#' A property that holds shades, patterns, shadows, or marks, one per object
#'
#' Each is built on an empty list, so one that is set by itself after an
#' object is made (e.g., `x@shadow <- shadow_drop()`) would be kept as an
#' empty list and lost. The setter takes what the constructors take.
#' @param name the name of the property
#' @keywords internal
#' @noRd
pr_spec_list <- function(name) {
  S7::new_property(
    S7::class_list,
    setter = switch(
      name,
      mark = function(self, value) {
        self@mark <- as_mark_list(value)
        self
      },
      pattern = function(self, value) {
        self@pattern <- as_pattern_list(value)
        self
      },
      shade = function(self, value) {
        self@shade <- as_shade_list(value)
        self
      },
      shadow = function(self, value) {
        self@shadow <- as_shadow_list(value)
        self
      }
    )
  )
}

#' ob_style class
#'
#' @param id character string to identify object
#' @param alpha numeric value for alpha transparency
#' @param angle angle of text
#' @param arrow_fins A 2-column matrix of polygon points
#' @param arrow_head A 2-column matrix of polygon points
#' @param arrow_mid A 2-column matrix of polygon points
#' @param arrowhead_length Determines the size of the arrow ornaments. This parameter becomes the `length` parameter in ggarrow functions. Numeric values set the ornament size relative to the linewidth. A [grid::unit] value sets the ornament size in an absolute manner. Segments, paths, Bezier curves, arcs, and connectors default to [arrowhead_length()], which is 7 unless changed with [set_default_arrowhead_length()].
#' @param color character string for color
#' @param distort a wavy, zigzag, or coiled line, made with [wave_snake()], [wave_zigzag()], or [wave_coil()], or named (`"snake"`, `"zigzag"`, or `"coil"`). Also a character string associated with a ggarrow distort function (or a custom distort function with a distort prefix). If the custom function is `distort_mydistortion`, then the `distort` slot here should be `"mydistortion"`.
#' @param family font family
#' @param force_arrow Force arrow to be drawn even if the segment, path, curve, or arc is too short.
#' @param gradient A character vector of 2 or more colors (or a list of such vectors, one per object) that make a smooth color gradient from the arrow's fins to its head. Used by [ob_segment]. Requires a graphics device that supports gradients (e.g., ragg, svg, pdf).
#' @param fill character string for fill color
#' @param fontface Can be plain, bold, italic, or bold.italic
#' @param hjust horizontal justification. 0 means left justified, 1 means right justified, 0.5 means horizontally centered
#' @param justify A numeric(1) between 0 and 1 to control where the arrows should be drawn relative to the path's endpoints. A value of 0 sets the arrow's tips at the path's end, whereas a value of 1 sets the arrow's base at the path's end. From ggarrow.
#' @param label.color Color of label outline.
#' @param label.padding Amount of padding around label. A [grid::unit] vector of length four. Usually created with [`ggplot2::margin`].
#' @param label.margin Amount of distance around label. A [grid::unit] vector of length four. Usually created with [`ggplot2::margin`].
#' @param label.r Radius of rounded corners. Defaults to 0.15 lines.
#' @param label.size Width of label outline.
#' @param length_head Determines the size of the arrow head. Numeric values set the ornament size relative to the linewidth. A [grid::unit] value sets the ornament size in an absolute manner. From ggarrow.
#' @param length_mid Determines the size of the middle arrows. Numeric values set the ornament size relative to the linewidth. A [grid::unit] value sets the ornament size in an absolute manner. From ggarrow.
#' @param length_fins Determines the size of the arrow fins. Numeric values set the ornament size relative to the linewidth. A [grid::unit] value sets the ornament size in an absolute manner. From ggarrow.
#' @param linewidth_fins Line width for arrow fins
#' @param linewidth_head Line width for arrow fins
#' @param lineend Line end style (round, butt, square).
#' @param lineheight Height of line of text
#' @param linejoin Line join style (round, mitre, bevel).
#' @param linewidth Width of lines
#' @param linetype Type of line. Can be specified with either an integer (0-6), a name (0 = blank, 1 = solid, 2 = dashed, 3 = dotted, 4 = dotdash, 5 = longdash, 6 = twodash), a mapping to a discrete variable, or a string of an even number (up to eight) of hexadecimal digits which give the lengths in consecutive positions in the string.
#' @param mark Marks drawn on a line, made with [mark_ticks()], [mark_slash()], [mark_cross()], [mark_chevron()], or [mark_dot()] (or a list of them, one per object). The name of a mark (e.g., `"slash"`) makes that mark with its defaults. Used by segments, arcs, paths, Bézier curves, and functions.
#' @param n Number of points in a polygon, circle, arc, or ellipse
#' @param nudge_x Horizontal adjustment to nudge labels by.
#' @param nudge_y Vertical adjustment to nudge labels by.
#' @param pattern Lines or dots drawn over a shape's fill, made with [pattern_lines()], [pattern_crosshatch()], or [pattern_dots()] (or a list of them, one per object). The name of a pattern (`"lines"`, `"crosshatch"`, or `"dots"`) makes that pattern with its defaults. Used by the same shapes as `shade`. Requires a graphics device that supports clipping paths (e.g., ragg, svg, pdf).
#' @param polar_just an angle, polar point, or point that alters hjust and vjust (polar polar_just not stored in style). A number is read as degrees.
#' @param resect A numeric(1) denoting millimeters or [grid::unit] to shorten the arrow head and fins.
#' @param resect_fins A numeric(1) denoting millimeters or [grid::unit] to shorten the arrow fins
#' @param resect_head A numeric(1) denoting millimeters or [grid::unit] to shorten the arrow head.
#' @param shade A color gradient that fills a shape in place of `fill`, made with [shade_linear()] or [shade_radial()] (or a list of them, one per object). A character vector of colors is the same as `shade_linear(colors)`. Used by circles, ellipses, rectangles, polygons, regular polygons, stars, Reuleaux polygons, intercepts, wedges, and circular segments (not by arcs drawn as lines). Requires a graphics device that supports gradients (e.g., ragg, svg, pdf).
#' @param shadow A shadow drawn under a shape, made with [shadow_drop()] (or a list of them, one per object). `TRUE` makes a drop shadow with the defaults. Used by the same shapes as `shade`.
#' @param shape Point shape type. Can be specified with an integer (between 0 and 25), a single character (which uses that character as the plotting symbol), a . to draw the smallest rectangle that is visible (i.e., about one pixel), an NA to draw nothing, or a mapping to a discrete variable.
#' @param size numeric size
#' @param size.unit How the size aesthetic is interpreted: as points (`"pt"`), millimeters (`"mm"`), centimeters (`"cm"`), inches (`"in"`), or picas (`"pc"`).
#' @param stroke Width of point border line
#' @param stroke_color Color of point border line
#' @param stroke_width Stroke width in arrows
#' @param straight logical. If TRUE, make bzpath label text straight instead of curved.
#' @param text.color Color of label text.
#' @param vjust vertical justification. 0 means bottom aligned, 1 means top aligned, 0.5 means vertically centered
#' @param linetype type of lines
#' @param halign Alignment of the lines of a label's text within its box: 0 (or `"left"`), 0.5 (or `"center"`), or 1 (or `"right"`). If not set, it follows `hjust`.
#' @param valign Where the text of a shape's label goes: 1 (or `"top"`), 0.5 (or `"middle"`), or 0 (or `"bottom"`). The text starts just inside the top (or bottom) edge of the shape, or as near to it as the shape has room for text that wide (e.g., in a circle). With a `text_width` of `Inf`, `halign` puts it in a corner. For labels with the `same_height`, it sets where the text goes in the extra height. If not set, the text is centered on the label's position. It has no effect on other labels.
#' @param text_width Width of a label's text in plot units. Longer text wraps to more lines, at spaces, and the padding is added around it. The font size does not depend on the size of the figure, so the same text takes more lines in a smaller figure. If not set (or `NA`), text is not wrapped. `Inf` makes the label of a shape as wide as the shape has room for: its box, with its padding and margin, is the widest that fits inside the outline around the label's position, at about 70% (`sqrt(0.5)`) of the shape's height there. That is the whole width of a rectangle and the square inside a circle. For a turned shape, give the label the same `angle`. A label that is not inside a closed shape (e.g., on a segment or an arc, or on its own) is not wrapped by `Inf`. Not used by text set along a curve. In a plot made with [ggdiagram()], there is a warning when the plot is drawn if text with a `text_width` of `Inf` does not fit inside its shape.
#' @param center_letters If `TRUE`, a label's text is centered up and down on the letters it has, subscripts and superscripts included. If not set, it is centered on the height of the font, whatever its letters, so numbers and capitals sit a little high, and text with letters or subscripts below the line (e.g., "age") a little low. It suits symbols and numbers in small shapes. Labels in a row (e.g., "Home" and "age") no longer share a baseline with it. The label's box stays where it is. Not used by text set along a curve.
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> `colour`, `label.colour`,
#'   `text.colour`, and `stroke_colour` as other spellings of the color
#'   properties. Other names are ignored with a warning, so that a misspelled
#'   or renamed argument (e.g., `radius` for `vertex_radius` in
#'   [ob_rectangle()]) does not fail silently. Constructors pass their own
#'   `...` here, so they warn too.
#' @export
#' @returns ob_style object
#'
#' A style with an `id` for each of several styles is a set of named
#' styles: `[` chooses some of them by id or position, and [unbind()] splits
#' it into one style for each id. A property with one value for each id is
#' split among them; any other (e.g., one `linewidth`) goes to each.
#' @examples
#' my_style <- ob_style(color = "steelblue", linewidth = 1.5, fill = "lightblue")
#' ggdiagram() +
#'   ob_circle(style = my_style) +
#'   ob_rectangle(x = 3, style = my_style) +
#'   # Arguments win over the style
#'   ob_circle(x = 6, style = my_style, fill = "white")
#'
#' # a set of named styles
#' roles <- ob_style(
#'   id = c("input", "output"),
#'   fill = c("#DEEFEC", "#FFF2E8"),
#'   linewidth = 1
#' )
#' ggdiagram() +
#'   ob_circle(style = roles["input"]) +
#'   ob_circle(x = 3, style = roles["output"])
#' unbind(roles)
ob_style <- S7::new_class(
  name = "ob_style",
  package = "ggdiagram",
  properties = list(
    id = S7::class_character,
    alpha = S7::new_property(S7::class_numeric, default = NULL),
    angle = ob_angle_or_numeric,
    arrow_fins = S7::class_list,
    arrow_head = S7::class_list,
    arrow_mid = S7::class_list,
    color = prop_color("color"),
    distort = S7::class_character,
    family = S7::class_character,
    fill = prop_color("fill"),
    fontface = S7::class_character,
    force_arrow = S7::class_logical,
    gradient = S7::class_list,
    hjust = prop_hjust,
    justify = S7::class_numeric,
    label.color = prop_color("label.color"),
    label.padding = S7::class_list,
    label.margin = S7::class_list,
    label.r = class_numeric_or_unit,
    label.size = class_numeric_or_unit,
    arrowhead_length = class_numeric_or_unit,
    length_head = class_numeric_or_unit,
    length_fins = class_numeric_or_unit,
    length_mid = class_numeric_or_unit,
    lineend = class_numeric_or_character,
    lineheight = S7::class_numeric,
    linejoin = class_numeric_or_character,
    linewidth_fins = S7::class_numeric,
    linewidth_head = S7::class_numeric,
    linewidth = S7::class_numeric,
    linetype = class_numeric_or_character,
    mark = pr_spec_list("mark"),
    n = S7::class_numeric,
    nudge_x = S7::class_numeric,
    nudge_y = S7::class_numeric,
    pattern = pr_spec_list("pattern"),
    polar_just = S7::new_property(
      S7::class_numeric,
      setter = function(self, value) {
        if (length(value) > 0) {
          multiplier <- 1.2
          if (S7::S7_inherits(value, ob_point)) {
            theta = value@theta
            multiplier <- value@r
          } else if (S7::S7_inherits(value, ob_angle)) {
            theta <- value
          } else {
            theta <- degree(value)
          }

          self@vjust = polar2just(theta, multiplier, axis = "v")
          self@hjust = polar2just(theta, multiplier, axis = "h")
        }
        self@polar_just = numeric(0)
        self
      }
    ),
    resect = class_numeric_or_unit,
    resect_fins = class_numeric_or_unit,
    resect_head = class_numeric_or_unit,
    shade = pr_spec_list("shade"),
    shadow = pr_spec_list("shadow"),
    shape = class_numeric_or_character,
    size = class_numeric_or_unit,
    size.unit = class_numeric_or_unit,
    straight = S7::class_logical,
    stroke = S7::class_numeric,
    stroke_color = prop_color("stroke_color"),
    stroke_width = class_numeric_or_unit,
    text.color = prop_color("text.color"),
    vjust = prop_vjust,
    halign = S7::new_property(
      class_numeric_or_character,
      validator = function(value) {
        if (is.character(value)) {
          if (!all(value %in% c("left", "center", "right", NA))) {
            return('must be numbers from 0 to 1, or "left", "center", or "right".')
          }
        } else if (any(value < 0 | value > 1, na.rm = TRUE)) {
          return('must be numbers from 0 to 1, or "left", "center", or "right".')
        }
      }
    ),
    valign = S7::new_property(
      class_numeric_or_character,
      validator = function(value) {
        if (is.character(value)) {
          if (!all(value %in% c("top", "middle", "center", "bottom", NA))) {
            return('must be numbers from 0 to 1, or "top", "middle", or "bottom".')
          }
        } else if (any(value < 0 | value > 1, na.rm = TRUE)) {
          return('must be numbers from 0 to 1, or "top", "middle", or "bottom".')
        }
      }
    ),
    text_width = S7::new_property(
      S7::class_numeric,
      validator = function(value) {
        if (any(value <= 0, na.rm = TRUE)) {
          "must be positive numbers (plot units)."
        }
      }
    ),
    center_letters = S7::class_logical
  ),
  constructor = function(
    id = character(0),
    alpha = numeric(0),
    angle = numeric(0),
    arrow_head = list(),
    arrow_fins = list(),
    arrow_mid = list(),
    color = character(0),
    distort =  character(0),
    family = character(0),
    fill = character(0),
    fontface = character(0),
    force_arrow = logical(0),
    gradient = list(),
    hjust = numeric(0),
    justify = numeric(0),
    label.color = character(0),
    label.margin = list(),
    label.padding = list(),
    label.r = numeric(0),
    label.size = numeric(0),
    arrowhead_length = numeric(0),
    length_head = numeric(0),
    length_fins = numeric(0),
    length_mid = numeric(0),
    lineend = numeric(0),
    lineheight = numeric(0),
    linejoin = numeric(0),
    linewidth_fins = numeric(0),
    linewidth_head = numeric(0),
    linewidth = numeric(0),
    linetype = numeric(0),
    mark = list(),
    n = numeric(0),
    nudge_x = numeric(0),
    nudge_y = numeric(0),
    pattern = list(),
    polar_just = numeric(0),
    resect = numeric(0),
    resect_fins = numeric(0),
    resect_head = numeric(0),
    shade = list(),
    shadow = list(),
    shape = numeric(0),
    size = numeric(0),
    size.unit = numeric(0),
    straight = logical(0),
    stroke = numeric(0),
    stroke_color = character(0),
    stroke_width = numeric(0),
    text.color = character(0),
    vjust = numeric(0),
    halign = numeric(0),
    valign = numeric(0),
    text_width = numeric(0),
    center_letters = logical(0),
    ...
  ) {
    id <- as.character(id)
    if (is.logical(text_width)) {
      text_width <- as.double(text_width)
    }
    the_style <- rlang::list2(...)
    warn_unknown_style_args(names(the_style), rlang::caller_call())
    color <- as.character(the_style$colour %||% color)
    label.color <- as.character(the_style$label.colour %||% label.color)
    text.color <- as.character(the_style$text.colour %||% text.color)
    stroke_color <- as.character(the_style$stroke_colour %||% stroke_color)
    if (is.logical(linetype)) {
      linetype <- as.character(linetype)
    }
    if (is.logical(linewidth)) {
      linewidth <- as.double(linetype)
    }

    if (length(label.padding) > 0) {
      label.padding <- class_margin(label.padding)
    }

    if (length(label.margin) > 0) {
      label.margin <- class_margin(label.margin)
    }

    if (length(polar_just) > 0) {
      if (S7::S7_inherits(polar_just, ob_angle) || is.numeric(polar_just)) {
        polar_just <- ob_polar(theta = degree(polar_just), r = 1.2)
      }
      hjust <- polar2just(polar_just@theta, polar_just@r, axis = "h")
      vjust <- polar2just(polar_just@theta, polar_just@r, axis = "v")
      polar_just <- S7::class_missing
    }

    if (length(arrow_head) > 0) {
      arrow_head <- class_arrowhead(arrow_head)
    }

    if (length(arrow_fins) > 0) {
      arrow_fins <- class_arrowhead(arrow_fins)
    }

    if (length(arrow_mid) > 0) {
      arrow_mid <- class_arrowhead(arrow_mid)
    }

    if (is.character(gradient)) {
      gradient <- list(gradient)
    }

    shade <- as_shade_list(shade)
    shadow <- as_shadow_list(shadow)
    pattern <- as_pattern_list(pattern)
    mark <- as_mark_list(mark)

    if (is.character(angle)) {
      angle <- degree(angle)
    }

    if (S7::S7_inherits(angle, ob_angle)) {
      angle <- c(angle) * 360
    }

    initial_list <- list(
      id = id,
      alpha = alpha,
      color = as.character(color),
      angle = angle,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrow_mid = arrow_mid,
      distort = distort,
      family = family,
      fill = as.character(fill),
      fontface = fontface,
      force_arrow = force_arrow,
      gradient = gradient,
      hjust = hjust,
      justify = justify,
      label.color = as.character(label.color),
      label.padding = label.padding,
      label.margin = label.margin,
      label.r = label.r,
      label.size = label.size,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      length_mid = length_mid,
      lineend = lineend,
      lineheight = lineheight,
      linejoin = linejoin,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linewidth = linewidth,
      linetype = linetype,
      mark = mark,
      n = n,
      nudge_x = nudge_x,
      nudge_y = nudge_y,
      pattern = pattern,
      polar_just = S7::class_missing,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      shade = shade,
      shadow = shadow,
      shape = shape,
      size = size,
      size.unit = size.unit,
      straight = straight,
      stroke = stroke,
      stroke_color = as.character(stroke_color),
      stroke_width = stroke_width,
      text.color = as.character(text.color),
      vjust = vjust,
      halign = halign,
      valign = valign,
      text_width = text_width,
      center_letters = center_letters
    )
    non_empty_list <- get_non_empty_list(initial_list)

    # Fast path: copy a template instead of validating all 49 properties
    if (columns_compatible(non_empty_list)) {
      fast <- fast_new(ob_style, initial_list[names(initial_list) != "polar_just"])
      if (!is.null(fast)) {
        return(fast)
      }
    }

    if (length(non_empty_list) > 0) {
      d <- tibble::tibble(!!!non_empty_list)
    }

    o <- S7::new_object(
      S7::S7_object(),
      id = id,
      alpha = alpha,
      color = as.character(color),
      angle = angle,
      arrow_head = arrow_head,
      arrow_fins = arrow_fins,
      arrow_mid = arrow_mid,
      distort = distort,
      family = family,
      fill = as.character(fill),
      fontface = fontface,
      force_arrow = force_arrow,
      gradient = gradient,
      hjust = hjust,
      justify = justify,
      label.color = as.character(label.color),
      label.padding = label.padding,
      label.margin = label.margin,
      label.r = label.r,
      label.size = label.size,
      arrowhead_length = arrowhead_length,
      length_head = length_head,
      length_fins = length_fins,
      length_mid = length_mid,
      lineend = lineend,
      lineheight = lineheight,
      linejoin = linejoin,
      linewidth_fins = linewidth_fins,
      linewidth_head = linewidth_head,
      linewidth = linewidth,
      linetype = linetype,
      mark = mark,
      n = n,
      nudge_x = nudge_x,
      nudge_y = nudge_y,
      pattern = pattern,
      polar_just = S7::class_missing,
      resect = resect,
      resect_fins = resect_fins,
      resect_head = resect_head,
      shade = shade,
      shadow = shadow,
      shape = shape,
      size = size,
      size.unit = size.unit,
      straight = straight,
      stroke = stroke,
      stroke_color = as.character(stroke_color),
      stroke_width = stroke_width,
      text.color = as.character(text.color),
      vjust = vjust,
      halign = halign,
      valign = valign,
      text_width = text_width,
      center_letters = center_letters
    )
    fast_set_template(ob_style, o)
  }
)

style_all_prop_names <- names(ob_style@properties)
# other spellings ob_style() takes in `...`
style_alias_names <- c("colour", "label.colour", "text.colour", "stroke_colour")

# Warns about names in `...` that are neither style properties nor their
# other spellings. `call` is the call to the function that passed its dots
# on (e.g., `ob_rectangle(...)`), so that the warning names it.
warn_unknown_style_args <- function(nms, call = NULL) {
  nms <- nms[!is.na(nms) & nzchar(nms)]
  unknown <- setdiff(nms, c(style_all_prop_names, style_alias_names))
  if (length(unknown) == 0) {
    return(invisible())
  }
  fn <- tryCatch(rlang::call_name(call), error = function(e) NULL)
  if (is.null(fn)) {
    fn <- "ob_style"
  }
  where <- if (grepl("^[[:alpha:].][[:alnum:]._]*$", fn)) {
    paste0("{.fn ", fn, "}")
  } else {
    "the function"
  }
  cli::cli_warn(
    c(
      paste0(
        "Ignored {.arg {unknown}}: not ",
        if (length(unknown) > 1) "arguments" else "an argument",
        " of ", where, " or ",
        if (length(unknown) > 1) "style properties" else "a style property",
        "."
      ),
      i = "Check the spelling, or see {.fn ob_style} for the style properties."
    ),
    class = "ggdiagram_unknown_style"
  )
}

# ob_style() without the warning, for `as.geom()` methods, whose `...` can
# also hold ggplot2 geom parameters
quiet_style <- function(...) {
  withCallingHandlers(
    ob_style(...),
    ggdiagram_unknown_style = function(w) invokeRestart("muffleWarning")
  )
}
style_prop_names <- setdiff(style_all_prop_names, "polar_just")

#' The styles `i` (positions or ids) of a style with an `id` for each: a
#' property with one value for each id is subset, and any other is kept
#' whole (e.g., one `linewidth` for all)
#' @keywords internal
#' @noRd
style_subset <- function(x, i, call = rlang::caller_env()) {
  ids <- x@id
  n <- length(ids)
  if (n == 0) {
    cli::cli_abort(
      c(
        "A style must have an {.arg id} for each of its styles to be split or subset.",
        i = "For example, {.code ob_style(id = c(\"a\", \"b\"), color = c(\"red\", \"blue\"))}."
      ),
      call = call
    )
  }
  i <- character_index(i, ids, call = call)
  if (is.logical(i)) {
    i <- which(rep_len(i, n))
  }
  i <- seq_len(n)[i]
  if (anyNA(i)) {
    cli::cli_abort("The style has {n} id{?s}; positions must be from 1 to {n}.", call = call)
  }
  props <- get_non_empty_props(x)
  props <- props[setdiff(names(props), "id")]
  p <- lapply(props, \(v) {
    if (n > 1 && length(v) == n) {
      if (is.list(v) && !S7::S7_inherits(v)) v[i] else v[i]
    } else {
      v
    }
  })
  # one style: list-valued properties hold the value itself
  if (length(i) == 1) {
    p <- lapply(p, \(v) if (is.list(v) && !S7::S7_inherits(v) && length(v) == 1 && n > 1) v[[1]] else v)
  }
  rlang::inject(ob_style(id = ids[i], !!!p))
}

#' One style for each id of a style
#' @keywords internal
#' @noRd
style_unbind <- function(x, call = rlang::caller_env()) {
  if (length(x@id) == 0) {
    style_subset(x, 1, call = call)
  }
  lapply(seq_along(x@id), \(i) style_subset(x, i, call = call))
}

S7::method(unbind, ob_style) <- function(x) {
  style_unbind(x)
}

S7::method(`[`, ob_style) <- function(x, i) {
  if (length(x@id) == 0) {
    # without ids, rows of the style's table (e.g., `style[0]`, an empty
    # style, in bind())
    return(data2shape(get_tibble(x)[i, ], ob_style))
  }
  style_subset(x, i)
}
style_class_attr <- c("ggdiagram::ob_style", "S7_object")

S7::method(str, ob_style) <- function(
  object,
  nest.lev = 0,
  additional = FALSE,
  omit = NULL,
  ...
) {
  omit_names <- names(props(object))
  omit <- omit %||%
    Filter(
      \(o_name) {
        length(S7::prop(object, name = o_name)) == 0
      },
      omit_names
    )

  str_properties(object, omit = omit, nest.lev = nest.lev, additional = FALSE)
}

S7::method(print, ob_style) <- function(x, ...) {
  str(x, ...)
  invisible(x)
}

S7::method(`+`, list(ob_style, ob_style)) <- function(e1, e2) {
  # nocov start
  a2 <- attributes(e2)
  if (
    identical(class(e1), style_class_attr) &&
      identical(class(e2), style_class_attr) &&
      length(a2[["polar_just"]]) == 0
  ) {
    # Fast path: a property value of a valid ob_style is valid for any
    # ob_style, so it can be stored without re-validating the object.
    for (p in style_prop_names) {
      v <- a2[[p]]
      if (length(v) > 0) {
        attr(e1, p) <- v
      }
    }
    return(e1)
  }
  pn <- S7::prop_names(e1)
  pnames <- pn[pn != "tibble"]
  for (p in pnames) {
    if (length(S7::prop(e2, p)) > 0) {
      S7::prop(e1, p) <- S7::prop(e2, p)
    }
  }
  e1
} # nocov end


S7::method(`+`, list(S7::class_missing, ob_style)) <- function(e1, e2) {
  e2 # nocov
}

S7::method(`+`, list(ob_style, S7::class_missing)) <- function(e1, e2) {
  e1 # nocov
}

S7::method(`+`, list(S7::class_any, ob_style)) <- function(e1, e2) {
  e2 # nocov
}

S7::method(`+`, list(ob_style, S7::class_any)) <- function(e1, e2) {
  e1 # nocov
}

S7::method(get_tibble, ob_style) <- function(x) {
  d <- get_non_empty_props(x)

  tibble::tibble(!!!d)
}


S7::method(bind, ob_style) <- bind_object

S7::method(as.geom, has_style) <- function(x, ...) {
  d <- get_tibble_defaults(x)
  make_geom_helper(
    d = d,
    user_overrides = get_non_empty_props(quiet_style(...)),
    aesthetics = x@aesthetics
  )
}
