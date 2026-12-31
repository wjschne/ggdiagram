# The `ob_label` class and its methods. What draws labels is in its own files:
# `label_text.R` (what markdown makes of their text), `label_fit.R` (text that
# wraps or fills a shape), `label_draw.R` (the geoms), `label_sizes.R` (boxes
# that share a size), and `label_coord.R` (room for labels in the plot).

# Styles and properties ----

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
  "halign",
  "valign",
  "text_width",
  "center_letters",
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
  omit_names = c("position", "id", "label.margin", "label_middle_row"),
  inherit.aes = FALSE,
  style = lb_styles
)

lb_props <- list(
  # primary ----
  primary = list(
    label = S7::new_property(class = S7::class_character),
    # a label given a center, or moved, is no longer one without a place
    # (label_unplaced())
    center = S7::new_property(
      class = ob_point,
      setter = function(self, value) {
        self@center <- value
        attr(self, "unplaced") <- NULL
        self
      }
    )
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
        sloped = self@sloped,
        straight = self@straight,
        size = self@size,
        text.color = self@text.color,
        vjust = self@vjust,
        halign = self@halign,
        valign = self@valign,
        text_width = self@text_width,
        center_letters = self@center_letters,
        same_width = if (any(self@same_width, na.rm = TRUE)) self@same_width,
        same_height = if (any(self@same_height, na.rm = TRUE)) self@same_height,
        size_group = if (any(c(self@same_width, self@same_height), na.rm = TRUE)) self@size_group,
        id = self@id
      )
      d <- shape_tibble(d)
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
    spacing = S7::new_property(S7::class_numeric),
    sloped = S7::new_property(S7::class_logical),
    same_width = S7::new_property(S7::class_logical, default = FALSE),
    same_height = S7::new_property(S7::class_logical, default = FALSE),
    size_group = S7::new_property(S7::class_list)
  ),
  info = list(
    aesthetics = S7::new_property(
      getter = function(self) {
        class_aesthetics_list(
          geom = geom_label_text,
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
            "nudge_y",
            "halign",
            "text_width",
            "box_width",
            "center_letters"
          ),
          required_aes = c("x", "y", "label"),
          omit_names = c(
            "group", "position", "straight", "id",
            "same_width", "same_height", "size_group", "sloped"
          ),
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
#' @param center [ob_point] indicating the center of the label. The label of a
#'   shape with a center (e.g., the `label` of [ob_rectangle()]) goes at the
#'   center of the shape, with a warning if it has another `center` of its own.
#' @param style a style list
#' @param plot_point plot center [ob_point] (default = FALSE)
#' @param spacing letter spacing for labels used with ob_path and ob_bezier
#' @param position position (0 to 1). Used to position a label on an [ob_segment], [ob_arc], [ob_path], or [ob_bezier] that is not given a `center`. `NA` (the default) means the middle of what is seen of it: if it has an arrowhead at one end, the label is moved away from the head when the figure is drawn, by half of the head's length. Use 0.5 for the middle of the whole arrow, head included.
#' @param sloped If `TRUE`, the label of a line (an [ob_segment], [ob_arc], [ob_path], [ob_bezier], or [ob_function]) slopes with it; if `FALSE`, it is level. `NA`, or no value, leaves it to the line's `label_sloped`. It has no effect on other labels.
#' @param same_width,same_height If `TRUE`, the boxes of the labels are all as wide (or as tall) as the largest of them, so that a column of boxes lines up. The size is worked out when the plot is drawn, connectors end at the edges of the boxes, and `halign` sets where the text goes in the extra width. A label taken from the others (e.g., `x[1]`) keeps the size it has among them. To give labels made separately the same size, bind them: `bind(list(a, b))`. Labels with a `text_width` are left as they are.
#' @param size_group The labels that each label shares its size with, set when labels are taken from an `ob_label` with `[`. It is not meant to be set by hand.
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
#' # Text wrapped to a width in plot units
#' ggdiagram() +
#'   ob_rectangle(
#'     width = 3,
#'     height = 2,
#'     label = ob_label(
#'       "Send the *revised* form to the **review** committee",
#'       text_width = 2.6,
#'       halign = 0
#'     )
#'   )
#' # Text wrapped to the room in its shape
#' ggdiagram() +
#'   ob_circle(
#'     radius = 1.5,
#'     label = ob_label("Send the form to the review committee", text_width = Inf)
#'   )
#' # Headings that line up at the tops of their shapes
#' ggdiagram() +
#'   ob_rectangle(
#'     center = ob_point(c(0, 3.5), 0),
#'     width = 3,
#'     height = 2,
#'     label = ob_label(
#'       c("**Screen**<br>By phone", "**Assess**<br>In two sessions, a week apart"),
#'       text_width = Inf,
#'       valign = "top"
#'     )
#'   )
#' # Boxes with the same width
#' steps <- ob_label(
#'   c("Start", "A much longer step", "Done"),
#'   center = ob_point(0, c(2, 1, 0)),
#'   fill = "lightblue",
#'   same_width = TRUE
#' )
#' ggdiagram() + steps + connect(steps[1:2], steps[2:3])
#' @template properties
ob_label <- S7::new_class(
  name = "ob_label",
  parent = shape,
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
    position = NA_real_,
    sloped = logical(0),
    spacing = numeric(0),
    same_width = FALSE,
    same_height = FALSE,
    size_group = list(),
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
    halign = numeric(0),
    valign = numeric(0),
    text_width = numeric(0),
    center_letters = logical(0),
    style = S7::class_missing,
    x = numeric(0),
    y = numeric(0),
    id = character(0),
    ...
  ) {
    style <- style_with_defaults(style, lb_styles)
    id <- as.character(id)
    same_width <- label_same(same_width, "same_width")
    same_height <- label_same(same_height, "same_height")

    unplaced <- missing(center) && length(x) == 0 && length(y) == 0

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
    # (a label given as a default, as with `redefault()`, is kept)
    if (missing(label) && length(label) == 0) {
      if (is_center_arc) {
        label = as.character(degree(alt_center@theta@degree))
      } else {
        label <- coordinate_text(center@x, center@y)
      }
    }

    d <- fast_tibble(
      x = center@x,
      y = center@y,
      label = as.character(plain_number(label))
    )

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
      label_base_style() +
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
        halign = halign,
        valign = valign,
        text_width = text_width,
        center_letters = center_letters,
        id = id,
        # other spellings (e.g., `colour`), and a warning for unknown names
        ...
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
      non_empty_list$label.margin <- lapply(
        non_empty_list$label.margin,
        class_margin
      )
    }

    if (!is.null(non_empty_list$label.padding)) {
      non_empty_list$label.padding <- lapply(
        non_empty_list$label.padding,
        class_margin
      )
    }

    if (length(non_empty_list) > 0) {
      d <- fast_bind_cols(d, non_empty_list)
    }

    center@x <- d$x
    center@y <- d$y

    lb <- S7::new_object(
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
      halign = d[["halign"]] %||% halign,
      valign = d[["valign"]] %||% valign,
      text_width = d[["text_width"]] %||% text_width,
      center_letters = d[["center_letters"]] %||% center_letters,
      plot_point = plot_point,
      position = position,
      sloped = sloped,
      spacing = spacing,
      same_width = rep_len(same_width, nrow(d)),
      same_height = rep_len(same_height, nrow(d)),
      size_group = size_group,
      id = d[["id"]] %||% id
    )
    if (unplaced) {
      attr(lb, "unplaced") <- TRUE
    }
    lb
  }
)

#' The style every label starts from (beneath its center's style and its
#' arguments): no border, 1pt margins, 2pt padding, and a white fill. Made
#' once and kept, as it is the same for every label.
#' @keywords internal
#' @noRd
label_base_style <- function() {
  s <- .ggd_cache$label_base_style
  if (is.null(s)) {
    s <- ob_style(
      label.color = NA,
      label.margin = class_margin(ggplot2::margin(1, 1, 1, 1, "pt")),
      label.padding = class_margin(ggplot2::margin(2, 2, 2, 2, "pt")),
      fill = label_page_fill
    )
    .ggd_cache$label_base_style <- s
  }
  s
}

label_or_character_or_angle <- S7::new_union(
  ob_label,
  S7::class_character,
  ob_angle
)

# Labels of shapes ----

#' Was the label made without a center, and not placed since?
#'
#' It is at (0, 0) until a shape places it. The mark is cleared when the label
#' is given a center or becomes a shape's (`place_new_label()`), so a label
#' put at (0, 0) on purpose stays there.
#' @keywords internal
#' @noRd
label_unplaced <- function(x) {
  S7::S7_inherits(x, ob_label) && isTRUE(attr(x, "unplaced"))
}

#' Place a label set on a shape after it was made
#'
#' Text, numbers, angles, and an `ob_label` without a center go where the
#' shape's constructor would put them, and look the same. So the constructor
#' does it: the shape is made again with the label, and the label is taken.
#' @param self the shape
#' @param value the label
#' @returns the label, as it was if it has a center or the shape is still
#'   being made (constructors place their labels themselves)
#' @keywords internal
#' @noRd
place_new_label <- function(self, value) {
  # (no label yet, not even an empty one)
  is_new <- is.null(attr(self, "label", exact = TRUE))
  is_text <- (is.character(value) && length(value) > 0) ||
    S7::S7_inherits(value, ob_angle) ||
    is.numeric(value)
  if (
    is_new ||
      !(is_text || label_unplaced(value)) ||
      self@length == 0
  ) {
    # a label in a shape has been placed, or is when it is drawn (on paths),
    # so later changes to it do not place it again
    attr(value, "unplaced") <- NULL
    return(value)
  }
  cls <- rebuild_class(self)
  l <- collapse_vertex_radius(self@tibble)
  l <- l[usable_arg_names(names(l), cls)]
  l$label <- value
  if (S7::prop_exists(self, "label_sloped")) {
    l$label_sloped <- pick_label_sloped(self)
  }
  rlang::inject(cls(!!!l))@label
}

#' The `label` property of shapes
#' @keywords internal
#' @noRd
pr_label <- S7::new_property(
  label_or_character_or_angle,
  setter = function(self, value) {
    self@label <- place_new_label(self, value)
    self
  }
)

# Labels that slope with their lines ----

# Whether a label slopes is kept in the label (`sloped`), one value for each,
# so that it stays with the label when objects are bound or taken apart. The
# `label_sloped` of a line is a view of its labels' values. It also keeps the
# value the line was given, for lines without a label and for labels whose
# `sloped` is not set.

#' One value if they are all the same
#' @keywords internal
#' @noRd
one_if_same <- function(x) {
  if (length(unique(x)) == 1) x[1] else x
}

#' The `label_sloped` property of lines
#' @keywords internal
#' @noRd
pr_label_sloped <- S7::new_property(
  S7::class_logical,
  getter = function(self) {
    given <- attr(self, "label_sloped_given") %||% logical(0)
    if (!S7::S7_inherits(self@label, ob_label)) {
      return(given)
    }
    own <- self@label@sloped
    if (!any(!is.na(own))) {
      return(given)
    }
    n <- max(length(own), length(given))
    own <- rep_len(own, n)
    unset <- is.na(own)
    own[unset] <- if (length(given) > 0) rep_len(given, n)[unset] else TRUE
    if (length(given) > 1) own else one_if_same(own)
  },
  setter = function(self, value) {
    # the constructors set their labels themselves
    is_new <- is.null(attr(self, "label_sloped_given"))
    old <- if (!is_new) self@label_sloped
    attr(self, "label_sloped_given") <- value
    if (!is_new && length(value) > 0 && S7::S7_inherits(self@label, ob_label)) {
      n <- max(length(old), length(value))
      if (n > 0 && !identical(rep_len(old, n), rep_len(value, n))) {
        self@label@sloped <- value
      }
    }
    self
  }
)

#' Set the `sloped` of labels that have none
#' @param label an [`ob_label`]
#' @param label_sloped the value the line was given
#' @keywords internal
#' @noRd
fill_label_sloped <- function(label, label_sloped) {
  own <- label@sloped
  if (length(own) == 0) {
    own <- NA
  }
  n <- max(length(own), length(label_sloped))
  own <- rep_len(own, n)
  unset <- is.na(own)
  own[unset] <- rep_len(label_sloped, n)[unset]
  label@sloped <- one_if_same(own)
  label
}

#' Does text slope beside its segment, or is it short enough to be on it?
#'
#' Labels that belong together look alike, so one long label is enough.
#' @param label text, numbers, or angles. Markdown's marks and HTML tags are
#'   not counted.
#' @returns `TRUE` or `FALSE` (`TRUE` if there is no text)
#' @keywords internal
#' @noRd
text_slopes <- function(label) {
  text <- as.character(label)
  text <- gsub("<[^>]+>", "", gsub("<br ?/?>", " ", text))
  text <- gsub("~~(\\S|\\S.*?\\S)~~", "\\1", text, perl = TRUE)
  text <- gsub("&#?[[:alnum:]]+;", "x", text)
  # subscripts and superscripts (`x~1~`, `x^2^`)
  text <- gsub("([~^])([^~^[:space:]]+)\\1", "\\2", text)
  text <- trimws(gsub("[*_`]", "", text))
  text <- text[!is.na(text) & nzchar(text)]
  length(text) == 0 || any(nchar(text) > diagram_option("short_label"))
}

#' Draw lines whose labels are partly sloped and partly level
#'
#' Text along a curve and level text are drawn by different geoms.
#' @returns the layers of the labels
#' @keywords internal
#' @noRd
mixed_label_layers <- function(x) {
  sloped <- rep_len(x@label_sloped, x@length)
  purrr::map(c(TRUE, FALSE), \(s) {
    layers <- as.geom(x[which(sloped == s)])
    # the first is the lines
    if (is.list(layers) && length(layers) > 1) layers[[2]]
  }) |>
    purrr::compact()
}

# methods ----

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
    color = ink_or(ggtext::GeomRichText$default_aes$colour),
    angle = replace_na(ggtext::GeomRichText$default_aes$angle, degree(0)),
    family = replace_na(ggtext::GeomRichText$default_aes$family, "sans"),
    fill = label_page_fill,
    fontface = "plain",
    hjust = 0.5,
    label.color = diagram_option("ink"),
    label.margin = class_margin(ggplot2::margin(2, 2, 2, 2, "pt")),
    label.padding = class_margin(ggplot2::margin(1, 1, 1, 1, "pt")),
    label.size = 0.25,
    lineheight = 1.2,
    nudge_x = 0,
    nudge_y = 0,
    size = replace_na(ggtext::GeomRichText$default_aes$size, 11 / ggplot2::.pt) * ggplot2::.pt,
    text.color = diagram_option("ink"),
    vjust = 0.5
  )
  get_tibble_defaults_helper(x, sp, required_aes = c("x", "y", "label"))
}


# `label_shape` is the shape that holds the label, which a label with a
# `text_width` of `Inf` fills, and whose top or bottom `valign` puts text at.
# `label_line` has the ends of the segments that
# labels slope with, a data frame with a row for each label.
S7::method(as.geom, ob_label) <- function(
  x,
  ...,
  label_shape = NULL,
  label_line = NULL,
  label_middle = NULL
) {
  overides <- get_non_empty_props(quiet_style(...))
  if ("size" %in% names(overides)) {
    overides$size <- overides$size / ggplot2::.pt
  }

  d <- get_tibble_defaults(x)
  d$label_middle_row <- label_middle
  # NA labels are placeholders for unlabeled objects (e.g., from binding
  # labeled and unlabeled segments); drawing them would only make ggplot2
  # warn about missing values
  # a label with no text (e.g., a covariance without an estimate) has no
  # `label` column
  if (!("label" %in% names(d))) {
    return(list())
  }
  if (!is.null(label_shape)) {
    d <- label_shape_room(d, label_shape)
  }
  if (any(is.infinite(d[["text_width"]]))) {
    d$text_width[is.infinite(d$text_width)] <- NA
  }
  if (!is.null(label_line) && nrow(label_line) == nrow(d)) {
    d[label_line_columns[seq_along(label_line)]] <- label_line
  }
  if (!is.null(label_shape)) {
    d <- label_shape_color(d, x, label_shape)
  }
  d <- d[!is.na(d$label), , drop = FALSE]
  if (nrow(d) == 0) {
    return(list())
  }

  if (any(x@same_width, x@same_height, na.rm = TRUE)) {
    set <- overides
    set$size <- if (!is.null(set$size)) set$size * ggplot2::.pt
    if (!is.null(set$label.padding)) {
      d$label.padding <- rep(list(label_padding_unit(set$label.padding)), nrow(d))
      overides$label.padding <- NULL
    }
    d <- label_share_size(d, set)
  }

  if ("size" %in% colnames(d)) {
    d <- dplyr::mutate(d, size = size / ggplot2::.pt)
  }

  gl <- make_geom_helper(
    d = d,
    aesthetics = x@aesthetics,
    user_overrides = overides
  ) |>
    label_on_paper()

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
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  slice_one(x, i) %||% label_rows(x, i)
}

#' The labels at some positions
#' @param past_end are positions past the last label allowed, as shapes
#'   without one?
#' @returns an `ob_label`, or `character(0)` if none of them has text
#' @keywords internal
#' @noRd
label_rows <- function(x, i, past_end = FALSE, call = rlang::caller_env()) {
  d <- slice_styles(label_keep_size_group(x@tibble), i, past_end = past_end, call = call)

  if (all(is.na(d[["label"]]))) {
    return(character(0))
  }

  l <- as.list(d) |>
    get_non_empty_tibble() |>
    data2shape(ob_label)
  if (label_unplaced(x)) {
    attr(l, "unplaced") <- TRUE
  }
  l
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

  # a new label shares its size as the one it replaces did
  for (n in intersect(c("same_width", "same_height"), names(d))) {
    v[[n]] <- rep_len(d[[n]][i], nrow(v))
  }

  d <- replace_rows(d, i, v)

  if (all(is.na(d$label))) {
    return(character(0))
  }

  as.list(d) |>
    get_non_empty_tibble() |>
    data2shape(ob_label)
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
    same_width = dots$same_width %||% x@same_width,
    same_height = dots$same_height %||% x@same_height,
    style = x@style,
    !!!dots[setdiff(names(dots), c("same_width", "same_height"))]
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
