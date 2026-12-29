# Room for labels in the plot ----

# A plot's limits come from the points of its layers, so a label's text,
# which has no size in data units, could run off the figure. ggdiagram()
# draws with CoordDiagram, a coord_equal() that measures the boxes of its
# labels (in mm, on the device the plot is being drawn on) when the plot is
# built, and widens the limits until each box fits.

# columns of a label layer's data that carry what its box is measured with
label_line_columns <- c("label_line_x", "label_line_y", "label_line_xend", "label_line_yend", "label_line_reach", "label_line_sweep", "label_line_position", "label_line_just")
label_box_columns <- c(label_line_columns, "label_middle_row", "label_box_padding", "label_box_margin", "label_box_text_width", "label_box_width", "label_box_valign", "label_box_outline")

#' The boxes (mm) of the labels in a plot's layers, measured on the current
#' device, beside their points
#'
#' @param data the layers' data, as a coord's `setup_params()` gets it
#' @returns `NULL`, or a data frame with each label's point (`x`, `y`) and
#'   how far its box reaches from it (mm) to the `left`, `right`, `down`,
#'   and `up`. When a label has a `text_width`, its box depends on how many
#'   mm a plot unit is, so a list of two functions of that number is returned
#'   instead: `measure()` wraps the text and keeps its height (`NULL` for no
#'   height), and `at()` gives the data frame, with the heights last measured.
#' @keywords internal
#' @noRd
label_boxes_mm <- function(data) {
  labeled <- Filter(\(d) is.data.frame(d) && "label_box_padding" %in% names(d), data)
  if (length(labeled) == 0 || grDevices::dev.cur() == 1) {
    return(NULL)
  }
  defaults <- ggtext::GeomRichText$default_aes
  default_of <- function(name) {
    v <- defaults[[name]]
    # ggplot2 4.0 defaults can refer to the theme (from_theme()); ggdiagram()
    # sets the font size and family itself
    if (is.numeric(v) || is.character(v)) v else NULL
  }
  parts <- purrr::map(labeled, \(d) {
    n <- nrow(d)
    col <- function(name, default) {
      v <- d[[name]] %||% default_of(name) %||% default
      rep_len(v, n)
    }
    label <- as.character(col("label", ""))
    size <- as.numeric(col("size", 11 / ggplot2::.pt))
    family <- as.character(col("family", ""))
    fontface <- col("fontface", 1)
    lineheight <- as.numeric(col("lineheight", 1.2))
    angle <- as.numeric(col("angle", 0))
    angle[is.na(angle)] <- 0
    text_width <- as.numeric(col("label_box_text_width", NA_real_))
    box_width <- as.numeric(col("label_box_width", NA_real_))
    is_box <- !is.na(box_width)
    text_width[is_box] <- box_width[is_box]
    pad <- d$label_box_padding
    mar <- d$label_box_margin
    # width and height (mm) of a label's box, its text wrapped to `width` mm
    size_of <- function(i, width = NA) {
      if (is.na(label[i]) || !nzchar(label[i])) {
        return(c(0, 0))
      }
      args <- list(
        label_richtext(label[i]),
        padding = pad[[i]] %||% grid::unit(c(0.25, 0.25, 0.25, 0.25), "lines"),
        margin = mar[[i]] %||% grid::unit(c(0, 0, 0, 0), "lines"),
        gp = grid::gpar(
          fontsize = size[i] * ggplot2::.pt,
          fontfamily = family[i],
          fontface = fontface[i],
          lineheight = lineheight[i]
        )
      )
      g <- if (is.na(width)) {
        do.call(gridtext::richtext_grob, args)
      } else {
        do.call(wrapped_label_grob, c(args, list(width = grid::unit(width, "mm"), is_box = is_box[i])))
      }
      c(
        grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
        grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
      )
    }
    wraps <- !is.na(text_width) & !is.na(label) & nzchar(label)
    wh <- purrr::map(seq_len(n), \(i) if (wraps[i]) c(0, 0) else size_of(i))
    list(
      x = d$x,
      y = d$y,
      hjust = purrr::map_dbl(col("hjust", 0.5), just_number),
      vjust = purrr::map_dbl(col("vjust", 0.5), just_number),
      angle = angle * pi / 180,
      w = purrr::map_dbl(wh, 1),
      h = purrr::map_dbl(wh, 2),
      wraps = wraps,
      text_width = text_width,
      size_of = size_of
    )
  })

  at <- function(mm = NULL) {
    boxes <- do.call(rbind, purrr::map(parts, \(b) {
      # `w` of a wrapped label is its padding and margin; its text is added
      w <- b$w
      w[b$wraps] <- w[b$wraps] + b$text_width[b$wraps] * mm
      box_reaches(b$x, b$y, w, b$h, b$hjust, b$vjust, b$angle)
    }))
    boxes[is.finite(boxes$x) & is.finite(boxes$y), , drop = FALSE]
  }
  if (!any(purrr::map_lgl(parts, \(b) any(b$wraps)))) {
    boxes <- at()
    return(if (nrow(boxes) == 0) NULL else boxes)
  }
  measure <- function(mm = NULL) {
    parts <<- purrr::map(parts, \(b) {
      for (i in which(b$wraps)) {
        if (is.null(mm)) {
          b$w[i] <- b$h[i] <- 0
        } else {
          wh <- b$size_of(i, b$text_width[i] * mm)
          b$w[i] <- wh[1] - b$text_width[i] * mm
          b$h[i] <- wh[2]
        }
      }
      b
    })
  }
  if (nrow(at(1)) == 0) NULL else list(measure = measure, at = at)
}

#' How far boxes reach from their labels' points
#' @param x,y the labels' points
#' @param w,h the boxes' widths and heights (mm)
#' @param hjust,vjust where in its box each label's point is (0 to 1)
#' @param a the angles the boxes are turned (radians)
#' @returns a data frame with `x`, `y`, `left`, `right`, `down`, and `up`
#' @keywords internal
#' @noRd
box_reaches <- function(x, y, w, h, hjust, vjust, a) {
  # the corners of each box around its point, turned with the label
  corner <- function(cx, cy) {
    list(x = cx * cos(a) - cy * sin(a), y = cx * sin(a) + cy * cos(a))
  }
  cs <- list(
    corner(-hjust * w, -vjust * h),
    corner((1 - hjust) * w, -vjust * h),
    corner(-hjust * w, (1 - vjust) * h),
    corner((1 - hjust) * w, (1 - vjust) * h)
  )
  xs <- do.call(cbind, purrr::map(cs, "x"))
  ys <- do.call(cbind, purrr::map(cs, "y"))
  data.frame(
    x = x,
    y = y,
    left = pmax(0, -apply(xs, 1, min)),
    right = pmax(0, apply(xs, 1, max)),
    down = pmax(0, -apply(ys, 1, min)),
    up = pmax(0, apply(ys, 1, max))
  )
}

#' Limits that leave room for labels' boxes
#'
#' The panel's size is taken as the device's, less ggdiagram's margins. With
#' equal scales, a data unit is as many mm as the panel's width (or height)
#' over the expanded range that fills it; widening the limits shrinks the
#' unit, so they are widened again until every box fits. A wrapped label
#' (`text_width`) is as wide in data units whatever the limits, but takes
#' more lines when the unit shrinks, so its height is measured again until
#' the unit settles. Text too long for the figure would shrink the unit
#' without end (narrower text, more lines, a smaller unit), so when the unit
#' falls below a third of what the labels' widths alone allow, or does not
#' settle, the limits make room for the widths only, and the text runs over.
#' @param x,y the ranges of the data (without expansion)
#' @param boxes from label_boxes_mm()
#' @param ratio the coord's aspect ratio (y units per x unit)
#' @param expand the share of the range added on each side (ggplot2's 5%)
#' @returns `NULL` if the boxes fit, else a list of `x` and `y` limits
#' @keywords internal
#' @noRd
label_room_limits <- function(x, y, boxes, ratio = 1, expand = 0.05,
                              panel = grDevices::dev.size("in") * 25.4 - 2 * 5.5 / ggplot2::.pt) {
  if (is.null(boxes) || any(!is.finite(c(x, y))) || any(panel <= 0)) {
    return(NULL)
  }
  # mm per x unit; a y unit is `ratio` x units on screen
  unit_mm <- function(lim_x, lim_y) {
    span_x <- max(diff(lim_x), 1e-9) * (1 + 2 * expand)
    span_y <- max(diff(lim_y), 1e-9) * (1 + 2 * expand)
    min(panel[1] / span_x, panel[2] / (span_y * ratio))
  }
  widen <- function(boxes_at) {
    lim_x <- x
    lim_y <- y
    for (k in 1:20) {
      s <- unit_mm(lim_x, lim_y)
      b <- boxes_at(s)
      new_x <- c(
        min(x[1], b$x - b$left / s),
        max(x[2], b$x + b$right / s)
      )
      new_y <- c(
        min(y[1], b$y - b$down / (s * ratio)),
        max(y[2], b$y + b$up / (s * ratio))
      )
      span <- max(diff(lim_x), diff(lim_y), 1e-9) * (1 + 2 * expand)
      done <- max(abs(c(new_x - lim_x, new_y - lim_y))) < 1e-6 * span
      lim_x <- new_x
      lim_y <- new_y
      if (done) {
        break
      }
    }
    list(x = lim_x, y = lim_y)
  }
  if (is.data.frame(boxes)) {
    lims <- widen(\(s) boxes)
  } else {
    boxes$measure(NULL)
    widths_only <- widen(boxes$at)
    lims <- widths_only
    s <- unit_mm(lims$x, lims$y)
    smallest <- s / 3
    settled <- FALSE
    for (k in 1:10) {
      boxes$measure(s)
      lims <- widen(boxes$at)
      s_new <- unit_mm(lims$x, lims$y)
      settled <- abs(s_new - s) < 1e-3 * s
      s <- s_new
      if (settled || s < smallest) {
        break
      }
    }
    if (!settled || s < smallest) {
      lims <- widths_only
    }
  }
  lim_x <- lims$x
  lim_y <- lims$y
  if (isTRUE(all.equal(c(lim_x, lim_y), c(x, y)))) {
    return(NULL)
  }
  list(x = lim_x, y = lim_y)
}

#' Values as their scale changes them (e.g., their logs)
#' @keywords internal
#' @noRd
on_scale <- function(scale, x) {
  if (scale$is_discrete()) {
    return(x)
  }
  change <- scale$get_transformation()
  # numbers on an axis of dates or times are already what dates become
  if (is.numeric(x) && change$name %in% c("date", "time", "hms")) x else change$transform(x)
}

#' Labels' boxes with their points as the scales change them
#'
#' A coord sees the data before it goes through the scales, but works with
#' ranges that have been through them.
#' @param boxes from label_boxes_mm()
#' @keywords internal
#' @noRd
boxes_on_scales <- function(boxes, scale_x, scale_y) {
  if (is.null(boxes)) {
    return(NULL)
  }
  change <- function(b) {
    b$x <- on_scale(scale_x, b$x)
    b$y <- on_scale(scale_y, b$y)
    b
  }
  if (is.data.frame(boxes)) {
    change(boxes)
  } else {
    list(measure = boxes$measure, at = \(...) change(boxes$at(...)))
  }
}

#' The coord ggdiagram() draws with: coord_equal(), with room for labels
#' @keywords internal
#' @noRd
CoordDiagram <- ggplot2::ggproto(
  "CoordDiagram",
  ggplot2::CoordCartesian,
  setup_params = function(self, data) {
    params <- ggplot2::ggproto_parent(ggplot2::CoordCartesian, self)$setup_params(data)
    params$label_boxes <- label_boxes_mm(data)
    params
  },
  setup_data = function(self, data, params = list()) {
    data <- ggplot2::ggproto_parent(ggplot2::CoordCartesian, self)$setup_data(data, params)
    label_find_behind(data)
  },
  setup_panel_params = function(self, scale_x, scale_y, params = list()) {
    parent <- ggplot2::ggproto_parent(ggplot2::CoordCartesian, self)
    room <- NULL
    if (
      !is.null(params$label_boxes) &&
        is.null(self$limits$x) && is.null(self$limits$y) &&
        scale_x$is_discrete() == FALSE && scale_y$is_discrete() == FALSE
    ) {
      room <- label_room_limits(
        scale_x$dimension(),
        scale_y$dimension(),
        boxes_on_scales(params$label_boxes, scale_x, scale_y),
        ratio = self$ratio
      )
      # limits are given in the units of the data
      if (!is.null(room)) {
        room$x <- scale_x$get_transformation()$inverse(room$x)
        room$y <- scale_y$get_transformation()$inverse(room$y)
      }
    }
    if (is.null(room)) {
      return(parent$setup_panel_params(scale_x, scale_y, params))
    }
    widened <- ggplot2::ggproto(NULL, self, limits = room)
    ggplot2::ggproto_parent(ggplot2::CoordCartesian, widened)$setup_panel_params(
      scale_x, scale_y, params
    )
  },
  draw_panel = function(self, panel, params, theme) {
    checks <- \(g) {
      inherits(g, c("ggdiagram_label_check", "ggdiagram_valign_label")) ||
        (inherits(g, "gTree") && any(purrr::map_lgl(as.list(g$children), checks)))
    }
    if (any(purrr::map_lgl(panel, checks))) {
      panel <- c(
        list(label_overflow_grob("start")),
        panel,
        list(label_overflow_grob("end"))
      )
    }
    ggplot2::ggproto_parent(ggplot2::CoordCartesian, self)$draw_panel(panel, params, theme)
  }
)

#' A coord_equal() that leaves room for labels
#' @keywords internal
#' @noRd
coord_diagram <- function(clip = "off") {
  ggplot2::ggproto(
    NULL,
    CoordDiagram,
    limits = list(x = NULL, y = NULL),
    reverse = "none",
    expand = TRUE,
    default = FALSE,
    clip = clip,
    ratio = 1
  )
}
