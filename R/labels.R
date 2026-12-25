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
  if ("halign" %in% nms) {
    # geomtextpath takes the alignment as a word
    h <- purrr::map_dbl(d$halign, just_number)
    d$halign <- c("left", "center", "right")[round(2 * h) + 1]
  }
  if ("label" %in% nms) {
    d$label <- label_markdown(d$label)
  }
  d
}

# Wrapped and aligned labels ----

# Labels are drawn by ggtext, which neither wraps text nor aligns its lines
# apart from `hjust`. Labels with a `text_width` or `halign` are drawn by the
# same engine, gridtext, called directly: gridtext::textbox_grob() wraps
# text to a width. It turns text only in steps of 90 degrees, so it is drawn
# in a viewport turned to the label's angle. The viewport is as wide as the
# text, as a share of the panel, so the width is in plot units.

#' The part of `text_width` or `halign` a layer draws with: its one value, or
#' `NULL` if it is not set
#' @keywords internal
#' @noRd
set_or_null <- function(x) {
  if (length(x) == 0 || is.na(x[[1]])) NULL else x[[1]]
}

#' One label's grob, wrapped to a width
#' @param text the label
#' @param width the width of the text (without padding), a grid unit
#' @param is_box is `width` that of the box, with its padding and margin?
#' @param padding,margin grid units: top, right, bottom, left
#' @param ... passed to `gridtext::textbox_grob()`
#' @keywords internal
#' @noRd
wrapped_label_grob <- function(text, width, padding, margin, is_box = FALSE, ...) {
  if (!is_box) {
    # textbox_grob()'s width includes the padding and margin
    width <- width + padding[2] + padding[4] + margin[2] + margin[4]
  }
  gridtext::textbox_grob(
    text,
    width = width,
    padding = padding,
    margin = margin,
    ...
  )
}

#' The outline of each shape that holds a label
#' @param x a shape
#' @returns a list with one two-column matrix (x and y) for each shape, or
#'   `NULL` when the shape has no closed outline
#' @keywords internal
#' @noRd
label_outlines <- function(x) {
  xy_of <- \(p) cbind(x = p@x, y = p@y)
  if (S7::S7_inherits(x, ob_rectangle)) {
    corners <- list(x@northeast, x@northwest, x@southwest, x@southeast)
    cx <- do.call(cbind, purrr::map(corners, \(p) p@x))
    cy <- do.call(cbind, purrr::map(corners, \(p) p@y))
    return(purrr::map(seq_len(nrow(cx)), \(i) cbind(x = cx[i, ], y = cy[i, ])))
  }
  if (S7::S7_inherits(x, ob_callout)) {
    # the body, without its pointer
    x@pointer <- x@center
  }
  if (S7::S7_inherits(x, ob_reuleaux)) {
    # the outline it is drawn with
    p <- get_tibble(x)
    return(unname(purrr::map(split(p, p$group), \(d) cbind(x = d$x, y = d$y))))
  }
  if (S7::S7_inherits(x, ob_polygon)) {
    return(purrr::map(x@p, xy_of))
  }
  if (!S7::prop_exists(x, "polygon")) {
    return(NULL)
  }
  p <- x@polygon
  if (S7::S7_inherits(p, ob_polygon)) {
    return(purrr::map(p@p, xy_of))
  }
  unname(purrr::map(split(p, p$group), \(d) cbind(x = d$x, y = d$y)))
}

#' The width of the widest box for a label that fits inside an outline
#'
#' The box is placed as the label's is: around its point, by `hjust` and
#' `vjust`, and turned by `angle`. Its height is `sqrt(0.5)` of the tallest
#' that fits at the point, so that a circle gives its inscribed square, and
#' an ellipse the box with the same proportions.
#' @param xy the outline's points, a two-column matrix
#' @param x,y the label's point
#' @param angle degrees
#' @returns the width, or `NA` when the point is not inside the outline
#' @keywords internal
#' @noRd
label_room_width <- function(xy, x, y, angle = 0, hjust = 0.5, vjust = 0.5) {
  # the outline from the label's point, with u along the text and v up it
  dx <- xy[, 1] - x
  dy <- xy[, 2] - y
  u <- dx * cospi(angle / 180) + dy * sinpi(angle / 180)
  v <- dy * cospi(angle / 180) - dx * sinpi(angle / 180)
  eps <- 1e-6 * max(diff(range(u)), diff(range(v)))
  nxt <- c(seq_along(u)[-1], 1)
  u2 <- u[nxt]
  v2 <- v[nxt]
  # the nearest of `d` on each side of 0, as the size a box can have when
  # the share `j` of it is on the negative side
  size_between <- function(d, j) {
    side <- function(d, share) {
      if (share == 0) {
        return(Inf)
      }
      d <- d[d > eps]
      if (length(d) == 0) NA else min(d) / share
    }
    min(side(-d, j), side(d, 1 - j))
  }

  # where the line up through the point crosses the outline; for a point on
  # the side of a shape, the line just inside it
  u0 <- eps * sign(0.5 - hjust)
  crosses <- (u <= u0) != (u2 <= u0)
  at <- v + (u0 - u) / (u2 - u) * (v2 - v)
  height <- sqrt(0.5) * size_between(at[crosses], vjust)
  if (is.na(height)) {
    return(NA_real_)
  }

  # the parts of the outline between the bottom and top of the box
  low <- -vjust * height
  high <- (1 - vjust) * height
  t_at <- \(level) (level - v) / (v2 - v)
  flat <- abs(v2 - v) < 1e-12
  t1 <- ifelse(flat, 0, pmax(0, pmin(t_at(low), t_at(high))))
  t2 <- ifelse(flat, 1, pmin(1, pmax(t_at(low), t_at(high))))
  within <- ifelse(flat, v > low + eps & v < high - eps, t1 <= t2)
  ends <- c((u + t1 * (u2 - u))[within], (u + t2 * (u2 - u))[within])
  size_between(ends, hjust)
}

#' The width each label's box can have in its shape, and the shape's outline
#' @param d the labels' drawing data
#' @param shape the shape that holds them
#' @returns `d` with the columns `box_width` (`NA` for a label that does not
#'   fill its shape) and `label_box_outline`: the outline from the label's
#'   point, as a matrix with `u` along the text and `v` up it (`NULL` without
#'   a `box_width`)
#' @keywords internal
#' @noRd
label_shape_room <- function(d, shape) {
  outlines <- label_outlines(shape)
  n <- nrow(d)
  if (length(outlines) == 0) {
    d$box_width <- rep(NA_real_, n)
    return(d)
  }
  col <- \(name, default) rep_len(d[[name]] %||% default, n)
  angle <- as.numeric(col("angle", 0))
  angle[is.na(angle)] <- 0
  hjust <- purrr::map_dbl(col("hjust", 0.5), just_number)
  vjust <- purrr::map_dbl(col("vjust", 0.5), just_number)
  shape_of <- rep_len(seq_along(outlines), n)
  d$box_width <- purrr::map_dbl(seq_len(n), \(i) {
    if (!is.infinite(d$text_width[i]) || is.na(d$label[i])) {
      return(NA_real_)
    }
    label_room_width(
      outlines[[shape_of[i]]], d$x[i], d$y[i], angle[i], hjust[i], vjust[i]
    )
  })
  d$label_box_outline <- purrr::map(seq_len(n), \(i) {
    if (is.na(d$box_width[i])) {
      return(NULL)
    }
    dx <- outlines[[shape_of[i]]][, 1] - d$x[i]
    dy <- outlines[[shape_of[i]]][, 2] - d$y[i]
    a <- angle[i] / 180
    cbind(u = dx * cospi(a) + dy * sinpi(a), v = dy * cospi(a) - dx * sinpi(a))
  })
  d
}

# Text too big for its shape ----

# The font does not shrink with the figure, so whether wrapped text fits its
# shape is known only when it is drawn. Labels that fill their shape
# (`text_width = Inf`) compare their words with the outline then, and note
# the text that does not fit in `label_overflow`. CoordDiagram draws a grob
# before a panel's layers that empties the notes, and one after them that
# gives one warning for all of the panel's labels.
label_overflow <- new.env(parent = emptyenv())
label_overflow$text <- character(0)

#' Does any word stick out of an outline?
#' @param words a data frame with the `left`, `right`, `bottom`, and `top` of
#'   each word
#' @param xy the outline, a two-column matrix
#' @keywords internal
#' @noRd
words_stick_out <- function(words, xy) {
  x1 <- xy[, 1]
  y1 <- xy[, 2]
  nxt <- c(seq_along(x1)[-1], 1)
  x2 <- x1[nxt]
  y2 <- y1[nxt]
  inside <- function(x, y) {
    crosses <- (y1 > y) != (y2 > y)
    sum(x < (x1 + (y - y1) / (y2 - y1) * (x2 - x1))[crosses]) %% 2 == 1
  }
  for (i in seq_len(nrow(words))) {
    w <- words[i, ]
    corners <- inside(w$left, w$bottom) && inside(w$right, w$bottom) &&
      inside(w$left, w$top) && inside(w$right, w$top)
    # a corner of the shape can also reach into a word (e.g., in a star)
    if (
      !corners ||
        any(x1 > w$left & x1 < w$right & y1 > w$bottom & y1 < w$top)
    ) {
      return(TRUE)
    }
  }
  FALSE
}

#' Note the text of a label that does not fit its shape, as it is drawn
#' @param x a `textbox_grob` with `outline` (in plot units, from the label's
#'   point), `box_width` (plot units), and `text`
#' @keywords internal
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_label_check <- function(x) {
  x <- NextMethod()
  # a problem with the check must not keep the label from being drawn
  sticks_out <- tryCatch(
    {
      pt <- \(u) as.numeric(grid::convertUnit(u, "pt", valueOnly = TRUE))
      # the viewport is as wide as the box
      unit_pt <- pt(grid::unit(1, "npc")) / x$box_width
      at_x <- grid::convertX(grid::unit(x$hjust, "npc"), "pt", valueOnly = TRUE)
      at_y <- grid::convertY(grid::unit(x$vjust, "npc"), "pt", valueOnly = TRUE)
      words <- Filter(\(g) inherits(g, "text") && nzchar(trimws(g$label)), x$children)
      # half a point of grace, for text that only touches the edge
      words <- do.call(rbind, purrr::map(unname(as.list(words)), \(g) {
        left <- pt(g$x) - at_x
        base <- pt(g$y) - at_y
        size <- \(f) grid::convertHeight(f(g), "pt", valueOnly = TRUE)
        data.frame(
          left = left + 0.5,
          right = left + grid::convertWidth(grid::grobWidth(g), "pt", valueOnly = TRUE) - 0.5,
          bottom = base - size(grid::grobDescent) + 0.5,
          top = base + size(grid::grobAscent) - 0.5
        )
      }))
      !is.null(words) && words_stick_out(words, x$outline * unit_pt)
    },
    error = function(e) FALSE
  )
  if (sticks_out) {
    # by name, because measuring a grob can make its content more than once
    label_overflow$text[[x$name]] <- x$text
  }
  x
}

#' A grob that draws nothing, but starts or reports the notes of text that
#' does not fit
#' @keywords internal
#' @noRd
label_overflow_grob <- function(when) {
  grid::gTree(when = when, cl = "ggdiagram_label_overflow")
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_label_overflow <- function(x) {
  text <- unname(label_overflow$text)
  label_overflow$text <- character(0)
  n <- length(text)
  if (x$when == "end" && n > 0) {
    text <- gsub("<[^>]+>", "", gsub("<br ?/?>", " ", text))
    text <- trimws(gsub("\\s+", " ", text))
    text <- cli::cli_vec(unique(text), list("vec-trunc" = 5))
    cli::cli_warn(
      c(
        "The text of {n} shape{?s} does not fit inside {?it/them}: {.val {text}}.",
        i = "Use larger shapes, a smaller text {.arg size}, or a larger figure."
      ),
      class = "ggdiagram_label_overflow",
      call = NULL
    )
  }
  x
}

# The default aesthetics are ggtext::GeomRichText's, looked up when a plot is
# built, so those of ggdiagram() (font size and family) apply here too.
GeomLabelText <- ggplot2::ggproto(
  "GeomLabelText",
  ggtext::GeomRichText,
  extra_params = c("na.rm", "text_width", "halign", "box_width", "outlines", "center_letters"),
  draw_panel = function(
    data,
    panel_params,
    coord,
    label.padding = grid::unit(c(0.25, 0.25, 0.25, 0.25), "lines"),
    label.margin = grid::unit(c(0, 0, 0, 0), "lines"),
    label.r = grid::unit(0.15, "lines"),
    text_width = NULL,
    halign = NULL,
    # the width of the box, padding included, of a label that fills its shape
    box_width = NULL,
    # the outlines of the shapes such labels fill, from label_shape_room()
    outlines = NULL,
    center_letters = NULL,
    na.rm = FALSE
  ) {
    data <- coord$transform(data, panel_params)
    label.padding <- label_fixed_padding(label.padding)
    is_box <- !is.null(set_or_null(box_width))
    text_width <- set_or_null(if (is_box) box_width else text_width)
    halign <- set_or_null(halign)
    on_letters <- isTRUE(set_or_null(center_letters))
    x_range <- panel_params$x.range
    if (!is.null(text_width) && !is.null(x_range)) {
      text_width <- text_width / abs(diff(x_range))
    }
    draw_label <- function(d) {
      hjust <- if (is.character(d$hjust)) just_number(d$hjust) else d$hjust
      vjust <- if (is.character(d$vjust)) just_number(d$vjust) else d$vjust
      args <- list(
        hjust = hjust,
        vjust = vjust,
        halign = just_number(halign %||% hjust),
        padding = label.padding,
        margin = label.margin,
        r = label.r,
        gp = grid::gpar(
          col = scales::alpha(d$text.colour %||% d$colour, d$alpha),
          fontsize = d$size * ggplot2::.pt,
          fontfamily = d$family,
          fontface = d$fontface,
          lineheight = d$lineheight
        ),
        box_gp = grid::gpar(
          col = scales::alpha(d$label.colour %||% d$colour, d$alpha),
          fill = scales::alpha(d$fill, d$alpha),
          lwd = d$label.size * ggplot2::.pt
        )
      )
      if (is.null(text_width)) {
        g <- rlang::inject(gridtext::richtext_grob(
          d$label,
          x = grid::unit(d$x, "native"),
          y = grid::unit(d$y, "native"),
          rot = d$angle,
          !!!args
        ))
        return(if (on_letters) center_on_letters(g, label.padding, label.margin) else g)
      }
      g <- rlang::inject(wrapped_label_grob(
        d$label,
        width = grid::unit(1, "npc"),
        is_box = is_box,
        x = grid::unit(0.5, "npc"),
        y = grid::unit(0.5, "npc"),
        vp = grid::viewport(
          x = grid::unit(d$x, "native"),
          y = grid::unit(d$y, "native"),
          width = grid::unit(text_width, "npc"),
          height = grid::unit(1, "mm"),
          angle = d$angle
        ),
        !!!args
      ))
      if (on_letters) {
        g <- center_on_letters(g, label.padding, label.margin)
      }
      outline <- if (!is.null(d$label_outline)) outlines[[d$label_outline]]
      if (is_box && !is.null(outline)) {
        g$outline <- outline
        g$box_width <- box_width[[1]]
        g$text <- d$label
        class(g) <- c("ggdiagram_label_check", class(g))
      }
      g
    }
    grobs <- lapply(seq_len(nrow(data)), \(i) {
      d <- data[i, , drop = FALSE]
      if (!is.null(d$xmin) && !is.na(d$xmin)) {
        # a label that slopes with a line is turned when it is drawn
        ends <- d[c("xmin", "ymin", "xmax", "ymax")]
        d[names(ends)] <- NULL
        if (!is.null(d$label_line_sweep)) {
          # a label on an arc that is bent when it is drawn moves with it
          return(grid::gTree(
            ends = ends,
            sweep = d$label_line_sweep,
            position = d$label_line_position,
            just = d$label_line_just,
            draw = \(x, y, just) {
              d$x <- x
              d$y <- y
              if (!is.null(just)) {
                d$hjust <- just[["h"]]
                d$vjust <- just[["v"]]
              }
              draw_label(d)
            },
            cl = "ggdiagram_arc_label"
          ))
        }
        # the text above or below a wavy line is moved clear of its waves
        vjust <- if (is.character(d$vjust)) just_number(d$vjust) else d$vjust
        reach <- (d$label_line_reach %||% 0) * sign(0.5 - vjust)
        return(grid::gTree(
          ends = ends,
          reach = reach,
          angle = d$angle,
          draw = \(angle) {
            d$angle <- angle
            draw_label(d)
          },
          cl = "ggdiagram_sloped_label"
        ))
      }
      draw_label(d)
    })
    if (length(grobs) == 1) {
      # as it is, so that connectors can measure it
      grobs[[1]]
    } else {
      do.call(grid::grobTree, grobs)
    }
  }
)

# Text centered on its letters ----

# gridtext centers text on the font's ascent and descent, whatever its
# letters. A label is drawn as pieces of text (its words, and its
# subscripts), each with a baseline and a font, so how far its letters reach
# can be measured as it is drawn, on the device it is drawn on. The pieces
# are then moved up or down in the label's box, which stays where it is.

#' Have a label's text centered on its letters when it is drawn
#' @param g a `richtext_grob` or a `textbox_grob`
#' @param padding,margin of the label's box, grid units: top, right, bottom,
#'   left
#' @keywords internal
#' @noRd
center_on_letters <- function(g, padding, margin) {
  mark <- function(o) {
    o$around <- list(padding = padding, margin = margin)
    class(o) <- c("ggdiagram_center_letters", class(o))
    o
  }
  if (inherits(g, "richtext_grob")) {
    # each child is a label, in a viewport of its own
    g$children[] <- lapply(g$children, mark)
    return(g)
  }
  mark(g)
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_center_letters <- function(x) {
  x <- NextMethod()
  # a problem with measuring must not keep the label from being drawn
  tryCatch(move_to_letters(x), error = function(e) x)
}

#' Move the pieces of a label's text so that their middle is that of the box
#' @keywords internal
#' @noRd
move_to_letters <- function(x) {
  height <- \(u) grid::convertHeight(u, "pt", valueOnly = TRUE)
  at_y <- \(u) grid::convertY(u, "pt", valueOnly = TRUE)
  is_text <- vapply(x$children, inherits, logical(1), "text")
  words <- Filter(\(g) nzchar(trimws(g$label)), x$children[is_text])
  if (length(words) == 0) {
    return(x)
  }
  if (!is.null(x$yext)) {
    # the corners of the box, from the label's point, turned back to level
    a <- (x$vp$angle %||% 0) / 180
    middle <- mean(x$yext) * cospi(a) - mean(x$xext) * sinpi(a)
  } else {
    # wrapped text, whose box is one of its parts
    box <- Filter(\(g) inherits(g, c("roundrect", "rect")), x$children)[[1]]
    middle <- at_y(box$y) +
      height(box$height) * (0.5 - grid::resolveVJust(box$just, box$vjust))
  }
  # the text is in the middle of what the padding and margin leave
  edges <- vapply(
    x$around,
    \(u) height(rep(u, length.out = 4)[c(1, 3)]),
    numeric(2)
  )
  if (is.null(x$yext)) {
    # this box is drawn inside the margin
    edges[, "margin"] <- 0
  }
  middle <- middle + (sum(edges[2, ]) - sum(edges[1, ])) / 2
  base <- vapply(words, \(g) at_y(g$y), numeric(1))
  up <- vapply(words, \(g) height(grid::grobAscent(g)), numeric(1))
  down <- vapply(words, \(g) height(grid::grobDescent(g)), numeric(1))
  shift <- grid::unit(middle - (max(base + up) + min(base - down)) / 2, "pt")
  x$children[is_text] <- lapply(x$children[is_text], \(g) {
    g$y <- g$y + shift
    g
  })
  x
}

#' Turn a label to the line it slopes with, as the line is drawn
#'
#' The angle of a line on the page is not its angle in data units where the
#' axes differ in scale, and is known only when the plot is drawn.
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_sloped_label <- function(x) {
  drawn <- atan2(
    (x$ends$ymax - x$ends$ymin) * grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
    (x$ends$xmax - x$ends$xmin) * grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  )
  drawn <- upright_angle(radian(drawn))@degree
  # the same, but for rounding, in a plot whose axes have one scale
  angle <- if (abs(drawn - x$angle) < 0.01) x$angle else drawn
  label <- x$draw(angle)
  if (isTRUE(x$reach != 0)) {
    label <- grid::grobTree(label, vp = grid::viewport(
      x = grid::unit(0.5, "npc") - grid::unit(x$reach * sinpi(angle / 180), "mm"),
      y = grid::unit(0.5, "npc") + grid::unit(x$reach * cospi(angle / 180), "mm")
    ))
  }
  grid::setChildren(x, grid::gList(label))
}

#' Label text as markdown reads it best
#'
#' Text that markdown reads as something the drawing packages have no way to
#' draw is escaped, so that it is drawn as typed (label_as_typed()).
#'
#' Two kinds of label that people write are shown with their asterisks and
#' tildes, because of the rules for where emphasis can begin and end:
#'
#' - `*&beta;*~0~`: an entity ends in a semicolon, which is punctuation, so
#'   the second asterisk does not end the italics. Entities that stand for
#'   letters become the letters. Others (e.g., `&lt;`) are left as they are.
#' - `x~*i*~` and `x^-1^`: a subscript or superscript that begins with
#'   punctuation just after a letter or number does not begin. These become
#'   `<sub>` and `<sup>`.
#' @keywords internal
#' @noRd
label_markdown <- function(text) {
  if (!is.character(text)) {
    return(text)
  }
  text <- label_as_typed(text)
  if (!any(grepl("[&~^]", text))) {
    return(text)
  }
  entities <- unique(unlist(stringr::str_extract_all(
    text[!is.na(text)],
    "&([A-Za-z]+|#[0-9]{1,7}|#[xX][0-9A-Fa-f]{1,6});"
  )))
  for (e in entities) {
    text <- gsub(e, entity_letter(e), text, fixed = TRUE)
  }
  for (mark in c("~", "^")) {
    text <- gsub(
      paste0(
        "(?<=[\\p{L}\\p{N}])\\", mark,
        # punctuation, other than the marks themselves
        "((?![~^])[[:punct:]](?:[^\\s", if (mark == "^") "\\^" else "~", "]*[^\\s\\\\",
        if (mark == "^") "\\^" else "~", "])?)",
        "\\", mark, "(?!\\", mark, ")"
      ),
      if (mark == "~") "<sub>\\1</sub>" else "<sup>\\1</sup>",
      text,
      perl = TRUE
    )
  }
  text
}

#' Escape what markdown reads as a list, heading, quotation, rule, table,
#' code block, or link
#'
#' gridtext and geomtextpath draw paragraphs with emphasis, but stop at the
#' tags of these. People write them as plain text: `"+"`, `"1. Consent"`,
#' `"# trials"`, `"> 5"`, `"***"`, `"www.temple.edu"`. Escaping text twice
#' is the same as escaping it once.
#' @keywords internal
#' @noRd
label_as_typed <- function(text) {
  i <- which(grepl("[-+*_=#>`~.)@:\t]|    ", text))
  if (length(i) == 0) {
    return(text)
  }
  x <- text[i]
  sub_all <- \(pattern, to) gsub(pattern, to, x, perl = TRUE)
  # an indent makes a block of code
  x <- sub_all("(?m)^(?: {4}| {0,3}\t)[ \t]*", "")
  # lines of marks alone: a rule, a line under a heading, and the line under
  # the head of a table. Each mark is escaped, or two hyphens become a dash
  for (pattern in c(
    "(?m)^ {0,3}([-_*])(?:[ \t]*\\1){2,}[ \t]*$",
    "(?m)(?<=\n) {0,3}(?:=+|-+)[ \t]*$",
    "(?m)(?<=\n)[ \t]*\\|?[ \t]*:?-+:?[ \t]*(?:\\|[ \t]*:?-*:?[ \t]*)+$"
  )) {
    at <- gregexpr(pattern, x, perl = TRUE)
    regmatches(x, at) <- lapply(regmatches(x, at), \(m) gsub("([-_*=])", "\\\\\\1", m))
  }
  # what begins a list, heading, quotation, block of code, or definition of a
  # link
  x <- sub_all("(?m)^( {0,3})([-+*]|#{1,6})(?=[ \t]|$)", "\\1\\\\\\2")
  x <- sub_all("(?m)^( {0,3})([0-9]{1,9})([.)])(?=[ \t]|$)", "\\1\\2\\\\\\3")
  x <- sub_all("(?m)^( {0,3})(>|```|~~~|\\[[^\\]\n]+\\]:)", "\\1\\\\\\2")
  # addresses, which become links, but not those of pictures
  address <- \(pattern) paste0("(?:<[^>]*>|\\]\\([^)]*\\))(*SKIP)(*FAIL)|", pattern)
  x <- sub_all(address("\\b(https?|ftp)://"), "\\1:\\\\//")
  x <- sub_all(address("\\b(www)\\.(?=\\w)"), "\\1\\\\.")
  # (an escaped @ still makes a link)
  x <- sub_all(address("(?<=[\\w.+-])@(?=[\\w-]+\\.)"), "<span>@</span>")
  text[i] <- x
  text
}

#' Label text as gridtext draws it best
#'
#' gridtext breaks lines at a nonbreaking space as at any other, but loses it
#' at either end of a piece of text (`*n*&nbsp;= 3`), where it looks for
#' ordinary spaces. So it gets those, as entities, which markdown keeps.
#' @keywords internal
#' @noRd
label_richtext <- function(text) {
  text <- label_markdown(text)
  if (!is.character(text)) {
    return(text)
  }
  gsub("&nbsp;|&#160;|&#[xX]0*[aA]0;|\u00a0", "&#32;", text)
}

#' The letter an HTML entity stands for, or the entity itself if it is not a
#' letter
#' @keywords internal
#' @noRd
entity_letter <- function(e) {
  name <- substr(e, 2, nchar(e) - 1)
  if (!startsWith(name, "#")) {
    # two of HTML's names differ from LaTeX's
    html <- c(greek_letters, sigmaf = "\u03c2", thetasym = "\u03d1", straightphi = "\u03d5")
    return(if (name %in% names(html)) html[[name]] else e)
  }
  code <- if (grepl("^#[xX]", name)) {
    strtoi(substring(name, 3), 16L)
  } else {
    as.integer(substring(name, 2))
  }
  if (is.na(code) || code == 0 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) {
    return(e)
  }
  letter <- intToUtf8(code)
  if (grepl("^\\p{L}$", letter, perl = TRUE)) letter else e
}

#' `ggtext::geom_richtext()`, with `text_width`, `halign`, and
#' `center_letters`
#' @keywords internal
#' @noRd
geom_label_text <- function(
  ...,
  text_width = NULL,
  halign = NULL,
  box_width = NULL,
  center_letters = NULL
) {
  layer <- ggtext::geom_richtext(...)
  if (is.data.frame(layer$data) && "label" %in% names(layer$data)) {
    layer$data$label <- label_richtext(layer$data$label)
  }
  if ("label_line_x" %in% names(layer$data)) {
    # the ends of the lines that labels slope with, as positions, so that
    # they go through the plot's scales
    layer$geom <- GeomLabelText
    layer$mapping$xmin <- quote(label_line_x)
    layer$mapping$ymin <- quote(label_line_y)
    layer$mapping$xmax <- quote(label_line_xend)
    layer$mapping$ymax <- quote(label_line_yend)
    layer$mapping$label_line_reach <- quote(label_line_reach)
    if ("label_line_sweep" %in% names(layer$data)) {
      # labels on arcs that are bent when they are drawn
      layer$mapping$label_line_sweep <- quote(label_line_sweep)
      layer$mapping$label_line_position <- quote(label_line_position)
      layer$mapping$label_line_just <- quote(label_line_just)
      layer <- page_bend_layer(layer, \(d, place) {
        for (i in which(!is.na(d$label_line_sweep))) {
          at <- place(
            c(d$label_line_x[i], d$label_line_xend[i]),
            c(d$label_line_y[i], d$label_line_yend[i]),
            d$label_line_sweep[i],
            d$label_line_position[i]
          )
          d$x[i] <- at$x
          d$y[i] <- at$y
        }
        d
      })
    }
  }
  on_letters <- isTRUE(set_or_null(center_letters))
  if (
    !on_letters &&
      all(purrr::map_lgl(list(text_width, halign, box_width), \(v) is.null(set_or_null(v))))
  ) {
    return(layer)
  }
  layer$geom <- GeomLabelText
  layer$geom_params$center_letters <- on_letters
  layer$geom_params$text_width <- text_width
  layer$geom_params$halign <- halign
  layer$geom_params$box_width <- box_width
  # Layers drop columns that are not aesthetics, so the outlines are a
  # parameter, and each label carries the number of its own.
  outlines <- layer$data[["label_box_outline"]]
  if (!is.null(set_or_null(box_width)) && !is.null(outlines)) {
    layer$geom_params$outlines <- outlines
    layer$data$label_outline <- seq_along(outlines)
    layer$mapping$label_outline <- quote(label_outline)
  }
  layer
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
        sloped = self@sloped,
        straight = self@straight,
        size = self@size,
        text.color = self@text.color,
        vjust = self@vjust,
        halign = self@halign,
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
#' @param center [ob_point] indicating the center of the label
#' @param style a style list
#' @param plot_point plot center [ob_point] (default = FALSE)
#' @param spacing letter spacing for labels used with ob_path and ob_bezier
#' @param position position (0 to 1). Used to position a label on an [ob_segment], [ob_arc], [ob_path], or [ob_bezier] that is not given a `center`. `NA` means the middle (0.5).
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
    position = 0.5,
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
      halign = d[["halign"]] %||% halign,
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
      fill = "white"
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
    if (length(given) > 0) {
      own[unset] <- rep_len(given, n)[unset]
    }
    if (length(given) > 1) own else one_if_same(own)
  },
  setter = function(self, value) {
    # the constructors set their labels themselves
    is_new <- is.null(attr(self, "label_sloped_given"))
    old <- if (!is_new) self@label_sloped
    attr(self, "label_sloped_given") <- value
    if (!is_new && S7::S7_inherits(self@label, ob_label)) {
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
    fill = replace_na(ggtext::GeomRichText$default_aes$fill, "white"),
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


# `label_shape` is the shape that holds the label, which a label with a
# `text_width` of `Inf` fills. `label_line` has the ends of the segments that
# labels slope with, a data frame with a row for each label.
S7::method(as.geom, ob_label) <- function(x, ..., label_shape = NULL, label_line = NULL) {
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
  if (any(is.infinite(d[["text_width"]]))) {
    if (!is.null(label_shape)) {
      d <- label_shape_room(d, label_shape)
    }
    d$text_width[is.infinite(d$text_width)] <- NA
  }
  if (!is.null(label_line) && nrow(label_line) == nrow(d)) {
    d[label_line_columns[seq_along(label_line)]] <- label_line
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
  if (selects_none(x, i)) {
    return(empty_shape(x))
  }
  label_rows(x, i)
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

# Labels whose boxes share a size ----

# A label's box has no size until it is drawn, so labels that share a width or
# a height (`same_width`, `same_height`) are padded out to the largest of
# them by a grid unit that is worked out then. The padding is what draws a
# box, makes room for it in the plot, and cuts connectors back to it, so all
# three follow.

#' The `same_width` or `same_height` of an [`ob_label`], checked
#' @keywords internal
#' @noRd
label_same <- function(x, arg, call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) == 0) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  !is.na(x) & x
}

#' What the sizes of labels' boxes depend on
#' @param d the labels' tibble (font sizes in points)
#' @returns a tibble with one row for each label that shares its `width` or
#'   `height`. `NA` is the default when the plot is drawn.
#' @keywords internal
#' @noRd
label_size_rows <- function(d) {
  n <- nrow(d)
  col <- \(name, none) d[[name]] %||% rep(none, n)
  flag <- \(name) label_same(col(name, FALSE), name)
  # a label with a set width has text that wraps, whose height is not known
  # before the plot's scale is
  free <- is.na(col("text_width", NA_real_)) &
    is.na(col("box_width", NA_real_)) &
    !is.na(d$label)
  rows <- tibble::tibble(
    label = d$label,
    size = as.numeric(col("size", NA_real_)),
    family = as.character(col("family", NA_character_)),
    fontface = as.character(col("fontface", NA_character_)),
    lineheight = as.numeric(col("lineheight", NA_real_)),
    padding = purrr::map(col("label.padding", list(NULL)), label_padding_unit),
    width = flag("same_width") & free,
    height = flag("same_height") & free,
    row = seq_len(n)
  )
  rows[rows$width | rows$height, ]
}

#' A label's padding as a grid unit with four sides
#' @keywords internal
#' @noRd
label_padding_unit <- function(p) {
  while (length(p) > 0 && !grid::is.unit(p)) {
    p <- p[[1]]
  }
  if (length(p) == 0) {
    return(grid::unit(rep(0.25, 4), "lines"))
  }
  # without the class of a ggplot2 margin, whose sides must share a unit
  do.call(grid::unit.c, lapply(1:4, \(i) grid::unit(1, "null") * 0 + p[i]))
}

#' Remember the labels that a label shares its size with
#'
#' A label taken from others with `[` (e.g., to connect it) must have the
#' box it has among them.
#' @param d the tibble of an [`ob_label`]
#' @returns `d`, with the column `size_group` if the labels share a size
#' @keywords internal
#' @noRd
label_keep_size_group <- function(d) {
  if (is.null(d[["same_width"]]) && is.null(d[["same_height"]])) {
    return(d)
  }
  d$size_group <- rep(list(label_size_group(d)), nrow(d))
  d
}

#' All the labels that a set of labels shares its size with, itself first
#' @keywords internal
#' @noRd
label_size_group <- function(d) {
  known <- Filter(is.data.frame, d[["size_group"]])
  g <- do.call(rbind, c(list(label_size_rows(d)), unique(known)))
  key <- purrr::pmap_chr(g[setdiff(names(g), "row")], \(...) {
    dots <- list(...)
    dots$padding <- as.character(dots$padding)
    rlang::hash(dots)
  })
  g[!duplicated(key), ]
}

#' Pad labels out to the largest of those they share a size with
#' @param d the labels' drawing data (font sizes in points)
#' @param set settings given to the layer, which override those in `d`
#' @returns `d`, with a `label.padding` that depends on the drawn sizes
#' @keywords internal
#' @noRd
label_share_size <- function(d, set = list()) {
  for (n in intersect(c("size", "family", "fontface", "lineheight"), names(set))) {
    d[[n]] <- rep_len(set[[n]], nrow(d))
  }
  own <- label_size_rows(d)
  if (nrow(own) == 0) {
    return(d)
  }
  group <- label_size_group(d)
  key <- rlang::hash(group)
  just <- d[["halign"]] %||% d[["hjust"]] %||% rep(0.5, nrow(d))
  for (k in seq_len(nrow(own))) {
    i <- own$row[k]
    gap <- grid::grob(
      group = group,
      own = own[k, ],
      key = key,
      cl = "ggdiagram_label_gap"
    )
    p <- own$padding[[k]]
    if (own$width[k]) {
      # the room goes where the text's alignment leaves it
      h <- if (is.na(just[[i]])) 0.5 else just_number(just[[i]])
      p[2] <- p[2] + (1 - h) * grid::unit(1, "grobwidth", gap)
      p[4] <- p[4] + h * grid::unit(1, "grobwidth", gap)
    }
    if (own$height[k]) {
      p[1] <- p[1] + 0.5 * grid::unit(1, "grobheight", gap)
      p[3] <- p[3] + 0.5 * grid::unit(1, "grobheight", gap)
    }
    d$label.padding[[i]] <- p
  }
  d
}

#' A label's padding in mm, if it depends on the sizes of other labels
#'
#' The sizes are those the text has with the plot's geom defaults, which are
#' in place while a panel is drawn but not later, when some labels (e.g.,
#' those that slope with a line) are made.
#' @keywords internal
#' @noRd
label_fixed_padding <- function(p) {
  if (!grid::is.unit(p) || !any(grepl("grob", as.character(p)))) {
    return(p)
  }
  p <- rep(p, length.out = 4)
  p[c(1, 3)] <- grid::convertHeight(p[c(1, 3)], "mm")
  p[c(2, 4)] <- grid::convertWidth(p[c(2, 4)], "mm")
  p
}

# Sizes are asked for many times in one drawing (every label needs those of
# its whole group), so the latest are kept
label_sizes_kept <- new.env(parent = emptyenv())

#' The size (mm) of a label's box on the current device
#' @param r one row of label_size_rows()
#' @param side `"width"` or `"height"`
#' @keywords internal
#' @noRd
label_size_mm <- function(r, side) {
  defaults <- ggtext::GeomRichText$default_aes
  setting <- function(own, name, last) {
    v <- defaults[[name]]
    if (!is.na(own)) own else if (is.numeric(v) || is.character(v)) v else last
  }
  size <- if (is.na(r$size)) {
    setting(NA, "size", 11 / ggplot2::.pt) * ggplot2::.pt
  } else {
    r$size
  }
  args <- list(
    fontsize = size,
    fontfamily = setting(r$family, "family", ""),
    fontface = setting(r$fontface, "fontface", 1),
    lineheight = setting(r$lineheight, "lineheight", 1.2)
  )
  key <- rlang::hash(list(
    r$label, as.character(r$padding[[1]]), args, side,
    grDevices::dev.cur(), grDevices::dev.size("in"), grDevices::dev.size("px")
  ))
  if (is.null(label_sizes_kept[[key]])) {
    if (length(ls(label_sizes_kept)) > 1000) {
      rm(list = ls(label_sizes_kept), envir = label_sizes_kept)
    }
    g <- gridtext::richtext_grob(
      label_richtext(r$label),
      padding = r$padding[[1]],
      gp = do.call(grid::gpar, args)
    )
    label_sizes_kept[[key]] <- if (side == "width") {
      grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE)
    } else {
      grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    }
  }
  label_sizes_kept[[key]]
}

#' How much smaller a label's box is than the largest of its group
#' @keywords internal
#' @noRd
label_gap <- function(x, side) {
  largest_key <- rlang::hash(list(
    x$key, side,
    lapply(c("size", "family", "fontface", "lineheight"), \(n) {
      ggtext::GeomRichText$default_aes[[n]]
    }),
    grDevices::dev.cur(), grDevices::dev.size("in"), grDevices::dev.size("px")
  ))
  largest <- label_sizes_kept[[largest_key]]
  if (is.null(largest)) {
    peers <- which(x$group[[side]])
    largest <- max(vapply(peers, \(i) label_size_mm(x$group[i, ], side), 1))
    label_sizes_kept[[largest_key]] <- largest
  }
  grid::unit(max(0, largest - label_size_mm(x$own, side)), "mm")
}

#' @noRd
#' @exportS3Method grid::widthDetails
widthDetails.ggdiagram_label_gap <- function(x) {
  label_gap(x, "width")
}

#' @noRd
#' @exportS3Method grid::heightDetails
heightDetails.ggdiagram_label_gap <- function(x) {
  label_gap(x, "height")
}

# Room for labels in the plot ----

# A plot's limits come from the points of its layers, so a label's text,
# which has no size in data units, could run off the figure. ggdiagram()
# draws with CoordDiagram, a coord_equal() that measures the boxes of its
# labels (in mm, on the device the plot is being drawn on) when the plot is
# built, and widens the limits until each box fits.

# columns of a label layer's data that carry what its box is measured with
label_line_columns <- c("label_line_x", "label_line_y", "label_line_xend", "label_line_yend", "label_line_reach", "label_line_sweep", "label_line_position", "label_line_just")
label_box_columns <- c(label_line_columns, "label_box_padding", "label_box_margin", "label_box_text_width", "label_box_width", "label_box_outline")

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
      inherits(g, "ggdiagram_label_check") ||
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
