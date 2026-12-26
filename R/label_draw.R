# Drawing labels ----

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

# Text along curves ----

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

#' Color the labels of shapes that have no outline
#'
#' A label takes the color of its shape's outline. If there is none
#' (`color = NA`), a label without a color of its own is black, or white on a
#' dark fill. This is worked out when the label is drawn, so that it follows a
#' later change of the fill.
#' @param d the label's data, with a row for each label
#' @param x the label
#' @param shape the shape that it is on
#' @keywords internal
#' @noRd
label_shape_color <- function(d, x, shape) {
  n <- nrow(d)
  if (n == 0 || !S7::prop_exists(shape, "color") || !S7::prop_exists(shape, "fill")) {
    return(d)
  }
  each <- \(v) if (length(v) == 0) rep(NA, n) else rep_len(as.vector(v), n)
  seen <- \(v) vapply(v, is_seen, logical(1), USE.NAMES = FALSE)
  own <- each(x@color)
  no_outline <- length(shape@color) > 0 & !seen(each(shape@color))
  # (binding shapes turns an `NA` color into "transparent")
  inherits_none <- !seen(own) & (is.na(own) | no_outline)
  if (!any(inherits_none)) {
    return(d)
  }
  color <- if ("color" %in% names(d)) as.character(d$color) else rep("black", n)
  color[inherits_none & !seen(color)] <- "black"

  # What is behind the text: its own box, if that is filled, or the shape's
  # fill, if the text is in the middle of it
  middle <- \(v) {
    vapply(each(v), \(j) is.na(j) || near_equal(just_number(j), 0.5), logical(1), USE.NAMES = FALSE)
  }
  same <- \(a, b) near_equal(each(a), each(b)) %in% TRUE
  centered <- middle(x@hjust) & middle(x@vjust) &
    same(x@center@x, shape@center@x) & same(x@center@y, shape@center@y)
  box <- if ("fill" %in% names(d)) as.character(d$fill) else rep("white", n)
  boxed <- seen(box)
  behind <- ifelse(boxed, box, ifelse(centered, as.character(each(shape@fill)), NA))
  alpha <- ifelse(boxed, 1, as.numeric(each(shape@alpha)))
  dark <- inherits_none & no_outline & seen(behind)
  for (i in which(dark)) {
    dark[i] <- is_dark(behind[i], alpha[i])
  }
  color[dark] <- "white"
  d$color <- color
  d
}

#' Whether white text is easier to read on a color than black text, by the
#' contrast ratio of the Web Content Accessibility Guidelines
#' @param alpha the opacity of the color, on a white page
#' @keywords internal
#' @noRd
is_dark <- function(color, alpha = NA) {
  rgba <- grDevices::col2rgb(color, alpha = TRUE)[, 1] / 255
  a <- rgba[["alpha"]] * (if (is.na(alpha)) 1 else alpha)
  v <- rgba[c("red", "green", "blue")] * a + 1 - a
  v <- ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  luminance <- sum(v * c(0.2126, 0.7152, 0.0722))
  1.05 / (luminance + 0.05) > (luminance + 0.05) / 0.05
}
