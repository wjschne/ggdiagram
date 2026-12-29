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
    y_range <- panel_params$y.range
    draw_label <- function(d) {
      outline <- if (!is.null(d$label_outline)) outlines[[d$label_outline]]
      valign <- d$label_box_valign
      if (!is.null(outline) && isTRUE(!is.na(valign)) && !is.null(x_range)) {
        # how far it moves depends on its size, known when it is drawn
        d$label_box_valign <- NA
        d$vjust <- 0.5
        angle <- (d$angle %||% 0) / 180
        unit <- 1 / abs(c(diff(x_range), diff(y_range)))
        return(label_valign_grob(
          \(shift) {
            d$x <- d$x - sinpi(angle) * shift * unit[1]
            d$y <- d$y + cospi(angle) * shift * unit[2]
            outlines[[d$label_outline]] <<- outline - rep(c(0, shift), each = nrow(outline))
            draw_label(d)
          },
          unit = unit,
          outline = outline,
          hjust = just_number(d$hjust),
          valign = valign
        ))
      }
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
        if (on_letters) {
          g <- center_on_letters(g, label.padding, label.margin)
        }
        return(strike_out(g, d$label))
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
      if (is_box && !is.null(outline)) {
        g$outline <- outline
        g$box_width <- box_width[[1]]
        g$text <- d$label
        class(g) <- c("ggdiagram_label_check", class(g))
      }
      strike_out(g, d$label)
    }
    arrows <- data[["label_arrow"]]
    data$label_arrow <- NULL
    place_label <- function(d) {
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
    }
    grobs <- lapply(seq_len(nrow(data)), \(i) {
      g <- place_label(data[i, , drop = FALSE])
      arrow <- label_arrow_grob(arrows[[i]], panel_params, coord)
      if (is.null(arrow)) {
        return(g)
      }
      grid::gTree(label = g, arrow = arrow, cl = "ggdiagram_middle_label")
    })
    if (length(grobs) == 1) {
      # as it is, so that connectors can measure it
      grobs[[1]]
    } else {
      do.call(grid::grobTree, grobs)
    }
  }
)

#' `ggtext::geom_richtext()`, with `text_width`, `halign`,
#' `center_letters`, and struck text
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
  outlines <- layer$data[["label_box_outline"]]
  moves <- !is.null(outlines) && "label_box_valign" %in% names(layer$data)
  is_struck <- any(grepl(strikeout_span, layer$data[["label"]], fixed = TRUE))
  if (
    !on_letters && !is_struck && !moves &&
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
  if (moves) {
    layer$mapping$label_box_valign <- quote(label_box_valign)
  }
  if (!is.null(outlines) && (moves || !is.null(set_or_null(box_width)))) {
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

# Struck text ----

# gridtext draws a label as a text grob for each of its words, and has no lines
# to put through them. The lines are added when the label is drawn, once its
# words have their places.

#' Have lines drawn through the struck text of a label
#' @param g a `richtext_grob` or a `textbox_grob`
#' @param text what it was made from, after label_markdown()
#' @keywords internal
#' @noRd
strike_out <- function(g, text) {
  if (!isTRUE(grepl(strikeout_span, text, fixed = TRUE))) {
    return(g)
  }
  words <- struck_words(text)
  mark <- function(o) {
    o$struck <- words
    class(o) <- c("ggdiagram_strikeout", class(o))
    o
  }
  if (inherits(g, "richtext_grob")) {
    g$children[] <- lapply(g$children, mark)
    return(g)
  }
  mark(g)
}

#' Which words of a label are struck
#'
#' gridtext says nothing of the spans its words come from, but it colors them.
#' So the label is made again, with a color of its own for each struck span and
#' no other colors.
#' @returns a data frame with each `word`, and the number of the span it is in
#'   (`NA` for none)
#' @keywords internal
#' @noRd
struck_words <- function(text) {
  text <- gsub("(?<![\\w-])color\\s*:[^;\"'>]*;?", "", text, perl = TRUE)
  at <- gregexpr(strikeout_span, text, fixed = TRUE)
  n <- length(at[[1]])
  colors <- sprintf("#%06X", seq_len(n))
  regmatches(text, at) <- list(paste0("<span style=\"color:", colors, "\">"))
  words <- label_words(gridtext::richtext_grob(text)$children[[1]])
  data.frame(
    word = vapply(words, \(w) w$label, ""),
    span = match(vapply(words, \(w) as.character(w$gp$col), ""), colors)
  )
}

#' The text grobs of a label
#' @keywords internal
#' @noRd
label_words <- function(x) {
  unname(Filter(\(g) inherits(g, "text") && nzchar(trimws(g$label)), as.list(x$children)))
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_strikeout <- function(x) {
  x <- NextMethod()
  # a problem with the lines must not keep the label from being drawn
  lines <- tryCatch(strikeout_lines(label_words(x), x$struck), error = function(e) NULL)
  if (is.null(lines)) x else grid::addGrob(x, lines)
}

#' The lines through a label's struck text
#' @param words its text grobs
#' @param struck from struck_words()
#' @returns a grob, or `NULL`
#' @keywords internal
#' @noRd
strikeout_lines <- function(words, struck) {
  if (!identical(vapply(words, \(w) w$label, ""), struck$word)) {
    return(NULL)
  }
  words <- words[!is.na(struck$span)]
  span <- struck$span[!is.na(struck$span)]
  if (length(words) == 0) {
    return(NULL)
  }
  left <- vapply(words, \(w) grid::convertX(w$x, "pt", valueOnly = TRUE), 1)
  right <- left +
    vapply(words, \(w) grid::convertWidth(grid::grobWidth(w), "pt", valueOnly = TRUE), 1)
  base <- vapply(words, \(w) grid::convertY(w$y, "pt", valueOnly = TRUE), 1)
  size <- vapply(words, \(w) w$gp$fontsize, 1)
  # one line through each span, or through its part of each line of text
  run <- cumsum(c(TRUE, diff(span) != 0 | diff(left) < 0))
  # at the height of its largest text, so that it is level through subscripts
  main <- vapply(split(seq_along(run), run), \(i) i[which.max(size[i])], 1L)
  y <- base[main] + 0.27 * size[main]
  grid::segmentsGrob(
    x0 = tapply(left, run, min),
    x1 = tapply(right, run, max),
    y0 = y,
    y1 = y,
    default.units = "pt",
    gp = grid::gpar(
      col = vapply(words[main], \(w) as.character(w$gp$col), ""),
      lwd = 0.06 * size[main] * 96 / 72,
      lineend = "butt"
    )
  )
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
    fallback <- if ("color" %in% nms) d$color else rep(diagram_option("ink"), nrow(d))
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
    if (any(grepl(strikeout_span, d$label, fixed = TRUE))) {
      cli::cli_warn(
        c(
          "Text along a curve is drawn without its strikeout.",
          i = "Strikeout is drawn in level labels ({.code label_sloped = FALSE})."
        ),
        class = "ggdiagram_strikeout",
        call = NULL
      )
    }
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
  # (a label has the user's ink from its shape's outline)
  ink <- given_ink()
  has_ink <- !is.null(ink) & (inherits_none | own %in% ink)
  if (!any(inherits_none, has_ink)) {
    return(d)
  }
  color <- if ("color" %in% names(d)) as.character(d$color) else rep(diagram_option("ink"), n)
  color[inherits_none & !seen(color)] <- diagram_option("ink")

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
  # the user's ink where it can be read, or else black or white
  for (i in which(has_ink & seen(behind) & !(behind %in% label_page_fill))) {
    color[i] <- if (contrast_ratio(ink, behind[i]) >= readable_contrast) {
      ink
    } else if (is_dark(behind[i], alpha[i])) {
      "white"
    } else {
      "black"
    }
  }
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
  luminance <- relative_luminance(rgba[c("red", "green", "blue")] * a + 1 - a)
  1.05 / (luminance + 0.05) > (luminance + 0.05) / 0.05
}

#' The luminance of a color, from 0 (black) to 1 (white), by the Web Content
#' Accessibility Guidelines
#' @param v its red, green, and blue, from 0 to 1
#' @keywords internal
#' @noRd
relative_luminance <- function(v) {
  v <- ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(v * c(0.2126, 0.7152, 0.0722))
}

#' The contrast ratio of a color and what is behind it, from 1 to 21
#' @param color,behind colors; `color` may be seen through, but not `behind`
#' @keywords internal
#' @noRd
contrast_ratio <- function(color, behind) {
  rgba <- grDevices::col2rgb(color, alpha = TRUE)[, 1] / 255
  back <- grDevices::col2rgb(behind)[, 1] / 255
  a <- rgba[["alpha"]]
  l <- c(relative_luminance(rgba[1:3] * a + back * (1 - a)), relative_luminance(back))
  (max(l) + 0.05) / (min(l) + 0.05)
}

# the least contrast of text and what is behind it, from the Web Content
# Accessibility Guidelines (level AA)
readable_contrast <- 4.5

#' Make colors dark or light enough for text
#'
#' A color that is hard to read on what is behind it is changed only in its
#' lightness (in OKLCH), just until its contrast is `readable_contrast`:
#' darker or lighter, whichever is the smaller change. The hue stays about the
#' same.
#' @param color colors of text. `NA` and colors that cannot be seen are kept.
#' @param behind what is behind each. If it is `NA`, or can be seen through,
#'   the color is kept.
#' @returns a character vector as long as `color`
#' @keywords internal
#' @noRd
readable_color <- function(color, behind) {
  one <- function(color, behind) {
    if (is.na(color) || !is_seen(color) || !is_opaque(behind, NULL) ||
      contrast_ratio(color, behind) >= readable_contrast) {
      return(color)
    }
    rgba <- grDevices::col2rgb(color, alpha = TRUE)[, 1]
    a <- rgba[["alpha"]] / 255
    solid <- rgba[1:3] * a + grDevices::col2rgb(behind)[, 1] * (1 - a)
    lch <- farver::convert_colour(matrix(solid, 1), from = "rgb", to = "oklch")
    # (grays have no hue)
    lch[is.na(lch)] <- 0
    at <- function(l) {
      # one of these can always be read, though a tint of the hue may not be
      if (l <= 0 || l >= 1) {
        return(if (l <= 0) "#000000" else "#FFFFFF")
      }
      lch[1] <- l
      farver::encode_colour(lch, from = "oklch")
    }
    # the lightness nearest to the color's own that can be read, on the way to
    # black (0) or to white (1)
    toward <- function(end) {
      if (contrast_ratio(at(end), behind) < readable_contrast) {
        return(NULL)
      }
      near <- lch[1]
      far <- end
      for (i in 1:12) {
        mid <- (near + far) / 2
        if (contrast_ratio(at(mid), behind) >= readable_contrast) far <- mid else near <- mid
      }
      far
    }
    l <- c(toward(0), toward(1))
    at(l[which.min(abs(l - lch[1]))])
  }
  # each pair of colors is worked out once
  pair <- paste(color, behind)
  first <- !duplicated(pair)
  out <- mapply(one, color[first], behind[first], USE.NAMES = FALSE)
  as.character(out)[match(pair, pair[first])]
}

# Labels of lines on what is behind them ----

# What is behind such a label is not known until the plot is built. The layer of
# a line's labels says which of them have a box of the default color or no box
# (`label_on_page`), and the color of their line, if they have taken it
# (`label_of_line`). The plot's coord finds the filled shapes that they are on
# (`label_behind`; see CoordDiagram), and the layer's geom, which is given the
# theme, sets the colors of the boxes and the text.

#' The fill of a label's box, unless it is given
#'
#' White, by the other name that R has for it, so that a box a user has made
#' `"white"` can be told from it. On a line, the box takes the color of what is
#' behind it when the plot is built.
#' @keywords internal
#' @noRd
label_page_fill <- "grey100"

label_page_columns <- c("label_on_page", "label_of_line", "label_behind")

#' Have labels match what is behind them when the plot is built
#' @param layers the layers of a line's labels
#' @param x the line
#' @returns the layers. Boxes with a fill of their own are not changed, and
#'   neither is text with a color of its own.
#' @keywords internal
#' @noRd
page_label_layers <- function(layers, x) {
  # the colors that the labels take from the line, on their boxes and as they are
  taken <- function(fill) {
    lab <- x@label
    lab@color <- character(0)
    if (!is.null(fill)) {
      lab@fill <- fill
    }
    color <- label_line_color(lab, character(0), x@color, x@gradient, x@length)@color
    rep_len(if (length(color) == 0) diagram_option("ink") else as.character(color), max(lab@length, 1))
  }
  on_box <- taken(NULL)
  of_line <- taken(NA_character_)
  one <- function(layer) {
    if (!inherits(layer, "Layer")) {
      return(if (is.list(layer)) lapply(layer, one) else layer)
    }
    d <- layer$data
    if (!is.data.frame(d) || !all(c("label", "fill") %in% names(d)) || nrow(d) == 0) {
      return(layer)
    }
    fill <- as.character(d$fill)
    color <- rep_len(if (is.null(d[["color"]])) diagram_option("ink") else as.character(d[["color"]]), nrow(d))
    d$label_of_line <- of_line[match(color, on_box)]
    no_box <- !vapply(fill, is_seen, logical(1), USE.NAMES = FALSE)
    d$label_on_page <- fill %in% label_page_fill | (no_box & !is.na(d$label_of_line))
    if (!any(d$label_on_page)) {
      return(layer)
    }
    d$label_behind <- NA_character_
    layer$data <- d
    for (column in label_page_columns) {
      layer$mapping[[column]] <- as.name(column)
    }
    layer$geom <- geom_on_page(layer$geom)
    layer
  }
  one(layers)
}

#' A geom that matches the boxes and text of labels to what is behind them
#' @param geom the geom of a layer of labels
#' @keywords internal
#' @noRd
geom_on_page <- function(geom) {
  ggplot2::ggproto(
    NULL,
    geom,
    use_defaults = function(self, data, ..., theme = NULL) {
      data <- ggplot2::ggproto_parent(geom, self)$use_defaults(data, ..., theme = theme)
      if (any(data$label_on_page %in% TRUE)) {
        data <- label_match_page(data, page_color(theme))
      }
      data[setdiff(names(data), label_page_columns)]
    }
  )
}

#' Give labels that are not on lines boxes with the color of the plot's paper
#'
#' As in `ggplot2::geom_label()`, but boxes stay white if the theme's `paper`
#' can be seen through (as that of `theme_void()` is unless it is given). The
#' boxes of labels on lines are left for label_match_page().
#' @param layer a layer of labels, or a list of them
#' @keywords internal
#' @noRd
label_on_paper <- function(layer) {
  if (is.list(layer) && !inherits(layer, "Layer")) {
    return(lapply(layer, label_on_paper))
  }
  if (!inherits(layer, "Layer") || !any(as.character(layer$data[["fill"]]) %in% label_page_fill)) {
    return(layer)
  }
  geom <- layer$geom
  layer$geom <- ggplot2::ggproto(
    NULL,
    geom,
    use_defaults = function(self, data, ..., theme = NULL) {
      data <- ggplot2::ggproto_parent(geom, self)$use_defaults(data, ..., theme = theme)
      paper <- if (!is.null(theme)) ggplot2::calc_element("geom", theme)@paper
      if (is.null(data$label_on_page) && length(paper) == 1 && is_opaque(paper, NULL)) {
        fill <- as.character(data$fill)
        fill[fill %in% label_page_fill] <- paper
        data$fill <- fill
      }
      data
    }
  )
  layer
}

#' Match the boxes and text of labels to what is behind them
#'
#' Text with its line's color is made readable. A box takes the color of what
#' is behind it, but stays white if text with a color of its own would be
#' easier to read on white, and hard to read otherwise.
#' @param data the data of a layer of labels, with its defaults
#' @param page the color of the page
#' @keywords internal
#' @noRd
label_match_page <- function(data, page) {
  i <- which(data$label_on_page %in% TRUE)
  behind <- color_over(data$label_behind[i], page)
  # (the columns are marked with I())
  color <- as.character(data$colour)
  text_name <- intersect(c("text.colour", "textcolour"), names(data))[1]
  text <- if (is.na(text_name)) color else as.character(data[[text_name]])
  text[is.na(text)] <- color[is.na(text)]
  of_line <- as.character(data$label_of_line[i])
  takes <- !is.na(of_line) & text[i] == color[i]
  text[i][takes] <- readable_color(of_line[takes], behind[takes])
  color[i][takes] <- text[i][takes]
  data$colour <- color
  if (!is.na(text_name)) {
    data[[text_name]] <- text
  }
  fill <- as.character(data$fill)
  boxed <- fill[i] %in% label_page_fill
  hard <- purrr::map2_lgl(text[i], behind, \(t, b) {
    contrast <- contrast_ratio(t, b)
    contrast < readable_contrast && contrast < contrast_ratio(t, "white")
  })
  fill[i][boxed] <- ifelse(hard, "white", behind)[boxed]
  data$fill <- fill
  data
}

#' The color seen where shapes lie on a page
#' @param fills for each place, the colors of the shapes there from the lowest
#'   to the highest, as one string (see label_find_behind()), or `NA` if none
#' @param page the color of the page
#' @returns opaque colors
#' @keywords internal
#' @noRd
color_over <- function(fills, page) {
  vapply(as.character(fills), \(f) {
    if (is.na(f)) {
      return(page)
    }
    v <- grDevices::col2rgb(page)
    for (shape in strsplit(f, " ", fixed = TRUE)[[1]]) {
      s <- grDevices::col2rgb(shape, alpha = TRUE)
      v <- v + (s[1:3, , drop = FALSE] - v) * s[4] / 255
    }
    grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255)
  }, character(1), USE.NAMES = FALSE)
}

#' The color of the page: the background of the panel, or of the plot if the
#' panel has none, or white
#' @param theme a complete theme, or `NULL`
#' @keywords internal
#' @noRd
page_color <- function(theme) {
  for (part in c("panel.background", "plot.background")) {
    fill <- if (!is.null(theme)) ggplot2::calc_element(part, theme)$fill
    if (length(fill) == 1 && is_opaque(fill, NULL)) {
      return(fill)
    }
  }
  "white"
}

#' Note the filled shapes that the labels of lines are on
#' @param data the layers' data, as a coord's `setup_data()` gets it
#' @returns the data, with the colors of those shapes, from the lowest to the
#'   highest, in `label_behind`, as one string for color_over()
#' @keywords internal
#' @noRd
label_find_behind <- function(data) {
  for (k in seq_along(data)) {
    d <- data[[k]]
    if (!is.data.frame(d) || !("label_on_page" %in% names(d)) || !all(c("x", "y") %in% names(d))) {
      next
    }
    # text along a curve has a row for each point of the curve
    label <- if (is.null(d[["group"]])) seq_len(nrow(d)) else paste(d[["group"]], d[[".group"]])
    for (l in unique(label[d$label_on_page %in% TRUE])) {
      rows <- which(label == l)
      at <- d[rows[ceiling(length(rows) / 2)], ]
      fills <- unlist(lapply(data[seq_len(k - 1)], \(shapes) {
        fill_at(shapes, at$x, at$y, at[[".group"]])
      }))
      if (length(fills) > 0) {
        data[[k]]$label_behind[rows] <- paste(fills, collapse = " ")
      }
    }
  }
  data
}

#' The fills of the shapes in a layer that hold a point
#' @param d the layer's data
#' @param panel the group of a path diagram that the point is in, each of which
#'   has a panel of its own, or `NULL`
#' @returns their colors, with their opacity, in the order they are drawn, or
#'   `NULL` if no filled shape holds the point
#' @keywords internal
#' @noRd
fill_at <- function(d, x, y, panel = NULL) {
  if (!is.data.frame(d) || !("fill" %in% names(d)) || "label" %in% names(d) ||
    !is.character(d$fill) || !is.numeric(x) || !is.numeric(y)) {
    return(NULL)
  }
  d <- d[vapply(d$fill, is_seen, logical(1), USE.NAMES = FALSE), , drop = FALSE]
  if (!is.null(panel) && !is.null(d[[".group"]])) {
    d <- d[d[[".group"]] == panel, , drop = FALSE]
  }
  col <- \(name, default) if (is.null(d[[name]])) rep(default, nrow(d)) else as.numeric(d[[name]])
  hit <- integer(0)
  if (nrow(d) > 0 && all(c("x0", "y0") %in% names(d)) && any(c("r", "a") %in% names(d))) {
    # circles, and ellipses (with exponents other than 2, superellipses)
    a <- col("a", NA_real_)
    a[is.na(a)] <- col("r", NA_real_)[is.na(a)]
    b <- col("b", NA_real_)
    b[is.na(b)] <- a[is.na(b)]
    angle <- col("angle", 0)
    dx <- x - d$x0
    dy <- y - d$y0
    along <- abs(dx * cos(angle) + dy * sin(angle)) / a
    across <- abs(dy * cos(angle) - dx * sin(angle)) / b
    hit <- which(along^col("m1", 2) + across^col("m2", 2) < 1)
  } else if (nrow(d) > 0 && all(c("x", "y", "group") %in% names(d)) && is.numeric(d$x) && is.numeric(d$y)) {
    hit <- purrr::keep(split(seq_len(nrow(d)), d$group), \(i) {
      length(i) > 2 && within_outline(c(x, y), cbind(d$x[i], d$y[i]))
    }) |>
      purrr::map_int(1)
  }
  if (length(hit) == 0) {
    return(NULL)
  }
  hit <- sort(hit)
  alpha <- col("alpha", 1)[hit]
  alpha[is.na(alpha)] <- 1
  rgba <- grDevices::col2rgb(d$fill[hit], alpha = TRUE)
  grDevices::rgb(rgba[1, ], rgba[2, ], rgba[3, ], rgba[4, ] * alpha, maxColorValue = 255)
}
