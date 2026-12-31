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

# Turning text into HTML is the slowest part of measuring and drawing a label,
# and each label is both measured and drawn, so the latest texts are kept
label_html_kept <- new.env(parent = emptyenv())

#' The HTML of a label's text, as gridtext makes it
#' @param text the text of one label
#' @keywords internal
#' @noRd
label_html <- function(text) {
  text <- as.character(text)
  if (is.na(text)) {
    text <- ""
  }
  # (a name cannot be empty)
  key <- paste0("text ", text)
  if (is.null(label_html_kept[[key]])) {
    if (length(label_html_kept) > 1000) {
      rm(list = ls(label_html_kept), envir = label_html_kept)
    }
    label_html_kept[[key]] <- markdown::markdownToHTML(text = text, options = c("use_xhtml", "fragment_only"))
  }
  label_html_kept[[key]]
}

#' A label on one or more lines, not wrapped
#' @param text the text of one label
#' @param ... passed to `gridtext::richtext_grob()`
#' @keywords internal
#' @noRd
label_grob <- function(text, ...) {
  gridtext::richtext_grob(label_html(text), ..., use_markdown = FALSE)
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
    label_html(text),
    use_markdown = FALSE,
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
#' @returns `d`, as it is if no label fills its shape or has a `valign`, or
#'   with the columns `box_width` (`NA` for a label that does not fill its
#'   shape), `label_box_valign` (a number, or `NA` for text in the middle), and
#'   `label_box_outline`: the outline from the label's point, as a matrix with
#'   `u` along the text and `v` up it (`NULL` for a label with neither)
#' @keywords internal
#' @noRd
label_shape_room <- function(d, shape) {
  n <- nrow(d)
  fills <- is.infinite(rep_len(d[["text_width"]] %||% NA_real_, n))
  valign <- rep_len(d[["valign"]] %||% NA_real_, n)
  valign <- ifelse(is.na(valign), 0.5, purrr::map_dbl(valign, just_number))
  valign[valign == 0.5 | is.na(d$label)] <- NA
  if (!any(fills, !is.na(valign))) {
    return(d)
  }
  outlines <- label_outlines(shape)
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
    if (!fills[i] || is.na(d$label[i])) {
      return(NA_real_)
    }
    label_room_width(
      outlines[[shape_of[i]]], d$x[i], d$y[i], angle[i], hjust[i], vjust[i]
    )
  })
  if (!any(fills)) {
    d$box_width <- NULL
  }
  if (!all(is.na(valign))) {
    d$label_box_valign <- valign
  }
  d$label_box_outline <- purrr::map(seq_len(n), \(i) {
    if (is.na(valign[i]) && is.na(d[["box_width"]][i] %||% NA)) {
      return(NULL)
    }
    dx <- outlines[[shape_of[i]]][, 1] - d$x[i]
    dy <- outlines[[shape_of[i]]][, 2] - d$y[i]
    a <- angle[i] / 180
    cbind(u = dx * cospi(a) + dy * sinpi(a), v = dy * cospi(a) - dx * sinpi(a))
  })
  d
}

# Text at the top or bottom of its shape ----

#' How far up a label moves from its point for its `valign`
#'
#' The label is centered on its point. At the top, it is moved up until the
#' outline above it is in the way of its box, and at the bottom, down.
#' @param xy the outline from the label's point, a two-column matrix
#' @param width,height of the label's box, in the units of `xy`
#' @param valign from 0 (bottom) to 1 (top)
#' @returns the distance, negative for down
#' @keywords internal
#' @noRd
label_valign_shift <- function(xy, width, height, hjust = 0.5, valign = 0.5) {
  toward <- sign(valign - 0.5)
  u <- xy[, 1]
  v <- xy[, 2] * toward
  nxt <- c(seq_along(u)[-1], 1)
  eps <- 1e-6 * max(diff(range(u)), diff(range(v)))
  left <- -hjust * width + eps
  right <- (1 - hjust) * width - eps
  # where the sides of the box meet the outline
  meets <- function(u0) {
    crosses <- (u <= u0) != (u[nxt] <= u0)
    (v + (u0 - u) / (u[nxt] - u) * (v[nxt] - v))[crosses]
  }
  above <- c(meets(left), meets(right), meets(0), v[u > left & u < right])
  above <- above[above > eps]
  if (toward == 0 || length(above) == 0) {
    return(0)
  }
  # text with no room to move stays in the middle
  toward * abs(2 * valign - 1) * max(0, min(above) - height / 2)
}

#' @param draw a function of how far up the label is moved (in plot units)
#'   that gives its grob
#' @param unit how much of the panel's width and height a plot unit is
#' @param ... `outline`, `hjust`, and `valign`
#' @keywords internal
#' @noRd
label_valign_grob <- function(draw, unit, ...) {
  grid::gTree(draw = draw, unit = unit, ..., cl = "ggdiagram_valign_label")
}

#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_valign_label <- function(x) {
  # a plot unit in mm
  mm <- x$unit * c(
    grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
    grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  )
  # (measuring the text in the middle must not note that it does not fit there)
  noted <- label_overflow$text
  g <- x$draw(0)
  shift <- label_valign_shift(
    x$outline,
    grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE) / mm[1],
    grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE) / mm[2],
    x$hjust,
    x$valign
  )
  label_overflow$text <- noted
  grid::setChildren(x, grid::gList(if (shift == 0) g else x$draw(shift)))
}

# Its size is that of its box, wherever that is

#' @noRd
#' @exportS3Method grid::widthDetails
widthDetails.ggdiagram_valign_label <- function(x) {
  grid::grobWidth(x$draw(0))
}

#' @noRd
#' @exportS3Method grid::heightDetails
heightDetails.ggdiagram_valign_label <- function(x) {
  grid::grobHeight(x$draw(0))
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
    text <- entities_as_marks(trimws(gsub("\\s+", " ", text)))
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
