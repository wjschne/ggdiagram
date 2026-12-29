# Labels at the middle of what is seen of an arrow ----

# An arrowhead is part of its arrow, so a label halfway along the arrow is
# closer to the head than to the other end of the line that can be seen. How
# much closer depends on the size of the figure, because arrowheads are sized
# in mm. So a label with no `position` is moved when it is drawn, to the
# middle of the line between the head and the fins (or what `resect` leaves).
#
# The layer of a line's labels says which line each label is on
# (`label_middle_row`), and its geom has the layers of the lines. When the
# geom is given the theme, it finds what each line is drawn with
# (`label_arrow`), from which the line can be measured (label_middle_seen()).

#' The lines whose labels go to the middle of what is seen of them
#' @param x a segment, arc, path, or Bezier curve
#' @returns a number for each label: which line it is on, or `NA` for a label
#'   that stays where it is (one with a `position`, or moved by hand). `NULL`
#'   if they all stay.
#' @keywords internal
#' @noRd
label_middle_rows <- function(x) {
  label <- x@label
  n <- x@length
  if (!S7::S7_inherits(label, ob_label) || label@length != n || same_ends(x)) {
    return(NULL)
  }
  rows <- seq_len(n)
  rows[!is.na(rep_len(label@position, n))] <- NA
  # text along a curve may have a place of its own
  if (!S7::S7_inherits(x, ob_segment) && length(label@hjust) > 0) {
    hjust <- rep_len(purrr::map_dbl(label@hjust, just_number), n)
    rows[rep_len(x@label_sloped, n) & !near_equal(hjust, 0.5)] <- NA
  }
  if (all(is.na(rows))) {
    return(NULL)
  }
  if (!all(label@center == ob_point(0, 0))) {
    m <- midpoint(x, position = 0.5)
    off <- sqrt((label@center@x - m@x)^2 + (label@center@y - m@y)^2)
    size <- pmax(1, abs(m@x), abs(m@y))
    rows[!(off < 1e-6 * size)] <- NA
  }
  if (all(is.na(rows))) NULL else rows
}

#' Are both ends of every line alike, so that its middle is the middle of what
#' is seen?
#' @keywords internal
#' @noRd
same_ends <- function(x) {
  # a head with no length (that of a line without an arrowhead) is none
  points <- \(h) if (is.matrix(h)) list(h) else unclass(h)
  flat <- \(h) all(purrr::map_lgl(points(h), \(m) is.null(m) || (is.matrix(m) && all(m[, 1] == 0))))
  heads <- \(h) if (all(purrr::map_lgl(h, flat))) list() else lapply(h, unclass)
  alike <- \(a, b) identical(unclass(a), unclass(b))
  no_label <- length(x@from_label) == 0 && length(x@to_label) == 0
  no_label &&
    identical(heads(x@arrow_head), heads(x@arrow_fins)) &&
    alike(x@length_head, x@length_fins) &&
    alike(x@resect_head, x@resect_fins) &&
    alike(x@linewidth_head, x@linewidth_fins)
}

#' Give the layers of labels the layers of their lines
#' @param labels,lines layers, or lists of them
#' @returns `labels`
#' @keywords internal
#' @noRd
label_middle_layers <- function(labels, lines) {
  flat <- function(l) {
    if (inherits(l, "Layer")) list(l) else if (is.list(l)) do.call(c, lapply(l, flat))
  }
  lines <- Filter(\(l) "label_end_row" %in% names(l$data), flat(lines))
  one <- function(layer) {
    if (!inherits(layer, "Layer")) {
      return(if (is.list(layer)) lapply(layer, one) else layer)
    }
    if (!all(is.na(layer$data[["label_middle_row"]] %||% NA))) {
      layer$mapping$label_middle_row <- quote(label_middle_row)
      on_curve <- inherits(layer$geom, "GeomLabelpath")
      layer$geom <- geom_label_middle(if (on_curve) layer$geom else GeomLabelText, lines, on_curve)
    }
    layer
  }
  if (length(lines) == 0) labels else one(labels)
}

#' A geom that finds what the lines of its labels are drawn with
#' @param geom the geom of a layer of labels
#' @param lines the layers of the lines
#' @param on_curve does the text run along the lines?
#' @keywords internal
#' @noRd
geom_label_middle <- function(geom, lines, on_curve = FALSE) {
  # so that a saved plot does not hold the frames that called this one
  force(geom)
  force(lines)
  ggplot2::ggproto(
    NULL,
    geom,
    use_defaults = function(self, data, ..., theme = NULL) {
      data <- ggplot2::ggproto_parent(geom, self)$use_defaults(data, ..., theme = theme)
      rows <- data[["label_middle_row"]]
      if (!all(is.na(rows %||% NA))) {
        data$label_arrow <- label_arrows(lines, as.integer(rows), theme)
      }
      data
    },
    # (GeomLabelText draws the others)
    draw_layer = function(self, data, params, layout, coord) {
      grobs <- ggplot2::ggproto_parent(geom, self)$draw_layer(data, params, layout, coord)
      if (!on_curve || is.null(data$label_arrow)) {
        return(grobs)
      }
      panels <- split(data, data$PANEL)
      if (length(panels) != length(grobs)) {
        return(grobs)
      }
      grobs[] <- purrr::pmap(list(grobs, panels, layout$panel_params), \(g, d, panel_params) {
        first <- !duplicated(d$group)
        if (!inherits(g, "labelpath") || length(g$textpath$label) != sum(first)) {
          return(g)
        }
        # in the order that geomtextpath draws the groups
        first <- which(first)[order(d$group[first])]
        g$arrows <- lapply(d$label_arrow[first], label_arrow_grob, panel_params, coord)
        class(g) <- c("ggdiagram_middle_textpath", class(g))
        g
      })
      grobs
    }
  )
}

#' What the lines of labels are drawn with
#' @param lines the layers of the lines
#' @param rows which line each label is on, or `NA`
#' @param theme the plot's theme, which has the default width of lines
#' @returns a list with, for each label, `NULL` or the `geom`, `data`, and
#'   `params` of its line
#' @keywords internal
#' @noRd
label_arrows <- function(lines, rows, theme) {
  out <- vector("list", length(rows))
  for (layer in lines) {
    on <- layer$data$label_end_row
    k <- which(rows %in% on)
    if (length(k) == 0) {
      next
    }
    d <- layer$data[on %in% rows[k], , drop = FALSE]
    on <- d$label_end_row
    drawn <- lapply(layer$mapping, rlang::eval_tidy, data = d)
    names(drawn) <- ggplot2::standardise_aes_names(names(drawn))
    drawn <- layer$geom$use_defaults(
      structure(drawn, class = "data.frame", row.names = seq_len(nrow(d))),
      layer$aes_params,
      theme = theme
    )
    params <- layer$geom_params
    ends <- params$label_ends
    # what is drawn over the line, and how it is colored, takes no room
    params[c("gradient", "stops", "space", "mark", "page_bend", "label_ends")] <- NULL
    params <- params[intersect(names(params), layer$geom$parameters(TRUE))]
    for (i in k) {
      own <- drawn[on == rows[i], , drop = FALSE]
      own$group <- 1L
      out[[i]] <- list(
        geom = layer$geom,
        data = own,
        params = c(params, list(label_ends = ends[match(rows[i], unique(layer$data$label_end_row))]))
      )
    }
  }
  out
}

#' The arrow that a label is on, as a grob to measure
#' @param arrow from label_arrows()
#' @returns a grob, or `NULL` if it cannot be measured
#' @keywords internal
#' @noRd
label_arrow_grob <- function(arrow, panel_params, coord) {
  if (is.null(arrow)) {
    return(NULL)
  }
  tryCatch(
    {
      d <- arrow$data
      # these positions have not been through the plot's scales
      for (a in intersect(c("x", "y", "xend", "yend"), names(d))) {
        scale <- panel_params[[substr(a, 1, 1)]]
        d[[a]] <- as.numeric(unclass(d[[a]]))
        if (!is.null(scale)) {
          d[[a]] <- on_scale(scale, d[[a]])
        }
      }
      g <- rlang::exec(arrow$geom$draw_panel, d, panel_params, coord, !!!arrow$params)
      while (!inherits(g, "arrow_path") && length(g$children) == 1) {
        g <- g$children[[1]]
      }
      if (inherits(g, "arrow_path")) g
    },
    error = function(e) NULL
  )
}

#' Where the middle of what is seen of an arrow is
#' @param x from label_arrow_grob(), in the viewport it is drawn in
#' @returns a list: how far `along` the arrow it is (0.5 is the middle of the
#'   whole arrow), the arrow's length (`long`, mm), and how far it is from the
#'   middle of the whole arrow, right and up (`shift`, mm)
#' @keywords internal
#' @noRd
label_middle_seen <- function(x) {
  whole <- list(along = 0.5, long = 0, shift = c(0, 0))
  if (is.null(x)) {
    return(whole)
  }
  tryCatch(
    {
      x <- fit_heads_to_legs(x)
      short <- find_short_arrows(x)
      if (length(short$which) > 0) {
        # it is drawn with a smaller head, or not at all
        if (!diagram_option("shrink_arrowheads")) {
          return(whole)
        }
        fitted <- shrink_short_arrows(x, short)
        if (length(fitted$left) > 0) {
          return(whole)
        }
        x <- fitted$x
      }
      xy <- cbind(
        grid::convertX(x$x, "mm", valueOnly = TRUE),
        grid::convertY(x$y, "mm", valueOnly = TRUE)
      )
      cut <- shaft_setbacks(x, 1L, 1L, nrow(xy))
      long <- sum(sqrt(rowSums(diff(xy)^2)))
      seen <- (cut[["start"]] + long - cut[["end"]]) / 2 / long
      shift <- point_along_path(xy, seen) - point_along_path(xy, 0.5)
      if (all(is.finite(shift))) list(along = seen, long = long, shift = shift) else whole
    },
    error = function(e) whole
  )
}

#' Draw a label at the middle of what is seen of its arrow
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_middle_label <- function(x) {
  shift <- label_middle_seen(x$arrow)$shift
  label <- x$label
  if (any(shift != 0)) {
    label <- grid::grobTree(label, vp = grid::viewport(
      x = grid::unit(0.5, "npc") + grid::unit(shift[1], "mm"),
      y = grid::unit(0.5, "npc") + grid::unit(shift[2], "mm")
    ))
  }
  grid::setChildren(x, grid::gList(label))
}

#' Draw text along a curve at the middle of what is seen of its arrow
#'
#' geomtextpath puts the text `hjust` of the way along the part of the curve
#' that it does not fill.
#' @noRd
#' @exportS3Method grid::makeContent
makeContent.ggdiagram_middle_textpath <- function(x) {
  hjust <- rep_len(x$textpath$params$hjust, length(x$arrows))
  for (i in which(!purrr::map_lgl(x$arrows, is.null))) {
    seen <- label_middle_seen(x$arrows[[i]])
    width <- attr(x$textpath$label[[i]], "metrics")$width[1] * 25.4
    room <- seen$long - (width %||% 0)
    if (is.numeric(hjust) && isTRUE(room > 0)) {
      hjust[i] <- min(1, max(0, hjust[i] + (seen$along - 0.5) * seen$long / room))
    }
  }
  x$textpath$params$hjust <- hjust
  class(x) <- setdiff(class(x), "ggdiagram_middle_textpath")
  grid::makeContent(x)
}
