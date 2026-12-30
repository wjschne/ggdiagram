# check_diagram ----

#' List the problems in a drawn diagram
#'
#' Finds mistakes that show only when a diagram is drawn, such as shapes that
#' overlap or text that is too long for its shape, and describes them in
#' words. It is for anyone who writes a diagram in code without looking at
#' each version of it, including AI assistants.
#'
#' The plot is laid out for a figure of the given size, but no file is kept.
#' Text has the same size in a small figure as in a large one, so give the
#' `width` and `height` the figure will have.
#'
#' The checks, by the names used in `problem` and `ignore`:
#'
#' * `"overlap"`: two shapes overlap in part, or are in the same place. A
#'   shape inside a larger one is not a problem.
#' * `"hidden"`: a shape or text is covered by a filled shape drawn after it,
#'   or text cannot be seen because it has no color or the color of what is
#'   behind it.
#' * `"low_contrast"`: text is hard to read on what is behind it, because the
#'   contrast of their colors is under 3 to 1. What is behind the text is its
#'   box, the shapes that it is on, or the background of the plot's theme. For
#'   text that is not large, 4.5 to 1 or more is better (level AA of the Web
#'   Content Accessibility Guidelines).
#' * `"text_fit"`: text sticks out of the shape it is in.
#' * `"text_on_shape"`: text is partly on a shape that it is not in.
#' * `"text_on_text"`: two texts overlap, or the filled box of one covers part
#'   of the other.
#' * `"text_on_arrow"`: text is on an arrow or a line that it does not label,
#'   or nearly touches it (within a quarter of the text's height), or text and
#'   an arrowhead (even of the arrow it labels) cover each other.
#' * `"arrow_through_shape"`: an arrow or a line crosses a shape that it
#'   neither starts nor ends at.
#' * `"short_arrow"`: an arrow is too short to be drawn.
#' * `"off_figure"`: a shape or text runs past the edge of the figure.
#'
#' Shapes have no names in a plot, so a shape is described by the text in it,
#' and an arrow by what is at its ends.
#'
#' The scales of a diagram are equal, so a figure of another shape than the
#' diagram's has empty space, and may make the diagram smaller than it could
#' be. When the figure is much too tall or too wide, the printed result
#' mentions a size that the diagram would fill. [suggest_size()] looks for a
#' size with fewer problems.
#'
#' No list of problems is complete. Text centered on an arrow or on the edge
#' of a shape is taken for its label. The lines of [ob_line()] and
#' [ob_brace()] and layers from other packages are not checked.
#' @param plot a plot made with [ggdiagram()]. The default is the last plot
#'   made or shown.
#' @param width,height the size of the figure in inches
#' @param ignore the names of checks to leave out (e.g., `"overlap"` for a
#'   diagram whose shapes are meant to overlap)
#' @returns a tibble with one row for each problem, which prints as a list of
#'   sentences. Its columns are `problem` (the name of the check), `what` and
#'   `with` (what the problem is about), `x` and `y` (where it is, in the
#'   plot's units), `panel` (the panel of a plot with facets), and `message`.
#'   It has no rows when no problems are found.
#' @seealso [suggest_size()], [ggdiagram()]
#' @export
#' @examples
#' box <- redefault(ob_rectangle, width = 2, height = 1)
#' a <- box(label = "Start")
#' b <- box(x = 3, label = "Review by the committee")
#' d <- box(x = 6, label = "Done")
#' p <- ggdiagram() + a + b + d + connect(a, d)
#' check_diagram(p, width = 6, height = 3)
#'
#' # Leave out a check
#' check_diagram(p, width = 6, height = 3, ignore = "arrow_through_shape")
check_diagram <- function(
  plot = ggplot2::last_plot(),
  width = 7,
  height = 5,
  ignore = character(0)
) {
  check_diagram_plot(plot)
  check_figure_size(width, "width")
  check_figure_size(height, "height")
  if (length(ignore) > 0) {
    ignore <- rlang::arg_match(ignore, diagram_checks, multiple = TRUE)
  }

  panels <- read_diagram(plot, width, height)
  found <- purrr::imap(panels, \(p, i) {
    d <- diagram_problems(p)
    d$panel <- rep(as.integer(i), nrow(d))
    if (length(panels) > 1) {
      d$message <- sub("[.]$", paste0(" in panel ", i, "."), d$message)
    }
    d
  })
  found <- dplyr::bind_rows(no_diagram_problems(), found)
  found <- found[!found$problem %in% ignore, ]
  tibble::new_tibble(
    found,
    nrow = nrow(found),
    class = "ggdiagram_check",
    figure = c(width, height),
    fills = attr(panels, "fills")
  )
}

diagram_checks <- c(
  "overlap", "hidden", "low_contrast", "text_fit", "text_on_shape", "text_on_text",
  "text_on_arrow", "arrow_through_shape", "short_arrow", "off_figure"
)

# The least contrast of text and what is behind it that is not reported. Colors
# just under `readable_contrast` are common, and the user has chosen them.
checked_contrast <- 3

#' @keywords internal
#' @noRd
check_diagram_plot <- function(plot, call = rlang::caller_env()) {
  if (!ggplot2::is_ggplot(plot)) {
    cli::cli_abort(
      c(
        "{.arg plot} must be a plot made with {.fn ggdiagram}, not {.obj_type_friendly {plot}}.",
        i = "Add objects to a plot first (e.g., {.code ggdiagram() + ob_circle()})."
      ),
      call = call
    )
  }
}

#' @keywords internal
#' @noRd
check_figure_size <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x <= 0) {
    cli::cli_abort(
      "{.arg {arg}} must be a positive number of inches, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
}

#' @keywords internal
#' @noRd
no_diagram_problems <- function() {
  tibble::tibble(
    problem = character(0),
    what = character(0),
    with = character(0),
    x = numeric(0),
    y = numeric(0),
    panel = integer(0),
    message = character(0)
  )
}

#' @noRd
#' @export
print.ggdiagram_check <- function(x, n = 20, ...) {
  figure <- attr(x, "figure")
  size <- if (is.null(figure)) {
    ""
  } else {
    paste0(" in a figure of ", figure[1], " x ", figure[2], " inches")
  }
  count <- nrow(x)
  if (is.null(x[["message"]])) {
    # columns were taken away
    print(tibble::as_tibble(unclass(x)), ...)
    return(invisible(x))
  }
  found <- if (count == 0) {
    "No problems found"
  } else {
    paste(count, if (count == 1) "problem" else "problems")
  }
  cat(found, size, "\n", sep = "")
  cat(paste0("* ", utils::head(x$message, n), "\n", recycle0 = TRUE), sep = "")
  if (count > n) {
    cat("... and ", count - n, " more\n", sep = "")
  }
  cat(better_shape(figure, attr(x, "fills")))
  invisible(x)
}

# A figure is said to have a poor shape if the diagram fills less than this
# share of it
least_filled <- 2 / 3
# the longest side of a suggested figure (inches), which fits on a page
longest_side <- 10

#' A sentence about a figure whose shape is far from the diagram's
#' @param figure its width and height
#' @param fills the size the diagram would fill, from `filled_size()`
#' @returns a line of text, empty if the shape is good enough
#' @keywords internal
#' @noRd
better_shape <- function(figure, fills) {
  if (is.null(figure) || is.null(fills)) {
    return("")
  }
  shape <- (fills[2] / fills[1]) / (figure[2] / figure[1])
  if (min(shape, 1 / shape) >= least_filled) {
    return("")
  }
  paste0(
    "The diagram would ",
    if (any(fills > figure + 0.05)) "be larger" else "have less empty space around it",
    " in a figure of about ", size_text(fills), " inches\n"
  )
}

#' @keywords internal
#' @noRd
size_text <- function(size) {
  paste(format(round(size, 1), trim = TRUE, drop0trailing = TRUE)[1:2], collapse = " x ")
}

# suggest_size ----

#' Suggest a size for the figure of a diagram
#'
#' Finds the shape of figure that a diagram fills, with no empty space at its
#' sides or above and below it, and then the smallest figure of that shape in
#' which [check_diagram()] finds the fewest problems. Text has the same size in
#' a small figure as in a large one, so a larger figure has more room for it.
#'
#' The figure starts at `width` and is made larger, in steps of about 15%,
#' until there are no problems or a side is `max_size` inches long. The plot is
#' laid out for each size, which can take a few seconds for a large diagram.
#'
#' Some problems do not depend on the size (e.g., an arrow that goes through a
#' shape). If they remain, the diagram itself needs a change.
#' @param width the least width of the figure in inches (e.g., that of the
#'   page). The suggested figure is narrower only if it would otherwise be taller
#'   than `max_size`.
#' @param max_size the longest that the width or height can be, in inches
#' @inheritParams check_diagram
#' @returns a tibble with one row for each size that was tried, which prints as
#'   a sentence. The suggested size is in the first row. Its columns are
#'   `width`, `height`, and `problems` (how many were found).
#' @seealso [check_diagram()]
#' @export
#' @examples
#' p <- ggdiagram() + ob_path_diagram("m ~ .5 * x\ny ~ .4 * m")
#' size <- suggest_size(p, width = 6)
#' size
#'
#' # To save the figure at that size
#' # ggplot2::ggsave("diagram.pdf", p, width = size$width[1], height = size$height[1])
suggest_size <- function(
  plot = ggplot2::last_plot(),
  width = 7,
  max_size = 10,
  ignore = character(0)
) {
  check_diagram_plot(plot)
  check_figure_size(width, "width")
  check_figure_size(max_size, "max_size")
  if (max_size < width) {
    cli::cli_abort(
      "{.arg max_size} ({max_size}) must be at least as large as {.arg width} ({width})."
    )
  }
  tried <- list()
  height <- min(width, max_size)
  repeat {
    size <- c(width, height)
    # the room that labels need depends on the size, so the shape does, too
    for (i in 1:4) {
      fills <- filled_size(plot, size, max_size)
      if (is.null(fills)) {
        cli::cli_abort(c(
          "The scales of {.arg plot} are not equal, so it fills a figure of any shape.",
          i = "Use {.fn check_diagram} to compare sizes."
        ))
      }
      done <- max(abs(fills - size)) < 0.05
      size <- fills
      if (done) {
        break
      }
    }
    # (so that nothing is lost at the edges)
    size <- pmin(ceiling(size * 10 - 1e-6) / 10, max_size)
    found <- nrow(check_diagram(plot, size[1], size[2], ignore = ignore))
    tried <- c(tried, list(data.frame(width = size[1], height = size[2], problems = found)))
    if (found == 0 || max(size) >= max_size - 0.05) {
      break
    }
    larger <- min(1.15, max_size / max(size))
    width <- size[1] * larger
    height <- size[2] * larger
  }
  tried <- dplyr::bind_rows(tried)
  tried <- tried[order(tried$problems, tried$width), ]
  tibble::new_tibble(tried, nrow = nrow(tried), class = "ggdiagram_size")
}

#' @noRd
#' @export
print.ggdiagram_size <- function(x, ...) {
  if (nrow(x) == 0 || !all(c("width", "height", "problems") %in% names(x))) {
    # columns were taken away
    print(tibble::as_tibble(unclass(x)), ...)
    return(invisible(x))
  }
  count <- \(n) if (n == 0) "no problems" else paste(n, if (n == 1) "problem" else "problems")
  cat(size_text(c(x$width[1], x$height[1])), " inches: ", count(x$problems[1]), " found\n", sep = "")
  others <- x[-1, ]
  others <- others[order(others$width), ]
  cat(sprintf(
    "* %s: %s\n",
    purrr::map2_chr(others$width, others$height, \(w, h) size_text(c(w, h))),
    purrr::map_chr(others$problems, count)
  ), sep = "")
  invisible(x)
}

#' The size of figure that a diagram fills, laid out in one of `size`
#' @param max_size the longest side. A taller figure is made narrower.
#' @returns a width (that of `size`, if the height is not too much) and height,
#'   or `NULL` if the plot's scales are not equal
#' @keywords internal
#' @noRd
filled_size <- function(plot, size, max_size = longest_side) {
  in_figure(size[1], size[2], {
    table_fills(ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot)), size, max_size)
  })
}

#' @param table a plot's table of grobs, while a device of its size is open
#' @rdname filled_size
#' @noRd
table_fills <- function(table, size, max_size = longest_side) {
  if (!any(as.logical(table$respect))) {
    return(NULL)
  }
  # the panels share what the margins, titles, and legends leave (their sizes
  # are "null" units, in proportion to the ranges of the scales)
  panels <- \(x) sum(as.numeric(x)[grid::unitType(x) == "null"])
  fixed <- c(
    grid::convertWidth(sum(table$widths), "in", valueOnly = TRUE),
    grid::convertHeight(sum(table$heights), "in", valueOnly = TRUE)
  )
  share <- c(panels(table$widths), panels(table$heights))
  if (any(share <= 0) || size[1] <= fixed[1]) {
    return(NULL)
  }
  out <- fixed + share * (size[1] - fixed[1]) / share[1]
  if (out[2] > max_size && max_size > fixed[2]) {
    out <- fixed + share * (max_size - fixed[2]) / share[2]
  }
  out
}

# Reading a plot ----

# The problems are found in the plot, not in the objects it was made from, so
# it does not matter how it was put together. Shapes are the outlines in the
# built data, arrows their points, and labels the boxes their own geom makes.

#' Read the shapes, arrows, and labels in each panel of a plot
#' @returns a list with one list for each panel. Coordinates (`xy`, `at`) are
#'   in mm from the lower left corner of the panel, and `center` is in the
#'   plot's units.
#' @keywords internal
#' @noRd
read_diagram <- function(plot, width, height) {
  in_figure(width, height, read_panels(plot, width, height))
}

#' Evaluate code while a device of a figure's size is open
#'
#' No file is kept, and the device that was open before is the current one
#' again afterward.
#' @keywords internal
#' @noRd
in_figure <- function(width, height, code) {
  before <- grDevices::dev.cur()
  file <- tempfile(fileext = ".png")
  if (rlang::is_installed("ragg")) {
    ragg::agg_png(file, width, height, units = "in", res = 72)
  } else {
    grDevices::png(file, width, height, units = "in", res = 72)
  }
  notes <- label_overflow$text
  on.exit({
    grDevices::dev.off()
    if (before > 1) {
      grDevices::dev.set(before)
    }
    unlink(file)
    label_overflow$text <- notes
    the$short_arrows <- NULL
  })
  force(code)
}

#' @rdname read_diagram
#' @noRd
read_panels <- function(plot, width, height) {
  built <- ggplot2::ggplot_build(plot)
  table <- ggplot2::ggplot_gtable(built)
  fills <- table_fills(table, c(width, height), max(longest_side, width, height))
  # the panels' places are needed, but not what is drawn in them
  table$grobs[] <- list(grid::nullGrob())
  grid::grid.draw(table)
  layout <- built@layout
  places <- layout$layout
  drawn <- table$layout
  panel_rows <- drawn[grepl("^panel", drawn$name), ]
  # panels are named by their place among the facets
  panel_rows <- panel_rows[order(panel_rows$t, panel_rows$l), ]
  places <- places[order(places$ROW, places$COL), ]
  panels <- purrr::map(sort(as.integer(places$PANEL)), \(i) {
    r <- panel_rows[match(i, as.integer(places$PANEL)), ]
    grid::seekViewport(
      paste0(r$name, ".", r$t, "-", r$r, "-", r$b, "-", r$l)
    )
    on.exit(grid::upViewport(0))
    read_panel(built, i, c(width, height) * 25.4)
  })
  structure(panels, fills = fills)
}

#' Read one panel, whose viewport is the current one
#' @keywords internal
#' @noRd
read_panel <- function(built, panel, figure) {
  layout <- built@layout
  size <- c(
    grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
    grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  )
  to_mm <- function(x, y) {
    d <- layout$coord$transform(
      data.frame(x = x, y = y),
      layout$panel_params[[panel]]
    )
    cbind(d$x * size[1], d$y * size[2])
  }
  # the edges past which nothing is seen
  corner <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"))
  corner <- c(
    grid::convertX(corner$x, "mm", valueOnly = TRUE),
    grid::convertY(corner$y, "mm", valueOnly = TRUE)
  )
  clipped <- !identical(layout$coord$clip, "off")
  edges <- if (clipped) rbind(c(0, 0), size) else rbind(-corner, figure - corner)

  shapes <- arrows <- labels <- heads <- list()
  short <- list()
  # the layers whose colors are not read, which may be behind text
  unread <- integer(0)
  for (k in seq_along(built@data)) {
    d <- built@data[[k]]
    layer <- built@plot@layers[[k]]
    if (nrow(d) == 0 || !all(c("x", "y") %in% names(d))) {
      if (nrow(d) > 0 && layer_may_fill(d, layer)) {
        unread <- c(unread, k)
      }
      next
    }
    d <- d[as.integer(d$PANEL) == panel, , drop = FALSE]
    d <- d[!is.na(d$x) & !is.na(d$y), , drop = FALSE]
    if (nrow(d) == 0) {
      next
    }
    # the width of a path, drawn under it (show_intervals()): the path itself
    # is in another layer
    if (isTRUE(layer$ggdiagram_band)) {
      unread <- c(unread, k)
      next
    }
    kind <- class(layer$geom)
    draw <- function(d) {
      grid::grid.draw(layer$draw_geom(d, layout)[[panel]])
    }
    if (any(grepl("^GeomArrow", kind))) {
      parts <- if (all(c("xend", "yend") %in% names(d))) {
        purrr::map(seq_len(nrow(d)), \(i) {
          to_mm(c(d$x[i], d$xend[i]), c(d$y[i], d$yend[i]))
        })
      } else {
        bend_panel_lines(purrr::map(unname(split(d, d$group)), \(g) to_mm(g$x, g$y)), layer)
      }
      arrows <- c(arrows, parts)
      # drawing notes the arrows that are too short for their arrowheads
      the$short_arrows <- list()
      drawn <- layer$draw_geom(d, layout)[[panel]]
      grid::grid.draw(drawn)
      heads <- c(heads, purrr::map(read_heads(drawn), \(xy) list(xy = xy, order = k)))
      short <- c(short, the$short_arrows)
      the$short_arrows <- NULL
    } else if (any(grepl("^Geom(Label|Text)path$", kind))) {
      groups <- unname(split(d, d$group))
      lines <- bend_panel_lines(purrr::map(groups, \(g) to_mm(g$x, g$y)), layer)
      for (i in seq_along(groups)) {
        seen <- label_middle_seen(label_arrow_grob(
          groups[[i]]$label_arrow[[1]], layout$panel_params[[panel]], layout$coord
        ))
        labels <- c(labels, read_curve_label(
          groups[[i]], lines[[i]], order = k, moved = seen$along - 0.5
        ))
      }
    } else if ("GeomRichText" %in% kind) {
      labels <- c(labels, read_labels(d, layer, draw, layout, panel, to_mm, order = k))
    } else if (any(c("GeomCircle", "GeomPolygon", "GeomShape") %in% kind)) {
      for (g in split(d, d$group)) {
        # more than one color: a `shade`, a `pattern`, or a fill from grid
        # (e.g., grid::radialGradient())
        from_grid <- is.list(g$fill)
        filling <- from_grid || isTRUE(layer$ggdiagram_many_colors)
        if (from_grid) {
          g$fill <- NA_character_
        }
        shapes[[length(shapes) + 1]] <- list(
          xy = to_mm(g$x, g$y),
          center = c(mean(range(g$x)), mean(range(g$y))),
          seen = is_seen(g$fill[1]) || is_seen(g$colour[1]) || filling,
          opaque = is_opaque(g$fill[1], g$alpha[1]),
          # with its opacity, and `NULL` if it has more than one color
          fill = if (!filling) color_drawn(g$fill[1], g$alpha[1]),
          part = isTRUE(layer$ggdiagram_node_part),
          on_path = isTRUE(layer$ggdiagram_on_path),
          order = k
        )
      }
    } else if (layer_may_fill(d, layer)) {
      unread <- c(unread, k)
    }
  }
  shapes <- purrr::keep(shapes, \(s) s$seen && nrow(s$xy) > 2 && outline_area(s$xy) > 0)
  page <- page_color(ggplot2::complete_theme(built@plot@theme))
  labels <- purrr::map(labels, \(l) {
    l$behind <- color_behind(l, shapes, unread, page)
    l
  })
  # the parts of a node are not shapes of their own
  shapes <- purrr::discard(shapes, "part")
  # back from mm to the plot's units, by the panel's corners
  origin <- to_mm(c(0, 1), c(0, 1))
  list(
    shapes = shapes,
    arrows = arrows,
    heads = heads,
    labels = labels,
    short = short,
    edges = edges,
    to_plot = \(at) unname((at - origin[1, ]) / (origin[2, ] - origin[1, ]))
  )
}

#' Might a layer that is not read fill an area with color?
#' @keywords internal
#' @noRd
layer_may_fill <- function(d, layer) {
  inherits(layer$geom, c("GeomRaster", "GeomRasterAnn", "GeomCustomAnn")) ||
    ("fill" %in% names(d) && is.list(d$fill)) ||
    ("fill" %in% names(d) && any(purrr::map_lgl(unique(as.character(d$fill)), is_seen)))
}

#' A color as it is drawn, with its opacity
#' @param alpha the `alpha` of the layer's data, which takes the place of the
#'   color's own unless it is `NA`
#' @returns a color, or `"transparent"` if there is none
#' @keywords internal
#' @noRd
color_drawn <- function(color, alpha) {
  if (!is_seen(color)) {
    return("transparent")
  }
  scales::alpha(as.character(color), if (is.null(alpha)) NA else alpha)
}

#' The color behind a label's text
#' @param l a label, from read_labels() or read_curve_label()
#' @param shapes the shapes of the panel, in the order they are drawn
#' @param unread the numbers of the layers whose colors are not known
#' @param page the color of the page
#' @returns an opaque color, or `NULL` if it is not known
#' @keywords internal
#' @noRd
color_behind <- function(l, shapes, unread, page) {
  box <- color_drawn(l$fill, l$alpha)
  if (is_opaque(box, NULL)) {
    return(color_over(box, page))
  }
  under <- purrr::keep(shapes, \(s) s$order < l$order && within_outline(l$at, s$xy))
  if (any(unread < l$order) || any(purrr::map_lgl(under, \(s) is.null(s$fill)))) {
    return(NULL)
  }
  color_over(paste(c(purrr::map_chr(under, "fill"), box), collapse = " "), page)
}

#' The lines of a panel (a list of points in mm) as their layer bends them
#' @keywords internal
#' @noRd
bend_panel_lines <- function(lines, layer) {
  bend <- layer$geom_params$page_bend
  if (is.null(bend) || length(bend) != length(lines)) {
    return(lines)
  }
  purrr::map2(lines, bend, \(xy, b) do.call(cbind, unname(bend_line(xy[, 1], xy[, 2], b))))
}

#' @keywords internal
#' @noRd
is_seen <- function(color) {
  !is.null(color) && !is.na(color) &&
    grDevices::col2rgb(color, alpha = TRUE)["alpha", 1] > 0
}

#' @keywords internal
#' @noRd
is_opaque <- function(color, alpha) {
  if (!is.null(alpha) && !is.na(alpha) && alpha < 1) {
    return(FALSE)
  }
  !is.null(color) && !is.na(color) &&
    grDevices::col2rgb(color, alpha = TRUE)["alpha", 1] == 255
}

#' A label's text as it is read, without markup
#' @keywords internal
#' @noRd
plain_label <- function(x) {
  x <- gsub("<[^>]+>", "", gsub("<br ?/?>", " ", x))
  x <- gsub("(?<!\\\\)[*]+", "", gsub("&#32;", " ", x, fixed = TRUE), perl = TRUE)
  # what label_as_typed() escaped
  x <- gsub("\\\\([[:punct:]])", "\\1", x)
  entities_as_marks(trimws(gsub("\\s+", " ", x)))
}

#' The outlines of the arrowheads and fins in a layer's drawing, in mm
#'
#' As ggarrow draws them: a matrix whose tip is at (1, 0), scaled by the length
#' of the head, at the end of the line less `resect`.
#' @param grob what a layer draws, in its viewport
#' @returns a list of two-column matrices
#' @keywords internal
#' @noRd
read_heads <- function(grob) {
  if (!inherits(grob, "arrow_path")) {
    parts <- if (inherits(grob, "gTree")) grob$children else if (inherits(grob, "gList")) grob
    return(purrr::list_flatten(purrr::map(unname(as.list(parts)), read_heads)))
  }
  mm <- \(u) if (grid::is.unit(u)) grid::convertWidth(u, "mm", valueOnly = TRUE) else as.numeric(u)
  grob <- fit_heads_to_legs(grob)
  short <- find_short_arrows(grob)$which
  n_points <- vctrs::field(grob$id_rle, "length")
  line <- cbind(
    grid::convertX(grob$x, "mm", valueOnly = TRUE),
    grid::convertY(grob$y, "mm", valueOnly = TRUE)
  )
  width <- rep_len(mm(grob$shaft_width), nrow(line))
  last <- cumsum(n_points)
  pick <- \(v, i) if (length(v) == 0) 0 else v[min(i, length(v))]
  one <- function(i, end) {
    shape <- grob[[paste0("arrow_", end)]]
    if (is.list(shape)) {
      shape <- shape[[min(i, length(shape))]]
    }
    size <- grob[[paste0("length_", end)]]
    if (!is.matrix(shape) || length(size) == 0 || i %in% short) {
      return(NULL)
    }
    xy <- line[seq(last[i] - n_points[i] + 1, last[i]), , drop = FALSE]
    if (end == "fins") {
      xy <- xy[rev(seq_len(nrow(xy))), , drop = FALSE]
    }
    # a number is a multiple of the line's width
    length_mm <- pick(mm(size), i) * if (grid::is.unit(size)) 1 else width[last[i]]
    scale <- length_mm * (attr(shape, "length") %||% 1)
    resect <- pick(mm(grob$resect[[end]]), i)
    # from the tip back to where the head begins
    away <- sqrt((xy[, 1] - xy[nrow(xy), 1])^2 + (xy[, 2] - xy[nrow(xy), 2])^2)
    from_end <- \(gap) {
      k <- max(which(away >= gap), 1)
      if (k == nrow(xy)) {
        return(xy[k, ])
      }
      s <- (away[k] - gap) / (away[k] - away[k + 1])
      xy[k, ] + min(max(s, 0), 1) * (xy[k + 1, ] - xy[k, ])
    }
    tip <- from_end(resect)
    along <- tip - from_end(resect + length_mm)
    if (scale <= 0 || sum(along^2) == 0) {
      return(NULL)
    }
    along <- along / sqrt(sum(along^2))
    cbind(
      tip[1] + scale * ((shape[, 1] - 1) * along[1] - shape[, 2] * along[2]),
      tip[2] + scale * ((shape[, 1] - 1) * along[2] + shape[, 2] * along[1])
    )
  }
  each <- seq_along(n_points)
  purrr::compact(c(purrr::map(each, one, "head"), purrr::map(each, one, "fins")))
}

#' The boxes of labels' text, without padding (`xy`), and with it (`box`)
#' @param draw a function that draws rows of the layer's data
#' @keywords internal
#' @noRd
read_labels <- function(d, layer, draw, layout, panel, to_mm, order) {
  params <- layer$geom_params
  # the padding and margin on one side (1 is the top, as in ggplot2)
  around <- function(side, convert, parts = c("label.padding", "label.margin")) {
    sum(purrr::map_dbl(params[parts], \(u) {
      if (is.null(u)) 0 else convert(u[side], "mm", valueOnly = TRUE)
    }))
  }
  wraps <- any(purrr::map_lgl(
    params[c("text_width", "box_width")],
    \(w) !is.null(w) && any(!is.na(w))
  ))
  purrr::map(which(!is.na(d$label) & nzchar(d$label)), \(i) {
    r <- d[i, , drop = FALSE]
    angle <- (r$angle %||% 0) * pi / 180
    r$angle <- 0
    # a label that follows a line is placed when it is drawn. Without its
    # line, its box can be measured.
    line <- r
    follows <- !is.na(r$xmin %||% NA)
    r[c("xmin", "ymin", "xmax", "ymax")] <- NULL
    # and so is one at the middle of what is seen of its arrow
    seen <- label_middle_seen(label_arrow_grob(
      r$label_arrow[[1]], layout$panel_params[[panel]], layout$coord
    ))
    r$label_arrow <- NULL
    g <- layer$draw_geom(r, layout)[[panel]]
    # text that fills its shape is compared with it when it is drawn
    label_overflow$text <- character(0)
    if (wraps) {
      grid::grid.draw(g)
    }
    overflow <- length(label_overflow$text) > 0
    label_overflow$text <- character(0)
    w <- grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE)
    h <- grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    at <- c(to_mm(r$x, r$y))
    hj <- just_number(r$hjust)
    vj <- just_number(r$vjust)
    ends <- if (follows) to_mm(c(line$xmin, line$xmax), c(line$ymin, line$ymax))
    if (follows && is.null(r$label_line_sweep)) {
      angle <- upright_angle(radian(atan2(diff(ends[, 2]), diff(ends[, 1]))))@radian
    } else if (follows) {
      # on an arc that is bent when it is drawn
      placed <- arc_label_place(
        ends,
        r$label_line_sweep,
        r$label_line_position
      )
      at <- placed$at
      if (isTRUE(r$label_line_just)) {
        hj <- placed$just[["h"]]
        vj <- placed$just[["v"]]
      }
    }
    at <- at + seen$shift
    # and one at the top or bottom of its shape
    if (isTRUE(!is.na(r$label_box_valign)) && !is.null(r$label_outline)) {
      vj <- 0.5
      unit <- abs(diff(to_mm(c(0, 1), c(0, 1)))[1, ])
      up <- label_valign_shift(
        params$outlines[[r$label_outline]], w / unit[1], h / unit[2], hj, r$label_box_valign
      )
      at <- at + up * unit * c(-sin(angle), cos(angle))
    }
    # the corners, inside the margin and perhaps the padding
    corners <- function(...) {
      x <- c(
        -hj * w + around(4, grid::convertWidth, ...),
        (1 - hj) * w - around(2, grid::convertWidth, ...)
      )[c(1, 2, 2, 1)]
      y <- c(
        -vj * h + around(3, grid::convertHeight, ...),
        (1 - vj) * h - around(1, grid::convertHeight, ...)
      )[c(1, 1, 2, 2)]
      cbind(
        at[1] + x * cos(angle) - y * sin(angle),
        at[2] + x * sin(angle) + y * cos(angle)
      )
    }
    list(
      text = plain_label(r$label),
      at = at,
      xy = corners(),
      # what the label hides, if anything
      box = if (is_opaque(r$fill, r$alpha)) corners("label.margin"),
      center = c(r$x, r$y),
      color = text_color(r),
      fill = r$fill,
      alpha = r$alpha,
      wraps = wraps,
      overflow = overflow,
      order = order
    )
  })
}

#' The color of a label's text, with its opacity
#' @param r a row of the layer's data
#' @keywords internal
#' @noRd
text_color <- function(r) {
  own <- as.character(r$text.colour %||% r$textcolour %||% NA)
  color_drawn(if (is.na(own)) r$colour else own, r$alpha)
}

#' Text along a curve, as a straight box at its place on the curve
#' @keywords internal
#' @noRd
read_curve_label <- function(g, line, order, moved = 0) {
  text <- plain_label(g$label[1])
  if (is.na(text) || !nzchar(text) || nrow(g) < 2) {
    return(list())
  }
  path <- walk_path(line)
  n <- nrow(path)
  i <- min(n - 1, max(2, round(1 + (just_number(g$hjust[1]) + moved) * (n - 1))))
  if (n < 3) {
    return(list())
  }
  along <- path[i + 1, ] - path[i - 1, ]
  along <- along / sqrt(sum(along^2))
  grob <- grid::textGrob(
    text,
    gp = grid::gpar(
      fontsize = g$size[1] * ggplot2::.pt,
      fontfamily = g$family[1] %||% ""
    )
  )
  a <- grid::convertWidth(grid::grobWidth(grob), "mm", valueOnly = TRUE) / 2
  b <- grid::convertHeight(grid::grobHeight(grob), "mm", valueOnly = TRUE) / 2
  at <- path[i, ]
  xy <- outer(c(-a, a, a, -a), along) +
    outer(c(-b, -b, b, b), c(-along[2], along[1]))
  list(list(
    text = text,
    at = at,
    xy = sweep(xy, 2, at, "+"),
    center = NULL,
    color = text_color(g[1, , drop = FALSE]),
    fill = g$fill[1],
    alpha = g$alpha[1],
    wraps = FALSE,
    overflow = FALSE,
    order = order
  ))
}

#' The part of a text's box that has ink: not the room for ascenders and
#' descenders, which most text leaves empty
#' @param xy the box, from its lower left corner to its upper left
#' @keywords internal
#' @noRd
text_ink <- function(xy) {
  up <- 0.2 * (xy[c(4, 3), ] - xy[c(1, 2), ])
  rbind(xy[1:2, ] + up, xy[3:4, ] - up[2:1, ])
}

# Geometry of outlines and paths (two-column matrices, in mm) ----

#' @keywords internal
#' @noRd
outline_area <- function(xy) {
  nxt <- xy[c(seq_len(nrow(xy))[-1], 1), , drop = FALSE]
  abs(sum(xy[, 1] * nxt[, 2] - nxt[, 1] * xy[, 2])) / 2
}

#' The area two outlines share
#' @keywords internal
#' @noRd
shared_area <- function(a, b) {
  if (!ranges_meet(a, b)) {
    return(0)
  }
  both <- polyclip::polyclip(
    list(x = a[, 1], y = a[, 2]),
    list(x = b[, 1], y = b[, 2]),
    "intersection",
    fillA = "nonzero",
    fillB = "nonzero"
  )
  sum(purrr::map_dbl(both, \(p) outline_area(cbind(p$x, p$y))))
}

#' @keywords internal
#' @noRd
ranges_meet <- function(a, b) {
  # called for every pair, so written out for speed
  min(a[, 1]) <= max(b[, 1]) && min(b[, 1]) <= max(a[, 1]) &&
    min(a[, 2]) <= max(b[, 2]) && min(b[, 2]) <= max(a[, 2])
}

#' Is each point inside an outline?
#' @keywords internal
#' @noRd
within_outline <- function(points, xy) {
  points <- matrix(points, ncol = 2)
  polyclip::pointinpolygon(
    list(x = points[, 1], y = points[, 2]),
    list(x = xy[, 1], y = xy[, 2])
  ) == 1
}

#' Points evenly spaced along a path
#' @keywords internal
#' @noRd
walk_path <- function(xy, step = 0.25) {
  len <- c(0, cumsum(sqrt(rowSums(diff(xy)^2))))
  at <- seq(0, max(len), length.out = max(2, ceiling(max(len) / step) + 1))
  if (max(len) == 0) {
    return(xy[c(1, 1), ])
  }
  keep <- !duplicated(len)
  cbind(
    stats::approx(len[keep], xy[keep, 1], at)$y,
    stats::approx(len[keep], xy[keep, 2], at)$y
  )
}

#' The distance from a point to an outline or a path
#' @keywords internal
#' @noRd
gap_to <- function(xy, point, closed = TRUE) {
  if (closed) {
    xy <- rbind(xy, xy[1, ])
  }
  p <- xy[-nrow(xy), , drop = FALSE]
  v <- xy[-1, , drop = FALSE] - p
  t <- ((point[1] - p[, 1]) * v[, 1] + (point[2] - p[, 2]) * v[, 2]) /
    pmax(rowSums(v^2), 1e-12)
  t <- pmin(1, pmax(0, t))
  min(sqrt(
    (p[, 1] + t * v[, 1] - point[1])^2 + (p[, 2] + t * v[, 2] - point[2])^2
  ))
}

# text this close to an arrow it does not label, as a share of its height, is
# reported. (The labels of clean path diagrams are at least 0.35 away.)
text_near_share <- 0.25

#' The height of a box of text, which may be turned
#' @keywords internal
#' @noRd
text_height <- function(xy) {
  min(sqrt(sum((xy[2, ] - xy[1, ])^2)), sqrt(sum((xy[3, ] - xy[2, ])^2)))
}

#' Whether an arrow passes within `gap` of an outline, not counting its ends,
#' which may point at it
#' @keywords internal
#' @noRd
nearly_touches <- function(path, xy, gap) {
  around <- rbind(apply(xy, 2, min) - gap, apply(xy, 2, max) + gap)
  if (!ranges_meet(path, around)) {
    return(FALSE)
  }
  w <- walk_path(path)
  from <- \(p) sqrt((w[, 1] - p[1])^2 + (w[, 2] - p[2])^2)
  w <- w[pmin(from(w[1, ]), from(w[nrow(w), ])) > 2 * gap, , drop = FALSE]
  w <- w[
    w[, 1] > around[1, 1] & w[, 1] < around[2, 1] &
      w[, 2] > around[1, 2] & w[, 2] < around[2, 2],
    ,
    drop = FALSE
  ]
  nrow(w) > 0 &&
    any(apply(w, 1, \(p) gap_to(xy, p)) < gap | within_outline(w, xy))
}

#' The length of a path inside an outline
#' @keywords internal
#' @noRd
length_within <- function(path, xy) {
  if (!ranges_meet(path, xy)) {
    return(0)
  }
  w <- walk_path(path)
  sum(within_outline(w, xy)) * sqrt(sum((w[2, ] - w[1, ])^2))
}

# Finding problems ----

#' The problems in one panel
#' @param p what read_panel() returns
#' @keywords internal
#' @noRd
diagram_problems <- function(p) {
  shapes <- p$shapes
  arrows <- p$arrows
  labels <- p$labels
  found <- list()
  add <- function(problem, what, with, at, message) {
    substr(message, 1, 1) <- toupper(substr(message, 1, 1))
    found[[length(found) + 1]] <<- tibble::tibble(
      problem = problem,
      what = what,
      with = with,
      x = signif(at[1], 4),
      y = signif(at[2], 4),
      message = message
    )
  }
  pairs <- function(n) {
    if (n < 2) list() else utils::combn(n, 2, simplify = FALSE)
  }
  areas <- purrr::map_dbl(shapes, \(s) outline_area(s$xy))
  # the smallest shape around each label, which the label names
  home <- purrr::map_int(labels, \(l) {
    k <- which(purrr::map_lgl(shapes, \(s) within_outline(l$at, s$xy)))
    if (length(k) == 0) {
      return(NA_integer_)
    }
    # of shapes in the same place, the one drawn last before the label
    k <- k[areas[k] < 1.02 * min(areas[k])]
    under <- k[purrr::map_dbl(shapes[k], "order") < l$order]
    if (length(under) > 0) max(under) else k[1]
  })
  names <- diagram_names(shapes, arrows, labels, home, areas, p$to_plot, p$edges)

  for (ij in pairs(length(shapes))) {
    i <- ij[1]
    j <- ij[2]
    share <- shared_area(shapes[[i]]$xy, shapes[[j]]$xy) / min(areas[ij])
    if (share <= 0.03) {
      next
    }
    pair <- paste(names$shapes[i], "and", names$shapes[j])
    if (share < 0.98) {
      add(
        "overlap", names$shapes[i], names$shapes[j], shapes[[i]]$center,
        paste0(pair, " overlap (", round(100 * share), "% of the smaller).")
      )
    } else if (min(areas[ij]) / max(areas[ij]) > 0.98 && shapes[[i]]$order != shapes[[j]]$order) {
      add(
        "overlap", names$shapes[i], names$shapes[j], shapes[[i]]$center,
        paste0(pair, " are in the same place.")
      )
    } else if (areas[i] < areas[j] && shapes[[j]]$opaque) {
      add(
        "hidden", names$shapes[i], names$shapes[j], shapes[[i]]$center,
        paste0(names$shapes[i], " is hidden by ", names$shapes[j], ", which is drawn after it.")
      )
    }
  }

  for (i in seq_along(labels)) {
    l <- labels[[i]]
    name <- names$labels[i]
    where <- p$to_plot(l$at)
    if (!is_seen(l$color)) {
      add(
        "hidden", name, "", where,
        paste0(name, " cannot be seen, because it has no color.")
      )
    } else if (!is.null(l$behind)) {
      contrast <- contrast_ratio(l$color, l$behind)
      if (contrast < 1.005) {
        add(
          "hidden", name, "", where,
          paste0(name, " cannot be seen, because it has the color of what is behind it.")
        )
      } else if (contrast < checked_contrast) {
        add(
          "low_contrast", name, "", where,
          paste0(
            name, " is hard to read on what is behind it (contrast ",
            sprintf("%.1f", contrast), " to 1; ", readable_contrast, " or more is better)."
          )
        )
      }
    }
    for (j in seq_along(shapes)) {
      s <- shapes[[j]]
      share <- shared_area(l$xy, s$xy) / max(outline_area(l$xy), 1e-9)
      if (share > 0.9 && s$opaque && s$order > l$order) {
        add(
          "hidden", name, names$shapes[j], where,
          paste0(name, " is hidden by ", names$shapes[j], ", which is drawn after it.")
        )
      } else if (
        share > 0.1 && !identical(j, home[i]) &&
          !within_outline(l$at, s$xy) && gap_to(s$xy, l$at) >= 1
      ) {
        add(
          "text_on_shape", name, names$shapes[j], where,
          paste0(name, " is partly on ", names$shapes[j], ".")
        )
      }
    }
    # text whose center is on the shape's edge is the label of a point there
    if (!is.na(home[i]) && gap_to(shapes[[home[i]]]$xy, l$at) > 1) {
      s <- shapes[[home[i]]]$xy
      sticks_out <- if (l$wraps) {
        l$overflow
      } else {
        any(!within_outline(l$xy, s) & apply(l$xy, 1, \(q) gap_to(s, q)) > 0.5)
      }
      if (sticks_out) {
        size <- \(xy) paste(round(apply(xy, 2, \(v) diff(range(v)))), collapse = " x ")
        add(
          "text_fit", name, names$shapes[home[i]], where,
          paste0(
            name, " does not fit in its shape",
            if (!l$wraps) paste0(" (text ", size(l$xy), " mm, shape ", size(s), " mm)"),
            "."
          )
        )
      }
    }
    # the arrow under the text's center is the one it labels, and an arrow
    # that ends at the text is connected to it
    near <- purrr::map_dbl(arrows, \(a) gap_to(a, l$at, closed = FALSE))
    own <- if (length(near) > 0 && min(near) < 1) which.min(near) else 0L
    on <- integer(0)
    for (k in setdiff(seq_along(arrows), own)) {
      a <- arrows[[k]]
      if (
        !any(within_outline(a[c(1, nrow(a)), ], l$xy)) &&
          length_within(a, l$xy) > 0.5
      ) {
        on <- c(on, k)
        add(
          "text_on_arrow", name, names$arrows[k], where,
          paste0(name, " is on the ", names$arrows[k], ".")
        )
      }
    }
    ink <- text_ink(l$xy)
    # beside its own arrow, text that nearly touches another can be taken for
    # that one's. (The nearest is its own, whether it is on it or beside it.)
    for (k in setdiff(seq_along(arrows), c(on, if (length(near) > 0) which.min(near)))) {
      if (nearly_touches(arrows[[k]], ink, text_near_share * text_height(l$xy))) {
        on <- c(on, k)
        add(
          "text_on_arrow", name, names$arrows[k], where,
          paste0(name, " nearly touches the ", names$arrows[k], ".")
        )
      }
    }
    for (h in p$heads) {
      covers <- !is.null(l$box) && l$order > h$order &&
        shared_area(l$box, h$xy) > 0.1 * outline_area(h$xy)
      covered <- h$order > l$order &&
        shared_area(ink, h$xy) > 0.05 * min(outline_area(ink), outline_area(h$xy))
      if (!covers && !covered) {
        next
      }
      # the arrow that ends nearest the head
      tip <- colMeans(h$xy)
      k <- which.min(purrr::map_dbl(arrows, \(a) {
        min(sqrt(colSums((t(a[c(1, nrow(a)), , drop = FALSE]) - tip)^2)))
      }))
      if (k %in% on) {
        next
      }
      on <- c(on, k)
      add(
        "text_on_arrow", name, names$arrows[k], where,
        if (covers) {
          paste0(name, " covers an arrowhead of the ", names$arrows[k], ".")
        } else {
          paste0("An arrowhead of the ", names$arrows[k], " covers ", sub("^Text", "text", name), ".")
        }
      )
    }
  }
  for (ij in pairs(length(labels))) {
    a <- labels[[ij[1]]]
    b <- labels[[ij[2]]]
    smaller <- max(min(outline_area(a$xy), outline_area(b$xy)), 1e-9)
    if (shared_area(a$xy, b$xy) / smaller > 0.03) {
      add(
        "text_on_text", names$labels[ij[1]], names$labels[ij[2]], p$to_plot(a$at),
        paste0(names$labels[ij[1]], " and ", names$labels[ij[2]], " overlap.")
      )
      next
    }
    # the box of the one drawn later, on the text of the other
    late <- if (b$order >= a$order) 2 else 1
    under <- labels[[ij[3 - late]]]
    ink <- text_ink(under$xy)
    box <- labels[[ij[late]]]$box
    if (!is.null(box) && shared_area(box, ink) > 0.03 * outline_area(ink)) {
      add(
        "text_on_text", names$labels[ij[late]], names$labels[ij[3 - late]], p$to_plot(under$at),
        paste0(
          "The filled box of ", sub("^Text", "text", names$labels[ij[late]]),
          " covers part of ", sub("^Text", "text", names$labels[ij[3 - late]]), "."
        )
      )
    }
  }

  for (k in seq_along(arrows)) {
    a <- arrows[[k]]
    for (j in seq_along(shapes)) {
      s <- shapes[[j]]$xy
      ends_here <- any(apply(a[c(1, nrow(a)), ], 1, \(q) {
        within_outline(q, s) || gap_to(s, q) < 1
      }))
      # a coefficient of a multilevel model sits on its path
      on_path <- isTRUE(shapes[[j]]$on_path) &&
        gap_to(a, colMeans(apply(s, 2, range)), closed = FALSE) < 0.5
      if (!ends_here && !on_path && length_within(a, s) > 1) {
        add(
          "arrow_through_shape", names$arrows[k], names$shapes[j], shapes[[j]]$center,
          paste0(names$arrows[k], " runs through ", names$shapes[j], ".")
        )
      }
    }
  }
  for (at in p$short) {
    k <- which.min(purrr::map_dbl(arrows, \(a) gap_to(a, at, closed = FALSE)))
    add(
      "short_arrow", names$arrows[k], "", p$to_plot(at),
      paste0(names$arrows[k], " is too short for its arrowhead and is not drawn.")
    )
  }

  things <- c(shapes, labels)
  for (i in seq_along(things)) {
    xy <- things[[i]]$xy
    past <- max(p$edges[1, ] - apply(xy, 2, min), apply(xy, 2, max) - p$edges[2, ])
    if (past > 1) {
      name <- c(names$shapes, names$labels)[i]
      add(
        "off_figure", name, "", things[[i]]$center %||% p$to_plot(things[[i]]$at),
        paste0(name, " runs ", round(past), " mm past the edge.")
      )
    }
  }
  dplyr::bind_rows(no_diagram_problems(), found)
}

#' Names for the parts of a plot: a shape by its text, and an arrow by what
#' is at its ends
#' @keywords internal
#' @noRd
diagram_names <- function(shapes, arrows, labels, home, areas, to_plot, edges) {
  # to about a hundredth of the plot's width
  span <- max(abs(to_plot(edges[2, ]) - to_plot(edges[1, ])))
  digits <- max(0, 2 - floor(log10(span)))
  at <- \(xy) paste0("(", paste(round(xy, digits) + 0, collapse = ", "), ")")
  quoted <- purrr::map_chr(labels, \(l) {
    text <- l$text
    if (nchar(text) > 30) {
      text <- paste0(substr(text, 1, 27), "...")
    }
    paste0("\"", text, "\"")
  })
  shape <- purrr::map_chr(seq_along(shapes), \(k) {
    i <- which(home == k)
    if (length(i) > 0) quoted[i[1]] else paste("at", at(shapes[[k]]$center))
  })
  # arrows stop short of what they connect when they have a `resect`
  end_name <- function(point) {
    d <- purrr::map_dbl(shapes, \(s) {
      if (within_outline(point, s$xy)) 0 else gap_to(s$xy, point)
    })
    k <- which(d < 5)
    k <- k[d[k] == min(c(Inf, d[k]))]
    if (length(k) > 0) {
      k <- k[which.min(areas[k])]
      return(if (startsWith(shape[k], "at")) paste("the shape", shape[k]) else shape[k])
    }
    i <- which(purrr::map_lgl(labels, \(l) {
      within_outline(point, l$xy) || gap_to(l$xy, point) < 3
    }))
    if (length(i) > 0) quoted[i[1]] else ""
  }
  arrow <- purrr::map_chr(arrows, \(a) {
    ends <- c(end_name(a[1, ]), end_name(a[nrow(a), ]))
    if (all(nzchar(ends)) && ends[1] != ends[2]) {
      paste("arrow from", ends[1], "to", ends[2])
    } else {
      w <- walk_path(a)
      paste("line at", at(to_plot(w[ceiling(nrow(w) / 2), ])))
    }
  })
  list(
    shapes = paste("shape", shape, recycle0 = TRUE),
    arrows = arrow,
    labels = paste("text", quoted, recycle0 = TRUE)
  )
}
