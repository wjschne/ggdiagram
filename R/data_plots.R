# Objects on ordinary plots of data ----
#
# ggdiagram() draws on axes of its own. These functions help where objects are
# added to a plot of data, whose axes may differ in scale or have categories.

#' Make room for labels in a plot
#'
#' Labels near the edge of an ordinary plot are cut off at the edge of its
#' panel, because a plot's axes come from its points, not from the size of its
#' text. Adding `label_room()` widens the axes just enough for the boxes of the
#' [`ob_label`]s in the plot. If all of them fit, nothing changes. Plots made
#' with [ggdiagram()] make room for labels without it.
#'
#' Add it last: it measures the panel of the plot it is added to, so what is
#' added later (e.g., a theme with larger text) is not counted. The room is
#' worked out for the size at which the plot is drawn, as a figure of its own
#' (not as a part of a larger figure, as with the patchwork package). Text set
#' along a curve is not counted. An axis with limits set
#' in the plot's coordinate system (e.g., `coord_cartesian(ylim = c(0, 40))`)
#' keeps them.
#'
#' @param pad space (mm) between a label's box and the edge of the panel
#' @returns an object to add to a plot
#' @export
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() +
#'   ob_label("The heaviest car in the data", ob_point(5.424, 12)) +
#'   label_room()
label_room <- function(pad = 1) {
  if (!is.numeric(pad) || length(pad) != 1 || is.na(pad)) {
    cli::cli_abort("{.arg pad} must be one number, not {.obj_type_friendly {pad}}.")
  }
  structure(list(pad = pad), class = "ggdiagram_label_room")
}

#' @noRd
#' @exportS3Method ggplot2::ggplot_add
ggplot_add.ggdiagram_label_room <- function(object, plot, ...) {
  old <- plot@coordinates
  if (inherits(old, "CoordDiagram")) {
    return(plot)
  }
  if (!inherits(old, "CoordCartesian") || inherits(old, "CoordTransform")) {
    cli::cli_abort(
      "{.fn label_room} needs a plot with ordinary axes, not {.cls {class(old)[1]}}."
    )
  }
  # the plot as it is now, which is measured when it is drawn
  measured <- plot
  plot@coordinates <- ggplot2::ggproto(
    "CoordRoom",
    old,
    setup_params = function(self, data) {
      params <- ggplot2::ggproto_parent(old, self)$setup_params(data)
      params$label_boxes <- label_boxes_mm(data)
      if (!is.null(params$label_boxes)) {
        params$panel_mm <- panel_size_mm(measured)
      }
      params
    },
    setup_panel_params = function(self, scale_x, scale_y, params = list()) {
      view <- NULL
      if (!is.null(params$label_boxes)) {
        view <- label_room_view(self, scale_x, scale_y, params, object$pad)
      }
      if (is.null(view)) {
        return(ggplot2::ggproto_parent(old, self)$setup_panel_params(scale_x, scale_y, params))
      }
      # the room replaces the usual space around the data
      params$expand <- rep(FALSE, 4)
      wide <- ggplot2::ggproto(NULL, self, limits = view, expand = FALSE)
      ggplot2::ggproto_parent(old, wide)$setup_panel_params(scale_x, scale_y, params)
    }
  )
  plot
}

#' The size (mm) of a plot's panel on the current device
#' @param plot a plot, or one that has been built
#' @keywords internal
#' @noRd
panel_size_mm <- function(plot) {
  g <- if (ggplot2::is_ggplot(plot)) ggplot2::ggplotGrob(plot) else ggplot2::ggplot_gtable(plot)
  at <- g$layout[grepl("^panel", g$layout$name), , drop = FALSE]
  size <- function(units, i, whole, convert) {
    flexible <- grid::unitType(units) == "null"
    fixed <- sum(convert(units[!flexible], "mm", valueOnly = TRUE))
    share <- as.numeric(units)
    (whole - fixed) * share[i] / sum(share[flexible])
  }
  whole <- grDevices::dev.size("in") * 25.4
  c(
    size(g$widths, at$l[1], whole[1], grid::convertWidth),
    size(g$heights, at$t[1], whole[2], grid::convertHeight)
  )
}

#' The range an axis shows, with the space around its data
#' @keywords internal
#' @noRd
axis_view <- function(scale, limits, expand = TRUE) {
  # limits are in the units of the data, before its scale changes them
  if (!is.null(limits) && !scale$is_discrete()) {
    limits <- sort(on_scale(scale, limits))
  }
  range <- limits %||% scale$dimension()
  if (!all(expand)) {
    return(range)
  }
  # ggplot2's defaults
  e <- scale$expand
  if (!is.numeric(e)) {
    e <- if (scale$is_discrete()) c(0, 0.6) else c(0.05, 0)
  }
  e <- rep_len(e, 4)
  width <- if (diff(range) == 0) 1 else diff(range)
  if (scale$is_discrete() && is.null(limits)) {
    # positions of the categories, and any numbers beyond them
    n <- length(scale$get_limits())
    range <- range(c(1, n, scale$range_c$range))
    width <- diff(range)
  }
  c(range[1] - width * e[1] - e[2], range[2] + width * e[3] + e[4])
}

#' The ranges of the axes that leave room for labels
#' @returns `NULL` if every label fits
#' @keywords internal
#' @noRd
label_room_view <- function(coord, scale_x, scale_y, params, pad) {
  flipped <- inherits(coord, "CoordFlip")
  reverse <- coord$reverse %||% "none"
  expand <- coord$expand %||% TRUE
  view <- list(
    x = axis_view(scale_x, coord$limits$x, expand),
    y = axis_view(scale_y, coord$limits$y, expand)
  )
  start <- view
  # the sides of a label's box toward the low and high ends of each axis
  sides <- list(x = c("left", "right"), y = c("down", "up"))
  mm <- params$panel_mm
  if (flipped) {
    sides <- list(x = c("down", "up"), y = c("left", "right"))
    mm <- rev(mm)
  }
  names(mm) <- c("x", "y")
  for (a in c("x", "y")) {
    if (reverse %in% c(a, "xy")) sides[[a]] <- rev(sides[[a]])
  }
  if (any(!is.finite(c(unlist(view), mm))) || any(mm <= 0)) {
    return(NULL)
  }
  ratio <- coord$ratio
  # mm for each unit of each axis
  scales <- function() {
    s <- mm / c(diff(view$x), diff(view$y))
    if (!is.null(ratio)) {
      s <- min(s[1], s[2] / ratio) * c(1, ratio)
    }
    stats::setNames(s, c("x", "y"))
  }
  boxes <- boxes_on_scales(params$label_boxes, scale_x, scale_y)
  wraps <- !is.data.frame(boxes)
  free <- c(x = is.null(coord$limits$x), y = is.null(coord$limits$y))
  for (k in 1:30) {
    s <- scales()
    if (wraps) {
      across <- if (flipped) s[["y"]] else s[["x"]]
      boxes$measure(across)
      b <- boxes$at(across)
    } else {
      b <- boxes
    }
    new <- view
    for (a in names(which(free))) {
      # text wider than the panel cannot fit; it gets three quarters of it
      reach <- \(side) pmin(b[[side]] + pad, 0.75 * mm[[a]]) / s[[a]]
      new[[a]] <- c(
        min(start[[a]][1], b[[a]] - reach(sides[[a]][1])),
        max(start[[a]][2], b[[a]] + reach(sides[[a]][2]))
      )
    }
    moved <- max(abs(new$x - view$x) / diff(new$x), abs(new$y - view$y) / diff(new$y))
    view <- new
    if (moved < 1e-5) {
      break
    }
  }
  # room for a label about as wide as the panel would leave none for the data
  crowded <- purrr::map2_lgl(view, start, \(v, s) diff(v) > 3 * diff(s))
  if (any(crowded)) {
    view[crowded] <- start[crowded]
    cli::cli_warn(c(
      "A label is too large for the plot, so {.fn label_room} left an axis as it was.",
      i = "Make the figure larger, or wrap the label with {.arg text_width}."
    ))
  }
  if (isTRUE(all.equal(view, start))) {
    return(NULL)
  }
  purrr::map2(view, list(scale_x, scale_y), \(v, s) {
    if (s$is_discrete()) v else s$get_transformation()$inverse(v)
  })
}

#' Where a category is on a plot's axis
#'
#' Points are numbers in ggdiagram, and the categories of an axis are at 1, 2,
#' 3, and so on. (Bars or boxes set side by side in a category are to the left
#' and right of its number.) `category_at()` finds the number of a category in a plot, in
#' the order in which the plot shows them.
#'
#' @param plot a ggplot2 plot with categories on an axis
#' @param category the names of one or more categories
#' @param axis `"x"` or `"y"`. By default, the axis that has categories (`"x"`
#'   if both do).
#' @returns a number for each category
#' @export
#' @examples
#' p <- ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(class, hwy)) +
#'   ggplot2::geom_boxplot()
#' suv <- ob_point(category_at(p, "suv"), 28)
#' low <- ob_label("Low mileage", ob_point(5, 42))
#' p + low + connect(low, suv)
category_at <- function(plot, category, axis = NULL) {
  if (!ggplot2::is_ggplot(plot)) {
    cli::cli_abort("{.arg plot} must be a ggplot2 plot, not {.obj_type_friendly {plot}}.")
  }
  scales <- ggplot2::layer_scales(plot)
  has <- purrr::map_lgl(scales[c("x", "y")], \(s) !is.null(s) && s$is_discrete())
  if (is.null(axis)) {
    axis <- names(which(has))[1]
    if (is.na(axis)) {
      cli::cli_abort("The plot has no axis with categories.")
    }
  } else {
    axis <- rlang::arg_match0(axis, c("x", "y"))
    if (!has[[axis]]) {
      cli::cli_abort("The plot's {axis} axis has no categories.")
    }
  }
  known <- scales[[axis]]$get_limits()
  at <- match(as.character(category), known)
  if (anyNA(at)) {
    cli::cli_abort(c(
      "{.val {as.character(category)[is.na(at)]}} {?is/are} not on the plot's {axis} axis.",
      i = "It has {.val {known}}."
    ))
  }
  at
}
