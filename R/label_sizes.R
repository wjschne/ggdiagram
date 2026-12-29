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
  up <- d[["valign"]] %||% rep(0.5, nrow(d))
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
      v <- if (is.na(up[[i]])) 0.5 else just_number(up[[i]])
      p[1] <- p[1] + (1 - v) * grid::unit(1, "grobheight", gap)
      p[3] <- p[3] + v * grid::unit(1, "grobheight", gap)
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
