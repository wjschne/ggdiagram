# Prototype: labels whose boxes share a size (for GitHub issue #4)
#
# A label's box fits its text, so boxes in a column have ragged widths. Here
# each label is padded out to the widest (or tallest) of its group. The
# padding is a grid unit that is worked out while the plot is drawn, on the
# device and at the font size it is drawn with. The package already uses a
# label's padding to draw it, to make room for it, and to cut connectors back
# to its box, so all three should follow without other changes.
#
# Findings (2026-12-22):
# - Works on ragg, svglite, pdf, and png: boxes in a group have equal widths
#   and heights to 0.01 mm, also when the font size is set after the labels
#   are made. Turned labels, labels with sizes of their own, and straight,
#   elbow, arc, and curved connectors work.
# - The group's sizes must be kept between measurements. Without that, 40
#   labels took 46 s to draw; with it, 1.8 s, against 0.7 s for labels as now.
# - The group is fixed when share_size() is called. Moving labels or taking
#   some out is fine, but changing the text or size later leaves the boxes
#   unequal. In the package, work the padding out from the labels when they
#   are drawn.
# - Labels with a `text_width` go wrong, because their text is measured
#   unwrapped. They have a width already, so only heights could be shared.
#
# Run from the package root: source("dev/prototype-shared-label-size.R")
# (set the environment variable PROTO_OUT to keep the pictures)

devtools::load_all(quiet = TRUE)
library(grid)

# Measuring ----

# A grob that is never drawn. Its width (or height) is the room that label
# `i` lacks beside the largest of `labels`.
size_gap <- function(labels, i) {
  grob(labels = labels, i = i, key = rlang::hash(labels), cl = "size_gap")
}

text_size_mm <- function(d, dim) {
  # a label without a style of its own takes the default when the plot is
  # drawn (e.g., the one set by ggdiagram(font_size = ))
  defaults <- ggtext::GeomRichText$default_aes
  setting <- function(own, name, last) {
    v <- defaults[[name]]
    if (!is.na(own)) own else if (is.numeric(v) || is.character(v)) v else last
  }
  vapply(seq_len(nrow(d)), \(i) {
    g <- gridtext::richtext_grob(
      d$label[i],
      padding = d$pad[[i]],
      gp = gpar(
        # a label's size is in points, and the default's in mm
        fontsize = if (is.na(d$size[i])) {
          ggplot2::.pt * setting(NA, "size", 11 / ggplot2::.pt)
        } else {
          d$size[i]
        },
        fontfamily = setting(d$family[i], "family", ""),
        fontface = setting(d$fontface[i], "fontface", 1),
        lineheight = setting(d$lineheight[i], "lineheight", 1.2)
      )
    )
    if (dim == "width") {
      convertWidth(grobWidth(g), "mm", valueOnly = TRUE)
    } else {
      convertHeight(grobHeight(g), "mm", valueOnly = TRUE)
    }
  }, numeric(1))
}

# Every label of a group needs the sizes of all of them, many times in one
# drawing, so they are kept, by all that they depend on
sizes_kept <- new.env(parent = emptyenv())
group_sizes <- function(x, dim) {
  key <- paste(
    x$key, dim, dev.cur(), names(dev.cur()),
    rlang::hash(lapply(c("size", "family", "fontface", "lineheight"), \(n) {
      ggtext::GeomRichText$default_aes[[n]]
    }))
  )
  sizes_kept[[key]] <- sizes_kept[[key]] %||% text_size_mm(x$labels, dim)
}

registerS3method("widthDetails", "size_gap", \(x) {
  s <- group_sizes(x, "width")
  unit(max(s) - s[x$i], "mm")
}, envir = asNamespace("grid"))
registerS3method("heightDetails", "size_gap", \(x) {
  s <- group_sizes(x, "height")
  unit(max(s) - s[x$i], "mm")
}, envir = asNamespace("grid"))

# Sharing ----

# `labels`: an ob_label with several labels, or a list of ob_labels
share_size <- function(labels, width = TRUE, height = FALSE) {
  as_list <- is.list(labels) && !S7::S7_inherits(labels, ob_label)
  parts <- if (as_list) labels else unbind(labels)
  or_na <- \(v) if (length(v) == 0) NA else v[[1]]
  d <- tibble::tibble(
    label = purrr::map_chr(parts, \(l) as.character(l@label)),
    size = as.numeric(purrr::map(parts, \(l) or_na(l@size))),
    family = purrr::map_chr(parts, \(l) as.character(or_na(l@family))),
    fontface = purrr::map(parts, \(l) or_na(l@fontface)) |> unlist(),
    lineheight = as.numeric(purrr::map(parts, \(l) or_na(l@lineheight))),
    halign = purrr::map_dbl(parts, \(l) just_number(if (length(l@halign) > 0) l@halign else l@hjust)),
    pad = purrr::map(parts, \(l) {
      p <- l@label.padding
      # a list of margins, each a list around a unit
      while (length(p) > 0 && !is.unit(p)) p <- p[[1]]
      if (length(p) == 0) unit(rep(0.25, 4), "lines") else unit(as.numeric(p), unitType(p))
    })
  )
  out <- purrr::imap(parts, \(l, i) {
    p <- d$pad[[i]]
    g <- size_gap(d, i)
    h <- d$halign[i]
    # the extra room goes where the text's alignment leaves it
    if (width) {
      p[4] <- p[4] + h * unit(1, "grobwidth", g)
      p[2] <- p[2] + (1 - h) * unit(1, "grobwidth", g)
    }
    if (height) {
      p[1] <- p[1] + 0.5 * unit(1, "grobheight", g)
      p[3] <- p[3] + 0.5 * unit(1, "grobheight", g)
    }
    l@label.padding <- list(class_margin(p))
    l
  })
  if (as_list) out else bind(out)
}

# Pictures ----

out <- Sys.getenv("PROTO_OUT", tempdir())
box <- redefault(ob_label, fill = "lightblue", label.color = "gray30")
steps <- c("Start", "A much longer step", "Done")
column <- box(steps, center = ob_point(0, c(2, 1, 0)))
joined <- \(l) list(l, connect(l[1:2], l[2:3]))
cases <- list(
  "as now" = ggdiagram() + joined(column),
  "same width" = ggdiagram() + joined(share_size(column)),
  "left aligned" = ggdiagram() +
    joined(share_size(box(steps, center = ob_point(0, c(2, 1, 0)), halign = "left"))),
  "same width and height" = {
    l <- share_size(
      box(c("Start", "Two lines<br>of text", "Done"), center = ob_point(c(0, 2, 4), 0)),
      height = TRUE
    )
    ggdiagram() + joined(l)
  },
  "separate labels, own sizes" = {
    l <- share_size(list(
      box("Small", size = 8),
      box("Larger text", center = ob_point(0, -1), size = 18),
      box("Turned", center = ob_point(2, -0.5), angle = 90)
    ))
    ggdiagram() + l + connect(l[[1]], l[[2]]) + connect(l[[2]], l[[3]])
  },
  "elbow, arc, curve" = {
    l <- share_size(box(c("A", "Longest text", "B", "C"), center = ob_point(c(0, 3, 0, 3), c(0, 0, 2, 2))))
    ggdiagram() + l +
      connect(l[1], l[4], route = "hvh") +
      connect(l[1], l[2], arc_bend = -0.4) +
      connect(l[3], l[4], from_offset = "north", to_offset = "north") +
      connect(l[3], l[1])
  }
)
pictures <- purrr::imap(cases, \(p, name) p + ggplot2::ggtitle(name))
for (i in seq_along(pictures)) {
  ggplot2::ggsave(
    file.path(out, sprintf("shared-size-%d.png", i)),
    pictures[[i]], width = 4, height = 3, dpi = 110, bg = "white"
  )
}

# Measurements ----

# the widths and heights (mm) of the boxes as they are drawn
drawn_boxes <- function(p, open, width = 5, height = 4) {
  f <- tempfile()
  open(f, width, height)
  on.exit(dev.off())
  g <- ggplot2::ggplotGrob(p)
  panel <- g$grobs[[which(g$layout$name == "panel")]]
  boxes <- list()
  find <- function(x) {
    if (inherits(x, c("richtext_grob", "textbox_grob"))) {
      boxes[[length(boxes) + 1]] <<- c(
        w = convertWidth(grobWidth(x), "mm", valueOnly = TRUE),
        h = convertHeight(grobHeight(x), "mm", valueOnly = TRUE)
      )
    } else {
      for (k in x$children) find(k)
    }
  }
  # drawn as grid.draw() would, with the panel's children made on this device
  find(panel)
  do.call(rbind, boxes)
}
devices <- list(
  ragg = \(f, w, h) ragg::agg_png(f, w, h, units = "in", res = 100),
  svglite = \(f, w, h) svglite::svglite(f, w, h),
  pdf = \(f, w, h) pdf(f, w, h),
  png = \(f, w, h) png(f, w, h, units = "in", res = 100)
)
shared <- share_size(column, height = TRUE)
for (nm in names(devices)) {
  for (size in c(NA, 16)) {
    # the font size is set after the labels are made
    p <- if (is.na(size)) ggdiagram() + shared else ggdiagram(font_size = size) + shared
    b <- drawn_boxes(p, devices[[nm]])
    cat(sprintf(
      "%-8s font size %-7s widths %s | heights %s\n", nm, if (is.na(size)) "default" else size,
      paste(round(b[, "w"], 2), collapse = " "), paste(round(b[, "h"], 2), collapse = " ")
    ))
  }
}
invisible(ggdiagram())
time_draw <- function(l) {
  f <- tempfile(fileext = ".png")
  system.time(ggplot2::ggsave(f, ggdiagram() + l, width = 5, height = 5, dpi = 100))[["elapsed"]]
}
for (n in c(10, 40)) {
  many <- box(paste("Label", 10^(seq_len(n) %% 6)), center = ob_point(seq_len(n) %% 5, seq_len(n) %/% 5))
  cat(n, "labels: as now", time_draw(many), "s, shared", time_draw(share_size(many)), "s\n")
}
