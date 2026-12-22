# Prototype: labels with a set width (TikZ `text width` and `align`)
#
# Text wraps to a width in plot units and is aligned left, center, or right.
# The width in mm is known only when the plot is drawn, so the text is laid
# out in makeContent(). Two engines draw the same labels:
#
# - "gridtext": gridtext::textbox_grob(), from the package that draws labels
#   now. It turns text only in steps of 90 degrees, so here it is drawn in a
#   viewport that is turned instead.
# - "marquee": marquee::marquee_grob(), which takes a width and any angle.
#
# Run from the package root: source("dev/prototype-text-width.R")
# (set the environment variable PROTO_OUT to keep the pictures)

devtools::load_all(quiet = TRUE)
library(grid)

# Drawing ----

GeomWrap <- ggplot2::ggproto(
  "GeomWrap",
  ggplot2::Geom,
  required_aes = c("x", "y", "label", "width"),
  default_aes = ggplot2::aes(
    angle = 0, hjust = 0.5, vjust = 0.5, halign = 0.5,
    size = 11, colour = "black", family = "sans"
  ),
  draw_panel = function(data, panel_params, coord, engine = "gridtext") {
    # width as a share of the panel, exact with coord_equal()
    data$width <- data$width / abs(diff(panel_params$x.range))
    d <- coord$transform(data, panel_params)
    gTree(d = d, engine = engine, cl = "wrapped_labels")
  }
)

wrapped_grob <- function(d, width, engine) {
  if (engine == "gridtext") {
    return(gridtext::textbox_grob(
      d$label,
      x = unit(0.5, "npc"),
      y = unit(0.5, "npc"),
      width = unit(width, "mm"),
      hjust = d$hjust,
      vjust = d$vjust,
      halign = d$halign,
      gp = gpar(fontsize = d$size, col = d$colour, fontfamily = d$family, lineheight = 1.2),
      vp = viewport(
        x = unit(d$x, "npc"), y = unit(d$y, "npc"),
        width = unit(width, "mm"), height = unit(1, "mm"),
        angle = d$angle
      )
    ))
  }
  style <- marquee::classic_style(
    base_size = d$size,
    body_font = d$family,
    color = d$colour,
    lineheight = 1.2,
    align = c("left", "center", "right")[2 * d$halign + 1]
  )
  marquee::marquee_grob(
    d$label, style,
    x = unit(d$x, "npc"), y = unit(d$y, "npc"),
    width = unit(width, "mm"),
    hjust = d$hjust, vjust = d$vjust, angle = d$angle
  )
}

makeContent.wrapped_labels <- function(x) {
  kids <- lapply(seq_len(nrow(x$d)), \(i) {
    d <- x$d[i, ]
    w <- convertWidth(unit(d$width, "npc"), "mm", valueOnly = TRUE)
    wrapped_grob(d, w, x$engine)
  })
  setChildren(x, do.call(gList, kids))
}
registerS3method("makeContent", "wrapped_labels", makeContent.wrapped_labels, asNamespace("grid"))

geom_wrap <- function(data, engine) {
  ggplot2::layer(
    geom = GeomWrap, stat = "identity", position = "identity", data = data,
    mapping = ggplot2::aes(
      x = x, y = y, label = label, width = width,
      angle = angle, halign = halign
    ),
    params = list(engine = engine), inherit.aes = FALSE
  )
}

# The same labels with each engine ----

long <- "Send the *revised* form to the **review** committee"
cases <- data.frame(
  x = c(0, 4, 8, 12, 16),
  y = 0,
  width = 2.6,
  angle = c(0, 0, 0, 30, 0),
  halign = c(0, 0.5, 1, 0.5, 0.5),
  label = c(
    long, long, long, long,
    "Scores<br><span style='color:firebrick'>X<sub>i</sub> = T<sub>i</sub> + E<sub>i</sub></span>"
  )
)

compare_plot <- function() {
  row <- function(y, engine) {
    d <- cases
    if (engine == "marquee own syntax") {
      # marquee drops HTML tags, so its labels need its own markup
      d$label[5] <- "Scores  \n{.firebrick X{.sub i} = T{.sub i} + E{.sub i}}"
      engine <- "marquee"
      name <- "marquee,<br>own syntax"
    } else {
      name <- engine
    }
    d$y <- y
    list(
      ob_rectangle(
        ob_point(d$x, y),
        width = 3, height = 2.6, angle = d$angle, fill = "gray95", color = "gray40"
      ),
      geom_wrap(d, engine),
      ob_label(name, center = ob_point(-3.3, y), fill = NA)
    )
  }
  ggdiagram() + row(0, "gridtext") + row(-4, "marquee") + row(-8, "marquee own syntax")
}

# Checks ----

on_device <- function(open, code) {
  open()
  on.exit(dev.off())
  force(code)
}

one <- function(label = long, ...) {
  d <- data.frame(
    x = 0.5, y = 0.5, label = label, hjust = 0.5, vjust = 0.5, halign = 0.5,
    angle = 0, size = 11, colour = "black", family = "sans"
  )
  utils::modifyList(d, list(...))
}

# height (mm) of the wrapped text at each width (mm), which a shape fitted to
# its text, connectors, and plot limits would need
check_heights <- function() {
  h <- \(w, e) convertHeight(grobHeight(wrapped_grob(one(), w, e)), "mm", valueOnly = TRUE)
  w <- c(20, 30, 50, 100)
  data.frame(
    width = w,
    gridtext = vapply(w, h, 1, e = "gridtext"),
    marquee = vapply(w, h, 1, e = "marquee")
  )
}

# does wrapped text look like a label of today with the same line breaks?
# (heights in mm of text that breaks at the same places)
check_same_as_now <- function() {
  g <- gridtext::richtext_grob(
    "Send the<br>*revised* form to<br>the **review**<br>committee",
    gp = gpar(fontsize = 11, fontfamily = "sans", lineheight = 1.2)
  )
  c(
    now = convertHeight(grobHeight(g), "mm", valueOnly = TRUE),
    wrapped = convertHeight(grobHeight(wrapped_grob(one(), 30, "gridtext")), "mm", valueOnly = TRUE)
  )
}

# the size (mm) grid reports for turned text, for connectors that end at a
# label's box: the box itself, or its upright bounding box?
check_turned_size <- function() {
  sapply(c("gridtext", "marquee"), \(e) {
    g <- wrapped_grob(one(angle = 30), 30, e)
    c(
      width = convertWidth(grobWidth(g), "mm", valueOnly = TRUE),
      height = convertHeight(grobHeight(g), "mm", valueOnly = TRUE)
    )
  })
}

# seconds to draw 50 labels
check_speed <- function() {
  d <- one()[rep(1, 50), ]
  d$label <- paste(long, seq_len(50))
  vapply(
    c(gridtext = "gridtext", marquee = "marquee"),
    \(e) {
      median(replicate(3, system.time(
        for (i in seq_len(50)) grid.draw(wrapped_grob(d[i, ], 30, e))
      )[["elapsed"]]))
    },
    1
  )
}

# ink drawn on each device: the share of pixels that are not white, or
# whether the file has the text
check_devices <- function() {
  f <- tempfile()
  ink <- function(open, e) {
    out <- tryCatch(
      withCallingHandlers(
        {
          on_device(open, grid.draw(wrapped_grob(one(), 40, e)))
          "drawn"
        },
        warning = \(w) stop(conditionMessage(w))
      ),
      error = \(err) conditionMessage(err)
    )
    if (out != "drawn") return(out)
    img <- if (is_pdf) magick::image_read_pdf(f) else if (is_svg) magick::image_read_svg(f) else magick::image_read(f)
    m <- magick::image_data(magick::image_flatten(magick::image_background(img, "white")), "gray")
    sprintf("%.1f%% ink", 100 * mean(as.integer(m) < 128))
  }
  devs <- list(
    agg_png = \() ragg::agg_png(f, 600, 400, res = 150),
    svglite = \() svglite::svglite(f, 4, 2.7),
    svg_cairo = \() grDevices::svg(f, 4, 2.7),
    pdf = \() grDevices::pdf(f, 4, 2.7),
    png_default = \() grDevices::png(f, 600, 400, res = 150)
  )
  do.call(rbind, lapply(names(devs), \(n) {
    is_pdf <<- n == "pdf"
    is_svg <<- n %in% c("svglite", "svg_cairo")
    data.frame(device = n, gridtext = ink(devs[[n]], "gridtext"), marquee = ink(devs[[n]], "marquee"))
  }))
}

out <- Sys.getenv("PROTO_OUT", tempdir())
ggplot2::ggsave(file.path(out, "text-width.png"), compare_plot(), width = 11, height = 6.2, device = ragg::agg_png, dpi = 150)
# a word longer than the width
p_long <- ggdiagram() +
  ob_rectangle(ob_point(c(0, 4), 0), width = 2, height = 1.5, fill = "gray95") +
  geom_wrap(data.frame(x = 0, y = 0, width = 1.6, angle = 0, halign = 0.5, label = "Counterrevolutionaries unite"), "gridtext") +
  geom_wrap(data.frame(x = 4, y = 0, width = 1.6, angle = 0, halign = 0.5, label = "Counterrevolutionaries unite"), "marquee")
ggplot2::ggsave(file.path(out, "text-width-long.png"), p_long, width = 5, height = 1.5, device = ragg::agg_png, dpi = 150)
# the same plot on a smaller figure: the width follows the plot, the font does not
ggplot2::ggsave(file.path(out, "text-width-small.png"), compare_plot(), width = 7.5, height = 4.3, device = ragg::agg_png, dpi = 150)

on_device(\() ragg::agg_png(tempfile(), 1200, 800, res = 150), {
  cat("Heights (mm)\n")
  print(check_heights(), digits = 3)
  cat("\nSame line breaks, now and wrapped (mm)\n")
  print(check_same_as_now(), digits = 4)
  cat("\nSize reported for text 30 mm wide, turned 30 degrees (mm)\n")
  print(check_turned_size(), digits = 4)
  cat("\nSeconds for 50 labels\n")
  print(check_speed())
})
cat("\nDevices\n")
print(check_devices())
