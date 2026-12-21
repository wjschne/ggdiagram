# Prototype: connect ob_label objects (issue #4)
#
# A label's box has no size in data units until the plot is drawn, so the
# connector is drawn from center to center and trimmed when the plot is
# drawn: each end that meets a label is cut back to the edge of the label's
# drawn box, measured in mm from the very grob ggtext draws. ggdiagram uses
# coord_equal(), so the angle between two centers is the same on screen as
# in data units.
#
# Run from the package root: source("dev/prototype-connect-labels.R")
# (set the environment variable PROTO_OUT to keep the pictures)

devtools::load_all(quiet = TRUE)
library(grid)

# The data and parameters ggtext gets for a label, as the label's own layer
# builds them (one row per label)
label_layer_info <- function(lab) {
  lyr <- as.geom(lab)
  if (is.list(lyr) && !inherits(lyr, "LayerInstance")) lyr <- lyr[[1]]
  built <- ggplot2::layer_data(ggplot2::ggplot() + lyr)
  list(geom = lyr$geom, data = built, params = lyr$geom_params)
}

# Distance (mm) from the center of a w x h box (mm), turned by `rot`
# degrees, to its edge, toward the direction (dx, dy)
box_reach <- function(w, h, rot, dx, dy) {
  a <- -rot * pi / 180
  ux <- dx * cos(a) - dy * sin(a)
  uy <- dx * sin(a) + dy * cos(a)
  min(
    if (abs(ux) > 1e-9) (w / 2) / abs(ux) else Inf,
    if (abs(uy) > 1e-9) (h / 2) / abs(uy) else Inf
  )
}

GeomLabelConnect <- ggplot2::ggproto(
  "GeomLabelConnect",
  ggplot2::Geom,
  required_aes = c("x", "y", "xend", "yend"),
  default_aes = ggplot2::aes(colour = "black", linewidth = 0.5),
  draw_panel = function(data, panel_params, coord, ends, resect = 0,
                        arrow = grid::arrow(length = unit(2.5, "mm"), type = "closed")) {
    d <- coord$transform(data, panel_params)
    # each end's label, drawn as ggtext would draw it (NULL: not a label)
    boxes <- lapply(ends, function(e) {
      if (is.null(e)) return(NULL)
      ld <- e$data
      g <- do.call(
        e$geom$draw_panel,
        c(list(data = ld, panel_params = panel_params, coord = coord), e$params)
      )
      just1 <- function(v) if (is.null(v)) 0.5 else as.numeric(v[1])
      list(
        grob = g,
        angle = if (is.null(ld$angle)) 0 else ld$angle[1],
        hjust = just1(ld$hjust),
        vjust = just1(ld$vjust)
      )
    })
    grid::gTree(
      d = d, boxes = boxes, resect = resect, arrow = arrow,
      cl = "label_connector"
    )
  }
)

# Each label's box, measured in the viewport the plot is drawn in: its
# unturned width and height (mm), and the offset (mm) of its center from
# its point, since hjust and vjust (e.g., from place()) can put the box
# beside its point instead of around it
label_box_mm <- function(b) {
  if (is.null(b)) return(NULL)
  g <- b$grob
  w <- convertWidth(grobWidth(g), "mm", valueOnly = TRUE)
  h <- convertHeight(grobHeight(g), "mm", valueOnly = TRUE)
  a <- b$angle * pi / 180
  if (b$angle != 0) {
    # grobWidth() of a turned box is its bounding box; recover the box
    M <- matrix(c(abs(cos(a)), abs(sin(a)), abs(sin(a)), abs(cos(a))), 2)
    wh <- solve(M, c(w, h))
    w <- wh[1]
    h <- wh[2]
  }
  ox <- (0.5 - b$hjust) * w
  oy <- (0.5 - b$vjust) * h
  list(
    w = w, h = h, angle = b$angle,
    dx = ox * cos(a) - oy * sin(a),
    dy = ox * sin(a) + oy * cos(a)
  )
}

makeContent.label_connector <- function(x) {
  d <- x$d
  x0 <- convertX(unit(d$x, "npc"), "mm", valueOnly = TRUE)
  y0 <- convertY(unit(d$y, "npc"), "mm", valueOnly = TRUE)
  x1 <- convertX(unit(d$xend, "npc"), "mm", valueOnly = TRUE)
  y1 <- convertY(unit(d$yend, "npc"), "mm", valueOnly = TRUE)
  boxes <- lapply(x$boxes, label_box_mm)
  # aim at the centers of the boxes, not at the labels' points
  if (!is.null(boxes[[1]])) {
    x0 <- x0 + boxes[[1]]$dx
    y0 <- y0 + boxes[[1]]$dy
  }
  if (!is.null(boxes[[2]])) {
    x1 <- x1 + boxes[[2]]$dx
    y1 <- y1 + boxes[[2]]$dy
  }
  len <- sqrt((x1 - x0)^2 + (y1 - y0)^2)
  dx <- (x1 - x0) / len
  dy <- (y1 - y0) / len
  reach <- vapply(seq_along(boxes), function(i) {
    b <- boxes[[i]]
    if (is.null(b)) return(0)
    sgn <- if (i == 1) 1 else -1
    box_reach(b$w, b$h, b$angle, sgn * dx, sgn * dy)
  }, numeric(1))
  trim <- reach + x$resect
  # boxes that touch or overlap: nothing to draw
  if (sum(trim) >= len) return(setChildren(x, gList()))
  seg <- segmentsGrob(
    x0 = unit(x0 + dx * trim[1], "mm"), y0 = unit(y0 + dy * trim[1], "mm"),
    x1 = unit(x1 - dx * trim[2], "mm"), y1 = unit(y1 - dy * trim[2], "mm"),
    arrow = x$arrow,
    gp = gpar(col = d$colour[1], fill = d$colour[1], lwd = d$linewidth[1] * ggplot2::.pt)
  )
  setChildren(x, gList(seg))
}

# connect two objects, either of which may be a label: a label end is the
# label's center, trimmed when drawn; another end is found as connect()
# finds it, toward the other object's center
connect_label <- function(from, to, resect = 1, ...) {
  is_lab <- function(o) S7::S7_inherits(o, ob_label)
  is_pt <- function(o) S7::S7_inherits(o, ob_point)
  center <- function(o) if (is_pt(o)) o else o@center
  p_from <- if (is_lab(from) || is_pt(from)) center(from) else connect(from, center(to))@p1
  p_to <- if (is_lab(to) || is_pt(to)) center(to) else connect(center(from), to)@p2
  ggplot2::layer(
    geom = GeomLabelConnect,
    stat = "identity",
    position = "identity",
    data = data.frame(x = p_from@x, y = p_from@y, xend = p_to@x, yend = p_to@y),
    mapping = ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
    inherit.aes = FALSE,
    show.legend = FALSE,
    params = list(
      ends = list(
        if (is_lab(from)) label_layer_info(from),
        if (is_lab(to)) label_layer_info(to)
      ),
      resect = resect,
      ...
    )
  )
}

# Examples ----

out <- Sys.getenv("PROTO_OUT", file.path(tempdir(), "connect-labels"))
dir.create(out, showWarnings = FALSE)

# the example from issue #4
lab1 <- ob_label(
  label = "A label",
  fill = "darkred",
  color = "white",
  fontface = "bold",
  label.padding = ggplot2::margin(5, 5, 5, 5)
)
lab2 <- ob_label(
  label = "A really long label",
  fill = "darkblue",
  color = "white",
  fontface = "bold",
  label.padding = ggplot2::margin(5, 5, 5, 5)
) |>
  place(from = lab1, where = "below")
lab3 <- ob_label("Side", center = ob_point(2.5, -0.5), fill = "gray90")
lab4 <- ob_label("Turned 30°", center = ob_point(-1.8, -2), fill = "gold", angle = 30)
lab5 <- ob_label("Two<br>lines", center = ob_point(0, -3), fill = "lightblue")
circ <- ob_circle(ob_point(2.5, -2.5), radius = 0.4)

p <- ggdiagram(font_size = 14) +
  lab1 + lab2 + lab3 + lab4 + lab5 + circ +
  connect_label(lab1, lab2) +
  connect_label(lab1, lab3) +
  connect_label(lab2, lab4) +
  connect_label(lab3, circ) +
  connect_label(lab2, circ) +
  connect_label(lab2, lab5) +
  connect_label(lab4, lab5)

for (s in list(c(4, 4), c(7, 5), c(3, 6))) {
  f <- file.path(out, sprintf("labels-%gx%g.png", s[1], s[2]))
  ggplot2::ggsave(f, p, width = s[1], height = s[2], dpi = 100)
  message("saved ", f)
}
