# Connectors that start or end at labels. A label's box has no size in data
# units, so a connector runs to the label's point and is cut back to the edge
# of the label's box when the plot is drawn.

# The drawn arrow of a layer, in a pdf device of a fixed size
drawn_arrow <- function(p, i) {
  find <- function(x) {
    if (inherits(x, "arrow_path")) {
      return(x)
    }
    if (inherits(x, "gTree")) {
      for (ch in x$children) {
        r <- find(ch)
        if (!is.null(r)) {
          return(r)
        }
      }
    }
    NULL
  }
  find(ggplot2::layer_grob(p, i)[[1]])
}

# Measures in a panel whose axes have one scale, as ggdiagram() draws it: the
# way an arrow leaves a label, and a width in plot units, depend on the panel
in_panel <- function(p, code) {
  ranges <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  size <- c(diff(ranges$x.range), diff(ranges$y.range))
  size <- 120 * size / max(size)
  grid::pushViewport(grid::viewport(
    width = grid::unit(size[1], "mm"),
    height = grid::unit(size[2], "mm")
  ))
  on.exit(grid::popViewport())
  force(code)
}

# How far (mm) a drawn arrow is cut back at its start and its end
drawn_trims <- function(p, i) {
  a <- drawn_arrow(p, i)
  in_panel(p, list(
    fins = grid::convertWidth(a$resect$fins, "mm", valueOnly = TRUE),
    head = grid::convertWidth(a$resect$head, "mm", valueOnly = TRUE)
  ))
}

# The size (mm) of the box ggtext draws for the label of layer i
drawn_box <- function(p, i) {
  g <- ggplot2::layer_grob(p, i)[[1]]
  in_panel(p, c(
    w = grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
    h = grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
  ))
}

open_device <- function(env = parent.frame()) {
  grDevices::pdf(NULL, width = 6, height = 6)
  withr::defer(grDevices::dev.off(), envir = env)
}

test_that("connect() joins labels at their points and records them", {
  a <- ob_label("A", center = ob_point(0, 0))
  b <- ob_label("B", center = ob_point(3, 1))
  s <- connect(a, b)
  expect_true(S7::S7_inherits(s, ob_segment))
  expect_equal(c(s@p1@x, s@p1@y, s@p2@x, s@p2@y), c(0, 0, 3, 1))
  expect_length(s@from_label, 1)
  expect_equal(s@from_label[[1]]@label, "A")
  expect_equal(s@to_label[[1]]@label, "B")
  # a nudged label is drawn at its nudged point
  n <- ob_label("N", center = ob_point(0, 0), nudge_x = 1, nudge_y = 2)
  s <- connect(n, b)
  expect_equal(c(s@p1@x, s@p1@y), c(1, 2))
  # one label to several
  s <- connect(a, bind(c(b, ob_label("C", center = ob_point(-2, 1)))))
  expect_equal(s@length, 2)
  expect_equal(purrr::map_chr(s@from_label, \(l) l@label), c("A", "A"))
  expect_equal(purrr::map_chr(s@to_label, \(l) l@label), c("B", "C"))
})

test_that("a connector from a label to a shape ends on the shape's edge", {
  a <- ob_label("A", center = ob_point(0, 0))
  cr <- ob_circle(ob_point(4, 3), radius = 1)
  s <- connect(a, cr)
  expect_equal(distance(s@p2, cr@center), 1)
  # on the line to the label's point
  expect_equal((s@p2 - s@p1)@theta@degree, (cr@center - a@center)@theta@degree)
  expect_length(s@from_label, 1)
  expect_length(s@to_label, 0)
  s <- connect(cr, a)
  expect_equal(distance(s@p1, cr@center), 1)
  expect_length(s@from_label, 0)
  expect_equal(s@to_label[[1]]@label, "A")
  # and from or to a point
  s <- connect(ob_point(5, 5), a)
  expect_equal(c(s@p1@x, s@p2@x), c(5, 0))
  expect_length(s@to_label, 1)
})

test_that("elbows, arcs, and curves between labels record their labels", {
  a <- ob_label("A", center = ob_point(0, 0))
  b <- ob_label("B", center = ob_point(3, -2))
  e <- connect(a, b, route = "hv")
  expect_true(S7::S7_inherits(e, ob_path))
  expect_equal(e@p[[1]]@x, c(0, 3, 3))
  expect_equal(c(e@from_label[[1]]@label, e@to_label[[1]]@label), c("A", "B"))
  e <- connect(a, b, arc_bend = 0.3)
  expect_true(S7::S7_inherits(e, ob_arc))
  expect_length(e@to_label, 1)
  e <- connect(a, b, from_offset = ob_polar(degree(-90), 1))
  expect_true(S7::S7_inherits(e, ob_bezier))
  expect_length(e@from_label, 1)
})

test_that("drawn connectors end at the edges of their labels' boxes", {
  skip_on_cran()
  open_device()
  a <- ob_label("A label", center = ob_point(0, 0), fill = "gray90")
  b <- ob_label("Below", center = ob_point(0, -3), fill = "gray90")
  cl <- ob_label("Right", center = ob_point(4, 0), fill = "gray90")

  # straight down and across: half the boxes' heights, then half their widths
  p <- ggdiagram() + a + b + cl + connect(a, b) + connect(a, cl)
  box_a <- drawn_box(p, 1)
  box_b <- drawn_box(p, 2)
  box_c <- drawn_box(p, 3)
  t1 <- drawn_trims(p, 4)
  expect_equal(t1$fins, box_a[["h"]] / 2)
  expect_equal(t1$head, box_b[["h"]] / 2)
  t2 <- drawn_trims(p, 5)
  expect_equal(t2$fins, box_a[["w"]] / 2)
  expect_equal(t2$head, box_c[["w"]] / 2)

  # resect is added to the distance to the box
  p <- ggdiagram() + a + b + connect(a, b, resect = 2)
  expect_equal(drawn_trims(p, 3)$fins, box_a[["h"]] / 2 + 2)

  # at an angle: the side of the box the connector crosses
  d <- ob_label("Diagonal", center = ob_point(3, -3), fill = "gray90")
  p <- ggdiagram() + a + d + connect(a, d)
  box_d <- drawn_box(p, 2)
  expect_equal(
    drawn_trims(p, 3)$head,
    min(box_d[["w"]] / 2, box_d[["h"]] / 2) / cos(pi / 4)
  )

  # a label beside its point (place() sets vjust = 1, so the box hangs
  # below its point): nothing to cut above, all of the box below
  hanging <- ob_label("Hanging", center = ob_point(0, -3), vjust = 1, fill = "gray90")
  p <- ggdiagram() + a + hanging + connect(a, hanging) +
    connect(hanging, ob_point(0, -6))
  expect_equal(drawn_trims(p, 3)$head, 0)
  expect_equal(drawn_trims(p, 4)$fins, drawn_box(p, 2)[["h"]])

  # a turned label is measured along its own sides
  turned <- ob_label("Turned", center = ob_point(4, 0), angle = 90, fill = "gray90")
  p <- ggdiagram() + a + turned + connect(a, turned)
  flat <- ggdiagram() + ob_label("Turned", center = ob_point(4, 0), fill = "gray90")
  expect_equal(drawn_trims(p, 3)$head, drawn_box(flat, 1)[["h"]] / 2)
})

test_that("elbows, arcs, and curves are cut back at their labels too", {
  skip_on_cran()
  open_device()
  a <- ob_label("A label", center = ob_point(0, 0), fill = "gray90")
  b <- ob_label("Below", center = ob_point(3, -3), fill = "gray90")
  # an elbow leaves across and arrives down
  p <- ggdiagram() + a + b + connect(a, b, route = "hv")
  t <- drawn_trims(p, 3)
  expect_equal(t$fins, drawn_box(p, 1)[["w"]] / 2)
  expect_equal(t$head, drawn_box(p, 2)[["h"]] / 2)
  # an arc and a curve are cut back by more than nothing at both ends
  p <- ggdiagram() + a + b + connect(a, b, arc_bend = 0.5) +
    connect(a, b, from_offset = ob_polar(degree(-90), 1))
  expect_true(all(unlist(drawn_trims(p, 3)) > 0))
  expect_true(all(unlist(drawn_trims(p, 4)) > 0))
})

test_that("label ends survive [, bind(), and setting them with @", {
  a <- ob_label("A", center = ob_point(0, 0))
  r <- ob_rectangle(ob_point(3, 2))
  s <- bind(c(connect(r, a), connect(a, r)))
  expect_equal(s@length, 2)
  expect_null(s@from_label[[1]])
  expect_equal(s@from_label[[2]]@label, "A")
  expect_length(s[1]@from_label, 0)
  expect_equal(s[2]@from_label[[1]]@label, "A")
  expect_equal(s[1]@to_label[[1]]@label, "A")
  # set by hand
  sg <- ob_segment(ob_point(0, 0), ob_point(3, 0), to_label = a)
  expect_equal(sg@to_label[[1]]@label, "A")
  sg@from_label <- a
  expect_equal(sg@from_label[[1]]@label, "A")
  sg@from_label <- NULL
  expect_length(sg@from_label, 0)
  expect_error(
    ob_segment(ob_point(0, 0), ob_point(3, 0), to_label = "A"),
    "must be an <ob_label> object"
  )
  expect_error(
    ob_segment(ob_point(0, c(0, 1)), ob_point(3, 0), to_label = list(a, a, a)),
    "1 label or one for each of the 2 connectors"
  )
})

test_that("connectors take a label's border color, not its text or fill", {
  # the text is white and the fill a background: the end is black
  a <- ob_label("A", center = ob_point(0, 0), color = "white", fill = "darkred")
  b <- ob_label("B", center = ob_point(3, 0), label.color = "navy", fill = "gold")
  s <- connect(a, b)
  expect_equal(s@color, "black")
  expect_equal(s@gradient[[1]], c("black", "navy"))
  # a default label (white fill, no border) is black too
  s <- connect(ob_label("C"), ob_point(2, 2))
  expect_equal(s@color, "black")
  expect_length(s@gradient, 0)
  # a color given wins
  expect_equal(connect(a, b, color = "black")@color, "black")
})

test_that("connectors without label ends draw as before", {
  s <- connect(ob_circle(), ob_circle(ob_point(3, 0)))
  expect_length(s@from_label, 0)
  expect_false("from_label" %in% colnames(s@tibble))
  l <- as.geom(s)
  layer <- if (inherits(l, "Layer")) l else l[[1]]
  expect_null(layer$geom_params$label_ends)
})

test_that("connectors are cut back to the box of a wrapped label", {
  open_device()
  a <- ob_label(
    "Send the revised form to the review committee",
    text_width = 1.5,
    label.padding = ggplot2::margin(4, 4, 4, 4)
  )
  p <- ggdiagram() + a +
    connect(ob_point(0, 4), a) + connect(ob_point(5, 0), a) +
    ggplot2::coord_equal(xlim = c(-1, 5), ylim = c(-1, 5), expand = FALSE)
  box <- drawn_box(p, 1)
  # the panel is 120 mm wide: 20 mm per unit, 4 pt of padding and 1 pt of margin on each side
  expect_equal(box[["w"]], 30 + 10 * 25.4 / 72.27, tolerance = 1e-3)
  expect_equal(drawn_trims(p, 2)$head, box[["h"]] / 2, tolerance = 1e-6)
  expect_equal(drawn_trims(p, 3)$head, box[["w"]] / 2, tolerance = 1e-6)
})

test_that("labels take the color of a connector's gradient where they are", {
  skip_on_cran()
  a <- ob_circle(ob_point(0, 0), radius = 0.5, color = NA, fill = "#0000FF")
  b <- ob_circle(ob_point(6, 0), radius = 0.5, color = NA, fill = "#FF0000")
  at <- \(p) gradient_colours_at(c("#0000FF", "#FF0000"), c(0, 1), p)
  color <- \(...) as.character(connect(a, b, ...)@label@color)
  expect_equal(color(label = "x"), at(0.5))
  expect_equal(color(label = "x", arc_bend = 0.5), at(0.5))
  expect_equal(color(label = "x", from_offset = "north", to_offset = "north"), at(0.5))
  expect_equal(color(label = "x", route = "hvh"), at(0.5))
  expect_equal(color(label = ob_label("x", position = 0.2)), at(0.2))
  # a gradient that is given, even with a color
  expect_equal(
    color(label = "x", gradient = c("#FF0000", "#0000FF"), color = "green"),
    at(0.5)
  )
  # a label's own color is kept, and so is a connector's without a gradient
  expect_equal(color(label = ob_label("x", color = "purple")), "purple")
  expect_equal(color(label = "x", color = "darkgreen"), "darkgreen")
  # each connector's own gradient
  two <- ob_circle(ob_point(6, c(0, 3)), radius = 0.5, color = NA, fill = c("#FF0000", "#00FF00"))
  s <- connect(a, two, label = c("x", "y"), label_sloped = TRUE)
  expect_equal(
    as.character(s@label@color),
    c(at(0.5), gradient_colours_at(c("#0000FF", "#00FF00"), c(0, 1), 0.5))
  )
})

test_that("labels have the color of their line, unless they have their own", {
  skip_on_cran()
  p <- ob_point(0:2, c(0, 1, 0))
  g <- c("#0000FF", "#FF0000")
  at <- \(p) gradient_colours_at(g, c(0, 1), p)
  color <- \(o) as.character(o@label@color)
  lines <- list(
    \(...) ob_segment(ob_point(0, 0), ob_point(4, 0), ...),
    \(...) ob_arc(radius = 1, start = degree(0), end = degree(90), ...),
    \(...) ob_path(p, ...),
    \(...) ob_bezier(p, ...),
    \(...) ob_function(sin, xlim = c(0, 3), ...)
  )
  for (f in lines) {
    expect_equal(color(f(label = "x", color = "darkred")), "darkred")
    expect_equal(color(f(label = ob_label("x"), color = "darkred")), "darkred")
    expect_equal(color(f(label = "x", gradient = g)), at(0.5))
    expect_equal(color(f(label = ob_label("x", position = 0.2), gradient = g)), at(0.2))
    expect_equal(color(f(label = ob_label("x", color = "purple"), gradient = g)), "purple")
  }
  # some with a gradient, and some with a color of their own
  s <- ob_segment(
    ob_point(0, 0:2),
    ob_point(4, 0:2),
    label = ob_label(c("a", "b", "c"), color = c(NA, NA, "purple")),
    gradient = list(g, character(0), g),
    color = "darkgreen"
  )
  expect_equal(color(s), c(at(0.5), "darkgreen", "purple"))
  # a connector's color from the shapes it joins
  a <- ob_circle(color = NA, fill = "blue")
  b <- ob_circle(ob_point(6, 0), color = NA, fill = "blue")
  expect_equal(color(connect(a, b, label = "x")), "blue")
  expect_equal(color(connect(a, b, label = "x", arc_bend = 0.5)), "blue")
  # covariances, between shapes and between points
  d <- ob_circle(ob_point(6, 0), color = NA, fill = "red")
  half <- gradient_colours_at(c("blue", "red"), c(0, 1), 0.5)
  expect_equal(color(ob_covariance(a, d, label = "x")), half)
  expect_equal(color(ob_covariance(a, d, label = "x", arc_bend = 0.5)), half)
  expect_equal(color(ob_covariance(a, d, label = "x", color = "darkgreen")), "darkgreen")
  p2 <- ob_point(c(0, 4), 0, color = c("blue", "red"))
  expect_equal(color(ob_covariance(p2[1], p2[2], label = "x")), half)
  # not the outline of a wedge
  w <- ob_wedge(radius = 1, start = degree(0), end = degree(90), label = "x", color = "red")
  expect_length(color(w), 0)
})
