library(testthat)
library(ggdiagram)

# label ----
test_that(desc = "label", {
  skip_on_cran()
  expect_equal(ob_label(x = 1, label = "a")@center@xy, ob_point(1, 0)@xy)
  expect_equal(ob_label(y = 1, label = "a")@center@xy, ob_point(0, 1)@xy)

  # polar_just sets hjust and vjust for a label 1.2 times its size away in
  # that direction
  pj <- ob_label(label = "a", polar_just = degree(10))
  expect_equal(pj@hjust, polar2just(degree(10), 1.2, axis = "h"))
  expect_equal(pj@vjust, polar2just(degree(10), 1.2, axis = "v"))
  # a number is read as degrees, as in ob_style() (ARG-4)
  pj4 <- ob_label(label = "a", polar_just = 4)
  expect_equal(pj4@hjust, polar2just(degree(4), 1.2, axis = "h"))
  expect_equal(pj4@vjust, polar2just(degree(4), 1.2, axis = "v"))
  pj90 <- ob_label(label = "a", polar_just = 90)
  expect_equal(c(pj90@hjust, pj90@vjust), c(0.5, -0.1))
  expect_equal(pj90@hjust, ob_style(polar_just = 90)@hjust)
  expect_equal(pj90@vjust, ob_style(polar_just = 90)@vjust)
  # angles are stored in degrees; one label per angle
  expect_equal(ob_label(label = "a", angle = 4)@angle, 4)
  la2 <- ob_label(label = "a", angle = degree(c(0, 30)))
  expect_equal(la2@length, 2L)
  expect_equal(la2@angle, c(0, 30))
  expect_equal(la2@label, c("a", "a"))
  # a segment as the center: its midpoint, angled along it
  ls <- ob_label(label = "a", center = ob_segment(ob_point(2, 3), ob_point(3, 4)))
  expect_equal(ls@center@xy, ob_point(2.5, 3.5)@xy)
  expect_equal(ls@angle, 45)
  # an arc as the center: its midpoint, labeled with its angle by default
  expect_equal(ob_label(label = "a", center = ob_arc(end = 90))@center@xy, ob_polar(degree(45), 1)@xy)
  expect_equal(ob_label(label = "a", center = ob_arc())@center@xy, ob_point(1, 0)@xy)
  expect_equal(ob_label(center = ob_arc())@label, "0\u00b0")
  lab2 <- ob_label(label = c("a", "b"), angle = degree(1))
  expect_equal(lab2@length, 2L)
  expect_equal(lab2@angle, c(1, 1))
  expect_equal(ob_label(label = c("a", "b"), angle = 1)@angle, c(1, 1))
  expect_equal(ob_label(label = 1)@label, "1")
  l1 <- ob_label(center = ob_point(1,2))
  l2 <- ob_label(center = ob_point(1,0))
  l3 <- ob_label(center = ob_point(0,2))
  expect_identical(ob_label(x = 1, y = 2), l1)
  expect_identical(ob_label(x = 1), l2)
  expect_identical(ob_label(y = 2), l3)
  expect_equal(ob_label(label = 1, center = ob_point(2,1), x = 5)@center@x, 5)
  expect_equal(ob_label(label = 1, center = ob_point(2,1), y = 5)@center@y, 5)
  expect_equal(l1@auto_label, "(1,2)")
  expect_equal(l1@geom(), as.geom(l1))
  expect_equal(ob_label("A", angle = degree(45))@tibble$angle, 45)
  l <- ob_label("A")
  l@angle <- degree(45)
  expect_equal(l@tibble$angle, 45)
  expect_error(l@plot_point <- c(TRUE, TRUE), "The plot_point property must be a TRUE/FALSE value of length 1\\.")
  # (before, the expected message was inside the ob_label() call, so any
  # error passed)
  expect_error(
    ob_label("A", plot_point = c(TRUE, FALSE)),
    "The plot_point property must be a TRUE/FALSE value of length 1\\."
  )
  expect_output(print(l), "<ob_label>")
  expect_output(print(l), "A +45")
  l@label.margin <- ggdiagram:::class_margin(1)
  l@label.padding <- ggdiagram:::class_margin(1)
  gt <- get_tibble(l)
  expect_true(all(c("label.margin", "label.padding") %in% names(gt)))
  expect_equal(as.numeric(gt$label.margin[[1]]), rep(1, 4))

  # plot_point adds a point layer; size is in points
  g <- as.geom(ob_label("A", plot_point = TRUE), size = 12)
  expect_length(g, 2)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data
  expect_equal(built[[1]]$size, 12 / ggplot2::.pt)
  expect_false("label" %in% names(built[[2]]))

  expect_identical(ggdiagram::label_object(l), "(0,0)")

  expect_identical(
    unbind(ob_label(c("A", "B"))),
    list(ob_label("A"),
         ob_label("B")))

  expect_identical(nudge(ob_label("A"), 1, 1),
                   ob_label("A", x = 1, y = 1))
  expect_identical(nudge(ob_label("A"), x = 1),
                   ob_label("A", x = 1, y = 0))
  expect_identical(nudge(ob_label("A"), y = 1),
                   ob_label("A", x = 0, y = 1))
  l <- ob_label("A")
  expect_identical(place(x = l, from = ob_point(1,2), where = "left", sep = 1), ob_label("A", x = 0, y = 2, hjust = 1, vjust = 0.5))
  expect_identical(place(x = l, from = l, where = "left", sep = 1), ob_label("A", x = -1, y = 0, hjust = 1, vjust = 0.5))

  l2 <- ob_label(c("A", "B"), id = c("A", "B"))
  expect_identical(l2["A"], ob_label("A", id = "A"))
})


test_that("constructor defaults", {
  lb <- ob_label()
  expect_identical(lb@label, "(0,0)")
  expect_identical(lb@center@x, 0)
  expect_identical(lb@center@y, 0)
})

test_that("constructor with label and center", {
  lb <- ob_label("Hello", center = ob_point(1, 2))
  expect_identical(lb@label, "Hello")
  expect_identical(lb@center@x, 1)
  expect_identical(lb@center@y, 2)
})

test_that("constructor with x and y instead of center", {
  lb <- ob_label("B", x = 3, y = 4)
  expect_identical(lb@center@x, 3)
  expect_identical(lb@center@y, 4)
})

test_that("constructor overrides center x with x argument", {
  lb <- ob_label("A", center = ob_point(1, 2), x = 5)
  expect_identical(lb@center@x, 5)
  expect_identical(lb@center@y, 2)
})

test_that("constructor with ob_segment center uses midpoint", {
  seg <- ob_segment(ob_point(0, 0), ob_point(2, 0))
  lb <- ob_label(center = seg)
  expect_identical(lb@center@x, 1)
  expect_identical(lb@center@y, 0)
})

test_that("constructor with style arguments", {
  lb <- ob_label("X", color = "blue", size = 14)
  expect_identical(lb@color, "blue")
  expect_identical(lb@size, 14)
})

test_that("length property", {
  lb <- ob_label(c("A", "B", "C"), center = ob_point(c(1, 2, 3), c(4, 5, 6)))
  expect_equal(lb@length, 3)
})

test_that("auto_label returns center coordinates", {
  lb <- ob_label("X", center = ob_point(3, 4))
  expect_identical(lb@auto_label, "(3,4)")
})

test_that("tibble property has required columns", {
  t <- ob_label("A", center = ob_point(1, 2))@tibble
  expect_true(all(c("x", "y", "label") %in% names(t)))
  expect_equal(t$x, 1)
  expect_equal(t$y, 2)
  expect_equal(t$label, "A")
})

test_that("style getter and setter", {
  lb <- ob_label("X", color = "blue")
  expect_identical(lb@style@color, "blue")
  lb@style <- ob_style(color = "red")
  expect_identical(lb@color, "red")
})

test_that("polar_just sets hjust and vjust", {
  lb <- ob_label("X", polar_just = degree(0))
  expect_equal(lb@hjust, -0.1)
  expect_equal(lb@vjust, 0.5)
})

test_that("nudge shifts center", {
  lb <- ob_label("A", center = ob_point(1, 2))
  expect_identical(nudge(lb, x = 1, y = 2)@center, ob_point(2, 4))
  expect_identical(nudge(lb, x = 1)@center, ob_point(2, 2))
  expect_identical(nudge(lb, y = 1)@center, ob_point(1, 3))
})

test_that("place positions center relative to point", {
  lb <- ob_label("A")
  placed <- place(lb, ob_point(0, 0), where = "right", sep = 1)
  expect_equal(placed@center@x, 1, tolerance = 1e-10)
  expect_equal(placed@center@y, 0, tolerance = 1e-10)
})

test_that("subsetting with integer index", {
  lb <- ob_label(c("A", "B", "C"), center = ob_point(c(1, 2, 3), c(4, 5, 6)))
  expect_identical(lb[2]@label, "B")
  expect_identical(lb[2]@center@x, 2)
})

test_that("subsetting with id", {
  lb <- ob_label(c("A", "B"), center = ob_point(c(1, 2), c(3, 4)), id = c("x", "y"))
  expect_identical(lb["y"]@label, "B")
})

test_that("subsetting assignment", {
  lb <- ob_label(c("A", "B", "C"), center = ob_point(c(1, 2, 3), c(4, 5, 6)))
  lb[2] <- ob_label("Z", center = ob_point(9, 9))
  expect_identical(lb@label[2], "Z")
  expect_identical(lb@center@x[2], 9)
})

test_that("subsetting assignment error for non-ob_label", {
  lb <- ob_label(c("A", "B"), center = ob_point(c(1, 2), c(3, 4)))
  expect_error(lb[1] <- "not a label", "The replacement value must be an <ob_label> object, not a string\\.")
})

test_that("geom draws the label at its center", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + ob_label("A", center = ob_point(1, 2))@geom()
  )$data
  expect_length(built, 1)
  expect_equal(c(built[[1]]$label, built[[1]]$x, built[[1]]$y), c("A", "1", "2"))
})

test_that("geom with plot_point adds a point at the center", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + ob_label("A", center = ob_point(1, 2), plot_point = TRUE)@geom()
  )$data
  expect_length(built, 2)
  expect_equal(c(built[[2]]$x, built[[2]]$y), c(1, 2))
})

test_that("str shows the label and its center", {
  l <- ob_label("A", center = ob_point(1, 2))
  expect_output(str(l), "<ggdiagram::ob_label>")
  expect_output(str(l), "@ label : chr \"A\"")
  expect_output(str(l), "@ x: num 1")
})

test_that(desc = "does set_label_x work on arcs, segments, and bezier curves?", {
  skip_on_cran()
a <- ob_point()
b <- ob_point(1,c(0,1))
# segment
ab_seg <- connect(a, b, label = c("1","2"))@set_label_x(0.2)
expect_all_equal(ab_seg@label@center@x, ab_seg@label@center@x[1])

ab_seg2 <- connect(a, b, label = c("1","2"))
ab_seg3 <- connect(a, b, label = c("1","2"))@set_label_x()
expect_equal(ab_seg2@label@center@x, ab_seg3@label@center@x)


ab_seg4 <- connect(a, b[2], label = c("2"))@set_label_y()
expect_equal(ab_seg2[2]@label@center@y, ab_seg4@label@center@y)


# arc
ab_arc <- connect(a, b, label = c("1","2"), arc_bend = .5)@set_label_x(0.2)
expect_all_equal(ab_arc@label@center@x, ab_arc@label@center@x[1])

# bezier
ab_bez <- connect(a, b, label = c("1","2"), to_offset = ob_point(1, 1))@set_label_x(0.2)
expect_all_equal(ab_bez@label@center@x, ab_bez@label@center@x[1])
})


test_that("Return empty string",{
    l <- ob_label(c("A", NA))
    l[1] <- ob_label(NA)
    expect_equal(l, character(0))
  })

test_that("ob_array makes arrays of labels", {
  a <- ob_array(ob_label("A", size = 20, color = "red"), k = 3, sep = 2)
  expect_true(S7::S7_inherits(a, ob_label))
  expect_equal(a@length, 3)
  expect_equal(a@label, rep("A", 3))
  expect_equal(unique(a@size), 20)
  expect_equal(unique(a@color), "red")
  # `sep` is the distance between centers
  expect_equal(a@center@x, c(-2, 0, 2))
  # new text with `label`
  b <- ob_array(ob_label("A"), k = 3, label = c("x", "y", "z"), where = "south")
  expect_equal(b@label, c("x", "y", "z"))
  expect_equal(b@center@y, c(1, 0, -1))
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + a)$data[[1]]
  expect_equal(built$label, rep("A", 3))
  expect_equal(built$x, c(-2, 0, 2))
  expect_error(
    ob_array(ob_label(c("a", "b"))),
    "needs a shape of length 1, not 2",
    fixed = TRUE
  )
})

test_that("place() puts labels beside points, labels, and shapes, justified away", {
  skip_on_cran()
  # beside a point: sep from it, with the text on the far side
  l <- place(ob_label("A"), ob_point(1, 1), where = "north", sep = 0.5)
  expect_equal(l@center@xy, ob_point(1, 1.5)@xy, ignore_attr = TRUE)
  expect_equal(c(l@hjust, l@vjust), c(0.5, 0))
  expect_equal(
    c(place(ob_label("A"), ob_point(), where = "west")@hjust,
      place(ob_label("A"), ob_point(), where = "west")@vjust),
    c(1, 0.5)
  )
  # on the diagonals, a corner faces the object
  ne <- place(ob_label("A"), ob_point(), where = "northeast")
  expect_equal(c(ne@hjust, ne@vjust), c(0, 0))
  sw <- place(ob_label("A"), ob_point(), where = 225)
  expect_equal(c(sw@hjust, sw@vjust), c(1, 1))
  # in between, the text slides along the side
  l30 <- place(ob_label("A"), ob_point(), where = 30)
  expect_equal(l30@hjust, 0)
  expect_equal(l30@vjust, 0.5 - 0.5 * tan(pi / 6), tolerance = 1e-10)
  # turned text is justified in its own frame
  expect_equal(place(ob_label("A", angle = 90), ob_point(), "north")@hjust, 0)
  # beside a label: sep from its center
  lb <- place(ob_label("A"), ob_label("B", center = ob_point(1, 1)), "east", 1)
  expect_equal(lb@center@xy, ob_point(2, 1)@xy, ignore_attr = TRUE)
  expect_equal(lb@hjust, 0)
  # beside shapes: sep beyond the edge
  r <- ob_rectangle(width = 3, height = 1.5)
  expect_equal(
    place(ob_label("A"), r, where = "north", sep = 0.1)@center@xy,
    ob_point(0, 0.85)@xy,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  two <- place(ob_label(c("in", "out")), r, where = c("west", "east"), sep = 0.1)
  expect_equal(two@center@x, c(-1.6, 1.6))
  expect_equal(two@hjust, c(1, 0))
  expect_equal(
    place(ob_label("A"), ob_circle(radius = 2), where = "south", sep = 0.5)@center@y,
    -2.5
  )
  expect_equal(
    place(ob_label("A"), ob_ngon(n = 6, radius = 1), "north", 0)@center@y,
    sqrt(3) / 2
  )
  pg <- ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)))
  expect_equal(
    place(ob_label("A"), pg, "north", 0)@center@xy,
    ob_point(1, 2)@xy,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_equal(
    place(ob_label("A"), ob_star(), "south", 0)@center@y,
    ob_star()@point_at(degree(270))@y
  )
  # it draws
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + r + two))
})

test_that("a label without a size takes the font size when drawn", {
  ggdiagram()
  b <- ob_rectangle(label = "A")
  expect_length(b@label@size, 0)
  p <- ggdiagram(font_size = 16) + b
  expect_equal(unique(ggplot2::layer_data(p, 2)$size) * ggplot2::.pt, 16)
  # a size given is kept
  expect_equal(ob_label("A", size = 20)@size, 20)
  ggdiagram()
})

test_that("label_room_limits() widens limits until labels' boxes fit", {
  boxes <- data.frame(x = 0, y = 0, left = 20, right = 20, down = 2, up = 2)
  # nothing to fit, or no room to measure
  expect_null(label_room_limits(c(0, 1), c(0, 1), NULL, panel = c(100, 100)))
  expect_null(label_room_limits(c(0, 1), c(0, 1), boxes, panel = c(0, 100)))
  # boxes that fit already
  small <- data.frame(x = 0.5, y = 0.5, left = 1, right = 1, down = 1, up = 1)
  expect_null(label_room_limits(c(0, 1), c(0, 1), small, panel = c(100, 100)))
  # a wide box at the left edge: after widening, its box (at the final
  # mm per unit) just fits
  lim <- label_room_limits(c(0, 1), c(0, 1), boxes, panel = c(100, 100))
  span <- max(diff(lim$x), diff(lim$y)) * 1.1
  s <- 100 / span
  expect_equal(lim$x[1], -20 / s, tolerance = 1e-4)
  expect_equal(lim$x[2], 1)
  expect_equal(lim$y, c(-2 / s, 1), tolerance = 1e-4)
  # a y unit drawn twice as tall leaves the same room in mm
  tall <- data.frame(x = 0, y = 1, left = 0, right = 0, down = 0, up = 10)
  lim2 <- label_room_limits(c(0, 1), c(0, 1), tall, ratio = 2, panel = c(100, 100))
  s2 <- min(100 / (diff(lim2$x) * 1.1), 100 / (diff(lim2$y) * 1.1 * 2))
  expect_equal(lim2$y[2] - 1, 10 / (s2 * 2), tolerance = 1e-4)
})

test_that("ggdiagram() makes room for labels' text", {
  skip_on_cran()
  ranges <- function(p, w = 4, h = 3) {
    grDevices::pdf(NULL, width = w, height = h)
    on.exit(grDevices::dev.off())
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    list(x = pp$x.range, y = pp$y.range)
  }
  lab <- ob_label("A long label at the edge", center = ob_point(0, 0))
  pts <- ob_point(c(0, 2), c(0, 1))
  r <- ranges(ggdiagram() + pts + lab)
  # without room, the x range would be 2.2 wide, half of it right of x = 1
  # and half the label (over 1 inch) would hang off the left edge
  w <- grid::convertWidth(
    grid::grobWidth(gridtext::richtext_grob(
      "A long label at the edge",
      padding = grid::unit(rep(2, 4), "pt"),
      gp = grid::gpar(fontsize = 11)
    )),
    "in",
    valueOnly = TRUE
  )
  expect_lt(r$x[1], 0)
  inches_per_unit <- min((4 - 2 * 5.5 / 72) / diff(r$x), (3 - 2 * 5.5 / 72) / diff(r$y))
  expect_gte(-r$x[1] * inches_per_unit, w / 2 * 0.95)
  # a turned label reaches up and down instead
  turned <- ob_label("A long label at the edge", center = ob_point(0, 0), angle = 90)
  rt <- ranges(ggdiagram() + ob_point(c(-2, 2), c(0, 0.2)) + turned)
  expect_lt(rt$y[1], -0.5)
  expect_gt(rt$y[2], 0.5)
  # limits the user sets are kept
  rl <- ranges(suppressMessages(
    ggdiagram() + pts + lab + ggplot2::coord_equal(xlim = c(0, 2), expand = FALSE))
  )
  expect_equal(rl$x, c(0, 2))
})

# text_width and halign ----
long_text <- "Send the *revised* form to the **review** committee"

# The box (mm) drawn for the label of the first layer, how many mm a plot
# unit is, and the panel's height, on a pdf device
drawn_label <- function(p, w = 6, h = 4, layer = 1) {
  grDevices::pdf(NULL, width = w, height = h)
  withr::defer(grDevices::dev.off())
  b <- ggplot2::ggplot_build(p)
  pp <- b$layout$panel_params[[1]]
  panel <- (c(w, h) * 25.4) - 2 * 5.5 / ggplot2::.pt
  mm <- min(panel[1] / diff(pp$x.range), panel[2] / diff(pp$y.range))
  grid::pushViewport(grid::viewport(
    width = grid::unit(mm * diff(pp$x.range), "mm"),
    height = grid::unit(mm * diff(pp$y.range), "mm")
  ))
  g <- ggplot2::layer_grob(p, layer)[[1]]
  list(
    w = grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
    h = grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE),
    mm = mm,
    x = pp$x.range,
    y = pp$y.range
  )
}

test_that("text_width and halign are label styles", {
  l <- ob_label(long_text, text_width = 2, halign = 0)
  expect_equal(l@text_width, 2)
  expect_equal(l@halign, 0)
  expect_equal(l@tibble$text_width, 2)
  expect_equal(l@style@text_width, 2)
  expect_equal(ob_label("a", halign = "right")@halign, "right")
  # from a style, a preset, and a shape's label
  st <- ob_style(text_width = 2, halign = 1)
  expect_equal(ob_label("a", style = st)@text_width, 2)
  expect_equal(ob_label("a", style = st, halign = 0)@halign, 0)
  note <- redefault(ob_label, text_width = 3)
  expect_equal(note("a")@text_width, 3)
  r <- ob_rectangle(label = l)
  expect_equal(r@label@text_width, 2)
  expect_equal(r[1]@label@text_width, 2)
  # not set by default, and kept apart when labels are bound
  expect_length(ob_label("a")@text_width, 0)
  b <- bind(c(l, ob_label("b")))
  expect_equal(b@text_width, c(2, NA))
  expect_equal(b[1]@text_width, 2)
  expect_length(b[2]@text_width, 0)
  expect_error(ob_label("a", text_width = 0), "must be positive")
  expect_error(ob_label("a", halign = 2), "must be numbers from 0 to 1")
  expect_error(ob_label("a", halign = "top"), "must be numbers from 0 to 1")
})

test_that("rescale() rescales text_width", {
  l <- ob_label("a", text_width = 2)
  expect_equal(rescale(l, 3)@text_width, 6)
  expect_length(rescale(ob_label("a"), 3)@text_width, 0)
  expect_equal(rescale(ob_circle(label = l), 3)@label@text_width, 6)
  expect_equal(rescale(ob_rectangle(label = l), 0.5)@label@text_width, 1)
})

test_that("text wraps to text_width in plot units, with padding around it", {
  skip_on_cran()
  pt <- 25.4 / 72.27
  pad <- ggplot2::margin(1, 5, 2, 7)
  none <- ggplot2::margin(0, 0, 0, 0)
  size <- ob_point(c(-3, 3), 0)
  at <- function(width, ...) {
    drawn_label(ggdiagram() + size + ob_label(
      long_text,
      text_width = width,
      label.padding = pad,
      label.margin = none,
      ...
    ), layer = 2)
  }
  a <- at(2)
  expect_equal(a$w, 2 * a$mm + 12 * pt)
  # as tall as the same text broken by hand, however it is aligned or turned
  by_hand <- gridtext::richtext_grob(
    "Send the *revised*<br>form to the<br>**review**<br>committee",
    gp = grid::gpar(fontsize = 11, fontfamily = "sans", lineheight = 1.2)
  )
  line <- gridtext::richtext_grob(
    "Send",
    gp = grid::gpar(fontsize = 11, fontfamily = "sans", lineheight = 1.2)
  )
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  tall <- \(g) grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
  step <- (tall(by_hand) - tall(line)) / 3
  lines <- \(b) (b$h - 3 * pt - tall(line)) / step + 1
  # a whole number of lines, and more of them when narrower
  expect_equal(lines(a), round(lines(a)), tolerance = 1e-6)
  expect_gt(lines(a), 1)
  expect_gt(lines(at(1)), lines(a))
  expect_equal(lines(at(6)), 1, tolerance = 1e-6)
  expect_equal(at(2, halign = 0)$h, a$h)
  expect_equal(at(2, angle = 30)$h, a$h)
})

test_that("only labels with text_width or halign leave ggtext's geom", {
  geom_of <- \(l) class(as.geom(l)[[1]]$geom)[1]
  expect_equal(geom_of(ob_label("a")), "GeomRichText")
  expect_equal(geom_of(ob_label("a", halign = 0)), "GeomLabelText")
  expect_equal(geom_of(ob_label("a", text_width = 1)), "GeomLabelText")
  # the font set by ggdiagram() applies to it
  p <- ggdiagram(font_size = 16) + ob_label("a", text_width = 1)
  expect_equal(ggplot2::layer_data(p)$size * ggplot2::.pt, 16)
  ggdiagram()
})

test_that("halign aligns lines, and follows hjust when not set", {
  skip_on_cran()
  halign_of <- function(l) {
    seen <- NULL
    testthat::local_mocked_bindings(
      wrapped_label_grob = \(..., halign) {
        seen <<- halign
        grid::nullGrob()
      },
      .package = "ggdiagram"
    )
    grDevices::pdf(NULL)
    withr::defer(grDevices::dev.off())
    ggplot2::layer_grob(ggplot2::ggplot() + l)
    seen
  }
  w <- \(...) ob_label(long_text, text_width = 2, ...)
  expect_equal(halign_of(w()), 0.5)
  expect_equal(halign_of(w(halign = "left")), 0)
  expect_equal(halign_of(w(halign = 1)), 1)
  expect_equal(halign_of(w(hjust = 0)), 0)
  expect_equal(halign_of(w(hjust = 0, halign = 1)), 1)
  expect_equal(halign_of(w(polar_just = 0)), 0)
})

test_that("ggdiagram() makes room for wrapped text", {
  skip_on_cran()
  # alone, a wrapped label fills the panel's width or height, but no more
  l <- ob_label(paste(long_text, long_text), text_width = 3)
  b <- drawn_label(ggdiagram() + l)
  expect_equal(b$w / b$mm, 3, tolerance = 0.05)
  expect_lt(b$w, diff(b$x) * b$mm)
  expect_lt(b$h, diff(b$y) * b$mm)
  # at the top edge of other objects, its real height is kept clear
  p <- ggdiagram() + ob_rectangle(width = 6, height = 1) +
    ob_label(paste(long_text, long_text), ob_point(0, 0.5), text_width = 1.5, vjust = 0)
  b <- drawn_label(p, layer = 2)
  expect_gte(b$y[2] + 1e-3, 0.5 + b$h / b$mm)
  # text too long for the figure keeps its width rather than shrinking away
  many <- ob_label(strrep(paste0(long_text, " "), 20), text_width = 3)
  b <- drawn_label(ggdiagram() + many, w = 3, h = 2)
  expect_lt(diff(b$x), 4)
  expect_gt(b$h, diff(b$y) * b$mm)
})

# units of padding and margins ----
test_that("label.padding and label.margin keep their units", {
  pad <- \(m) ob_label("a", label.padding = m)@tibble$label.padding[[1]]
  mm <- ggplot2::margin(1, 5, 2, 7, "mm")
  expect_equal(grid::unitType(pad(mm)), rep("mm", 4))
  expect_equal(as.numeric(pad(mm)), c(1, 5, 2, 7))
  expect_equal(as.character(pad(grid::unit(c(1, 2), "mm"))), c("1mm", "2mm", "1mm", "2mm"))
  expect_equal(as.character(pad(grid::unit(1, "lines"))), rep("1lines", 4))
  # a number is in points
  expect_equal(as.character(pad(3)), rep("3points", 4))
  # sides in several units
  mixed <- grid::unit(1:4, c("mm", "pt", "mm", "pt"))
  expect_equal(as.character(pad(mixed)), as.character(mixed))
  l <- ob_label("a", label.margin = mm)
  expect_equal(as.numeric(l@tibble$label.margin[[1]]), c(1, 5, 2, 7))
  expect_equal(as.numeric(ob_style(label.padding = mm)@label.padding[[1]]), c(1, 5, 2, 7))
  # as drawn: 12 mm wider than with no padding
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  width <- function(m) {
    p <- ggplot2::ggplot() + ob_label("a", label.padding = m)
    grid::convertWidth(grid::grobWidth(ggplot2::layer_grob(p)[[1]]), "mm", valueOnly = TRUE)
  }
  expect_equal(width(mm) - width(0), 12, tolerance = 1e-6)
})

test_that("padding of text along a curve is converted to points", {
  expect_equal(margin_points(grid::unit(c(2, 9), "pt")), 2)
  expect_equal(margin_points(grid::unit(25.4, "mm")), 72.27)
  expect_equal(margin_points(grid::unit(1, "inches")), 72.27)
  expect_equal(margin_points(grid::unit(1, "lines")), 14.4)
  a <- ob_arc(
    end = 180,
    label = ob_label("a", label.padding = grid::unit(25.4, "mm")),
    label_sloped = TRUE
  )
  layers <- (ggplot2::ggplot() + a)$layers
  pads <- purrr::compact(purrr::map(layers, \(l) l$geom_params$label.padding))
  expect_equal(as.numeric(pads[[1]]), 72.27 / 96)
})

# other arguments ----
test_that("ob_label() uses its `...`", {
  expect_equal(ob_label("a", colour = "red")@color, "red")
  expect_equal(ob_label("a", label.colour = "blue")@label.color, "blue")
  expect_equal(ob_label("a", text.colour = "blue")@text.color, "blue")
  expect_warning(ob_label("a", hjst = 0), "Ignored `hjst`: not an argument of `ob_label()`", fixed = TRUE)
  expect_no_warning(ob_label("a", hjust = 0, position = 0.3, spacing = 1))
  # a default label from redefault()
  hi <- redefault(ob_label, label = "hi")
  expect_equal(hi()@label, "hi")
  expect_equal(hi("a")@label, "a")
  expect_equal(ob_label()@label, "(0,0)")
})

# text_width = Inf ----
# the width of the box a label with `text_width = Inf` gets in a shape
fitted_width <- function(shape, center = shape@center, ...) {
  shape@label <- ob_label(long_text, center, text_width = Inf, ...)
  layers <- (ggplot2::ggplot() + shape)$layers
  unlist(unname(purrr::map(layers, \(l) l$geom_params$box_width)))
}

test_that("text_width = Inf is the room inside the shape", {
  skip_on_cran()
  r <- ob_rectangle(ob_point(1, 2), width = 3, height = 2)
  expect_equal(fitted_width(r), 3)
  # text turned with its rectangle, and across it
  expect_equal(fitted_width(rotate(r, 30), angle = 30), 3)
  expect_equal(fitted_width(r, angle = 90), 2)
  # the square inside a circle, and the same for an ellipse
  expect_equal(fitted_width(ob_circle(radius = 2)), 2 * sqrt(2), tolerance = 1e-3)
  e <- ob_ellipse(a = 2, b = 1)
  expect_equal(fitted_width(e), 2 * sqrt(2), tolerance = 1e-3)
  expect_equal(fitted_width(e, angle = 90), sqrt(2), tolerance = 1e-3)
  # a parallelogram's sides lean in by cot(60) over sqrt(0.5) of its height
  expect_equal(
    fitted_width(ob_parallelogram(width = 3, height = 1)),
    3 - sqrt(0.5) / sqrt(3)
  )
  expect_equal(fitted_width(ob_cylinder(width = 2, height = 2)), 2, tolerance = 1e-6)
  # a callout's body, wherever its pointer is
  for (tip in list(ob_point(0, -3), ob_point(4, 0))) {
    expect_equal(fitted_width(ob_callout(width = 2, height = 1, pointer = tip)), 2)
  }
  # the other closed shapes have room, inside their extent
  for (s in list(ob_ngon(n = 6), ob_star(), ob_reuleaux(), ob_intercept(),
    ob_block_arrow(), ob_cloud())) {
    w <- fitted_width(s)
    expect_gt(w, 0)
    expect_lt(w, 3)
  }
  # a Reuleaux triangle pointing up: its sides are arcs of radius sqrt(3)
  # about the opposite corners
  rl <- ob_reuleaux(n = 3, radius = 1, angle = 90)
  w <- fitted_width(rl)
  h <- sqrt(0.5) * (sqrt(3) - 1)
  side <- \(y) sqrt(3 - (y + 0.5)^2) - sqrt(3) / 2
  expect_equal(w / 2, min(side(h), side(-h)), tolerance = 1e-3)
  expect_equal(fitted_width(bind(c(rl, nudge(rl, 5, 0))), ob_point(c(0, 5), 0)), c(w, w))
  pg <- ob_polygon(ob_point(c(0, 3, 3, 0), c(0, 0, 2, 2)))
  expect_equal(fitted_width(pg, ob_point(1.5, 1)), 3)
})

test_that("text_width = Inf depends on where the label is in its shape", {
  skip_on_cran()
  r <- ob_rectangle(width = 3, height = 2)
  # nearer one side, a centered box is narrower
  expect_equal(fitted_width(r, ob_point(1, 0)), 1)
  # text starting at the left side, or hanging from the top, has it all
  expect_equal(fitted_width(r, r@west, hjust = 0), 3, tolerance = 1e-5)
  expect_equal(fitted_width(r, r@east, hjust = 1), 3, tolerance = 1e-5)
  expect_equal(fitted_width(r, r@north, vjust = 1), 3)
  # outside the shape, on its own, or on a segment, it is not wrapped
  expect_null(fitted_width(r, ob_point(0, 5)))
  expect_null(fitted_width(r, ob_point(5, 0)))
  geom_of <- \(x) class(as.geom(x)[[1]]$geom)[1]
  expect_equal(geom_of(ob_label("a", text_width = Inf)), "GeomRichText")
  s <- ob_segment(ob_point(), ob_point(1, 1), label = ob_label("a", text_width = Inf))
  expect_no_error(ggplot2::ggplot_build(ggplot2::ggplot() + s))
})

test_that("text_width = Inf follows each shape as it is when drawn", {
  skip_on_cran()
  r <- ob_rectangle(
    ob_point(c(0, 5, 10), 0),
    width = c(3, 1.5, 2),
    height = 2,
    label = ob_label(long_text, text_width = Inf)
  )
  widths <- \(x) unlist(unname(purrr::map((ggplot2::ggplot() + x)$layers, \(l) l$geom_params$box_width)))
  expect_equal(widths(r), c(3, 1.5, 2))
  expect_equal(widths(r[2]), 1.5)
  expect_equal(widths(rescale(r, 2)), c(6, 3, 4))
  r@width <- c(4, 4, 4)
  expect_equal(unique(widths(r)), 4)
  # beside a label with a width of its own, and one with none
  b <- bind(c(
    ob_rectangle(width = 3, height = 2, label = ob_label("a", text_width = Inf)),
    ob_rectangle(x = 5, width = 3, height = 2, label = ob_label("b", text_width = 1)),
    ob_rectangle(x = 10, width = 3, height = 2, label = "c")
  ))
  expect_equal(b@label@text_width, c(Inf, 1, NA))
  p <- (ggplot2::ggplot() + b)$layers[-1]
  expect_equal(unname(purrr::map_chr(p, \(l) class(l$geom)[1])), c("GeomLabelText", "GeomLabelText", "GeomRichText"))
})

test_that("the box of a label that fills its shape is as wide as the shape", {
  r <- ob_rectangle(
    width = 3,
    height = 2,
    label = ob_label(long_text, text_width = Inf, label.padding = ggplot2::margin(2, 9, 2, 9))
  )
  b <- drawn_label(ggdiagram() + r, layer = 2)
  expect_equal(b$w, 3 * b$mm)
  expect_gt(b$h, 0)
})

test_that("default labels show each point's own coordinates", {
  expect_identical(ob_label(center = ob_point(1:3, 4:6))@label, c("(1,4)", "(2,5)", "(3,6)"))
  expect_identical(
    ob_label(center = ob_point(c(-1, 2), c(0.5, 1.5)))@label,
    c("(\u22121,0.5)", "(2,1.5)")
  )
  expect_identical(label_object(ob_point(numeric(0), numeric(0))), character(0))
})

test_that("labels of shapes without an outline can be read", {
  skip_on_cran()
  drawn <- function(x) {
    data <- ggplot2::ggplot_build(ggdiagram() + x)@data
    unlist(lapply(data, \(d) if ("label" %in% names(d)) d$colour))
  }
  triangle <- redefault(ob_polygon, p = ob_point(c(0, 1, 0), c(0, 0, 1)))
  for (shape in list(ob_rectangle, ob_circle, ob_ngon, triangle)) {
    none <- redefault(shape, color = NA)
    expect_equal(drawn(none(label = "A")), "black")
    expect_equal(drawn(none(label = "A", fill = "#CFE1E9")), "black")
    expect_equal(drawn(none(label = "A", fill = "navy")), "white")
  }
  none <- redefault(ob_rectangle, color = NA, fill = "navy")
  # a color of its own, a white box, and a place off the shape's middle
  expect_equal(drawn(none(label = ob_label("A", color = "red"))), "red")
  expect_equal(drawn(none(label = ob_label("A"))), "black")
  expect_equal(drawn(none(label = ob_label("A", fill = NA, vjust = 0))), "black")
  # a pale fill, from its transparency, and a fill changed later
  expect_equal(drawn(none(label = "A", alpha = 0.1)), "black")
  later <- none(label = "A")
  later@fill <- "white"
  expect_equal(drawn(later), "black")
  # an outline gives its color, as before
  expect_equal(drawn(none(label = "A", color = "red")), "red")
  # several, made at once and bound
  x <- c(0, 5)
  expect_equal(drawn(none(x = x, y = 0, label = c("A", "B"), color = c(NA, "red"))), c("white", "red"))
  two <- bind(c(none(label = "A"), none(x = 5, label = "B", color = "red")))
  expect_equal(drawn(two), c("white", "red"))
})

test_that("labels of lines are dark or light enough to read", {
  # no change if the color can be read, is missing, or cannot be seen
  keep <- c("#a41e35", "black", NA, "transparent")
  expect_identical(readable_color(keep, rep("white", 4)), keep)
  # or if what is behind it is not known
  expect_identical(readable_color(rep("gold", 3), c(NA, "transparent", "#FFFFFF80")), rep("gold", 3))
  # darker on light, lighter on dark, and just enough
  light <- c("gray75", "gold", "skyblue", "orange", "white", "#FF000040")
  on_white <- readable_color(light, rep("white", 6))
  ratio <- mapply(contrast_ratio, on_white, "white")
  expect_true(all(ratio >= 4.5 & ratio < 4.7))
  on_dark <- readable_color(c("navy", "#a41e35", "gray30"), rep("#1B1B1B", 3))
  ratio <- mapply(contrast_ratio, on_dark, "#1B1B1B")
  expect_true(all(ratio >= 4.5 & ratio < 4.7))
  # with about the same hue (in degrees)
  hue <- \(x) unname(farver::decode_colour(x, to = "oklch")[, "h"])
  expect_lt(max(abs(hue(on_white[2:4]) - hue(light[2:4]))), 15)
  # on any color, something can be read
  shades <- grDevices::hcl(h = seq(0, 330, 30), c = 60, l = rep(seq(10, 90, 20), each = 12))
  all_pairs <- readable_color(rev(shades), shades)
  expect_true(all(mapply(contrast_ratio, all_pairs, shades) >= 4.5))
})

test_that("the label of a light line is darker than the line", {
  skip_on_cran()
  a <- ob_point(0, 0)
  b <- ob_point(4, 0)
  dark <- readable_color("gold", "white")
  expect_false(dark == "gold")
  s <- ob_segment(a, b, color = "gold", label = ob_label("a"))
  expect_identical(s@color, "gold")
  expect_identical(s@label@color, dark)
  expect_identical(connect(a, b, color = "gold", label = ob_label("a"))@label@color, dark)
  expect_identical(ob_arc(end = 90, color = "gold", label = "a")@label@color, dark)
  expect_identical(ob_bezier(ob_point(0:2, c(0, 1, 0)), color = "gold", label = "a")@label@color, dark)
  expect_identical(ob_path(ob_point(0:2, c(0, 1, 0)), color = "gold", label = "a")@label@color, dark)
  # by the fill of the label
  with_label <- \(...) ob_segment(a, b, color = "gold", label = ob_label("a", ...))@label@color
  expect_identical(with_label(fill = "black"), "gold")
  expect_identical(with_label(fill = NA), "gold")
  # text beside a segment has no box: its color waits for the plot
  expect_identical(ob_segment(a, b, color = "gold", label = "a", label_sloped = TRUE)@label@color, "gold")
  # a color of its own is kept
  expect_identical(with_label(color = "yellow"), "yellow")
  # each of several, and at its place on a gradient
  s <- ob_segment(a, ob_point(4, 1:3), color = c("gold", "black", "skyblue"), label = ob_label(c("a", "b", "c")))
  expect_identical(s@label@color, c(dark, "black", readable_color("skyblue", "white")))
  s <- ob_segment(a, b, gradient = c("#a41e35", "gold", "#1f77b4"), label = ob_label("a", position = 0.5))
  expect_identical(s@label@color, dark)
  # in a path diagram, when a path or its label is restyled
  dg <- ob_path_diagram("F =~ .7*x1 + .8*x2")
  faded <- restyle(dg, "loadings", color = "gold")
  expect_identical(faded@paths["F =~ x1"]@label@color, dark)
  expect_identical(faded@paths["F =~ x1"]@color, "gold")
  own <- restyle(faded, "loading labels", color = "yellow")
  expect_identical(own@paths["F =~ x1"]@label@color, "yellow")
  expect_identical(restyle(faded, "loading labels", fill = "black")@paths["F =~ x1"]@label@color, "gold")
})

test_that("labels of lines with no box can be read on what is behind them", {
  skip_on_cran()
  # the color of the last layer that has labels
  drawn <- function(..., plot = ggdiagram()) {
    d <- ggplot2::ggplot_build(Reduce(`+`, list(...), plot))@data
    d <- Filter(\(d) "label" %in% names(d), d)
    unique(as.character(d[[length(d)]]$colour))
  }
  line <- \(..., color = "gold") ob_segment(ob_point(0, 0), ob_point(4, 0), label = "beside", color = color, ...)
  on_white <- readable_color("gold", "white")
  expect_identical(drawn(line()), on_white)
  # by the background of the panel, or of the plot
  black <- ggplot2::element_rect(fill = "black")
  expect_identical(drawn(line(), ggplot2::theme(panel.background = black)), "gold")
  expect_identical(drawn(line(), ggplot2::theme(plot.background = black)), "gold")
  expect_identical(drawn(line(color = "navy"), ggplot2::theme(plot.background = black)), readable_color("navy", "black"))
  # by the last filled shape that it is on
  at <- ob_point(2, 0)
  for (shape in list(ob_circle, ob_ellipse, ob_rectangle, ob_ngon)) {
    expect_identical(drawn(shape(at, fill = "navy"), line()), "gold")
    expect_identical(drawn(shape(ob_point(2, 9), fill = "navy"), line()), on_white)
    expect_identical(drawn(shape(at, fill = NA), line()), on_white)
  }
  big <- ob_rectangle(at, width = 9, height = 9, fill = "navy")
  expect_identical(drawn(big, ob_circle(at, fill = "white"), line()), on_white)
  # a shape drawn after it is not behind it, and the page is seen through one
  # that is not opaque
  expect_identical(drawn(line(), ob_rectangle(at, fill = "navy")), on_white)
  expect_identical(
    drawn(ob_rectangle(at, fill = "navy", alpha = 0.5), line()),
    readable_color("gold", color_over("#0000807F", "white"))
  )
  # all kinds of lines, level and along the curve
  bare <- ob_label("a", fill = NA)
  p <- ob_point(0:2, c(0, 1, 0))
  for (f in list(ob_path, ob_bezier)) {
    for (sloped in c(TRUE, FALSE)) {
      expect_identical(drawn(f(p, color = "gold", label = bare, label_sloped = sloped)), on_white)
    }
  }
  for (sloped in c(TRUE, FALSE)) {
    expect_identical(drawn(ob_arc(end = 90, color = "gold", label = bare, label_sloped = sloped)), on_white)
  }
  # a color of its own is kept, and so is that of a label with a box
  own <- \(...) ob_segment(ob_point(0, 0), ob_point(4, 0), color = "gold", label = ob_label("a", ...))
  expect_identical(drawn(own(color = "yellow", fill = NA)), "yellow")
  expect_identical(drawn(own(fill = "black")), "gold")
  # without the coord of ggdiagram()
  expect_identical(drawn(line(), plot = ggplot2::ggplot()), readable_color("gold", page_color(ggplot2::theme_gray())))
  # it is what the plot draws that changes, not the object
  expect_identical(line()@label@color, "gold")
})

test_that("the boxes of labels on lines match what is behind them", {
  skip_on_cran()
  # the colors of the box and text of the last layer that has labels
  drawn <- function(..., plot = ggdiagram()) {
    d <- ggplot2::ggplot_build(Reduce(`+`, list(...), plot))@data
    d <- Filter(\(d) "label" %in% names(d), d)
    d <- d[[length(d)]]
    unique(c(as.character(d$fill), as.character(d$colour)))
  }
  hex <- \(x) color_over(NA, x) |> grDevices::col2rgb() |> t() |> grDevices::rgb(maxColorValue = 255)
  page <- \(fill) ggplot2::theme(plot.background = ggplot2::element_rect(fill = fill))
  line <- \(label = "a", ...) ob_segment(ob_point(0, 0), ob_point(4, 0), label = label, color = "gold", ...)
  on_white <- readable_color("gold", "white")
  expect_identical(drawn(line()), c("white", on_white))
  expect_identical(drawn(line(), page("black")), c("black", "gold"))
  # shapes, from the lowest to the highest
  at <- ob_point(2, 0)
  navy <- ob_rectangle(at, width = 6, height = 6, fill = "navy")
  expect_identical(drawn(navy, line()), c(hex("navy"), "gold"))
  half <- ob_circle(at, fill = "white", alpha = 0.5)
  expect_identical(drawn(navy, half, line())[1], color_over("#FFFFFF7F", "navy"))
  # a fill that is given is kept, white too
  for (fill in c("white", "pink")) {
    expect_identical(drawn(line(ob_label("a", fill = fill)), page("black"))[1], fill)
  }
  s <- line()
  s@label@fill <- "white"
  expect_identical(drawn(s, page("black"))[1], "white")
  # a color that is given is kept, on white if it could not be read
  own <- \(color) line(ob_label("a", color = color))
  expect_identical(drawn(own("black"), page("black")), c("white", "black"))
  expect_identical(drawn(own("yellow"), page("black")), c("black", "yellow"))
  expect_identical(drawn(own("black"), page("pink")), c("pink", "black"))
  # all kinds of lines, with labels that are level or not, and no color
  p <- ob_point(0:2, c(0, 1, 0))
  for (sloped in c(TRUE, FALSE)) {
    for (o in list(
      ob_path(p, label = "a", label_sloped = sloped),
      ob_bezier(p, label = "a", label_sloped = sloped),
      ob_arc(end = 90, label = "a", label_sloped = sloped),
      connect(ob_circle(), ob_circle(ob_point(5, 5)), label = ob_label("a"), label_sloped = sloped)
    )) {
      expect_identical(drawn(o, page("pink")), c("pink", "black"))
    }
  }
  # each label of a set by its own place
  two <- ob_segment(ob_point(0, c(0, 9)), ob_point(4, c(0, 9)), label = c("a", "b"))
  expect_setequal(drawn(navy, two), c(hex("navy"), "white", readable_color("black", hex("navy")), "black"))
})

# valign ----

test_that("valign is a label style", {
  l <- ob_label(c("a", "b"), ob_point(1:2, 0), valign = c("top", "bottom"))
  expect_equal(l@valign, c("top", "bottom"))
  expect_equal(l[2]@valign, "bottom")
  expect_equal(ob_label("a", style = ob_style(valign = 1))@valign, 1)
  expect_equal(ob_label("a", style = ob_style(valign = 1), valign = 0)@valign, 0)
  expect_error(ob_label("a", valign = 2), "must be numbers from 0 to 1")
  expect_error(ob_label("a", valign = "left"), "must be numbers from 0 to 1")
})

test_that("a label moves up until its shape is in the way", {
  square <- cbind(c(1, -1, -1, 1), c(1, 1, -1, -1))
  shift <- \(...) label_valign_shift(square, 1, 0.4, ...)
  expect_equal(shift(valign = 1), 0.8)
  expect_equal(shift(valign = 0), -0.8)
  expect_equal(shift(valign = 0.75), 0.4)
  expect_equal(shift(valign = 0.5), 0)
  # as wide as the shape, or wider
  expect_equal(label_valign_shift(square, 2, 0.4, valign = 1), 0.8)
  expect_equal(label_valign_shift(square, 3, 0.4, valign = 1), 0.8)
  # no room to move
  expect_equal(label_valign_shift(square, 1, 3, valign = 1), 0)
  # in a circle, the corners of the box meet the outline
  t <- seq(0, 2 * pi, length.out = 721)[-1]
  up <- label_valign_shift(cbind(cos(t), sin(t)), 1.2, 0.4, valign = 1)
  expect_equal(up + 0.2, 0.8, tolerance = 1e-3)
  # text that starts at the label's point has another part of the circle
  up <- label_valign_shift(cbind(cos(t), sin(t)), 0.6, 0.4, hjust = 0, valign = 1)
  expect_equal(up + 0.2, 0.8, tolerance = 1e-3)
})

test_that("valign puts text at the top or bottom of its shape", {
  skip_on_cran()
  # the edges of a label's box, in plot units from the middle of its shape,
  # as it is drawn (4 plot units wide and high in 4 inches)
  box_of <- function(shape) {
    p <- ggdiagram() + shape +
      ggplot2::coord_equal(xlim = c(-2, 2), ylim = c(-2, 2), expand = FALSE) +
      ggplot2::theme_void()
    f <- withr::local_tempfile(fileext = ".pdf")
    grDevices::pdf(f, 4, 4)
    withr::defer(grDevices::dev.off())
    xy <- read_diagram(p, 4, 4)[[1]]$labels[[1]]$xy
    range(xy[, 2]) / 25.4 - 2
  }
  box <- redefault(ob_rectangle, width = 3, height = 2)
  margin <- 3 / 72
  top <- box_of(box(label = ob_label("a", valign = "top")))
  bottom <- box_of(box(label = ob_label("a", valign = "bottom")))
  middle <- box_of(box(label = ob_label("a")))
  expect_equal(top[2], 1 - margin, tolerance = 0.01)
  expect_equal(bottom[1], -1 + margin, tolerance = 0.01)
  expect_equal(diff(top), diff(middle), tolerance = 1e-6)
  expect_equal(box_of(box(label = ob_label("a", valign = "middle"))), middle)
  # headings line up, however long the text is
  long <- paste(rep("word", 20), collapse = " ")
  filled <- box_of(box(label = ob_label(long, valign = "top", text_width = Inf)))
  expect_equal(filled[2], top[2], tolerance = 1e-6)
  expect_lt(filled[1], top[1] - 0.1)
  # lower in a circle than in a square
  round <- box_of(ob_circle(radius = 1, label = ob_label("word", valign = "top")))
  expect_lt(round[2], top[2])
  expect_gt(round[2], 0.5)
})

test_that("valign has no effect on labels that are not in a shape", {
  geom_of <- \(x) class(as.geom(x)[[1]]$geom)[1]
  expect_equal(geom_of(ob_label("a", valign = "top")), "GeomRichText")
})

test_that("text at the top of a shape is still checked for fit", {
  skip_on_cran()
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f, 3, 3)
  withr::defer(grDevices::dev.off())
  long <- paste(rep("word", 15), collapse = " ")
  draw <- \(h) print(
    ggdiagram(font_size = 14) +
      ob_rectangle(
        width = 3,
        height = h,
        label = ob_label(long, valign = "top", text_width = Inf)
      )
  )
  expect_warning(draw(0.5), class = "ggdiagram_label_overflow")
  expect_no_warning(draw(6), class = "ggdiagram_label_overflow")
})

test_that("valign sets where text goes in boxes that share a height", {
  l <- ob_label(
    c("a<br>b<br>c", "d", "e"), ob_point(1:3, 0),
    same_height = TRUE, valign = c("middle", "top", "bottom")
  )
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  withr::defer(grDevices::dev.off())
  p <- label_share_size(get_tibble_defaults(l))$label.padding
  pt <- \(u) grid::convertHeight(u[c(1, 3)], "pt", valueOnly = TRUE)
  top <- pt(p[[2]])
  bottom <- pt(p[[3]])
  expect_lt(top[1], top[2])
  expect_equal(rev(bottom), top)
})

# center of a shape's label ----

test_that("a shape warns when its label has another center", {
  skip_on_cran()
  p <- ob_point(1, 1)
  shapes <- list(
    ob_block_arrow, ob_callout, ob_circle, ob_cloud, ob_cylinder, ob_ellipse,
    ob_intercept, ob_ngon, ob_rectangle, ob_reuleaux, ob_star, ob_trapezoid
  )
  for (f in shapes) {
    expect_warning(
      s <- f(ob_point(3, 0), label = ob_label("a", center = p)),
      class = "ggdiagram_label_center"
    )
    expect_equal(s@label@center@xy, s@center@xy)
    expect_no_warning(f(ob_point(3, 0), label = ob_label("a")))
    expect_no_warning(f(p, label = ob_label("a", center = p)))
  }
  # one warning for many labels
  expect_warning(
    ob_circle(ob_point(1:3, 0), label = ob_label(1:3, ob_point(1:3, 1))),
    class = "ggdiagram_label_center"
  )
  expect_no_warning(
    ob_circle(ob_point(1:3, 0), label = ob_label(1:3, ob_point(1:3, 0)))
  )
  expect_no_warning(ob_circle(p, label = ob_label(1:3, p)))
})

test_that("shapes that keep a label's center do not warn", {
  p <- ob_point(1, 1)
  corners <- ob_point(c(0, 3, 0), c(0, 0, 3))
  l <- ob_label("a", center = p)
  expect_no_warning({
    kept <- list(
      ob_arc(end = 90, label = l),
      ob_wedge(end = 90, label = l),
      ob_segment(ob_point(0, 0), ob_point(3, 3), label = l),
      ob_polygon(corners, label = l)
    )
  })
  for (k in kept) {
    expect_equal(k@label@center@xy, p@xy)
  }
})

test_that("moving, copying, and cutting shapes gives no warning of centers", {
  s <- ob_rectangle(ob_point(2, 2), label = "a")
  s@label@center <- ob_point(2.2, 2.2)
  a <- ob_arc(ob_point(1, 1), end = 90, label = "b")
  expect_no_warning({
    nudge(s, 1, 1)
    rotate(s, 30)
    rescale(s, 2)
    reflect(s)
    stretch(s, 2, 1)
    ob_array(s, 3)
    bind(c(s, s))[2]
    place(s, ob_point(0, 0), "right")
    a@circle
    intersection(a, ob_line(intercept = 1.5))
  })
  expect_equal(a@circle@label@center@xy, a@center@xy)
})

# labels set later ----

shape_makers <- function() {
  p <- ob_point(3, 3)
  corners <- ob_point(c(1, 2, 3), c(1, 3, 1))
  centered <- list(
    block_arrow = ob_block_arrow, callout = ob_callout, circle = ob_circle,
    cloud = ob_cloud, cylinder = ob_cylinder, ellipse = ob_ellipse,
    intercept = ob_intercept, ngon = ob_ngon, rectangle = ob_rectangle,
    reuleaux = ob_reuleaux, star = ob_star, trapezoid = ob_trapezoid
  )
  c(
    purrr::map(centered, \(f) \(...) f(p, color = "navy", ...)),
    list(
      turned = \(...) ob_rectangle(p, angle = 30, ...),
      arc = \(...) ob_arc(p, end = 90, color = "navy", ...),
      wedge = \(...) ob_wedge(p, end = 90, fill = "navy", ...),
      segment = \(...) ob_segment(ob_point(1, 1), p, color = "navy", ...),
      level = \(...) ob_segment(ob_point(1, 1), p, label_sloped = FALSE, ...),
      bezier = \(...) ob_bezier(corners, color = "navy", ...),
      path = \(...) ob_path(corners, color = "navy", ...),
      polygon = \(...) ob_polygon(corners, fill = "navy", ...),
      brace = \(...) ob_brace(ob_point(1, 1), p, ...),
      fun = \(...) ob_function(\(x) x^2, xlim = c(1, 3), color = "navy", ...),
      three = \(...) ob_circle(ob_point(1:3, 1), ...)
    )
  )
}

test_that("a label set later is like one given when the shape is made", {
  skip_on_cran()
  labels <- list(
    "a", "longer text", 1.5, ob_label("a"), ob_label("a", color = "red"),
    ob_label("a", position = 0.25), ob_label(c("a", "b"))[2]
  )
  makers <- shape_makers()
  for (nm in names(makers)) {
    for (l in labels) {
      later <- makers[[nm]]()
      later@label <- l
      expect_equal(later@label@tibble, makers[[nm]](label = l)@label@tibble, info = nm)
      # and when it replaces another
      other <- makers[[nm]](label = "other")
      other@label <- l
      expect_equal(other@label@tibble, later@label@tibble, info = nm)
    }
  }
})

test_that("a label set later keeps a center of its own", {
  skip_on_cran()
  makers <- shape_makers()
  for (nm in setdiff(names(makers), "three")) {
    for (p in list(ob_point(5, 6), ob_point(0, 0))) {
      s <- makers[[nm]]()
      expect_no_warning(s@label <- ob_label("a", center = p))
      expect_equal(s@label@center@xy, p@xy, info = nm)
    }
  }
})

test_that("a shape's label can be moved to (0, 0), and changed there", {
  s <- ob_circle(ob_point(3, 3), label = ob_label("a"))
  s@label@center <- ob_point(0, 0)
  s@label@color <- "red"
  s@label@label <- "b"
  expect_equal(s@label@center@xy, ob_point(0, 0)@xy)
  expect_equal(nudge(s, 1, 0)@label@center@xy, ob_point(1, 0)@xy)
  expect_equal(bind(c(s, s))[1]@label@center@xy, ob_point(0, 0)@xy)
  # changes to the label of a path keep the rest of it
  s <- ob_path(ob_point(0:2, c(0, 1, 0)), color = "navy", label = ob_label("a"))
  s@label@color <- "red"
  s@label@fill <- "white"
  expect_equal(c(s@label@color, s@label@fill), c("red", "white"))
  # a label can be moved there with its shape
  s <- nudge(ob_circle(ob_point(3, 3), label = "a"), -3, -3)
  expect_equal(s@label@center@xy, ob_point(0, 0)@xy)
  l <- nudge(ob_label("a"), 1, 1) - ob_point(1, 1)
  s <- ob_circle(ob_point(3, 3))
  s@label <- l
  expect_equal(s@label@center@xy, ob_point(0, 0)@xy)
})

test_that("labels can be taken off, and set on shapes that are not there", {
  s <- ob_star(label = "a")
  s@label <- character(0)
  expect_identical(s@label, character(0))
  none <- ob_circle(ob_point(1:2, 0))[0]
  expect_no_error(none@label <- "a")
})
