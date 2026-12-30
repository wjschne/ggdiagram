library(testthat)
library(ggdiagram)

# construction ----
test_that("ob_segment construction", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(3, 4)

  # x1, y1, x2, y2 of a segment
  ends <- function(s) c(s@p1@x, s@p1@y, s@p2@x, s@p2@y)

  expect_equal(ends(ob_segment(p1, p2)), c(0, 0, 3, 4))
  expect_equal(ends(ob_segment(x = 1, xend = 2, y = 3, yend = 5)), c(1, 3, 2, 5))
  # coordinates not given are 0
  expect_equal(ends(ob_segment(x = 1, y = 3, yend = 5)), c(1, 3, 0, 5))
  expect_equal(ends(ob_segment(xend = 1, y = 3, yend = 5)), c(0, 3, 1, 5))
  expect_equal(ends(ob_segment(x = 1, xend = 2, yend = 5)), c(1, 0, 2, 5))
  expect_equal(ends(ob_segment(x = 1, y = 3, xend = 2)), c(1, 3, 2, 0))

  # p1 as multi-point chain constructs consecutive segments
  chain <- ob_segment(ob_point(1:3, 1:3))
  expect_equal(chain@length, 2L)
  expect_equal(chain@p1@x, c(1, 2))
  expect_equal(chain@p2@x, c(2, 3))

  # labels go at the midpoint; one segment per label
  la <- ob_segment(p1, p2, label = ob_label("A"))
  expect_equal(la@label@label, "A")
  expect_equal(la@label@center@xy, ob_point(1.5, 2)@xy)
  expect_equal(ob_segment(p1, p2, label = ob_label(c("A", "B")))@length, 2L)
  expect_equal(ob_segment(p1, p2, label = "A")@label@center@xy, ob_point(1.5, 2)@xy)

  # style args
  st <- ob_segment(p1, p2, color = "red", linewidth = 2)
  expect_equal(st@color, "red")
  expect_equal(st@linewidth, 2)

  # error cases
  expect_error(
    ob_segment(),
    "`p1` must be an <ob_point> object with one or more points\\."
  )
  expect_error(
    ob_segment(p1),
    "If `p2` is missing, `p1` must be an <ob_point> object with 2 or more points\\."
  )

  # x/xend/y/yend build correct endpoints
  s_xy <- ob_segment(x = 1, y = 2, xend = 4, yend = 6, arrow_fins = arrowhead())
  expect_equal(s_xy@p1@x, 1)
  expect_equal(s_xy@p1@y, 2)
  expect_equal(s_xy@p2@x, 4)
  expect_equal(s_xy@p2@y, 6)


})

# derived values ----
test_that("ob_segment derived values", {
  # 3-4-5 right triangle
  s <- ob_segment(ob_point(0, 0), ob_point(3, 4))
  expect_equal(s@distance, 5)
  expect_equal(s@length, 1L)

  # vectorised length
  p_chain <- ob_point(1:4, 1:4)
  s_chain <- ob_segment(p_chain)
  expect_equal(s_chain@length, 3L)

  # tibble has the required columns
  tib <- s@tibble
  expect_true(all(c("x", "y", "xend", "yend") %in% names(tib)))
})

# midpoint ----
test_that("ob_segment midpoint", {
  s <- ob_segment(ob_point(0, 0), ob_point(3, 4))

  # default (position = 0.5)
  m <- s@midpoint()
  expect_equal(m@x, 1.5, tolerance = 1e-10)
  expect_equal(m@y, 2.0, tolerance = 1e-10)

  # quarter-way
  m25 <- s@midpoint(0.25)
  expect_equal(m25@x, 0.75, tolerance = 1e-10)
  expect_equal(m25@y, 1.0,  tolerance = 1e-10)

  # at endpoints
  expect_equal(s@midpoint(0)@x, 0, tolerance = 1e-10)
  expect_equal(s@midpoint(1)@x, 3, tolerance = 1e-10)

  # identical to midpoint() generic
  expect_identical(s@midpoint(), midpoint(s))
})

test_that("a label with position = NA and no center goes at the middle", {
  l <- ob_label("A")
  l@position <- NA_real_
  s <- ob_segment(ob_point(0, 0), ob_point(3, 4), label = l)
  expect_equal(s@label@center@xy, ob_point(1.5, 2)@xy)
})

# line ----
test_that("ob_segment line property", {
  # slope = -2, intercept = 3  (from (0,3) to (1,1))
  s1 <- ob_segment(ob_point(0, 3), ob_point(1, 1))
  expect_equal(s1@line@intercept, 3)
  expect_equal(s1@line@slope, -2)

  # segment through origin with slope 4/3
  s2 <- ob_segment(ob_point(0, 0), ob_point(3, 4))
  expect_equal(s2@line@slope,     4 / 3, tolerance = 1e-10)
  expect_equal(s2@line@intercept, 0,     tolerance = 1e-10)

  # horizontal segment: slope = 0
  sh <- ob_segment(ob_point(0, 2), ob_point(4, 2))
  expect_equal(sh@line@slope,     0, tolerance = 1e-10)
  expect_equal(sh@line@intercept, 2, tolerance = 1e-10)

  # line is an ob_line object
  expect_true(S7::S7_inherits(s1@line, ob_line))
})

# bounding_box ----
test_that("ob_segment bounding_box", {
  s <- ob_segment(ob_point(1, 2), ob_point(5, 4))
  bb <- s@bounding_box
  expect_true(S7::S7_inherits(bb, ob_rectangle))
  expect_equal(bb@center@x, 3, tolerance = 1e-10)
  expect_equal(bb@center@y, 3, tolerance = 1e-10)
  expect_equal(bb@width,  4, tolerance = 1e-10)
  expect_equal(bb@height, 2, tolerance = 1e-10)

  # bounding box of a horizontal segment has zero height
  sh <- ob_segment(ob_point(0, 2), ob_point(4, 2))
  expect_equal(sh@bounding_box@height, 0, tolerance = 1e-10)
})

# resect ----
test_that("ob_segment resect", {
  # horizontal segment: trim 1 unit from each end
  s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
  sr <- resect(s, 1)
  expect_equal(sr@p1@x, 1, tolerance = 1e-10)
  expect_equal(sr@p1@y, 0, tolerance = 1e-10)
  expect_equal(sr@p2@x, 3, tolerance = 1e-10)
  expect_equal(sr@p2@y, 0, tolerance = 1e-10)
  expect_equal(sr@distance, 2, tolerance = 1e-10)

  # asymmetric resect
  sr2 <- resect(s, distance = 1, distance_end = 2)
  expect_equal(sr2@p1@x, 1, tolerance = 1e-10)
  expect_equal(sr2@p2@x, 2, tolerance = 1e-10)
})

# arithmetic ----
test_that("ob_segment arithmetic", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(3, 4)
  s  <- ob_segment(p1, p2)

  # + ob_point shifts both endpoints
  s_shifted <- s + ob_point(1, 1)
  expect_equal(s_shifted@p1@x, 1, tolerance = 1e-10)
  expect_equal(s_shifted@p1@y, 1, tolerance = 1e-10)
  expect_equal(s_shifted@p2@x, 4, tolerance = 1e-10)
  expect_equal(s_shifted@p2@y, 5, tolerance = 1e-10)

  # - ob_point shifts back
  s_back <- s_shifted - ob_point(1, 1)
  expect_equal(s_back@p1@x, 0, tolerance = 1e-10)
  expect_equal(s_back@p2@x, 3, tolerance = 1e-10)

  # identity with zero-point
  expect_identical(s + ob_point(0, 0), s)

  # commutativity of +
  expect_identical(ob_point(1, 1) + s, s + ob_point(1, 1))

  # + between two segments
  # adds the ends pairwise
  s2 <- ob_segment(ob_point(1, 0), ob_point(0, 1))
  s12 <- s + s2
  expect_true(S7::S7_inherits(s12, ob_segment))
  expect_equal(s12@p1@xy, (s@p1 + s2@p1)@xy)
  expect_equal(s12@p2@xy, (s@p2 + s2@p2)@xy)
})

# nudge ----
test_that("ob_segment nudge", {
  p1 <- ob_point(0, 3)
  p2 <- ob_point(1, 1)
  p3 <- ob_point(2, 5)
  s1 <- ob_segment(p1, p2)

  expect_identical(nudge(s1, 1, 1), ob_segment(ob_point(1, 4), ob_point(2, 2)))
  expect_identical(nudge(s1, x = 1), s1 + ob_point(1, 0))
  expect_identical(nudge(s1, y = 1), s1 + ob_point(0, 1))
  expect_identical(nudge(s1), s1)
  expect_identical(nudge(s1, p3, 1), s1 + (p3 + 1))
  expect_identical(nudge(s1, p3), s1 + p3)
  expect_identical(nudge(s1, p3), s1@nudge(p3))
})

# equality ----
test_that("ob_segment == operator", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(3, 4)
  s  <- ob_segment(p1, p2)

  expect_identical(`==`(s, s), TRUE)
  expect_identical(`==`(s, ob_segment(p1, ob_point(3, 5))), FALSE)
  expect_identical(`==`(s, ob_segment(ob_point(1, 0), p2)), FALSE)
})

# style ----
test_that("ob_segment style", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(3, 4)
  s  <- ob_segment(p1, p2)

  s@style <- ob_style(color = "red", linewidth = 2)
  expect_equal(s@color, "red")
  expect_equal(s@linewidth, 2)

  # style at construction
  s2 <- ob_segment(p1, p2, color = "blue", alpha = 0.5)
  expect_equal(s2@color, "blue")
  expect_equal(s2@alpha, 0.5)
})

# geom and aesthetics ----
test_that("ob_segment geom and aesthetics", {
  s  <- ob_segment(ob_point(0, 0), ob_point(3, 4))
  sl <- ob_segment(ob_point(0, 0), ob_point(3, 4), label = ob_label("A"))

  # drawn from (0, 0) to (3, 4), with geom() and with as.geom()
  for (g in list(s@geom(), as.geom(s))) {
    built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data[[1]]
    expect_equal(c(built$x, built$y, built$xend, built$yend), c(0, 0, 3, 4))
  }
  # a label adds a second layer
  expect_length(as.geom(sl), 2)
  expect_true(S7::S7_inherits(s@aesthetics, ggdiagram:::class_aesthetics_list))
  tb <- get_tibble(s)
  expect_equal(c(tb$x, tb$y, tb$xend, tb$yend), c(0, 0, 3, 4))
  expect_equal(tb$color, "black")

  td <- get_tibble_defaults(s)
  expect_true(all(c("x", "y", "xend", "yend") %in% names(td)))
})

# print ----
test_that("ob_segment print", {
  s <- ob_segment(ob_point(0, 0), ob_point(3, 4))
  expect_output(print(s), "<ob_segment>")
  expect_output(print(s), "0 +0 +3 +4")
})

# hatch ----
test_that("ob_segment hatch", {
  skip_on_cran()
  s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
  # one mark at the midpoint, across the segment, height (0.1) long
  h <- s@hatch()
  expect_equal(unname(c(h@p1@x, h@p1@y, h@p2@x, h@p2@y)), c(2, 0.05, 2, -0.05))
  h1 <- s@hatch(k = 1)
  expect_true(S7::S7_inherits(h1, ob_segment))
  expect_equal(h1@length, 1L)

  h3 <- s@hatch(k = 3)
  expect_equal(h3@length, 3L)

  # marks `sep` apart along the segment
  h2 <- s@hatch(k = 2, sep = 0.1, height = 0.2)
  expect_equal(h2@p1@x, c(1.95, 2.05))
  # each mark is `height` long, centered on the segment, as on arcs
  expect_equal(h2@p1@y, c(0.1, 0.1))
  expect_equal(h2@p2@y, c(-0.1, -0.1))
  expect_equal(distance(h2), c(0.2, 0.2))
  a <- ob_arc(radius = 4, start = 0, end = 90)
  expect_equal(distance(a@hatch(height = 0.2)), 0.2)
})

# rotate ----
test_that("ob_segment rotate", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(1, 0)
  s  <- ob_segment(p1, p2)

  # rotate 90°: horizontal segment becomes vertical
  sr <- rotate(s, theta = degree(90))
  expect_equal(sr@p2@x, 0, tolerance = 1e-10)
  expect_equal(sr@p2@y, 1, tolerance = 1e-10)

  s45 <- rotate(s, theta = 45)
  expect_equal(s45@p1@xy, ob_point(0, 0)@xy)
  expect_equal(s45@p2@xy, ob_polar(degree(45), 1)@xy)
})

# subsetting ----
test_that("ob_segment subsetting", {
  p1 <- ob_point(0, 3)
  p2 <- ob_point(1, 1)
  p3 <- ob_point(2, 5)
  s1 <- ob_segment(p1, p2)
  s2 <- ob_segment(p2, p3, label = ob_label("A"))
  s  <- bind(c(s1, s2))
  expect_equal(s[2], s2)
  expect_equal(s[1]@p1@x, 0)
  expect_equal(s[1]@length, 1L)

  # id-based subsetting
  s_id <- ob_segment(ob_point(1:2, 1), ob_point(1:2, 2), id = c("A", "B"))
  sB   <- ob_segment(ob_point(2, 1), ob_point(2, 2), id = "B")
  expect_equal(s_id["B"], sB)
})

# label positioning ----
test_that("ob_segment set_label_x and set_label_y", {
  s <- ob_segment(
    ob_point(0, 0),
    ob_point(4, 4),
    label = ob_label("A")
  )

  # set_label_x by position
  s_lx <- s@set_label_x(position = 0.25)
  expect_equal(s_lx@label@center@x, 1, tolerance = 1e-6)

  # set_label_x by explicit x-value
  s_lx2 <- s@set_label_x(x = 2)
  expect_equal(s_lx2@label@center@x, 2, tolerance = 1e-6)

  # set_label_y by position
  s_ly <- s@set_label_y(position = 0.75)
  expect_equal(s_ly@label@center@y, 3, tolerance = 1e-6)

  # set_label_y by explicit y-value
  s_ly2 <- s@set_label_y(y = 1)
  expect_equal(s_ly2@label@center@y, 1, tolerance = 1e-6)

  # errors when no label
  s_no_label <- ob_segment(ob_point(0, 0), ob_point(4, 4))
  expect_error(s_no_label@set_label_x(), "The <ob_segment> object does not have a label\\.")
  expect_error(s_no_label@set_label_y(), "The <ob_segment> object does not have a label\\.")
})

# equation ----
test_that("ob_segment equation", {
  s <- ob_segment(ob_point(0, 0), ob_point(1, 1))
  # the equation of the segment's line, with coefficients of 1 and terms
  # of 0 left out (before, "y = 1x - 0")
  expect_identical(equation(s), "*y* = *x*")
  expect_identical(equation(s, type = "general"), "\u2212*x* + *y* = 0")
  expect_identical(equation(s, type = "parametric"), "*y* = *t*<br>*x* = *t*")
  expect_identical(equation(s), equation(s@line))
})

# str ----

test_that("str no error", {
  s <- ob_segment(ob_point(c(0, 0), c(0, 1)))
  expect_output(str(s), "ob_segment")
  expect_output(str(s), "@ p1")
  expect_output(str(s), "@ p2")
})

# default black ----
test_that("black default", {
  s <- ob_segment(ob_point(color = NA), ob_point(color = NA))
  expect_equal(s@color, "black")
  s1 <- ob_segment(ob_point(color = NA), ob_point(color = NA), color = NA)
  expect_true(is.na(s1@color))

  a <- ob_circle(color = NA, fill = "red3")
  b <- ob_circle(color = "blue", fill = NA) |>
    place(a)

  expect_equal(connect(a, b)@gradient, list(c("red3", "blue")))



})

test_that("gradient property works", {
  g <- c("white", "black")
  s <- ob_segment(ob_point(0, 0), ob_point(1, 1), gradient = g)
  expect_equal(s@gradient, list(g))
  expect_equal(s[1]@gradient, list(g))
  expect_s3_class(s@geom()[[1]]$geom, "GeomArrowSegmentGradient")
  expect_s3_class(
    ob_segment(ob_point(0, 0), ob_point(1, 1))@geom()[[1]]$geom,
    "GeomArrowSegment"
  )
  # gradient fill is applied to the arrow grob
  skip_if_not_installed("ragg")
  p <- ggdiagram() + s
  gt <- ggplot2::ggplotGrob(p)
  find_arrow <- function(x) {
    if (inherits(x, "arrow_path")) return(x)
    kids <- if (inherits(x, "gtable")) x$grobs else if (inherits(x, "gTree")) x$children else list()
    for (k in kids) {
      r <- find_arrow(k)
      if (!is.null(r)) return(r)
    }
    NULL
  }
  ap <- find_arrow(gt)
  expect_s3_class(ap, "ggdiagram_gradient_arrow")
  # the gradient is built at draw time, in npc of the arrow's bounding box
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::pushViewport(grid::viewport(
    width = grid::unit(10, "cm"),
    height = grid::unit(10, "cm"),
    xscale = c(0, 1),
    yscale = c(0, 1)
  ))
  on.exit(grid::popViewport(), add = TRUE, after = FALSE)
  ap$x <- grid::unit(c(0.1, 0.9), "native")
  ap$y <- grid::unit(c(0.2, 0.2), "native")
  drawn <- grid::makeContent(ap)
  fill <- drawn$children[[1]]$gp$fill
  expect_s3_class(fill, "GridLinearGradient")
  # fin and head lie at the left and right edges of the bounding box
  expect_lt(abs(as.numeric(fill$x1)), 0.05)
  expect_gt(as.numeric(fill$x2), 0.95)
})

test_that("gradient stops follow the length of curved paths", {
  # straight path: no remapping needed
  expect_null(path_gradient_stops(
    c(0, 1, 2),
    c(0, 0, 0),
    c("white", "black"),
    c(0, 1)
  ))
  # quarter circle: the ends run nearly perpendicular to the chord, so the
  # remapped stops change color quickly near the ends of the chord
  th <- seq(0, pi / 2, length.out = 200)
  g <- path_gradient_stops(cos(th), sin(th), c("white", "black"), c(0, 1))
  expect_equal(range(g$stops), c(0, 1))
  even <- expand_gradient(c("white", "black"), c(0, 1), n = length(g$stops))
  lum <- function(x) farver::decode_colour(x, to = "lab")[, "l"]
  # setbacks keep the ends solid: straight path from 0 to 10 with the
  # gradient running from 2 to 7
  g2 <- path_gradient_stops(
    c(0, 10),
    c(0, 0),
    c("white", "black"),
    c(0, 1),
    start = 2,
    end = 3
  )
  expect_true(all(g2$colours[g2$stops <= 0.2] == "#FFFFFF"))
  expect_true(all(g2$colours[g2$stops >= 0.7] == "#000000"))
  expect_false(any(
    g2$colours[g2$stops > 0.25 & g2$stops < 0.65] %in% c("#FFFFFF", "#000000")
  ))
  # setbacks too long for the path are ignored
  expect_null(path_gradient_stops(
    c(0, 10),
    c(0, 0),
    c("white", "black"),
    c(0, 1),
    start = 6,
    end = 6
  ))
  # matrix arrowheads set back the shaft by their length
  expect_equal(ornament_setback(NULL, 4, 1, 0), 0)
  expect_gt(ornament_setback(ggarrow::arrow_head_wings(), grid::unit(4, "mm"), 0.5, 0), 0)
  # near the start of the chord, more of the path is done than of the chord
  i <- which.min(abs(g$stops - 0.1))
  expect_lt(lum(g$colours[i]), lum(even$colours[i]) - 1)
})

test_that("gradient geom accepts all ggarrow parameters", {
  expect_true(all(
    ggarrow::GeomArrowSegment$parameters(TRUE) %in%
      GeomArrowSegmentGradient$parameters(TRUE)
  ))
  expect_true(all(
    c("gradient", "stops") %in% GeomArrowSegmentGradient$parameters(TRUE)
  ))
})

test_that("gradient works for paths, beziers, and arcs", {
  g <- c("white", "black")
  p <- ob_path(ob_point(c(0, 1, 2), c(0, 1, 0)), gradient = g)
  b <- ob_bezier(ob_point(c(0, 1, 3, 4), c(3, 5, 5, 3)), gradient = g)
  a <- ob_arc(ob_point(0, 0), radius = 1, start = degree(0), end = degree(90), gradient = g)
  for (o in list(p, b, a)) {
    expect_equal(o@gradient, list(g))
    expect_s3_class(o@geom()[[1]]$geom, "GeomArrowGradient")
  }
  expect_equal(p[1]@gradient, list(g))
  expect_s3_class(
    ob_path(ob_point(c(0, 1, 2), c(0, 1, 0)))@geom()[[1]]$geom,
    "GeomArrow"
  )
  expect_true(all(
    ggarrow::GeomArrow$parameters(TRUE) %in% GeomArrowGradient$parameters(TRUE)
  ))
})

test_that("gradients are expanded into perceptual stops", {
  g <- expand_gradient(c("blue", "yellow"), c(0, 1), "oklab")
  expect_length(g$colours, 32)
  expect_equal(g$stops[c(1, length(g$stops))], c(0, 1))
  expect_equal(g$colours[1], "#0000FF")
  expect_equal(g$colours[length(g$colours)], "#FFFF00")
  # OKLab midpoint is not the gray of RGB interpolation
  expect_false(g$colours[16] == "#808080")
  # rgb leaves the colors alone
  expect_equal(
    expand_gradient(c("blue", "yellow"), c(0, 1), "rgb"),
    list(colours = c("blue", "yellow"), stops = c(0, 1))
  )
  # user stops are honored
  g <- expand_gradient(c("red", "white", "blue"), c(0, 0.2, 1), "oklab")
  expect_true(0.2 %in% g$stops)
  expect_equal(g$colours[g$stops == 0.2], "#FFFFFF")
  # the option sets the default space
  withr::with_options(
    list(ggdiagram.gradient_space = "rgb"),
    expect_equal(expand_gradient(c("a", "b"), c(0, 1))$colours, c("a", "b"))
  )
  expect_error(expand_gradient(c("blue", "red"), c(0, 1), "nope"))
})

test_that("a text label takes the segment's style, not its start point's", {
  a <- ob_circle(color = NA, fill = "red")
  b <- ob_circle(x = 4)
  k <- connect(a, b, label = "Causes", color = "black")
  expect_equal(k@label@color, "black")
  k <- ob_segment(ob_point(0, 0, color = NA), ob_point(1, 1), label = "A", color = "blue")
  expect_equal(k@label@color, "blue")
})

# Sloped labels and arrowheads ----

test_that("sloped labels are never upside down", {
  o <- ob_point(0, 0)
  # in degrees, whether stored as a number or an angle
  text_angle <- \(s) degree(s@label@angle)@degree
  angle <- function(theta, ...) {
    s <- connect(o, ob_polar(degree(theta), r = 3), label = "x", label_sloped = TRUE, ...)
    (text_angle(s) + 180) %% 360 - 180
  }
  expect_equal(angle(0), 0)
  expect_equal(angle(60), 60)
  expect_equal(angle(-60), -60)
  expect_equal(angle(180) %% 360, 0)
  expect_equal(angle(150), -30)
  expect_equal(angle(210), 30)
  # vertical text is left as it is
  expect_equal(angle(90), 90)
  expect_equal(angle(-90), -90)
  # given as a label object, set later, and turned
  s <- ob_segment(ob_point(3, 0), o, label = ob_label("x"))
  expect_equal(text_angle(s) %% 360, 0)
  s <- ob_segment(ob_point(3, 0), o)
  s@label <- "x"
  expect_equal(text_angle(s) %% 360, 0)
  s <- rotate(ob_segment(o, ob_point(3, 0), label = "x", label_sloped = TRUE), 150)
  expect_equal(text_angle(s), -30)
  # an angle that was given is kept
  s <- ob_segment(o, ob_point(3, 0), label = ob_label("x", angle = 180))
  expect_equal(text_angle(s), 180)
})

test_that("arrow_head = list() draws no arrowhead", {
  drawn_head <- function(...) {
    s <- connect(ob_point(0, 0), ob_point(3, 0), ...)
    b <- ggplot2::ggplot_build(ggdiagram() + s)
    b@plot@layers[[1]]$geom_params$arrow$head
  }
  # a flat end, as a line has
  expect_equal(drawn_head(arrow_head = list()), ggarrow::arrow_head_minimal(90))
  expect_false(identical(drawn_head(), ggarrow::arrow_head_minimal(90)))
})
