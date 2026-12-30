library(testthat)
library(ggdiagram)

# construction ----
test_that("ob_arc construction", {
  skip_on_cran()
  a0 <- ob_arc()
  expect_equal(a0@center@xy, ob_point(0, 0)@xy)
  expect_equal(c(a0@radius, a0@start@degree, a0@end@degree), c(1, 0, 0))
  a1 <- ob_arc(center = ob_point(1, 2), radius = 3, start = 0, end = 90)
  expect_equal(a1@start_point@xy, ob_point(4, 2)@xy)
  expect_equal(a1@end_point@xy, ob_point(1, 5)@xy)
  expect_equal(ob_arc(x = 0, y = 0)@center@xy, ob_point(0, 0)@xy)
  expect_equal(ob_arc(x = 3)@center@xy, ob_point(3, 0)@xy)
  expect_equal(ob_arc(y = 3)@center@xy, ob_point(0, 3)@xy)

  # x/y coords stored correctly
  a <- ob_arc(x = 1, y = 2)
  expect_equal(a@center@x, 1)
  expect_equal(a@center@y, 2)

  a@n <- double(0)
  a@type <- "wedge"
  expect_identical(nrow(a@polygon), 361L)

  # start_point / end_point override center
  p1 <- ob_point(1, 2)
  a_s <- ob_arc(start_point = p1)
  expect_equal(a_s@start_point@xy, p1@xy)
  expect_equal(a_s@center@xy, ob_point(0, 2)@xy)
  a_e <- ob_arc(end_point = p1)
  expect_equal(a_e@end_point@xy, p1@xy)
  expect_equal(a_e@center@xy, ob_point(0, 2)@xy)

  # labels
  expect_equal(ob_arc(label = ob_label(c("A", "B")))@length, 2L)
  expect_identical(ob_arc(label = ob_label("A")), ob_arc(label = "A"))
  expect_identical(
    ob_arc(label = ob_label(degree(34))),
    ob_arc(label = degree(34))
  )

  # style args
  a_st <- ob_arc(color = "red", linewidth = 1.5)
  expect_equal(a_st@color, "red")
  expect_equal(a_st@linewidth, 1.5)

  # empty arc
  ea <- ob_arc(center = ob_point(double(0), double(0)))
  expect_length(ea, 0)
  expect_identical(list(ea), unbind(ea))


})

# angle input types ----
test_that("ob_arc angle input types", {
  a_start <- ob_arc(start = 180)
  expect_identical(a_start, ob_arc(start = degree(180)))
  expect_identical(a_start@start@turn, ob_arc(start = radian(pi))@start@turn)
  expect_equal(ob_arc(start = turn(0.5))@start@degree, 180)
  expect_equal(ob_arc(end   = turn(0.5))@end@degree, 180)

  a_end <- ob_arc(end = 180)
  expect_identical(a_end, ob_arc(end = degree(180)))
  expect_identical(a_end@end@turn, ob_arc(end = radian(pi))@end@turn)
})

# type property ----
test_that("ob_arc type property", {
  expect_equal(ob_arc()@type, "arc")
  expect_equal(ob_arc(type = "wedge")@type, "wedge")
  expect_equal(ob_arc(type = "segment")@type, "segment")
  expect_error(ob_arc(type = "invalid"))
})

# derived: theta ----
test_that("ob_arc theta", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  expect_equal(a@theta@degree,  90,    tolerance = 1e-10)
  expect_equal(a@theta@radian,  pi / 2, tolerance = 1e-10)

  # negative sweep (going clockwise)
  a_neg <- ob_arc(start = 90, end = 0)
  expect_equal(a_neg@theta@degree, -90, tolerance = 1e-10)
})

# derived: arc_length ----
test_that("ob_arc arc_length", {
  # 90-degree arc with radius 2: length = 2 * pi/2 = pi
  a <- ob_arc(start = 0, end = 90, radius = 2)
  expect_equal(a@arc_length, pi, tolerance = 1e-10)

  # three-quarter arc (270°): length = r * 3*pi/2
  a_3q <- ob_arc(start = 0, end = 270, radius = 2)
  expect_equal(a_3q@arc_length, 2 * 3 * pi / 2, tolerance = 1e-10)

  # half circle
  a_half <- ob_arc(start = 0, end = 180, radius = 1)
  expect_equal(a_half@arc_length, pi, tolerance = 1e-10)
})

test_that("a label with position = NA and no center goes at the middle", {
  l <- ob_label("A")
  l@position <- NA_real_
  a <- ob_arc(start = 0, end = 90, radius = 2, label = l)
  expect_equal(a@label@center@xy, ob_point(sqrt(2), sqrt(2))@xy)
  # sloped text runs along the arc from its position
  expect_equal(ob_arc(end = 180, label = l, label_sloped = TRUE)@label@hjust, 0.5)
  a25 <- ob_arc(end = 180, label = ob_label("A", position = 0.25), label_sloped = TRUE)
  expect_equal(a25@label@hjust, 0.25)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + a25@geom())$data[[2]]
  expect_equal(unique(built$hjust), 0.25)
})

# derived: midpoint ----
test_that("ob_arc midpoint", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  tol <- 1e-6

  # default position = 0.5  ->  45° on radius-2 circle = (sqrt(2), sqrt(2))
  m <- a@midpoint()
  expect_equal(m@x, sqrt(2), tolerance = tol)
  expect_equal(m@y, sqrt(2), tolerance = tol)

  # position = 0  ->  start point (2, 0)
  m0 <- a@midpoint(0)
  expect_equal(m0@x, 2, tolerance = tol)
  expect_equal(m0@y, 0, tolerance = tol)

  # position = 1  ->  end point (0, 2)
  m1 <- a@midpoint(1)
  expect_equal(m1@x, 0, tolerance = tol)
  expect_equal(m1@y, 2, tolerance = tol)

  # identical to midpoint() generic
  expect_identical(midpoint(a), a@midpoint())
})

# derived: start_point and end_point ----
test_that("ob_arc start_point and end_point", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  tol <- 1e-10

  expect_equal(a@start_point@x, 2, tolerance = tol)
  expect_equal(a@start_point@y, 0, tolerance = tol)
  expect_equal(a@end_point@x,   0, tolerance = tol)
  expect_equal(a@end_point@y,   2, tolerance = tol)

  # 180-degree arc: start at east (r,0), end at west (-r,0)
  a2 <- ob_arc(start = 0, end = 180, radius = 3)
  expect_equal(a2@start_point@x,  3,  tolerance = tol)
  expect_equal(a2@end_point@x,   -3,  tolerance = tol)
})

# derived: chord ----
test_that("ob_arc chord", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  ch <- a@chord
  tol <- 1e-10

  expect_true(S7::S7_inherits(ch, ob_segment))
  expect_equal(ch@p1@x, 2, tolerance = tol)
  expect_equal(ch@p1@y, 0, tolerance = tol)
  expect_equal(ch@p2@x, 0, tolerance = tol)
  expect_equal(ch@p2@y, 2, tolerance = tol)

  # chord midpoint
  cm <- ch@midpoint()
  expect_equal(cm@x, 1, tolerance = tol)
  expect_equal(cm@y, 1, tolerance = tol)
})

# derived: apothem ----
test_that("ob_arc apothem", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  ap <- a@apothem
  tol <- 1e-10

  expect_true(S7::S7_inherits(ap, ob_segment))
  # runs from center (0,0) to chord midpoint (1,1)
  expect_equal(ap@p1@x, 0, tolerance = tol)
  expect_equal(ap@p1@y, 0, tolerance = tol)
  expect_equal(ap@p2@x, 1, tolerance = tol)
  expect_equal(ap@p2@y, 1, tolerance = tol)
  expect_equal(ap@distance, sqrt(2), tolerance = tol)
})

# derived: sagitta ----
test_that("ob_arc sagitta", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  sg <- a@sagitta
  tol <- 1e-6

  expect_true(S7::S7_inherits(sg, ob_segment))
  # runs from chord midpoint (1,1) to arc midpoint (sqrt(2), sqrt(2))
  expect_equal(sg@p1@x, 1,      tolerance = tol)
  expect_equal(sg@p1@y, 1,      tolerance = tol)
  expect_equal(sg@p2@x, sqrt(2), tolerance = tol)
  expect_equal(sg@p2@y, sqrt(2), tolerance = tol)
  # sagitta length = r - apothem = 2 - sqrt(2)
  expect_equal(sg@distance, 2 - sqrt(2), tolerance = tol)
})

# derived: circle ----
test_that("ob_arc circle", {
  a <- ob_arc(center = ob_point(1, 2), radius = 3, start = 0, end = 90)
  c1 <- a@circle
  expect_true(S7::S7_inherits(c1, ob_circle))
  expect_equal(c1@radius,   3)
  expect_equal(c1@center@x, 1)
  expect_equal(c1@center@y, 2)
})

# derived: bounding_box ----
test_that("ob_arc bounding_box", {
  # 0-90° arc, radius 2, center at origin: box spans (0,0)-(2,2)
  a <- ob_arc(start = 0, end = 90, radius = 2)
  bb <- a@bounding_box
  tol <- 1e-3
  expect_true(S7::S7_inherits(bb, ob_rectangle))
  expect_equal(bb@center@x, 1, tolerance = tol)
  expect_equal(bb@center@y, 1, tolerance = tol)
  expect_equal(bb@width,  2, tolerance = tol)
  expect_equal(bb@height, 2, tolerance = tol)
})

# derived: polygon ----
test_that("ob_arc polygon", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  poly <- a@polygon
  expect_true(is.data.frame(poly))
  expect_true(all(c("x", "y", "group") %in% names(poly)))
})

# length ----
test_that("ob_arc length", {
  expect_equal(ob_arc()@length, 1L)
  a_two <- bind(c(ob_arc(start = 0, end = 90), ob_arc(start = 45, end = 135)))
  expect_equal(a_two@length, 2L)

  # vectorised construction
  a_vec <- ob_arc(start = c(0, 45), end = c(90, 135))
  expect_equal(a_vec@length, 2L)
})

# ob_wedge ----
test_that("ob_wedge", {
  w <- ob_wedge()
  expect_equal(w@type, "wedge")
  expect_length(w@fill, 0)
  w60 <- ob_wedge(end = degree(60), fill = "steelblue")
  expect_equal(w60@fill, "steelblue")
  expect_equal(w60@end@degree, 60)
  # a wedge is drawn as a polygon that includes the center
  for (g in list(as.geom(ob_wedge(end = degree(90))), ob_wedge(end = degree(90))@geom())) {
    built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data[[1]]
    expect_equal(range(built$x), c(0, 1))
    expect_equal(range(built$y), c(0, 1))
    expect_true(any(abs(built$x) < 1e-9 & abs(built$y) < 1e-9))
  }
})

# ob_circular_segment ----
test_that("ob_circular_segment", {
  cs <- ob_circular_segment()
  expect_equal(cs@type, "segment")
  expect_equal(ob_circular_segment(end = degree(60))@end@degree, 60)
  # a circular segment is closed by its chord, so it does not reach the
  # center
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + as.geom(ob_circular_segment(end = degree(90)))
  )$data[[1]]
  expect_equal(range(built$x), c(0, 1))
  expect_equal(range(built$y), c(0, 1))
  expect_false(any(abs(built$x) < 1e-9 & abs(built$y) < 1e-9))
})

# point_at ----
test_that("ob_arc point_at", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  tol <- 1e-6

  p45 <- a@point_at(45)
  expect_equal(p45@x, sqrt(2), tolerance = tol)
  expect_equal(p45@y, sqrt(2), tolerance = tol)

  expect_equal(a@point_at(0)@x,  2, tolerance = tol)
  expect_equal(a@point_at(90)@y, 2, tolerance = tol)

  # accepts ob_angle
  expect_equal(a@point_at(degree(45))@xy, p45@xy)
  expect_equal(a@point_at(radian(pi / 4))@xy, p45@xy)
})

# angle_at ----
test_that("ob_arc angle_at", {
  a <- ob_arc(center = ob_point(0, 0), radius = 2)
  # point due east of center -> angle = 0°
  expect_equal(a@angle_at(ob_point(2, 0))@degree, 0, tolerance = 1e-10)
  # point due north of center -> angle = 90°
  expect_equal(a@angle_at(ob_point(0, 2))@degree, 90, tolerance = 1e-10)
})

# normal_at and tangent_at ----
test_that("ob_arc normal_at and tangent_at", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  # normal points are 1 unit outside the circle, along the radius
  expect_equal(a@normal_at(0)@xy, ob_point(3, 0)@xy)
  expect_equal(a@normal_at(45)@xy, ob_polar(degree(45), 3)@xy)
  expect_equal(a@normal_at(degree(90))@xy, ob_point(0, 3)@xy)
  # tangents are perpendicular to the radius
  expect_true(S7::S7_inherits(a@tangent_at(0), ob_line))
  expect_equal(a@tangent_at(0)@xintercept, 2)
  expect_equal(a@tangent_at(45)@slope, -1)
  expect_equal(a@tangent_at(45)@intercept, 2 * sqrt(2))
})

# style ----
test_that("ob_arc style", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  a@style <- ob_style(color = "red", linewidth = 2)
  expect_equal(a@color,     "red")
  expect_equal(a@linewidth, 2)

  a2 <- ob_arc(start = 0, end = 90, color = "blue", alpha = 0.5)
  expect_equal(a2@color, "blue")
  expect_equal(a2@alpha, 0.5)
})

# geom and aesthetics ----
test_that("ob_arc geom and aesthetics", {
  skip_on_cran()
  a  <- ob_arc(start = 0, end = 90, radius = 2)
  al <- ob_arc(start = 0, end = 90, radius = 2, label = "A")

  # the arc is drawn on its circle, from 0 to 90 degrees, with geom() and
  # with as.geom()
  for (g in list(a@geom(), as.geom(a))) {
    built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data[[1]]
    expect_equal(nrow(built), 360L)
    expect_equal(sqrt(built$x^2 + built$y^2), rep(2, 360))
    expect_equal(range(built$x), c(0, 2))
    expect_equal(range(built$y), c(0, 2))
  }
  # a label adds a second layer
  expect_true(is.list(as.geom(al)))
  expect_length(as.geom(al), 2)
  expect_true(S7::S7_inherits(a@aesthetics, ggdiagram:::class_aesthetics_list))
  tb <- get_tibble(a)
  expect_equal(c(tb$x, tb$y, tb$r, tb$start, tb$end), c(0, 0, 2, 0, pi / 2))
  td <- get_tibble_defaults(a)
  expect_true(all(c("x0", "y0", "r", "start", "end") %in% names(td)))
})

# print ----
test_that("ob_arc print", {
  expect_output(print(ob_arc(start = 0, end = 90)), "<ob_arc>")
  expect_output(print(ob_arc(start = 0, end = 90)), "0 +90")
})

# subsetting ----
test_that("ob_arc subsetting", {
  # vectorised construction gives two arcs
  a_vec <- ob_arc(start = c(0, 45), end = c(90, 135), radius = c(1, 2))
  expect_equal(a_vec[1]@radius,      1)
  expect_equal(a_vec[2]@radius,      2)
  expect_equal(a_vec[1]@start@degree, 0)
  expect_equal(a_vec[2]@end@degree, 135)
  expect_equal(a_vec[1]@length, 1L)

  # id-based subsetting
  a_id <- ob_arc(start = c(0, 45), end = c(90, 135), id = c("A", "B"))
  expect_equal(a_id["B"]@start@degree, 45)
  expect_equal(a_id["A"]@end@degree,   90)
  # ids are kept by subsetting and binding (arcs dropped them before)
  expect_equal(a_id["B"]@id, "B")
  expect_equal(a_id[2:1]@id, c("B", "A"))
  expect_equal(bind(list(a_id[1], a_id[2]))@id, c("A", "B"))

  # bound arcs
  a1 <- ob_arc(start = 0,  end = 90)
  a2 <- ob_arc(start = 45, end = 135)
  ab <- bind(c(a1, a2))
  expect_equal(ab@length, 2L)
  expect_equal(ab[2]@start@degree, 45)
})

# hatch ----
test_that("ob_arc hatch", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  h1 <- a@hatch(k = 1)
  expect_true(S7::S7_inherits(h1, ob_segment))
  expect_equal(h1@length, 1L)

  h3 <- a@hatch(k = 3)
  expect_equal(h3@length, 3L)

  # marks are `height` long, across the arc (along the radius), and `sep`
  # apart along the arc, centered on its midpoint (before, sep / radius was
  # read as turns instead of radians, so marks were 2 * pi times too far
  # apart)
  h2 <- a@hatch(k = 2, sep = 0.1, height = 0.2)
  expect_equal(h2@length, 2L)
  expect_equal(distance(h2@p1, h2@p2), c(0.2, 0.2))
  m2 <- h2@midpoint()
  expect_equal(sqrt(m2@x^2 + m2@y^2), c(2, 2))
  expect_equal(c(m2@theta@degree), 45 + c(-1, 1) * (0.05 / 2) * 180 / pi)
  expect_equal(distance(m2[1], m2[2]), 0.1, tolerance = 1e-3)
  expect_equal(c((h2@p2 - h2@p1)@theta@positive@degree) %% 180, c(m2@theta@degree))
})

# auto_label ----
test_that("ob_arc auto_label", {
  a <- ob_arc(start = 0, end = 90, radius = 2)
  al <- a@auto_label()

  expect_true(S7::S7_inherits(al, ob_label))
  # label is placed at arc midpoint (sqrt(2), sqrt(2))
  expect_equal(al@center@x, sqrt(2), tolerance = 1e-6)
  expect_equal(al@center@y, sqrt(2), tolerance = 1e-6)

  expect_equal(al@label, "90\u00b0")

  # custom label text and position
  al2 <- a@auto_label(label = "right", position = 0.25)
  expect_equal(al2@label, "right")
  expect_equal(al2@center@xy, a@point_at(22.5)@xy)
})

# set_label_x and set_label_y ----
test_that("ob_arc set_label_x and set_label_y", {
  skip_on_cran()
  a_lbl <- ob_arc(start = 0, end = 90, radius = 1, label = "A")
  a_no  <- ob_arc(start = 0, end = 90, radius = 1)

  # error when no label
  expect_error(a_no@set_label_x(), "The <ob_arc> object does not have a label\\.")
  expect_error(a_no@set_label_y(), "The <ob_arc> object does not have a label\\.")

  # set_label_x by explicit x: intersection of unit arc with vertical x=0.5
  lx <- a_lbl@set_label_x(x = 0.5)
  expect_equal(lx@label@center@x, 0.5,       tolerance = 1e-6)
  expect_equal(lx@label@center@y, sqrt(0.75), tolerance = 1e-6)

  # set_label_y by explicit y
  ly <- a_lbl@set_label_y(y = 0.5)
  expect_equal(ly@label@center@y, 0.5, tolerance = 1e-6)
  expect_identical(a_lbl@set_label_x()@label@center@x, a_lbl@label@center@x)
  expect_identical(a_lbl@set_label_y()@label@center@y, a_lbl@label@center@y)

  # set_label_x by position (x comes from midpoint along first arc), and
  # the label stays on the arc
  lx2 <- a_lbl@set_label_x(position = 0.25)
  expect_equal(lx2@label@center@x, a_lbl@midpoint(0.25)@x)
  expect_equal(lx2@label@center@y, a_lbl@midpoint(0.25)@y)
  ly2 <- a_lbl@set_label_y(position = 0.75)
  expect_equal(ly2@label@center@y, a_lbl@midpoint(0.75)@y)
  expect_equal(ly2@label@center@x, a_lbl@midpoint(0.75)@x)

  a <- ob_arc(start = 0, end = 90, radius = 1, label = ob_label("A", hjust = 0.5))
  b <- ob_arc(start = 0, end = 90, radius = 1, label = ob_label("B", vjust = 0.5))
  expect_identical(a@label@center@x, b@label@center@x)

  g_sloped <- as.geom(ob_arc(arrowhead_length = 5, arrow_head = arrowhead(), label = "A", label_sloped = TRUE))
  expect_length(g_sloped, 2)

})


test_that("No arc bends of 0.", {
  expect_error(connect(ob_point(), ob_point(1,1:2), arc_bend = c(0,1)), "An arc cannot have an `arc_bend` of 0\\.")
})

test_that("Arc type length == 1", {
  a <- ob_arc(end = c(0,1))

  expect_error({a@type <- c("arc", "wedge")}, "The type property must be of length 1.")
  expect_error({a@type <- c("fred")}, "The type property must be \"arc\", \"wedge\", or \"segment\".")
})

test_that("wedge", {
  w <- ob_wedge(end = 60)
  expect_equal(w@type, "wedge")
  expect_equal(w@end@degree, 60)
  expect_equal(ob_wedge(start = 10, end = 20)@bounding_box@southwest@x, 0)
})

test_that("set end_point start_point", {
  a <- ob_arc(center = ob_point(4,3), end = 90, radius = 2)
  a2 <- a
  a2@end_point <- ob_point(-6,10)
  a3 <- a
  a3@start_point <- ob_point(1,2)
  expect_equal(a2@end_point@x, -6)
  expect_equal(a3@start_point@x, 1)
  a@start_point <- ob_point(1,2:3)
  expect_equal(a@length, 2)
  expect_error(a@start_point <- ob_circle(), "`start_point` must be an <ob_point> or <ob_polar> object")
  expect_error(a@end_point <- ob_circle(), "`end_point` must be an <ob_point> or <ob_polar> object")
  a4 <- ob_arc(ob_point(1:4,0), end = 90)
  expect_error(a4@start_point <- ob_point(2,1:5), "The number of points in `start_point` \\(5\\) differs from the number of arcs")
  a5 <- ob_arc(ob_point(1:4,0), end = 90)
  expect_error(a5@end_point <- ob_point(2,1:5), "The number of points in `end_point` \\(5\\) differs from the number of arcs")

})

test_that("ob_arc arrow properties reach the geom", {
  skip_on_cran()
  expect_equal(ob_arc(end = 90)@arrowhead_length, 7)
  expect_equal(arrow_geom_params(ob_arc(end = 90))$length$head, 7)
  expect_equal(
    ob_arc(end = 90, style = ob_style(arrowhead_length = 12))@arrowhead_length,
    12
  )
  a <- ob_arc(end = 90, distort = "sinewave", force_arrow = TRUE)
  expect_equal(a@distort, "sinewave")
  expect_true(a@force_arrow)
  expect_equal(arrow_geom_params(a)$distort, "sinewave")
  expect_true(arrow_geom_params(a)$force_arrow)
  expect_equal(nrow(ggplot2::ggplot_build(ggplot2::ggplot() + a)$data[[1]]), 360L)
  # wedges are polygons, so they get no arrow parameters
  w <- ob_wedge(end = 90, distort = "sinewave")
  expect_false(any(c("distort", "arrowhead_length") %in% names(w@tibble)))
  built_w <- ggplot2::ggplot_build(ggplot2::ggplot() + w)$data[[1]]
  expect_equal(range(built_w$x), c(0, 1))
})

test_that("connect passes distort and force_arrow to arcs and Bezier curves", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(2, 1)
  ca <- connect(p1, p2, arc_bend = 0.5, distort = "sinewave", force_arrow = TRUE)
  expect_true(S7::S7_inherits(ca, ob_arc))
  expect_equal(ca@distort, "sinewave")
  expect_true(ca@force_arrow)
  cb <- connect(
    p1,
    p2,
    from_offset = ob_polar(degree(90), 1),
    distort = "sinewave",
    force_arrow = TRUE
  )
  expect_true(S7::S7_inherits(cb, ob_bezier))
  expect_equal(cb@distort, "sinewave")
  expect_true(cb@force_arrow)
  expect_equal(arrow_geom_params(cb)$distort, "sinewave")
})

test_that("labels set along arcs, Béziers, and paths draw no second line", {
  skip_on_cran()
  # geomtextpath 0.2.1 draws the path under a label even with
  # text_only = TRUE, which put an unresected copy of the curve under it
  a <- connect(
    ob_circle(ob_point(-3, 0)),
    ob_circle(ob_point(3, 0)),
    arc_bend = 0.5,
    label = "b",
    resect = 1
  )
  bz <- ob_bezier(
    ob_point(c(0, 2, 4), c(0, 2, 0)),
    label = ob_label("q"),
    label_sloped = TRUE
  )
  pa <- ob_path(
    ob_point(c(0, 2, 4), c(-2, -1, -2)),
    label = ob_label("r"),
    label_sloped = TRUE
  )
  for (o in list(a, bz, pa)) {
    p <- ggdiagram() + o
    lp <- Filter(\(l) inherits(l$geom, "GeomLabelpath"), p$layers)
    expect_length(lp, 1)
    expect_equal(lp[[1]]$aes_params$linetype, 0)
  }
})
