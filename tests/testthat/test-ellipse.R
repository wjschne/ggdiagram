library(testthat)
library(ggdiagram)

# Value of the (super)ellipse equation at a point: 1 on the edge, less
# inside, more outside
ellipse_eq <- function(p, e) {
  abs((p@x - e@center@x) / e@a)^e@m1 + abs((p@y - e@center@y) / e@b)^e@m2
}

# construction ----
test_that("ob_ellipse construction", {
  e0 <- ob_ellipse()
  expect_equal(e0@center@xy, ob_point(0, 0)@xy)
  expect_equal(c(e0@a, e0@b), c(1, 1))
  e1 <- ob_ellipse(center = ob_point(1, 2), a = 3, b = 2)
  expect_equal(c(e1@center@x, e1@center@y, e1@a, e1@b), c(1, 2, 3, 2))
  # x and y set the center
  expect_equal(ob_ellipse(x = 3)@center@xy, ob_point(3, 0)@xy)
  expect_equal(ob_ellipse(y = 3)@center@xy, ob_point(0, 3)@xy)
  expect_equal(ob_ellipse(x = 0:2, y = 0, a = 3, b = 2)@center@x, 0:2)
  expect_equal(ob_ellipse(x = 0:2, y = 0, a = 3, b = 2)@length, 3L)
  expect_equal(ob_ellipse(color = "red")@color, "red")
  # one ellipse per label
  expect_equal(ob_ellipse(a = 1, label = ob_label(c("A", "B")))@length, 2L)
  expect_equal(ob_ellipse(label = c("a", "b"))@label@label, c("a", "b"))
  expect_equal(ob_ellipse(label = 45, color = c("red", "blue"))@length, 2L)
  # numbers and angles become label text
  expect_equal(ob_ellipse(label = 45)@label@label, "45")
  expect_equal(ob_ellipse(label = degree(45))@label@label, "45\u00b0")
  # angles as numbers (degrees) or ob_angle objects
  expect_equal(ob_ellipse(angle = 45)@angle@degree, 45)
  expect_equal(ob_ellipse(angle = degree(45))@angle@degree, 45)
  # Incompatible label length should error
  expect_error(ob_ellipse(label = ob_label(1:3), color = c("red", "blue")))
})

# superellipse ----
test_that("ob_ellipse superellipse (m1 != 2)", {
  e46 <- ob_ellipse(m1 = 4, m2 = 6)
  expect_equal(c(e46@m1, e46@m2), c(4, 6))
  e <- ob_ellipse(a = 2, b = 2, m1 = 4)
  # m2 defaults to m1 when unspecified
  expect_equal(e@m1, 4)
  expect_equal(e@m2, 4)
  # the point at 45 degrees is on the superellipse, at 45 degrees
  p45 <- e@point_at(45)
  expect_equal(ellipse_eq(p45, e), 1)
  expect_equal(p45@theta@degree, 45)
  expect_equal(p45@x, 2 * 0.5^(1 / 4))
  # parametric (definitional) points are on the curve too
  expect_equal(ellipse_eq(e@point_at(45, definitional = TRUE), e), 1)
  # the normal point is 1 unit from the edge
  expect_equal(distance(e@normal_at(45), p45), 1)
  expect_equal(c(e@bounding_box@width, e@bounding_box@height), c(4, 4))
})

# derived values ----
test_that("ob_ellipse derived values", {
  e <- ob_ellipse(a = 3, b = 2)

  # area
  expect_equal(e@area, 6 * pi)

  # perimeter: Ramanujan – for a circle (a == b) it's exact
  e_circle <- ob_ellipse(a = 3, b = 3)
  expect_equal(e_circle@perimeter, 6 * pi, tolerance = 1e-10)

  # length
  expect_equal(e@length, 1L)
  expect_equal(ob_ellipse(x = 0:2, y = 0)@length, 3L)

  # bounding_box (unrotated: box should match axes exactly)
  ec <- ob_ellipse(center = ob_point(1, 2), a = 3, b = 2)
  bb <- ec@bounding_box
  expect_equal(bb@center@x, 1, tolerance = 1e-4)
  expect_equal(bb@center@y, 2, tolerance = 1e-4)
  expect_equal(bb@width, 6, tolerance = 1e-4)
  expect_equal(bb@height, 4, tolerance = 1e-4)

  # tibble columns
  tib <- e@tibble
  expect_true(all(c("x", "y", "a", "b") %in% names(tib)))
})

# foci ----
test_that("ob_ellipse foci", {
  # horizontal ellipse (a > b)
  e <- ob_ellipse(a = 5, b = 4)
  c_val <- sqrt(5^2 - 4^2) # = 3
  expect_equal(e@focus_1@x, -c_val, tolerance = 1e-10)
  expect_equal(e@focus_1@y, 0, tolerance = 1e-10)
  expect_equal(e@focus_2@x, c_val, tolerance = 1e-10)
  expect_equal(e@focus_2@y, 0, tolerance = 1e-10)

  # vertical ellipse (b > a): foci should be on the y-axis
  e2 <- ob_ellipse(a = 3, b = 5)
  c_val2 <- sqrt(5^2 - 3^2) # = 4
  expect_equal(e2@focus_1@x, 0, tolerance = 1e-10)
  expect_equal(e2@focus_1@y, c_val2, tolerance = 1e-10)
  expect_equal(e2@focus_2@x, 0, tolerance = 1e-10)
  expect_equal(e2@focus_2@y, -c_val2, tolerance = 1e-10)

  # circle: both foci at center
  ec <- ob_ellipse(a = 3, b = 3)
  expect_equal(ec@focus_1@x, 0, tolerance = 1e-10)
  expect_equal(ec@focus_1@y, 0, tolerance = 1e-10)
  expect_equal(ec@focus_2@x, 0, tolerance = 1e-10)
  expect_equal(ec@focus_2@y, 0, tolerance = 1e-10)

  # offset center
  ec2 <- ob_ellipse(center = ob_point(1, 2), a = 5, b = 4)
  expect_equal(ec2@focus_1@x, 1 - c_val, tolerance = 1e-10)
  expect_equal(ec2@focus_1@y, 2, tolerance = 1e-10)
})

# point_at ----
test_that("ob_ellipse point_at", {
  e <- ob_ellipse(a = 3, b = 2)

  expect_equal(e@point_at(0)@x, 3, tolerance = 1e-6)
  expect_equal(e@point_at(0)@y, 0, tolerance = 1e-6)
  expect_equal(e@point_at(90)@x, 0, tolerance = 1e-6)
  expect_equal(e@point_at(90)@y, 2, tolerance = 1e-6)
  expect_equal(e@point_at(180)@x, -3, tolerance = 1e-6)
  expect_equal(e@point_at(180)@y, 0, tolerance = 1e-6)
  expect_equal(e@point_at(270)@x, 0, tolerance = 1e-6)
  expect_equal(e@point_at(270)@y, -2, tolerance = 1e-6)

  # accepts ob_angle objects, and points are on the ellipse at that angle
  p45 <- e@point_at(45)
  expect_equal(e@point_at(degree(45))@xy, p45@xy)
  expect_equal(e@point_at(radian(pi / 4))@xy, p45@xy)
  expect_equal(ellipse_eq(p45, e), 1)
  expect_equal(p45@theta@degree, 45)

  # offset center
  ec <- ob_ellipse(center = ob_point(1, 2), a = 3, b = 2)
  expect_equal(ec@point_at(0)@x, 4, tolerance = 1e-6)
  expect_equal(ec@point_at(0)@y, 2, tolerance = 1e-6)
})

# angle_at ----
test_that("ob_ellipse angle_at", {
  e <- ob_ellipse(a = 3, b = 2)
  # point to the right: angle should be ~0
  p_east <- ob_point(3, 0)
  a <- e@angle_at(p_east)
  expect_equal(a@degree, 0, tolerance = 1e-6)
  # point above: angle should be ~90
  p_north <- ob_point(0, 2)
  a2 <- e@angle_at(p_north)
  expect_equal(a2@degree, 90, tolerance = 1e-6)
})

# normal_at and tangent_at ----
test_that("ob_ellipse normal_at and tangent_at", {
  e <- ob_ellipse(a = 3, b = 2)
  # normal points are 1 unit outside the edge
  expect_equal(e@normal_at(0)@xy, ob_point(4, 0)@xy)
  expect_equal(e@normal_at(degree(90))@xy, ob_point(0, 3)@xy)
  expect_equal(e@normal_at(ob_point(3, 0))@xy, ob_point(4, 0)@xy)
  p45 <- e@point_at(45)
  n45 <- e@normal_at(45)
  expect_equal(distance(n45, p45), 1)
  # tangents at the vertices are vertical and horizontal
  tl <- e@tangent_at(0)
  expect_true(S7::S7_inherits(tl, ob_line))
  expect_equal(tl@xintercept, 3)
  expect_equal(e@tangent_at(ob_point(3, 0))@xintercept, 3)
  expect_equal(e@tangent_at(degree(90))@slope, 0)
  expect_equal(e@tangent_at(degree(90))@intercept, 2)
  # the tangent at 45 degrees has slope -b^2 x / (a^2 y), and the normal
  # point is perpendicular to it
  t45 <- e@tangent_at(45)
  expect_equal(t45@slope, -(2^2 * p45@x) / (3^2 * p45@y))
  expect_equal((n45@x - p45@x) + (n45@y - p45@y) * t45@slope, 0)
})

# polar_line_at ----
test_that("ob_ellipse polar_line_at", {
  e <- ob_ellipse(a = 3, b = 2)
  # polar line at the east vertex of a standard ellipse (3, 0):
  # should give a vertical line at x = a (x = 3), i.e. 1*x + 0*y - 3 = 0
  # From the formula: a = x0*b^m2, b_coef = y0*a^m1, c = -(b^m2 * a^m1) - cx*x0 - cy*y0
  # x0=3, y0=0, a=3, b=2, m1=m2=2, center=(0,0)
  # a_coef = 3 * 4 = 12, b_coef = 0, c = -(4*9) - 0 - 0 = -36
  # Normalized (divide by 12): x - 3 = 0 -> vertical line x = 3
  pl <- e@polar_line_at(ob_point(3, 0))
  expect_true(S7::S7_inherits(pl, ob_line))
  # a*3 + b*y + c = 0 should hold (point lies on the line)
  expect_equal(pl@a * 3 + pl@b * 0 + pl@c, 0, tolerance = 1e-10)
})

# polygon ----
test_that("ob_ellipse polygon", {
  e <- ob_ellipse(a = 3, b = 2)
  poly <- e@polygon
  expect_true(is.data.frame(poly))
  expect_true(all(c("x", "y") %in% names(poly)))
  # 360 points by default (and the first repeated), all on the ellipse
  expect_equal(nrow(poly), 361L)
  expect_equal((poly$x / 3)^2 + (poly$y / 2)^2, rep(1, 361))
  e <- ob_ellipse(a = 3, b = 2, n = 10)
  expect_identical(nrow(e@polygon), 11L)
})

# compass points ----
test_that("ob_ellipse compass points", {
  e <- ob_ellipse(a = 3, b = 2)

  expect_equal(e@east@x, 3, tolerance = 1e-6)
  expect_equal(e@east@y, 0, tolerance = 1e-6)
  expect_equal(e@west@x, -3, tolerance = 1e-6)
  expect_equal(e@west@y, 0, tolerance = 1e-6)
  expect_equal(e@north@x, 0, tolerance = 1e-6)
  expect_equal(e@north@y, 2, tolerance = 1e-6)
  expect_equal(e@south@x, 0, tolerance = 1e-6)
  expect_equal(e@south@y, -2, tolerance = 1e-6)

  # diagonal compass points are on the ellipse boundary, at their angles
  expect_equal(e@northeast@xy, e@point_at(45)@xy)
  expect_equal(e@northwest@xy, e@point_at(135)@xy)
  expect_equal(e@southwest@xy, e@point_at(225)@xy)
  expect_equal(e@southeast@xy, e@point_at(315)@xy)
  for (p in list(e@northeast, e@northwest, e@southwest, e@southeast)) {
    expect_equal(ellipse_eq(p, e), 1)
  }
})

# style ----
test_that("ob_ellipse style", {
  e <- ob_ellipse(a = 2, b = 1)
  e@style <- ob_style(fill = "blue", color = "red", linewidth = 2)
  expect_equal(e@fill, "blue")
  expect_equal(e@color, "red")
  expect_equal(e@linewidth, 2)

  # style passed at construction
  e2 <- ob_ellipse(fill = "green", alpha = 0.5)
  expect_equal(e2@fill, "green")
  expect_equal(e2@alpha, 0.5)
})

# geom and aesthetics ----
test_that("ob_ellipse geom and aesthetics", {
  e <- ob_ellipse(a = 2, b = 1, color = "blue")
  expect_identical(e@geom(), as.geom(e))
  expect_true(S7::S7_inherits(e@aesthetics, ggdiagram:::class_aesthetics_list))
  tb <- get_tibble(e)
  expect_equal(c(tb$x, tb$y, tb$a, tb$b, tb$angle), c(0, 0, 2, 1, 0))
  expect_equal(tb$color, "blue")
  td <- get_tibble_defaults(e)
  expect_true(all(c("x0", "y0", "a", "b", "angle") %in% names(td)))
  expect_equal(c(td$x0, td$y0), c(0, 0))
  # the ellipse is drawn with the right size and color
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + e)$data[[1]]
  expect_equal(range(built$x), c(-2, 2), tolerance = 1e-3)
  expect_equal(range(built$y), c(-1, 1), tolerance = 1e-3)
  expect_equal(unique(as.character(built$colour)), "blue")
})

# print ----
test_that("ob_ellipse print", {
  e <- ob_ellipse(a = 3, b = 2)
  expect_output(print(e), "<ob_ellipse>")
  expect_output(print(e), "3 +2")
})

# subsetting ----
test_that("ob_ellipse subsetting", {
  e <- ob_ellipse(x = 0:2, y = 0, a = 3, b = 2)
  expect_equal(e[1]@center@x, 0)
  expect_equal(e[2]@center@x, 1)
  expect_equal(e[3]@center@x, 2)
  expect_equal(e[1]@length, 1L)

  # replacement
  e[2] <- ob_ellipse(x = 5, y = 0, a = 3, b = 2)
  expect_equal(e[2]@center@x, 5)
})

# arithmetic (+ / - with ob_point) ----
test_that("ob_ellipse arithmetic with ob_point", {
  e <- ob_ellipse(a = 3, b = 2)
  expect_identical(e + ob_point(), e)
  expect_identical(e - ob_point(), e)
  e_shifted <- e + ob_point(1, 2)
  expect_equal(e_shifted@center@x, 1)
  expect_equal(e_shifted@center@y, 2)
  e_back <- e_shifted - ob_point(1, 2)
  expect_equal(e_back@center@x, 0)
  expect_equal(e_back@center@y, 0)
})

# ob_array ----
test_that("ob_ellipse ob_array", {
  e <- ob_ellipse(a = 2, b = 1)
  arr <- ob_array(e, k = 4)
  expect_equal(arr@length, 4L)
  # 2a + sep = 5 apart, centered on the original
  expect_equal(arr@center@x, c(-7.5, -2.5, 2.5, 7.5))
  expect_equal(arr@center@y, rep(0, 4))
  expect_equal((ob_ellipse() |> ob_array(2))@center@x, c(-1.5, 1.5))
})

# place ----
test_that("ob_ellipse place", {
  e1 <- ob_ellipse(a = 2, b = 1)
  e2 <- ob_ellipse(a = 1, b = 1)
  # edges are sep = 1 apart: e1's edge at 2, plus 1, plus e2's a of 1
  expect_equal(place(e2, e1, where = "right")@center@xy, ob_point(4, 0)@xy)
  expect_equal(place(ob_point(0, 0), e1)@xy, ob_point(3, 0)@xy)
  expect_equal(place(e2, ob_point(0, 0))@center@xy, ob_point(2, 0)@xy)
  # a line placed to the right is vertical, sep from the edge
  expect_equal(place(ob_line(1, 0), e1)@xintercept, 3)
})

# connect ----
test_that("ob_ellipse connect", {
  skip_on_cran()
  e1 <- ob_ellipse(x = -2, y = 0, a = 1, b = 0.5)
  e2 <- ob_ellipse(x = 2, y = 0, a = 1, b = 0.5)
  # centerpoint to centerpoint: segments from edge to edge
  s <- connect(e1, e2)
  expect_true(S7::S7_inherits(s, ob_segment))
  expect_equal(c(s@p1@xy, s@p2@xy), c(-1, 0, 1, 0))
  s <- connect(e1, ob_point(2, 0))
  expect_equal(c(s@p1@xy, s@p2@xy), c(-1, 0, 2, 0))
  s <- connect(ob_point(-2, 0), e2)
  expect_equal(c(s@p1@xy, s@p2@xy), c(-2, 0, 1, 0))
  ## arc: starts and ends at the edges, or at a point
  a <- connect(e1, e2, arc_bend = 0.1)
  expect_true(S7::S7_inherits(a, ob_arc))
  expect_equal(ellipse_eq(a@start_point, e1), 1, tolerance = 1e-10)
  expect_equal(ellipse_eq(a@end_point, e2), 1, tolerance = 1e-10)
  a <- connect(e1, e2@center, arc_bend = 0.1)
  expect_equal(ellipse_eq(a@start_point, e1), 1, tolerance = 1e-10)
  expect_equal(a@end_point@xy, e2@center@xy)
  a <- connect(e1@center, e2, arc_bend = 0.1)
  expect_equal(a@start_point@xy, e1@center@xy)
  expect_equal(ellipse_eq(a@end_point, e2), 1, tolerance = 1e-10)
  ## bezier: a path with no points inside the ellipses it connects
  bz <- connect(
    e1,
    e2,
    from_offset = ob_point(0, 1),
    to_offset = ob_point(0, -1)
  )
  expect_true(S7::S7_inherits(bz, ob_path))
  expect_false(any(inside(bz@p[[1]], e1) == 1))
  expect_false(any(inside(bz@p[[1]], e2) == 1))
  ## and ends on the edges
  n <- bz@p[[1]]@length
  expect_equal(ellipse_eq(bz@p[[1]][1], e1), 1, tolerance = 1e-10)
  expect_equal(ellipse_eq(bz@p[[1]][n], e2), 1, tolerance = 1e-10)
  bz <- connect(
    e1,
    e2@center,
    from_offset = ob_point(0, 1),
    to_offset = ob_point(0, -1)
  )
  expect_false(any(inside(bz@p[[1]], e1) == 1))
  bz <- connect(
    e1@center,
    e2,
    from_offset = ob_point(0, 1),
    to_offset = ob_point(0, -1)
  )
  expect_false(any(inside(bz@p[[1]], e2) == 1))
  ## 1 to many
  e23 <- ob_ellipse(x = 2:3, y = 0, a = 1, b = 0.5)
  s <- connect(e1, e23)
  expect_equal(s@length, 2L)
  expect_equal(s@p1@x, c(-1, -1))
  expect_equal(s@p2@x, c(1, 2))
  s <- connect(e23, e1)
  expect_equal(s@p1@x, c(1, 2))
  expect_equal(s@p2@x, c(-1, -1))
  expect_equal(connect(e1, e23, arc_bend = 0.5)@length, 2L)
  expect_equal(connect(e23, e1, arc_bend = 0.5)@length, 2L)

  # centerpoint to line: from the edge to the line, at the projection of
  # the center
  l3 <- ob_line(slope = 3)
  s <- connect(e1, l3)
  expect_equal(ellipse_eq(s@p1, e1), 1)
  expect_equal(l3@a * s@p2@x + l3@b * s@p2@y + l3@c, 0)
  s <- connect(l3, e1)
  expect_equal(l3@a * s@p1@x + l3@b * s@p1@y + l3@c, 0)
  expect_equal(ellipse_eq(s@p2, e1), 1)

  # list
  expect_equal(connect(c(e1, e2), ob_circle())@length, 2L)
  expect_equal(connect(ob_shape_list(c(e1, e2)), ob_circle())@length, 2L)
  expect_error(
    connect(list(e1, 2), ob_circle()),
    "Every item in `from` must be a ggdiagram shape, not a number\\."
  )

  expect_equal(connect(c(ob_line(slope = 3)), e1)@length, 1L)

  expect_equal(midpoint(e1, e2)@x, ob_point(0, 0)@x)

  # variances and covariances are Bezier curves from edge to edge
  v <- ob_variance(
    e1,
    theta = 20,
    where = 90,
    bend = 10,
    label = "hello"
  )
  expect_true(S7::S7_inherits(v, ob_bezier))
  expect_equal(v@label@label, "hello")
  vp <- v@p[[1]]
  expect_equal(ellipse_eq(vp[1], e1), 1)
  expect_equal(ellipse_eq(vp[vp@length], e1), 1)
  v <- ob_variance(
    e1,
    label = "hello",
    linewidth = 0.2,
    arrowhead_length = 2
  )
  expect_equal(c(v@linewidth, v@arrowhead_length), c(0.2, 2))

  cv <- ob_covariance(
    e1,
    e2,
    where = 90,
    bend = 10,
    label = "hello",
    linewidth = 0.2,
    arrowhead_length = 2
  )
  expect_true(S7::S7_inherits(cv, ob_bezier))
  cvp <- cv@p[[1]]
  expect_equal(ellipse_eq(cvp[1], e1), 1)
  expect_equal(ellipse_eq(cvp[cvp@length], e2), 1)
  expect_equal(c(cv@linewidth, cv@arrowhead_length), c(0.2, 2))
  cv <- ob_covariance(
    e1,
    e2,
    label = "hello",
    linewidth = 0.2,
    arrowhead_length = 2
  )
  expect_equal(cv@label@label, "hello")

  # placed shapes take their labels with them
  pe <- place(ob_ellipse(label = "e"), ob_circle(label = "c"))
  expect_equal(pe@center@xy, ob_point(3, 0)@xy)
  expect_equal(pe@label@center@xy, ob_point(3, 0)@xy)
  pc <- place(ob_circle(label = "a"), ob_point())
  expect_equal(pc@center@xy, ob_point(2, 0)@xy)
  expect_equal(pc@label@center@xy, ob_point(2, 0)@xy)
  expect_error(
    e1[1] <- ob_circle(),
    "The replacement value must be a <ob_ellipse> object"
  )
  e1[1] <- ob_ellipse(label = "e")
  expect_equal(e1@label@label, "e")
  expect_equal(e1@center@xy, ob_point(0, 0)@xy)
  e3 <- ob_ellipse(label = "e", id = "id3")
  e3["id3"] <- ob_ellipse()
  expect_equal(e3@id, "id3")
  e4 <- ob_ellipse(label = "e")
  e4[1] <- ob_ellipse(id = "id4")
  expect_equal(e4@id, "id4")
  e4[1] <- ob_ellipse(id = "id5")
  expect_equal(e4@id, "id5")
})

# data2shape ----
test_that("ob_ellipse data2shape", {
  d <- data.frame(x = 1, y = 2, a = 3, b = 2)
  e <- data2shape(d, ob_ellipse)
  expect_true(S7::S7_inherits(e, ob_ellipse))
  expect_equal(e@center@x, 1)
  expect_equal(e@center@y, 2)
  expect_equal(e@a, 3)
  expect_equal(e@b, 2)
})

test_that("fit draws an ellipse or superellipse through the corners of the padded box", {
  nodes <- ob_circle(ob_point(c(0, 3), c(0, 1)), radius = 0.5)
  # the padded box is 4.5 by 2.5, centered at (1.5, 0.5)
  corners <- ob_point(1.5 + c(-1, 1, 1, -1) * 2.25, 0.5 + c(-1, -1, 1, 1) * 1.25)
  on_curve <- \(s, m1, m2) {
    abs((corners@x - s@center@x) / s@a)^m1 + abs((corners@y - s@center@y) / s@b)^m2
  }
  e <- ob_ellipse(fit = nodes)
  expect_equal(e@center@xy, ob_point(1.5, 0.5)@xy)
  expect_equal(c(e@a, e@b), sqrt(2) * c(2.25, 1.25))
  expect_equal(on_curve(e, 2, 2), rep(1, 4))
  # superellipses keep the box's proportions and still pass through its
  # corners, so they are smaller the squarer they are
  s4 <- ob_ellipse(fit = nodes, m1 = 4)
  s10 <- ob_ellipse(fit = nodes, m1 = 10)
  expect_equal(on_curve(s4, 4, 4), rep(1, 4))
  expect_equal(on_curve(s10, 10, 10), rep(1, 4))
  expect_equal(s4@a / s4@b, 4.5 / 2.5)
  expect_lt(s10@a, s4@a)
  expect_lt(s4@a, e@a)
  s36 <- ob_ellipse(fit = nodes, m1 = 3, m2 = 6)
  expect_equal(on_curve(s36, 3, 6), rep(1, 4))
  # the drawn curve encloses the objects
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + e)$data[[1]]
  expect_lte(min(built$x), -0.5)
  expect_gte(max(built$y), 1.5)
  # presets take fit too
  o <- ob_observed(fit = nodes)
  expect_equal(o@m1, 15)
  expect_equal(o@a / o@b, 4.5 / 2.5)
  expect_error(ob_ellipse(fit = nodes, a = 2, x = 1), "Give `fit` or `a` and `x`")
  expect_error(ob_ellipse(fit = nodes, angle = 30), "Give `fit` or `angle`")
})

test_that("ob_array() takes the ellipse's own arguments in ...", {
  e <- ob_array(ob_ellipse(), k = 3, b = c(1, 2, 3), m1 = 2:4)
  expect_equal(e@b, c(1, 2, 3))
  expect_equal(e@m1, 2:4)
})

test_that("ob_array() passes `a` to the ellipse, not to `anchor`", {
  e <- ob_array(ob_ellipse(), k = 3, a = c(1, 2, 3))
  expect_equal(e@a, c(1, 2, 3))
  expect_equal(ob_array(ob_ellipse(), k = c(2, 2), a = 2)@a, rep(2, 4))
  # anchor still works by name, and k, sep, and where by position
  c3 <- ob_array(ob_circle(), 3, 0.5, "north", anchor = "west")
  expect_equal(c3@center@x, rep(1, 3))
  expect_equal(diff(c3@center@y), c(2.5, 2.5))
})

test_that("normal_at() points outward from rotated ellipses and superellipses", {
  skip_on_cran()
  for (ang in c(0, 30, 90, 270)) {
    e <- ob_ellipse(a = 2, b = 1, m1 = 4, angle = ang)
    for (t in c(0, 45, 100, 200, 300)) {
      n <- e@normal_at(t) - e@point_at(t)
      p <- e@point_at(t) - e@center
      expect_equal(n@r, 1)
      expect_gt(n@x * p@x + n@y * p@y, 0)
    }
  }
  # a square rotated a quarter turn has the same normals as one not rotated
  sq <- ob_ellipse(m1 = 10)
  sq90 <- ob_ellipse(m1 = 10, angle = 90)
  expect_equal(sq90@normal_at(30)@xy, sq@normal_at(30)@xy, tolerance = 1e-6)
})

test_that("the bounding box of a turned ellipse fits it", {
  size <- \(o) c(o@bounding_box@width, o@bounding_box@height)
  expect_equal(size(ob_ellipse(a = 2, b = 1, angle = 90)), c(2, 4))
  # half the width is sqrt(a^2 * cos(angle)^2 + b^2 * sin(angle)^2)
  expect_equal(
    size(ob_ellipse(a = 2, b = 1, angle = 30)),
    2 * sqrt(c(4 * 0.75 + 0.25, 4 * 0.25 + 0.75)),
    tolerance = 1e-4
  )
})
