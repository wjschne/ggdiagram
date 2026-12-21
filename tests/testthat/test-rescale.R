library(testthat)
library(ggdiagram)

# ob_point ----

test_that("rescale ob_point from origin", {
  p <- rescale(ob_point(2, 4), scale = 2)
  expect_equal(p@x, 4)
  expect_equal(p@y, 8)
})

test_that("rescale ob_point with custom origin", {
  # (3, 4) is (2, 2) from (1, 2); twice that from (1, 2) is (5, 6)
  p <- rescale(ob_point(3, 4), scale = 2, origin = ob_point(1, 2))
  expect_equal(p@x, 5)
  expect_equal(p@y, 6)
})

test_that("rescale leaves the origin where it is", {
  o <- ob_point(1, 2)
  expect_equal(rescale(o, scale = 3, origin = o)@xy, o@xy)
  p <- rescale(ob_point(c(3, 1), c(4, 2)), scale = 0, origin = o)
  expect_equal(p@x, c(1, 1))
  expect_equal(p@y, c(2, 2))
})

test_that("rescale ob_point keeps its style", {
  p <- rescale(ob_point(3, 4, color = "red"), scale = 2, origin = ob_point(1, 2))
  expect_equal(p@color, "red")
})

test_that("rescale ob_point scale = 1 is identity", {
  p <- rescale(ob_point(5, 7), scale = 1)
  expect_equal(p@x, 5)
  expect_equal(p@y, 7)
})

test_that("rescale ob_point scale = 0 collapses to (0, 0)", {
  p <- rescale(ob_point(5, 3), scale = 0)
  expect_equal(p@x, 0)
  expect_equal(p@y, 0)
})

test_that("rescale ob_point works on a vector of points", {
  p <- rescale(ob_point(c(1, 2, 3), c(4, 5, 6)), scale = 2)
  expect_equal(p@x, c(2, 4, 6))
  expect_equal(p@y, c(8, 10, 12))
})

# ob_circle ----

test_that("rescale ob_circle scales center and radius", {
  c1 <- rescale(ob_circle(center = ob_point(2, 0), radius = 1), scale = 3)
  expect_equal(c1@center@x, 6)
  expect_equal(c1@center@y, 0)
  expect_equal(c1@radius, 3)
})

test_that("rescale ob_circle with custom origin", {
  c1 <- rescale(ob_circle(ob_point(2, 0), radius = 2), scale = 2, origin = ob_point(1, 0))
  expect_equal(c1@center@x, 3)
  expect_equal(c1@center@y, 0)
  expect_equal(c1@radius, 4)
})

# ob_ngon ----

test_that("rescale ob_ngon scales center and radius", {
  ng <- rescale(ob_ngon(n = 4, center = ob_point(2, 0), radius = 1), scale = 3)
  expect_equal(ng@center@x, 6)
  expect_equal(ng@center@y, 0)
  expect_equal(ng@radius, 3)
})

test_that("rescale ob_ngon and ob_reuleaux with custom origin", {
  ng <- rescale(ob_ngon(n = 4, center = ob_point(3, 4), radius = 1), 2, ob_point(1, 2))
  expect_equal(ng@center@xy, ob_point(5, 6)@xy)
  expect_equal(ng@radius, 2)
  ru <- rescale(ob_reuleaux(center = ob_point(3, 4), radius = 1), 2, ob_point(1, 2))
  expect_equal(ru@center@xy, ob_point(5, 6)@xy)
  expect_equal(ru@radius, 2)
})

# ob_ellipse ----

test_that("rescale ob_ellipse scales center, a, and b", {
  e1 <- rescale(ob_ellipse(center = ob_point(2, 0), a = 2, b = 1), scale = 3)
  expect_equal(e1@center@x, 6)
  expect_equal(e1@center@y, 0)
  expect_equal(e1@a, 6)
  expect_equal(e1@b, 3)
})

test_that("rescale ob_ellipse with custom origin", {
  e1 <- rescale(ob_ellipse(ob_point(3, 4), a = 2, b = 1), 2, ob_point(1, 2))
  expect_equal(e1@center@xy, ob_point(5, 6)@xy)
  expect_equal(c(e1@a, e1@b), c(4, 2))
})

# ob_arc ----

test_that("rescale ob_arc scales center and radius, keeping its angles", {
  a <- rescale(ob_arc(ob_point(2, 0), radius = 1, start = 10, end = 80), scale = 3)
  expect_equal(a@center@xy, ob_point(6, 0)@xy)
  expect_equal(a@radius, 3)
  expect_equal(c(a@start@degree, a@end@degree), c(10, 80))
  a <- rescale(ob_arc(radius = 1:2, end = 90), scale = 3)
  expect_equal(a@radius, c(3, 6))
})

test_that("rescale ob_arc with custom origin keeps its style and label", {
  a <- ob_arc(ob_point(3, 4), radius = 1, end = 90, label = "A", color = "red")
  r <- rescale(a, scale = 2, origin = ob_point(1, 2))
  expect_equal(r@center@xy, ob_point(5, 6)@xy)
  expect_equal(r@radius, 2)
  expect_equal(r@color, "red")
  # the label stays at the middle of the arc
  expect_equal(r@label@center@xy, midpoint(r)@xy)
  expect_equal(r@label@center@xy, rescale(a@label@center, 2, ob_point(1, 2))@xy)
})

test_that("rescale ob_wedge keeps its type", {
  w <- rescale(ob_wedge(ob_point(1, 1), radius = 1, end = 45), scale = 2)
  expect_equal(w@center@xy, ob_point(2, 2)@xy)
  expect_equal(w@radius, 2)
  expect_equal(w@type, "wedge")
})

# ob_rectangle ----

test_that("rescale ob_rectangle scales center, width, and height", {
  r1 <- rescale(ob_rectangle(center = ob_point(1, 1), width = 4, height = 2), scale = 2)
  expect_equal(r1@center@x, 2)
  expect_equal(r1@center@y, 2)
  expect_equal(r1@width, 8)
  expect_equal(r1@height, 4)
})

test_that("rescale ob_rectangle with custom origin", {
  r1 <- rescale(ob_rectangle(ob_point(3, 4), width = 4, height = 2), 2, ob_point(1, 2))
  expect_equal(r1@center@xy, ob_point(5, 6)@xy)
  expect_equal(c(r1@width, r1@height), c(8, 4))
})

# ob_segment ----

test_that("rescale ob_segment scales both endpoints", {
  s1 <- rescale(ob_segment(ob_point(1, 0), ob_point(3, 0)), scale = 2)
  expect_equal(s1@p1@x, 2)
  expect_equal(s1@p1@y, 0)
  expect_equal(s1@p2@x, 6)
  expect_equal(s1@p2@y, 0)
})

test_that("rescale ob_segment with custom origin", {
  s1 <- rescale(
    ob_segment(ob_point(0, 0), ob_point(2, 0)),
    scale = 2,
    origin = ob_point(1, 0)
  )
  # the ends are 1 unit either side of the origin, and become 2 units
  expect_equal(s1@p1@x, -1)
  expect_equal(s1@p2@x, 3)
  expect_equal(c(s1@p1@y, s1@p2@y), c(0, 0))
})

# ob_polygon (ob_point_list) ----

test_that("rescale ob_polygon scales all vertices", {
  poly <- ob_polygon(ob_point(c(0, 1, 1, 0), c(0, 0, 1, 1)))
  poly2 <- rescale(poly, scale = 2)
  expect_equal(poly2@p[[1]]@x, c(0, 2, 2, 0))
  expect_equal(poly2@p[[1]]@y, c(0, 0, 2, 2))
})

test_that("rescale ob_polygon with custom origin", {
  poly <- ob_polygon(ob_point(c(0, 1, 1, 0), c(0, 0, 1, 1)))
  # scaled from its center, the unit square grows around it
  poly2 <- rescale(poly, scale = 2, origin = ob_point(0.5, 0.5))
  expect_equal(poly2@p[[1]]@x, c(-0.5, 1.5, 1.5, -0.5))
  expect_equal(poly2@p[[1]]@y, c(-0.5, -0.5, 1.5, 1.5))
})

# ob_function ----

test_that("rescale ob_function with custom origin", {
  f <- ob_function(\(x) x^2, origin = ob_point(3, 4))
  o <- ob_point(1, 2)
  f2 <- rescale(f, scale = 2, origin = o)
  expect_equal(f2@origin@xy, ob_point(5, 6)@xy)
  expect_equal(c(f2@x_scale, f2@y_scale), c(2, 2))
  # every point of the curve moves as a point would
  expect_equal(f2@point_at(1)@xy, rescale(f@point_at(1), 2, o)@xy)
})

# ob_shape_list ----

test_that("rescale ob_shape_list scales each element", {
  sl <- ob_shape_list(list(ob_point(1, 2), ob_circle(ob_point(1, 1), radius = 1)))
  sl2 <- rescale(sl, scale = 2)
  expect_equal(sl2[[1]]@x, 2)
  expect_equal(sl2[[1]]@y, 4)
  expect_equal(sl2[[2]]@center@x, 2)
  expect_equal(sl2[[2]]@center@y, 2)
  expect_equal(sl2[[2]]@radius, 2)
})

test_that("rescale ob_shape_list with custom origin", {
  sl <- ob_shape_list(list(ob_point(3, 4), ob_circle(ob_point(3, 4), radius = 1)))
  sl2 <- rescale(sl, scale = 2, origin = ob_point(1, 2))
  expect_equal(sl2[[1]]@xy, ob_point(5, 6)@xy)
  expect_equal(sl2[[2]]@center@xy, ob_point(5, 6)@xy)
  expect_equal(sl2[[2]]@radius, 2)
})

# labels ----

test_that("labels move with their shapes", {
  skip_on_cran()
  o <- ob_point(1, 2)
  expect_labels_follow(
    \(s) rescale(s, 2, origin = o),
    \(p) rescale(p, 2, origin = o)
  )
})

test_that("rescale() moves a label's center and keeps its size and angle", {
  l <- ob_label("a", center = ob_point(3, 4), angle = 30, size = 20)
  r <- rescale(l, 2, origin = ob_point(1, 2))
  expect_equal(r@center@xy, ob_point(5, 6)@xy)
  expect_equal(r@size, l@size)
  expect_equal(r@angle, l@angle)
  expect_equal(rescale(l, 2)@center@xy, ob_point(6, 8)@xy)
})
