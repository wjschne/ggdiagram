# construction ----

test_that("ob_cloud() has defaults and fits its box", {
  cl <- ob_cloud()
  expect_true(S7::S7_inherits(cl, ob_cloud))
  expect_true(S7::S7_inherits(cl, centerpoint))
  expect_equal(c(cl@width, cl@height, cl@puffs, cl@puff_arc), c(2, 1, 10, 135))
  bb <- cl@bounding_box
  expect_equal(c(bb@width, bb@height), c(2, 1), tolerance = 1e-8)
  expect_equal(c(bb@center@x, bb@center@y), c(0, 0), tolerance = 1e-8)
  # an odd number of puffs is centered in its box too
  bb <- ob_cloud(ob_point(3, 1), puffs = 7, width = 3, height = 2)@bounding_box
  expect_equal(c(bb@width, bb@height), c(3, 2), tolerance = 1e-8)
  expect_equal(c(bb@center@x, bb@center@y), c(3, 1), tolerance = 1e-8)
})

test_that("ob_cloud() is vectorized and checks its arguments", {
  cl <- ob_cloud(ob_point(c(0, 4), 0), puffs = c(8, 12), label = c("a", "b"))
  expect_equal(cl@length, 2)
  expect_equal(cl@puffs, c(8, 12))
  expect_equal(ob_cloud(x = 2)@center@xy, ob_point(2, 0)@xy)
  expect_error(ob_cloud(width = 0), "must be positive")
  expect_error(ob_cloud(puffs = 2), "at least 3")
  expect_error(ob_cloud(puffs = 4.5), "whole number")
  expect_error(ob_cloud(puff_arc = 360), "less than 360")
  cl <- ob_cloud(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(c(cl@fill, cl@color), c("gold", "blue"))
})

# geometry ----

test_that("puffs are arcs of puff_arc degrees, and the cloud is symmetric", {
  cl <- ob_cloud(puffs = 8, puff_arc = 150)
  v <- cl@vertices
  # 12 points per puff
  expect_equal(v@length, 8 * 12)
  # symmetric about the x-axis
  expect_equal(sort(round(v@y, 8)), sort(round(-v@y, 8)))
  # each puff is an arc of a circle through 13 points (12 and the next
  # puff's first), turning by puff_arc in all
  p <- v[1:13]
  ctr <- circle_from_3_points(p[1], p[7], p[13])
  expect_equal(distance(p, ctr@center), rep(ctr@radius, 13), tolerance = 1e-8)
  turn <- (p[13] - ctr@center)@theta - (p[1] - ctr@center)@theta
  expect_equal((c(turn) * 360) %% 360, 150, tolerance = 1e-8)
  # it fills most of its box
  expect_true(cl@area > 0.7 * 2 && cl@area < 2)
  expect_equal(cl@perimeter, sum(distance(cl@segment)))
  # turned, the bounding box is that of the turned outline
  r <- ob_cloud(angle = 90)@bounding_box
  expect_equal(c(r@width, r@height), c(1, 2), tolerance = 1e-8)
})

test_that("point_at, normal_at, and the compass points are on the edge", {
  cl <- ob_cloud()
  expect_equal(inside(cl@point_at(seq(0, 350, 10)), cl), rep(0, 36))
  expect_equal(cl@east@x, 1, tolerance = 1e-8)
  expect_equal(cl@point_at(c(0, NA))@x, c(1, NA), tolerance = 1e-8)
  n <- cl@normal_at(0)
  expect_equal(n@xy, ob_point(2, 0)@xy, tolerance = 1e-8)
  expect_equal(distance(cl@east, cl@tangent_at(0)), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside() and intersection() follow the puffs", {
  skip_on_cran()
  cl <- ob_cloud()
  expect_equal(inside(ob_point(c(0, 3, 0.99), c(0, 0, 0)), cl), c(1, -1, 1))
  i <- intersection(ob_line(slope = 0, intercept = 0), cl)
  expect_equal(sort(i@x), c(-1, 1), tolerance = 1e-8)
  i <- intersection(cl, ob_segment(ob_point(0, 0), ob_point(5, 0)))
  expect_equal(i@xy, ob_point(1, 0)@xy, tolerance = 1e-8)
  i <- intersection(cl, ob_circle(radius = 0.8))
  expect_equal(distance(i, ob_point(0, 0)), rep(0.8, i@length), tolerance = 1e-8)
  expect_equal(inside(i, cl), rep(0, i@length))
  expect_equal(intersection(ob_circle(radius = 0.8), cl)@length, i@length)
  i <- intersection(cl, ob_ellipse(a = 0.9, b = 0.2))
  expect_equal(i@x^2 / 0.81 + i@y^2 / 0.04, rep(1, i@length), tolerance = 1e-8)
  i <- intersection(cl, ob_cloud(ob_point(1.5, 0)))
  expect_true(i@length >= 2)
  expect_equal(inside(i, cl), rep(0, i@length))
  expect_equal(intersection(ob_line(xintercept = 5), cl)@length, 0)
})

# transformations ----

test_that("transformations keep a cloud when they can", {
  cl <- ob_cloud(ob_point(1, 0), angle = 10, label = "a")
  expect_equal(nudge(cl, 1, 1)@center@xy, ob_point(2, 1)@xy)
  r <- rescale(cl, 2)
  expect_equal(c(r@width, r@height), c(4, 2))
  m <- reflect(cl, ob_line(xintercept = 0))
  expect_true(S7::S7_inherits(m, ob_cloud))
  # the image of the outline is the outline of the image
  expect_equal(
    sort(round(m@vertices@x, 6)),
    sort(round(-cl@vertices@x, 6))
  )
  s <- stretch(cl, -2, 2)
  expect_true(S7::S7_inherits(s, ob_cloud))
  expect_equal(c(s@width, s@height), c(4, 2))
  expect_true(S7::S7_inherits(stretch(cl, 2, 1), ob_polygon))
})

# subsetting, arrays, and drawing ----

test_that("[, bind(), and ob_array() keep each cloud", {
  cl <- ob_cloud(ob_point(c(0, 5), 0), puffs = c(8, 12), id = c("a", "b"))
  expect_equal(cl["b"]@puffs, 12)
  b <- bind(list(ob_cloud(), ob_cloud(puff_arc = 160)))
  expect_equal(b@puff_arc, c(135, 160))
  a <- ob_array(ob_cloud(puffs = 7), k = 3, sep = 0.5)
  expect_equal(a@length, 3)
  expect_equal(a@puffs, rep(7, 3))
})

test_that("clouds draw with labels, and print with their geometry", {
  skip_on_cran()
  cl <- ob_cloud(label = "L", fill = "gold")
  expect_length(cl@geom(), 2)
  b <- ggplot2::ggplot_build(ggdiagram() + cl)
  expect_equal(nrow(b$data[[1]]), 120)
  expect_false(any(c("puffs", "width") %in% names(get_tibble(cl))))
  expect_output(print(cl), "puff_arc")
  expect_output(str(cl), "puffs")
})
