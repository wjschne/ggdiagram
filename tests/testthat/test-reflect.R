library(testthat)
library(ggdiagram)

# the drawn points of an object
drawn <- function(s) {
  b <- ggplot2::ggplot_build(ggdiagram() + s)
  d <- do.call(rbind, lapply(b$data, \(d) {
    data.frame(
      x = unlist(d[intersect(c("x", "xend"), names(d))]),
      y = unlist(d[intersect(c("y", "yend"), names(d))])
    )
  }))
  d[is.finite(d$x) & is.finite(d$y), ]
}

# the largest distance from a point of a to the nearest point of b, both ways
set_gap <- function(a, b) {
  one <- \(a, b) max(apply(a, 1, \(r) min(sqrt((b$x - r[1])^2 + (b$y - r[2])^2))))
  max(one(a, b), one(b, a))
}

# reflected coordinates of a data frame of points, by hand
mirror_xy <- function(d, a, b, c) {
  k <- 2 * (a * d$x + b * d$y + c) / (a^2 + b^2)
  data.frame(x = d$x - k * a, y = d$y - k * b)
}

slanted <- ob_line(slope = 0.5, intercept = 1) # x - 2y + 2 = 0, up to scale

# Points and lines ----

test_that("reflect() mirrors points across lines and through points", {
  # the default is the y-axis
  expect_equal(reflect(ob_point(2, 3)), ob_point(-2, 3))
  expect_equal(reflect(ob_point(2, 3), ob_line(intercept = 1)), ob_point(2, -1))
  expect_equal(reflect(ob_point(2, 3), ob_point(1, 1)), ob_point(0, -1))
  # across y = x, x and y trade places
  p <- reflect(ob_point(c(1, 2), c(3, 5)), ob_line(slope = 1))
  expect_equal(p@x, c(3, 5))
  expect_equal(p@y, c(1, 2))
  # a segment's line is the mirror
  s <- ob_segment(ob_point(0, 1), ob_point(4, 1))
  expect_equal(reflect(ob_point(2, 3), s), ob_point(2, -1))
  # twice is the same
  q <- ob_point(1.3, -0.4)
  expect_equal(reflect(reflect(q, slanted), slanted), q)
  # the mirror's points stay put, and others are as far on the other side
  on <- slanted@point_at_x(3)
  expect_equal(reflect(on, slanted), on)
  r <- reflect(q, slanted)
  expect_equal(distance(r, slanted), distance(q, slanted))
  # style, id, and new properties
  styled <- reflect(ob_point(1, 1, color = "red", id = "a"), size = 4)
  expect_identical(styled@color, "red")
  expect_identical(styled@id, "a")
  expect_identical(styled@size, 4)
})

test_that("reflect() mirrors lines", {
  expect_equal(reflect(ob_line(xintercept = 2))@xintercept, -2)
  l <- ob_line(slope = 2, intercept = 1)
  r <- reflect(l, ob_line(intercept = 0))
  expect_equal(r@slope, -2)
  expect_equal(r@intercept, -1)
  # through a point, a parallel line on the other side
  p <- reflect(l, ob_point(1, 0))
  expect_equal(p@slope, 2)
  expect_equal(p@intercept, l@intercept - 2 * (l@intercept + 2))
  # any line: reflected points of the line are on the reflected line
  pts <- l@point_at_x(c(-1, 0, 3))
  r <- reflect(l, slanted)
  rp <- reflect(pts, slanted)
  expect_equal(r@a * rp@x + r@b * rp@y + r@c, c(0, 0, 0))
})

# Segments ----

test_that("reflect() mirrors segments, keeping their arrows and labels", {
  s <- ob_segment(ob_point(0, 0), ob_point(3, 1), arrow_head = arrowhead(), label = "a")
  r <- reflect(s, slanted)
  expect_equal(r@p1, reflect(s@p1, slanted))
  expect_equal(r@p2, reflect(s@p2, slanted))
  expect_identical(r@arrow_head, s@arrow_head)
  expect_equal(r@label@center, reflect(s@label@center, slanted))
  # a sloped label lies along the reflected segment, not upside down
  sl <- ob_segment(ob_point(0, 0), ob_point(3, 1), label = ob_label("a"), label_sloped = TRUE)
  r <- reflect(sl)
  expect_equal(r@label@angle@degree %% 180, r@line@angle@degree %% 180, tolerance = 1e-8)
  expect_true(abs(r@label@angle@degree) <= 90)
  expect_equal(r@label@angle@degree, -s@line@angle@degree, tolerance = 1e-8)
  # new properties
  expect_identical(reflect(s, color = "red")@color, "red")
})

# Shapes with centers ----

test_that("reflect() mirrors shapes with centers, keeping their class", {
  skip_on_cran()
  shapes <- list(
    ob_circle(ob_point(2, 1), radius = 1, n = 360),
    ob_ellipse(ob_point(2, 1), a = 2, b = 1, angle = 20),
    ob_rectangle(ob_point(3, 1), width = 2, height = 1, angle = 15),
    ob_ngon(ob_point(2, 2), n = 5, angle = 10),
    ob_star(ob_point(2, 2), angle = 12),
    ob_reuleaux(ob_point(2, 2), n = 5, angle = 7),
    ob_arc(ob_point(2, 0), start = 10, end = 130),
    ob_wedge(ob_point(2, 0), start = 10, end = 130)
  )
  mirrors <- list(
    ob_line(xintercept = 0.5),
    ob_line(intercept = -1),
    ob_line(slope = 1)
  )
  for (s in shapes) {
    for (m in mirrors) {
      r <- reflect(s, m)
      expect_identical(class(r), class(s))
      want <- mirror_xy(drawn(s), m@a, m@b, m@c)
      expect_lt(set_gap(drawn(r), want), 1e-8)
    }
    # through a point, as a turn of 180 degrees about it
    expect_lt(
      set_gap(drawn(reflect(s, ob_point(1, 1))), drawn(rotate(s, 180, origin = ob_point(1, 1)))),
      1e-8
    )
  }
  # the angles of shapes are mirrored
  e <- reflect(ob_ellipse(a = 2, b = 1, angle = 20), ob_line(intercept = 0))
  expect_equal(e@angle@degree, -20)
  # a circle drawn at its own angles, compared by its equation
  cr <- reflect(ob_circle(ob_point(2, 1), radius = 1.5), slanted)
  expect_equal(cr@center, reflect(ob_point(2, 1), slanted))
  expect_equal(cr@radius, 1.5)
})

test_that("reflect() keeps an arc's arrows at the same ends", {
  a <- ob_arc(ob_point(2, 0), start = 10, end = 130, arrow_head = arrowhead())
  for (m in list(ob_line(xintercept = 0), slanted, ob_point(1, 1))) {
    r <- reflect(a, m)
    expect_equal(r@start_point@xy, reflect(a@start_point, m)@xy, tolerance = 1e-10)
    expect_equal(r@end_point@xy, reflect(a@end_point, m)@xy, tolerance = 1e-10)
    expect_identical(r@arrow_head, a@arrow_head)
  }
  # across a line, it runs the other way
  r <- reflect(a)
  expect_equal(r@theta@degree, -a@theta@degree)
})

test_that("reflect() moves intercepts and keeps them upright", {
  i <- ob_intercept(ob_point(2, 2))
  r <- reflect(i, ob_line(intercept = 0))
  expect_equal(r@center, ob_point(2, -2))
  expect_equal(r@angle, i@angle)
  expect_equal(r@top@xy, (ob_point(2, -2) + (i@top - i@center))@xy)
})

test_that("reflect() moves labels of shapes, and keeps their own angle", {
  c1 <- ob_circle(ob_point(2, 1), label = ob_label("A", angle = 30))
  r <- reflect(c1)
  expect_equal(r@label@center, reflect(c1@label@center))
  expect_equal(r@label@angle, c1@label@angle)
  l <- reflect(ob_label("A", center = ob_point(1, 2), angle = 30), color = "red")
  expect_equal(l@center, ob_point(-1, 2))
  expect_equal(l@angle, 30)
  expect_identical(l@color, "red")
})

# Point lists, braces, functions, and lists ----

test_that("reflect() mirrors polygons, paths, and Bezier curves", {
  p <- ob_point(c(1, 3, 2), c(0, 0, 2))
  for (s in list(ob_polygon(p), ob_path(p), ob_bezier(p))) {
    r <- reflect(s, slanted, color = "red")
    expect_identical(class(r), class(s))
    expect_equal(r@p[[1]], reflect(p, slanted))
    expect_identical(r@color, "red")
  }
  # bound, each is reflected
  b <- bind(c(ob_polygon(p), ob_polygon(p + ob_point(5, 0))))
  r <- reflect(b)
  expect_equal(r@p[[2]]@x, -(p@x + 5))
})

test_that("reflect() mirrors braces and functions", {
  skip_on_cran()
  m <- slanted
  b <- ob_brace(ob_point(0, 0), ob_point(3, 1))
  r <- reflect(b, m)
  expect_equal(r@depth, -b@depth)
  expect_lt(set_gap(drawn(r), mirror_xy(drawn(b), m@a, m@b, m@c)), 1e-8)
  # through a point, it is turned, not flipped
  expect_equal(reflect(b, ob_point(1, 1))@depth, b@depth)
  f <- ob_function(sin, xlim = c(0, 3), origin = ob_point(1, 1), angle = 20, x_scale = 0.5)
  r <- reflect(f, m)
  expect_equal(r@y_scale, -f@y_scale)
  expect_lt(set_gap(drawn(r), mirror_xy(drawn(f), m@a, m@b, m@c)), 1e-8)
  expect_equal(reflect(f, ob_point(1, 1))@y_scale, f@y_scale)
})

test_that("reflect() mirrors shape lists and bound shapes", {
  sl <- ob_shape_list(list(ob_circle(ob_point(2, 0)), ob_point(1, 1)))
  r <- reflect(sl)
  expect_s7_class(r, ob_shape_list)
  expect_equal(r[[1]]@center, ob_point(-2, 0))
  expect_equal(r[[2]], ob_point(-1, 1))
  circles <- ob_circle(ob_point(1:3, 0), radius = 0.5)
  expect_equal(reflect(circles)@center@x, -(1:3))
})

test_that("reflect() stops for bad mirrors", {
  expect_error(reflect(ob_point(1, 1), 2), "must be an")
  expect_error(reflect(ob_point(1, 1), ob_point(1:2, 0)), "one point")
  expect_error(reflect(ob_point(1, 1), ob_line(xintercept = 1:2)), "one line")
  expect_error(
    reflect(ob_point(1, 1), ob_segment(ob_point(0, 0), ob_point(0, 0))),
    "nonzero length"
  )
})

test_that("a bad mirror's error names reflect(), for shapes and shape lists", {
  flat <- ob_segment(ob_point(0, 0), ob_point(0, 0))
  e <- tryCatch(reflect(ob_circle(), flat), error = function(e) e)
  expect_identical(as.character(conditionCall(e)[[1]]), "reflect")
  e <- tryCatch(reflect(ob_shape_list(list(ob_circle())), flat), error = function(e) e)
  expect_identical(as.character(conditionCall(e)[[1]]), "reflect")
  expect_match(conditionMessage(e), "nonzero length")
})
