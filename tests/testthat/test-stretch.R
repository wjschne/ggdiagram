# Arguments ----

test_that("stretch() and slant() check their arguments", {
  expect_error(stretch(ob_point(), x_scale = 0), "x_scale")
  expect_error(stretch(ob_point(), y_scale = "a"), "y_scale")
  expect_error(slant(ob_point(), x_slant = NA), "x_slant")
  expect_error(slant(ob_point(), x_slant = 1, y_slant = 1), "flatten")
  expect_error(stretch(ob_point(), 2, origin = ob_point(1:2, 0)), "origin")
  expect_equal(
    stretch(ob_point(1, 1), 2, origin = c(1, 0)),
    stretch(ob_point(1, 1), 2, origin = ob_point(1, 0))
  )
})

# Points, lines, segments, labels ----

test_that("points move away from or toward the origin", {
  p <- ob_point(c(1, 2), c(3, -1))
  s <- stretch(p, 2, 0.5, origin = ob_point(1, 1))
  expect_equal(s@x, c(1, 3))
  expect_equal(s@y, c(2, 0))
  s <- slant(p, x_slant = 0.5, y_slant = 1)
  expect_equal(s@x, c(2.5, 1.5))
  expect_equal(s@y, c(4, 1))
  expect_equal(stretch(ob_point(1, 1, color = "red"), 2)@color, "red")
  expect_equal(stretch(ob_point(1, 1), 2, color = "blue")@color, "blue")
})

test_that("a line goes through the images of its points", {
  l <- ob_line(slope = 2, intercept = 1)
  pts <- ob_point(c(-1, 0, 3), c(-1, 1, 7))
  for (f in list(\(x) stretch(x, 2, -0.5, origin = ob_point(1, 2)), \(x) slant(x, 0.3, 0.2))) {
    l2 <- f(l)
    p2 <- f(pts)
    expect_equal(l2@a * p2@x + l2@b * p2@y + l2@c, c(0, 0, 0), tolerance = 1e-12)
  }
})

test_that("segments move their ends and sloped labels", {
  s <- ob_segment(ob_point(0, 0), ob_point(1, 1), label = "a", label_sloped = TRUE)
  s2 <- stretch(s, 2, 1)
  expect_equal(s2@p2@x, 2)
  expect_equal(s2@label@center@x, 1)
  expect_equal(s2@label@angle@degree, atan2(1, 2) * 180 / pi)
})

test_that("labels move but keep their angle and size", {
  l <- ob_label("a", center = ob_point(1, 1), angle = 30, size = 20)
  l2 <- stretch(l, 3, 2)
  expect_equal(l2@center@x, 3)
  expect_equal(l2@center@y, 2)
  expect_equal(l2@angle, l@angle)
  expect_equal(l2@size, 20)
})

# Circles and ellipses ----

test_that("circles stay circles when stretched evenly and become ellipses otherwise", {
  cc <- ob_circle(ob_point(1, 1), radius = 2, label = "c", fill = "red")
  c2 <- stretch(cc, -1.5, 1.5)
  expect_true(S7::S7_inherits(c2, ob_circle))
  expect_equal(c2@radius, 3)
  expect_equal(c2@center@x, -1.5)

  e <- stretch(cc, 2, 0.5)
  expect_true(S7::S7_inherits(e, ob_ellipse))
  expect_equal(c(e@a, e@b), c(4, 1))
  expect_equal(e@angle@degree %% 180, 0, tolerance = 1e-9)
  expect_equal(e@fill, "red")
  expect_equal(e@label@label, "c")
  expect_equal(e@label@center@x, 2)

  e <- slant(cc, 1)
  # the area grows by det(A), which is 1 here
  expect_equal(e@a * e@b, 4, tolerance = 1e-9)
  # its points are the images of the circle's
  th <- degree(c(0, 77, 200))
  pt <- slant(cc@point_at(th), 1)
  u <- pt@x - e@center@x
  v <- pt@y - e@center@y
  phi <- e@angle@radian
  q <- ((u * cos(phi) + v * sin(phi)) / e@a)^2 +
    ((-u * sin(phi) + v * cos(phi)) / e@b)^2
  expect_equal(q, c(1, 1, 1), tolerance = 1e-9)
})

test_that("ellipses stay ellipses, and superellipses when their axes stay square", {
  e <- ob_ellipse(a = 2, b = 1, angle = 90)
  e2 <- stretch(e, 3, 2)
  expect_true(S7::S7_inherits(e2, ob_ellipse))
  expect_equal(c(e2@a, e2@b), c(4, 3))

  e3 <- slant(ob_ellipse(a = 2, b = 1, angle = 30), 0.5)
  expect_true(S7::S7_inherits(e3, ob_ellipse))
  expect_equal(e3@a * e3@b, 2, tolerance = 1e-9)

  se <- ob_ellipse(a = 2, b = 1, m1 = 4)
  se2 <- stretch(se, 2, 3)
  expect_true(S7::S7_inherits(se2, ob_ellipse))
  expect_equal(c(se2@a, se2@b, se2@m1), c(4, 3, 4))
  expect_true(S7::S7_inherits(slant(se, 0.5), ob_polygon))
})

# Rectangles ----

test_that("rectangles stay rectangles while their sides stay square", {
  r <- ob_rectangle(ob_point(1, 0), width = 2, height = 1, vertex_radius = 0.1)
  r2 <- stretch(r, 2, 3)
  expect_true(S7::S7_inherits(r2, ob_rectangle))
  expect_equal(c(r2@width, r2@height, r2@center@x), c(4, 3, 2))
  expect_equal(r2@vertex_radius, 0.1)

  r90 <- stretch(ob_rectangle(width = 2, height = 1, angle = 90), 2, 3)
  # its width now runs up, stretched 3 times
  expect_equal(c(r90@width, r90@height), c(6, 2))

  p <- slant(r, 0.5)
  expect_true(S7::S7_inherits(p, ob_polygon))
  expect_equal(p@vertex_radius, 0.1)
  corners <- slant(ob_point(c(2, 0, 0, 2), c(0.5, 0.5, -0.5, -0.5)), 0.5)
  expect_equal(p@p[[1]]@xy, corners@xy, ignore_attr = TRUE)

  expect_true(S7::S7_inherits(stretch(rotate(r, 30), 2, 1), ob_polygon))
})

test_that("shapes of one object change class together", {
  r <- ob_rectangle(ob_point(c(0, 3), 0), angle = c(0, 30))
  p <- stretch(r, 2, 1)
  expect_true(S7::S7_inherits(p, ob_polygon))
  expect_equal(p@length, 2)
})

# Regular polygons, stars, Reuleaux polygons, intercepts ----

test_that("regular polygons and stars stay so when stretched evenly", {
  skip_on_cran()
  g <- ob_ngon(ob_point(1, 0), n = 5, radius = 1, angle = 10)
  g2 <- stretch(g, -2, 2)
  expect_true(S7::S7_inherits(g2, ob_ngon))
  expect_equal(g2@radius, 2)
  v <- stretch(g@vertices, -2, 2)
  # the same vertices, perhaps in another order
  expect_equal(
    sort(round(g2@vertices@x, 9)),
    sort(round(v@x, 9))
  )
  expect_equal(sort(round(g2@vertices@y, 9)), sort(round(v@y, 9)))

  p <- stretch(g, 2, 1)
  expect_true(S7::S7_inherits(p, ob_polygon))
  expect_equal(p@p[[1]]@x, stretch(g@vertices, 2, 1)@x)

  s <- stretch(ob_star(radius = 1, inner_radius = 0.4), 3, 3)
  expect_equal(c(s@radius, s@inner_radius), c(3, 1.2))
  expect_true(S7::S7_inherits(stretch(ob_reuleaux(), 2, 1), ob_polygon))
  expect_true(S7::S7_inherits(stretch(ob_reuleaux(), 2, 2), ob_reuleaux))
})

test_that("intercepts stay upright", {
  i <- ob_intercept(width = 1)
  expect_true(S7::S7_inherits(stretch(i, 2, 2), ob_intercept))
  expect_equal(stretch(i, 2, 2)@width, 2)
  expect_true(S7::S7_inherits(stretch(i, -2, 2), ob_intercept))
  expect_true(S7::S7_inherits(stretch(i, 2, -2), ob_polygon))
})

# Arcs ----

test_that("arcs stay arcs when stretched evenly, running the other way when mirrored", {
  skip_on_cran()
  a <- ob_arc(ob_point(1, 0), radius = 1, start = 0, end = 120)
  a2 <- stretch(a, 2, 2)
  expect_equal(c(a2@radius, a2@start@degree, a2@end@degree), c(2, 0, 120))
  m <- stretch(a, -1, 1)
  expect_true(S7::S7_inherits(m, ob_arc))
  expect_equal(c(m@start@degree, m@end@degree), c(180, 60))

  p <- stretch(a, 2, 1)
  expect_true(S7::S7_inherits(p, ob_path))
  expect_equal(p@p[[1]]@x[1], 4)
  expect_true(S7::S7_inherits(stretch(ob_wedge(), 2, 1), ob_polygon))
  expect_true(S7::S7_inherits(slant(ob_circular_segment(), 1), ob_polygon))
})

# Functions and braces ----

test_that("functions keep their class while their axes stay square", {
  f <- ob_function(\(x) x^2, xlim = c(-1, 1))
  f2 <- stretch(f, 2, -3)
  expect_true(S7::S7_inherits(f2, ob_function))
  expect_equal(c(f2@x_scale, f2@y_scale), c(2, -3))
  expect_true(S7::S7_inherits(slant(f, 0.5), ob_path))
})

test_that("braces scale across their length, and flip when mirrored", {
  b <- ob_brace(ob_point(0, 0), ob_point(2, 0), depth = 0.2)
  expect_equal(stretch(b, 1, 2)@depth, 0.4)
  expect_equal(stretch(b, -1, 1)@depth, -0.2)
  expect_equal(stretch(b, 3, 1)@p2@x, 6)
})

# Shades, patterns, shadows ----

test_that("shades and patterns turn with their shapes, and shadows do not", {
  r <- ob_rectangle(
    shade = shade_linear(c("white", "red"), angle = 0),
    pattern = pattern_lines(angle = 45),
    shadow = shadow_drop()
  )
  m <- stretch(r, -1, 1)
  expect_equal(m@shade[[1]]@angle, 180)
  expect_equal(m@pattern[[1]]@angle, 135)
  expect_equal(m@shadow, list(shadow_drop()))

  # stretched, lines at 45 degrees lean as the shape's diagonals do
  s <- stretch(r, 2, 1)
  expect_equal(s@pattern[[1]]@angle, atan2(1, 2) * 180 / pi)
  # and a linear shade stays across the same parts
  expect_equal(s@shade[[1]]@angle, 0)

  radial <- ob_circle(shade = shade_radial(c("white", "red"), center = c(0.2, 0.7)))
  expect_equal(stretch(radial, -2, 1)@shade[[1]]@center, c(0.8, 0.7))
})

# Shape lists ----

test_that("shape lists stretch each shape", {
  sl <- ob_shape_list(list(ob_circle(), ob_rectangle()))
  s <- stretch(sl, 2, 1)
  expect_true(S7::S7_inherits(s[[1]], ob_ellipse))
  expect_true(S7::S7_inherits(s[[2]], ob_rectangle))
})

# Style arguments of the other transformations ----

test_that("nudge() and rescale() set the properties given in ...", {
  shapes <- list(
    ob_point(1, 1),
    ob_circle(),
    ob_rectangle(),
    ob_polygon(ob_point(c(0, 1, 1), c(0, 0, 1))),
    ob_segment(ob_point(0, 0), ob_point(1, 1)),
    ob_label("a"),
    ob_brace(ob_point(0, 0), ob_point(1, 0)),
    ob_function(\(x) x^2, xlim = c(-1, 1))
  )
  for (s in shapes) {
    n <- nudge(s, x = 1, y = 2, color = "red")
    expect_equal(n@color, "red")
    expect_equal(nudge(s, 1, color = "red")@color, "red")
    expect_equal(nudge(s, y = 1, color = "red")@color, "red")
    r <- rescale(s, 2, color = "red")
    expect_equal(r@color, "red")
  }
  expect_equal(nudge(ob_circle(), ob_point(1, 0), fill = "gold")@fill, "gold")
  expect_equal(nudge(ob_circle(), x = 1)@center@x, 1)
  expect_equal(rescale(ob_circle(), 2)@radius, 2)

  sl <- rescale(ob_shape_list(list(ob_circle(), ob_rectangle())), 2, color = "red")
  expect_equal(sl[[2]]@color, "red")
})

# Any matrix ----

test_that("transform_shape() applies a matrix, as stretch() and slant() do", {
  r <- ob_rectangle(ob_point(1, 1), width = 2, height = 1, label = "r")
  expect_equal(
    transform_shape(r, diag(c(2, 3)), origin = ob_point(1, 0)),
    stretch(r, 2, 3, origin = ob_point(1, 0))
  )
  expect_equal(
    transform_shape(r, matrix(c(1, 0.2, 0.5, 1), 2)),
    slant(r, 0.5, 0.2)
  )
  # a rotation keeps a circle a circle, turned about the origin
  th <- pi / 6
  rot <- matrix(c(cos(th), sin(th), -sin(th), cos(th)), 2)
  cc <- transform_shape(ob_circle(ob_point(2, 0), radius = 1), rot)
  expect_true(S7::S7_inherits(cc, ob_circle))
  expect_equal(c(cc@center@x, cc@center@y), c(2 * cos(th), 2 * sin(th)))
  p <- transform_shape(ob_point(1, 2), matrix(1:4, 2), color = "red")
  expect_equal(c(p@x, p@y), c(7, 10))
  expect_equal(p@color, "red")
  # an integer matrix works too
  expect_equal(transform_shape(ob_point(1, 1), diag(2L))@x, 1)
})

test_that("transform_shape() checks its matrix", {
  expect_error(transform_shape(ob_point(), 1:4), "2 by 2")
  expect_error(transform_shape(ob_point(), diag(3)), "2 by 2")
  expect_error(transform_shape(ob_point(), matrix(c(1, NA, 0, 1), 2)), "2 by 2")
  expect_error(transform_shape(ob_point(), matrix(c(1, 2, 2, 4), 2)), "nonzero determinant")
  expect_error(transform_shape(ob_point(), diag(2), origin = "a"), "origin")
})
