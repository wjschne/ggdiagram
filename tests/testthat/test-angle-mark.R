o <- ob_point(0, 0)
ends <- \(m, i = 1) {
  p <- m@p[[i]]
  list(x = p@x, y = p@y)
}

test_that("ob_angle_mark() draws an arc from the first side to the second", {
  skip_on_cran()
  m <- ob_angle_mark(ob_point(4, 0), o, ob_polar(degree(60), r = 4))
  expect_true(S7::S7_inherits(m, ob_path))
  expect_equal(m@length, 1)
  e <- ends(m)
  # the radius is a quarter of the shortest side
  expect_equal(sqrt(e$x^2 + e$y^2), rep(1, length(e$x)))
  expect_equal(atan2(e$y, e$x)[c(1, length(e$x))], c(0, pi / 3))
  # the other way around, it runs the other way
  b <- ends(ob_angle_mark(ob_polar(degree(60), r = 4), o, ob_point(4, 0)))
  expect_equal(rev(b$x), e$x)
  # across the direction where angles start over
  w <- ends(ob_angle_mark(ob_polar(degree(170)), o, ob_polar(degree(-170)), radius = 1))
  expect_true(all(w$x < -0.98))
  # reflex goes the long way
  r <- ends(ob_angle_mark(ob_point(4, 0), o, ob_polar(degree(60), r = 4), reflex = TRUE))
  expect_equal(c(r$x[1], r$y[1]), c(1, 0))
  expect_lt(min(r$x), -0.99)
  expect_lt(r$y[2], 0)
})

test_that("right angles get a square", {
  v <- ob_point(1, 2)
  a <- ob_point(5, 2)
  b <- ob_point(1, 6)
  e <- ends(ob_angle_mark(a, v, b, radius = sqrt(2)))
  expect_equal(e, list(x = c(2, 2, 1), y = c(2, 3, 3)))
  expect_gt(length(ends(ob_angle_mark(a, v, b, square = FALSE))$x), 3)
  expect_gt(length(ends(ob_angle_mark(a, v, b, reflex = TRUE))$x), 3)
  # a turned right angle is still one
  tilt <- rotate(ob_point(c(4, 0), c(0, 3)), degree(37.3))
  expect_length(ends(ob_angle_mark(tilt[1], o, tilt[2]))$x, 3)
})

test_that("one call marks many angles with one radius", {
  p <- ob_point(c(0, 6, 0), c(0, 0, 3.6))
  m <- ob_angle_mark(p[c(3, 1, 2)], p, p[c(2, 3, 1)], label = TRUE, color = "red")
  expect_equal(m@length, 3)
  expect_equal(m@label@label, c(NA, "31\u00b0", "59\u00b0"))
  expect_equal(unique(m@color), "red")
  far <- purrr::map_dbl(1:3, \(i) {
    e <- ends(m, i)
    max(sqrt((e$x - p@x[i])^2 + (e$y - p@y[i])^2))
  })
  expect_equal(far, rep(0.9, 3))
  # one vertex, and a radius for each
  two <- ob_angle_mark(ob_point(4, 0), o, ob_polar(degree(c(30, 50))), radius = 1:2)
  expect_equal(c(ends(two, 1)$x[1], ends(two, 2)$x[1]), c(1, 2))
  expect_equal(ob_angle_mark(o[0], o[0], o[0])@length, 0)
})

test_that("labels go outside the mark", {
  a <- ob_point(4, 0)
  b <- ob_polar(degree(60), r = 4)
  m <- ob_angle_mark(a, o, b, label = "\u03b8")
  # the text is up and to the right of its point
  expect_lt(m@label@hjust, 0)
  expect_lt(m@label@vjust, 0.5)
  expect_false(m@label_sloped)
  expect_equal(ob_angle_mark(a, o, b, label = TRUE)@label@label, "60\u00b0")
  third <- ob_polar(degree(100 / 3), r = 4)
  expect_equal(
    ob_angle_mark(a, o, third, label = TRUE, digits = 1)@label@label,
    "33.3\u00b0"
  )
  expect_equal(
    ob_angle_mark(a, o, b, label = TRUE, reflex = TRUE)@label@label,
    "300\u00b0"
  )
  expect_length(ob_angle_mark(a, o, b)@label, 0)
  expect_length(ob_angle_mark(a, o, b, label = FALSE)@label, 0)
  # an ob_label keeps its own style and place
  own <- ob_angle_mark(a, o, b, label = ob_label("x", color = "blue"))
  expect_equal(own@label@color, "blue")
  expect_equal(own@label@hjust, m@label@hjust)
  own <- ob_angle_mark(a, o, b, label = ob_label("x", hjust = 0.5, vjust = 1))
  expect_equal(c(own@label@hjust, own@label@vjust), c(0.5, 1))
  # no box to hide the sides, unless it is given
  expect_true(is.na(m@label@fill))
  expect_true(is.na(ob_angle_mark(a, o, b, label = ob_label("x"))@label@fill))
  filled <- ob_angle_mark(a, o, b, label = ob_label("x", fill = "white"))
  expect_equal(filled@label@fill, "white")
  # one label for every mark
  many <- ob_angle_mark(a, o, ob_polar(degree(c(30, 200))), label = ob_label("x"))
  expect_equal(many@label@length, 2)
  expect_lt(many@label@hjust[1], 0)
  expect_gt(many@label@vjust[2], 1)
})

test_that("two segments make an angle where they cross", {
  s1 <- ob_segment(o, ob_point(5, 0))
  s2 <- ob_segment(o, ob_point(4, 3))
  by_points <- ob_angle_mark(ob_point(5, 0), o, ob_point(4, 3))
  same <- \(m) expect_equal(ends(m), ends(by_points))
  same(ob_angle_mark(s1, s2))
  # a segment that ends at the vertex, or stops short of it
  same(ob_angle_mark(s1, ob_segment(ob_point(4, 3), o)))
  short <- ob_segment(ob_point(1, 0), ob_point(5, 0))
  same(ob_angle_mark(short, s2))
  # crossing in the middle: toward p2
  x1 <- ob_segment(ob_point(-3, -3), ob_point(3, 3))
  x2 <- ob_segment(ob_point(-3, 3), ob_point(3, -3))
  e <- ends(ob_angle_mark(x1, x2, square = FALSE))
  expect_true(all(e$x > 0))
  expect_equal(ob_angle_mark(s1, bind(c(s2, x1)))@length, 2)
})

test_that("ob_angle_mark() explains what it cannot mark", {
  a <- ob_point(4, 0)
  s <- ob_segment(o, a)
  expect_error(ob_angle_mark(a, o), "three points")
  expect_error(ob_angle_mark(a, o, 3), "three points")
  expect_error(ob_angle_mark(s, s), "Parallel")
  expect_error(ob_angle_mark(s, s, a), "not both")
  expect_error(ob_angle_mark(a, o, o), "length of 0")
  expect_error(ob_angle_mark(ob_point(1:2, 0), o, ob_point(0, 1:3)), "same length")
  expect_error(ob_angle_mark(a, o, ob_point(0, 4), radius = 1:2), "radius")
})

test_that("angle marks are drawn, styled, and moved like paths", {
  skip_on_cran()
  m <- ob_angle_mark(
    ob_point(4, 0),
    o,
    ob_point(3, 3),
    label = TRUE,
    mark = mark_ticks(2),
    linewidth = 2,
    id = "a"
  )
  expect_equal(c(m@linewidth, m@id), c("2", "a"))
  expect_equal(ob_angle_mark(o, ob_point(1, 0), ob_point(3, 3), style = ob_style(color = "red"))@color, "red")
  expect_no_error(ggplot2::ggplotGrob(ggdiagram() + m))
  expect_equal(ends(nudge(m, x = 2))$x, ends(m)$x + 2)
})
