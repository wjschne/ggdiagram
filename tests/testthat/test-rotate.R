library(testthat)
library(ggdiagram)

test_that("rotate", {

  # rotate a line with an angle
  expect_identical(rotate(ob_line(xintercept = 2), turn(turn = 0.5)), ob_line(xintercept = -2))
  # rotate a line with a numeric degree
  expect_equal(rotate(ob_line(xintercept = 2), turn(turn = 0.5)), rotate(ob_line(xintercept = 2), 180))

  # rotate an ob_point
  expect_equal(rotate(ob_point(1, 0), turn(turn = 0.5)), ob_point(-1, 0))

  # rotate a segment
  expect_equal(rotate(ob_segment(ob_point(0, 1), ob_point(1, 0)), theta = turn(0.5)),
               ob_segment(ob_point(0, -1), ob_point(-1, 0)))

  # rotate a circle
  expect_equal(rotate(x = ob_circle(ob_point(1, 2)), theta = turn(0.25)), ob_circle(ob_point(-2, 1)))

  expect_equal(rotate(x = ob_circle(ob_point(1, 2), n = 50), theta = turn(0.25)),
               ob_circle(ob_point(-2, 1), n = 50))

  # rotate an ellipse
  expect_equal(rotate(
    x = ob_ellipse(
      center = ob_point(1, 2),
      a = 2,
      b = 1
    ),
    theta = radian(0.5 * pi)
  ),
  ob_ellipse(
    ob_point(-2, 1),
    a = 2,
    b = 1,
    angle = radian(0.5 * pi)
  ))

  # rotate bezier
  bz <- ob_bezier(ob_point(1:3, c(0,0,1)))
  expect_equal(bz@p[[1]]@x, rotate(bz, theta = 90)@p[[1]]@y)



})

# labels ----

test_that("labels turn with their shapes", {
  skip_on_cran()
  o <- ob_point(1, 2)
  expect_labels_follow(
    \(s) rotate(s, 90, origin = o),
    \(p) rotate(p, 90, origin = o)
  )
})

test_that("rotate turns an arc's start and end with its center", {
  a <- ob_arc(ob_point(3, 4), radius = 1, start = 0, end = 90)
  o <- ob_point(1, 2)
  r <- rotate(a, 90, origin = o)
  expect_equal(r@center@xy, ob_point(-1, 4)@xy)
  expect_equal(c(r@start@degree, r@end@degree), c(90, 180))
  expect_equal(midpoint(r)@xy, rotate(midpoint(a), 90, origin = o)@xy)
  expect_equal(r@end_point@xy, rotate(a@end_point, 90, origin = o)@xy)
})

test_that("a sloped segment label turns with the segment", {
  s <- ob_segment(ob_point(0, 0), ob_point(2, 2), label = "L", label_sloped = TRUE)
  expect_equal(rotate(s, 45)@label@angle@degree, 90)
  s <- ob_segment(
    ob_point(0, 0),
    ob_point(2, 2),
    label = ob_label("L", angle = 10),
    label_sloped = FALSE
  )
  # a label that is not sloped keeps its angle
  expect_equal(rotate(s, 45)@label@angle, s@label@angle)
})

test_that("rotate() moves a label's center and keeps its angle and size", {
  l <- ob_label(
    c("a", "b"),
    center = ob_point(c(1, 3), c(0, 2)),
    angle = 30,
    size = 20
  )
  o <- ob_point(1, 2)
  r <- rotate(l, 90, origin = o)
  expect_equal(r@center@xy, rotate(l@center, 90, origin = o)@xy)
  expect_equal(r@center@xy, ob_point(c(3, 1), c(2, 4))@xy)
  expect_equal(r@angle, l@angle)
  expect_equal(r@size, l@size)
  expect_equal(r@label, l@label)
  expect_equal(rotate(l, 90, color = "red")@color, "red")
})
