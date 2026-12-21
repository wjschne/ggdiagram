library(testthat)
library(ggdiagram)

test_that("constructor defaults", {
  p <- ob_point()
  expect_identical(p@x, 0)
  expect_identical(p@y, 0)
})

test_that("point arithmetic retains each operator", {
  p1 <- ob_point(x = 2, y = 4)
  p2 <- ob_point(x = 1, y = 2)
  for (.f in list(`+`, `-`, `*`, `/`, `^`)) {
    expect_equal(.f(p1, p2)@x, .f(2, 1))
    expect_equal(.f(p1, p2)@y, .f(4, 2))
    expect_equal(.f(p1, 2)@x, .f(2, 2))
    expect_equal(.f(2, p1)@y, .f(2, 4))
  }
})

test_that("constructor with style arguments", {
  p <- ob_point(1, 2, color = "red", size = 3)
  expect_identical(p@color, "red")
  expect_identical(p@size, 3)
})

test_that("constructor from data.frame", {
  df <- data.frame(x = c(1, 2, 3), y = c(4, 5, 6))
  p <- ob_point(df)
  expect_equal(p@x, c(1, 2, 3))
  expect_equal(p@y, c(4, 5, 6))
})

test_that("length property", {
  expect_equal(ob_point(1:3, 4:6)@length, 3)
})

test_that("r getter", {
  expect_equal(ob_point(3, 4)@r, 5)
  expect_equal(ob_point(0, 0)@r, 0)
})

test_that("theta getter", {
  expect_equal(ob_point(1, 0)@theta@degree, 0)
  expect_equal(ob_point(0, 1)@theta@degree, 90)
})

test_that("xy property", {
  expect_equal(ob_point(1, 2)@xy, cbind(x = 1, y = 2))
})

test_that("bounding_box", {
  bb <- ob_point(c(1, 3), c(2, 4))@bounding_box
  expect_equal(bb@southwest, ob_point(1, 2, color = "black", fill = NA))
  expect_equal(bb@northeast, ob_point(3, 4, color = "black", fill = NA))
})

test_that("tibble property", {
  t <- ob_point(1, 2)@tibble
  expect_equal(t$x, 1)
  expect_equal(t$y, 2)
})

test_that("style getter and setter", {
  p <- ob_point(1, 1, color = "blue")
  expect_identical(p@style@color, "blue")
  p@style <- ob_style(color = "red")
  expect_identical(p@color, "red")
})

test_that("midpoint", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(2, 4)
  expect_identical(midpoint(p1, p2), ob_point(1, 2))
  expect_identical(midpoint(p1, p2, position = 0.25), ob_point(0.5, 1))
})

test_that("subsetting assignment", {
  p <- ob_point(c(1, 2, 3), c(4, 5, 6))
  p[2] <- ob_point(10, 20)
  expect_equal(p@x[2], 10)
  expect_equal(p@y[2], 20)
  expect_equal(p@x[1], 1)
  expect_equal(p@x[3], 3)
})

test_that("ob_polar coordinates", {
  expect_equal(ob_polar(degree(0), r = 1)@x, 1)
  expect_equal(ob_polar(degree(0), r = 1)@y, 0, tolerance = 1e-10)
  expect_equal(ob_polar(degree(90), r = 1)@x, 0, tolerance = 1e-10)
  expect_equal(ob_polar(degree(90), r = 1)@y, 1)
  expect_equal(ob_polar(degree(0), r = 3)@r, 3)
})

test_that("matrix input error message", {
  m <- matrix(1:9, ncol = 3)
  expect_error(ob_point(m), "The input matrix must have 2 columns, not 3")
})

test_that("str method shows the coordinates", {
  out <- paste(capture.output(str(ob_point(1, 2))), collapse = "\n")
  expect_match(out, "@ x: num 1", fixed = TRUE)
  expect_match(out, "@ y: num 2", fixed = TRUE)
  out <- paste(capture.output(str(ob_polar(degree(45)))), collapse = "\n")
  expect_match(out, "@ r    : num 1", fixed = TRUE)
  expect_match(out, '@ theta: [1] "0.25\u03c0"', fixed = TRUE)
})

test_that("multiplication", {
  p1 <- ob_point(3, 4)
  expect_identical(p1 * 2, ob_point(6, 8))
  expect_identical(2 * p1, ob_point(6, 8))
  expect_identical(p1 / 2, ob_point(1.5, 2))
  expect_identical(2 / p1, ob_point(2 / 3, 0.5))
})

test_that("perpendicular", {
  expect_identical(ob_point(0, 0) %-|% ob_point(2, 2), ob_point(2, 0))
  expect_identical(ob_point(0, 0) %|-% ob_point(2, 2), ob_point(0, 2))
})


test_that("dotproduct", {
  p1 <- ob_point(0, 1)
  p2 <- ob_point(1, 0)
  expect_equal(p1 %*% p2, c(1, 0) %*% c(0, 1))
})


test_that("matrix input", {
  m <- matrix(c(1, 2, 3, 4, 5, 6), ncol = 2)
  # the columns are x and y
  expect_identical(ob_point(m), ob_point(c(1, 2, 3), c(4, 5, 6)))
  expect_error(ob_point(t(m)))
})

test_that("rotate point", {
  p1 <- ob_point(0, 1)
  # a number is read as degrees, counterclockwise about the origin
  expect_equal(rotate(p1, 45)@xy, ob_point(-sqrt(0.5), sqrt(0.5))@xy)
  expect_equal(rotate(p1, degree(90))@xy, ob_point(-1, 0)@xy)
})

# ob_polar
test_that("no radius", {
  # the default is r = 1, theta = 0
  expect_equal(ob_polar()@xy, ob_point(1, 0)@xy)
  expect_equal(ob_polar(theta = "east")@xy, ob_point(1, 0)@xy)
  expect_equal(ob_polar(theta = "north", r = 2)@xy, ob_point(0, 2)@xy)
})

test_that("ob_polar defaults to r=1 and theta=0", {
  p <- ob_polar()
  expect_equal(p@r, 1)
  expect_equal(p@theta@degree, 0)
  expect_equal(p@x, 1)
  expect_equal(p@y, 0, tolerance = 1e-10)
})

test_that("ob_polar r defaults to 1 when only theta given", {
  expect_equal(ob_polar(degree(90))@r, 1)
})

test_that("ob_polar x/y at cardinal angles", {
  expect_equal(ob_polar(degree(0),   r = 1)@x,  1,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(0),   r = 1)@y,  0,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(90),  r = 1)@x,  0,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(90),  r = 1)@y,  1,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(180), r = 1)@x, -1,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(180), r = 1)@y,  0,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(270), r = 1)@x,  0,  tolerance = 1e-10)
  expect_equal(ob_polar(degree(270), r = 1)@y, -1,  tolerance = 1e-10)
})

test_that("ob_polar theta getter roundtrip", {
  expect_equal(ob_polar(degree(0),   r = 1)@theta@degree,   0)
  expect_equal(ob_polar(degree(90),  r = 1)@theta@degree,  90)
  expect_equal(ob_polar(degree(180), r = 1)@theta@degree, 180)
  expect_equal(ob_polar(degree(45),  r = 2)@theta@degree,  45)
  # 270 deg normalises to -90 via atan2
  expect_equal(ob_polar(degree(270), r = 1)@theta@degree, -90)
})

test_that("ob_polar r getter matches input", {
  expect_equal(ob_polar(degree(0),  r = 2)@r, 2)
  expect_equal(ob_polar(degree(45), r = 5)@r, 5)
})

test_that("ob_polar accepts radian and turn inputs", {
  expect_equal(ob_polar(radian(pi), r = 1)@x, -1, tolerance = 1e-10)
  expect_equal(ob_polar(radian(pi), r = 1)@y,  0, tolerance = 1e-10)
  expect_equal(ob_polar(turn(0.25), r = 1)@x,  0, tolerance = 1e-10)
  expect_equal(ob_polar(turn(0.25), r = 1)@y,  1, tolerance = 1e-10)
})

test_that("ob_polar accepts cardinal direction strings", {
  expect_equal(ob_polar("east",  r = 1)@x,  1, tolerance = 1e-10)
  expect_equal(ob_polar("west",  r = 1)@x, -1, tolerance = 1e-10)
  expect_equal(ob_polar("north", r = 1)@y,  1, tolerance = 1e-10)
  expect_equal(ob_polar("south", r = 1)@y, -1, tolerance = 1e-10)
})

test_that("ob_polar accepts vector theta and r", {
  p <- ob_polar(degree(c(0, 90, 180, 270)), r = 2)
  expect_equal(p@length, 4)
  expect_equal(p@x, c(2, 0, -2, 0), tolerance = 1e-10)
  expect_equal(p@y, c(0, 2, 0, -2), tolerance = 1e-10)
})

test_that("ob_polar accepts style arguments", {
  p <- ob_polar(degree(45), r = 1, color = "red", size = 3)
  expect_identical(p@color, "red")
  expect_identical(p@size, 3)
})

test_that("ob_polar inherits from ob_point", {
  expect_true(S7::S7_inherits(ob_polar(), ob_point))
})

test_that("point misc", {
  p <- ob_point()

  expect_identical(p@place(ob_point(1, 1), "left"), ob_point(0, 1))

  expect_identical(p@label()@label, "(0,0)")
  expect_identical(p@label(1)@label, "1")
  expect_identical(p@label(.245)@label, ".2")
  expect_identical(p@label("A")@label, "A")
  expect_identical(p@auto_label, label_object(p))
  p@r <- 1
  expect_identical(p, ob_point(1, 0))
  p@theta <- degree(90)
  expect_identical(p, ob_point(0, 1))
  p <- ob_point(c(1, 3), c(3, 5))
  expect_identical(p@centroid, ob_point(2, 4))
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + p@geom())$data[[1]]
  expect_equal(built$x, c(1, 3))
  expect_equal(built$y, c(3, 5))
  expect_output(print(ob_polar()), "<ob_polar>", fixed = TRUE)
  expect_output(print(ob_polar()), "1     1     0", fixed = TRUE)

  p1 <- ob_point()
  p2 <- ob_point(1, 1)

  expect_equal(polar2just(0, numeric(0)), -0.1)
  expect_equal(p1 == ob_point(), TRUE)
  expect_equal(p1 %*% p2, matrix(0))
  expect_identical(label_object(ob_point(1.2, 1.2)), "(1.2,1.2)")

  cp <- connect(p1, p2)
  expect_true(S7::S7_inherits(cp, ob_segment))
  expect_identical(c(cp@p1, cp@p2), c(p1, p2))
  expect_identical(place(p1, p2), ob_point(2, 1))
  expect_identical(nudge(p1, x = 1, y = 1), p2)
  expect_identical(nudge(p1, x = 1), ob_point(1, 0))
  expect_identical(nudge(p1, y = 1), ob_point(0, 1))
  expect_identical(ob_array(p1, 2, anchor = "east"), ob_point(c(-1, 0), 0))

  # the control points are half the distance between the points from each
  # end; "west" leaves p1 at 180 degrees and p2 at 0 degrees, and the bend
  # turns them by 10 degrees in opposite directions
  cv <- ob_covariance(
    p1,
    p2,
    where = "west",
    bend = 10,
    label = "A"
  )
  half <- sqrt(2) / 2
  expect_equal(
    cv@p[[1]]@xy,
    ob_point(
      c(0, half * cos(190 * pi / 180), 1 + half * cos(-10 * pi / 180), 1),
      c(0, half * sin(190 * pi / 180), 1 + half * sin(-10 * pi / 180), 1)
    )@xy
  )
  expect_identical(cv@label@label, "A")
  # by default, the curve leaves p1 45 degrees to the left of the line to
  # p2 and arrives at p2 from 45 degrees to the right
  cv <- ob_covariance(p1, p2)
  expect_equal(
    cv@p[[1]]@xy,
    ob_point(c(0, 0, 1 - half, 1), c(0, half, 1, 1))@xy
  )

  p <- ob_point(1:3, 4:6, id = letters[1:3])
  expect_identical(p["b"], p[2])

  expect_error(ob_point(id = "a")["b"], "There are no objects with an `id` equal to \"b\"\\.")


})

# ob_array() keeps the style of a point ----
test_that("ob_array() of a point keeps its style", {
  # the style was passed as `y`, so the copies lost their color and size
  a <- ob_array(ob_point(0, 0, color = "red", size = 5), k = 3)
  expect_equal(a@x, c(-1, 0, 1))
  expect_equal(a@y, c(0, 0, 0))
  expect_equal(a@color, rep("red", 3))
  expect_equal(a@size, rep(5, 3))
  # a point with no style gives points with no style
  expect_equal(ob_array(ob_point(0, 0), k = 2)@color, character(0))
  # an argument wins over the style (ARG-2a), and `where` moves the copies
  b <- ob_array(
    ob_point(1, 1, color = "red"),
    k = 3,
    where = "north",
    color = "blue"
  )
  expect_equal(b@color, rep("blue", 3))
  expect_equal(b@x, c(1, 1, 1))
  expect_equal(b@y, c(0, 1, 2))
})

# ids under arithmetic and moves ----

test_that("arithmetic, nudge, rotate, and rescale keep point ids", {
  a <- ob_point(1:3, 1, id = c("a", "b", "c"))
  b <- ob_point(1, 1)
  expect_equal((a + b)@id, c("a", "b", "c"))
  expect_equal((b + a)@id, c("a", "b", "c"))
  expect_equal((a - b)@id, c("a", "b", "c"))
  expect_equal((a * b)@id, c("a", "b", "c"))
  expect_equal((a + 1)@id, c("a", "b", "c"))
  expect_equal(nudge(a, 1, 1)@id, c("a", "b", "c"))
  expect_equal(nudge(a, ob_point(1, 1))@id, c("a", "b", "c"))
  expect_equal(rotate(a, 90)@id, c("a", "b", "c"))
  expect_equal(rescale(a, 2, origin = ob_point(1, 2))@id, c("a", "b", "c"))
  # the ids are kept by name, not just carried along
  expect_equal(nudge(a, 1, 1)["b"]@xy, ob_point(3, 2)@xy)
})

test_that("point arithmetic takes the left-hand ids when both have them", {
  r <- ob_point(1, 1, id = "z") + ob_point(2, 2, id = "w")
  expect_equal(r@id, "z")
  expect_equal(r@xy, ob_point(3, 3)@xy)
  # one id cannot name several points
  expect_equal((ob_point(1, 1, id = "z") + ob_point(1:2, 1))@id, character(0))
  expect_equal(rotate(ob_point(1, 0, id = "q"), c(0, 90))@id, character(0))
})

