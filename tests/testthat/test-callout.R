# construction ----

test_that("ob_callout() has defaults and stores its geometry", {
  co <- ob_callout()
  expect_true(S7::S7_inherits(co, ob_callout))
  expect_true(S7::S7_inherits(co, centerpoint))
  expect_equal(c(co@width, co@height), c(2, 1))
  # the tip: a quarter of the width left of the center and a height below it
  expect_equal(co@pointer@xy, ob_point(-0.5, -1)@xy)
  expect_equal(co@pointer_width, 1 / 3)
  expect_equal(co@type, "rectangle")
  expect_equal(co@n, 100)
  # the default tip turns with the body
  expect_equal(
    ob_callout(angle = 90)@pointer@xy,
    ob_point(1, -0.5)@xy
  )
})

test_that("ob_callout() is vectorized, and xend and yend set the tip", {
  co <- ob_callout(ob_point(c(0, 5), 0), pointer = ob_point(2, 3))
  expect_equal(co@length, 2)
  expect_equal(co@pointer@xy, ob_point(c(2, 2), 3)@xy)
  expect_equal(ob_callout(xend = 4, yend = 1)@pointer@xy, ob_point(4, 1)@xy)
  expect_equal(
    ob_callout(pointer = ob_point(1, 2), yend = 5)@pointer@xy,
    ob_point(1, 5)@xy
  )
  expect_equal(ob_callout(width = 3, height = 1.5)@pointer_width, 0.5)
  co <- ob_callout(label = c("a", "b"))
  expect_equal(co@length, 2)
})

test_that("ob_callout() checks its arguments", {
  expect_error(ob_callout(width = 0), "must be positive")
  expect_error(ob_callout(pointer_width = -1), "must be positive")
  expect_error(ob_callout(type = "fog"), "must be one of")
  expect_error(ob_callout(type = "ellipse", n = 2), "at least 3")
  expect_error(ob_callout(vertex_radius = grid::unit(2, "mm")), "must be a number")
})

test_that("ob_callout() takes styles, with arguments winning over style (ARG-2a)", {
  co <- ob_callout(fill = "gold", style = ob_style(fill = "red", color = "blue"))
  expect_equal(co@fill, "gold")
  expect_equal(co@color, "blue")
})

# geometry ----

test_that("a rectangle callout has its pointer on the side it leaves from", {
  co <- ob_callout()
  expect_equal(
    co@vertices@xy,
    ob_point(
      c(-1, -0.25 - 1 / 6, -0.5, -0.25 + 1 / 6, 1, 1, -1),
      c(-0.5, -0.5, -1, -0.5, -0.5, 0.5, 0.5)
    )@xy
  )
  expect_equal(co@area, 2 + (1 / 3) * 0.5 / 2)
  expect_equal(co@perimeter, sum(distance(co@segment)))
  # to the right, the base is on the right side
  v <- ob_callout(pointer = ob_point(3, 0))@vertices
  expect_equal(v@xy[3:5, ], ob_point(c(1, 3, 1), c(-1 / 6, 0, 1 / 6))@xy)
  # near a corner, the base stays on its side
  v <- ob_callout(pointer = ob_point(2.1, -1.1))@vertices
  expect_equal(v@xy[2:4, ], ob_point(c(1 - 1 / 3, 2.1, 1), c(-0.5, -1.1, -0.5))@xy)
  # and the corner is not repeated
  expect_equal(v@length, 6)
  # a tip inside the body draws no pointer
  expect_equal(ob_callout(pointer = ob_point(0.2, 0.1))@vertices@length, 4)
})

test_that("rounded corners are drawn in the outline, keeping the pointer", {
  co <- ob_callout(vertex_radius = 0.2, pointer = ob_point(0.9, -2))
  v <- co@vertices
  # four quarter circles of 16 points, and the pointer
  expect_equal(v@length, 4 * 16 + 3)
  expect_true(any(v@x == 0.9 & v@y == -2))
  corner <- v[1:16]
  expect_equal(distance(corner, ob_point(-0.8, -0.3)), rep(0.2, 16))
  # the base stays on the straight part of the side
  v <- ob_callout(vertex_radius = 0.2, pointer = ob_point(2.1, -1.1))@vertices
  expect_equal(max(v@x[v@y == -0.5]), 0.8)
  d <- get_tibble(co)
  expect_false("radius" %in% names(d))
})

test_that("an ellipse callout leaves the ellipse toward its tip", {
  co <- ob_callout(type = "ellipse", pointer = ob_point(3, 0), n = 50)
  v <- co@vertices
  expect_equal(v@length, 51)
  expect_equal(v[51]@xy, ob_point(3, 0)@xy)
  # the other points are on the ellipse
  expect_equal(v[1:50]@x^2 + (v[1:50]@y / 0.5)^2, rep(1, 50))
  # its base is about pointer_width wide
  expect_equal(distance(v[1], v[50]), 1 / 3, tolerance = 0.05)
  expect_equal(ob_callout(type = "ellipse", pointer = ob_point(0, 0), n = 20)@vertices@length, 20)
})

test_that("a cloud callout has bubbles from the cloud to its tip", {
  co <- ob_callout(type = "cloud", pointer = ob_point(3, 0), bubbles = 3)
  # the edge is the cloud's
  expect_equal(co@vertices@xy, ob_cloud()@vertices@xy)
  d <- get_tibble(co)
  # three bubbles of 24 points, drawn before the cloud
  expect_equal(unique(d$group), 1:4)
  expect_equal(sum(d$group < 4), 3 * 24)
  last <- d[d$group == 3, ]
  expect_equal(c(mean(last$x), mean(last$y)), c(3, 0), tolerance = 1e-8)
  first <- d[d$group == 1, ]
  # the first is pointer_width across and touches the cloud at its east
  expect_equal(diff(range(first$x)), 1 / 3, tolerance = 1e-3)
  expect_equal(min(first$x), 1, tolerance = 1e-3)
  expect_equal(nrow(get_tibble(ob_callout(type = "cloud", bubbles = 0))), 120)
  expect_equal(nrow(get_tibble(ob_callout(type = "cloud", pointer = ob_point(0, 0)))), 120)
  expect_error(ob_callout(type = "cloud", bubbles = -1), "0 or more")
  expect_error(ob_callout(type = "cloud", puffs = 2), "at least 3")
  # cloud columns appear only when there is a cloud
  expect_false("puffs" %in% names(ob_callout()@tibble))
  b <- bind(list(ob_callout(), co))
  expect_equal(b@type, c("rectangle", "cloud"))
  expect_equal(b[2]@bubbles, 3)
  expect_equal(b[1]@vertices@length, 7)
})

# functions ----

test_that("point_at, normal_at, and the compass points are on the edge", {
  co <- ob_callout()
  expect_equal(co@north@xy, ob_point(0, 0.5)@xy)
  expect_equal(co@east@xy, ob_point(1, 0)@xy)
  expect_equal(inside(co@point_at(seq(0, 350, 10)), co), rep(0, 36))
  expect_equal(co@point_at(c(0, NA))@x, c(1, NA))
  expect_equal(co@normal_at(90)@xy, ob_point(0, 1.5)@xy)
  tl <- co@tangent_at(90)
  expect_equal(distance(ob_point(5, 0.5), tl), 0, tolerance = 1e-10)
})

# inside and intersection ----

test_that("inside counts the pointer as part of the callout", {
  co <- ob_callout()
  p <- ob_point(c(0, -0.4, -0.25, 1.5, -1), c(0, -0.6, -0.9, 0, 0.5))
  expect_equal(inside(p, co), c(1, 1, -1, -1, 0))
})

test_that("intersection crosses the body and the pointer", {
  skip_on_cran()
  co <- ob_callout()
  i <- intersection(ob_line(slope = 0, intercept = -0.7), co)
  expect_equal(i@length, 2)
  expect_equal(inside(i, co), c(0, 0))
  i <- intersection(co, ob_circle(radius = 0.8))
  expect_equal(distance(i, ob_point(0, 0)), rep(0.8, i@length), tolerance = 1e-6)
  # the top, the bottom on each side of the pointer, and both sides of the
  # pointer
  expect_equal(i@length, 6)
  expect_equal(sum(i@y < -0.5), 2)
  i <- intersection(ob_circle(radius = 0.8), co)
  expect_equal(i@length, 6)
})

# moving the tip with the body ----

test_that("nudge, rotate, rescale, reflect, and stretch move the tip", {
  co <- ob_callout(label = "a")
  expect_equal(nudge(co, 1, 1)@pointer@xy, ob_point(0.5, 0)@xy)
  expect_equal(rotate(co, 90)@pointer@xy, ob_point(1, -0.5)@xy)
  expect_equal(rescale(co, 2)@pointer@xy, ob_point(-1, -2)@xy)
  expect_equal(rescale(co, 2)@pointer_width, 2 / 3)
  expect_equal(reflect(co, ob_line(xintercept = 0))@pointer@xy, ob_point(0.5, -1)@xy)
  s <- stretch(co, -1, 1)
  expect_true(S7::S7_inherits(s, ob_callout))
  expect_equal(s@pointer@xy, ob_point(0.5, -1)@xy)
  expect_true(S7::S7_inherits(stretch(co, 2, 1), ob_polygon))
})

test_that("place() and ob_array() move the body and keep the tip on its target", {
  co <- ob_callout(pointer = ob_point(0, -3))
  p <- place(co, ob_circle(ob_point(5, 0)), "right")
  expect_equal(p@pointer@xy, ob_point(0, -3)@xy)
  expect_false(isTRUE(all.equal(p@center@xy, co@center@xy)))
  a <- ob_array(co, k = 2, sep = 3)
  expect_equal(a@pointer@xy, ob_point(c(0, 0), -3)@xy)
})

# subsetting and binding ----

test_that("[ and bind() keep each callout's tip and type", {
  co <- ob_callout(
    ob_point(c(0, 5), 0),
    pointer = ob_point(c(1, 6), -2),
    type = c("rectangle", "ellipse"),
    id = c("a", "b")
  )
  expect_equal(co["b"]@pointer@xy, ob_point(6, -2)@xy)
  expect_equal(co["b"]@type, "ellipse")
  b <- bind(list(ob_callout(), ob_callout(type = "ellipse", pointer = ob_point(3, 0))))
  expect_equal(b@type, c("rectangle", "ellipse"))
  expect_equal(b@pointer@xy, ob_point(c(-0.5, 3), c(-1, 0))@xy)
})

# printing and drawing ----

test_that("callouts draw with labels, and print with their geometry", {
  skip_on_cran()
  co <- ob_callout(label = "L", fill = "gold")
  expect_length(co@geom(), 2)
  b <- ggplot2::ggplot_build(ggdiagram() + co)
  expect_equal(nrow(b$data[[1]]), 7)
  expect_false(any(c("xend", "type", "pointer_width") %in% names(get_tibble(co))))
  expect_output(print(co), "pointer_width")
  expect_output(str(co), "pointer")
  expect_output(str(list(co)), "ob_callout")
})
