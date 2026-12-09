test_that("elbow connectors run in horizontal and vertical legs", {
  a <- ob_rectangle(ob_point(0, 2), width = 2, height = 1)
  b <- ob_rectangle(ob_point(3, 0), width = 1.5, height = 1)
  hv <- connect(a, b, route = "hv")
  expect_true(S7::S7_inherits(hv, ob_path))
  # leaves a's east side and enters b's north side
  expect_equal(hv@p[[1]]@xy, cbind(x = c(1, 3, 3), y = c(2, 2, 0.5)))
  vh <- connect(a, b, route = "vh")
  expect_equal(vh@p[[1]]@xy, cbind(x = c(0, 0, 2.25), y = c(1.5, 0, 0)))
  # the middle leg goes halfway between the cut ends
  hvh <- connect(a, b, route = "hvh")
  expect_equal(
    hvh@p[[1]]@xy,
    cbind(x = c(1, 1.625, 1.625, 2.25), y = c(2, 2, 0, 0))
  )
  vhv <- connect(a, b, route = "vhv")
  expect_equal(
    vhv@p[[1]]@xy,
    cbind(x = c(0, 0, 3, 3), y = c(1.5, 1, 1, 0.5))
  )
  # between points, nothing is cut
  pp <- connect(ob_point(0, 0), ob_point(2, 2), route = "hv")
  expect_equal(pp@p[[1]]@xy, cbind(x = c(0, 2, 2), y = c(0, 0, 2)))
})

test_that("elbow connectors meet the edges of other shapes", {
  a <- ob_rectangle(ob_point(0, 2), width = 2, height = 1)
  cc <- ob_circle(ob_point(5, -3), radius = 1)
  expect_equal(
    connect(a, cc, route = "hv")@p[[1]]@xy,
    cbind(x = c(1, 5, 5), y = c(2, 2, -2))
  )
  el <- ob_ellipse(ob_point(4, -2), a = 1.5, b = 0.7, m1 = 4)
  expect_equal(
    connect(a, el, route = "vh")@p[[1]]@xy,
    cbind(x = c(0, 0, 2.5), y = c(1.5, -2, -2)),
    tolerance = 1e-8
  )
  pg <- ob_polygon(ob_point(c(4, 6, 5), c(-1, -1, 1)))
  expect_equal(
    connect(a, pg, route = "hv")@p[[1]]@xy,
    cbind(x = c(1, 5, 5), y = c(2, 2, 1)),
    tolerance = 1e-6
  )
  # a corner inside `from`: the connector leaves along the next leg
  d <- ob_rectangle(ob_point(0.5, -2), width = 1, height = 1)
  expect_equal(
    connect(a, d, route = "hv")@p[[1]]@xy,
    cbind(x = c(0.5, 0.5), y = c(1.5, -1.5))
  )
  # objects in line give a straight connector
  e <- ob_circle(ob_point(4, 2), radius = 0.5)
  expect_equal(
    connect(a, e, route = "hv")@p[[1]]@xy,
    cbind(x = c(1, 3.5), y = c(2, 2))
  )
})

test_that("elbow connectors are vectorized and styled like other connectors", {
  a <- ob_rectangle(ob_point(0, 2), width = 2, height = 1)
  b <- ob_rectangle(ob_point(c(3, 3), c(0, 4)), width = 1.5, height = 1)
  v <- connect(a, b, route = "hv", label = c("x", "y"), linewidth = 2)
  expect_equal(length(v@p), 2)
  expect_equal(v@label@label, c("x", "y"))
  expect_equal(unique(v@linewidth), 2)
  expect_equal(unique(v@arrowhead_length), 7)
  # labels are upright unless label_sloped is given
  expect_false(connect(a, b[1], route = "hv", label = "x")@label_sloped)
  expect_true(
    connect(a, b[1], route = "hv", label = "x", label_sloped = TRUE)@label_sloped
  )
  # the default color, as for other connectors
  r <- ob_rectangle(ob_point(c(0, 3), c(0, 2)), color = c("red", "blue"))
  g <- connect(r[1], r[2], route = "hv")
  expect_equal(g@gradient, list(c("red", "blue")))
  # it draws
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + a + b + v))
})

test_that("connect_elbow() is connect() with route = \"hv\"", {
  a <- ob_circle(ob_point(0, 0))
  b <- ob_circle(ob_point(4, 3))
  expect_equal(connect_elbow(a, b)@p, connect(a, b, route = "hv")@p)
  expect_equal(
    connect_elbow(a, b, route = "vh")@p,
    connect(a, b, route = "vh")@p
  )
  expect_true(S7::S7_inherits(connect_elbow(a, b, route = "straight"), ob_segment))
})

test_that("elbow connectors give clear errors", {
  a <- ob_circle(ob_point(0, 0))
  b <- ob_circle(ob_point(4, 3))
  expect_error(connect(a, b, route = "zig"), "must be one of")
  expect_error(
    connect(a, b, route = "hv", arc_bend = 0.5),
    "cannot be combined with"
  )
  expect_error(
    connect_elbow(a, b, from_offset = ob_polar(degree(90), 1)),
    "cannot be combined with"
  )
})
