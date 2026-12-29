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
  skip_on_cran()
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
  # and drawn level, halfway along the connector
  r1 <- ob_rectangle(ob_point(-2, 1))
  r2 <- ob_rectangle(ob_point(2, -1))
  up <- ggdiagram() + connect(r1, r2, route = "vhv", label = "x")
  expect_s3_class(up$layers[[2]]$geom, "GeomRichText")
  d_up <- ggplot2::ggplot_build(up)$data[[2]]
  expect_equal(c(d_up$x, d_up$y), c(0, 0))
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

test_that("every route meets the edges of superellipses (ob_observed)", {
  # x3 above and left of x4, as in fig-place of lavaan-diagrams.qmd
  a <- ob_observed(ob_point(-11.6, 2.9))
  b <- ob_observed(ob_point(-2.4, 0))
  want <- list(
    hv = cbind(x = c(-10.6, -2.4, -2.4), y = c(2.9, 2.9, 1)),
    vh = cbind(x = c(-11.6, -11.6, -3.4), y = c(1.9, 0, 0)),
    hvh = cbind(x = c(-10.6, -7, -7, -3.4), y = c(2.9, 2.9, 0, 0)),
    vhv = cbind(x = c(-11.6, -11.6, -2.4, -2.4), y = c(1.9, 1.45, 1.45, 1))
  )
  for (rt in names(want)) {
    k <- connect(a, b, route = rt)
    p <- k@p[[1]]
    expect_equal(p@xy, want[[rt]], tolerance = 1e-8, label = rt)
    expect_equal(inside(p[1], a), 0, label = rt)
    expect_equal(inside(p[p@length], b), 0, label = rt)
  }
})

test_that("vertex_radius rounds the corners of elbow connectors", {
  a <- ob_rectangle(ob_point(0, 2), width = 2, height = 1)
  b <- ob_rectangle(ob_point(3, 0), width = 1.5, height = 1)
  k <- connect(a, b, route = "hv", vertex_radius = 0.3)
  p <- k@p[[1]]
  # same ends as the square route, and the corner cut back by the radius
  expect_equal(p[1]@xy, cbind(x = 1, y = 2))
  expect_equal(p[p@length]@xy, cbind(x = 3, y = 0.5))
  expect_equal(p[2]@xy, cbind(x = 2.7, y = 2))
  expect_equal(p[p@length - 1]@xy, cbind(x = 3, y = 1.7))
  # every point of the corner is 0.3 from its center
  ctr <- ob_point(2.7, 1.7)
  expect_equal(distance(p[2:(p@length - 1)], ctr), rep(0.3, p@length - 2))
  # a radius too large for the legs is made smaller
  big <- connect(a, b, route = "hvh", vertex_radius = 5)@p[[1]]
  expect_equal(big[1]@xy, cbind(x = 1, y = 2))
  expect_equal(big[big@length]@xy, cbind(x = 2.25, y = 0))
  expect_true(all(diff(big@x) >= -1e-12))
  # 0 keeps square corners; one radius per connector
  expect_equal(
    connect(a, b, route = "hv", vertex_radius = 0)@p[[1]]@xy,
    connect(a, b, route = "hv")@p[[1]]@xy
  )
  bb <- ob_rectangle(ob_point(c(3, 3), c(0, 4)), width = 1.5, height = 1)
  kk <- connect(a, bb, route = "hv", vertex_radius = c(0.2, 0))
  expect_equal(vapply(kk@p, \(q) q@length, integer(1)), c(18L, 3L))
  # objects in line give a straight connector, with nothing to round
  expect_equal(
    connect(a, ob_rectangle(ob_point(4, 2)), route = "hv", vertex_radius = 0.3)@p[[1]]@length,
    2L
  )
})

test_that("vertex_radius gives clear errors", {
  a <- ob_circle()
  b <- ob_circle(ob_point(3, 3))
  expect_error(connect(a, b, vertex_radius = 0.3), "route")
  expect_error(connect(a, b, route = "hv", vertex_radius = -1), "non-negative")
  expect_error(connect(a, b, route = "hv", vertex_radius = grid::unit(2, "mm")), "plot units")
})

test_that("the last leg of a line runs from its last corner", {
  # a corner 3 from the end, and repeated points
  expect_equal(last_leg(c(0, 0, 5, 5, 5), c(9, 3, 3, 3, 0)), 3)
  expect_equal(last_leg(c(0, 4, 4, 4), c(0, 0, 1, 2)), 2)
  # straight lines and curves have no corners
  expect_equal(last_leg(c(0, 1, 2), c(0, 0, 0)), Inf)
  t <- seq(0, pi, length.out = 30)
  expect_equal(last_leg(cos(t), sin(t)), Inf)
  expect_equal(last_leg(c(0, 0), c(0, 0)), Inf)
})

test_that("arrowheads stay on the last leg of elbow connectors", {
  skip_on_cran()
  # `leg` is how far down the last leg runs, in a figure of 4 by 4 inches
  # with one unit to the inch
  heads <- function(leg, ...) {
    line <- ob_path(
      ob_point(c(-1, -1, 1, 1), c(1, 0, 0, -leg)),
      arrow_head = arrowhead(),
      arrowhead_length = 7,
      linewidth = 0.5,
      ...
    )
    p <- ggdiagram() +
      line +
      ggplot2::coord_equal(xlim = c(-2, 2), ylim = c(-2, 2), expand = FALSE)
    panel <- read_diagram(p, 4, 4)[[1]]
    # the tip is at the end of the line
    end <- utils::tail(panel$arrows[[1]], 1)
    purrr::map(panel$heads, \(h) c(h, list(end = end)))
  }
  size <- \(h) c(diff(range(h$xy[, 1])), diff(range(h$xy[, 2])))
  # how far the tip is from the middle of the head, 0 if it points down
  tilt <- \(h) {
    abs(h$end[1] - mean(range(h$xy[, 1])))
  }
  long <- size(heads(1)[[1]])
  # a leg with room leaves the head as it is
  expect_equal(size(heads(0.5)[[1]]), long, tolerance = 1e-6)
  # the head still points down, with the same shape, and fits on the leg
  short <- size(heads(0.1)[[1]])
  expect_lt(tilt(heads(0.05)[[1]]), 0.01)
  expect_lt(short[2], 0.1 * 25.4)
  expect_equal(short[1] / short[2], long[1] / long[2], tolerance = 1e-3)
  # `resect` takes some of the leg
  expect_lt(size(heads(0.1, resect_head = 1)[[1]])[2], short[2])
  # fins are fitted to the first leg, apart from the head
  both <- heads(0.1, arrow_fins = arrowhead())
  expect_length(both, 2)
  expect_equal(size(both[[1]]), short, tolerance = 1e-6)
  expect_equal(size(both[[2]]), long, tolerance = 1e-6)
  # the option for short arrows turns it off
  withr::with_options(list(ggdiagram.shrink_arrowheads = FALSE), {
    expect_gt(tilt(heads(0.05)[[1]]), 0.3)
  })
})
