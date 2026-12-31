library(ggdiagram)
library(testthat)

# the default latent radius: a circle with the golden ratio times the area
# of a 2-by-2 square
latent_r <- sqrt((1 + sqrt(5)) / 2) * sqrt(4 / pi)

test_that("the presets are shapes with other defaults", {
  x <- ob_observed()
  expect_true(S7::S7_inherits(x, ob_ellipse))
  expect_equal(x@m1, 15)
  expect_equal(c(x@a, x@b), c(1, 1))
  f <- ob_latent()
  expect_true(S7::S7_inherits(f, ob_circle))
  expect_equal(f@radius, latent_r)
  e <- ob_error()
  expect_true(S7::S7_inherits(e, ob_circle))
  expect_equal(e@radius, 0.5)
  # no style defaults: the parents' geom defaults apply
  expect_equal(x@color, character(0))
  expect_equal(f@fill, character(0))
})

test_that("every default can be changed", {
  expect_equal(ob_observed(a = 1.5, m1 = 10)@a, 1.5)
  expect_equal(ob_observed(m1 = 10)@m1, 10)
  expect_equal(ob_latent(radius = 2)@radius, 2)
  expect_equal(ob_error(radius = 0.35, fill = "gray")@fill, "gray")
  # style wins over the preset's defaults only where they are style
  # properties; the shape defaults stay (ARG-2a)
  expect_equal(ob_latent(style = ob_style(color = "red"))@color, "red")
  # vectorized like their parents
  expect_equal(ob_observed(center = ob_point(1:3, 0))@length, 3L)
})

test_that("the default latent node has about the golden ratio times the observed node's area", {
  golden <- (1 + sqrt(5)) / 2
  expect_equal(pi * ob_latent()@radius^2, 4 * golden)
  observed_area <- 4 * gamma(1 + 1 / 15)^2 / gamma(1 + 2 / 15)
  expect_equal(pi * ob_latent()@radius^2 / observed_area, golden, tolerance = 0.01)
})

test_that("connect, ob_variance, and ob_covariance work with the presets", {
  f <- ob_latent(center = ob_point(0, 2))
  x <- ob_observed(center = ob_point(0, -1))
  e <- ob_error(center = ob_point(0, -3))
  # connectors run edge to edge
  fx <- connect(f, x)
  expect_equal(fx@p1@xy, ob_point(0, 2 - latent_r)@xy)
  expect_equal(fx@p2@xy, ob_point(0, 0)@xy, tolerance = 1e-6)
  ex <- connect(e, x)
  expect_equal(ex@p1@xy, ob_point(0, -2.5)@xy)
  expect_equal(ex@p2@xy, ob_point(0, -2)@xy, tolerance = 1e-6)
  # variances start and end on the node
  v <- ob_variance(f)
  expect_true(S7::S7_inherits(v, ob_bezier))
  v_start <- v@p[[1]]@xy[1, ]
  expect_equal(sqrt(sum((v_start - c(0, 2))^2)), latent_r)
  ve <- ob_variance(e, where = "south")
  expect_equal(sqrt(sum((ve@p[[1]]@xy[1, ] - c(0, -3))^2)), 0.5)
  # covariances between observed nodes
  x2 <- ob_observed(center = ob_point(c(-2, 2), 0))
  cv <- ob_covariance(x2[1], x2[2])
  expect_true(S7::S7_inherits(cv, ob_bezier))
  # it starts and ends on the edges of the boxes, and arches above them
  cp <- cv@p[[1]]
  expect_equal(abs(cp@x[1] + 2)^15 + abs(cp@y[1])^15, 1, tolerance = 1e-6)
  expect_equal(abs(cp@x[4] - 2)^15 + abs(cp@y[4])^15, 1, tolerance = 1e-6)
  expect_true(all(cp@y > 0.9))
})

test_that("intercepts connect to the presets", {
  i <- ob_intercept(center = ob_point(-3, 0))
  s <- connect(i, ob_observed())
  expect_equal(s@p2@xy, ob_point(-1, 0)@xy, tolerance = 1e-6)
  s2 <- connect(i, ob_latent(center = ob_point(3, 0)))
  expect_equal(s2@p2@xy, ob_point(3 - latent_r, 0)@xy)
})

test_that("ob_composite() is a hexagon with the area of ob_latent()", {
  k <- ob_composite(label = "C")
  expect_identical(S7::S7_class(k), ob_ngon)
  expect_equal(k@n, 6)
  expect_equal(k@area, pi * latent_r^2)
  # flat at the bottom, where the arrows of its indicators arrive
  expect_equal(k@point_at(degree(270))@y, -k@apothem)
  # it keeps its outline when it is filled, as a circle does
  expect_equal(ob_composite(fill = "gray90")@color, diagram_option("ink"))
})

test_that("bound and subset presets keep their defaults", {
  x <- ob_observed(center = ob_point(1:2, 0))
  expect_equal(bind(c(x[1], x[2]))@m1, c(15, 15))
  e <- ob_error(center = ob_point(1:2, 0))
  expect_equal(e[2]@radius, 0.5)
})

test_that("presets do not take over their parent's class", {
  # objects report the parent class, and a rebuilt object gets the
  # parent's defaults, not a preset's (e.g., not ob_observed()'s m1 = 15)
  expect_identical(S7::S7_class(ob_circle()), ob_circle)
  expect_identical(S7::S7_class(ob_latent()), ob_circle)
  expect_identical(S7::S7_class(ob_error()), ob_circle)
  expect_identical(S7::S7_class(ob_ellipse()), ob_ellipse)
  expect_identical(S7::S7_class(ob_observed()), ob_ellipse)
  expect_identical(S7::S7_class(ob_arc(end = 90)), ob_arc)
  expect_identical(S7::S7_class(ob_wedge(end = 90)), ob_arc)
  expect_equal(S7::S7_class(ob_ellipse())()@m1, 2)
  expect_equal(S7::S7_class(ob_circle())()@radius, 1)
  expect_equal(S7::S7_class(ob_arc(end = 90))(end = 90)@type, "arc")
  # the presets still use their own defaults
  expect_equal(ob_observed()@m1, 15)
  expect_equal(ob_latent()@radius, latent_r)
  expect_equal(ob_wedge(end = 90)@type, "wedge")
})

test_that("Bezier covariances take color from x and y, as arc covariances do", {
  skip_on_cran()
  x <- ob_circle(ob_point(c(-2, 2), 0), color = c("red", "blue"))
  for (ab in list(NULL, 0.4)) {
    k <- ob_covariance(x[1], x[2], arc_bend = ab)
    expect_equal(k@color, "red")
    expect_equal(k@gradient, list(c("red", "blue")))
    # a color given, directly or in a style, wins
    k <- ob_covariance(x[1], x[2], arc_bend = ab, color = "green")
    expect_equal(k@color, "green")
    expect_equal(k@gradient, list())
    k <- ob_covariance(x[1], x[2], arc_bend = ab, style = ob_style(color = "green"))
    expect_equal(k@color, "green")
    # one color when both ends match
    same <- ob_circle(ob_point(c(-2, 2), 0), color = "purple")
    k <- ob_covariance(same[1], same[2], arc_bend = ab)
    expect_equal(k@color, "purple")
    expect_equal(k@gradient, list())
  }
  # between points too
  p <- ob_point(c(-2, 2), 0, color = c("red", "blue"))
  expect_equal(ob_covariance(p[1], p[2])@gradient, list(c("red", "blue")))
  # a gradient Bezier draws
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + x + ob_covariance(x[1], x[2])))
})

