library(testthat)
library(ggdiagram)

# circle ----
test_that(desc = "circle", {
  skip_on_cran()
  # area
  c1 <- ob_circle(radius = 3)
  c1@style <- ob_style(fill = "red")
  expect_equal(c1@fill, "red")
  bb <- c1@bounding_box
  expect_equal(c(bb@center@x, bb@center@y, bb@width, bb@height), c(0, 0, 6, 6))
  # 360 points, all on the circle
  pg <- c1@polygon
  expect_equal(nrow(pg), 360L)
  expect_equal(sqrt(pg$x^2 + pg$y^2), rep(3, 360))
  # drawn with the right size and fill
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + c1@geom())$data[[1]]
  expect_equal(range(built$x), c(-3, 3))
  expect_equal(range(built$y), c(-3, 3))
  expect_equal(unique(as.character(built$fill)), "red")
  # an arc of the same circle, from start to end
  a <- c1@arc(3, 4)
  expect_true(S7::S7_inherits(a, ob_arc))
  expect_equal(c(a@start@degree, a@end@degree, a@radius), c(3, 4, 3))
  expect_equal(a@center@xy, c1@center@xy)
  # angle_at() takes a point
  expect_equal(c1@angle_at(ob_point(0, 3))@degree, 90)
  # points on the circle, and normal points 1 unit beyond it
  expect_equal(c1@point_at(4)@xy, ob_polar(degree(4), 3)@xy)
  expect_equal(c1@normal_at(4)@xy, ob_polar(degree(4), 4)@xy)
  expect_equal(c1@normal_at(ob_point(3, 4))@xy, ob_point(2.4, 3.2)@xy)
  # tangents touch the circle, perpendicular to the radius
  t4 <- c1@tangent_at(4)
  p4 <- c1@point_at(4)
  expect_equal(t4@a * p4@x + t4@b * p4@y + t4@c, 0)
  expect_equal(t4@slope, -1 / tan(4 * pi / 180))
  expect_equal(c1@tangent_at(0)@xintercept, 3)
  t55 <- c1@tangent_at(ob_point(5, 5))
  expect_equal(c(t55@slope, t55@intercept), c(-1, 3 * sqrt(2)))
  expect_equal(c1@tangent_at(ob_point(5,0))@xintercept, 3)
  expect_output(print(c1), "<ob_circle>")
  expect_output(print(c1), "0 +0 +3 red")
  # a line placed to the right is tangent 1 unit beyond the circle
  expect_equal(place(ob_line(3,4), c1)@xintercept, 4)
  # 2r + sep = 7 apart, centered on the original
  expect_equal(ob_array(c1, 4)@center@x, c(-10.5, -3.5, 3.5, 10.5))
  expect_equal(c1@length, 1)
  expect_equal(c1@area , expected = 9 * pi)
  # perimeter
  expect_equal(c1@circumference, 6 * pi)
  expect_equal(c1@diameter, 6)
  expect_equal(ob_circle(x = 0, y = 0)@center@xy, ob_point(0, 0)@xy)
  expect_equal(ob_circle(x = 3)@center@xy, ob_point(3, 0)@xy)
  expect_equal(ob_circle(y = 3)@center@xy, ob_point(0, 3)@xy)
  # one circle per label
  cl <- ob_circle(color = 1, label = ob_label(c("A", "B")))
  expect_equal(cl@length, 2L)
  expect_equal(cl@label@label, c("A", "B"))
  p1 <- ob_point(0, 3)
  p2 <- ob_point(1, 1)
  p3 <- ob_point(1, 7)
  # the circle passes through all three points
  cc <- circle_from_3_points(p1, p2, p3)
  expect_equal(cc@length, 1L)
  expect_equal(cc@center@xy, ob_point(4.5, 4)@xy)
  for (p in list(p1, p2, p3)) {
    expect_equal(distance(cc@center, p), cc@radius)
  }
  # the same circle from one ob_point with all three (before, this gave
  # three copies, one per point)
  cc3 <- circle_from_3_points(bind(c(p1, p2, p3)))
  expect_equal(cc3@length, 1L)
  expect_equal(cc3@center@xy, cc@center@xy)
  expect_equal(cc3@radius, cc@radius)
  # ... goes to ob_circle()
  expect_equal(circle_from_3_points(p1, p2, p3, color = "blue")@color, "blue")
  expect_error(circle_from_3_points(bind(c(ob_point(1, 2), p2, p3))),
               "Points on the same line cannot lie on a circle\\.")

  expect_error(circle_from_3_points(bind(c(ob_point(1, 1:2), p2, p3))),
               "Either `p1` must have 3 points, or `p1`, `p2`, and `p3` must each have 1 point\\.")
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + as.geom(ob_circle(color = "red")))$data[[1]]
  expect_equal(unique(as.character(built$colour)), "red")

  c1 <- ob_circle(label = ob_label("A"))
  c2 <- ob_circle(x = 1, y = 1, label = ob_label("A"))
  expect_equal(c1@xy[1,1], c(x = 0))
  # a label adds a second layer
  expect_length(as.geom(c1), 2)
  expect_identical(c1 + ob_point(), c1)
  expect_identical(c1 - ob_point(), c1)
  expect_identical(ob_point() + c1, c1)
  expect_identical(ob_point() - c1, c1)
  expect_identical(c1 %|-% ob_point(1, 1),
                   ob_point(x = 0, y = 1))
  expect_identical(c1 %-|% ob_point(1, 1),
                   ob_point(x = 1, y = 0))
  expect_identical(ob_point(1, 1) %|-% c1,
                   ob_point(x = 1, y = 0))
  expect_identical(ob_point(1, 1) %-|% c1,
                   ob_point(x = 0, y = 1))
  expect_identical(c2 %|-% c1,
                   ob_point(x = 1, y = 0))
  expect_identical(c2 %-|% c1,
                   ob_point(x = 0, y = 1))

  expect_identical(nudge(ob_circle(), 1, 1),
                   ob_circle(x = 1, y = 1))
  expect_identical(nudge(ob_circle(), x = 1),
                   ob_circle(x = 1, y = 0))
  expect_identical(nudge(ob_circle(), y = 1),
                   ob_circle(x = 0, y = 1))

  expect_identical(data2shape(data.frame(x  = 1, y = 2), ob_circle),
                   ob_circle(x = 1, y = 2))
})

test_that("circle compass points", {
  c1 <- ob_circle()
  expect_equal(c1@east@x, 1)
  expect_equal(c1@east@y, 0)
  expect_equal(c1@west@x, -1)
  expect_equal(c1@west@y, 0)
  expect_equal(c1@north@x, 0)
  expect_equal(c1@north@y, 1)
  expect_equal(c1@south@x, 0)
  expect_equal(c1@south@y, -1)
  expect_equal(c1@northeast@x, sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@northeast@y, sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@northwest@x, -sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@northwest@y, sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@southeast@x, sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@southeast@y, -sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@southwest@x, -sqrt(2) / 2, tolerance = 1e-6)
  expect_equal(c1@southwest@y, -sqrt(2) / 2, tolerance = 1e-6)
})

test_that("circle derived values", {
  c2 <- ob_circle(center = ob_point(1, 2), radius = 3)

  # point_at
  expect_equal(c2@point_at(0)@x, 4)
  expect_equal(c2@point_at(0)@y, 2)

  # bounding_box
  expect_equal(c2@bounding_box@center@x, 1)
  expect_equal(c2@bounding_box@center@y, 2)
  expect_equal(c2@bounding_box@width, 6)
  expect_equal(c2@bounding_box@height, 6)

  # polar_line_at: point on east edge of unit circle -> vertical line x = 1
  c1 <- ob_circle()
  l <- c1@polar_line_at(ob_point(1, 0))
  expect_equal(l@a, 1)
  expect_equal(l@b, 0)
  expect_equal(l@c, -1)

  # get_tibble_defaults
  td <- get_tibble_defaults(ob_circle())
  expect_true(all(c("x0", "y0", "r") %in% names(td)))

  # circle_from_3_points return values
  c3p <- circle_from_3_points(ob_point(1, 1), ob_point(2, 4), ob_point(5, 3))
  expect_true(S7::S7_inherits(c3p, ob_circle))
  expect_equal(c3p@center@x, 3)
  expect_equal(c3p@center@y, 2)
  expect_equal(c3p@radius, sqrt(5), tolerance = 1e-6)
})

test_that("circle equation", {
  c1 <- ob_circle()
  expect_equal(
    equation(c1),
    "*x*<sup>2</sup> + *y*<sup>2</sup> = 1<sup>2</sup>"
  )
  expect_equal(equation(c1, type = "parametric"), "cos(*t*)<br>sin(*t*)")

  c2 <- ob_circle(center = ob_point(1, 2), radius = 3)
  expect_equal(
    equation(c2),
    "(*x* \u2212 1)<sup>2</sup> + (*y* \u2212 2)<sup>2</sup> = 3<sup>2</sup>"
  )
  expect_equal(
    equation(c2, type = "parametric"),
    "3cos(*t*) + 1<br>3sin(*t*) + 2"
  )
})


test_that("subsetting circles", {
  x <- ob_circle(x = 0:1, y = 2)
  x1 <- ob_circle(x = 0, y = 2)
  x2 <- ob_circle(x = c(0,0), y = 2)
  x11 <- x[1]
  expect_equal(x11@tibble, x1@tibble)
  x[2] <- ob_circle(x = 0, y = 2)
  expect_equal(x@tibble, x2@tibble)

})




test_that("== compares the centers and radii of circles", {
  expect_true(ob_circle(radius = 2) == ob_circle(radius = 2))
  # different radii (before, == compared a circle's radius with itself)
  expect_false(ob_circle(radius = 1) == ob_circle(radius = 2))
  expect_false(ob_circle(x = 1) == ob_circle(x = 2))
  # element by element
  expect_equal(
    ob_circle(radius = c(1, 2, 3)) == ob_circle(radius = c(1, 5, 3)),
    c(TRUE, FALSE, TRUE)
  )
})

test_that("fit draws a circle through the corners of the padded box", {
  nodes <- ob_circle(ob_point(c(0, 3), c(0, 1)), radius = 0.5)
  cc <- ob_circle(fit = nodes)
  expect_equal(cc@center@xy, ob_point(1.5, 0.5)@xy)
  expect_equal(cc@radius, sqrt(4.5^2 + 2.5^2) / 2)
  expect_equal(distance(cc@center, ob_point(3.75, 1.75)), cc@radius)
  expect_equal(ob_latent(fit = nodes)@radius, cc@radius)
  expect_error(ob_circle(fit = nodes, radius = 2), "Give `fit` or `radius`")
})

test_that("ob_array() takes a radius in ...", {
  expect_equal(ob_array(ob_circle(), k = 3, radius = c(1, 2, 3))@radius, c(1, 2, 3))
})
