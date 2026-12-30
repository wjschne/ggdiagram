
test_that("@point_at() takes styles for every shape", {
  skip_on_cran()
  shapes <- list(
    ob_circle(), ob_ellipse(), ob_rectangle(),
    ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2))),
    ob_ngon(), ob_reuleaux(), ob_star(), ob_arc(), ob_wedge()
  )
  for (s in shapes) {
    p <- s@point_at(degree(60), color = "red", size = 3)
    expect_equal(p@color, "red")
    expect_equal(p@size, 3)
  }
})

test_that("a text label set after a shape is made is placed", {
  r <- set_props(ob_rectangle(center = ob_point(1, 2), angle = 30), label = "Box")
  expect_true(S7::S7_inherits(r@label, ob_label))
  expect_equal(r@label@center@xy, ob_point(1, 2)@xy)
  expect_equal(as.numeric(r@label@angle), 30)

  s <- set_props(ob_segment(ob_point(0, 0), ob_point(2, 2)), label = "s")
  expect_true(S7::S7_inherits(s@label, ob_label))
  expect_equal(s@label@center@xy, ob_point(1, 1)@xy)

  # the label is drawn
  p <- ggdiagram() + set_props(ob_circle(), label = "C")
  expect_true(any(vapply(ggplot2::ggplot_build(p)$data, \(d) "label" %in% names(d), logical(1))))
})

test_that("variances of shapes without an outline have the color of the fill", {
  skip_on_cran()
  variance_colors <- function(...) {
    v <- ob_variance(ob_circle(...), label = "a")
    c(as.character(v@color), as.character(v@label@color))
  }
  expect_equal(variance_colors(color = NA, fill = "blue"), c("blue", "blue"))
  expect_equal(variance_colors(color = NA), c("black", "black"))
  # an outline comes first, and one that is not set is black
  expect_equal(variance_colors(color = "darkred", fill = "blue"), c("darkred", "darkred"))
  expect_equal(variance_colors(fill = "white"), c("black", "black"))

  # as connect() and ob_covariance() do
  x <- ob_circle(ob_point(0, 0), color = NA, fill = "blue")
  y <- ob_circle(ob_point(4, 0), color = NA, fill = "blue")
  expect_equal(as.character(ob_variance(x)@color), as.character(connect(x, y)@color))
  expect_equal(as.character(ob_variance(x)@color), as.character(ob_covariance(x, y)@color))

  # each shape gives its own, and a color that is given wins
  both <- bind(c(x, ob_circle(ob_point(4, 0), color = "red")))
  expect_equal(as.character(ob_variance(both)@color), c("blue", "red"))
  expect_equal(as.character(ob_variance(x, where = c(0, 90))@color), c("blue", "blue"))
  expect_equal(as.character(ob_variance(x, color = "green")@color), "green")
  expect_equal(as.character(ob_variance(x, style = ob_style(color = "green"))@color), "green")
  expect_equal(as.character(ob_variance(ob_rectangle(color = NA, fill = "blue"))@color), "blue")

  # it is drawn
  expect_no_warning(ggplot2::ggplotGrob(ggdiagram() + x + ob_variance(x, label = "a")))
})

test_that("width gives a variance the same size and shape on every object", {
  skip_on_cran()
  curve <- function(...) {
    p <- ob_variance(...)@p[[1]]
    cbind(p@x, p@y)
  }
  # the curve that the default theta gives on a circle
  a <- ob_circle(radius = 1.7)
  w <- 2 * 1.7 * sin(25 * pi / 180)
  expect_equal(curve(a, width = w), curve(a))
  expect_equal(curve(a, width = w, looseness = 1.4, bend = 10), curve(a, looseness = 1.4, bend = 10))
  # the distances between its control points are the same on other objects
  shapes <- list(ob_rectangle(width = 3, height = 1), ob_ellipse(a = 2, b = 0.5), ob_ngon(), ob_observed())
  for (shape in shapes) {
    for (where in c(90, 180, 20)) {
      expect_equal(
        c(stats::dist(curve(shape, width = 0.5, where = where))),
        c(stats::dist(curve(a, width = 0.5))),
        tolerance = 1e-5
      )
    }
  }
  # one for each object
  two <- ob_circle(ob_point(c(0, 5), 0), radius = c(1, 2))
  apart <- \(v) vapply(v@p, \(p) (p[1] - p[5])@r, numeric(1))
  expect_equal(apart(ob_variance(two, width = c(0.5, 1))), c(0.5, 1))
  expect_equal(apart(ob_variance(two, width = 0.5)), c(0.5, 0.5))

  expect_error(ob_variance(a, width = 9), "wider than the object")
  expect_error(ob_variance(a, width = -1), "greater than 0")
  expect_error(ob_variance(a, width = "a"), "greater than 0")
  expect_warning(ob_variance(a, width = 1, theta = 30), "does not apply")
})
