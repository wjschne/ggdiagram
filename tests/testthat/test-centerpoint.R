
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
  variance_colors <- function(...) {
    v <- ob_variance(ob_circle(...), label = "a")
    c(as.character(v@color), as.character(v@label@color))
  }
  expect_equal(variance_colors(color = NA, fill = "blue"), c("blue", "blue"))
  expect_equal(variance_colors(color = NA), c("black", "black"))
  # an outline comes first, and one that is not set is black
  expect_equal(variance_colors(color = "red", fill = "blue"), c("red", "red"))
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
