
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
