# Whether a label slopes with its line is kept in the label

two <- function(...) {
  bind(
    ob_segment(ob_point(0, 0), ob_point(4, 4), label = "a", ...),
    ob_segment(ob_point(0, 2), ob_point(4, 6), label = "b", label_sloped = FALSE)
  )
}

test_that("each label keeps whether it slopes", {
  s <- two()
  expect_equal(s@label@sloped, c(TRUE, FALSE))
  expect_equal(s@label_sloped, c(TRUE, FALSE))
  expect_true(s[1]@label_sloped)
  expect_false(s[2]@label_sloped)
  # only the first is turned to its line when it is drawn
  expect_equal(segment_label_line(s)[[1]], c(0, NA))
  v <- ob_segment(
    ob_point(0, c(0, 2)), ob_point(4, c(4, 6)),
    label = c("a", "b"), label_sloped = c(TRUE, FALSE)
  )
  expect_equal(c(degree(v@label@angle)@degree), c(45, 0))
})

test_that("a label's own sloped and angle win over label_sloped", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(4, 4)
  s <- ob_segment(p1, p2, label = ob_label("a", sloped = FALSE))
  expect_false(s@label_sloped)
  s <- ob_segment(p1, p2, label = ob_label("a", sloped = TRUE), label_sloped = FALSE)
  expect_true(s@label_sloped)
  expect_equal(c(degree(s@label@angle)@degree), 45)
  # an angle set by hand that happens to be the line's is not turned
  s <- ob_segment(p1, p2, label = ob_label("a", angle = 45))
  expect_null(segment_label_line(s))
  expect_null(segment_label_line(s[1]))
})

test_that("label_sloped can be changed, with or without a label", {
  s <- ob_segment(ob_point(0, 0), ob_point(4, 4), label_sloped = FALSE)
  expect_false(s@label_sloped)
  s@label <- "a"
  expect_false(s@label@sloped)
  b <- ob_bezier(ob_point(c(0, 2, 4), c(0, 3, 0)), label = "a")
  expect_true(b@label@sloped)
  b@label_sloped <- FALSE
  expect_false(b@label@sloped)
})

test_that("only sloped labels turn with their segments", {
  s <- rotate(two(), degree(30))
  expect_equal(c(degree(s@label@angle)@degree), c(75, 0))
  s <- reflect(two(), ob_line(xintercept = 0))
  expect_equal(c(degree(s@label@angle)@degree), c(-45, 0))
})

test_that("curves bound with sloped and level labels draw both kinds", {
  skip_on_cran()
  curves <- list(
    bezier = \(...) ob_bezier(ob_point(c(0, 2, 4), c(0, 3, 0)), label = "a", ...),
    path = \(...) ob_path(ob_point(c(0, 2, 4), c(0, 3, 0)), label = "a", ...),
    arc = \(...) ob_arc(end = 90, label = "a", ...)
  )
  for (n in names(curves)) {
    x <- bind(curves[[n]](label_sloped = TRUE), curves[[n]](label_sloped = FALSE))
    layers <- ggplot2::ggplot_build(ggdiagram() + x)$plot$layers
    kinds <- vapply(layers, \(l) class(l$geom)[1], "")
    expect_true(all(c("GeomLabelpath", "GeomRichText") %in% kinds), label = n)
  }
})
