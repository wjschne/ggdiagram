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

test_that("changing sloped after a segment is made turns its label", {
  s <- ob_segment(ob_point(0, 0), ob_point(4, 4), label = "a")
  s@label_sloped <- FALSE
  expect_equal(c(degree(s@label@angle)@degree), 0)
  s@label@sloped <- TRUE
  expect_true(s@label_sloped)
  expect_equal(c(degree(s@label@angle)@degree), 45)
  # only the ones that changed
  s <- two()
  s@label@sloped <- c(TRUE, TRUE)
  expect_equal(c(degree(s@label@angle)@degree), c(45, 45))
  # an angle set by hand is kept
  s@label@angle <- c(10, 20)
  expect_equal(c(degree(s@label@angle)@degree), c(10, 20))
  expect_null(segment_label_line(s))
})

test_that("connectors, functions, and replaced lines keep mixed labels", {
  skip_on_cran()
  a <- ob_circle(ob_point(0, c(0, 3)), radius = 0.4)
  b <- ob_circle(ob_point(5, c(1, 4)), radius = 0.4)
  mixed <- c(TRUE, FALSE)
  lab <- ob_label(c("a", "b"), sloped = mixed)
  expect_equal(connect(a, b, label = lab)@label_sloped, mixed)
  expect_equal(connect(a, b, label = lab, arc_bend = 0.2)@label_sloped, mixed)
  expect_equal(connect(a, b, label = lab, route = "hvh")@label_sloped, mixed)
  s <- connect(a, b, label = lab)
  expect_equal(bind(unbind(s))@label_sloped, mixed)
  s[1] <- s[2]
  expect_equal(rep_len(s@label_sloped, 2), c(FALSE, FALSE))
  f <- ob_function(list(sin, cos), xlim = c(0, 6), label = lab)
  expect_equal(f@label_sloped, mixed)
  expect_equal(f@path@label_sloped, mixed)
})

test_that("bind() keeps labels with their objects", {
  skip_on_cran()
  # several unlabeled objects before a labeled one
  plain <- ob_segment(ob_point(0, 0:1), ob_point(4, 0:1))
  named <- ob_segment(ob_point(0, 2), ob_point(4, 2), label = "a")
  s <- bind(plain, named)
  expect_equal(s@label@label, c(NA, NA, "a"))
  expect_equal(s@label@center@y[3], 2)
  arcs <- bind(
    ob_arc(end = c(90, 100), label = ob_label(c("a", "b"), sloped = c(TRUE, FALSE))),
    ob_arc(end = c(110, 120))
  )
  expect_length(as.geom(arcs[3:4]), 1)
  expect_no_error(ggplot2::ggplotGrob(ggdiagram() + arcs))
})

test_that("an unfilled label can be among filled ones", {
  skip_on_cran()
  x <- ob_label(c("a", "b"), x = 0:1, fill = c(NA, "white"))
  expect_no_error(ggplot2::ggplotGrob(ggdiagram() + x))
})
