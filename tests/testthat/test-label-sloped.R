# Whether a label slopes with its line is kept in the label

two <- function(...) {
  bind(
    ob_segment(ob_point(0, 0), ob_point(4, 4), label = "a", label_sloped = TRUE, ...),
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

test_that("short text is level on a segment, and longer text is beside it", {
  skip_on_cran()
  p1 <- ob_point(0, 0)
  p2 <- ob_point(4, 4)
  seg <- \(label, ...) ob_segment(p1, p2, label = label, ...)
  short <- seg(".45")
  expect_false(short@label@sloped)
  expect_identical(short@label@vjust, 0.5)
  expect_identical(short@label@fill, label_page_fill)
  expect_equal(c(degree(short@label@angle)@degree), 0)
  long <- seg("effect")
  expect_true(long@label@sloped)
  expect_identical(long@label@vjust, 0)
  expect_true(is.na(long@label@fill))
  expect_equal(c(degree(long@label@angle)@degree), 45)
  # what is given wins
  expect_true(seg(".45", label_sloped = TRUE)@label@sloped)
  expect_false(seg("effect", label_sloped = FALSE)@label@sloped)
  expect_true(seg(ob_label("a"))@label@sloped)
  # marks and tags are not counted, and numbers and angles are text
  expect_false(seg("***r*** = 1")@label@sloped)
  expect_false(seg("*b*<sub>12</sub>")@label@sloped)
  expect_false(seg("&beta;<sub>1</sub>")@label@sloped)
  expect_false(seg("*R*^2^~adj~")@label@sloped)
  expect_true(seg("a~b c~")@label@sloped)
  expect_false(seg(0.5)@label@sloped)
  expect_false(seg(degree(30))@label@sloped)
  # a set is treated alike, by its longest label
  expect_false(any(seg(c("a", "b", NA))@label@sloped))
  expect_true(all(seg(c("a", "effect"))@label@sloped))
  # set later, as the constructor would place it
  s <- ob_segment(p1, p2)
  s@label <- "a"
  expect_false(s@label_sloped)
  expect_identical(s@label@fill, label_page_fill)
  s@label <- "effect"
  expect_true(s@label_sloped)
  # it is kept by [ and bind()
  expect_false(seg(c("a", "b"))[2]@label@sloped)
  expect_equal(bind(c(seg("a"), seg("effect")))@label_sloped, c(FALSE, TRUE))
  # and so is that it was not given
  s <- seg(c("a", "b"))[2]
  s@label <- "effect"
  expect_true(s@label@sloped)
  s <- seg(c("a", "b"), label_sloped = FALSE)[2]
  s@label <- "effect"
  expect_false(s@label@sloped)
})

test_that("connect() has short text level on straight connectors only", {
  skip_on_cran()
  a <- ob_circle()
  b <- ob_circle(ob_point(6, 3))
  expect_false(connect(a, b, label = ".45")@label@sloped)
  expect_true(connect(a, b, label = "effect")@label@sloped)
  expect_true(connect(a, b, label = ".45", label_sloped = TRUE)@label@sloped)
  expect_true(connect(a, b, label = ".45", arc_bend = 0.3)@label@sloped)
  expect_true(connect(a, b, label = ".45", from_offset = "north")@label@sloped)
  expect_false(connect(a, b, label = "effect", route = "hv")@label@sloped)
})
