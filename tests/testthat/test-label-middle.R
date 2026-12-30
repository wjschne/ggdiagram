# Labels at the middle of what is seen of an arrow (R/label_middle.R)

a <- ob_point(0, 0)
b <- ob_point(4, 0)

# where the labels of a plot are drawn, in mm
labels_at <- function(o, width = 4) {
  d <- read_diagram(ggdiagram() + o, width, width)[[1]]
  do.call(rbind, lapply(d$labels, \(l) l$at))
}

# how far (mm) the labels are from the exact middle of their lines
moved <- function(o, width = 4) {
  exact <- o
  exact@label@position <- 0.5
  labels_at(o, width) - labels_at(exact, width)
}

test_that("a label is moved from an arrowhead by half of its length, at any size", {
  skip_on_cran()
  one <- ob_segment(a, b, label = "a", arrow_head = arrowhead())
  small <- moved(one, 3)
  expect_lt(small[1], -1)
  expect_equal(small[2], 0)
  # the head has the same length (mm) in a larger figure
  expect_equal(moved(one, 8), small, tolerance = 1e-6)
  # twice the head, twice as far
  long <- ob_segment(a, b, label = "a", arrow_head = arrowhead(), arrowhead_length = 14)
  short <- ob_segment(a, b, label = "a", arrow_head = arrowhead(), arrowhead_length = 7)
  expect_equal(moved(long), 2 * moved(short), tolerance = 1e-6)
  # fins are at the other end
  fins <- ob_segment(a, b, label = "a", arrow_fins = arrowhead())
  expect_equal(moved(fins, 3), -small, tolerance = 1e-6)
  # and a gap at one end counts too
  expect_equal(moved(ob_segment(a, b, label = "a", resect_head = 6)), cbind(-3, 0), tolerance = 1e-6)
})

test_that("labels of lines with like ends, or with a place of their own, stay", {
  skip_on_cran()
  h <- arrowhead()
  expect_null(label_middle_rows(ob_segment(a, b, label = "a")))
  expect_null(label_middle_rows(ob_segment(a, b, label = "a", arrow_head = h, arrow_fins = h)))
  expect_null(label_middle_rows(ob_segment(a, b, arrow_head = h)))
  half <- ob_segment(a, b, label = ob_label("a", position = 0.5), arrow_head = h)
  expect_null(label_middle_rows(half))
  by_hand <- ob_segment(a, b, label = ob_label("a", center = ob_point(1, 0)), arrow_head = h)
  expect_null(label_middle_rows(by_hand))
  # lined up, also when that is the middle
  two <- ob_segment(ob_point(0, 0:1), ob_point(4, 0:1), label = c("a", "b"), arrow_head = h)
  expect_equal(label_middle_rows(two), 1:2)
  expect_null(label_middle_rows(two@set_label_x(position = 0.5)))
  curve <- ob_bezier(ob_point(c(0, 2, 4), c(0, 2, 0)), label = "a", arrow_head = h)
  expect_equal(label_middle_rows(curve), 1)
  expect_null(label_middle_rows(curve@set_label_x(position = 0.5)))
  # one of two
  two@label@position <- c(NA, 0.5)
  expect_equal(label_middle_rows(two), c(1, NA))
  d <- moved(two)
  expect_lt(d[1, 1], -1)
  expect_equal(d[2, ], c(0, 0))
})

test_that("labels of arcs, curves, and paths move along them", {
  skip_on_cran()
  h <- arrowhead()
  straight <- moved(ob_segment(a, b, label = "a", arrow_head = h))[1]
  # counterclockwise, so the head is on the left
  arc <- \(...) ob_arc(center = a, radius = 2, start = 0, end = 180, label = "a", arrow_head = h, ...)
  curve <- \(...) ob_bezier(ob_point(c(0, 1, 3, 4), c(0, 2, 2, 0)), label = "a", arrow_head = h, ...)
  path <- \(...) ob_path(ob_point(c(0, 4, 4), c(0, 0, -1)), label = "a", arrow_head = h, ...)
  expect_equal(moved(arc())[1], -straight, tolerance = 0.02)
  expect_equal(moved(curve(label_sloped = FALSE))[1], straight, tolerance = 0.02)
  expect_equal(moved(path(label_sloped = FALSE))[1], straight, tolerance = 0.02)
  # text along a line is moved as geomtextpath draws it
  x_of <- function(o) {
    f <- withr::local_tempfile(fileext = ".png")
    ragg::agg_png(f, 4, 4, units = "in", res = 72)
    withr::defer(grDevices::dev.off())
    # a panel, whose sides go from 0 to 1
    grid::pushViewport(grid::viewport())
    g <- ggplot2::layer_grob(ggdiagram() + o, 2)[[1]]
    drawn <- grid::makeContent(g)
    text <- Filter(\(k) inherits(k, "text"), as.list(drawn$children))[[1]]
    mean(grid::convertX(text$x, "mm", valueOnly = TRUE))
  }
  skip_if_not_installed("ragg")
  for (o in list(arc(label_sloped = TRUE), curve(), path())) {
    exact <- o
    exact@label@position <- 0.5
    expect_equal(abs(x_of(o) - x_of(exact)), abs(straight), tolerance = 0.1)
  }
})

test_that("what a label cuts off its arrow is not counted", {
  skip_on_cran()
  end <- ob_label("A wide label", center = ob_point(4, 0))
  o <- connect(ob_circle(a, radius = 0.3), end, label = "q")
  plain <- ob_segment(o@p1, o@p2, label = "q", arrow_head = arrowhead())
  expect_lt(moved(o)[1], moved(plain)[1] - 2)
})

test_that("labels are centered on arrows whose heads were made smaller to fit", {
  skip_on_cran()
  o <- ob_segment(a, b, label = "a", arrow_head = arrowhead(), arrowhead_length = 60)
  frame <- ob_rectangle(width = 60, height = 60)
  exact <- o
  exact@label@position <- 0.5
  at <- \(s) labels_at(list(frame, s))
  # by less than a quarter of the arrow, as the head takes at most half of it
  d <- (at(exact) - at(o))[1]
  expect_gt(d, 0)
  expect_lt(d, 101.6 / 60 * 4 / 4 + 0.1)
})

test_that("the label of a loop stays over its middle", {
  skip_on_cran()
  g <- ob_graph(data.frame(from = c("A", "A"), to = c("B", "A"), label = c("x", "again")))
  rows <- lapply(unbind(g@edges), label_middle_rows)
  ids <- vapply(unbind(g@edges), \(o) o@label@label, "")
  expect_null(rows[[which(ids == "again")]])
  expect_equal(rows[[which(ids == "x")]], 1)
})

test_that("aligned labels stay in line, and position = 0.5 is the exact middle", {
  skip_on_cran()
  dg <- ob_path_diagram("F =~ .8*a + .7*b + .6*c\ny ~ .5*F")
  loadings <- dg@paths[c("F =~ a", "F =~ b", "F =~ c")]
  expect_null(label_middle_rows(loadings))
  dg <- ob_path_diagram("y ~ .5*x")
  regression <- function(d) unbind(d@paths)[[which(vapply(unbind(d@paths), \(o) o@id, "") == "y ~ x")]]
  expect_equal(label_middle_rows(regression(dg)), 1)
  expect_null(label_middle_rows(regression(restyle(dg, "regression labels", position = 0.5))))
})
