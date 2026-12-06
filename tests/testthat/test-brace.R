library(ggdiagram)
library(testthat)

br <- function(...) ob_brace(ob_point(0, 0), ob_point(2, 0), ...)

# construction ----

test_that("ob_brace stores its end points and depth", {
  b <- br()
  expect_true(S7::S7_inherits(b, ob_brace))
  expect_equal(b@p1@xy, ob_point(0, 0)@xy)
  expect_equal(b@p2@xy, ob_point(2, 0)@xy)
  expect_equal(b@depth, 0.25)
  expect_equal(b@position, 0.5)
  expect_equal(b@n, 101)
  expect_equal(b@length, 1L)
})

test_that("x, y, xend, and yend override the end points", {
  b <- ob_brace(x = 1, y = 2, xend = 3, yend = 4)
  expect_equal(b@p1@xy, ob_point(1, 2)@xy)
  expect_equal(b@p2@xy, ob_point(3, 4)@xy)
})

test_that("ob_brace is vectorized and recycles its arguments", {
  b <- ob_brace(ob_point(0, c(0, 1)), ob_point(2, c(0, 1)), depth = c(0.25, -0.5))
  expect_equal(b@length, 2L)
  expect_equal(b@depth, c(0.25, -0.5))
  expect_equal(b@tip@xy, ob_point(c(1, 1), c(0.25, 0.5))@xy)
  # one brace with several labels makes one brace per label
  expect_equal(br(label = c("a", "b"))@length, 2L)
})

test_that("ob_brace checks its arguments", {
  expect_error(ob_brace(ob_point(0, 0)), "`p1` and `p2` must be <ob_point> objects")
  expect_error(br(depth = "a"), "`depth` must be numeric, not a string\\.")
  expect_error(br(position = 1.5), "`position` must be a number from 0 to 1\\.")
  expect_error(br(position = "a"), "`position` must be a number from 0 to 1\\.")
})

test_that("arguments win over style, and style over defaults (ARG-2a)", {
  s <- ob_style(color = "blue", linewidth = 2)
  b <- br(color = "red", style = s)
  expect_equal(b@color, "red")
  expect_equal(b@linewidth, 2)
  expect_equal(br(style = ob_style(n = 21))@n, 21)
  # the end points' styles come first
  expect_equal(ob_brace(ob_point(0, 0, color = "green"), ob_point(1, 0))@color, "green")
})

# geometry ----

test_that("the tip is depth to the left of the direction from p1 to p2", {
  expect_equal(br()@tip@xy, ob_point(1, 0.25)@xy)
  # swapping the points or a negative depth points it the other way
  expect_equal(ob_brace(ob_point(2, 0), ob_point(0, 0))@tip@xy, ob_point(1, -0.25)@xy)
  expect_equal(br(depth = -0.25)@tip@xy, ob_point(1, -0.25)@xy)
  # a vertical brace going up points left
  expect_equal(ob_brace(ob_point(0, 0), ob_point(0, 2))@tip@xy, ob_point(-0.25, 1)@xy)
})

test_that("polygon traces the brace from p1 through the tip to p2", {
  pg <- br()@polygon
  expect_named(pg, c("group", "x", "y"))
  # 4 curls of ceiling(101 / 4) points
  expect_equal(nrow(pg), 4 * 26)
  expect_equal(unlist(pg[1, c("x", "y")]), c(x = 0, y = 0))
  expect_equal(unlist(pg[nrow(pg), c("x", "y")]), c(x = 2, y = 0))
  expect_true(any(abs(pg$x - 1) < 1e-12 & abs(pg$y - 0.25) < 1e-12))
  # the brace stays between its ends and the tip
  expect_equal(range(pg$x), c(0, 2))
  expect_equal(range(pg$y), c(0, 0.25))
  # symmetric about its middle
  expect_equal(pg$x + rev(pg$x), rep(2, nrow(pg)))
  expect_equal(pg$y, rev(pg$y))
  # the straight runs are at half the depth
  expect_true(any(abs(pg$y - 0.125) < 1e-12))
  expect_equal(nrow(br(n = 21)@polygon), 4 * 6)
})

test_that("position moves the tip along the brace", {
  b <- ob_brace(ob_point(0, 0), ob_point(4, 0), depth = 0.4, position = 0.2, label = "a")
  expect_equal(b@tip@xy, ob_point(0.8, 0.4)@xy)
  expect_equal(b@label@center@xy, b@tip@xy)
  pg <- b@polygon
  expect_equal(unlist(pg[which.max(pg$y), c("x", "y")]), c(x = 0.8, y = 0.4))
  expect_equal(range(pg$x), c(0, 4))
  # at an end, the tip rises straight from that end
  b0 <- ob_brace(ob_point(0, 0), ob_point(4, 0), position = 0)
  expect_equal(b0@tip@xy, ob_point(0, 0.25)@xy)
  expect_equal(min(b0@polygon$x), 0)
  # one position per brace
  b2 <- ob_brace(ob_point(0, c(0, 1)), ob_point(4, c(0, 1)), position = c(0.25, 0.75))
  expect_equal(b2@tip@x, c(1, 3))
  expect_equal(b2[2]@position, 0.75)
})

test_that("bounding_box contains the brace", {
  bb <- br()@bounding_box
  expect_equal(bb@southwest@xy, ob_point(0, 0)@xy)
  expect_equal(bb@northeast@xy, ob_point(2, 0.25)@xy)
})

test_that("a brace with no depth is a straight line", {
  pg <- br(depth = 0)@polygon
  expect_equal(unique(pg$y), 0)
  expect_equal(range(pg$x), c(0, 2))
})

# label ----

test_that("a label goes beyond the tip, on the side the brace points to", {
  b <- br(label = "Span")
  expect_true(S7::S7_inherits(b@label, ob_label))
  expect_equal(b@label@center@xy, b@tip@xy)
  # above the tip: centered horizontally, bottom-aligned
  expect_equal(b@label@hjust, polar2just(degree(90), 1.2, axis = "h"))
  expect_equal(b@label@vjust, polar2just(degree(90), 1.2, axis = "v"))
  b_down <- br(depth = -0.25, label = "Span")
  expect_equal(b_down@label@vjust, polar2just(degree(-90), 1.2, axis = "v"))
  # a center or justification that is given is kept
  b_c <- br(label = ob_label("A", center = ob_point(5, 5), hjust = 0))
  expect_equal(b_c@label@center@xy, ob_point(5, 5)@xy)
  expect_equal(b_c@label@hjust, 0)
})

# styles and tibble ----

test_that("style and tibble", {
  b <- br(color = "red", linewidth = 2, id = "b1")
  expect_equal(b@style@color, "red")
  expect_equal(b@style@linewidth, 2)
  b@style <- ob_style(color = "blue")
  expect_equal(b@color, "blue")
  expect_equal(b@linewidth, 2)
  d <- b@tibble
  expect_equal(
    unlist(d[1, c("x", "y", "xend", "yend", "depth", "position")]),
    c(x = 0, y = 0, xend = 2, yend = 0, depth = 0.25, position = 0.5)
  )
  expect_equal(d$id, "b1")
})

test_that("str shows the end points, depth, and position", {
  expect_output(str(br()), "@ depth   : num 0.25", fixed = TRUE)
  expect_output(str(br()), "@ position: num 0.5", fixed = TRUE)
})

# geom ----

test_that("geom draws the brace as a path, with its label", {
  b <- br(color = "red", linewidth = 2, label = "Span")
  g <- b@geom()
  expect_length(g, 2)
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data
  expect_equal(range(built[[1]]$x), c(0, 2))
  expect_equal(range(built[[1]]$y), c(0, 0.25))
  expect_equal(unique(built[[1]]$colour), "red")
  expect_equal(unique(built[[1]]$linewidth), 2)
  expect_equal(c(built[[2]]$x, built[[2]]$y), c(1, 0.25))
  # without a label, one layer; defaults fill unset styles
  p <- ggdiagram() + br()
  expect_length(p$layers, 1)
  d1 <- ggplot2::layer_data(p, 1)
  expect_equal(unique(d1$colour), "black")
  # several braces are separate groups
  b2 <- ob_brace(ob_point(0, c(0, 1)), ob_point(2, c(0, 1)))
  expect_equal(length(unique(ggplot2::layer_data(ggdiagram() + b2, 1)$group)), 2)
})

# subsetting and binding ----

test_that("[ and bind", {
  b <- ob_brace(
    ob_point(0, c(0, 1)),
    ob_point(2, c(0, 1)),
    depth = c(0.25, 0.5),
    label = c("a", "b"),
    id = c("first", "second")
  )
  expect_equal(b[2]@depth, 0.5)
  expect_equal(b["second"]@tip@xy, ob_point(1, 1.5)@xy)
  expect_equal(b[2]@label@label, "b")
  bb <- bind(list(br(), br(depth = 1)))
  expect_true(S7::S7_inherits(bb, ob_brace))
  expect_equal(bb@depth, c(0.25, 1))
  expect_length(unbind(bb), 2)
})

# moving ----

test_that("nudge, rotate, and rescale move the brace and its label", {
  b <- br(label = "Span")
  nb <- nudge(b, 1, 2)
  expect_equal(nb@tip@xy, ob_point(2, 2.25)@xy)
  expect_equal(nb@label@center@xy, nb@tip@xy)
  expect_equal(nudge(b, x = 1)@p1@xy, ob_point(1, 0)@xy)
  expect_equal(nudge(b, y = 1)@p1@xy, ob_point(0, 1)@xy)
  expect_equal(nudge(b)@p1@xy, b@p1@xy)
  expect_equal(nudge(b, ob_point(1, 1))@p2@xy, ob_point(3, 1)@xy)

  r <- rotate(b, 90)
  expect_equal(r@p2@xy, ob_point(0, 2)@xy)
  expect_equal(r@tip@xy, ob_point(-0.25, 1)@xy)
  expect_equal(r@label@center@xy, r@tip@xy)

  s <- rescale(b, 2)
  expect_equal(s@p2@xy, ob_point(4, 0)@xy)
  expect_equal(s@depth, 0.5)
  expect_equal(s@tip@xy, ob_point(2, 0.5)@xy)
  expect_equal(s@label@center@xy, s@tip@xy)
})

# connect ----

test_that("connect starts or ends at the tip", {
  b <- br()
  c1 <- connect(b, ob_point(1, 3))
  expect_equal(c1@p1@xy, ob_point(1, 0.25)@xy)
  expect_equal(c1@p2@xy, ob_point(1, 3)@xy)
  # to a circle, the connector ends at its edge
  c2 <- connect(b, ob_circle(ob_point(1, 3), radius = 0.5))
  expect_equal(c2@p2@xy, ob_point(1, 2.5)@xy)
  c3 <- connect(ob_circle(ob_point(1, 3), radius = 0.5), b)
  expect_equal(c3@p1@xy, ob_point(1, 2.5)@xy)
  expect_equal(c3@p2@xy, b@tip@xy)
})
