box <- \(...) {
  ob_parts(
    list(a = "A", b = list(b1 = "x", b2 = list(b21 = "y", b22 = "z")), c = "C<br>D"),
    ...
  )
}

test_that("parts are rectangles in a group, sized by their lines", {
  b <- box(id = "b")
  expect_true(is_group(b))
  expect_equal(c(b@width, b@height), c(3, 3.2))
  expect_true(S7::S7_inherits(b["a"], ob_rectangle))
  expect_equal(b["a"]@height, 0.7)
  expect_equal(b["c"]@height, 1.1)
  # they follow each other without gaps, from the top down
  expect_equal(b["a"]@north@y, 1.6)
  expect_equal(b["a"]@south@y, b["b"]@north@y)
  expect_equal(b["b"]@south@y, b["c"]@north@y)
  expect_equal(b["c"]@south@y, -1.6)
  # a divided part is a group, found by its name as its own parts are
  expect_true(is_group(b["b"]))
  expect_equal(b["b1"]@east@x, b["b22"]@west@x)
  expect_equal(c(b["b22"]@width, b["b22"]@height), c(1.5, 0.7))
  # HTML and plain line breaks
  expect_equal(ob_parts("a<br/>b<br>c\nd")@height, 4 * 0.4 + 0.3)
  expect_equal(ob_parts(NA)@height, 0.7)
})

test_that("where, ratio, height, and the center set the layout", {
  first <- \(where) ob_parts(c(p = "1", q = "2"), where = where, height = 2)["p"]@center@xy
  expect_equal(unname(first("south")), cbind(0, 0.5))
  expect_equal(unname(first("above")), cbind(0, -0.5))
  expect_equal(unname(first("right")), cbind(-0.75, 0))
  expect_equal(unname(first(180)), cbind(0.75, 0))
  b <- ob_parts(c(p = "1", q = "2"), ob_point(1, 2), width = 4, height = 4, ratio = c(1, 3), y = 5)
  expect_equal(unname(b@center@xy), cbind(1, 5))
  expect_equal(c(b["p"]@height, b["q"]@height), c(1, 3))
})

test_that("only the outer corners of the box are rounded", {
  b <- box(vertex_radius = 0.2)
  expect_equal(unname(b["a"]@vertex_radius), c(0.2, 0.2, 0, 0))
  expect_equal(unname(b["c"]@vertex_radius), c(0, 0, 0.2, 0.2))
  expect_length(b["b1"]@vertex_radius, 0)
  # columns, a divided part at an end, and named corners
  b <- ob_parts(list(a = list(a1 = "1", a2 = "2"), b = "3"), vertex_radius = c(north = 0.2))
  expect_equal(unname(b["a1"]@vertex_radius), c(0, 0.2, 0, 0))
  expect_equal(unname(b["a2"]@vertex_radius), c(0.2, 0, 0, 0))
  expect_length(b["b"]@vertex_radius, 0)
  expect_equal(unname(ob_parts("one", vertex_radius = 0.2)@members[[1]]@vertex_radius), rep(0.2, 4))
})

test_that("styles go to the parts or to their text", {
  b <- ob_parts(
    list(a = "A", b = ob_label("B", fill = "pink", size = 20), c = ob_label("C"), d = list(d1 = "D")),
    fill = c("red", NA, "blue", "gold"),
    color = "navy",
    text.color = c("white", NA, NA, NA),
    halign = "left",
    style = ob_style(linewidth = 2, color = "green", size = 9)
  )
  expect_equal(b["a"]@fill, "red")
  expect_equal(b["d1"]@fill, "gold")
  expect_equal(b["a"]@color, "navy")
  expect_equal(b["d1"]@linewidth, 2)
  expect_equal(b["a"]@label@text.color, "white")
  expect_length(b["c"]@label@text.color, 0)
  # text has no box of its own, unless its label sets one
  expect_true(is.na(b["a"]@label@fill))
  expect_true(is.na(b["c"]@label@fill))
  expect_equal(b["b"]@label@fill, "pink")
  expect_equal(c(b["a"]@label@size, b["b"]@label@size), c(9, 20))
  expect_equal(b["a"]@label@text_width, Inf)
  p <- ob_parts(c("a", "b"), label.padding = ggplot2::margin(1, 2, 3, 4))
  expect_equal(as.numeric(p@members[[2]]@label@label.padding[[1]][[1]]), 1:4)
  # one shadow, under the whole box
  s <- ob_parts(c("a", "b"), shadow = TRUE)
  expect_length(s@members, 3)
  expect_equal(s@members[[1]]@height, s@height)
  expect_length(s@members[[2]]@shadow, 0)
})

test_that("the box acts as one, and its parts are changed and connected", {
  skip_on_cran()
  b <- box(vertex_radius = 0.2)
  r <- rotate(b, 30)
  expect_equal(c(r@width, r@height), c(3, 3.2))
  expect_equal(rescale(b, 2)["b21"]@width, 3)
  # mirrored corners stay on the outside
  m <- reflect(b, ob_line(slope = 0, intercept = 0))
  p <- get_tibble(m["a"])
  expect_equal(min(p$y), -1.6)
  expect_false(any(abs(p$y + 1.6) < 1e-9 & abs(abs(p$x) - 1.5) < 1e-9))
  expect_true(any(abs(p$y + 0.9) < 1e-9 & abs(abs(p$x) - 1.5) < 1e-9))

  b["a"]@fill <- "gold"
  expect_equal(b["a"]@fill, "gold")
  # parts with different corners are kept apart
  expect_true(S7::S7_inherits(b[c("a", "c")], ob_shape_list))
  k <- connect(b["b"], ob_circle(ob_point(6, 0)))
  expect_equal(k@p1@x, 1.5)
  expect_equal(unique(k@color), "black")
})

test_that("ob_parts() gives clear errors", {
  expect_error(ob_parts(character(0)), "at least one part")
  expect_error(ob_parts(list(c("a", "b"))), "give a list")
  expect_error(ob_parts(list(ob_label(c("a", "b")))), "one `ob_label\\(\\)`")
  expect_error(ob_parts("a", width = 0), "positive number")
  expect_error(ob_parts("a", height = -1), "positive number")
  expect_error(ob_parts("a", where = 45), "four sides")
  expect_error(ob_parts(c("a", "b"), ratio = 1), "each of the 2 parts")
  expect_error(ob_parts(c("a", "b"), fill = rep("red", 3)), "`fill` must have one value")
  expect_error(ob_parts("a", vertex_radius = grid::unit(1, "mm")), "plot units")
  expect_error(ob_parts("a", center = ob_point(1:2, 0)), "one <ob_point>")
  expect_error(ob_parts("a", x = 1:2), "makes one box")
  expect_warning(ob_parts("a", bogus = 1), "bogus")
})
