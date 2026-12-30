types <- function(o) {
  vapply(o@mark, \(m) if (is.null(m)) NA_character_ else paste0(m@type, m@k), "")
}

# the marks drawn on each line of the first layer, in mm
drawn_marks <- function(p, width = 100, height = 100) {
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f, width = width / 25.4, height = height / 25.4)
  on.exit(grDevices::dev.off())
  b <- ggplot2::ggplot_build(
    p + ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin())
  )
  g <- ggplot2::layer_grob(b, 1)[[1]]
  # a viewport the size of the page, as a panel is
  grid::pushViewport(grid::viewport())
  g <- grid::makeContent(g)
  lapply(g$children[grep("^mark\\.", g$childrenOrder)], \(m) {
    list(x = as.numeric(m$x), y = as.numeric(m$y), id = m$id, col = m$gp$col, fill = m$gp$fill)
  })
}

test_that("lines keep their marks when they are moved, joined, and picked out", {
  a <- ob_point(0, 0)
  b <- ob_point(1, 1)
  s <- ob_segment(a, b, mark = mark_ticks(2))
  expect_equal(types(s), "line2")
  expect_equal(types(rotate(s, degree(30))), "line2")
  both <- bind(s, ob_segment(b, a), ob_segment(a, b, mark = "dot"))
  expect_equal(types(both), c("line2", NA, "dot1"))
  expect_equal(types(both[3]), "dot1")
  # set later
  s@mark <- mark_cross()
  expect_equal(types(s), "cross1")
  expect_equal(types(S7::set_props(s, mark = "slash")), "line1")
  expect_equal(types(ob_segment(a, b, style = ob_style(mark = "chevron"))), "chevron1")
})

test_that("every kind of line takes marks", {
  skip_on_cran()
  p <- ob_point(0:2, c(0, 1, 0))
  k <- list(
    ob_arc(radius = 1, start = degree(0), end = degree(90), mark = "ticks"),
    ob_path(p, mark = "ticks"),
    ob_bezier(p, mark = "ticks"),
    ob_function(sin, xlim = c(0, 3), mark = "ticks"),
    connect(ob_circle(), ob_circle(ob_point(5, 0)), mark = "ticks")
  )
  for (o in k) {
    expect_equal(types(o), "line1")
    expect_length(drawn_marks(ggdiagram() + o), 1)
  }
})

test_that("marks are at right angles to the line drawn, whatever the scales", {
  s <- ob_segment(ob_point(0, 0), ob_point(10, 1), mark = mark_ticks(height = 4))
  flat <- ggplot2::ggplot() + s +
    ggplot2::coord_cartesian(xlim = c(0, 10), ylim = c(0, 1), expand = FALSE)
  m <- drawn_marks(flat, 80, 60)[[1]]
  tick <- c(diff(m$x), diff(m$y))
  expect_equal(sqrt(sum(tick^2)), 4, tolerance = 1e-3)
  expect_equal(sum(tick * c(80, 60)), 0, tolerance = 1e-3)
  expect_equal(c(mean(m$x), mean(m$y)), c(40, 30), tolerance = 1e-3)
})

test_that("marks are spread along the line, and stay on it", {
  at <- \(k, position, end = 0) {
    mark_places(c(0, 100), c(0, 0), mark_ticks(k, sep = 2, position = position), end = end)$x
  }
  expect_equal(at(3, 0.5), c(48, 50, 52))
  expect_equal(at(1, c(0.25, 0.75)), c(25, 75))
  expect_equal(at(2, 1), c(98, 100))
  # the middle of what is drawn, where the end is cut back
  expect_equal(at(1, 0.5, end = 20), 40)
  expect_null(at(1, 0.5, end = 200))
  # halfway between the lines that meet at a corner
  corner <- mark_places(c(0, 1, 1), c(0, 0, 1), mark_ticks())
  expect_equal(corner$theta, pi / 4)
})

test_that("marks take the color of their line, unless they have one", {
  p <- ob_point(c(0, 4), 0)
  col <- \(...) drawn_marks(ggdiagram() + ob_segment(p, ...))[[1]]$col
  expect_equal(col(color = "#FF0000", mark = mark_ticks()), "#FF0000")
  expect_equal(col(color = "#FF0000", mark = mark_ticks(color = "#0000FF")), "#0000FFFF")
  # the gradient's color where each mark is
  g <- col(gradient = c("#FFFFFF", "#000000"), mark = mark_ticks(position = c(0, 1)))
  expect_equal(substr(g, 1, 7), c("#FFFFFF", "#000000"))
})

test_that("slashes are mirrored with their lines", {
  skip_on_cran()
  s <- ob_segment(ob_point(0, 0), ob_point(4, 0), mark = mark_slash(angle = 60))
  slope <- \(o) {
    m <- drawn_marks(ggdiagram() + o)[[1]]
    unname(diff(m$y) / diff(m$x))
  }
  expect_equal(slope(s), sqrt(3), tolerance = 1e-6)
  # across a vertical line, and across a horizontal one
  expect_equal(slope(reflect(s)), -sqrt(3), tolerance = 1e-6)
  expect_equal(slope(reflect(s, ob_line(slope = 0, intercept = 1))), -sqrt(3), tolerance = 1e-6)
  # half a turn leaves it as it was
  expect_equal(slope(reflect(s, ob_point(0, 0))), sqrt(3), tolerance = 1e-6)
  a <- ob_arc(radius = 1, start = degree(0), end = degree(90), mark = mark_slash())
  expect_equal(reflect(a)@mark[[1]]@angle, 120)
  p <- ob_path(ob_point(0:2, c(0, 1, 0)), mark = mark_slash())
  expect_equal(reflect(p)@mark[[1]]@angle, 120)
})

test_that("marks that cannot be drawn are refused", {
  expect_error(mark_ticks(1.5), "whole number")
  expect_error(mark_ticks(height = "a"), "height")
  expect_error(mark_dot(position = 2), "from 0 to 1")
  expect_error(mark_dot(color = "blurple"), "one color")
  expect_error(ob_style(mark = "tick"), "ticks")
  expect_error(ob_style(mark = 3), "mark_ticks")
})
