flat <- function(length = 60, ...) {
  wave_path(c(0, length), c(0, 0), c(1, 1), read_wave(...))
}

test_that("waves have a straight part at each end, and a whole number of waves", {
  for (w in c(wave_snake(5, 4, lead = 5), wave_zigzag(5, 4, lead = 5), wave_coil(5, 4, lead = 5))) {
    p <- flat(60, w)
    # on the line to the start of the waves, and from their end
    expect_equal(c(p$x[1], p$y[1]), c(0, 0))
    expect_equal(c(p$x[length(p$x)], p$y[length(p$y)]), c(60, 0))
    waves <- abs(p$y) > 1e-9
    expect_gte(min(p$x[waves]), 5)
    expect_lte(max(p$x[waves]), 55)
    expect_equal(range(p$y), c(-2, 2), tolerance = 1e-6)
  }
  # 10 waves of 5 mm fit in 50 mm: 20 peaks
  expect_length(flat(60, wave_zigzag(5, 4, lead = 5))$x, 24)
  # more is left straight at an arrowhead
  p <- wave_path(c(0, 60), c(0, 0), c(1, 1), read_wave(wave_snake(lead = 2)), end = 10)
  expect_lte(max(p$x[abs(p$y) > 1e-9]), 48)
})

test_that("a coil has loops, and looks the same from both ends", {
  p <- flat(60, wave_coil(3, 4))
  expect_true(any(diff(p$x) < 0))
  expect_equal(rev(60 - p$x), p$x, tolerance = 1e-6)
  expect_equal(rev(p$y), p$y, tolerance = 1e-6)
})

test_that("waves follow their line, and lines too short for one are straight", {
  # up a vertical line, the waves go to the sides
  p <- wave_path(c(0, 0), c(0, 60), c(1, 1), read_wave("snake"))
  expect_equal(range(p$x), c(-0.75, 0.75), tolerance = 1e-6)
  expect_equal(range(p$y), c(0, 60))
  expect_equal(flat(3, "snake"), list(x = c(0, 3), y = c(0, 0), width = c(1, 1)))
})

test_that("waves are named or made, kept, and bound", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(4, 0)
  expect_equal(read_wave("coil"), read_wave(wave_coil()))
  expect_null(read_wave("sinewave"))
  expect_equal(read_wave(wave_coil(2.5, 4, 0))$length, 2.5)
  s <- bind(
    ob_segment(p1, p2, distort = "coil"),
    ob_segment(p1, p2),
    ob_segment(p1, p2, distort = wave_snake(5))
  )
  expect_equal(s@distort, c("coil", NA, wave_snake(5)))
  expect_error(wave_snake(0), "length")
  expect_error(wave_coil(width = "a"), "width")
  expect_error(wave_coil(lead = -1), "lead")
})

test_that("waves are drawn, with arrowheads and marks", {
  p1 <- ob_point(0, 0)
  p2 <- ob_point(4, 0)
  drawn <- function(...) {
    f <- withr::local_tempfile(fileext = ".pdf")
    grDevices::pdf(f, width = 4, height = 4)
    on.exit(grDevices::dev.off())
    b <- ggplot2::ggplot_build(ggdiagram() + ob_segment(p1, p2, ...))
    g <- ggplot2::layer_grob(b, 1)[[1]]
    grid::pushViewport(grid::viewport())
    grid::makeContent(g)
  }
  n <- \(g) length(g$children[[1]]$x)
  straight <- n(drawn(arrow_head = arrowhead()))
  for (w in wave_types) {
    expect_gt(n(drawn(arrow_head = arrowhead(), distort = w)), straight + 20)
  }
  g <- drawn(distort = "coil", mark = "ticks")
  expect_true(any(grepl("^mark", g$childrenOrder)))
  # ggarrow's own still work
  expect_gt(n(drawn(distort = "sinewave")), 20)
})
