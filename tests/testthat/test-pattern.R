# Making patterns ----

test_that("pattern_lines(), pattern_crosshatch(), and pattern_dots() make patterns", {
  p <- pattern_lines()
  expect_true(S7::S7_inherits(p, class_pattern))
  expect_equal(p@type, "lines")
  expect_equal(p@angle, 45)
  expect_equal(p@spacing, 2)
  expect_equal(p@color, "black")
  expect_equal(p@linewidth, 0.25)

  p <- pattern_crosshatch(angle = degree(-30), spacing = 3, color = "red")
  expect_equal(p@type, "crosshatch")
  expect_equal(p@angle, 330)
  expect_equal(p@spacing, 3)
  expect_equal(p@color, "red")

  p <- pattern_dots(spacing = 1.5, size = 0.4, color = class_color("blue"))
  expect_equal(p@type, "dots")
  expect_equal(p@size, 0.4)
  expect_equal(p@color, "#0000FFFF")
})

test_that("patterns check their arguments", {
  expect_error(pattern_lines(angle = "up"), "angle")
  expect_error(pattern_lines(spacing = 0), "spacing")
  expect_error(pattern_lines(color = "notacolor"), "color")
  expect_error(pattern_lines(linewidth = -1), "linewidth")
  expect_error(pattern_dots(size = c(1, 2)), "size")
})

# Patterns in styles ----

test_that("ob_style() takes patterns, their names, and lists of them", {
  p <- pattern_dots()
  expect_equal(ob_style(pattern = p)@pattern, list(p))
  expect_equal(ob_style(pattern = "crosshatch")@pattern, list(pattern_crosshatch()))
  expect_equal(
    ob_style(pattern = list(p, "lines", NULL))@pattern,
    list(p, pattern_lines(), NULL)
  )
  expect_equal(
    ob_style(pattern = c("lines", "dots"))@pattern,
    list(pattern_lines(), pattern_dots())
  )
  expect_error(ob_style(pattern = "stripes"), "pattern")
  expect_error(ob_style(pattern = 3), "pattern_lines")
  expect_equal(length(ob_style()@pattern), 0)
})

test_that("filled shapes take a pattern", {
  p <- pattern_lines()
  p3 <- ob_point(c(0, 2, 1), c(0, 0, 2))
  shapes <- list(
    ob_circle(pattern = p),
    ob_ellipse(pattern = p),
    ob_rectangle(pattern = p),
    ob_polygon(p3, pattern = p),
    ob_ngon(pattern = p),
    ob_star(pattern = p),
    ob_reuleaux(pattern = p),
    ob_intercept(pattern = p),
    ob_wedge(pattern = p),
    ob_circular_segment(pattern = p)
  )
  for (x in shapes) {
    expect_equal(x@pattern, list(p))
    expect_equal(x@style@pattern, list(p))
    expect_equal(x@tibble$pattern[[1]], p)
  }
  expect_equal(ob_circle(style = ob_style(pattern = "dots"))@pattern, list(pattern_dots()))
})

test_that("bind() and [ keep patterns", {
  p <- pattern_crosshatch()
  b <- bind(c(ob_rectangle(pattern = p), ob_rectangle(ob_point(3, 0))))
  expect_equal(b@pattern[[1]], p)
  expect_null(b@pattern[[2]])
  expect_equal(b[1]@pattern[[1]], p)
  cc <- ob_circle(ob_point(c(0, 3), 0), pattern = p)
  expect_equal(cc[2]@pattern, list(p))
})

test_that("a pattern set with redefault() yields to a style", {
  dotted <- redefault(ob_circle, pattern = pattern_dots())
  expect_equal(dotted()@pattern, list(pattern_dots()))
  expect_equal(
    dotted(style = ob_style(pattern = "lines"))@pattern,
    list(pattern_lines())
  )
})

# Turning and mirroring patterns ----

test_that("rotate() and reflect() turn patterns with their shapes", {
  p <- pattern_lines(angle = 10)
  expect_equal(rotate(ob_rectangle(pattern = p), 30)@pattern[[1]]@angle, 40)
  expect_equal(
    rotate(ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), pattern = p), 30)@pattern[[1]]@angle,
    40
  )
  expect_equal(reflect(ob_rectangle(pattern = p))@pattern[[1]]@angle, 170)
  expect_equal(
    reflect(ob_rectangle(pattern = p), ob_line(slope = 1, intercept = 0))@pattern[[1]]@angle,
    80
  )
  expect_equal(reflect(ob_circle(pattern = p), ob_point(1, 1))@pattern[[1]]@angle, 190)
  # shades and patterns turn together
  r <- rotate(ob_rectangle(pattern = p, shade = shade_linear(c("white", "red"))), 90)
  expect_equal(r@pattern[[1]]@angle, 100)
  expect_equal(r@shade[[1]]@angle, 90)
})

# Drawing patterns ----

test_that("lines and dots cover each shape, spacing apart", {
  x <- c(0, 40, 40, 0)
  y <- c(0, 0, 20, 20)
  s <- pattern_line_ends(0, 2, x, y)
  # horizontal lines, one through the middle, 2 mm apart
  expect_equal(s$y0, s$y1)
  expect_true(10 %in% s$y0)
  expect_equal(unique(diff(sort(s$y0))), 2)
  expect_true(min(s$y0) < 0 && max(s$y0) > 20)
  expect_true(all(s$x0 < 0 & s$x1 > 40))

  s <- pattern_line_ends(90, 5, x, y)
  expect_equal(s$x0, s$x1, tolerance = 1e-12)
  expect_true(min(s$x0) < 0 && max(s$x0) > 40)

  d <- pattern_dot_centers(pattern_dots(angle = 0, spacing = 4), x, y)
  expect_true(any(abs(d$x - 20) < 1e-9 & abs(d$y - 10) < 1e-9))
  expect_equal(sort(unique(round(d$x, 9))), seq(0, 40, by = 4))
  # rows centered on the middle of the box
  expect_equal(sort(unique(round(d$y, 9))), c(2, 6, 10, 14, 18))
})

test_that("a patterned shape is drawn as its fill, its pattern, and its border", {
  skip_on_cran()
  ch <- forced_children(
    ob_rectangle(ob_point(c(0, 3), 0), fill = "gold", pattern = pattern_lines())
  )[[1]]
  # fill, one set of lines per shape, border
  expect_length(ch, 4)
  expect_true(all(is.na(ch[[1]]$gp$col)))
  expect_equal(ch[[1]]$gp$fill[1], "#FFD700")
  expect_true(inherits(ch[[2]], "segments"))
  expect_true(inherits(ch[[2]]$vp$clip, "GridClipPath"))
  expect_equal(ch[[2]]$gp$col, "black")
  expect_true(all(is.na(ch[[4]]$gp$fill)))
  expect_equal(unclass(ch[[4]]$gp$col)[1], "black")

  # dots, with alpha
  ch <- forced_children(ob_circle(pattern = pattern_dots(color = "red"), alpha = 0.5))[[1]]
  expect_true(inherits(ch[[2]], "circle"))
  expect_equal(ch[[2]]$gp$fill, "#FF000080")

  # a pattern over a shade
  ch <- forced_children(
    ob_circle(pattern = "crosshatch", shade = shade_ball("skyblue"))
  )[[1]]
  expect_true(inherits(ch[[1]]$gp$fill, "GridRadialGradient"))
  expect_true(inherits(ch[[2]], "segments"))
})

test_that("devices without clipping paths draw shapes without their patterns", {
  local_mocked_bindings(pattern_device_ok = function() FALSE)
  withr::local_options(rlib_warning_verbosity = "verbose")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_warning(
    print(ggdiagram() + ob_rectangle(fill = "gold", pattern = "lines")),
    class = "ggdiagram_pattern_device"
  )
  suppressWarnings(grid::grid.force())
  g <- grid::grid.get(grid::gPath("ggdiagram_fill"), grep = TRUE)
  expect_length(g$children, 1)
  expect_equal(g$children[[1]]$gp$fill, "#FFD700FF")
})

test_that("pattern_device_ok() reads the device's capabilities", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_true(pattern_device_ok())
})

test_that("pattern_crosshatch() is pattern_lines() crossed, and its errors name it", {
  p <- pattern_lines(30, 3, "red", 0.5)
  p@type <- "crosshatch"
  expect_identical(pattern_crosshatch(30, 3, "red", 0.5), p)
  e <- tryCatch(pattern_crosshatch(spacing = -1), error = function(e) e)
  expect_identical(as.character(conditionCall(e)[[1]]), "pattern_crosshatch")
})
