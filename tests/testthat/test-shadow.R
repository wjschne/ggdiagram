# Making shadows ----

test_that("shadow_drop() makes shadows", {
  s <- shadow_drop()
  expect_true(S7::S7_inherits(s, class_shadow))
  expect_equal(s@x_offset, 1)
  expect_equal(s@y_offset, -1)
  expect_equal(s@color, "black")
  expect_equal(s@alpha, 0.3)
  expect_equal(s@blur, 0)

  s <- shadow_drop(-2, 0.5, color = class_color("red"), alpha = 1, blur = 2)
  expect_equal(s@x_offset, -2)
  expect_equal(s@y_offset, 0.5)
  expect_equal(s@color, "#FF0000FF")
  expect_equal(s@alpha, 1)
  expect_equal(s@blur, 2)
})

test_that("shadow_drop() checks its arguments", {
  expect_error(shadow_drop(x_offset = "a"), "x_offset")
  expect_error(shadow_drop(y_offset = c(1, 2)), "y_offset")
  expect_error(shadow_drop(color = "notacolor"), "color")
  expect_error(shadow_drop(alpha = 1.5), "from 0 to 1")
  expect_error(shadow_drop(blur = -1), "at least 0")
})

# Shadows in styles ----

test_that("ob_style() takes shadows, TRUE and FALSE, and lists of them", {
  s <- shadow_drop(blur = 1)
  expect_equal(ob_style(shadow = s)@shadow, list(s))
  expect_equal(ob_style(shadow = TRUE)@shadow, list(shadow_drop()))
  expect_equal(ob_style(shadow = FALSE)@shadow, list(NULL))
  expect_equal(
    ob_style(shadow = list(s, TRUE, NULL))@shadow,
    list(s, shadow_drop(), NULL)
  )
  expect_equal(
    ob_style(shadow = c(TRUE, FALSE))@shadow,
    list(shadow_drop(), NULL)
  )
  expect_error(ob_style(shadow = "drop"), "shadow_drop")
  expect_error(ob_style(shadow = NA), "shadow_drop")
  expect_equal(length(ob_style()@shadow), 0)
})

test_that("filled shapes take a shadow", {
  s <- shadow_drop()
  p3 <- ob_point(c(0, 2, 1), c(0, 0, 2))
  shapes <- list(
    ob_circle(shadow = s),
    ob_ellipse(shadow = s),
    ob_rectangle(shadow = s),
    ob_polygon(p3, shadow = s),
    ob_ngon(shadow = s),
    ob_star(shadow = s),
    ob_reuleaux(shadow = s),
    ob_intercept(shadow = s),
    ob_wedge(shadow = s),
    ob_circular_segment(shadow = s)
  )
  for (x in shapes) {
    expect_equal(x@shadow, list(s))
    expect_equal(x@style@shadow, list(s))
    expect_equal(x@tibble$shadow[[1]], s)
  }
  expect_equal(ob_circle(style = ob_style(shadow = TRUE))@shadow, list(s))
})

test_that("bind() and [ keep shadows", {
  s <- shadow_drop()
  b <- bind(c(ob_rectangle(shadow = s), ob_rectangle(ob_point(3, 0))))
  expect_equal(b@shadow[[1]], s)
  expect_null(b@shadow[[2]])
  expect_equal(b[1]@shadow[[1]], s)
  cc <- ob_circle(ob_point(c(0, 3), 0), shadow = s)
  expect_equal(cc[2]@shadow, list(s))
})

test_that("a shadow set with redefault() yields to a style", {
  boxed <- redefault(ob_rectangle, shadow = shadow_drop())
  expect_equal(boxed()@shadow, list(shadow_drop()))
  expect_equal(
    boxed(style = ob_style(shadow = shadow_drop(blur = 1)))@shadow,
    list(shadow_drop(blur = 1))
  )
})

test_that("rotate() and reflect() leave shadows where the light casts them", {
  s <- shadow_drop(2, -1)
  expect_equal(rotate(ob_rectangle(shadow = s), 90)@shadow, list(s))
  expect_equal(reflect(ob_circle(shadow = s))@shadow, list(s))
  expect_equal(
    reflect(ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), shadow = s), ob_point(1, 1))@shadow,
    list(s)
  )
})

# Drawing shadows ----

test_that("the copies of a blurred shadow add up to its alpha", {
  for (alpha in c(0.05, 0.3, 0.5, 0.9)) {
    for (n in c(7, 19, 37)) {
      a <- shadow_copy_alpha(alpha, n)
      expect_length(a, n)
      expect_equal(round(a * 255), a * 255)
      expect_equal(1 - prod(1 - a), alpha, tolerance = 0.01)
    }
  }
  expect_equal(shadow_copy_alpha(0.3, 1), 0.3)
  expect_equal(shadow_copy_alpha(0, 5), rep(0, 5))
  expect_equal(shadow_copy_alpha(1, 5), rep(1, 5))
})

test_that("blurred shadows spread copies over a circle of radius blur", {
  o <- shadow_offsets(shadow_drop(2, -1))
  expect_equal(o, list(x = 2, y = -1))
  o <- shadow_offsets(shadow_drop(2, -1, blur = 1.5))
  expect_length(o$x, 1 + 6 + 12 + 18)
  expect_equal(o$x[1], 2)
  expect_equal(o$y[1], -1)
  expect_equal(max(sqrt((o$x - 2)^2 + (o$y + 1)^2)), 1.5)
})

test_that("a shadow is drawn under its shape, moved by its offsets", {
  ch <- forced_children(
    ob_rectangle(ob_point(c(0, 3), 0), fill = "gold", shadow = shadow_drop(2, -1))
  )[[1]]
  expect_length(ch, 2)
  shadow <- ch[[1]]
  shape <- ch[[2]]
  expect_true(all(is.na(shadow$gp$col)))
  expect_equal(shadow$gp$fill, rep(ggplot2::alpha("black", 0.3), 2))
  expect_equal(shape$gp$fill[1], "#FFD700")
  expect_equal(grid::unitType(shadow$x), rep("mm", 8))

  g <- grid::polygonGrob(
    c(0, 10, 10, 20, 30, 30),
    c(0, 0, 5, 0, 0, 5),
    id = rep(1:2, each = 3)
  )
  s <- shadow_grobs(
    shadow_drop(2, -1),
    g,
    c(0, 10, 10, 20, 30, 30),
    c(0, 0, 5, 0, 0, 5),
    c(NA, 0.5)
  )
  expect_length(s, 1)
  expect_equal(as.numeric(s[[1]]$x), c(2, 12, 12, 22, 32, 32))
  expect_equal(as.numeric(s[[1]]$y), c(-1, -1, 4, -1, -1, 4))
  expect_equal(s[[1]]$id, rep(1:2, each = 3))
  expect_equal(s[[1]]$gp$fill, ggplot2::alpha("black", c(0.3, 0.15)))
})

test_that("shadows take their shapes' alpha, and blurred ones add up to it", {
  ch <- forced_children(ob_circle(alpha = 0.5, shadow = shadow_drop(alpha = 0.4)))[[1]]
  expect_equal(ch[[1]]$gp$fill, ggplot2::alpha("black", 0.2))

  ch <- forced_children(ob_circle(shadow = shadow_drop(alpha = 0.4, blur = 1)))[[1]]
  # 37 copies and the circle
  expect_length(ch, 38)
  a <- vapply(
    ch[-38],
    \(g) grDevices::col2rgb(g$gp$fill, alpha = TRUE)["alpha", 1] / 255,
    1
  )
  expect_equal(1 - prod(1 - a), 0.4, tolerance = 0.01)
  # the middle copies are the darker ones
  expect_gte(a[1], a[37])
  expect_equal(length(unique(vapply(ch, \(g) g$name, ""))), 38)
})

test_that("shadows go under shades and patterns", {
  ch <- forced_children(
    ob_circle(shade = shade_ball("skyblue"), pattern = "lines", shadow = TRUE)
  )[[1]]
  # shadow, fill, lines, border
  expect_length(ch, 4)
  expect_true(all(is.na(ch[[1]]$gp$col)))
  expect_true(inherits(ch[[2]]$gp$fill, "GridRadialGradient"))
  expect_true(inherits(ch[[3]], "segments"))
})

test_that("shades, shadows, and patterns can be set after a shape is made", {
  x <- ob_circle()
  x@shadow <- shadow_drop(blur = 1)
  expect_equal(x@shadow, list(shadow_drop(blur = 1)))
  x@shadow <- TRUE
  expect_equal(x@shadow, list(shadow_drop()))
  x@shadow <- list()
  expect_length(x@shadow, 0)
  x@shade <- shade_ball("red")
  expect_equal(x@shade, list(shade_ball("red")))
  r <- S7::set_props(ob_rectangle(), pattern = "dots")
  expect_equal(r@pattern, list(pattern_dots()))
  s <- ob_style()
  s@shade <- c("red", "blue")
  expect_equal(s@shade, list(shade_linear(c("red", "blue"))))
  expect_error(x@shadow <- 3, "shadow_drop")
})
