# Drawn fills of shaded grobs, one list element per shaded layer
forced_fill <- function(x) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(ggdiagram() + x)
  grid::grid.force()
  g <- grid::grid.get(grid::gPath("ggdiagram_fill"), grep = TRUE, global = TRUE)
  if (inherits(g, "gTree")) g <- list(g)
  lapply(g, \(gg) gg$children[[1]]$gp$fill)
}

# Making shades ----

test_that("shade_linear() and shade_radial() make shades", {
  s <- shade_linear(c("white", "red", "black"))
  expect_true(S7::S7_inherits(s, class_shade))
  expect_equal(s@type, "linear")
  expect_equal(s@colors, c("white", "red", "black"))
  expect_equal(s@stops, c(0, 0.5, 1))
  expect_equal(s@angle, 0)

  expect_equal(shade_linear(c("white", "red"), angle = degree(-90))@angle, 270)
  expect_equal(shade_linear(c("white", "red"), angle = 450)@angle, 90)
  expect_equal(
    shade_linear(c("white", "red"), stops = c(0.2, 0.7))@stops,
    c(0.2, 0.7)
  )

  r <- shade_radial(c("white", "blue"), center = c(0.3, 0.7), radius = 0.5)
  expect_equal(r@type, "radial")
  expect_equal(r@center, c(0.3, 0.7))
  expect_equal(r@radius, 0.5)
})

test_that("shades check their arguments", {
  expect_error(shade_linear("red"), "2 or more colors")
  expect_error(shade_linear(c("red", "notacolor")), "notacolor")
  expect_error(shade_linear(c("red", "blue"), stops = c(0.5, 0.2)), "increasing")
  expect_error(shade_linear(c("red", "blue"), stops = 0.5), "one per color")
  expect_error(shade_linear(c("red", "blue"), angle = c(1, 2)), "angle")
  expect_error(shade_radial(c("red", "blue"), center = 0.5), "center")
  expect_error(shade_radial(c("red", "blue"), radius = 0), "radius")
})

# Shades in styles ----

test_that("ob_style() takes shades, colors, and lists of them", {
  s <- shade_radial(c("white", "blue"))
  expect_equal(ob_style(shade = s)@shade, list(s))
  expect_equal(
    ob_style(shade = c("white", "blue"))@shade,
    list(shade_linear(c("white", "blue")))
  )
  expect_equal(
    ob_style(shade = list(s, c("red", "gold"), NULL))@shade,
    list(s, shade_linear(c("red", "gold")), NULL)
  )
  expect_error(ob_style(shade = 3), "shade_linear")
  expect_error(ob_style(shade = list(3)), "shade_linear")
  expect_equal(length(ob_style()@shade), 0)
})

test_that("filled shapes take a shade", {
  s <- shade_linear(c("white", "steelblue"))
  p3 <- ob_point(c(0, 2, 1), c(0, 0, 2))
  shapes <- list(
    ob_circle(shade = s),
    ob_ellipse(shade = s),
    ob_rectangle(shade = s),
    ob_polygon(p3, shade = s),
    ob_ngon(shade = s),
    ob_star(shade = s),
    ob_reuleaux(shade = s),
    ob_intercept(shade = s)
  )
  for (x in shapes) {
    expect_equal(x@shade, list(s))
    expect_equal(x@style@shade, list(s))
    expect_equal(x@tibble$shade[[1]], s)
  }
  # set with a style
  expect_equal(ob_circle(style = ob_style(shade = s))@shade, list(s))
  # one shade per shape
  cc <- ob_circle(
    ob_point(c(0, 3), 0),
    shade = list(s, shade_radial(c("white", "red")))
  )
  expect_equal(cc@shade[[2]]@type, "radial")
})

test_that("bind() and [ keep shades", {
  s <- shade_linear(c("white", "steelblue"))
  b <- bind(c(ob_rectangle(shade = s), ob_rectangle(ob_point(3, 0))))
  expect_equal(b@length, 2)
  expect_equal(b@shade[[1]], s)
  expect_null(b@shade[[2]])
  expect_equal(b[1]@shade[[1]], s)
  cc <- ob_circle(ob_point(c(0, 3), 0), shade = s)
  expect_equal(cc[2]@shade, list(s))
})

# Turning and mirroring shades ----

test_that("rotate() turns shades with their shapes", {
  s <- shade_linear(c("white", "steelblue"), angle = 10)
  r <- rotate(ob_rectangle(shade = s), 30)
  expect_equal(r@shade[[1]]@angle, 40)

  sr <- shade_radial(c("white", "red"), center = c(1, 0.5))
  cc <- rotate(ob_circle(shade = sr), 90)
  expect_equal(cc@shade[[1]]@center, c(0.5, 1))

  p <- rotate(ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), shade = s), -20)
  expect_equal(p@shade[[1]]@angle, 350)

  # one angle per shape
  r2 <- rotate(ob_rectangle(ob_point(c(0, 3), 0), shade = s), c(10, 20))
  expect_equal(
    vapply(r2@shade, \(x) x@angle, numeric(1)),
    c(20, 30)
  )
})

test_that("reflect() mirrors shades with their shapes", {
  s <- shade_linear(c("white", "steelblue"), angle = 10)
  sr <- shade_radial(c("white", "red"), center = c(0.2, 0.7))

  # across the y-axis
  r <- reflect(ob_rectangle(shade = s))
  expect_equal(r@shade[[1]]@angle, 170)
  cc <- reflect(ob_circle(shade = sr))
  expect_equal(cc@shade[[1]]@center, c(0.8, 0.7))

  # across y = x
  cc <- reflect(ob_circle(shade = sr), ob_line(slope = 1, intercept = 0))
  expect_equal(cc@shade[[1]]@center, c(0.7, 0.2))
  r <- reflect(ob_rectangle(shade = s), ob_line(slope = 1, intercept = 0))
  expect_equal(r@shade[[1]]@angle, 80)

  # through a point
  r <- reflect(ob_rectangle(shade = s), ob_point(1, 1))
  expect_equal(r@shade[[1]]@angle, 190)
  cc <- reflect(ob_circle(shade = sr), ob_point(1, 1))
  expect_equal(cc@shade[[1]]@center, c(0.8, 0.3))

  # polygons
  p <- reflect(ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), shade = s))
  expect_equal(p@shade[[1]]@angle, 170)
})

# Drawing shades ----

test_that("shades run across each shape", {
  # a 40 x 20 mm box
  x <- c(0, 40, 40, 0)
  y <- c(0, 0, 20, 20)
  pos <- shade_positions(shade_linear(c("white", "red")), x, y)
  expect_equal(unlist(pos), c(x1 = 0, y1 = 10, x2 = 40, y2 = 10))
  pos <- shade_positions(shade_linear(c("white", "red"), angle = 90), x, y)
  expect_equal(unlist(pos), c(x1 = 20, y1 = 0, x2 = 20, y2 = 20))
  pos <- shade_positions(shade_linear(c("white", "red"), angle = 180), x, y)
  expect_equal(unlist(pos), c(x1 = 40, y1 = 10, x2 = 0, y2 = 10))
  # the gradient line ends where the corners project onto it
  sq <- shade_positions(
    shade_linear(c("white", "red"), angle = 45),
    c(10, 30, 30, 10),
    c(10, 10, 30, 30)
  )
  expect_equal(unlist(sq), c(x1 = 0, y1 = 0, x2 = 20, y2 = 20))

  pos <- shade_positions(shade_radial(c("white", "red")), x, y)
  expect_equal(unlist(pos), c(cx = 20, cy = 10, r = sqrt(20^2 + 10^2)))
  pos <- shade_positions(
    shade_radial(c("white", "red"), center = c(0, 1), radius = 0.5),
    x,
    y
  )
  expect_equal(unlist(pos), c(cx = 0, cy = 20, r = sqrt(40^2 + 20^2) / 2))
})

test_that("each shaded shape is filled with its own gradient", {
  skip_on_cran()
  s <- shade_linear(c("white", "steelblue"))

  f <- forced_fill(ob_rectangle(ob_point(c(0, 3), 0), shade = s))
  expect_length(f, 1)
  expect_length(f[[1]], 2)
  expect_true(all(vapply(f[[1]], inherits, logical(1), "GridLinearGradient")))
  expect_equal(f[[1]][[1]]$colours[1], "#FFFFFF")
  expect_equal(f[[1]][[1]]$colours[length(f[[1]][[1]]$colours)], "#4682B4")
  expect_false(f[[1]][[1]]$group)

  f <- forced_fill(ob_circle(shade = shade_radial(c("white", "red")), alpha = 0.5))
  expect_true(inherits(f[[1]], "GridRadialGradient"))
  expect_equal(f[[1]]$colours[1], "#FFFFFF80")

  # rounded corners
  f <- forced_fill(ob_rectangle(vertex_radius = 0.2, shade = s))
  expect_true(inherits(f[[1]], "GridLinearGradient"))

  # an ellipse, a star, and a regular polygon
  for (x in list(ob_ellipse(shade = s), ob_star(shade = s), ob_ngon(shade = s))) {
    f <- forced_fill(x)
    expect_true(inherits(f[[1]], "GridLinearGradient"))
  }
})

test_that("shapes without a shade are drawn as before", {
  l <- as.geom(ob_rectangle(fill = "red"))
  if (!inherits(l, "LayerInstance")) l <- l[[1]]
  expect_false("draw_layer" %in% ls(l$geom))
  g <- ggplot2::ggplotGrob(ggdiagram() + ob_circle(fill = "red"))
  panel <- g$grobs[[which(g$layout$name == "panel")]]
  has_shade <- function(x) {
    inherits(x, "ggdiagram_fill") ||
      (inherits(x, "gTree") && any(vapply(x$children, has_shade, logical(1))))
  }
  expect_false(has_shade(panel))
  # a shade and no shade in one object
  b <- bind(c(
    ob_rectangle(shade = c("white", "red")),
    ob_rectangle(ob_point(3, 0), fill = "red")
  ))
  expect_length(as.geom(b), 2)
})

# Ball shades ----

test_that("shade_ball() makes a highlighted radial shade", {
  b <- shade_ball("red")
  expect_equal(b@type, "radial")
  expect_equal(b@center, c(0.35, 0.65))
  expect_equal(b@stops, c(0, 0.5, 1))
  expect_equal(b@colors[1:2], c("white", "red"))
  # the edge is darker than the color
  lum <- \(x) farver::decode_colour(x, to = "lab")[, "l"]
  expect_lt(lum(b@colors[3]), lum("red"))
  expect_equal(shade_ball("red", darken = 0)@colors[3], "#FF0000FF")
  expect_equal(shade_ball(class_color("blue"))@colors[2], "#0000FFFF")
  expect_equal(shade_ball("red", highlight = "gold")@colors[1], "gold")
  expect_error(shade_ball(c("red", "blue")), "one color")
  expect_error(shade_ball("red", darken = 2), "darken")
})

# Defaults ----

test_that("a shade set with redefault() yields to a style", {
  ball_circle <- redefault(ob_circle, shade = shade_ball("red"))
  expect_equal(ball_circle()@shade, list(shade_ball("red")))
  expect_equal(
    ball_circle(style = ob_style(shade = c("white", "blue")))@shade,
    list(shade_linear(c("white", "blue")))
  )
  expect_equal(
    ball_circle(shade = c("white", "gold"))@shade,
    list(shade_linear(c("white", "gold")))
  )
})

# Devices without gradients ----

test_that("devices without gradients draw shades as solid fills", {
  local_mocked_bindings(shade_device_ok = function(type) FALSE)
  withr::local_options(rlib_warning_verbosity = "verbose")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_warning(
    print(ggdiagram() + ob_rectangle(
      ob_point(c(0, 3), 0),
      shade = c("white", "black"),
      alpha = 0.5
    )),
    class = "ggdiagram_shade_device"
  )
  suppressWarnings(grid::grid.force())
  g <- grid::grid.get(grid::gPath("ggdiagram_fill"), grep = TRUE)
  fill <- g$children[[1]]$gp$fill
  expect_type(fill, "character")
  expect_length(fill, 2)
  # the middle of white and black, half transparent
  m <- farver::decode_colour(fill[1], alpha = TRUE)
  expect_equal(unname(m[1, "alpha"]), 0.5, tolerance = 0.01)
  expect_equal(unname(m[1, "r"]), unname(m[1, "b"]))
})

test_that("shade_device_ok() reads the device's capabilities", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_true(shade_device_ok("linear"))
  expect_true(shade_device_ok("radial"))
})

# Wedges and circular segments ----

test_that("wedges and circular segments take shades", {
  skip_on_cran()
  s <- shade_linear(c("white", "steelblue"))
  w <- ob_wedge(
    ob_point(c(0, 3), 0),
    start = 20,
    end = 160,
    shade = list(s, shade_radial(c("white", "red")))
  )
  expect_equal(w@shade[[1]], s)
  expect_equal(w@tibble$shade[[2]]@type, "radial")
  expect_equal(w[2]@shade[[1]]@type, "radial")
  # different shades are drawn in separate layers
  f <- forced_fill(w)
  expect_length(f, 2)
  expect_true(inherits(f[[1]], "GridLinearGradient"))
  expect_true(inherits(f[[2]], "GridRadialGradient"))
  # one shade for both wedges: one layer, a gradient for each
  f <- forced_fill(ob_wedge(ob_point(c(0, 3), 0), start = 20, end = 160, shade = s))
  expect_length(f[[1]], 2)
  expect_true(inherits(f[[1]][[2]], "GridLinearGradient"))

  cs <- ob_circular_segment(start = 30, end = 210, shade = shade_ball("gold"))
  expect_equal(cs@shade, list(shade_ball("gold")))
  expect_true(inherits(forced_fill(cs)[[1]], "GridRadialGradient"))
  # turned with the shape
  expect_equal(
    rotate(cs, 180)@shade[[1]]@center,
    c(0.65, 0.35)
  )
})

test_that("arcs drawn as lines keep a shade but do not draw it", {
  a <- ob_arc(start = 0, end = 270, shade = c("red", "blue"))
  expect_equal(a@shade, list(shade_linear(c("red", "blue"))))
  g <- ggplot2::ggplotGrob(ggdiagram() + a)
  panel <- g$grobs[[which(g$layout$name == "panel")]]
  has_shade <- function(x) {
    inherits(x, "ggdiagram_fill") ||
      (inherits(x, "gTree") && any(vapply(x$children, has_shade, logical(1))))
  }
  expect_false(has_shade(panel))
})

test_that("shade_ball() checks its own arguments, so errors name it", {
  errors <- list(
    radius = tryCatch(shade_ball("red", radius = -1), error = function(e) e),
    highlight = tryCatch(shade_ball("red", highlight = "notacolor"), error = function(e) e),
    center = tryCatch(shade_ball("red", center = 1), error = function(e) e)
  )
  for (arg in names(errors)) {
    expect_identical(as.character(conditionCall(errors[[arg]])[[1]]), "shade_ball")
    expect_match(conditionMessage(errors[[arg]]), arg)
  }
})
