test_that("connect uses a gradient when colors differ", {
  skip_on_cran()
  c1 <- ob_circle(color = "blue", fill = "white")
  c2 <- ob_circle(center = ob_point(5, 0), color = NA, fill = "red3")
  c3 <- ob_circle(center = ob_point(0, -4))
  c4 <- ob_circle(center = ob_point(5, -4), color = "black")

  # color, else fill
  expect_equal(connect(c1, c2)@gradient, list(c("blue", "red3")))
  # color and fill both NA is black
  expect_equal(connect(c1, c3)@gradient, list(c("blue", "black")))
  # arcs get gradients too
  expect_equal(connect(c2, c4, arc_bend = 0.5)@gradient, list(c("red3", "black")))
  # identical colors: no gradient, one color
  s <- connect(c3, c4)
  expect_length(s@gradient, 0)
  expect_equal(s@color, "black")
  # explicit color or gradient is respected
  s <- connect(c1, c2, color = "green")
  expect_length(s@gradient, 0)
  expect_equal(s@color, "green")
  expect_equal(connect(c1, c2, gradient = c("pink", "gold"))@gradient, list(c("pink", "gold")))
})

test_that("connect gradients are per row", {
  c1 <- ob_circle(center = ob_point(c(0, 0), c(0, 3)), color = c("blue", "red"))
  c2 <- ob_circle(center = ob_point(c(5, 5), c(0, 3)), color = c("red", "red"))
  s <- connect(c1, c2)
  expect_equal(s@gradient, list(c("blue", "red"), character(0)))
  expect_equal(s@color, c("blue", "red"))
})

test_that("connectors match the outline as it is drawn", {
  skip_on_cran()
  ends <- function(shape, ...) {
    a <- shape(...)
    b <- place(shape(...), a, "right", 2)
    c(
      connect(a, b)@color,
      ob_covariance(a, b)@color,
      ob_variance(a)@color
    )
  }
  for (shape in list(ob_circle, ob_ellipse, ob_rectangle, ob_reuleaux, ob_cylinder)) {
    # not set: the outline is black
    expect_equal(ends(shape, fill = "white"), rep("black", 3))
    # none: the fill
    expect_equal(ends(shape, color = NA, fill = "blue"), rep("blue", 3))
  }
  # these have no outline when color is not set (ARG-2c)
  for (shape in list(ob_ngon, ob_star, ob_intercept)) {
    expect_equal(ends(shape, fill = "blue"), rep("blue", 3))
  }
  expect_equal(connect_end_color(ob_wedge(end = 90, fill = "blue"), 1), "blue")
  expect_equal(connect_end_color(ob_circular_segment(end = 90, fill = "blue"), 1), "blue")
  expect_equal(connect_end_color(ob_wedge(end = 90), 1), "black")
  expect_equal(connect_end_color(ob_arc(end = 90), 1), "black")
  # NA beside colors that are set is not set; none is "transparent" once bound
  some <- ob_circle(ob_point(c(0, 3), 0), color = c(NA, "red"), fill = "blue")
  expect_equal(connect_end_color(some, 2), c("black", "red"))
  none <- bind(c(ob_circle(color = NA, fill = "blue"), ob_circle(ob_point(3, 0), color = "red")))
  expect_equal(connect_end_color(none, 2), c("blue", "red"))
  # no connectors need no colors (e.g., a shape joined to itself)
  expect_equal(connect_end_color(none, 0), character(0))
  expect_equal(connect(ob_ngon(fill = "blue"), ob_ngon(fill = "blue"))@length, 0)
  # lines and points
  expect_equal(connect_end_color(ob_point(0, 0, fill = "white"), 1), "black")
})

test_that("a fill too pale for a line gives connectors a darker shade", {
  pale <- ob_rectangle(ob_point(0, 0), color = NA, fill = "#DEEFEC")
  dark <- ob_rectangle(ob_point(5, 0), color = NA, fill = "navy")
  shade <- connect_end_color(pale, 1)
  expect_equal(contrast_ratio(shade, "white"), 4.5, tolerance = 0.02)
  # the hue is about the same
  hue <- \(x) farver::decode_colour(x, to = "oklch")[, "h"]
  expect_lt(abs(hue(shade) - hue("#DEEFEC")), 10)
  s <- connect(pale, dark)
  expect_equal(unlist(s@gradient), c(shade, "navy"))
  expect_equal(connect(pale, nudge(pale, x = 5))@color, shade)
  expect_equal(ob_variance(pale)@color, shade)
  # an arrow and its label match
  l <- connect(pale, nudge(pale, x = 5), label = "a")
  expect_equal(readable_color(l@color, "white"), l@color)
  # in some rows only
  both <- ob_circle(ob_point(c(0, 3), 0), color = NA, fill = c("#DEEFEC", "navy"))
  expect_equal(connect_end_color(both, 2), c(shade, "navy"))
  # white is gray, and the color of an outline is kept
  white <- ob_circle(color = NA, fill = "white")
  expect_equal(contrast_ratio(connect_end_color(white, 1), "white"), 4.5, tolerance = 0.02)
  expect_equal(connect_end_color(ob_circle(color = "yellow", fill = "white"), 1), "yellow")
  # a color that is given wins
  expect_equal(connect(pale, dark, color = "yellow")@color, "yellow")
  # on dark paper, pale lines are easy to see and dark ones are not
  withr::with_options(list(ggdiagram.paper = "black", ggdiagram.ink = "white"), {
    expect_equal(connect_end_color(pale, 1), "#DEEFEC")
    expect_equal(contrast_ratio(connect_end_color(dark, 1), "black"), 4.5, tolerance = 0.02)
  })
})

test_that("a gradient given in a style is used", {
  skip_on_cran()
  a <- ob_circle(color = "red")
  b <- ob_circle(ob_point(5, 0), color = "blue")
  pink <- ob_style(gradient = c("pink", "gold"))
  given <- list(c("pink", "gold"))
  expect_equal(connect(a, b, style = pink)@gradient, given)
  expect_equal(connect(a, b, arc_bend = 0.3, style = pink)@gradient, given)
  expect_equal(connect(a, b, route = "hvh", style = pink)@gradient, given)
  expect_equal(ob_covariance(a, b, style = pink)@gradient, given)
  # an argument wins over the style
  expect_equal(connect(a, b, gradient = c("tan", "navy"), style = pink)@gradient, list(c("tan", "navy")))
  # a style without either leaves the default
  expect_equal(connect(a, b, style = ob_style(linewidth = 2))@gradient, list(c("red", "blue")))
})

test_that("connectors of groups run from the color of the frame", {
  skip_on_cran()
  a <- ob_circle(color = "red")
  b <- ob_circle(ob_point(5, 0), color = "blue")
  # two circles have no member that fills their box, so their frame is black
  pair <- ob_group(a, ob_circle(ob_point(0, 3), color = "red"))
  expect_equal(connect(pair, b)@gradient, list(c("black", "blue")))
  expect_equal(connect(b, pair)@gradient, list(c("blue", "black")))
  expect_equal(connect(pair, b, arc_bend = 0.3)@gradient, list(c("black", "blue")))
  s <- connect(pair, place(pair, pair, "right", 3))
  expect_length(s@gradient, 0)
  expect_equal(s@color, "black")
  # a color that is given wins
  s <- connect(pair, b, color = "green")
  expect_length(s@gradient, 0)
  expect_equal(s@color, "green")
})

test_that("regular polygons that meet at a vertex are connected once", {
  skip_on_cran()
  # by rounding, the line between the centers can cross both edges of a vertex
  shift <- -4.293695e-14
  a <- ob_ngon(ob_point(shift, 6.408077e-17))
  for (gap in 2 + c(-3.922462e-14, 0, 3.922462e-14)) {
    expect_equal(connect(a, place(ob_ngon(), a, "right", gap))@length, 1)
  }
  for (n in 3:8) {
    b <- ob_ngon(n = n, angle = 0)
    ends <- ob_point(5 * cos(2 * pi * seq_len(n) / n), 5 * sin(2 * pi * seq_len(n) / n))
    expect_equal(connect(b, ends)@length, n)
    expect_equal(connect(ends, b)@length, n)
  }
  # several polygons keep their order
  three <- ob_ngon(ob_point(c(0, 0, 0), c(0, 4, 8)), n = 4)
  s <- connect(three, ob_ngon(ob_point(5, c(0, 4, 8)), n = 4))
  expect_equal(s@p1@y, c(0, 4, 8))
  expect_equal(s@p2@y, c(0, 4, 8))
})
