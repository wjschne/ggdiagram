library(ggdiagram)
library(testthat)

# ── class_color ───────────────────────────────────────────────────────────────

# construction ----
test_that("class_color: construction from R color name", {
  cc <- class_color("red")
  expect_s3_class(cc, "ggdiagram::class_color")
  expect_identical(cc@color, "#FF0000FF")
})

test_that("class_color: construction from hex code", {
  cc <- class_color("#0000FF")
  expect_s3_class(cc, "ggdiagram::class_color")
  expect_identical(cc@color, "#0000FFFF")
})

test_that("class_color: default constructor produces red", {
  cc <- class_color()
  expect_identical(cc@color, "#FF0000FF")
})

test_that("class_color: vectorised construction", {
  cc <- class_color(c("red", "blue"))
  expect_length(cc, 2)
  expect_identical(cc@color, c("#FF0000", "#0000FF"))
})

test_that("class_color: hue override in constructor", {
  cc <- class_color("red", hue = 120)
  expect_equal(cc@hue, 120)
})

test_that("class_color: saturation override in constructor", {
  cc <- class_color("red", saturation = 0)
  expect_equal(cc@saturation, 0)
})

test_that("class_color: brightness override in constructor", {
  cc <- class_color("red", brightness = 0.5)
  expect_equal(cc@brightness, 0.5, tolerance = 0.01)
})

test_that("class_color: alpha override in constructor", {
  cc <- class_color("red", alpha = 0)
  expect_equal(cc@alpha, 0)
})

test_that("class_color: constructor errors on wrong-length HSV arguments", {
  expect_error(class_color(c("red", "blue"), hue        = c(0, 120, 240)), "`hue` must have length 1 or the same length as `color` \\(2\\), not 3\\.")
  expect_error(class_color(c("red", "blue"), saturation = c(0, 0.5, 1)),   "`saturation` must have length 1 or the same length as `color` \\(2\\), not 3\\.")
  expect_error(class_color(c("red", "blue"), brightness = c(0, 0.5, 1)),   "`brightness` must have length 1 or the same length as `color` \\(2\\), not 3\\.")
  expect_error(class_color(c("red", "blue"), alpha      = c(0, 0.5, 1)),   "`alpha` must have length 1 or the same length as `color` \\(2\\), not 3\\.")
})

# HSV properties ----
test_that("class_color: HSV getters for red", {
  cc <- class_color("red")
  expect_equal(cc@hue,        0)
  expect_equal(cc@saturation, 1)
  expect_equal(cc@brightness, 1)
  expect_equal(cc@alpha,      1)
})

test_that("class_color: hue setter", {
  cc <- class_color("red")
  cc@hue <- 240L
  expect_equal(cc@hue, 240)
})

test_that("class_color: saturation setter", {
  cc <- class_color("red")
  cc@saturation <- 0L
  expect_equal(cc@saturation, 0)
})

test_that("class_color: brightness setter", {
  cc <- class_color("red")
  cc@brightness <- 0L
  expect_equal(cc@brightness, 0)
})

test_that("class_color: alpha setter", {
  cc <- class_color("red")
  cc@alpha <- 0L
  expect_equal(cc@alpha, 0)
})

# RGB properties ----
test_that("class_color: RGB getters for red", {
  cc <- class_color("red")
  expect_equal(cc@red,   255)
  expect_equal(cc@green,   0)
  expect_equal(cc@blue,    0)
})

test_that("class_color: red setter", {
  cc <- class_color("black")
  cc@red <- 255L
  expect_equal(cc@red, 255)
})

test_that("class_color: green setter", {
  cc <- class_color("black")
  cc@green <- 255L
  expect_equal(cc@green, 255)
})

test_that("class_color: blue setter", {
  cc <- class_color("black")
  cc@blue <- 255L
  expect_equal(cc@blue, 255)
})

# tex property ----
test_that("class_color: tex property produces TeX color command", {
  cc <- class_color("red")
  expect_identical(cc@tex, "\\color[HTML]{FF0000}")
})

# transparentize ----
test_that("class_color: transparentize returns class_color with lower alpha", {
  cc <- class_color("blue")
  t  <- cc@transparentize(0.5)
  expect_s3_class(t, "ggdiagram::class_color")
  expect_lt(t@alpha, 1)
})

test_that("class_color: transparentize(1) preserves full opacity", {
  cc <- class_color("blue")
  t  <- cc@transparentize(1)
  expect_equal(t@alpha, 1)
})

# lighten / darken ----
test_that("class_color: lighten returns class_color", {
  cc <- class_color("blue")
  expect_s3_class(cc@lighten(0.2), "ggdiagram::class_color")
})

test_that("class_color: lighten's amount is the share of white", {
  cc <- class_color("blue")
  expect_identical(cc@lighten(0)@color, cc@color)
  expect_identical(cc@lighten(1)@color, "#FFFFFFFF")
  # a larger amount is lighter, as a larger amount in darken is darker
  s <- cc@lighten(c(0.2, 0.5, 0.8))@saturation
  expect_true(all(diff(s) < 0))
  expect_true(all(diff(cc@darken(c(0.2, 0.5, 0.8))@brightness) < 0))
  # on white, lighten(a) matches transparentize(1 - a)
  over_white <- 0.3 * grDevices::col2rgb("blue")[, 1] + 0.7 * 255
  expect_equal(
    unname(grDevices::col2rgb(cc@lighten(0.7)@color)[, 1]),
    unname(over_white),
    tolerance = 0.02
  )
})

test_that("class_color: darken returns class_color with lower brightness", {
  cc <- class_color("blue")
  d  <- cc@darken(0.2)
  expect_s3_class(d, "ggdiagram::class_color")
  expect_lt(d@brightness, cc@brightness)
})

test_that("class_color: darken(0) returns original color", {
  cc <- class_color("blue")
  expect_identical(cc@darken(0)@color, cc@color)
})

# mean property and mean() method ----
test_that("class_color: mean property returns class_color", {
  cc <- class_color(c("red", "blue"))
  expect_s3_class(cc@mean, "ggdiagram::class_color")
})

test_that("class_color: mean() method returns class_color", {
  cc <- class_color(c("red", "blue"))
  expect_s3_class(mean(cc), "ggdiagram::class_color")
})

test_that("class_color: mean of identical colors returns same color", {
  cc <- class_color(c("red", "red"))
  expect_equal(mean(cc)@hue,        cc@hue[1])
  expect_equal(mean(cc)@saturation, cc@saturation[1])
  expect_equal(mean(cc)@brightness, cc@brightness[1])
})

# [ subsetting ----
test_that("class_color: [ subsetting by position", {
  cc <- class_color(c("red", "blue"))
  expect_identical(cc[1]@color, "#FF0000")
  expect_identical(cc[2]@color, "#0000FF")
})

test_that("class_color: [ subsetting by id", {
  cc <- class_color(c("red", "blue"), id = c("a", "b"))
  expect_identical(cc["b"]@color, "#0000FF")
})

# str ----
test_that("class_color: str shows the color", {
  expect_output(str(class_color("red")), '@ color: chr "#FF0000FF"', fixed = TRUE)
})

# ── mean_color ────────────────────────────────────────────────────────────────
test_that("mean_color: returns a single color string", {
  result <- mean_color(c("red", "blue"))
  expect_type(result, "character")
  expect_length(result, 1)
})

test_that("mean_color: midpoint of identical colors is the same color", {
  result <- mean_color(c("red", "red"))
  # Both endpoints are red, so the middle is also red
  cc_mid    <- class_color(result)
  cc_target <- class_color("red")
  expect_equal(cc_mid@hue, cc_target@hue, tolerance = 1)
})

test_that("mean(), @mean, and mean_color() give the same average, in OKLab", {
  cc <- class_color(c("red", "blue"))
  expect_identical(c(mean(cc)), c(cc@mean))
  expect_identical(c(mean(cc)), mean_color(c("red", "blue")))
  expect_identical(mean_color(cc), mean_color(c("red", "blue")))
  # red and blue average to a purple (before, mean() gave red)
  expect_identical(substr(mean_color(cc), 1, 7), "#8C53A2")
  # the mean of two colors is the middle of a gradient between them
  expect_identical(
    substr(mean_color(c("red", "blue")), 1, 7),
    substr(gradient_colours_at(c("red", "blue"), c(0, 1), 0.5), 1, 7)
  )
  # every color counts (before, 3 colors gave the middle one)
  expect_false(substr(mean_color(c("red", "green", "blue")), 1, 7) == "#00FF00")
  # the order does not matter, and opacity is averaged
  expect_identical(mean_color(c("blue", "red")), mean_color(c("red", "blue")))
  half <- class_color(c("red", "red"), alpha = c(1, 0))
  expect_equal(mean(half)@alpha, 0.5, tolerance = 0.01)
  expect_error(mean_color(c("red", NA)), "must not be missing")
})

# ── latex_color ───────────────────────────────────────────────────────────────
test_that("latex_color: wraps expression in TeX color command", {
  result <- latex_color("X^2", "red")
  expect_identical(result, "{\\color[HTML]{FF0000} X^2}")
})

test_that("latex_color: accepts a class_color object directly", {
  cc <- class_color("red")
  expect_identical(latex_color("Y", cc), "{\\color[HTML]{FF0000} Y}")
})

test_that("class_color: names become ids, kept by colors made from them", {
  x <- class_color(c(Gv = "red", Gs = "blue", g = "green"))
  expect_equal(x@id, c("Gv", "Gs", "g"))
  expect_null(names(c(x)))
  expect_null(names(x@color))
  expect_equal(x["Gs"]@color, "#0000FF")
  expect_equal(x["Gs"]@id, "Gs")
  expect_equal(x[2:3]@id, c("Gs", "g"))
  expect_equal(x@darken(0.5)@id, x@id)
  expect_equal(x@lighten(0.5)@id, x@id)
  expect_equal(x@transparentize(0.5)@id, x@id)
  expect_equal(
    substr(x@darken(0.5)["g"]@color, 1, 7),
    substr(x["g"]@darken(0.5)@color, 1, 7)
  )
  x@hue <- 30
  expect_equal(x@id, c("Gv", "Gs", "g"))
  # an id given wins; unnamed colors get ""
  expect_equal(class_color(c(a = "red"), id = "z")@id, "z")
  expect_equal(class_color(c(a = "red", "blue"))@id, c("a", ""))
  expect_equal(class_color("red")@id, character(0))
})

test_that("a class_color set with @ is stored as text, as the constructors store it", {
  skip_on_cran()
  two <- class_color(c("red", "blue"))
  circles <- ob_circle(ob_point(c(0, 3), 0))
  circles@fill <- two
  circles@color <- two
  expect_identical(circles@fill, c(two))
  expect_identical(circles@color, c(two))
  expect_identical(circles@fill, ob_circle(ob_point(c(0, 3), 0), fill = two)@fill)
  # several colors set this way draw (before, binding them with text failed)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + circles))

  lb <- ob_label("a")
  lb@color <- class_color("red")
  lb@fill <- class_color("blue")
  expect_type(lb@color, "character")
  expect_false(S7::S7_inherits(lb@fill, class_color))

  st <- ob_style()
  st@fill <- two
  st@stroke_color <- two
  st@text.color <- two
  st@label.color <- two
  expect_false(any(purrr::map_lgl(
    list(st@fill, st@stroke_color, st@text.color, st@label.color),
    \(v) S7::S7_inherits(v, class_color)
  )))

  pat <- pattern_lines()
  pat@color <- class_color("red")
  expect_identical(pat@color, c(class_color("red")))
  sh <- shadow_drop()
  sh@color <- class_color("red")
  expect_identical(sh@color, c(class_color("red")))

  # text is kept as given, and other types are still refused
  circles@fill <- "orange"
  expect_identical(circles@fill, "orange")
  expect_error(circles@fill <- 3, "must be <character>")
})
