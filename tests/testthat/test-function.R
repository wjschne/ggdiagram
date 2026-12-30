library(ggdiagram)
library(testthat)

# construction ----

test_that("ob_function stores its function, domain, and mapping", {
  o <- ob_function(dnorm, xlim = c(-3, 3))
  expect_true(S7::S7_inherits(o, ob_function))
  expect_equal(o@f, list(dnorm))
  expect_equal(o@xlim, list(c(-3, 3)))
  expect_equal(o@origin@xy, ob_point(0, 0)@xy)
  expect_equal(o@x_scale, 1)
  expect_equal(o@y_scale, 1)
  expect_equal(c(o@angle), 0)
  expect_equal(o@n, 101)
  expect_equal(o@length, 1L)
})

test_that("x and y override the origin", {
  o <- ob_function(sin, x = 2, y = 3)
  expect_equal(o@origin@xy, ob_point(2, 3)@xy)
})

test_that("ob_function is vectorized and recycles its arguments", {
  o <- ob_function(
    list(dnorm, sin),
    xlim = list(c(-3, 3), c(0, pi)),
    y_scale = c(2, 1),
    color = c("red", "blue")
  )
  expect_equal(o@length, 2L)
  expect_equal(o@xlim, list(c(-3, 3), c(0, pi)))
  expect_equal(o@y_scale, c(2, 1))
  expect_equal(o@color, c("red", "blue"))
  # one function with several origins makes one curve per origin
  expect_equal(ob_function(sin, origin = ob_point(1:3, 0))@length, 3L)
  # one curve with several labels makes one curve per label
  expect_equal(ob_function(sin, label = c("a", "b"))@length, 2L)
})

test_that("ob_function checks its arguments", {
  expect_error(ob_function("a"), "`f` must be a function or a list of functions")
  expect_error(ob_function(list(sin, 1)), "`f` must be a function or a list of functions")
  expect_error(ob_function(sin, xlim = c(1, 1)), "`xlim` must be two different finite numbers")
  expect_error(ob_function(sin, xlim = c(0, Inf)), "`xlim` must be two different finite numbers")
  expect_error(ob_function(sin, xlim = 1:3), "`xlim` must be two different finite numbers")
  expect_error(ob_function(sin, y_scale = NA), "`y_scale` must be one or more finite numbers")
  expect_error(ob_function(sin, origin = 1), "`origin` must be an <ob_point>")
  expect_error(ob_function(\(x) stop("boom")), "Function 1 in `f` failed on its domain")
  expect_error(
    suppressMessages(ob_function(\(x) "a")),
    "`f` must return one number for each value of x"
  )
})

test_that("a function that does not take a vector is wrapped, with a message", {
  step <- \(x) if (x > 0) x else 0
  expect_message(ob_function(step), "wrapped with `Vectorize\\(\\)`",
                 class = "ggdiagram_vectorized")
  o <- suppressMessages(ob_function(step))
  expect_equal(range(o@polygon$y), c(0, 1))
  # vectorized functions are not wrapped
  expect_no_message(ob_function(sin))
})

# geometry ----

test_that("drawn points lie on y = f(x)", {
  o <- ob_function(\(x) x^2, xlim = c(-2, 2), n = 41)
  p <- o@polygon
  expect_equal(nrow(p), 41L)
  expect_equal(p$x, seq(-2, 2, length.out = 41))
  expect_equal(p$y, p$x^2)
  expect_equal(unique(p$group), 1L)
})

test_that("origin, scales, and angle map the curve to the plot", {
  o <- ob_function(
    \(x) x^2,
    xlim = c(0, 2),
    origin = ob_point(1, 2),
    x_scale = 2,
    y_scale = 3,
    n = 3
  )
  # (x, f(x)) = (0, 0), (1, 1), (2, 4)
  expect_equal(o@polygon$x, 1 + c(0, 2, 4))
  expect_equal(o@polygon$y, 2 + c(0, 3, 12))

  # turned a quarter turn about the origin: (u, v) goes to (-v, u)
  o90 <- ob_function(\(x) x^2, xlim = c(0, 2), origin = ob_point(1, 2),
                     angle = 90, n = 3)
  expect_equal(o90@polygon$x, 1 - c(0, 1, 4))
  expect_equal(o90@polygon$y, 2 + c(0, 1, 2))
  # an ob_angle works too
  expect_equal(
    ob_function(\(x) x^2, xlim = c(0, 2), angle = turn(0.25), n = 3)@polygon$x,
    -c(0, 1, 4)
  )
})

test_that("a scaled density has the height asked for", {
  o <- ob_function(\(x) dnorm(x, 50, 10), xlim = c(10, 90),
                   y_scale = 4 / dnorm(0, sd = 10))
  expect_equal(max(o@polygon$y), 4)
  bb <- o@bounding_box
  expect_equal(bb@southwest@x, 10)
  expect_equal(bb@northeast@x, 90)
  expect_equal(bb@northeast@y, 4)
})

test_that("a curve is drawn in pieces where the function is not finite", {
  o <- ob_function(\(x) 1 / x, xlim = c(-2, 2), n = 101, label = "a",
                   color = "red", id = "inv")
  # x = 0 is dropped, leaving two pieces of 50 points
  expect_equal(nrow(o@polygon), 100L)
  pa <- o@path
  expect_equal(pa@length, 2L)
  expect_equal(purrr::map_int(pa@p, \(p) p@length), c(50L, 50L))
  expect_equal(pa@color, c("red", "red"))
  expect_equal(pa@id, c("inv", "inv"))
  # the label goes on one piece only
  expect_equal(pa@label@label, c("a", NA))
  built <- expect_no_warning(ggplot2::ggplot_build(ggplot2::ggplot() + o)$data)
  expect_equal(unique(built[[2]]$label), "a")
  # a lone finite point between gaps is not drawn
  o2 <- ob_function(\(x) ifelse(abs(x) < 0.5, NA, x), xlim = c(-1, 1), n = 5)
  expect_equal(o2@path@length, 2L)
})

test_that("a function with no finite values cannot be drawn", {
  o <- ob_function(\(x) rep(NA_real_, length(x)))
  expect_error(o@path, "has no finite values to draw")
})

# path ----

test_that("@path is an ob_path with the curve's styles and label", {
  o <- ob_function(
    list(sin, cos),
    xlim = c(0, pi),
    color = c("red", "blue"),
    linewidth = 2,
    label = c("s", "c"),
    label_sloped = FALSE,
    id = c("sin", "cos")
  )
  pa <- o@path
  expect_true(S7::S7_inherits(pa, ob_path))
  expect_equal(pa@length, 2L)
  expect_equal(pa@color, c("red", "blue"))
  expect_equal(pa@linewidth, c(2, 2))
  expect_equal(pa@label@label, c("s", "c"))
  expect_equal(pa@label_sloped, c(FALSE, FALSE))
  expect_equal(pa@id, c("sin", "cos"))
  expect_equal(pa@p[[1]]@y, sin(seq(0, pi, length.out = 101)))
})

# styles ----

test_that("arguments win over style, and style over defaults (ARG-2a)", {
  s <- ob_style(color = "red", linewidth = 2, n = 11)
  o <- ob_function(sin, style = s, color = "blue")
  expect_equal(o@color, "blue")
  expect_equal(o@linewidth, 2)
  expect_equal(o@n, 11)
  expect_equal(nrow(o@polygon), 11L)
  # ... wins over arguments
  expect_equal(ob_function(sin, color = "blue", colour = "green")@color, "green")
})

test_that("@style gets and sets styles", {
  o <- ob_function(sin, color = "red")
  expect_equal(o@style@color, "red")
  o@style <- ob_style(color = "blue", linewidth = 3)
  expect_equal(o@color, "blue")
  expect_equal(o@linewidth, 3)
})

# subsetting and binding ----

test_that("[ subsets by position and by id", {
  o <- ob_function(
    list(sin, cos, tan),
    xlim = list(c(0, 1), c(0, 2), c(0, 1.5)),
    label = c("s", "c", "t"),
    label_sloped = c(TRUE, FALSE, TRUE),
    id = c("sin", "cos", "tan")
  )
  o2 <- o[2]
  expect_equal(o2@length, 1L)
  expect_equal(o2@xlim, list(c(0, 2)))
  expect_equal(o2@polygon$y, cos(seq(0, 2, length.out = 101)))
  expect_equal(o2@label@label, "c")
  expect_false(o2@label_sloped)
  expect_equal(o["tan"]@f, list(tan))
  expect_equal(o[c("sin", "tan")]@length, 2L)
})

test_that("bind() and unbind() keep functions, domains, and styles", {
  a <- ob_function(sin, xlim = c(0, pi), color = "red", id = "a")
  b <- ob_function(cos, xlim = c(0, 1), origin = ob_point(1, 2),
                   color = "blue", id = "b")
  ab <- bind(list(a, b))
  expect_true(S7::S7_inherits(ab, ob_function))
  expect_equal(ab@length, 2L)
  expect_equal(ab@f, list(sin, cos))
  expect_equal(ab@xlim, list(c(0, pi), c(0, 1)))
  expect_equal(ab@origin@xy, ob_point(c(0, 1), c(0, 2))@xy)
  expect_equal(ab@color, c("red", "blue"))
  u <- unbind(ab)
  expect_length(u, 2)
  expect_equal(u[[2]]@id, "b")
})

# printing and drawing ----

test_that("str() shows the domain, origin, scales, and angle", {
  o <- ob_function(sin, xlim = c(0, 2))
  expect_output(str(o), "@ xlim", fixed = TRUE)
  expect_output(str(o), "@ x_scale: num 1", fixed = TRUE)
  expect_output(str(o), "@ y_scale: num 1", fixed = TRUE)
  expect_output(print(o), "<ob_function>", fixed = TRUE)
})

test_that("ob_function draws its curves and labels", {
  skip_on_cran()
  o <- ob_function(
    list(sin, cos),
    xlim = c(0, pi),
    color = c("red", "blue"),
    label = c("s", "c")
  )
  built <- ggplot2::ggplot_build(ggplot2::ggplot() + o)$data
  expect_length(built, 2)
  expect_equal(nrow(built[[1]]), 202L)
  expect_setequal(unique(built[[1]]$colour), c("red", "blue"))
  expect_equal(range(built[[1]]$x), c(0, pi))
  expect_setequal(unique(built[[2]]$label), c("s", "c"))
  # without a label, only the curve
  expect_length(ggplot2::ggplot_build(ggplot2::ggplot() + ob_function(sin))$data, 1)
})

test_that("get_tibble has one row per drawn point and the curve's styles", {
  o <- ob_function(list(sin, cos), n = 5, color = c("red", "blue"))
  d <- get_tibble(o)
  expect_equal(nrow(d), 10L)
  expect_equal(d$group, rep(1:2, each = 5))
  expect_equal(d$color, rep(c("red", "blue"), each = 5))
  expect_false(any(c("f", "xlim", "x_scale") %in% colnames(d)))
  # the geom's defaults fill colors left empty
  dd <- get_tibble_defaults(ob_function(list(sin, cos), n = 5, color = c("red", NA)))
  expect_equal(dd$color, rep(c("red", "black"), each = 5))
})

# height ----

test_that("height sets y_scale from the farthest point of the curve", {
  o <- ob_function(\(x) dnorm(x, 50, 10), xlim = c(10, 90), height = 4)
  expect_equal(o@y_scale, 4 / dnorm(50, 50, 10))
  expect_equal(max(o@polygon$y), 4)
  # the farthest point may be below the axis
  neg <- ob_function(\(x) -x^2, xlim = c(-1, 2), height = 2)
  expect_equal(min(neg@polygon$y), -2)
  # one height for each curve
  two <- ob_function(list(sin, dnorm), xlim = list(c(0, pi), c(-3, 3)),
                     height = c(1, 3))
  expect_equal(max(two[1]@polygon$y), 1)
  expect_equal(max(two[2]@polygon$y), 3)
  # y_scale is kept through subsetting and binding
  expect_equal(two[2]@y_scale, 3 / dnorm(0))
})

test_that("height is checked", {
  expect_error(ob_function(sin, height = 2, y_scale = 2), "Give `height` or `y_scale`, not both")
  expect_error(ob_function(sin, height = 0), "`height` must be one or more finite numbers other than 0")
  expect_error(ob_function(sin, height = "a"), "`height` must be one or more finite numbers")
  expect_error(
    ob_function(\(x) 0 * x, height = 1),
    "`height` cannot be used with a function that is 0"
  )
})

# point functions ----

sq <- function(...) {
  ob_function(\(x) x^2, xlim = c(-2, 2), origin = ob_point(1, 2),
              x_scale = 2, y_scale = 3, ...)
}

test_that("point_at maps (x, f(x)) to the plot", {
  o <- sq()
  expect_equal(o@point_at(1)@xy, ob_point(1 + 2, 2 + 3)@xy)
  expect_equal(o@point_at(c(0, -1, 2))@x, 1 + c(0, -2, 4))
  # x need not be in xlim
  expect_equal(o@point_at(3)@y, 2 + 27)
  # a quarter turn: (u, v) goes to (-v, u)
  expect_equal(sq(angle = 90)@point_at(1)@xy, ob_point(1 - 3, 2 + 2)@xy)
  # styles are passed to ob_point()
  expect_equal(o@point_at(1, color = "red")@color, "red")
  # not finite gives NA
  expect_equal(ob_function(\(x) 1 / x)@point_at(0)@y, NA_real_)
})

test_that("point_at pairs curves and values", {
  o <- ob_function(list(\(x) x, \(x) 2 * x), xlim = c(0, 1))
  expect_equal(o@point_at(1)@y, c(1, 2))
  expect_equal(o@point_at(c(1, 2))@y, c(1, 4))
  expect_error(o@point_at(1:3), "`x` must have one value or one for each curve")
  expect_error(o@point_at("a"), "`x` must be one or more numbers")
})

test_that("tangent_at is the line through the point along the curve", {
  o <- sq()
  l <- o@tangent_at(1)
  expect_true(S7::S7_inherits(l, ob_line))
  # dy/dx = f'(1) * y_scale / x_scale = 2 * 3 / 2
  expect_equal(l@slope, 3, tolerance = 1e-6)
  p <- o@point_at(1)
  expect_equal(l@a * p@x + l@b * p@y + l@c, 0, tolerance = 1e-8)
  # turned a quarter turn, the tangent at the vertex is vertical
  lv <- sq(angle = 90)@tangent_at(0)
  expect_equal(lv@b, 0, tolerance = 1e-8)
  expect_equal(lv@xintercept, 1, tolerance = 1e-8)
  # styles are passed to ob_line()
  expect_equal(o@tangent_at(1, color = "red")@color, "red")
})

test_that("normal_at is perpendicular to the curve, to the left of increasing x", {
  o <- sq()
  p <- o@point_at(1)
  q <- o@normal_at(1, distance = 2)
  expect_equal(distance(p, q), 2, tolerance = 1e-8)
  # perpendicular to the tangent, whose direction is (1, 3)
  expect_equal(sum(c(q@x - p@x, q@y - p@y) * c(1, 3)), 0, tolerance = 1e-6)
  # at the vertex, straight up; with a negative distance, straight down
  expect_equal(o@normal_at(0)@xy, ob_point(1, 3)@xy, tolerance = 1e-8)
  expect_equal(o@normal_at(0, distance = -1)@xy, ob_point(1, 1)@xy, tolerance = 1e-8)
})

test_that("point_at_x and point_at_y find crossings in plot coordinates", {
  s <- ob_function(sin, xlim = c(0, 2 * pi))
  expect_equal(s@point_at_y(0)@x, c(0, pi, 2 * pi), tolerance = 1e-8)
  expect_equal(s@point_at_y(0.5)@x, c(pi / 6, 5 * pi / 6), tolerance = 1e-8)
  expect_equal(s@point_at_y(0.5)@y, c(0.5, 0.5))
  expect_equal(s@point_at_x(pi / 2)@y, 1, tolerance = 1e-8)
  # only within the domain
  expect_equal(s@point_at_x(7)@length, 0L)
  expect_equal(s@point_at_y(2)@length, 0L)
  # scaled and moved
  o <- sq()
  expect_equal(o@point_at_y(2 + 3)@x, 1 + c(-2, 2), tolerance = 1e-8)
  # turned a quarter turn, a vertical line crosses the curve twice
  expect_equal(sq(angle = 90)@point_at_x(1 - 3)@y, 2 + c(-2, 2), tolerance = 1e-8)
})

test_that("point_at_y does not report a pole as a crossing", {
  o <- ob_function(\(x) 1 / x, xlim = c(-2, 2), n = 100)
  expect_equal(o@point_at_y(0)@length, 0L)
  expect_equal(o@point_at_y(1)@x, 1, tolerance = 1e-8)
})

test_that("point_at_x and point_at_y list crossings curve by curve", {
  o <- ob_function(list(\(x) x, \(x) -x), xlim = c(-1, 1))
  p <- o@point_at_y(c(0.5, -0.5))
  expect_equal(p@x, c(0.5, -0.5, -0.5, 0.5), tolerance = 1e-8)
  expect_error(o@point_at_y("a"), "`y` must be numeric")
})

# area ----

test_that("area is the region between the curve and its baseline", {
  o <- ob_function(\(x) x^2, xlim = c(0, 2), n = 5)
  a <- o@area()
  expect_true(S7::S7_inherits(a, ob_polygon))
  expect_equal(a@length, 1L)
  p <- a@p[[1]]
  # along the curve, then back along the baseline
  u <- seq(0, 2, length.out = 5)
  expect_equal(p@x, c(u, rev(u)))
  expect_equal(p@y, c(u^2, rep(0, 5)))
  # no outline and a gray fill by default
  expect_equal(a@color, NA_character_)
  expect_equal(a@fill, "gray80")
})

test_that("area takes from, to, baseline, and styles", {
  o <- ob_function(\(x) x^2, xlim = c(0, 2), n = 3)
  a <- o@area(from = 1, baseline = 1, fill = "red", color = "black")
  p <- a@p[[1]]
  expect_equal(p@x, c(1, 1.5, 2, 2, 1.5, 1))
  expect_equal(p@y, c(1, 2.25, 4, 1, 1, 1))
  expect_equal(a@fill, "red")
  expect_equal(a@color, "black")
  # several regions under one curve
  two <- o@area(from = c(0, 1), to = c(0.5, 2))
  expect_equal(two@length, 2L)
  expect_equal(range(two@p[[2]]@x), c(1, 2))
})

test_that("area is mapped, turned, and moved with the curve", {
  o <- ob_function(\(x) x^2, xlim = c(0, 2), origin = ob_point(1, 2),
                   x_scale = 2, y_scale = 3, angle = 90, n = 3)
  p <- o@area()@p[[1]]
  # (u, v) is stretched to (2u, 3v), turned to (-3v, 2u), then moved
  u <- c(0, 1, 2, 2, 1, 0)
  v <- c(0, 1, 4, 0, 0, 0)
  expect_equal(p@x, 1 - 3 * v, tolerance = 1e-12)
  expect_equal(p@y, 2 + 2 * u, tolerance = 1e-12)
})

test_that("area pairs curves with values, and leaves out values that are not finite", {
  o <- ob_function(list(\(x) x, \(x) 2 * x), xlim = list(c(0, 1), c(0, 2)))
  a <- o@area()
  expect_equal(a@length, 2L)
  expect_equal(max(a@p[[2]]@y), 4)
  expect_equal(o@area(to = 0.5)@p[[2]]@x[101], 0.5)
  expect_error(o@area(from = c(0, 0.1, 0.2)), "must have one value or the same number")
  inv <- ob_function(\(x) 1 / x, xlim = c(-1, 1), n = 5)
  expect_equal(inv@area()@p[[1]]@length, 4L + 5L)
})

test_that("area checks its arguments", {
  o <- ob_function(sin)
  expect_error(o@area(from = "a"), "`from` must be one or more finite numbers")
  expect_error(o@area(baseline = NA), "`baseline` must be one or more finite numbers")
  expect_error(o@area(from = 0, to = 0), "`from` and `to` must differ")
})

test_that("an area is drawn as a filled shape", {
  o <- ob_function(dnorm, xlim = c(-3, 3))
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + o@area(from = 1, fill = "red") + o
  )$data
  expect_length(built, 2)
  expect_equal(unique(built[[1]]$fill), "red")
  expect_equal(range(built[[1]]$x), c(1, 3))
})

# moving, turning, and rescaling ----

test_that("nudge moves the origin", {
  o <- ob_function(\(x) x^2, xlim = c(-1, 1))
  expect_equal(nudge(o, 1, 2)@origin@xy, ob_point(1, 2)@xy)
  expect_equal(nudge(o, 1)@origin@xy, ob_point(1, 0)@xy)
  expect_equal(nudge(o, y = 2)@origin@xy, ob_point(0, 2)@xy)
  expect_equal(nudge(o)@origin@xy, ob_point(0, 0)@xy)
  expect_equal(nudge(o, ob_point(3, 4))@point_at(1)@xy, ob_point(4, 5)@xy)
})

test_that("rotate turns the curve about a point", {
  o <- ob_function(\(x) x^2, xlim = c(-1, 1), origin = ob_point(1, 0))
  r <- rotate(o, 90)
  expect_equal(r@origin@xy, ob_point(0, 1)@xy, tolerance = 1e-12)
  expect_equal(c(r@angle), 0.25)
  # (1, 1) from the origin turns to (-1, 1) from the turned origin
  expect_equal(r@point_at(1)@xy, ob_point(-1, 2)@xy, tolerance = 1e-12)
  # about its own origin, by an ob_angle, with a style
  r2 <- rotate(o, turn(0.5), origin = o@origin, color = "red")
  expect_equal(r2@point_at(1)@xy, ob_point(0, -1)@xy, tolerance = 1e-12)
  expect_equal(r2@color, "red")
})

test_that("rescale stretches the curve, as it does points", {
  o <- ob_function(\(x) x^2, xlim = c(-1, 1), origin = ob_point(1, 0))
  r <- rescale(o, 2)
  expect_equal(r@origin@xy, rescale(o@origin, 2)@xy)
  expect_equal(r@x_scale, 2)
  expect_equal(r@y_scale, 2)
  expect_equal(r@point_at(1)@xy, rescale(o@point_at(1), 2)@xy)
})

# midpoint ----

test_that("midpoint is a fraction of the curve's length", {
  line <- ob_function(\(x) x, xlim = c(0, 3))
  expect_equal(line@midpoint()@xy, ob_point(1.5, 1.5)@xy)
  expect_equal(midpoint(line, position = c(0, 1 / 3, 1))@x, c(0, 1, 3))
  # the gap in 1 / x has no length: halfway is an end of the gap. The two
  # pieces are equally long, so rounding decides which end (it differs on
  # macOS).
  inv <- ob_function(\(x) 1 / x, xlim = c(-2, 2), n = 101)
  pts <- inv@polygon
  expect_true(
    any(abs(inv@midpoint(0.5)@x - pts$x[c(50, 51)]) < 1e-12)
  )
  # outside 0 to 1 gives NA
  expect_equal(line@midpoint(1.5)@x, NA_real_)
  # one position for each curve
  two <- ob_function(list(\(x) x, \(x) -x), xlim = c(0, 1))
  expect_equal(two@midpoint(c(0, 1))@y, c(0, -1))
  expect_equal(two@midpoint(0.5, color = "red")@color, c("red", "red"))
})

# intersection ----

test_that("intersection with lines and segments is exact", {
  s <- ob_function(sin, xlim = c(0, 2 * pi))
  l <- ob_line(slope = 0, intercept = 0.5)
  expect_equal(intersection(s, l)@x, c(pi / 6, 5 * pi / 6), tolerance = 1e-10)
  expect_equal(intersection(l, s)@x, c(pi / 6, 5 * pi / 6), tolerance = 1e-10)
  # a slanted line
  d <- intersection(ob_function(\(x) x^2, xlim = c(-3, 3)),
                    ob_line(slope = 1, intercept = 2))
  expect_equal(d@x, c(-1, 2), tolerance = 1e-10)
  expect_equal(d@y, c(1, 4), tolerance = 1e-10)
  # a segment crosses only between its ends
  sg <- ob_segment(ob_point(0, 0.5), ob_point(2, 0.5))
  expect_equal(intersection(s, sg)@x, pi / 6, tolerance = 1e-10)
  expect_equal(intersection(sg, s)@x, pi / 6, tolerance = 1e-10)
  # none, and styles
  expect_equal(intersection(s, ob_line(slope = 0, intercept = 2))@length, 0L)
  expect_equal(intersection(s, l, color = "red")@color, c("red", "red"))
})

test_that("intersection with shapes lies on their edges", {
  skip_on_cran()
  s <- ob_function(sin, xlim = c(0, 2 * pi))
  cr <- ob_circle(ob_point(pi, 0), radius = 1)
  p <- intersection(s, cr)
  expect_equal(p@length, 2L)
  expect_equal(distance(p, cr@center), c(1, 1), tolerance = 1e-10)
  expect_equal(p@y, sin(p@x), tolerance = 1e-10)
  expect_equal(intersection(cr, s)@xy, p@xy)
  r <- ob_rectangle(ob_point(pi, 0), width = 2, height = 4)
  expect_equal(intersection(s, r)@x, pi + c(-1, 1), tolerance = 1e-10)
  e <- ob_ellipse(ob_point(pi, 0), a = 1, b = 0.5)
  pe <- intersection(s, e)
  expect_equal(pe@length, 2L)
  expect_equal((pe@x - pi)^2 + (pe@y / 0.5)^2, c(1, 1), tolerance = 1e-10)
})

test_that("intersection pairs curves and shapes", {
  two <- ob_function(list(\(x) x, \(x) -x), xlim = c(-2, 2))
  l <- ob_line(slope = 0, intercept = c(1, 1))
  expect_equal(intersection(two, l)@x, c(1, -1), tolerance = 1e-10)
  expect_equal(intersection(two, ob_line(slope = 0, intercept = 1))@x,
               c(1, -1), tolerance = 1e-10)
  expect_error(
    intersection(two, ob_line(slope = 0, intercept = 1:3)),
    "incompatible lengths"
  )
})

# connect ----

test_that("connect joins a curve at its point nearest the other object", {
  s <- ob_function(sin, xlim = c(0, 2 * pi))
  cr <- ob_circle(ob_point(pi / 2, 3), radius = 0.5)
  k <- connect(s, cr)
  expect_true(S7::S7_inherits(k, ob_segment))
  expect_equal(k@p1@xy, ob_point(pi / 2, 1)@xy, tolerance = 1e-6)
  expect_equal(k@p2@xy, ob_point(pi / 2, 2.5)@xy, tolerance = 1e-6)
  k2 <- connect(cr, s)
  expect_equal(k2@p2@xy, ob_point(pi / 2, 1)@xy, tolerance = 1e-6)
  # to a point, which may be off the curve's domain
  k3 <- connect(ob_point(-1, 0), s)
  expect_equal(k3@p2@xy, ob_point(0, 0)@xy, tolerance = 1e-6)
  # to a brace's tip
  b <- ob_brace(ob_point(0, 2), ob_point(2, 2))
  expect_equal(connect(s, b)@p2@xy, b@tip@xy)
  expect_error(connect(s, ob_line(slope = 1)), "can join an <ob_function> only")
})
