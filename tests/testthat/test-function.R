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
