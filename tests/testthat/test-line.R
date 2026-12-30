library(testthat)
library(ggdiagram)

test_that("default constructor is horizontal line y = 0", {
  l <- ob_line()
  expect_equal(l@slope, 0)
  expect_equal(l@intercept, 0)
  expect_equal(l@a, 0)
  expect_equal(l@b, 1)
  expect_equal(l@c, 0)
  expect_identical(l@aesthetics@required_aes, c("intercept", "slope"))

})

test_that("slope and intercept getters", {
  l <- ob_line(slope = 2, intercept = 3)
  expect_equal(l@slope, 2)
  expect_equal(l@intercept, 3)
})

test_that("intercept-only defaults slope to 0", {
  l <- ob_line(intercept = 5)
  expect_equal(l@slope, 0)
  expect_equal(l@intercept, 5)
})

test_that("xintercept gives vertical line", {
  l <- ob_line(xintercept = 4)
  expect_equal(l@xintercept, 4)
  expect_equal(l@slope, -Inf)
})

test_that("angle getter", {
  expect_equal(ob_line(slope = 1, intercept = 0)@angle@degree, 45)
  expect_equal(ob_line(intercept = 0)@angle@degree, 0)
})

test_that("length property", {
  expect_equal(ob_line(slope = 1:3, intercept = 0)@length, 3)
})

test_that("tibble has core columns", {
  nms <- names(ob_line(slope = 1, intercept = 2)@tibble)
  expect_true(all(c("slope", "intercept", "xintercept", "a", "b", "c") %in% nms))
})

test_that("style getter and setter", {
  l <- ob_line(slope = 1, intercept = 0, color = "red", linewidth = 2)
  expect_identical(l@style@color, "red")
  l@style <- ob_style(color = "blue")
  expect_identical(l@color, "blue")
  l@color <- NA_character_
  # a missing color takes the default; the linewidth stays
  d <- get_tibble_defaults(l)
  expect_identical(d$color, "black")
  expect_identical(d$linewidth, 2)
})

test_that("equation y-form", {
  expect_equal(ob_line(slope = 2, intercept = 3)@equation(), "*y* = 2*x* + 3")
  expect_equal(ob_line(intercept = 1)@equation(), "*y* = 1")
  expect_equal(ob_line(xintercept = 2)@equation(), "*x* = 2")
})

test_that("equation general form", {
  expect_equal(
    ob_line(slope = 2, intercept = 3)@equation(type = "general"),
    "\u22122*x* + *y* \u2212 3 = 0"
  )
})

test_that("point_at_x returns correct point", {
  l <- ob_line(slope = 2, intercept = 1)
  p <- l@point_at_x(3)
  expect_equal(p@x, 3)
  expect_equal(p@y, 7)
})

test_that("point_at_x errors on vertical line", {
  expect_error(ob_line(xintercept = 1)@point_at_x(0), "`point_at_x\\(\\)` is not possible with vertical lines\\.")
})

test_that("point_at_y returns correct point", {
  l <- ob_line(slope = 2, intercept = 1)
  p <- l@point_at_y(5)
  expect_equal(p@x, 2)
  expect_equal(p@y, 5)
})

test_that("point_at_y errors on horizontal line", {
  expect_error(ob_line(intercept = 1)@point_at_y(0), "`point_at_y\\(\\)` is not possible with horizontal lines\\.")
})

test_that("projection of point onto line", {
  proj <- projection(ob_point(0, 2), ob_line(slope = 1, intercept = 0))
  expect_equal(proj@x, 1)
  expect_equal(proj@y, 1)
})

test_that("projection via @projection()", {
  l <- ob_line(slope = 1, intercept = 0)
  proj <- l@projection(ob_point(0, 2))
  expect_equal(proj@x, 1)
  expect_equal(proj@y, 1)
})

test_that("equality operator", {
  l1 <- ob_line(slope = 1, intercept = 0)
  l2 <- ob_line(slope = 1, intercept = 0)
  l3 <- ob_line(slope = 2, intercept = 0)
  expect_true(l1 == l2)
  expect_false(l1 == l3)
})

test_that("subsetting by integer index", {
  lv <- ob_line(slope = 1:3, intercept = 0)
  expect_equal(lv[2]@slope, 2)
})

test_that("subsetting by id", {
  lv <- ob_line(slope = 1:3, intercept = 0, id = letters[1:3])
  expect_equal(lv["b"]@slope, 2)
})

test_that("geom draws an abline or a vline", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + ob_line(slope = 1, intercept = 0)@geom()
  )$data[[1]]
  expect_equal(c(built$slope, built$intercept), c(1, 0))
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + ob_line(xintercept = 1)@geom()
  )$data[[1]]
  expect_equal(built$xintercept, 1)
})

test_that("str shows slope and intercepts", {
  out <- paste(capture.output(str(ob_line(slope = 1, intercept = 2))), collapse = "\n")
  expect_match(out, "@ slope     : num 1", fixed = TRUE)
  expect_match(out, "@ intercept : num 2", fixed = TRUE)
  expect_match(out, "@ xintercept: num -2", fixed = TRUE)
})

test_that("missing arguments are filled in or rejected", {
  # slope alone passes through the origin (before, it was ignored, giving
  # y = 0)
  expect_identical(ob_line(slope = 1), ob_line(slope = 1, intercept = 0))
  expect_equal(ob_line(slope = c(0, 2))@slope, c(0, 2))
  # with xintercept, through (xintercept, 0)
  l <- ob_line(slope = 2, xintercept = 1)
  expect_equal(c(l@slope, l@intercept), c(2, -2))
  # an infinite slope is vertical
  expect_identical(ob_line(slope = Inf, xintercept = 3), ob_line(xintercept = 3))
  l <- ob_line(slope = c(Inf, 1), xintercept = 3)
  expect_equal(c(l@a, l@b, l@c), c(1, -1, 0, 1, -3, 3))
  # intercept alone is horizontal
  expect_identical(ob_line(intercept = 2), ob_line(slope = 0, intercept = 2))
  # several xintercepts (before, only one was used; more gave y = 0)
  expect_equal(ob_line(xintercept = c(1, 2))@xintercept, c(1, 2))
  # a, b, and c go together (before, a partial set gave y = 0)
  expect_error(ob_line(a = 1, b = 2), "must be given together")
  expect_error(ob_line(c = 1), "must be given together")
})

test_that(desc = "lines", {
  skip_on_cran()
  l111 <- ob_line(a = 1, b = 1, c = 1)
  expect_equal(l111, ob_line(slope = -1, intercept = -1))
  v1 <- ob_line(a = 1, b = 0, c = -1)
  expect_identical(v1, ob_line(xintercept = 1))
  h1 <- ob_line(a = 0, b = 1, c = -1)
  expect_identical(h1, ob_line(intercept = 1))

  expect_true(ob_line() == ob_line())
  expect_false(ob_line() == ob_line(slope = 1))
  # the same line written two ways
  expect_true(ob_line(a = 2, b = 4, c = -8) == ob_line(slope = -0.5, intercept = 2))
  expect_identical(
    ob_line(slope = c(0, 1)) == ob_line(slope = c(0, 2)),
    c(TRUE, FALSE)
  )

  expect_error(ob_line(
    a = 1,
    b = 1,
    c = 1,
    slope = 3
  ),
  "Some values of `slope` are inconsistent with `a` and `b`\\.")
  expect_error(
    ob_line(slope = Inf, intercept = Inf),
    "There is not enough information to make a line\\."
  )
  expect_error(
    ob_line(intercept = Inf),
    "There is not enough information to make a line\\."
  )
  expect_error(ob_line(a = 0, b = 0, c = 3), regexp = "If `a` and `b` are 0, `c` must be 0\\.")
  expect_error(ob_line(intercept = 1, a = 2, b = 3, c = -1), regexp = "Some values of `intercept` are inconsistent with `b` and `c`\\.")

  # slope and intercept given with a, b, and c are checked against
  # slope = -a / b and intercept = -c / b (they were checked against -b / a
  # and -c / a, and only when every value was inconsistent)
  l_abc <- ob_line(a = 1, b = 2, c = -4)
  expect_equal(l_abc@slope, -0.5)
  expect_equal(l_abc@intercept, 2)
  expect_identical(ob_line(a = 1, b = 2, c = -4, slope = -0.5), l_abc)
  expect_identical(ob_line(a = 1, b = 2, c = -4, intercept = 2), l_abc)
  expect_identical(ob_line(a = 1, b = 2, c = -4, slope = -0.5, intercept = 2), l_abc)
  l_133 <- ob_line(a = 1, b = 3, c = 1, slope = -1 / 3, intercept = -1 / 3)
  expect_equal(c(l_133@a, l_133@b, l_133@c), c(1, 3, 1))
  expect_error(
    ob_line(a = 1, b = 2, c = -4, slope = -2),
    "Some values of `slope` are inconsistent"
  )
  expect_error(
    ob_line(a = 1, b = 2, c = -4, intercept = 4),
    "Some values of `intercept` are inconsistent"
  )
  # one inconsistent line among several is enough
  expect_error(
    ob_line(a = c(1, 1), b = c(2, 2), c = c(-4, -4), slope = c(-0.5, 3)),
    "Some values of `slope` are inconsistent"
  )
  l2 <- ob_line(a = c(1, 2), b = c(2, 2), c = 0, slope = c(-0.5, -1))
  expect_equal(l2@slope, c(-0.5, -1))
  expect_equal(l2@intercept, c(0, 0))
  # a vertical line has no finite slope
  expect_error(
    ob_line(a = 1, b = 0, c = -2, slope = 1),
    "Some values of `slope` are inconsistent"
  )


})


test_that("Equality operator", {
 expect_true(ob_line(xintercept = 1) == ob_line(a = 1, b = 0, c = -1))
})

