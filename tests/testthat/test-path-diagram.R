library(ggdiagram)
library(testthat)

lay <- function(...) ggdiagram:::path_layout(...)
at <- function(l, v) unlist(l[l$id == v, c("x", "y")])

# layout: ranks ----

test_that("a one-factor model puts the indicators below the factor", {
  l <- lay("F =~ a + b + c")
  expect_named(l, c("id", "type", "rank", "order", "x", "y"))
  expect_equal(l$id, c("a", "b", "c", "F"))
  expect_equal(l$type, c(rep("observed", 3), "latent"))
  expect_equal(l$rank, c(1L, 1L, 1L, 2L))
  expect_equal(l$order, c(1L, 2L, 3L, 1L))
  # indicators spaced 2.75 apart and centered; the factor 3.5 above them
  expect_equal(l$x, c(-2.75, 0, 2.75, 0))
  expect_equal(l$y, c(0, 0, 0, 3.5))
})

test_that("higher-order factors and structural paths add layers", {
  h <- lay("g =~ F1 + F2\nF1 =~ a + b\nF2 =~ c + d")
  expect_equal(h$rank[match(c("a", "F1", "g"), h$id)], c(1L, 2L, 3L))
  # g is centered over its factors, and each factor over its indicators
  expect_equal(at(h, "g"), c(x = 0, y = 7))
  expect_equal(at(h, "F1")[["x"]], mean(c(at(h, "a")[["x"]], at(h, "b")[["x"]])))
  # an outcome goes one layer beyond its latest predictor
  s <- lay("F1 =~ a + b\nF2 =~ c + d\nF2 ~ F1")
  expect_equal(s$rank[match(c("F1", "F2"), s$id)], c(2L, 3L))
  p <- lay("y ~ x1 + x2\nz ~ y\nz ~ x1")
  expect_equal(p$rank[match(c("x1", "x2", "y", "z"), p$id)], c(1L, 1L, 2L, 3L))
})

# layout: order and spacing ----

test_that("indicators stay with the factor they load on most", {
  # without estimates, a cross-loading goes to the first factor in the syntax
  l <- lay("F1 =~ a + b + c\nF2 =~ c + d")
  expect_equal(l$id[l$rank == 1], c("a", "b", "c", "d"))
  expect_equal(at(l, "F1")[["x"]], mean(l$x[l$id %in% c("a", "b", "c")]))
  expect_equal(at(l, "F2")[["x"]], at(l, "d")[["x"]])
  # with estimates, to the larger standardized loading
  pt <- lavaan::lavaanify("F1 =~ a + b + c\nF2 =~ c + d")
  pt$std.all <- 0
  pt$std.all[pt$op == "=~"] <- c(0.7, 0.7, 0.2, 0.8, 0.7)
  l2 <- lay(pt)
  expect_equal(at(l2, "F2")[["x"]], mean(l2$x[l2$id %in% c("c", "d")]))
  expect_equal(at(l2, "F1")[["x"]], mean(l2$x[l2$id %in% c("a", "b")]))
  # a negative loading counts by its size
  pt$std.all[pt$op == "=~"] <- c(0.7, 0.7, 0.2, -0.8, 0.7)
  expect_equal(lay(pt)$x, l2$x)
})

test_that("variables that would overlap are spread apart around their anchors", {
  l <- lay("y1 ~ x\ny2 ~ x")
  # both outcomes want to be beside x; they are spread 2.75 apart around it
  expect_equal(abs(diff(l$y[l$rank == 2])), 2.75)
  expect_equal(mean(l$y[l$rank == 2]), at(l, "x")[["y"]])
  expect_equal(l$order[l$rank == 2], c(1L, 2L))
  # spacing and rank_spacing change the distances
  w <- lay("F =~ a + b", spacing = 3, rank_spacing = 5)
  expect_equal(w$x, c(-1.5, 1.5, 0))
  expect_equal(w$y, c(0, 0, 5))
})

# layout: direction ----

test_that("direction defaults by model type and can be set", {
  # with latent variables, the layers go up; without them, to the right
  expect_equal(at(lay("F =~ a + b"), "F")[["y"]], 3.5)
  p <- lay("y ~ x1 + x2")
  expect_equal(at(p, "y"), c(x = 3.5, y = 0))
  # the first in the syntax is on top
  expect_equal(at(p, "x1"), c(x = 0, y = 1.375))
  expect_equal(at(lay("F =~ a + b", direction = "down"), "F"), c(x = 0, y = -3.5))
  expect_equal(at(lay("F =~ a + b", direction = "left"), "F"), c(x = -3.5, y = 0))
  expect_equal(at(lay("F =~ a + b", direction = "left"), "a"), c(x = 0, y = 1.375))
  expect_equal(at(lay("y ~ x", direction = "up"), "y"), c(x = 0, y = 3.5))
  expect_error(lay("y ~ x", direction = "north"), "must be one of")
})

# layout: inputs ----

test_that("a fit, syntax, and a parameter table give the same layout", {
  m <- "F =~ a + b + c\ny ~ F"
  from_syntax <- lay(m)
  expect_equal(lay(lavaan::lavaanify(m)), from_syntax)
  # a fit uses its standardized loadings
  hs <- "Gv =~ x1 + x2 + x3 + x9\nGs =~ x7 + x8 + x9"
  fit <- lavaan::cfa(hs, data = lavaan::HolzingerSwineford1939)
  l <- lay(fit)
  std <- lavaan::standardizedSolution(fit)
  x9 <- std[std$op == "=~" & std$rhs == "x9", ]
  primary <- x9$lhs[which.max(abs(x9$est.std))]
  others <- if (primary == "Gv") c("x1", "x2", "x3") else c("x7", "x8")
  expect_equal(at(l, primary)[["x"]], mean(l$x[l$id %in% c(others, "x9")]))
  # covariance-only variables are placed in the first layer
  expect_equal(lay("y ~ x\nx ~~ w")$rank[lay("y ~ x\nx ~~ w")$id == "w"], 1L)
})

test_that("unsupported models stop with clear errors", {
  expect_error(lay(data.frame(a = 1)), "must be a lavaan fit object")
  expect_error(lay("y1 ~ y2\ny2 ~ y1"), "nonrecursive")
  expect_error(lay("y1 ~ y2\ny2 ~ y1"), "y1 -> y2 -> y1|y2 -> y1 -> y2")
  expect_error(lay("C <~ a + b"), "composites")
  pt <- lavaan::lavaanify("F =~ a + b", ngroups = 2)
  expect_error(lay(pt), "several groups")
  expect_error(
    lay(data.frame(lhs = "d", op = ":=", rhs = "a*b")),
    "no loadings"
  )
})
