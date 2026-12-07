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

# path_diagram ----

hs <- lavaan::HolzingerSwineford1939
two_factor <- lavaan::cfa(
  "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
  data = hs
)

test_that("path_diagram() makes the parts of a CFA diagram", {
  dg <- path_diagram(two_factor)
  expect_s3_class(dg, "ggdiagram_path_diagram")
  expect_named(dg, c(
    "observed", "latent", "errors", "error_labels", "paths", "variances",
    "covariances", "layout", "data"
  ))
  expect_true(S7::S7_inherits(dg$observed, ob_ellipse))
  expect_true(S7::S7_inherits(dg$latent, ob_circle))
  expect_equal(dg$observed@id, paste0("x", 1:6))
  expect_equal(dg$latent@id, c("visual", "textual"))
  expect_equal(dg$observed@m1, rep(15, 6))
  expect_equal(dg$latent@radius, rep(sqrt(4 / pi), 2))
  # nodes sit where the layout puts them
  lay <- dg$layout
  expect_equal(dg$latent["visual"]@center@x, lay$x[lay$id == "visual"])
  expect_equal(dg$observed["x4"]@center@y, lay$y[lay$id == "x4"])
  # 6 loadings, 8 variances, 1 covariance; no error nodes by default
  expect_equal(dg$paths@length, 6L)
  expect_equal(dg$variances@length, 8L)
  expect_equal(dg$covariances@length, 1L)
  expect_null(dg$errors)
  expect_null(dg$error_labels)
  expect_output(print(dg), "observed: 6")
})

test_that("paths run from edge to edge, latent to indicator", {
  dg <- path_diagram(two_factor)
  p1 <- dg$paths[1]
  v <- dg$latent["visual"]
  x1 <- dg$observed["x1"]
  # starts on the circle, ends on the superellipse
  expect_equal(distance(p1@p1, v@center), v@radius)
  d <- p1@p2 - x1@center
  expect_equal(abs(d@x)^15 + abs(d@y)^15, 1, tolerance = 1e-6)
})

test_that("estimates label the paths, variances, and covariances", {
  dg <- path_diagram(two_factor)
  std <- lavaan::standardizedSolution(two_factor)
  x1 <- std$est.std[std$op == "=~" & std$rhs == "x1"]
  expect_equal(dg$paths[1]@label@label, round_probability(x1, accuracy = 0.01))
  expect_match(dg$covariances@label@label, "^[.][0-9]{2}$")
  # fixed variances show 1.00, not 1
  expect_true("1.00" %in% dg$variances@label@label)
  # unstandardized, none, and stars
  est <- path_diagram(two_factor, estimates = "est")
  expect_equal(est$paths[1]@label@label, "1.00")
  none <- path_diagram(two_factor, estimates = "none")
  expect_equal(length(none$paths@label), 0)
  stars <- path_diagram(two_factor, signif = TRUE)
  expect_match(stars$paths[2]@label@label, "***", fixed = TRUE)
  # syntax has no estimates, so no labels, and asking for them is an error
  expect_equal(length(path_diagram("F =~ a + b")$paths@label), 0)
  expect_error(path_diagram("F =~ a + b", estimates = "std.all"), "no \"std.all\" estimates")
  expect_error(path_diagram(two_factor, estimates = "beta"), "must be one of")
})

test_that("residuals can be error nodes or left out", {
  dg <- path_diagram(two_factor, residuals = "error")
  # an error node for each indicator, below it, with a path to it
  expect_equal(dg$errors@id, paste0("e_x", 1:6))
  expect_true(all(dg$errors@center@y < dg$observed@center@y[1]))
  expect_equal(dg$paths@length, 12L)
  # residual variances label the error nodes; the latent variables keep
  # their variance arrows
  expect_equal(dg$error_labels@length, 6L)
  expect_equal(dg$variances@length, 2L)
  expect_true(all(dg$error_labels@center@y < dg$errors@center@y))
  none <- path_diagram(two_factor, residuals = "none")
  expect_null(none$variances)
  expect_error(path_diagram(two_factor, residuals = "loops"), "must be one of")
})

test_that("covariances bend away from the middle of the diagram", {
  dg <- path_diagram(two_factor)
  # the factors are at the top, so their covariance bows upward
  top <- max(dg$latent@center@y)
  expect_true(all(dg$covariances@p[[1]]@y >= top))
  # between indicators at the bottom, it bows downward
  low <- path_diagram("F =~ a + b + c\na ~~ c")
  expect_true(all(low$covariances@p[[1]]@y <= 0))
})

test_that("labels, node makers, and path makers can be changed", {
  dg <- path_diagram(
    two_factor,
    labels = c(x1 = "Visual Perception", visual = "*Gv*"),
    latent = redefault(ob_latent, fill = "gray90"),
    path = redefault(connect, color = "gray40")
  )
  expect_equal(dg$observed["x1"]@label@label, "Visual Perception")
  expect_equal(dg$observed["x2"]@label@label, "x2")
  expect_equal(dg$latent["visual"]@label@label, "*Gv*")
  expect_equal(dg$latent@fill, rep("gray90", 2))
  expect_equal(dg$paths@color, rep("gray40", 6))
  expect_error(path_diagram(two_factor, labels = "a"), "named character vector")
})

test_that("path_diagram() plots without warnings, and parts can be edited", {
  dg <- path_diagram(two_factor, residuals = "error", signif = TRUE)
  expect_no_warning(b <- ggplot2::ggplot_build(ggdiagram() + dg))
  expect_gt(length(b$data), 5)
  dg$latent["visual"] <- nudge(dg$latent["visual"], x = 1)
  expect_equal(dg$latent["visual"]@center@x, dg$layout$x[dg$layout$id == "visual"] + 1)
  # a path model
  p <- path_diagram(lavaan::sem("x4 ~ x1 + x2\nx7 ~ x4", data = hs))
  expect_null(p$latent)
  expect_equal(p$paths@length, 3L)
  expect_no_warning(ggplot2::ggplot_build(ggdiagram() + p))
})
