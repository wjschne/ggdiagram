one <- "
C <~ x1 + x2 + x3
F =~ y1 + y2 + y3
F ~ C
"

fit_composite <- function(model, ...) {
  lavaan::sem(model, lavaan::HolzingerSwineford1939, ...)
}

ends <- function(dg, id) {
  p <- dg@paths[id]
  c(p@p1@y, p@p2@y)
}

test_that("a composite is a hexagon that its indicators point to", {
  dg <- ob_path_diagram(one)
  expect_true(S7::S7_inherits(dg@composites, ob_ngon))
  expect_equal(dg@composites@id, "C")
  expect_equal(dg@composites@n, 6)
  expect_equal(dg@latent@id, "F")
  # weights go up, loadings down
  expect_lt(ends(dg, "C <~ x2")[1], ends(dg, "C <~ x2")[2])
  expect_gt(ends(dg, "F =~ y2")[1], ends(dg, "F =~ y2")[2])
  v <- dg@variables
  expect_equal(v$type[v$id == "C"], "composite")
  expect_equal(v$role[match(c("C", "x1"), v$id)], c("composite", "indicator"))
  expect_output(print(dg), "composites: 1")
})

test_that("what composites make superfluous is left out", {
  skip_on_cran()
  self <- c("x1 ~~ x1", "x1 ~~ x2", "C ~~ C")
  expect_false(any(self %in% names(ob_path_diagram(one)@recipes)))
  all <- ob_path_diagram(one, composite_covariances = TRUE)
  expect_equal(self %in% names(all@recipes), c(TRUE, TRUE, FALSE))
  # what the syntax has is drawn
  written <- ob_path_diagram(paste(one, "x1 ~~ x2"))
  expect_true("x1 ~~ x2" %in% names(written@recipes))
  expect_false("x1 ~~ x3" %in% names(written@recipes))
  # a composite with causes has a residual, as has an indicator with causes
  caused <- names(ob_path_diagram("C <~ x1 + x2\nC ~ z\nF =~ x2 + y1 + y2")@recipes)
  expect_true(all(c("C ~~ C", "x2 ~~ x2") %in% caused))
  expect_false(any(c("x1 ~~ x1", "x1 ~~ x2") %in% caused))
  # latent variables that make up a composite keep their variances
  higher <- names(ob_path_diagram("A =~ a1 + a2\nB =~ b1 + b2\nC <~ A + B")@recipes)
  expect_true(all(c("A ~~ A", "B ~~ B", "C <~ A") %in% higher))
  expect_false(any(c("C ~~ C", "A ~~ C") %in% higher))
  expect_error(ob_path_diagram(one, composite_covariances = NA), "composite_covariances")
})

test_that("weights written in syntax are shown", {
  dg <- ob_path_diagram("C <~ .4*x1 + .5*x2\nF =~ .8*y1 + .7*y2\nF ~ .5*C")
  label <- \(id) dg@paths[id]@label@label
  expect_equal(label("C <~ x1"), ".40")
  # the rest is completed as standardized
  expect_equal(dg@data$std.all[dg@data$lhs == "F" & dg@data$rhs == "F"], .75)
  expect_equal(dg@data$std.all[dg@data$rhs == "x2" & dg@data$op == "<~"], .5)
  # not if an indicator is elsewhere in the model
  tangled <- ob_path_diagram("C <~ .4*x1 + .5*x2\nx1 ~ .3*z\ny ~ .5*C")
  expect_equal(tangled@paths["y ~ C"]@label@label, ".50")
  expect_true(is.na(tangled@data$est[tangled@data$lhs == "y" & tangled@data$rhs == "y"]))
})

test_that("composites and weights can be chosen", {
  skip_on_cran()
  dg <- ob_path_diagram(one)
  d <- dg |>
    restyle("composites", fill = "gold") |>
    restyle("weights", color = "red") |>
    restyle("loadings", color = "blue")
  expect_equal(d@composites@fill, "gold")
  expect_equal(d@paths[c("C <~ x1", "F =~ y1")]@color, c("red", "blue"))
  to <- restyle(dg, paths_to("C"), linewidth = 2)
  expect_equal(to@paths["C <~ x3"]@linewidth, 2)
  from <- restyle(dg, paths_from("C"), linetype = 2)
  expect_equal(which(from@paths@linetype == 2), which(from@paths@id == "F ~ C"))
  expect_length(omit(dg, "weights")@paths@id, 4)
  expect_equal(omit(dg, loadings_of("C"))@paths@id, omit(dg, "weights")@paths@id)
})

test_that("composites are moved, with their arrows", {
  skip_on_cran()
  dg <- ob_path_diagram(one)
  up <- place(dg, "C", from = "F", where = "left", sep = 5)
  expect_equal(up@composites@center@y, up@latent@center@y)
  expect_equal(up@paths["C <~ x1"]@p1@y, dg@paths["C <~ x1"]@p1@y, tolerance = 0.1)
  side <- arrange_indicators(up, c("C", "F"), where = c("left", "right"))
  x <- side@layout$x[match(c("x1", "C", "F", "y1"), side@layout$id)]
  expect_false(is.unsorted(x, strictly = TRUE))
})

test_that("labels of weights are level with those of loadings", {
  skip_on_cran()
  dg <- ob_path_diagram("C <~ .4*x1 + .5*x2\nF =~ .8*y1 + .7*y2\nF ~ .5*C")
  y <- \(d, id) d@paths[id]@label@center@y
  at <- align_labels(dg, c("weights", "loadings"), position = 0.7)
  expect_equal(y(at, "C <~ x1"), y(at, "F =~ y1"), tolerance = 0.05)
  expect_lt(y(at, "C <~ x1"), y(dg, "C <~ x1"))
  # alone, they count from the start of their arrows
  alone <- align_labels(dg, "weights", position = 0.7)
  expect_gt(y(alone, "C <~ x1"), y(dg, "C <~ x1"))
})

test_that("composites are laid out in columns, waves, and levels", {
  skip_on_cran()
  two <- ob_path_diagram("C <~ x1 + x2\nD <~ z1 + z2\nF =~ y1 + y2\nG =~ w1 + w2\nF ~ C + D\nG ~ C + D")
  x <- two@layout$x[match(c("x1", "C", "F", "y1"), two@layout$id)]
  expect_false(is.unsorted(x, strictly = TRUE))
  levels <- ob_path_diagram("
    level: 1
      C <~ x1 + x2
      F =~ y1 + y2 + y3
      F ~ C
    level: 2
      B =~ y1 + y2 + y3
  ")
  expect_equal(levels@composites@id, "C")
  colored <- ob_path_diagram(one, color_by = "construct")
  expect_equal(colored@composites@color, colored@observed["x1"]@color)
})

test_that("a fitted composite has weights, intervals, and shares of variance", {
  skip_on_cran()
  model <- "C <~ x1 + x2 + x3\nF =~ x4 + x5 + x6\nF ~ C"
  fit <- fit_composite(model)
  dg <- ob_path_diagram(fit)
  est <- lavaan::standardizedSolution(fit)
  w <- est$est.std[est$op == "<~"]
  expect_equal(dg@data$std.all[dg@data$op == "<~"], w)
  expect_true(nrow(show_intervals(dg, "weights")@intervals) > 0)
  shares <- show_variance(dg)@shares
  b <- est$est.std[est$op == "~"]
  expect_equal(shares$share[shares$id == "F" & shares$part == "explained"], b^2, tolerance = 1e-4)
  expect_false("C" %in% shares$id)
  groups <- ob_path_diagram(fit_composite(model, group = "school"))
  expect_length(groups@groups, 2)
  expect_equal(groups@groups[[2]]@composites@id, "C")
})

test_that("a variable cannot be a composite in one model and a factor in another", {
  expect_error(
    ob_path_diagram(list("C <~ x1 + x2 + x3\ny ~ C", "C =~ x1 + x2 + x3\ny ~ C")),
    "is a composite"
  )
})
