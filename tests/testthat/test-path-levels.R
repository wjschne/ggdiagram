two_factors <- "
  level: 1
    fw =~ .7*y1 + .8*y2 + .6*y3
    fw ~ .4*x1
  level: 2
    fb =~ .9*y1 + .8*y2 + .7*y3
    fb ~ .3*w1
"
two_paths <- "
  level: students
    m ~ .4*x
    y ~ .5*m + .2*x
  level: schools
    m ~ .3*x + .2*w
    y ~ .6*m + .1*x
"
at <- function(d, v) unlist(d@layout[match(v, d@layout$id), c("x", "y")])

test_that("variables at both levels are split into two parts", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram(two_factors)
  expect_setequal(
    d@variables$id,
    c(paste0("y", 1:3, "_W"), paste0("y", 1:3, "_B"), paste0("y", 1:3), "fw", "x1", "fb", "w1")
  )
  expect_equal(d@variables$role[d@variables$id %in% c("y1", "y2", "y3")], rep("scores", 3))
  expect_setequal(d@observed@id, c("x1", "w1", "y1", "y2", "y3"))
  expect_equal(d@latent["y1_B"]@label@label, "y1<sub>B</sub>")
  # each score is between its parts, which are above and below it
  for (v in c("y1", "y2", "y3")) {
    b <- at(d, paste0(v, "_B"))
    w <- at(d, paste0(v, "_W"))
    expect_equal(c(b[["x"]], w[["x"]]), rep(at(d, v)[["x"]], 2))
    expect_equal(b[["y"]], -w[["y"]])
    expect_gt(b[["y"]], 0)
  }
  expect_gt(at(d, "fb")[["y"]], at(d, "y1_B")[["y"]])
  expect_lt(at(d, "fw")[["y"]], at(d, "y1_W")[["y"]])
  expect_true(all(c("y1_B -> y1", "y1_W -> y1") %in% d@paths@id))
  expect_equal(sort(unique(d@data$level)), c("between", "within"))
  # the estimates of each level are on its own paths
  expect_equal(d@paths["fw =~ y1_W"]@label@label, ".70")
  expect_equal(d@paths["fb =~ y1_B"]@label@label, ".90")
})

test_that("bands follow what is on them and keep their styles", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram(two_factors)
  expect_equal(d@bands@id, c("between", "within"))
  expect_equal(d@bands@label@label, c("Between", "Within"))
  # around their own variables, and apart
  low <- d@bands@center@y - d@bands@height / 2
  high <- d@bands@center@y + d@bands@height / 2
  expect_gt(low[1], high[2])
  expect_gt(low[1], 0)
  expect_lt(high[2], 0)
  expect_gt(high[1], at(d, "w1")[["y"]] + 1)
  d@bands@fill <- c("gray95", "gray90")
  moved <- nudge(d, y = 5, id = "w1")
  # (the room for text grows a little with the diagram)
  expect_equal(moved@bands@height[1] - d@bands@height[1], 5, tolerance = 0.1)
  expect_equal(moved@bands@height[2], d@bands@height[2], tolerance = 0.05)
  expect_equal(moved@bands@fill, c("gray95", "gray90"))
  d@bands <- NULL
  expect_null(d@bands)
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + d))
})

test_that("path models put the parts in rows, with level names from the syntax", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram(two_paths, labels = c(x = "Effort", y_B = "School<br>Mean"))
  expect_equal(d@bands@label@label, c("Schools", "Students"))
  expect_equal(d@observed["x"]@label@label, "Effort")
  expect_equal(d@latent["x_W"]@label@label, "Effort<sub>W</sub>")
  expect_equal(d@latent["y_B"]@label@label, "School<br>Mean")
  rows <- d@layout[match(c("x_B", "m_B", "y_B"), d@layout$id), ]
  expect_equal(rows$y, rep(rows$y[1], 3))
  expect_false(is.unsorted(rows$x))
  # arrows that skip a part go around it, away from the scores
  arc <- d@paths["y_B ~ x_B"]
  expect_gt(arc@midpoint()@y, rows$y[1])
  expect_lt(d@paths["y_W ~ x_W"]@midpoint()@y, at(d, "x_W")[["y"]])
  named <- ob_path_diagram(two_paths, labels = c(within = "Pupils"), scores = FALSE)
  expect_equal(named@bands@label@label, c("Schools", "Pupils"))
})

test_that("scores are left out when asked or when there is no room", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  beside <- "level: 1\n y ~ .2*a + .3*b\nlevel: 2\n y ~ .2*a + .3*b"
  d <- ob_path_diagram(beside)
  expect_false("y" %in% d@layout$id)
  expect_false(any(grepl("->", d@paths@id)))
  expect_length(d@bands, 2)
  expect_error(ob_path_diagram(beside, scores = TRUE), "no room")
  expect_false("m" %in% ob_path_diagram(two_paths, scores = FALSE)@layout$id)
  expect_error(ob_path_diagram(two_paths, scores = "no"), "TRUE")
  expect_error(ob_path_diagram("y ~ x", scores = TRUE), "two-level")
})

test_that("two-level diagrams can be changed as others are", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram(two_paths)
  red <- restyle(d, "score paths", color = "red")
  expect_equal(unique(red@paths["x_B -> x"]@color), "red")
  expect_false("red" %in% red@paths["m_B ~ x_B"]@color)
  expect_false(any(grepl("->", names(omit(d, "score paths")@recipes))))
  up <- nudge(d, y = 1, id = "x_B")
  expect_equal(at(up, "x_B") - at(d, "x_B"), c(x = 0, y = 1))
  expect_equal(at(up, "x"), at(d, "x"))
})

test_that("products are of the parts of their variables", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram("level: 1\n y ~ .3*x\nlevel: 2\n y ~ .3*x + .2*w + .2*x:w")
  expect_true("y_B ~ x_B:w" %in% d@paths@id)
  expect_equal(sum(d@layout$id == "x"), 1)
})

test_that("fitted two-level models have the estimates of each level", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  model <- "level: 1\n y2 ~ y1\n y3 ~ y2\nlevel: 2\n y2 ~ y1\n y3 ~ y2 + w1"
  fit <- suppressWarnings(lavaan::sem(model, lavaan::Demo.twolevel, cluster = "cluster"))
  d <- ob_path_diagram(fit)
  est <- lavaan::standardizedSolution(fit)
  b <- est$est.std[est$lhs == "y2" & est$op == "~" & est$rhs == "y1"]
  shown <- d@paths[c("y2_W ~ y1_W", "y2_B ~ y1_B")]@label@label
  expect_equal(as.numeric(shown), round(b, 2))
  # a table that has lost its levels
  expect_error(ob_path_diagram(as.data.frame(est)), "more than one row")
})

test_that("two-level models that cannot be drawn say why", {
  skip_if_not_installed("lavaan")
  expect_error(ob_path_diagram(two_paths, direction = "up"), "direction")
  expect_error(ob_path_diagram(two_paths, waves = TRUE), "waves")
  expect_error(
    ob_path_diagram("level: 1\n y ~ x\nlevel: 2\n y ~ rv(\"s\")*w"),
    "within level"
  )
  expect_error(
    ob_path_diagram("level: 1\n y ~ rv(\"x\")*x\nlevel: 2\n y ~ w"),
    "cannot be that of a variable"
  )
  expect_error(
    ob_path_diagram("group: 1\nlevel: 1\n y ~ x\nlevel: 2\n y ~ x"),
    "several groups"
  )
  expect_error(ob_path_diagram("level: 1\n y ~ x\nlevel: 2\n y ~ y_B"), "_B")
  expect_error(
    ob_path_diagram("level: 1\n y ~ x\nlevel: 2\n y ~ x\nlevel: 3\n y ~ x"),
    "two levels"
  )
})

random_slope <- "
  level: 1
    y ~ rv('s')*x + z
    x ~~ z
  level: 2
    y ~ w
    s ~ w
    y ~~ s
"

test_that("a random slope is a circle above, and a name and a dot on its path", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram(random_slope, labels = c(s = "Slope"))
  expect_true("s" %in% d@latent@id)
  expect_false("s" %in% d@observed@id)
  # in the row of the between parts, with its mean
  expect_equal(at(d, "s")[["y"]], at(d, "y_B")[["y"]])
  expect_gt(at(d, "s")[["x"]], at(d, "y_B")[["x"]])
  expect_equal(d@intercepts@id, "1_s")
  expect_equal(d@paths["y_W ~ x"]@label@label, "Slope")
  expect_s3_class(d@recipes[["y_W ~ x"]]$settings$mark, class(mark_dot())[1])
  expect_null(d@recipes[["y_W ~ z"]]$settings$mark)
  expect_null(ob_path_diagram(random_slope, intercepts = FALSE)@intercepts)
  # its variance stays clear of its mean when it moves
  expect_equal(nudge(d, x = 1, id = "s")@outward[["s"]], d@outward[["s"]])
  # one that nothing in the between level mentions
  alone <- ob_path_diagram("level: 1\n y ~ rv('s')*x\nlevel: 2\n y ~ w")
  expect_true("s ~~ s" %in% names(alone@recipes))
  # a comment is not a random slope
  none <- ob_path_diagram("level: 1\n y ~ .2*x # rv('s')\nlevel: 2\n y ~ .3*w")
  expect_null(none@intercepts)
})

test_that("what predicts a random slope and a factor is above both", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram("
    level: 1
      fw =~ y1 + y2 + y3
      fw ~ rv('s')*x
    level: 2
      fb =~ y1 + y2 + y3
      fb ~ w
      s ~ w
  ")
  expect_gt(at(d, "w")[["y"]], at(d, "fb")[["y"]])
  expect_equal(at(d, "w")[["x"]], mean(c(at(d, "fb")[["x"]], at(d, "s")[["x"]])))
})

test_that("fitted models with random slopes have unstandardized estimates", {
  skip_if_not_installed("lavaan", "0.7.4")
  skip_on_cran()
  few <- subset(lavaan::Demo.twolevel, cluster <= 40)
  fit <- suppressWarnings(lavaan::sem(
    "level: 1\n y1 ~ rv('s')*x1 + x2\nlevel: 2\n y1 ~ w1\n s ~ w1",
    data = few, cluster = "cluster"
  ))
  d <- ob_path_diagram(fit, signif = FALSE)
  est <- lavaan::parameterEstimates(fit)
  expect_equal(d@paths["y1_W ~ x1"]@label@label, "s")
  expect_equal(
    as.numeric(d@paths["y1_W ~ x2"]@label@label),
    round(est$est[est$lhs == "y1" & est$op == "~" & est$rhs == "x2"], 2)
  )
  expect_error(ob_path_diagram(fit, estimates = "std.all"), "random slopes")
  expect_error(show_variance(d), "random slopes")
  expect_error(show_intervals(d), "random slopes")
})

test_that("predictors side by side in a level have room for their covariance", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  d <- ob_path_diagram("
    level: 1
      y ~ .4*x1 + .3*x2 + .1*x3
      x1 ~~ .3*x2
      x1 ~~ .2*x3
    level: 2
      y ~ .3*w
  ")
  # the paths stay straight
  bends <- path_bends(d)
  expect_true(all(vapply(bends[c("y_W ~ x1", "y_W ~ x2", "y_W ~ x3")], is.null, logical(1))))
  # the curves are around the other side of the variables
  below <- min(at(d, "x1")[["y"]]) - path_observed_half
  middle <- d@covariances["x1 ~~ x2"]@midpoint(0.5)
  expect_lt(middle@y, below)
  expect_gte(at(d, "x2")[["x"]] - at(d, "x1")[["x"]], 2 * path_observed_half + 2)
})
