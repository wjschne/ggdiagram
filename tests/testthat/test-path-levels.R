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
    ob_path_diagram("level: 1\n y ~ rv(\"s\")*x\nlevel: 2\n s ~ w"),
    "random slopes"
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
