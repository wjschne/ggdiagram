hs <- lavaan::HolzingerSwineford1939
structural <- "
visual =~ .8*x1 + .7*x2 + .6*x3
speed  =~ .7*x7 + .8*x8 + .6*x9
speed  ~ .5*visual
"
cfa_fit <- function() {
  lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nx2 ~~ x3\nx1 ~~ x3",
    data = hs
  )
}
node_text <- function(o) {
  stats::setNames(o@label@label, o@id)
}

test_that("residual_style() starts from a style and changes parts of it", {
  s <- residual_style("lisrel", value = "variance")
  expect_equal(s@draw, "arrow")
  expect_equal(s@name, "greek")
  expect_equal(s@value_at, "beside")
  # where a number goes follows from the rest, unless it is given
  expect_equal(residual_style("arrow")@value_at, "inside")
  expect_equal(residual_style("arrow", value = "coefficient")@value_at, "path")
  expect_equal(residual_style("error", value = "r2")@value_at, "corner")
  expect_equal(residual_style("error", value = "r2", value_at = "beside")@value_at, "beside")
  expect_equal(residual_style(FALSE)@draw, "none")
  expect_equal(residual_style(exogenous = FALSE)@exogenous, "none")
})

test_that("residual_style() stops for settings that do not go together", {
  expect_error(residual_style("loops"), "must be one of")
  expect_error(residual_style(TRUE), "cannot be `TRUE`")
  expect_error(residual_style("variance", name = "e"), "name.*needs")
  expect_error(residual_style("variance", show_ones = TRUE), "show_ones.*needs")
  expect_error(residual_style("variance", value_at = "path"), "value_at.*needs")
  expect_error(residual_style("error", name = "e", value_at = "inside"), "both be inside")
  expect_error(residual_style("error", value_at = "path", show_ones = TRUE), "both")
  expect_error(residual_style("error", show_ones = 3), "TRUE")
})

test_that("the named styles draw what they should", {
  skip_on_cran()
  ram <- ob_path_diagram(structural, residuals = "ram")
  expect_equal(ram@variances, ob_path_diagram(structural)@variances)

  lisrel <- ob_path_diagram(structural, residuals = "lisrel")
  txt <- node_text(lisrel@errors)
  expect_equal(txt[["e_x1"]], "*\u03b4*~1~")
  expect_equal(txt[["e_x3"]], "*\u03b4*~3~")
  expect_equal(txt[["e_x7"]], "*\u03b5*~1~")
  expect_equal(txt[["e_speed"]], "*\u03b6*~1~")
  expect_true(all(is.na(lisrel@errors@color)))
  expect_null(lisrel@error_labels)
  # only the predictor has a variance
  expect_equal(lisrel@variances@id, "visual ~~ visual")

  fit <- cfa_fit()
  amos <- ob_path_diagram(fit, residuals = "amos")
  r2 <- lavaan::lavInspect(fit, "r2")
  expect_equal(
    as.numeric(stats::setNames(amos@corner_labels@label, amos@corner_labels@id)[names(r2)]),
    round(unname(as.numeric(r2)), 2)
  )
  expect_null(amos@variances)
  expect_equal(node_text(amos@errors)[["e_x6"]], "*e*~6~")

  est <- ob_path_diagram(fit, residuals = "amos", estimates = "est")
  expect_equal(est@recipes[["e_x1 -> x1"]]$args$label@label, "1")
  expect_setequal(est@corner_labels@id, c("visual", "textual"))
  expect_equal(length(est@error_labels@id), 6)
})

test_that("names, numbers, and their places can be chosen", {
  skip_on_cran()
  dg <- ob_path_diagram(
    structural,
    residuals = residual_style("arrow", name = "ed", value = "coefficient")
  )
  expect_equal(node_text(dg@errors)[["e_speed"]], "D1")
  expect_equal(node_text(dg@errors)[["e_x9"]], "E6")
  # sqrt(1 - .8^2) = .6
  expect_equal(dg@recipes[["e_x1 -> x1"]]$args$label@label, ".60")

  named <- ob_path_diagram(
    structural,
    residuals = residual_style("error", name = ~ paste0("u_", .x), value_at = "loop")
  )
  expect_equal(node_text(named@errors)[["e_x1"]], "u_x1")
  expect_true("x1 ~~ x1" %in% named@variances@id)

  few <- ob_path_diagram(
    structural,
    residuals = residual_style("arrow", outcomes_only = TRUE, exogenous = "none")
  )
  expect_equal(few@errors@id, "e_speed")
  expect_null(few@variances)

  expect_error(
    ob_path_diagram(structural, residuals = residual_style("error", name = \(v) "u")),
    "one name for each"
  )
  expect_error(
    ob_path_diagram("F =~ a + b", residuals = residual_style("arrow", value = "r2")),
    "no standardized estimates"
  )
  # an explicit place holds for AMOS, whose number depends on the estimates
  beside <- ob_path_diagram(structural, residuals = residual_style("amos", value_at = "beside"))
  expect_null(beside@corner_labels)
  expect_equal(length(beside@error_labels@id), 7)
})

test_that("covariances of residuals join the errors, beyond what is beside them", {
  skip_on_cran()
  fit <- cfa_fit()
  for (style in c("error", "lisrel", "amos")) {
    dg <- ob_path_diagram(fit, residuals = style, estimates = "est")
    for (id in c("x2 ~~ x3", "x1 ~~ x3")) {
      p <- part_objects(dg@covariances)
      p <- Filter(\(o) o@id == id, p)[[1]]@p[[1]]
      v <- strsplit(id, " ~~ ")[[1]]
      e1 <- dg@errors[paste0("e_", v[1])]
      e2 <- dg@errors[paste0("e_", v[2])]
      ends <- sort(p@x[c(1, p@length)])
      # each end is on the edge of its error, and the curve goes below them
      expect_lt(abs(ends[1] - e1@center@x), e1@radius + 0.01)
      expect_lt(abs(ends[2] - e2@center@x), e2@radius + 0.01)
      expect_lt(min(p@y), e1@center@y - e1@radius)
    }
  }
  # or their variables
  dg <- ob_path_diagram(
    fit,
    residuals = residual_style("error", covariances = "variables")
  )
  p <- Filter(\(o) o@id == "x2 ~~ x3", part_objects(dg@covariances))[[1]]@p[[1]]
  expect_lt(abs(p@y[1] - dg@observed["x2"]@south@y), 0.01)
  # anchors are on the errors
  dg <- restyle(
    ob_path_diagram(fit, residuals = "amos"),
    "x2 ~~ x3",
    from = "south",
    to = "south"
  )
  p <- Filter(\(o) o@id == "x2 ~~ x3", part_objects(dg@covariances))[[1]]@p[[1]]
  expect_equal(sort(p@x[c(1, p@length)]), dg@errors[c("e_x2", "e_x3")]@center@x)
})

test_that("residuals are on the side of a variable that no path passes", {
  skip_on_cran()
  model <- "x4 ~ .4*x1 + .1*x2\nx7 ~ .2*x4 + -.1*x2"
  for (style in c("variance", "error", "lisrel")) {
    dg <- ob_path_diagram(model, residuals = style)
    passes <- path_connector_object(dg, "x7 ~ x2")@midpoint()@y
    side <- if (style == "variance") {
      path_connector_object(dg, "x4 ~~ x4")@midpoint()@y
    } else {
      dg@errors["e_x4"]@center@y
    }
    at <- dg@observed["x4"]@center@y
    expect_lt((passes - at) * (side - at), 0)
  }
})

test_that("numbers at corners move with their variables and keep their style", {
  skip_on_cran()
  fit <- cfa_fit()
  dg <- ob_path_diagram(fit, residuals = "amos")
  dg@corner_labels@color <- "red"
  moved <- nudge(dg, x = 1, y = 2, id = "x2")
  expect_equal(moved@corner_labels["x2"]@center@x, dg@corner_labels["x2"]@center@x + 1)
  expect_equal(moved@corner_labels["x2"]@center@y, dg@corner_labels["x2"]@center@y + 2)
  expect_equal(moved@corner_labels["x2"]@color, "red")
  expect_output(print(dg), "corner labels: 6")
  # that of a circle is not where a covariance ends
  est <- ob_path_diagram(fit, residuals = "amos", estimates = "est")
  expect_lt(est@corner_labels["visual"]@center@x, est@latent["visual"]@center@x)
  expect_gt(est@corner_labels["textual"]@center@x, est@latent["textual"]@center@x)
})

test_that("multilevel models have only the plain error nodes", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  dg <- ob_path_diagram(fit, residuals = residual_style("error"))
  expect_equal(dg@errors, ob_path_diagram(fit)@errors)
  expect_error(ob_path_diagram(fit, residuals = "amos"), "multilevel")
  expect_error(ob_path_diagram(fit, residuals = "arrow"), "multilevel")
})

test_that("the number at the corner of a circle is clear of straight arrows", {
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram(
    "f =~ .7*a + .7*b + .7*c\nf ~ .5*x",
    residuals = "amos",
    direction = "down"
  )
  # a loading leaves the circle near its upper right corner
  loading <- dg@paths["f =~ c"]
  f <- dg@latent["f"]@center
  angle <- atan2(loading@p1@y - f@y, loading@p1@x - f@x) * 180 / pi
  expect_lt(abs(angle - 45), 25)
  corner <- path_free_corner(dg, path_node(dg, "f"))
  expect_gt(abs(corner - angle), 25)
})

test_that("residuals are not on the paths of their variables", {
  skip_on_cran()
  # C has a path or its indicators on every side; B has a free side, above
  no_side <- "C =~ x1 + x2 + x3\nC ~ a + b\ny ~ C + a"
  one_side <- "A =~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nC =~ c1 + c2 + c3\nB ~ A + z\nC ~ B + z"
  for (style in c("variance", "error", "arrow")) {
    dg <- ob_path_diagram(no_side, residuals = style)
    expect_equal(path_residual_side(dg, "C"), 45)
    # (the last variable has a free side, and keeps it)
    expect_equal(path_residual_side(dg, "y"), 0)
    dg <- ob_path_diagram(one_side, residuals = style, direction = "up", columns = FALSE)
    expect_equal(path_residual_side(dg, "B"), 90)
  }
  e <- ob_path_diagram(no_side, residuals = "error")@errors["e_C"]
  expect_gt(e@center@x, 0)
  # loadings leave the residuals of indicators in their row
  dg <- ob_path_diagram(
    "G =~ x1 + x2 + x3 + x4\nA =~ x1 + x2\nB =~ x3 + x4",
    residuals = "error"
  )
  expect_equal(length(unique(round(dg@errors@center@y, 6))), 1)
})

test_that("the distance from a point to a line with bends is found", {
  bent <- cbind(c(0, 2, 2), c(0, 0, 2))
  expect_equal(distance_to_line(c(1, 0.5), bent), 0.5)
  expect_equal(distance_to_line(c(3, 3), bent), sqrt(2))
})
