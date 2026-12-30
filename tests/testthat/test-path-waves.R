# Path diagrams laid out by wave

clpm <- "
  a1 ~~ .3*b1
  a2 + b2 ~ .4*a1 + .3*b1
  a3 + b3 ~ .4*a2 + .3*b2
"
# a random-intercept cross-lagged panel model of three waves
ri <- paste(
  "RA =~ 1*a1 + 1*a2 + 1*a3\nRB =~ 1*b1 + 1*b2 + 1*b3\nRA ~~ RB",
  paste0("w", c("a", "b"), rep(1:3, each = 2), " =~ 1*", c("a", "b"), rep(1:3, each = 2), collapse = "\n"),
  "wa2 + wb2 ~ wa1 + wb1\nwa3 + wb3 ~ wa2 + wb2\nwa1 ~~ wb1\nwa2 ~~ wb2\nRA ~~ 0*wa1",
  paste0(c("a", "b"), rep(1:3, each = 2), " ~~ 0*", c("a", "b"), rep(1:3, each = 2), collapse = "\n"),
  sep = "\n"
)
latent <- "
  F1 =~ a + b\nG1 =~ c + d\nF2 =~ e + f\nG2 =~ g + h\nF3 =~ i + j\nG3 =~ k + l
  F2 + G2 ~ F1 + G1\nF3 + G3 ~ F2 + G2\nF3 ~ F1\nG3 ~ G1\na ~~ e
"
at <- function(dg, v, axis) dg@layout[[axis]][match(v, dg@layout$id)]

test_that("waves are columns and variables are rows", {
  skip_on_cran()
  dg <- ob_path_diagram(clpm, waves = TRUE)
  for (axis in c("x", "y")) {
    groups <- if (axis == "x") {
      list(c("a1", "b1"), c("a2", "b2"), c("a3", "b3"))
    } else {
      list(c("b1", "b2", "b3"), c("a1", "a2", "a3"))
    }
    places <- lapply(groups, \(v) at(dg, v, axis))
    expect_true(all(vapply(places, \(p) near_equal(diff(range(p)), 0), logical(1))))
    expect_true(all(diff(vapply(places, `[`, numeric(1), 1)) > 0))
  }
  # names need not be numbered, and can come in another order
  dg <- ob_path_diagram(
    "dep_pre ~~ anx_pre\nanx_post + dep_post ~ dep_pre + anx_pre",
    waves = TRUE
  )
  expect_equal(at(dg, "dep_pre", "y"), at(dg, "dep_post", "y"))
  expect_equal(at(dg, "anx_pre", "y"), at(dg, "anx_post", "y"))
  # the default is as it was
  expect_equal(ob_path_diagram(clpm)@layout, ob_path_diagram(clpm, waves = FALSE)@layout)
})

test_that("indicators and random intercepts are outside the rows", {
  skip_on_cran()
  dg <- ob_path_diagram(ri, waves = TRUE)
  y <- \(v) at(dg, v, "y")
  expect_true(y("RA") > y("a1") && y("a1") > y("wa1") && y("wa1") > y("wb1"))
  expect_true(y("wb1") > y("b1") && y("b1") > y("RB"))
  expect_equal(at(dg, "a2", "x"), at(dg, "wa2", "x"))
  expect_equal(at(dg, "RA", "x"), at(dg, "wa2", "x"))
  # fixed at 0, so not drawn
  expect_false(any(c("a1 ~~ a1", "RA ~~ wa1") %in% names(dg@recipes)))
  expect_true(all(c("wa1 ~~ wa1", "RA ~~ RB", "wa1 ~~ wb1") %in% names(dg@recipes)))
  # the covariance of the random intercepts goes around everything else
  curve <- dg@covariances["RA ~~ RB"]@midpoint(0.5)
  expect_gt(curve@x, max(dg@observed@bounding_box@east@x))

  # one variable
  one <- ob_path_diagram("R =~ 1*a1 + 1*a2\nw1 =~ 1*a1\nw2 =~ 1*a2\nw2 ~ w1", waves = TRUE)
  expect_equal(at(one, "w1", "y"), at(one, "w2", "y"))
  expect_true(at(one, "w1", "y") > at(one, "a1", "y") && at(one, "a1", "y") > at(one, "R", "y"))
})

test_that("the diagrams have no problems", {
  skip_on_cran()
  for (m in list(clpm, latent)) {
    p <- ggdiagram(font_size = 10) + ob_path_diagram(m, waves = TRUE)
    expect_equal(nrow(check_diagram(p, 8, 7)), 0)
  }
  p <- ggdiagram(font_size = 10) + ob_path_diagram(ri, waves = TRUE, estimates = "none")
  expect_equal(nrow(check_diagram(p, 8, 8)), 0)
})

test_that("a path that skips a wave is between its row and the indicators", {
  skip_on_cran()
  dg <- ob_path_diagram(latent, waves = TRUE)
  top <- dg@paths["F3 ~ F1"]@midpoint(0.5)@y
  expect_gt(top, max(dg@latent["F2"]@bounding_box@north@y))
  expect_lt(top, dg@observed["e"]@bounding_box@south@y)
  bottom <- dg@paths["G3 ~ G1"]@midpoint(0.5)@y
  expect_lt(bottom, dg@latent["G2"]@bounding_box@south@y)
  expect_gt(bottom, dg@observed["g"]@bounding_box@north@y)
})

test_that("waves can be listed", {
  skip_on_cran()
  m <- "x1 ~~ y1\nx2 + y2 ~ x1 + y1\ny2 ~~ x2\ny3 ~ x2 + y2"
  dg <- ob_path_diagram(m, waves = list(c("y1", "x1"), c("y2", "x2"), c("y3", NA)))
  expect_gt(at(dg, "y1", "y"), at(dg, "x1", "y"))
  expect_equal(at(dg, "y3", "y"), at(dg, "y1", "y"))
  # the same waves, listed or found
  expect_equal(
    ob_path_diagram(clpm, waves = list(c("a1", "b1"), c("a2", "b2"), c("a3", "b3")))@layout,
    ob_path_diagram(clpm, waves = TRUE)@layout
  )
})

test_that("diagrams by wave can be changed, and have groups", {
  skip_on_cran()
  dg <- ob_path_diagram(ri, waves = TRUE) |>
    restyle("RA ~~ RB", color = "red") |>
    place("RB", from = "b1", where = "below", sep = 3)
  expect_equal(dg@covariances["RA ~~ RB"]@color, "red")
  expect_equal(dg@latent["RB"]@center@x, dg@observed["b1"]@center@x)
  narrow <- ob_path_diagram(clpm, waves = TRUE, layer_sep = 1)
  expect_lt(diff(range(narrow@layout$x)), diff(range(ob_path_diagram(clpm, waves = TRUE)@layout$x)))
  spaced <- ob_path_diagram(clpm, waves = TRUE, layer_spacing = 9)
  expect_equal(diff(at(spaced, c("a1", "a2"), "x")), 9)
  for (residuals in c("error", "lisrel", "none")) {
    expect_no_error(ob_path_diagram(latent, waves = TRUE, residuals = residuals))
  }

  set.seed(1)
  d <- as.data.frame(matrix(stats::rnorm(800), 200, dimnames = list(NULL, c("a1", "b1", "a2", "b2"))))
  d$g <- rep(c("u", "v"), 100)
  fit <- lavaan::sem("a2 + b2 ~ a1 + b1\na1 ~~ 0*b1", data = d, group = "g", fixed.x = FALSE)
  for (groups in c("separate", "combined")) {
    dg <- ob_path_diagram(fit, waves = TRUE, groups = groups)
    expect_equal(at(dg, "a1", "y"), at(dg, "a2", "y"))
    expect_false("a1 ~~ b1" %in% names(dg@recipes))
  }
})

test_that("models that cannot be laid out by wave say why", {
  skip_on_cran()
  expect_error(ob_path_diagram("F =~ x1 + x2 + x3", waves = TRUE), "needs a model with regressions")
  expect_error(ob_path_diagram("y ~ x1 + x2 + x3", waves = TRUE), "could not be found")
  expect_error(ob_path_diagram("a2 + b2 + c2 ~ a1 + b1 + c1", waves = TRUE), "one or two variables")
  expect_error(ob_path_diagram("a2 + b2 ~ a1 + b1\nz ~~ a1", waves = TRUE), "no place for .*z")
  expect_error(ob_path_diagram("y ~ x + w + x:w", waves = TRUE), "moderators")
  expect_error(ob_path_diagram(clpm, waves = "a"), "must be")
  expect_error(ob_path_diagram(clpm, waves = TRUE, direction = "up"), "time runs to the right")
  expect_error(ob_path_diagram(clpm, waves = list("a1")), "two or more waves")
  expect_error(ob_path_diagram(clpm, waves = list(c("a1", "b1"), "a2")), "as many in each")
  expect_error(ob_path_diagram(clpm, waves = list(c("a1", "b1"), c("a2", "q"))), "does not")
  expect_error(ob_path_diagram(clpm, waves = list(c("a1", "b1"), c("a1", "b2"))), "more than once")
  expect_error(ob_path_diagram(clpm, waves = list(c("a1", "b1"), c("a2", "b2"))), "no place for")
})
