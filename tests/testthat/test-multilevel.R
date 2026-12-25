skip_if_not_installed("lme4")

# 30 groups of 8, with two level-1 variables and one level-2 variable
set.seed(3)
d <- data.frame(school = factor(rep(1:30, each = 8)), x1 = rnorm(240), x2 = rnorm(240))
j <- as.integer(d$school)
d$w <- rnorm(30)[j]
d$y <- 2 + rnorm(30)[j] + (0.6 + 0.3 * d$w + rnorm(30, 0, 0.8)[j]) * d$x1 -
  0.4 * d$x2 + rnorm(240)
fit <- lme4::lmer(y ~ x1 * w + x2 + (x1 | school), d)
dg <- ob_path_diagram(fit, estimates = "symbols")

at <- function(x, id) {
  k <- match(id, x@layout$id)
  c(x@layout$x[k], x@layout$y[k])
}
# how far coefficient `b` is from its path
off_path <- function(x, b, path) {
  p <- path_connector_object(x, path)
  a <- unlist(p@line@tibble[1, c("slope", "intercept")])
  xy <- at(x, b)
  abs(xy[2] - a[["intercept"]] - a[["slope"]] * xy[1])
}

test_that("fixed effects are split into their level-1 and level-2 parts", {
  m <- multilevel_parts(fit)
  expect_equal(m$l1, c("1", "x1", "x2"))
  expect_equal(m$l2, c("1", "w"))
  est <- lme4::fixef(fit)
  pick <- \(a, b) m$fixed$est[m$fixed$l1 == a & m$fixed$l2 == b]
  expect_equal(pick("1", "1"), est[["(Intercept)"]])
  expect_equal(pick("1", "w"), est[["w"]])
  expect_equal(pick("x1", "w"), est[["x1:w"]])
  expect_equal(m$sigma2, stats::sigma(fit)^2)
  expect_equal(m$tau[["1", "x1"]], lme4::VarCorr(fit)$school[1, 2])
})

test_that("a multilevel diagram has a node for each coefficient that varies", {
  v <- dg@variables
  expect_equal(v$id[v$role == "coefficient"], c("b_intercept", "b_x1"))
  expect_equal(v$id[v$role == "intercept"], c("1_1", "1_2"))
  expect_setequal(dg@errors@id, c("e_b_intercept", "e_b_x1", "e_y"))
  expect_true("b_x1 ~ w" %in% names(dg@recipes))
  # the slope of x2 does not vary, so its path has the label
  expect_equal(dg@paths["y ~ x2"]@label@label, "*&gamma;*~20~")
  expect_equal(dg@paths["b_x1 ~ w"]@label@label, "*&gamma;*~11~")
})

test_that("estimates are rounded and labeled as in other path diagrams", {
  skip_on_cran()
  x <- ob_path_diagram(fit)
  expect_equal(
    x@paths["b_x1 ~ w"]@label@label,
    sprintf("%.2f", lme4::fixef(fit)[["x1:w"]])
  )
  none <- ob_path_diagram(fit, estimates = "none", residuals = "none")
  expect_null(none@errors)
  expect_null(none@variances)
})

test_that("node labels can be changed by name or with a function", {
  skip_on_cran()
  x <- ob_path_diagram(fit, labels = c(x1 = "Effort"))
  expect_equal(x@observed["x1"]@label@label, "Effort")
  expect_equal(x@observed["x2"]@label@label, "x2~*ij*~")
  x <- ob_path_diagram(fit, labels = toupper)
  expect_equal(x@observed["w"]@label@label, "W")
  expect_match(x@latent["b_x1"]@label@label, "beta")
})

test_that("coefficients stay on their paths when variables move", {
  skip_on_cran()
  expect_lt(off_path(dg, "b_x1", "y ~ x1"), 1e-6)
  x <- nudge(dg, 0, 3, id = "y")
  expect_lt(off_path(x, "b_x1", "y ~ x1"), 1e-6)
  expect_false(isTRUE(all.equal(at(x, "b_x1"), at(dg, "b_x1"))))
  # their random effects go with them
  gap <- \(x) x@errors["e_b_x1"]@center@y - at(x, "b_x1")[2]
  expect_equal(gap(x), gap(dg))
  # variance loops keep their side
  side <- \(x) x@variances["b_x1 ~~ b_x1"]@midpoint(0.5)@x - x@errors["e_b_x1"]@center@x
  expect_gt(side(x), 0.4)
})

test_that("a coefficient moved by hand stays where it was put", {
  skip_on_cran()
  x <- nudge(dg, 0, 1, id = "b_x1")
  expect_equal(at(x, "b_x1"), at(dg, "b_x1") + c(0, 1))
  x <- nudge(x, 0, 1, id = "x1")
  expect_equal(at(x, "b_x1"), at(dg, "b_x1") + c(0, 1))
  # moving everything keeps everything together
  x <- nudge(dg, 5, 5)
  expect_equal(at(x, "b_x1"), at(dg, "b_x1") + 5)
  expect_false(is.null(x@recipes[["y ~ x1"]]$rider))
})

test_that("parts of a multilevel diagram can be restyled and removed", {
  skip_on_cran()
  x <- restyle(dg, "latent", fill = "gold") |>
    restyle(labels_of("covariances"), color = "red") |>
    restyle(labels_of("b_x1 ~ w"), position = 0.2)
  expect_equal(x@latent@fill, rep("gold", 2))
  expect_equal(x@paths["b_x1 ~ w"]@label@position, 0.2)
  # moving a variable keeps it
  x <- nudge(x, 2, 0, id = "w")
  expect_equal(x@paths["b_x1 ~ w"]@label@position, 0.2)
  # a random effect goes with its variance and covariances
  x <- omit(dg, "e_b_x1")
  expect_false("e_b_x1" %in% x@errors@id)
  expect_false(any(c("b_x1 ~~ b_x1", "b_intercept ~~ b_x1") %in% names(x@recipes)))
  expect_true("b_intercept ~~ b_intercept" %in% names(x@recipes))
})

test_that("labels of a multilevel diagram keep clear of each other", {
  skip_on_cran()
  # the share of each pair of labels' boxes that overlaps, as estimated
  overlaps <- \(x) {
    em <- path_em(x@layout)
    l <- c(
      path_label_lines(x@paths, em),
      path_label_lines(x@variances, em),
      path_label_lines(x@covariances, em)
    )
    l <- Filter(\(o) o$size[1] > 0, l)
    pairs <- utils::combn(length(l), 2)
    sum(apply(pairs, 2, \(k) {
      a <- l[[k[1]]]
      b <- l[[k[2]]]
      all(abs(a$center - b$center) < 0.95 * (a$size + b$size) / 2)
    }))
  }
  x <- ob_path_diagram(fit)
  expect_equal(overlaps(x), 0)
  # the label of a slope that is the same in every group can slide, too: in
  # the middle, it would cover the variance of a random effect
  expect_equal(
    x@paths["y ~ x2"]@label@position,
    x@recipes[["y ~ x2"]]$args$label@position
  )
  crowded <- x
  crowded@recipes[["y ~ x2"]]$label_settings$position <- 0.5
  expect_gt(overlaps(path_rebuild(crowded, "y ~ x2")), 0)
  # and when a variable moves
  expect_equal(overlaps(place(x, "w", from = "1_2", where = "right", sep = 1)), 0)
})

test_that("check_diagram() finds no problems in a multilevel diagram", {
  skip_on_cran()
  expect_equal(nrow(check_diagram(ggdiagram(font_size = 12) + dg, width = 9, height = 6.5)), 0)
})

test_that("models and arguments that cannot be drawn give clear errors", {
  skip_on_cran()
  expect_error(ob_path_diagram(fit, estimates = "std"), "no standardized")
  expect_error(ob_path_diagram(fit, direction = "up"), "direction")
  two <- lme4::lmer(y ~ x1 + (1 | school) + (0 + x1 | school), d)
  expect_error(ob_path_diagram(two), "one set of random effects")
  binary <- suppressMessages(lme4::glmer((y > 0) ~ x2 + (1 | school), d, family = binomial))
  expect_error(ob_path_diagram(binary), "linear multilevel models")
})
