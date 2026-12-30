p_table <- function() {
  data.frame(
    lhs = c("F", "F", "y", "y", "y", "x", "F", "y"),
    op = c("=~", "=~", "~", "~", "~", "~~", "~~", "~~"),
    rhs = c("a", "b", "x", "w", "F", "w", "F", "y"),
    est = c(1, .7, .3, .1, .4, .2, 1, .5),
    std.all = c(.8, .7, .3, .1, .4, .2, 1, .5),
    pvalue = c(NA, .0001, .03, .40, .05, .20, .0001, .0001)
  )
}
grouped_p_table <- function() {
  data.frame(
    lhs = c("y", "y", "y"), op = c("~", "~", "~~"), rhs = c("x", "w", "y"),
    group = rep(c("men", "women"), each = 3),
    est = .3, std.all = .3,
    pvalue = c(.01, .60, .001, .30, .70, .001)
  )
}
# `quo` is a string, or an expression in q()
chosen <- \(dg, quo) path_select(dg, rlang::as_quosure(quo, globalenv()), nodes = TRUE)
q <- rlang::quo

test_that("paths are chosen by their p-values", {
  skip_on_cran()
  dg <- ob_path_diagram(p_table())
  # a fixed loading has no p-value, so it is in neither set, and p = .05 is
  # not significant, as with stars
  expect_setequal(chosen(dg, "significant"), c("F =~ b", "y ~ x"))
  expect_setequal(chosen(dg, "nonsignificant"), c("y ~ w", "y ~ F"))
  expect_setequal(chosen(dg, q(significant_paths())), chosen(dg, "significant"))
  expect_setequal(chosen(dg, q(nonsignificant_paths(.01))), c("y ~ x", "y ~ w", "y ~ F"))
  expect_setequal(chosen(dg, q(significant_paths(level = .06))), c("F =~ b", "y ~ x", "y ~ F"))
  # covariances only when asked for, however they are written
  cov <- setdiff(chosen(dg, q(nonsignificant_paths(covariances = TRUE))), chosen(dg, "nonsignificant"))
  expect_true(cov %in% c("x ~~ w", "w ~~ x"))
  # labels, and combinations
  expect_equal(
    chosen(dg, "nonsignificant labels"),
    chosen(dg, q(labels_of("nonsignificant")))
  )
  expect_true("a" %in% chosen(dg, q(c(nonsignificant_paths(), "a"))))
  # stars agree with the level
  starred <- ob_path_diagram(p_table(), signif = TRUE)
  has_star <- Filter(\(o) grepl("*", o@label@label, fixed = TRUE), part_objects(starred@paths))
  expect_setequal(vapply(has_star, \(o) o@id, ""), chosen(dg, "significant"))
})

test_that("nonsignificant paths are restyled and omitted", {
  skip_on_cran()
  dg <- ob_path_diagram(p_table())
  gray <- restyle(dg, "nonsignificant", color = "gray65")
  expect_equal(gray@paths["y ~ w"]@color, "gray65")
  expect_equal(gray@paths["y ~ x"]@color, dg@paths["y ~ x"]@color)
  cut <- omit(dg, "nonsignificant")
  expect_setequal(setdiff(names(dg@recipes), names(cut@recipes)), c("y ~ w", "y ~ F"))
  unlabeled <- omit(dg, "nonsignificant labels")
  expect_setequal(names(unlabeled@recipes), names(dg@recipes))
  expect_length(unlabeled@paths["y ~ w"]@label, 0)
  expect_equal(unlabeled@paths["y ~ x"]@label@label, ".30")
  # nothing is left to choose, which is not an error
  expect_equal(chosen(cut, "nonsignificant"), character(0))
  expect_setequal(names(restyle(cut, "nonsignificant", color = "red")@recipes), names(cut@recipes))
})

test_that("the arrow of a moderator is chosen by the p-value of its product", {
  skip_on_cran()
  pt <- data.frame(
    lhs = "y", op = "~", rhs = c("x", "w", "x:w"),
    est = c(.4, .2, .1), std.all = c(.4, .2, .1), pvalue = c(.001, .02, .3)
  )
  dg <- ob_path_diagram(pt)
  expect_equal(dg@recipes[["y ~ x:w"]]$role, "moderation")
  expect_equal(chosen(dg, "nonsignificant"), "y ~ x:w")
})

test_that("each group uses its own p-values", {
  skip_on_cran()
  dg <- ob_path_diagram(grouped_p_table())
  color <- \(d, id) d@paths[id]@color
  gray <- restyle(dg, "nonsignificant", color = "gray65")
  expect_false(color(gray@groups$men, "y ~ x") == "gray65")
  expect_equal(color(gray@groups$women, "y ~ x"), "gray65")
  expect_equal(color(gray@groups$men, "y ~ w"), "gray65")
  selected <- restyle(dg, nonsignificant_paths(), color = "gray65")
  expect_equal(color(selected@groups$women, "y ~ x"), "gray65")
  each <- restyle_each(dg, "nonsignificant", .x@id, color = "gray65")
  expect_false(color(each@groups$men, "y ~ x") == "gray65")
  expect_equal(color(each@groups$women, "y ~ x"), "gray65")
  # one group
  women <- restyle(dg, "nonsignificant", color = "gray65", group = "women")
  expect_false(color(women@groups$men, "y ~ w") == "gray65")
  expect_equal(color(women@groups$women, "y ~ x"), "gray65")
  # a path removed from one group can still be chosen in the other
  cut <- omit(dg, "nonsignificant")
  expect_true("y ~ x" %in% names(cut@groups$men@recipes))
  expect_false("y ~ x" %in% names(cut@groups$women@recipes))
  expect_false("y ~ w" %in% names(cut@recipes))
  red <- restyle(cut, "regressions", color = "red")
  expect_equal(color(red@groups$men, "y ~ x"), "red")
  # also when it is the first group that lost it
  pt <- grouped_p_table()
  pt$pvalue[c(1, 4)] <- c(.30, .01)
  red <- omit(ob_path_diagram(pt), "nonsignificant") |>
    restyle("regressions", color = "red")
  expect_false("y ~ x" %in% names(red@groups$men@recipes))
  expect_equal(color(red@groups$women, "y ~ x"), "red")
  # the tables are not kept for later diagrams, also after an error
  expect_error(restyle(dg, c("nonsignificant", "no such path"), color = "red"), "no such path")
  expect_null(path_known$tables)
  expect_null(path_known$base)
})

test_that("choosing by significance without p-values is an error", {
  skip_on_cran()
  dg <- ob_path_diagram("y ~ .3*x")
  expect_error(restyle(dg, "nonsignificant", color = "gray65"), "no p-values")
  expect_error(restyle(dg, c("y ~ x", "significant labels"), color = "gray65"), "no p-values")
  expect_error(omit(dg, "nonsignificant"), "no p-values")
  expect_error(omit(dg, nonsignificant_paths()), "no p-values")
  expect_error(restyle(dg, labels_of("significant"), color = "red"), "no p-values")
  combined <- ob_path_diagram(grouped_p_table(), groups = "combined")
  expect_error(restyle(combined, "nonsignificant", color = "gray65"), "no p-values")
  dg <- ob_path_diagram(p_table())
  for (bad in list(0, 1, 5, NA, "a", c(.05, .01))) {
    expect_error(restyle(dg, nonsignificant_paths(level = !!bad), color = "red"), "level")
  }
  expect_error(restyle(dg, significant_paths(covariances = NA), color = "red"), "covariances")
})

test_that("the selectors explain that they work in `id`", {
  expect_error(significant_paths(), "must be used in the")
  expect_error(nonsignificant_paths(), "must be used in the")
})
