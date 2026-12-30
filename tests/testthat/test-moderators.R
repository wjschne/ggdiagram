# Moderator arrows ----

arrow <- \(dg, id) path_connector_object(dg, id)
end_of <- \(o) c(o@p2@x, o@p2@y)
on_path <- function(dg, id, path, at = 0.6) {
  p <- arrow(dg, path)@midpoint(at)
  expect_equal(end_of(arrow(dg, id)), c(p@x, p@y), tolerance = 1e-6)
}
recipe_ids <- \(dg) names(dg@recipes)

simple <- "y ~ x + w + x:w"

test_that("the second variable of a product moderates the path of the first", {
  skip_if_not_installed("lavaan")
  pt <- path_partable(simple)
  m <- path_moderations(pt)
  expect_equal(m[c("y", "w", "x", "product")], data.frame(y = "y", w = "w", x = "x", product = "x:w"))
  m <- path_moderations(path_partable("y ~ x + w + w:x"))
  expect_equal(c(m$w, m$x), c("x", "w"))
  m <- path_moderations(pt, "x")
  expect_equal(c(m$w, m$x), c("x", "w"))
  expect_equal(nrow(path_moderations(pt, FALSE)), 0)
})

test_that("products that are not moderation stay variables", {
  skip_if_not_installed("lavaan")
  n <- \(m) nrow(path_moderations(path_partable(m)))
  expect_equal(n("y ~ x + w + z + x:w:z"), 0)
  # x does not predict y
  expect_equal(n("y ~ w + x:w\nz ~ x"), 0)
  # x predicts only one of the outcomes of the product
  expect_equal(n("y ~ x + w + x:w\nz ~ x:w"), 0)
  expect_equal(n("y ~ x + w"), 0)
  expect_equal(n("y ~ x + w + x:w\nz ~ x + x:w"), 2)
})

test_that("`moderators` is checked", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  expect_error(ob_path_diagram(simple, moderators = "q"), "must name variables")
  expect_error(ob_path_diagram("y ~ x", moderators = "x"), "no such products")
  expect_error(ob_path_diagram(simple, moderators = NA), "must be")
  expect_error(ob_path_diagram(simple, moderators = 1), "must be")
})

test_that("a moderator's arrow ends on its path", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram(simple, residuals = "none")
  expect_setequal(recipe_ids(dg), c("y ~ x", "y ~ w", "y ~ x:w"))
  expect_setequal(dg@observed@id, c("x", "w", "y"))
  on_path(dg, "y ~ x:w", "y ~ x")
  # w is outside the paths
  y <- dg@layout$y[match(c("x", "w", "y"), dg@layout$id)]
  expect_gt(abs(y[2]), max(abs(y[-2])) + 2)
  expect_equal(dg@variables$role[dg@variables$id == "w"], "predictor")
  # every parameter is still in the data
  expect_true("x:w" %in% dg@data$rhs)

  # after x is moved
  moved <- nudge(dg, y = -3, id = "x")
  on_path(moved, "y ~ x:w", "y ~ x")
  expect_false(isTRUE(all.equal(end_of(arrow(moved, "y ~ x:w")), end_of(arrow(dg, "y ~ x:w")))))
  # after its path is bent, and at another place on it
  bent <- restyle(dg, "y ~ x", arc_bend = 0.4)
  on_path(bent, "y ~ x:w", "y ~ x")
  on_path(restyle(dg, "y ~ x:w", to_position = 0.2), "y ~ x:w", "y ~ x", 0.2)
})

test_that("`moderators = FALSE` draws the product as a variable", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram(simple, moderators = FALSE)
  expect_true(all(c("x:w", "w") %in% dg@observed@id))
  expect_true("x:w ~~ x:w" %in% recipe_ids(dg))
})

test_that("moderators' arrows are chosen, restyled, and omitted", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram(simple, residuals = "none")
  expect_equal(arrow(restyle(dg, "moderations", color = "red"), "y ~ x:w")@color, "red")
  red <- restyle(dg, paths_from("w"), color = "red")
  expect_equal(arrow(red, "y ~ x:w")@color, "red")
  expect_equal(arrow(red, "y ~ w")@color, "red")
  expect_false("red" %in% arrow(restyle(dg, paths_to("y"), color = "red"), "y ~ x:w")@color)
  # a conceptual diagram
  expect_setequal(recipe_ids(omit(dg, "y ~ w")), c("y ~ x", "y ~ x:w"))
  # an arrow goes with the path that it ends on
  expect_setequal(recipe_ids(omit(dg, "y ~ x")), "y ~ w")
  # labels of paths are aligned without it
  expect_no_error(align_labels(dg))
  expect_error(align_labels(dg, "y ~ x:w"), "must choose paths")
})

test_that("labels of moderated paths and of arrows have the estimates", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("y ~ 2*x + 3*w + 4*x:w", residuals = "none")
  text <- \(id) arrow(dg, id)@label@label
  expect_equal(c(text("y ~ x"), text("y ~ w"), text("y ~ x:w")), c("2", "3", "4"))
  # the label of the path is before the arrow's end
  expect_lt(arrow(dg, "y ~ x")@label@center@x, end_of(arrow(dg, "y ~ x:w"))[1] - 0.5)
})

test_that("several moderators of a path are spread along it", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("y ~ x + w + z + x:w + x:z", residuals = "none")
  on_path(dg, "y ~ x:w", "y ~ x", 0.5)
  on_path(dg, "y ~ x:z", "y ~ x", 0.7)
  # on either side
  y <- dg@layout$y[match(c("w", "x", "z"), dg@layout$id)]
  expect_lt((y[1] - y[2]) * (y[3] - y[2]), 0)
})

test_that("a moderator of both stages of a mediation has a clear side", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("m ~ x + w + x:w\ny ~ m + w + m:w + x", moderators = TRUE)
  on_path(dg, "m ~ x:w", "m ~ x")
  on_path(dg, "y ~ m:w", "y ~ m")
  side <- \(y) sign(y - dg@layout$y[dg@layout$id == "m"])
  w <- side(dg@layout$y[dg@layout$id == "w"])
  # the residual of m, and the path from x to y, are on the other side
  expect_equal(side(arrow(dg, "m ~~ m")@midpoint(0.5)@y), -w)
  expect_equal(side(arrow(dg, "y ~ x")@midpoint(0.5)@y), -w)
  expect_equal(nrow(check_diagram(ggdiagram(font_size = 13) + dg, width = 7, height = 5)), 0)
})

test_that("a moderator that is predicted has room for its arrow", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("w ~ z\ny ~ x + w + x:w", residuals = "none")
  on_path(dg, "y ~ x:w", "y ~ x")
  expect_gt(arrow(dg, "y ~ x:w")@distance, 1.5)
})

test_that("factors can be moderated and can moderate", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  factors <- "F1 =~ a1 + a2\nF2 =~ b1 + b2\nF3 =~ c1 + c2\n"
  dg <- ob_path_diagram(paste0(factors, "F2 ~ F1 + w + F1:w\nF3 ~ F2"))
  on_path(dg, "F2 ~ F1:w", "F2 ~ F1")
  expect_false("F1:w" %in% dg@observed@id)
  dg <- ob_path_diagram(paste0(factors, "F3 ~ F1 + F2 + F1:F2"))
  on_path(dg, "F3 ~ F1:F2", "F3 ~ F1")
  # the variance of F2 is beside the arrow
  expect_equal(dg@outward$F2, 135)
})

test_that("shares of variance count products that have no node", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("y ~ .5*x + .3*w + .4*x:w\ny ~~ .5*y\nx ~~ 1*x\nw ~~ 1*w\nx:w ~~ 1*x:w")
  s <- show_variance(dg)@shares
  expect_equal(s$share[s$part == "explained"], 0.5)
  s <- show_variance(dg, "origin")
  expect_equal(s@shares$share[s@shares$source %in% "x:w"], 0.16)
  expect_no_error(ggplot2::ggplot_build(ggdiagram() + s))
})

test_that("multilevel models do not take `moderators`", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  expect_error(ob_path_diagram(fit, moderators = FALSE), "multilevel")
})

# connect() with lines ----

test_that("connect() ends on a line at a position", {
  skip_on_cran()
  a <- ob_circle(ob_point(0, 3))
  s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
  expect_equal(end_of(connect(a, s)), c(2, 0))
  expect_equal(end_of(connect(a, s, to_position = 0)), c(0, 0))
  # one for each position, or for each line
  expect_equal(connect(a, s, to_position = c(0.25, 0.75))@p2@x, c(1, 3))
  two <- bind(c(s, ob_segment(ob_point(0, -1), ob_point(8, -1))))
  expect_equal(connect(a, two)@p2@x, c(2, 4))
  expect_equal(connect(s, a, from_position = 0.5)@p1@x, 2)
  arc <- ob_arc(radius = 2, end = 90)
  expect_equal(end_of(connect(a, arc, to_position = 0)), c(2, 0))
  # without a position, an arc is met as before
  expect_equal(end_of(connect(a, arc)), c(0, 2))
  curve <- connect(a, ob_circle(ob_point(6, 3)), from_offset = "north", to_offset = "north")
  p <- curve@midpoint(0.5)
  expect_equal(end_of(connect(ob_point(3, 0), curve)), c(p@x, p@y))
  # other kinds of connectors
  expect_true(S7::S7_inherits(connect(a, s, arc_bend = 0.3), ob_arc))
  expect_true(S7::S7_inherits(connect(a, s, route = "hv"), ob_path))
})

test_that("connect() explains positions that it cannot use", {
  skip_on_cran()
  a <- ob_circle(ob_point(0, 3))
  s <- ob_segment(ob_point(0, 0), ob_point(4, 0))
  expect_error(connect(a, ob_circle(), to_position = 0.5), "place along a line")
  expect_error(connect(ob_point(0, 0), ob_point(1, 1), from_position = 0.5), "place along a line")
  expect_error(connect(a, s, to_position = 2), "from 0")
  expect_error(connect(a, s, to_position = "end"), "from 0")
  two <- bind(c(s, s))
  expect_error(connect(a, two, to_position = c(0.1, 0.2, 0.3)), "one for each")
})
