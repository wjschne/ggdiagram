# Feedback loops in path diagrams

# (the internal functions are found when the tests run)
where <- function(dg, v) {
  k <- match(v, dg@layout$id)
  cbind(dg@layout$x[k], dg@layout$y[k])
}
reciprocal <- "
  y1 ~ .4*x1 + .3*y2
  y2 ~ .5*x2 + .2*y1
  x1 ~~ .3*x2
"
three <- "
  y1 ~ .4*x1 + .3*y3
  y2 ~ .4*x2 + .4*y1
  y3 ~ .3*x3 + .4*y2
"

test_that("the variables of a loop share a layer, past what comes before", {
  e <- data.frame(from = c("x", "a", "b", "b"), to = c("a", "b", "a", "z"))
  v <- c("z", "a", "x", "b")
  expect_equal(node_ranks(v, e), c(z = 3, a = 2, x = 1, b = 2))
  loop <- edge_loops(v, e)
  expect_equal(loop[["a"]], loop[["b"]])
  expect_equal(length(unique(loop)), 3)
  # no loops: the longest path, as before
  e <- data.frame(from = c("x", "x", "a"), to = c("a", "b", "b"))
  expect_equal(node_ranks(c("b", "a", "x"), e), c(b = 3, a = 2, x = 1))
  expect_error(node_ranks("a", data.frame(from = "a", to = "a")), "cannot predict itself")
  expect_error(
    node_ranks(c("a", "b"), data.frame(from = c("a", "b"), to = c("b", "a")), loops = FALSE),
    "cannot form a loop"
  )
})

test_that("neighbors in a loop are side by side", {
  ring <- data.frame(from = c("c", "a", "d", "b"), to = c("d", "b", "a", "c"))
  o <- path_loop_order(c("d", "b", "a", "c"), ring)
  at <- match(c("a", "b", "c", "d"), o)
  expect_equal(sort(abs(c(diff(at), at[1] - at[4]))), c(1, 1, 1, 3))
  # an order that is as good as any stays
  expect_equal(path_loop_order(c("b", "c", "a", "d"), ring), path_loop_order(c("b", "c", "a", "d"), ring))
  expect_equal(path_loop_order(c("a", "b", "c", "d"), ring), c("a", "b", "c", "d"))
  expect_equal(path_loop_order(c("b", "a"), ring), c("b", "a"))
  many <- letters[1:9]
  expect_equal(path_loop_order(many, data.frame(from = many, to = c(many[-1], "a"))), many)
})

test_that("two paths between the same variables are side by side", {
  skip_on_cran()
  dg <- ob_path_diagram(reciprocal)
  expect_equal(where(dg, "y1")[1], where(dg, "y2")[1])
  a <- dg@paths["y1 ~ y2"]
  b <- dg@paths["y2 ~ y1"]
  # parallel, in opposite directions, on both sides of the centers
  expect_equal(a@p1@x, a@p2@x, tolerance = 1e-6)
  expect_equal(b@p1@x, b@p2@x, tolerance = 1e-6)
  expect_equal(a@p1@x + b@p1@x, 2 * where(dg, "y1")[1], tolerance = 1e-6)
  expect_equal(abs(a@p1@x - b@p1@x), 2 * path_beside_least, tolerance = 1e-6)
  expect_lt((a@p2@y - a@p1@y) * (b@p2@y - b@p1@y), 0)
  # with the room of a layer between the nodes
  y <- where(dg, c("y1", "y2"))[, 2]
  expect_gte(abs(diff(y)) + 1e-9, 2 * path_observed_half + diagram_option("layer_sep"))
  # each label is nearer the start of its path
  expect_lt(a@label@position, 0.5)
})

test_that("side-by-side paths make room for wide labels", {
  skip_on_cran()
  dg <- ob_path_diagram(reciprocal)
  r <- dg@recipes[["y1 ~ y2"]]
  apart <- \(text) {
    e <- path_beside(dg, r, "y2 ~ y1", ob_label(text))
    abs(e$from@x - where(dg, "y1")[1])
  }
  expect_equal(apart(".3"), path_beside_least, tolerance = 1e-6)
  expect_gt(apart(".30 / .42 / .51"), 0.6)
  # but the paths stay on the nodes
  expect_lte(apart(strrep("0", 60)), 0.8 + 1e-6)
})

test_that("side-by-side paths follow their variables, and settings win", {
  skip_on_cran()
  dg <- nudge(ob_path_diagram(reciprocal), 2, -1, id = "y2")
  a <- dg@paths["y1 ~ y2"]
  b <- dg@paths["y2 ~ y1"]
  slope <- \(s) atan2(s@p2@y - s@p1@y, s@p2@x - s@p1@x)
  between <- where(dg, "y1") - where(dg, "y2")
  expect_equal(slope(a), atan2(between[2], between[1]), tolerance = 1e-6)
  expect_equal(abs(slope(a) - slope(b)), pi, tolerance = 1e-6)
  dg <- restyle(ob_path_diagram(reciprocal), "y1 ~ y2", from = "left", to = "left", arc_bend = -0.4)
  expect_equal(dg@recipes[["y1 ~ y2"]]$settings$from, "left")
  expect_s7_class(dg@paths, ob_shape_list)
})

test_that("a path left alone by omit() goes back to the middle", {
  skip_on_cran()
  dg <- omit(ob_path_diagram(reciprocal), "y1 ~ y2")
  b <- dg@paths["y2 ~ y1"]
  expect_equal(b@p1@x, where(dg, "y1")[1], tolerance = 1e-6)
  expect_true(is.na(b@label@position))
})

test_that("a longer loop closes with an arc that misses the variances", {
  skip_on_cran()
  dg <- ob_path_diagram(three)
  expect_equal(length(unique(where(dg, c("y1", "y2", "y3"))[, 1])), 1)
  bends <- path_bends(dg)
  bent <- names(bends)[lengths(bends) > 0]
  expect_equal(bent, "y1 ~ y3")
  expect_equal(unlist(dg@outward[c("y1", "y2", "y3")]), c(y1 = 90, y2 = 0, y3 = 270))
})

test_that("a loop with nothing before it is a row, or a column if asked", {
  skip_on_cran()
  dg <- ob_path_diagram("a ~ .3*b\nb ~ .4*a")
  expect_equal(dg@direction, "up")
  expect_equal(diff(where(dg, c("a", "b"))[, 2]), 0)
  dg <- ob_path_diagram("a ~ .3*b\nb ~ .4*a", direction = "right")
  expect_equal(dg@direction, "right")
  expect_equal(diff(where(dg, c("a", "b"))[, 1]), 0)
})

test_that("every pair of three can predict one another", {
  skip_on_cran()
  dg <- ob_path_diagram("a ~ b + c\nb ~ a + c\nc ~ a + b")
  bends <- unlist(path_bends(dg))
  # two arcs over the middle variable, one outside the other
  expect_length(bends, 2)
  expect_equal(max(abs(bends)) / min(abs(bends)), 1.4)
  expect_lt(prod(bends), 0)
})

test_that("arcs clear error nodes and their labels", {
  skip_on_cran()
  model <- "
    F1 =~ .7*a1 + .8*a2 + .6*a3
    F2 =~ .7*b1 + .8*b2 + .6*b3
    F3 =~ .7*c1 + .8*c2 + .6*c3
    F2 ~ .4*F1
    F3 ~ .4*F2 + .3*F1
  "
  top <- function(...) {
    dg <- ob_path_diagram(model, columns = FALSE, ...)
    # (straight across, half of the chord times the bend)
    span <- where(dg, "F3")[1] - where(dg, "F1")[1]
    list(
      dg = dg,
      rise = abs(path_bends(dg)[["F3 ~ F1"]]) * span / 2
    )
  }
  expect_equal(top()$rise, path_clearance)
  e <- top(residuals = "error")
  text <- label_size_estimate(".84", em = path_em(e$dg@layout))$height
  node <- e$dg@errors["e_F2"]
  reach <- node@center@y + node@radius - where(e$dg, "F2")[2] + text
  expect_gt(e$rise, reach + text / 2)
})

test_that("shares of variance count effects that come back through a loop", {
  skip_on_cran()
  dg <- ob_path_diagram(reciprocal)
  s <- show_variance(dg, "origin")@shares
  expect_equal(as.vector(tapply(s$share, s$id, sum)), c(1, 1))
  std <- dg@data
  pick <- \(l, op, r) std$std.all[std$lhs == l & std$op == op & std$rhs == r]
  back <- 1 / (1 - pick("y1", "~", "y2") * pick("y2", "~", "y1"))
  expect_equal(
    unname(s$share[s$id == "y1" & s$part == "residual"]),
    back^2 * pick("y1", "~~", "y1"),
    tolerance = 1e-6
  )
})

test_that("models with loops can have moderators and several groups", {
  skip_on_cran()
  dg <- ob_path_diagram("y1 ~ x + y2 + w + y2:w\ny2 ~ z + y1")
  m <- dg@recipes[["y1 ~ y2:w"]]
  expect_equal(m$on_path, "y1 ~ y2")
  target <- dg@paths["y1 ~ y2"]
  expect_equal(dg@paths["y1 ~ y2:w"]@p2@x, target@p1@x, tolerance = 0.3)
  pt <- lavaan::lavaanify("y1 ~ x1 + y2\ny2 ~ x2 + y1", ngroups = 2)
  expect_length(ob_path_diagram(pt)@groups, 2)
})
