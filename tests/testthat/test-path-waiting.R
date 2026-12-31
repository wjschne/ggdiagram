# After a move, connectors wait to be redrawn until they are read or drawn.
# Reading them after each step redraws them at once, as a diagram made
# without waiting would be, so the two must be the same.
is_waiting <- \(d) {
  waiting <- attr(d, "waiting", exact = TRUE)
  !is.null(waiting) && is.null(waiting$drawn)
}
all_parts <- function(d) {
  nms <- setdiff(S7::prop_names(d), c("makers", "groups"))
  out <- lapply(stats::setNames(nms, nms), \(p) S7::prop(d, p))
  c(out, list(groups = lapply(d@groups, all_parts)))
}
read_all <- function(d) {
  lapply(c(list(d), d@groups), \(g) g@paths)
  d
}
expect_same_when_read <- function(d, ...) {
  steps <- list(...)
  chained <- d
  read <- read_all(d)
  for (f in steps) {
    chained <- f(chained)
    read <- read_all(f(read))
  }
  expect_true(identical(
    serialize(all_parts(chained), NULL),
    serialize(all_parts(read), NULL)
  ))
}
mediation <- "
  m ~ .5*x
  y ~ .4*m + .2*x + .3*w
  x ~~ .3*w
"
two_factors <- "
  A =~ .8*a1 + .7*a2
  B =~ .8*b1 + .6*b2
  B ~ .5*A
"

test_that("moves wait, and are redrawn once when connectors are read", {
  skip_on_cran()
  d <- ob_path_diagram(mediation)
  expect_false(is_waiting(d))
  one <- nudge(d, y = 1, id = "m")
  expect_true(is_waiting(one))
  two <- place(one, "y", from = "m", where = "right", sep = 3)
  expect_true(is_waiting(two))
  # choosing variables and reading nodes and roles does not redraw
  expect_equal(two@variables$role[two@variables$id == "y"], "outcome")
  expect_true(is_waiting(two))
  before <- d@paths["m ~ x"]@p2
  after <- two@paths["m ~ x"]@p2
  expect_gt(after@y, before@y)
  expect_false(is_waiting(two))
  # the diagram it was made from still waits, and has only its own move
  expect_true(is_waiting(one))
  expect_equal(one@paths["m ~ x"]@p2, after)
  expect_false(isTRUE(all.equal(one@paths["y ~ m"]@p2@x, two@paths["y ~ m"]@p2@x)))
})

test_that("waiting gives the same diagram as redrawing at each step", {
  skip_on_cran()
  expect_same_when_read(
    ob_path_diagram(mediation),
    \(d) nudge(d, y = 1, id = "m"),
    \(d) place(d, "y", from = "m", where = "right", sep = 3),
    \(d) restyle(d, "y ~ m", color = "red"),
    \(d) nudge(d, x = 1, id = "w")
  )
  expect_same_when_read(
    ob_path_diagram(two_factors, residuals = "error"),
    \(d) arrange_indicators(d, where = c("left", "right")),
    \(d) restyle(d, "error nodes", sep = 1),
    \(d) nudge(d, y = 1, id = "B", with = "indicators")
  )
})

test_that("changes made with `@` between moves are kept", {
  skip_on_cran()
  expect_same_when_read(
    ob_path_diagram(mediation),
    \(d) nudge(d, y = 1, id = "m"),
    \(d) {
      d@paths["y ~ m"]@label@color <- "blue"
      d@observed@fill <- "gray90"
      d
    },
    \(d) nudge(d, y = 1, id = "x"),
    \(d) {
      d@observed["y"]@center <- ob_point(9, 2)
      d@variances@color <- "red"
      d
    },
    \(d) nudge(d, y = 1, id = "w")
  )
  d <- nudge(ob_path_diagram(mediation), y = 1, id = "m")
  d@paths["m ~ x"]@color <- "red"
  expect_false(is_waiting(d))
  expect_equal(nudge(d, y = 1, id = "x")@paths["m ~ x"]@color, "red")
})

test_that("diagrams of several groups and models wait, too", {
  skip_if_not_installed("lavaan")
  skip_on_cran()
  tables <- \(b) {
    data.frame(
      lhs = c("m", "y", "y", "x", "m", "y"),
      op = c("~", "~", "~", "~~", "~~", "~~"),
      rhs = c("x", "m", "x", "x", "m", "y"),
      est = c(.5, .3, b, 1, .75, .8),
      free = c(1, 2, if (b == 0) 0 else 3, 4, 5, 6)
    )
  }
  d <- ob_path_diagram(list(Full = tables(.2), Partial = tables(0)))
  moved <- nudge(d, y = 1, id = "m")
  expect_true(all(vapply(moved@groups, is_waiting, logical(1))))
  expect_same_when_read(
    d,
    \(d) nudge(d, y = 1, id = "m"),
    \(d) restyle(d, "missing", color = "red"),
    \(d) restyle(d, "y ~ m", color = "blue", group = "Full"),
    \(d) nudge(d, x = 1, id = "y")
  )
})

test_that("settings of connectors are checked at once", {
  skip_on_cran()
  d <- nudge(ob_path_diagram(mediation), y = 1, id = "m")
  expect_error(restyle(d, "y ~ m", to = "nowhere"))
  expect_warning(
    restyle(d, "covariances", lineweight = 2),
    class = "ggdiagram_unknown_style"
  )
  expect_false(is_waiting(restyle(d, "y ~ m", color = "red")))
})

test_that("diagrams whose nodes move with connectors do not wait", {
  skip_on_cran()
  d <- ob_path_diagram("y ~ .3*x + .2*w + .4*x:w")
  expect_false(is_waiting(nudge(d, y = 1, id = "w")))
  d <- ob_path_diagram("y ~ .3*x\ny ~ 2*1")
  expect_false(is_waiting(nudge(d, y = 1, id = "y")))
})
