test_that("ob_array(k = c(rows, columns)) lays shapes out in a grid", {
  skip_on_cran()
  g <- ob_array(ob_circle(radius = 0.5, label = "X"), k = c(2, 3), sep = 0.5)
  expect_equal(g@length, 6)
  expect_equal(g@id, c("r1c1", "r1c2", "r1c3", "r2c1", "r2c2", "r2c3"))
  expect_equal(g@center@x, rep(c(-1.5, 0, 1.5), 2))
  expect_equal(g@center@y, rep(c(0.75, -0.75), each = 3))
  expect_equal(g@label@label[2], subscript("X", "1,2"))
  expect_equal(g@label@center@xy, g@center@xy)
  # separate gaps between rows and between columns
  r <- ob_array(ob_rectangle(width = 2, height = 1), k = c(3, 2), sep = c(0.25, 1))
  expect_equal(unique(r@center@x), c(-1.5, 1.5))
  expect_equal(unique(round(r@center@y, 10)), c(1.25, 0, -1.25))
  # rows start 90 degrees clockwise from `where`
  s <- ob_array(ob_rectangle(width = 2, height = 1), k = c(2, 2), where = "south")
  expect_equal(s["r1c2"]@center@xy, ob_point(1.5, -1)@xy, ignore_attr = TRUE)
  expect_equal(s["r2c1"]@center@xy, ob_point(-1.5, 1)@xy, ignore_attr = TRUE)
  # anchor places the grid's bounding box
  a <- ob_array(ob_point(1, 1), k = c(2, 2), anchor = "southwest")
  expect_equal(a@xy, cbind(x = c(1, 2, 1, 2), y = c(2, 2, 1, 1)))
  # given ids are kept
  expect_equal(
    ob_array(ob_circle(), k = c(2, 2), id = c("a", "b", "c", "d"))@id,
    c("a", "b", "c", "d")
  )
  # one row or one column
  expect_equal(ob_array(ob_circle(), k = c(1, 3))@id, c("r1c1", "r1c2", "r1c3"))
  # a 1-D array is unchanged
  expect_equal(ob_array(ob_circle(), k = 3)@id, character(0))
})

test_that("grids work with every class ob_array() takes", {
  skip_on_cran()
  shapes <- list(
    ob_ellipse(a = 2, b = 1, label = "A"),
    ob_polygon(ob_point(c(0, 1, 0), c(0, 0, 1)), label = "B"),
    ob_ngon(n = 5, label = "C"),
    ob_intercept(label = "D"),
    ob_reuleaux(label = "E"),
    ob_label("F"),
    ob_point(1, 1),
    ob_observed()
  )
  for (x in shapes) {
    g <- ob_array(x, k = c(2, 2))
    expect_equal(g@length, 4)
    expect_equal(g@id, c("r1c1", "r1c2", "r2c1", "r2c2"))
    expect_true(S7::S7_inherits(g, S7::S7_class(x)))
    expect_true(S7::S7_inherits(g[2, 1], S7::S7_class(x)))
  }
})

test_that("x[i, j] picks cells out of a grid by row and column", {
  skip_on_cran()
  g <- ob_array(ob_circle(radius = 0.5), k = c(2, 3))
  expect_equal(g[2, 3]@id, "r2c3")
  expect_equal(g[2, 3]@center@xy, g["r2c3"]@center@xy)
  expect_equal(g[2, ]@id, c("r2c1", "r2c2", "r2c3"))
  expect_equal(g[, 1]@id, c("r1c1", "r2c1"))
  expect_equal(g[1:2, c(3, 1)]@id, c("r1c3", "r1c1", "r2c3", "r2c1"))
  # one index works as before
  expect_equal(g[4]@id, "r2c1")
  expect_equal(g["r1c2"]@id, "r1c2")
  # connectors take cells
  expect_no_error(connect_elbow(g[1, 1], g[2, 3]))
  expect_error(g[3, 1], "no cell \"r3c1\"")
  expect_error(g["a", 1], "must be row or column numbers")
  expect_error(ob_circle()[1, 1], "needs a grid made by")
})

test_that("ob_array() grids give clear errors", {
  expect_error(ob_array(ob_circle(), k = c(1, 1)), "at least 2 shapes")
  expect_error(ob_array(ob_circle(), k = c(2, 1.5)), "whole numbers")
  expect_error(ob_array(ob_circle(), k = 1:3), "one number, or two")
  expect_error(ob_array(ob_circle(), k = c(2, 2), sep = 1:3), "one number, or two")
})
