reading <- "
reading_decoding ~ .6 * phonemic_awareness
word_fluency ~ .2 * phonemic_awareness + .5 * reading_decoding
sentence_fluency ~ .5 * word_fluency + .2 * reading_decoding
reading_comprehension ~ .5 * sentence_fluency + .3 * word_fluency
reading_recall ~ .5 * reading_comprehension + .2 * sentence_fluency
"
# v1 -> v2 -> ... -> vn
chain <- \(n, ...) paste(c(paste0("v", 2:n, " ~ v", 2:n - 1), ...), collapse = "\n")
is_stairs <- \(m, ...) length(unique(round(ob_path_diagram(m, ...)@layout$y, 6))) > 1

test_that("a long chain goes right, down, right (#11)", {
  skip_on_cran()
  lay <- ob_path_diagram(chain(5))@layout
  expect_equal(diff(lay$x) > 0, c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(diff(lay$y) < 0, c(FALSE, TRUE, FALSE, TRUE))
  # centered, and as far apart both ways, because the nodes are square
  expect_equal(mean(range(lay$x)), 0)
  expect_equal(abs(diff(lay$x))[1], abs(diff(lay$y))[2])
})

test_that("other models keep their layout", {
  skip_on_cran()
  expect_false(is_stairs(chain(4)))
  expect_false(is_stairs(chain(5), direction = "right"))
  # a path that skips two variables, a covariance, and two in a layer
  expect_false(is_stairs(chain(5, "v5 ~ v2")))
  expect_false(is_stairs(chain(5, "v2 ~~ v4")))
  expect_false(path_is_chain(path_partable(chain(5, "v3 ~ w"))))
  expect_true(is_stairs(chain(5, "v5 ~ v3")))
})

test_that("names and labels fit on the page (#11)", {
  skip_on_cran()
  problems <- \(...) {
    p <- ggdiagram() + ob_path_diagram(reading, ...)
    as.data.frame(check_diagram(p, width = 7, height = 6.5))$problem
  }
  expect_length(problems(residuals = "none"), 0)
  expect_length(problems(residuals = "variance"), 0)
  expect_length(problems(residuals = "error"), 0)
})

test_that("nodes and distances that are given are kept", {
  skip_on_cran()
  dg <- ob_path_diagram(reading)
  expect_gt(dg@observed@a[1], 1)
  dg <- ob_path_diagram(reading, observed = redefault(ob_observed, a = 1.2), layer_sep = 3)
  expect_equal(unique(dg@observed@a), 1.2)
  expect_equal(diff(dg@layout$x)[1], 5.4)
  # residuals are where there are no paths, and none make it wider
  expect_equal(unlist(dg@outward, use.names = FALSE), c(90, 90, 270, 90, 270, 270))
})

test_that("a staircase can be changed", {
  skip_on_cran()
  dg <- ob_path_diagram(chain(5))
  moved <- place(dg, "v5", from = "v4", where = "right", sep = 2)
  expect_equal(moved@observed["v5"]@center@y, moved@observed["v4"]@center@y)
  expect_no_error(ggdiagram() + omit(dg, "v3 ~ v2"))
})
