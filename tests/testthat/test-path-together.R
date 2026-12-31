# Parts of path diagrams that are made together, or from plain numbers, must be
# what they would be if they were made one at a time.
model <- "F =~ .5*a + .6*b + .7*c
  y ~ .3*F"

test_that("straight paths made together are what each would be alone", {
  skip_on_cran()
  diagram <- \(...) ob_path_diagram(model, residuals = "error", ...)
  made <- 0
  together <- path_make_together
  counted <- \(...) {
    out <- together(...)
    made <<- made + length(out)
    out
  }
  red <- redefault(connect, color = "red", linewidth = 1)
  now <- now_red <- NULL
  local({
    local_mocked_bindings(path_make_together = counted)
    now <<- diagram()
    now_red <<- diagram(path = red)
    expect_equal(made, 16)
    # a function of the user's may not take several
    diagram(path = \(...) connect(...))
    expect_equal(made, 16)
  })
  local_mocked_bindings(path_make_together = \(...) list())
  expect_identical(now@paths, diagram()@paths)
  expect_identical(now_red@paths, diagram(path = red)@paths)
})

test_that("a maker with settings of its own is used one path at a time", {
  expect_true(path_connects_only(connect))
  expect_true(path_connects_only(redefault(connect, color = "red")))
  expect_false(path_connects_only(redefault(connect, arc_bend = 0.2)))
  expect_false(path_connects_only(redefault(connect, color = c("red", "blue"))))
  expect_false(path_connects_only(\(...) connect(...)))
})

test_that("error nodes placed together are where each would be alone", {
  skip_on_cran()
  now <- ob_path_diagram(model, residuals = "error")
  local_mocked_bindings(
    path_put_errors = \(errors, from, where, sep, spacing = NULL) {
      bind_or_null(Map(\(e, f, w) path_put_error(e, f, w, sep, spacing), errors, from, unname(where)))
    }
  )
  expect_identical(now@errors, ob_path_diagram(model, residuals = "error")@errors)
})

test_that("labels of error nodes made together are what each would be alone", {
  skip_on_cran()
  now <- ob_path_diagram(model, residuals = "error")
  labels <- now@error_labels
  expect_equal(labels@length, 4)
  # with labels there already, each is made again on its own
  now@error_labels <- labels[1]
  expect_identical(path_error_labels(now)[2:4], labels[2:4])
  expect_length(labels@position, 4)
})

test_that("an arc crosses a circle where intersection() says", {
  skip_on_cran()
  from <- ob_point(0, 0)
  for (bend in c(-0.9, -0.2, 0.3, 1)) {
    arc <- connect(from, ob_point(4, 1), arc_bend = bend)
    circle <- ob_circle(from, radius = 1.2)
    fast <- cross1arc1circle(arc, circle)
    slow <- intersection(arc, circle)
    expect_identical(c(fast@x, fast@y), c(slow@x, slow@y))
  }
  # none, and two
  expect_null(cross1arc1circle(arc, ob_circle(from, radius = 100)))
  expect_null(cross1arc1circle(arc, ob_circle(arc@midpoint(0.5), radius = 0.2)))
})

test_that("the HTML of a label is what gridtext makes", {
  for (text in c("a", "*x*<sub>1</sub>", "**b** & c", "")) {
    ours <- label_grob(text)
    theirs <- gridtext::richtext_grob(text)
    words <- \(g) vapply(label_words(g$children[[1]]), \(w) as.character(w$label), "")
    expect_identical(words(ours), words(theirs), label = text)
  }
  expect_identical(label_html(NA), label_html(""))
})
