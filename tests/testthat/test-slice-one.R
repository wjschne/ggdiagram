# One shape taken from an object (slice_one()) must be what a new object made
# from its row of `@tibble` would be.
expect_same_slices <- function(x, made = TRUE) {
  n <- x@length
  fast <- lapply(seq_len(n), \(i) slice_one(x, i))
  slow <- local({
    local_mocked_bindings(slice_one = \(x, i) NULL)
    lapply(seq_len(n), \(i) x[i])
  })
  used <- !vapply(fast, is.null, logical(1))
  if (made) expect_true(all(used))
  expect_identical(fast[used], slow[used])
  # and `[` gives the same, whichever way it takes
  expect_identical(lapply(seq_len(n), \(i) x[i]), slow)
}

test_that("one of several shapes is what a new one would be", {
  skip_on_cran()
  p <- ob_point(1:3, c(0, 2, 1))
  expect_same_slices(p)
  expect_same_slices(ob_point(1:3, 0, color = c("red", "blue", "gray"), size = 2, id = letters[1:3]))
  expect_same_slices(ob_polar(degree(c(0, 30, 90)), r = 2, color = "red"))
  expect_same_slices(ob_circle(p, radius = 1:3, label = letters[1:3], id = letters[1:3]))
  expect_same_slices(ob_circle(p, fill = c("red", "blue", "gray"), color = NA, linewidth = 1))
  expect_same_slices(ob_ellipse(p, a = 2, b = 1:3, label = letters[1:3]))
  expect_same_slices(ob_rectangle(p, width = 1:3, label = letters[1:3], fill = "gray"))
  expect_same_slices(ob_label(letters[1:3], center = p, color = c("red", "blue", "gray")))
  expect_same_slices(ob_segment(p, p + ob_point(1, 1), label = letters[1:3], id = letters[1:3]))
  expect_same_slices(ob_segment(p, p + ob_point(1, 1), linetype = 1:3, color = "red"))
  expect_same_slices(ob_arc(p, start = degree(0), end = degree(c(45, 90, 180)), label = letters[1:3]))
  expect_same_slices(ob_wedge(p, start = degree(10), end = degree(80), fill = "gray"))
})

test_that("one shape taken from an object with one is what a new one would be", {
  skip_on_cran()
  expect_same_slices(ob_point(1, 2))
  expect_same_slices(ob_circle(ob_point(1, 2), label = "a"))
  expect_same_slices(ob_rectangle(ob_point(1, 2), label = "a"))
  expect_same_slices(connect(ob_circle(), ob_circle(ob_point(4, 0)), label = "a"))
  expect_same_slices(connect(ob_circle(), ob_circle(ob_point(4, 0)), label = "a", arc_bend = 0.3))
})

test_that("shapes that a constructor would change are made anew", {
  skip_on_cran()
  p <- ob_point(1:3, 0)
  a_unset <- ob_circle(p, color = c("red", NA, "blue"))
  expect_null(slice_one(a_unset, 2))
  expect_same_slices(a_unset, made = FALSE)
  expect_same_slices(ob_label(c("a", "long one", "b"), center = p, same_width = TRUE), made = FALSE)
  expect_same_slices(ob_segment(p, p + ob_point(1, 1), label = letters[1:3], label_sloped = c(TRUE, FALSE, TRUE)), made = FALSE)
  expect_same_slices(ob_circle(p, label = c("a", NA, "c")), made = FALSE)
  for (sloped in list(TRUE, FALSE, c(TRUE, FALSE, TRUE))) {
    expect_same_slices(ob_arc(p, end = degree(90), label = letters[1:3], label_sloped = sloped), made = FALSE)
    expect_same_slices(ob_arc(p, end = degree(90), label = ob_label(letters[1:3], sloped = sloped)), made = FALSE)
  }
  expect_same_slices(ob_ngon(p, n = 5), made = FALSE)
  local({
    withr::local_options(ggdiagram.fill = "gray90")
    expect_same_slices(ob_circle(p), made = FALSE)
  })
})

test_that("only an index that picks one shape is taken the fast way", {
  p <- ob_circle(ob_point(1:3, 0), id = letters[1:3])
  expect_identical(p["b"], p[2])
  expect_identical(p[c(FALSE, TRUE, FALSE)], p[2])
  expect_null(slice_one(p, 1:2))
  expect_null(slice_one(p, -1))
  expect_null(slice_one(p, 4))
  expect_error(p[4])
  expect_equal(p[2:3]@length, 2)
  expect_equal(p[0]@length, 0)
})

test_that("the first point of a session gives no style to later ones", {
  kept <- .ggd_cache$template_ob_point
  withr::defer(assign("template_ob_point", kept, envir = .ggd_cache))
  rm("template_ob_point", envir = .ggd_cache)
  ob_point(0:2, 0, color = c("red", "blue", "gold"), size = 3, id = c("a", "b", "c"))
  # (makes the template)
  ob_point(1, 1)
  x <- ob_ellipse(ob_point(1:2, 0), a = 1:2)
  expect_equal(x[2]@center@size, numeric(0))
  expect_equal(x[2]@center@id, character(0))
  expect_equal(x[2]@center@x, 2)
})
