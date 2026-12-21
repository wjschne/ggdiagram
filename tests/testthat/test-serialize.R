test_that("strip_srcref removes source references from functions and classes", {
  f <- eval(parse(
    text = "function(x) {\n  g <- function(y) y + 1\n  g(x)\n}",
    keep.source = TRUE
  ))
  attr(f, "extra") <- list(h = f)
  expect_false(is.null(attr(f, "srcref")))
  s <- strip_srcref(f)
  expect_null(attr(s, "srcref"))
  expect_null(attr(body(s), "srcref"))
  expect_null(attr(attr(s, "extra")$h, "srcref"))
  expect_false(any(grepl("srcref", capture.output(str(as.list(body(s)))))))
  expect_equal(s(1), 2)
})

test_that("plot layers do not capture calling frames", {
  g <- ggdiagram() + ob_rectangle(ob_point(0, 3), 2, 1, label = "A")
  for (l in g@layers) {
    for (q in l$mapping) {
      expect_identical(rlang::quo_get_env(q), baseenv())
    }
  }
  # a labeled shape plot should serialize to a few MB at most. Installed
  # with source kept (e.g., R_KEEP_PKG_SOURCE=yes, as in the GitHub check),
  # source references of S7 methods make it hundreds of MB, which would hide
  # captured frames, so the size is checked only without them.
  skip_if(
    !is.null(attr(ggdiagram:::path_layout, "srcref")),
    "ggdiagram is installed with source references"
  )
  size <- length(serialize(g, NULL))
  # on failure, name the parts of the plot that are large
  parts <- vapply(
    S7::prop_names(g),
    \(nm) as.double(length(serialize(S7::prop(g, nm), NULL))),
    numeric(1)
  )
  big <- sort(parts[parts > 1e6], decreasing = TRUE)
  expect_lt(
    size,
    2e7,
    label = paste0(
      "plot size (large parts: ",
      paste0(names(big), " ", round(big / 1e6), " MB", collapse = ", "),
      ")"
    )
  )
})
