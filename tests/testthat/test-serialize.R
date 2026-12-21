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
  # a labeled shape plot should serialize to a few MB at most, also when
  # ggdiagram is installed with source kept (e.g., R_KEEP_PKG_SOURCE=yes, as
  # in the GitHub check), where it was hundreds of MB before
  # force_srcfile_bindings()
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

test_that("force_srcfile_bindings() forces the promises of source files", {
  # A source file environment whose binding is an unforced promise, as in a
  # lazy-loaded install with source kept: serializing it writes the
  # promise's environment too.
  big <- new.env()
  assign("payload", stats::runif(2e5), envir = big)
  original <- structure(new.env(parent = emptyenv()),
                        class = c("srcfilecopy", "srcfile"))
  delayedAssign("lines", "f <- function() 1", eval.env = big,
                assign.env = original)
  alias <- structure(new.env(parent = emptyenv()),
                     class = c("srcfilealias", "srcfile"))
  assign("original", original, envir = alias)
  f <- function() 1
  environment(f) <- baseenv()
  attr(f, "srcref") <- structure(c(1L, 1L, 1L, 18L, 1L, 18L, 1L, 1L),
                                 srcfile = alias, class = "srcref")
  ns <- new.env()
  assign("path_layout", f, envir = ns)
  expect_gt(length(serialize(f, NULL)), 1e6)
  expect_true(force_srcfile_bindings(ns))
  expect_lt(length(serialize(f, NULL)), 1e5)
  expect_identical(get("lines", envir = original), "f <- function() 1")
  # without source references, nothing is done
  ns2 <- new.env()
  assign("path_layout", function() 1, envir = ns2)
  attr(ns2$path_layout, "srcref") <- NULL
  expect_false(force_srcfile_bindings(ns2))
})
