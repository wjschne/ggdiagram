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

test_that("the signatures of methods hold small copies of classes", {
  sizes <- numeric(0)
  visit <- function(env) {
    for (nm in ls(env)) {
      m <- get(nm, envir = env, inherits = FALSE)
      if (is.environment(m)) {
        visit(m)
      } else {
        for (cl in attr(m, "signature", exact = TRUE)) {
          if (inherits(cl, "S7_class")) {
            sizes <<- c(sizes, length(attr(cl, "properties", exact = TRUE)))
          }
        }
      }
    }
  }
  visit(attr(intersection, "methods", exact = TRUE))
  expect_gt(length(sizes), 100)
  expect_true(all(sizes == 0))
  # the classes themselves keep their properties
  expect_true("radius" %in% names(ob_circle@properties))
})

test_that("methods with small signatures print and are found", {
  m <- S7::method(intersection, list(ob_arc, ob_circle))
  expect_output(
    print(m),
    "method(intersection, list(ggdiagram::ob_arc, ggdiagram::ob_circle))",
    fixed = TRUE
  )
  expect_output(print(intersection), "ggdiagram::ob_circle", fixed = TRUE)
  # a subclass uses the method of its parent
  kid <- S7::new_class("kid", ob_circle)
  p <- intersection(kid(radius = 2), ob_line(slope = 0, intercept = 0))
  expect_equal(sort(p@x), c(-2, 2))
  # methods can be added for a new class
  inter <- intersection
  methods <- attr(intersection, "methods", exact = TRUE)
  before <- ls(methods)
  mine <- S7::new_class("mine", properties = list(r = S7::class_numeric))
  S7::method(inter, list(mine, ob_circle)) <- function(x, y, ...) "own"
  withr::defer(rm(list = setdiff(ls(methods), before), envir = methods))
  expect_identical(inter(mine(r = 1), ob_circle()), "own")
})

test_that("a source file that cannot be read does not stop the package from loading", {
  sf <- structure(new.env(parent = emptyenv()), class = c("srcfilecopy", "srcfile"))
  # (the promise's environment would be written with it)
  database <- new.env()
  database$large <- stats::runif(1e5)
  delayedAssign("lines", stop("cannot open file"), eval.env = database, assign.env = sf)
  f <- eval(parse(text = "function(x) x", keep.source = TRUE))
  ref <- attr(f, "srcref")
  attr(ref, "srcfile") <- sf
  attr(f, "srcref") <- ref
  ns <- new.env()
  ns$path_layout <- f
  expect_gt(length(serialize(sf, NULL)), 5e5)
  expect_true(force_srcfile_bindings(ns))
  expect_lt(length(serialize(sf, NULL)), 1e4)
})
