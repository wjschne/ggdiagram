test_that("options change the defaults of plots, and arguments beat them", {
  plain <- ggdiagram()
  withr::local_options(
    ggdiagram.font_family = "serif", ggdiagram.font_size = 20,
    ggdiagram.linewidth = 2, ggdiagram.point_size = 5
  )
  set <- attr(ggdiagram(), "geom_defaults")
  expect_equal(set$text, list(family = "serif", size = 20 / ggplot2::.pt))
  expect_equal(set$line$linewidth, 2)
  expect_equal(set$point$size, 5)
  given <- ggdiagram(font_family = "sans", font_size = 11, linewidth = 0.5, point_size = 1.5)
  expect_equal(attr(given, "geom_defaults"), attr(plain, "geom_defaults"))
})

test_that("paper is the background of a plot", {
  page <- \(p) page_color(ggplot2::complete_theme(p@theme))
  expect_equal(page(ggdiagram()), "white")
  expect_equal(page(ggdiagram(paper = "navy")), "navy")
  expect_equal(ggdiagram(paper = "navy")@theme$geom@paper, "navy")
  # with a theme that does not take `paper`
  wrapped <- \(...) ggplot2::theme_void(...)
  expect_equal(page(ggdiagram(paper = "navy", theme_function = wrapped)), "navy")
  expect_equal(ggdiagram(paper = "navy", theme_function = wrapped)@theme$geom@paper, "navy")
  # what is given in `...` comes last
  gold <- ggplot2::element_rect(fill = "gold")
  expect_equal(page(ggdiagram(paper = "navy", plot.background = gold)), "gold")
  withr::local_options(ggdiagram.paper = "#FFF2E8")
  expect_equal(page(ggdiagram()), "#FFF2E8")
  expect_equal(page(ggdiagram(paper = "navy")), "navy")
  expect_equal(page(ggdiagram(paper = NULL)), "white")
  expect_error(ggdiagram(paper = "no color"), "one color")
  expect_error(ggdiagram(paper = c("red", "blue")), "one color")
})

test_that("arrowheads are set by options and by functions alike", {
  s <- \(...) ob_segment(ob_point(0, 0), ob_point(1, 0), ...)
  first <- arrowhead()
  withr::local_options(ggdiagram.arrowhead = NULL, ggdiagram.arrowhead_length = NULL)
  wings <- ggarrow::arrow_head_wings(offset = 25)
  options(ggdiagram.arrowhead = wings, ggdiagram.arrowhead_length = 4)
  expect_equal(arrowhead()[[1]], wings)
  expect_equal(arrowhead_length(), 4)
  expect_equal(s()@arrowhead_length, 4)
  expect_equal(s(arrowhead_length = 9)@arrowhead_length, 9)
  expect_equal(connect(ob_circle(), ob_circle(ob_point(4, 0)))@arrow_head[[1]][[1]], wings)
  # the last one set is used
  old <- set_default_arrowhead_length(5)
  expect_equal(old, 4)
  expect_equal(getOption("ggdiagram.arrowhead_length"), 5)
  options(ggdiagram.arrowhead_length = 6)
  expect_equal(arrowhead_length(), 6)
  # the functions restore the package's defaults
  set_default_arrowhead_length()
  set_default_arrowhead()
  expect_equal(arrowhead_length(), 7)
  expect_identical(arrowhead(), first)
})

test_that("an option sets how path diagrams draw residuals", {
  model <- "f =~ .8*x1 + .7*x2 + .6*x3"
  greek <- ob_path_diagram(model, residuals = "lisrel")@errors@label@label
  plain <- ob_path_diagram(model)
  withr::local_options(ggdiagram.residuals = "lisrel")
  expect_equal(ob_path_diagram(model)@errors@label@label, greek)
  expect_equal(ob_path_diagram(model, residuals = "variance")@errors, plain@errors)
  withr::local_options(ggdiagram.residuals = residual_style("lisrel", name = "ed"))
  expect_equal(ob_path_diagram(model)@errors@label@label, c("E1", "E2", "E3"))
})

test_that("options that cannot be used are reported by name", {
  wrong <- list(
    font_family = 3, font_size = -1, linewidth = "a", point_size = c(1, 2),
    paper = "no color", arrowhead = "a", arrowhead_length = 0,
    shrink_arrowheads = NA, gradient_space = "cmyk", residuals = "eqs"
  )
  expect_setequal(names(wrong), names(diagram_options))
  for (n in names(wrong)) {
    option <- paste0("ggdiagram.", n)
    withr::with_options(
      stats::setNames(wrong[n], option),
      expect_error(diagram_option(n), option, fixed = TRUE)
    )
    withr::with_options(stats::setNames(list(NULL), option), {
      value <- diagram_option(n)
      if (!is.null(value)) expect_true(diagram_options[[n]]$check(value))
    })
  }
  withr::local_options(ggdiagram.font_size = -1)
  expect_error(ggdiagram(), "must be one positive number")
  expect_no_error(ggdiagram(font_size = 12))
})

test_that("the help page lists every option", {
  page <- test_path("..", "..", "R", "options.R")
  skip_if_not(file.exists(page))
  rows <- grep("^#' \\| `ggdiagram\\.", readLines(page), value = TRUE)
  expect_equal(sub("^#' \\| `ggdiagram\\.([a-z_]+)`.*", "\\1", rows), names(diagram_options))
})
