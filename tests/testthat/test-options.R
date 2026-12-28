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

# Settings and the guide ----

# choose_options(), with answers given in advance ("" for the rest)
answer_options <- function(answers, preview = FALSE, env = parent.frame()) {
  testthat::local_mocked_bindings(
    read_answer = function(prompt) {
      answer <- if (length(answers) > 0) answers[[1]] else ""
      answers <<- answers[-1]
      answer
    }
  )
  rlang::local_interactive(TRUE)
  withr::local_pdf(NULL)
  choose_options(preview = preview)
}

test_that("diagram_settings() lists the options and what is changed", {
  s <- diagram_settings()
  expect_equal(s$option, paste0("ggdiagram.", names(diagram_options)))
  expect_false(any(s$changed))
  expect_equal(s$value, s$default)
  withr::local_options(
    ggdiagram.font_size = 14,
    ggdiagram.linewidth = 0.5,
    ggdiagram.arrowhead = matrix(c(0, 1, 0, 1, 0, -1), 3),
    ggdiagram.arrowhead_length = grid::unit(3, "mm"),
    ggdiagram.residuals = residual_style("lisrel", name = "ed")
  )
  s <- diagram_settings()
  # an option set to its default is not changed
  expect_equal(
    s$option[s$changed],
    paste0("ggdiagram.", c("font_size", "arrowhead", "arrowhead_length", "residuals"))
  )
  expect_equal(s$value[s$changed], c("14", "(custom)", "grid::unit(3, \"mm\")", "(custom)"))
})

test_that("the choices of each option can be used, and one is its default", {
  for (n in names(diagram_options)) {
    about <- diagram_options[[n]]
    expect_true(rlang::is_string(about$about))
    expect_false(is.null(about$choices) && is.null(about$typed))
    values <- lapply(names(about$choices), eval_option)
    for (v in values) if (!is.null(v)) expect_true(about$check(v))
    # each choice is recognized when it is the value
    codes <- purrr::map_chr(values, \(v) option_code(n, v))
    expect_equal(codes, names(about$choices) %||% character(0))
    if (length(values) > 0) expect_true(option_code(n, about$default()) %in% codes)
  }
})

test_that("choose_options() gives the code for what is chosen", {
  answers <- c("2", "zz", "14", "", "", "'ivory'", "2", "", "", "", "lisrel", "4", "n")
  expect_output(code <- answer_options(answers), "10 of 10")
  expect_equal(
    code,
    paste(
      "options(",
      "  ggdiagram.font_family = \"serif\",",
      "  ggdiagram.font_size = 14,",
      "  ggdiagram.paper = \"ivory\",",
      "  ggdiagram.arrowhead = ggarrow::arrow_head_wings(offset = 25),",
      "  ggdiagram.residuals = \"lisrel\"",
      ")",
      sep = "\n"
    )
  )
  # the session is as it was
  expect_false(any(diagram_settings()$changed))
  # the code does what it says
  withr::local_options(ggdiagram.font_family = NULL)
  withr::with_options(eval(str2lang(sub("^options", "list", code))), {
    expect_equal(options_code(), code)
  })
})

test_that("choose_options() keeps, restores, stops, and sets", {
  withr::local_options(ggdiagram.font_size = 14, ggdiagram.linewidth = 1)
  # keep all
  expect_output(code <- answer_options(character(0)), "at the top of your script")
  expect_equal(code, "options(\n  ggdiagram.font_size = 14,\n  ggdiagram.linewidth = 1\n)")
  # the default for one, skip the rest, and use them
  expect_output(code <- answer_options(c("", "d", "q", "y")), "They are set")
  expect_equal(code, "options(\n  ggdiagram.linewidth = 1\n)")
  expect_null(getOption("ggdiagram.font_size"))
  options(ggdiagram.linewidth = NULL)
  expect_output(code <- answer_options("q"), "nothing to set")
  expect_equal(code, "")
  # a value that has no short code
  withr::local_options(ggdiagram.residuals = residual_style("lisrel", name = "ed"))
  expect_output(code <- answer_options("q"), "value of your own")
  expect_match(code, "^# ggdiagram.residuals")
})

test_that("choose_options() draws a sample, and needs someone to answer", {
  skip_on_cran()
  expect_output(answer_options(c("2", "q", "n"), preview = TRUE), "2 of 10")
  p <- options_sample()
  expect_s3_class(p, "ggdiagram_plot")
  expect_equal(nrow(check_diagram(p)), 0)
  rlang::local_interactive(FALSE)
  expect_error(choose_options(), "interactive session")
})
