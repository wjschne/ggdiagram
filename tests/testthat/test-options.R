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
  skip_on_cran()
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
  skip_on_cran()
  wrong <- list(
    font_family = 3, font_size = -1, linewidth = "a", point_size = c(1, 2),
    theme = "purple", paper = "no color", arrowhead = "a", arrowhead_length = 0,
    shrink_arrowheads = NA, gradient_space = "cmyk", residuals = "eqs",
    short_label = -1, ink = "no color", fill = 3, resect = -1, node_sep = "a",
    layer_sep = NA_real_, align_loadings = "yes", signif = 0.05,
    groups = "both", decimals = 1.5, leading_zero = NA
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
  skip_on_cran()
  for (n in names(diagram_options)) {
    about <- diagram_options[[n]]
    expect_true(rlang::is_string(about$about))
    expect_true(rlang::is_string(about$topic))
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
  # topics 1, 2, and 4, with an answer that cannot be used first
  topics <- c("9", "1, 2 4")
  text <- c("2", "zz", "14", "")
  lines <- c("", "", "", "2", "'ivory'", "", "")
  paths <- c("4", "", "", "", "", "lisrel", "")
  expect_output(
    code <- answer_options(c(topics, text, lines, paths, "n")),
    "Path diagrams, 16 of 16"
  )
  expect_equal(
    code,
    paste(
      "options(",
      "  ggdiagram.font_family = \"serif\",",
      "  ggdiagram.font_size = 14,",
      "  ggdiagram.ink = \"gray30\",",
      "  ggdiagram.paper = \"ivory\",",
      "  ggdiagram.residuals = \"lisrel\"",
      ")",
      sep = "\n"
    )
  )
  # the session is as it was
  expect_false(any(diagram_settings()$changed))
  # the code does what it says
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
  expect_output(code <- answer_options(c("1", "", "d", "q", "y")), "They are set")
  expect_equal(code, "options(\n  ggdiagram.linewidth = 1\n)")
  expect_null(getOption("ggdiagram.font_size"))
  options(ggdiagram.linewidth = NULL)
  expect_output(code <- answer_options(c("", "q")), "nothing to set")
  expect_equal(code, "")
  # a value that has no short code
  withr::local_options(ggdiagram.residuals = residual_style("lisrel", name = "ed"))
  expect_output(code <- answer_options(c("", "q")), "value of your own")
  expect_match(code, "^# ggdiagram.residuals")
})

test_that("choose_options() draws a sample, and needs someone to answer", {
  skip_on_cran()
  expect_output(answer_options(c("1", "2", "q", "n"), preview = TRUE), "2 of 3")
  p <- options_sample()
  expect_s3_class(p, "ggdiagram_plot")
  expect_equal(nrow(check_diagram(p)), 0)
  rlang::local_interactive(FALSE)
  expect_error(choose_options(), "interactive session")
})

# Ink, paper, and fill ----

# the colors that a diagram's layers are drawn with, by column
drawn_colors <- function(o, column = "colour") {
  data <- ggplot2::ggplot_build(ggdiagram() + o)@data
  unique(unlist(lapply(data, \(d) as.character(d[[column]]))))
}

closed_shapes <- list(
  circle = ob_circle, ellipse = ob_ellipse, rectangle = ob_rectangle,
  ngon = ob_ngon, star = ob_star, intercept = ob_intercept,
  reuleaux = ob_reuleaux, trapezoid = ob_trapezoid, cylinder = ob_cylinder,
  cloud = ob_cloud, callout = ob_callout, block_arrow = ob_block_arrow,
  polygon = \(...) ob_polygon(ob_point(c(0, 2, 1), c(0, 0, 2)), ...),
  wedge = \(...) ob_wedge(end = 120, ...),
  segment = \(...) ob_circular_segment(end = 120, ...)
)

test_that("ink is the color of whatever is not given one", {
  skip_on_cran()
  withr::local_options(ggdiagram.ink = "ivory", ggdiagram.paper = "navy")
  open <- list(
    ob_segment(ob_point(0, 0), ob_point(1, 0)), ob_arc(end = 90),
    ob_bezier(ob_point(c(0, 1, 2), c(0, 1, 0))), ob_path(ob_point(c(0, 1), 0)),
    ob_brace(ob_point(0, 0), ob_point(2, 0)), ob_point(0, 0), ob_label("a"),
    connect(ob_circle(), ob_star(ob_point(4, 0))), ob_variance(ob_circle())
  )
  for (o in open) expect_identical(drawn_colors(o), "ivory")
  for (f in closed_shapes) {
    expect_identical(drawn_colors(f()), "ivory")
    expect_identical(drawn_colors(f(color = "red")), "red")
    # its label can be read, on the page and on a pale fill
    expect_equal(nrow(check_diagram(ggdiagram() + f(label = "a"), ignore = "text_fit")), 0)
    p <- ggdiagram() + f(label = ob_label("a", fill = NA), fill = "gold")
    expect_equal(nrow(check_diagram(p, ignore = "text_fit")), 0)
  }
  # layers from ggplot2, with a theme that takes ink and one that does not
  for (theme in list(ggplot2::theme_void, \(...) ggplot2::theme_void(...))) {
    p <- ggdiagram(theme_function = theme)
    expect_equal(p@theme$geom@ink, "ivory")
    expect_equal(p@theme$geom@paper, "navy")
  }
})

test_that("the box of a label takes the plot's paper, unless it is given", {
  box <- \(paper, ...) {
    p <- ggdiagram(paper = paper) + ob_label("a", ob_point(0, 0), ...)
    as.character(ggplot2::ggplot_build(p)@data[[1]]$fill)
  }
  expect_equal(box("navy"), "navy")
  expect_equal(box("navy", fill = "white"), "white")
  expect_equal(box(NULL), label_page_fill)
})

test_that("parts and shares of variance can be read on a dark page", {
  skip_on_cran()
  withr::local_options(ggdiagram.ink = "ivory", ggdiagram.paper = "navy")
  parts <- ob_parts(c("Name", "age"), shadow = TRUE)
  expect_false("white" %in% drawn_colors(parts, "fill"))
  expect_equal(nrow(check_diagram(ggdiagram() + parts, ignore = "text_fit")), 0)
  model <- "f =~ .8*x1 + .7*x2\ng =~ .7*x3 + .8*x4\ng ~ .5*f"
  shares <- show_variance(ob_path_diagram(model, residuals = "none"))
  expect_false("white" %in% drawn_colors(shares, "fill"))
  p <- ggdiagram() + shares
  expect_false("low_contrast" %in% check_diagram(p)$problem)
})

test_that("an option fills shapes that are not given a fill", {
  skip_on_cran()
  withr::local_options(ggdiagram.fill = "ivory")
  for (f in closed_shapes) {
    expect_identical(drawn_colors(f(), "fill"), "ivory")
    expect_identical(drawn_colors(f()), "black")
    expect_identical(drawn_colors(f(fill = "gold"), "fill"), "gold")
    expect_identical(drawn_colors(f(style = ob_style(fill = "gold")), "fill"), "gold")
    expect_identical(drawn_colors(f(fill = NA), "fill"), NA_character_)
  }
  expect_length(drawn_colors(ob_arc(end = 90), "fill"), 0)
  # a bounding box is not a shape that anyone asked to fill
  expect_true(is.na(ob_circle()@bounding_box@fill))
})

# Path diagrams, numbers, and labels ----

test_that("options set the defaults of path diagrams", {
  skip_on_cran()
  model <- "f =~ .8*x1 + .7*x2 + .6*x3\ng =~ .7*x4 + .8*x5\ng ~ .5*f"
  as_given <- ob_path_diagram(
    model, node_sep = 1, layer_sep = 4, align_loadings = FALSE,
    path = redefault(connect, resect = 5)
  )
  withr::local_options(
    ggdiagram.node_sep = 1, ggdiagram.layer_sep = 4,
    ggdiagram.align_loadings = FALSE, ggdiagram.resect = 5
  )
  by_option <- ob_path_diagram(model)
  expect_equal(by_option@observed@center@x, as_given@observed@center@x)
  expect_equal(by_option@latent@center@y, as_given@latent@center@y)
  expect_equal(by_option@paths@resect, as_given@paths@resect)
  expect_equal(by_option@paths@label@position, as_given@paths@label@position)
  expect_equal(ob_variance(ob_circle())@resect, 5)
  tight <- ob_path_diagram(model, node_sep = 0.4)
  expect_lt(diff(tight@observed@center@x[1:2]), diff(by_option@observed@center@x[1:2]))
})

test_that("options set the numbers in path diagrams", {
  skip_on_cran()
  model <- "f =~ .8*x1 + .7*x2 + .6*x3"
  withr::local_options(ggdiagram.decimals = 3, ggdiagram.leading_zero = TRUE)
  expect_equal(round_probability(0.12345), "0.123")
  expect_equal(round_probability(0.12345, accuracy = 0.1, remove_leading_zero = FALSE), "0.1")
  expect_equal(ob_path_diagram(model)@paths@label@label, c("0.800", "0.700", "0.600"))
  # turns are as they were
  expect_equal(as.character(turn(0.25)), withr::with_options(
    list(ggdiagram.leading_zero = NULL, ggdiagram.decimals = NULL),
    as.character(turn(0.25))
  ))
})

test_that("stars and groups follow options", {
  skip_on_cran()
  d <- lavaan::HolzingerSwineford1939
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = d, group = "school")
  same <- \(a, b) expect_equal(class(a), class(b))
  one <- lavaan::cfa("visual =~ x1 + x2 + x3", data = d)
  expect_false(grepl("*", paste(ob_path_diagram(one)@paths@label@label, collapse = ""), fixed = TRUE))
  combined <- ob_path_diagram(fit, groups = "combined")
  withr::local_options(ggdiagram.signif = TRUE, ggdiagram.groups = "combined")
  expect_true(grepl("*", paste(ob_path_diagram(one)@paths@label@label, collapse = ""), fixed = TRUE))
  expect_equal(length(ob_path_diagram(fit)@groups), length(combined@groups))
  same(ob_path_diagram(fit), combined)
})

test_that("an option sets which labels are level on their segments", {
  s <- \(label) all(ob_segment(ob_point(0, 0), ob_point(3, 3), label = label)@label_sloped)
  expect_false(s("abc"))
  expect_true(s("abcdefgh"))
  withr::with_options(list(ggdiagram.short_label = 0), expect_true(s("abc")))
  withr::with_options(list(ggdiagram.short_label = Inf), expect_false(s("abcdefgh")))
})
