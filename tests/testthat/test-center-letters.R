# how far (pt) the middle of a label's letters is above the label's point
off_center <- function(label, ...) {
  grDevices::pdf(NULL, width = 3, height = 3)
  on.exit(grDevices::dev.off())
  p <- ggdiagram(font_size = 20) + ob_label(label, ob_point(0, 0), ...)
  g <- ggplot2::layer_grob(p, 1)[[1]]
  if (inherits(g, "richtext_grob")) {
    g <- g$children[[1]]
  }
  g <- grid::makeContext(g)
  grid::pushViewport(g$vp %||% grid::viewport())
  g <- grid::makeContent(g)
  pt <- \(u) grid::convertHeight(u, "pt", valueOnly = TRUE)
  words <- Filter(\(o) inherits(o, "text") && nzchar(trimws(o$label)), g$children)
  base <- vapply(words, \(o) grid::convertY(o$y, "pt", valueOnly = TRUE), 1)
  top <- base + vapply(words, \(o) pt(grid::grobAscent(o)), 1)
  bottom <- base - vapply(words, \(o) pt(grid::grobDescent(o)), 1)
  # wrapped text is in a viewport 1 mm high, with the label's point halfway
  at <- if (inherits(g, "textbox_grob")) pt(grid::unit(0.5, "mm")) else 0
  (max(top) + min(bottom)) / 2 - at
}

test_that("center_letters centers a label on the letters it has", {
  skip_on_cran()
  expect_gt(off_center("Size"), 1)
  expect_lt(off_center("age"), -1)
  for (text in c("Size", "age", "*e*~*ij*~", "x^2^", "Two<br>agony")) {
    expect_equal(off_center(text, center_letters = TRUE), 0, tolerance = 1e-6)
  }
})

test_that("center_letters centers wrapped and turned labels", {
  skip_on_cran()
  expect_equal(off_center("age", center_letters = TRUE, text_width = 2), 0, tolerance = 1e-6)
  expect_equal(off_center("age", center_letters = TRUE, angle = 40), 0, tolerance = 1e-6)
})

test_that("center_letters keeps uneven padding and margins", {
  skip_on_cran()
  around <- class_margin(ggplot2::margin(20, 2, 0, 2, "pt"))
  for (width in list(numeric(0), 2)) {
    expect_equal(
      off_center("age", center_letters = TRUE, label.padding = around, text_width = width),
      -10,
      tolerance = 1e-6
    )
    # the default padding is even
    expect_equal(
      off_center("age", center_letters = TRUE, label.margin = around, text_width = width),
      -10,
      tolerance = 1e-6
    )
  }
})

test_that("center_letters does not change the size of a label's box", {
  skip_on_cran()
  size <- function(...) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    g <- ggplot2::layer_grob(ggdiagram() + ob_label("age", ob_point(0, 0), ...), 1)[[1]]
    c(
      grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
      grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    )
  }
  expect_equal(size(center_letters = TRUE), size())
})

test_that("center_letters is a label style, with a value for each label", {
  l <- ob_label(c("a", "b"), ob_point(1:2, 0), center_letters = c(TRUE, FALSE))
  expect_equal(l@center_letters, c(TRUE, FALSE))
  expect_true(l[1]@center_letters)
  layers <- as.geom(l)
  used <- unlist(lapply(layers, \(g) inherits(g$geom, "GeomLabelText")))
  expect_setequal(used, c(TRUE, FALSE))
  both <- bind(c(ob_label("a", center_letters = TRUE), ob_label("b")))
  expect_equal(both@center_letters, c(TRUE, NA))
  expect_true(ob_label("a", style = ob_style(center_letters = TRUE))@center_letters)
})

test_that("labels of shapes, lines, and path diagrams take center_letters", {
  skip_on_cran()
  drawn <- function(x) {
    layers <- (ggdiagram() + x)$layers
    sum(vapply(layers, \(l) isTRUE(l$geom_params$center_letters), logical(1)))
  }
  lab <- ob_label("age", center_letters = TRUE)
  expect_equal(drawn(ob_circle(label = lab)), 1)
  expect_equal(drawn(ob_segment(ob_point(0, 0), ob_point(1, 1), label = lab)), 1)
  skip_if_not_installed("lavaan")
  dg <- ob_path_diagram("F =~ .7*x1 + .8*x2") |>
    restyle(labels_of("nodes"), center_letters = TRUE)
  expect_true(all(dg@latent@label@center_letters))
  expect_true(all(dg@observed@label@center_letters))
  expect_gt(drawn(dg), 0)
})
