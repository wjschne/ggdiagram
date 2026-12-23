# label_room() and category_at(), for objects on ordinary plots

scatter <- function(...) {
  ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + list(...)
}
wide <- ob_label("A long label at the edge", ob_point(5.424, 12))

# whether every label's box is inside the panel of a 5 by 4 inch figure
labels_fit <- function(p) {
  grDevices::pdf(NULL, width = 5, height = 4)
  on.exit(grDevices::dev.off())
  b <- ggplot2::ggplot_build(p)
  mm <- panel_size_mm(p)
  boxes <- label_boxes_mm(list(p@layers[[2]]$data))
  pp <- b$layout$panel_params[[1]]
  # the labels' points in the data that is drawn, from 0 to 1 in the panel
  d <- b$data[[2]][c("x", "y", "PANEL")]
  at <- b$layout$coord$transform(d, pp)
  all(
    at$x * mm[1] - boxes$left >= -0.01, at$x * mm[1] + boxes$right <= mm[1] + 0.01,
    at$y * mm[2] - boxes$down >= -0.01, at$y * mm[2] + boxes$up <= mm[2] + 0.01
  )
}

test_that("label_room() fits labels on many kinds of axes", {
  skip_on_cran()
  kinds <- list(
    plain = NULL,
    log = ggplot2::scale_x_log10(),
    reversed = ggplot2::scale_x_reverse(),
    fixed = ggplot2::coord_fixed(0.1),
    flipped = ggplot2::coord_flip(),
    legend = ggplot2::aes(color = hp),
    no_space = ggplot2::scale_x_continuous(expand = c(0, 0))
  )
  for (n in names(kinds)) {
    p <- scatter(kinds[[n]]) + wide
    if (n %in% c("plain", "log", "reversed", "no_space")) {
      expect_false(labels_fit(p), label = n)
    }
    expect_true(labels_fit(p + label_room()), label = n)
  }
})

test_that("label_room() changes nothing when labels fit or cannot fit", {
  skip_on_cran()
  ranges <- function(p) {
    grDevices::pdf(NULL, width = 5, height = 4)
    on.exit(grDevices::dev.off())
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    list(pp$x.range, pp$y.range)
  }
  p <- scatter() + ob_label("a", ob_point(3, 20))
  expect_equal(ranges(p + label_room()), ranges(p))
  expect_equal(ranges(scatter() + label_room()), ranges(scatter()))
  huge <- scatter() + ob_label(strrep("very long ", 30), ob_point(3, 20))
  expect_warning(r <- ranges(huge + label_room()), "too large")
  expect_equal(r, ranges(huge))
  # limits that were set are kept
  p <- scatter(ggplot2::coord_cartesian(xlim = c(1, 6))) + wide
  expect_equal(ranges(p + label_room())[[1]], ranges(p)[[1]])
  expect_error(scatter(ggplot2::coord_polar()) + label_room(), "ordinary axes")
  expect_error(label_room("a"), "one number")
})

test_that("category_at() finds categories in the plot's order", {
  p <- ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(class, hwy)) + ggplot2::geom_boxplot()
  expect_equal(category_at(p, c("suv", "compact")), c(7, 2))
  q <- p + ggplot2::scale_x_discrete(limits = c("suv", "compact"), na.translate = FALSE)
  expect_equal(suppressWarnings(category_at(q, c("suv", "compact"))), 1:2)
  h <- ggplot2::ggplot(ggplot2::mpg, ggplot2::aes(y = class)) + ggplot2::geom_bar()
  expect_equal(category_at(h, "2seater"), 1)
  expect_error(category_at(h, "suv", axis = "x"), "no categories")
  expect_error(category_at(p, "tank"), "not on the plot")
  expect_error(category_at(scatter(), "a"), "no axis with categories")
  expect_error(ob_point("suv", 40), "category_at")
})
