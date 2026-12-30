box <- redefault(ob_rectangle, width = 2, height = 1)
problems <- function(...) {
  check_diagram(Reduce(`+`, list(...), ggdiagram()), width = 6, height = 4)
}
a <- box(label = "A")
b <- box(x = 3, label = "B")
d <- box(x = 6, label = "C")

# Shapes ----

test_that("a sound diagram has no problems", {
  skip_on_cran()
  r <- problems(a, b, d, connect(a, b, label = "to"), connect(a, d, arc_bend = 0.6))
  expect_equal(nrow(r), 0)
  expect_named(r, c("problem", "what", "with", "x", "y", "panel", "message"))
  expect_equal(nrow(problems()), 0)
  # shapes on a background
  expect_equal(nrow(problems(ob_rectangle(x = 3, width = 10, height = 3, fill = "gray90"), a, b)), 0)
})

test_that("shapes that overlap are found", {
  skip_on_cran()
  r <- problems(a, box(x = 1, label = "B"))
  expect_equal(r$problem, "overlap")
  expect_equal(r$message, "Shape \"A\" and shape \"B\" overlap (50% of the smaller).")
  expect_equal(c(r$x, r$y), c(0, 0))
  r <- problems(a, box(label = "B"), d)
  expect_equal(r$problem, c("overlap", "text_on_text"))
  expect_match(r$message[1], "\"A\" and shape \"B\" are in the same place")
})

test_that("hidden shapes and text are found, by the order they are drawn in", {
  skip_on_cran()
  small <- ob_circle(radius = 0.3, label = "in")
  expect_equal(problems(small, box(fill = "gray90"), d)$problem, c("hidden", "hidden"))
  expect_equal(nrow(problems(box(fill = "gray90"), small, d)), 0)
  expect_equal(nrow(problems(small, box(fill = "gray90", alpha = 0.3), d)), 0)
  expect_equal(nrow(problems(small, box(), d)), 0)
})

test_that("text that cannot be seen is found", {
  skip_on_cran()
  # without an outline, the shape's label is black, or white on a dark fill
  for (fill in c("gray90", "gray10")) {
    expect_equal(nrow(problems(box(label = "seen", color = NA, fill = fill), d)), 0)
  }
  r <- problems(d, ob_label("none", ob_point(3, 0), color = NA, fill = NA))
  expect_equal(r$problem, "hidden")
  expect_match(r$message, "because it has no color")
  black <- ob_label("same", color = "black", fill = NA)
  r <- problems(box(label = black, fill = "#000000"), d)
  expect_match(r$message, "the color of what is behind it")
  seen <- ob_label("seen", color = "black", fill = NA)
  expect_equal(nrow(problems(box(label = seen, color = NA, fill = "gray90"), d)), 0)
})

test_that("text that is hard to read is found", {
  skip_on_cran()
  own <- \(text, ...) box(label = ob_label("text", color = text, fill = NA), ...)
  # on the page, on a shape, and in a box
  r <- problems(own("gold"), d)
  expect_equal(r$problem, "low_contrast")
  expect_match(r$message, "contrast 1.4 to 1; 4.5 or more is better")
  expect_equal(nrow(problems(own("gold", fill = "navy"), d)), 0)
  expect_equal(problems(own("gray30", fill = "navy"), d)$problem, "low_contrast")
  boxed <- \(fill) box(label = ob_label("text", color = "gold", fill = fill), fill = "navy")
  expect_equal(problems(boxed("white"), d)$problem, "low_contrast")
  expect_equal(nrow(problems(boxed("black"), d)), 0)
  # colors a little under 4.5 to 1 are left to the user
  expect_equal(nrow(problems(own("#AD7422"), d)), 0)
  # the page and what is seen through a shape
  dark <- ggplot2::theme(plot.background = ggplot2::element_rect(fill = "black"))
  expect_equal(nrow(check_diagram(ggdiagram() + dark + own("gold", color = "white"))), 0)
  expect_equal(check_diagram(ggdiagram() + dark + own("gray20", color = "white"))$problem, "low_contrast")
  expect_equal(problems(own("white"), d)$problem, "hidden")
  expect_equal(problems(own("white", fill = "navy", alpha = 0.1), d)$problem, "low_contrast")
  # pale text, and text along a curve
  expect_equal(problems(box(label = ob_label("text", color = "#00000030", fill = NA)), d)$problem, "low_contrast")
  curve <- \(color) ob_bezier(
    ob_point(c(0, 3, 6), c(3, 6, 3)), label = ob_label("text", color = color), color = "black"
  )
  expect_equal(problems(curve("gold"), d)$problem, "low_contrast")
  expect_equal(nrow(problems(curve("black"), d)), 0)
  # labels that take the color of their line are readable
  line <- ob_segment(ob_point(0, 3), ob_point(6, 3), color = "gold", label = "text")
  expect_equal(nrow(problems(line, d)), 0)
  # what is behind the text has more than one color, or is not read
  expect_equal(nrow(problems(own("gray60", fill = "gray60", shade = shade_linear(c("white", "black"))), d)), 0)
  tile <- ggplot2::annotate("rect", xmin = -9, xmax = 9, ymin = -9, ymax = 9, fill = "navy")
  expect_equal(nrow(problems(tile, own("gold"), d)), 0)
  gradient <- ggplot2::annotate(
    "polygon", x = c(-2, 2, 2, -2), y = c(-2, -2, 2, 2),
    fill = list(grid::linearGradient(c("navy", "black")))
  )
  expect_equal(nrow(problems(gradient, ob_label("text", color = "gold", fill = NA), d)), 0)
  expect_equal(nrow(check_diagram(ggdiagram() + own("gold") + d, ignore = "low_contrast")), 0)
})

test_that("shapes past the edge are found", {
  skip_on_cran()
  p <- suppressMessages(ggdiagram() + a + d + ggplot2::coord_equal(xlim = c(0, 8)))
  r <- check_diagram(p)
  expect_equal(r$problem, "off_figure")
  expect_equal(r$what, "shape \"A\"")
})

# Text ----

test_that("text that does not fit its shape is found, for the figure's size", {
  skip_on_cran()
  p <- ggdiagram() + box(label = "Moderately long") + box(x = 8)
  expect_equal(check_diagram(p, 3, 2)$problem, "text_fit")
  expect_equal(nrow(check_diagram(p, 9, 4)), 0)
  # wrapped text, whose own warning is not given
  long <- ob_label(strrep("many words ", 20), text_width = Inf)
  expect_no_warning(r <- problems(box(label = long), d))
  expect_equal(r$problem, "text_fit")
  # turned text
  r <- check_diagram(ggdiagram() + box(label = ob_label("a turned label", angle = 90)) + d, 5, 3)
  expect_equal(r$problem, "text_fit")
})

test_that("text on shapes, text, and arrows is found", {
  skip_on_cran()
  r <- problems(a, d, ob_label("a longer note", ob_point(1.4, 0.2)))
  expect_equal(r$problem, "text_on_shape")
  r <- problems(ob_label(c("The first label", "The second label"), ob_point(c(0, 1), 0)), ob_point(c(-3, 4), 0))
  expect_equal(r$problem, "text_on_text")
  # an arrow's own label is not a problem, but the label of another is
  p <- ob_circle(x = c(0, 6), y = 0, radius = 0.6, label = c("s", "t"))
  for (bend in c(0, 0.3)) {
    arrow <- connect(p[1], p[2], arc_bend = bend, label = "own")
    expect_equal(nrow(problems(p, arrow)), 0)
    r <- problems(p, arrow, ob_segment(ob_point(2.9, -3), ob_point(3.1, 3)))
    expect_equal(r$problem, "text_on_arrow")
    expect_match(r$message, "Text \"own\" is on the line at (3, 0)", fixed = TRUE)
  }
})

test_that("filled boxes and arrowheads that cover text are found", {
  skip_on_cran()
  ends <- ob_circle(ob_point(c(0, 8), 3), radius = 2)
  # far enough apart for a wide font, with boxes that meet in a narrow one
  two <- \(fill) {
    ob_label(
      c(".95 / .89", ".78 / .84"),
      center = ob_point(c(0, 1.6), 0),
      fill = fill,
      label.padding = ggplot2::margin(10, 10, 10, 10, "mm")
    )
  }
  check <- \(...) check_diagram(Reduce(`+`, list(...), ggdiagram(font_size = 10)), width = 6.5, height = 4)
  r <- check(two("white"), ends)
  expect_equal(r$problem, "text_on_text")
  expect_equal(r$message, "The filled box of text \".78 / .84\" covers part of text \".95 / .89\".")
  expect_equal(nrow(check(two(NA), ends)), 0)
  # an arrow's own label, on its head
  p <- ob_circle(x = c(0, 6), y = 0, radius = 0.6, label = c("s", "t"))
  arrow <- \(...) connect(p[1], p[2], label = ob_label("own", ...))
  expect_equal(nrow(problems(p, arrow(position = 0.5))), 0)
  r <- problems(p, arrow(position = 0.95))
  expect_equal(r$problem, "text_on_arrow")
  expect_match(r$message, "covers an arrowhead of the")
  # the head of a thick arrow drawn after the text
  note <- ob_label("note", ob_point(4, 0.3), fill = NA)
  expect_equal(nrow(problems(p, note, connect(p[1], p[2]))), 0)
  r <- problems(p, note, connect(p[1], p[2], linewidth = 4))
  expect_equal(r$problem, "text_on_arrow")
})

test_that("arrowheads are where they are drawn", {
  skip_on_cran()
  p <- ob_circle(x = c(0, 4), y = 0, radius = 0.6)
  for (resect in c(0, 2)) {
    plot <- ggdiagram() + p + connect(p[1], p[2], linewidth = 3, resect = resect)
    panel <- read_diagram(plot, 6, 4)[[1]]
    head <- panel$heads[[1]]$xy
    expect_length(panel$heads, 1)
    # the tip is at the end of the arrow, less `resect`
    expect_equal(max(head[, 1]), max(panel$arrows[[1]][, 1]) - resect, tolerance = 0.01)
    expect_equal(mean(range(head[, 2])), panel$arrows[[1]][1, 2], tolerance = 0.001)
  }
})

# Arrows ----

test_that("arrows through shapes are found and named by their ends", {
  skip_on_cran()
  for (arrow in list(connect(a, d), connect(a, d, resect = 2), connect(a, d, arc_bend = 0.05))) {
    r <- problems(a, b, d, arrow)
    expect_equal(r$problem, "arrow_through_shape")
    expect_equal(r$message, "Arrow from \"A\" to \"C\" runs through shape \"B\".")
  }
})

test_that("arrows too short to draw are listed instead of warned about", {
  skip_on_cran()
  near <- box(x = 2.1, label = "B")
  expect_no_warning(r <- problems(a, near, d, connect(a, near, resect = 2)))
  expect_equal(r$problem, "short_arrow")
  expect_equal(r$what, "arrow from \"A\" to \"B\"")
  expect_null(the$short_arrows)
})

# Arguments and output ----

test_that("checks can be left out, and arguments are checked", {
  skip_on_cran()
  over <- ggdiagram() + a + box(x = 1, label = "B")
  expect_equal(nrow(check_diagram(over, ignore = "overlap")), 0)
  expect_error(check_diagram(over, ignore = "overlaps"), "Did you mean \"overlap\"")
  expect_error(check_diagram(a), "made with `ggdiagram\\(\\)`")
  expect_error(check_diagram(over, width = "6"), "`width` must be")
  expect_error(check_diagram(over, height = 0), "`height` must be")
})

test_that("each panel of a plot is checked", {
  skip_on_cran()
  boxes <- data.frame(
    x = rep(c(0, 1, 0, 5), each = 4) + c(0, 2, 2, 0),
    y = c(0, 0, 1, 1),
    box = rep(1:4, each = 4),
    set = rep(c("first", "second"), each = 8)
  )
  p <- function(set) {
    boxes$set <- set
    ggdiagram() +
      ggplot2::geom_polygon(
        ggplot2::aes(x, y, group = box),
        boxes,
        fill = NA,
        color = "black"
      ) +
      ggplot2::facet_wrap(~set)
  }
  expect_no_warning(r <- check_diagram(p(boxes$set)))
  expect_equal(r$panel, 1L)
  expect_match(r$message, "in panel 1.", fixed = TRUE)
  expect_equal(check_diagram(p(rev(boxes$set)))$panel, 2L)
})

test_that("problems print as sentences, and no device is left open", {
  skip_on_cran()
  devices <- grDevices::dev.list()
  r <- check_diagram(ggdiagram() + a + box(x = 1, label = "B"))
  expect_identical(grDevices::dev.list(), devices)
  expect_output(print(r), "1 problem in a figure of 7 x 5 inches\n\\* Shape \"A\"")
  expect_output(print(r[0, ]), "No problems found")
  expect_output(print(r["what"]), "shape")
  many <- r[rep(1, 25), ]
  expect_output(print(many), "... and 5 more", fixed = TRUE)
})

test_that("labels that follow lines are measured", {
  skip_on_cran()
  plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  # past the edges of the plot: under an arc bent on the page, and above a line
  under <- connect(
    ob_point(2, 12), ob_point(3.5, 12),
    arc_bend = 0.5, label = ob_label("under", sloped = FALSE)
  )
  on_line <- ob_segment(ob_point(2, 35), ob_point(4, 35), label = "on the line", label_sloped = TRUE)
  fixed <- ggplot2::coord_cartesian(ylim = c(9.4, 35), expand = FALSE)
  expect_equal(check_diagram(plot + under, width = 6, height = 4)$problem, "off_figure")
  expect_equal(check_diagram(plot + fixed + on_line, width = 6, height = 4)$problem, "off_figure")
  expect_equal(nrow(check_diagram(plot + under + label_room(), width = 6, height = 4)), 0)
})

test_that("a better shape of figure is mentioned if the figure's is far off", {
  skip_on_cran()
  p <- ggdiagram() + box(x = c(0, 3, 6), label = c("A", "B", "C"))
  wide <- check_diagram(p, width = 6, height = 5)
  expect_equal(nrow(wide), 0)
  expect_output(print(wide), "less empty space around it in a figure of about 6 x ")
  fills <- attr(wide, "fills")
  expect_equal(fills[1], 6)
  expect_no_match(capture.output(print(check_diagram(p, 6, fills[2]))), "empty space")
  # too wide, for a diagram that is limited by its height
  tall <- check_diagram(ggdiagram() + box(y = c(0, 3, 6), label = c("A", "B", "C")), width = 6, height = 3)
  expect_output(print(tall), "be larger in a figure of about")
  expect_lte(max(attr(tall, "fills")), longest_side + 1e-6)
  # scales that are not equal fill any figure
  data_plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_null(attr(check_diagram(data_plot, width = 9, height = 2), "fills"))
})

test_that("suggest_size() finds the shape a diagram fills, and a size without problems", {
  skip_on_cran()
  p <- ggdiagram() + box(x = c(0, 3, 6), label = c("A", "B", "C"))
  devices <- grDevices::dev.list()
  s <- suggest_size(p, width = 6)
  expect_identical(grDevices::dev.list(), devices)
  expect_equal(s$width, 6)
  expect_equal(s$problems, 0)
  # the panel fills the width and height
  fills <- filled_size(p, c(s$width, s$height))
  expect_equal(fills[2], s$height, tolerance = 0.1)
  expect_output(print(s), "^6 x [0-9.]+ inches: no problems found")
  # room for a title (how much depends on the font, and is rounded)
  expect_gt(suggest_size(p + ggplot2::labs(title = "Title"), width = 6)$height, s$height + 0.1)

  # text too long for its shape needs a larger figure
  long <- ggdiagram() + box(x = c(0, 3), label = c("A much longer label", "B"))
  z <- suggest_size(long, width = 2)
  expect_equal(z$problems[1], 0)
  expect_gt(z$width[1], 2)
  expect_true(all(z$problems[-1] > 0))
  expect_equal(nrow(check_diagram(long, z$width[1], z$height[1])), 0)
  expect_output(print(z), "[*] 2 x [0-9.]+: [0-9]+ problems?")
  # no size helps: the smallest is suggested
  overlapping <- ggdiagram() + box(x = c(0, 1), label = c("A", "B"))
  o <- suggest_size(overlapping, width = 6, max_size = 8)
  expect_gt(nrow(o), 1)
  expect_equal(o$width[1], 6)
  expect_equal(suggest_size(overlapping, width = 6, ignore = "overlap")$problems[1], 0)
  # a tall diagram is no taller than the most
  high <- suggest_size(ggdiagram() + box(y = 0:4 * 3, label = "A"), width = 7, max_size = 8)
  expect_lte(high$height[1], 8)
  expect_lt(high$width[1], 7)
})

test_that("suggest_size() stops for what has no size to suggest", {
  p <- ggdiagram() + box(label = "A")
  expect_error(suggest_size(1), "must be a plot")
  expect_error(suggest_size(p, width = -1), "positive number")
  expect_error(suggest_size(p, width = 12), "max_size")
  data_plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_error(suggest_size(data_plot), "not equal")
})

test_that("text that nearly touches another arrow is reported (#10)", {
  skip_on_cran()
  # a labeled line with another that crosses it `x` from the label's center
  near <- function(x) {
    p <- ggdiagram(font_size = 12) +
      ob_segment(ob_point(0, 0), ob_point(8, 0), label = ob_label("cp", position = .5)) +
      ob_segment(ob_point(4 + x, -2), ob_point(4 + x, 2))
    as.data.frame(check_diagram(p, width = 8, height = 5))
  }
  # 8 units are about 193 mm, and the text is about 5 mm wide
  close <- near(.1)
  expect_equal(close$problem, "text_on_arrow")
  expect_match(close$message, "nearly touches")
  expect_equal(nrow(near(.4)), 0)
})
