# Objects added to ordinary plots, which have aesthetics and legends of
# their own ----

data_plot_objects <- function() {
  p1 <- ob_point(2, 20)
  p2 <- ob_point(4, 28)
  three <- ob_point(c(2, 3, 4), c(20, 28, 20))
  r <- ob_rectangle(ob_point(3, 20))
  list(
    arc = ob_arc(p1, end = 90),
    bezier = ob_bezier(three),
    block_arrow = ob_block_arrow(p1),
    brace = ob_brace(p1, p2),
    callout = ob_callout(p1),
    circle = ob_circle(p1),
    circular_segment = ob_circular_segment(p1, end = 90),
    cloud = ob_cloud(p1),
    connector = connect(r, ob_circle(p2), label = "a"),
    covariance = ob_covariance(r, ob_circle(p2)),
    cylinder = ob_cylinder(p1),
    ellipse = ob_ellipse(p1),
    "function" = ob_function(\(x) x^2, xlim = c(2, 4)),
    gradient = ob_segment(p1, p2, gradient = c("red", "blue")),
    group = ob_group(r, p1),
    intercept = ob_intercept(p1),
    label = ob_label("a", p1),
    label_wrapped = ob_label("a b", p1, text_width = 1),
    line = ob_line(slope = 1, intercept = 1),
    line_vertical = ob_line(xintercept = 3),
    list = bind(ob_circle(p1), r),
    ngon = ob_ngon(p1),
    parts = ob_parts(c("a", "b"), p1),
    path = ob_path(three, label = "abc"),
    pattern = ob_rectangle(p1, pattern = pattern_lines()),
    point = p1,
    polygon = ob_polygon(three),
    rectangle = r,
    reuleaux = ob_reuleaux(p1),
    segment = ob_segment(p1, p2, label = "a"),
    shade = ob_circle(p1, shade = shade_linear(c("red", "blue"))),
    shadow = ob_ellipse(p1, shadow = TRUE),
    star = ob_star(p1),
    trapezoid = ob_trapezoid(p1),
    variance = ob_variance(r),
    wedge = ob_wedge(p1, end = 90)
  )
}

object_layers <- function(x) {
  p <- ggplot2::ggplot() + x
  p@layers
}

test_that("no layer of an object takes the plot's aesthetics or joins its legends", {
  skip_on_cran()
  objects <- data_plot_objects()
  for (nm in names(objects)) {
    layers <- object_layers(objects[[nm]])
    expect_gt(length(layers), 0)
    expect_false(any(vapply(layers, \(l) l$inherit.aes, NA)), label = nm)
    expect_false(any(vapply(layers, \(l) isTRUE(l$show.legend) || is.na(l$show.legend), NA)), label = nm)
  }
})

test_that("every kind of object is drawn on plots with aesthetics of their own", {
  skip_on_cran()
  # each name is a column that the objects' data do not have
  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(
      wt, mpg,
      color = factor(cyl), fill = factor(gear), group = cyl, size = hp,
      alpha = qsec, label = vs, linetype = factor(am), shape = factor(am)
    )
  ) +
    ggplot2::geom_point()
  before <- ggplot2::layer_data(p)
  objects <- data_plot_objects()
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  for (nm in names(objects)) {
    expect_no_error(g <- suppressWarnings(ggplot2::ggplotGrob(p + objects[[nm]])))
    expect_no_error(suppressWarnings(grid::grid.draw(g)))
  }
  # the plot's own points stay as they were
  after <- ggplot2::layer_data(p + objects$circle + objects$label)
  expect_equal(after[c("colour", "fill", "size")], before[c("colour", "fill", "size")])
})

# Angles as they are drawn ----

# runs code in a panel twice as wide as it is high
in_wide_panel <- function(code) {
  grDevices::pdf(NULL, width = 7, height = 7)
  on.exit(grDevices::dev.off())
  grid::pushViewport(grid::viewport(
    width = grid::unit(4, "inches"),
    height = grid::unit(2, "inches")
  ))
  force(code)
}

square_plot <- function(...) {
  # x and y run from 0 to 10, so the axes' scales differ by a factor of 2 in a
  # panel twice as wide as it is high
  ggplot2::ggplot() +
    ggplot2::scale_x_continuous(limits = c(0, 10), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 10), expand = c(0, 0), ...)
}

# the angles of the labels in a layer
drawn_angles <- function(p, layer) {
  angles <- function(g) {
    if (inherits(g, "ggdiagram_sloped_label")) {
      g <- grid::makeContent(g)
    }
    # gridtext turns the viewport of each label
    if (!is.null(g$vp$angle)) g$vp$angle else unlist(lapply(unname(as.list(g$children)), angles))
  }
  in_wide_panel(angles(ggplot2::layer_grob(p, layer)[[1]]))
}

test_that("sloped labels follow their segments where the axes differ in scale", {
  skip_on_cran()
  s <- ob_segment(
    ob_point(c(1, 1, 5), c(1, 9, 1)),
    ob_point(c(9, 9, 5), c(9, 1, 9)),
    label = c("up", "down", "vertical")
  )
  half <- atan(1 / 2) * 180 / pi
  expect_equal(drawn_angles(square_plot() + s, 2), c(half, -half, 90))
  expect_equal(
    drawn_angles(square_plot(transform = "identity") + s[2], 2),
    -half
  )
  flipped <- ggplot2::ggplot() +
    ggplot2::scale_y_reverse(limits = c(10, 0), expand = c(0, 0)) +
    ggplot2::scale_x_continuous(limits = c(0, 10), expand = c(0, 0)) +
    s[1]
  expect_equal(drawn_angles(flipped, 2), -half)
  # the object's own angle is still that of its data
  expect_equal(c(degree(s@label@angle)@degree), c(45, -45, 90))

  # an angle of the label's own, and a level label, are kept
  own <- ob_segment(ob_point(1, 1), ob_point(9, 9), label = ob_label("a", angle = 10))
  expect_equal(drawn_angles(square_plot() + own, 2), 10)
  level <- ob_segment(ob_point(1, 1), ob_point(9, 9), label = "a", label_sloped = FALSE)
  expect_equal(drawn_angles(square_plot() + level, 2), 0)
  # some segments without a label
  some <- bind(s[1], ob_segment(ob_point(0, 0), ob_point(1, 2)), s[2])
  expect_equal(drawn_angles(square_plot() + some, 2), c(half, -half))
})

test_that("arrows meet the edges of their labels where the axes differ in scale", {
  skip_on_cran()
  # mm from the label's point to the edge of its box, and the box's size
  cuts <- function(k) {
    g <- ggplot2::layer_grob(square_plot() + k, 1)[[1]]
    box <- ggplot2::layer_grob(square_plot() + k@from_label[[1]], 1)[[1]]
    in_wide_panel(list(
      cut = grid::convertWidth(g$resect$fins, "mm", valueOnly = TRUE),
      half = c(
        grid::convertWidth(grid::grobWidth(box), "mm", valueOnly = TRUE),
        grid::convertHeight(grid::grobHeight(box), "mm", valueOnly = TRUE)
      ) / 2
    ))
  }
  # a wide label leaves through its top or bottom, and level through its side
  lab <- ob_label("A label with a wide box", ob_point(5, 5))
  r <- cuts(connect(lab, ob_point(c(9, 5, 9), c(9, 9, 5))))
  up <- atan(1 / 2)
  expected <- min(r$half[1] / cos(up), r$half[2] / sin(up))
  expect_equal(r$cut, c(expected, r$half[2], r$half[1]), tolerance = 1e-6)
  # along the first piece of an elbow
  r <- cuts(connect(lab, ob_point(9, 9), route = "vh"))
  expect_equal(r$cut, r$half[2], tolerance = 1e-6)
})
