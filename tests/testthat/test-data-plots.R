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
