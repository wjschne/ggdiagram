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
    if (inherits(g, c("ggdiagram_sloped_label", "ggdiagram_middle_label"))) {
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

# Arrows bent on the page ----

# The arrow of layer i as it is drawn (mm), in a panel of a given size
drawn_line <- function(p, i, size = c(120, 80)) {
  find <- function(x) {
    if (inherits(x, "arrow_path")) {
      return(x)
    }
    purrr::compact(lapply(x$children, find))[[1]]
  }
  g <- find(ggplot2::layer_grob(p, i)[[1]])
  grid::pushViewport(grid::viewport(
    width = grid::unit(size[1], "mm"),
    height = grid::unit(size[2], "mm")
  ))
  on.exit(grid::popViewport())
  g <- grid::makeContent(g)
  list(
    x = grid::convertX(g$x, "mm", valueOnly = TRUE),
    y = grid::convertY(g$y, "mm", valueOnly = TRUE),
    fins = grid::convertWidth(g$resect$fins, "mm", valueOnly = TRUE)
  )
}

# The bulge of a line to its right, as a proportion of half its chord
drawn_bend <- function(l) {
  n <- length(l$x)
  dx <- l$x[n] - l$x[1]
  dy <- l$y[n] - l$y[1]
  off <- ((l$x - l$x[1]) * dy - (l$y - l$y[1]) * dx) / (dx^2 + dy^2)
  2 * off[which.max(abs(off))]
}

test_that("arc_bend bends arrows by the same amount in any plot", {
  skip_on_cran()
  grDevices::pdf(NULL, width = 6, height = 4)
  withr::defer(grDevices::dev.off())
  cars <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  a <- ob_point(3.6, 32)
  # level, steep, and past an angle of 0
  for (b in list(ob_point(1.8, 33.9), ob_point(3.7, 12), ob_point(5, 32.1))) {
    for (bend in c(0.2, 0.5, -0.5, 1)) {
      k <- connect(a, b, arc_bend = bend)
      expect_equal(drawn_bend(drawn_line(cars + k, 2)), bend, tolerance = 1e-3)
      expect_equal(drawn_bend(drawn_line(cars + k, 2, c(60, 150))), bend, tolerance = 1e-3)
    }
  }
  k <- connect(a, ob_point(1.8, 33.9), arc_bend = 0.5)
  for (s in list(
    ggplot2::scale_x_log10(),
    ggplot2::scale_y_reverse(),
    ggplot2::coord_flip()
  )) {
    expect_equal(drawn_bend(drawn_line(cars + s + k, 2)), 0.5, tolerance = 1e-3)
  }
  # an arc of its own is part of a circle in the units of the axes
  k@bend_on_page <- FALSE
  expect_lt(drawn_bend(drawn_line(cars + k, 2)), 0.3)
})

test_that("arcs in ggdiagram() are the circles they were", {
  k <- connect(ob_point(0, 0), ob_point(3, 1), arc_bend = 0.4)
  d <- ggplot2::layer_data(ggdiagram() + k)
  expect_equal(sqrt((d$x - k@center@x)^2 + (d$y - k@center@y)^2), rep(k@radius, nrow(d)))
})

test_that("bend_on_page survives [, bind(), and moving", {
  k <- connect(ob_point(0, 0), ob_point(3, 1:2), arc_bend = 0.4)
  expect_true(all(k@bend_on_page))
  expect_true(k[2]@bend_on_page)
  expect_true(all((k + ob_point(1, 1))@bend_on_page))
  both <- bind(k[1], ob_arc(radius = 1, end = 90))
  expect_equal(is.na(page_sweeps(both)), c(FALSE, TRUE))
  expect_null(page_sweeps(ob_arc(radius = 1, end = 90)))
})

test_that("axes make room for arcs, and labels move with them", {
  skip_on_cran()
  grDevices::pdf(NULL, width = 6, height = 4)
  withr::defer(grDevices::dev.off())
  cars <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  over <- connect(ob_point(3.6, 32), ob_point(1.8, 33.9), arc_bend = 0.5)
  d <- ggplot2::layer_data(cars + over, 2)
  top <- ggplot2::ggplot_build(cars + over)$layout$panel_params[[1]]$y.range[2]
  expect_gt(max(d$y), 36)
  expect_gt(top, max(d$y))
  # a steep arc does not stretch the axis as its circle in data units would
  steep <- connect(ob_point(3, 12), ob_point(3, 30), arc_bend = 0.5)
  expect_gt(max(steep@polygon$x), 7)
  expect_lt(max(ggplot2::layer_data(cars + steep, 2)$x), 5)
  # limits that are set stay
  p <- cars + ggplot2::scale_y_continuous(limits = c(10, 35)) + over
  expect_false(anyNA(ggplot2::layer_data(p, 2)$y))

  # a level label is outside its arc, where the arc is drawn
  k <- connect(
    ob_point(2, 12), ob_point(3.5, 12),
    arc_bend = 0.5, label = ob_label("under", sloped = FALSE)
  )
  p <- cars + k
  arrow <- ggplot2::layer_data(p, 2)
  label <- ggplot2::layer_data(p, 3)
  expect_equal(label$x, 2.75)
  expect_equal(label$y, min(arrow$y), tolerance = 1e-3)
  expect_equal(nrow(check_diagram(p + label_room(), width = 6, height = 4)), 0)
})

test_that("resect is the gap between an arrow and a label's box", {
  # up through the top of a box 40 wide and 4 high, at a shallow angle
  slope <- 0.1
  x <- c(0, 100)
  reach <- \(gap) label_box_reach(x, slope * x, -20, -2, 40, 4, gap = gap)
  start <- reach(0)
  expect_equal(start * sin(atan(slope)), 2, tolerance = 1e-6)
  at <- reach(3) * c(cos(atan(slope)), sin(atan(slope)))
  expect_equal(sqrt(max(at[1] - 20, 0)^2 + (at[2] - 2)^2), 3, tolerance = 1e-6)
  # square to a side, it is the distance to the side and the gap
  expect_equal(label_box_reach(c(0, 0), c(0, 50), -20, -2, 40, 4, gap = 3), 5)
  # a turned box
  expect_equal(label_box_reach(c(0, 0), c(0, 50), -20, -2, 40, 4, angle = 90, gap = 3), 23)
  # none of the line is far enough away
  expect_gt(label_box_reach(c(0, 1), c(0, 0), -20, -2, 40, 4, gap = 3), 1)
})
