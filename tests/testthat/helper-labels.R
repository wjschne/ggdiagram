# Labeled shapes, and where their labels are drawn, for checking that labels
# move with their shapes under nudge(), rotate(), and rescale()

labeled_shapes <- function() {
  P <- ggdiagram::ob_point
  list(
    circle = ob_circle(P(3, 4), label = "L"),
    ellipse = ob_ellipse(P(3, 4), label = "L"),
    rectangle = ob_rectangle(P(3, 4), label = "L"),
    ngon = ob_ngon(P(3, 4), label = "L"),
    reuleaux = ob_reuleaux(P(3, 4), label = "L"),
    arc = ob_arc(P(3, 4), radius = 1, end = 90, label = "L"),
    segment = ob_segment(P(2, 4), P(4, 4), label = "L"),
    polygon = ob_polygon(ob_point(c(2, 4, 3), c(3, 3, 5)), label = "L"),
    bezier = ob_bezier(ob_point(c(2, 3, 4), c(4, 5, 4)), label = "L"),
    path = ob_path(ob_point(c(2, 3, 4), c(4, 5, 4)), label = "L")
  )
}

# The x and y of the first label drawn in a plot of the object
drawn_label_xy <- function(x) {
  b <- suppressWarnings(ggplot2::ggplot_build(ggplot2::ggplot() + x))
  for (d in b$data) {
    if ("label" %in% names(d) && any(!is.na(d$label))) {
      return(c(d$x[1], d$y[1]))
    }
  }
  c(NA_real_, NA_real_)
}

# Checks that the label of each shape is drawn where `move_point` puts the
# label of the original shape
expect_labels_follow <- function(move_shape, move_point) {
  for (nm in names(labeled_shapes())) {
    s <- labeled_shapes()[[nm]]
    l0 <- drawn_label_xy(s)
    want <- c(move_point(ggdiagram::ob_point(l0[1], l0[2]))@xy)
    testthat::expect_equal(
      drawn_label_xy(move_shape(s)),
      want,
      tolerance = 1e-6,
      label = nm
    )
  }
}
