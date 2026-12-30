library(testthat)
library(ggdiagram)

# construction ----
test_that("ob_rectangle construction", {
  skip_on_cran()
  a <- ob_point(1, 2)

  # x, y, width, height of a rectangle
  xywh <- function(r) c(r@center@x, r@center@y, r@width, r@height)

  expect_equal(xywh(ob_rectangle()), c(0, 0, 1, 1))
  expect_equal(
    xywh(ob_rectangle(center = ob_point(1, 2), width = 3, height = 2)),
    c(1, 2, 3, 2)
  )
  expect_equal(ob_rectangle(angle = 45)@angle@degree, 45)
  expect_equal(ob_rectangle(angle = degree(45))@angle@degree, 45)
  expect_equal(ob_rectangle(x = 3)@center@xy, ob_point(3, 0)@xy)
  expect_equal(ob_rectangle(y = 3)@center@xy, ob_point(0, 3)@xy)
  expect_equal(ob_rectangle(vertex_radius = 0.1)@vertex_radius, 0.1)
  expect_equal(ob_rectangle(label = ob_label(c("a", "b")))@length, 2L)

  # anchor-based construction: the anchor is where it was given, with
  # sizes of 1 unless given (before, an anchor was ignored unless both
  # width and height were given)
  expect_equal(xywh(ob_rectangle(north = a)), c(1, 1.5, 1, 1))
  expect_equal(xywh(ob_rectangle(north = a, width = 3)), c(1, 1.5, 3, 1))
  expect_equal(xywh(ob_rectangle(north = a, height = 3)), c(1, 0.5, 1, 3))
  expect_equal(xywh(ob_rectangle(south = a)), c(1, 2.5, 1, 1))
  expect_equal(xywh(ob_rectangle(south = a, width = 3)), c(1, 2.5, 3, 1))
  expect_equal(xywh(ob_rectangle(south = a, height = 3)), c(1, 3.5, 1, 3))
  expect_equal(xywh(ob_rectangle(west = a)), c(1.5, 2, 1, 1))
  expect_equal(xywh(ob_rectangle(west = a, width = 3)), c(2.5, 2, 3, 1))
  expect_equal(xywh(ob_rectangle(west = a, height = 3)), c(1.5, 2, 1, 3))
  expect_equal(xywh(ob_rectangle(east = a)), c(0.5, 2, 1, 1))
  expect_equal(xywh(ob_rectangle(east = a, width = 3)), c(-0.5, 2, 3, 1))
  expect_equal(xywh(ob_rectangle(east = a, height = 3)), c(0.5, 2, 1, 3))
  for (anchor in c("north", "south", "west", "east")) {
    for (extra in list(list(), list(width = 3), list(height = 3), list(width = 3, height = 3))) {
      r <- do.call(ob_rectangle, c(stats::setNames(list(a), anchor), extra))
      expect_equal(S7::prop(r, anchor)@xy, a@xy)
    }
  }
  expect_equal(
    xywh(ob_rectangle(northeast = ob_point(2, 1), southwest = ob_point(-2, -1))),
    c(0, 0, 4, 2)
  )
  expect_equal(
    xywh(ob_rectangle(northwest = ob_point(-2, 1), southeast = ob_point(2, -1))),
    c(0, 0, 4, 2)
  )
  # a center and a corner give the size
  expect_equal(
    xywh(ob_rectangle(center = ob_point(1, 1), northeast = ob_point(3, 2))),
    c(1, 1, 4, 2)
  )

  # vertex_radius length > 1 errors
  expect_error(
    ob_rectangle(vertex_radius = c(0.1, 0.2)),
    "The vertex_radius property must be of length 1\\."
  )
})

# construction from corners ----
test_that("ob_rectangle construction from corners recovers dimensions", {
  # northeast + southwest fully define the box
  r <- ob_rectangle(
    northeast = ob_point(3, 2),
    southwest = ob_point(-1, -2)
  )
  expect_equal(r@width,  4)
  expect_equal(r@height, 4)
  expect_equal(r@center@x, 1)
  expect_equal(r@center@y, 0)

  # northwest + southeast
  r2 <- ob_rectangle(
    northwest = ob_point(-2, 3),
    southeast = ob_point(4, -1)
  )
  expect_equal(r2@width,  6)
  expect_equal(r2@height, 4)
  expect_equal(r2@center@x, 1)
  expect_equal(r2@center@y, 1)

  # north anchor + height
  r3 <- ob_rectangle(north = ob_point(0, 3), width = 4, height = 2)
  expect_equal(r3@center@y, 2)
  expect_equal(r3@height, 2)

  # south anchor + height
  r4 <- ob_rectangle(south = ob_point(0, -1), width = 4, height = 2)
  expect_equal(r4@center@y, 0)

  # east anchor + width: center is east@x - width/2, at the anchor's height
  # (before, west and east anchors with a height put the center height / 2
  # below the anchor)
  r5 <- ob_rectangle(east = ob_point(4, 0), width = 4, height = 2)
  expect_equal(r5@center@x, 2)
  expect_equal(r5@center@y, 0)
  expect_equal(r5@east@xy, ob_point(4, 0)@xy)
  r6 <- ob_rectangle(west = ob_point(1, 2), width = 3, height = 3)
  expect_equal(r6@center@xy, ob_point(2.5, 2)@xy)
  expect_equal(r6@west@xy, ob_point(1, 2)@xy)
})

# equality operator ----
test_that("ob_rectangle == operator", {
  r <- ob_rectangle()
  expect_identical(`==`(r, ob_rectangle()), TRUE)
  expect_identical(`==`(r, ob_rectangle(width = 3)), FALSE)
  expect_identical(`==`(r, ob_rectangle(height = 3)), FALSE)
  expect_identical(`==`(r, ob_rectangle(angle = 10)), FALSE)
  expect_identical(`==`(r, ob_rectangle(x = 1, y = 0)), FALSE)
})

# derived values ----
test_that("ob_rectangle derived values", {
  r <- ob_rectangle(width = 3, height = 2)

  expect_equal(r@area, 6)
  expect_equal(r@perimeter, 10)
  expect_equal(r@length, 1L)

  r_unit <- ob_rectangle()
  expect_identical(r_unit@area, 1)
  expect_identical(r_unit@perimeter, 4)

  # vectorised length
  expect_equal(ob_rectangle(height = 1:3)@length, 3L)
})

# compass points ----
test_that("ob_rectangle compass points", {
  r <- ob_rectangle(width = 4, height = 2)

  expect_equal(r@east@x,  2, tolerance = 1e-10)
  expect_equal(r@east@y,  0, tolerance = 1e-10)
  expect_equal(r@west@x, -2, tolerance = 1e-10)
  expect_equal(r@west@y,  0, tolerance = 1e-10)
  expect_equal(r@north@x, 0, tolerance = 1e-10)
  expect_equal(r@north@y, 1, tolerance = 1e-10)
  expect_equal(r@south@x, 0, tolerance = 1e-10)
  expect_equal(r@south@y,-1, tolerance = 1e-10)

  expect_equal(r@northeast@x,  2, tolerance = 1e-10)
  expect_equal(r@northeast@y,  1, tolerance = 1e-10)
  expect_equal(r@northwest@x, -2, tolerance = 1e-10)
  expect_equal(r@northwest@y,  1, tolerance = 1e-10)
  expect_equal(r@southwest@x, -2, tolerance = 1e-10)
  expect_equal(r@southwest@y, -1, tolerance = 1e-10)
  expect_equal(r@southeast@x,  2, tolerance = 1e-10)
  expect_equal(r@southeast@y, -1, tolerance = 1e-10)

  # offset center
  rc <- ob_rectangle(center = ob_point(1, 2), width = 4, height = 2)
  expect_equal(rc@east@x, 3, tolerance = 1e-10)
  expect_equal(rc@east@y, 2, tolerance = 1e-10)
  expect_equal(rc@north@x, 1, tolerance = 1e-10)
  expect_equal(rc@north@y, 3, tolerance = 1e-10)
})

# bounding_box ----
test_that("ob_rectangle bounding_box", {
  r <- ob_rectangle(width = 4, height = 2)
  bb <- r@bounding_box
  expect_equal(bb@center@x, 0, tolerance = 1e-10)
  expect_equal(bb@center@y, 0, tolerance = 1e-10)
  expect_equal(bb@width,  4, tolerance = 1e-10)
  expect_equal(bb@height, 2, tolerance = 1e-10)

  # rotated rectangle: bounding box is strictly larger
  r45 <- ob_rectangle(width = 4, height = 2, angle = 45)
  bb45 <- r45@bounding_box
  expect_gt(bb45@width,  4)
  expect_gt(bb45@height, 2)
})

# point_at ----
test_that("ob_rectangle point_at", {
  r <- ob_rectangle(width = 4, height = 2)

  # cardinal directions land on the correct edge midpoints
  expect_equal(r@point_at(0)@x,    2, tolerance = 1e-10)
  expect_equal(r@point_at(0)@y,    0, tolerance = 1e-10)
  expect_equal(r@point_at(90)@x,   0, tolerance = 1e-10)
  expect_equal(r@point_at(90)@y,   1, tolerance = 1e-10)
  expect_equal(r@point_at(180)@x, -2, tolerance = 1e-10)
  expect_equal(r@point_at(180)@y,  0, tolerance = 1e-10)
  expect_equal(r@point_at(270)@x,  0, tolerance = 1e-10)
  expect_equal(r@point_at(270)@y, -1, tolerance = 1e-10)

  # accepts ob_angle objects and named directions; the ray at 45 degrees
  # meets the top edge at (1, 1)
  expect_equal(r@point_at(degree(45))@xy, ob_point(1, 1)@xy)
  expect_equal(r@point_at(radian(pi / 4))@xy, ob_point(1, 1)@xy)
  expect_equal(r@point_at("east")@xy, ob_point(2, 0)@xy)
  expect_equal(r@point_at("north")@xy, ob_point(0, 1)@xy)
  expect_equal(r@point_at("west")@xy, ob_point(-2, 0)@xy)
  expect_equal(r@point_at("south")@xy, ob_point(0, -1)@xy)

  # an NA angle gives an NA point, as for circles and ellipses (before, it
  # was dropped, so fewer points came back than angles went in)
  p4 <- r@point_at(degree(c(0, 45, NA, 60)))
  expect_equal(p4@length, 4L)
  expect_equal(p4@x, c(2, 1, NA, 1 / tan(pi / 3)))
  expect_equal(p4@y, c(0, 1, NA, 1))
  expect_true(all(is.na(r@point_at(NA)@xy)))
})

# normal_at ----
test_that("ob_rectangle normal_at", {
  r <- ob_rectangle(width = 4, height = 2)
  # normal at east edge: 1 unit out (x = 3)
  n_east <- r@normal_at(0)
  expect_equal(n_east@x, 3, tolerance = 1e-10)
  expect_equal(n_east@y, 0, tolerance = 1e-10)
  # normals are perpendicular to the edge they leave: straight up from the
  # top edge
  expect_equal(r@normal_at(45)@xy, ob_point(1, 2)@xy)
  expect_equal(r@normal_at(degree(45))@xy, ob_point(1, 2)@xy)
  expect_equal(r@normal_at(90)@xy, ob_point(0, 2)@xy)
  # rotated rectangle: the ray at 0 degrees meets the bottom edge, whose
  # outward normal points at -45 degrees
  r45 <- ob_rectangle(width = 4, height = 2, angle = 45)
  p0 <- r45@point_at(0)
  n0 <- r45@normal_at(0)
  expect_equal(distance(n0, p0), 1)
  expect_equal((n0 - p0)@theta@degree, -45)
})

# side ----
test_that("ob_rectangle side", {
  r <- ob_rectangle(width = 4, height = 2)
  s <- r@side
  expect_true(S7::S7_inherits(s@east,  ob_segment))
  expect_true(S7::S7_inherits(s@north, ob_segment))
  expect_true(S7::S7_inherits(s@west,  ob_segment))
  expect_true(S7::S7_inherits(s@south, ob_segment))
  # east side length = height
  expect_equal((s@east@p2 - s@east@p1)@r, 2, tolerance = 1e-10)
  # north side length = width
  expect_equal((s@north@p2 - s@north@p1)@r, 4, tolerance = 1e-10)
})

# style ----
test_that("ob_rectangle style", {
  r <- ob_rectangle()
  r@style <- ob_style(color = "red", fill = "blue", linewidth = 2)
  expect_equal(r@color, "red")
  expect_equal(r@fill, "blue")
  expect_equal(r@linewidth, 2)

  # style at construction
  r2 <- ob_rectangle(fill = "green", alpha = 0.5)
  expect_equal(r2@fill, "green")
  expect_equal(r2@alpha, 0.5)
})

# geom and aesthetics ----
test_that("ob_rectangle geom and aesthetics", {
  r <- ob_rectangle(width = 3, height = 2, color = "blue")
  expect_true(S7::S7_inherits(r@aesthetics, ggdiagram:::class_aesthetics_list))
  tb <- r@tibble
  expect_equal(c(tb$x, tb$y, tb$width, tb$height, tb$angle), c(0, 0, 3, 2, 0))
  expect_equal(tb$color, "blue")
  # get_tibble() gives the four corners
  corners <- get_tibble(r)
  expect_equal(corners$x, c(1.5, -1.5, -1.5, 1.5))
  expect_equal(corners$y, c(1, 1, -1, -1))
  td <- get_tibble_defaults(r)
  expect_true(all(c("x", "y", "group") %in% names(td)))
  # the rectangle is drawn with the right size and color, with geom() and
  # with as.geom()
  for (g in list(r@geom(), as.geom(r))) {
    built <- ggplot2::ggplot_build(ggplot2::ggplot() + g)$data[[1]]
    expect_equal(range(built$x), c(-1.5, 1.5))
    expect_equal(range(built$y), c(-1, 1))
    expect_equal(unique(as.character(built$colour)), "blue")
  }
})

# print ----
test_that("ob_rectangle print", {
  r <- ob_rectangle(width = 3, height = 2)
  expect_output(print(r), "<ob_rectangle>")
  expect_output(print(r), "3 +2")
})

# rotate ----
test_that("ob_rectangle rotate", {
  expect_equal(rotate(ob_rectangle(), theta = degree(45))@angle@degree, 45)
  expect_equal(rotate(ob_rectangle(), theta = 45)@angle@degree, 45)
  r45 <- rotate(ob_rectangle(width = 2, height = 1), theta = degree(90))
  # rotation is stored in @angle
  expect_equal(r45@angle@degree, 90)
  # after 90° rotation the local "east" direction now points upward
  expect_equal(r45@east@x,  0, tolerance = 1e-10)
  expect_equal(r45@east@y,  1, tolerance = 1e-10)
})

# subsetting ----
test_that("ob_rectangle subsetting", {
  r <- ob_rectangle(x = 0:2, y = 0, width = 2, height = 1)
  expect_equal(r[1]@center@x, 0)
  expect_equal(r[2]@center@x, 1)
  expect_equal(r[3]@center@x, 2)
  expect_equal(r[1]@length, 1L)

  # by height vector
  rh <- ob_rectangle(height = 1:3)
  expect_identical(rh[2]@height, 2L)

  # replacement
  r[2] <- ob_rectangle(x = 9, y = 0, width = 2, height = 1)
  expect_equal(r[2]@center@x, 9)
})

# arithmetic (+ / - with ob_point) ----
test_that("ob_rectangle arithmetic with ob_point", {
  r <- ob_rectangle(width = 2, height = 1)
  expect_identical(r + ob_point(), r)
  expect_identical(r - ob_point(), r)
  r_shifted <- r + ob_point(3, 4)
  expect_equal(r_shifted@center@x, 3)
  expect_equal(r_shifted@center@y, 4)
  r_back <- r_shifted - ob_point(3, 4)
  expect_equal(r_back@center@x, 0)
  expect_equal(r_back@center@y, 0)
})

# place ----
test_that("ob_rectangle place", {
  r1 <- ob_rectangle(width = 2, height = 1)
  r2 <- ob_rectangle(width = 1, height = 1)
  p  <- ob_point(3, 3)
  # edges sep = 1 apart: r1's east edge at 1, plus 1, plus half of r2
  expect_equal(place(r2, r1, where = "right")@center@xy, ob_point(2.5, 0)@xy)
  expect_equal(place(r2, r1, where = "north")@center@xy, ob_point(0, 2)@xy)
  expect_equal(place(p, r1)@xy, ob_point(2, 0)@xy)
  expect_equal(place(r1, p)@center@xy, ob_point(5, 3)@xy)
  # label-carrying rectangle placement moves the label too
  pl <- place(ob_rectangle(label = ob_label("A")), ob_point(2, 3))
  expect_equal(pl@center@xy, ob_point(3.5, 3)@xy)
  expect_equal(pl@label@center@xy, ob_point(3.5, 3)@xy)
  expect_equal(place(ob_point(2, 3), ob_rectangle())@xy, ob_point(1.5, 0)@xy)
})

# ob_array ----
test_that("ob_rectangle ob_array", {
  r <- ob_rectangle(width = 2, height = 1)
  arr <- ob_array(r, k = 4)
  expect_equal(arr@length, 4L)
  # dimensions preserved
  expect_equal(arr@width,  rep(2, 4))
  expect_equal(arr@height, rep(1, 4))
  # width + sep = 3 apart, centered on the original
  expect_equal(arr@center@x, c(-4.5, -1.5, 1.5, 4.5))
})

# bind ----
test_that("ob_rectangle bind", {
  r1 <- ob_rectangle()
  r2 <- ob_rectangle(angle = 2)
  r  <- bind(c(r1, r2))
  expect_equal(r@length, 2L)
  expect_true(S7::S7_inherits(r, ob_rectangle))
})

# data2shape ----
test_that("ob_rectangle data2shape", {
  d <- data.frame(x = 1, y = 2, width = 4, height = 3)
  r <- data2shape(d, ob_rectangle)
  expect_true(S7::S7_inherits(r, ob_rectangle))
  expect_equal(r@center@x, 1)
  expect_equal(r@center@y, 2)
  expect_equal(r@width, 4)
  expect_equal(r@height, 3)
})




# vertex_radius as a number or a unit ----
test_that("a numeric vertex_radius of a rectangle is in plot units", {
  # ggforce read a plain number as a fraction of the panel, which erased
  # small shapes
  draw <- function(r) {
    p <- ggplot2::ggplot() +
      ob_rectangle(ob_point(1, 1), width = 1, height = 1, vertex_radius = r) +
      ggplot2::coord_equal(xlim = c(0, 2), ylim = c(0, 2), expand = FALSE)
    ggplot2::layer_grob(p, 1)[[1]]
  }
  r <- draw(0.2)$radius
  expect_equal(grid::unitType(r), "npc")
  expect_equal(as.numeric(r), 0.1)
  r_mm <- draw(grid::unit(2, "mm"))$radius
  expect_equal(grid::unitType(r_mm), "mm")
  expect_equal(as.numeric(r_mm), 2)
  # the corners are rounded, so the drawn polygon has more than 4 vertices
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  grid::pushViewport(grid::viewport(
    width = grid::unit(80, "mm"),
    height = grid::unit(80, "mm")
  ))
  content <- grid::makeContent(draw(0.2))
  expect_s3_class(content, "polygon")
  expect_gt(length(content$x), 4)
})

test_that("fit draws a rectangle around objects", {
  skip_on_cran()
  nodes <- ob_circle(ob_point(c(0, 3), c(0, 1)), radius = 0.5)
  # their bounding box runs from (-0.5, -0.5) to (3.5, 1.5)
  r <- ob_rectangle(fit = nodes)
  expect_equal(r@center@xy, ob_point(1.5, 0.5)@xy)
  expect_equal(c(r@width, r@height), c(4.5, 2.5))
  r0 <- ob_rectangle(fit = nodes, fit_sep = 0)
  expect_equal(c(r0@west@x, r0@east@x, r0@south@y, r0@north@y), c(-0.5, 3.5, -0.5, 1.5))
  # a list of objects; labels count as their centers
  r2 <- ob_rectangle(
    fit = list(nodes, ob_label("A", center = ob_point(-2, 0))),
    fit_sep = 0
  )
  expect_equal(r2@west@x, -2)
  expect_equal(
    ob_rectangle(fit = ob_shape_list(list(nodes, ob_point(5, 5))), fit_sep = 0)@northeast@xy,
    ob_point(5, 5)@xy
  )
  # styles and labels work as usual
  r3 <- ob_rectangle(fit = nodes, vertex_radius = 0.2, color = "red", label = "S")
  expect_equal(r3@color, "red")
  expect_equal(r3@label@center@xy, r@center@xy)
  # errors
  expect_error(ob_rectangle(fit = nodes, width = 2), "Give `fit` or `width`, not both")
  expect_error(ob_rectangle(fit = nodes, angle = 30), "Give `fit` or `angle`")
  expect_error(ob_rectangle(fit = nodes, north = ob_point(0, 3)), "`north`")
  expect_error(ob_rectangle(fit = ob_line(slope = 1, intercept = 0)), "has no ends")
  expect_error(ob_rectangle(fit = 1:3), "must hold ggdiagram objects")
  expect_error(ob_rectangle(fit = nodes, fit_sep = "a"), "single finite number")
  expect_error(ob_rectangle(fit = ob_point(1, 1), fit_sep = 0), "no width or height")
})

test_that("ob_array() takes the rectangle's own arguments in ...", {
  r <- ob_array(ob_rectangle(), k = 3, width = c(1, 2, 3), angle = 10)
  expect_equal(r@width, c(1, 2, 3))
  expect_equal(c(r@angle) * 360, rep(10, 3))
})

test_that("bind() keeps a vertex_radius given as a unit", {
  u <- grid::unit(2, "mm")
  b <- bind(c(ob_rectangle(vertex_radius = u), ob_rectangle(x = 3, vertex_radius = u)))
  expect_equal(b@length, 2)
  expect_equal(as.character(b@vertex_radius), "2mm")
})

test_that("[ keeps the vertex radius of rectangles", {
  r <- ob_rectangle(ob_point(c(0, 2), 0), vertex_radius = 0.2)
  expect_equal(r[2]@vertex_radius, 0.2)
  expect_equal(unbind(r)[[1]]@vertex_radius, 0.2)
})

test_that("parts of shapes with unit corner radii can be replaced", {
  # unit columns cannot be sliced to length 0 or assigned through vctrs
  r <- ob_rectangle(
    center = ob_point(c(0, 3), 0),
    id = c("a", "b"),
    vertex_radius = grid::unit(2, "pt")
  )
  r["b"] <- ob_rectangle(center = ob_point(5, 5), vertex_radius = grid::unit(2, "pt"))
  expect_equal(r@center@x, c(0, 5))
  expect_equal(as.numeric(r@vertex_radius), 2)
  expect_identical(grid::unitType(r@vertex_radius), "points")
  tri <- ob_intercept(
    center = ob_point(c(0, 1), 0),
    id = c("a", "b"),
    vertex_radius = grid::unit(2, "pt")
  )
  tri["a"] <- ob_intercept(center = ob_point(5, 5), vertex_radius = grid::unit(2, "pt"))
  expect_equal(tri@center@x, c(5, 1))
})

# large corner radii ----
# the shapes of the first layer as drawn, in plot units, on a panel 8 units
# (160 mm) wide
drawn_shapes <- function(obj) {
  p <- ggplot2::ggplot() +
    obj +
    ggplot2::coord_equal(xlim = c(-4, 4), ylim = c(-4, 4), expand = FALSE)
  grob <- ggplot2::layer_grob(p, 1)[[1]]
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  grid::pushViewport(grid::viewport(
    width = grid::unit(160, "mm"),
    height = grid::unit(160, "mm")
  ))
  g <- grid::makeContent(grob)
  if (inherits(g, "ggdiagram_fill")) {
    g <- g$children[[1]]
  }
  d <- data.frame(
    x = grid::convertX(g$x, "mm", valueOnly = TRUE) / 20 - 4,
    y = grid::convertY(g$y, "mm", valueOnly = TRUE) / 20 - 4
  )
  unname(split(d, g$id))
}

# distance of each point from the segment between the centers of the ends
stadium_distance <- function(d, half) {
  sqrt(pmax(abs(d$x) - half, 0)^2 + d$y^2)
}

test_that("a radius of half the shorter side, or more, draws a stadium", {
  skip_on_cran()
  mm <- grid::unit(8, "mm")
  shaded <- shade_linear(c("white", "blue"))
  for (r in list(
    ob_rectangle(width = 2, height = 0.8, vertex_radius = 0.4),
    ob_rectangle(width = 2, height = 0.8, vertex_radius = 5),
    ob_rectangle(width = 2, height = 0.8, vertex_radius = mm),
    ob_rectangle(width = 2, height = 0.8, vertex_radius = 0.4, shade = shaded)
  )) {
    d <- drawn_shapes(r)
    expect_length(d, 1)
    expect_equal(range(d[[1]]$x), c(-1, 1), tolerance = 0.005)
    expect_equal(range(d[[1]]$y), c(-0.4, 0.4), tolerance = 0.005)
    expect_equal(stadium_distance(d[[1]], 0.6), rep(0.4, nrow(d[[1]])), tolerance = 0.01)
  }
})

test_that("a radius is reduced only for the rectangles too small for it", {
  r <- ob_rectangle(ob_point(0, c(0, 2)), width = 2, height = c(0.6, 1.6), vertex_radius = 0.4)
  d <- drawn_shapes(r)
  expect_length(d, 2)
  expect_equal(stadium_distance(d[[1]], 0.7), rep(0.3, nrow(d[[1]])), tolerance = 0.01)
  # the larger one keeps 0.4: its top side is straight for 2 - 2 * 0.4
  top <- d[[2]]$x[abs(d[[2]]$y - 2.8) < 1e-6]
  expect_equal(range(top), c(-0.6, 0.6), tolerance = 0.01)
})

test_that("a turned stadium and other shapes with a large radius are drawn", {
  d <- drawn_shapes(ob_rectangle(width = 2, height = 0.8, angle = 30, vertex_radius = 0.4))[[1]]
  back <- data.frame(
    x = d$x * cospi(1 / 6) + d$y * sinpi(1 / 6),
    y = d$y * cospi(1 / 6) - d$x * sinpi(1 / 6)
  )
  expect_equal(stadium_distance(back, 0.6), rep(0.4, nrow(back)), tolerance = 0.01)
  # the largest circle in a hexagon of radius 1 has radius cos(30)
  h <- drawn_shapes(ob_ngon(n = 6, radius = 1, vertex_radius = 3))[[1]]
  expect_equal(sqrt(h$x^2 + h$y^2), rep(cospi(1 / 6), nrow(h)), tolerance = 0.01)
})

test_that("a rectangle with no height and a radius is drawn as it is", {
  d <- drawn_shapes(ob_rectangle(width = 2, height = 0, vertex_radius = 0.4))
  expect_length(d, 1)
  expect_equal(range(d[[1]]$x), c(-1, 1))
})

test_that("rounded corners are smooth at any size", {
  # sagitta: how far the middle of each side of the outline is inside the arc
  gap <- function(size) {
    d <- round_corners(c(0, 2, 2, 0) * size, c(0, 0, 1, 1) * size, 0.5 * size)
    x <- c(d$x, d$x[1])
    y <- c(d$y, d$y[1])
    n <- length(x)
    mx <- (x[-1] + x[-n]) / 2 / size
    my <- (y[-1] + y[-n]) / 2 / size
    max(0.5 - sqrt(pmax(abs(mx - 1) - 0.5, 0)^2 + (my - 0.5)^2)) * size
  }
  expect_lt(gap(1), 0.011)
  expect_lt(gap(20), 0.011)
  expect_lt(gap(200), 0.011)
})

# a radius for each corner ----
test_that("vertex_radius takes named corners and sides", {
  radii <- \(...) unname(ob_rectangle(vertex_radius = c(...))@vertex_radius)
  expect_equal(radii(north = 0.2), c(0.2, 0.2, 0, 0))
  expect_equal(radii(west = 0.2, southwest = 0), c(0, 0.2, 0, 0))
  r <- ob_rectangle()
  r@vertex_radius <- c(southeast = 0.1)
  expect_equal(unname(r@vertex_radius), c(0, 0, 0, 0.1))
  expect_error(radii(top = 0.2), "not a corner or a side")
  expect_error(radii(north = -1), "non-negative")
  # four unnamed values could be meant for four rectangles
  expect_error(radii(0.1, 0.2, 0.3, 0.4), "must be of length 1")
})

test_that("corners with their own radius are drawn as true arcs", {
  r <- ob_rectangle(ob_point(1, 2), width = 4, height = 2, vertex_radius = c(northwest = 0.5))
  d <- get_tibble(r)
  arc <- d[d$x < -0.5 + 1e-9 & d$y > 2.5 - 1e-9, ]
  expect_equal(sqrt((arc$x + 0.5)^2 + (arc$y - 2.5)^2), rep(0.5, nrow(arc)))
  # the other corners are square, and the compass points do not move
  expect_equal(sum(d$x == 3 & d$y == 3), 1)
  expect_equal(r@northwest@xy, ob_point(-1, 3)@xy)
  # radii longer than a side are reduced together
  d <- get_tibble(ob_rectangle(width = 2, height = 1, vertex_radius = c(north = 5)))
  expect_equal(max(sqrt(d$x^2 + (d$y + 0.5)^2)), 1)
  # turned with the rectangle
  a <- ob_rectangle(width = 2, height = 1, vertex_radius = c(east = 0.3))
  b <- rotate(a, 30)
  xy <- rotate(ob_point(get_tibble(a)$x, get_tibble(a)$y), 30)
  expect_equal(get_tibble(b)$x, xy@x)
})

test_that("corner radii are kept, and follow mirrors and slants", {
  skip_on_cran()
  r <- ob_rectangle(ob_point(0:2, 0), width = 0.8, vertex_radius = c(northwest = 0.2), id = letters[1:3])
  expect_equal(r["b"]@vertex_radius, r@vertex_radius)
  expect_equal(nrow(r@tibble), 3)
  expect_equal(bind(c(r[1], r[3]))@vertex_radius, r@vertex_radius)
  expect_equal(ob_array(r[1], k = 3)@vertex_radius, r@vertex_radius)
  r["b"] <- ob_rectangle(ob_point(9, 9), vertex_radius = c(northwest = 0.2))
  expect_equal(r@length, 3)
  expect_error(bind(r[1], ob_rectangle(vertex_radius = 0.1)), "different values")

  one <- ob_rectangle(width = 2, height = 1, vertex_radius = c(northwest = 0.3))
  has_corner <- \(x, px, py) {
    d <- get_tibble(x)
    any(abs(d$x - px) < 1e-9 & abs(d$y - py) < 1e-9)
  }
  expect_false(has_corner(one, -1, 0.5))
  across <- reflect(one)
  expect_false(has_corner(across, 1, 0.5))
  expect_true(has_corner(across, -1, 0.5))
  down <- reflect(one, ob_line(slope = 0, intercept = 0))
  expect_false(has_corner(down, -1, -0.5))
  expect_true(has_corner(down, -1, 0.5))
  expect_equal(get_tibble(stretch(one, 1, -1))$y |> range(), c(-0.5, 0.5))
  expect_false(has_corner(stretch(one, 1, -1), -1, -0.5))
  # half a turn, through a point
  expect_false(has_corner(reflect(one, ob_point(0, 0)), 1, -0.5))
  s <- slant(one, x_slant = 0.5)
  expect_true(S7::S7_inherits(s, ob_polygon))
  expect_gt(s@p[[1]]@length, 4)
})
